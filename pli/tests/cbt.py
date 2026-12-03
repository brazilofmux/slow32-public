#!/usr/bin/env python3
"""The CBT tape's PL/I as a gate for pli (P9c): does pli take it?

  cbt.py fetch              the tape's files that hold PL/I (FILES below),
                            from cbttape.org into CBT/zip; those there kept
  cbt.py extract            CBT/zip -> CBT/text: each zip's TRANSMIT files
                            unpacked (tools/unxmi.py) into UTF-8 card
                            images, and CBT/text/members.tsv, the members
                            that look like PL/I, each with its margins
  cbt.py run [NAME...]      compile each member with pli, assemble what it
                            writes; OUT/NAME verdicts in CBT/run.tsv
  cbt.py report [N]         the counts, and the N commonest refusals
  cbt.py check [--update]   run, then hold it to tests/cbt-verdicts.txt:
                            fail on any CRASH or ASM-FAIL, or a member
                            pli compiled that it refuses now; name those
                            that got better; --update records

A verdict is one of
  COMPILED   pli wrote assembly and the assembler took it
  REFUSED    pli refused it (its first message is kept beside it)
  ASM-FAIL   pli wrote assembly the assembler refused: pli's bug
  CRASH      pli died, or ran past TIMEOUT seconds: pli's bug
Nothing is run: the tape's programs are MVS's, written for IBM's
compilers and their services.  A refusal is often pli refusing what is
not Subset G and not yet taken beyond it; the message says which.  The
include texts are members too, and refused as no program (G 2.4.1).

A member that is a job (its first card //) is compiled as the PL/I of
its in-stream data, its other lines blank.  Which members are PL/I is a guess (a DECLARE, a PROCEDURE, and a
semicolon to every three lines or so), and so are the margins:
10,100 where nearly every line begins with eight digits (numbered
V-format), else IBM's 2,72.  A %INCLUDE finds the members beside the
including one, as SYSLIB would.

The tape is not in git (CBT=, default ~/refs/pli/cbt)."""
import os, re, shutil, subprocess, sys, tempfile, zipfile
from collections import Counter
from concurrent.futures import ThreadPoolExecutor

HOME = os.path.expanduser('~')
CBT = os.environ.get('CBT', HOME + '/refs/pli/cbt')
PLI = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ROOT = os.path.dirname(PLI)
PLIC = os.environ.get('S32_PLI', PLI + '/out/pli')
AS = os.environ.get('S32_AS', ROOT + '/tools/assembler/slow32asm')
JOBS = int(os.environ.get('JOBS', '8'))
TIMEOUT = int(os.environ.get('TIMEOUT', '30'))
VERDICTS = os.path.join(PLI, 'tests', 'cbt-verdicts.txt')
TEXT = CBT + '/text'
MEMBERS = TEXT + '/members.tsv'

# the tape's files with PL/I in them (the 2026-12-02 survey of
# CBTMAP and the overflow tape's index): cbt/CBTnnn.zip, cov/COVnnn.zip
FILES = ('CBT090 CBT091 CBT096 CBT134 CBT183 CBT269 CBT300 CBT336 CBT357 '
         'CBT530 CBT568 CBT681 CBT783 CBT1040 CBT1058 '
         + ' '.join('COV%d' % n for n in range(260, 302) if n not in (270, 299))).split()


def fetch():
    os.makedirs(CBT + '/zip', exist_ok=True)
    for f in FILES:
        z = '%s/zip/%s.zip' % (CBT, f)
        if os.path.exists(z):
            continue
        url = 'https://www.cbttape.org/ftp/%s/%s.zip' % (f[:3].lower(), f)
        r = subprocess.run(['curl', '-sSf', '-m', '300', '-o', z + '.part', url])
        if r.returncode != 0 or not zipfile.is_zipfile(z + '.part'):
            sys.exit('cbt.py: %s: not fetched' % url)
        os.rename(z + '.part', z)
        print('fetched', f)


def looks_pli(t):
    u = t.upper()
    if re.match(r'\s*/\*\s*REXX', u):
        return None
    lines = t.count('\n')
    dcl = len(re.findall(r'\b(DCL|DECLARE)\b', u))
    proc = len(re.findall(r'\b(PROC|PROCEDURE)\b\s*(\(|OPTIONS|;|RETURNS|REORDER|RECURSIVE)', u))
    if dcl >= 1 and proc >= 1 and u.count(';') > lines * 0.3:
        return 'MAIN' if re.search(r'OPTIONS\s*\(\s*MAIN', u) else 'sub'
    return None


def margins_of(t):
    ne = [l for l in t.split('\n') if l.strip()]
    v = ne and sum(1 for l in ne if re.match(r'\d{8}', l)) > 0.8 * len(ne)
    return '10,100' if v else '2,72'


def in_stream(t):
    """a job (its first card //): the PL/I of its in-stream data, every
    other line blank so the numbers stay the member's; None if not a job.
    Data is what lies between JCL cards (JES makes data with no DD card
    of its own SYSIN), ended by a // card or /* in column 1; a block is
    kept if it looks like PL/I, so a link step's control cards are not"""
    if not t.startswith('//'):
        return None
    lines = t.split('\n')
    out = [''] * len(lines)
    block = []
    def flush():
        if block and looks_pli('\n'.join(lines[i] for i in block) + '\n'):
            for i in block:
                out[i] = lines[i]
        del block[:]
    for i, l in enumerate(lines):
        if l.startswith('//') or l.startswith('/*'):
            flush()
        else:
            block.append(i)
    flush()
    return '\n'.join(out)


def extract():
    z = CBT + '/zip'
    if not os.path.isdir(z):
        sys.exit('cbt.py: no %s -- cbt.py fetch' % z)
    if os.path.isdir(TEXT):
        shutil.rmtree(TEXT)
    unxmi = os.path.join(PLI, 'tools', 'unxmi.py')
    with tempfile.TemporaryDirectory() as tmp:
        for f in sorted(os.listdir(z)):
            if not f.endswith('.zip'):
                continue
            name = f[:-4]
            with zipfile.ZipFile(os.path.join(z, f)) as zf:
                zf.extractall(os.path.join(tmp, name))
            for dp, dn, fn in os.walk(os.path.join(tmp, name)):
                for x in sorted(fn):
                    if x.upper().endswith('.XMI'):
                        r = subprocess.run([sys.executable, '-I', unxmi, os.path.join(dp, x),
                                            os.path.join(TEXT, name)])
                        if r.returncode != 0:
                            sys.exit('cbt.py: unxmi.py failed on %s/%s' % (name, x))
    rows = []
    for dp, dn, fn in os.walk(TEXT):
        for x in fn:
            if x.endswith('.bin') or x == 'members.tsv' or x.startswith('.'):
                continue
            p = os.path.join(dp, x)
            t = open(p, encoding='utf-8').read()
            kind = looks_pli(t)
            if not kind:
                continue
            j = in_stream(t)
            rows.append((os.path.relpath(p, TEXT), kind, margins_of(j if j is not None else t)))
    rows.sort()
    with open(MEMBERS, 'w') as f:
        for r in rows:
            f.write('\t'.join(r) + '\n')
    print('cbt.py: %d members look like PL/I' % len(rows))


def members():
    if not os.path.exists(MEMBERS):
        if not os.path.isdir(CBT + '/zip'):
            print('cbt.py: no CBT tape at %s (cbt.py fetch, then cbt.py extract)' % CBT)
            sys.exit(2)
        extract()
    out = {}
    for l in open(MEMBERS):
        n, kind, mg = l.rstrip('\n').split('\t')
        out[n] = (kind, mg)
    return out


def first_message(err, path):
    for l in err.splitlines():
        if 'warning:' in l or l.startswith('pli: compilation failed'):
            continue
        # NAME:LINE: msg -- the member's path off; an included member's
        # own name is kept
        l = l.replace(TEXT + '/', '')
        m = re.match(r'(.*?):(\d+): (.*)', l)
        if m:
            where = m.group(2) if m.group(1) == os.path.relpath(path, TEXT) else os.path.basename(m.group(1)) + ':' + m.group(2)
            return (where + ': ' + m.group(3))[:200]
        return l[:200]
    return ''


def one(name, mg):
    src = os.path.join(TEXT, name)
    j = in_stream(open(src, encoding='utf-8').read())
    if j is not None:
        # beside the member, for its %INCLUDEs; a name no %INCLUDE finds
        d, b = os.path.split(src)
        src = os.path.join(d, '.' + b + '.job')
        with open(src, 'w', encoding='utf-8') as f:
            f.write(j)
    try:
        return compile_one(src, mg)
    finally:
        if j is not None:
            os.remove(src)


def compile_one(src, mg):
    with tempfile.TemporaryDirectory() as tmp:
        s = os.path.join(tmp, 'x.s')
        try:
            r = subprocess.run([PLIC, '--margins=' + mg, src, s], capture_output=True, timeout=TIMEOUT)
        except subprocess.TimeoutExpired:
            return 'CRASH', 'past %d seconds' % TIMEOUT
        err = r.stderr.decode('utf-8', 'replace')
        if r.returncode == 1:
            return 'REFUSED', first_message(err, src)
        if r.returncode != 0:
            return 'CRASH', 'exit status %d' % r.returncode
        a = subprocess.run([AS, s, os.path.join(tmp, 'x.s32o')], capture_output=True)
        if a.returncode != 0:
            return 'ASM-FAIL', (a.stdout + a.stderr).decode('utf-8', 'replace').strip().split('\n')[0][:200]
        return 'COMPILED', ''


def run(names=None):
    ms = members()
    names = names or sorted(ms)
    if not os.path.exists(PLIC):
        subprocess.run([PLI + '/build.sh'], check=True, stdout=subprocess.DEVNULL)
    with ThreadPoolExecutor(JOBS) as ex:
        res = dict(zip(names, ex.map(lambda n: one(n, ms[n][1]), names)))
    with open(CBT + '/run.tsv', 'w') as f:
        for n in names:
            f.write('%s\t%s\t%s\n' % (n, res[n][0], res[n][1]))
    return res


def load(path):
    out = {}
    if os.path.exists(path):
        for l in open(path, encoding='utf-8'):
            if l.startswith('#') or not l.strip():
                continue
            p = l.rstrip('\n').split(' ', 2)
            out[p[0]] = (p[1], p[2] if len(p) > 2 else '')
    return out


def counts(res):
    c = Counter(v for v, m in res.values())
    return '  '.join('%s %d' % (k, c[k]) for k in ('COMPILED', 'REFUSED', 'ASM-FAIL', 'CRASH'))


def shape(m):
    m = re.sub(r'^\S*?\d+: ', '', m)
    m = re.sub(r' \(included at [^)]*\)$', ' (included)', m)
    return re.sub(r'\b[A-Z@#$][A-Z0-9_@#$]+\b', 'X', m)[:100]


def last_run():
    """the last run's verdicts (CBT/run.tsv), or a run now"""
    if not os.path.exists(CBT + '/run.tsv'):
        return run()
    res = {}
    for l in open(CBT + '/run.tsv', encoding='utf-8'):
        k, v, m = l.rstrip('\n').split('\t')
        res[k] = (v, m)
    return res


def report(n):
    res = last_run()
    ms = members()
    progs = {k: v for k, v in res.items() if ms.get(k, ('', ''))[0] == 'MAIN'}
    print('members:  ' + counts(res))
    print('programs (OPTIONS(MAIN)): ' + counts(progs))
    c = Counter(shape(m) for v, m in res.values() if v != 'COMPILED')
    for k, v in c.most_common(n):
        print('%5d  %s' % (v, k))


def check(update):
    res = run()
    rec = load(VERDICTS)
    bad, better = [], []
    for n, (v, m) in sorted(res.items()):
        if v in ('CRASH', 'ASM-FAIL'):
            bad.append('%s: %s %s' % (n, v, m))
            continue
        old = rec.get(n, (None, ''))[0]
        if old == 'COMPILED' and v != 'COMPILED':
            bad.append('%s: compiled, now %s: %s' % (n, v, m))
        elif v == 'COMPILED' and old != 'COMPILED':
            better.append('%s: %s -> COMPILED' % (n, old or 'new'))
    gone = sorted(set(rec) - set(res))
    for n in gone:
        bad.append('%s: recorded, not on the tape now (cbt.py extract?)' % n)
    for b in better:
        print('better  ' + b)
    for b in bad:
        print('WORSE   ' + b)
    if update:
        with open(VERDICTS, 'w', encoding='utf-8') as f:
            f.write('# tests/cbt.py check --update: the CBT tape\'s PL/I members, pli\'s verdicts\n')
            for n in sorted(res):
                v, m = res[n]
                f.write(('%s %s %s' % (n, v, m)).rstrip() + '\n')
        print('cbt: %d verdicts recorded' % len(res))
        return 0 if not any('CRASH' in b or 'ASM-FAIL' in b for b in bad) else 1
    print('cbt: %s -- %s; %d better%s' % (counts(res), 'none worse' if not bad else '%d WORSE' % len(bad),
                                          len(better), ' (--update to record)' if better else ''))
    return 1 if bad else 0


def main():
    a = sys.argv[1:]
    if not a:
        print(__doc__)
        return 2
    cmd, rest = a[0], a[1:]
    if cmd == 'fetch':
        fetch()
    elif cmd == 'extract':
        extract()
    elif cmd == 'run':
        res = run(rest or None)
        print('cbt: ' + counts(res))
    elif cmd == 'report':
        report(int(rest[0]) if rest else 20)
    elif cmd == 'check':
        return check('--update' in rest)
    else:
        print(__doc__)
        return 2
    return 0


if __name__ == '__main__':
    sys.exit(main())
