#!/usr/bin/env python3
"""Rosetta Code's PL/I as a corpus for pli (P7), Iron Spring the oracle.

  corpus.py iron [NAME...]    compile and run each program with Iron Spring
                              (tools/isrun); OUT/iron/NAME.{out,st}, kept:
                              rerun only when NAME is given or OUT/iron is gone
  corpus.py pli [NAME...]     compile each with pli and run it on the DBT;
                              OUT/pli/NAME.{out,st}
  corpus.py report [N]        the two side by side; pli's N commonest refusals
  corpus.py check [--update]  pli, then hold it to tests/corpus-verdicts.txt:
                              fail if a program that agreed with Iron Spring
                              does not, or one pli compiled is refused now,
                              or a DIFFER or PLI-FAIL has no line in
                              tests/corpus-notes.txt saying why;
                              name those that got better; --update records

A verdict is one of
  AGREE         both ran it and printed the same values (the harness's
                comparison: words, blanks and line breaks aside)
  DIFFER        both ran it and printed other values
  REFUSED       pli refused it (its first message is kept beside it)
  PLI-ONLY      pli ran it; Iron Spring did not compile or run it
  PLI-FAIL      pli compiled it and the program failed (exit, timeout) where
                Iron Spring's ran
  BOTH-FAIL     both compiled it, neither ran to the end
Rosetta's PL/I is mostly IBM's Enterprise dialect: a refusal is often G
refusing what is not G, and the reason says so.  A program gets no input
(its stdin is empty) and TIMEOUT seconds on each side.

The corpus is not in git (ROSETTA=, default ~/refs/pli/rosetta); the
outputs go to OUT (default ~/refs/pli/out)."""
import os, re, subprocess, sys
from concurrent.futures import ThreadPoolExecutor

HOME = os.path.expanduser('~')
ROSETTA = os.environ.get('ROSETTA', HOME + '/refs/pli/rosetta')
OUT = os.environ.get('OUT', HOME + '/refs/pli/out')
PLI = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ROOT = os.path.dirname(PLI)
DBT = os.environ.get('EMU', ROOT + '/tools/dbt/slow32-dbt')
JOBS = int(os.environ.get('JOBS', '8'))
TIMEOUT = int(os.environ.get('TIMEOUT', '20'))
VERDICTS = os.path.join(PLI, 'tests', 'corpus-verdicts.txt')
NOTES = os.path.join(PLI, 'tests', 'corpus-notes.txt')


def names(args):
    if args:
        return args
    return sorted(f[:-4] for f in os.listdir(ROSETTA) if f.endswith('.pli'))


def put(path, data):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, 'wb') as f:
        f.write(data)


def get(path):
    try:
        with open(path, 'rb') as f:
            return f.read()
    except OSError:
        return None


def iron_one(n):
    """Iron Spring: st is ok, nocompile, fail (exit or timeout)"""
    src = os.path.join(ROSETTA, n + '.pli')
    try:
        p = subprocess.run([PLI + '/tools/isrun', src], stdin=subprocess.DEVNULL,
                           capture_output=True, timeout=TIMEOUT + 60,
                           env=dict(os.environ, IS_TIMEOUT=str(TIMEOUT)))
        rc = p.returncode
        out = p.stdout
        err = p.stderr
    except subprocess.TimeoutExpired:
        rc, out, err = 124, b'', b'timeout'
    lst = os.path.join(ROSETTA, n + '.lst')
    if os.path.exists(lst):
        os.remove(lst)
    if b'isrun: compile failed' in err or rc in (2, 3):
        st = 'nocompile'
    elif rc == 0 and b'condition raised' not in err:
        st = 'ok'
    else:
        st = 'fail'
    put(os.path.join(OUT, 'iron', n + '.out'), out)
    put(os.path.join(OUT, 'iron', n + '.st'), st.encode())
    return n, st


def first_error(text):
    """pli's first message, its line number and names made general"""
    for line in text.splitlines():
        if ': ' in line and not line.startswith('pli: compilation failed'):
            m = line.split(': ', 1)[1] if line.count(':') >= 2 else line
            m = re.sub(r'^\d+: ', '', m)
            return m.strip()
    return text.strip().splitlines()[0] if text.strip() else 'refused'


def pli_one(n):
    src = os.path.join(ROSETTA, n + '.pli')
    exe = os.path.join(OUT, 'pli', n + '.s32x')
    os.makedirs(os.path.dirname(exe), exist_ok=True)
    try:
        c = subprocess.run([PLI + '/compile.sh', src, '-o', exe], capture_output=True,
                           timeout=TIMEOUT * 3)
    except subprocess.TimeoutExpired:
        # the compiler did not finish: pli's failure, not a refusal
        put(os.path.join(OUT, 'pli', n + '.out'), b'(the compiler did not finish)\n')
        put(os.path.join(OUT, 'pli', n + '.st'), b'fail')
        return n, 'fail'
    if c.returncode != 0:
        msg = c.stderr.decode('latin-1')
        put(os.path.join(OUT, 'pli', n + '.out'), b'')
        put(os.path.join(OUT, 'pli', n + '.st'), ('refused\t' + first_error(msg)).encode())
        return n, 'refused'
    try:
        r = subprocess.run([DBT, exe], stdin=subprocess.DEVNULL, capture_output=True,
                           timeout=TIMEOUT, cwd=os.path.join(OUT, 'pli'))
        out = r.stdout + r.stderr
        st = 'ok' if r.returncode == 0 else 'fail'
    except subprocess.TimeoutExpired as e:
        out = (e.stdout or b'') + b'\n(timeout)\n'
        st = 'fail'
    put(os.path.join(OUT, 'pli', n + '.out'), out)
    put(os.path.join(OUT, 'pli', n + '.st'), st.encode())
    return n, st


def words(b):
    """the harness's comparison: values, not layout"""
    return [w for w in re.split(rb'[ \f\r\n]+', b or b'') if w]


def verdict(n):
    ist = (get(os.path.join(OUT, 'iron', n + '.st')) or b'').decode()
    pst = (get(os.path.join(OUT, 'pli', n + '.st')) or b'').decode()
    if not pst:
        return None, ''
    if pst.startswith('refused'):
        return 'REFUSED', pst.split('\t', 1)[1] if '\t' in pst else ''
    if ist != 'ok':
        if pst == 'ok':
            return 'PLI-ONLY', ''
        return 'BOTH-FAIL', ''
    if pst != 'ok':
        return 'PLI-FAIL', ''
    po = get(os.path.join(OUT, 'pli', n + '.out'))
    io = get(os.path.join(OUT, 'iron', n + '.out'))
    # pli's comments (pli: ... on stderr) are not output Iron Spring has
    po = b'\n'.join(l for l in (po or b'').split(b'\n') if not l.startswith(b'pli: '))
    return ('AGREE' if words(po) == words(io) else 'DIFFER'), ''


def sweep(fn, ns):
    with ThreadPoolExecutor(JOBS) as ex:
        for n, st in ex.map(fn, ns):
            pass


def cmd_iron(args):
    ns = names(args)
    if not args:
        ns = [n for n in ns if not os.path.exists(os.path.join(OUT, 'iron', n + '.st'))]
    sweep(iron_one, ns)
    print('iron: %d run' % len(ns))


def cmd_pli(args):
    ns = names(args)
    sweep(pli_one, ns)
    print('pli: %d compiled' % len(ns))


def table():
    out = {}
    for n in names([]):
        v, why = verdict(n)
        if v:
            out[n] = (v, why)
    return out


def cmd_report(args):
    k = int(args[0]) if args else 20
    t = table()
    count = {}
    for v, _ in t.values():
        count[v] = count.get(v, 0) + 1
    print('  '.join('%s %d' % (v, count[v]) for v in sorted(count)) + '  (of %d)' % len(t))
    why = {}
    for v, w in t.values():
        if v == 'REFUSED':
            w = re.sub(r'\b[A-Z][A-Z0-9_$#@]*\b(?=[^a-z]*$)', 'X', w)[:90]
            why[w] = why.get(w, 0) + 1
    print('pli refuses, commonest first:')
    for w, c in sorted(why.items(), key=lambda x: -x[1])[:k]:
        print('  %4d  %s' % (c, w))
    for v in ('DIFFER', 'PLI-FAIL'):
        ns = sorted(n for n in t if t[n][0] == v)
        if ns:
            print('%s: %s' % (v, ' '.join(ns)))


def cmd_check(args):
    cmd_pli([])
    t = table()
    if '--update' in args:
        with open(VERDICTS, 'w') as f:
            f.write('# corpus.py check: pli over Rosetta Code\'s PL/I, Iron Spring the oracle\n')
            for n in sorted(t):
                f.write('%s %s\n' % (n, t[n][0]))
        print('corpus: %d verdicts recorded' % len(t))
        return 0
    old = {}
    for line in open(VERDICTS):
        if line.startswith('#') or not line.strip():
            continue
        n, v = line.split()
        old[n] = v
    rank = {'AGREE': 4, 'PLI-ONLY': 3, 'DIFFER': 2, 'PLI-FAIL': 1, 'BOTH-FAIL': 1, 'REFUSED': 0}
    worse = []
    better = []
    for n, v in old.items():
        nv = t.get(n, ('REFUSED', ''))[0]
        if rank[nv] < rank[v] and not (v == 'DIFFER' and nv == 'PLI-FAIL'):
            worse.append('%s: %s -> %s' % (n, v, nv))
        elif rank[nv] > rank[v]:
            better.append('%s: %s -> %s' % (n, v, nv))
    for b in better:
        print('better  ' + b)
    for w in worse:
        print('WORSE   ' + w)
    noted = set()
    for line in open(NOTES):
        if line.strip() and not line.startswith('#'):
            noted.add(line.split()[0])
    for n in sorted(t):
        if t[n][0] in ('DIFFER', 'PLI-FAIL') and n not in noted:
            worse.append('%s: %s, with no line in corpus-notes.txt' % (n, t[n][0]))
            print('UNSAID  %s: %s' % (n, t[n][0]))
    count = {}
    for v, _ in t.values():
        count[v] = count.get(v, 0) + 1
    print('corpus: ' + '  '.join('%s %d' % (v, count[v]) for v in sorted(count)) +
          ('  -- %d worse' % len(worse) if worse else '  -- none worse') +
          ('; %d better (--update to record)' % len(better) if better else ''))
    return 1 if worse else 0


def main():
    if len(sys.argv) < 2:
        print(__doc__)
        return 2
    c, args = sys.argv[1], sys.argv[2:]
    if c == 'iron':
        cmd_iron(args)
    elif c == 'pli':
        cmd_pli(args)
    elif c == 'report':
        cmd_report(args)
    elif c == 'check':
        return cmd_check(args)
    else:
        print(__doc__)
        return 2
    return 0


if __name__ == '__main__':
    sys.exit(main())
