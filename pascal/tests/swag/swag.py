#!/usr/bin/env python3
"""SWAG, the 1997 Turbo Pascal archive, as a corpus for p7's Turbo mode.

  swag.py split          cut each file into its programs and units
  swag.py tp [DIR...]    compile each part with TP 5.5 (dos-monster)
  swag.py p7 [DIR...]    compile each part with p7 --tp
  swag.py fpc [DIR...]   compile each part with fpc -Mtp, the oracle for
                         TP 6 and 7 (docs/plans/swag.md, S4)
  swag.py report [N]     the two side by side, p7's N commonest refusals
  swag.py run [DIR...]   run each program both take, no input, under TP
                         (dos-monster) and p7 (the DBT); compare output
                         (a Crt program's screen); OUT/run.jsonl
  swag.py runreport [N]  the run's verdicts, and N of each kind
  swag.py run4           S4's runs: each program only FPC -Mtp takes (TP
                         6, 7) and p7 builds, FPC's native program
                         against p7's; OUT/run4.jsonl
  swag.py runcheck [--update]
                         run, and hold it to tests/swag/run-verdicts.txt:
                         fail if a part that printed what TP printed
                         does not; name the parts that came to
  swag.py check [--update]
                         split, sweep p7 (and TP, the first time), and
                         hold p7 to tests/swag/verdicts.txt: fail if a
                         part TP takes and p7 took is refused now, name
                         the parts that got better; --update records

A SWAG file is often a message: a unit, then a program using it, then
another answer.  TP stops at the first "end.", so the parts are cut
apart first (OUT/split/<dir>-<nnnn>/), each unit under its own name
beside the programs, and each compiler is given them in order.

The corpus is not in git (SWAG=, default ~/refs/swag/nickelsworth).
Verdicts go to OUT (default ~/refs/swag/out), one JSON line a part."""
import json, os, re, shutil, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

HOME = os.path.expanduser('~')
SWAG = os.environ.get('SWAG', HOME + '/refs/swag/nickelsworth')
OUT = os.environ.get('OUT', HOME + '/refs/swag/out')
DM = os.environ.get('DM', HOME + '/x86/dos-monster')
TP55 = os.environ.get('TP55', HOME + '/x86/disks/tp55')
P7 = os.path.dirname(os.path.dirname(os.path.dirname(
    os.path.abspath(__file__))))
JOBS = int(os.environ.get('JOBS', '8'))


def files(dirs):
    dirs = dirs or sorted(d for d in os.listdir(SWAG)
                          if os.path.isdir(os.path.join(SWAG, d))
                          and not d.startswith('.'))
    for d in dirs:
        for f in sorted(os.listdir(os.path.join(SWAG, d))):
            if f.lower().endswith('.pas'):
                yield d + '/' + f


def text(rel):
    s = open(os.path.join(SWAG, rel), 'rb').read()
    i = s.find(b'\x1a')                 # DOS end of file
    return s if i < 0 else s[:i]


START = re.compile(rb'(?i)(program|unit|uses|const|var|type|procedure|'
                   rb'function|label|begin|\{\$)\b')


def cuts(src):
    """the offsets just past each "end." outside comments and strings"""
    i, n, out = 0, len(src), []
    while i < n:
        c = src[i:i + 1]
        if c == b'{':
            j = src.find(b'}', i)
            i = n if j < 0 else j + 1
        elif src[i:i + 2] == b'(*':
            j = src.find(b'*)', i + 2)
            i = n if j < 0 else j + 2
        elif c == b"'":
            j = src.find(b"'", i + 1)
            nl = src.find(b'\n', i + 1)
            i = n if j < 0 else (j + 1 if nl < 0 or j < nl else nl)
        elif (src[i:i + 3].lower() == b'end' and
              (i == 0 or not src[i - 1:i].isalnum() and
               src[i - 1:i] != b'_')):
            j = i + 3
            while j < n and src[j:j + 1] in b' \t\r\n':
                j += 1
            if src[j:j + 1] == b'.' and src[j + 1:j + 2] != b'.':
                out.append(j + 1)
                i = j + 1
            else:
                i += 3
        elif c.isalnum() or c == b'_':
            while i < n and (src[i:i + 1].isalnum() or src[i:i + 1] == b'_'):
                i += 1
        else:
            i += 1
    return out


def parts(src):
    """(name, text) for each program or unit, in order"""
    res, prev, k = [], 0, 0
    for c in cuts(src):
        piece = src[prev:c]
        prev = c
        # from the first line that starts like Pascal (comments kept
        # when they come first)
        lines = piece.split(b'\n')
        for a, l in enumerate(lines):
            t = l.lstrip()
            if START.match(t) or t.startswith(b'{') or t.startswith(b'(*'):
                break
        else:
            continue
        piece = b'\n'.join(lines[a:])
        # the headers looked for with comments blanked: a message often
        # shows its demo program inside one
        bare = re.sub(rb'\{[^}]*\}|\(\*.*?\*\)',
                      lambda c: re.sub(rb'[^\n]', b' ', c.group(0)), piece,
                      flags=re.S)
        m = re.search(rb'(?im)^\s*unit\s+(\w+)\s*;', bare)
        if m and not re.search(rb'(?im)^\s*program\s', bare[:m.start()]):
            name = m.group(1).decode().upper()[:8]
        else:
            k += 1
            name = 'P%d' % k
        res.append((name, piece + b'\r\n'))
    return res


def split():
    root = os.path.join(OUT, 'split')
    if os.path.isdir(root):
        shutil.rmtree(root)
    total = 0
    for rel in files([]):
        g = rel[:-4].replace('/', '-')
        ps = parts(text(rel))
        if not ps:
            continue
        os.makedirs(os.path.join(root, g))
        names = []
        for name, t in ps:
            if name in names:          # the same unit twice: the first
                continue
            names.append(name)
            open(os.path.join(root, g, name + '.PAS'), 'wb').write(t)
        open(os.path.join(root, g, 'PARTS'), 'w').write(' '.join(names))
        total += len(names)
    print('split: %d parts in %d groups' % (total, len(os.listdir(root))))


def groups(dirs):
    root = os.path.join(OUT, 'split')
    for g in sorted(os.listdir(root)):
        if not dirs or g.split('-')[0] in dirs:
            yield g, open(os.path.join(root, g, 'PARTS')).read().split()


def fresh(work, g, tp):
    for f in os.listdir(work):
        if tp and f in ('TPC.EXE', 'TURBO.TPL'):
            continue
        os.remove(os.path.join(work, f))
    src = os.path.join(OUT, 'split', g)
    for f in os.listdir(src):
        shutil.copy(os.path.join(src, f), work)


def tp_group(g, names, work):
    fresh(work, g, True)
    res = []
    for name in names:
        rel = g + '/' + name
        try:
            r = subprocess.run([DM, '-V', 'TPC.EXE', '/M', name + '.PAS'],
                               cwd=work, capture_output=True, timeout=60)
            out = r.stdout.decode('latin-1')
        except subprocess.TimeoutExpired:
            res.append({'file': rel, 'tp': 'timeout'})
            continue
        m = re.search(r'(\w+\.PAS)\((\d+)\): Error (\d+): ([^.\r\n]*)', out)
        if m:
            res.append({'file': rel, 'tp': 'error', 'in': m.group(1),
                        'line': int(m.group(2)), 'code': int(m.group(3)),
                        'msg': m.group(4).strip()})
        elif 'lines,' in out:
            res.append({'file': rel, 'tp': 'ok',
                        'kind': 'program' if name[0] == 'P' and
                        name[1:].isdigit() else 'unit'})
        else:
            res.append({'file': rel, 'tp': 'other', 'msg': out[-200:]})
    return res


def fpc_group(g, names, work):
    """FPC in TP mode, compiling only (-s: no assembler, no linker);
    units found beside the parts"""
    fresh(work, g, False)
    for f in os.listdir(work):              # FPC looks for unit.pas
        if f.endswith('.PAS'):
            os.rename(os.path.join(work, f),
                      os.path.join(work, f[:-4].lower() + '.pas'))
    res = []
    for name in names:
        rel = g + '/' + name
        try:
            r = subprocess.run(['fpc', '-Mtp', '-s', '-vq0', '-Fu.',
                                name.lower() + '.pas'], cwd=work,
                               capture_output=True, timeout=120)
            out = (r.stdout + r.stderr).decode('latin-1')
        except subprocess.TimeoutExpired:
            res.append({'file': rel, 'fpc': 'timeout'})
            continue
        if r.returncode == 0:
            res.append({'file': rel, 'fpc': 'ok'})
        else:
            m = re.search(r'(Error|Fatal): (.*)', out)
            res.append({'file': rel, 'fpc': 'error',
                        'msg': m.group(2)[:200] if m else out[-200:]})
    return res


def p7_group(g, names, work):
    fresh(work, g, False)
    env = dict(os.environ, P7=os.environ.get('P7', P7 + '/out/p7'))
    res = []
    for name in names:
        rel = g + '/' + name
        try:
            unit = not (name[0] == 'P' and name[1:].isdigit())
            r = subprocess.run([P7 + '/compile.sh', '--tp'] +
                               (['-c'] if unit else []) +
                               [name + '.PAS',
                                name + ('.s32o' if unit else '.s32x')],
                               cwd=work, env=env,
                               capture_output=True, timeout=120)
            out = (r.stdout + r.stderr).decode('latin-1')
        except subprocess.TimeoutExpired:
            res.append({'file': rel, 'p7': 'timeout'})
            continue
        if r.returncode == 0:
            res.append({'file': rel, 'p7': 'ok'})
        else:
            res.append({'file': rel, 'p7': 'error',
                        'msg': out.strip()[-300:]})
    return res


def sweep(kind, dirs):
    os.makedirs(OUT, exist_ok=True)
    fs = list(groups(dirs))
    works = []
    for i in range(JOBS):
        w = tempfile.mkdtemp(prefix='swag%d.' % i)
        if kind == 'tp':
            shutil.copy(TP55 + '/TPC.EXE', w)
            shutil.copy(TP55 + '/TURBO.TPL', w)
        works.append(w)
    one = {'tp': tp_group, 'p7': p7_group, 'fpc': fpc_group}[kind]
    def job(i):
        return [r for k in range(i, len(fs), JOBS)
                for r in one(fs[k][0], fs[k][1], works[i])]
    with ThreadPoolExecutor(JOBS) as ex:
        res = [r for rs in ex.map(job, range(JOBS)) for r in rs]
    res.sort(key=lambda r: r['file'])
    with open(os.path.join(OUT, kind + '.jsonl'), 'w') as f:
        for r in res:
            f.write(json.dumps(r) + '\n')
    for w in works:
        shutil.rmtree(w)
    from collections import Counter
    print(kind, Counter(r[kind] for r in res))


VERDICTS = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                        'verdicts.txt')
# p7's refusal of the PC's own (docs/plans/swag.md, S2): a part refused
# so, or through a unit refused so, is classed pc
PCMSG = "the PC's, not supported here"
# what looks like the PC in a part's text: a cross-check on the classing
# (report names the parts it finds that p7 refuses for something else)
X86 = re.compile(r'\binline\s*\(|;\s*interrupt\s*;|absolute\s+\$?\w+\s*:|'
                 r'\b(mem|memw|meml|port|portw)\s*\[|'
                 r'\b(seg|ofs|dseg|cseg|sseg|sptr|ptr)\s*\(|'
                 r'\b(dseg|cseg|sseg)\b|'
                 r'\b(intr|msdos|getintvec|setintvec|keep)\s*\(')


def x86(f):
    s = open(os.path.join(OUT, 'split', f + '.PAS'), 'rb').read()
    s = re.sub(r'\{[^}]*\}|\(\*.*?\*\)', '', s.decode('latin-1'),
               flags=re.S).lower()
    return bool(X86.search(s))


def verdicts():
    """part -> (tp, fpc, p7, class) from this sweep: the oracle is TP
    5.5 where it takes the part, else FPC -Mtp (TP 6 and 7, S4)"""
    tp, p7 = load('tp'), load('p7')
    fp = load('fpc') if os.path.exists(os.path.join(OUT, 'fpc.jsonl')) \
        else {}
    v = {}
    for f in tp:
        t = 'ok' if tp[f]['tp'] == 'ok' else 'no'
        b = 'ok' if fp.get(f, {}).get('fpc') == 'ok' else 'no'
        q = 'ok' if p7.get(f, {}).get('p7') == 'ok' else 'no'
        oracle = t == 'ok' or b == 'ok'
        if oracle and q == 'no':
            c = 'pc' if PCMSG in p7[f].get('msg', '') else 'gap'
        elif not oracle and q == 'ok':
            c = 'extra'
        else:
            c = '-'
        v[f] = (t, b, q, c)
    return v


def check(update):
    if not os.path.isdir(os.path.join(OUT, 'split')):
        split()
    if not os.path.exists(os.path.join(OUT, 'tp.jsonl')):
        sweep('tp', [])
    if not os.path.exists(os.path.join(OUT, 'fpc.jsonl')):
        sweep('fpc', [])
    sweep('p7', [])
    v = verdicts()
    old = {}
    if os.path.exists(VERDICTS):
        for l in open(VERDICTS):
            if l.startswith('#') or not l.strip():
                continue
            w = l.split()
            if len(w) == 4:                   # before FPC's column
                w = [w[0], w[1], 'no', w[2], w[3]]
            old[w[0]] = tuple(w[1:])
    ok = lambda x: x[0] == 'ok' or x[1] == 'ok'
    worse = [f for f in v if f in old and old[f][2] == 'ok' and
             v[f][2] == 'no' and ok(v[f])]
    better = [f for f in v if f in old and old[f][2] == 'no' and
              v[f][2] == 'ok' and ok(v[f])]
    extra = [f for f in v if v[f][3] == 'extra' and
             (f not in old or old[f][3] != 'extra')]
    from collections import Counter
    for name, sel in (('TP 5.5', lambda x: x[0] == 'ok'),
                      ('FPC -Mtp alone (TP 6, 7)',
                       lambda x: x[0] != 'ok' and x[1] == 'ok')):
        part = [x for x in v.values() if sel(x)]
        c = Counter(x[3] for x in part)
        print('swag: %s takes %d parts; p7 takes %d; refused: %d the '
              'PC\'s, %d gaps' % (name, len(part),
                                  sum(x[2] == 'ok' for x in part),
                                  c['pc'], c['gap']))
    for f in worse:
        print('WORSE  ' + f)
    for f in better:
        print('better ' + f)
    for f in extra:
        print('extra  %s (TP refuses it)' % f)
    if update:
        with open(VERDICTS, 'w') as o:
            o.write('# swag.py check: part, TP 5.5, FPC -Mtp, p7, class '
                    '(pc: refused as the PC\'s;\n# gap: TP or FPC takes '
                    'it, p7 should; extra: p7 takes what both refuse)\n')
            for f in sorted(v):
                o.write('%s %s %s %s %s\n' % ((f,) + v[f]))
        print('swag: verdicts recorded')
    elif worse:
        sys.exit(1)


ENGINE = os.environ.get('ENGINE', os.path.dirname(P7) +
                        '/tools/dbt/slow32-dbt')
RUNLIMIT = int(os.environ.get('RUNLIMIT', '10'))
RTERR = re.compile(r'(Runtime error [0-9]+) at [^.]*\.')


def usescrt(work, name, seen=None):
    """whether a part, or a unit it uses from its group, uses Crt"""
    seen = seen or set()
    if name in seen:
        return False
    seen.add(name)
    try:
        s = open(os.path.join(work, name + '.PAS'), 'rb').read()
    except OSError:
        return False
    s = re.sub(rb'\{[^}]*\}|\(\*.*?\*\)', b' ', s, flags=re.S).lower()
    for m in re.finditer(rb'\buses\b([^;]*);', s):
        for u in re.findall(rb'\w+', m.group(1)):
            u = u.decode()
            if u == 'crt' or usescrt(work, u.upper()[:8], seen):
                return True
    return False


FLOOD = 1 << 20          # more output than this: stopped, 'flood'


# CP437 as dos-monster prints it: its glyphs in UTF-8, the control
# codes' among them (ESC as a left arrow).  Back to DOS's bytes.
_GLYPHS = ('\u263a\u263b\u2665\u2666\u2663\u2660\u2022\u25d8\u25cb'
           '\u25d9\u2642\u2640\u266a\u266b\u263c\u25ba\u25c4\u2195'
           '\u203c\u00b6\u00a7\u25ac\u21a8\u2191\u2193\u2192\u2190'
           '\u221f\u2194\u25b2\u25bc')
DOSBYTE = {c: i + 1 for i, c in enumerate(_GLYPHS)}
DOSBYTE['\u2302'] = 0x7f
for _b in range(128, 256):
    DOSBYTE.setdefault(bytes([_b]).decode('cp437'), _b)


def dosbytes(b):
    """dos-monster's output (UTF-8 glyphs) as the bytes DOS wrote"""
    return bytes(DOSBYTE.get(c, ord(c) & 0xff)
                 for c in b.decode('utf-8', 'replace'))


CLOCK = re.compile(rb'\b(randomize|gettime|getdate|getftime|packtime)\b')


def readsclock(work):
    """whether the group's text reads the clock (Randomize among them):
    its output is the moment's, not the program's"""
    for f in os.listdir(work):
        if f.upper().endswith('.PAS'):
            s = open(os.path.join(work, f), 'rb').read()
            s = re.sub(rb'\{[^}]*\}|\(\*.*?\*\)', b' ', s,
                       flags=re.S).lower()
            if CLOCK.search(s):
                return True
    return False


def timed(cmd, cwd, limit, err=None, flood=FLOOD):
    """(status, stdout bytes): status 'timeout' past the time limit,
    'flood' past FLOOD bytes (a loop at the end of its empty input)"""
    import select, time
    if os.environ.get('SWAGTRACE'):
        print('  run', cwd, ' '.join(cmd), file=sys.stderr, flush=True)
    pr = subprocess.Popen(cmd, cwd=cwd, stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE,
                          stderr=open(err, 'wb') if err else
                          subprocess.DEVNULL)
    out, end, st = [], time.time() + limit, None
    n = 0
    fd = pr.stdout.fileno()
    while True:
        left = end - time.time()
        if left <= 0:
            st = 'timeout'
            break
        r, _, _ = select.select([fd], [], [], min(left, 0.5))
        if r:
            b = os.read(fd, 65536)
            if not b:
                break
            out.append(b)
            n += len(b)
            if n > flood:
                st = 'flood'
                break
    if st:
        pr.kill()
    pr.stdout.close()
    rc = pr.wait()
    return (st or rc), b''.join(out)[:flood]


def run_group(g, names, work):
    tpw, p7w = work + '/tp', work + '/p7'
    for w in (tpw, p7w):
        if os.path.isdir(w):
            shutil.rmtree(w)
        shutil.copytree(os.path.join(OUT, 'split', g), w)
    shutil.copy(TP55 + '/TPC.EXE', tpw)
    shutil.copy(TP55 + '/TURBO.TPL', tpw)
    env = dict(os.environ, P7=os.environ.get('P7', P7 + '/out/p7'))
    res = []
    for name in names:
        rel = g + '/' + name
        if os.environ.get('SWAGTRACE'):
            print('part', rel, file=sys.stderr, flush=True)
        crt = usescrt(tpw, name)
        r = subprocess.run([DM, '-V', 'TPC.EXE', '/M', name + '.PAS'],
                           cwd=tpw, capture_output=True, timeout=60)
        if not os.path.exists(os.path.join(tpw, name + '.EXE')):
            res.append({'file': rel, 'run': 'tp-nocompile'})
            continue
        r = subprocess.run([P7 + '/compile.sh', '--tp', name + '.PAS',
                            name + '.s32x'], cwd=p7w, env=env,
                           capture_output=True, timeout=120)
        if r.returncode != 0:
            res.append({'file': rel, 'run': 'p7-nocompile'})
            continue
        errf = os.path.join(work, 'tperr.txt')
        def tprun():
            if crt:
                scr = os.path.join(tpw, 'screen.txt')
                if os.path.exists(scr):
                    os.remove(scr)
                st, _ = timed([DM, '-j', '-m', '486', '-D', 'screen.txt',
                               name + '.EXE'], tpw, RUNLIMIT, errf)
                return st, (open(scr, 'rb').read()
                            if os.path.exists(scr) else b'')
            return timed([DM, '-j', '-m', '486', name + '.EXE'], tpw,
                         RUNLIMIT, errf)
        ts, to = tprun()
        # dos-monster stops a program waiting for a key after its input
        # is gone; under DOS it would wait (or, at NUL's end, loop): such
        # a program needs input and is not compared here
        if b'input exhausted' in open(errf, 'rb').read():
            res.append({'file': rel, 'run': 'input', 'crt': crt})
            continue
        # twice: a program whose own two runs differ (the clock, a seed
        # from it) is no question for p7
        nondet = False
        if ts not in ('timeout', 'flood'):
            ts2, to2 = tprun()
            nondet = (ts2, to2) != (ts, to)
        os.environ['P7DELAY'] = '0'      # Crt's Delay: no waiting
        # a Crt program's screen is played from all it sent, much of it
        # cursor moves
        ps, po = timed([ENGINE, name + '.s32x'], p7w, RUNLIMIT,
                       flood=16 * FLOOD if crt else FLOOD)
        if crt and ps not in ('timeout', 'flood'):
            # its screen: each byte a character, written in UTF-8
            po = subprocess.run([sys.executable, os.path.join(
                P7, 'tests', 'ansiscreen.py')], input=po,
                capture_output=True).stdout
            po = bytes(ord(c) & 0xff for c in po.decode('utf-8'))
        to = dosbytes(to)
        po = po.replace(b'\0', b' ')      # DOS shows a NUL as a blank
        to = RTERR.sub(r'\1.', to.decode('latin-1')).replace('\r\n', '\n')
        po = RTERR.sub(r'\1.', po.decode('latin-1')).replace('\r\n', '\n')
        keep = os.path.join(OUT, 'run', g)
        os.makedirs(keep, exist_ok=True)
        open(os.path.join(keep, name + '.tp'), 'w').write(to)
        open(os.path.join(keep, name + '.p7'), 'w').write(po)
        bad = ('timeout', 'flood')
        if ts in bad and ps in bad:
            v = 'both-' + ts if ts == ps else 'both-stopped'
        elif ts in bad:
            v = 'tp-' + ts
        elif ps in bad:
            v = 'p7-' + ps
        elif nondet:
            v = 'nondet'
        elif readsclock(tpw):
            # its output is the moment's: the same or not by chance
            v = 'clock'
        elif ps == 204 and ts != 204:
            # p7 checks a nil dereference; TP reads and writes at DS:0
            v = 'nil'
        elif to == po and ts == ps:
            v = 'same'
        elif to == po:
            v = 'status'
        else:
            v = 'differ'
        res.append({'file': rel, 'run': v, 'crt': crt,
                    'tpst': ts, 'p7st': ps})
    return res


def runall(dirs):
    tp, p7 = load('tp'), load('p7')
    todo = {}
    for f in tp:
        if tp[f]['tp'] == 'ok' and tp[f].get('kind') == 'program' and \
           p7.get(f, {}).get('p7') == 'ok':
            g, n = f.split('/')
            if not dirs or g.split('-')[0] in dirs:
                todo.setdefault(g, []).append(n)
    gs = sorted(todo)
    works = [tempfile.mkdtemp(prefix='swagrun%d.' % i) for i in range(JOBS)]
    def job(i):
        return [r for k in range(i, len(gs), JOBS)
                for r in run_group(gs[k], todo[gs[k]], works[i])]
    with ThreadPoolExecutor(JOBS) as ex:
        res = [r for rs in ex.map(job, range(JOBS)) for r in rs]
    for w in works:
        shutil.rmtree(w)
    res.sort(key=lambda r: r['file'])
    with open(os.path.join(OUT, 'run.jsonl'), 'w') as f:
        for r in res:
            f.write(json.dumps(r) + '\n')
    from collections import Counter
    print('run', Counter(r['run'] for r in res))


RUNVERDICTS = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                           'run-verdicts.txt')


def runcheck(update):
    runall([])
    now = {r['file']: r['run'] for r in
           (json.loads(l) for l in open(os.path.join(OUT, 'run.jsonl')))}
    old = {}
    if os.path.exists(RUNVERDICTS):
        for l in open(RUNVERDICTS):
            if l.strip() and not l.startswith('#'):
                f, v = l.split()
                old[f] = v
    worse = [f for f in old if old[f] == 'same' and now.get(f) != 'same']
    better = [f for f in now if now[f] == 'same' and old.get(f) != 'same']
    for f in worse:
        print('WORSE  %s: %s' % (f, now.get(f, 'not run')))
    for f in better:
        print('better %s (was %s)' % (f, old.get(f, 'not run')))
    if update:
        with open(RUNVERDICTS, 'w') as o:
            o.write('# swag.py runcheck: each program both compilers take, '
                    'run with no input;\n# same: p7 printed what TP '
                    'printed (docs/plans/swag.md, S3, the rest)\n')
            for f in sorted(now):
                o.write('%s %s\n' % (f, now[f]))
        print('swag: run verdicts recorded')
    elif worse:
        sys.exit(1)


def run4_group(g, names, work):
    fpw, p7w = work + '/fpc', work + '/p7'
    for w in (fpw, p7w):
        if os.path.isdir(w):
            shutil.rmtree(w)
        shutil.copytree(os.path.join(OUT, 'split', g), w)
    for f in os.listdir(fpw):
        if f.endswith('.PAS'):
            os.rename(os.path.join(fpw, f),
                      os.path.join(fpw, f[:-4].lower() + '.pas'))
    env = dict(os.environ, P7=os.environ.get('P7', P7 + '/out/p7'),
               P7DELAY='0')
    res = []
    for name in names:
        rel = g + '/' + name
        crt = usescrt(p7w, name)
        r = subprocess.run(['fpc', '-Mtp', '-vq0', '-Fu.',
                            name.lower() + '.pas', '-oprog'], cwd=fpw,
                           capture_output=True, timeout=120)
        if r.returncode != 0:
            res.append({'file': rel, 'run': 'fpc-nobuild'})
            continue
        r = subprocess.run([P7 + '/compile.sh', '--tp', name + '.PAS',
                            name + '.s32x'], cwd=p7w, env=env,
                           capture_output=True, timeout=120)
        if r.returncode != 0:
            res.append({'file': rel, 'run': 'p7-nocompile'})
            continue
        lim = 16 * FLOOD if crt else FLOOD
        fs, fo = timed(['./prog'], fpw, RUNLIMIT, flood=lim)
        os.environ['P7DELAY'] = '0'
        ps, po = timed([ENGINE, name + '.s32x'], p7w, RUNLIMIT, flood=lim)
        if crt:
            play = lambda b: subprocess.run(
                [sys.executable, os.path.join(P7, 'tests', 'ansiscreen.py')],
                input=b, capture_output=True).stdout
            if fs not in ('timeout', 'flood'):
                fo = play(fo)
            if ps not in ('timeout', 'flood'):
                po = play(po)
        fo = fo.replace(b'\r\n', b'\n')
        po = po.replace(b'\r\n', b'\n')
        # FPC writes its run-time error to stderr: p7's line goes when
        # both programs stop with one
        if fs not in ('timeout', 'flood', 0) and \
           ps not in ('timeout', 'flood', 0):
            po = re.sub(rb'Runtime error \d+ at line \d+\.\n?', b'', po)
        keep = os.path.join(OUT, 'run4', g)
        os.makedirs(keep, exist_ok=True)
        open(os.path.join(keep, name + '.fpc'), 'wb').write(fo)
        open(os.path.join(keep, name + '.p7'), 'wb').write(po)
        bad = ('timeout', 'flood')
        if fs in bad and ps in bad:
            v = 'both-stopped'
        elif fs in bad:
            v = 'fpc-' + fs
        elif ps in bad:
            v = 'p7-' + ps
        elif readsclock(p7w):
            v = 'clock'
        elif fo == po and fs == ps:
            v = 'same'
        elif fo == po:
            v = 'status'
        elif crt:
            # FPC's Crt with no terminal places and scrolls as TP's does
            # not: no oracle for a screen
            v = 'crt'
        elif realonly(fo, po):
            v = 'real'                  # FPC writes reals its own way
        else:
            v = 'differ'
        res.append({'file': rel, 'run': v, 'crt': crt, 'fpcst': fs,
                    'p7st': ps})
    return res


REALTOK = re.compile(rb'-?\d+\.\d+(E[-+]\d+)?')


def realonly(a, b):
    """whether outputs a and b differ only in how their reals are
    written"""
    la, lb = a.split(b'\n'), b.split(b'\n')
    if len(la) != len(lb):
        return False
    for x, y in zip(la, lb):
        if x != y and (REALTOK.sub(b'R', x).split() !=
                       REALTOK.sub(b'R', y).split()):
            return False
    return True


def run4():
    tp, fp, p7 = load('tp'), load('fpc'), load('p7')
    todo = {}
    for f in fp:
        if tp[f]['tp'] != 'ok' and fp[f]['fpc'] == 'ok' and \
           p7.get(f, {}).get('p7') == 'ok':
            g, n = f.split('/')
            if n[0] == 'P' and n[1:].isdigit():
                todo.setdefault(g, []).append(n)
    gs = sorted(todo)
    works = [tempfile.mkdtemp(prefix='swagrun4%d.' % i)
             for i in range(JOBS)]
    def job(i):
        return [r for k in range(i, len(gs), JOBS)
                for r in run4_group(gs[k], todo[gs[k]], works[i])]
    with ThreadPoolExecutor(JOBS) as ex:
        res = [r for rs in ex.map(job, range(JOBS)) for r in rs]
    for w in works:
        shutil.rmtree(w)
    res.sort(key=lambda r: r['file'])
    with open(os.path.join(OUT, 'run4.jsonl'), 'w') as f:
        for r in res:
            f.write(json.dumps(r) + '\n')
    from collections import Counter
    print('run4', Counter(r['run'] for r in res))


def runreport(n):
    from collections import defaultdict
    rs = [json.loads(l) for l in open(os.path.join(OUT, 'run.jsonl'))]
    by = defaultdict(list)
    for r in rs:
        by[r['run']].append(r)
    for k in sorted(by, key=lambda k: -len(by[k])):
        print('%4d %s' % (len(by[k]), k))
        if k != 'same':
            for r in by[k][:n]:
                print('       %s%s' % (r['file'], ' (crt)' if r.get('crt')
                                       else ''))


def load(kind):
    return {r['file']: r for r in
            (json.loads(l) for l in open(os.path.join(OUT, kind + '.jsonl')))}


def report(n):
    from collections import Counter
    tp, p7 = load('tp'), load('p7')
    ok = [f for f in tp if tp[f]['tp'] == 'ok']
    good = [f for f in ok if p7[f]['p7'] == 'ok']
    print('TP 5.5 takes %d; p7 takes %d of them; p7 takes %d TP refuses'
          % (len(ok), len(good),
             sum(p7[f]['p7'] == 'ok' and tp[f]['tp'] != 'ok' for f in tp)))
    c, ex = Counter(), {}
    for f in ok:
        if p7[f]['p7'] != 'ok':
            m = p7[f]['msg'].splitlines()
            k = re.sub(r'line \d+', 'line N', m[-1] if m else '')
            k = re.sub(r'unresolved: .*|\d+ unresolved symbols', 'unresolved', k)
            c[k] += 1
            ex.setdefault(k, []).append(f)
    for k, v in c.most_common(n):
        print('%4d  %s   e.g. %s' % (v, k[:70], ' '.join(ex[k][:3])))
    odd = [f for f in ok if p7[f]['p7'] != 'ok' and
           PCMSG not in p7[f]['msg'] and x86(f)]
    print('%d parts look like the PC but are refused for something '
          'else first:' % len(odd))
    for f in odd[:n]:
        print('      %s  %s' % (f, p7[f]['msg'].splitlines()[-1][:60]))


if __name__ == '__main__':
    if len(sys.argv) > 1 and sys.argv[1] == 'run':
        runall(sys.argv[2:])
        sys.exit(0)
    if len(sys.argv) > 1 and sys.argv[1] == 'run4':
        run4()
        sys.exit(0)
    if len(sys.argv) > 1 and sys.argv[1] == 'runcheck':
        runcheck('--update' in sys.argv)
        sys.exit(0)
    if len(sys.argv) > 1 and sys.argv[1] == 'runreport':
        runreport(int(sys.argv[2]) if len(sys.argv) > 2 else 10)
        sys.exit(0)
    if len(sys.argv) > 1 and sys.argv[1] == 'check':
        check('--update' in sys.argv)
        sys.exit(0)
    if len(sys.argv) > 1 and sys.argv[1] == 'report':
        report(int(sys.argv[2]) if len(sys.argv) > 2 else 40)
        sys.exit(0)
    if len(sys.argv) < 2:
        sys.exit(__doc__)
    if sys.argv[1] == 'split':
        split()
    elif sys.argv[1] in ('tp', 'p7', 'fpc'):
        sweep(sys.argv[1], sys.argv[2:])
    else:
        sys.exit(__doc__)
