#!/usr/bin/env python3
"""SWAG, the 1997 Turbo Pascal archive, as a corpus for p7's Turbo mode.

  swag.py split          cut each file into its programs and units
  swag.py tp [DIR...]    compile each part with TP 5.5 (dos-monster)
  swag.py p7 [DIR...]    compile each part with p7 --tp
  swag.py report [N]     the two side by side, p7's N commonest refusals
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
        m = re.search(rb'(?im)^\s*unit\s+(\w+)\s*;', piece)
        if m and not re.search(rb'(?im)^\s*program\s', piece[:m.start()]):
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
    one = tp_group if kind == 'tp' else p7_group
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
    """part -> (tp, p7, class) from this sweep"""
    tp, p7 = load('tp'), load('p7')
    v = {}
    for f in tp:
        t = 'ok' if tp[f]['tp'] == 'ok' else 'no'
        q = 'ok' if p7.get(f, {}).get('p7') == 'ok' else 'no'
        if t == 'ok' and q == 'no':
            c = 'pc' if PCMSG in p7[f].get('msg', '') else 'gap'
        elif t == 'no' and q == 'ok':
            c = 'extra'
        else:
            c = '-'
        v[f] = (t, q, c)
    return v


def check(update):
    if not os.path.isdir(os.path.join(OUT, 'split')):
        split()
    if not os.path.exists(os.path.join(OUT, 'tp.jsonl')):
        sweep('tp', [])
    sweep('p7', [])
    v = verdicts()
    old = {}
    if os.path.exists(VERDICTS):
        for l in open(VERDICTS):
            if l.startswith('#') or not l.strip():
                continue
            f, t, q, c = l.split()
            old[f] = (t, q, c)
    worse = [f for f in v if f in old and old[f][1] == 'ok' and
             v[f][1] == 'no' and v[f][0] == 'ok']
    better = [f for f in v if f in old and old[f][1] == 'no' and
              v[f][1] == 'ok' and v[f][0] == 'ok']
    extra = [f for f in v if v[f][2] == 'extra' and
             (f not in old or old[f][2] != 'extra')]
    from collections import Counter
    c = Counter(x[2] for x in v.values() if x[0] == 'ok')
    print('swag: TP takes %d parts; p7 takes %d; refused: %d the PC\'s, '
          '%d gaps' % (sum(x[0] == 'ok' for x in v.values()),
                       sum(x[0] == 'ok' and x[1] == 'ok'
                           for x in v.values()), c['pc'], c['gap']))
    for f in worse:
        print('WORSE  ' + f)
    for f in better:
        print('better ' + f)
    for f in extra:
        print('extra  %s (TP refuses it)' % f)
    if update:
        with open(VERDICTS, 'w') as o:
            o.write('# swag.py check: part, TP 5.5, p7, class (pc: '
                    'refused as the PC\'s;\n# gap: TP takes it, p7 '
                    'should; extra: p7 takes what TP refuses)\n')
            for f in sorted(v):
                o.write('%s %s %s %s\n' % ((f,) + v[f]))
        print('swag: verdicts recorded')
    elif worse:
        sys.exit(1)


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
    elif sys.argv[1] in ('tp', 'p7'):
        sweep(sys.argv[1], sys.argv[2:])
    else:
        sys.exit(__doc__)
