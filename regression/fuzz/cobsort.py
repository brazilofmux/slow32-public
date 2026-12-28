#!/usr/bin/env python3
"""cobsort.py -- random COBOL SORT and MERGE programs, each with one answer.

Each seed makes a record of random fields -- text, group, display, packed,
binary and floating-point -- a few hundred records of it in up to three
files (sequential, line sequential, relative, indexed; of one length, of
several, or varying), and some SORT and MERGE statements over them: one to
four keys, ASCENDING and DESCENDING, COLLATING SEQUENCE, USING or an INPUT
PROCEDURE that leaves records out, GIVING one or two files or an OUTPUT
PROCEDURE with RETURN INTO that may stop early.  With -std=2002, tables too.
The runtime's sort memory is as small as 4 KB for some, so that they spill
and merge their runs.  The answer comes from a model written from ISO/IEC
1989:2023 14.9.24, 14.9.32, 14.9.34 and 14.9.40, not from libcob.

Records of equal keys: the text leaves their order open without DUPLICATES
IN ORDER (14.9.40.4 rule 4); here they always keep it (cobol/docs/dialect.md),
and so does the model.

  cobsort.py run [-n N] [-s FIRST] [-j JOBS] [--emu EMULATOR]
  cobsort.py show SEED           the program, its data, and what it must print
  cobsort.py reduce SEED [-o F]  the fewest records and statements that fail
"""
import argparse, concurrent.futures as cf, copy, os, random, shutil, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
CHARS = 'aAbBzZ09 -.'
ALPHABETS = {                                   # name: (SPECIAL-NAMES text, the ordinal position of a character)
    'ebc': ('ebcdic', lambda c: c.encode('cp037')[0]),
    'asc': ('standard-1', ord),
    'own': ('"b" "a" "9" thru "0" "Z"', None),
}
OWN = 'ba9876543210Z'
ALPHABETS['own'] = (ALPHABETS['own'][0], lambda c: OWN.index(c) if c in OWN else len(OWN) + ord(c))

# a numeric field: its description, digits before the point, digits after, signed
NUM = {
    'd': ('pic 9(4)', 4, 0, 0), 'sd': ('pic s9(4)', 4, 0, 1), 'dv': ('pic s9(3)v99', 3, 2, 1),
    'sl': ('pic s9(4) sign leading separate', 4, 0, 1), 'st': ('pic s9(3)v9 sign trailing separate', 3, 1, 1), 'ld': ('pic s9(4) sign leading', 4, 0, 1),
    'b2': ('pic s9(4) comp', 4, 0, 1), 'b4': ('pic s9(7)v99 comp', 6, 2, 1), 'b8': ('pic s9(12) comp', 6, 0, 1), 'u2': ('pic 9(4) comp', 4, 0, 0),
    'c5': ('pic s9(9) comp-5', 6, 0, 1), 'cu': ('pic 9(4) comp-5', 4, 0, 0), 'p3': ('pic s9(5) comp-3', 5, 0, 1), 'pv': ('pic s9(4)v99 comp-3', 4, 2, 1), 'pu': ('pic 9(4) comp-3', 4, 0, 0),
    'f1': ('comp-1', 3, 0, 1), 'f2': ('comp-2', 5, 0, 1),
}
TEXTUAL = ('x', 'g', 'd', 'sl', 'st')           # what a line sequential file can hold


class File:
    def __init__(self, name, org, pay, vary): self.name, self.org, self.pay, self.vary = name, org, pay, vary    # pay: its last field's length


class Prog:
    def __init__(self, seed):
        r = self.rng = random.Random(seed)
        self.y2002 = r.random() < .3
        text = r.random() < .3
        self.fields = [('seq', 'seq', 0)]
        for i in range(r.randint(1, 6)):
            t = r.choice(['x', 'x', 'g'] + [k for k in NUM if not text or k in TEXTUAL])
            self.fields.append(('k%d' % i, t, r.choice([1, 2, 3, 5, 9]) if t == 'x' else 0))
        r.shuffle(self.fields)
        self.vary = r.random() < .35
        self.pay = r.choice([4, 8, 20, 60])
        self.files = []
        for i in range(r.choice([1, 2, 3])): self.files.append(self.make_file('f%d' % i, text))
        self.data = self.make_data()
        self.steps = []
        for i in range(r.choice([1, 2, 3, 4])): self.make_step(i, text)
        self.memory = r.choice(['', '', '4096', '4096', '16K'])
        self.fan = r.choice(['', '2', '3'])

    def make_file(self, name, text, giving=False, idx=False):
        r = self.rng
        org = r.choice(['seq', 'seq', 'seq', 'rel'] + ['line'] * (3 if text and not self.vary else 0) + ([] if giving and not idx else ['idx']))
        if giving: return File(name, org, self.pay if self.vary else self.pay + r.choice([0, 0, 5]), self.vary)
        vary = self.vary and r.random() < .7
        return File(name, org, self.pay if vary else r.choice([self.pay, self.pay, max(1, self.pay // 2)]), vary)

    def value(self, f):
        r = self.rng
        name, t, n = f
        if t == 'x': return ''.join(r.choice(CHARS) for _ in range(n)) if r.random() < .6 else r.choice(CHARS) * n
        if t == 'g': return ''.join(r.choice('aAb ') for _ in range(2)) + '%02d' % r.choice([0, 1, 2, 10, 99])
        _, a, b, s = NUM[t]
        v = r.choice([0, 1, 2, 3, 10, r.randint(0, 10 ** (a + b) - 1), r.randint(0, 99), 10 ** (a + b) - 1]) * 10 ** (2 - b)     # in hundredths
        return -v if s and r.random() < .5 else v

    def make_data(self):
        r = self.rng
        n = r.choice([0, 1, 2, 10, 60, 200, 400])
        few = r.random() < .5
        pool = {f[0]: [self.value(f) for _ in range(4)] for f in self.fields if f[1] != 'seq'}
        seqs = r.sample(range(1, 100000), n)
        out = []
        for i in range(n):
            f = r.randrange(len(self.files))
            rec = {x[0]: seqs[i] if x[1] == 'seq' else r.choice(pool[x[0]]) if few or r.random() < .3 else self.value(x) for x in self.fields}
            m = self.files[f].pay
            rec['pay'] = ''.join(r.choice('pqrs') for _ in range(r.randint(1, m) if self.files[f].vary else m))
            out.append((f, rec))
        return out

    def make_keys(self):
        r = self.rng
        names = [f[0] for f in self.fields]
        ks = r.sample(names, min(len(names), r.choice([1, 1, 2, 2, 3, 4])))
        return [(k, r.random() < .65) for k in ks]

    def make_step(self, i, text):
        r = self.rng
        keys, coll = self.make_keys(), r.choice([None, None, None, 'ebc', 'asc', 'own'])
        if self.y2002 and r.random() < .3:
            self.steps.append(dict(op='table', keys=keys, coll=coll, file=r.choice(self.files), n=r.randint(1, 60))); return
        idx = keys[0] == ('seq', True)
        def out():
            L = []
            for j in range(r.choice([1, 1, 2])):
                f = self.make_file('o%d%d' % (i, j), text, True, idx); self.files.append(f); L.append(f)
            return L
        st = dict(op='sort', keys=keys, coll=coll, dup=r.random() < .4, split=r.random() < .4)
        room = [f for f in self.files if f.pay <= self.pay]          # (syntax rule 5)
        if r.random() < .3 and len(room) > 1:                                           # a MERGE, its files put in order first
            src = r.sample(room, r.randint(2, min(3, len(room))))
            parts = []
            for j, f in enumerate(src):
                g = self.make_file('m%d%d' % (i, j), text, True, idx); g.pay = self.pay; self.files.append(g); parts.append(g)
                self.steps.append(dict(st, using=[f], giving=[g], quiet=True))
            st = dict(st, op='merge', using=parts)
        elif r.random() < .6: st['using'] = r.sample(room, r.randint(1, min(3, len(room))))
        else: st['input'], st['leave'], st['from'] = r.sample(room, r.randint(1, min(2, len(room)))), r.choice([0, 2, 3]), r.random() < .5
        if r.random() < .55:
            st['giving'] = out()
            if st['op'] == 'sort' and 'using' in st and r.random() < .15:               # back onto a file it came from
                f = st['using'][0]
                if f.vary == self.vary and f.pay >= self.pay and (f.org != 'idx' or idx): self.files.remove(st['giving'][0]); st['giving'][0] = f
        else: st['stop'], st['into'] = r.choice([0, 0, 0, 1, 7]), r.random() < .5
        self.steps.append(st)

    # -- the program

    def layout(self, p, pay, lv='    05 '):
        L = []
        for name, t, n in self.fields:
            if t == 'seq': L.append(lv + p + name + ' pic 9(5).')
            elif t == 'x': L.append(lv + p + name + ' pic x(%d).' % n)
            elif t == 'g': L += [lv + p + name + '.', '      10 ' + p + name + 'a pic x(2).', '      10 ' + p + name + 'b pic 9(2).']
            else: L.append(lv + p + name + ' ' + NUM[t][0] + '.')
        L.append(lv + p + 'pay pic x(%d).' % pay)
        return L

    def fixed_part(self):
        """the length of a record without its last field"""
        size = {'d': 4, 'sd': 4, 'dv': 5, 'sl': 5, 'st': 5, 'ld': 4, 'b2': 2, 'b4': 4, 'b8': 8, 'u2': 2, 'c5': 4, 'cu': 2, 'p3': 3, 'pv': 4, 'pu': 3, 'f1': 4, 'f2': 8, 'g': 4, 'seq': 5}
        return sum(n if t == 'x' else size[t] for _, t, n in self.fields)

    def source(self):
        L = ['identification division.', 'program-id. srt.', 'environment division.', 'configuration section.', 'special-names.']
        L += ['    alphabet %s is %s' % (k, v[0]) for k, v in ALPHABETS.items()]
        L += ['    .', 'input-output section.', 'file-control.', '    select txt assign to "d.txt" organization line sequential.', '    select sf assign to "sf.tmp".']
        org = {'seq': 'sequential', 'line': 'line sequential', 'rel': 'relative', 'idx': 'indexed access dynamic record key %s-seq'}
        for f in self.files: L.append('    select %s assign to "%s.dat" organization %s.' % (f.name, f.name, org[f.org] % f.name if f.org == 'idx' else org[f.org]))
        L += ['data division.', 'file section.', 'fd txt.', '01 txt-rec pic x(%d).' % (100 + 12 * len(self.fields))]
        F = self.fixed_part()
        for f in self.files:
            L += ['fd %s%s.' % (f.name, ' record varying from %d to %d depending on rl' % (F + 1, F + f.pay) if f.vary else ''), '01 %s-rec.' % f.name] + self.layout(f.name + '-', f.pay)
        L += ['sd sf%s.' % (' record varying from %d to %d depending on rl' % (F + 1, F + self.pay) if self.vary else ''), '01 s-rec.'] + self.layout('s-', self.pay)
        L += ['working-storage section.', '01 w-rec.'] + self.layout('w-', self.pay + 5)
        L += ['01 rl pic 9(4) comp.', '01 done pic 9.', '01 n pic 9(5) comp.', '01 q pic 9(5) comp.', '01 rm pic 9(5) comp.', '01 ed pic -(7)9.99.', '01 nn pic 9(4).', '01 i pic 9(4) comp.',
              '01 t-rec.', '    05 t-file pic 9.', '    05 t-len pic 9(2).']
        for name, t, n in self.fields: L.append('    05 t-%s pic %s.' % (name, 'x(9)' if t in 'xg' else 's9(9)v99 sign leading separate'))
        L += ['    05 t-pay pic x(60).']
        if any(s['op'] == 'table' for s in self.steps): L += ['01 tab.', '  02 tb occurs 1 to 60 times depending on i.'] + self.layout('b-', self.pay + 5)
        L += ['procedure division.', 'main section.', 'm1.']
        ins = [f for f in self.files if f.name[0] == 'f']
        L += ['    open input txt'] + ['    open output %s' % f.name for f in ins]
        L += ['    move 0 to done perform until done = 1 read txt into t-rec at end move 1 to done not at end perform put-it end-read end-perform', '    close txt']
        L += ['    close %s' % f.name for f in ins]
        for i, s in enumerate(self.steps): L += self.statement(i, s)
        L += ['    stop run.', 'put-it.']
        L += ['    move t-%s to w-%s' % (f[0], f[0]) for f in self.fields] + ['    move t-pay to w-pay', '    evaluate t-file']
        for i, f in enumerate(ins):
            L += ['    when %d' % i] + (['        compute rl = %d + t-len' % F] if f.vary else []) + ['        write %s-rec from w-rec' % f.name]
        L += ['    end-evaluate.', 'show-w.']
        L.append('    display w-seq no advancing.')
        for name, t, n in self.fields:
            if t in 'xg': L.append('    display "," w-%s no advancing.' % name)
            elif t != 'seq': L.append('    move w-%s to ed. display "," ed no advancing.' % name)
        L.append('    display "," w-pay "|".')
        for i, s in enumerate(self.steps): L += self.procedures(i, s, F)
        return '\n'.join(L) + '\n'

    def keys_text(self, s, p):
        t, prev = '', None
        for i, (k, asc) in enumerate(s['keys']):
            if asc != prev or s.get('split'): t += ' on %s key' % ('ascending' if asc else 'descending'); prev = asc
            t += ' %s-%s' % (p, k)
        return t

    def statement(self, i, s):
        coll = ' collating sequence is %s' % s['coll'] if s['coll'] else ''
        if s['op'] == 'table':
            f = s['file']
            return ['    display "table %d".' % i, '    move 60 to i move spaces to tab move 0 to n done open input %s' % f.name,
                    '    perform until done = 1 or n = %d move spaces to w-rec read %s next record into w-rec at end move 1 to done not at end add 1 to n move w-rec to tb (n) end-read end-perform' % (s['n'], f.name), '    close %s' % f.name,
                    '    if n > 0 move n to i sort tb%s%s%s' % (self.keys_text(s, 'b'), ' with duplicates in order', coll),
                    '      perform varying q from 1 by 1 until q > n move tb (q) to w-rec perform show-w end-perform end-if.']
        L = ['    display "%s %d".' % (s['op'], i), '    move 0 to n', '    %s sf%s' % (s['op'], self.keys_text(s, 's'))]
        if s['dup'] and s['op'] == 'sort': L.append('        with duplicates in order')
        L.append('       ' + coll)
        L.append('        using ' + ' '.join(f.name for f in s['using']) if 'using' in s else '        input procedure in-%d' % i)
        L.append('        giving ' + ' '.join(f.name for f in s['giving']) + '.' if 'giving' in s else '        output procedure out-%d.' % i)
        if 'giving' in s and not s.get('quiet'): L += ['    perform read-%d-%d.' % (i, j) for j in range(len(s['giving']))]
        return L

    def procedures(self, i, s, F):
        L = []
        if 'input' in s:
            L.append('in-%d section.' % i)
            for j, f in enumerate(s['input']):
                L += ['ia-%d-%d.' % (i, j), '    move 0 to done open input %s' % f.name,
                      '    perform until done = 1 read %s next record at end move 1 to done' % f.name, '      not at end add 1 to n']
                if s['leave']: L.append('        divide n by %d giving q remainder rm if rm not = 0' % s['leave'])
                if self.vary and not f.vary: L.append('        move %d to rl' % (F + f.pay))
                L.append('        release s-rec from %s-rec' % f.name if s['from'] else '        move %s-rec to s-rec release s-rec' % f.name)
                if s['leave']: L.append('        end-if')
                L += ['      end-read end-perform', '    close %s.' % f.name]
        if 'giving' not in s and s['op'] != 'table':
            L += ['out-%d section.' % i, 'oa-%d.' % i, '    move 0 to done n',
                  '    perform until done = 1' + (' or n = %d' % s['stop'] if s['stop'] else ''),
                  '      move spaces to w-rec return sf%s at end move 1 to done not at end add 1 to n%s' % (' into w-rec' if s['into'] else '', '' if s['into'] else (' move s-rec to w-rec' if not self.vary else ' move s-rec (1:rl) to w-rec'))]
            if self.vary: L.append('        display rl " " no advancing')
            L += ['        perform show-w', '      end-return end-perform.']
        if 'giving' in s and not s.get('quiet'):
            for j, f in enumerate(s['giving']):
                L += ['rd-%d-%d section.' % (i, j), 'read-%d-%d.' % (i, j), '    display "file %s". move 0 to done open input %s' % (f.name, f.name),
                      '    perform until done = 1 move spaces to w-rec read %s next record into w-rec at end move 1 to done not at end' % f.name]
                if f.vary: L.append('        display rl " " no advancing')
                L += ['        perform show-w', '      end-read end-perform', '    close %s.' % f.name]
        return L

    def text(self):
        L = []
        for f, rec in self.data:
            t = '%d%02d' % (f, len(rec['pay']))
            for name, ty, n in self.fields:
                if ty in ('x', 'g'): t += rec[name].ljust(9)
                else: v = rec[name] * (100 if ty == 'seq' else 1); t += ('-' if v < 0 else '+') + '%011d' % abs(v)
            L.append(t + rec['pay'])
        return ''.join(x + '\n' for x in L)

    # -- the answer, by the text

    def key(self, s):
        kinds = {f[0]: f[1] for f in self.fields}
        rank = ALPHABETS[s['coll']][1] if s['coll'] else ord
        def cmp_key(rec):
            out = []
            for k, asc in s['keys']:
                v = [rank(c) for c in rec[k]] if kinds[k] in ('x', 'g') else [rec[k]]
                out.append(tuple(v) if asc else tuple(-x for x in v))
            return tuple(out)
        return cmp_key

    def stored(self, f, recs):
        """a file as it reads back: its records in its order, each of its length"""
        out, seen = [], set()
        for rec in recs:
            p = rec['pay']
            if f.org == 'idx':                                                          # a second record of a key is not written (status 22), and the SORT goes on
                if rec['seq'] in seen: continue
                seen.add(rec['seq'])
            out.append(dict(rec, pay=p if f.vary else p.ljust(f.pay)))
        return sorted(out, key=lambda x: x['seq']) if f.org == 'idx' else out

    def shown(self, rec, varying):
        F = self.fixed_part()
        t = ('%04d ' % (F + len(rec['pay'])) if varying else '') + '%05d' % rec['seq']
        for name, ty, n in self.fields:
            if ty in ('x', 'g'): t += ',' + rec[name]
            elif ty != 'seq': v = rec[name]; t += ',' + (('-' if v < 0 else '') + '%d.%02d' % (abs(v) // 100, abs(v) % 100)).rjust(11)
        return t + ',' + rec['pay'].ljust(self.pay + 5) + '|'

    def expect(self):
        out = []
        ins = [f for f in self.files if f.name[0] == 'f']
        have = {f.name: self.stored(f, [rec for k, rec in self.data if k == i]) for i, f in enumerate(ins)}
        for i, s in enumerate(self.steps):
            out.append('%s %d' % (s['op'], i))
            if s['op'] == 'table': out += [self.shown(x, False) for x in sorted(have[s['file'].name][:s['n']], key=self.key(s))]; continue
            recs = []
            if 'using' in s:
                for f in s['using']: recs += have[f.name]
            else:
                n = 0
                for f in s['input']:
                    for rec in have[f.name]:
                        n += 1
                        if s['leave'] and n % s['leave'] == 0: continue
                        recs.append(rec)
            if not self.vary: recs = [dict(x, pay=x['pay'].ljust(self.pay)) for x in recs]      # rule 7
            recs = sorted(recs, key=self.key(s))
            if 'giving' in s:
                for f in s['giving']:
                    have[f.name] = self.stored(f, recs)
                    if not s.get('quiet'): out += ['file ' + f.name] + [self.shown(x, f.vary) for x in have[f.name]]
            else: out += [self.shown(x, self.vary) for x in (recs[:s['stop']] if s['stop'] else recs)]
        return out

    def std(self): return '-std=2002' if self.y2002 else '-std=85'

    def env(self):
        e = dict(os.environ)
        if self.memory: e['S32_SORT_MEMORY'] = self.memory
        if self.fan: e['S32_SORT_FAN'] = self.fan
        return e


# ---- running ----------------------------------------------------------------

def run_ours(m, d, emu):
    for x in os.listdir(d): os.remove(os.path.join(d, x))
    f = os.path.join(d, 'p.cbl')
    open(f, 'w').write(m.source()); open(os.path.join(d, 'd.txt'), 'w').write(m.text())
    p = subprocess.run(['bash', os.path.join(ROOT, 'cobol', 'compile.sh'), '-free', m.std(), f, '-o', os.path.join(d, 'p.s32x')], capture_output=True, text=True)
    if p.returncode: return ['BUILD ' + (p.stdout + p.stderr).strip()[:600]]
    try: p = subprocess.run([emu, '-q', 'p.s32x'], cwd=d, env=m.env(), capture_output=True, text=True, errors='replace', timeout=60)
    except subprocess.TimeoutExpired: return ['TIMEOUT']
    out = p.stdout.splitlines()
    if p.returncode or p.stderr.strip(): out.append('EXIT %d %s' % (p.returncode, p.stderr.strip()[:200]))
    left = [x for x in os.listdir(d) if x not in ('p.cbl', 'p.s32x', 'd.txt') and not x.endswith(('.dat', '.key', '.s', '.s32o', '.s32pg'))]
    if left: out.append('LEFT ' + ' '.join(sorted(left)))                               # a sort's work files go with it
    return out


def first_diff(want, got):
    for i in range(max(len(want), len(got))):
        w, g = want[i] if i < len(want) else '(nothing)', got[i] if i < len(got) else '(nothing)'
        if w != g:
            at = next((x for x in reversed(want[:i + 1]) if x[:4] in ('sort', 'merg', 'tabl')), '')
            return i, w, g, at
    return None


def check(seed, emu, tmp):
    d = tempfile.mkdtemp(prefix='cs%d-' % seed, dir=tmp)
    try:
        m = Prog(seed)
        df = first_diff(m.expect(), run_ours(m, d, emu))
        return seed, df and 'line %d, %s\n    want %s\n    got  %s' % (df[0] + 1, df[3], df[1], df[2])
    except Exception as e: return seed, 'the model: %r' % e
    finally: shutil.rmtree(d, ignore_errors=True)


def reduce(seed, emu, tmp):
    m = Prog(seed)
    d = tempfile.mkdtemp(prefix='csr-', dir=tmp)

    def bad(x):
        try: want = x.expect()
        except KeyError: return False
        df = first_diff(want, run_ours(x, d, emu))
        return df is not None and ('BUILD' not in df[2] or start)

    def smaller(x):
        for i in reversed(range(len(x.steps))):
            y = copy.deepcopy(x); del y.steps[i]; yield y
        n = len(x.data)
        size = max(1, n // 2)
        while n:
            for i in range(0, n, size): y = copy.deepcopy(x); del y.data[i:i + size]; yield y
            if size == 1: break
            size //= 2
        for i, s in enumerate(x.steps):
            for j in range(len(s['keys'])):
                if len(s['keys']) > 1: y = copy.deepcopy(x); del y.steps[i]['keys'][j]; yield y
            if s['coll']: y = copy.deepcopy(x); y.steps[i]['coll'] = None; yield y
        used = {k for s in x.steps for k, _ in s['keys']} | {'seq'}
        for i, f in enumerate(x.fields):
            if f[0] not in used: y = copy.deepcopy(x); del y.fields[i]; yield y
        names = {f.name for s in x.steps for k in ('using', 'giving', 'input') for f in s.get(k, [])}
        for i, f in enumerate(x.files):
            if f.name not in names and f.name[0] != 'f': y = copy.deepcopy(x); del y.files[i]; yield y
        if x.memory: y = copy.deepcopy(x); y.memory = ''; yield y
    try:
        start = True
        if not bad(m): return None
        start = 'BUILD' in run_ours(m, d, emu)[0][:5]
        while True:
            for y in smaller(m):
                if bad(y): m = y; break
            else: break
        return m, run_ours(m, d, emu)
    finally: shutil.rmtree(d, ignore_errors=True)


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    sub = ap.add_subparsers(dest='cmd', required=True)
    r = sub.add_parser('run')
    r.add_argument('-n', type=int, default=1000)
    r.add_argument('-s', type=int, default=1)
    r.add_argument('-j', type=int, default=8)
    sh, rd = sub.add_parser('show'), sub.add_parser('reduce')
    for p in (sh, rd): p.add_argument('seed', type=int)
    rd.add_argument('-o')
    for p in (r, sh, rd): p.add_argument('--emu', default=os.path.join(ROOT, 'tools', 'emulator', 'slow32-fast'))
    a = ap.parse_args()
    tmp = os.path.join(ROOT, 'cobol', 'out')
    os.makedirs(tmp, exist_ok=True)

    def listing(m): return m.source() + '*> S32_SORT_MEMORY=%s S32_SORT_FAN=%s\n' % (m.memory, m.fan) + ''.join('*> d.txt %s\n' % l for l in m.text().splitlines())
    if a.cmd == 'show':
        m = Prog(a.seed)
        print(listing(m) + '\n'.join('*> ' + x for x in m.expect()))
        return 0
    if a.cmd == 'reduce':
        x = reduce(a.seed, a.emu, tmp)
        if not x: print('seed %d does not fail' % a.seed); return 0
        m, got = x
        text = listing(m) + ''.join('*> want %s\n' % l for l in m.expect()) + ''.join('*> got  %s\n' % l for l in got)
        if a.o: open(a.o, 'w').write(text)
        print(text, end='')
        return 1
    bad = 0
    with cf.ThreadPoolExecutor(a.j) as ex:
        for s, why in ex.map(lambda s: check(s, a.emu, tmp), range(a.s, a.s + a.n)):
            if why: bad += 1; print('seed %d: %s' % (s, why), flush=True)
    print('cobsort: %d programs, %d wrong' % (a.n, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
