#!/usr/bin/env python3
"""cobfn.py -- random COBOL programs of intrinsic functions, each with one answer.

Each seed writes a program of independent statements over constant items: the
functions of clause 15 of ISO/IEC 1989:2023, inside one another, with items of
every usage, elements, ALL subscripts, literals and expressions as arguments,
in COMPUTE, MOVE, ADD, IF, EVALUATE, STRING, DISPLAY, subscripts and reference
modification, some in a loop.  Four dialects: a program has only its edition's
functions.

The model is the text's.  Numbers are fractions with a bound on their error:
0 for the functions the text gives exactly, something for those it calls an
approximation (SQRT, SIN, ANNUITY, ...), and a statement whose answer hangs on
that error is drawn again.  NUMVAL and the TEST functions are the text's
formats as an automaton, so the first character in error is where no
conforming string goes on.  An argument outside its rules, which a few are,
gives 0 (docs/conformance/functions.md).

  cobfn.py run [-n N] [-s FIRST] [-j JOBS] [--emu EMULATOR]
  cobfn.py show SEED             the program and what it must print
  cobfn.py reduce SEED [-o F]    only the statements that fail
"""
import argparse, concurrent.futures as cf, datetime, math, os, random, shutil, sys, tempfile
from fractions import Fraction as Fr
from cobcall import ROOT, first_diff
import subprocess

# name: (description, integer digits, decimals, signed)
NUM = {
    'd0': ('pic 9(4)', 4, 0, 0), 'd1': ('pic s9(5)', 5, 0, 1), 'd2': ('pic s9(4)v99', 4, 2, 1), 'd3': ('pic s9(3)v9(3) sign leading separate', 3, 3, 1),
    'b0': ('pic s9(4) comp', 4, 0, 1), 'b1': ('pic s9(7)v99 comp', 7, 2, 1), 'b2': ('pic s9(9) comp-5', 9, 0, 1), 'b3': ('pic s9(12)v9(3) comp', 9, 3, 1),
    'p0': ('pic s9(5) comp-3', 5, 0, 1), 'p1': ('pic s9(6)v9(4) comp-3', 6, 4, 1), 'f1': ('comp-1', 4, 3, 1), 'f2': ('comp-2', 6, 3, 1),
}
ED = 'pic -(11)9.9(6)'
CHARS = 'abcABCxyzXYZ019 -.*'


class Again(Exception): pass


class V:                                        # a number: its value, and how far from it ours may be; dec: a float no arithmetic was done on
    def __init__(self, v, e=0, dec=False):
        self.v, self.e, self.dec = Fr(v), Fr(e), dec
        if abs(self.v) > 10 ** 17: raise Again
        if not e:
            d = self.v.denominator
            while d % 2 == 0: d //= 2
            while d % 5 == 0: d //= 5
            if d != 1: self.e = abs(self.v) / 10 ** 14 + Fr(1, 10 ** 14)
            elif self.v.denominator > 10 ** 14 or (self.v * 10 ** 14).denominator != 1: self.e = Fr(1, 10 ** 13)
    def err(self): return self.e or (abs(self.v) / 10 ** 7 if self.dec else 0)
    def cut(self, dec=0, rnd=False, floor=False):       # to a number of decimals, every value it may be giving one answer
        def one(x):
            x *= 10 ** dec
            if floor: return math.floor(x)
            return (1 if x >= 0 else -1) * math.floor(abs(x) + (Fr(1, 2) if rnd else 0))
        a, b = one(self.v - self.e), one(self.v + self.e)
        if a != b: raise Again
        return Fr(a, 10 ** dec)
    def whole(self):
        if self.e or self.v.denominator != 1: raise Again
        return int(self.v)
    def cmp(self, o):
        d, e = self.v - o.v, self.e + o.e
        if e and abs(d) <= e: raise Again
        return (d > 0) - (d < 0)


def near(x, e=0):                               # a function the text approximates: 15 digits here, exact when it comes out even
    if not math.isfinite(x) or abs(x) > 1e15: raise Again
    f = Fr('%.15g' % x)
    if not e and (f * 10 ** 6).denominator == 1 and abs(x - float(f)) <= abs(x) * 1e-15: return V(f)
    return V(f, abs(f) / 10 ** 13 + e + Fr(1, 10 ** 14))


# ---- the formats of 15.67 to 15.69, as an automaton ---------------------------

class Nfa:
    def __init__(self, rx):
        self.eps, self.on, self.n = {}, {}, 0
        a = self.new(); z = self.build(rx, a)
        self.start, self.end = a, z
    def new(self): self.n += 1; return self.n
    def build(self, rx, a):
        k = rx[0]
        if k == 'c': z = self.new(); self.on.setdefault(a, []).append((rx[1], z)); return z
        if k == 'seq':
            for x in rx[1:]: a = self.build(x, a)
            return a
        if k == 'alt':
            z = self.new()
            for x in rx[1:]: self.eps.setdefault(self.build(x, a0 := self.new()), []).append(z); self.eps.setdefault(a, []).append(a0)
            return z
        a1 = self.new(); self.eps.setdefault(a, []).append(a1)          # star
        z = self.build(rx[1], a1); self.eps.setdefault(z, []).append(a1)
        return a1
    def close(self, s):
        s = set(s); todo = list(s)
        while todo:
            for x in self.eps.get(todo.pop(), ()):
                if x not in s: s.add(x); todo.append(x)
        return s
    def test(self, text):                       # 0, the first character no conforming string has there, or the length and one
        s, nd = self.close([self.start]), 0
        for i, c in enumerate(text):
            if c.isdigit():
                nd += 1
                if nd == 32: return i + 1
            s = self.close(z for a in s for cs, z in self.on.get(a, ()) if c in cs)
            if not s: return i + 1
        return 0 if self.end in s else len(text) + 1


def C(s): return ('c', s)
def seq(*a): return ('seq',) + a
def alt(*a): return ('alt',) + a
def star(x): return ('star', x)
def opt(x): return alt(x, ('seq',))
def word(w): return seq(*[C(c.upper() + c.lower()) for c in w])

SP, DG = star(C(' ')), seq(C('0123456789'), star(C('0123456789')))
NUMB = alt(seq(DG, opt(seq(C('.'), opt(DG)))), seq(C('.'), DG))
NUMC = alt(seq(DG, star(seq(C(','), DG)), opt(seq(C('.'), opt(DG)))), seq(C('.'), DG))
TAIL = opt(alt(C('+-'), word('cr'), word('db')))
CUR = opt(C('$'))
NUMVAL = Nfa(alt(seq(SP, opt(C('+-')), SP, NUMB, SP), seq(SP, NUMB, SP, TAIL, SP)))
NUMVAL_C = Nfa(alt(seq(SP, opt(C('+-')), SP, CUR, SP, NUMC, SP), seq(SP, CUR, SP, NUMC, SP, TAIL, SP)))
D1 = opt(C('0123456789'))
NUMVAL_F = Nfa(seq(SP, opt(C('+-')), SP, NUMB, SP, opt(seq(C('eE'), SP, C('+-'), SP, C('0123456789'), D1, D1, D1, SP))))


def numval(s):
    t = s.upper().replace(' ', '').replace('$', '').replace(',', '')
    neg = '-' in t or 'CR' in t or 'DB' in t
    t = t.strip('+-').replace('CR', '').replace('DB', '')
    return Fr(t if t[-1] != '.' else t + '0') * (-1 if neg else 1)


def numval_f(s):
    a, _, x = s.upper().replace(' ', '').partition('E')
    return Fr(a if a[-1] != '.' else a + '0') * Fr(10) ** int(x or 0)


# ---- dates --------------------------------------------------------------------

EPOCH = datetime.date(1600, 12, 31).toordinal()
def date_of(n): return datetime.date.fromordinal(n + EPOCH)
def valid(y, m, d):
    try: datetime.date(y, m, d)
    except ValueError: return False
    return 1601 <= y <= 9999
def leap(y): return y % 4 == 0 and (y % 100 != 0 or y % 400 == 0)

DATES = ['YYYYMMDD', 'YYYY-MM-DD', 'YYYYDDD', 'YYYY-DDD', 'YYYYWwwD', 'YYYY-Www-D']
TIMES = ['hhmmss', 'hh:mm:ss']


def show_date(f, n):
    d, e = date_of(n), '-' if '-' in f else ''
    if 'W' in f: y, w, k = d.isocalendar(); return '%04d%sW%02d%s%d' % (y, e, w, e, k)
    if 'MM' in f: return '%04d%s%02d%s%02d' % (d.year, e, d.month, e, d.day)
    return '%04d%s%03d' % (d.year, e, d.timetuple().tm_yday)


def show_time(f, t, frac):                      # t in units of the fraction
    e = ':' if ':' in f else ''
    s, u = divmod(t, 10 ** frac)
    return '%02d%s%02d%s%02d' % (s // 3600, e, s // 60 % 60, e, s % 60) + (('.' if e else '') + '%0*d' % (frac, u) if frac else '')


def date_error(f, s):                           # the first character no date in the format has there; 0
    for k in range(1, 5):
        if not (s[:k].isdigit() and any(1601 <= y <= 9999 for y in ([int(s[:k])] if k == 4 else [int(s[:k]) * 10 ** (4 - k), (int(s[:k]) + 1) * 10 ** (4 - k) - 1])) ): return k
    y = int(s[:4])
    if y in (1601, 9999): raise Again
    if 'W' in f: a = datetime.date.fromisocalendar(y, 1, 1).toordinal() - EPOCH; b = datetime.date.fromisocalendar(y + 1, 1, 1).toordinal() - EPOCH
    else: a, b = datetime.date(y, 1, 1).toordinal() - EPOCH, datetime.date(y + 1, 1, 1).toordinal() - EPOCH
    all_ = [show_date(f, n) for n in range(a, b)]
    for k in range(5, len(s) + 1):
        if not any(x.startswith(s[:k]) for x in all_): return k
    return 0


def time_error(f, s, frac):
    k = 0
    for i, top in enumerate((2, 5, 5)):
        if i and ':' in f:
            k += 1
            if s[k - 1] != ':': return k
        for j in (0, 1):
            k += 1
            c = s[k - 1]
            if not c.isdigit() or (j == 0 and int(c) > top) or (j == 1 and i == 0 and int(s[k - 2:k]) > 23): return k
    if frac:
        if ':' in f:
            k += 1
            if s[k - 1] != '.': return k
        for _ in range(frac):
            k += 1
            if not s[k - 1].isdigit(): return k
    return 0


# ---- the program ----------------------------------------------------------------

class X:                                        # an expression: its text, what it is for a value of I, whether it is an integer, whether its size is fixed
    def __init__(self, t, f, int_=False, atom=True, size=None, item=False): self.t, self.f, self.int, self.atom, self.size, self.item = t, f, int_, atom, size, item


class Prog:
    def __init__(self, seed):
        self.seed, self.r = seed, random.Random(seed)
        r = self.r
        self.std = r.choice([85, 2002, 2014, 2023, 2023])
        self.coll, rank = '', list(range(256))          # PROGRAM COLLATING SEQUENCE
        if r.random() < .3:
            if r.random() < .3: self.coll, rank = 'ebcdic', [bytes([c]).decode('latin-1').encode('cp037')[0] for c in range(256)]
            else:
                a, b = sorted(r.sample(r.choice(['abcxyz', '0123456789']), 2)); c, d = r.sample('ABCXYZ -.*', 2)
                self.coll = '"%s" thru "%s" "%s" also "%s"' % (b, a, c, d)
                order = [[chr(x)] for x in range(ord(b), ord(a) - 1, -1)] + [[c, d]]
                named = [x for q in order for x in q]
                if len(set(named)) < len(named): raise AssertionError(self.coll)
                order += [[chr(x)] for x in range(256) if chr(x) not in named]
                for j, q in enumerate(order):
                    for x in q: rank[ord(x)] = min(j, 255)
                self.at = [q[0] for q in order]
        self.rank = rank
        if self.coll in ('', 'ebcdic'): self.at = [chr(rank.index(j)) for j in range(256)]
        self.items = {}
        for k in NUM: self.items[k] = self.number(k)
        self.tab = [r.randint(-999, 999) for _ in range(5)]
        self.t2 = [[Fr(r.randint(-9999, 9999), 100) for _ in range(3)] for _ in range(2)]
        self.odo = r.randint(1, 5)
        self.day = [r.randint(1, 3067671) for _ in range(3)]
        self.txt = {'x%d' % i: self.chars(n) for i, n in enumerate([1, 4, 8, 13])}
        self.xt = [self.chars(5) for _ in range(3)]
        self.lit = 0
        self.stmts = [self.statement() for _ in range(r.randint(8, 20))]
        self.answer = [l for s in self.stmts for l in s[1]]

    def number(self, k):
        r, (_, i, d, s) = self.r, NUM[k]
        n = r.choice([0, 1, 2, r.randint(0, 99), r.randint(0, 10 ** min(i, 4) - 1), r.randint(0, 10 ** i - 1)])
        if k[0] == 'f': v = n + r.choice([Fr(0), Fr(r.randint(0, 7), 8), Fr(r.randint(0, 9), 10)])
        else: v = n + Fr(r.choice([0, 5 * 10 ** d // 10, r.randint(0, 10 ** d - 1)]), 10 ** d) if d else Fr(n)
        return -v if s and r.random() < .4 else v

    def chars(self, n):
        r = self.r
        s = ''.join(r.choice(CHARS) for _ in range(n))
        k = r.random()
        if k < .2: s = s[:n // 2].ljust(n)
        elif k < .35: s = s[:n // 2].rjust(n)
        elif k < .4: s = ' ' * n
        elif k < .5: s = r.choice('ab') * n
        return s

    # -- numbers

    def literal(self, int_=False):
        r = self.r
        n = r.choice([0, 1, 2, 3, r.randint(0, 20), r.randint(0, 999), r.randint(0, 99999)])
        d = 0 if int_ or r.random() < .5 else r.randint(1, 4)
        v = Fr(n) + (Fr(r.randint(0, 10 ** d - 1), 10 ** d) if d else 0)
        t = '%d' % n + ('.%0*d' % (d, (v - n) * 10 ** d) if d else '')
        if r.random() < .3: t, v = '-' + t, -v
        return X(t, lambda i: V(v), int_=not d)

    def atom(self, int_=False):
        r = self.r
        while True:
            k = r.random()
            if k < .25: return self.literal(int_)
            if k < .75:
                a = r.choice(list(NUM))
                if int_ and NUM[a][2]: continue
                v = self.items[a]
                fl = a[0] == 'f'
                return X(a, lambda i: V(v, 0, fl and (v * 8).denominator != 1), int_=not NUM[a][2], item=True)
            if k < .85: j = r.randint(1, 5); return X('t1(%d)' % j, lambda i: V(self.tab[j - 1]), int_=True, item=True)
            if k < .95: return X('t1(i)', lambda i: V(self.tab[i - 1]), int_=True, item=True)
            if int_: continue
            a, b = r.randint(1, 2), r.randint(1, 3)
            return X('t2(%d %d)' % (a, b), lambda i: V(self.t2[a - 1][b - 1]), item=True)

    def num(self, depth=2, int_=False):
        r = self.r
        k = r.random()
        if depth <= 0 or k < .35: return self.atom(int_)
        if k < .75: return self.fn(depth - 1, int_)
        a, b, op = self.num(depth - 1, int_), self.num(depth - 1, int_), r.choice(['+', '-', '*'] + ([] if int_ else ['/']))
        def f(i):
            x, y = a.f(i), b.f(i)
            if op == '/':
                if abs(y.v) <= y.e or abs(y.v) < Fr(1, 100): raise Again
                v = x.v / y.v
                e = x.err() / abs(y.v) + abs(v) * y.err() / abs(y.v)
                return V(v, e + Fr(1, 10 ** 6)) if e or (v * 10 ** 4).denominator != 1 else V(v)
            v = x.v + y.v if op == '+' else x.v - y.v if op == '-' else x.v * y.v
            e = x.err() + y.err() if op != '*' else abs(x.v) * y.err() + abs(y.v) * x.err()
            return V(v, e)
        ta = a.t if a.atom else '(%s)' % a.t
        tb = b.t if b.atom and b.t[0] != '-' else '(%s)' % b.t
        t = '%s %s %s' % (ta, op, tb)
        if r.random() < .15: return X('(%s)' % t, f, a.int and b.int and op != '/')
        return X(t, f, a.int and b.int and op != '/', atom=False)

    def suits(self, make, ok, odd=.03):         # an argument its rule takes, but for a few that it does not
        for _ in range(60):
            x = make()
            try: good = all(ok(x.f(i)) for i in self.span)
            except Again: continue
            if good or self.r.random() < odd: return x
        raise Again

    def call(self, name, args):
        out = ''
        for a in args:
            if out: out += ', ' if a.t[0] in '(-+' or self.r.random() < .3 else ' '
            out += a.t
        return 'function %s%s' % (name, '(%s)' % out if args else '')

    def many(self, depth, int_=False, text=False):      # the arguments of MAX and its like: their list of values
        r = self.r
        k = r.random()
        if text:
            if k < .15: return [X('xt(all)', lambda i: [x for x in self.xt])]
            return [self.listed(self.text(depth)) for _ in range(r.randint(1, 4))]
        a = [self.listed(self.num(depth, int_)) for _ in range(r.randint(1, 5 if depth < 2 else 3))]
        if k < .12: a.insert(r.randint(0, len(a)), X('t1(all)', lambda i: [V(x) for x in self.tab], True))
        elif k < .2: a.insert(r.randint(0, len(a)), X('od(all)', lambda i: [V(x) for x in self.tab[:self.odo]], True))
        elif k < .28 and not int_: a.insert(r.randint(0, len(a)), X('t2(all all)', lambda i: [V(x) for q in self.t2 for x in q]))
        elif k < .33 and not int_: a.insert(r.randint(0, len(a)), X('t2(2 all)', lambda i: [V(x) for x in self.t2[1]]))
        elif k < .38 and not int_: a.insert(r.randint(0, len(a)), X('t2(all 3)', lambda i: [V(q[2]) for q in self.t2]))
        return a

    def listed(self, x): return X(x.t, lambda i: [x.f(i)], x.int)

    def fn(self, depth, int_=False):
        r = self.r
        zero = V(0)
        two, y14, y23 = self.std >= 2002, self.std >= 2014, self.std >= 2023
        ints = ['integer', 'integer-part', 'mod', 'ord-max', 'ord', 'length', 'dates', 'factorial', 'ord-text', 'imax']
        if two: ints += ['sign', 'window', 'test-date', 'test-numval', 'byte-length']
        if y14: ints += ['of-formatted', 'test-formatted']
        if y23: ints += ['find-string']
        nums = ['max', 'max', 'sum', 'range', 'midrange', 'mean', 'median', 'variance', 'standard-deviation', 'rem', 'sqrt', 'log', 'log10', 'sin', 'cos', 'tan',
                'asin', 'acos', 'atan', 'annuity', 'present-value', 'numval']
        if two: nums += ['algebraic', 'abs', 'abs', 'fraction-part', 'exp', 'exp10', 'pi', 'numval-f']
        if y14: nums += ['combined-datetime', 'seconds']
        k = r.choice(ints if int_ or r.random() < .4 else nums)
        up = lambda f: lambda i: f(*[a.f(i) for a in args])
        def res(name, f, int_=False): return X(self.call(name, args), f, int_)

        if k in ('integer', 'integer-part', 'sign', 'abs', 'fraction-part'):
            args = [self.num(depth)]
            f = {'integer': lambda x: V(x.cut(floor=True)), 'integer-part': lambda x: V(x.cut()), 'sign': lambda x: V(x.cmp(zero)),
                 'abs': lambda x: V(abs(x.v), x.e, x.dec), 'fraction-part': lambda x: V(x.v - x.cut(), x.e, x.dec)}[k]
            return res(k, up(f), k not in ('abs', 'fraction-part'))
        if k in ('mod', 'rem'):
            args = [self.num(depth, k == 'mod'), self.suits(lambda: self.num(depth - 1, k == 'mod'), lambda y: y.v != 0)]
            def f(x, y):
                if y.v == 0 and not y.e: return zero
                q = V(x.v / y.v, (x.err() + abs(x.v / y.v) * y.err()) / abs(y.v)) if x.err() or y.err() else V.__new__(V)
                if not (x.err() or y.err()): q.v, q.e = x.v / y.v, Fr(0)
                n = q.cut(floor=k == 'mod')
                e = abs(x.v) / 10 ** 14 if y.err() or x.err() or 'f1' in args[0].t + args[1].t or 'f2' in args[0].t + args[1].t else 0     # a float's product has fifteen digits
                return V(x.v - y.v * n, x.err() + abs(n) * y.err() + e)
            return res(k, up(f), k == 'mod')
        if k in ('max', 'imax', 'sum', 'range', 'midrange', 'mean', 'median', 'variance', 'standard-deviation', 'ord-max'):
            args = self.many(depth, k == 'imax')
            vals = lambda i: [v for a in args for v in a.f(i)]
            def pick(vs, s):                    # the leftmost of the greatest
                b = 0
                for j in range(1, len(vs)):
                    if vs[j].cmp(vs[b]) == s: b = j
                return b
            if k in ('max', 'imax', 'ord-max'):
                s = r.choice([1, -1])
                n = 'max' if s > 0 else 'min'
                if k == 'ord-max': return res('ord-' + n, lambda i: V(pick(vals(i), s) + 1), True)
                return res(n, lambda i: (lambda vs: vs[pick(vs, s)])(vals(i)), k == 'imax')
            def f(i):
                vs = vals(i)
                e, n = sum(v.err() for v in vs), len(vs)
                if k == 'sum': return V(sum(v.v for v in vs), e)
                o = sorted(v.v for v in vs)
                if k == 'range': return V(o[-1] - o[0], e)
                if k == 'midrange': return V((o[-1] + o[0]) / 2, e)
                if k == 'median': return V((o[(n - 1) // 2] + o[n // 2]) / 2, e)
                m = sum(o) / n
                if k == 'mean': return V(m, e)
                q = sum((x - m) ** 2 for x in o) / n
                e *= 4 * (abs(o[-1]) + abs(o[0]) + 1)
                if k == 'variance': return V(q, e)
                if e and q < 1: raise Again
                return near(math.sqrt(q), e)
            return res(k, f, k in ('sum', 'range') and all(a.int for a in args))
        if k == 'factorial': args = [self.suits(lambda: self.num(depth, True), lambda x: 0 <= x.v <= 15)]; return res(k, up(lambda x: V(math.factorial(x.whole())) if 0 <= x.v <= 33 else zero), True)
        if k in ('sqrt', 'log', 'log10', 'sin', 'cos', 'tan', 'asin', 'acos', 'atan', 'exp', 'exp10'):
            ok = {'sqrt': lambda x: x.v >= 0, 'log': lambda x: x.v > 0, 'log10': lambda x: x.v > 0, 'asin': lambda x: abs(x.v) <= 1, 'acos': lambda x: abs(x.v) <= 1,
                  'exp': lambda x: abs(x.v) < 30, 'exp10': lambda x: abs(x.v) < 12}.get(k, lambda x: abs(x.v) < 1000)
            args = [self.suits(lambda: self.num(depth), ok, .03 if k in ('sqrt', 'log', 'log10', 'asin', 'acos') else 0)]
            g = {'exp10': lambda x: 10 ** x}.get(k) or getattr(math, k)
            def f(x):
                if not ok(x):
                    if x.e: raise Again
                    return zero
                y = g(float(x.v))
                if not x.err(): return near(y)
                if abs(x.v) < 10 * x.err(): raise Again
                try: a, b = g(float(x.v - 2 * x.err()) * (1 - 1e-15)), g(float(x.v + 2 * x.err()) * (1 + 1e-15))
                except ValueError: raise Again
                return near(y, Fr(abs(a - y) + abs(b - y)) + Fr(1, 10 ** 13))
            return res(k, up(f))
        if k == 'annuity':
            args = [self.suits(lambda: self.num(depth - 1), lambda x: 0 <= x.v < 3 and not 0 < x.v < Fr(1, 100)), self.suits(lambda: self.num(depth - 1, True), lambda x: 1 <= x.v <= 40)]
            def f(x, n):
                if x.v < 0 or n.v < 1: return zero
                if x.v == 0: return V(1 / n.v)
                if n.v > 400 or x.v > 1000 or x.err() or x.v < Fr(1, 1000): raise Again
                y = x.v / (1 - 1 / (1 + x.v) ** int(n.v))
                return V(y, y / 10 ** 11 + Fr(1, 10 ** 13)) if (y * 10 ** 4).denominator != 1 else V(y)
            return res(k, up(f))
        if k == 'present-value':
            rate = self.suits(lambda: self.num(depth - 1), lambda x: Fr(-1, 2) < x.v < 3)
            more = self.many(depth)
            args = [rate] + more
            def f(i):
                x, vs = rate.f(i), [v for a in more for v in a.f(i)]
                if x.v <= -1: return zero
                if x.err() or x.v > 1000 or x.v < Fr(-9, 10): raise Again
                ts = [v.v / (1 + x.v) ** (j + 1) for j, v in enumerate(vs)]
                y, e = sum(ts), sum(abs(t) for t in ts) / 10 ** 13 + sum(v.err() * 10 ** len(vs) for v in vs)
                return V(y, e + Fr(1, 10 ** 14)) if e and (y * 10 ** 4).denominator != 1 or any(v.err() for v in vs) else V(y)
            return res(k, f)
        if k == 'pi':
            n = r.choice(['pi', 'e'])
            return X('function ' + n, lambda i: V(Fr('%.13f' % getattr(math, n)), Fr(1, 10 ** 12)))
        if k == 'algebraic':
            a = r.choice([x for x in NUM if x not in ('b2', 'f1', 'f2', 'b3')])
            _, n, d, s = NUM[a]
            hi = r.random() < .5
            v = Fr(10 ** (n + d) - 1, 10 ** d) if hi else -Fr(10 ** (n + d) - 1, 10 ** d) if s else Fr(0)
            return X('function %s-algebraic(%s)' % ('highest' if hi else 'lowest', a), lambda i: V(v))
        if k in ('ord', 'ord-text', 'length', 'byte-length'):
            if k == 'ord-text':
                args = self.many(depth - 1, text=True)
                s = r.choice([1, -1])
                def f(i):
                    vs = [v for a in args for v in a.f(i)]
                    b = 0
                    for j in range(1, len(vs)):
                        if self.tcmp(vs[j], vs[b]) == s: b = j
                    return V(b + 1)
                return res('ord-max' if s > 0 else 'ord-min', f, True)
            if k == 'ord':
                args = [r.choice([X('x0', lambda i: self.txt['x0'], size=1), self.slice_(1), self.tlit(1)])]
                return res(k, up(lambda x: V(self.rank[ord(x)] + 1)), True)
            args = [self.text(depth)]
            return res(k, up(lambda x: V(len(x))), True)
        if k == 'dates':
            n = self.suits(lambda: self.dayno(depth), lambda x: 1 <= x.v <= 3067671)
            w = r.choice(['integer-of-date', 'integer-of-day', 'date-of-integer', 'day-of-integer'])
            if w in ('date-of-integer', 'day-of-integer'): args = [n]; return res(w, up(lambda x: self.of_int(w, x)), True)
            if r.random() < .5: args = [X(self.call('date-of-integer' if w.endswith('date') else 'day-of-integer', [n]), lambda i: self.of_int('date-of-integer' if w.endswith('date') else 'day-of-integer', n.f(i)), True)]
            else: args = [self.maybe_date(w.endswith('date'))]
            def f(x):
                x = x.whole()
                if w.endswith('date'): return V(datetime.date(x // 10000, x // 100 % 100, x % 100).toordinal() - EPOCH) if valid(x // 10000, x // 100 % 100, x % 100) else zero
                y, d = divmod(x, 1000)
                return V(datetime.date(y, 1, 1).toordinal() + d - 1 - EPOCH) if 1601 <= y <= 9999 and 1 <= d <= 365 + leap(y) else zero
            return res(w, up(f), True)
        if k == 'test-date':
            dt = r.random() < .5
            args = [self.maybe_date(dt) if r.random() < .8 else self.num(depth, True)]
            def f(x):
                x = x.whole()
                if dt:
                    if x < 16010000 or x > 99999999: return V(1)
                    if not 100 <= x % 10000 <= 1299: return V(2)
                    return V(0 if valid(x // 10000, x // 100 % 100, x % 100) else 3)
                if x < 1601000 or x > 9999999: return V(1)
                return V(0 if 1 <= x % 1000 <= 365 + leap(x // 1000) else 2)
            return res('test-date-yyyymmdd' if dt else 'test-day-yyyyddd', up(f), True)
        if k == 'window':
            w, m = r.choice([('year-to-yyyy', 1), ('date-to-yyyymmdd', 10000), ('day-to-yyyyddd', 1000)])
            args = [self.suits(lambda: r.choice([self.ilit(0, 100 * m - 1), self.num(depth - 1, True)]), lambda x: (m > 1) <= x.v < 100 * m),
                    self.suits(lambda: self.num(0, True), lambda x: abs(x.v) < 200), self.suits(lambda: r.choice([self.ilit(1601, 9999), self.ilit(1900, 2100)]), lambda x: True)]
            def f(x, a, b):
                x, a, b = x.whole(), a.whole(), b.whole()
                if m > 1 and x == 0: raise Again                # no date, and the implementor's value
                if not (m > 1) <= x < 100 * m or not 1600 < b < 10000 or not 1699 < a + b < 10000: return zero
                y, top = x // m, a + b
                return V((y + 100 * (top // 100 - (top % 100 < y))) * m + x % m)
            return res(w, up(f), True)
        if k in ('numval', 'numval-f', 'test-numval'):
            w = r.choice(['numval', 'numval-c'] + (['numval-f'] if two else [])) if k == 'test-numval' else r.choice(['numval', 'numval-c']) if k == 'numval' else k
            nfa = {'numval': NUMVAL, 'numval-c': NUMVAL_C, 'numval-f': NUMVAL_F}[w]
            bad = k == 'test-numval' and r.random() < .7
            for _ in range(200):
                s = self.numeral(w)
                if bad: s = self.damage(s)
                if s and (bad or not nfa.test(s)): break
            else: raise Again
            args = [X('"%s"' % s, None)]
            if self.std >= 2014 and r.random() < .2: args = [X('function national-of("%s")' % s, None)]
            if k == 'test-numval': return res('test-' + w, lambda i: V(nfa.test(s)), True)
            return res(w, lambda i: V(numval_f(s) if w == 'numval-f' else numval(s)))
        if k == 'combined-datetime':
            args = [self.suits(lambda: self.dayno(depth), lambda x: 1 <= x.v <= 3067671, 0), self.seconds(3)]
            return res(k, up(lambda a, b: V(a.v + b.v / 100000)))
        if k in ('of-formatted', 'seconds', 'test-formatted'):
            f, frac, what = r.choice(DATES), r.choice([0, 0, 2, 5]), r.choice(['date', 'time', 'both'])
            if k == 'of-formatted' and what == 'time' or k == 'seconds' and what == 'date': what = 'both'
            tf = TIMES['-' in f if what == 'both' else r.randint(0, 1)]
            n, s = r.randint(400, 3067000), r.randrange(86400 * 10 ** frac)
            ds, ts = show_date(f, n), show_time(tf, s, frac)
            fmt = {'date': f, 'time': tf, 'both': f + 'T' + tf}[what] + ('.' * (':' in tf or 1) + 's' * frac if frac and what != 'date' else '')
            data = {'date': ds, 'time': ts, 'both': ds + 'T' + ts}[what]
            if k == 'test-formatted':
                if r.random() < .8: j = r.randrange(len(data)); data = data[:j] + r.choice('0123456789 -:TW') + data[j + 1:]
                def g(i):
                    k = 0
                    if what != 'time':
                        e = date_error(f, data[:len(ds)])
                        if e: return V(e)
                        k = len(ds)
                        if what == 'both':
                            if data[k] != 'T': return V(k + 1)
                            k += 1
                    if what != 'date':
                        e = time_error(tf, data[k:], frac)
                        if e: return V(k + e)
                    return zero
                args = [X('"%s"' % fmt, None), X('"%s"' % data, None)]
                return res('test-formatted-datetime', g, True)
            args = [X('"%s"' % fmt, None), X('"%s"' % data, None)]
            if k == 'seconds': return res('seconds-from-formatted-time', lambda i: V(Fr(s, 10 ** frac)))
            return res('integer-of-formatted-date', lambda i: V(n), True)
        if k == 'find-string':
            a = self.text(depth); b = self.suits(lambda: r.choice([self.tlit(r.randint(1, 2)), self.slice_(1)]), lambda x: True)
            last, anyc, skip = r.random() < .3, r.random() < .3, r.choice([None, None, 0, 1, 2])
            t = 'function find-string(%s %s%s%s%s)' % (a.t, b.t, ' last' * last, '' if skip is None else ' %s%d' % (r.choice(['', 'start after ']), skip), ' anycase' * anyc)
            def f(i):
                x, y = a.f(i), b.f(i)
                if anyc: x, y = x.lower(), y.lower()
                at = [j for j in range(len(x)) if x.startswith(y, j)] if x and y else []
                if any(q - p < len(y) for p, q in zip(at, at[1:])): raise Again         # does a match skipped overlap the next?
                if last and skip and len(at) > 1: raise Again          # which matches are skipped, the text leaves open
                if last: at.reverse()
                n = skip or 0
                return V(at[n] + 1 if n < len(at) else 0)
            return X(t, f, True)
        raise AssertionError(k)

    def ilit(self, a, b): n = self.r.randint(a, b); return X('%d' % n, lambda i: V(n), True)
    def of_int(self, w, x):
        n = x.whole()
        if not 1 <= n <= 3067671: return V(0)
        d = date_of(n)
        return V(d.year * 10000 + d.month * 100 + d.day if w == 'date-of-integer' else d.year * 1000 + d.timetuple().tm_yday)

    def dayno(self, depth):
        r = self.r
        k = r.random()
        if k < .3: return self.ilit(1, 3067671)
        if k < .6: return X('dn(i)', lambda i: V(self.day[i - 1] if i <= 3 else 1), True, item=True)
        if k < .7: return self.num(depth - 1, True)
        n, a = r.randint(1, 3), self.num(depth - 1, True)
        return X('dn(%d) + %s' % (n, a.t if a.atom and a.t[0] != '-' else '(%s)' % a.t), lambda i: V(self.day[n - 1] + a.f(i).whole()), True, atom=False)

    def maybe_date(self, dt):
        r = self.r
        y = r.choice([1600, 1601, 1900, 2000, 2004, 2023, 9999, r.randint(1601, 9999)])
        n = y * 10000 + r.choice([r.randint(1, 12), 2, 2, 0, 13]) * 100 + r.choice([r.randint(1, 28), 28, 29, 30, 31, 0, 32]) if dt else y * 1000 + r.choice([0, 1, 59, 60, 365, 366, 367, r.randint(1, 365)])
        return self.ilit(n, n)

    def seconds(self, frac):
        n = self.r.choice([0, 86399, self.r.randrange(86400), self.r.randrange(86400)])
        u = self.r.randrange(10 ** frac) if frac and self.r.random() < .7 else 0
        return X('%d%s' % (n, '.%0*d' % (frac, u) if u else ''), lambda i: V(n + Fr(u, 10 ** frac)))

    def numeral(self, w):
        r = self.r
        sp = lambda: ' ' * r.choice([0, 0, 0, 1, 3])
        dg = lambda n: ''.join(r.choice('0123456789') for _ in range(r.randint(1, n)))
        a = dg(5)
        if w == 'numval-c' and r.random() < .5: a = dg(3) + ''.join(',' + dg(3) for _ in range(r.randint(1, 2)))
        a = r.choice([a, a + '.' + dg(4), a + '.', '.' + dg(4)])
        c = r.choice(['', '$' + sp()]) if w == 'numval-c' else ''
        s = r.choice(['', '', '+', '-'])
        if w == 'numval-f': return sp() + s + sp() + a + sp() + (r.choice('eE') + sp() + r.choice('+-') + sp() + r.choice(['%d', '%d', '%02d', '%04d']) % r.randint(0, 4) + sp() if r.random() < .8 else '')
        if s and r.random() < .5: return sp() + s + sp() + c + a + sp()
        return sp() + c + a + sp() + (r.choice(['+', '-', 'CR', 'DB', 'cr', 'Db']) if s else '') + sp()

    def damage(self, s):
        r = self.r
        k, j = r.random(), r.randrange(len(s))
        c = r.choice('0123456789 .,+-$ECRDBcrdbex')
        if k < .1: return ' ' * r.randint(1, 4)
        if k < .15: return s.rstrip() + '1' * 35
        if k < .4: return s[:j]
        if k < .7: return s[:j] + c + s[j + 1:]
        return s[:j] + c + s[j:]

    # -- text

    def tlit(self, n): s = ''.join(self.r.choice(CHARS) for _ in range(n)); return X('"%s"' % s, lambda i: s, size=n)
    def slice_(self, n=None):
        r = self.r
        a = r.choice(['x1', 'x2', 'x3'])
        s = self.txt[a]
        k = r.randint(1, len(s))
        n = n or r.randint(1, len(s) - k + 1)
        k = min(k, len(s) - n + 1)
        if r.random() < .3 and n == 1: return X('%s(i:1)' % a, lambda i: s[i - 1:i] if i <= len(s) else 1 / 0, size=1, item=True)
        return X('%s(%d:%d)' % (a, k, n), lambda i: s[k - 1:k - 1 + n], size=n, item=True)

    def tatom(self):
        r = self.r
        k = r.random()
        if k < .4: a = r.choice(list(self.txt)); return X(a, lambda i: self.txt[a], size=len(self.txt[a]), item=True)
        if k < .55: j = r.randint(1, 3); return X('xt(%d)' % j, lambda i: self.xt[j - 1], size=5, item=True)
        if k < .75: return self.slice_()
        return self.tlit(r.randint(1, 9))

    def text(self, depth=2):
        r = self.r
        if depth <= 0 or r.random() < .35: return self.tatom()
        two, y14, y23 = self.std >= 2002, self.std >= 2014, self.std >= 2023
        ks = ['upper-case', 'lower-case', 'reverse', 'char', 'max', 'max']
        if two: ks += ['trim', 'trim', 'trim-chars', 'national']
        if y14: ks += ['formatted-date', 'formatted-time', 'formatted-datetime']
        if y23: ks += ['concat', 'concat', 'substitute', 'substitute', 'baseconvert', 'convert']
        k = r.choice(ks)
        d = depth - 1
        x = None
        if k in ('upper-case', 'lower-case', 'reverse'):
            a = self.text(d); g = {'upper-case': str.upper, 'lower-case': str.lower, 'reverse': lambda s: s[::-1]}[k]
            x = X('function %s(%s)' % (k, a.t), lambda i: g(a.f(i)), size=a.size)
        elif k == 'char':
            a = self.suits(lambda: r.choice([self.ilit(1, 250), self.num(d, True)]), lambda v: v.v.denominator == 1 and 1 <= v.v <= 255 and ' ' < self.at[int(v.v) - 1] <= '~' and self.at[int(v.v) - 1] != '"', 0)
            x = X('function char(%s)' % a.t, lambda i: self.at[a.f(i).whole() - 1], size=1)
        elif k == 'max':
            args, s = self.many(d, text=True), r.choice([1, -1])
            def f(i):
                vs = [v for a in args for v in a.f(i)]
                b = vs[0]
                for v in vs[1:]:
                    if self.tcmp(v, b) == s: b = v
                return b
            x = X(self.call('max' if s > 0 else 'min', args), f)
        elif k in ('trim', 'trim-chars'):
            a, w = self.text(d), r.choice(['', ' leading', ' trailing'])
            cs = [] if k == 'trim' else [r.choice('ab* 0') for _ in range(r.randint(1, 2))]
            def f(i):
                s = a.f(i)
                for c in cs or [' ']: s = s.strip(c) if not w else s.lstrip(c) if w == ' leading' else s.rstrip(c)
                return s
            x = X('function trim(%s%s%s)' % (a.t, w, ''.join(' "%s"' % c for c in cs)), f)
        elif k == 'national':
            a = self.text(d); w = r.choice(['', 'upper-case', 'lower-case', 'reverse', 'trim', 'max', 'min'])
            b = self.text(d) if w[:1] == 'm' else a
            def best(i):                        # by code unit, whatever the alphanumeric sequence is
                x, y = a.f(i), b.f(i)
                n = max(len(x), len(y))
                return y if (y.ljust(n) > x.ljust(n) if w == 'max' else y.ljust(n) < x.ljust(n)) else x
            g = {'max': None, 'min': None, '': lambda s: s, 'upper-case': str.upper, 'lower-case': str.lower, 'reverse': lambda s: s[::-1], 'trim': lambda s: s.strip(' ')}[w]
            t = 'function national-of(%s)' % a.t
            if w[:1] == 'm': t += ' function national-of(%s)' % b.t
            x = X('function display-of(%s)' % ('function %s(%s)' % (w, t) if w else t), lambda i: g(a.f(i)) if g else best(i))
        elif k.startswith('formatted'):
            f, frac = r.choice(DATES), r.choice([0, 0, 1, 3, 6])
            tf = TIMES[r.randint(0, 1) if k == 'formatted-time' else '-' in f]
            z = r.choice(['', 'Z', 'o']) if 'time' in k else ''
            n, s, o = self.suits(lambda: self.dayno(d), lambda v: 400 < v.v < 3067000, 0), self.seconds(frac), r.choice([0, 1439, -1439, 330, r.randint(-1439, 1439)])
            given = z and r.random() < .8
            if not given: o = 0
            fmt = (f if 'date' in k else '') + ('T' if k == 'formatted-datetime' else '') + (tf + ('.' + 's' * frac if frac else '') + {'': '', 'Z': 'Z', 'o': '+hh:mm' if ':' in tf else '+hhmm'}[z] if k != 'formatted-date' else '')
            def g(i):
                q, t = n.f(i).whole(), int(s.f(i).v * 10 ** frac)
                if z == 'Z': t -= o * 60 * 10 ** frac; q += t // (86400 * 10 ** frac); t %= 86400 * 10 ** frac
                out = [show_date(f, q)] if 'date' in k else []
                if k != 'formatted-date': out.append(show_time(tf, t, frac) + {'': '', 'Z': 'Z', 'o': '%s%02d%s%02d' % ('-' if o < 0 else '+', abs(o) // 60, ':' if ':' in tf else '', abs(o) % 60)}[z])
                return 'T'.join(out)
            args = [X('"%s"' % fmt, None)] + ([n] if 'date' in k else []) + ([s] if k != 'formatted-date' else []) + ([X('%d' % o, None)] if given and k != 'formatted-date' else [])
            x = X(self.call(k, args), g, size=len(fmt) - ('.' in fmt and ':' not in fmt))      # a basic format's point is not in the data
        elif k == 'concat':
            args = [self.text(d) for _ in range(r.randint(2, 4))]
            x = X('function concat(%s)' % ' '.join(a.t for a in args), lambda i: ''.join(a.f(i) for a in args))
        elif k == 'substitute':
            a, b, c = self.text(d), r.choice([self.tlit(r.randint(1, 2)), self.slice_(1)]), r.choice([self.tlit(r.randint(1, 3)), self.slice_(1), X('""', lambda i: '')])
            w, anyc = r.choice(['', '', 'first ', 'last ']), r.random() < .3
            def f(i):
                s, y, z = a.f(i), b.f(i), c.f(i)
                if not s: raise Again
                q, y = (s.lower(), y.lower()) if anyc else (s, y)
                at, j = [], 0
                while (j := q.find(y, j)) >= 0: at.append(j); j += len(y)
                if w == 'last ' and at and q.rfind(y) != at[-1]: raise Again
                at = at[:1] if w == 'first ' else at[-1:] if w else at
                for j in reversed(at): s = s[:j] + z + s[j + len(y):]
                return s
            x = X('function substitute(%s %s%s%s %s)' % (a.t, 'anycase ' * anyc, w, b.t, c.t), f)
        elif k == 'baseconvert':
            p, q = r.sample(range(2, 17), 2)
            n = r.choice([0, 1, r.randrange(10 ** 4), r.randrange(10 ** 12)])
            x = X('function baseconvert("%s" %d %d)' % (based(n, p), p, q), lambda i: based(n, q))
        else:
            a = self.text(d)
            x = X('function convert(%s anum anum hex)' % a.t, lambda i: a.f(i).encode().hex().upper())
            if r.random() < .4: y = x; x = X('function convert(%s hex anum)' % y.t, lambda i: a.f(i))
        if r.random() < .15: return self.part(x)
        return x

    def part(self, x):                          # a reference modification of a function, inside it for every I
        r = self.r
        n = min(len(x.f(i)) for i in self.span)
        if x.size: n = x.size
        if not n: raise Again
        a = r.randint(1, n); b = r.randint(1, n - a + 1)
        ta, tb = '%d' % a, '%d' % b
        if r.random() < .3: k = self.num(1, True); return self.vpart(x, k, n)
        if r.random() < .2: return X('%s(%s:)' % (x.t, ta), lambda i: x.f(i)[a - 1:])
        return X('%s(%s:%s)' % (x.t, ta, tb), lambda i: x.f(i)[a - 1:a - 1 + b], size=b)
    def vpart(self, x, k, n):
        return X('%s(function mod(%s%s%d) + 1:1)' % (x.t, k.t, ', ', n), lambda i: x.f(i)[k.f(i).whole() % n])

    # -- statements

    def statement(self):
        r = self.r
        while True:
            self.span = range(1, r.randint(2, 4)) if r.random() < .25 else [1]
            try:
                text, run = self.simple()
                out = [l for i in self.span for l in run(i)]
                if sum(map(len, out)) > 900 or any(len(l) > 300 for l in out): continue
            except (Again, OverflowError): continue
            self.lit += 1
            head = ['*> %d' % self.lit]
            if len(self.span) > 1: return head + ['perform varying i from 1 by 1 until i > %d' % len(self.span)] + ['    ' + t for t in text] + ['end-perform', 'move 1 to i'], out
            return head + text, out

    def simple(self):
        r, n = self.r, self.lit + 1
        k = r.random()
        cond = lambda t, f: (['if %s display "%d yes" else display "%d no" end-if' % (t, n, n)], lambda i: ['%d %s' % (n, 'yes' if f(i) else 'no')])
        ops = {'<': (-1,), '>': (1,), '=': (0,), '<=': (-1, 0), '>=': (1, 0), 'not =': (1, -1)}
        if k < .5:
            x = self.fn(2) if r.random() < .75 else self.num(3)
            d, rnd = r.choice([0, 1, 2, 4, 6]), r.random() < .3
            def val(i, rnd):
                v = x.f(i)
                if v.dec and (sums or not x.t.startswith('function')): v = V(v.v, v.err())
                if abs(v.v) >= 10 ** 10: raise Again
                if self.floats(x.t) and v.cut(d) != v.cut(d, True): raise Again         # a float's result is rounded, a decimal's cut
                return v.cut(d, rnd)
            rn = 'r%d' % d
            w = r.random()
            sums = w >= .75
            if w < .6: s = ['compute %s%s = %s' % (rn, ' rounded' * rnd, x.t)]
            elif w < .75 and x.t.startswith('function') and x.atom: s, rnd = ['move %s to %s' % (x.t, rn)], False
            elif w < .9 and x.atom and x.t[0] != '(': s = ['move 0 to ' + rn, 'add %s to %s%s' % (x.t, rn, ' rounded' * rnd)]
            else: s = ['compute %s%s = 0 + %s' % (rn, ' rounded' * rnd, x.t)]
            def run(i, rnd=rnd):
                v = val(i, rnd)
                t = '%s%d.%06d' % ('-' if v < 0 else '', abs(v) // 1, abs(v) % 1 * 10 ** 6)
                return ['%d %s' % (n, t.rjust(19))]
            return s + ['move %s to ed display "%d " ed' % (rn, n)], run
        if k < .6:
            a, b, op = self.fn(2), self.num(1), r.choice(list(ops))
            return cond('%s %s %s' % (a.t, op, b.t), lambda i: a.f(i).cmp(b.f(i)) in ops[op])
        x = self.text(3)
        if not x.t.startswith('function'): raise Again
        if k < .8: return ['display "%d [" %s "]"' % (n, x.t)], lambda i: ['%d [%s]' % (n, x.f(i))]
        if k < .87: return ['move %s to big display "%d [" big "]"' % (x.t, n)], lambda i: ['%d [%s]' % (n, x.f(i)[:40].ljust(40))]
        if k < .93:
            b, op = self.text(1), r.choice(list(ops))
            return cond('%s %s %s' % (x.t, op, b.t), lambda i: self.tcmp(x.f(i), b.f(i)) in ops[op])
        b = self.text(1)
        return ['move spaces to big string %s delimited by size "/" delimited by size %s delimited by space into big display "%d [" big "]"' % (x.t, b.t, n)], \
            lambda i: ['%d [%s]' % (n, (x.f(i) + '/' + b.f(i).split(' ')[0])[:40].ljust(40))]

    def tcmp(self, a, b):
        n = max(len(a), len(b))
        a, b = ([self.rank[ord(c)] for c in x.ljust(n)] for x in (a, b))
        return (a > b) - (a < b)

    def floats(self, t): return 'f1' in t or 'f2' in t

    def source(self, only=None):
        def q(v):
            s = '%.4f' % v
            return s.rstrip('0').rstrip('.')
        L = ['identification division.', 'program-id. fnz.'] + (['environment division.', 'configuration section.', 'object-computer. slow-32 program collating sequence is alph.', 'special-names. alphabet alph is %s.' % self.coll] if self.coll else []) + ['data division.', 'working-storage section.']
        for a, (p, *_) in NUM.items(): L.append('01 %s %s value %s.' % (a, p, q(self.items[a])))
        for a, s in self.txt.items(): L.append('01 %s pic x(%d) value "%s".' % (a, len(s), s))
        for d in (0, 1, 2, 4, 6): L.append('01 r%d pic s9(10)%s%s.' % (d, 'v9(%d)' % d if d else '', ' comp-3' if d in (1, 4) else ' comp' if d == 2 else ''))
        L += ['01 ed %s.' % ED, '01 big pic x(40).', '01 i pic 9(4) comp value 1.', '01 on1 pic 9 value %d.' % self.odo,
              '01 g1.', '   05 t1 pic s9(3) occurs 5.', '01 g2.', '   05 g3 occurs 2.', '      10 t2 pic s99v99 comp-3 occurs 3.',
              '01 g4.', '   05 xt pic x(5) occurs 3.', '01 g5.', '   05 dn pic 9(7) comp occurs 3.', '01 g6.', '   05 od pic s9(3) comp occurs 1 to 5 depending on on1.', 'procedure division.']
        for j, v in enumerate(self.tab): L.append('    move %d to t1(%d)' % (v, j + 1) + (' od(%d)' % (j + 1) if j < self.odo else ''))
        for a in (0, 1):
            for b in range(3): L.append('    move %s to t2(%d %d)' % (q(self.t2[a][b]), a + 1, b + 1))
        for j in range(3): L.append('    move "%s" to xt(%d) move %d to dn(%d)' % (self.xt[j], j + 1, self.day[j], j + 1))
        for s in only or self.stmts: L += ['    ' + t for t in s[0]]
        return '\n'.join(L + ['    stop run.', ''])


def based(n, b):
    s = ''
    while n: s = '0123456789ABCDEF'[n % b] + s; n //= b
    return s or '0'


# ---- running ----------------------------------------------------------------

def run_ours(m, d, emu, only=None):
    src = os.path.join(d, 'p.cbl')
    open(src, 'w').write(m.source(only))
    for n, t in getattr(m, 'files', {}).items(): open(os.path.join(d, n), 'w').write(t)      # its copybooks
    p = subprocess.run(['bash', os.path.join(ROOT, 'cobol', 'compile.sh'), '-free'] + (['-std=%d' % m.std] if m.std > 85 else []) + [src, '-o', os.path.join(d, 'p.s32x')], capture_output=True, text=True)
    if 'too many staged operands' in p.stdout + p.stderr or 'the composite of operands is' in p.stderr + p.stdout: return ['DEEP']      # functions nested past the compiler's limit
    if p.returncode: return ['BUILD ' + '\n'.join(l for l in (p.stdout + p.stderr).splitlines() if 'warning' not in l)[:500]]
    try: p = subprocess.run([emu, '-q', 'p.s32x'], cwd=d, capture_output=True, text=True, errors='replace', timeout=30, input=m.keys(only) if hasattr(m, 'keys') else None)
    except subprocess.TimeoutExpired: return ['TIMEOUT']
    out = m.post(p.stdout) if hasattr(m, 'post') else p.stdout.splitlines()
    if p.returncode or p.stderr.strip(): out.append('EXIT %d %s' % (p.returncode, p.stderr.strip()[:200]))
    return out


def check(seed, emu, tmp):
    d = tempfile.mkdtemp(prefix='cf%d-' % seed, dir=tmp)
    try:
        m = Prog(seed)
        got = run_ours(m, d, emu)
        df = first_diff(m.answer, got)
        if not df: return seed, None
        why = []
        for s in m.stmts:                       # which statements, each alone
            got1 = run_ours(m, d, emu, [s])
            x = first_diff(s[1], got1) if got1 != ['DEEP'] else None
            if x: why.append('%s\n    want %s\n    got  %s' % ('\n    '.join(s[0] + [t for t in (m.about(s) if hasattr(m, 'about') else [])]), x[1], x[2]))
        if not why and got == ['DEEP']: return seed, None
        return seed, 'std %d\n    ' % m.std + ('\n    '.join(why) or 'only together: want %s got %s' % df[1:])
    except Exception as e: return seed, 'the model: %r' % e
    finally: shutil.rmtree(d, ignore_errors=True)


def main(name='cobfn'):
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
    a.emu = os.path.abspath(a.emu)
    tmp = os.path.join(ROOT, 'cobol', 'out')
    os.makedirs(tmp, exist_ok=True)
    if a.cmd == 'show':
        m = Prog(a.seed)
        print('*> std %d\n' % m.std + m.source() + '\n'.join('*> ' + x for x in m.answer))
        return 0
    if a.cmd == 'reduce':
        m = Prog(a.seed)
        d = tempfile.mkdtemp(prefix='cfr-', dir=tmp)
        try: bad = [s for s in m.stmts if first_diff(s[1], run_ours(m, d, a.emu, [s]))]
        finally: shutil.rmtree(d, ignore_errors=True)
        if not bad: print('seed %d: no statement fails alone' % a.seed); return 0
        text = '*> std %d\n' % m.std + m.source(bad) + ''.join('*> want %s\n' % l for s in bad for l in s[1])
        if a.o: open(a.o, 'w').write(text)
        print(text, end='')
        return 1
    bad = 0
    with cf.ThreadPoolExecutor(a.j) as ex:
        for s, why in ex.map(lambda s: check(s, a.emu, tmp), range(a.s, a.s + a.n)):
            if why: bad += 1; print('seed %d: %s' % (s, why), flush=True)
    print('%s: %d programs, %d wrong' % (name, a.n, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
