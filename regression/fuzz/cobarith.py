#!/usr/bin/env python3
"""cobarith.py -- random COBOL arithmetic, each program with one answer.

Each seed writes a program of independent statements, some in loops: COMPUTE,
the four verbs in every format, REMAINDER, MOVE and relations, over tables of
items of every numeric usage -- FLOAT-DECIMAL-16 and -34, P pictures, native
binaries and numeric-edited receivers among them -- with every ROUNDED MODE of
ISO/IEC 1989:2023 14.7.4 written or from DEFAULT ROUNDED, several receivers
rounding differently, receivers that are operands too, and size errors.  In
some programs ARITHMETIC IS STANDARD-DECIMAL.

The model computes in fractions with a bound on the error: 0 where the result
is exact here (sums, products, quotients that come out even), something for
other quotients inside an expression and for binary floating-point.  Where an
answer hangs on that error the statement is drawn again.  A DIVIDE statement's
quotient has no error: it is one division.  Under STANDARD-DECIMAL every
operation is rounded to 34 digits (8.8.1.5), so nothing is left open.

  cobarith.py run [-n N] [-s FIRST] [-j JOBS] [--emu EMULATOR]
  cobarith.py show SEED             the program and what it must print
  cobarith.py reduce SEED [-o F]    only the statements that fail
"""
import math, random, sys
from fractions import Fraction as Fr
import cobfn

NEAR = 'nearest-away-from-zero'
MODES = ['away-from-zero', NEAR, 'nearest-even', 'nearest-toward-zero', 'prohibited', 'toward-greater', 'toward-lesser', 'truncation']
OPS = {'<': (-1,), '>': (1,), '=': (0,), '<=': (-1, 0), '>=': (1, 0), 'not =': (1, -1)}
SHOWN = 'pic s9(15)v9(16) sign leading separate'


class Again(Exception): pass
class SizeError(Exception): pass


def digits(x):                                  # significant digits of an exact decimal, None if it has no end
    d, two, five = x.denominator, 0, 0
    while d % 2 == 0: d //= 2; two += 1
    while d % 5 == 0: d //= 5; five += 1
    if d != 1: return None
    n = abs(x.numerator) * 10 ** max(two, five) // x.denominator
    return len(str(n).rstrip('0')) if n else 1


def unit(x, mode):                              # a fraction to an integer
    a, neg = abs(x), x < 0
    q = a.numerator // a.denominator
    rest = a - q
    if not rest: return -q if neg else q
    half = (rest > Fr(1, 2)) - (rest < Fr(1, 2))
    if mode == 'prohibited': raise SizeError
    up = {'away-from-zero': True, NEAR: half >= 0, 'nearest-even': half > 0 or half == 0 and q % 2 == 1, 'nearest-toward-zero': half > 0,
          'toward-greater': not neg, 'toward-lesser': neg, 'truncation': False}[mode]
    q += up
    return -q if neg else q


def expo(x):                                    # the power of ten of the first digit
    a = abs(x); e = len(str(a.numerator)) - len(str(a.denominator))
    while Fr(10) ** e > a: e -= 1
    while Fr(10) ** (e + 1) <= a: e += 1
    return e


def sig(x, n, mode):                            # to n significant digits
    if not x: return x
    p = Fr(10) ** (expo(x) - n + 1)
    return unit(x / p, mode) * p


class V:
    def __init__(self, v, e=0): self.v, self.e = Fr(v), Fr(e)
    def round(self, f):                         # f of it, one answer whatever the error
        r = []
        for x in ([self.v - self.e, self.v, self.v + self.e] if self.e else [self.v]):
            try: r.append(f(x))
            except SizeError: r.append(None)
        if len(set(r)) > 1 or r[0] is not None and self.e and f(self.v) == self.v: raise Again
        if r[0] is None: raise SizeError
        return r[0]


class Field:
    def __init__(self, r, name, kind, std):
        self.name, self.kind = name, kind
        self.sd = {'d16': 16, 'd34': 34}.get(kind, 0)
        self.bf = kind in ('comp-2', 'f64', 'comp-1')
        self.signed, self.ed, self.cap = True, None, None
        if self.sd: self.ni, self.nd = self.sd, 0; self.desc = 'float-decimal-%d' % self.sd; return
        if self.bf: self.ni, self.nd = 6, 3; self.desc = {'f64': 'float-binary-64'}.get(kind, kind); return
        if kind == 'native':
            u, b = r.choice([('binary-char', 8), ('binary-short', 16), ('binary-long', 32), ('binary-double', 64)])
            self.signed = r.random() < .7
            self.desc = u + ('' if self.signed else ' unsigned')
            self.cap = (-(1 << b - 1), (1 << b - 1) - 1) if self.signed else (0, (1 << b) - 1)
            self.ni, self.nd = min(len(str(self.cap[1])) - 1, 15), 0; return
        if kind == 'edited':
            nd, w = r.choice([0, 1, 2, 3, 5]), r.randint(2, 9)
            self.ed = r.choice(['-', '+', 'z'])
            self.ni, self.nd, self.signed = w, nd, self.ed != 'z'
            self.desc = 'pic ' + ('%s(%d)' % (self.ed, w) if self.ed != 'z' else 'z(%d)' % (w - 1)) + '9' + ('.' + '9' * nd if nd else '')
            return
        self.signed = r.random() < .75
        big = r.random() < .25
        self.ni = r.randint(1, 14 if big else 7); self.nd = r.choice([0, 0, 1, 2, 2, 3, 4, 6] + [9, 12] * big)
        s = 's' * self.signed
        k = r.random()
        if k < .1: p = r.randint(1, 3); pic = s + '9(%d)%s' % (self.ni, 'p' * p); self.ni += p; self.nd = -p
        elif k < .15: p, n = r.randint(1, 3), r.randint(1, 5); pic = s + 'v%s9(%d)' % ('p' * p, n); self.ni, self.nd = -p, p + n
        elif k < .2: self.ni, self.nd = 0, max(self.nd, 1); pic = s + 'v9(%d)' % self.nd
        else: pic = s + '9(%d)' % self.ni + ('v9(%d)' % self.nd if self.nd else '')
        self.desc = 'pic ' + pic + {'display': r.choice(['', '', ' sign leading', ' sign trailing separate']) if self.signed else ''}.get(kind, ' ' + kind)
        if kind == 'comp-5':
            n = self.ni + self.nd
            b = 8 if n <= 2 else 16 if n <= 4 else 32 if n <= 9 else 64 if n <= 18 else 128
            self.cap = (-(1 << b - 1), (1 << b - 1) - 1) if self.signed else (0, (1 << b) - 1)

    def value(self, r):                         # one it can hold
        if self.bf: return Fr(r.randint(-4000, 4000), r.choice([1, 2, 4, 8]))
        if self.sd:
            n = r.choice([1, 2, 3, 6, 15, min(self.sd, 31), min(self.sd, 31)])           # a literal has 31 digits
            return Fr(r.randint(1 - 10 ** n, 10 ** n - 1)) / 10 ** r.choice([0, min(1, n), min(2, n), max(n - 2, 0), n])
        n = max(self.ni + self.nd, 1)
        k = r.choice([n, n, min(n, 3), r.randint(1, n)])
        x = r.randint(0, 10 ** k - 1)
        if r.random() < .25: x = x // 10 * 10 + 5 if k > 1 else 5
        if r.random() < .1: x = 10 ** n - 1
        if self.cap: x = min(x, self.cap[1])
        if self.signed and r.random() < .4: x = -x
        return Fr(x) / Fr(10) ** self.nd

    def store(self, v, mode, move=False):       # what it holds after, v a V; mode None: no ROUNDED
        if self.bf: raise Again
        if self.sd:
            if v.e and mode == 'prohibited': v.round(lambda x: sig(x, self.sd, 'truncation'))
            x = v.round(lambda x: sig(x, self.sd, 'nearest-even' if mode is None else mode))
            return x
        if v.e and mode == 'prohibited': v.round(lambda x: unit(x * Fr(10) ** self.nd, 'truncation'))
        def f(x):
            n = unit(x * Fr(10) ** self.nd, mode or 'truncation')
            if not self.signed: n = abs(n)
            lo, hi = self.cap or (-10 ** (self.ni + self.nd) + 1, 10 ** (self.ni + self.nd) - 1)
            if not lo <= n <= hi:
                if move: raise Again
                raise SizeError
            return Fr(n) / Fr(10) ** self.nd
        return v.round(f)

    def show(self, x):                          # as DISPLAY has it
        if self.sd:
            if not x: return '0E+00'
            e = expo(x); m = abs(x) / Fr(10) ** e
            s = ''
            while m: d = int(m); s += str(d); m = (m - d) * 10
            return ('-' if x < 0 else '') + s[0] + ('.' + s[1:] if len(s) > 1 else '') + 'E%s%02d' % ('-' if e < 0 else '+', abs(e))
        if self.ed:
            n = abs(x) * 10 ** self.nd; assert n.denominator == 1
            s = str(int(n)).rjust(self.nd + 1, '0')
            if self.nd: s = s[:-self.nd] + '.' + s[-self.nd:]
            sign = '' if self.ed == 'z' else '-' if x < 0 else '+' if self.ed == '+' else ''
            return '[' + (sign + s).rjust(self.ni + (self.ed != 'z') + (self.nd + 1 if self.nd else 0)) + ']'
        n = abs(x) * 10 ** 16
        if n.denominator != 1 or n >= 10 ** 31: raise Again          # past what SHOWN holds
        t = str(int(n)).rjust(31, '0')
        return ('-' if x < 0 else '+') + t[:15] + '.' + t[15:]


class E:                                        # an expression: its text, its precedence, its value in state S with subscript i
    def __init__(self, t, p, f, fs=()): self.t, self.p, self.f, self.fs = t, p, f, frozenset(fs)


def lit(x):
    n, k = abs(x), 0
    while n.denominator != 1: n *= 10; k += 1
    s = str(int(n)).rjust(k, '0')
    if k: s = (s[:-k] or ('0' if k < 31 else '')) + '.' + s[-k:]            # 31 digits at most
    return ('-' if x < 0 else '') + s


class Prog:
    def __init__(self, seed):
        r = self.r = random.Random(seed)
        self.std = r.choice([2002, 2014, 2014, 2023])
        self.sdec = self.std >= 2014 and r.random() < .25
        self.dflt = r.choice(MODES) if r.random() < .35 else None
        kinds = ['display'] * 4 + ['comp', 'comp', 'comp-3', 'comp-3', 'comp-5', 'comp-6', 'native']
        if self.std >= 2014: kinds += ['d16', 'd34'] * 2
        if not self.sdec: kinds += ['comp-2'] + ['f64'] * (self.std >= 2014)
        mk = lambda p, n, ks: [Field(r, '%s%d' % (p, k), r.choice(ks), self.std) for k in range(1, n + 1)]
        self.src = mk('a', 8, kinds)
        self.dst = mk('r', 7, [k for k in kinds if k not in ('comp-2', 'f64')]) + mk('e', 3, ['edited'])
        for f in self.src + self.dst:
            if 'comp-6' in f.desc: f.desc = f.desc.replace('pic s', 'pic '); f.signed = False
        self.init = {f.name: [f.value(r) for _ in range(3)] for f in self.src}
        self.by = {f.name: f for f in self.src + self.dst}
        self.lit, self.stmts = 0, []
        for _ in range(r.randint(8, 16)): self.stmts.append(self.statement())
        self.answer = [l for s in self.stmts for l in s[1]]

    # -- values

    def op(self, x, kind):
        if self.sdec: x = V(sig(x.v, 34, NEAR), x.e)
        if abs(x.v) > 10 ** 30 or 0 < abs(x.v) < Fr(1, 10 ** 30): raise Again
        if kind == 'fx' or kind == 'fl' and (x.v.denominator & (x.v.denominator - 1) or digits(x.v) > 15): x.e += abs(x.v) / 10 ** 13
        n = digits(x.v)
        if n is None and not self.sdec: x.e += Fr(1, 10 ** 14)
        elif n > 34: x.e += abs(x.v) / 10 ** 33
        return x

    def atom(self, live, last=None):
        r = self.r
        if r.random() < .2:
            x = Fr(r.randint(0, 10 ** r.randint(1, 5))) / 10 ** r.randint(0, 3)
            return E(lit(x), 9, lambda S, i: V(x))
        f = r.choice(live) if live and r.random() < .3 else r.choice(self.src)
        s = r.choice(['i', '1', '2', '3'])
        self.subs.add(s)
        return E('%s(%s)' % (f.name, s), 9, lambda S, i: V(S[f.name][(i if s == 'i' else int(s)) - 1]), [f])

    def expr(self, d, live):
        r = self.r
        if d == 0 or r.random() < .2: return self.atom(live)
        k = r.choice('++--**/^n')
        a = self.expr(d - 1, live)
        if k == 'n':
            if a.t[0] == '-': return a
            return E('- ' + (a.t if a.p > 5 else '(%s)' % a.t), 5, lambda S, i: neg(a.f(S, i)), a.fs)
        if k == '^':
            n = r.choice([2, 2, 3])
            def pw(S, i):
                x = a.f(S, i); y = x
                for _ in range(n - 1): y = self.mul(y, x, a.fs)
                return y
            return E('%s ** %d' % (a.t if a.p > 5 else '(%s)' % a.t, n), 4, pw, a.fs)
        b = self.expr(d - 1, live)
        fs = a.fs | b.fs
        p = 3 if k in '*/' else 2
        # an operand's own sign has parentheses: two operators may not meet
        ta = a.t if a.p >= p else '(%s)' % a.t
        tb = b.t if b.p > p and b.p != 5 and b.t[0] != '-' else '(%s)' % b.t
        g = {'+': self.add, '-': lambda x, y, f: self.add(x, neg(y), f), '*': self.mul, '/': self.div}[k]
        return E('%s %s %s' % (ta, k, tb), p, lambda S, i: g(a.f(S, i), b.f(S, i), fs), fs)

    def fl(self, fs, *xs):
        if not any(f.bf for f in fs) or any(f.sd for f in fs): return ''
        return 'fx' if any(x.v.denominator & (x.v.denominator - 1) for x in xs) else 'fl'
    def add(self, x, y, fs): return self.op(V(x.v + y.v, x.e + y.e), self.fl(fs, x, y))
    def mul(self, x, y, fs): return self.op(V(x.v * y.v, abs(x.v) * y.e + abs(y.v) * x.e + x.e * y.e), self.fl(fs, x, y))
    def div(self, x, y, fs, one=False):
        if y.e and abs(y.v) <= y.e * 1000: raise Again
        if not y.v: raise SizeError
        q = x.v / y.v
        e = (x.e + abs(q) * y.e) / (abs(y.v) - y.e)
        if self.sdec or self.fl(fs): return self.op(V(q, e), self.fl(fs))
        if one: return V(q, e)
        if any(f.sd for f in fs): e += abs(q) / 10 ** 34 if (digits(q) or 99) > 34 else 0
        elif (q * 10 ** 9).denominator != 1: e += Fr(1, 10 ** 9)         # nine decimals at least (docs/conformance/arithmetic.md)
        return V(q, e)

    # -- statements

    def rounded(self):
        r, k = self.r, self.r.random()
        if k < .3: return '', None
        if k < .45: return ' rounded', self.dflt or NEAR
        m = r.choice(MODES)
        return ' rounded %s%s' % (r.choice(['mode ', 'mode is ']), m), m

    def dests(self, ed, n=None):
        r = self.r
        L = []
        for f in r.sample([f for f in self.dst if ed or not f.ed], n or r.choice([1, 1, 1, 2, 3])):
            t, m = self.rounded()
            s = r.choice(['i', '1', '2', '3']); self.subs.add(s)
            L.append((f, s, m, '%s(%s)%s' % (f.name, s, t)))
        return L

    def statement(self):
        while True:
            self.subs = set()
            try: return self.simple()
            except (Again, SizeError, ZeroDivisionError): continue

    def simple(self):
        r, n = self.r, self.lit + 1
        loop = r.random() < .35
        k = r.random()
        at = lambda s, i: (i if s == 'i' else int(s)) - 1
        S0 = {f.name: list(v) for f, v in ((f, self.init[f.name]) for f in self.src)}
        start = {f.name: [f.value(r) for _ in range(3)] for f in self.dst if not f.ed}
        S0.update({a: list(v) for a, v in start.items()}); S0.update({f.name: [Fr(0)] * 3 for f in self.dst if f.ed})
        nums = [f for f in self.dst if not f.ed]
        if k < .1:                              # a relation
            a, b, op = self.expr(2, []), self.expr(1, []), r.choice(list(OPS))
            if not a.fs and not b.fs: raise Again
            text = ['if %s %s %s add 1 to ne else add 1 to nk end-if' % (a.t, op, b.t)]
            fs = a.fs | b.fs
            def run(S, i):
                x, y = a.f(S, i), b.f(S, i)
                e = x.e + y.e
                if self.fl(fs) and (not a.fs or not b.fs or any(not f.bf for f in fs)): e += (abs(x.v) + abs(y.v)) / 10 ** 13
                d = x.v - y.v
                if e and abs(d) <= e: raise Again
                return ((d > 0) - (d < 0)) in OPS[op]
            used = []
        elif k < .2:
            a = self.atom(nums)
            D = [(f, s, None, '%s(%s)' % (f.name, s)) for f, s, _, _ in self.dests(True)]
            text = ['move %s to %s' % (a.t, ' '.join(d[3] for d in D))]
            def run(S, i):
                x = a.f(S, i)
                if any(f.bf for f in a.fs) and any(d[0].sd for d in D): raise Again
                for f, s, m, _ in D: S[f.name][at(s, i)] = f.store(x, None, True)
            used = D
        else:
            verb = r.choice(['compute'] * 4 + ['add', 'addg', 'sub', 'subg', 'mul', 'mulg', 'div', 'divg', 'divby', 'rem', 'rem'])
            give = verb in ('compute', 'addg', 'subg', 'mulg', 'divg', 'divby', 'rem')
            D = self.dests(give, 1 if verb == 'rem' else None)
            live = [d[0] for d in D if not d[0].ed]
            rt = ' '.join(d[3] for d in D)
            xs = [self.atom(live) for _ in range(r.choice([1, 1, 2, 3]))]
            y = self.atom(live)
            fs = frozenset().union(*(x.fs for x in xs), y.fs if verb in ('addg', 'subg') else ())
            R = None
            def total(S, i):
                t = xs[0].f(S, i)
                for x in xs[1:]: t = self.add(t, x.f(S, i), fs)
                return t
            if verb == 'compute':
                e = self.expr(r.choice([1, 2, 2, 3]), live)
                fs = e.fs
                text, val = 'compute %s = %s' % (rt, e.t), lambda S, i, old, o: o or e.f(S, i)
            elif verb in ('add', 'sub'):
                text = ('add %s to %s' if verb == 'add' else 'subtract %s from %s') % (' '.join(x.t for x in xs), rt)
                val = lambda S, i, old, o: (o or total(S, i))
            elif verb == 'addg': text, val = 'add %s %s%s giving %s' % (' '.join(x.t for x in xs), r.choice(['', 'to ']), y.t, rt), lambda S, i, old, o: o or self.add(total(S, i), y.f(S, i), fs)
            elif verb == 'subg': text, val = 'subtract %s from %s giving %s' % (' '.join(x.t for x in xs), y.t, rt), lambda S, i, old, o: o or self.add(y.f(S, i), neg(total(S, i)), fs)
            elif verb in ('mul', 'div'): x = xs[0]; fs = x.fs; text, val = ('multiply %s by %s' if verb == 'mul' else 'divide %s into %s') % (x.t, rt), lambda S, i, old, o: o or x.f(S, i)
            elif verb == 'mulg': x = xs[0]; fs = x.fs | y.fs; text, val = 'multiply %s by %s giving %s' % (x.t, y.t, rt), lambda S, i, old, o: o or self.mul(x.f(S, i), y.f(S, i), fs)
            else:
                x = xs[0]; fs = x.fs | y.fs
                text = 'divide %s into %s giving %s' % (x.t, y.t, rt) if verb == 'divg' else 'divide %s by %s giving %s' % (y.t, x.t, rt)
                val = lambda S, i, old, o: o or self.div(y.f(S, i), x.f(S, i), fs, True)
                if verb == 'rem':
                    q = D[0][0]
                    if self.sdec or q.sd or q.cap or any(f.sd or f.bf for f in fs): raise Again
                    rems = [f for f in nums if f is not q and not f.sd]
                    if not rems: raise Again
                    R = r.choice(rems)
                    rs = r.choice(['i', '1', '2', '3']); self.subs.add(rs)
                    text += ' remainder %s(%s)' % (R.name, rs)
            phrase = r.random() < .65
            text = [text]
            if phrase: text = [text[0] + r.choice([' on', '']) + ' size error add 1 to ne end-add' + (' not on size error add 1 to nk end-add' if r.random() < .7 else ''), '    end-' + text[0].split()[0]]
            own = 'not' in text[0].split('size error')[1] if phrase else False
            if any(f.bf for f in fs) and any(d[0].sd for d in D): raise Again
            def run(S, i):
                err, o = False, None
                try:
                    for f, s, m, _ in D:
                        old = V(S[f.name][at(s, i)])
                        o = val(S, i, old, o)
                        if self.sdec: o = V(o.v, 0)
                        a = o
                        al = fs | {f}
                        if verb == 'add': a = self.add(old, o, al)
                        elif verb == 'sub': a = self.add(old, neg(o), al)
                        elif verb == 'mul': a = self.mul(o, old, al)
                        elif verb == 'div': a = self.div(old, o, al, True)
                        try: new = f.store(a, NEAR if m is None and self.fl(al) else m)      # a float's result is rounded (docs/usage.md)
                        except SizeError: err = True; continue
                        if R:
                            sub = f.store(a, None) if f.signed else None
                            if sub is None:
                                if a.v < 0: raise Again
                                sub = f.store(a, None)
                            X, Y = x.f(S, i), y.f(S, i)
                            S[f.name][at(s, i)] = new
                            try: S[R.name][at(rs, i)] = R.store(V(Y.v - sub * X.v), None)
                            except SizeError: err = True
                        else: S[f.name][at(s, i)] = new
                except SizeError: err = True
                if err and not phrase: raise Again
                return ('no' if own else None) if not err else 'ne'
            used = D + ([(R, rs, None, '')] if R else [])
        span = [1, 2, 3] if loop else [1]
        S, ne, no = S0, 0, 0
        for i in span:
            c = run(S, i)
            if c is True or c == 'ne': ne += 1
            elif c is False or c == 'no': no += 1
        for f, *_ in used:
            for x in S[f.name]:
                if not f.sd and not f.ed and (abs(x) >= 10 ** 15 or (x * 10 ** 16).denominator != 1): raise Again
        names = sorted({f.name for f, *_ in used} | {f.name for t in text for f in nums if f.name + '(' in t})
        self.lit += 1
        L = ['*> %d' % n, 'move 0 to ne nk']
        for a in names:
            f = self.by[a]
            if f.ed: L.append('move 0 to %s(1) %s(2) %s(3)' % (a, a, a))
            else: L += ['move %s to %s(%d)' % (lit(v), a, j + 1) for j, v in enumerate(start[a])]
        L += ['perform varying i from 1 by 1 until i > 3'] + ['    ' + t for t in text] + ['end-perform', 'move 1 to i'] if loop else text
        out = ['%d %02d %02d' % (n, ne, no)]
        L.append('display "%d " ne " " nk' % n)
        for a in names:
            f = self.by[a]
            for j in range(3):
                x = S[a][j]
                if f.sd: L.append('display %s(%d)' % (a, j + 1))
                elif f.ed: L.append('display "[" %s(%d) "]"' % (a, j + 1))
                else: L.append('move %s(%d) to sh display sh' % (a, j + 1))
                out.append(f.show(x))
        return L, out

    def about(self, s):                         # the items a statement names
        t = ' '.join(s[0])
        return ['%s %s%s' % (f.name, f.desc, ' = ' + ' '.join(map(lit, self.init[f.name])) if f.name in self.init else '') for f in self.src + self.dst if f.name + '(' in t]

    def source(self, only=None):
        L = ['identification division.', 'program-id. arz.']
        if self.dflt or self.sdec: L += ['options.', '    ' + ('arithmetic is standard-decimal' if self.sdec else '') + (' default rounded mode is ' + self.dflt if self.dflt else '') + '.']
        L += ['data division.', 'working-storage section.', '01 i pic 9(4) comp value 1.', '01 ne pic 99.', '01 nk pic 99.', '01 sh %s.' % SHOWN, '01 tables.']
        for f in self.src + self.dst: L.append('   05 %s %s occurs 3.' % (f.name, f.desc))
        L.append('procedure division.')
        for f in self.src:
            for j, v in enumerate(self.init[f.name]): L.append('    move %s to %s(%d)' % (lit(v), f.name, j + 1))
        for s in only or self.stmts: L += ['    ' + t for t in s[0]]
        return '\n'.join(L + ['    stop run.', ''])


def neg(x): return V(-x.v, x.e)


if __name__ == '__main__':
    cobfn.Prog, cobfn.__doc__ = Prog, __doc__
    sys.exit(cobfn.main('cobarith'))
