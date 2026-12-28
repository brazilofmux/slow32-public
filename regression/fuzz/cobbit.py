#!/usr/bin/env python3
"""cobbit.py -- random boolean data through s32-cobc (cobol ISSUES-173).

Records of PICTURE 1 items -- USAGE BIT, DISPLAY and NATIONAL, bit groups,
tables of them, ALIGNED and SYNCHRONIZED, character items between -- and
statements over them: MOVE, COMPUTE and relations of boolean expressions, simple
conditions, condition-names, SET, INITIALIZE, EVALUATE, the two functions, with
subscripts and reference modification literal and computed.  The model is a list
of bits laid out by 8.5.1.6.3 of the 2023 text; after a statement every bit of
every record it names must be the model's, the unused ones included.

  cobbit.py run [-n N] [-s FIRST] [-j J] [--emu E]
  cobbit.py show SEED
  cobbit.py reduce SEED [-o F]
"""
import sys, random
import cobfn


class Again(Exception): pass

W = {'bit': 1, 'disp': 8, 'nat': 16, 'x': 8, 'grp': 1}      # bits to a position
USAGE = {'bit': ' usage bit', 'disp': '', 'nat': ' usage national'}


class Item:
    def __init__(self, name, kind, n, off, dims, desc, lvl):
        self.name, self.kind, self.n, self.off, self.dims, self.desc, self.lvl = name, kind, n, off, dims, desc, lvl
        self.c88, self.val, self.bitgrp = [], None, False
    bool_ = property(lambda s: s.kind in ('bit', 'disp', 'nat'))


def up(x): return (x + 7) // 8 * 8


class Rec:                                      # an 01 record, its items laid out as they are made
    def __init__(self, p, name):
        self.p, self.name, self.items = p, name, []
        r = p.r
        self.top = r.random() < .15              # the record itself a bit group
        end = self.level(5, 0, [], r.randint(2, 6), self.top, 2)
        self.size = up(end)
        top = Item(name, 'bit' if self.top else 'grp', end if self.top else self.size, 0, [], ' group-usage bit' if self.top else '', 1)
        top.bitgrp = self.top
        self.items.insert(0, top)

    def level(self, lvl, at, dims, count, inbit, depth):        # the items of a group from bit `at`; where they end
        r, run = self.p.r, True                                  # run: the next bit item takes the next bit
        for _ in range(count):
            bitdim = any(d[1] % 8 or d[2] for d in dims)
            occ = r.choice([3, 4, 5]) if r.random() < .3 and len(dims) < 2 else 0
            what = r.random()
            name = '%s-%d' % (self.name, len(self.items) + 1)
            o = ' occurs %d' % occ if occ else ''
            if depth and what < .2:                             # a group
                bg = inbit or r.random() < .55
                if bg and occ and bitdim: occ, o = 0, ''
                al = bg and r.random() < .15
                if not bg or al or not run: at = up(at)
                here = len(self.items); self.items.append(None)
                d = [occ, 0, bg]
                n = self.level(lvl + 5, at, dims + [d] if occ else dims, r.randint(1, 3), bg, 0 if bg and occ else depth - 1) - at
                if not bg: n = up(n)
                step = up(n) if al else n
                d[1] = step
                it = Item(name, 'bit' if bg else 'grp', n, at, dims + [d] if occ else dims, (' group-usage bit' if bg else '') + (' aligned' if al else '') + o, lvl)
                it.bitgrp = bg
                self.items[here] = it
                at += step * (occ or 1) if not al else step * ((occ or 1) - 1) + n
                run = bg
                continue
            kind = 'bit' if inbit or what < .7 else r.choice(['disp', 'nat', 'x'])
            if kind == 'bit' and occ and bitdim: occ, o = 0, ''
            n = r.choice([1, 1, 2, 3, 4, 5, 7, 8, 9, 12, 17] if kind == 'bit' else [1, 1, 2, 3, 5])
            how = r.choice(['aligned', 'synchronized'] + ['aligned'] * inbit) if kind == 'bit' and r.random() < .18 else ''
            if inbit and how == 'synchronized': how = ''
            if kind != 'bit' or how or not run: at = up(at)
            w = n * W[kind]
            step = up(w) if how else w
            pic = ' pic x(%d)' % n if kind == 'x' else ' pic 1(%d)%s' % (n, USAGE[kind] if not inbit or r.random() < .5 else '')
            it = Item(name, kind, n, at, dims + [[occ, step, kind == 'bit']] if occ else dims, pic + (' ' + how if how else '') + o, lvl)
            if kind != 'x' and r.random() < .4: it.val = self.p.bits(r.randint(1, n))
            if kind != 'x':
                for k in range(r.choice([0, 0, 1, 2])): it.c88.append(('c%s-%d' % (name, k + 1), [self.p.bits(r.randint(1, n)) for _ in range(r.choice([1, 1, 2]))]))
            self.items.append(it)
            at += step * ((occ or 1) - 1) + (step if how == 'synchronized' else w)
            run = kind == 'bit' and how != 'synchronized'
        return at

    def source(self):
        L = []
        for it in self.items:
            v = ' value b"%s"' % it.val if it.val else ''
            L.append('%s%02d %s%s%s.' % (' ' * (it.lvl // 2), it.lvl, it.name, it.desc, v))
            L += ['%s88 %s value %s.' % (' ' * (it.lvl // 2 + 2), n, ' '.join('b"%s"' % x for x in vs)) for n, vs in it.c88]
        n = self.size // 8
        return L + ['01 x%s redefines %s pic x(%d).' % (self.name, self.name, n), '01 y%s redefines %s.' % (self.name, self.name), '   05 z%s pic x occurs %d.' % (self.name, n)]


def put(S, at, kind, s):
    b = s if W[kind] == 1 else ''.join(format(ord(c), '0%db' % W[kind]) for c in s)
    S[at:at + len(b)] = b


def get(S, at, kind, n):
    w = W[kind]
    b = ''.join(S[at:at + n * w])
    return b if w == 1 else ''.join(chr(int(b[k:k + w], 2)) for k in range(0, len(b), w))


class Ref:                                      # an item with its subscripts and its part
    def __init__(self, p, rec, it, part=True):
        r = p.r
        self.rec, self.it, self.subs, self.part, t = rec, it, [], None, it.name
        for occ, step, _ in it.dims:
            c = [(str(k), lambda i, k=k: k) for k in range(1, occ + 1)] + [('i', lambda i: i), ('j', lambda i: 2), ('i', lambda i: i), ('j - 1', lambda i: 1)]
            if occ > 3: c += [('i + 1', lambda i: i + 1), ('j + i - 1', lambda i: i + 1)]
            s, f = r.choice(c)
            self.subs.append((f, step))
            t += ('(' if len(self.subs) == 1 else ' ') + s
        self.name = t + (')' if it.dims else '')
        t = self.name
        if part and it.kind != 'grp' and it.n > 1 and r.random() < .3:
            a = r.randint(1, it.n); n = r.randint(1, it.n - a + 1)
            st, sf = r.choice([(str(a), lambda i: a)] * 2 + [('j', lambda i: 2), ('i', lambda i: i)] * (it.n >= 4))
            top = it.n - max(sf(i) for i in (1, 2, 3)) + 1
            ln, lf = r.choice([(str(min(n, top)), lambda i: min(n, top)), ('', lambda i: it.n - sf(i) + 1)] + [('j', lambda i: 2), ('j - 1', lambda i: 1)] * (top >= 2))
            t += '(%s:%s)' % (st, ln)
            self.part = sf, lf
        self.t, self.kind = t, it.kind

    def at(self, i):
        a, n = self.it.off + sum((f(i) - 1) * s for f, s in self.subs), self.it.n
        if self.part: a, n = a + (self.part[0](i) - 1) * W[self.kind], self.part[1](i)
        return a, n

    def get(self, S, i): a, n = self.at(i); return get(S[self.rec.name], a, self.kind, n)

    def put(self, S, i, s):                     # aligned left, zeros or spaces after
        a, n = self.at(i)
        put(S[self.rec.name], a, self.kind, (s + (' ' if self.kind == 'x' else '0') * n)[:n])

    def span(self, i): a, n = self.at(i); return a, a + n * W[self.kind]

    def len(self): return {self.at(i)[1] for i in (1, 2, 3)}


class All(str): pass                            # an ALL literal, as long as what it meets


def meet(a, b):
    n = max(0 if isinstance(x, All) else len(x) for x in (a, b))
    f = lambda x: (x * n)[:n] if isinstance(x, All) else x.ljust(n, '0')
    return f(a), f(b)


OPS = {'b-and': (3, lambda a, b: a & b), 'b-xor': (2, lambda a, b: a ^ b), 'b-or': (1, lambda a, b: a | b)}


class E:
    def __init__(self, t, p, f, refs=(), all_=False, one=False): self.t, self.p, self.f, self.refs, self.all, self.one = t, p, f, list(refs), all_, one


class Prog:
    def __init__(self, seed):
        r = self.r = random.Random(seed)
        self.std = r.choice([2002, 2014, 2023, 2023])
        self.recs = [Rec(self, 'r%d' % k) for k in range(1, 5)]
        self.stmts, self.n = [self.start()], 0
        for _ in range(r.randint(10, 18)): self.stmts.append(self.statement())
        self.answer = [l for s in self.stmts for l in s[1]]

    def bits(self, n): return ''.join(self.r.choice('01') for _ in range(n))

    def dump(self, recs, S):
        L, out = [], []
        for c in recs:
            L += ['display "%s" with no advancing' % c.name, 'perform varying k from 1 by 1 until k > %d' % (c.size // 8),
                  '    compute o = function ord(z%s(k)) - 1 display " " o with no advancing' % c.name, 'end-perform', 'display " ."']
            out.append(c.name + ''.join(' %03d' % int(''.join(S[c.name][k:k + 8]), 2) for k in range(0, c.size, 8)) + ' .')
        return L, out

    def walk(self, it, base=()):                # the starts of every occurrence
        ats = [it.off]
        for occ, step, _ in it.dims: ats = [a + k * step for a in ats for k in range(occ)]
        return ats

    def start(self):                            # the VALUEs; the rest is set, so that only they are asked about
        L, out = [], []
        for c in self.recs:
            for it in c.items:
                if it.val:
                    n = 1
                    for d in it.dims: n = 1
                    ref = it.name + ('(%s)' % ' '.join(str(d[0]) for d in it.dims) if it.dims else '')
                    L.append('display "%s " %s' % (it.name, ref)); out.append('%s %s' % (it.name, it.val.ljust(it.n, '0')))
        return L, out

    def fresh(self, c):                         # a record's bits: random where they may be, what each item may hold where it may not
        r, S = self.r, list(self.bits(c.size))
        for it in c.items:
            for a in self.walk(it):
                if it.kind == 'x': put(S, a, 'x', ''.join(r.choice('01AbZ ') for _ in range(it.n)))
                elif it.kind in ('disp', 'nat'): put(S, a, it.kind, self.bits(it.n))
        return S

    def ref(self, ok, part=True):
        c = self.r.choice(self.recs)
        xs = [it for it in c.items if ok(it)]
        if not xs: raise Again
        return Ref(self, c, self.r.choice(xs), part)

    def bref(self, ok=lambda it: True): return self.ref(lambda it: it.bool_ and ok(it))

    # -- expressions

    def atom(self, all_=True):
        r, x = self.r, self.r.random()
        if x < .18: s = self.bits(r.choice([1, 2, 3, 5, 8, 12])); return E('b"%s"' % s, 9, lambda S, i: s, one=len(s) == 1)
        if x < .22: s = self.bits(4); return E('bx"%x"' % int(s, 2), 9, lambda S, i: s)
        if x < .29 and all_: s = self.bits(r.choice([1, 2, 3])); return E('all b"%s"' % s, 9, lambda S, i: All(s), all_=True)
        if x < .33 and self.std >= 2002:
            n, v = r.randint(1, 12), r.randint(0, 5000)
            return E('function boolean-of-integer(%d %d)' % (v, n), 9, lambda S, i: format(v, 'b').rjust(n, '0')[-n:])
        a = self.bref()
        return E(a.t, 9, lambda S, i: a.get(S, i), [a], one=a.len() == {1} and (a.it.n == 1 or ':1)' in a.t))

    def expr(self, depth, all_=True):
        r = self.r
        if not depth or r.random() < .2: return self.atom(all_)
        k = r.random()
        if k < .2:
            a = self.expr(depth - 1, all_)
            if a.t.startswith('b-not'): raise Again             # B-NOT B-NOT is no permissible pair
            inv = lambda s: type(s)(s.translate({48: '1', 49: '0'}))
            return E('b-not ' + self.par(a, 4), 4, lambda S, i: inv(a.f(S, i)), a.refs, a.all, a.one)
        if k < .4 and self.std >= 2023:
            a, op, c = self.expr(depth - 1, False), r.choice(['l', 'r', 'lc', 'rc']), r.choice([1, 1, 2, 3, 7, 20, 'j', 'i', 0])
            def f(S, i):
                s, n = a.f(S, i), {'i': i, 'j': 2}.get(c, c)
                m = n % len(s)
                return {'lc': s[m:] + s[:m], 'rc': s[len(s) - m:] + s[:len(s) - m], 'l': (s + '0' * n)[-len(s):], 'r': ('0' * n + s)[:len(s)]}[op]
            return E('(%s b-shift-%s %s)' % (self.par(a, 9), op, c), 9, f, a.refs, one=a.one)
        op = r.choice(list(OPS)); p, g = OPS[op]
        a = self.expr(depth - 1); b = self.expr(depth - 1, not a.all)
        def f(S, i):
            x, y = meet(a.f(S, i), b.f(S, i))
            return ''.join(str(g(int(c), int(d))) for c, d in zip(x, y))
        return E('%s %s %s' % (self.par(a, p), op, self.par(b, p + 1)), p, f, a.refs + b.refs, one=(a.one or a.all) and (b.one or b.all))

    def par(self, e, p): return '(%s)' % e.t if e.p < p or self.r.random() < .15 else e.t

    def cond(self, depth=1):
        r, k = self.r, self.r.random()
        if depth and k < .3:
            a, b, op = self.cond(0), self.cond(0), r.choice(['and', 'or'])
            return E('(%s) %s (%s)' % (a.t, op, b.t), 0, (lambda S, i: a.f(S, i) and b.f(S, i)) if op == 'and' else lambda S, i: a.f(S, i) or b.f(S, i), a.refs + b.refs)
        if k < .4:
            a = self.bref(lambda it: it.c88 and True)
            a = Ref(self, a.rec, a.it, False)
            nm, vs = r.choice(a.it.c88)
            return E(nm + a.name[len(a.it.name):], 0, lambda S, i: any(len(set(meet(a.get(S, i), v))) == 1 for v in vs), [a])
        if k < .6:
            e = self.expr(r.choice([0, 1, 1, 2]), False)
            if not e.one or e.t[:2] == 'b"': raise Again
            return E(r.choice(['', 'not ']) + self.par(e, 9), 0, None, e.refs).with_(lambda t: (lambda S, i: (e.f(S, i) == '1') != t.startswith('not ')))
        if k < .7:
            a = self.ref(lambda it: it.kind == 'x')
            n = r.choice(['', 'not '])
            return E('%s is %sboolean' % (a.t, n), 0, lambda S, i: (not set(a.get(S, i)) - {'0', '1'}) != bool(n), [a])
        a = self.expr(r.choice([0, 0, 1, 2]), False); b = self.expr(r.choice([0, 0, 1, 2])) if r.random() < .9 else E('zero', 9, lambda S, i: All('0'))
        if not a.refs: raise Again
        t, eq = r.choice([('=', 1), ('is equal to', 1), ('not =', 0), ('is not equal to', 0), ('<>', 0)])
        return E('%s %s %s' % (a.t, t, b.t), 0, lambda S, i: (len(set(meet(a.f(S, i), b.f(S, i)))) == 1) == bool(eq), a.refs + b.refs)

    # -- statements

    def statement(self):
        while True:
            try: return self.simple()
            except Again: pass

    def simple(self):
        r = self.r
        loop = r.random() < .3
        kind = r.choice(['move'] * 4 + ['compute'] * 5 + ['if'] * 5 + ['init', 'init', 'set', 'evaluate', 'int', 'length', 'group'])
        refs, out, tail = [], [], None
        prints = False
        if kind == 'move':
            k = r.random()
            if k < .2: s = r.choice(['zero', 'all b"%s"' % self.bits(3), 'b"%s"' % self.bits(r.randint(1, 9))]); a = None
            elif k < .35: a = self.ref(lambda it: it.kind == 'x')
            else: a = self.bref()
            to = [self.ref(lambda it: it.bool_ or it.kind == 'x' and a is not None and a.kind != 'x') for _ in range(r.choice([1, 1, 1, 2, 3]))]
            text = ['move %s to %s' % (a.t if a else s, ' '.join(x.t for x in to))]
            refs = to + ([a] if a else [])
            def run(S, i):
                if a:
                    v = a.get(S, i)
                    if a.kind == 'x' and set(v) - {'0', '1'}: raise Again               # incompatible data
                    for x in to:
                        p, q = a.span(i), x.span(i)
                        if x.rec is a.rec and p != q and p[0] < q[1] and q[0] < p[1]: raise Again       # overlapping operands
                elif s == 'zero': v = '0' * 99
                elif s[0] == 'a': v = s[-4:-1] * 300
                else: v = s[2:-1]
                for x in to: x.put(S, i, v)
        elif kind == 'compute':
            e, to = self.expr(r.choice([0, 1, 2, 2, 3]), False), [self.bref() for _ in range(r.choice([1, 1, 1, 2]))]
            if e.p == 9 and e.t[0] != '(':
                if any(x.rec is y.rec for x in to for y in e.refs): raise Again
            text, refs = ['compute %s = %s' % (' '.join(x.t for x in to), e.t)], to + e.refs
            def run(S, i):
                v = e.f(S, i)
                for x in to: x.put(S, i, v)
        elif kind == 'if':
            c = self.cond(); refs, prints = c.refs, True
            text = r.choice([['if %s display "yes" else display "no" end-if' % c.t], ['evaluate true when %s display "yes" when other display "no" end-evaluate' % c.t]])
            def run(S, i): out.append('yes' if c.f(S, i) else 'no')
        elif kind == 'evaluate':
            a, bs = self.bref(), [self.atom(False) for _ in range(3)]
            refs, prints = [a] + [x for b in bs for x in b.refs], True
            text = ['evaluate %s' % a.t] + ['    when %s display "w%d"' % (b.t, k) for k, b in enumerate(bs)] + ['    when other display "wo"', 'end-evaluate']
            def run(S, i):
                for k, b in enumerate(bs):
                    if len(set(meet(a.get(S, i), b.f(S, i)))) == 1: out.append('w%d' % k); return
                out.append('wo')
        elif kind == 'set':
            a = self.bref(lambda it: it.c88 and True); a = Ref(self, a.rec, a.it, False); refs = [a]
            nm, vs = r.choice(a.it.c88)
            text = ['set %s to true' % (nm + a.name[len(a.it.name):])]
            def run(S, i): a.put(S, i, vs[0])
        elif kind == 'int':
            a = self.bref(lambda it: it.n < 30); refs, prints = [a], True
            text = ['compute o9 = function integer-of-boolean(%s)' % a.t, 'display o9']
            def run(S, i): out.append('%09d' % int(a.get(S, i), 2))
        elif kind == 'length':
            a = self.bref(); refs, prints = [a], True
            text = ['compute o9 = function length(%s)' % a.t, 'display o9 " " %s' % a.t]
            def run(S, i): out.append('%09d %s' % (a.at(i)[1], a.get(S, i)))
        elif kind == 'group':                   # a group and a group: bytes
            a, b = self.ref(lambda it: it.kind == 'grp'), self.ref(lambda it: it.kind == 'grp')
            if a.rec is b.rec: raise Again
            refs = [a, b]
            text = ['move %s to %s' % (a.t, b.t)]
            def run(S, i):
                p, q = a.span(i), b.span(i)
                v = S[a.rec.name][p[0]:p[1]]
                n = q[1] - q[0]
                S[b.rec.name][q[0]:q[1]] = (v + list('00100000') * (n // 8))[:n]
        else:
            a = self.ref(lambda it: True, False); refs = [a]
            lit = self.bits(r.randint(1, 6)) if r.random() < .3 else None
            if lit and (a.it.kind == 'x'): raise Again
            text = ['initialize %s' % a.t + (' replacing boolean data by b"%s"' % lit if lit else '')]
            def run(S, i):
                if a.kind != 'grp' and not a.it.bitgrp: a.put(S, i, lit or ''); return
                m, T = a.span(i), S[a.rec.name]         # a bit group too is its items here (8.5.1.3, D.10)
                for it in a.rec.items:
                    if it.kind == 'grp' or it.bitgrp: continue
                    if lit and it.kind == 'x': continue
                    for p in self.walk(it):
                        if m[0] <= p < m[1]: put(T, p, it.kind, ((lit or '') + (' ' if it.kind == 'x' else '0') * it.n)[:it.n])
        used = [c for c in self.recs if any(x.rec is c for x in refs)]
        S = {c.name: self.fresh(c) for c in used}
        L = ['move x"%s" to x%s' % ('%0*x' % (c.size // 4, int(''.join(S[c.name]), 2)), c.name) for c in used]
        for i in ([1, 2, 3] if loop else [1]): run(S, i)
        self.n += 1
        L = ['display "%d"' % self.n] + L
        L += ['perform varying i from 1 by 1 until i > 3'] + ['    ' + t for t in text] + ['end-perform', 'move 1 to i'] if loop else text
        d, o = self.dump(used, S)
        return L + d, [str(self.n)] + out + o

    def about(self, s):                         # the records a statement names, and where the model has each item: byte, bit
        t = ' '.join(s[0])
        return [l for c in self.recs if 'x%s' % c.name in t for l in ['%s%02d %s%s @%d.%d' % (' ' * (it.lvl // 2), it.lvl, it.name, it.desc, it.off // 8, it.off % 8) for it in c.items]]

    def source(self, only=None):
        L = ['identification division.', 'program-id. btz.', 'data division.', 'working-storage section.', '01 i pic 9(4) comp value 1.', '01 j pic 9(4) comp value 2.', '01 k pic 9(4) comp.', '01 o pic 999.', '01 o9 pic 9(9).']
        for c in self.recs: L += c.source()
        L.append('procedure division.')
        for s in only or self.stmts: L += ['    ' + t for t in s[0]]
        return '\n'.join(L + ['    stop run.', ''])


def with_(self, g): self.f = g(self.t); return self
E.with_ = with_

if __name__ == '__main__':
    cobfn.Prog, cobfn.__doc__ = Prog, __doc__
    sys.exit(cobfn.main('cobbit'))
