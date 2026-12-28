#!/usr/bin/env python3
"""cobcall.py -- random COBOL 2002 programs of CALLs and user functions, each with one answer.

Each seed writes a handful of programs and functions, in two source files, a
main program that activates them, and the lines they must print.  Parameters
are text, ANY LENGTH text, groups, tables and numbers of every usage, BY
REFERENCE, BY CONTENT and BY VALUE, some OPTIONAL and OMITTED or left off or
handed on; arguments are items, elements, fields, slices, literals,
expressions and other functions' results.  Programs are called by literal, by
identifier, through the REPOSITORY (where arguments are converted) and AS
NESTED; they are RECURSIVE, INITIAL or plain, are CANCELed, keep
WORKING-STORAGE between calls and get new LOCAL-STORAGE for each, share an
EXTERNAL record and, contained ones, a GLOBAL item, and give results with
RETURNING.

The model runs the same statements on storage kept as bytes, so an item passed
twice, or a group and one of its fields, is the same storage in both (ISO/IEC
1989:2023 14.2.3, 14.6.2.3, 14.8.2, 14.9.4, 8.4.3.2.4).  What the text leaves
open is drawn again: operands that overlap without being the same item, a
RETURNING item that is an argument too.

  cobcall.py run [-n N] [-s FIRST] [-j JOBS] [--emu EMULATOR]
  cobcall.py show SEED           the program and what it must print
  cobcall.py reduce SEED [-o F]  the fewest statements that fail
"""
import argparse, concurrent.futures as cf, os, random, shutil, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
STEPS, LINES = 1500, 700                        # a run's most statements and lines

# kind: (description, bytes, decimals, signed, may go BY VALUE)
NUM = {
    'd': ('pic 9(4)', 4, 0, 0, 1), 'sd': ('pic s9(4)', 4, 0, 1, 1), 'dv': ('pic s9(3)v99', 5, 2, 1, 0), 'sl': ('pic s9(4) sign leading separate', 5, 0, 1, 0),
    'st': ('pic s9(3)v9 sign trailing separate', 5, 1, 1, 0), 'b2': ('pic s9(4) comp', 2, 0, 1, 1), 'b4': ('pic s9(7)v99 comp', 4, 2, 1, 0), 'u2': ('pic 9(4) comp', 2, 0, 0, 1),
    'c5': ('pic s9(9) comp-5', 4, 0, 1, 1), 'bl': ('binary-long', 4, 0, 1, 1), 'bs': ('binary-short', 2, 0, 1, 1), 'b8': ('pic s9(12) comp', 8, 0, 1, 0),
    'p3': ('pic s9(5) comp-3', 3, 0, 1, 0), 'pv': ('pic s9(4)v99 comp-3', 4, 2, 1, 0), 'f2': ('comp-2', 8, 0, 1, 0), 'dp': ('pic 9', 1, 0, 0, 0),
}
INT = {'dp': 1, 'dv': 3, 'st': 3, 'b4': 7, 'c5': 9, 'bl': 9, 'b8': 12, 'p3': 5, 'f2': 9}          # integer digits, where they are not 4
KINDS = [k for k in NUM if k != 'dp']


class Again(Exception): pass
class Goback(Exception): pass


class D:                                        # a description: 'x' text, 'a' ANY LENGTH text, 'g' a group, 't' a group of one table, or a kind of NUM
    def __init__(self, t, n=0, fields=()): self.t, self.fields = t, fields; self.n = n if t in 'xa' else sum(f.n for _, f in fields) if t == 'g' else 3 * fields[0][1].n if t == 't' else NUM[t][1]
    def key(self): return (self.t, self.n, tuple((a, f.key()) for a, f in self.fields))
    def num(self): return self.t in NUM
    def text(self): return self.t in 'xa' if len(self.t) == 1 else False


class Item:
    def __init__(self, d, buf, off=0, n=None): self.d, self.buf, self.off, self.n = d, buf, off, d.n if n is None else n
    def raw(self): return bytes(self.buf[self.off:self.off + self.n])
    def get(self):                              # a text, or a number in hundredths
        return int.from_bytes(self.raw(), 'big', signed=True) * (1 if NUM[self.d.t][2] else 100) if self.d.num() else self.raw().decode()
    def put(self, v):
        if self.d.num():
            _, _, dec, s, _ = NUM[self.d.t]
            q = 10 ** (2 - dec)
            if abs(v) >= 100 * 10 ** INT.get(self.d.t, 4): raise Again       # more digits than it has
            v = (abs(v) // q * q) * (-1 if v < 0 and s else 1)
            b = pack(v if dec else v // 100, self.n)
        else: b = v[:self.n].ljust(self.n).encode()
        self.buf[self.off:self.off + self.n] = b
    def part(self, i):                          # field i of a group, element i (from 0) of a table
        d = self.d
        if d.t == 't': return Item(d.fields[0][1], self.buf, self.off + i * d.fields[0][1].n)
        return Item(d.fields[i][1], self.buf, self.off + sum(f.n for _, f in d.fields[:i]))
    def meets(self, o): return self.buf is o.buf and self.off < o.off + o.n and o.off < self.off + self.n
    def same(self, o): return self.buf is o.buf and self.off == o.off and self.n == o.n and self.d.key() == o.d.key()


def pack(v, n):
    # the model's own coding, whole numbers or hundredths: nothing shows a number's bytes
    try: return v.to_bytes(n, 'big', signed=True)
    except OverflowError: raise Again
def fresh(d, v=None):
    it = Item(d, bytearray(d.n))
    if d.t in ('g', 't'):
        for i in range(3 if d.t == 't' else len(d.fields)): it.part(i).put(v[i])
    else: it.put(v if v is not None else 0 if d.num() else '')
    return it
def rem(a, b): return (abs(a) % abs(b)) * (-1 if a < 0 else 1)
def lit(v): return ('-' if v < 0 else '') + ('%d' % (abs(v) // 100) if v % 100 == 0 else ('%d.%02d' % (abs(v) // 100, abs(v) % 100)).rstrip('0'))
def edited(v): return (('-' if v < 0 else '') + '%d.%02d' % (abs(v) // 100, abs(v) % 100)).rjust(9)


class Unit:
    def __init__(self, i, name, kind):
        self.i, self.name, self.kind = i, name, kind                    # 'main', 'prog', 'func', 'nest'
        self.params, self.ws, self.ls, self.ret, self.body, self.attr = [], [], [], None, [], ''
        self.kids, self.parent, self.depth, self.file = [], None, False, 0


class P:                                        # a parameter
    def __init__(self, name, d, val, opt): self.name, self.d, self.val, self.opt = name, d, val, opt


class R:                                        # a reference: its text, its description, and the item it is in an activation
    def __init__(self, t, d, f, var=False): self.t, self.d, self.f, self.var = t, d, f, var


class S:                                        # a statement: its lines, what it does, the statements inside it
    def __init__(self, text, run, inner=()): self.text, self.run, self.inner = text, run, inner


class Prog:
    def __init__(self, seed):
        self.seed = seed
        for k in range(200):
            self.rng = random.Random(seed * 1000 + k)
            self.build()
            try: self.answer = self.execute(); return
            except Again: pass
        raise RuntimeError('no program')

    # -- what there is

    def num(self): return D(self.rng.choice(KINDS))
    def group(self):
        r = self.rng
        if r.random() < .4: return D('t', fields=[('e', self.num() if r.random() < .6 else D('x', r.randint(1, 6)))])
        return D('g', fields=[('f%d' % i, self.num() if r.random() < .5 else D('x', r.randint(1, 7))) for i in range(r.randint(1, 3))])
    def desc(self):
        k = self.rng.random()
        return self.rng.choice(self.common) if k < .75 else self.num() if k < .87 else D('x', self.rng.randint(1, 12)) if k < .95 else self.group()
    def value(self, d):
        r = self.rng
        if d.t in ('g', 't'): return [self.value(f) for _, f in (d.fields * 3 if d.t == 't' else d.fields)]
        if d.num(): return self.number(d)
        return ''.join(r.choice('abcdeXYZ -') for _ in range(r.randint(1, max(1, d.n))))
    def number(self, d=None):
        r = self.rng
        v = r.choice([0, 1, 2, 5, 96, r.randint(0, 96)]) * 100
        if d is None or NUM[d.t][2]: v += r.choice([0, 0, 0, 50, 25, 10]) if d is None or NUM[d.t][2] == 2 else r.choice([0, 50, 10])
        return v if d is not None and not NUM[d.t][3] or r.random() < .6 else -v

    def build(self):
        r = self.rng
        self.common = [self.num() for _ in range(3)] + [D('x', r.randint(1, 9)) for _ in range(2)] + [self.group() for _ in range(r.randint(0, 2))]
        self.ext = [('xi', D('d')), ('xn', self.num()), ('xt', D('x', 6))]
        n = r.randint(2, 6)
        self.units = [Unit(0, 'main', 'main')]
        for i in range(1, n + 1):
            k = r.choice(['prog', 'prog', 'func', 'func', 'nest'])
            u = Unit(i, 'u%d' % i, k)
            if k == 'nest':
                u.parent = r.choice([x for x in self.units if x.kind in ('main', 'prog') and x.attr != 'recursive'])
                u.parent.kids.append(u)
            u.file = r.randint(0, 1)
            if k == 'func' or k == 'prog' and r.random() < .3: u.attr = 'recursive'; u.depth = r.random() < .5
            elif r.random() < .25: u.attr = 'initial'
            self.signature(u)
            self.units.append(u)
        for u in self.units: self.storage(u)
        for u in reversed(self.units): self.write(u)

    def signature(self, u):
        r = self.rng
        if u.depth: u.params.append(P('dp', D('dp'), False, False))
        for j in range(r.choice([0, 1, 1, 2, 2, 3, 4, 6, 10])):
            d = self.desc()
            if d.t == 'x' and u.kind in ('func', 'nest') and r.random() < .3: d = D('a')
            val = d.num() and NUM[d.t][4] and r.random() < .3
            u.params.append(P('p%d' % j, d, val, not val and r.random() < .2))
        if u.kind == 'func' or r.random() < .4: u.ret = self.rng.choice(self.common) if r.random() < .8 else self.desc()
        if u.kind == 'func' and u.ret.t in ('g', 't'): u.ret = r.choice([d for d in self.common if d.t not in ('g', 't')])

    def storage(self, u):
        r = self.rng
        u.ws = [('w%d' % j, d, self.value(d)) for j, d in enumerate([self.desc() for _ in range(r.randint(1, 4 if u.i else 7))] + (list(self.common) if not u.i else []))]
        u.ls = [('l%d' % j, d, self.value(d)) for j, d in enumerate(self.desc() for _ in range(r.randint(0, 2)))]
        u.glob = ('gl%d' % u.i, self.rng.choice([d for d in self.common if d.t not in ('g', 't')])) if u.kids else None
        if u.glob: u.glob += (self.value(u.glob[1]),)

    # -- references

    def top(self, name, d): return R(name, d, lambda e, n=name: e[n])
    def refs(self, u, more=()):
        """what a statement of u may name; `more`: OPTIONAL parameters known to be there"""
        L = [self.top(p.name, p.d) for p in u.params if p.name != 'dp' and (not p.opt or p.name in more)]
        L += [self.top(a, d) for a, d, _ in u.ws + u.ls] + [self.top(a, d) for a, d in self.ext if a != 'xi']
        if u.ret: L.append(self.top('rs', u.ret))
        if u.glob: L.append(self.top(u.glob[0], u.glob[1]))
        if u.parent: L.append(self.top(u.parent.glob[0], u.parent.glob[1]))
        out = []
        for x in L:
            out.append(x)
            if x.d.t == 'g': out += [R('%s of %s' % (a, x.t), f, lambda e, x=x, i=i: x.f(e).part(i)) for i, (a, f) in enumerate(x.d.fields)]
            if x.d.t == 't':
                f = x.d.fields[0][1]
                k = self.rng.randint(1, 3)
                out.append(R('e of %s (%d)' % (x.t, k), f, lambda e, x=x, k=k: x.f(e).part(k - 1)))
                out.append(R('e of %s (xi)' % x.t, f, lambda e, x=x: x.f(e).part(self.index(e)), True))
        return out
    def index(self, e):
        v = e['xi'].get() // 100
        if not 1 <= v <= 3: raise Again
        return v - 1
    def pick(self, refs, f):
        L = [x for x in refs if f(x)]
        return self.rng.choice(L) if L else None

    # -- operands: (text, a function of the activation giving the value)

    def number_op(self, u, refs, d=None, deep=1):
        """a numeric operand whose value d can take; an expression of items, or literals"""
        r = self.rng
        whole = d is not None and d.t == 'f2'
        ok = lambda x: x.d.num() and not (whole and NUM[x.d.t][2])
        k = r.random()
        a = self.pick(refs, ok)
        if k < .25 or a is None:
            v = self.number(d or D('b4'))
            return lit(v), lambda e: v
        if k < .5 or not deep: return a.t, lambda e: a.f(e).get()
        b, m, c, q = self.pick(refs, ok), r.randint(1, 5), r.randint(-20, 20) * 100, r.choice([7, 41, 97])
        if whole or r.random() < .7:
            return 'function rem(%s * %d %s %s %s %d, %d)' % (a.t, m, r.choice('+'), b.t, '-' if c < 0 else '+', abs(c) // 100, q), lambda e: self.whole(a, b, rem(a.f(e).get() * m + b.f(e).get() + c, q * 100))
        return '%s + 1' % a.t, lambda e: a.f(e).get() + 100
    def whole(self, a, b, v):                   # a sum with a floating-point item in it is rounded into its receiver, not cut (docs/dialect.md); both ways agree on a whole one
        if v % 100 and 'f2' in (a.d.t, b.d.t): raise Again
        return v
    def text_op(self, u, refs):
        r = self.rng
        a = self.pick(refs, lambda x: x.d.text())
        if a is None or r.random() < .35:
            v = ''.join(r.choice('abcPQR.') for _ in range(r.randint(1, 8)))
            return '"%s"' % v, lambda e: v
        return a.t, lambda e: a.f(e).get()

    # -- arguments: (text, a function giving an Item or None when omitted, whether BY REFERENCE)

    def argument(self, u, v, p, refs, sig, opts, deep):
        """an argument for v's parameter p; sig: converted by the callee's signature.  Gives (mode, text, run)"""
        r = self.rng
        d = p.d
        if p.name == 'dp':
            if v is u: return 'content' if v.kind != 'func' else '', 'dl + 0' if v.kind == 'func' and r.random() < .5 else 'dl', lambda e: fresh(d, e['dl'].get())
            k = r.randint(0, 3)
            return 'content' if v.kind != 'func' else '', str(k), lambda e: fresh(d, k * 100)
        if p.opt:
            if r.random() < .35: return 'reference', 'omitted', lambda e: None
            o = [q for q in opts if q.d.key() == d.key()]
            if o and r.random() < .5:                                                   # one that may be omitted itself, handed on (14.9.4.4 rule 11)
                q = r.choice(o); return 'reference', q.name, lambda e: e[q.name]
        if p.val:
            if sig:
                t, f = self.number_op(u, refs, d)
                a = self.pick(refs, lambda x: x.d.num() and NUM[x.d.t][4])
                if v.kind != 'func' and '(' not in t and ' ' not in t or '.' in t:
                    if a and r.random() < .7: t, f = a.t, lambda e: a.f(e).get()
                    else: k = r.randint(0, 90); t, f = str(k), lambda e: k * 100
                return 'value', t, lambda e: fresh(d, f(e))
            a = self.pick(refs, lambda x: x.d.t == d.t)
            if a: return 'value', a.t, lambda e: fresh(d, a.f(e).get())
            if d.n == 4 and d.t in ('c5', 'bl'): k = r.randint(-90, 90); return 'value', str(k), lambda e: fresh(d, k * 100)
            return None
        same = (lambda x: x.d.t in ('x', 'a')) if d.t == 'a' else (lambda x: x.d.key() == d.key())
        a = self.pick(refs, same)
        slice_of = self.pick(refs, lambda x: x.d.t == 'x' and x.d.n > max(1, d.n if d.t == 'x' else 2)) if d.t in ('x', 'a') and r.random() < .3 else None
        if slice_of:
            n = d.n if d.t == 'x' else r.randint(1, slice_of.d.n)
            k = r.randint(1, slice_of.d.n - n + 1)
            x = slice_of
            a = R('%s (%d:%d)' % (x.t, k, n), D('x', n), lambda e: Item(D('x', n), x.f(e).buf, x.f(e).off + k - 1))
        content = r.random() < (.25 if a else 1)
        if not content:
            return 'reference', a.t, a.f
        # by content: with a signature converted to the parameter's description, else the argument as it is
        if d.t in ('g', 't'):
            if a is None or v.kind == 'func': return None if a is None else ('reference', a.t, a.f)
            return 'content', a.t, lambda e: Item(d, bytearray(a.f(e).raw()))
        if sig:
            if deep and r.random() < .3:
                f = self.function(u, refs, (lambda z: z.ret.num() and not (d.t == 'f2' and NUM[z.ret.t][2])) if d.num() else (lambda z: z.ret.t == 'x'), deep - 1)
                if f: return 'content', f[0], lambda e: Item(D('x', f[2].ret.n), bytearray(f[1](e).raw())) if d.t == 'a' else fresh(d, f[1](e).get())
            if d.num():
                t, f = self.number_op(u, refs, d)
                if v.kind == 'func' and any(x.t == t for x in refs): t, f = t + ' + 0', f
                return 'content', t, lambda e: fresh(d, f(e))
            t, f = self.text_op(u, refs)
            if v.kind == 'func' and t[0] != '"': t, f = '"lit"', lambda e: 'lit'
            return 'content', t, lambda e: Item(D('x', len(f(e))), bytearray(f(e).encode())) if d.t == 'a' else fresh(d, f(e))
        if a and r.random() < .7: return 'content', a.t, lambda e: Item(a.d, bytearray(a.f(e).raw()), 0, a.f(e).n)
        if d.t == 'x' or d.t == 'a':
            s = ''.join(r.choice('klmn') for _ in range(d.n or r.randint(1, 9)))
            return 'content', '"%s"' % s, lambda e: fresh(D('x', len(s)), s)
        if d.t == 'd': k = r.randint(1000, 9999) if r.random() < .3 else r.randint(1000, 1096); return 'content', str(k), lambda e: fresh(d, k * 100)
        return None

    def arguments(self, u, v, refs, sig, opts, deep):
        L = []
        for p in v.params:
            a = self.argument(u, v, p, refs, sig, opts, deep)
            if a is None:
                if p.opt: a = ('reference', 'omitted', lambda e: None)
                else: return None
            L.append(a)
        while L and v.params[len(L) - 1].opt and L[-1][1] == 'omitted' and self.rng.random() < .5: L.pop()
        return L

    def function(self, u, refs, want, deep=1):
        """a reference to a function: (text, run giving its result, the function)"""
        r = self.rng
        L = [v for v in self.units if v.kind == 'func' and v.i > u.i and want(v)]
        if not L: return None
        v = r.choice(L)
        args = self.arguments(u, v, refs, True, (), deep)
        if args is None: return None
        def run(e): return self.activate(v, [f(e) for _, _, f in args])
        return '%s(%s)' % (v.name, ' '.join(t for _, t, _ in args)), run, v

    # -- statements

    def write(self, u):
        r = self.rng
        refs = self.refs(u)
        if u.ret: u.body.append(self.assign(u, self.top('rs', u.ret), refs[:0]))
        u.body.append(self.show(u, self.pick(refs, lambda x: 1)))
        for _ in range(r.randint(2, 6) if u.i else r.randint(8, 16)): u.body.append(self.statement(u, refs, (), 2))
        if u.depth: u.body.insert(r.randint(2 if u.ret else 1, len(u.body)), self.again(u, refs))
        if not u.i:
            for v in self.units[1:]:
                if v.kind != 'nest' or v.parent is u: u.body.append(self.call(u, refs, (), v) or self.show(u, refs[0]))
            for x in [x for x in refs if x.d.t not in ('g', 't') and not x.var]: u.body.append(self.show(u, x))

    def again(self, u, refs):
        """u activates itself, dp counting down"""
        s = self.call(u, refs, (), u) if u.kind != 'func' else None
        if u.kind == 'func':
            args = self.arguments(u, u, refs, True, (), 0)
            if args: s = self.use(u, refs, '%s(%s)' % (u.name, ' '.join(t for _, t, _ in args)), lambda e: self.activate(u, [f(e) for _, _, f in args]), u)
        if s is None: return self.show(u, refs[0])
        # its parameters again, which the activation it made must have left alone
        after = [self.show(u, self.top(p.name, p.d)) for p in u.params if not p.opt]
        def run(e):
            if e['dp'].get() > 0:
                e['dl'].put(e['dp'].get() - 100); s.run(e)
                for x in after: x.run(e)
        return S(['if dp > 0', '    compute dl = dp - 1'] + ['    ' + x for y in [s] + after for x in y.text] + ['end-if'], run)

    def show(self, u, x):
        tag = '%s %s' % (u.name, x.t.replace(' of ', '.').replace(' ', ''))
        if x.d.t in ('g', 't'):
            L = [R('%s of %s' % (a, x.t), f, lambda e, i=i: x.f(e).part(i)) for i, (a, f) in enumerate(x.d.fields)] if x.d.t == 'g' else [R('e of %s (%d)' % (x.t, k + 1), x.d.fields[0][1], lambda e, k=k: x.f(e).part(k)) for k in range(3)]
            s = [self.show(u, y) for y in L]
            return S([t for y in s for t in y.text], lambda e: [y.run(e) for y in s])
        if x.d.num(): return S(['move %s to ed display "%s " ed' % (x.t, tag)], lambda e: self.say('%s %s' % (tag, edited(x.f(e).get()))))
        if x.d.t == 'a': return S(['move function length(%s) to ed display "%s [" %s "]" ed' % (x.t, tag, x.t)], lambda e: self.say('%s [%s]%s' % (tag, x.f(e).get(), edited(x.f(e).n * 100))))
        return S(['display "%s [" %s "]"' % (tag, x.t)], lambda e: self.say('%s [%s]' % (tag, x.f(e).get())))

    def assign(self, u, x, refs):
        r = self.rng
        if x.d.t in ('g', 't'):
            L = [R('%s of %s' % (a, x.t), f, lambda e, i=i: x.f(e).part(i)) for i, (a, f) in enumerate(x.d.fields)] if x.d.t == 'g' else [R('e of %s (%d)' % (x.t, k + 1), x.d.fields[0][1], lambda e, k=k: x.f(e).part(k)) for k in range(3)]
            s = [self.assign(u, y, refs) for y in L]
            return S([t for y in s for t in y.text], lambda e: [y.run(e) for y in s])
        if x.d.num():
            t, f = self.number_op(u, refs, x.d)
            simple = ' ' not in t or any(y.t == t for y in refs)
            def run(e):
                v = f(e)
                if abs(v) >= 99900: raise Again
                x.f(e).put(v)
            if simple and r.random() < .5: return S(['move %s to %s' % (t, x.t)], run)
            return S(['compute %s = %s' % (x.t, t)], run)
        t, f = self.text_op(u, refs)
        src = next((y for y in refs if y.t == t), None)
        def run(e):
            if src:
                a, b = src.f(e), x.f(e)
                if a.meets(b) and not (a.off == b.off and a.n == b.n): raise Again      # 14.6.10
            x.f(e).put(f(e))
        return S(['move %s to %s' % (t, x.t)], run)

    def use(self, u, refs, t, f, v):
        """a statement around the function reference t"""
        r = self.rng
        n = v.ret.num()
        x = self.pick(refs, lambda x: (x.d.num() and not (x.d.t == 'f2' and NUM[v.ret.t][2])) if n else x.d.t in ('x', 'a'))
        k = r.random()
        def store(e, w):
            if n and abs(w) >= 99900: raise Again
            x.f(e).put(w)
        if x is None or k < .25:
            tag = '%s %s()' % (u.name, v.name)
            if n:
                c = self.number()
                def run(e): w = f(e).get(); self.say(tag + (' more' if w > c else ' less' if w < c else ' same'))
                return S(['evaluate true', 'when %s > %s display "%s more"' % (t, lit(c), tag), 'when other display "%s not"' % tag, 'end-evaluate'], lambda e: self.say(tag + (' more' if f(e).get() > c else ' not')))
            return S(['display "%s [" %s "]"' % (tag, t)], lambda e: self.say('%s [%s]' % (tag, f(e).get())))
        if n and k < .6:
            c = r.randint(1, 3)
            return S(['compute %s = function rem(%s * %d, 97)' % (x.t, t, c)], lambda e: store(e, rem(f(e).get() * c, 9700)))
        return S(['move %s to %s' % (t, x.t)], lambda e: store(e, f(e).get()))

    def call(self, u, refs, opts, v=None):
        r = self.rng
        if v is None:
            L = [v for v in self.units if v.i > u.i and (v.kind != 'nest' or v.parent is u)]
            if not L: return None
            v = r.choice(L)
        if v.kind == 'func':
            args = self.arguments(u, v, refs, True, (), 1)
            if args is None: return None
            return self.use(u, refs, '%s(%s)' % (v.name, ' '.join(t for _, t, _ in args)), lambda e: self.activate(v, [f(e) for _, _, f in args]), v)
        how = r.choice(['literal', 'literal', 'name', 'sig', 'sig'] if v.kind == 'prog' else ['literal', 'nested'])
        if v is u: how = r.choice(['literal', 'name'])
        sig = how in ('sig', 'nested')
        args = self.arguments(u, v, refs, sig, opts, 1 if sig else 0)
        if args is None: return None
        text, mode = [], 'reference'
        for m, t, _ in args:
            if m != mode or r.random() < .2: text.append('by ' + m); mode = m
            text.append(t)
        ret = None
        if v.ret:
            ret = self.pick(refs, lambda x: x.d.key() == v.ret.key() and not x.var)
            if ret is None: return None
        head = {'literal': 'call "%s"' % v.name, 'name': 'move "%s" to pn call pn' % v.name, 'sig': 'call %s' % v.name, 'nested': 'call "%s" as nested' % v.name}[how]
        exc = r.random() < .15
        def run(e):
            items = [f(e) for _, _, f in args]
            q = ret and ret.f(e)
            if q and any(i is not None and q.meets(i) for i in items) or q and (ret.t.startswith('x') or ' of x' in ret.t): raise Again
            w = self.activate(v, items)
            if q: q.buf[q.off:q.off + q.n] = w.raw()
            if exc: self.say('%s called %s' % (u.name, v.name))
        L = [head + (' using ' + ' '.join(text) if text else '') + (' returning ' + ret.t if ret else '')]
        if exc: L += ['    on exception display "none"', '    not on exception display "%s called %s"' % (u.name, v.name)]
        L.append('end-call')
        return S(L, run)

    def cond(self, u, refs):
        r = self.rng
        x = self.pick(refs, lambda x: x.d.num())
        if x:
            c, op = self.number(), r.choice(['>', '<', '='])
            return '%s %s %s' % (x.t, op, lit(c)), lambda e: (x.f(e).get() > c, x.f(e).get() < c, x.f(e).get() == c)['><='.index(op)]
        return 'xi > 1', lambda e: e['xi'].get() > 100

    def block(self, u, refs, opts, deep): return [self.statement(u, refs, opts, deep) for _ in range(self.rng.randint(1, 2))]

    def statement(self, u, refs, opts, deep):
        r = self.rng
        opts = [p for p in u.params if p.opt]
        k = r.random()
        if k < .28:
            s = self.call(u, refs, opts)
            if s: return s
        if k < .33 and deep:
            f = self.function(u, refs, lambda v: True)
            if f: return self.use(u, refs, *f)
        if k < .42 and opts:
            p = r.choice(opts)
            a = [self.statement(u, self.refs(u, (p.name,)), opts, 0) for _ in range(2)] + [self.show(u, self.top(p.name, p.d))]
            b = [S(['display "%s %s omitted"' % (u.name, p.name)], lambda e: self.say('%s %s omitted' % (u.name, p.name)))]
            return S(['if %s is not omitted' % p.name] + ['    ' + t for s in a for t in s.text] + ['else'] + ['    ' + t for s in b for t in s.text] + ['end-if'],
                     lambda e: [s.run(e) for s in (a if e[p.name] is not None else b)], a + b)
        if k < .52 and deep:
            t, f = self.cond(u, refs)
            a = self.block(u, refs, opts, deep - 1)
            if u.i and r.random() < .15:
                def leave(e): raise Goback
                a.append(S(['goback'], leave))
            return S(['if ' + t] + ['    ' + x for s in a for x in s.text] + ['end-if'], lambda e: [s.run(e) for s in a] if f(e) else None, a)
        if k < .62 and deep:
            n = r.randint(2, 4)
            a = self.block(u, refs, opts, 0)
            def run(e):
                for _ in range(n):
                    for s in a: s.run(e)
            return S(['perform %d times' % n] + ['    ' + x for s in a for x in s.text] + ['end-perform'], run, a)
        if k < .67:
            t, f = self.number_op(u, refs, D('c5'))
            def run(e): e['xi'].put(rem(abs(f(e)), 300) // 100 * 100 + 100)
            return S(['compute xi = function integer-part(function rem(function abs(%s), 3)) + 1' % t], run)
        if k < .70:
            L = [v for v in self.units if v.kind == 'prog' and v.i > u.i]
            if L:
                v = r.choice(L)
                return S(['cancel "%s"' % v.name], lambda e: self.cancel(v))
        if k < .82: return self.show(u, self.pick(refs, lambda x: 1))
        x = self.pick(refs, lambda x: x.d.t not in ('g', 't') or r.random() < .2)
        return self.assign(u, x, refs) if x else self.show(u, refs[0])

    # -- the source

    def item(self, name, d, v=None, lv='01', more=''):
        val = lambda d, v: '' if v is None else ' value %s' % (lit(v) if d.num() else '"%s"' % v)
        if d.t == 'g': return ['%s %s%s.' % (lv, name, more)] + ['   05 %s %s%s.' % (a, f'pic x({f.n})' if f.t == 'x' else NUM[f.t][0], val(f, v and v[i])) for i, (a, f) in enumerate(d.fields)]
        if d.t == 't':
            f = d.fields[0][1]
            return ['%s %s%s.' % (lv, name, more), '   05 e %s occurs 3.' % (f'pic x({f.n})' if f.t == 'x' else NUM[f.t][0])]
        return ['%s %s%s %s%s.' % (lv, name, more, 'pic x any length' if d.t == 'a' else 'pic x(%d)' % d.n if d.t == 'x' else NUM[d.t][0], val(d, v))]

    def starts(self, L):
        """a table's elements take their values by MOVE: format 1 VALUE gives them all one"""
        return ['    move %s to e of %s (%d)' % (lit(v[k]) if d.fields[0][1].num() else '"%s"' % v[k], a, k + 1) for a, d, v in L if d.t == 't' for k in range(3)]

    def unit_source(self, u):
        f = u.kind == 'func'
        L = ['identification division.', '%s. %s%s.' % ('function-id' if f else 'program-id', u.name, ' is ' + u.attr if u.attr and not f else '')]
        if u.kind != 'nest':
            names = ['    program %s' % v.name for v in self.units if v.kind == 'prog' and v is not u] + ['    function %s' % v.name for v in self.units if v.kind == 'func' and v is not u]
            if names: L += ['environment division.', 'configuration section.', 'repository.'] + names + ['    .']
        L += ['data division.', 'working-storage section.', '01 ed pic -(5)9.99.', '01 pn pic x(8).', '01 xr is external.', '   05 xi pic 9(4).', '   05 xn %s.' % NUM[self.ext[1][1].t][0], '   05 xt pic x(6).']
        for a, d, v in u.ws: L += self.item(a, d, v)
        if any(d.t == 't' for _, d, _ in u.ws): L.append('01 first-time pic 9 value 1.')
        if u.glob: L += self.item(*u.glob, more=' is global')
        L += ['local-storage section.', '01 dl pic 9.']
        for a, d, v in u.ls: L += self.item(a, d, v)
        if u.params or u.ret: L.append('linkage section.')
        for p in u.params: L += self.item(p.name, p.d)
        if u.ret: L += self.item('rs', u.ret)
        using, val = [], False
        for p in u.params:
            if p.val != val: using.append('by value' if p.val else 'by reference'); val = p.val
            using.append(('optional ' if p.opt else '') + p.name)
        L.append('procedure division%s%s.' % (' using ' + ' '.join(using) if using else '', ' returning rs' if u.ret else ''))
        L.append('main-%d.' % u.i)
        if not u.i:
            L += ['    move 1 to xi move %s to xn move "ext" to xt' % lit(self.extv)]
        t = self.starts(u.ws)
        if t: L += ['    if first-time = 1 move 0 to first-time'] + ['    ' + x for x in t] + ['    end-if']
        L += self.starts(u.ls)
        L += ['    ' + x for s in u.body for x in s.text]
        L.append('    %s.' % ('goback' if u.i else 'stop run'))
        for v in u.kids: L += [''] + self.unit_source(v)
        return L + ['end %s %s.' % ('function' if f else 'program', u.name)]

    def sources(self):
        files = [[], []]
        for u in self.units:
            if u.kind != 'nest': files[0 if not u.i else u.file] += self.unit_source(u) + ['']
        return ['\n'.join(L) for L in files]

    # -- the answer

    def say(self, s):
        self.out.append(s)
        if len(self.out) > LINES: raise Again
    def cancel(self, v):
        self.static.pop(v.i, None)
        for k in v.kids: self.cancel(k)
    def activate(self, u, args):
        self.steps += 1
        if self.steps > STEPS: raise Again
        if u.attr == 'initial': self.cancel(u)
        if u.i not in self.static:
            self.static[u.i] = {a: fresh(d, v) for a, d, v in u.ws + ([u.glob] if u.glob else [])}
        e = dict(self.extern)
        if u.parent: g = u.parent.glob[0]; e[g] = self.static[u.parent.i][g]
        e.update(self.static[u.i])
        e.update({a: fresh(d, v) for a, d, v in u.ls})
        e['dl'] = fresh(D('dp'))
        for k, p in enumerate(u.params):
            it = args[k] if k < len(args) else None
            e[p.name] = it if it is None or it.d is p.d else Item(p.d if p.d.t != 'a' else D('a', it.n), it.buf, it.off, it.n)
        if u.ret: e['rs'] = fresh(u.ret, None if u.ret.t not in ('g', 't') else self.blank(u.ret))
        try:
            for s in u.body: s.run(e)
        except Goback: pass
        return e.get('rs')
    def blank(self, d): return [0 if f.num() else '' for _, f in (d.fields * 3 if d.t == 't' else d.fields)]
    def execute(self):
        if not hasattr(self, 'extv') or True: self.extv = self.number(self.ext[1][1])
        self.out, self.steps, self.static = [], 0, {}
        self.extern = {a: fresh(d, v) for (a, d), v in zip(self.ext, [100, self.extv, 'ext'])}
        self.activate(self.units[0], [])
        return self.out


# ---- running ----------------------------------------------------------------

def run_ours(m, d, emu):
    for x in os.listdir(d): os.remove(os.path.join(d, x))
    a, b = m.sources()
    files = [os.path.join(d, 'main.cbl')]
    open(files[0], 'w').write(a)
    if b.strip(): files.append(os.path.join(d, 'subs.cbl')); open(files[1], 'w').write(b)
    p = subprocess.run(['bash', os.path.join(ROOT, 'cobol', 'compile.sh'), '-free', '-std=2002'] + files + ['-o', os.path.join(d, 'p.s32x')], capture_output=True, text=True)
    if p.returncode: return ['BUILD ' + (p.stdout + p.stderr).strip()[:600]]
    try: p = subprocess.run([emu, '-q', 'p.s32x'], cwd=d, capture_output=True, text=True, errors='replace', timeout=30)
    except subprocess.TimeoutExpired: return ['TIMEOUT']
    out = p.stdout.splitlines()
    if p.returncode or p.stderr.strip(): out.append('EXIT %d %s' % (p.returncode, p.stderr.strip()[:200]))
    return out


def first_diff(want, got):
    for i in range(max(len(want), len(got))):
        w, g = want[i] if i < len(want) else '(nothing)', got[i] if i < len(got) else '(nothing)'
        if w != g: return i, w, g
    return None


def check(seed, emu, tmp):
    d = tempfile.mkdtemp(prefix='cc%d-' % seed, dir=tmp)
    try:
        m = Prog(seed)
        df = first_diff(m.answer, run_ours(m, d, emu))
        return seed, df and 'line %d\n    want %s\n    got  %s' % (df[0] + 1, df[1], df[2])
    except Exception as e: return seed, 'the model: %r' % e
    finally: shutil.rmtree(d, ignore_errors=True)


def reduce(seed, emu, tmp):
    m = Prog(seed)
    d = tempfile.mkdtemp(prefix='ccr-', dir=tmp)
    def bad():
        try: m.answer = m.execute2()
        except (Again, AttributeError): return False                    # AttributeError: an omitted parameter, its test taken away
        df = first_diff(m.answer, run_ours(m, d, emu))
        return df is not None and ('BUILD' not in df[2] or start)
    def execute2():
        m.out, m.steps, m.static = [], 0, {}
        m.extern = {a: fresh(x, v) for (a, x), v in zip(m.ext, [100, m.extv, 'ext'])}
        m.activate(m.units[0], [])
        return m.out
    m.execute2 = execute2
    try:
        start = True
        if not bad(): return None
        start = run_ours(m, d, emu)[0][:5] == 'BUILD'
        changed = True
        while changed:
            changed = False
            for u in m.units:
                size = max(1, len(u.body) // 2)
                while True:
                    i = 0
                    while i < len(u.body):
                        keep = u.body[:]
                        if u.ret and i == 0: i = 1; continue                            # its result's first value
                        del u.body[i:i + size]
                        if bad(): changed = True
                        else: u.body[:] = keep; i += size
                    if size == 1: break
                    size //= 2
                for i, s in enumerate(u.body):                                          # a statement for the ones inside it
                    if s.inner and not any('goback' in x.text for x in s.inner):
                        u.body[i:i + 1] = s.inner
                        if bad(): changed = True; break
                        u.body[i:i + len(s.inner)] = [s]
        bad()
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
    a.emu = os.path.abspath(a.emu)
    tmp = os.path.join(ROOT, 'cobol', 'out')
    os.makedirs(tmp, exist_ok=True)
    def listing(m): a, b = m.sources(); return a + ('\n*> ---- subs.cbl\n' + b if b.strip() else '') + '\n'
    if a.cmd == 'show':
        m = Prog(a.seed)
        print(listing(m) + '\n'.join('*> ' + x for x in m.answer))
        return 0
    if a.cmd == 'reduce':
        x = reduce(a.seed, a.emu, tmp)
        if not x: print('seed %d does not fail' % a.seed); return 0
        m, got = x
        text = listing(m) + ''.join('*> want %s\n' % l for l in m.answer) + ''.join('*> got  %s\n' % l for l in got)
        if a.o: open(a.o, 'w').write(text)
        print(text, end='')
        return 1
    bad = 0
    with cf.ThreadPoolExecutor(a.j) as ex:
        for s, why in ex.map(lambda s: check(s, a.emu, tmp), range(a.s, a.s + a.n)):
            if why: bad += 1; print('seed %d: %s' % (s, why), flush=True)
    print('cobcall: %d programs, %d wrong' % (a.n, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
