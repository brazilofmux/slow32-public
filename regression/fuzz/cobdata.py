#!/usr/bin/env python3
"""cobdata.py -- random COBOL records, each program with one answer.

Each seed describes a few records -- groups in groups, the same names in many
places, FILLER, tables and tables in tables, OCCURS DEPENDING ON, REDEFINES
at any level, RENAMES of an item or a range, SYNCHRONIZED, JUSTIFIED, BLANK
WHEN ZERO, USAGE and SIGN on a group, condition-names, VALUE -- and an EXTERNAL
one that a second program describes in its own way.  The statements are MOVE of
items, groups, parts of groups and figurative constants, MOVE, ADD and SUBTRACT
CORRESPONDING, INITIALIZE with its phrases, SET and IF of condition-names, and
comparisons of groups; every name is qualified by as much as makes it unique,
at random.

The model keeps each record as bytes, laid out by the rules of X3.23-1985 and
ISO/IEC 1989:2023 13.18 (the alignment of SYNCHRONIZED and the bytes of each
usage are the manual's, docs/manuals/cobol/04-data.md), so a group shows every
byte.  A statement is drawn again when the text leaves its result open: a
number read from bytes that are none of its usage's, bytes nothing has set,
operands that overlap.

  cobdata.py run [-n N] [-s FIRST] [-j JOBS] [--emu EMULATOR]
  cobdata.py show SEED           the program and what it must print
  cobdata.py reduce SEED [-o F]  the fewest statements that fail
"""
import argparse, concurrent.futures as cf, os, random, shutil, struct, subprocess, sys, tempfile
from fractions import Fraction as Fr

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))

# kind: picture, usage or sign clause, bytes, digits, decimals, signed, first standard
NUM = {
    'd1': ('9', '', 1, 1, 0, 0, 85), 'd4': ('9(4)', '', 4, 4, 0, 0, 85), 'dv': ('9(3)v99', '', 5, 5, 2, 0, 85), 'sd': ('s9(3)', '', 3, 3, 0, 1, 85), 'sv': ('s9(3)v9', '', 4, 4, 1, 1, 85),
    'so': ('s9(3)', 'sign leading', 3, 3, 0, 1, 85), 'sl': ('s9(3)v9', 'sign leading separate', 5, 4, 1, 1, 85), 'st': ('s9(4)', 'sign trailing separate', 5, 4, 0, 1, 85), 'pp': ('9(3)pp', '', 3, 5, 0, 0, 85),
    'b2': ('s9(4)', 'comp', 2, 4, 0, 1, 85), 'b4': ('s9(6)v99', 'comp', 4, 8, 2, 1, 85), 'b8': ('s9(9)v9(3)', 'comp', 8, 12, 3, 1, 85), 'u2': ('9(3)', 'comp', 2, 3, 0, 0, 85),
    'p3': ('s9(5)', 'packed-decimal', 3, 5, 0, 1, 85), 'p4': ('s9(4)v99', 'packed-decimal', 4, 6, 2, 1, 85), 'pu': ('9(3)', 'packed-decimal', 2, 3, 0, 0, 85),
    'c5': ('s9(9)', 'comp-5', 4, 9, 0, 1, 2002), 'f1': ('', 'comp-1', 4, 0, 0, 1, 2002), 'f2': ('', 'comp-2', 8, 0, 0, 1, 2002),
}
ED = {'e1': ('zz9.99', 6, 3, 2, 0), 'e2': ('---9.9', 6, 3, 1, 1), 'e3': ('9(3)+', 4, 3, 0, 1), 'e4': ('9(4) blank when zero', 4, 4, 0, 0)}
ALIGN = {'b2': 2, 'u2': 2, 'b4': 4, 'c5': 4, 'f1': 4, 'b8': 8, 'f2': 8}
SHOWS = '-(9)9.999'


class Again(Exception): pass


def trunc(v, dec): return Fr(int(abs(v) * 10 ** dec), 10 ** dec) * (1 if v >= 0 else -1)


def isnum(k): return k in NUM
def isint(k): return k in NUM and NUM[k][4] == 0 and k not in ('f1', 'f2')


def enc(k, v, fits=False):                      # a number's bytes; its high digits cut, or, fits, None
    pic, use, n, dg, dec, sg, _ = NUM[k]
    if k[0] == 'f':
        if v.denominator not in (1, 2, 4) or abs(v) >= 10000: raise Again
        return list(struct.pack('<f' if n == 4 else '<d', float(v)))
    if not sg: v = abs(v) if not fits or v >= 0 else v
    t = trunc(v, dec)
    neg, m = t < 0, int(abs(t) * 10 ** dec)
    if m >= 10 ** dg:
        if fits and k != 'c5': return None
        if k == 'c5': raise Again                                       # its high digits are the implementor's
        m %= 10 ** dg
    if not sg and fits: neg = False
    if m == 0 and k in ('sl', 'st'): neg = False                        # 000 of -1000: a separate sign is +, one in a digit or a nibble stays, as GnuCOBOL's
    if k == 'pp': m //= 100
    if k[0] in 'bu': return list((-m if neg else m).to_bytes(n, 'big', signed=bool(sg)))
    if k == 'c5': return list((-m if neg else m).to_bytes(4, 'little', signed=True))
    if k[0] == 'p' and k != 'pp':
        s = ('%0*d' % (2 * n - 1, m)) + (('d' if neg else 'c') if sg else 'f')
        return list(bytes.fromhex(s))
    s = '%0*d' % (3 if k == 'pp' else dg, m)
    if k == 'sl': s = '+-'[neg] + s
    elif k == 'st': s += '+-'[neg]
    elif neg and k == 'so': s = chr(ord(s[0]) + 64) + s[1:]
    elif neg: s = s[:-1] + chr(ord(s[-1]) + 64)
    return [ord(c) for c in s]


def dec(k, b):                                  # a number from its bytes, if they are ones its usage gives
    if None in b: raise Again
    pic, use, n, dg, d, sg, _ = NUM[k]
    try:
        if k[0] == 'f':
            v = Fr(struct.unpack('<f' if n == 4 else '<d', bytes(b))[0])
        elif k[0] in 'bu' or k == 'c5': v = Fr(int.from_bytes(bytes(b), 'little' if k == 'c5' else 'big', signed=bool(sg)), 10 ** d)
        elif k[0] == 'p' and k != 'pp':
            s = bytes(b).hex(); v = Fr(int(s[:-1]), 10 ** d) * (-1 if s[-1] == 'd' else 1)
        else:
            s = bytes(b).decode('ascii'); neg = False
            if k == 'sl': neg, s = s[0] == '-', s[1:]
            elif k == 'st': neg, s = s[-1] == '-', s[:-1]
            elif k == 'so' and 'p' <= s[0] <= 'y': neg, s = True, chr(ord(s[0]) - 64) + s[1:]
            elif sg and 'p' <= s[-1] <= 'y': neg, s = True, s[:-1] + chr(ord(s[-1]) - 64)
            if not (s.isascii() and s.isdigit()): raise Again
            v = Fr(int(s), 10 ** d) * (100 if k == 'pp' else 1) * (-1 if neg else 1)
        if enc(k, v) != b: raise Again
        return v
    except (ValueError, OverflowError, struct.error): raise Again


def edit(k, v):
    pic, n, ints, d, sg = ED[k]
    t = trunc(v, d); neg = t < 0
    if v < 0 and not neg and sg: raise Again                            # a negative number edited as zero
    m = int(abs(t) * 10 ** d) % 10 ** (ints + d)
    if neg and m == 0: raise Again
    if k == 'e4': s = '%04d' % m if m else '    '
    elif k == 'e3': s = '%03d' % m + '+-'[neg]
    elif k == 'e1': s = '%3d.%02d' % (m // 100, m % 100)
    else: s = (('-' if neg else '') + '%d.%d' % (m // 10, m % 10)).rjust(6)
    return [ord(c) for c in s]


def unedit(k, b):
    if None in b: raise Again
    for m in range(1):
        try: s = bytes(b).decode('ascii')
        except ValueError: raise Again
        t = s.strip()
        if k == 'e4' and not t: return Fr(0)
        if k == 'e3': t = (t[-1:] + t[:-1]).replace('+', '')
        try: v = Fr(t)
        except (ValueError, ZeroDivisionError): raise Again
        if edit(k, v) != b: raise Again
        return v


def text(b): return ''.join('?' if x is None else chr(x) for x in b)
def nat(b):                                     # to national: UTF-8, U+FFFD for what is not (docs/national.md)
    if all(c is None or c < 128 for c in b): return [x for c in b for x in (0, c)]
    if None in b: raise Again
    return list(bytes(b).decode('utf-8', 'replace').encode('utf-16-be'))


class N:                                        # an entry of a record
    def __init__(self, name, kind, n=0):
        self.name, self.kind, self.n, self.kids, self.parent = name, kind, n, [], None
        self.occ, self.odo, self.redef, self.sync, self.just, self.val, self.conds, self.use = 0, None, None, False, False, None, [], ''
        self.off = self.size = 0
    def path(self):
        p, q = [], self.parent
        while q: p.append(q); q = q.parent
        return p
    def all(self):
        yield self
        for k in self.kids: yield from k.all()
    def tables(self): return [x for x in [self] + self.path() if x.occ][::-1]
    def align(self): return max([1] + [k.align() for k in self.kids]) if self.kind == 'g' else ALIGN.get(self.kind, 1) if self.sync else 1
    def under(self, g): return self is g or g in self.path()


def lay(x, off):
    x.off = off
    if x.kind != 'g':
        x.size = NUM[x.kind][2] if x.kind in NUM else ED[x.kind][1] if x.kind in ED else x.n * (2 if x.kind == 'n' else 1); return
    cur = end = off
    for k in x.kids:
        if k.redef: at = k.redef.off
        else: a = k.align() if k.kind != 'g' else 1; at = (cur + a - 1) // a * a
        lay(k, at)
        e = at + k.size * (k.occ or 1)
        if k.redef and k.size > k.redef.size: raise Again               # (85: no more than the item redefined)
        if not k.redef: cur = e
        end = max(end, e)
    x.size = end - off
    if x.occ: a = x.align(); x.size = (x.size + a - 1) // a * a


class Ref:                                      # a use of an item: subscripts, and a part of it
    def __init__(self, u, node, subs, txt, part=None): self.u, self.node, self.subs, self.txt, self.part = u, node, subs, txt, part
    def kind(self): return 'x' if self.part else self.node.kind         # a part of a group is an alphanumeric item
    def odo(self): return next((x for x in self.node.all() if x.odo), None)
    def at(self, recv=False):                   # (storage, offset, length) now
        n = self.node; off = n.off
        for t, s in zip(n.tables(), self.subs):
            v = s if isinstance(s, int) else self.u.i + s[1]
            if not 1 <= v <= (self.u.count(t) if t.odo else t.occ): raise Again
            off += (v - 1) * t.size
        size = n.size; o = self.odo()
        if o and o is not n:
            inside = self.u.odoitem[o.odo]
            if not (recv and inside.under(n)): size -= (o.occ - self.u.count(o)) * o.size
        if self.part:
            if self.part[0] + self.part[1] - 1 > size: raise Again
            off += self.part[0] - 1; size = self.part[1]
        return self.u.store[self.u.top(n)], off, size
    def get(self): s, o, n = self.at(); return s[o:o + n]
    def put(self, b): s, o, n = self.at(True); assert len(b) == n, (len(b), n, self.txt); s[o:o + n] = b


def moved(std, k, b, r, just=False, size=None):      # the bytes a receiver of kind r and size bytes gets from b, of kind k; None, no such MOVE
    def pad(b, n, sp=(32,)):
        n //= len(sp); c = [tuple(b[i:i + len(sp)]) for i in range(0, len(b), len(sp))]
        c = [sp] * (n - len(c)) + c[-n:] if just else c[:n] + [sp] * (n - len(c))
        return [x for y in c for x in y]
    if k == 'g' and r == 'n': raise Again
    if k == 'g' or r == 'g':
        if r == 'x': return pad(b, size)
        c = b[:size]; return c + [32] * (size - len(c))
    if r == 'x':
        if k == 'n' or isnum(k) and (not isint(k) and std >= 2002 or k[0] == 'f'): return None      # (under 85 the digits: docs/conformance/move.md)
        return pad(digits(k, b) if isnum(k) else b, size)
    if r == 'n':
        if isnum(k) and not isint(k): return None
        return pad(b if k == 'n' else nat(digits(k, b) if isnum(k) else b), size, (0, 32))
    if isnum(k): v = dec(k, b)
    elif k in ED:
        if r in ED: raise Again
        v = unedit(k, b)
    else:
        if None in b: raise Again
        if k == 'n':
            if any(b[::2]): raise Again
            b = b[1::2]
        s = text(b)
        if not (s.isascii() and s.isdigit()) or len(s) > 18: raise Again
        v = Fr(int(s))
    return enc(r, v) if r in NUM else edit(r, v)


def digits(k, b):
    if k == 'c5': raise Again                   # how many digits: the implementor's
    return [ord(c) for c in '%0*d' % (NUM[k][3], int(abs(dec(k, b)) * 10 ** NUM[k][4]))]


class S:                                        # a statement
    def __init__(self, text, run): self.text, self.run = text, run


class Unit:
    def __init__(self, p, name): self.p, self.name, self.recs, self.sixes, self.store, self.i, self.body, self.odoitem, self.index = p, name, [], [], {}, 1, [], {}, None
    def top(self, n): return (n.path() or [n])[-1] if n.kind != '66' else n
    def nodes(self): return [x for r in self.recs for x in r.all()] + self.sixes
    def count(self, t):
        c = self.odoitem[t.odo]; n = int(dec(c.kind, self.store[self.top(c)][c.off:c.off + c.size]))
        if not 1 <= n <= t.occ: raise Again
        return n

    # -- names

    def matches(self, name, quals):
        n = 0
        if self.index is None:
            self.index = {}
            for y in self.nodes():
                for x in [y] + y.conds: self.index.setdefault(x.name, []).append([a.name for a in x.path()])
        for p in self.index.get(name, []):
            q = list(quals)
            for a in p:
                if q and a == q[0]: q.pop(0)
            n += not q
        return n

    def named(self, x):                         # its name, qualified enough to be the only one
        r = self.p.r; q = [a.name for a in x.path() if a.name]
        if self.matches(x.name, q) != 1: raise Again
        for a in r.sample(q, len(q)):
            if r.random() < .8:
                t = q[:]; t.remove(a)
                if self.matches(x.name, t) == 1: q = t
        return x.name + ''.join(' %s %s' % (r.choice(['of', 'in']), a) for a in q)

    def ref(self, x, loop=False, part=False):
        r = self.p.r; subs = []
        for t in x.tables(): subs.append(('i', r.choice([0, 0, 0, 1, -1])) if loop and r.random() < .7 else r.randint(1, self.count(t) if t.odo else t.occ))
        txt = self.named(x)
        if subs: txt += ' (' + ' '.join(str(s) if isinstance(s, int) else 'i' + ('' if not s[1] else ' + 1' if s[1] > 0 else ' - 1') for s in subs) + ')'
        p = None
        if part and x.size > 1: a = r.randint(1, x.size); p = (a, r.randint(1, min(x.size - a + 1, 12))); txt += '(%d:%d)' % p
        return Ref(self, x, subs, txt, p)


NAMES = [['%s-%d' % (c, i) for i in range(1, 7)] for c in 'defgh']       # by depth: a name inside a group is never one beside the group


class Prog:
    def __init__(self, seed):
        self.r = r = random.Random(seed); self.std = r.choice([85, 85, 2002, 2014, 2023])
        self.shared = []                        # the EXTERNAL record's bytes
        while True:
            try:
                self.units = [self.unit('datam', True), self.unit('datas', False)]
                a, b = (u.recs[-1] for u in self.units)
                n = max(a.size, b.size)
                for u, x in zip(self.units, (a, b)):
                    if x.size < n: f = N(None, 'x', n - x.size); f.parent = x; x.kids.append(f)
                    lay(x, 0)
                    if x.size != n: raise Again
                break
            except Again: pass
        self.write()
        self.answer = self.execute()

    # -- records

    def elem(self, name, kinds):
        r = self.r; k = r.choice(kinds); x = N(name, k, r.randint(1, 7) if k in 'xn' else 0)
        x.sync = k in ALIGN and r.random() < .4 or r.random() < .05; x.just = k in 'xn' and r.random() < .15
        return x

    def tree(self, g, depth, dims, kinds, redef=False):
        r = self.r; names = NAMES[depth + self.shift][:]; r.shuffle(names)
        if g.use == 'comp': kinds = ['b2', 'b4', 'b8', 'u2']
        elif g.use == 'sign leading separate': kinds = ['sl', 'x', 'd4']
        for _ in range(r.choice([1, 2, 2, 3, 3, 4]) if depth else r.choice([2, 3, 4, 5])):
            name = names.pop() if names and r.random() < .88 else None
            if depth < 3 and r.random() < (.35, .3, .2)[depth]:
                k = N(name, 'g'); k.use = g.use if g.use else r.choice([''] * 8 + ['comp', 'sign leading separate'])
                k.sync = self.std == 2023 and r.random() < .15
            else: k = self.elem(name, kinds)
            if dims < 2 and name and r.random() < .2: k.occ = r.randint(2, 4)
            k.parent = g; g.kids.append(k)
            if k.kind == 'g':
                self.tree(k, depth + 1, dims + bool(k.occ), kinds, redef)
            if k.name and not k.occ and depth < 3 and names and r.random() < (.07 if redef else .18):                # described again
                q = N(names.pop() if r.random() < .9 else None, r.choice(['g', 'g', 'x']) if not g.use else 'g', 0)
                q.use = g.use
                q.redef, q.parent = k, g; g.kids.append(q)
                if q.kind == 'g':
                    for _ in range(5):
                        q.kids = []; self.tree(q, min(depth + 1, 3), dims, kinds, True); lay(k, 0); lay(q, 0)
                        if q.size <= k.size: break
                    else: g.kids.pop()                                  # none of them was small enough
                else: lay(k, 0); q.n = r.randint(1, max(1, k.size))

    def finish(self, u, x):                     # SYNCHRONIZED and USAGE of groups, condition-names, VALUEs, RENAMES
        r = self.r
        for k in x.all():
            if k.kind == 'g' and k.sync:
                for j in k.all(): j.sync = True
        for k in x.all():                                               # (SIGN rule 1: a signed item under it)
            if k.use[:4] == 'sign' and not any(j.kind == 'sl' for j in k.all()): k.use = ''
        lay(x, 0)
        again = [k for k in x.all() if k.redef or any(p.redef for p in k.path())]
        values = x.name != 'ext' and not x.redef and r.random() < .75
        for k in x.all():
            if k.kind == 'g' or k.name and k.name[:2] == 'k-': continue
            if values and k not in again and r.random() < .95:
                k.val = self.value(k.kind, k.n)
            if k.kind in 'x' + 'd4sdb2p3dv' and k.name and r.random() < .25:
                for j in range(r.randint(1, 2)):
                    c = N('c-%d' % r.randint(1, 6), '88'); c.parent = k
                    a = self.value(k.kind, k.n); c.vals = [(a, a)]
                    if isnum(k.kind) and r.random() < .4: b = self.value(k.kind, 0); c.vals = [(min(a, b), max(a, b) + (a == b))]
                    if r.random() < .3: b = self.value(k.kind, k.n); c.vals.append((b, b))
                    if any(b != a and enc(k.kind, b, True) is None for a, b in c.vals if isnum(k.kind)): continue
                    if c.name not in [y.name for y in k.conds]:
                        k.conds.append(c); u.index = None
                        if u.matches(c.name, [a.name for a in c.path() if a.name]) != 1: k.conds.pop(); u.index = None

    def value(self, k, n=0):
        r = self.r
        if k in 'xn': return ''.join(r.choice('abcXYZ019 ') for _ in range(r.randint(1, n)))
        if k in ED: return text(edit(k, Fr(r.randint(1, 999))))
        if k[0] == 'f': return Fr(r.randint(-4000, 4000), 4)
        _, _, _, dg, d, sg, _ = NUM[k]
        if k == 'pp': return Fr(100 * r.randint(0, 999))
        v = Fr(r.randint(0, 10 ** r.randint(1, min(dg, 6)) - 1), 10 ** d)
        return -v if sg and r.random() < .4 else v

    def unit(self, name, main):
        r = self.r; u = Unit(self, name)
        kinds = ['x'] * 5 + [k for k in NUM if NUM[k][6] <= self.std] + list(ED) + (['n'] if self.std >= 2002 else [])
        kinds = ['x', 'x'] + r.sample(kinds, 7)
        for j in range(r.choice([2, 3]) if main else 1):
            self.shift = r.choice([0, 0, 1])
            x = N('r-%d' % (j + 1), 'g'); self.tree(x, 0, 0, kinds); u.recs.append(x)
        x = N('cnt', 'g'); u.recs.insert(0, x)                          # the counts of the tables that vary
        self.shift = 0
        for j, base in enumerate(u.recs[1:]):
            if r.random() < .3:                                         # the last item, and it varies
                inside = r.random() < .4
                c = N('k-%d' % j, r.choice(['d4', 'b2', 'p3'] if inside else ['d4', 'b2'])); c.val = Fr(r.randint(1, 4)); h = base if inside else x
                c.parent = h; h.kids.insert(0, c)
                t = N('t-%d' % j, 'g') if r.random() < .6 else self.elem('t-%d' % j, kinds)
                t.occ, t.odo, t.parent = r.randint(4, 6), c.name, base
                if t.kind == 'g': self.tree(t, 2, 1, kinds)
                base.kids.append(t); u.odoitem[c.name] = c
        c = N('pad', 'x', 2); c.val, c.parent = 'k', x; x.kids.append(c)
        if r.random() < .5:
            t = r.choice([y for y in u.recs[1:] if not any(k.odo for k in y.all())] or u.recs[:1]); x = N('r-9', 'g'); x.redef = t; self.tree(x, 1, 0, kinds, True)
            if t is u.recs[0]: raise Again
            u.recs.insert(u.recs.index(t) + 1, x)
        x = N('ext', 'g'); self.tree(x, 0, 0, kinds); u.recs.append(x)
        extra = 0
        for k in [k for x in u.recs for k in x.all()]:                  # a name nothing could make unique, changed
            if k.name and u.matches(k.name, [a.name for a in k.path() if a.name]) != 1: extra += 1; k.name = 'z-%d' % extra; u.index = None
        for x in u.recs: self.finish(u, x)
        u.index = None
        for x in u.recs[1:]:
            if x.redef and x.size > x.redef.size and r.random() < .5: raise Again
            for j in range(r.choice([0, 0, 1, 2])):                     # RENAMES
                c = [k for k in x.all() if k.name and k is not x and not k.tables()]
                if not c: continue
                a, b = r.choice(c), r.choice(c)
                s = N('s-%d' % j, 'g'); s.parent = x; s.off = a.off
                if r.random() < .3 or a is b or any(k.odo for k in b.all()): b = None
                if b and (b.off < a.off or b.off + b.size <= a.off + a.size): continue
                s.a, s.b, s.size = a, b, (b.off + b.size if b else a.off + a.size) - a.off
                if any(k.odo for k in a.all()): continue
                if b is None: s.kind, s.n, s.just, s.six = a.kind, a.n, a.just, True
                u.sixes.append(s); u.index = None
        for k in u.nodes():
            if k.name and u.matches(k.name, [a.name for a in k.path() if a.name]) != 1: raise Again
        for s in u.sixes:
            s.txt = '66 %s renames %s%s.' % (s.name, u.named(s.a), ' %s %s' % (r.choice(['thru', 'through']), u.named(s.b)) if s.b else '')
        return u

    # -- the first bytes

    def reset(self):
        self.out, self.steps = [], 0
        self.shared = [None] * self.units[0].recs[-1].size
        for u in self.units:
            u.i = 1; u.store = {}
            for x in u.recs:
                n = max([y.size for y in u.recs if (y.redef or y) is (x.redef or x)])
                u.store[x] = self.shared if x.name == 'ext' else u.store[x.redef] if x.redef else [None] * n
                for k in x.all():
                    if k.val is not None: self.each(u, k, lambda o, k=k, x=x: self.setval(u.store[x], o, k))

    def each(self, u, k, f):
        def go(t, off):
            if not t: f(off); return
            for j in range(t[0].occ): go(t[1:], off + j * t[0].size)
        go(k.tables(), k.off)

    def bytes_of(self, k):                      # its VALUE's: JUSTIFIED does not touch them, and an edited item's is as written
        v = k.val
        if isnum(k.kind): return enc(k.kind, v)
        b = [ord(c) for c in v]
        if k.kind == 'n': return (nat(b) + nat([32] * k.n))[:k.size]
        return (b + [32] * k.size)[:k.size]
    def setval(self, st, off, k): st[off:off + k.size] = self.bytes_of(k)

    # -- statements: each makes a text and what it does

    def write(self):
        r = self.r; self.reset()
        for u in self.units: u.body = []
        m, s = self.units
        self.now = m
        for u in self.units: u.start = []
        def add(u, st, must=False):
            keep = ([list(b) for b in self.stores()], len(self.out), u.i)
            try: st.run(); u.body.append(st); return True
            except Again:
                for b, c in zip(self.stores(), keep[0]): b[:] = c
                del self.out[keep[1]:]; u.i = keep[2]
                return False
        self.add = add
        def firsts(u):
            for x in u.recs:
                if x.name == 'cnt' or x.redef or (x.name == 'ext' and u is s): continue
                if x.name == 'ext' or not any(k.val is not None for k in x.all()) or r.random() < .5:
                    if any(k in u.odoitem.values() for k in x.all()): continue
                    f = r.choice(['zeros', 'spaces', 'all "ab"'])
                    if add(u, self.fill(u, x, f)) and r.random() < .6:
                        try: add(u, self.init(u, u.ref(x)))
                        except Again: pass
        firsts(m); firsts(s)
        for u in (s, m):                        # the second one is written on what the first has left it
            n = 0
            if u is m:
                self.reset()
                for b in m.body: b.run()
            for _ in range(200):
                if n >= (14 if u is m else 6): break
                try: st = self.statement(u)
                except Again: continue
                n += add(u, st)
            for x in u.recs:
                try: add(u, self.dump(u, u.ref(x)))
                except Again: pass

    def moved(self, *a): return moved(self.std, *a)
    def stores(self): return list({id(b): b for u in self.units for b in u.store.values()}.values())

    def statement(self, u, loop=False):
        r = self.r; W = r.random()
        N_ = [k for k in u.nodes() if k.name and k.name != 'pad' and not k.name.startswith('k-') and k.name != 'cnt']
        E = [k for k in N_ if k.kind != 'g']; G = [k for k in N_ if k.kind == 'g']
        if not loop and W < .1:
            t = [k for k in N_ if k.occ]
            if not t: raise Again
            t = r.choice(t); body = []; keep = u.i; u.i = 1
            hi = r.randint(1, t.occ)
            try: body = [self.statement(u, True) for _ in range(r.randint(1, 2))]
            finally: u.i = keep
            def run():
                for u.i in range(1, hi + 1):
                    for b in body: b.run()
                u.i = 1
            return S('    perform varying i from 1 by 1 until i > %d\n%s\n    end-perform\n    move 1 to i' % (hi, '\n'.join(b.text for b in body)), run)
        if W < .18 and u is self.units[0] and not loop:
            s = self.units[1]
            def run():
                for b in s.body: b.run()
            return S('    call "datas"', run)
        if W < .22 and u.odoitem and not loop:
            c = r.choice(list(u.odoitem.values())); t = next(k for k in N_ if k.odo == c.name); v = r.randint(1, t.occ)
            f = u.ref(c)
            return S('    move %d to %s' % (v, f.txt), lambda: f.put(enc(c.kind, Fr(v))))
        if W < .34 and E:                       # a literal, and show it
            f = u.ref(r.choice(E), loop); k = f.kind()
            if isnum(k): v = self.value(r.choice([k, k, 'sv', 'b4']), 0); t = lit(v); kk = None
            elif k in ED: v = Fr(r.randint(-9999, 9999), r.choice([1, 10, 100])); t = lit(v)
            else: v = self.value('x', 8); t = '"%s"' % v
            def run():
                if isinstance(v, Fr): b = enc(k, v) if isnum(k) else edit(k, v)
                else: b = self.moved('x', [ord(c) for c in v], k, f.node.just, f.node.size)
                f.put(b); show()
            sh, show = self.show(f)
            return S('    move %s to %s\n%s' % (t, f.txt, sh), run)
        if W < .52:                             # item to item, or groups
            P = r.random()
            a = u.ref(r.choice(N_), loop, part=P < .15); b = u.ref(r.choice(G if P < .15 or r.random() < .5 and G else N_), loop, part=P < .1)
            if a.part and a.node.kind != 'g' or b.part and b.node.kind != 'g': raise Again
            def run():
                x = a.get(); self.apart(a, b)
                y = self.moved(a.kind(), x, b.kind(), b.node.just and not b.part, b.at(True)[2])
                if y is None: raise Again
                b.put(y); show()
            sh, show = self.show(b)
            return S('    move %s to %s\n%s' % (a.txt, b.txt, sh), run)
        if W < .72 and len(G) > 1:              # CORRESPONDING
            a, b = u.ref(r.choice(G), loop), u.ref(r.choice(G), loop)
            for _ in range(12):                                         # two with names in common, if there are any
                if a.node is not b.node and {k.name for k in a.node.kids if k.name} & {k.name for k in b.node.kids}: break
                a, b = u.ref(r.choice(G), loop), u.ref(r.choice(G), loop)
            if a.node in u.sixes or b.node in u.sixes: raise Again      # (level 66)
            op = r.choice(['move', 'move', 'move', 'add', 'subtract'])
            sz, rd = r.random() < .6, r.random() < .4
            def run():
                self.apart(a, b); n = 0; bad = False
                for x, y in self.pairs(a.node, b.node, op):
                    A, B = Ref(u, x, a.subs, ''), Ref(u, y, b.subs, '')
                    if op == 'move':
                        z = self.moved(x.kind, A.get(), y.kind, y.just, B.at(True)[2])
                        if z is None: continue
                        B.put(z); n += 1
                    else:
                        v = dec(y.kind, B.get()); w = dec(x.kind, A.get()); v = v + w if op == 'add' else v - w; n += 1
                        fl = y.kind[0] == 'f'
                        if x.kind[0] == 'f' and not fl: raise Again
                        if fl and (v.denominator > 4 or abs(v) >= 10000 or w.denominator > 4): raise Again
                        if y.kind == 'pp': raise Again
                        if rd and not fl: q = 10 ** NUM[y.kind][4]; v = Fr(int(abs(v) * q + Fr(1, 2)), q) * (1 if v >= 0 else -1)
                        e = enc(y.kind, v, True)
                        if e is None:
                            if not sz: raise Again
                            bad = True
                        else: B.put(e)
                if not n: raise Again
                if op != 'move' and sz: self.out.append('size error' if bad else 'no size error')
                show()
            sh, show = self.show(b)
            t = '    %s %s %s %s %s' % (op, r.choice(['corresponding', 'corr']), a.txt, 'from' if op == 'subtract' else 'to', b.txt)
            if op != 'move': t += (' rounded' if rd else '') + (' on size error display "size error" not on size error display "no size error" end-%s' % op if sz else '')
            return S(t + '\n' + sh, run)
        if W < .8 and G: return self.init(u, u.ref(r.choice([g for g in N_ if g not in u.sixes]), loop), True)
        if W < .88:
            C = [c for k in N_ for c in k.conds]
            if not C: raise Again
            c = r.choice(C); f = u.ref(c.parent, loop); k = c.parent.kind
            nm = u.named(c) + (f.txt[f.txt.index(' ('):] if ' (' in f.txt else '')
            if r.random() < .4:
                sh, show = self.show(f)
                def run(): f.put(self.moved('x', [ord(x) for x in c.vals[0][0]], 'x', False, f.node.size) if k == 'x' else enc(k, c.vals[0][0])); show()
                return S('    set %s to true\n%s' % (nm, sh), run)
            def run():
                if k == 'x': b = text(f.get()); ok = '?' not in b and any(self.cmp(b, v) == 0 for v, _ in c.vals)
                else: b = dec(k, f.get()); ok = any(lo <= b <= hi for lo, hi in c.vals)
                if k == 'x' and None in f.get(): raise Again
                self.out.append('true' if ok else 'false')
            return S('    if %s display "true" else display "false" end-if' % nm, run)
        if W < .93 and len(G) > 1:
            a, b = u.ref(r.choice(G), loop), u.ref(r.choice(G), loop); op = r.choice(['=', '<', '>'])
            def run():
                x, y = a.get(), b.get()
                if None in x + y: raise Again
                c = self.cmp(text(x), text(y))
                self.out.append('yes' if (c == 0 if op == '=' else c < 0 if op == '<' else c > 0) else 'no')
            return S('    if %s %s %s display "yes" else display "no" end-if' % (a.txt, op, b.txt), run)
        if W < .97 and G: return self.fill(u, r.choice(G), r.choice(['spaces', 'zeros', 'low-values', 'high-values', 'all "xyz"', 'quotes']), True, loop)
        f = u.ref(r.choice(N_), loop); sh, show = self.show(f)
        return S(sh, show)

    def cmp(self, a, b): n = max(len(a), len(b)); a, b = a.ljust(n), b.ljust(n); return (a > b) - (a < b)

    def apart(self, a, b):
        s, o, n = a.at(); t, p, m = b.at(True)
        if s is t and o < p + m and p < o + n: raise Again

    def pairs(self, a, b, op):                  # (14.7.6; X3.23-1985 6.4.3)
        for x in a.kids:
            if not x.name or x.occ or x.redef: continue
            for y in b.kids:
                if y.name != x.name or y.occ or y.redef: continue
                if x.kind == y.kind == 'g': yield from self.pairs(x, y, op)
                elif op == 'move' or isnum(x.kind) and isnum(y.kind): yield x, y

    def fill(self, u, x, f, show=False, loop=False):
        a = u.ref(x, loop); c = {'zeros': '0', 'spaces': ' ', 'low-values': '\0', 'high-values': '\xff', 'quotes': '"'}.get(f) or f[5:-1]
        sh, sw = self.show(a) if show else ('', lambda: None)
        def run():
            n = a.at(True)[2]; a.put([ord(z) for z in (c * n)[:n]]); sw()
        return S('    move %s to %s' % (f, a.txt) + ('\n' + sh if show else ''), run)

    def init(self, u, f, rich=False):
        r = self.r; rep = []; ph = None
        if rich and f.node.kind == 'g' and r.random() < .5:
            for c, v in r.sample([('numeric', Fr(r.randint(0, 9))), ('alphanumeric', r.choice(['z', 'qq'])), ('numeric-edited', Fr(r.randint(1, 9)))], r.randint(1, 2)): rep.append((c, v))
        new = rich and self.std >= 2002 and f.node.kind == 'g' and r.random() < .5
        filler, value, deflt = new and r.random() < .4, new and r.random() < .5, new and r.random() < .5
        t = '    initialize ' + f.txt + (' with filler' if filler else '') + (' all to value' if value else '')
        if rep: t += ' ' + ('then ' if value else '') + 'replacing ' + ' '.join('%s data by %s' % (c, lit(v) if isinstance(v, Fr) else '"%s"' % v) for c, v in rep)
        if deflt: t += ' then to default'
        n = f.node
        if n.kind == 'g' and f.odo(): raise Again                       # how many occurrences: the maximum here, open in the text
        sh, show = self.show(f)
        def run():
            st, base, size = f.at(True)
            def one(k, off):
                cat = 'numeric' if isnum(k.kind) else 'numeric-edited' if k.kind in ED else 'national' if k.kind == 'n' else 'alphanumeric'
                if value and k.val is not None: b = self.bytes_of(k) if not k.just else self.moved(k.kind, self.bytes_of(k)[:len(k.val) * (1 + (k.kind == 'n'))], k.kind, True, k.size)      # (a MOVE: rule 4)
                elif cat in dict(rep):
                    v = dict(rep)[cat]
                    b = self.moved('x', [ord(c) for c in v], 'x', k.just, k.size) if cat == 'alphanumeric' else enc(k.kind, v) if cat == 'numeric' else edit(k.kind, v)
                elif deflt or not (rep or value): b = enc(k.kind, Fr(0)) if cat == 'numeric' else edit(k.kind, Fr(0)) if cat == 'numeric-edited' else [0, 32] * k.n if k.kind == 'n' else [32] * k.size
                else: return
                st[off:off + k.size] = b
            def go(k, off):
                if k.kind != 'g': one(k, off); return
                for j in k.kids:
                    if j.redef or not j.name and j.kind != 'g' and not filler: continue
                    for q in range(j.occ or 1): go(j, off + j.off - k.off + q * j.size)
            go(n, base); show()
        return S(t + '\n' + sh, run)

    def show(self, f):                          # (its text, what it prints)
        k = f.kind()
        if k == 'g': d = self.dump(f.u, f); return d.text, d.run
        if k in 'xn' or k in ED:
            def run():
                b = f.get()
                if None in b: raise Again
                if k == 'n':
                    if any(b[::2]) or any(not 32 <= c < 127 for c in b): raise Again
                    b = b[1::2]
                if any(not 32 <= c < 127 for c in b): raise Again
                self.out.append('[' + text(b) + ']')
            return '    display "[" %s "]"' % ('function display-of(%s)' % f.txt if k == 'n' else f.txt), run
        def run():
            v = trunc(dec(k, f.get()), 3)
            if abs(v) >= 10 ** 9: raise Again
            self.out.append((('-' if v < 0 else '') + '%d.%03d' % (int(abs(v)), abs(v) * 1000 % 1000)).rjust(14))
        return '    move %s to ed display ed' % f.txt, run

    def dump(self, u, f):
        def run():
            b = f.get()
            if None in b or len(b) > 400: raise Again
            self.out.append('%04d %s' % (len(b), bytes(b).hex()))
        return S('    compute kk = function length(%s)\n    move %s to buf perform dump-it' % (f.txt, f.txt) if not f.part else '    move %d to kk\n    move %s to buf perform dump-it' % (f.part[1], f.txt), run)

    def execute(self):
        self.reset()
        for s in self.units[0].body: s.run()
        return self.out

    # -- the program

    def source(self):
        L = []
        for u in self.units:
            L += ['identification division.', 'program-id. %s.' % u.name, 'data division.', 'working-storage section.']
            for x in u.recs:
                L += self.decl(x, 1)
                L += [s.txt for s in u.sixes if s.parent is x]
            L += ['01 i pic 9(4) comp value 1.', '01 ed pic %s.' % SHOWS, '01 buf pic x(400).', '01 kk pic 9(4).', '01 j pic 9(4) comp.', '01 h pic 9(4) comp.', '01 l pic 9(4) comp.',
                  '01 bin pic 9(4) comp value 0.', '01 bin-x redefines bin.', '   05 filler pic x.', '   05 bin-lo pic x.', '01 hexd pic x(16) value "0123456789abcdef".', '01 hx pic x(800).',
                  'procedure division.', 'main-1.'] + [s.text for s in u.body]
            L += ['    stop run.' if u is self.units[0] else '    exit program.', 'dump-it.', '    perform varying j from 1 by 1 until j > kk', '      move buf(j:1) to bin-lo divide bin by 16 giving h remainder l',
                  '      move hexd(h + 1:1) to hx(j * 2 - 1:1) move hexd(l + 1:1) to hx(j * 2:1)', '    end-perform', '    display kk " " hx(1:2 * kk).', 'end program %s.' % u.name]
        return '\n'.join(L) + '\n'

    def decl(self, x, lv):
        t = '%s%02d %s' % ('  ' * (lv > 1) + ' ' * (lv // 2), lv, x.name or 'filler')
        if x.redef: t += ' redefines ' + x.redef.name
        if x.kind == 'g': t += ' ' + x.use if x.use and not (x.parent and x.parent.use) else ''
        elif x.kind in NUM:
            pic, use = NUM[x.kind][:2]
            if pic: t += ' pic ' + pic
            up = x.parent.use if x.parent else ''
            if use and use != up: t += ' ' + use
        elif x.kind in ED: t += ' pic ' + ED[x.kind][0]
        else: t += ' pic %s(%d)' % (x.kind, x.n) + (' justified right' if x.just else '')
        if x.sync and not (x.parent and x.parent.sync and x.parent.kind == 'g'): t += ' sync'
        if x.occ: t += ' occurs ' + ('1 to %d times depending on %s' % (x.occ, x.odo) if x.odo else '%d times' % x.occ)
        if x.val is not None: t += ' value ' + (lit(x.val) if isinstance(x.val, Fr) else ('n' if x.kind == 'n' else '') + '"%s"' % x.val)
        if x.name == 'ext': t += ' external'
        L = [t + '.']
        for c in x.conds: L.append('    88 %s value %s.' % (c.name, ' '.join((lit(a) if isinstance(a, Fr) else '"%s"' % a) + (' thru %s' % lit(b) if b != a else '') for a, b in c.vals)))
        step = 4 if lv == 1 else 5
        for k in x.kids: L += self.decl(k, lv + step)
        return L


def lit(v):
    s = '%d.%03d' % (int(abs(v)), abs(v) * 1000 % 1000); s = s.rstrip('0').rstrip('.')
    return ('-' if v < 0 else '') + s


# ---- running

def run_ours(m, d, emu):
    for x in os.listdir(d): os.remove(os.path.join(d, x))
    f = os.path.join(d, 'p.cbl')
    open(f, 'w').write(m.source())
    p = subprocess.run(['bash', os.path.join(ROOT, 'cobol', 'compile.sh'), '-free', '-std=%d' % m.std, f, '-o', os.path.join(d, 'p.s32x')], capture_output=True, text=True)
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
    d = tempfile.mkdtemp(prefix='cd%d-' % seed, dir=tmp)
    try:
        m = Prog(seed)
        df = first_diff(m.answer, run_ours(m, d, emu))
        return seed, df and 'std %d line %d\n    want %s\n    got  %s' % (m.std, df[0] + 1, df[1], df[2])
    except Exception as e: return seed, 'the model: %r' % e
    finally: shutil.rmtree(d, ignore_errors=True)


def reduce(seed, emu, tmp):
    m = Prog(seed)
    d = tempfile.mkdtemp(prefix='cdr-', dir=tmp)
    def bad():
        try: m.answer = m.execute()
        except (Again, AttributeError, AssertionError, KeyError, IndexError): return False
        df = first_diff(m.answer, run_ours(m, d, emu))
        return df is not None and ('BUILD' in df[2]) == build
    try:
        build = run_ours(m, d, emu)[0][:5] == 'BUILD'
        if not bad(): return None
        for u in m.units:
            size = max(1, len(u.body) // 2)
            while True:
                i = 0
                while i < len(u.body):
                    keep = u.body[:]; del u.body[i:i + size]
                    if not bad(): u.body[:] = keep; i += size
                if size == 1: break
                size //= 2
        def relay():
            for u in m.units:
                for x in u.recs: lay(x, 0)
                for s in u.sixes: s.off = s.a.off; s.size = (s.b.off + s.b.size if s.b else s.a.off + s.a.size) - s.a.off
        def without(L, x):                                              # the data entries, one at a time
            i = L.index(x); L.pop(i)
            try: relay(); ok = bad()
            except Again: ok = False
            if not ok: L.insert(i, x); relay()
            return ok
        for u in m.units:
            for x in u.sixes[:]: without(u.sixes, x)
            u.recs = u.recs[:]
            for x in u.recs[:]:
                if not any(y.redef is x for y in u.recs) and without(u.recs, x): continue
                for k in list(x.all()):
                    for c in k.conds[:]: without(k.conds, c)
                    if k.parent and k in k.parent.kids: without(k.parent.kids, k)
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
    if a.cmd == 'show':
        m = Prog(a.seed)
        print('*> std %d\n' % m.std + m.source() + '\n'.join('*> ' + x for x in m.answer))
        return 0
    if a.cmd == 'reduce':
        x = reduce(a.seed, a.emu, tmp)
        if not x: print('seed %d does not fail' % a.seed); return 0
        m, got = x
        t = '*> std %d\n' % m.std + m.source() + ''.join('*> want %s\n' % l for l in m.answer) + ''.join('*> got  %s\n' % l for l in got)
        if a.o: open(a.o, 'w').write(t)
        print(t, end='')
        return 1
    bad = 0
    with cf.ThreadPoolExecutor(a.j) as ex:
        for s, why in ex.map(lambda s: check(s, a.emu, tmp), range(a.s, a.s + a.n)):
            if why: bad += 1; print('seed %d: %s' % (s, why), flush=True)
    print('cobdata: %d programs, %d wrong' % (a.n, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
