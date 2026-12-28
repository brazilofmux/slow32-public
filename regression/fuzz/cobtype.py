#!/usr/bin/env python3
"""cobtype.py -- random type declarations and based storage (cobol ISSUES-174).

Types within types (TYPEDEF, some STRONG), used by records of the program, by
tables, by BASED items and by a called program's parameters, with VALUE,
condition-names, REDEFINES, OCCURS and JUSTIFIED inside them and level-numbers
that must be moved; and pointers -- ALLOCATE of an item or of characters,
INITIALIZED or not, FREE, SET of an address, UP BY and DOWN BY, relations,
chains of nodes in allocated storage.  The model keeps storage as bytes
(13.18.57.4: the type's description is as if written in place; 14.9.3.4), so
two descriptions of the same bytes are one storage.

  cobtype.py run [-n N] [-s FIRST] [-j J] [--emu E]
  cobtype.py show SEED
  cobtype.py reduce SEED [-o F]
"""
import sys, random
from fractions import Fraction as Fr
import cobfn, cobdata
from cobdata import NUM, enc, dec, Again

KINDS = ['x', 'x', 'x', 'd4', 'dv', 'sv', 'sl', 'st', 'b2', 'b4', 'p3', 'p4', 'c5', 'b8']
SHOW = '-(9)9.999'


class F:                                        # an entry as written: a leaf, a group or a use of a type
    def __init__(self, name, kind, n=0, kids=(), typ=None): self.name, self.kind, self.n, self.kids, self.typ, self.occ, self.val, self.conds, self.redef, self.just = name, kind, n, list(kids), typ, 0, None, [], None, False


class E:                                        # an entry as it is: a type's description in place
    def __init__(self, f, up, key=None):
        self.f, self.name, self.up, self.occ, self.redef, self.key = f, f.name, up, f.occ, f.redef, key
        s, val = f, f.val
        while s.typ:
            s = s.typ
            if val is None: val = s.val
        self.kind, self.n, self.val, self.just = s.kind, s.n, val, s.just or f.just
        self.conds = s.conds
        k = f.typ if f.typ and f.typ.strong else None
        self.kids = [E(c, self) for c in s.kids]
        self.key = k.name if k else None
        if up is None or self.key: self.mark(self.key)
        self.vary = any(c.vary for c in self.kids)
    def mark(self, key):
        self.key = key if self.kids else None
        for i, c in enumerate(self.kids):
            if key and not c.key: c.mark(key + '#%d' % i)
    def lay(self, at):
        self.off = cur = at
        for i, c in enumerate(self.kids):
            if c.redef: c.lay(next(k.off for k in self.kids[:i] if k.name == c.redef)); continue
            c.lay(cur); cur += c.size * (c.occ or 1)
        self.size = (cur - at) if self.kids else 4 if self.kind == 'ptr' else NUM[self.kind][2] if self.kind in NUM else self.n
    def leaves(self, subs=(), at=0):            # (entry, subscripts, offset)
        for i in range(self.occ or 1):
            s = subs + ((i + 1,) if self.occ else ()); a = at + self.off - (self.up.off if self.up else 0) + i * self.size
            if not self.kids: yield self, s, a
            for c in self.kids: yield from c.leaves(s, a)
    def path(self): return [self] + (self.up.path() if self.up else [])
    def quiet(self): return any(p.redef or not p.name for p in self.path())


class Block:
    def __init__(self, n, heap): self.b, self.heap, self.live, self.ptr = [None] * n, heap, True, {}


class Rec:                                      # a record of the program: base is where a based one is
    def __init__(self, name, f, based=False):
        self.name, self.f, self.based = name, f, based
        self.e = E(f, None); self.e.lay(0); self.block = None if based else Block(self.e.size, False); self.off = 0


class Prog:
    def __init__(self, seed):
        r = self.r = random.Random(seed); self.std = r.choice([2002, 2014, 2023])
        self.types, self.serial, self.making = [], 0, True
        for i in range(r.randint(2, 6)): self.types.append(self.type(i))
        self.making = False
        self.recs = []
        while len(self.recs) < r.randint(2, 5):
            self.recs.append(Rec('w-%d' % (len(self.recs) + 1), self.use('w-%d' % (len(self.recs) + 1))))
        node = F('node', 'g', 0, [F('nx', 'ptr'), self.leaf('f1'), self.leaf('f2')]); node.strong = True; self.types.append(node)     # (a pointer's place: 13.18.60.3 rule 14)
        self.based = []
        for i in range(r.choice([1, 2, 3])):
            nm = 'b-%d' % (i + 1)
            f = self.use(nm) if r.random() < .6 else F(nm, 'type', typ=node)
            self.based.append(Rec(nm, f, True))
        self.subs, self.stmts = [], []
        for k in range(r.randint(8, 18)):
            for _ in range(60):
                self.L, self.O = ['display "%d"' % (k + 1)], [str(k + 1)]
                try: self.statement(); break
                except Again: pass
            else: continue
            self.stmts.append((self.L, self.O))
        self.answer = [o for s in self.stmts for o in s[1]]

    # -- types

    def leaf(self, name):
        r = self.r; k = r.choice(KINDS); f = F(name, k, r.randint(1, 8) if k == 'x' else 0)
        if r.random() < .45: f.val = self.value(k, f.n)
        f.just = k == 'x' and r.random() < .12
        if f.just: f.val = None
        if name and r.random() < .25:
            f.conds = [('c%d' % (j + 1), self.value(k, f.n)) for j in range(r.randint(1, 2))]
        return f

    def value(self, k, n):
        r = self.r
        if k == 'x': return ''.join(r.choice('abcdxyzABC0123') for _ in range(r.randint(1, n)))
        _, _, _, dg, d, sg, _ = NUM[k]
        v = Fr(r.randint(0, 10 ** r.randint(1, min(dg, 6)) - 1), 10 ** d)
        return -v if sg and r.random() < .4 else v

    def type(self, i):
        r = self.r; name = 't-%d' % (i + 1)
        if r.random() < .3: f = self.leaf(name); f.strong = False
        else:
            strong = r.random() < .35
            f = F(name, 'g', 0, self.fields(1, strong)); f.strong = strong
        f.name = name; return f

    def fields(self, depth, strong):             # names differ by type and depth, so the whole path is one item's
        r = self.r; out = []; pre = '%s%s' % (chr(96 + len(self.types) + 1) if self.making else 'z', 'fgh'[depth - 1])
        for i in range(r.randint(1, 4)):
            nm = '%s%d' % (pre, i + 1) if r.random() < .92 else None
            t = [t for t in self.types if (not redefined(t) if strong else not t.strong)]
            if strong and nm and r.random() < .1: out.append(F(nm, 'ptr')); continue
            x = r.random()
            if t and x < .35: f = F(nm, 'type', typ=r.choice(t))
            elif depth < 3 and x < .5: f = F(nm, 'g', 0, self.fields(depth + 1, strong))
            else: f = self.leaf(nm)
            if nm and r.random() < .2 and depth < 3: f.occ = r.randint(2, 3)
            if f.typ and f.typ.kind != 'g' and not f.occ and r.random() < .3 and not f.typ.just: f.val = self.value(f.typ.kind, f.typ.n)
            if f.typ and nm is None and f.typ.kind == 'g': f.name = '%s%d' % (pre, i + 1)
            if f.kind == 'g' and nm is None: f.name = '%s%d' % (pre, i + 1)
            out.append(f)
            if not strong and f.kind in ('x', 'd4') and f.name and not f.occ and r.random() < .25:
                q = F('%sr%d' % (pre, i + 1), 'x', r.randint(1, f.n or 4)); q.redef = f.name; out.append(q)
        return out

    def use(self, name):
        r = self.r
        if r.random() < .75: t = r.choice(self.types); f = F(name, 'type', typ=t)
        else: f = F(name, 'g', 0, self.fields(1, False))
        if f.typ and f.typ.kind != 'g' and r.random() < .4 and not f.typ.just: f.val = self.value(f.typ.kind, f.typ.n)
        return f

    # -- names, bytes

    def nm(self, rec, e, subs):
        q = [p.name for p in e.path() if p.name]
        return ' of '.join(q) + (' (%s)' % ' '.join(map(str, subs)) if subs else '')

    def get(self, rec, o, n):
        if rec.block is None or not rec.block.live: raise Again
        a = rec.off + o
        if a < 0 or a + n > len(rec.block.b): raise Again
        return rec.block.b[a:a + n]

    def put(self, rec, o, b):
        self.get(rec, o, len(b)); a = rec.off + o; rec.block.b[a:a + len(b)] = b
        for k in [k for k in rec.block.ptr if a - 4 < k < a + len(b)]: del rec.block.ptr[k]

    def bytes_of(self, e, v):
        if e.kind != 'x': return enc(e.kind, v)
        v = v[:e.n] if not e.just else v[-e.n:]
        return [ord(c) for c in (v.rjust(e.n) if e.just else v.ljust(e.n))]

    def pick(self, rec):
        c = [l for l in rec.e.leaves() if l[0].kind != 'ptr' and all(p.name for p in l[0].path())]
        if not c: raise Again
        return self.r.choice(c)

    def show(self, rec, l):
        e, s, o = l; b = self.get(rec, o, e.size); n = self.nm(rec, e, s)
        if None in b: raise Again
        if e.kind == 'x':
            if any(not 32 <= c < 127 for c in b): raise Again
            self.L.append('display "[" %s "]"' % n); self.O.append('[' + ''.join(map(chr, b)) + ']')
        else:
            v = dec(e.kind, b)
            if abs(v) >= 10 ** 9: raise Again
            m = int(abs(v) * 1000); self.L.append('move %s to shw display shw' % n)
            self.O.append(('-' * (v < 0) + '%d.%03d' % (m // 1000, m % 1000)).rjust(len('---------9.999')))

    def shows(self, rec, n=4):
        c = [l for l in rec.e.leaves() if l[0].kind != 'ptr' and all(p.name for p in l[0].path())]
        for l in self.r.sample(c, min(n, len(c))):
            m = len(self.L), len(self.O)
            try: self.show(rec, l)
            except Again: del self.L[m[0]:], self.O[m[1]:]

    def store(self, rec, l=None):
        e, s, o = l or self.pick(rec); v = self.value(e.kind, e.n)
        if e.kind == 'x' and any(p.redef for p in e.path()): pass
        self.put(rec, o, self.bytes_of(e, v))
        self.L.append('move %s to %s' % ('"%s"' % v if e.kind == 'x' else lit(v), self.nm(rec, e, s)))

    def initial(self, rec, full):               # TO VALUE THEN TO DEFAULT, FILLER too; or as the program begins
        for e, s, o in rec.e.leaves():
            if any(p.redef for p in e.path()): continue
            if not full and not e.name: continue
            if e.kind == 'ptr': self.setp(rec, o, None); continue
            if full and e.val is not None: b = self.bytes_of(e, e.val)
            else: b = [32] * e.n if e.kind == 'x' else enc(e.kind, Fr(0))
            self.put(rec, o, b)

    def fresh(self, rec):
        self.initial(rec, True); self.L.append('initialize %s with filler all to value then to default' % rec.name)

    # -- pointers: None, or (block, offset); in a record's bytes, beside them

    def setp(self, rec, o, v):
        self.put(rec, o, [0] * 4 if v is None else [None] * 4)
        if v is not None: rec.block.ptr[rec.off + o] = v

    def getp(self, rec, o):
        b = self.get(rec, o, 4)
        if rec.off + o in rec.block.ptr: return rec.block.ptr[rec.off + o]
        if b == [0] * 4: return None
        raise Again

    # -- statements

    def statement(self):
        r = self.r
        k = r.choice(['begin', 'init', 'move', 'cmp', 'cond', 'call', 'len', 'ptr', 'ptr', 'ptr', 'group'])
        if k == 'ptr': return self.pointers()
        rec = r.choice(self.recs)
        if k == 'begin' and not self.stmts:
            for x in self.recs: self.initial(x, True); self.shows(x, 6)
            return
        self.fresh(rec)
        for _ in range(r.randint(0, 3)): self.store(rec)
        if k == 'init':
            f = r.choice(['', ' with filler all to value then to default']) if r.random() < .8 else ' all to value'
            if f == ' all to value':
                for e, s, o in rec.e.leaves():
                    if e.val is not None and e.name and not any(p.redef for p in e.path()): self.put(rec, o, self.bytes_of(e, e.val))
                if not any(e.val is not None and e.name for e, _, _ in rec.e.leaves()): raise Again
            else: self.initial(rec, bool(f))
            self.L.append('initialize ' + rec.name + f); self.shows(rec, 6)
        elif k in ('move', 'cmp'):
            c = [q for q in self.recs if q is not rec and q.e.kids and rec.e.kids and (q.e.key == rec.e.key)]
            if not c: raise Again
            q = r.choice(c); self.fresh(q)
            for _ in range(r.randint(0, 2)): self.store(q)
            if k == 'move':
                b = self.get(rec, 0, rec.e.size)[:q.e.size]; self.put(q, 0, b + [32] * (q.e.size - len(b)))
                self.L.append('move %s to %s' % (rec.name, q.name)); self.shows(q, 6)
            else:
                if r.random() < .5:
                    if rec.e.key: self.put(q, 0, self.get(rec, 0, rec.e.size)); self.L.append('move %s to %s' % (rec.name, q.name))
                    if r.random() < .5: self.store(q)
                a, b = self.get(rec, 0, rec.e.size), self.get(q, 0, q.e.size)
                if None in a or None in b: raise Again
                if rec.e.key:
                    if any(l[0].kind == 'ptr' for l in rec.e.leaves()): raise Again
                    c = 0
                    for (e, s, o) in rec.e.leaves():
                        if c: break
                        x, y = a[o:o + e.size], b[o:o + e.size]
                        if e.kind != 'x': x, y = dec(e.kind, x), dec(e.kind, y)
                        c = (x > y) - (x < y)
                else:
                    n = max(len(a), len(b)); a, b = a + [32] * (n - len(a)), b + [32] * (n - len(b)); c = (a > b) - (a < b)
                op = r.choice(['=', '<', '>'])
                self.L.append('if %s %s %s display "yes" else display "no" end-if' % (rec.name, op, q.name)); self.O.append('yes' if {'=': c == 0, '<': c < 0, '>': c > 0}[op] else 'no')
        elif k == 'cond':
            c = [l for l in rec.e.leaves() if l[0].conds and all(p.name for p in l[0].path())]
            if not c: raise Again
            e, s, o = r.choice(c); n, v = r.choice(e.conds)
            q = ' of '.join([n] + [p.name for p in e.path()]) + (' (%s)' % ' '.join(map(str, s)) if s else '')
            if r.random() < .6:
                self.put(rec, o, self.bytes_of(e, v) if e.kind != 'x' else [ord(ch) for ch in v.ljust(e.n)])
                self.L.append('set %s to true' % q); self.show(rec, (e, s, o))
            n, v = r.choice(e.conds); b = self.get(rec, o, e.size)
            q = ' of '.join([n] + [p.name for p in e.path()]) + (' (%s)' % ' '.join(map(str, s)) if s else '')
            t = b == [ord(ch) for ch in v.ljust(e.n)] if e.kind == 'x' else dec(e.kind, b) == v
            self.L.append('if %s display "true" else display "false" end-if' % q); self.O.append('true' if t else 'false')
        elif k == 'len':
            e = r.choice(rec.e.path() + [l[0] for l in rec.e.leaves() if all(p.name for p in l[0].path())]); s = [1 for p in e.path() if p.occ]
            self.L.append('move function length(%s) to shw display shw' % self.nm(rec, e, s)); self.O.append(('%d.000' % e.size).rjust(14))
        elif k == 'group':
            c = [e for e in self.groups(rec.e) if all(p.name for p in e.path()) and all(l[0].kind in ('x', 'd4', 'sl', 'st') for l in e.leaves())]
            if not c: raise Again
            e = r.choice(c); s = [r.randint(1, p.occ) for p in e.path()[::-1] if p.occ]
            o, i = 0, iter(s)
            for p in e.path()[::-1]: o += p.off - (p.up.off if p.up else 0) + ((next(i) - 1) * p.size if p.occ else 0)
            self.L.append('display "[" %s "]"' % self.nm(rec, e, s)); b = self.get(rec, o, e.size)
            if None in b: raise Again
            self.O.append('[' + ''.join(map(chr, b)) + ']')
        else:
            if not rec.f.typ or not rec.e.kids: raise Again
            self.serial += 1; n = 'sub%d' % self.serial; p = Rec('par', F('par', 'type', typ=rec.f.typ)); p.block = rec.block
            self.L.append('call "%s" using %s' % (n, rec.name)); L = self.L; self.L = []
            self.shows(p, 3); self.store(p); self.shows(p, 2)
            self.subs.append((n, rec.f.typ.name, self.L)); self.L = L; self.shows(rec, 3)

    def groups(self, e):
        if e.kids: yield e
        for c in e.kids: yield from self.groups(c)

    def ops(self): return [p for p in range(1, 5)]

    def pointers(self):
        r = self.r; P = {n: None for n in ['p-1', 'p-2', 'p-t (1)', 'p-t (2)', 'p-t (3)']}
        self.L.append('initialize ptrs p-1 p-2')
        for b in self.based: b.block, b.off = None, 0; self.L.append('set address of %s to null' % b.name)
        w = r.choice(self.recs); self.fresh(w)
        lens = {}
        def val(v): 
            if v and not v[0].live: raise Again
            return v
        for _ in range(r.randint(4, 14)):
            b = r.choice(self.based); p, q = r.choice(list(P)), r.choice(list(P))
            k = r.choice(['alloc', 'alloc', 'alloc', 'chars', 'seta', 'seta', 'getaddr', 'copy', 'updown', 'updown', 'cmp', 'cmp', 'store', 'store', 'store', 'show', 'show', 'free', 'link', 'link', 'follow', 'follow', 'init', 'whole'])
            mark = len(self.L), len(self.O); was = dict(P), [(x.block, x.off) for x in self.based]
            try:
                if k == 'alloc':
                    init, ret = r.random() < .6, r.random() < .5
                    b.block, b.off = Block(b.e.size, True), 0
                    if init: self.initial(b, True)
                    if ret: P[p] = (b.block, 0)
                    self.L.append('allocate ' + b.name + ' initialized' * init + (' returning ' + p) * ret)
                elif k == 'chars':
                    n, init = r.randint(0, 60), r.random() < .6
                    x = Block(n, True); P[p] = (x, 0) if n else None
                    if init: x.b = [0] * n
                    self.L.append(r.choice(['allocate %d characters', 'move %d to num allocate num characters', 'move %d to num allocate num * 1 + 0 characters']) % n + ' initialized' * init + ' returning ' + p)
                elif k == 'seta':
                    v = val(P[p])
                    b.block, b.off = v if v else (None, 0); self.L.append('set address of %s to %s' % (b.name, p))
                elif k == 'getaddr':
                    x = r.choice([b, w]); 
                    if x.block is None: P[p] = None
                    else: P[p] = val((x.block, x.off))
                    if x.block is None or r.random() < .5: self.L.append('set %s to address of %s' % (p, x.name))
                    else:
                        e, s, o = self.pick(x)
                        if x.e.key or any(q.key for q in e.path()): raise Again      # (8.4.3.11 rule 2)
                        P[p] = (x.block, x.off + o); self.L.append('set %s to address of %s' % (p, self.nm(x, e, s)))
                elif k == 'copy': P[p] = val(P[q]); self.L.append('set %s to %s' % (p, q))
                elif k == 'updown':
                    v = val(P[p]); d = r.randint(-20, 20)
                    if not v or not 0 <= v[1] + d <= len(v[0].b): raise Again
                    P[p] = (v[0], v[1] + d); self.L.append(r.choice(['set %s %s by %d' % (p, 'up' if d >= 0 else 'down', abs(d)), 'move %d to num set %s %s by num' % (abs(d), p, 'up' if d >= 0 else 'down')]))
                elif k == 'cmp':
                    x = val(P[p]); t = r.random()
                    if t < .4: y, n = val(P[q]), q
                    elif t < .7: y, n = None, 'null'
                    else: y, n = val((b.block, b.off)) if b.block else None, 'address of ' + b.name
                    if x and y and x[0] is not y[0] and (x[1] == len(x[0].b) or y[1] == len(y[0].b)): raise Again      # one past the end may be another's beginning
                    t = r.random() < .5
                    self.L.append('if %s %s %s display "yes" else display "no" end-if' % (p, '=' if t else 'not =', n)); self.O.append('yes' if (x == y) == t else 'no')
                elif k == 'store': self.store(b)
                elif k == 'show': self.show(b, self.pick(b))
                elif k == 'free':
                    v = val(P[p])
                    if v:
                        if v[1] or not v[0].heap: raise Again
                        v[0].live = False
                    P[p] = None; self.L.append('free ' + p)
                elif k in ('link', 'follow'):
                    l = [l for l in b.e.leaves() if l[0].kind == 'ptr']
                    if not l: raise Again
                    l = r.choice(l); nx = self.nm(b, l[0], l[1])
                    if k == 'link': v = val(P[p]); self.setp(b, l[2], v); self.L.append('set %s to %s' % (nx, p))
                    else:
                        v = val(self.getp(b, l[2])); x = r.choice([b.name, None])
                        if x: b.block, b.off = v if v else (None, 0); self.L.append('set address of %s to %s' % (b.name, nx))
                        else: P[p] = v; self.L.append('set %s to %s' % (p, nx))
                elif k == 'init':
                    self.get(b, 0, b.e.size); self.initial(b, True); self.L.append('initialize %s with filler all to value then to default' % b.name)
                else:
                    c = [x for x in self.based + self.recs if x is not b and x.e.kids and b.e.kids and x.e.key == b.e.key]
                    if not c or b.block is None or not b.block.live: raise Again
                    x = r.choice(c); s = self.get(b, 0, b.e.size); 
                    if b.block.ptr or None in s or x.block is b.block: raise Again
                    self.put(x, 0, (s + [32] * x.e.size)[:x.e.size]); self.L.append('move %s to %s' % (b.name, x.name)); self.shows(x, 2)
            except Again:
                del self.L[mark[0]:], self.O[mark[1]:]; P.update(was[0])
                for x, y in zip(self.based, was[1]): x.block, x.off = y
        for b in self.based:
            if b.block and b.block.live: self.shows(b, 2)

    # -- text

    def entry(self, f, lv, step, ind, extra=''):
        if f.typ: d = ' type %s%s' % (self.r2.choice(['', 'to ']), f.typ.name)
        elif f.kind == 'g': d = ''
        elif f.kind == 'ptr': d = ' usage pointer'
        else: d = ' pic x(%d)' % f.n if f.kind == 'x' else ' pic %s %s' % NUM[f.kind][:2]
        d = (' redefines ' + f.redef if f.redef else '') + extra + d + (' occurs %d' % f.occ if f.occ else '') + (' justified right' if f.just else '')
        if f.val is not None: d += ' value ' + ('"%s"' % f.val if isinstance(f.val, str) else lit(f.val))
        L = ['%s%02d %s%s.' % (ind, lv, f.name or 'filler', d)]
        for n, v in f.conds: L.append('%s   88 %s value %s.' % (ind, n, '"%s"' % v if isinstance(v, str) else lit(v)))
        lo = lv + self.r2.choice([1, 4, step])
        for c in f.kids: L += self.entry(c, lo, step, ind + '   ')
        return L

    def source(self, only=None):
        self.r2 = random.Random(7); ss = only or self.stmts
        T = []
        for t in self.types: T += self.entry(t, 1, self.r2.choice([1, 5, 12]), '', self.r2.choice([' ', ' is ']) + 'typedef' + ' strong' * t.strong + (' global' if self.r2.random() < .3 else ''))
        L = ['identification division.', 'program-id. typ.', 'data division.', 'working-storage section.'] + T
        L += ['01 shw pic %s.' % SHOW, '01 num pic 9(4).', '01 ptab typedef strong.', '   05 p-t usage pointer occurs 3.', '01 ptrs type ptab.', '01 p-1 usage pointer.', '01 p-2 usage pointer.']
        for x in self.recs: L += self.entry(x.f, 1, 5, '')
        for x in self.based: L += self.entry(x.f, 1, 5, '', ' based')
        L += ['procedure division.', 'main-par.']
        for s in ss: L += ['    ' + t for t in s[0]] + ['    .']
        L += ['    stop run.', 'end program typ.']
        for n, t, b in self.subs:
            if any('"%s"' % n in l for s in ss for l in s[0]):
                L += ['identification division.', 'program-id. %s.' % n, 'data division.', 'working-storage section.', '01 shw pic %s.' % SHOW, 'linkage section.', '01 par type %s.' % t, 'procedure division using par.'] + ['    ' + x for x in b] + ['    goback.', 'end program %s.' % n]
        return '\n'.join(L + [''])


def redefined(f): return bool(f.redef) or any(map(redefined, f.kids)) or bool(f.typ and redefined(f.typ))


def lit(v):
    a = abs(v); s = '%d' % a if a.denominator == 1 else ('%.3f' % float(a)).rstrip('0')
    return '-' * (v < 0) + s


if __name__ == '__main__':
    cobfn.Prog, cobfn.__doc__ = Prog, __doc__
    sys.exit(cobfn.main('cobtype'))
