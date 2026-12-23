#!/usr/bin/env python3
"""cfuzz.py -- random-program differential for the stage08 C compiler.

Each seed makes one deterministic C program with no undefined behaviour:
32- and 64-bit unsigned arithmetic (wraps), shifts by constants below the
width, division by an odd number, small local arrays indexed under a mask,
counted loops (constant trip counts, so full unrolling and last-pass
peeling fire), branches on the loop variable and on data, early returns,
switch, break and continue, and calls between the generated functions;
in the wide profile also doubles, some held in locals across statements
and calls, and changed through a union the way C libraries write fabs and
copysign (one word kept, the other made new: selfhost ISSUES-113's shape,
though 10,000 programs did not re-find it -- ffuzz.py did); and two-
dimensional arrays with pointers to their rows, spelled every way C
allows -- T (*p)[N], a pointer to an array typedef, a pointer-to-array
typedef, an array parameter -- with long long, unsigned, unsigned short
and long elements (selfhost ISSUES-124: fe * for typedef long fe[16]
was a long **, and long rows were int, with every gate here green,
because nothing generated the shape).  main prints
one line per call.  The program is built with clang (the oracle) and with
stage08's cc.s32x, both run under the reference-speed emulator, and the
outputs must match.  The oracle is built with -ffp-contract=off: stage08
never contracts, and clang's default folds a - b*c fused where SLOW-32,
with no FMA, rounds twice at run time.

    cfuzz.py run   [-n N] [-s FIRST] [-j JOBS] [--cc CC] [--keep DIR]
    cfuzz.py show  SEED                 # print the program for SEED
    cfuzz.py reduce SEED [--cc CC] [-o OUT.c]

`run` reports each seed whose outputs differ (or whose stage08 build or
run fails where clang's succeeds) and writes it to --keep (default
results-fuzz/).  `reduce` deletes statements, functions and calls and
shrinks expressions while the difference persists, and writes the small
program.  The reduced program is the regression test to add to
selfhost/stage08/tests.

Environment: KIT (default ~/s32x: crt0, libc, include for stage08
builds), LLVM (default ~/llvm-project/build/bin).
"""
import argparse
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '..'))
KIT = os.environ.get('KIT', os.path.expanduser('~/s32x'))
LLVM = os.environ.get('LLVM', os.path.expanduser('~/llvm-project/build/bin'))
AS = os.path.join(ROOT, 'tools/assembler/slow32asm')
LD = os.path.join(ROOT, 'tools/linker/s32-ld')
EMU = os.path.join(ROOT, 'tools/emulator/slow32-fast')
DBT = os.path.join(ROOT, 'tools/dbt/slow32-dbt')
CC08 = os.path.join(ROOT, 'selfhost/stage08/cc.s32x')

# ---------------------------------------------------------------- AST
# A program is a list of functions; a function holds a statement list.
# Statements and expressions are small lists/tuples so the reducer can
# walk and rewrite them.  Every expression has unsigned 32-bit value.


class Fn:
    def __init__(self, name, nparams):
        self.name = name
        self.nparams = nparams
        self.locals = []        # (name, ctype, init expr)
        self.arrays = []        # (name, ctype, n)
        self.ptrs = []          # unsigned * locals
        self.structs = []       # struct S locals
        self.body = []          # statements
        self.ret = None         # expression
        self.dlocals = []       # double locals, live across statements and calls
        self.mats = []          # (name, row kind): a local array of 4 rows
        self.rptrs = []         # (name, row kind, row offset): a pointer to a row of a mat


PROFILE = 'wide'     # 'narrow': scalars, local arrays and counted loops only; 'odd': wide and Gen.odd
PROFILES = ('wide', 'narrow', 'odd')


class Gen:
    def __init__(self, seed):
        self.r = random.Random(seed)
        self.wide_on = PROFILE != 'narrow'
        self.odd_on = PROFILE == 'odd'
        self.nodd = 0
        self.fns = []
        self.depth = 0
        self.loopvars = []      # loop variables in scope (read-only in bodies)
        self.loop_nest = 0
        self.cur = None
        self.nloop = 0
        self.in_row = False     # inside a row read's subscripts: no more of them

    # -- expressions
    def leaf(self):
        r = self.r
        c = r.random()
        f = self.cur
        if c < 0.18:
            return ('k', r.choice([0, 1, 2, 3, 5, 7, 8, 13, 16, 31, 100, 255, 256, 1000,
                                    0x7f, 0x80, 0xff, 0x1b, 4096, 65535, 0x7fffffff,
                                    0x80000000, 0xffffffff, r.randrange(1 << 32)]))
        if c < 0.30 and f.nparams:
            return ('v', 'p%d' % r.randrange(f.nparams))
        if c < 0.45 and self.loopvars:
            return ('v', '(unsigned)' + r.choice(self.loopvars))
        if c < 0.58 and f.arrays:
            a = r.choice(f.arrays)
            return ('idx', a[0], a[2], self.expr(2))
        if c < 0.64 and self.wide_on:
            return ('v', r.choice(GLOBALS))
        if c < 0.68 and self.wide_on:
            return ('idx', 'ga', 8, self.expr(1))
        if c < 0.74 and f.ptrs:
            return ('deref', r.choice(f.ptrs))
        if c < 0.80 and f.structs:
            return ('fld', r.choice(f.structs), r.choice('abcd'))
        if c < 0.88 and (f.mats or f.rptrs) and not self.in_row:
            return self.rowread()
        if f.locals:
            return ('v', r.choice(f.locals)[0])
        return ('k', r.randrange(1 << 16))

    def expr(self, d=None):
        r = self.r
        if d is None:
            d = 3
        if d <= 0 or r.random() < 0.25:
            return self.leaf()
        c = r.random()
        if c < 0.40:
            return ('bin', r.choice(['+', '-', '*', '&', '|', '^', '+', '-', '^']),
                    self.expr(d - 1), self.expr(d - 1))
        if c < 0.50:
            return ('shl' if r.random() < 0.5 else 'shr', self.expr(d - 1), r.randrange(32))
        if c < 0.55:
            return ('sar', self.expr(d - 1), r.randrange(32))
        if c < 0.63:
            return ('cmp', r.choice(['<', '<=', '>', '>=', '==', '!=']),
                    r.random() < 0.3, self.expr(d - 1), self.expr(d - 1))
        if c < 0.69:
            return ('sel', self.cond(d - 1), self.expr(d - 1), self.expr(d - 1))
        if c < 0.74:
            return ('cast', r.choice(['unsigned char', 'unsigned short', 'signed char', 'short']),
                    self.expr(d - 1))
        if c < 0.78:
            return ('div', r.choice(['/', '%']), self.expr(d - 1), self.expr(d - 1))
        if c < 0.82:
            return ('mulhi', self.expr(d - 1), self.expr(d - 1))
        if c < 0.86:
            return ('un', r.choice(['~', '-', '!']), self.expr(d - 1))
        if c < 0.92:
            callees = [g for g in self.fns if g is not self.cur]
            if callees and self.loop_nest <= 1:
                g = r.choice(callees)
                args = [self.expr(d - 2) for _ in range(g.nparams)]
                if self.wide_on and r.random() < 0.35:
                    # through a function-pointer table: an indirect call
                    return ('icall', g.nparams, self.expr(d - 2), args)
                return ('call', g.name, args)
        if c < 0.95 and self.wide_on:
            return self.wide(d)
        return ('addk', self.expr(d - 1), r.choice([1, 4, 5, 100, 1000, 2047, -1, -5, -2048]))

    def wide(self, d):
        """The second-tier forms: 64-bit, signed in range, floating point,
        and the fixed helpers that take pointers and structs."""
        r = self.r
        f = self.cur
        c = r.random()
        if c < 0.30:
            return ('w64', r.choice(['+', '-', '*', '^', '/', '%', '>>']),
                    self.expr(d - 1), self.expr(d - 1), r.randrange(64))
        if c < 0.55:
            return ('sgn', r.choice(['+', '-', '*', '/', '%', '>>', '<', '>=']),
                    self.expr(d - 1), self.expr(d - 1))
        if c < 0.72:
            return ('flt', self.dexpr(2))
        if c < 0.80:
            return ('dbits', self.dexpr(2))     # a double's two words, as an unsigned
        u4 = [a for a in f.arrays if a[1] == 'unsigned' and a[2] >= 4] + [('ga', 'unsigned', 8)]
        if c < 0.90:
            return ('sum4', r.choice(u4)[0])
        if f.rptrs and r.random() < 0.5:
            p = r.choice(f.rptrs)
            if r.random() < 0.5:
                return ('rsum', p[0], p[1], p[2])
            return ('rsz', p[0])
        if r.random() < 0.3:
            return ('rpmix', self.expr(d - 1), self.expr(d - 1))
        if f.structs:
            return ('shash', r.choice(f.structs))
        return ('sum4', 'ga')

    def rowread(self):
        """An element of a 2-D array: of a local one, through a pointer to
        one of its rows in any of C's spellings, or of the read-only
        globals through their row pointers."""
        self.in_row = True
        try:
            return self.rowread1()
        finally:
            self.in_row = False

    def rowread1(self):
        r = self.r
        f = self.cur
        c = r.random()
        if f.rptrs and c < 0.55:
            p = r.choice(f.rptrs)
            return ('rx', p[0], p[1], p[2], r.randrange(3), self.expr(1), self.expr(1))
        if f.mats and c < 0.85:
            m = r.choice(f.mats)
            return ('mx', m[0], m[1], self.expr(1), self.expr(1))
        return ('gx', r.choice(['gmp', 'glp']), self.expr(1), self.expr(1))

    def dexpr(self, d):
        r = self.r
        if d <= 0 or r.random() < 0.3:
            if r.random() < 0.3:
                # integer literals too: d * 2 (an int power of two beside a
                # double) was miscompiled for weeks with every double
                # constant here written as a floating literal
                # (selfhost ISSUES-100)
                return ('dk', r.choice(['0.5', '1.0', '3.25', '-2.75', '1e3', '0.1',
                                        '2', '4', '8', '3', '-2', '16']))
            if self.cur.dlocals and r.random() < 0.4:
                return ('dvar', r.choice(self.cur.dlocals))
            return ('dv', self.expr(1))
        c = r.random()
        if c < 0.50:
            return ('dbin', r.choice(['+', '-', '*']), self.dexpr(d - 1), self.dexpr(d - 1))
        if c < 0.66:
            return ('ddiv', self.dexpr(d - 1), self.expr(1))
        if c < 0.78:
            return ('dflt', self.dexpr(d - 1))
        if c < 0.90:
            # a double changed through a union, as C libraries write fabs
            # and copysign: one word kept, the other made new, and the pair
            # put back together (selfhost ISSUES-113 was such a pair)
            k = r.choice(['dabs_u', 'dneg_u', 'dcsign_u', 'dlo_u'])
            if k == 'dcsign_u':
                return ('dpun', k, self.dexpr(d - 1), self.dexpr(d - 1))
            if k == 'dlo_u':
                return ('dpun', k, self.dexpr(d - 1), self.expr(1))
            return ('dpun', k, self.dexpr(d - 1))
        return ('dsel', r.choice(['<', '>=', '==']), self.dexpr(d - 1), self.dexpr(d - 1),
                self.dexpr(d - 1), self.dexpr(d - 1))

    def cond(self, d=2):
        r = self.r
        if self.loopvars and r.random() < 0.35:
            # a test on the loop variable against a constant: what the
            # unroller folds and the peeler decides
            return ('lcmp', r.choice(['==', '!=', '<', '>=']), r.choice(self.loopvars),
                    r.randrange(0, 12))
        return ('cmp', r.choice(['<', '<=', '>', '>=', '==', '!=']), r.random() < 0.3,
                self.expr(d), self.expr(d))

    # -- statements
    def lvalue(self):
        f = self.cur
        c = self.r.random()
        if f.arrays and c < 0.25:
            a = self.r.choice(f.arrays)
            return ('idx', a[0], a[2], self.expr(1))
        if c < 0.33 and self.wide_on:
            return ('v', self.r.choice(GLOBALS))
        if c < 0.38 and self.wide_on:
            return ('idx', 'ga', 8, self.expr(1))
        if c < 0.48 and f.ptrs:
            return ('deref', self.r.choice(f.ptrs))
        if c < 0.58 and f.structs:
            return ('fld', self.r.choice(f.structs), self.r.choice('abcd'))
        return ('v', self.r.choice([l for l in f.locals if not l[0].startswith('i')])[0])

    def stmts(self, n):
        out = []
        for _ in range(n):
            s = self.stmt()
            if s:
                out.append(s)
        return out

    def stmt(self):
        r = self.r
        if self.odd_on and self.depth < 3 and r.random() < 0.25:
            return self.odd()
        c = r.random()
        if self.depth >= 3:
            c = c * 0.45
        if c < 0.40:
            if self.cur.dlocals and r.random() < 0.15:
                return ('dasg', r.choice(self.cur.dlocals), self.dexpr(2))
            return ('asg', r.choice(['=', '+=', '^=', '-=', '|=', '=']), self.lvalue(), self.expr())
        self.depth += 1
        try:
            if c < 0.58:
                els = self.stmts(r.randrange(0, 3)) if r.random() < 0.5 else None
                return ('if', self.cond(), self.stmts(r.randrange(1, 4)), els)
            if c < 0.80 and self.loop_nest < 2:
                return self.loop()
            if c < 0.86:
                return ('ret', self.cond(), self.expr())
            if c < 0.92:
                cases = []
                for k in r.sample(range(6), r.randrange(1, 4)):
                    cases.append((k, self.stmts(r.randrange(1, 3)), r.random() < 0.7))
                return ('switch', self.expr(2), cases)
            if c < 0.95 and self.loop_nest > 0:
                return ('brk', r.choice(['break', 'continue']), self.cond())
            if not self.wide_on:
                return ('asg', '=', self.lvalue(), self.expr())
            return self.stmt2()
        finally:
            self.depth -= 1

    def stmt2(self):
        """Pointers, structs, while/do and goto."""
        r = self.r
        f = self.cur
        c = r.random()
        if c < 0.18 and f.ptrs:
            return ('pset', r.choice(f.ptrs), self.ptarget())
        if c < 0.28 and f.ptrs:
            return ('bump', r.choice(f.ptrs), self.expr(2))
        if c < 0.36 and len(f.structs) >= 2:
            a, b = r.sample(f.structs, 2)
            return ('scopy', a, b)
        if c < 0.46 and f.structs:
            return ('smix', r.choice(f.structs), r.choice(f.structs), self.expr(2))
        if c < 0.62 and (f.mats or f.rptrs):
            return self.rowstore()
        if c < 0.70 and self.loop_nest < 2:
            return self.wloop()
        if c < 0.80:
            return ('goto', self.cond())
        return ('asg', '=', self.lvalue(), self.expr())

    def odd(self):
        """A block in one of the shapes selfhost ISSUES-150 found wrong,
        which the statements above never make: rodd writes them out."""
        r = self.r
        form = r.randrange(len(ODD))
        self.nodd += 1
        n = self.nodd           # the blocks inside take the next ones
        self.depth += 1
        body = self.stmts(r.randrange(0, 3)) if form in ODD_BODY else []
        self.depth -= 1
        ks = (r.randrange(1, 9), r.randrange(0, 6), r.randrange(0, 6))
        return ('odd', form, n, self.lvalue(), [self.expr(1) for _ in range(3)], ks, body)

    def rowstore(self):
        r = self.r
        f = self.cur
        op = r.choice(['=', '+=', '^=', '='])
        if f.rptrs and (not f.mats or r.random() < 0.6):
            p = r.choice(f.rptrs)
            same = [m for m in f.mats if m[1] == p[1]]
            if same and r.random() < 0.2:
                # point it at another array of its kind, the same row
                return ('rre', p[0], r.choice(same)[0], p[2], r.randrange(2))
            return ('rset', op, p[0], p[1], p[2], r.randrange(3), self.expr(1), self.expr(1),
                    self.expr(2))
        m = r.choice(f.mats)
        return ('mset', op, m[0], m[1], self.expr(1), self.expr(1), self.expr(2))

    def ptarget(self):
        """Something an unsigned * may point at, valid for the whole call."""
        r = self.r
        f = self.cur
        opts = [('addr', g) for g in GLOBALS[:3]]
        opts += [('addr', n) for (n, t, _) in f.locals if t == 'unsigned' and not n.startswith('i')]
        opts += [('addre', a[0], a[2], self.expr(1)) for a in f.arrays if a[1] == 'unsigned']
        opts += [('addre', 'ga', 8, self.expr(1))]
        opts += [('addrf', st) for st in f.structs]
        return r.choice(opts)

    def wloop(self):
        r = self.r
        v = 'i%d' % self.nloop
        self.nloop += 1
        self.cur.locals.append((v, 'int', ('k', 0)))
        kind = r.choice(['while', 'do'])
        lim = r.randrange(1, 12)
        self.loopvars.append(v)
        self.loop_nest += 1
        cond = self.cond()
        body = self.stmts(r.randrange(1, 4))
        self.loop_nest -= 1
        self.loopvars.pop()
        return (kind, v, lim, cond, body)

    def loop(self):
        r = self.r
        v = 'i%d' % self.nloop
        self.nloop += 1
        self.cur.locals.append((v, 'int', ('k', 0)))
        lo = r.randrange(0, 4)
        hi = lo + r.randrange(1, 15)
        step = r.choice([1, 1, 1, 2, 3])
        down = r.random() < 0.2
        self.loopvars.append(v)
        self.loop_nest += 1
        body = self.stmts(r.randrange(1, 5))
        self.loop_nest -= 1
        self.loopvars.pop()
        return ('for', v, lo, hi, step, down, body)

    def function(self, name):
        r = self.r
        f = Fn(name, r.randrange(1, 4))
        self.cur = f
        self.nloop = 0
        for k in range(r.randrange(2, 6)):
            t = r.choice(['unsigned', 'unsigned', 'unsigned', 'int', 'unsigned char',
                          'unsigned short', 'unsigned long long'])
            f.locals.append(('v%d' % k, t, None))
        for k in range(r.randrange(0, 3)):
            f.arrays.append(('a%d' % k, r.choice(['unsigned', 'unsigned char', 'unsigned short']),
                             r.choice([4, 8, 16])))
        for k in range(r.choice([0, 0, 1, 2]) if self.wide_on else 0):
            f.structs.append('s%d' % k)
        for k in range(r.choice([0, 0, 1, 2]) if self.wide_on else 0):
            f.ptrs.append('q%d' % k)
        if self.wide_on and r.random() < 0.5:
            f.dlocals = ['dl0', 'dl1']
        if self.wide_on and r.random() < 0.4:
            for k in range(r.randrange(1, 3)):
                f.mats.append(('m%d' % k, r.choice(sorted(ROWK))))
            for k in range(r.randrange(0, 3)):
                m = r.choice(f.mats)
                f.rptrs.append(('r%d' % k, m[1], r.randrange(4)))
        f.locals = [(n, t, self.expr(2)) for (n, t, _) in f.locals]
        f.body = self.stmts(r.randrange(2, 7))
        f.ret = self.expr()
        return f

    def program(self):
        for k in range(self.r.randrange(2, 6)):
            self.fns.append(self.function('f%d' % k))
        calls = []
        for g in self.fns:
            for _ in range(self.r.randrange(1, 4)):
                calls.append((g.name, [self.r.randrange(1 << 32) if self.r.random() < 0.5
                                       else self.r.randrange(64) for _ in range(g.nparams)]))
        return self.fns, calls


# ---------------------------------------------------------------- render
def rx(e):
    k = e[0]
    if k == 'k':
        return '%uu' % (e[1] & 0xffffffff)
    if k == 'v':
        return '(unsigned)%s' % e[1] if not e[1].startswith('(') else e[1]
    if k == 'raw':
        return e[1]
    if k == 'idx':
        return '(unsigned)%s[(%s) & %du]' % (e[1], rx(e[3]), e[2] - 1)
    if k == 'bin':
        return '(%s %s %s)' % (rx(e[2]), e[1], rx(e[3]))
    if k == 'shl':
        return '(%s << %d)' % (rx(e[1]), e[2])
    if k == 'shr':
        return '(%s >> %d)' % (rx(e[1]), e[2])
    if k == 'sar':
        return '(unsigned)((int)%s >> %d)' % (rx(e[1]), e[2])
    if k == 'cmp':
        if e[2]:
            return '(unsigned)((int)%s %s (int)%s)' % (rx(e[3]), e[1], rx(e[4]))
        return '(unsigned)(%s %s %s)' % (rx(e[3]), e[1], rx(e[4]))
    if k == 'lcmp':
        return '(unsigned)(%s %s %d)' % (e[2], e[1], e[3])
    if k == 'sel':
        return '(%s ? %s : %s)' % (rx(e[1]), rx(e[2]), rx(e[3]))
    if k == 'cast':
        return '(unsigned)(%s)%s' % (e[1], rx(e[2]))
    if k == 'div':
        return '(%s %s (%s | 1u))' % (rx(e[2]), e[1], rx(e[3]))
    if k == 'mulhi':
        return '(unsigned)(((unsigned long long)%s * %s) >> 32)' % (rx(e[1]), rx(e[2]))
    if k == 'un':
        if e[1] == '!':
            return '(unsigned)!%s' % rx(e[2])
        if e[1] == '-':
            return '(0u - %s)' % rx(e[2])
        return '(~%s)' % rx(e[2])
    if k == 'call':
        return '%s(%s)' % (e[1], ', '.join(rx(a) for a in e[2]) or '')
    if k == 'icall':
        # ft<n> lists the n-parameter functions in program order; index
        # only the ones before the caller, so calls still never go upward
        # (worked out here, not at generation, so a reduction that drops
        # functions keeps the rule)
        tables, order, me = ICALL_CTX
        k = sum(1 for nm in tables.get(e[1], []) if order[nm] < order[me])
        if k == 0:
            return '7u'
        return 'ft%d[(%s) %% %du](%s)' % (e[1], rx(e[2]), k, ', '.join(rx(a) for a in e[3]))
    if k == 'addk':
        return '(%s + %du)' % (rx(e[1]), e[2]) if e[2] >= 0 else '(%s - %du)' % (rx(e[1]), -e[2])
    if k == 'deref':
        return '(*%s)' % e[1]
    if k == 'fld':
        return '(unsigned)%s.%s' % (e[1], e[2])
    if k == 'w64':
        a = '(((unsigned long long)%s << 17) | %s)' % (rx(e[2]), rx(e[3]))
        b = '((unsigned long long)%s * 2654435761u + 1u)' % rx(e[3])
        if e[1] in ('/', '%'):
            return '(unsigned)((%s %s (%s | 1u)) >> %d)' % (a, e[1], b, e[4] % 32)
        if e[1] == '>>':
            return '(unsigned)(%s >> %d)' % (a, e[4])
        return '(unsigned)((%s %s %s) >> %d)' % (a, e[1], b, e[4] % 48)
    if k == 'sgn':
        a = '((int)(%s & 0xffffu) - 32768)' % rx(e[2])
        b = '((int)(%s & 0x7fffu))' % rx(e[3])
        if e[1] in ('/', '%'):
            return '(unsigned)(%s %s (%s | 1))' % (a, e[1], b)
        if e[1] == '>>':
            return '(unsigned)(%s >> (int)(%s & 15u))' % (a, rx(e[3]))
        return '(unsigned)(%s %s %s)' % (a, e[1], b)
    if k == 'flt':
        return 'fcv(%s)' % rd(e[1])
    if k == 'dbits':
        return 'dbits(%s)' % rd(e[1])
    if k == 'sum4':
        return 'sum4(%s)' % e[1]
    if k == 'shash':
        return 'shash(%s)' % e[1]
    if k == 'mx':
        return '(unsigned)%s[(%s) & 3u][(%s) %% %du]' % (e[1], rx(e[3]), rx(e[4]), ROWK[e[2]][1])
    if k == 'rx':
        return '(unsigned)%s' % rrow(e[1], e[2], e[3], e[4], e[5], e[6])
    if k == 'gx':
        cols = 4 if e[1] == 'gmp' else 6
        return '(unsigned)%s[(%s) %% 3u][(%s) %% %du]' % (e[1], rx(e[2]), rx(e[3]), cols)
    if k == 'rsum':
        return 'rsum_%s(%s, %d)' % (e[2], e[1], 4 - e[3])
    if k == 'rsz':
        return ('(unsigned)(sizeof *%s + sizeof %s[0][0] * 3u + '
                '(unsigned)((char *)(%s + 1) - (char *)%s))' % (e[1], e[1], e[1], e[1]))
    if k == 'rpmix':
        return 'rpmix(%s, %s)' % (rx(e[1]), rx(e[2]))
    raise ValueError(k)


def rrow(p, kind, off, form, i, j):
    """Element [i][j] of the rows p points to, p's row off of 4: as
    p[i][j], (*(p + i))[j] or (p + i)[0][j]."""
    n = 4 - off
    ri = '(%s) %% %du' % (rx(i), n)
    cj = '(%s) %% %du' % (rx(j), ROWK[kind][1])
    if form == 1:
        return '(*(%s + %s))[%s]' % (p, ri, cj)
    if form == 2:
        return '(%s + %s)[0][%s]' % (p, ri, cj)
    return '%s[%s][%s]' % (p, ri, cj)


def rd(e):
    k = e[0]
    if k == 'dk':
        return e[1]
    if k == 'dv':
        return '(double)(%s & 0xffffu)' % rx(e[1])
    if k == 'dbin':
        return '(%s %s %s)' % (rd(e[2]), e[1], rd(e[3]))
    if k == 'ddiv':
        return '(%s / ((double)(%s & 0xffu) + 1.0))' % (rd(e[1]), rx(e[2]))
    if k == 'dflt':
        return '(double)(float)%s' % rd(e[1])
    if k == 'dsel':
        return '(%s %s %s ? %s : %s)' % (rd(e[2]), e[1], rd(e[3]), rd(e[4]), rd(e[5]))
    if k == 'dvar':
        return e[1]
    if k == 'dpun':
        if e[1] == 'dlo_u':
            return 'dlo_u(%s, %s)' % (rd(e[2]), rx(e[3]))
        return '%s(%s)' % (e[1], ', '.join(rd(x) for x in e[2:]))
    # an unsigned expression the reducer put in a double's place
    return '(double)%s' % rx(e)


# The 'odd' profile's blocks.  Each has three unsigneds, oa, ob and oc, and
# leaves its answer in ox; @ is a label number, K, L and M small constants,
# $ where statements go.  Every loop ends, whatever the three are.
ODD = [
    # a store on one of two ways into a loop, which loads what it stores
    ['unsigned on = oa % 5u + 1u;', 'if (ob & 1u) { g1 = oc; goto o@; }', 'o@: ox = ox * 3u + g1;', '$',
     'if (--on) goto o@;'],
    ['unsigned on = oa % 5u + 1u, *op = &ga[ob & 7u];',
     'switch (oc % 3u) { case 0: *op = oa; goto o@; case 1: *op += 5u; goto o@; default: goto o@; }',
     'o@: do { ox += *op; } while (--on);'],
    # labels in what never runs from above
    ['if (oa & 1u) goto o@;', 'ox = ob;', 'if (0) { o@: ox += oc; $ }', 'ox ^= 1u;'],
    ['if (oa & 1u) goto o@;', 'if (K) { ox = ob; } else { o@: ox = oc; $ }'],
    ['if (oa & 1u) goto o@;', 'while (0) { o@: ox += oc; }', 'ox += ob;'],
    ['int oi = L;', 'switch (oa % 3u) { case 0: for (oi = 0; oi < 4; oi++) { case 1: ox = ox * 5u + (unsigned)oi; } }'],
    # 64-bit and floating conditions, and 64-bit cases
    ['long long ow = (long long)(((unsigned long long)(oa & 3u) << 32) | (ob & 1u));',
     'if (ow) ox = 1u;', 'if (!ow) ox += 2u;', 'ox += (ow ? 4u : 8u) + (ow && oc) * 16u + (ow || (oc & 1u)) * 32u;',
     'while (ow) { ox += 64u; ow = (long long)((unsigned long long)ow << 8); }'],
    ['long long ow = (long long)(((unsigned long long)(oa & 1u) << 32) | (ob & 3u));',
     'switch (ow) { case 0: ox = 1u; break; case 0x100000000LL: ox = 2u; case 0x100000001LL: ox += 3u; break;',
     'case 1: ox = 5u; break; case 2: ox = 6u; break; case 0x100000002LL: ox = 7u; break; default: ox = 8u; }'],
    ['double od = (double)(oa & 1u) * -0.0 + (double)(ob & 1u) * -0.5;',
     'od = (oc & 1u) ? -od * 0.0 : od;', 'if (od) ox = 1u;', 'ox += !od * 2u + (od ? 4u : 8u) + (od && oa) * 16u;'],
    # sub-word locals read through a pointer of the other signedness
    ['signed char ot = (signed char)oa; unsigned char ou = (unsigned char)ob; short os = (short)oc;',
     'ox = *(unsigned char *)&ot + (unsigned)*(signed char *)&ou * 3u + *(unsigned short *)&os * 5u + (unsigned)ot;'],
    # a not of a comparison of a not
    ['int op = (int)(oa & 1u) - (int)(ob & 1u); unsigned oq = oc & 1u;',
     'ox = (unsigned)(!(!!op < (int)oq) + !(!op == (int)oq) * 2 + !((unsigned)!!op > oq) * 4);'],
    # counted loops: the variable changed behind the body's back, and
    # compared with an unsigned or a 64-bit constant
    ['int oi, *op = &oi;', 'for (oi = L; oi < 12; oi++) { ox = ox * 3u + (unsigned)oi; if (oi == M) *op += K; }'],
    ['int oi;', 'for (oi = K; oi > -L - 2; oi--) { ox = ox * 3u + (unsigned)oi; if (oi < 4u) ox += 7u; }'],
    ['int oi;', 'for (oi = -L; oi < 4u; oi++) ox = ox * 3u + 1u;'],
    ['int oi;', 'for (oi = L; oi < 0x100000005LL; oi++) { ox += (unsigned)oi; if (oi == 20) break; }',
     'for (oi = 0; oi < 30; oi++) { if (oi != 0x10000001dLL) ox++; else ox += oa; $ }'],
    # unsigned constants, wider than int on their way out
    ['ox = (unsigned)((unsigned long long)(1u - K##u) >> 32) + (unsigned)((double)(L##u - 6u) / 65536.0)',
     '    + (0x100000000LL ? oa : ob) + !0x100000000LL;'],
]
ODD_BODY = [i for i, t in enumerate(ODD) if any('$' in l for l in t)]


def rodd(s, ind, out, types):
    _, form, n, lv, es, (kk, kl, km), body = s
    p = '    ' * (ind + 1)
    out.append('%s{   unsigned ox = 0u, oa = %s;' % (p[4:], rx(es[0])))
    out.append('%sunsigned ob = %s;' % (p, rx(es[1])))
    out.append('%sunsigned oc = %s;' % (p, rx(es[2])))
    for l in ODD[form]:
        l = l.replace('##', '').replace('@', str(n))
        l = re.sub(r'\b([KLM])(?=u?\b)', lambda m: str({'K': kk, 'L': kl, 'M': km}[m.group(1)]), l)
        if '$' in l:
            a, b = l.split('$')
            if a:
                out.append(p + a)
            for t in body:
                rs(t, ind + 2, out, types)
            if b:
                out.append(p + b)
        else:
            out.append(p + l)
    rs(('asg', '^=', lv, ('raw', 'ox')), ind + 1, out, types)
    out.append('%s}' % p[4:])


FIELD_T = {'a': 'unsigned', 'b': 'unsigned short', 'c': 'unsigned char', 'd': 'unsigned long long'}
GLOBALS = ['g0', 'g1', 'g2', 'g3']
PRELUDE = '''struct S { unsigned a; unsigned short b; unsigned char c; unsigned long long d; };
static unsigned g0 = 11u, g1 = 0x9e3779b9u, g2, g3 = 7u;
static unsigned ga[8] = { 3u, 1u, 4u, 1u, 5u, 9u, 2u, 6u };
static unsigned fcv(double d) {
    if (d != d) return 1u;
    if (d > 1e15) return 2u;
    if (d < -1e15) return 3u;
    return (unsigned)(long long)d;
}
union dw { double d; unsigned w[2]; };
static double dred(double x) {      /* finite and under 1024: no Inf, no NaN */
    if (x != x || x > 1e12 || x < -1e12) return 0.5;
    return x - (double)(long long)(x / 1024.0) * 1024.0;
}
static double dabs_u(double x) { union dw u; u.d = x; u.w[1] &= 0x7fffffffu; return u.d; }
static double dneg_u(double x) { union dw u; u.d = x; u.w[1] ^= 0x80000000u; return u.d; }
static double dcsign_u(double x, double y) {
    union dw a, b; a.d = x; b.d = y;
    a.w[1] = (a.w[1] & 0x7fffffffu) | (b.w[1] & 0x80000000u);
    return a.d;
}
static double dlo_u(double x, unsigned k) { union dw u; u.d = x; u.w[0] ^= k & 0xffu; return u.d; }
static unsigned dbits(double x) { union dw u; u.d = x; return u.w[0] ^ (u.w[1] * 3u); }
static void bump(unsigned *q, unsigned k) { q[0] += k; q[0] ^= k >> 3; }
static unsigned sum4(const unsigned *q) { return q[0] + q[1] * 3u + q[2] * 5u + q[3] * 7u; }
static struct S smix(struct S x, unsigned k) {
    x.a += k; x.b ^= (unsigned short)k; x.c += 1u; x.d = x.d * 3u + k;
    return x;
}
static unsigned shash(struct S x) { return x.a ^ x.b ^ ((unsigned)x.c << 8) ^ (unsigned)(x.d >> 7); }
typedef unsigned long long fe[4];
typedef unsigned short hrow[3];
typedef long (*lrowp)[6];
static fe gm[4] = { { 1u, 2u, 3u, 4u }, { 5u, 6u, 7u, 8u }, { 0x123456789ull, 10u, 11u, 12u },
                    { 13u, 14u, 15u, 0xfedcba987ull } };
static long gl[4][6] = { { 1, -2, 3, -4, 5, -6 }, { 7, 8, 9, 10, 11, 12 },
                         { -13, 14, -15, 16, -17, 18 }, { 19, 20, 21, 22, 23, 24 } };
static fe *gmp = gm + 1;
static lrowp glp = &gl[1];
struct RP { fe *a; long (*b)[6]; };
static unsigned rpmix(unsigned i, unsigned j) {
    struct RP s;
    s.a = gm;
    s.b = gl + 1;
    return (unsigned)s.a[i & 3u][j & 3u] ^ (unsigned)s.b[(i >> 2) % 3u][j % 6u] ^
           (unsigned)(sizeof *s.a + sizeof s.b[0]);
}
static unsigned rsum_fe(fe *p, int n) {
    unsigned long long t = 0; int i, j;
    for (i = 0; i < n; i++) for (j = 0; j < 4; j++) t = t * 3u + p[i][j];
    return (unsigned)(t ^ (t >> 32));
}
static unsigned rsum_u5(unsigned p[][5], int n) {
    unsigned t = 0; int i, j;
    for (i = 0; i < n; i++) for (j = 0; j < 5; j++) t = t * 5u + p[i][j];
    return t;
}
static unsigned rsum_hr(hrow p[4], int n) {
    unsigned t = 0; int i, j;
    for (i = 0; i < n; i++) for (j = 0; j < 3; j++) t = t * 7u + (*(p + i))[j];
    return t;
}
static unsigned rsum_l6(lrowp p, int n) {
    unsigned t = 0; int i, j;
    for (i = 0; i < n; i++) for (j = 0; j < 6; j++) t = t * 9u + (unsigned)p[i][j];
    return t;
}
'''
# The row kinds: element type, row length, a 4-row array's declaration and
# a pointer to one of its rows' -- each kind spelled differently.
ROWK = {
    'fe': ('unsigned long long', 4, 'fe %s[4]', 'fe *%s'),
    'u5': ('unsigned', 5, 'unsigned %s[4][5]', 'unsigned (*%s)[5]'),
    'hr': ('unsigned short', 3, 'hrow %s[4]', 'hrow *%s'),
    'l6': ('long', 6, 'long %s[4][6]', 'lrowp %s'),
}


def rlv(lv, types):
    if lv[0] == 'idx':
        return '%s[(%s) & %du]' % (lv[1], rx(lv[3]), lv[2] - 1)
    if lv[0] == 'deref':
        return '*%s' % lv[1]
    if lv[0] == 'fld':
        return '%s.%s' % (lv[1], lv[2])
    return lv[1]


def lv_type(lv, types):
    if lv[0] == 'v':
        return types.get(lv[1], 'unsigned')
    if lv[0] == 'fld':
        return FIELD_T[lv[2]]
    if lv[0] == 'idx' and lv[1] in types:
        return types[lv[1]]
    return 'unsigned'


def rtarget(t):
    if t[0] == 'addr':
        return '&%s' % t[1]
    if t[0] == 'addre':
        return '&%s[(%s) & %du]' % (t[1], rx(t[3]), t[2] - 1)
    return '&%s.a' % t[1]


def rs(s, ind, out, types):
    p = '    ' * ind
    k = s[0]
    if k == 'asg':
        lv = rlv(s[2], types)
        t = lv_type(s[2], types)
        if t == 'int' and s[1] != '=':
            # compound arithmetic on an int could overflow: do it unsigned
            out.append('%s%s = (int)((unsigned)%s %s %s);' % (p, lv, lv, s[1][0], rx(s[3])))
        else:
            out.append('%s%s %s (%s)%s;' % (p, lv, s[1], t, rx(s[3])))
    elif k == 'if':
        out.append('%sif (%s) {' % (p, rx(s[1])))
        for t in s[2]:
            rs(t, ind + 1, out, types)
        if s[3]:
            out.append('%s} else {' % p)
            for t in s[3]:
                rs(t, ind + 1, out, types)
        out.append('%s}' % p)
    elif k == 'for':
        _, v, lo, hi, step, down, body = s
        if down:
            out.append('%sfor (%s = %d; %s >= %d; %s -= %d) {' % (p, v, hi, v, lo, v, step))
        else:
            out.append('%sfor (%s = %d; %s < %d; %s += %d) {' % (p, v, lo, v, hi, v, step))
        for t in body:
            rs(t, ind + 1, out, types)
        out.append('%s}' % p)
    elif k == 'ret':
        out.append('%sif (%s) return %s;' % (p, rx(s[1]), rx(s[2])))
    elif k == 'dasg':
        out.append('%s%s = dred(%s);' % (p, s[1], rd(s[2])))
    elif k == 'switch':
        out.append('%sswitch (%s %% 6u) {' % (p, rx(s[1])))
        for (c, body, brk) in s[2]:
            out.append('%scase %d:' % (p, c))
            for t in body:
                rs(t, ind + 1, out, types)
            if brk:
                out.append('%s    break;' % p)
        out.append('%s}' % p)
    elif k == 'brk':
        out.append('%sif (%s) %s;' % (p, rx(s[2]), s[1]))
    elif k == 'pset':
        out.append('%s%s = %s;' % (p, s[1], rtarget(s[2])))
    elif k == 'bump':
        out.append('%sbump(%s, %s);' % (p, s[1], rx(s[2])))
    elif k == 'scopy':
        out.append('%s%s = %s;' % (p, s[1], s[2]))
    elif k == 'smix':
        out.append('%s%s = smix(%s, %s);' % (p, s[1], s[2], rx(s[3])))
    elif k in ('while', 'do'):
        _, v, lim, cond, body = s
        if k == 'while':
            out.append('%s%s = 0;' % (p, v))
            out.append('%swhile (%s < %d && %s) {' % (p, v, lim, rx(cond)))
            out.append('%s    %s++;' % (p, v))
        else:
            out.append('%s%s = 0;' % (p, v))
            out.append('%sdo {' % p)
            out.append('%s    %s++;' % (p, v))
        for t in body:
            rs(t, ind + 1, out, types)
        if k == 'while':
            out.append('%s}' % p)
        else:
            out.append('%s} while (%s < %d && %s);' % (p, v, lim, rx(cond)))
    elif k == 'odd':
        rodd(s, ind, out, types)
    elif k == 'goto':
        out.append('%sif (%s) goto done;' % (p, rx(s[1])))
    elif k == 'mset':
        _, op, m, kind, i, j, e = s
        out.append('%s%s[(%s) & 3u][(%s) %% %du] %s (%s)%s;' %
                   (p, m, rx(i), rx(j), ROWK[kind][1], op, ROWK[kind][0], rx(e)))
    elif k == 'rset':
        _, op, ptr, kind, off, form, i, j, e = s
        out.append('%s%s %s (%s)%s;' % (p, rrow(ptr, kind, off, form, i, j), op, ROWK[kind][0], rx(e)))
    elif k == 'rre':
        _, ptr, m, off, form = s
        out.append('%s%s = %s;' % (p, ptr, ('%s + %d' if form else '&%s[%d]') % (m, off)))
    else:
        raise ValueError(k)


ICALL_CTX = ({}, {}, None)


def render(fns, calls):
    global ICALL_CTX
    out = ['#include <stdio.h>', '', PRELUDE]
    for f in fns:
        out.append('static unsigned %s(%s);' % (f.name, ', '.join('unsigned p%d' % i for i in range(f.nparams))))
    tables = {}
    for f in fns:
        tables.setdefault(f.nparams, []).append(f.name)
    if any('icall' in repr((f.body, f.ret, f.locals)) for f in fns):
        for n in sorted(tables):
            # extern, not const: a static const table is folded into
            # direct calls, and the point is the indirect call
            out.append('unsigned (*ft%d[])(%s) = { %s };' %
                       (n, ', '.join(['unsigned'] * n) or 'void', ', '.join(tables[n])))
    order = {f.name: i for i, f in enumerate(fns)}
    out.append('')
    for f in fns:
        ICALL_CTX = (tables, order, f.name)
        types = {n: t for (n, t, _) in f.locals}
        out.append('static unsigned %s(%s) {' % (f.name, ', '.join('unsigned p%d' % i for i in range(f.nparams))))
        # parameters are read before any local is set: initializers may use them
        for (n, t, _) in f.locals:
            out.append('    %s %s = 0;' % (t, n))
        for (n, t, sz) in f.arrays:
            out.append('    %s %s[%d];' % (t, n, sz))
        for (n, kind) in f.mats:
            out.append('    %s;' % (ROWK[kind][2] % n))
        for (n, kind, off) in f.rptrs:
            m = [x for x in f.mats if x[1] == kind][0][0]
            out.append('    %s = %s + %d;' % (ROWK[kind][3] % n, m, off))
        for n in f.structs:
            out.append('    struct S %s;' % n)
        for n in f.ptrs:
            out.append('    unsigned *%s = &g%d;' % (n, int(n[1:]) % 3))
        if f.dlocals:
            out.append('    double dl0 = -487.0 + (double)(p0 & 7u), dl1 = 150.53;')
        for (n, t, sz) in f.arrays:
            out.append('    { int z; for (z = 0; z < %d; z++) %s[z] = (%s)(z * 37u + %du); }' % (sz, n, t, sz))
        for i, (n, kind) in enumerate(f.mats):
            out.append('    { int z, y; for (z = 0; z < 4; z++) for (y = 0; y < %d; y++) '
                       '%s[z][y] = (%s)(z * 131u + y * 7u + %du); }' %
                       (ROWK[kind][1], n, ROWK[kind][0], 17 * i + 3))
        for i, n in enumerate(f.structs):
            out.append('    %s.a = %du; %s.b = %du; %s.c = %du; %s.d = %dull;' %
                       (n, 1000 + i, n, 77 + i, n, 5 + i, n, 0x123456789 * (i + 1)))
        for (n, t, init) in f.locals:
            if not n.startswith('i'):
                out.append('    %s = (%s)%s;' % (n, t, rx(init) if init else '0u'))
        for s in f.body:
            rs(s, 1, out, types)
        out.append('done:')
        if f.dlocals:      # the doubles' words, so a wrong one is seen
            out.append('    return (%s) ^ dbits(dl0) ^ (dbits(dl1) * 5u);' % (rx(f.ret) if f.ret else '0u'))
        else:
            out.append('    return %s;' % rx(f.ret) if f.ret else '    return 0u;')
        out.append('}')
        out.append('')
    out.append('int main(void) {')
    for (name, args) in calls:
        out.append('    printf("%%s %%u\\n", "%s", %s(%s));' % (name, name, ', '.join('%uu' % a for a in args)))
    out.append('    printf("g %u %u %u %u %u\\n", g0, g1, g2, g3, sum4(ga) ^ sum4(ga + 4));')
    out.append('    return 0;')
    out.append('}')
    return '\n'.join(out) + '\n'


# Calls between generated functions can recurse; keep it finite by only
# calling lower-numbered functions (the generator saw only earlier ones
# when building each function, except through `self.fns` being complete
# for later functions -- forbid upward calls here).
def no_upward_calls(fns):
    order = {f.name: i for i, f in enumerate(fns)}

    def fix(e, me):
        if isinstance(e, tuple):
            if e[0] == 'call' and order.get(e[1], 0) >= order[me]:
                return ('k', 7)
            return tuple(fix(x, me) if isinstance(x, (tuple, list)) else x for x in e)
        if isinstance(e, list):
            return [fix(x, me) for x in e]
        return e
    for f in fns:
        f.locals = [(n, t, fix(i, f.name) if i else i) for (n, t, i) in f.locals]
        f.body = fix(f.body, f.name)
        f.ret = fix(f.ret, f.name)


# Generated functions write the globals and ga.  C leaves the order of a
# call's side effects and the other reads in its full expression
# indeterminate (C11 6.5.2.2p10), so `g2 |= f1()` with f1 bumping g2 has
# two right answers (clang read g2 after the call, stage08 before: seed
# 1011 of the widened generator).  A full expression may therefore hold
# one call, and then touch no memory a callee can change -- the globals,
# ga, anything through a pointer, sum4 of ga; otherwise its calls become
# constants.
def touches_shared(e):
    if isinstance(e, tuple) and e:
        k = e[0]
        if k == 'v' and e[1] in GLOBALS:
            return True
        if k == 'idx' and e[1] == 'ga':
            return True
        if k in ('deref', 'pset'):
            return True
        if k == 'sum4' and e[1] == 'ga':
            return True
    if isinstance(e, (tuple, list)):
        return any(touches_shared(x) for x in e if isinstance(x, (tuple, list)))
    return False


def count_calls(e):
    n = 0
    if isinstance(e, tuple) and e and e[0] in ('call', 'icall'):
        n = 1
    if isinstance(e, (tuple, list)):
        n += sum(count_calls(x) for x in e if isinstance(x, (tuple, list)))
    return n


def drop_calls(e):
    if isinstance(e, tuple) and e and e[0] in ('call', 'icall'):
        return ('k', 7)
    if isinstance(e, tuple):
        return tuple(drop_calls(x) if isinstance(x, (tuple, list)) else x for x in e)
    if isinstance(e, list):
        return [drop_calls(x) for x in e]
    return e


def full_expr(*parts):
    """parts of one full expression, rewritten so its order is fixed"""
    n = sum(count_calls(x) for x in parts)
    if n > 1 or (n == 1 and any(touches_shared(x) for x in parts)):
        return tuple(drop_calls(x) for x in parts)
    return parts


def sequence(stmts):
    out = []
    for s in stmts:
        k = s[0]
        if k == 'asg':
            lv, e = full_expr(s[2], s[3])
            s = ('asg', s[1], lv, e)
        elif k == 'if':
            (c,) = full_expr(s[1])
            s = ('if', c, sequence(s[2]), sequence(s[3]) if s[3] else s[3])
        elif k == 'for':
            s = s[:6] + (sequence(s[6]),)
        elif k == 'ret':
            (c,) = full_expr(s[1])
            (e,) = full_expr(s[2])
            s = ('ret', c, e)
        elif k == 'switch':
            (c,) = full_expr(s[1])
            s = ('switch', c, [(cv, sequence(b), brk) for (cv, b, brk) in s[2]])
        elif k in ('brk',):
            (c,) = full_expr(s[2])
            s = ('brk', s[1], c)
        elif k in ('while', 'do'):
            (c,) = full_expr(s[3])
            s = (k, s[1], s[2], c, sequence(s[4]))
        elif k == 'odd':
            s = s[:3] + (drop_calls(s[3]), [full_expr(e)[0] for e in s[4]], s[5], sequence(s[6]))
        elif k == 'goto':
            (c,) = full_expr(s[1])
            s = ('goto', c)
        elif k == 'pset':
            (t,) = full_expr(s[2])
            s = ('pset', s[1], t)
        elif k == 'bump':
            (e,) = full_expr(('deref', s[1]), s[2])[1:] or (s[2],)
            s = ('bump', s[1], e)
        elif k == 'smix':
            (e,) = full_expr(s[3])
            s = ('smix', s[1], s[2], e)
        elif k == 'dasg':
            (e,) = full_expr(s[2])
            s = ('dasg', s[1], e)
        elif k == 'mset':
            s = s[:4] + full_expr(*s[4:7])
        elif k == 'rset':
            s = s[:6] + full_expr(*s[6:9])
        out.append(s)
    return out


def make(seed):
    g = Gen(seed)
    fns, calls = g.program()
    no_upward_calls(fns)
    for f in fns:
        f.locals = [(n, t, full_expr(i)[0] if i else i) for (n, t, i) in f.locals]
        f.body = sequence(f.body)
        (f.ret,) = full_expr(f.ret) if f.ret else (f.ret,)
    return fns, calls


# ---------------------------------------------------------------- build/run
def sh(cmd, cwd=None, timeout=120):
    try:
        p = subprocess.run(cmd, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=timeout)
        return p.returncode, p.stdout.decode('latin-1')
    except subprocess.TimeoutExpired:
        return 124, 'timeout'


STATS = ('Starting execution', 'Instructions executed', 'Simulated cycles', 'Wall time', 'Performance',
         'HALT', 'MMIO', 'Program', 'instructions/second', 'Cycles', 'Exit code')


def run_out(exe, d):
    rc, out = sh([EMU, exe], cwd=d, timeout=60)
    lines = [l for l in out.splitlines() if l.strip() and not any(l.strip().startswith(s) or s in l for s in STATS)]
    return rc, '\n'.join(lines)


CLANG_OPTS = ('-O2', '-Os')


def build_clang(src, d, opt='-O2'):
    rt = os.path.join(ROOT, 'runtime')
    d = d + '/' + opt.lstrip('-')
    os.makedirs(d, exist_ok=True)
    # -ffp-contract=off: clang's default makes a - b*c an fmuladd, which
    # LLVM folds fused and SLOW-32, with no FMA, computes as two roundings
    # -- one program, two answers, by whether a value was known.  stage08
    # never contracts; neither does the oracle.
    steps = [[os.path.join(LLVM, 'clang'), '-target', 'slow32-unknown-none', '-S', '-emit-llvm', opt, '-w',
              '-ffp-contract=off', '-I' + os.path.join(rt, 'include'), src, '-o', d + '/c.ll'],
             # The machine verifier checks every function llc builds, so a
             # backend defect is caught even when this program's output
             # happens to come out right (the GPRPair spill bug of
             # 2026-10-27 failed it all along).
             [os.path.join(LLVM, 'llc'), '-mtriple=slow32-unknown-none', '-verify-machineinstrs',
              d + '/c.ll', '-o', d + '/c.s'],
             [AS, d + '/c.s', d + '/c.s32o'],
             [LD, '-o', d + '/c.s32x', '--mmio', '64K', rt + '/crt0.s32o', d + '/c.s32o',
              rt + '/libm.s32a', rt + '/libc_mmio.s32a', rt + '/libs32.s32a']]
    for st in steps:
        rc, out = sh(st)
        if rc != 0:
            return None, out
    return d + '/c.s32x', ''


def build_s08(src, d, cc):
    sh8 = os.path.join(KIT, 'selfhost')
    rc, out = sh([DBT, cc, '-I' + os.path.join(sh8, 'include'), src, d + '/s.s'], timeout=120)
    if rc != 0 or not os.path.exists(d + '/s.s') or os.path.getsize(d + '/s.s') == 0:
        return None, 'cc: rc=%d %s' % (rc, out[-400:])
    for st in [[AS, d + '/s.s', d + '/s.s32o'],
               [LD, '-o', d + '/s.s32x', '--mmio', '64K', sh8 + '/crt0.s32o', d + '/s.s32o', sh8 + '/libm.s32a', sh8 + '/libc.s32a']]:
        rc, out = sh(st)
        if rc != 0:
            return None, out[-400:]
    return d + '/s.s32x', ''


def check(text, cc):
    """('ok'|'skip'|'differ'|'clang-differs'|'clang-verify'|'s08-build'|'s08-run', detail)"""
    d = tempfile.mkdtemp(prefix='cfuzz.')
    try:
        src = d + '/p.c'
        open(src, 'w').write(text)
        # clang twice: -O2, and -Os, where selects become branches
        # (SELECT_PSEUDO) and other size-only lowering runs
        couts = {}
        for opt in CLANG_OPTS:
            ce, why = build_clang(src, d, opt)
            if not ce:
                if 'Bad machine code' in why:
                    return 'clang-verify', opt + ': ' + why[why.index('Bad machine code'):][:600]
                return 'skip', 'clang %s: %s' % (opt, why[-300:])
            crc, couts[opt] = run_out(ce, d)
            if crc == 124:
                return 'skip', 'clang build loops'
        cout = couts['-O2']
        se, why = build_s08(src, d, cc)
        if not se:
            return 's08-build', why
        src_, sout = run_out(se, d)
        if src_ == 124:
            return 's08-run', 'timeout'
        odd = [opt for opt in CLANG_OPTS if couts[opt] != sout]
        if odd:
            # a third opinion: the host's compiler, run natively.  When
            # stage08 agrees with it, the SLOW-32 clang build is the odd
            # one out (the LLVM backend, not stage08).
            cout = couts[odd[0]]
            hrc, hout = sh(['cc', '-O0', '-w', '-ffp-contract=off', '-frounding-math', src, '-o', d + '/h.exe'])
            if hrc == 0:
                hrc, hout = sh([d + '/h.exe'], timeout=60)
                hout = '\n'.join(l for l in hout.splitlines() if l.strip())
                if hout == sout:
                    return 'clang-differs', '--- clang %s\n%s\n--- stage08 = host\n%s' % (
                        ' '.join(odd), cout[:600], sout[:600])
            return 'differ', '--- clang %s\n%s\n--- stage08\n%s' % (' '.join(odd), cout[:600], sout[:600])
        return 'ok', ''
    finally:
        shutil.rmtree(d, ignore_errors=True)


# ---------------------------------------------------------------- reduce
def candidates(fns, calls):
    """Yield smaller variants of the program, one change each."""
    # drop a function nothing calls, and locals and arrays nothing names
    called = {c[0] for c in calls}
    text = render(fns, calls)
    for fi, f in enumerate(fns):
        if f.name not in called and text.count(f.name + '(') <= 2:
            yield fns[:fi] + fns[fi + 1:], calls
    for fi, f in enumerate(fns):
        used = repr((f.body, f.ret, [i for (_, _, i) in f.locals]))
        for li, (n, t, init) in enumerate(f.locals):
            if ("'%s'" % n) not in used and ('(unsigned)%s' % n) not in used:
                yield with_fn(fns, fi, locals=f.locals[:li] + f.locals[li + 1:]), calls
        for ai, a in enumerate(f.arrays):
            if ("'%s'" % a[0]) not in used:
                yield with_fn(fns, fi, arrays=f.arrays[:ai] + f.arrays[ai + 1:]), calls
    # drop a call from main
    for i in range(len(calls)):
        if len(calls) > 1:
            yield fns, calls[:i] + calls[i + 1:]
    # drop statements anywhere (and replace compound statements by their bodies)
    for fi, f in enumerate(fns):
        for path, lst in stmt_lists(f.body):
            for j in range(len(lst)):
                s = lst[j]
                repl = [[]]
                if s[0] == 'if':
                    repl += [s[2], s[3] or []]
                if s[0] == 'for':
                    repl.append(s[6])
                if s[0] in ('while', 'do'):
                    repl.append(s[4])
                for r in repl:
                    nb = replace_list(f.body, path, lst[:j] + r + lst[j + 1:])
                    yield with_fn(fns, fi, body=nb), calls
    # simplify expressions: each expression node -> a constant or a child
    for fi, f in enumerate(fns):
        for alt in shrink_tree(f.ret):
            yield with_fn(fns, fi, ret=alt), calls
        for alt in shrink_tree(f.body):
            yield with_fn(fns, fi, body=alt), calls
        for li, (n, t, init) in enumerate(f.locals):
            if init and init[0] != 'k':
                nl = list(f.locals)
                nl[li] = (n, t, ('k', 0))
                yield with_fn(fns, fi, locals=nl), calls
                for alt in shrink_tree(init):
                    nl = list(f.locals)
                    nl[li] = (n, t, alt)
                    yield with_fn(fns, fi, locals=nl), calls


def with_fn(fns, fi, **kw):
    out = []
    for i, f in enumerate(fns):
        if i == fi:
            g = Fn(f.name, f.nparams)
            g.locals, g.arrays, g.body, g.ret = f.locals, f.arrays, f.body, f.ret
            g.ptrs, g.structs = f.ptrs, f.structs
            g.dlocals, g.mats, g.rptrs = f.dlocals, f.mats, f.rptrs
            for k, v in kw.items():
                setattr(g, k, v)
            out.append(g)
        else:
            out.append(f)
    return out


def stmt_lists(body, path=()):
    yield path, body
    for j, s in enumerate(body):
        if s[0] == 'if':
            yield from stmt_lists(s[2], path + (j, 2))
            if s[3]:
                yield from stmt_lists(s[3], path + (j, 3))
        elif s[0] == 'for':
            yield from stmt_lists(s[6], path + (j, 6))
        elif s[0] in ('while', 'do'):
            yield from stmt_lists(s[4], path + (j, 4))
        elif s[0] == 'odd':
            yield from stmt_lists(s[6], path + (j, 6))
        elif s[0] == 'switch':
            for ci, (c, b, brk) in enumerate(s[2]):
                yield from stmt_lists(b, path + (j, 2, ci))


def replace_list(body, path, new):
    if not path:
        return new
    j, field = path[0], path[1]
    s = list(body[j])
    if s[0] == 'switch':
        ci = path[2]
        cases = list(s[2])
        c, b, brk = cases[ci]
        cases[ci] = (c, replace_list(b, path[3:], new), brk)
        s[2] = cases
    else:
        s[field] = replace_list(s[field], path[2:], new)
    nb = list(body)
    nb[j] = tuple(s)
    return nb


EXPR_KINDS = {'bin', 'shl', 'shr', 'sar', 'cmp', 'sel', 'cast', 'div', 'mulhi', 'un', 'call', 'icall', 'addk', 'idx',
              'w64', 'sgn', 'flt', 'dbits', 'sum4', 'shash', 'deref', 'fld',
              'mx', 'rx', 'gx', 'rsum', 'rsz', 'rpmix'}


def shrink_tree(t):
    """Every variant of t with one expression node replaced by 0, 1 or a child."""
    if isinstance(t, tuple) and t and t[0] in EXPR_KINDS:
        yield ('k', 0)
        yield ('k', 1)
        for x in t[1:]:
            if isinstance(x, tuple) and x and (x[0] in EXPR_KINDS or x[0] in ('k', 'v')):
                yield x
    if isinstance(t, (tuple, list)):
        for i, x in enumerate(t):
            if isinstance(x, (tuple, list)):
                for alt in shrink_tree(x):
                    if isinstance(t, tuple):
                        yield t[:i] + (alt,) + t[i + 1:]
                    else:
                        yield t[:i] + [alt] + t[i + 1:]


def reduce(seed, cc, out_path):
    fns, calls = make(seed)
    kind, _ = check(render(fns, calls), cc)
    if kind in ('ok', 'skip'):
        print('seed %d does not fail (%s)' % (seed, kind))
        return 1
    print('reducing seed %d (%s), %d lines' % (seed, kind, render(fns, calls).count('\n')))
    progress = True
    while progress:
        progress = False
        size = len(render(fns, calls))
        for nf, nc in candidates(fns, calls):
            t = render(nf, nc)
            if len(t) >= size:
                continue
            k, _ = check(t, cc)
            if k == kind:
                fns, calls = nf, nc
                progress = True
                print('  %d lines' % render(fns, calls).count('\n'), flush=True)
                break
    text = render(fns, calls)
    open(out_path, 'w').write(text)
    print('wrote %s (%d lines)' % (out_path, text.count('\n')))
    print(check(text, cc)[1])
    return 0


# ---------------------------------------------------------------- main
def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('cmd', choices=['run', 'show', 'reduce'])
    ap.add_argument('seed', nargs='?', type=int)
    ap.add_argument('-n', type=int, default=200)
    ap.add_argument('-s', type=int, default=1)
    ap.add_argument('-j', type=int, default=os.cpu_count() or 4)
    ap.add_argument('--cc', default=CC08)
    ap.add_argument('--keep', default=os.path.join(ROOT, 'regression/results-fuzz'))
    ap.add_argument('-o', default=None)
    ap.add_argument('--profile', choices=PROFILES, default='wide',
                    help='narrow: the first generator\'s scalar subset, where the shapes it found stay dense; '
                         'odd: wide, with the blocks of ODD')
    a = ap.parse_args()
    global PROFILE
    PROFILE = a.profile
    if a.cmd == 'show':
        sys.stdout.write(render(*make(a.seed)))
        return 0
    if a.cmd == 'reduce':
        return reduce(a.seed, a.cc, a.o or 'cfuzz-%d.c' % a.seed)
    os.makedirs(a.keep, exist_ok=True)
    seeds = range(a.s, a.s + a.n)
    tally = {}
    bad = []

    def one(seed):
        return seed, check(render(*make(seed)), a.cc)
    with ThreadPoolExecutor(a.j) as ex:
        for seed, (kind, detail) in ex.map(one, seeds):
            tally[kind] = tally.get(kind, 0) + 1
            if kind not in ('ok', 'skip'):
                bad.append(seed)
                open(os.path.join(a.keep, 'seed-%d.c' % seed), 'w').write(render(*make(seed)))
                open(os.path.join(a.keep, 'seed-%d.txt' % seed), 'w').write(kind + '\n' + detail + '\n')
                print('seed %d: %s' % (seed, kind), flush=True)
    print('cfuzz: %d programs: %s' % (len(seeds), ', '.join('%s %d' % kv for kv in sorted(tally.items()))))
    if tally.get('skip'):
        print('  (skip = clang could not build or run it: a generator problem, not a finding)')
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
