#!/usr/bin/env python3
"""pfuzz.py -- random PL/I programs for pli, each with one answer.

Each seed makes one deterministic Subset G program and its answer: the
generator runs the program itself as it writes it (an interpreter of
the subset below, in exact arithmetic), so the oracle is G as written
here, not another compiler.  pli builds the program, slow32-dbt runs
it, and its output must be the expected text, line for line (trailing
blanks and page breaks aside).  Where they differ, Iron Spring PL/I
(pli/tools/isrun) is asked as a referee: if it prints what the
generator expects, the fault is pli's; if it prints what pli does,
suspect the generator.

The generator itself is held to IBM PL/I (F) on TK5 (`plf`): 118
programs, each printing what the generator expects (2026-12-01), once
its characters were compared in EBCDIC's order there.  Iron Spring
1.4.1 is the weaker referee -- it gets ^ of a BIT(n), n > 1, and MOD
of a negative decimal wrong (MOD(-7.25, 9973) is 9965.75 by G
9.5.4.49; it says 92.48), and can fail inside _pli_Mod -- so `--iron`
counts its disagreements apart, a check on Iron Spring, not on pli.

What the programs hold, and the rules that keep their answer unique:
  - FIXED BINARY(31) and (15) variables, every assignment reduced
    MOD 30011 (0 <= v < 30011), so an expression -- at most a sum of
    two products of such values -- stays under 2**31 and a BIN(15)
    target holds its value;
  - FIXED DECIMAL(7,2) and (9,3) variables, reduced MOD 9973, products
    of two of them at most, so no result passes 15 digits; assignment
    truncates to the target's scale (G 9.6.1.2);
  - conversions by assignment alone: decimal to binary (truncation),
    binary to decimal (exact); no expression mixes the two bases;
  - CHARACTER(n), CHARACTER(20) VARYING: literals, ||, SUBSTR of a
    fixed-length string at constant positions inside it, LENGTH,
    INDEX; assignment pads with blanks or truncates (to the maximum
    length for VARYING); a FIXED variable assigned to one is its
    characters by G 9.6.1.5 (arith_chars);
  - BIT(n): literals, &, |, ^, comparisons; assignment pads with 0s or
    truncates; IF on a BIT(1);
  - IF/ELSE, SELECT (expression and WHEN lists, OTHERWISE), DO groups,
    DO I = a TO b BY c with constant bounds and its variable never
    assigned in the body (beyond G, sometimes several specifications,
    a single value among them), DO WHILE on a counter of its own;
  - internal procedures that change their FIXED BINARY(31) parameters
    (arguments distinct variables, the body reading its parameters
    alone), and functions RETURNS(FIXED BINARY(31)) of a parameter
    they do not change, given dummy arguments;
  - ABS, MAX, MIN, MOD (positive divisors), SIGN;
  - beyond G, IBM's / of FIXED BINARY: a variable of precision p by a
    constant from 1 to 97 or by MOD(v, 97) + 1, the quotient FIXED
    BINARY(31, 31-p) -- x * 2**(31-p) / y truncated toward zero --
    assigned to a binary variable (its integer) or a decimal one (its
    binary fraction, truncated to the target's scale);
  - output by PUT SKIP EDIT with explicit formats alone: F(w) for
    binary, F(w,d) with d the value's own scale for decimal, A for
    strings and bits (a bit string converted to characters);
  - beyond G, IBM's (GC28-8201-4): a 3 x 3 FIXED BINARY(15) array;
    array assignments -- a 1-D array, a row or column of the 3 x 3 one
    (M(*,2), M(1,*)), or it whole, assigned MOD of an expression of
    arrays of its shape and scalars, once for each element in
    row-major order, an element assigned before it is read read new;
    with no array in it, the value once -- and PUT SKIP EDIT of an
    array, a cross-section or MOD of one; structures, ALIGNED or
    UNALIGNED (BIT members packed), of members of every kind above,
    assigned one another member by member where alike in shape (types
    aside, within arithmetic, string or bit) or BY NAME; and PUT SKIP
    DATA of variables, elements, arrays and structures, the items laid
    out as the run time lays out PUT LIST's (put_data_lines).

    pfuzz.py run    [-n N] [-s FIRST] [-j JOBS] [--iron] [--keep DIR]
    pfuzz.py show   [--plf] SEED  the program, then its expected output
    pfuzz.py plf    [-n N] [-s FIRST] [--keep DIR]
                                  the generator held to IBM PL/I (F) on TK5
                                  (pli/tools/plfrun; Hercules up): programs
                                  without SELECT, which (F) lacks, one job
                                  at a time

--iron runs Iron Spring on every program too (slow: a container each),
to hold the generator itself to a second reading of the language.
"""
import argparse
import os
import random
import re
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from decimal import Decimal, getcontext, ROUND_DOWN, ROUND_FLOOR

getcontext().prec = 60

ROOT = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '..'))
COMPILE = os.path.join(ROOT, 'pli/compile.sh')
ISRUN = os.path.join(ROOT, 'pli/tools/isrun')
PLFRUN = os.path.join(ROOT, 'pli/tools/plfrun')
DBT = os.environ.get('EMU', os.path.join(ROOT, 'tools/dbt/slow32-dbt'))

IMOD = 30011
DMOD = 9973


def pmod(x, y):
    """G's MOD: x - y*FLOOR(x/y), 0 <= r < y for y > 0"""
    if isinstance(x, Decimal):
        return x - y * (x / y).to_integral_value(rounding=ROUND_FLOOR)
    return x % y


def ebcdic(s):
    """a string as EBCDIC orders it, for comparison"""
    return [0x40 if c == ' ' else 0xF0 + ord(c) - 48 if c.isdigit() else
            0xC1 + ord(c) - 65 if c <= 'I' else 0xD1 + ord(c) - 74 if c <= 'R' else
            0xE2 + ord(c) - 83 for c in s]


def arith_chars(var, v):
    """CONVERT-TO-CHARACTER of a FIXED value (G 9.6.1.5 Case 1): a
    binary one first to FIXED DECIMAL at its converted precision
    (Figure 14: ceil(p / log2 10) + 1), then the picture '(2)B(p)-9'
    for scale 0, 'B(n)-9V.(q)9' (n = p - q) for p > q > 0 -- a drifting
    minus, so the sign stands just before the first digit"""
    if var.kind == 'bin':
        p, q = min(-(-var.p * 1000000 // 3321928) + 1, 15), 0
    else:
        p, q = var.p, var.q
    if q == 0:
        return '  ' + str(int(v)).rjust(p + 1)
    v = trunc_scale(v, q)
    whole = int(abs(v))
    frac = str(abs(v)).split('.')[1]
    sign = '-' if v < 0 else ''
    return ' ' + (sign + str(whole)).rjust(p - q + 1) + '.' + frac


def trunc_scale(v, q):
    v = Decimal(v).quantize(Decimal(1).scaleb(-q), rounding=ROUND_DOWN)
    return v + 0 if v != 0 else Decimal(0).quantize(Decimal(1).scaleb(-q))


def fmt_f(v, w, d=0):
    if d == 0:
        s = str(int(v))
    else:
        v = trunc_scale(v, d)
        s = '%s' % v
        if v == 0:
            s = s.lstrip('-')
    return s.rjust(w)


# --- the program as it is made: text and meaning together -----------

class Var:
    def __init__(self, name, kind, p=0, q=0, n=0, dims=0, d2=False, struct=None):
        self.name, self.kind, self.p, self.q, self.n = name, kind, p, q, n
        self.dims = dims             # an array's elements, 0 for a scalar
        self.d2 = d2                 # 3 x 3, row-major, dims 9
        self.struct = struct         # its major structure's name: a member

    def elems(self):
        """each element's text and index, row-major"""
        if self.d2:
            return [('%s(%d,%d)' % (self.name, i // 3 + 1, i % 3 + 1), i) for i in range(9)]
        if self.dims:
            return [('%s(%d)' % (self.name, i + 1), i) for i in range(self.dims)]
        return [(self.name, None)]

    def family(self):
        return {'bin': 'a', 'dec': 'a', 'char': 'c', 'vchar': 'c', 'bit': 'b'}[self.kind]

    def decl(self):
        if self.kind == 'bin':
            t = 'FIXED BINARY(%d)' % self.p
        elif self.kind == 'dec':
            t = 'FIXED DECIMAL(%d,%d)' % (self.p, self.q)
        elif self.kind == 'char':
            t = 'CHARACTER(%d)' % self.n
        elif self.kind == 'vchar':
            t = 'CHARACTER(%d) VARYING' % self.n
        else:
            t = 'BIT(%d)' % self.n
        if self.struct:
            return '%s %s' % (self.name.split('.')[-1], t)
        return '%s%s %s' % (self.name, '(3,3)' if self.d2 else '(%d)' % self.dims if self.dims else '', t)

    def init(self):
        if self.kind == 'bin':
            return 0
        if self.kind == 'dec':
            return trunc_scale(0, self.q)
        if self.kind == 'char':
            return ' ' * self.n
        if self.kind == 'vchar':
            return ''
        return '0' * self.n

    def init_text(self):
        return {'bin': '0', 'dec': '0', 'char': "''", 'vchar': "''", 'bit': "''B"}[self.kind]


def data_value(var, v):
    """a value as PUT DATA writes it: list-directed, a string quoted"""
    if var.kind in ('bin', 'dec'):
        return arith_chars(var, v)
    if var.kind == 'bit':
        return "'%s'B" % v
    return "'%s'" % v.replace("'", "''")


TABS = [25, 49, 73, 97]          # SYSPRINT's tab positions short of LINESIZE 120
LINESIZE = 120


def put_data_lines(items):
    """PUT SKIP DATA's lines, its items (name, value) placed as the run
    time places PUT LIST's: the first at column 1, each later one at the
    next tab position (a new line when none is left), a new line before
    a name longer than the line's rest; a value runs on after its name,
    to the next line at LINESIZE; ; after the last"""
    lines, cur = [], ''

    def sym(ch):
        nonlocal cur
        if len(cur) >= LINESIZE:
            lines.append(cur)
            cur = ''
        cur += ch
    for k, (name, val) in enumerate(items):
        if k:
            nxt = [t for t in TABS if t > len(cur) + 1]
            if nxt:
                while len(cur) < nxt[0] - 1:
                    sym(' ')
            else:
                lines.append(cur)
                cur = ''
        if len(name) > LINESIZE - len(cur) and cur:
            lines.append(cur)
            cur = ''
        for ch in name + val:
            sym(ch)
    sym(';')
    lines.append(cur)
    return lines


def store(var, v):
    """assignment's conversion to var's type (G 9.6, the subset's cases)"""
    if var.kind == 'bin':
        if isinstance(v, Decimal):
            v = int(v.to_integral_value(rounding=ROUND_DOWN))
        return v
    if var.kind == 'dec':
        return trunc_scale(v, var.q)
    if var.kind == 'char':
        return (v + ' ' * var.n)[:var.n]
    if var.kind == 'vchar':
        return v[:var.n]
    return (v + '0' * var.n)[:var.n]


class Gen:
    def __init__(self, seed, plf=False):
        self.r = random.Random(seed)
        self.plf = plf                 # PL/I (F)'s language: no SELECT, no functions
        self.vars = []
        self.procs = []              # (text lines, name, fn)
        self.funcs = []
        self.loopvars = []
        self.nloop = 0
        self.out = []
        self.structs = []            # (name, aligned, members)
        self.ax = None               # an array assignment's arrays: {'a': [...], 'd': [...]}

    def pick(self, kinds):
        vs = [v for v in self.vars if v.kind in kinds]
        return self.r.choice(vs) if vs else None

    # each expression: (text, fn(env) -> value, kind, scale)

    def ref(self, v):
        if v.dims:
            t, i = self.r.choice(v.elems())
            return t, (lambda e, v=v, i=i: e[v.name][i])
        return v.name, (lambda e, v=v: e[v.name])

    def ax_leaf(self, fam):
        """in an array assignment, now and then one of its arrays:
        the element the assignment is at"""
        if self.ax and self.ax[fam] and self.r.random() < 0.6:
            self.ax['used'] = True
            return self.r.choice(self.ax[fam])
        return None

    def int_leaf(self):
        r = self.r
        c = r.random()
        if c < 0.35:
            a = self.ax_leaf('a')
            if a:
                return a
            v = self.pick(('bin',))
            if v:
                return self.ref(v)
        if c < 0.5 and self.loopvars:
            lv = r.choice(self.loopvars)
            return lv, (lambda e, lv=lv: e[lv])
        if c < 0.6 and self.funcs and not self.ax:
            name = r.choice(self.funcs)[1]
            t, f = self.int_leaf()
            return '%s(%s)' % (name, t), (lambda e, f=f, name=name: e['@' + name](f(e)))
        if c < 0.67:
            v = self.pick(('char', 'vchar'))
            if v:
                t, f = self.ref(v)
                return 'LENGTH(%s)' % t, (lambda e, f=f: len(f(e)))
        if c < 0.72:
            v = self.pick(('char', 'vchar'))
            if v:
                t, f = self.ref(v)
                lit = r.choice(['A', 'B', 'AB', ' ', 'X'])
                return "INDEX(%s, '%s')" % (t, lit), (lambda e, f=f, lit=lit: f(e).find(lit) + 1)
        k = r.randint(0, 999)
        return str(k), (lambda e, k=k: k)

    def int_factor(self):
        r = self.r
        c = r.random()
        if c < 0.12:
            t, f = self.int_leaf()
            return '(-%s)' % t, (lambda e, f=f: -f(e))
        if c < 0.2:
            t, f = self.int_leaf()
            return 'ABS(%s)' % t, (lambda e, f=f: abs(f(e)))
        if c < 0.28:
            (t1, f1), (t2, f2) = self.int_leaf(), self.int_leaf()
            m = r.choice(['MAX', 'MIN'])
            fn = max if m == 'MAX' else min
            return '%s(%s, %s)' % (m, t1, t2), (lambda e, f1=f1, f2=f2, fn=fn: fn(f1(e), f2(e)))
        if c < 0.34:
            t, f = self.int_leaf()
            k = r.randint(1, 97)
            return 'MOD(%s, %d)' % (t, k), (lambda e, f=f, k=k: pmod(f(e), k))
        if c < 0.38:
            t, f = self.int_leaf()
            return 'SIGN(%s)' % t, (lambda e, f=f: (f(e) > 0) - (f(e) < 0))
        return self.int_leaf()

    def int_term(self):
        if self.r.random() < 0.4:
            (t1, f1), (t2, f2) = self.int_factor(), self.int_factor()
            return '%s * %s' % (t1, t2), (lambda e, f1=f1, f2=f2: f1(e) * f2(e))
        return self.int_factor()

    def int_expr(self):
        if self.r.random() < 0.5:
            (t1, f1), (t2, f2) = self.int_term(), self.int_term()
            if self.r.random() < 0.5:
                return '%s + %s' % (t1, t2), (lambda e, f1=f1, f2=f2: f1(e) + f2(e))
            return '%s - %s' % (t1, t2), (lambda e, f1=f1, f2=f2: f1(e) - f2(e))
        return self.int_term()

    def bin_quotient(self):
        """IBM's x / y of FIXED BINARY (SC26-3114-01; G 9.4.2.5 forbids
        it): the quotient FIXED BINARY(31, 31-p), p x's precision"""
        r = self.r
        x = self.pick(('bin',))
        tx, fx = self.ref(x)
        if r.random() < 0.5:
            k = r.randint(1, 97)
            ty, fy = str(k), (lambda e, k=k: k)
        else:
            t, f = self.ref(self.pick(('bin',)))
            ty, fy = '(MOD(%s, 97) + 1)' % t, (lambda e, f=f: pmod(f(e), 97) + 1)
        q = 31 - x.p

        def fn(e, fx=fx, fy=fy, q=q):
            a, b = fx(e), fy(e)
            w = abs(a) * 2 ** q // b
            return Decimal(-w if a < 0 else w) / Decimal(2 ** q)
        return '%s / %s' % (tx, ty), fn

    def dec_leaf(self):
        r = self.r
        a = self.ax_leaf('d')
        if a:
            return a
        if r.random() < 0.6:
            v = self.pick(('dec',))
            if v:
                return self.ref(v)
        d = Decimal(r.randint(0, 999)).scaleb(-r.randint(0, 2))
        return str(d), (lambda e, d=d: d)

    def dec_expr(self):
        r = self.r
        c = r.random()
        if c < 0.3:
            (t1, f1), (t2, f2) = self.dec_leaf(), self.dec_leaf()
            op = r.choice('+-')
            return '%s %s %s' % (t1, op, t2), (
                (lambda e, f1=f1, f2=f2: f1(e) + f2(e)) if op == '+' else
                (lambda e, f1=f1, f2=f2: f1(e) - f2(e)))
        if c < 0.55:
            (t1, f1), (t2, f2) = self.dec_leaf(), self.dec_leaf()
            return '%s * %s' % (t1, t2), (lambda e, f1=f1, f2=f2: f1(e) * f2(e))
        if c < 0.7:
            (t1, f1), (t2, f2), (t3, f3) = self.dec_leaf(), self.dec_leaf(), self.dec_leaf()
            return '%s * %s + %s' % (t1, t2, t3), (lambda e, f1=f1, f2=f2, f3=f3: f1(e) * f2(e) + f3(e))
        if c < 0.8:
            t, f = self.dec_leaf()
            return 'ABS(%s)' % t, (lambda e, f=f: abs(f(e)))
        return self.dec_leaf()

    def char_expr(self, depth=0):
        r = self.r
        c = r.random()
        if c < 0.3 or depth > 1:
            s = ''.join(r.choice('ABCXYZ 0123') for _ in range(r.randint(0, 6)))
            return "'%s'" % s, (lambda e, s=s: s)
        if c < 0.55:
            v = self.pick(('char', 'vchar'))
            if v:
                return self.ref(v)
        if c < 0.75:
            v = self.pick(('char',))
            if v:
                t, f = self.ref(v)
                i = r.randint(1, v.n)
                j = r.randint(0, v.n - i + 1)
                return 'SUBSTR(%s, %d, %d)' % (t, i, j), (lambda e, f=f, i=i, j=j: f(e)[i - 1:i - 1 + j])
        (t1, f1), (t2, f2) = self.char_expr(depth + 1), self.char_expr(depth + 1)
        return '%s || %s' % (t1, t2), (lambda e, f1=f1, f2=f2: f1(e) + f2(e))

    def bit_expr(self, depth=0):
        r = self.r
        c = r.random()
        if c < 0.25 or depth > 1:
            s = ''.join(r.choice('01') for _ in range(r.randint(1, 6)))
            return "'%s'B" % s, (lambda e, s=s: s)
        if c < 0.5:
            v = self.pick(('bit',))
            if v:
                return self.ref(v)
        if c < 0.6:
            return self.cond()
        if c < 0.7:
            t, f = self.bit_expr(depth + 1)
            return '^(%s)' % t, (lambda e, f=f: ''.join('1' if b == '0' else '0' for b in f(e)))
        (t1, f1), (t2, f2) = self.bit_expr(depth + 1), self.bit_expr(depth + 1)
        op = r.choice('&|')

        def bop(a, b, op=op):
            n = max(len(a), len(b))
            a, b = a.ljust(n, '0'), b.ljust(n, '0')
            if op == '&':
                return ''.join('1' if x == '1' and y == '1' else '0' for x, y in zip(a, b))
            return ''.join('1' if x == '1' or y == '1' else '0' for x, y in zip(a, b))
        return '(%s) %s (%s)' % (t1, op, t2), (lambda e, f1=f1, f2=f2, bop=bop: bop(f1(e), f2(e)))

    def cond(self):
        """a comparison: BIT(1)"""
        r = self.r
        c = r.random()
        ops = {'=': lambda a, b: a == b, '^=': lambda a, b: a != b, '<': lambda a, b: a < b,
               '>': lambda a, b: a > b, '<=': lambda a, b: a <= b, '>=': lambda a, b: a >= b}
        op = r.choice(list(ops))
        cmp = ops[op]
        if c < 0.55:
            (t1, f1), (t2, f2) = self.int_term(), self.int_term()
        elif c < 0.75:
            (t1, f1), (t2, f2) = self.dec_leaf(), self.dec_leaf()
        elif c < 0.9:
            (t1, f1), (t2, f2) = self.char_expr(1), self.char_expr(1)

            # the collating sequence is the implementation's (G 1.5.2):
            # ASCII on SLOW-32, EBCDIC on PL/I (F)'s S/370 -- there
            # blank < letters < digits
            key = ebcdic if self.plf else (lambda x: x)

            def pad(a, b, key=key):
                n = max(len(a), len(b))
                return key(a.ljust(n)), key(b.ljust(n))
            return '%s %s %s' % (t1, op, t2), (
                lambda e, f1=f1, f2=f2, cmp=cmp, pad=pad: '1' if cmp(*pad(f1(e), f2(e))) else '0')
        else:
            (t1, f1), (t2, f2) = self.bit_expr(2), self.bit_expr(2)

            def padb(a, b):
                n = max(len(a), len(b))
                return a.ljust(n, '0'), b.ljust(n, '0')
            return '(%s) %s (%s)' % (t1, op, t2), (
                lambda e, f1=f1, f2=f2, cmp=cmp, padb=padb: '1' if cmp(*padb(f1(e), f2(e))) else '0')
        return '%s %s %s' % (t1, op, t2), (lambda e, f1=f1, f2=f2, cmp=cmp: '1' if cmp(f1(e), f2(e)) else '0')

    # statements: (lines, fn(env))

    def target(self, v):
        if v.dims:
            t, i = self.r.choice(v.elems())
            return t, (lambda e, val, v=v, i=i: e[v.name].__setitem__(i, store(v, val)))
        return v.name, (lambda e, val, v=v: e.__setitem__(v.name, store(v, val)))

    # --- beyond G, IBM's: array expressions, cross-sections, structures,
    # PUT DATA (GC28-8201-4) ---

    def sections(self, n):
        """the arrays of n elements an expression may name, each (text,
        element index fn(i)): 1-D arrays whole, the 3 x 3 one's rows and
        columns, or it whole (n 9)"""
        out = []
        for v in self.vars:
            if v.d2:
                if n == 9:
                    out.append((v, v.name, lambda i: i))
                elif n == 3:
                    for k in range(3):
                        out.append((v, '%s(*,%d)' % (v.name, k + 1), lambda i, k=k: i * 3 + k))
                        out.append((v, '%s(%d,*)' % (v.name, k + 1), lambda i, k=k: k * 3 + i))
            elif v.dims == n and not v.struct and v.kind in ('bin', 'dec'):
                out.append((v, v.name, lambda i: i))
        return out

    def arr_assign(self):
        """A = expression of arrays and scalars, once for each element of
        A in row-major order, an element assigned before it is read read
        new (IBM's); MOD of the array keeps each element in range"""
        r = self.r
        tg = []
        for n in (2, 3, 9):
            for sec in self.sections(n):
                tg.append((n, sec))
        if not tg:
            return None
        n, (tv, tt, tix) = r.choice(tg)
        leaves = {'a': [], 'd': []}
        for v, t, ix in self.sections(n):
            fam = 'a' if v.kind == 'bin' else 'd'
            leaves[fam].append((t, lambda e, v=v, ix=ix: e[v.name][ix(e['@i'])]))
        self.ax = leaves
        if tv.kind == 'bin':
            t, f = self.int_expr()
            t = 'MOD(%s, %d)' % (t, IMOD)
            ff = lambda e, f=f: pmod(f(e), IMOD)
        else:
            t, f = self.dec_expr()
            t = 'MOD(%s, %d)' % (t, DMOD)
            ff = lambda e, f=f: pmod(f(e), DMOD)
        once = not leaves.get('used')
        self.ax = None
        if once and self.plf and tv.name + '(' in t:
            # G assigns the value once (7.6.3, PROMOTE-AND-CONVERT);
            # PL/I (F) evaluates it again for each element, so where it
            # reads the target the two differ: not asked of (F)
            return None

        def run(e, tv=tv, tix=tix, n=n, ff=ff, once=once):
            # no array in it: an element expression, its value once
            if once:
                x = store(tv, ff(e))
            for i in range(n):
                e['@i'] = i
                e[tv.name][tix(i)] = x if once else store(tv, ff(e))
        return ['%s = %s;' % (tt, t)], run

    def put_arr(self):
        """PUT SKIP EDIT of an array or a cross-section, or MOD of one,
        each element by the one format, on one line"""
        r = self.r
        secs = [(n, x) for n in (2, 3) for x in self.sections(n)]
        if not secs:
            return None
        n, (v, t, ix) = r.choice(secs)
        if v.kind == 'bin':
            if r.random() < 0.4:
                k = r.randint(2, 97)
                txt, fn = 'MOD(%s, %d)' % (t, k), (lambda e, i, v=v, ix=ix, k=k: pmod(e[v.name][ix(i)], k))
            else:
                txt, fn = t, (lambda e, i, v=v, ix=ix: e[v.name][ix(i)])
            line = 'PUT SKIP EDIT(%s) (%d F(12));' % (txt, n)
            out = lambda e, fn=fn, n=n: ''.join(fmt_f(fn(e, i), 12) for i in range(n))
        else:
            line = 'PUT SKIP EDIT(%s) (%d F(14,%d));' % (t, n, v.q)
            out = lambda e, v=v, ix=ix, n=n: ''.join(fmt_f(e[v.name][ix(i)], 14, v.q) for i in range(n))
        return [line], (lambda e, out=out: e['@out'].append(out(e)))

    def struct_assign(self):
        """one structure to another: alike in shape, member by member, or
        BY NAME, the members of a name in both"""
        r = self.r
        pairs = [(a, b) for a in self.structs for b in self.structs if a is not b]
        if not pairs:
            return None
        (an, _, am), (bn, _, bm) = r.choice(pairs)
        # target (an) from source (bn)
        if len(am) == len(bm) and all(x.family() == y.family() for x, y in zip(am, bm)) and r.random() < 0.5:
            moves = list(zip(am, bm))
            line = '%s = %s;' % (an, bn)
        else:
            bnames = {y.name.split('.')[1]: y for y in bm}
            moves = [(x, bnames[x.name.split('.')[1]]) for x in am
                     if x.name.split('.')[1] in bnames and bnames[x.name.split('.')[1]].family() == x.family()]
            if not moves or len(moves) < sum(1 for x in am if x.name.split('.')[1] in bnames):
                return None          # a name in both, of kinds that do not convert simply
            line = '%s = %s, BY NAME;' % (an, bn)

        def run(e, moves=moves):
            vals = [e[y.name] for _, y in moves]
            for (x, _), v in zip(moves, vals):
                e[x.name] = store(x, v)
        return [line], run

    def put_data(self):
        r = self.r
        names, items = [], []
        for _ in range(r.randint(1, 4)):
            c = r.random()
            if c < 0.25 and self.structs:
                sn, _, mem = r.choice(self.structs)
                names.append(sn)
                items += [(m.name, m, None) for m in mem]
                continue
            v = r.choice(self.vars)
            if v.dims and c < 0.5:
                names.append(v.name)
                items += [(t, v, i) for t, i in v.elems()]
            else:
                t, i = r.choice(v.elems())
                names.append(t)
                items.append((t, v, i))
        line = 'PUT SKIP DATA(%s);' % ', '.join(names)

        def run(e, items=items):
            vals = [(t + '=', data_value(v, e[v.name] if i is None else e[v.name][i])) for t, v, i in items]
            e['@out'].extend(put_data_lines(vals))
        return [line], run

    def assign(self):
        r = self.r
        v = r.choice(self.vars)
        tt, put = self.target(v)
        if v.kind in ('bin', 'dec') and r.random() < 0.08 and self.pick(('bin',)):
            t, ff = self.bin_quotient()
        elif v.kind == 'bin':
            if r.random() < 0.15 and self.pick(('dec',)):
                t, f = self.dec_leaf()
                t = 'MOD(%s, %d)' % (t, DMOD)
                ff = lambda e, f=f: pmod(f(e), DMOD)
            else:
                t, f = self.int_expr()
                t = 'MOD(%s, %d)' % (t, IMOD)
                ff = lambda e, f=f: pmod(f(e), IMOD)
        elif v.kind == 'dec':
            if r.random() < 0.15:
                t, f = self.int_expr()
                t = 'MOD(%s, %d)' % (t, DMOD)
                ff = lambda e, f=f: Decimal(pmod(f(e), DMOD))
            else:
                t, f = self.dec_expr()
                t = 'MOD(%s, %d)' % (t, DMOD)
                ff = lambda e, f=f: pmod(f(e), DMOD)
        elif v.kind in ('char', 'vchar'):
            src = self.pick(('bin', 'dec')) if r.random() < 0.25 else None
            if src:
                # an arithmetic variable's value as characters (G 9.6.1.5)
                t, f = self.ref(src)
                ff = lambda e, f=f, src=src: arith_chars(src, f(e))
            else:
                t, ff = self.char_expr()
        else:
            t, ff = self.bit_expr()
        return ['%s = %s;' % (tt, t)], (lambda e, ff=ff, put=put: put(e, ff(e)))

    def put(self):
        v = self.r.choice(self.vars)
        t, f = self.ref(v)
        if v.kind == 'bin':
            line = "PUT SKIP EDIT('%s', %s) (A, F(12));" % (t, t)
            fn = lambda e, f=f, t=t: t + fmt_f(f(e), 12)
        elif v.kind == 'dec':
            line = "PUT SKIP EDIT('%s', %s) (A, F(14,%d));" % (t, t, v.q)
            fn = lambda e, f=f, t=t, q=v.q: t + fmt_f(f(e), 14, q)
        else:
            line = "PUT SKIP EDIT('%s[', %s, ']') (A, A, A);" % (t, t)
            fn = lambda e, f=f, t=t: t + '[' + f(e) + ']'
        return [line], (lambda e, fn=fn: e['@out'].append(fn(e)))

    def block(self, depth, n):
        lines, fns = [], []
        for _ in range(n):
            l, f = self.stmt(depth)
            lines += l
            fns.append(f)

        def run(e, fns=fns):
            for f in fns:
                f(e)
        return lines, run

    def stmt(self, depth):
        r = self.r
        c = r.random()
        if depth < 3:
            if c < 0.12:
                t, cf = self.cond()
                l1, f1 = self.block(depth + 1, r.randint(1, 3))
                if r.random() < 0.5:
                    l2, f2 = self.block(depth + 1, r.randint(1, 2))
                    lines = ['IF %s THEN DO;' % t] + ind(l1) + ['END;', 'ELSE DO;'] + ind(l2) + ['END;']
                else:
                    f2 = lambda e: None
                    lines = ['IF %s THEN DO;' % t] + ind(l1) + ['END;']
                return lines, (lambda e, cf=cf, f1=f1, f2=f2: f1(e) if cf(e) == '1' else f2(e))
            if c < 0.2:
                lv = 'I%d' % self.nloop
                self.nloop += 1
                # one specification, or (beyond G, full PL/I's) several:
                # each a TO b [BY c], or a single value
                specs = []
                for k in range(1 if self.plf or r.random() < 0.7 else r.randint(2, 3)):
                    a, b = r.randint(-3, 5), r.randint(-3, 8)
                    by = r.choice([1, 1, 2, 3, -1, -2])
                    if k > 0 and r.random() < 0.3:
                        specs.append(('%d' % a, [a], None, a))
                        continue
                    rng = list(range(a, b + 1, by)) if by > 0 else list(range(a, b - 1, by))
                    byt = '' if by == 1 and r.random() < 0.5 else ' BY %d' % by
                    specs.append(('%d TO %d%s' % (a, b, byt), rng, by, a))
                self.loopvars.append(lv)
                body, bf = self.block(depth + 1, r.randint(1, 3))
                self.loopvars.pop()
                lines = ['DO %s = %s;' % (lv, ', '.join(sp[0] for sp in specs))] + ind(body) + ['END;']

                def run(e, lv=lv, specs=specs, bf=bf):
                    # each specification in turn: the variable set to a,
                    # then stepped past b (G 6.4.4), a when it runs no
                    # pass; a single value once, the variable left at it
                    for _, rng, by, a in specs:
                        for i in rng:
                            e[lv] = i
                            bf(e)
                        if by is not None:
                            e[lv] = (rng[-1] + by) if rng else a
                return lines, run
            if c < 0.26:
                kv = 'K%d' % self.nloop
                self.nloop += 1
                n = r.randint(0, 4)
                self.loopvars.append(kv)
                body, bf = self.block(depth + 1, r.randint(1, 2))
                self.loopvars.pop()
                lines = ['%s = 0;' % kv, 'DO WHILE(%s < %d);' % (kv, n)] + ind(body + ['%s = %s + 1;' % (kv, kv)]) + ['END;']

                def run(e, kv=kv, n=n, bf=bf):
                    e[kv] = 0
                    while e[kv] < n:
                        bf(e)
                        e[kv] += 1
                return lines, run
            if c < 0.31 and not self.plf:
                t, f = self.int_term()
                whens = []
                lines = ['SELECT(MOD(%s, 5));' % t]
                used = set()
                for _ in range(r.randint(1, 3)):
                    ks = sorted(set(r.randint(0, 4) for _ in range(r.randint(1, 2))) - used)
                    if not ks:
                        continue
                    used |= set(ks)
                    l, bf = self.block(depth + 1, r.randint(1, 2))
                    lines += ind(['WHEN(%s) DO;' % ', '.join(map(str, ks))] + ind(l) + ['END;'])
                    whens.append((ks, bf))
                l, of = self.block(depth + 1, 1)
                lines += ind(['OTHERWISE DO;'] + ind(l) + ['END;']) + ['END;']

                def run(e, f=f, whens=whens, of=of):
                    k = pmod(f(e), 5)
                    for ks, bf in whens:
                        if k in ks:
                            bf(e)
                            return
                    of(e)
                return lines, run
        if c < 0.38 and self.procs:
            name, np_, body = self.r.choice(self.procs)
            vs = [v for v in self.vars if v.kind == 'bin' and v.p == 31 and not v.dims and not v.struct]
            if len(vs) >= np_:
                args = r.sample(vs, np_)
                line = 'CALL %s(%s);' % (name, ', '.join(a.name for a in args))

                def run(e, args=args, body=body):
                    vals = [e[a.name] for a in args]
                    vals = body(vals)
                    for a, v in zip(args, vals):
                        e[a.name] = v
                return [line], run
        if c < 0.47:
            x = r.choice([self.arr_assign, self.arr_assign, self.put_arr, self.struct_assign, self.put_data])()
            if x:
                return x
        if c < 0.6:
            return self.put()
        return self.assign()

    def proc(self, k):
        """an internal procedure changing its parameters, reading them alone"""
        r = self.r
        name = 'P%d' % k
        np_ = r.randint(1, 3)
        ps = ['A%d' % i for i in range(np_)]
        steps = []
        lines = []
        for _ in range(r.randint(1, 3)):
            i = r.randrange(np_)
            j = r.randrange(np_)
            c = r.randint(1, 99)
            op = r.choice(['+', '*', '-'])
            if op == '*':
                # reduced before the third factor: under 2**31 throughout
                lines.append('%s = MOD(MOD(%s * %s, %d) * %d, %d);' % (ps[i], ps[i], ps[j], IMOD, c, IMOD))
            else:
                lines.append('%s = MOD(%s %s %s * %d, %d);' % (ps[i], ps[i], op, ps[j], c, IMOD))
            steps.append((i, j, c, op))

        def body(vals, steps=steps):
            vals = list(vals)
            for i, j, c, op in steps:
                x = vals[i] + vals[j] * c if op == '+' else vals[i] - vals[j] * c if op == '-' else pmod(vals[i] * vals[j], IMOD) * c
                vals[i] = pmod(x, IMOD)
            return vals
        text = ['%s: PROCEDURE(%s);' % (name, ', '.join(ps)),
                '   DECLARE (%s) FIXED BINARY(31);' % ', '.join(ps)] + ind(lines) + ['END %s;' % name]
        self.procs.append((name, np_, body))
        return text

    def func(self, k):
        r = self.r
        name = 'F%d' % k
        a, b, c = r.randint(1, 99), r.randint(0, 999), r.randint(2, 97)
        text = ['%s: PROCEDURE(N) RETURNS(FIXED BINARY(31));' % name,
                '   DECLARE N FIXED BINARY(31);',
                '   RETURN(MOD(N * %d + %d, %d) + MOD(N, %d));' % (a, b, IMOD, c),
                'END %s;' % name]
        self.funcs.append((text, name, lambda n, a=a, b=b, c=c: pmod(n * a + b, IMOD) + pmod(n, c)))
        return text


def ind(lines):
    return ['   ' + l for l in lines]


def wrap(line, width=71):
    """a statement over several lines, at blanks outside strings"""
    if len(line) <= width:
        return [line]
    lead = len(line) - len(line.lstrip())
    out = []
    cur = line
    while len(cur) > width:
        cut = -1
        q = False
        for i, ch in enumerate(cur[:width]):
            if ch == "'":
                q = not q
            elif ch == ' ' and not q and i > lead + 4:
                cut = i
        if cut < 0:
            break
        out.append(cur[:cut])
        cur = ' ' * (lead + 6) + cur[cut + 1:]
    out.append(cur)
    return out


def make(seed, plf=False):
    g = Gen(seed, plf)
    r = g.r
    n = 0
    for _ in range(r.randint(2, 4)):
        g.vars.append(Var('B%d' % n, 'bin', p=r.choice([31, 31, 15]), dims=r.choice([0, 0, 0, 3]))); n += 1
    for _ in range(r.randint(1, 3)):
        p, q = r.choice([(7, 2), (9, 3), (6, 0)])
        g.vars.append(Var('D%d' % n, 'dec', p=p, q=q, dims=r.choice([0, 0, 2]))); n += 1
    for _ in range(r.randint(1, 2)):
        g.vars.append(Var('C%d' % n, 'char', n=r.randint(1, 8))); n += 1
    if r.random() < 0.7:
        g.vars.append(Var('V%d' % n, 'vchar', n=r.randint(4, 20))); n += 1
    if r.random() < 0.7:
        g.vars.append(Var('S%d' % n, 'bit', n=r.randint(1, 6))); n += 1
    # some BIN(31) scalars for CALL arguments
    for _ in range(2):
        g.vars.append(Var('B%d' % n, 'bin', p=31)); n += 1
    if r.random() < 0.5:
        g.vars.append(Var('M%d' % n, 'bin', p=15, dims=9, d2=True)); n += 1
    # structures, ALIGNED or UNALIGNED (BIT members packed), alike in
    # their members' names now and then for assignment BY NAME
    for k in range(r.choice([0, 1, 2, 2])):
        sn = 'S%d' % n
        n += 1
        aligned = r.random() < 0.5
        if k and r.random() < 0.6:
            proto = [(m.name.split('.')[1], m.family()) for m in g.structs[0][2]]
            if r.random() < 0.5:
                r.shuffle(proto)
                proto = proto[:r.randint(1, len(proto))] + [('W%d' % j, r.choice('acb')) for j in range(r.randint(0, 2))]
        else:
            proto = [('X%d' % j, r.choice('aacbb')) for j in range(r.randint(2, 5))]
        mem = []
        for nm, fam in proto:
            full = sn + '.' + nm
            if fam == 'a':
                if r.random() < 0.5:
                    m = Var(full, 'bin', p=r.choice([31, 15]), struct=sn)
                else:
                    p, q = r.choice([(7, 2), (9, 3), (6, 0)])
                    m = Var(full, 'dec', p=p, q=q, struct=sn)
            elif fam == 'c':
                m = Var(full, 'vchar', n=r.randint(4, 12), struct=sn) if r.random() < 0.3 else \
                    Var(full, 'char', n=r.randint(1, 8), struct=sn)
            else:
                m = Var(full, 'bit', n=r.randint(1, 9), struct=sn)
            mem.append(m)
        g.structs.append((sn, aligned, mem))
        g.vars += mem
    sub = []
    # (F) types a function's result by its name's defaults and passes
    # a constant argument undummied unless an ENTRY declaration -- which
    # G forbids for an internal procedure -- says otherwise: no functions
    for k in range(0 if plf else r.randint(0, 2)):
        sub += [''] + g.func(k)
    for k in range(r.randint(0, 2)):
        sub += [''] + g.proc(k)
    body, run = g.block(0, r.randint(8, 22))
    # the last word: every variable
    tail_lines, tail_fns = [], []
    for v in g.vars:
        for t, i in v.elems():
            f = (lambda e, v=v, i=i: e[v.name][i]) if v.dims else (lambda e, v=v: e[v.name])
            if v.kind == 'bin':
                tail_lines.append("PUT SKIP EDIT('%s', %s) (A, F(12));" % (t, t))
                tail_fns.append(lambda e, f=f, t=t: t + fmt_f(f(e), 12))
            elif v.kind == 'dec':
                tail_lines.append("PUT SKIP EDIT('%s', %s) (A, F(14,%d));" % (t, t, v.q))
                tail_fns.append(lambda e, f=f, t=t, q=v.q: t + fmt_f(f(e), 14, q))
            else:
                tail_lines.append("PUT SKIP EDIT('%s[', %s, ']') (A, A, A);" % (t, t))
                tail_fns.append(lambda e, f=f, t=t: t + '[' + f(e) + ']')
    # initial values: every variable set first, by INITIAL
    decls = []
    env = {'@out': []}
    for v in g.vars:
        iv = v.init()
        init = v.init_text()
        if v.struct:
            env[v.name] = iv
            continue
        if v.dims:
            decls.append('DECLARE %s INITIAL((%d)%s);' % (v.decl(), v.dims, '(%s)' % init if v.kind in ('char', 'vchar', 'bit') else init))
            env[v.name] = [iv] * v.dims
        else:
            decls.append('DECLARE %s INITIAL(%s);' % (v.decl(), init))
            env[v.name] = iv
    for sn, aligned, mem in g.structs:
        decls.append('DECLARE 1 %s%s, %s;' % (sn, '' if aligned else ' UNALIGNED', ', '.join(
            '2 %s INITIAL(%s)' % (m.decl(), m.init_text()) for m in mem)))
    lvs = ['I%d' % i for i in range(g.nloop)] + ['K%d' % i for i in range(g.nloop)]
    decls.append('DECLARE (%s) FIXED BINARY(31);' % ', '.join(lvs) if g.nloop else '')
    for _, name, fn in g.funcs:
        env['@' + name] = fn
    run(env)
    for f in tail_fns:
        env['@out'].append(f(env))
    text = [' FUZZ: PROCEDURE OPTIONS(MAIN);']
    for l in ind(decls) + ind(sub) + ind(body) + ind(tail_lines):
        if l.strip():
            text += [' ' + x for x in wrap(l, 70)]
        else:
            text.append('')
    text.append(' END FUZZ;')
    return '\n'.join(text) + '\n', '\n'.join(env['@out']) + '\n'


def norm(s):
    # a page's end is the implementation's (PAGESIZE, G 1.5.2 item 45)
    lines = [l.rstrip() for l in s.replace('\r', '').replace('\f', '').split('\n')]
    while lines and not lines[0]:
        lines.pop(0)
    while lines and not lines[-1]:
        lines.pop()
    return lines


def run_pli(src, d):
    p = os.path.join(d, 'fuzz.pli')
    open(p, 'w').write(src)
    c = subprocess.run([COMPILE, p, '-o', os.path.join(d, 'fuzz.s32x')], capture_output=True, timeout=120)
    if c.returncode:
        return 'compile', c.stderr.decode('latin-1')
    try:
        x = subprocess.run([DBT, os.path.join(d, 'fuzz.s32x')], capture_output=True, timeout=60,
                           stdin=subprocess.DEVNULL)
    except subprocess.TimeoutExpired:
        return 'timeout', ''
    return ('ok' if x.returncode == 0 else 'exit %d' % x.returncode), x.stdout.decode('latin-1') + x.stderr.decode('latin-1')


def run_iron(src, d):
    p = os.path.join(d, 'iron.pli')
    open(p, 'w').write(src)
    x = subprocess.run([ISRUN, p], capture_output=True, timeout=300, stdin=subprocess.DEVNULL,
                       env=dict(os.environ, IS_TIMEOUT='30'))
    return x.returncode, x.stdout.decode('latin-1')


def run_plf(src, d):
    p = os.path.join(d, 'plf.pli')
    open(p, 'w').write(src)
    x = subprocess.run([PLFRUN, p], capture_output=True, timeout=900, stdin=subprocess.DEVNULL)
    msgs = open(os.path.join(d, 'plf.plf'), errors='replace').read() if os.path.exists(os.path.join(d, 'plf.plf')) else ''
    return x.returncode, x.stdout.decode('latin-1'), msgs


def check_plf(seed, keep):
    """the generator held to PL/I (F) on TK5: does (F) print what is expected?"""
    src, want = make(seed, plf=True)
    with tempfile.TemporaryDirectory() as d:
        rc, out, msgs = run_plf(src, d)
        sev = re.findall(r'IEM\d+I .*', msgs)
        ok = norm(out) == norm(want)
        if keep and not ok:
            os.makedirs(keep, exist_ok=True)
            open(os.path.join(keep, '%d.pli' % seed), 'w').write(src)
            open(os.path.join(keep, '%d.want' % seed), 'w').write(want)
            open(os.path.join(keep, '%d.plif' % seed), 'w').write(out)
            open(os.path.join(keep, '%d.iem' % seed), 'w').write('\n'.join(sev))
        return seed, ok, sev[:3]


def check(seed, iron, keep):
    src, want = make(seed)
    with tempfile.TemporaryDirectory() as d:
        st, got = run_pli(src, d)
        ok = st == 'ok' and norm(got) == norm(want)
        res = {'seed': seed, 'ok': ok, 'st': st}
        if not ok or iron:
            rc, io = run_iron(src, d)
            res['iron'] = ('expected' if norm(io) == norm(want) else
                           'pli' if st == 'ok' and norm(io) == norm(got) else 'other')
            if ok and res['iron'] != 'expected':
                res['ok'] = None          # pli agrees; Iron Spring does not
        if keep and res['ok'] is not True:
            os.makedirs(keep, exist_ok=True)
            open(os.path.join(keep, '%d.pli' % seed), 'w').write(src)
            open(os.path.join(keep, '%d.want' % seed), 'w').write(want)
            open(os.path.join(keep, '%d.got' % seed), 'w').write(got)
        return res


def main():
    ap = argparse.ArgumentParser()
    sp = ap.add_subparsers(dest='cmd')
    r = sp.add_parser('run')
    r.add_argument('-n', type=int, default=500)
    r.add_argument('-s', type=int, default=1)
    r.add_argument('-j', type=int, default=8)
    r.add_argument('--iron', action='store_true')
    r.add_argument('--keep')
    pf = sp.add_parser('plf')
    pf.add_argument('-n', type=int, default=10)
    pf.add_argument('-s', type=int, default=1)
    pf.add_argument('--keep')
    s = sp.add_parser('show')
    s.add_argument('--plf', action='store_true')
    s.add_argument('seed', type=int)
    a = ap.parse_args()
    if a.cmd == 'show':
        src, want = make(a.seed, a.plf)
        sys.stdout.write(src + '---- expected\n' + want)
        return 0
    if a.cmd == 'plf':
        # one job at a time: TK5 is shared, and its reader is one deck
        bad = 0
        for sd in range(a.s, a.s + a.n):
            seed, ok, sev = check_plf(sd, a.keep)
            if not ok:
                bad += 1
                print('seed %d: PL/I (F) prints otherwise%s' % (seed, ' (%s)' % sev[0][:70] if sev else ''))
        print('pfuzz plf: %d programs, PL/I (F) prints otherwise on %d' % (a.n, bad))
        return 1 if bad else 0
    if a.cmd != 'run':
        ap.print_help()
        return 2
    seeds = range(a.s, a.s + a.n)
    bad = 0
    iron_off = 0
    with ThreadPoolExecutor(a.j) as ex:
        for res in ex.map(lambda sd: check(sd, a.iron, a.keep), seeds):
            if res['ok'] is True:
                continue
            if res['ok'] is None:
                iron_off += 1
                print('seed %d: pli as expected; Iron Spring otherwise' % res['seed'])
                continue
            bad += 1
            print('seed %d: pli %s; Iron Spring prints %s' % (
                res['seed'], res['st'] if res['st'] != 'ok' else 'differs', {
                    'expected': 'what is expected -- pli\'s fault',
                    'pli': 'what pli does -- suspect the generator',
                    'other': 'something else'}[res['iron']]))
    print('pfuzz: %d programs, %d differ%s' % (
        a.n, bad, ', Iron Spring off on %d where pli agrees' % iron_off if iron_off else ''))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
