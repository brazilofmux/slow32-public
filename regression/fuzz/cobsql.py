#!/usr/bin/env python3
"""cobsql.py -- random embedded SQL for cobol/'s s32-cobc, on a model.

A program makes two tables and works on them: INSERT, UPDATE, DELETE and
SELECT INTO, cursors with positioned statements, COMMIT and ROLLBACK, dynamic
statements, SQL descriptors, two schemas and CONNECT, WHENEVER, GET DIAGNOSTICS
and the SQLCA, with host variables of every usage, VARCHARs, host structures
and indicators, and with statements that must fail, in free form and
in fixed.
The model runs the same SQL on Python's sqlite3, the host variables bound and
fetched by the rules of cobol/docs/esql.md, and so knows every SQLCODE,
SQLSTATE, item and indicator.  The rules, not SQLite, are under test: both
sides have the same database engine.

    cobsql.py run [-n N] [-s FIRST] [-j JOBS] [--emu E]
    cobsql.py show SEED
    cobsql.py reduce SEED
"""
import argparse, concurrent.futures as cf, os, random, re, shutil, sqlite3, struct, subprocess, sys, tempfile
from fractions import Fraction as Fr
from cobcall import ROOT, first_diff

NOTES = ['ab', 'AB', 'a b', "it''s", 'x:y', 'who?', 'a--b', '', 'zebra', 'end-exec', 'abc def ghi', '12', '3.5', 'a%b', '_x', 'hu.t', 'user']
UTF = ['né', 'żółw', 'ab', '日本', '']


def cut(v, sc):
    t = abs(v) * 10 ** sc
    return Fr(int(t), 10 ** sc) * (1 if v >= 0 else -1)


def show(v, places=4, width=24):
    v = cut(v, places)
    s = '%d.%0*d' % (int(abs(v)), places, int(abs(v) * 10 ** places) % 10 ** places)
    return ('-' * (v < 0) + s).rjust(width)


class Var:
    def __init__(s, name, kind, n=0, sc=0, signed=False, usage='', group=None):
        s.name, s.kind, s.n, s.sc, s.signed, s.usage, s.group = name, kind, n, sc, signed, usage, group
        s.v = Fr(0) if kind in 'nf' else (0, ' ' * n) if kind == 'v' else ' ' * n

    def pic(s):
        if s.kind == 'n':
            i = s.n - s.sc
            return 'pic %s%s%s%s' % ('s' if s.signed else '', '9(%d)' % i if i else '', 'v9(%d)' % s.sc if s.sc else '', s.usage and ' ' + s.usage)
        if s.kind == 'f': return s.usage
        return 'pic %s(%d)' % ('n' if s.kind == 'u' else 'x', s.n)

    def bind(s):
        if s.kind == 'n': return int(s.v) if s.sc == 0 and abs(s.v) < 10 ** 18 else float(s.v)
        if s.kind == 'f': return float(s.v)
        if s.kind == 'v': return s.v[1].encode()[:s.v[0]].decode()
        return s.v.rstrip(' ')

    def out(s):
        """the lines that show it, and what they print"""
        if s.kind in 'nf': return ['move %s to w-ed' % s.name, 'display "%s [" w-ed "]"' % s.name], '%s [%s]' % (s.name, show(s.v))
        if s.kind == 'v': return ['display "%s [" %s-l " " %s-t "]"' % (s.name, s.name, s.name)], '%s [+%04d %s]' % (s.name, s.v[0], s.v[1])
        return ['display "%s [" %s "]"' % (s.name, s.name)], '%s [%s]' % (s.name, s.v)


def number(t):
    """a text as a number, or None"""
    t = t.strip(' ')
    try: return Fr(t) if '/' not in t and '_' not in t else None
    except ValueError: return None


def fixed(src):
    """free-form source as fixed form: columns 8 to 72, long lines broken at a
    space, or in a literal, which goes on in the next line's column 13"""
    out = []
    for l in src.splitlines():
        t = '       ' + l
        while len(t) > 72:
            q, at = '', 0
            for i, c in enumerate(t[:73]):
                if q: q = '' if c == q else q
                elif c in '"\'': q = c
                elif c == ' ' and i > 30: at = i
            if at: out.append(t[:at]); t = '           ' + t[at:]; continue
            # in a literal: the line is full, and the quotes at the break are not part of a pair
            p = 11 if t[6] == ' ' else t.index('"')
            while '"' in t[71:73]: t = t[:p] + ' ' + t[p:]
            out.append(t[:72]); t = '      -     "' + t[72:]
        out.append(t)
    return '\n'.join(out) + '\n'


class Skip(Exception): pass                     # a value the model cannot follow: a PIC X item with part of a character


class Fail(Exception):
    def __init__(s, code, state): s.code, s.state = code, state


class Op:
    """a statement: its COBOL, and a function that does it to the model and
    returns the lines it prints"""
    def __init__(s, src, do): s.src, s.do = src, do


class Model:
    """the state a run has: the database, the variables, the cursors"""
    def __init__(s, prog):
        s.dir = tempfile.TemporaryDirectory(dir=os.path.join(ROOT, 'cobol', 'out'))
        s.db = None
        for u in ('HU', 'PUBLIC'):
            s.connect(u)
            for t in prog.ddl: s.db.execute(t.replace(' char(8)', ' char(8) collate rtrim').replace('varchar(20)', 'varchar(20) collate rtrim'))
            for t in prog.rows0: s.db.execute(t)
        s.connect('PUBLIC')
        s.ca = prog.ca
        s.vars = {}
        for v in prog.vars:
            w = Var(v.name, v.kind, v.n, v.sc, v.signed, v.usage); s.vars[v.name] = w
        s.ind = {i: 0 for i in prog.inds}
        s.cur = {}                               # name -> [rows, next, current key]
        s.prep = {}
        s.code, s.state, s.rows = 0, '00000', 0

    def connect(s, user):
        if s.db:
            if s.db.in_transaction: s.db.execute('commit')
            s.db.close()
        s.user = user; path = lambda u: os.path.join(s.dir.name, u + '.db')
        s.db = sqlite3.connect(path(user), isolation_level=None)
        for u in ('HU', 'PUBLIC'):
            if u != user and os.path.exists(path(u)): s.db.execute('attach ? as %s' % u, (path(u),))
        s.db.execute('pragma synchronous=off')

    def tr(s, sql):
        """the statement for this user: its own schema is main, USER its name"""
        bits = re.split(r"('[^']*')", sql)
        for i in range(0, len(bits), 2):
            bits[i] = re.sub(r'(?i)\b%s\.' % s.user, 'main.', bits[i])
            bits[i] = re.sub(r'\b(current_user|session_user|user)\b', "'%s'" % s.user, bits[i])
        return ''.join(bits)

    def status(s):
        n = '%s%0*d %s' % ('-' if s.code < 0 else '+', 9 if s.ca else 10, abs(s.code), s.state)
        return '  ' + n + (' +%09d [%s%s]' % (s.rows, 'W' if s.state[:2] == '01' else ' ', 'W' if s.state == '01004' else ' ') if s.ca else '')

    def begin(s):
        if not s.db.in_transaction: s.db.execute('begin')

    def args(s, ins): return [None if i and s.ind[i] < 0 else s.vars[v].bind() for v, i in ins]

    def store(s, row, outs):
        for x, (v, i) in zip(row, outs):
            v = s.vars[v]
            if isinstance(x, float): x += 0.0    # SQLite writes -0.0 as 0.0
            if x is None:
                if not i: raise Fail(-305, '22002')
                s.ind[i] = -1; continue
            if i: s.ind[i] = 0
            t = x if isinstance(x, str) else str(x) if isinstance(x, int) else ('%.15g' % x if '.' in '%.15g' % x or 'e' in '%.15g' % x else '%.15g.0' % x)
            if v.kind in 'nf':
                q = number(t)
                if q is None: raise Fail(-302, '22018')
                if v.kind == 'f':
                    v.v = Fr(float(q)) if isinstance(x, str) else Fr(x)
                    if v.usage == 'comp-1': v.v = Fr(struct.unpack('f', struct.pack('f', float(v.v)))[0])
                    continue
                q = cut(q, v.sc)
                if abs(q) >= 10 ** (v.n - v.sc): raise Fail(-304, '22003')
                v.v = q if v.signed else abs(q)
                continue
            size = len(t)
            if v.kind == 'u': k = t.ljust(v.n)[:v.n]
            else:                                # its size is in bytes
                b = t.encode(); size = len(b)
                try: k = b.ljust(v.n)[:v.n].decode()
                except UnicodeDecodeError: raise Skip
            v.v = (min(size, v.n), k) if v.kind == 'v' else k
            if size - (len(t) - len(t.rstrip(' '))) > v.n:
                if s.state == '00000': s.state = '01004'
                if i: s.ind[i] = size

    def run(s, f):
        s.code, s.state, s.rows = 0, '00000', 0
        try: f()
        except Fail as e: s.code, s.state = e.code, e.state
        except sqlite3.IntegrityError as e:
            n = e.sqlite_errorname
            if n == 'SQLITE_MISMATCH': s.code, s.state = -302, '22000'; return      # a fraction for the integer key
            s.code, s.state = {'SQLITE_CONSTRAINT_NOTNULL': -407, 'SQLITE_CONSTRAINT_CHECK': -545}.get(n, -803), '23000'
        except sqlite3.OperationalError as e:
            if 'integer overflow' in str(e): s.code, s.state = -304, '22003'
            else: s.code, s.state = -204, '42000'

    def change(s, sql, a):
        s.begin()
        n = s.db.execute(s.tr(sql), a).rowcount
        s.rows = n
        if n == 0: raise Fail(100, '02000')

    def one(s, sql, a, outs):
        s.begin()
        c = s.db.execute(s.tr(sql), a); r = c.fetchone()
        if r is None: raise Fail(100, '02000')
        s.rows = 1
        s.store(r, outs)
        if c.fetchone() is not None: raise Fail(-811, '21000')


class Prog:
    def __init__(s, seed):
        s.r = r = random.Random(seed)
        s.std = r.choice([2002, 2014, 2023])
        s.ddl = ['create table t (k integer not null primary key, a decimal(9,2), b integer, s varchar(20), c char(8), r double precision, check (b < 900))',
                 'create table u (k integer, b integer, d decimal(12,3), s varchar(20))']
        # t starts with rows: on an empty table most statements show nothing
        s.rows0 = ['insert into t values (%d, %s, %s, %s, %s, %s)' % (k, r.choice(['null', '1.25', '-3.5', '20']), r.choice(['null', '0', '7', '40']),
                   "'%s'" % r.choice(NOTES), "'%s'" % r.choice(['ab', 'zebra', '']), r.choice(['null', '0.5', '-2.25'])) for k in r.sample(range(1, 20), r.choice([0, 1, 3, 5]))]
        s.fixed = r.random() < .33
        s.ca = r.random() < .4                   # INCLUDE SQLCA, or SQLCODE and SQLSTATE alone
        s.vars, s.inds = [], ['i%d' % i for i in range(4)]
        us = ['', '', 'comp', 'comp-3', 'binary', 'sign leading separate', 'packed-decimal', 'sign trailing']
        def num(name, n, sc, g=None):
            u = r.choice(us); sg = r.random() < .6 or 'sign' in u
            s.vars.append(Var(name, 'n', n, sc, sg, u, g))
        for i in range(3): num('n%d' % i, r.choice([1, 2, 4, 9, 18]), 0)
        for i in range(4):
            n = r.choice([3, 5, 9, 12, 18, 25]); num('d%d' % i, n, r.randint(0, min(n, 4)))
        for i in range(3): s.vars.append(Var('x%d' % i, 'x', r.choice([1, 3, 8, 20, 30, 600])))
        for i in range(2): s.vars.append(Var('v%d' % i, 'v', r.choice([2, 8, 24])))
        s.vars.append(Var('u0', 'u', r.choice([2, 5, 20])))
        s.vars.append(Var('f0', 'f', usage='comp-2')); s.vars.append(Var('f1', 'f', usage='comp-1'))
        # the host structure: a row of u
        num('gk', 6, 0, 'g'); num('gb', 5, 0, 'g'); num('gd', 11, 3, 'g'); s.vars.append(Var('gs', 'x', r.choice([4, 20]), group='g'))
        s.by = {v.name: v for v in s.vars}
        s.quals = {}
        s.curs = []                              # (name, sql, ins, columns, prepared statement or None, positioned)
        for i in range(r.randint(1, 3)):
            s.dyn, ins = False, []
            pos = i == 0
            cols = r.sample(['k', 'a', 'b', 's', 'c'], r.randint(1, 4)) if pos else s.columns(ins, r.randint(1, 3))
            sql = 'select %s from t%s order by t.k%s' % (', '.join(c if isinstance(c, str) else c[0] for c in cols), s.where(ins), '' if pos else r.choice(['', ' desc']))
            q = s.r.choice(['', '', 'hu.', 'public.'])
            s.quals['c%d' % i] = q; s.curs.append(('c%d' % i, s.qual(sql, q), ins, len(cols), pos))
        s.n = 0
        s.stmts = [s.statement() for _ in range(r.randint(8, 26))]

    def qual(s, sql, q=None):
        """table t of one schema or the other, or the user's own"""
        q = q if q is not None else s.r.choice(['', '', 'hu.', 'public.', 'HU.'])
        return re.sub(r'\b(update|insert into|delete from) t\b', r'\1 %st' % q, re.sub(r'(?<!delete) from t\b', ' from %st%s' % (q, ' t' if q else ''), sql)) if q else sql

    # ---- expressions: SQL text with ? for each host variable, the variables beside it

    def host(s, ins, kinds):
        r = s.r
        v = r.choice([v for v in s.vars if v.kind in kinds])
        ins.append((v.name, r.choice(s.inds) if r.random() < .15 else None))
        return '?'

    def lit(s):
        r = s.r
        return r.choice(['%d' % r.randint(0, 40), '%d.%02d' % (r.randint(0, 40), r.randint(0, 99)), '-%d' % r.randint(1, 9), '%d.5' % r.randint(0, 9)])

    def arith(s, ins, depth=0, cols='kab'):
        r = s.r; x = r.random()
        if depth > 1 or x < .45: return 't.' + r.choice(cols) if cols and r.random() < .6 else s.host(ins, 'n') if r.random() < .7 else s.lit()
        if x < .85: return '(%s %s %s)' % (s.arith(ins, depth + 1, cols), r.choice('+-*'), s.arith(ins, depth + 1, cols))
        if x < .92: return '(%s / %s)' % (s.arith(ins, depth + 1, cols), r.choice(['2', '4', '2.5', '10']))
        return 'coalesce(%s, %s)' % (s.arith(ins, depth + 1, cols), s.lit())

    def textv(s, ins):
        x = s.r.random()
        return s.host(ins, 'xvu') if x < .6 else s.r.choice(['user', 'current_user', 'session_user']) if x < .64 else "'%s'" % s.r.choice(NOTES)

    def cond(s, ins, depth=0):
        r = s.r; x = r.random()
        if depth < 2 and x < .2: return '(%s %s %s)' % (s.cond(ins, depth + 1), r.choice(['and', 'or']), s.cond(ins, depth + 1))
        if depth < 2 and x < .25: return 'not (%s)' % s.cond(ins, depth + 1)
        if x < .6: return '%s %s %s' % (s.arith(ins), r.choice(['=', '<', '>', '<=', '>=', '<>']), s.arith(ins))
        if x < .67: return '%s between %s and %s' % (s.arith(ins, 1), s.arith(ins, 2), s.arith(ins, 2))
        if x < .74: return 't.k in (%s)' % ', '.join(s.host(ins, 'n') if r.random() < .5 else str(r.randint(0, 20)) for _ in range(r.randint(1, 4)))
        if x < .8: return 't.%s is %snull' % (r.choice('absc'), r.choice(['', 'not ']))
        if x < .85: return "t.s like '%s'" % r.choice(['a%', '%b', '_b', '%', '%:%', '%?%'])
        if x < .9: return 't.r %s %s' % (r.choice('<>'), s.host(ins, 'fn'))
        return 't.%s %s %s' % (r.choice('sc'), r.choice(['=', '<', '>', '<>']), s.textv(ins))

    def where(s, ins): return '' if s.r.random() < .3 else ' where ' + s.cond(ins)

    def columns(s, ins, n):
        """n result columns: (text, kinds of variable that take it)"""
        r = s.r; out = []
        for _ in range(n):
            x = r.random()
            if x < .3: out.append(('t.' + r.choice('kab'), 'nnnnx'))
            elif x < .5: out.append(('t.' + r.choice('sc'), 'xxxxvvun'))
            elif x < .6: out.append(('t.r', 'fn'))
            elif x < .9: out.append((s.arith(ins), 'n'))
            else: out.append((s.textv(ins), 'xvu'))
        return out

    def outs(s, cols):
        r = s.r; got, res = set(), []
        for c in cols:
            vs = [v for v in s.vars if v.kind in c[1] and v.name not in got]
            if not vs: vs = [v for v in s.vars if v.kind in 'xvn' and v.name not in got]
            v = r.choice(vs); got.add(v.name)
            free = [i for i in s.inds if i not in got]
            i = r.choice(free) if free and r.random() < .7 else None
            got.add(i); res.append((v.name, i))
        return res

    # ---- the COBOL

    def ref(s, v, i):
        r = s.r; g = s.by[v].group
        t = ':' + (g + '.' if g and r.random() < .3 else '') + v
        return t + (r.choice([':', ' :', ' indicator :']) + i if i else '')

    def fill(s, sql, ins):
        """the ?s outside quotes become host references"""
        out, q, it = '', False, iter(ins)
        for c in sql:
            if c == "'": q = not q
            out += s.ref(*next(it)) if c == '?' and not q else c
        return out

    def exe(s, sql):
        r = s.r
        if r.random() < .4:                      # over lines, broken at a space outside quotes
            out, q = '', False
            for c in sql:
                if c == "'": q = not q
                out += '\n        ' if c == ' ' and not q and r.random() < .2 else c
            sql = out
        return ['exec sql %s end-exec' % sql]

    @property
    def STATUS(s): return ['display "  " sqlcode " " sqlstate' + (' " " sqlerrd (3) " [" sqlwarn0 sqlwarn1 "]"' if s.ca else '')]

    def finish(s, src, do, outs=()):
        """a statement and what is printed after it: the status, the variables"""
        r = s.r
        for v, i in outs:
            src = src + s.by[v].out()[0] + (['display "  %s " %s' % (i, i)] if i else [])
        def go(m):
            m.run(lambda: do(m))
            ans = [m.status()]
            for v, i in outs:
                ans.append(m.vars[v].out()[1])
                if i: ans.append('  %s %s%04d' % (i, '-' if m.ind[i] < 0 else '+', abs(m.ind[i])))
            return ans
        return Op(src, go)

    def sql(s, text, do, outs=()):
        r = s.r; src = s.exe(text)
        if r.random() < .12:                     # under WHENEVER
            s.n += 1; n = s.n
            what, test = r.choice([('sqlerror', lambda m: m.code < 0), ('not found', lambda m: m.code == 100), ('sqlwarning', lambda m: m.code == 0 and m.state[:2] == '01')])
            src = ['exec sql whenever %s %s end-exec' % (what, r.choice(['go to', 'goto']) + ' w%d-a' % n)] + src + [
                'exec sql whenever %s continue end-exec' % what, 'display "straight on"', 'go to w%d-b.' % n, 'w%d-a.' % n,
                'exec sql whenever %s continue end-exec' % what, 'display "branched".', 'w%d-b.' % n]
            op = s.finish(src + s.STATUS, do, outs)
            def go(m): a = op.do(m); return ['branched' if test(m) else 'straight on'] + a
            return Op(op.src, go)
        return s.finish(src + s.STATUS, do, outs)

    def dynamic(s, sql, ins, outs=None):
        """by EXECUTE IMMEDIATE, or PREPARE and EXECUTE: the status is the last one's"""
        r = s.r
        q = sql.replace('"', '""')
        if not ins and outs is None and r.random() < .5: return ['move "%s" to txt' % q, 'exec sql execute immediate :txt end-exec']
        p = 'p%d' % r.randint(0, 2)
        src = ['move "%s" to txt' % q, 'exec sql prepare %s from :txt end-exec' % p]
        into = ' into ' + ', '.join(s.ref(*o) for o in outs) if outs else ''
        using = ' using ' + ', '.join(s.ref(*i) for i in ins) if ins else ''
        return src + s.exe('execute %s%s%s' % (p, into, using))

    # ---- the statements

    def closed(s, m):
        """a change to a table with a cursor open on it is SQLite's to define: the cursors close first"""

    def statement(s):
        r = s.r
        return r.choices([s.move, s.insert, s.update, s.delete, s.select, s.cursor, s.end, s.wrong, s.struct, s.loop, s.descr, s.conn],
                         [5, 6, 3, 1, 7, 4, 1.2, 1, 1.5, .3, 2, 1])[0]()

    def move(s):
        r = s.r; v = r.choice(s.vars)
        if r.random() < .3:
            i, x = r.choice(s.inds), r.choice([-1, 0, 0, 3])
            def do(m): m.ind[i] = x; return []
            return Op(['move %d to %s' % (x, i)], do)
        if v.kind == 'n':
            x = Fr(r.randrange(10 ** r.randint(1, min(v.n, 15)))) if r.random() < .5 else Fr(r.randint(0, 40 * 10 ** v.sc))
            x = x % 10 ** v.n / 10 ** v.sc
            if v.signed and r.random() < .3: x = -x
            lit = show(x).strip().rstrip('0').rstrip('.')
        elif v.kind == 'f': x = Fr(r.randint(-60, 60), 4); lit = show(x, 2).strip()
        elif v.kind == 'v':
            t = r.choice(NOTES).replace("''", "'") + ' ' * r.randint(0, 2); n = r.choice([len(t), len(t), r.randint(0, v.n)]); x = (min(n, v.n), t.ljust(v.n)[:v.n])
            def do(m): m.vars[v.name].v = x; return []
            return Op(['move %d to %s-l' % (x[0], v.name), 'move "%s" to %s-t' % (x[1], v.name)], do)
        else:
            t = r.choice(UTF if v.kind == 'u' else NOTES).replace("''", "'"); x = t.ljust(v.n)[:v.n]
            lit = '%s"%s"' % ('n' if v.kind == 'u' else '', x[:60])
            if v.n > 60 and t and r.random() < .7: lit = 'all "%s"' % t; x = (t * v.n)[:v.n]
        def do(m): m.vars[v.name].v = x; return []
        return Op(['move %s to %s' % (lit, v.name)], do)

    def shut(s):
        """COMMIT before a change, so that no cursor is open"""
        def do(m): m.db.execute('commit') if m.db.in_transaction else None; m.cur.clear()
        return s.exe('commit'), do

    def change(s, sql, ins):
        r = s.r; pre, end = s.shut(); sql = s.qual(sql)
        def do(m): m.run(lambda: end(m)); m.change(sql, m.args(ins))
        def run(m): end(m); m.change(sql, m.args(ins))
        if r.random() < .2: return s.finish(pre + s.dynamic(sql, ins) + s.STATUS, run)
        op = s.sql(s.fill(sql, ins), run)
        return Op(pre + op.src, op.do)

    def insert(s):
        r = s.r; ins = []
        if r.random() < .15: return s.change('insert into t (k, b, s) select t.k + %d, t.b, t.s from t%s' % (r.choice([10, 50, 1]), s.where(ins)), ins)
        k = s.host(ins, 'n') if r.random() < .4 else str(r.randint(1, 30))
        a = s.host(ins, 'n') if r.random() < .6 else s.lit()
        b = s.host(ins, 'n') if r.random() < .4 else str(r.randint(0, 60)) if r.random() < .95 else '901'
        t, c = s.textv(ins), s.textv(ins)
        f = s.host(ins, 'f') if r.random() < .5 else 'null'
        return s.change('insert into t values (%s, %s, %s, %s, %s, %s)' % (k, a, b, t, c, f), ins)

    def update(s):
        r = s.r; ins, sets = [], []
        for c in r.sample('abscr', r.randint(1, 3)):
            sets.append('%s = %s' % (c, s.arith(ins, 1) if c in 'ab' else s.textv(ins) if c in 'sc' else s.host(ins, 'f')))
        return s.change('update t set %s%s' % (', '.join(sets), s.where(ins)), ins)

    def delete(s):
        ins = []; return s.change('delete from t where ' + s.cond(ins), ins)

    def select(s):
        r = s.r; ins = []; x = r.random()
        if x < .5:
            cols = s.columns(ins, r.randint(1, 4)); tail = ' from t where t.k = ' + (s.host(ins, 'n') if r.random() < .3 else '(select min(k) from t%s)' % s.where(ins).replace('t.', '')) if r.random() < .8 else ' from t' + s.where(ins)
        else:
            cols = []
            for _ in range(r.randint(1, 3)):
                f = r.choice(['count(*)', 'sum', 'min', 'max', 'avg', 'sum'])
                cols.append((f if f == 'count(*)' else '%s(%s)' % (f, s.arith(ins)), 'n') if r.random() < .8 else ('max(t.s)', 'xvu'))
            tail = ' from t' + s.where(ins)
        outs = s.outs(cols)
        tail = s.qual(tail)
        sql = 'select %s%s' % (', '.join(c[0] for c in cols), tail)
        def do(m): m.one(sql, m.args(ins), outs)
        if r.random() < .15: return s.finish(s.dynamic(sql, ins, outs) + s.STATUS, do, outs)
        nh = sum(c[0].count('?') for c in cols if not c[0].startswith("'"))
        head = s.fill('select ' + ', '.join(c[0] for c in cols), ins[:nh])
        return s.sql(head + ' into ' + ', '.join(s.ref(*o) for o in outs) + s.fill(tail, ins[nh:]), do, outs)

    def cursor(s):
        r = s.r; name, sql, ins, n, pos = r.choice(s.curs)
        x = r.random()
        def opens(m):
            if name in m.cur: raise Fail(-502, '24000')
            m.begin()
            q = sql.replace('select ', 'select t.k, ', 1)
            m.cur[name] = [m.db.execute(m.tr(q), m.args(ins)).fetchall(), 0, None]
        if x < .3: return s.sql('open ' + name, opens)
        def fetch(m, outs):
            if name not in m.cur: raise Fail(-501, '24000')
            c = m.cur[name]
            if c[1] >= len(c[0]): c[2] = None; raise Fail(100, '02000')
            row = c[0][c[1]]; c[1] += 1; c[2] = row[0]; m.rows = 1
            m.store(row[1:], outs)
        if x < .7:
            o = s.outs([('', 'nxvu')] * n)
            return s.sql('fetch %s into %s' % (name, ', '.join(s.ref(*q) for q in o)), lambda m: fetch(m, o), o)
        if x < .8:
            def do(m):
                if name not in m.cur: raise Fail(-501, '24000')
                del m.cur[name]
            return s.sql('close ' + name, do)
        if not pos or x < .9:                    # all of it, counted and summed in a loop
            o = s.outs([('', 'n')] + [('', 'nxvu')] * (n - 1))
            src = s.exe('open ' + name) + ['move 0 to cnt', 'perform until sqlcode not = 0'] + ['    ' + l for l in s.exe('fetch %s into %s' % (name, ', '.join(s.ref(*q) for q in o)))] + [
                '    if sqlcode = 0 add 1 to cnt end-if', 'end-perform', 'display "rows " cnt']
            def do(m):
                m.cnt = 0
                opens(m)
                while True:
                    m.state = '00000'; m.rows = 0; fetch(m, o); m.cnt += 1
            op = s.finish(src + s.STATUS, do, o)
            return Op(op.src, lambda m: (lambda a: ['rows %05d' % m.cnt] + a)(op.do(m)))
        ins2 = []
        what = 'delete from t' if r.random() < .3 else 'update t set b = %s, s = %s' % (s.host(ins2, 'n') if r.random() < .5 else 'b + 1', s.textv(ins2))
        what = s.qual(what, s.quals[name])
        def do(m):
            m.begin()
            if name not in m.cur or m.cur[name][2] is None: raise Fail(-508, '24000')
            m.change(what + ' where k = ?', m.args(ins2) + [m.cur[name][2]])
            if what[0] == 'd': m.cur[name][2] = None
        others = [x[0] for x in s.curs if x[0] != name]          # a change under another open cursor: they close first
        src = ['exec sql close %s end-exec' % c for c in others]
        op = s.sql(s.fill(what, ins2) + ' where current of ' + name, do)
        def go(m):
            for c in others: m.cur.pop(c, None)
            return op.do(m)
        return Op(src + op.src, go)

    def end(s):
        r = s.r; what = r.choice(['commit', 'commit work', 'rollback', 'rollback work'])
        def do(m):
            m.cur.clear()
            if m.db.in_transaction: m.db.execute(what.split()[0])
        return s.sql(what, do)

    def wrong(s):
        r = s.r
        def no(code, state):
            def do(m): m.begin(); raise Fail(code, state)
            return do
        return r.choice([lambda: s.sql('select k into :n0 from nosuch', no(-204, '42000')),
                         lambda: s.sql('update t set nosuch = 1', no(-204, '42000')),
                         lambda: s.diag()])()

    def diag(s):
        def do(m): return ['%s%09d' % ('-' if m.rows < 0 else '+', m.rows)]
        return Op(['exec sql get diagnostics :rc = row_count end-exec', 'display rc'], do)

    def struct(s):
        r = s.r; names = ['gk', 'gb', 'gd', 'gs']; hs = [(n, None) for n in names]
        if r.random() < .6:
            def do(m): m.begin(); m.change('insert into u values (?, ?, ?, ?)', m.args(hs))
            return s.sql('insert into u values (:g)', do)
        k = r.choice(['max', 'min'])
        sql = 'select k, b, d, s from u where rowid = (select %s(rowid) from u)' % k
        return s.sql('select k, b, d, s into :g from u where rowid = (select %s(rowid) from u)' % k, lambda m: m.one(sql, [], hs), hs)

    def loop(s):
        """a cursor opened and closed many times in one transaction, then a commit that closes it"""
        r = s.r; name, sql, ins, n, pos = r.choice(s.curs); k = r.choice([3, 600])
        def do(m): m.cur.clear(); m.db.execute('commit') if m.db.in_transaction else None
        return s.finish(s.exe('commit') + ['perform %d times' % k, '    exec sql open %s end-exec' % name, '    exec sql close %s end-exec' % name, 'end-perform',
                         'exec sql open %s end-exec' % name] + s.exe('commit') + s.STATUS, do)

    def conn(s):
        r = s.r; u = r.choice(['hu', 'public'])
        def do(m):
            if m.user != u.upper(): m.connect(u.upper()); m.cur.clear()
        return s.sql(r.choice(['connect user %s', "connect user '%s'", 'connect to db user %s']) % u, do)

    DECL = {'k': (4, 10, 0, 0), 'b': (4, 10, 0, 0), 'a': (3, 9, 2, 0), 's': (12, 0, 0, 20), 'c': (1, 0, 0, 8), 'r': (8, 53, 0, 0)}

    def descr(s):
        """a query described and run into a descriptor, its parameters from another or from host variables"""
        r = s.r; ins = []; cols = []
        for _ in range(r.randint(1, 4)):         # a parameter is a column of its own half the time, so that what became of it is seen
            if r.random() < .5: k = r.choice('nnxxu'); cols.append((s.host(ins, k), 'n' if k == 'n' and r.random() < .5 else 'x' if k == 'n' else 'xu'))
            else: cols += s.columns(ins, 1)
        n = len(cols); curs = r.random() < .4
        sql = 'select %s%s' % (', '.join(c[0] for c in cols), s.qual(' from t' + (' where t.k = (select min(k) from t)' if r.random() < .7 else s.where(ins))))
        room = r.choice([n, n, n + 3, 100, max(n - 1, 1)])
        ex = lambda t: 'exec sql %s end-exec' % t
        src = [ex("allocate descriptor 'o' with max %d" % room), 'move "%s" to txt' % sql, ex('prepare pd from :txt'), ex("describe output pd using sql descriptor 'o'"),
               'display sqlstate', ex("get descriptor 'o' :di = count"), 'display di']
        for i in range(min(n, room)):
            src += [ex("get descriptor 'o' value %d :dv0 = type, :dv1 = precision, :dv2 = scale, :dv3 = length, :dv4 = unnamed, :dn = name" % (i + 1)), 'display dv0 " " dv1 " " dv2 " " dv3 " " dv4'] + (['display dn'] if cols[i][0][:2] == 't.' else [])
        if r.random() < .3:
            src += [ex("allocate descriptor 'q' with max 2"), ex("describe input pd using sql descriptor 'q'"), 'display sqlstate', ex("get descriptor 'q' :di = count"), 'display di', ex("deallocate descriptor 'q'")]
            dinp = True
        else: dinp = False
        byd = bool(ins) and all(s.by[v].kind != 'v' for v, _ in ins) and r.random() < .6
        how = []
        if byd:
            src += [ex("allocate descriptor 'i'"), ex("set descriptor 'i' count = %d" % len(ins))]
            for j, (v, i) in enumerate(ins):
                k = s.by[v].kind; t = r.choice([4, 3, 12] if k == 'n' else [8] if k == 'f' else [12, 1, 3]); how.append(t)
                src.append(ex("set descriptor 'i' value %d type = %d, %sdata = :%s%s" % (j + 1, t, 'length = %d, ' % (s.by[v].n * 4) if t in (1, 12) else '', v, ', indicator = :' + i if i else '')))
            using = " using sql descriptor 'i'"
        else: using = ' using ' + ', '.join(s.ref(*i) for i in ins) if ins else ''
        if curs: src += s.exe('open dc' + using) + s.STATUS + s.exe("fetch dc into sql descriptor 'o'") + s.STATUS
        else: src += s.exe("execute pd into sql descriptor 'o'%s" % using) + s.STATUS
        outs = s.outs([(c[0], c[1].replace('v', '') or 'x') for c in cols])
        outs = [(v, i) for v, i in outs]
        got = [(j, v) for j, (v, _) in enumerate(outs) if j < room and s.by[v].kind != 'v']
        src += ['if sqlcode = 0']
        for j, v in got: src += ['    ' + x for x in [ex("get descriptor 'o' value %d :di = indicator, :%s = data" % (j + 1, v)), 'display di " " sqlcode " " sqlstate'] + s.by[v].out()[0]]
        src += ['end-if'] + ([ex('close dc')] if curs else []) + [ex("deallocate descriptor 'o'")] + ([ex("deallocate descriptor 'i'")] if byd else [])
        def do(m):
            sg = lambda x: ('-' if x < 0 else '+') + '%04d' % abs(x)
            A = ['01005' if n > room else '00000', sg(n)]
            for i in range(min(n, room)):
                d = s.DECL[cols[i][0][2:]] if cols[i][0][:2] == 't.' else (2, 0, 0, 0)
                A.append(' '.join(map(sg, d + (int(cols[i][0][:2] != 't.'),))))
                if cols[i][0][:2] == 't.': A.append(cols[i][0][2:])
            if dinp: A += ['01005' if len(ins) > 2 else '00000', sg(len(ins))]
            a = m.args(ins)
            for j, t in enumerate(how):
                v = m.vars[ins[j][0]]
                if a[j] is not None and v.kind == 'n' and t == 12: a[j] = show(v.v, v.sc, 0) if v.sc else str(int(v.v))
            row = []
            def go():
                m.begin(); c = m.db.execute(m.tr(sql), a); x = c.fetchone()
                if x is None: raise Fail(100, '02000')
                m.rows = 1
                if n > room: raise Fail(-1, '07008')
                row.extend(x)
                if not curs and c.fetchone() is not None: raise Fail(-811, '21000')
            if curs: m.run(m.begin); A.append(m.status())
            m.run(go); A.append(m.status())
            if m.code == 0:
                for j, v in got:
                    x = row[j]
                    m.run(lambda: None if x is None else m.store([x], [(v, None)]))
                    A += ['%s %s' % (sg(-1 if x is None else 0), m.status()[2:].split(' +')[0].split(' [')[0] if not m.ca else m.status()[2:18].rstrip()), m.vars[v].out()[1]]
            m.rows = 0
            return A
        return Op(src, do)

    # ---- the program

    def about(s, body):
        return ['01 %s %s.' % (v.name, v.pic()) for v in s.vars if v.name in body] + ['%s: %s' % (c[0], s.fill(c[1], c[2])) for c in s.curs if c[0] in body]

    def answer(s, ops=None):
        m = Model(s); out = []
        for i, o in enumerate(s.stmts if ops is None else ops):
            out.append('%d' % i); out += o.do(m)
        return [x.rstrip() for x in out]

    def source(s, ops=None):
        L = ['identification division.', 'program-id. p.', 'data division.', 'working-storage section.', 'exec sql begin declare section end-exec.']
        for v in s.vars:
            if v.group: continue
            if v.kind == 'v': L += ['01 %s.' % v.name, '   49 %s-l pic s9(4) %s.' % (v.name, 'comp'), '   49 %s-t pic x(%d).' % (v.name, v.n)]
            else: L.append('01 %s %s.' % (v.name, v.pic()))
        L += ['01 g.'] + ['   05 %s %s.' % (v.name, v.pic()) for v in s.vars if v.group]
        L += ['01 %s pic s9(4) comp.' % i for i in s.inds] + ['01 txt pic x(900).', '01 rc pic s9(9).', 'exec sql end declare section end-exec.', '01 cnt pic 9(5).',
              '01 w-ed pic -(18)9.9(4).', '01 di pic s9(4) comp.', '01 dn pic x(12).'] + ['01 dv%d pic s9(4) comp.' % i for i in range(5)]
        L += ['exec sql include sqlca end-exec.'] if s.ca else ['01 sqlcode pic s9(9) comp-5.', '01 sqlstate pic x(5).']
        L += ['procedure division.', 'main-1.']
        L += ['    initialize %s' % ' '.join([v.name for v in s.vars if not v.group] + ['g'] + s.inds)]
        for u in ('hu', 'public'): L += ['    exec sql connect user %s end-exec' % u] + ['    exec sql %s end-exec' % d for d in s.ddl + s.rows0] + ['    exec sql commit end-exec']
        L += ['    exec sql declare %s cursor for %s end-exec' % (c[0], s.fill(c[1], c[2])) for c in s.curs] + ['    exec sql declare dc cursor for pd end-exec']
        for i, o in enumerate(s.stmts if ops is None else ops):
            L.append('    display "%d"' % i); L += ['    ' + x if not x[0] == 'w' or not x.endswith('.') else x for x in o.src]
        return '\n'.join(L + ['    stop run.']) + '\n'


def run_ours(p, d, emu, ops=None, env=None):
    for n in os.listdir(d): os.unlink(os.path.join(d, n))
    src = os.path.join(d, 'p.cbl'); f = getattr(p, 'fixed', False); open(src, 'w').write(fixed(p.source(ops)) if f else p.source(ops))
    q = subprocess.run(['bash', os.path.join(ROOT, 'cobol', 'compile.sh')] + ([] if f else ['-free']) + (['-std=%d' % p.std] if p.std > 85 else []) + [src, '-o', os.path.join(d, 'p.s32x')], capture_output=True, text=True)
    if q.returncode: return ['BUILD ' + '\n'.join(l for l in (q.stdout + q.stderr).splitlines() if 'warning' not in l)[:500]]
    try: q = subprocess.run([emu, '-q', 'p.s32x'], cwd=d, capture_output=True, text=True, errors='replace', timeout=60, env=env)
    except subprocess.TimeoutExpired: return ['TIMEOUT']
    out = [x.rstrip() for x in q.stdout.splitlines()]
    if q.returncode or q.stderr.strip(): out.append('EXIT %d %s' % (q.returncode, q.stderr.strip()[:200]))
    return out


def shrink(p, d, emu):
    """the fewest statements that still differ"""
    ops = list(p.stmts)

    def bad(o):
        try: return first_diff(p.answer(o), run_ours(p, d, emu, o))
        except Skip: return False
    step = max(len(ops) // 2, 1)
    while True:
        i, done = 0, False
        while i < len(ops):
            t = ops[:i] + ops[i + step:]
            if t and bad(t): ops = t; done = True
            else: i += step
        if step == 1 and not done: return ops
        step = max(step // 2, 1)


def check(seed, emu, tmp, why=True):
    d = tempfile.mkdtemp(prefix='sq%d-' % seed, dir=tmp)
    try:
        p = Prog(seed)
        try: want = p.answer()
        except (Skip, UnicodeDecodeError): return seed, None
        if not first_diff(want, run_ours(p, d, emu)): return seed, None
        ops = shrink(p, d, emu)
        x = first_diff(p.answer(ops), run_ours(p, d, emu, ops))
        body = '\n    '.join(l for o in ops for l in o.src)
        return seed, '\n    '.join(['std %d' % p.std] + p.about(body) + [body, 'want %s' % x[1], 'got  %s' % x[2]])
    except Exception as e:
        import traceback
        return seed, 'the model: ' + traceback.format_exc()[-500:]
    finally: shutil.rmtree(d, ignore_errors=True)


def main(name='cobsql'):
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0]); sub = ap.add_subparsers(dest='cmd', required=True)
    r = sub.add_parser('run'); r.add_argument('-n', type=int, default=500); r.add_argument('-s', type=int, default=1); r.add_argument('-j', type=int, default=8)
    sh, rd = sub.add_parser('show'), sub.add_parser('reduce')
    for p in (sh, rd): p.add_argument('seed', type=int)
    for p in (r, sh, rd): p.add_argument('--emu', default=os.path.join(ROOT, 'tools', 'emulator', 'slow32-fast'))
    a = ap.parse_args(); a.emu = os.path.abspath(a.emu)
    tmp = os.path.join(ROOT, 'cobol', 'out'); os.makedirs(tmp, exist_ok=True)
    if a.cmd == 'show':
        p = Prog(a.seed); print('*> std %d\n' % p.std + (fixed(p.source()) if getattr(p, 'fixed', False) else p.source()) + '\n'.join('*> ' + x for x in p.answer())); return 0
    if a.cmd == 'reduce':
        why = check(a.seed, a.emu, tmp)[1]; print(why or 'seed %d: right' % a.seed); return 1 if why else 0
    bad = 0
    with cf.ThreadPoolExecutor(a.j) as ex:
        for s, why in ex.map(lambda s: check(s, a.emu, tmp), range(a.s, a.s + a.n)):
            if why: bad += 1; print('seed %d: %s' % (s, why), flush=True)
    print('%s: %d programs, %d wrong' % (name, a.n, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
