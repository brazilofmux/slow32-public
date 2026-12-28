#!/usr/bin/env python3
"""cobpg.py -- random embedded SQL for cobol/'s s32-cobc, on a PostgreSQL server.

One table, kept by the model as Python values: INSERT, UPDATE, DELETE, SELECT
INTO, a cursor, COMMIT and ROLLBACK, dynamic statements and SQL descriptors,
with host variables of every usage (cobsql.py's), and statements that must fail
in the middle of a transaction.  Under test is what esql.c and pgwire.c do for
PostgreSQL: values both ways, SQLSTATE, and that a statement that fails undoes
itself and nothing else.  cobsql.py tests the rest, on SQLite.

It needs a server it may write in: databases f0, f1, ... one to a job.
    podman run -d --rm --name s32pgfuzz -e POSTGRES_PASSWORD=fuzz -p 127.0.0.1:55439:5432 postgres:18
    for i in 0 1 2 3 4 5 6 7; do podman exec s32pgfuzz psql -qU postgres -c "create database f$i"; done
    PGHOSTADDR=127.0.0.1 PGPORT=55439 PGUSER=postgres PGPASSWORD=fuzz ./cobpg.py run [-n N] [-s FIRST] [-j JOBS]
"""
import os, queue, sys
from fractions import Fraction as Fr
import cobsql
from cobsql import Fail, NOTES, UTF, show

COLS = 'kabscr'


def rnd(v, sc):
    """to sc decimals, halves away from zero, as PostgreSQL's NUMERIC"""
    t = abs(v) * 10 ** sc + Fr(1, 2)
    return Fr(int(t), 10 ** sc) * (1 if v >= 0 else -1)


class Model(cobsql.Model):
    def __init__(s, prog):
        s.ca = prog.ca; s.vars = {}
        for v in prog.vars: s.vars[v.name] = cobsql.Var(v.name, v.kind, v.n, v.sc, v.signed, v.usage)
        s.ind = {i: 0 for i in prog.inds}
        s.t, s.saved, s.cur = {}, {}, None
        s.code, s.state, s.rows = 0, '00000', 0

    def fit(s, c, v):
        """a value as column c keeps it"""
        if v is None:
            if c == 'k': raise Fail(-407, '23502')
            return None
        if c in 'sc':
            n = 20 if c == 's' else 8
            if len(v.rstrip(' ')) > n: raise Fail(-302, '22001')
            return v[:n] if c == 's' else v[:n].ljust(n)
        if c == 'r': return Fr(float(v))
        v = rnd(v, 2 if c == 'a' else 0)
        if abs(v) >= (10 ** 7 if c == 'a' else 2 ** 31): raise Fail(-304, '22003')
        return v

    def text(s, c, v):
        """as the server writes it, or a number for one that is not exact"""
        if v is None or c in 'sc': return v
        return float(v) if c == 'r' else show(v, 2, 0) if c == 'a' else str(int(v))

    def change(s, new, n):
        for k, row in new.items():
            if row[2] is not None and row[2] >= 900: raise Fail(-545, '23514')
        s.t = new; s.rows = n
        if n == 0: raise Fail(100, '02000')


class Prog(cobsql.Prog):
    def __init__(s, seed):
        import random
        s.r = r = random.Random(seed); s.std = r.choice([2002, 2014, 2023])
        s.ca = r.random() < .4; s.vars, s.inds, s.curs, s.quals = [], ['i%d' % i for i in range(4)], [], {}
        us = ['', '', 'comp', 'comp-3', 'binary', 'sign leading separate', 'packed-decimal', 'sign trailing']
        V = cobsql.Var
        for i, (lo, hi) in enumerate([(1, 1), (2, 4), (4, 9), (9, 18), (3, 3), (5, 9), (9, 18), (12, 25)]):
            n = r.randint(lo, hi); u = r.choice(us)
            s.vars.append(V('n%d' % i, 'n', n, 0 if i < 4 else r.randint(1, min(n, 4)), r.random() < .6 or 'sign' in u, u))
        for i in range(3): s.vars.append(V('x%d' % i, 'x', r.choice([1, 3, 8, 20, 30])))
        for i in range(2): s.vars.append(V('v%d' % i, 'v', r.choice([2, 8, 24])))
        s.vars += [V('u0', 'u', r.choice([2, 5, 20])), V('f0', 'f', usage='comp-2'), V('f1', 'f', usage='comp-1')]
        s.by = {v.name: v for v in s.vars}; s.n = 0
        s.stmts = [s.statement() for _ in range(r.randint(10, 30))]

    def statement(s):
        r = s.r
        return r.choices([s.move, s.insert, s.update, s.delete, s.select, s.cursor, s.end, s.wrong, s.descr], [5, 6, 3, 1, 6, 4, 2, 1, 1.5])[0]()

    def val(s, c, ins):
        """a value for column c: its SQL, and a function that gives it"""
        r = s.r; x = r.random()
        if x < .1 and c != 'k': return 'null', lambda m: None
        if x < .7 or c == 'r':
            v = r.choice([v for v in s.vars if v.kind in ('xvu' if c in 'sc' else 'nnf')]); i = r.choice(s.inds) if r.random() < .15 else None
            ins.append((v.name, i))
            def get(m):
                if i and m.ind[i] < 0: return None
                return m.vars[v.name].bind() if c in 'sc' else m.vars[v.name].v
            return '?', get
        if c in 'sc': t = r.choice(NOTES[:-4]); return "'%s'" % t, lambda m: t.replace("''", "'")
        n = r.randint(1, 25) if c == 'k' else r.choice([0, 5, 40, 901])
        return str(n), lambda m: Fr(n)

    def cond(s, ins):
        """a condition on a row, as SQL and as a function"""
        r = s.r; x = r.random()
        if x < .25: return '', lambda m, row: True
        if x < .3: c = r.choice('absc'); return ' where %s is null' % c, lambda m, row: row[COLS.index(c)] is None
        c = r.choice('kkkabbr' if x < .85 else 'sc'); ins2 = []
        while True:                              # 901 and NULL say nothing here
            q, get = s.val(c, ins2)
            if q != 'null': break
        ins += ins2; op = r.choice(['=', '<', '>', '<=', '>=', '<>'])
        def f(m, row):
            a, b = row[COLS.index(c)], get(m)
            if a is None or b is None: return False
            if c == 'c': a, b = a.rstrip(' '), b.rstrip(' ')
            if c == 'r': b = Fr(float(b))
            if c in 'sc': a, b = a.encode(), b.encode()
            return {'=': a == b, '<': a < b, '>': a > b, '<=': a <= b, '>=': a >= b, '<>': a != b}[op]
        return ' where %s %s ?' % (c, op) if q == '?' else ' where %s %s %s' % (c, op, q), f

    def change(s, sql, ins, do):
        if s.r.random() < .25: return s.finish(s.dynamic(sql, ins) + s.STATUS, do)
        return s.sql(s.fill(sql, ins), do)

    def insert(s):
        ins = []; vs = [s.val(c, ins) for c in COLS]
        def do(m):
            k = vs[0][1](m); k = k if k is None else m.fit('k', k)
            row = [k] + [m.fit(c, g(m)) for c, (_, g) in zip(COLS[1:], vs[1:])]
            m.fit('k', k)                       # NULL is refused after every value has its type
            t = dict(m.t); dup = row[0] in t
            if row[2] is not None and row[2] >= 900: raise Fail(-545, '23514')
            if dup: raise Fail(-803, '23505')
            t[row[0]] = row; m.change(t, 1)
        return s.change('insert into t values (%s)' % ', '.join(q for q, _ in vs), ins, do)

    def update(s):
        ins = []; cs = s.r.sample(COLS[1:], s.r.randint(1, 3)); vs = [s.val(c, ins) for c in cs]; w, f = s.cond(ins)
        def do(m):
            t = {}; n = 0
            new = [m.fit(c, g(m)) for c, (_, g) in zip(cs, vs)]      # the server does this once, row or no row
            for k in m.t:
                row = list(m.t[k])
                if f(m, row):
                    n += 1
                    for c, x in zip(cs, new): row[COLS.index(c)] = x
                t[k] = row
            m.change(t, n)
        return s.change('update t set %s%s' % (', '.join('%s = %s' % (c, q) for c, (q, _) in zip(cs, vs)), w), ins, do)

    def delete(s):
        ins = []; w, f = s.cond(ins)
        def do(m): t = {k: x for k, x in m.t.items() if not f(m, x)}; m.change(t, len(m.t) - len(t))
        return s.change('delete from t' + w, ins, do)

    KINDS = {'k': 'nnnx', 'a': 'nnnx', 'b': 'nnnx', 's': 'xxvu', 'c': 'xxvu', 'r': 'fn'}

    def query(s, ins):
        cs = [s.r.choice(COLS) for _ in range(s.r.randint(1, 4))]; w, f = s.cond(ins)
        return cs, w, lambda m: [[m.text(c, m.t[k][COLS.index(c)]) for c in cs] for k in sorted(m.t) if f(m, m.t[k])]

    def select(s):
        ins = []; cs, w, rows = s.query(ins); outs = s.outs([(c, s.KINDS[c]) for c in cs])
        if s.r.random() < .5: w, rows0 = w + ' order by k limit 1', rows; rows = lambda m: rows0(m)[:1]
        else: w += ' order by k'
        def do(m):
            q = rows(m)
            if not q: raise Fail(100, '02000')
            m.rows = 1; m.store(q[0], outs)
            if len(q) > 1: raise Fail(-811, '21000')
        if s.r.random() < .25: return s.finish(s.dynamic('select %s from t%s' % (', '.join(cs), w), ins, outs) + s.STATUS, do, outs)
        return s.sql('select %s into %s from t%s' % (', '.join(cs), ', '.join(s.ref(*o) for o in outs), s.fill(w, ins)), do, outs)

    def cursor(s):
        """opened, some rows fetched with changes between, closed"""
        n = len(s.curs); name = 'c%d' % n; ins = []; cs, w, rows = s.query(ins)
        s.curs.append((name, 'select %s from t%s order by k' % (', '.join(cs), w), ins, len(cs), False))
        outs = s.outs([(c, s.KINDS[c]) for c in cs])
        src = s.exe('open ' + name) + ['move 0 to cnt', 'perform until sqlcode not = 0'] + ['    ' + l for l in s.exe('fetch %s into %s' % (name, ', '.join(s.ref(*q) for q in outs)))] + [
            '    if sqlcode = 0 add 1 to cnt end-if', 'end-perform', 'display "rows " cnt']
        def do(m):
            m.cnt = 0; q = rows(m)
            for x in q: m.state = '00000'; m.rows = 1; m.store(x, outs); m.cnt += 1
            m.rows = 0; raise Fail(100, '02000')
        op = s.finish(src + s.STATUS + ['exec sql close %s end-exec' % name], do, outs)
        return Op(op.src, lambda m: (lambda a: ['rows %05d' % m.cnt] + a)(op.do(m)))

    def end(s):
        what = s.r.choice(['commit', 'commit', 'rollback'])
        def do(m):
            if what == 'commit': m.saved = m.t
            else: m.t = m.saved
        return s.sql(what, do)

    def wrong(s):
        r = s.r; q, code, state = r.choice([('select k into :n0 from nosuch', -204, '42P01'), ('update t set nosuch = 1', -204, '42703'), ('insert into t (k) values (1 / 0)', -302, '22012'),
                                            ('insert into t (k) values (null)', -407, '23502'), ("insert into t (k, s) values (77, 'much too long for its column')", -302, '22001')])
        def do(m): raise Fail(code, state)
        return s.sql(q, do)

    def descr(s):
        """a query through descriptors, in and out"""
        r = s.r; ins = []; cs, w, rows = s.query(ins); ex = lambda t: 'exec sql %s end-exec' % t
        byd = bool(ins) and all(s.by[v].kind != 'v' for v, _ in ins)
        src = ['move "select %s from t%s order by k limit 1" to txt' % (', '.join(cs), w), ex("allocate descriptor 'o'"), ex('prepare pd from :txt')]
        using = ' using ' + ', '.join(s.ref(*i) for i in ins) if ins else ''
        if byd:
            src += [ex("allocate descriptor 'i'"), ex("set descriptor 'i' count = %d" % len(ins))]
            for j, (v, i) in enumerate(ins):
                k = s.by[v].kind
                src.append(ex("set descriptor 'i' value %d type = %d, %sdata = :%s%s" % (j + 1, 3 if k == 'n' else 8 if k == 'f' else 12, 'length = 200, ' if k in 'xu' else '', v, ', indicator = :' + i if i else '')))
            using = " using sql descriptor 'i'"
        outs = s.outs([(c, s.KINDS[c].replace('v', '')) for c in cs])
        src += s.exe("execute pd into sql descriptor 'o'%s" % using) + s.STATUS + ['if sqlcode = 0']
        for j, (v, _) in enumerate(outs): src += ['    ' + x for x in [ex("get descriptor 'o' value %d :di = indicator, :%s = data" % (j + 1, v)), 'display di " " sqlcode " " sqlstate'] + s.by[v].out()[0]]
        src += ['end-if', ex("deallocate descriptor 'o'")] + ([ex("deallocate descriptor 'i'")] if byd else [])
        def do(m):
            row = []
            def go():
                q = rows(m)
                if not q: raise Fail(100, '02000')
                m.rows = 1; row.extend(q[0])
            m.run(go); A = [m.status()]
            if m.code == 0:
                for x, (v, _) in zip(row, outs):
                    m.run(lambda: None if x is None else m.store([x], [(v, None)]))
                    A += ['%s %s' % ('-0001' if x is None else '+0000', ' '.join(m.status().split()[:2])), m.vars[v].out()[1]]
            return A
        return Op(src, do)

    def answer(s, ops=None):
        m = Model(s); out = []
        for i, o in enumerate(s.stmts if ops is None else ops): out.append('%d' % i); out += o.do(m)
        return [x.rstrip() for x in out]

    def source(s, ops=None):
        L = ['identification division.', 'program-id. p.', 'data division.', 'working-storage section.']
        for v in s.vars:
            if v.kind == 'v': L += ['01 %s.' % v.name, '   49 %s-l pic s9(4) comp.' % v.name, '   49 %s-t pic x(%d).' % (v.name, v.n)]
            else: L.append('01 %s %s.' % (v.name, v.pic()))
        L += ['01 %s pic s9(4) comp.' % i for i in s.inds] + ['01 txt pic x(900).', '01 cnt pic 9(5).', '01 w-ed pic -(18)9.9(4).', '01 di pic s9(4) comp.']
        L += ['exec sql include sqlca end-exec.'] if s.ca else ['01 sqlcode pic s9(9) comp-5.', '01 sqlstate pic x(5).']
        L += ['procedure division.', 'main-1.', '    initialize ' + ' '.join([v.name for v in s.vars] + s.inds)]
        L += ['    exec sql %s end-exec' % d for d in ['drop table if exists t', 'create table t (k integer primary key, a decimal(9,2), b integer check (b < 900), s varchar(20) collate "C", c char(8) collate "C", r double precision)', 'commit']]
        L += ['    exec sql declare %s cursor for %s end-exec' % (c[0], s.fill(c[1], c[2])) for c in s.curs]
        for i, o in enumerate(s.stmts if ops is None else ops): L.append('    display "%d"' % i); L += ['    ' + x if not x[0] == 'w' or not x.endswith('.') else x for x in o.src]
        return '\n'.join(L + ['    stop run.']) + '\n'


Op = cobsql.Op
DBS = queue.Queue()
ours = cobsql.run_ours


def run_ours(p, d, emu, ops=None):
    db = DBS.get()
    try: return ours(p, d, emu, ops, dict(os.environ, COB_SQL_BACKEND='postgres', PGDATABASE=db))
    finally: DBS.put(db)


if __name__ == '__main__':
    if 'show' not in sys.argv and 'PGPORT' not in os.environ: sys.exit('cobpg.py: no server (PGPORT is not set): ' + __doc__.split('one to a job.')[1])
    for i in range(int(os.environ.get('PGFUZZ_DBS', '8'))): DBS.put('f%d' % i)
    cobsql.Prog = Prog; cobsql.run_ours = run_ours
    sys.exit(cobsql.main('cobpg'))
