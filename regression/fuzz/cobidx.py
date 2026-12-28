#!/usr/bin/env python3
"""cobidx.py -- random subscripts and indexes for cobol/'s s32-cobc, on a model.

A program has tables with index-names, index data items and a few integers, all
of them small enough to subscript one another, and statements whose receivers
change what the other operands stand for: SET with several receivers, MOVE and
the arithmetic verbs (MOVE T (A) TO A T (A)), SEARCH with VARYING and SEARCH
ALL, PERFORM VARYING, INSPECT, STRING and UNSTRING.  The model identifies each
operand when the 2023 text says (14.6.4, and each statement's own rules), and
the whole storage is compared after every statement.

    cobidx.py run [-n N] [-s FIRST] [-j JOBS] [--emu E]
    cobidx.py show SEED
    cobidx.py reduce SEED
"""
import copy, random, sys
import cobsql
from cobsql import Op, Skip

INTS = ['a', 'b', 'c', 'e']
#        name: (occurrences, index-names)
TABS = {'n': ((6,), ('i1', 'i2', 'i3')), 'm': ((3, 4), ('r1', 'r2', 'c1', 'c2')), 'k': ((7,), ('k1', 'k2')), 'w': ((7,), ('k1', 'k2')),
        'x': ((8,), ('x1',)), 'q': ((5,), ('q1',))}
IXS = ['i1', 'i2', 'i3', 'r1', 'r2', 'c1', 'c2', 'k1', 'k2', 'x1', 'q1']
OCC = dict(i1=6, i2=6, i3=6, r1=3, r2=3, c1=4, c2=4, k1=7, k2=7, x1=8, q1=5)


class R:
    """a reference: its text, and loc(st), which identifies it"""
    def __init__(s, src, loc): s.src, s.loc = src, loc


def rd(st, l):
    if l[1] is None: v = st[l[0]]
    else:
        v = st[l[0]]
        for i in l[1]: v = v[i - 1]
    return v


def wr(st, l, v):
    if l[0] in INTS or l[0] in ('n', 'm', 'w'):
        if not 0 <= v <= 99: raise Skip
    if l[0] in IXS and not 0 <= v <= 20: raise Skip
    if l[1] is None: st[l[0]] = v; return
    t = st[l[0]]
    for i in l[1][:-1]: t = t[i - 1]
    t[l[1][-1] - 1] = v


class Prog:
    def __init__(s, seed):
        s.r = r = random.Random(seed)
        s.std = r.choice([85, 2002, 2014, 2023])
        us = ['', '', 'comp', 'comp-3', 'binary', 'sign leading separate', 'sign trailing separate', 'comp-5']
        s.usage = {v: r.choice(us) for v in INTS + ['n', 'm', 'w']}
        ks = sorted(r.sample(range(1, 40), 7), reverse=r.random() < .3)
        s.desc = ks[0] > ks[1]
        s.init = {v: r.randint(1, 4) for v in INTS}
        s.init.update({v: 1 for v in IXS}); s.init.update(d1=1, d2=1, q=[1] * 5)
        s.init.update(n=[r.randint(1, 6) for _ in range(6)], m=[[r.randint(1, 4) for _ in range(4)] for _ in range(3)], k=ks, w=[r.randint(1, 5) for _ in range(7)],
                      x=[r.choice('abc,') for _ in range(8)])
        st = copy.deepcopy(s.init); s.stmts = []
        kinds = [s.set_to, s.set_by, s.move, s.arith, s.compute, s.divide, s.search, s.search_all, s.vary, s.inspect, s.unstring, s.string, s.compare]
        while len(s.stmts) < 22:
            o = r.choices(kinds, [6, 3, 4, 4, 2, 2, 3, 2, 2, 2, 2, 1, 2])[0]()
            t = copy.deepcopy(st)
            try: o.do(t)
            except Skip: continue
            st = t; s.stmts.append(o)

    # ---- references

    def sub(s, table, dim, deep=0):
        """a subscript: its text and its value"""
        r = s.r; ixs = [i for i in TABS[table][1] if OCC[i] == TABS[table][0][dim]]; x = r.random(); top = TABS[table][0][dim]
        if x < .15: v = r.randint(1, top); return str(v), lambda st: v
        sign, k = r.choice('+-'), r.randint(1, 2)
        rel = r.random() < .25
        if x < .6: name = r.choice(ixs)
        elif s.std > 85 and deep < 2 and x < .72:
            t = s.num(deep + 1); f = t.loc
            return t.src, lambda st: rd(st, f(st))
        elif s.std > 85 and x < .77:
            a, b = r.choice(INTS), r.choice(INTS)
            return '%s %s %s' % (a, sign, b), lambda st: st[a] + (st[b] if sign == '+' else -st[b])
        else: name = r.choice(INTS)
        if rel: return '%s %s %d' % (name, sign, k), lambda st: st[name] + (k if sign == '+' else -k)
        return name, lambda st: st[name]

    def elem(s, table, deep=0):
        dims = TABS[table][0]; subs = [s.sub(table, d, deep) for d in range(len(dims))]
        def loc(st):
            v = tuple(f(st) for _, f in subs)
            if any(not 1 <= i <= n for i, n in zip(v, dims)): raise Skip
            return table, v
        return R('%s (%s)' % (table, s.r.choice([', ', ' ']).join(t for t, _ in subs) if not any(' ' in t for t, _ in subs) else ', '.join(t for t, _ in subs)), loc)

    def name(s, n): return R(n, lambda st: (n, None))
    def num(s, deep=0):
        r = s.r
        return s.name(r.choice(INTS)) if r.random() < .35 else s.elem(r.choice('nnmw'), deep)
    def lit(s): v = s.r.randint(1, 5); return str(v), lambda st: v
    def val(s):
        """a numeric operand: its text, its value"""
        if s.r.random() < .2: return s.lit()
        t = s.num(); return t.src, lambda st: rd(st, t.loc(st))
    def nums(s, lo=1, hi=3): return [s.num() for _ in range(s.r.randint(lo, hi))]
    def ix(s): return s.name(s.r.choice(IXS))

    # ---- statements

    def set_to(s):
        r = s.r; x = r.random()
        if x < .45:
            to = [s.ix() for _ in range(r.randint(1, 4))]
            if s.std > 85 and r.random() < .4:
                (a, f), (b, g) = s.val(), s.val(); o = r.choice('+-*'); src = '%s %s %s' % (a, o, b)
                val = lambda st: eval('p %s q' % o, dict(p=f(st), q=g(st)))
            else: src, val = s.val()
        else:
            if x < .8: f = s.ix(); to = [r.choice([s.ix, s.num, s.ixd])() for _ in range(r.randint(1, 4))]
            else: f = s.ixd(); to = [r.choice([s.ix, s.ixd])() for _ in range(r.randint(1, 3))]
            src, val = f.src, lambda st: rd(st, f.loc(st))
        def do(st):
            v = val(st)
            for t in to: wr(st, t.loc(st), v)
        return Op(['set %s to %s' % (' '.join(t.src for t in to), src)], do)

    def ixd(s): return s.name(s.r.choice(['d1', 'd2'])) if s.r.random() < .5 else s.elem('q')

    def set_by(s):
        r = s.r; to = [s.ix() for _ in range(r.randint(1, 4))]; src, val = s.val(); up = r.random() < .5
        def do(st):
            v = val(st)
            for t in to: l = t.loc(st); wr(st, l, rd(st, l) + (v if up else -v))
        return Op(['set %s %s by %s' % (' '.join(t.src for t in to), 'up' if up else 'down', src)], do)

    def move(s):
        src, val = s.val(); to = s.nums(1, 4)
        def do(st):
            v = val(st)
            for t in to: wr(st, t.loc(st), v)
        return Op(['move %s to %s' % (src, s.join(to))], do)

    def join(s, refs): return s.r.choice([' ', ', ']).join(t.src for t in refs)

    def arith(s):
        r = s.r; fs = [s.val() for _ in range(r.randint(1, 3))]; to = s.nums(1, 3); verb = r.choice(['add', 'subtract', 'multiply'])
        if verb == 'multiply': fs = fs[:1]
        giving = r.random() < .4; by = s.val()
        op = {'add': lambda o, v: o + v, 'subtract': lambda o, v: o - v, 'multiply': lambda o, v: o * v}[verb]
        def do(st):
            vs = [f(st) for _, f in fs]; v = sum(vs) if verb != 'multiply' else vs[0]
            if giving:
                w = op(by[1](st), v)
                for t in to: wr(st, t.loc(st), w)
            else:
                for t in to: l = t.loc(st); wr(st, l, op(rd(st, l), v))
        link = {'add': 'to', 'subtract': 'from', 'multiply': 'by'}[verb]
        return Op(['%s %s %s %s' % (verb, ', '.join(f[0] for f in fs), link, by[0] + ' giving ' + s.join(to) if giving else s.join(to))], do)

    def compute(s):
        r = s.r; (a, f), (b, g), (c, h) = s.val(), s.val(), s.val(); o, u = r.choice('+-*'), r.choice('+-*'); to = s.nums(1, 3)
        def do(st):
            v = eval('(p %s q) %s w' % (o, u), dict(p=f(st), q=g(st), w=h(st)))
            for t in to: wr(st, t.loc(st), v)
        return Op(['compute %s = (%s %s %s) %s %s' % (' '.join(t.src for t in to), a, o, b, u, c)], do)

    def divide(s):
        r = s.r; (a, f), (b, g) = s.val(), s.val()
        if r.random() < .5:
            to = s.nums(1, 3)
            def do(st):
                v = f(st)
                if not v: raise Skip
                for t in to: l = t.loc(st); wr(st, l, rd(st, l) // v)
            return Op(['divide %s into %s' % (a, s.join(to))], do)
        q, m = s.num(), s.num()
        def do(st):
            v, w = f(st), g(st)
            if not w: raise Skip
            wr(st, q.loc(st), v // w); wr(st, m.loc(st), v % w)          # (the remainder's item identified after the quotient is stored)
        return Op(['divide %s by %s giving %s remainder %s' % (a, b, q.src, m.src)], do)

    def cond(s, table, ix):
        """a condition on the element the index is at"""
        r = s.r; y = r.random(); o = r.choice(['=', '=', '>', '<', 'not ='])
        f = {'=': lambda p, q: p == q, '>': lambda p, q: p > q, '<': lambda p, q: p < q, 'not =': lambda p, q: p != q}[o]
        if y < .15: v = r.randint(1, 8); return '%s %s %d' % (ix, o, v), lambda st: f(st[ix], v)
        if table == 'x': v = r.choice('abc,z'); return "x (%s) %s '%s'" % (ix, o, v), lambda st: f(st['x'][st[ix] - 1], v)
        b, g = s.val(); r1 = 'r1' if table == 'm' else None
        if table == 'm':
            def left(st):
                if not 1 <= st['r1'] <= 3: raise Skip
                return st['m'][st['r1'] - 1][st[ix] - 1]
            return 'm (r1, %s) %s %s' % (ix, o, b), lambda st: f(left(st), g(st))
        return '%s (%s) %s %s' % (table, ix, o, b), lambda st: f(st[table][st[ix] - 1], g(st))

    def search(s):
        r = s.r; table = r.choice('nnmkwx'); what = 'kw' if table in 'kw' else table
        first = 'c1' if table == 'm' else TABS[table][1][0]; own = [i for i in TABS[table][1] if OCC[i] == OCC[first]]
        x = r.random(); ix, vary, vs = first, None, ''
        if x < .35: ix = r.choice(own); vs = ' varying ' + ix
        elif x < .5: vary = s.name(r.choice([i for i in IXS if i not in TABS[table][1]]))
        elif x < .7: vary = s.num()
        elif x < .8: vary = s.name(r.choice(['d1', 'd2']))
        if vary: vs = ' varying ' + vary.src
        whens = [(s.cond(table, ix), s.num(), r.randint(1, 6)) for _ in range(r.randint(1, 3))]
        head = 'kwe' if table in 'kw' else 'mc' if table == 'm' else table
        src = ['search %s%s' % (head, vs), '    at end display "none" set %s to 1' % ix] + ['    when %s move %d to %s' % (c[0], v, t.src) for c, t, v in whens] + ['end-search']
        def do(st):
            l = vary and vary.loc(st); out = []; first = True
            while True:
                if not 1 <= st[ix] <= OCC[ix]:
                    st[ix] = 1; out.append('none')
                    if vary and not first: raise Skip                    # what it holds then is not said
                    return out
                for c, t, v in whens:
                    if c[1](st): wr(st, t.loc(st), v); return out
                st[ix] += 1; first = False
                if vary:
                    if vary.loc(st) != l: raise Skip                     # it subscripts itself, or the search index does
                    wr(st, l, rd(st, l) + 1)
        return Op(src, do)

    def search_all(s):
        r = s.r; b, g = s.val(); more = r.random() < .3; t = s.num(); v = r.randint(1, 6)
        lit = r.choice(s.init['k'])
        if r.random() < .5: b, g = str(lit), lambda st: lit
        if 'k1' in b: b, g = str(lit), lambda st: lit
        src = ['search all kwe', '    at end display "none" set k1 to 1', '    when k (k1) = %s move %d to %s' % (b, v, t.src), 'end-search']
        def do(st):
            x = g(st)
            if x not in st['k']: st['k1'] = 1; return ['none']
            st['k1'] = st['k'].index(x) + 1; wr(st, t.loc(st), v)
        return Op(src, do)

    def vary(s):
        r = s.r; two = s.std > 85 and r.random() < .3
        def one():
            v = s.r.choice([s.ix, s.ix, lambda: s.name(r.choice(INTS))])(); f = s.val() if r.random() < .5 else (lambda i: (i, lambda st: st[i]))(r.choice(IXS))
            by = r.randint(1, 2); lim = r.randint(3, 9)
            return v, f, by, lim
        vs = [one() for _ in range(1 + two)]
        if two and vs[0][0].src == vs[1][0].src: vs = vs[:1]
        t, (a, g) = s.num(), s.val()
        src = 'perform varying ' + ' after '.join('%s from %s by %d until %s > %d' % (v.src, f[0], by, v.src, lim) for v, f, by, lim in vs)
        def do(st):
            n = 0
            for v, f, by, lim in vs: wr(st, v.loc(st), f[1](st))
            def body():
                nonlocal n; n += 1
                if n > 60: raise Skip
                x = g(st); l = t.loc(st); wr(st, l, rd(st, l) + x)
            while not st[vs[0][0].src] > vs[0][3]:
                if len(vs) == 1: body()
                else:
                    while not st[vs[1][0].src] > vs[1][3]: body(); wr(st, (vs[1][0].src, None), st[vs[1][0].src] + vs[1][2])
                w = vs[0][0].src; wr(st, (w, None), st[w] + vs[0][2])
                if len(vs) > 1: wr(st, (vs[1][0].src, None), vs[1][1][1](st))
        return Op([src, '    add %s to %s' % (a, t.src), 'end-perform'], do)

    def inspect(s):
        r = s.r; cs = [(s.num(), r.choice(['a', 'b', 'c', ',', 'z']), r.choice(['a', 'b', 'c', 'z'])) for _ in range(r.randint(1, 3))]
        src = 'inspect xg tallying ' + ' '.join("%s for all '%s' '%s'" % (t.src, p, q) for t, p, q in cs)
        def do(st):
            ls = [t.loc(st) for t, _, _ in cs]
            for ch in st['x']:
                for l, (t, p, q) in zip(ls, cs):
                    if ch in (p, q): wr(st, l, rd(st, l) + 1); break
        return Op([src], do)

    def unstring(s):
        r = s.r; text = ','.join(str(r.randint(1, 6)) for _ in range(r.randint(1, 5))); text += ',' * (r.random() < .2)
        disp = [v for v in ['a', 'b', 'c', 'e', 'n', 'm', 'w'] if s.usage[v][:4] in ('', 'sign')]       # (a receiver is USAGE DISPLAY)
        if not disp: return s.compare()
        def rcv(): v = r.choice(disp); return s.name(v) if v in INTS else s.elem(v)
        into = [(rcv(), s.num() if r.random() < .3 else None) for _ in range(r.randint(1, 4))]; tl = s.num() if r.random() < .4 else None; pt = s.num() if r.random() < .4 else None
        src = ["move '%s' to t%d" % (text, len(text)), "unstring t%d delimited by ',' into %s%s%s" % (len(text), ' '.join(t.src + (' count in ' + c.src if c else '') for t, c in into),
               ' with pointer ' + pt.src if pt else '', ' tallying in ' + tl.src if tl else ''), '    on overflow display "over"', 'end-unstring']
        def do(st):
            ls = [(t.loc(st), c and c.loc(st)) for t, c in into]; lt, lp = tl and tl.loc(st), pt and pt.loc(st)
            all_ = [l for p in ls for l in p if l] + [l for l in (lt, lp) if l]
            if len(set(all_)) != len(all_): raise Skip                   # one item in two places: undefined
            p = rd(st, lp) if pt else 1
            if not 1 <= p <= len(text): return ['over']
            for l, c in ls:
                if p > len(text): break
                e = text.find(',', p - 1); e = len(text) if e < 0 else e
                f = text[p - 1:e]
                if not f: raise Skip
                wr(st, l, int(f)); p = e + 2
                if c: wr(st, c, len(f))
                if lt: wr(st, lt, rd(st, lt) + 1)
                if lp: wr(st, lp, min(p, len(text) + 1))
            if p <= len(text): return ['over']
        return Op(src, do)

    def string(s):
        r = s.r; pt = s.num(); es = ["'%s'" % r.choice(['a', 'bc', ',']) for _ in range(r.randint(1, 3))]
        src = ['string %s delimited by size into xg with pointer %s' % (' '.join(es), pt.src), '    on overflow display "over"', 'end-string']
        def do(st):
            lp = pt.loc(st); p = rd(st, lp)
            for l in es:
                for ch in l.strip("'"):
                    if not 1 <= p <= 8: return ['over']
                    st['x'][p - 1] = ch; p += 1; wr(st, lp, p)
        return Op(src, do)

    def compare(s):
        r = s.r; o = r.choice(['=', '>', '<', '>=', 'not =']); i = r.choice(IXS); y = r.random()
        if y < .3: j = r.choice(IXS); b, g = j, lambda st: st[j]
        else: b, g = s.val()
        l, rr = (i, lambda st: st[i]), (b, g)
        if r.random() < .3: l, rr = rr, l
        f = {'=': lambda p, q: p == q, '>': lambda p, q: p > q, '<': lambda p, q: p < q, '>=': lambda p, q: p >= q, 'not =': lambda p, q: p != q}[o]
        if l[0].isdigit(): l, rr = rr, l
        t, v = s.num(), r.randint(1, 5)
        def do(st):
            if f(l[1](st), rr[1](st)): wr(st, t.loc(st), v); return ['yes']
            return ['no']
        return Op(['if %s %s %s display "yes" move %d to %s else display "no" end-if' % (l[0], o, rr[0], v, t.src)], do)

    # ---- the program

    def about(s, body): return ['usage %s' % ', '.join('%s %s' % x for x in s.usage.items() if x[1])]

    @staticmethod
    def dump(st):
        two = lambda v: '%02d' % v
        return '%s|%s|%s|%s|%s|%s|%s' % (''.join(two(st[v]) for v in INTS), ''.join(two(st[v]) for v in IXS + ['d1', 'd2']), ''.join(map(two, st['n'])),
                                        ''.join(two(v) for row in st['m'] for v in row), ''.join(map(two, st['w'])), ''.join(st['x']), ''.join(map(two, st['q'])))

    def answer(s, ops=None):
        st = copy.deepcopy(s.init); out = []
        for i, o in enumerate(s.stmts if ops is None else ops): out += o.do(st) or []; out.append('%02d %s' % (i, s.dump(st)))
        return out

    def source(s, ops=None):
        pic = lambda v: 'pic %s99 %s' % ('s' if 'sign' in s.usage[v] else '', s.usage[v])
        L = ['identification division.', 'program-id. p.', 'data division.', 'working-storage section.']
        L += ['01 %s %s.' % (v, pic(v)) for v in INTS] + ['01 t%d pic x(%d).' % (i, i) for i in range(1, 11)]
        L += ['01 ng. 05 n %s occurs 6 indexed by i1 i2 i3.' % pic('n'), '01 mg. 05 mr occurs 3 indexed by r1 r2. 10 mc occurs 4 indexed by c1 c2. 15 m %s.' % pic('m'),
              '01 kg. 05 kwe occurs 7 %s key is k indexed by k1 k2. 10 k pic 99. 10 w %s.' % ('descending' if s.desc else 'ascending', pic('w')), '01 xg. 05 x pic x occurs 8 indexed by x1.',
              '01 qg. 05 q usage index occurs 5 indexed by q1.', '01 d1 usage index.', '01 d2 usage index.', '01 z pic 99.', '01 y pic 99.', '01 z2 pic 99.', '01 hold usage index.',
              'procedure division.', 'main-1.']
        L += ['    move %d to %s' % (s.init[v], v) for v in INTS] + ['    move %d to n (%d)' % (v, i + 1) for i, v in enumerate(s.init['n'])]
        L += ['    move %d to m (%d %d)' % (v, i + 1, j + 1) for i, row in enumerate(s.init['m']) for j, v in enumerate(row)]
        L += ['    move %d to k (%d) move %d to w (%d)' % (v, i + 1, s.init['w'][i], i + 1) for i, v in enumerate(s.init['k'])] + ["    move '%s' to xg" % ''.join(s.init['x'])]
        L += ['    set %s to 1' % ' '.join(IXS), '    set d1 d2 to i1'] + ['    set q (%d) to i1' % i for i in range(1, 6)]
        for i, o in enumerate(s.stmts if ops is None else ops): L += ['    ' + x for x in o.src] + ['    display "%02d " no advancing' % i, '    perform dump']
        L += ['    stop run.', 'dump.']
        show = lambda e: '    move %s to z display z no advancing' % e
        shix = lambda e: '    set z to %s display z no advancing' % e
        shixd = lambda e: '    set k2 to %s set z to k2 display z no advancing' % e
        bar = ['    display "|" no advancing']
        L += [show(v) for v in INTS] + bar + [shix(v) for v in IXS] + ['    set hold to k2'] + [shixd(v) for v in ('d1', 'd2')] + ['    set k2 to hold'] + bar
        L += ['    perform varying y from 1 by 1 until y > 6', show('n (y)'), '    end-perform'] + bar
        L += ['    perform varying y from 1 by 1 until y > 3', '    perform varying z2 from 1 by 1 until z2 > 4', show('m (y z2)'), '    end-perform', '    end-perform'] + bar
        L += ['    perform varying y from 1 by 1 until y > 7', show('w (y)'), '    end-perform'] + bar + ['    display xg "|" no advancing']
        L += ['    perform varying y from 1 by 1 until y > 5', shixd('q (y)'), '    end-perform', '    set k2 to hold', '    display space.']
        return '\n'.join(L) + '\n'


cobsql.Prog = Prog
if __name__ == '__main__': sys.exit(cobsql.main('cobidx'))
