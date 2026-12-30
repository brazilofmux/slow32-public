#!/usr/bin/env python3
"""cobext.py -- random programs sharing EXTERNAL files (cobol ISSUES-189).

Two to four RECURSIVE programs that CALL one another over one relative file,
one of variable records and one with LINAGE, all EXTERNAL, so that any of them
opens, reads, writes or closes what another has open.  Each names a RELATIVE
KEY, FILE STATUS, ASSIGN, DEPENDING ON and LINAGE item of its own, in
WORKING-STORAGE or LOCAL-STORAGE, or one of an EXTERNAL record that others
name too.  Every statement shows the running program's items, held to a model:
the connector, its record and LINAGE-COUNTER are one, and the items a
statement uses are those of the program (and activation) executing it.

  cobext.py run [-n N] [-s FIRST] [-j J] [--emu E]
  cobext.py show SEED
  cobext.py reduce SEED [-o F]
"""
import sys, random
import cobsql

ITEMS = ['rk', 'rs', 'vs', 'ls', 'vn', 'vl', 'lp']
LOOP = 14                                       # the CALLs a run makes


class Op(tuple):                                # (the program's number, what it does, the statement's number)
    @property
    def src(s): return ['xp%d: %03d %s' % (s[0], s[2], ' '.join(map(str, s[1])))]


class Part:                                     # a program: where its items live, what they hold first, its statements
    def __init__(s, r, k):
        s.k, s.name = k, 'xp%d' % k
        s.where = {i: r.choice(['ws', 'ws', 'ls', 'ext']) for i in ITEMS}
        s.pic = {i: r.choice(['pic 9(4)', 'pic 9(4) comp-5', 'pic 9(4) comp', 'pic 9(4) comp-3']) for i in ('rk', 'vl', 'lp')}
        s.init = {'rk': r.randint(1, 6), 'rs': '--', 'vs': '--', 'ls': '--', 'vn': r.choice('ab') + '.dat', 'vl': r.randint(1, 8), 'lp': r.randint(2, 5)}


class Prog:
    def __init__(s, seed):
        r = s.r = random.Random(seed); s.std = r.choice([2002, 2014, 2023])
        s.parts = [Part(r, k) for k in range(r.randint(2, 4))]
        s.ext = {'rk': r.randint(1, 6), 'rs': '..', 'vs': '..', 'ls': '..', 'vn': 'c.dat', 'vl': r.randint(1, 8), 'lp': r.randint(2, 5)}
        s.extpic = {i: r.choice(['pic 9(4)', 'pic 9(4) comp-5', 'pic 9(4) comp-3']) for i in ('rk', 'vl', 'lp')}
        s.stmts = []
        for p in s.parts:
            for _ in range(r.randint(6, 12)): s.stmts.append(Op((p.k, s.op(p), len(s.stmts))))

    def answer(s, ops=None): return s.run(s.stmts if ops is None else ops)

    def about(s, body): return ['%s: %s' % (p.name, p.where) for p in s.parts]

    def op(s, p):
        r = s.r; x = r.random()
        if x < .25: return ('call', r.randrange(len(s.parts)))
        if x < .40: i = r.choice(['rk', 'rk', 'vl', 'vn', 'lp']); return ('set', i, r.choice('abc') + '.dat' if i == 'vn' else r.randint(*{'rk': (1, 6), 'vl': (1, 8), 'lp': (2, 5)}[i]))
        if x < .44: return ('back',)
        t = ''.join(r.choice('abcdefgh') for _ in range(8))
        f = r.choice('rrrvvl')
        if f == 'r': return ('r', r.choice(['read'] * 4 + ['next'] * 3 + ['write'] * 3 + ['rewrite', 'delete', 'start', 'open i-o', 'open i-o', 'open input', 'open output', 'close']), t)
        if f == 'v': return ('v', r.choice(['read'] * 3 + ['write'] * 3 + ['open input'] * 2 + ['open output'] * 2 + ['open extend', 'close', 'close']), t)
        return ('l', r.choice(['write'] * 4 + ['open output', 'open output', 'close']), t)

    # ---- the model
    def run(s, stmts):
        out = []; ext = dict(s.ext); disk = {'r': {}}; ws = {p.k: dict(p.init) for p in s.parts}; fuel = [LOOP]
        rel = {'mode': None, 'pos': None}; var = {'mode': None, 'name': None, 'pos': 0}; lin = {'mode': None, 'n': 0, 'c': 0}
        body = {p.k: [(o, n) for k, o, n in stmts if k == p.k] for p in s.parts}

        def act(k):
            p = s.parts[k]; ls = dict(p.init)
            box = {i: {'ws': ws[k], 'ls': ls, 'ext': ext}[p.where[i]] for i in ITEMS}
            def get(i): return box[i][i]
            def put(i, v): box[i][i] = v
            for o, n in body[k]:
                extra = ''
                if o[0] == 'back': out.append('%03d back' % n); return
                if o[0] == 'set': put(o[1], o[2])
                elif o[0] == 'call':
                    if fuel[0] > 0: fuel[0] -= 1; act(o[1])
                elif o[0] == 'r':
                    st, extra = s.rel(o, rel, disk, get, put); put('rs', st)
                elif o[0] == 'v':
                    st, extra = s.var(o, var, disk, get, put); put('vs', st)
                else:
                    st, extra = s.lin(o, lin, get); put('ls', st)
                out.append('%03d %s %04d %s %s %04d %s %s%s' % (n, get('rs'), get('rk'), get('vs'), get('vn'), get('vl'), get('ls'), '%04d' % lin['c'] if lin['mode'] else '-', extra))
        for p in s.parts: act(p.k)
        return out

    @staticmethod
    def rel(o, f, disk, get, put):
        v, t = o[1], o[2][:5]; d = disk['r']; m = f['mode']; k = get('rk')
        if v.startswith('open'):
            if m: return '41', ''
            f['mode'] = v[5:]; f['pos'] = 1
            if v == 'open output': d.clear()
            return '00', ''
        if v == 'close':
            if not m: return '42', ''
            f['mode'] = None; return '00', ''
        if v in ('read', 'next', 'start') and m not in ('input', 'i-o'): return '47', ''
        if v == 'read':
            if k not in d: f['pos'] = None; return '23', ''
            f['pos'] = k + 1; return '00', ' ' + d[k]
        if v == 'next':
            if f['pos'] is None: return '46', ''
            n = [q for q in sorted(d) if q >= f['pos']]
            if not n: f['pos'] = None; return '10', ''
            f['pos'] = n[0] + 1; put('rk', n[0]); return '00', ' ' + d[n[0]]
        if v == 'start':
            n = [q for q in sorted(d) if q >= k]
            f['pos'] = n[0] if n else None; return ('00' if n else '23'), ''
        if v == 'write':
            if m not in ('output', 'i-o'): return '48', ''
            if k in d: return '22', ''
            d[k] = t; return '00', ''
        if m != 'i-o': return '49', ''
        if k not in d: return '23', ''
        if v == 'rewrite': d[k] = t
        else: del d[k]
        return '00', ''

    @staticmethod
    def var(o, f, disk, get, put):
        v, t = o[1], o[2]; m = f['mode']
        if v.startswith('open'):
            if m: return '41', ''
            n = get('vn')
            if v == 'open output': disk[n] = []
            elif n not in disk: return '35', ''
            f.update(mode=v[5:], name=n, pos=0); return '00', ''
        if v == 'close':
            if not m: return '42', ''
            f['mode'] = None; return '00', ''
        if v == 'write':
            if m not in ('output', 'extend'): return '48', ''
            disk[f['name']].append(t[:get('vl')]); return '00', ''
        if m != 'input': return '47', ''
        if f['pos'] is None: return '46', ''
        d = disk[f['name']]
        if f['pos'] == len(d): f['pos'] = None; return '10', ''
        x = d[f['pos']]; f['pos'] += 1; put('vl', len(x)); return '00', ' ' + x

    @staticmethod
    def lin(o, f, get):
        if o[1] == 'open output':
            if f['mode']: return '41', ''
            f.update(mode='output', n=get('lp'), c=1); return '00', ''
        if o[1] == 'close':
            if not f['mode']: return '42', ''
            f['mode'] = None; return '00', ''
        if not f['mode']: return '48', ''
        f['c'] += 1
        if f['c'] <= f['n']: return '00', ''
        f['n'] = get('lp'); f['c'] = 1; return '00', ' eop'

    # ---- the text
    def source(s, only=None):
        return '\n'.join(sum((s.part(p, s.stmts if only is None else only) for p in s.parts), [])) + '\n'

    def part(s, p, stmts):
        nm = lambda i: ('e-' if p.where[i] == 'ext' else 'o-') + i
        def decl(i, q, v): return 'pic x(12)%s' % v if i == 'vn' else q[i] + v if i in q else 'pic xx' + v
        lit = lambda v: ' value %s' % (v if isinstance(v, int) else '"%s"' % v)
        L = ['identification division.', 'program-id. %s%s.' % (p.name, ' recursive'), 'environment division.', 'input-output section.', 'file-control.',
             '    select relf assign to "r.dat" organization relative access dynamic relative key %s file status %s.' % (nm('rk'), nm('rs')),
             '    select varf assign to %s file status %s.' % (nm('vn'), nm('vs')), '    select linf assign to "l.dat" file status %s.' % nm('ls'),
             'data division.', 'file section.', 'fd relf is external.', '01 rr pic x(5).', 'fd varf is external record varying 1 to 8 depending on %s.' % nm('vl'), '01 vr pic x(8).',
             'fd linf is external linage is %s lines.' % nm('lp'), '01 lr pic x(8).', 'working-storage section.', '01 xi is external.']
        L += ['   05 e-%s %s.' % (i, decl(i, s.extpic, '')) for i in ITEMS] + ['01 fuel pic 99 external.', '01 lopen pic 9 external.', '01 z pic 9(4).']
        L += ['01 o-%s %s.' % (i, decl(i, p.pic, lit(p.init[i]))) for i in ITEMS if p.where[i] == 'ws']
        L += ['local-storage section.'] + ['01 o-%s %s.' % (i, decl(i, p.pic, lit(p.init[i]))) for i in ITEMS if p.where[i] == 'ls']
        L += ['procedure division.', 'main-1.']
        if p.k == 0:
            L += ['    if e-rs = low-values', '        move %d to fuel move 0 to lopen' % LOOP]
            L += ['        move %s to e-%s' % (lit(s.ext[i])[7:], i) for i in ITEMS]
            L += ['        open output relf close relf', '        move %s to %s' % (lit(s.ext['rs'] if p.where['rs'] == 'ext' else p.init['rs'])[7:], nm('rs'))]
            L += ['        perform body-1 thru body-x'] + ['        call "%s"' % q.name for q in s.parts[1:]] + ['        stop run', '    end-if.']
        L += ['body-0.', '    perform body-1 thru body-x', '    goback.', 'body-1.']
        for k, o, n in stmts:
            if k == p.k: L += ['    ' + x for x in s.text(o, nm)] + ([] if o[0] == 'back' else ['    display "%03d " no advancing' % n, '    perform show', *s.tail(o, nm)])
            if k == p.k and o[0] == 'back': L += ['    display "%03d back"' % n, '    if z = z go to body-x end-if']
        L += ['    continue.', 'body-x.', '    exit.', 'show.', '    move %s to z display %s " " z " " no advancing' % (nm('rk'), nm('rs')),
              '    move %s to z display %s " " %s (1:5) " " z " " %s " " no advancing' % (nm('vl'), nm('vs'), nm('vn'), nm('ls')),
              '    if lopen = 1 move linage-counter to z display z no advancing else display "-" no advancing end-if.', 'end program %s.' % p.name]
        return L

    def text(s, o, nm):
        if o[0] == 'set': return ['move %s to %s' % (o[2] if isinstance(o[2], int) else '"%s"' % o[2], nm(o[1]))]
        if o[0] == 'call': return ['if fuel > 0 subtract 1 from fuel call "%s" end-if' % s.parts[o[1]].name]
        if o[0] == 'back': return []
        f, v, t = o
        if v.startswith('open') or v == 'close':
            w = ['%s %s' % (v, {'r': 'relf', 'v': 'varf', 'l': 'linf'}[f])]
            if f == 'l': w.append('if %s = "00" move %d to lopen end-if' % (nm('ls'), v != 'close'))
            return w
        if f == 'r': return {'read': ['read relf'], 'next': ['read relf next'], 'start': ['start relf key >= %s' % nm('rk')], 'delete': ['delete relf']}.get(v, ['%s rr from "%s"' % (v, t[:5])])
        if f == 'v': return ['read varf'] if v == 'read' else ['write vr from "%s"' % t]
        return ['move 0 to z', 'write lr from "%s" at eop move 1 to z end-write' % t, 'move z to return-code']

    def tail(s, o, nm):
        if o[0] == 'r' and o[1] in ('read', 'next'): return ['    if %s = "00" display " " rr else display space end-if' % nm('rs')]
        if o[0] == 'v' and o[1] == 'read': return ['    if %s = "00" display " " vr (1:%s) else display space end-if' % (nm('vs'), nm('vl'))]
        if o[0] == 'l' and o[1] == 'write': return ['    if return-code = 1 display " eop" else display space end-if', '    move 0 to return-code']
        return ['    display space']


cobsql.Prog = Prog
if __name__ == '__main__': sys.exit(cobsql.main('cobext'))
