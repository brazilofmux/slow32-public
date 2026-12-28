#!/usr/bin/env python3
"""cobexc.py -- random exception conditions through s32-cobc (cobol ISSUES-174).

Programs with declaratives for exception-names of all three levels, >>TURN
directives anywhere, and statements that raise conditions: RAISE, a division
by zero, a subscript or a reference modification out of range, a STRING that
overflows, a CALL whose program hands one back.  They stand in IFs, loops,
performed paragraphs and exception-checking PERFORMs (WHEN, OTHER, COMMON,
FINALLY, nested), and handlers end, RESUME AT NEXT STATEMENT, RESUME AT a
procedure or EXIT.  The model follows 14.6.13.1 and the PERFORM, USE, RESUME and
TURN rules of the 2023 text; what is compared is the trace: who ran, in what
order, the last exception's name and statement, and how the run ended.

  cobexc.py run [-n N] [-s FIRST] [-j J] [--emu E]
  cobexc.py show SEED
  cobexc.py reduce SEED [-o F]
"""
import sys, random
import cobfn


class Again(Exception): pass
class Fatal(Exception): pass
class ResumeAt(Exception): pass
class Resume(Exception): pass                   # RESUME AT NEXT STATEMENT, inside a handler
class ExitPara(Exception): pass
class End(Exception):                           # to the end of this exception-checking PERFORM
    def __init__(self, frame): self.frame = frame


CAT = {'ec-user-a': 'N', 'ec-user-b': 'N', 'ec-user-c1': 'N', 'ec-size-zero-divide': 'F', 'ec-size-overflow': 'F', 'ec-size-truncation': 'F',
       'ec-bound-ref-mod': 'F', 'ec-bound-subscript': 'F', 'ec-bound-set': 'N', 'ec-overflow-string': 'N', 'ec-overflow-unstring': 'N',
       'ec-range-search-index': 'N', 'ec-range-search-no-match': 'N', 'ec-argument-function': 'F', 'ec-data-conversion': 'N'}
NAMES = list(CAT)


def group(n): return '-'.join(n.split('-')[:2])


GROUPS = sorted({group(n) for n in NAMES})
SUBS = {'exs1': 'ec-user-a', 'exs2': 'ec-user-c1', 'exs3': 'ec-range-search-no-match', 'exs4': 'ec-size-overflow', 'exs5': None}


def covers(a, n): return a in (n, group(n), 'ec-all')
def rank(a, n): return 0 if a == n else 1 if a == group(n) else 2


class Prog:
    def __init__(self, seed):
        r = self.r = random.Random(seed)
        self.std = r.choice([2002, 2014, 2023, 2023, 2023])
        self.turn, self.mark = {}, 0
        self.top = []                           # directives ahead of the declaratives
        for _ in range(r.choice([0, 0, 1, 2])): self.top += self.turning()
        self.decls = []                         # [names, text, body]
        for k in range(r.randint(0, 5)):
            free = [n for n in NAMES + GROUPS + ['ec-all'] + GROUPS]
            names = sorted(set(r.sample(free, r.choice([1, 1, 1, 2]))))
            if any(covers(a, b) and a != b for a in names for b in names): names = names[:1]
            extra = None
            if self.decls and r.random() < .3:
                n = r.choice([n for n in NAMES if CAT[n] == 'N'])
                extra = (n, self.turn.get(n, 0))
            self.decls.append((names, extra, r.random() < .5))
        self.stmts, self.dead = [], False
        for k in range(r.randint(6, 14)):
            while True:
                try: s = self.statement(k + 1); break
                except Again: pass
            self.stmts.append(s)
        self.answer = []
        for s in self.stmts:
            self.answer += s[1]
            if s[2]: break

    # -- directives and names

    def turning(self):
        r = self.r
        names = r.sample(NAMES + GROUPS, r.choice([1, 2, 3])) if r.random() < .75 else ['ec-all']
        names = [n for n in names if not any(m != n and covers(m, n) for m in names)]
        on = r.choice([1, 1, 2, 2, 0]) if self.turn else r.choice([1, 2])
        for a in names:
            for n in NAMES:
                if covers(a, n): self.turn[n] = on
        return ['>>TURN %s CHECKING %s' % (' '.join(names).upper(), ('OFF', 'ON', 'ON WITH LOCATION')[on])]

    # -- a statement: its lines, and what runs it (a function of the frames around it)

    def say(self): self.mark += 1; return self.mark

    def block(self, depth, inecp, n=None):
        r, L, F = self.r, [], []
        for _ in range(n or r.randint(1, 4)):
            t, f = self.one(depth, inecp)
            L += t; F.append(f)
        if all(t.startswith('>>') for t in L): L.append('continue')
        def run(fr):
            for f in F: f(fr)
        return L, run

    def one(self, depth, inecp):
        r = self.r
        x = r.random()
        if x < .12:
            m = self.say(); return ['display "m%d"' % m], lambda fr: self.out.append('m%d' % m)
        if x < .2: return ['move function exception-status to es display es "."'], lambda fr: self.out.append(self.status.upper().ljust(31) + '.')
        if x < .25: return ['move function exception-statement to es display es "."'], lambda fr: self.out.append(self.stat.ljust(31) + '.')
        if x < .28:
            def f(fr): self.status = self.stat = ''
            return ['set last exception to off'], f
        if x < .4 and not inecp: return self.turning(), lambda fr: None
        if x < .47 and depth:
            c = r.randint(0, 1)
            a, fa = self.block(depth - 1, inecp); b, fb = self.block(depth - 1, inecp)
            return ['if one = %d' % c] + ['    ' + t for t in a] + ['else'] + ['    ' + t for t in b] + ['end-if'], lambda fr: (fa if c else fb)(fr)
        if x < .52 and depth:
            n = r.randint(1, 3); a, fa = self.block(depth - 1, inecp)
            def f(fr):
                for _ in range(n): fa(fr)
            return ['perform %d times' % n] + ['    ' + t for t in a] + ['end-perform'], f
        if x < .6 and depth and not inecp:
            save = dict(self.turn); self.turn = {n: 0 for n in NAMES}
            t = ['>>TURN EC-ALL CHECKING OFF']
            if r.random() < .8: t += self.turning()
            a, fa = self.block(depth - 1, False); ex = r.random() < .2
            self.turn = save
            nm = 'para-%d' % self.say()
            m = self.say()
            self.paras.append(t + [nm + '.'] + ['    ' + l for l in a] + ['    exit paragraph'] * ex + ['    display "m%d".' % m])
            def f(fr):
                self.outline += 1
                fa(())
                if not ex: self.out.append('m%d' % m)
                self.outline -= 1
            return ['perform ' + nm], f
        if x < .78 and depth and self.std >= 2023: return self.ecp(depth - 1, inecp)
        return self.raiser(inecp)

    def raiser(self, inecp):
        r = self.r
        k = r.choice(['raise'] * 5 + ['divide', 'divide', 'refmod', 'subscript', 'string', 'string', 'call', 'call'])
        act = r.choice([1, 1, 1, 2, 2, 3] if not inecp else [1, 2, 2])
        pre = ['move %d to act' % act]
        turn, m = dict(self.turn), self.say()
        def go(n, st, fr, phrase=None):
            """the condition n arises; true if the statement goes on as after a normal end"""
            on = turn.get(n, 0)
            for a in reversed(fr): on = on or a.implied(n)          # an implicit TURN only where checking is off
            if on: self.status, self.stat = n, st if on == 2 else ''
            if phrase: phrase(); return False
            if not on: return True
            self.act = act
            self.dispatch(n, fr)
            return False
        if k == 'raise':
            n = r.choice(NAMES)
            return pre + ['raise exception %s' % n], lambda fr: go(n, 'RAISE', fr)
        if k == 'call':
            s = r.choice(list(SUBS))
            def f(fr):
                self.out.append('in ' + s)
                if SUBS[s]: go(SUBS[s], 'CALL', fr)
            return pre + ['call "%s"' % s], f
        bad = r.random() < .75
        if k == 'divide':
            ph, nph = r.random() < .4, r.random() < .4
            a, b = self.say(), self.say()
            t = pre + ['move 7 to q', 'divide 10 by %s giving q' % ('zd' if bad else 'two')]
            if ph: t.append('    on size error display "m%d"' % a)
            if nph: t.append('    not on size error display "m%d"' % b)
            t += ['end-divide', 'display "q" q']
            if not inecp and bad and not ph and not turn.get('ec-size-zero-divide'): raise Again
            def f(fr):
                if not bad:
                    if nph: self.out.append('m%d' % b)
                    self.out.append('q5'); return
                if not ph and not turn.get('ec-size-zero-divide') and not any(x.implied('ec-size-zero-divide') for x in fr): raise Again
                go('ec-size-zero-divide', 'DIVIDE', fr, (lambda: self.out.append('m%d' % a)) if ph else None)
                self.out.append('q7')
            return t, f
        if k in ('refmod', 'subscript'):
            n = 'ec-bound-ref-mod' if k == 'refmod' else 'ec-bound-subscript'
            t = pre + ['move "-" to w', 'move %s to w' % (('t(%s:2)' if k == 'refmod' else 'e(%s)') % ('big' if bad else 'two')), 'display "w" w']
            def f(fr):
                if not bad: self.out.append('wbc' if k == 'refmod' else 'wb '); return
                if not turn.get(n) and not any(x.implied(n) for x in fr): raise Again
                go(n, 'MOVE', fr); self.out.append('w- ')
            return t, f
        ph, nph = r.random() < .35, r.random() < .4
        a, b = self.say(), self.say()
        t = pre + ['move "..." to s3', 'string %s delimited by size into s3' % ('"abcd"' if bad else '"ab"')]
        if ph: t.append('    on overflow display "m%d"' % a)
        if nph: t.append('    not on overflow display "m%d"' % b)
        t += ['end-string', 'display "s" s3']
        def f(fr):
            if bad: go('ec-overflow-string', 'STRING', fr, (lambda: self.out.append('m%d' % a)) if ph else None)
            elif nph: self.out.append('m%d' % b)
            self.out.append('sabc' if bad else 'sab.')
        return t, f

    # -- the exception-checking PERFORM

    def ecp(self, depth, inecp):
        r, P = self.r, self
        class Frame: pass
        me = Frame()
        whens, seen = [], set()
        for _ in range(r.choice([1, 1, 2, 3])):
            ns = [n for n in r.sample(NAMES + GROUPS + ['ec-all'], r.choice([1, 1, 2])) if n not in seen]
            if ns: seen |= set(ns); whens.append((ns, self.handler(True)))
        loc = r.random() < .5
        me.implied = lambda n: (2 if loc else 1) if any(covers(a, n) for a in seen) else 0
        body, run = self.block(depth, True)
        other = self.handler(True) if r.random() < .4 else None
        common = self.handler(False) if r.random() < .4 else None
        fin = self.handler(False) if r.random() < .5 else None
        ex = r.random() < .15
        L = ['perform' + (' with location' if loc else '')] + ['    ' + t for t in body] + ['    exit perform'] * ex
        for ns, h in whens: L += ['when exception ' + ' '.join(ns)] + ['    ' + t for t in h[0]]
        if other: L += ['when other exception'] + ['    ' + t for t in other[0]]
        if common: L += ['when common exception'] + ['    ' + t for t in common[0]]
        if fin: L += ['finally'] + ['    ' + t for t in fin[0]]
        me.find = lambda n: min(((rank(a, n), i) for i, (ns, _) in enumerate(whens) for a in ns if covers(a, n)), default=None)
        me.whens, me.other, me.common = whens, other, common
        def f(fr):
            try: run((me,) + fr)
            except End as e:
                if e.frame is not me: raise
            if fin: fin[1](me)
        return L + ['end-perform'], f

    def handler(self, may):                     # what stands in a WHEN: no condition arises there, checking being off
        r, P = self.r, self
        L, F = [], []
        for _ in range(r.randint(1, 2)):
            if r.random() < .3: L.append('move function exception-status to es display es "."'); F.append(lambda fr: P.out.append(P.status.upper().ljust(31) + '.'))
            else: m = self.say(); L.append('display "m%d"' % m); F.append(lambda fr, m=m: P.out.append('m%d' % m))
        x = r.random() if may else 1
        if x < .25: L.append('if act = 2 resume at next statement end-if')
        elif x < .32: L.append('exit perform')
        def run(fr):
            for f in F: f(fr)
            if x < .25 and P.act == 2: raise Resume
            if .25 <= x < .32: raise End(fr)
        return L, run

    def dispatch(self, n, fr):
        fatal = CAT[n] == 'F'
        for a in fr:
            w = a.find(n)
            if w is None and (a.other is None or fatal): continue
            try:
                (a.whens[w[1]][1] if w is not None else a.other)[1](a)
                if a.common: a.common[1](a)
            except Resume: return
            except End:
                if fatal: raise Fatal                       # EXIT PERFORM recovers from nothing: docs/conformance/perform.md
                raise
            if fatal: raise Fatal
            if w is None: raise End(a)
            return
        best = min(((rank(a, n), i) for i, (ns, *_) in enumerate(self.decls) for a in ns if covers(a, n)), default=None)
        if best is None:
            if fatal: raise Fatal
            return
        i = best[1]
        names, extra, st = self.decls[i]
        if i in self.active: raise Again                    # EC-FLOW-USE
        self.active.append(i)
        self.out.append('d%d %s.' % (i, self.status.upper().ljust(31)))
        if extra and self.act == 1 and extra[1]:
            b = min(((rank(a, extra[0]), j) for j, (ns, *_) in enumerate(self.decls) for a in ns if covers(a, extra[0])), default=None)
            if b and (b[1] >= i or b[1] in self.active): raise Again       # bound where it is written: docs/conformance/exceptions.md
            self.status, self.stat = extra[0], 'RAISE' if extra[1] == 2 else ''
            self.dispatch(extra[0], ())
        self.active.remove(i)
        if self.act == 2: self.out.append('e%d' % i); return
        if self.act == 3:
            if self.outline: raise Again
            self.out.append('e%d' % i); raise ResumeAt
        self.out.append('f%d' % i)
        if fatal: raise Fatal

    # -- a numbered statement, apart from the others: checking off, the last exception cleared

    def statement(self, k):
        r = self.r
        self.paras, self.turn = [], {n: 0 for n in NAMES}
        L = ['>>TURN EC-ALL CHECKING OFF', 'move %d to cur' % k, 'display "%d"' % k, 'set last exception to off']
        if r.random() < .85: L += self.turning()
        b, run = self.block(r.choice([1, 2, 3]), False, r.randint(2, 5))
        self.out, self.status, self.stat, self.active, self.outline, self.act = [str(k)], '', '', [], 0, 1
        dead = False
        try: run(()); self.out.append('ok')
        except ResumeAt: self.out.append('rec')
        except Fatal:
            dead = True
            self.out.append('EXIT 3 libcob: fatal exception condition %s' % self.status.upper())
        if len(self.out) > 150: raise Again
        return L + b + ['display "ok"'], self.out, dead, self.paras, k

    def about(self, s): return ['paragraph: ' + ' / '.join(p) for p in s[3]] + ['d%d: use %s%s' % (i, ' '.join(ns), ', raises %s' % x[0] if x else '') for i, (ns, x, _) in enumerate(self.decls)] + self.top

    def source(self, only=None):
        ss = only or self.stmts
        L = ['identification division.', 'program-id. exz.', 'data division.', 'working-storage section.', '01 act pic 9 value 1.', '01 cur pic 99.', '01 es pic x(31).',
             '01 one pic 9 value 1.', '01 two pic 9 value 2.', '01 zd pic 9 value 0.', '01 big pic 9 value 9.', '01 q pic 9.', '01 w pic xx.', '01 s3 pic xxx.',
             '01 t pic x(5) value "abcde".', '01 tb value "abc".', '   05 e pic x occurs 3.'] + self.top + ['procedure division.']
        if self.decls:
            L.append('declaratives.')
            for i, (ns, extra, two) in enumerate(self.decls):
                L += ['dsec-%d section.' % i, '    use after exception condition %s.' % ' '.join(ns), 'dpar-%d.' % i, '    move function exception-status to es display "d%d " es ".".' % i]
                if extra: L.append('    if act = 1 raise exception %s end-if.' % extra[0])
                if two: L.append('dparb-%d.' % i)
                L += ['    if act = 2 display "e%d" resume at next statement end-if.' % i, '    if act = 3 display "e%d" resume at rec-par end-if.' % i, '    display "f%d".' % i]
            L.append('end declaratives.')
        L += ['main-sec section.', 'main-par.']
        for s in ss: L += [t if t.lstrip().startswith('>>') else '    ' + t for t in s[0]] + ['    .', 'next-%d.' % s[4]]
        L += ['    stop run.', 'rec-par.', '    display "rec".']
        L += ['    if cur = %d go to next-%d end-if.' % (s[4], s[4]) for s in ss]
        for s in ss:
            for p in s[3]: L += p
        L.append('end program exz.')
        for s, n in SUBS.items():
            L += ['identification division.', 'program-id. %s.' % s, 'procedure division%s.' % (' raising ' + n if n and 'user' in n else ''), '    display "in %s".' % s, '    goback%s.' % (' raising exception ' + n if n else ''), 'end program %s.' % s]
        return '\n'.join(L + [''])


if __name__ == '__main__':
    cobfn.Prog, cobfn.__doc__ = Prog, __doc__
    sys.exit(cobfn.main('cobexc'))
