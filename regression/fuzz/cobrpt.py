#!/usr/bin/env python3
"""cobrpt.py -- random COBOL Report Writer programs, each with one answer.

Each seed makes a report -- PAGE clause or none, up to three controls and
FINAL, every kind of report group, absolute and relative lines, NEXT GROUP,
NEXT PAGE, SUM with UPON, RESET, rolling forward and crossfooting, GROUP
INDICATE, USE BEFORE REPORTING with SUPPRESS; a third of them COBOL 2002's,
with PRESENT WHEN on groups, lines and items and OCCURS on lines -- and some forty GENERATEs of
it, in one to three INITIATE ... TERMINATE rounds.  The generator produces
the report itself, on a model written from the standard's text and not from
libcob: X3.23-1985 module XIII (the presentation rules tables 1 to 5; TYPE
general rules 9 to 13; SUM; GENERATE; TERMINATE), with ISO/IEC 1989:2023
13.18 beside it.  Rules are named where they are used.  It knows every line
of the paper, and what LINE-COUNTER, PAGE-COUNTER and the sum counters hold
after each statement.

Not generated: a LINE with nothing printable (cobol/docs/report-writer.md:
the last such lines of a group are not counted here, by choice), crossfooting
of a counter that is itself crossfooted later in the group (the two editions
order it differently), sums that overflow, LINE PLUS 0 with no line before.

  cobrpt.py run [-n N] [-s FIRST] [-j JOBS] [--emu EMULATOR]
  cobrpt.py show SEED           the program, and what it must print
  cobrpt.py reduce SEED [-o F]  the fewest statements and groups that fail
"""
import argparse, concurrent.futures as cf, copy, os, random, shutil, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
WIDTH = 11                                      # columns a field takes, its gap included


class Skip(Exception):
    """what the text does not say"""


class Group:
    def __init__(self, name, type, level=None):
        self.name, self.type, self.level = name, type, level    # level: 0 FINAL, 1 the most major control ...
        self.lines = []         # [kind, n, fields]: kind 'abs', 'plus' or 'np' (absolute, NEXT PAGE)
        self.next = None        # ('abs', n), ('plus', n), ('page',)
        self.use = False        # a USE BEFORE REPORTING procedure
        self.sums = []
        self.when = None        # PRESENT WHEN: (item, op, value); a line's is l[3], its OCCURS l[4]


class Sum:
    """an entry's SUM clauses and the one counter they add into"""
    def __init__(self, name): self.name, self.clauses, self.reset, self.when = name, [], None, None   # clauses: (operands, upon names)


class Report:
    def __init__(self, seed):
        r = self.rng = random.Random(seed)
        self.nctl = r.choice([0, 1, 2, 2, 3])
        self.final = r.random() < .6
        self.paged = r.random() < .8
        self.groups = []
        if self.paged: self.page()
        else: self.head = self.first = self.last = self.foot = self.limit = 0
        self.make_groups()
        self.make_sums()
        self.make_fields()
        self.y2002 = r.random() < .35
        self.make_2002()
        self.ops = self.make_ops()

    def page(self):
        r = self.rng
        self.head = r.choice([1, 1, 2, 3])
        self.first = self.head + r.choice([0, 1, 2, 3, 4, 5, 6])
        self.last = self.first + r.randint(2, 9)
        self.foot = self.last + r.choice([0, 0, 1, 2, 3])
        self.limit = self.foot + r.choice([0, 1, 2, 3, 5])
        # a phrase left out has its value from the others (XIII 3.17.4)
        self.said = {'heading': self.head != 1 or r.random() < .7, 'first detail': self.first != self.head or r.random() < .7,
                     'last detail': self.last != self.foot or r.random() < .7, 'footing': True}
        if self.said['last detail'] and self.last == self.foot: self.said['footing'] = r.random() < .7

    def of(self, type, level=None):
        for g in self.groups:
            if g.type == type and (level is None or g.level == level): return g
        return None

    def std(self): return '-std=2002' if self.y2002 else '-std=85'

    def levels(self): return ([0] if self.final else []) + list(range(1, self.nctl + 1))

    # -- the lines

    def rel(self, n, first=None):
        r = self.rng
        return [['plus', r.choice([0, 1, 1, 1, 1, 2, 3]) if i or first is None else first, []] for i in range(n)]

    def span(self, lo, hi, n, absfirst):
        """n lines in lo..hi, the first (and some after it) absolute"""
        r = self.rng
        n = min(n, hi - lo + 1)
        at = sorted(r.sample(range(lo, hi + 1), n))
        k = r.randint(1, n) if absfirst else 0
        out, prev = [], None
        for i, a in enumerate(at):
            out.append(['abs', a, []] if i < k else ['plus', a - (prev if prev is not None else lo - 1), []])
            prev = a
        return out

    def body_lines(self, g):
        r = self.rng
        n = r.choice([1, 1, 1, 2, 2, 3])
        if not self.paged: return self.rel(n)
        low = self.foot if g.type == 'cf' else self.last
        what = r.random()
        if what < .72:
            L = self.rel(n)
            if not L[0][1] and r.random() < .7: L[0][1] = 1
            while self.first + sum(l[1] for l in L[1:]) > low: L.pop()      # a page holds it
            return L
        L = self.span(self.first, low, n, True)
        if what > .9: L[0][0] = 'np'
        return L

    def body_next(self, g):
        r = self.rng
        if r.random() > .3: return None
        if not self.paged: return ('plus', r.randint(1, 3))
        return r.choice([('abs', r.randint(self.first, self.foot)), ('plus', r.randint(1, 4)), ('page',)])

    def make_groups(self):
        r, G = self.rng, self.groups
        room = self.first - self.head               # the lines above FIRST DETAIL
        rh_end = None
        if r.random() < .5:
            g = Group('rh', 'rh')
            if not self.paged: g.lines = self.rel(r.choice([1, 2])); g.next = r.choice([None, ('plus', r.randint(1, 3))])
            elif r.random() < .35:
                g.lines = self.span(self.head, self.limit, r.choice([1, 2, 3]), r.random() < .5); g.next = ('page',)
            elif room >= 1:
                g.lines = self.span(self.head, self.first - 1, r.choice([1, 1, 2]), r.random() < .5)
                rh_end = self.end(g, self.head - 1)
                if rh_end + 1 < self.first and r.random() < .4:
                    n = r.randint(1, self.first - 1 - rh_end)
                    g.next, rh_end = r.choice([('plus', n), ('abs', rh_end + n)]), rh_end + n
            if g.lines: G.append(g)
        if self.paged and room >= 1 and r.random() < .7:
            g = Group('ph', 'ph')
            if rh_end is None: g.lines = self.span(self.head, self.first - 1, r.choice([1, 1, 2]), r.random() < .5)
            elif rh_end + 1 < self.first:
                g.lines = self.span(rh_end + 1, self.first - 1, 1, r.random() < .5)     # after the REPORT HEADING, and alone on later pages
            if g.lines: G.append(g)
        for lv in self.levels():
            if r.random() < .55:
                g = Group('ch%d' % lv, 'ch', lv); g.lines = self.body_lines(g); g.next = self.body_next(g); G.append(g)
        for i in range(r.choice([1, 1, 2, 3])):
            g = Group('de%d' % i, 'de'); G.append(g)
            if r.random() < .93: g.lines = self.body_lines(g); g.next = self.body_next(g)       # else a detail that prints nothing
        for lv in reversed(self.levels()):
            if r.random() < .75:
                g = Group('cf%d' % lv, 'cf', lv); G.append(g)
                if r.random() < .93: g.lines = self.body_lines(g); g.next = self.body_next(g)
        pf_end = self.foot
        if self.paged and self.limit > self.foot and r.random() < .7:
            g = Group('pf', 'pf')
            g.lines = self.span(self.foot + 1, self.limit, r.choice([1, 1, 2]), True)
            pf_end = self.end(g, self.foot)
            if pf_end < self.limit and r.random() < .3:
                n = r.randint(1, self.limit - pf_end)
                g.next, pf_end = r.choice([('plus', n), ('abs', pf_end + n)]), pf_end + n
            G.append(g)
        if r.random() < .5:
            g = Group('rf', 'rf')
            if not self.paged: g.lines = self.rel(r.choice([1, 2]))
            elif r.random() < .3:
                g.lines = self.span(self.head, self.limit, r.choice([1, 2]), True); g.lines[0][0] = 'np'
            elif pf_end < self.limit: g.lines = self.span(pf_end + 1, self.limit, r.choice([1, 2]), r.random() < .5)
            if g.lines: G.append(g)
        for g in G: g.use = r.random() < .3

    @staticmethod
    def end(g, base):
        at = base
        for k, n, _ in g.lines: at = at + n if k == 'plus' else n
        return at

    # -- the sums and the fields

    def make_sums(self):
        r = self.rng
        self.sums = []
        details = [g.name for g in self.groups if g.type == 'de']
        for lv in reversed(self.levels()):
            g = self.of('cf', lv)
            if not g: continue
            for i in range(r.choice([0, 1, 1, 2, 3])):
                s = Sum('s%d-%d' % (lv, i))
                lower = [x for x, xg in self.sums if xg.level > lv or (xg is g and not any(o in [y.name for y, _ in self.sums] for c in x.clauses for o in c[0]))]
                for _ in range(r.choice([1, 1, 1, 2])):
                    if lower and r.random() < .5:
                        s.clauses.append(([r.choice(lower).name for _ in range(r.choice([1, 1, 2]))], []))
                    else:
                        s.clauses.append(([r.choice(['amt', 'one']) for _ in range(r.choice([1, 1, 2]))],
                                          [r.choice(details) for _ in range(r.choice([1, 2]))] if r.random() < .4 else []))
                up = [l for l in self.levels() if l < lv]
                if up and r.random() < .3: s.reset = r.choice(up)
                g.sums.append(s); self.sums.append((s, g))

    def make_fields(self):
        r = self.rng
        for g in self.groups:
            for i, l in enumerate(g.lines):
                f = l[2]
                f.append(('tag', '%s-%d' % (g.name, i + 1), g.type == 'de' and r.random() < .15))
                for _ in range(r.choice([0, 1, 2, 3])):
                    c = ['lc', 'amt'] + (['pc'] if self.paged else []) + ['c%d' % k for k in range(1, self.nctl + 1)] * 2
                    if self.sums and r.random() < .3: c = [r.choice(self.sums)[0].name]
                    f.append(('src', r.choice(c), g.type == 'de' and r.random() < .15))
            if g.lines:
                for s in g.sums:
                    if r.random() < .8:
                        l = r.choice(g.lines)
                        if len(l[2]) < 8: l[2].append(('sum', s, False))
            g.free = [s for s in g.sums if not any(('sum', s, False) in l[2] for l in g.lines)]     # a counter that is not printed

    def cond(self):
        r = self.rng
        return r.choice([('c%d' % r.randint(1, 3), r.choice(['=', '<', '>']), r.randint(1, 3)), ('amt', r.choice(['<', '>']), r.choice([0, 500, 1500]))])

    def make_2002(self):
        r = self.rng
        cross = {o for s, g in self.sums for c in s.clauses for o in c[0] if o in [x.name for x in g.sums]}
        for g in self.groups:
            for l in g.lines: l += [None, 1]
            if not self.y2002: continue
            safe = not any(s.name in cross or any(o in cross for c in s.clauses for o in c[0]) or any(o in [x.name for x in g.sums] for c in s.clauses for o in c[0]) for s in g.sums)
            if safe and r.random() < .15: g.when = self.cond()
            for l in g.lines:
                if safe and r.random() < .2: l[3] = self.cond()
                l[2][:] = [f + (self.cond() if j and safe and r.random() < .15 else None,) for j, f in enumerate(l[2])]
            if g.type in ('ch', 'de', 'cf') and all(l[0] == 'plus' for l in g.lines) and g.lines and r.random() < .3:
                l = r.choice(g.lines); l[4] = r.choice([2, 2, 3])
                if self.paged and self.first + sum(x[1] * x[4] for x in g.lines) - g.lines[0][1] > (self.foot if g.type == 'cf' else self.last): l[4] = 1
        for g in self.groups:
            for l in g.lines: l[2][:] = [f if len(f) == 4 else f + (None,) for f in l[2]]

    def true(self, c, items):
        if c is None: return True
        v = items[c[0]]
        return v == c[2] if c[1] == '=' else v < c[2] if c[1] == '<' else v > c[2]

    def make_ops(self):
        r, ops = self.rng, []
        details = [g.name for g in self.groups if g.type == 'de']
        c = [r.randint(1, 3) for _ in range(3)]
        used = [g.name for g in self.groups if g.use]
        body = any(g.lines for g in self.groups if g.type in ('de', 'ch', 'cf'))
        for rnd in range(r.choice([1, 1, 2, 3])):
            if self.sums and r.random() < .1: ops.append(('put', r.choice(self.sums)[0].name, r.randint(-999, 999)))
            ops.append(('init',))
            for _ in range(r.choice([0, 1, 6, 15, 30]) if rnd else r.choice([12, 25, 40])):
                x = r.random()
                k = 0 if x < .08 else 1 if x < .2 else 2 if x < .4 else 3
                if k < 3: c[k] = r.randint(1, 3)
                what = r.choice(details)
                if len(details) == 1 and self.levels() and body and r.random() < .15: what = 'rpt'
                if self.sums and r.random() < .02: ops.append(('put', r.choice(self.sums)[0].name, r.randint(-999, 999)))
                ops.append(('gen', what, tuple(c), r.randint(-999, 2999), r.choice(used) if used and r.random() < .3 else ''))
            ops.append(('term', r.choice(used) if used and r.random() < .3 else ''))
        # some GENERATEs in a loop, with integer items a USE procedure changes too (cobol ISSUES-184)
        q = random.Random(r.randint(0, 1 << 30))
        return [('loop',) + o[1:] + (q.randint(2, 6),) if o[0] == 'gen' and q.random() < .08 else o for o in ops]

    # -- the program

    def pic(self, f):
        kind, x = f[0], f[1]
        if kind == 'sum' or x.startswith('s'): return '-(6)9.99'
        if x == 'amt': return '-(4)9.99'
        if x in ('lc', 'pc'): return 'zz9'
        return '9'

    def source(self):
        r = self
        L = ['identification division.', 'program-id. rpt.', 'environment division.', 'input-output section.', 'file-control.',
             '    select prt assign to "p.prn" organization line sequential.', 'data division.', 'file section.', 'fd prt report is rpt.',
             'working-storage section.', '01 c1 pic 9 value 0.', '01 c2 pic 9 value 0.', '01 c3 pic 9 value 0.', '01 amt pic s9(3)v99 value 0.',
             '01 lcx pic 9(6).', '01 pcx pic 9(6).', '01 one pic 9 value 1.', '01 sup pic x(4) value space.', '01 ed pic -(6)9.99.',
             '01 nu pic s9(6) comp value 0.', '01 ix pic s9(6) comp value 0.', '01 acc pic s9(9) comp value 0.', '01 shn pic -(9)9.', 'report section.']
        rd = 'rd rpt'
        if self.levels(): rd += ' controls are' + ''.join(' final' if l == 0 else ' c%d' % l for l in self.levels())
        if self.paged:
            rd += ' page limit is %d lines' % self.limit
            for w, v in (('heading', self.head), ('first detail', self.first), ('last detail', self.last), ('footing', self.foot)):
                if self.said[w]: rd += ' %s %d' % (w, v)
        L.append(rd + '.')
        types = {'rh': 'report heading', 'ph': 'page heading', 'de': 'detail', 'pf': 'page footing', 'rf': 'report footing', 'ch': 'control heading', 'cf': 'control footing'}
        for g in self.groups:
            t = '01 %s type %s' % (g.name, types[g.type])
            if g.level is not None: t += ' final' if g.level == 0 else ' c%d' % g.level
            if g.next: t += ' next group ' + {'abs': '%d', 'plus': 'plus %d', 'page': 'next page%s'}[g.next[0]] % (g.next[1] if len(g.next) > 1 else '')
            L.append(t + self.when(g.when) + '.')
            for k, n, fields, when, occ in g.lines:
                L.append('  02 line ' + {'abs': '%d', 'plus': 'plus %d', 'np': '%d on next page'}[k] % n + (' occurs %d times' % occ if occ > 1 else '') + self.when(when) + '.')
                for i, f in enumerate(fields):
                    e = '    03 ' + (f[1].name + ' ' if f[0] == 'sum' else '') + 'column %d ' % (1 + i * WIDTH)
                    if f[0] == 'tag': e += 'pic x(6) value "%s"' % f[1]
                    elif f[0] == 'src': e += 'pic %s source %s' % (self.pic(f), {'lc': 'line-counter', 'pc': 'page-counter'}.get(f[1], f[1]))
                    else: e += 'pic %s' % self.pic(f) + self.sum_text(f[1])
                    L.append(e + (' group indicate' if f[2] else '') + self.when(f[3]) + '.')
            for s in getattr(g, 'free', []): L.append('  02 %s pic s9(7)v99%s.' % (s.name, self.sum_text(s)))
        L.append('procedure division.')
        used = [g for g in self.groups if g.use]
        if used:
            L.append('declaratives.')
            for g in used:
                L += ['u-%s section.' % g.name, '    use before reporting %s.' % g.name, 'p-%s.' % g.name,
                      '    move line-counter to lcx%s' % (' move page-counter to pcx' if self.paged else ''),
                      '    display "use %s " c1 c2 c3 " " lcx%s.' % (g.name, ' " " pcx' if self.paged else ''),
                      '    add 7 to nu.', '    if sup = "%s" suppress printing.' % g.name]
            L.append('end declaratives.')
        L += ['main section.', 'm1.', '    open output prt.']
        for i, o in enumerate(self.ops):
            if o[0] == 'init': L.append('    initiate rpt.')
            elif o[0] == 'put': L.append('    move %.2f to %s.' % (o[2] / 100, o[1]))      # (SUM general rule 6)
            elif o[0] == 'gen':
                L.append('    move %d to c1 move %d to c2 move %d to c3 move %s to amt move "%s" to sup' % (o[2] + ('%.2f' % (o[3] / 100), o[4] or ' ')))
                L.append('    generate %s perform show-it.' % o[1])
            elif o[0] == 'loop':
                L.append('    move %d to c1 move %d to c2 move %d to c3 move %s to amt move "%s" to sup' % (o[2] + ('%.2f' % (o[3] / 100), o[4] or ' ')))
                L += ['    perform varying ix from 1 by 1 until ix > %d' % o[5], '      add nu to acc if acc > 100000 subtract 99999 from acc end-if', '      generate %s' % o[1],
                      '      add nu to acc add ix to acc', '    end-perform', '    move acc to shn display "loop " shn move nu to shn display shn', '    perform show-it.']
            else: L.append('    move "%s" to sup terminate rpt perform show-sums.' % (o[1] or ' '))
        L += ['    close prt. stop run.', 'show-it.', '    move line-counter to lcx%s display "at " lcx%s.' % ((' move page-counter to pcx', ' " " pcx') if self.paged else ('', '')), '    perform show-sums.', 'show-sums.']
        for s, _ in self.sums: L.append('    move %s to ed display "%s " ed.' % (s.name, s.name))
        L.append('    continue.')
        return '\n'.join(L) + '\n'

    def when(self, c):
        return '' if c is None else ' present when %s %s %s' % (c[0], c[1], c[2] if c[0] != 'amt' else '%.2f' % (c[2] / 100))

    def sum_text(self, s):
        t = ''
        for ops, upon in s.clauses: t += ' sum ' + ' '.join(ops) + (' upon ' + ' '.join(upon) if upon else '')
        if s.reset is not None: t += ' reset on ' + ('final' if s.reset == 0 else 'c%d' % s.reset)
        return t

    # -- the report, by the text

    def expect(self):
        self.out, self.paper = [], []
        self.now = {'c1': 0, 'c2': 0, 'c3': 0, 'amt': 0, 'one': 100}
        self.ctr = {}
        self.sup = ''; self.nu = acc = 0
        for o in self.ops:
            if o[0] == 'init': self.initiate()
            elif o[0] == 'put': self.ctr[o[1]] = o[2]
            elif o[0] == 'gen':
                self.now.update(c1=o[2][0], c2=o[2][1], c3=o[2][2], amt=o[3]); self.sup = o[4]
                self.generate(o[1])
                self.out.append('at %06d' % self.lc + (' %06d' % self.pc if self.paged else ''))
                self.show()
            elif o[0] == 'loop':
                self.now.update(c1=o[2][0], c2=o[2][1], c3=o[2][2], amt=o[3]); self.sup = o[4]
                for i in range(1, o[5] + 1):
                    acc += self.nu
                    if acc > 100000: acc -= 99999
                    self.generate(o[1]); acc += self.nu + i
                self.out += ['loop %10d' % acc, '%10d' % self.nu, 'at %06d' % self.lc + (' %06d' % self.pc if self.paged else '')]
                self.show()
            else: self.sup = o[1]; self.terminate(); self.show()
        return self.out + ['%3d|%s' % (i + 1, l) for i, l in enumerate(self.paper)]

    def show(self):
        for s, _ in self.sums: self.out.append('%s %s' % (s.name, ed(self.ctr[s.name], 7)))

    def initiate(self):
        self.lc, self.pc = 0, 1
        self.first_gen, self.saved, self.body, self.skipped = True, 0, False, False
        self.prior, self.sheet = None, {}
        self.base = len(self.paper)                 # the paper above this page
        self.ctr = {s.name: 0 for s, _ in self.sums}
        self.indicate = {g.name: True for g in self.groups}

    def eject(self):
        """the rest of the page, and the next one"""
        while len(self.paper) < self.base + self.limit: self.paper.append('')
        self.base = len(self.paper)
        self.lc, self.body = 0, False

    def advance(self):
        """page advance processing (2023 14.9.16.4 rule 6)"""
        g = self.of('pf')
        if g: self.other(g)
        self.eject(); self.pc += 1
        self.indicate = {k: True for k in self.indicate}
        g = self.of('ph')
        if g: self.other(g)

    def used(self, g, items):
        """USE BEFORE REPORTING; true when it says SUPPRESS (TYPE rule 9a-b)"""
        if not self.true(g.when, items): return True                                    # absent: as if not written (2023 13.18.41.4 rule 2b)
        if not g.use: return False
        self.nu += 7
        self.out.append('use %s %d%d%d %06d' % (g.name, items['c1'], items['c2'], items['c3'], self.lc) + (' %06d' % self.pc if self.paged else ''))
        return self.sup == g.name

    def there(self, g, items):
        """the lines and items that are present, OCCURS written out"""
        L = [(k, n, [f + (j,) for j, f in enumerate(fields) if self.true(f[3], items)]) for k, n, fields, when, occ in g.lines for _ in range(occ) if self.true(when, items)]
        return L

    def lines(self, g, G, first, items):
        at = first
        for i, (k, n, fields) in enumerate(G):
            if i: at = at + n if k == 'plus' else n
            self.lc = at
            t = ''
            for j, f in enumerate(fields):
                t = t.ljust(f[4] * WIDTH)
                if f[2] and not self.indicate[g.name]: continue
                if f[0] == 'tag': t += f[1]
                elif f[0] == 'sum': t += ed(self.ctr[f[1].name], 7)
                elif f[1] == 'lc': t += '%3d' % (self.lc % 1000)
                elif f[1] == 'pc': t += '%3d' % (self.pc % 1000)
                elif f[1] == 'amt': t += ed(items['amt'], 5)
                elif f[1] in self.ctr: t += ed(self.ctr[f[1]], 7)
                else: t += '%d' % items[f[1]]
            while len(self.paper) < self.base + at - 1: self.paper.append('')
            if self.paged and at > self.limit: raise Skip()                             # (its absolute lines absent)
            if at < 1: raise Skip()                                                     # LINE PLUS 0 with no line yet
            if not fields: raise Skip()                                                 # (a line that prints nothing: by choice here)
            if len(self.paper) == self.base + at:                                       # LINE PLUS 0 goes over it (2023 13.18.35.4 rule 3)
                u = self.paper.pop()
                w = max(len(t), len(u))
                t = ''.join(a if a != ' ' else b for a, b in zip(t.ljust(w), u.ljust(w)))
            assert len(self.paper) == self.base + at - 1, 'two lines at one place'
            self.paper.append(t.rstrip())
        self.indicate[g.name] = False

    def other(self, g, items=None):
        """REPORT HEADING, PAGE HEADING, PAGE FOOTING, REPORT FOOTING: tables 1, 2, 4 and 5"""
        items = items or self.now
        if self.used(g, items): return False
        G = self.there(g, items)
        if not G: return False
        k, n, _ = G[0]
        if k != 'plus': first = n                                                       # rules 3a
        elif not self.paged: first = self.lc + n                                        # tables 1 and 5, rule 3d
        elif g.type == 'rh': first = self.head - 1 + n                                  # table 1 rule 3b
        elif g.type == 'ph': first = (self.lc if self.rh_here else self.head - 1) + n   # table 2 rule 3b
        elif g.type == 'pf': first = self.foot + n                                      # (its absolute lines absent: 2023 13.18.35.4 rule 5b4)
        else: first = (self.lc if self.pf_here else self.foot) + n                      # table 5 rule 3b
        if g.type in ('pf', 'rf') and self.paged and first <= max(self.lc, self.foot): raise Skip()       # (a line for a page of its own, on this one)
        self.lines(g, G, first, items)
        if g.next:
            if g.next[0] == 'abs': self.lc = g.next[1]
            elif g.next[0] == 'plus': self.lc += g.next[1]
        return True

    def body_group(self, g, items, next_group=True):
        """CONTROL HEADING, DETAIL, CONTROL FOOTING: table 3"""
        if self.used(g, items): return
        G = self.there(g, items)
        if not G: return
        k, n, _ = G[0]
        if self.paged:
            low = self.foot if g.type == 'cf' else self.last
            rest = sum(l[1] for l in G[1:])                                             # (of a relative group)
            while True:                                                                 # the fit test, rules 3a-3c
                if self.body and self.saved: fits = False                               # (2023 13.18.37.4 rule 4a: a page advance before any other)
                elif self.body and self.skipped and k == 'plus' and n == 0: raise Skip()  # LINE PLUS 0 at FOOTING: 1985 has room for it
                elif self.body: fits = self.lc < n if k == 'abs' else self.lc + n + rest <= low if k == 'plus' else False
                elif self.saved:
                    self.lc, self.saved = self.saved, 0
                    fits = self.lc < n if k != 'plus' else self.lc + 1 + rest <= low
                else: fits = True
                if fits: break
                self.advance()
            if k != 'plus': first = n                                                   # rule 4a
            elif self.body: first = self.lc + n                                         # 4b
            elif self.lc >= self.first: first = self.lc + 1
            else: first = self.first
        else: first = self.lc + n                                                       # 4d
        self.body, self.skipped = True, False
        self.lines(g, G, first, items)
        if not g.next or not next_group: return                                         # NEXT GROUP rule 3
        if g.next[0] == 'page': self.lc = self.foot; self.skipped = True                                    # 6c: nothing more fits
        elif g.next[0] == 'abs':                                                        # 6a
            if self.lc < g.next[1]: self.lc = g.next[1]; self.skipped = self.lc == self.foot
            else: self.saved, self.lc = g.next[1], self.foot
        elif self.paged: self.lc = min(self.lc + g.next[1], self.foot); self.skipped = self.lc == self.foot      # 6b
        else: self.lc += g.next[1]                                                      # 6f

    def footing(self, lv, highest, items):
        """a level's end (TYPE rule 10)"""
        g = self.of('cf', lv)
        if g:
            for s in g.sums:                                                            # 10a crossfooted
                for ops, _ in s.clauses:
                    for o in ops:
                        if o in [x.name for x in g.sums]: self.ctr[s.name] += self.ctr[o]
            for s, sg in self.sums:                                                     # 10b rolled forward
                if sg is not g:
                    for ops, _ in s.clauses:
                        for o in ops:
                            if o in [x.name for x in g.sums if self.sum_there(g, x, items)]: self.ctr[s.name] += self.ctr[o]
            self.body_group(g, items, lv == highest)
        for s, sg in self.sums:                                                         # 10f reset
            if (sg.level if s.reset is None else s.reset) == lv and (sg is not g or self.sum_there(g, s, items)): self.ctr[s.name] = 0

    def sum_there(self, g, s, items):
        """absent, a counter is not reset, nor added on (2023 13.18.41.4 rules 2b, 3g)"""
        for l in g.lines:
            for f in l[2]:
                if f[1] is s: return self.true(g.when, items) and self.true(l[3], items) and self.true(f[3], items)
        return self.true(g.when, items)

    def controls(self): return dict(self.now, **{'c%d' % (i + 1): v for i, v in enumerate(self.prior)})

    def generate(self, what):
        vals = [self.now['c%d' % (i + 1)] for i in range(self.nctl)]
        if self.first_gen:                                                              # GENERATE rule 5
            self.first_gen, self.prior = False, vals
            self.rh_here = self.pf_here = False
            g = self.of('rh')
            if g and self.other(g):
                self.rh_here = True
                if g.next == ('page',): self.eject(); self.pc += 1; self.rh_here = False
            g = self.of('ph')
            if g: self.other(g)
            self.rh_here = False
            for lv in self.levels():
                g = self.of('ch', lv)
                if g: self.body_group(g, self.now)
        elif vals != self.prior:                                                        # rule 6a
            brk = next(i for i in range(self.nctl) if vals[i] != self.prior[i]) + 1
            new, self.now = self.now, self.controls()                                   # until the footings are done (2023 13.18.16.4 rule 4a)
            for lv in range(self.nctl, brk - 1, -1): self.footing(lv, brk, self.now)
            self.now = new
            self.prior = vals
            self.indicate = {k: True for k in self.indicate}
            for lv in range(brk, self.nctl + 1):
                g = self.of('ch', lv)
                if g: self.body_group(g, self.now)
        g = self.of('de') if what == 'rpt' else next(x for x in self.groups if x.name == what)
        for s, _ in self.sums:                                                          # subtotalling (TYPE rule 11a, SUM rules 9c, 10)
            for ops, upon in s.clauses:
                for o in ops:
                    if o in self.now: self.ctr[s.name] += self.now[o] * (upon.count(g.name) if upon else 1)
        if what == 'rpt': self.used(g, self.now)                                        # 11b, 11d
        else: self.body_group(g, self.now)

    def terminate(self):
        if self.first_gen: return                                                       # TERMINATE rule 2
        items = self.controls()
        lv = self.levels()
        for l in reversed(lv): self.footing(l, lv[0], items)
        self.pf_here = False
        g = self.of('pf')
        if g: self.pf_here = self.other(g)
        g = self.of('rf')
        if g:
            if g.lines[0][0] == 'np' and self.true(g.lines[0][3], items):
                if not self.used(g, items): self.eject(); self.pc += 1; self.lines(g, self.there(g, items), g.lines[0][1], items)
            else: self.other(g, items)
        if self.paged:
            while len(self.paper) < self.base + self.limit: self.paper.append('')


def ed(v, w):
    """PIC -(w-1)9.99, v in hundredths"""
    t = '%d.%02d' % (abs(v) // 100, abs(v) % 100)
    return (('-' if v < 0 else '') + t).rjust(w + 3)


# ---- running ----------------------------------------------------------------

def run_ours(src, d, emu, std='-std=2002'):
    f = os.path.join(d, 'p.cbl')
    open(f, 'w').write(src)
    prn = os.path.join(d, 'p.prn')
    if os.path.exists(prn): os.remove(prn)
    p = subprocess.run(['bash', os.path.join(ROOT, 'cobol', 'compile.sh'), '-free', std, f, '-o', os.path.join(d, 'p.s32x')], capture_output=True, text=True)
    if p.returncode: return ['BUILD ' + (p.stdout + p.stderr).strip()[:600]]
    try: p = subprocess.run([emu, '-q', 'p.s32x'], cwd=d, capture_output=True, text=True, errors='replace', timeout=30)
    except subprocess.TimeoutExpired: return ['TIMEOUT']
    out = p.stdout.splitlines()
    if p.returncode or p.stderr.strip(): out.append('EXIT %d %s' % (p.returncode, p.stderr.strip()[:200]))
    if os.path.exists(prn):
        out += ['%3d|%s' % (i + 1, l.rstrip()) for i, l in enumerate(open(prn, encoding='latin-1').read().split('\n')[:-1])]
    return out


def first_diff(want, got):
    """the paper first: it says more than the counters do"""
    paper = lambda L: [x for x in L if x[3:4] == '|']
    for a, b in ((paper(want), paper(got)), (want, got)):
        for i in range(max(len(a), len(b))):
            w, g = a[i] if i < len(a) else '(nothing)', b[i] if i < len(b) else '(nothing)'
            if w != g:
                if got and got[-1][:5] in ('BUILD', 'EXIT ', 'TIMEO'): g += ' ... ' + got[-1]
                return i, w, g
    return None


def check(seed, emu, tmp):
    d = tempfile.mkdtemp(prefix='cr%d-' % seed, dir=tmp)
    try:
        m = Report(seed)
        df = first_diff(m.expect(), run_ours(m.source(), d, emu, m.std()))
        return seed, df and 'line %d\n    want %s\n    got  %s' % (df[0] + 1, df[1], df[2])
    except Skip: return seed, 'skip'
    except Exception as e: return seed, 'the model: %r' % e
    finally: shutil.rmtree(d, ignore_errors=True)


def reduce(seed, emu, tmp):
    m = Report(seed)
    d = tempfile.mkdtemp(prefix='crr-', dir=tmp)

    def bad(x):
        try: want = x.expect()
        except Exception: return False
        df = first_diff(want, run_ours(x.source(), d, emu, x.std()))
        return df is not None and 'BUILD' not in df[2]

    def smaller(x):
        n = len(x.ops)
        for size in (n // 2, n // 4, n // 8, 1):
            if size:
                for i in range(0, n, size):
                    y = copy.deepcopy(x)
                    y.ops = [o for j, o in enumerate(x.ops) if not (i <= j < i + size and o[0] in ('gen', 'loop', 'put'))]
                    if len(y.ops) < n: yield y
        starts = [i for i, o in enumerate(x.ops) if o[0] == 'init']
        if len(starts) > 1:
            for a, b in zip(starts, starts[1:] + [n]):
                y = copy.deepcopy(x); del y.ops[a:b]; yield y
        for i, g in enumerate(x.groups):
            if not any(o[0] in ('gen', 'loop') and o[1] in (g.name, 'rpt') for o in x.ops) and not any(g.name in c[1] for s, _ in x.sums for c in s.clauses) and not g.sums:
                y = copy.deepcopy(x); del y.groups[i]; yield y
            if g.next: y = copy.deepcopy(x); y.groups[i].next = None; yield y
            if g.when: y = copy.deepcopy(x); y.groups[i].when = None; yield y
            for j, l in enumerate(g.lines):
                if l[3]: y = copy.deepcopy(x); y.groups[i].lines[j][3] = None; yield y
                if l[4] > 1: y = copy.deepcopy(x); y.groups[i].lines[j][4] = 1; yield y
                for q, f in enumerate(l[2]):
                    if f[3]: y = copy.deepcopy(x); y.groups[i].lines[j][2][q] = f[:3] + (None,); yield y
            if g.use: y = copy.deepcopy(x); y.groups[i].use = False; yield y
            for j in range(len(g.lines)):
                if len(g.lines) > 1 and not any(f[0] == 'sum' for f in g.lines[j][2]): y = copy.deepcopy(x); del y.groups[i].lines[j]; yield y
                for k in range(1, len(g.lines[j][2])):
                    if g.lines[j][2][k][0] == 'src': y = copy.deepcopy(x); del y.groups[i].lines[j][2][k]; yield y
        for i, (s, g) in enumerate(x.sums):
            if any(o[0] == 'put' and o[1] == s.name for o in x.ops): continue
            if any(s.name in c[0] for t, _ in x.sums for c in t.clauses) or any(f[1] == s.name for h in x.groups for l in h.lines for f in l[2]): continue
            y = copy.deepcopy(x)
            s2, g2 = y.sums.pop(i)
            g2.sums.remove(s2)
            g2.free = [z for z in g2.free if z is not s2]
            for l in g2.lines: l[2][:] = [f for f in l[2] if f[1] is not s2]
            yield y
    try:
        if not bad(m): return None
        while True:
            for y in smaller(m):
                if bad(y): m = y; break
            else: break
        return m, run_ours(m.source(), d, emu, m.std())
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
    tmp = os.path.join(ROOT, 'cobol', 'out')
    os.makedirs(tmp, exist_ok=True)
    if a.cmd == 'show':
        m = Report(a.seed)
        print(m.source() + '\n'.join('*> ' + x for x in m.expect()))
        return 0
    if a.cmd == 'reduce':
        x = reduce(a.seed, a.emu, tmp)
        if not x: print('seed %d does not fail' % a.seed); return 0
        m, got = x
        text = m.source() + ''.join('*> want %s\n' % l for l in m.expect()) + ''.join('*> got  %s\n' % l for l in got)
        if a.o: open(a.o, 'w').write(text)
        print(text, end='')
        return 1
    bad = skipped = 0
    with cf.ThreadPoolExecutor(a.j) as ex:
        for s, why in ex.map(lambda s: check(s, a.emu, tmp), range(a.s, a.s + a.n)):
            if why == 'skip': skipped += 1
            elif why: bad += 1; print('seed %d: %s' % (s, why), flush=True)
    print('cobrpt: %d reports, %d wrong%s' % (a.n, bad, ', %d with no one answer' % skipped if skipped else ''))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
