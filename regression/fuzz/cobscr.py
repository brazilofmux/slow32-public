#!/usr/bin/env python3
"""cobscr.py -- random screens (cobol ISSUES-176).

SCREEN SECTIONs of groups, literals, FROM, TO, USING and FROM ... TO items,
OCCURS, LINE and COLUMN absolute, PLUS, MINUS, from an item or left out,
attributes and colours at every level, AUTO, REQUIRED, FULL, SECURE,
JUSTIFIED and BLANK WHEN ZERO; BLANK LINE and ERASE, on an item or as one;
BELL as one; DISPLAY and ACCEPT of the screen or of a group
in it, placed by AT or not, with keys that type, move between the fields and
end the ACCEPT in every way; CURSOR, CRT STATUS and ON EXCEPTION.  The output is
read by a small terminal here, and its cells, the items, the status and the
cursor are compared with a model from 13.9, 13.17, 13.18, 9.2 and 14.9.1 of
the 2023 text and the rulings of cobol/docs/conformance/screen.md.  Editing
within a field is only touched: cobol/tests/scredit-differential.sh has it.

  cobscr.py run [-n N] [-s FIRST] [-j J] [--emu E]
  cobscr.py show SEED
  cobscr.py reduce SEED [-o F]
"""
import sys, random, re
from fractions import Fraction as Fr
import cobfn

ATTR = ['reverse-video', 'underline', 'highlight', 'lowlight', 'blink']      # by rank: one shows
SGR = {7: 0, 4: 1, 1: 2, 2: 3, 5: 4}
ANSI = [0, 4, 2, 6, 1, 5, 3, 7]
KEY = {'tab': '\t', 'btab': '\33[Z', 'enter': '\r', 'up': '\33[A', 'down': '\33[B', 'home': '\33[H', 'left': '\33[D', 'right': '\33[C', 'esc': '\33\33',
       'pgup': '\33[5~', 'pgdn': '\33[6~', 'f1': '\33OP', 'f3': '\33OR', 'f7': '\33[18~', 'f12': '\33[24~'}
STAT = {'f1': 1001, 'f3': 1003, 'f7': 1007, 'f12': 1012, 'pgup': 2001, 'pgdn': 2002, 'esc': 2005}


def signed(r, word, n):
    """PLUS or MINUS before a number or an item: the word, or its sign, apart or beside a number (2023 13.18.35.3 rule 1)"""
    sign = '+' if word == 'plus' else '-'
    x = r.random()
    if x < .5: return ' ' + word + n
    return ' ' + sign + (n.strip() if x > .75 and n.strip().isdigit() else ' ' + n.strip())

class Again(Exception): pass


def wipe(c, y, x, below):                       # the cells from here to the end of the line, or of the screen
    for k in [k for k in c if k[0] == y and k[1] >= x or below and k[0] > y]: del c[k]


class Term:                                     # what a terminal shows of the stream
    def __init__(self): self.c = {}; self.y = self.x = 1; self.a, self.f, self.b = None, 9, 9

    def feed(self, s):
        i = 0
        while i < len(s):
            m = re.compile(r'\x1b\[([?0-9;]*)([ -/]*)([@-~])').match(s, i)
            if m:
                i = m.end(); p, k = m[1], m[3]; n = [int(x or 0) for x in p.split(';')] if '?' not in p else []
                if k == 'H': self.y, self.x = (n + [1, 1])[:2] if p else (1, 1)
                elif k == 'J' and n[0] == 2: self.c = {}
                elif k in 'JK': wipe(self.c, self.y, self.x, k == 'J')
                elif k == 'm':
                    for v in n:
                        if v == 0: self.a, self.f, self.b = None, 9, 9
                        elif v in SGR: self.a = SGR[v]
                        elif 30 <= v <= 39: self.f = v - 30
                        elif 40 <= v <= 49: self.b = v - 40
                continue
            ch = s[i]; i += 1
            if ch == '\n': self.y += 1; self.x = 1
            elif ch == '\r': self.x = 1
            elif ch >= ' ':
                if self.x > 80: self.y += 1; self.x = 1
                self.c[self.y, self.x] = (ch, self.a, 7 if self.f == 9 else self.f, 0 if self.b == 9 else self.b); self.x += 1      # (white on black is the default: docs/SPEC.md 8.13)


def picture(c):                                 # the cells as lines
    out = []
    for y in sorted({k[0] for k in c}):
        t, at = [' '] * 90, []
        for x in range(1, 91):
            v = c.get((y, x))
            if not v: continue
            ch, a, f, b = v; t[x - 1] = ch
            look = (a if ch != ' ' or a in (0, 1) else None, f if ch != ' ' or a in (0, 1) else 7, b)
            if look != (None, 7, 0): at.append((x, look))
        s = ''.join(t).rstrip(); runs = []
        for x, l in at:
            if runs and runs[-1][1] == x - 1 and runs[-1][2] == l: runs[-1][1] = x
            else: runs.append([x, x, l])
        if s or runs: out.append('%2d|%s| %s' % (y, s, ' '.join('%d-%d:%s' % (a, b, '/'.join('-' if q is None else str(q) for q in l)) for a, b, l in runs)))
    return out


class Item:                                     # working storage
    def __init__(self, name, kind, n, d, val, occ=0): self.name, self.kind, self.n, self.d, self.occ = name, kind, n, d, occ; self.val = val

    def decl(self):
        o = ' occurs %d' % self.occ if self.occ else ''
        return 'pic x(%d)%s' % (self.n, o) if self.kind == 'x' else 'pic %s9(%d)%s%s%s' % ('s' if self.kind == 's' else '', self.n, 'v9(%d)' % self.d if self.d else '', ' comp-3' if self.n == 4 else '', o)

    def put(self, k, v):                        # v text or a number, by MOVE
        if self.kind == 'x': self.val[k] = v[:self.n].ljust(self.n)
        else:
            m = abs(v) * 10 ** self.d; m = m.numerator // m.denominator % 10 ** (self.n + self.d); self.val[k] = Fr(m if v >= 0 or self.kind != 's' else -m, 10 ** self.d)


def edit(p, v, bwz):                            # the pictures here: 9(n), z..9[.99], -..9[.99]
    kind, n, d = p; m = abs(v) * 10 ** d; m = m.numerator // m.denominator
    whole = 10 ** (n if kind != '-' else n - 1); neg = v < 0; m %= whole * 10 ** d
    w = n + (d + 1 if d else 0)
    if bwz and m == 0: return ' ' * w
    i, f = m // 10 ** d, m % 10 ** d
    s = '%0*d' % (n, i) if kind == '9' else ('-' if neg and m and kind == '-' else '') + '%d' % i
    return s.rjust(n) + ('.%0*d' % (d, f) if d else '')


def pictext(p):
    if p[0] == 'x': return 'x(%d)' % p[1]
    if p[0] == 'a': return 'a(%d)' % p[1]
    if p[0] == '9': return '9(%d)' % p[1]
    return ('z(%d)9' % (p[1] - 1) if p[0] == 'z' else '-(%d)9' % (p[1] - 1)) + ('.' + '9' * p[2] if p[2] else '')


class Slot: pass


class Scene:                                    # one statement: a screen of its own and what is done with it
    def __init__(self, m, k):
        self.m, self.k = m, k; r = self.r = m.r; self.items, self.nin = [], 0
        self.scr, self.lines = 'sc%d' % k, []; self.groups = {}; self.std = m.std
        self.slots = []; self.prev = None; self.names = 0; self.idents = []
        look = self.look(.15); t, flags = self.flagtext(.08)
        self.lines.append('01 %s%s%s.' % (self.scr, self.looktext(look), t))
        for _ in range(r.randint(1, 5)):
            if r.random() < .35: self.group(look, flags)
            else: self.entry('   05', look, flags, None)
        self.groups[self.scr] = (0, len(self.slots))
        if not self.slots: raise Again
        self.inputs = [s for s in self.slots if s.how in ('to', 'using', 'fromto')]
        ov = self.overlap(self.slots)
        if ov and self.inputs: raise Again

    def overlap(self, slots):
        seen = set(); bad = False
        for s in slots:
            c = {(s.line, x) for x in range(s.col, s.col + s.w)}; bad = bad or bool(c & seen); seen |= c
        return bad

    def look(self, p):
        r = self.r; a = {x for x in ATTR if r.random() < p}
        if {'highlight', 'lowlight'} <= a: a.discard('lowlight')
        return a, r.randint(0, 7) if r.random() < p else None, r.randint(0, 7) if r.random() < p else None

    def looktext(self, l):
        a, f, b = l; t = sorted(a)
        for w, v in (('foreground-color', f), ('background-color', b)):
            if v is None: continue
            t.append('%s%s %s' % (w, self.r.choice(['', ' is']), v if self.r.random() < .8 or self.std < 2002 else self.ident('9', v)))
        self.r.shuffle(t); return ''.join(' ' + x for x in t)

    def ident(self, pic, v): n = 'd%d-%d' % (self.k, len(self.idents)); self.idents.append('01 %s pic %s value %d.' % (n, pic, v)); return n

    def under(self, a, b): return a[0] | b[0], b[1] if b[1] is not None else a[1], b[2] if b[2] is not None else a[2]

    def flagtext(self, p):
        f = {x for x in ('auto', 'required', 'full') if self.r.random() < p}
        return ''.join(' ' + x for x in sorted(f)), f

    def group(self, look, flags):
        r = self.r; self.names += 1; name = 'g%d-%d' % (self.k, self.names); l = self.look(.2); t, f = self.flagtext(.1); at = ''; anchor = None
        if r.random() < .6 or not self.slots:
            anchor = (r.randint(1, 18), r.randint(1, 40) if r.random() < .5 else None); at = ' line %d' % anchor[0] + (' column %d' % anchor[1] if anchor[1] else '')
        self.lines.append('   05 %s%s%s%s.' % (name, at, self.looktext(l), t)); a = len(self.slots)
        for i in range(r.randint(1, 4)): self.entry('      10', self.under(look, l), flags | f, anchor if i == 0 else None)
        self.groups[name] = (a, len(self.slots))

    def place(self, anchor, occ):               # LINE and COLUMN: the text, and a function of the slot before
        r = self.r; first = self.prev is None and not anchor; line = col = None; lt = ct = ''; num = lambda v, w: ' %d' % v if r.random() < .85 or self.std < 2002 else ' ' + self.ident('99', v)
        if anchor:
            line, col = ('abs', anchor[0]), ('abs', anchor[1]) if anchor[1] else None
            if not col and r.random() < .5: v = r.randint(1, 30); ct = ' col' + num(v, 0); col = ('abs', v)
            return ct, line, col
        x = r.random()
        if x < .35 or first and x < .8: v = r.randint(1, 20); line = ('abs', v); lt = r.choice([' line', ' line number is']) + num(v, 0)
        elif x < .65 and not first: v = r.randint(1, 3); line = ('plus', v); lt = ' line' + signed(r, 'plus', num(v, 0))
        elif x < .7 and not first: line = ('minus', 1); lt = ' line' + signed(r, 'minus', ' 1')
        y = r.random()
        if y < .4: v = r.randint(1, 60); col = ('abs', v); ct = r.choice([' column', ' col', ' column number is']) + num(v, 0)
        elif y < .7 and not first: v = r.randint(1, 5); col = ('plus', v); ct = ' column' + signed(r, 'plus', num(v, 0))
        elif y < .75 and not first: v = r.randint(0, 3) + 1; col = ('minus', v); ct = ' column' + signed(r, 'minus', num(v, 0))
        if occ and not (line and line[0] == 'plus' or col and col[0] == 'plus' or not line and not col): raise Again
        if occ and line and col and line[0] == col[0] == 'abs': raise Again
        return (lt + ct if r.random() < .8 else ct + lt), line, col

    def at(self, line, col):
        p = self.prev or (1, 0); y = p[0] if not line else line[1] if line[0] == 'abs' else p[0] + (line[1] if line[0] == 'plus' else -line[1])
        x = (1 if line else p[1] + 1) if not col else col[1] if col[0] == 'abs' else p[1] + (col[1] if col[0] == 'plus' else -col[1])
        return y, x

    def item(self, kind, n, d, occ):
        r = self.r; name = 'v%d-%d' % (self.k, len(self.items)); v = []
        for _ in range(occ or 1):
            if kind == 'x': v.append(''.join(r.choice('abcXYZ019 -') if r.random() < .85 else ' ' for _ in range(r.randint(0, n))).ljust(n))
            else: x = Fr(r.choice([0, 1, r.randint(0, 10 ** (n + d) - 1), r.randint(0, 99)]) % 10 ** (n + d), 10 ** d); v.append(-x if kind == 's' and r.random() < .4 else x)
        it = Item(name, kind, n, d, v, occ); self.items.append(it); return it

    def entry(self, lev, look, flags, anchor):
        for _ in range(40):
            save = self.prev, len(self.slots), len(self.items), len(self.idents)
            try: return self.entry1(lev, look, flags, anchor)
            except Again: self.prev = save[0]; del self.slots[save[1]:], self.items[save[2]:], self.idents[save[3]:]
        raise Again

    def entry1(self, lev, look, flags, anchor):
        r = self.r; occ = r.randint(2, 4) if r.random() < .15 and not anchor and self.slots else 0
        pos, line, col = self.place(anchor, occ); l = self.look(.15); lt = self.looktext(l); L = self.under(look, l); x = r.random(); t = ''; F = set(); it = src = None; bwz = just = False
        clr = r.choice(['line', 'eol', 'eos']) if r.random() < .12 else None
        if r.random() < .08: how, v, p = 'bare', '', ('x', 0, 0); clr = None if r.random() < .2 else clr or 'line'; t = '' if clr else r.choice([' bell', ' beep'])
        elif x < .4: how = 'value'; v = ''.join(r.choice('abcdeFGH 12:') for _ in range(r.randint(1, 9))); v = v[:-1] + '.'; p = ('x', len(v), 0); t = ' value "%s"' % v
        else:
            how = r.choice(['from', 'from', 'using', 'using', 'to', 'fromto']); y = r.random()
            if how == 'fromto' and (self.std < 2002 or occ): how = 'using'
            if y < .5 or how in ('to', 'fromto'): n = r.randint(1, 8); p = (r.choice('xxxa') if how != 'from' else 'x', n, 0); it = self.item('x', r.choice([n, n, n + 2, max(1, n - 2)]), 0, occ)
            elif y < .7: n = r.randint(1, 5); p = ('9', n, 0); it = self.item('9', r.choice([n, n, n + 1, max(1, n - 1)]), 0, occ)
            else: n, d = r.randint(2, 5), r.choice([0, 1, 2]); p = (r.choice('z-'), n, d); it = self.item('s' if p[0] == '-' else '9', r.choice([n - 1, n]) or 1, r.choice([d, d, 2]), occ)
            if how == 'using' and p[0] in 'z-' and (it.d > d or it.n > n - (p[0] == '-')): raise Again      # (what is stored back is the picture's digits: kept to the simple case)
            if p[0] == 'a':                     # the content must be letters
                it.val = [''.join(r.choice('abcXY ') for _ in range(it.n)) for _ in it.val]
            if how == 'fromto': src = self.item('x', r.choice([n, n + 1]), 0, 0); t = ' from %s to %s' % (src.name, it.name); src.val = [''.join(c if c.isalpha() else ' ' for c in v) if p[0] == 'a' else v for v in src.val]
            else: t = ' %s %s' % (how, it.name)
            if p[0] != 'x' and p[0] != 'a' and r.random() < .15 and how == 'from': bwz = True; t += ' blank when zero'
            if how != 'from':
                F = {q for q in ('auto', 'required', 'full', 'secure') if r.random() < (.3 if q == 'auto' else .12)}
                if p[0] in 'xa' and r.random() < .12 and not (F | flags) & {'full'}: just = True; t += ' justified right'
                if p[0] not in 'xa': F -= {'secure'}
                t += ''.join(' ' + q for q in sorted(F)); F = F | flags
                if just: F.discard('full')
            t = ' pic %s' % pictext(p) + t
        if clr: t = r.choice([{'line': ' blank line', 'eol': r.choice([' erase eol', ' erase end of line']), 'eos': r.choice([' erase eos', ' erase end of screen'])}[clr] + t, t + {'line': ' blank line', 'eol': ' erase eol', 'eos': ' erase eos'}[clr]])
        w = p[1] + (p[2] + 1 if p[2] else 0)
        for i in range(occ or 1):
            y, c = self.at(line, col)
            if not 1 <= y <= 22 or not 1 <= c or c + w - 1 > 80: raise Again
            s = Slot(); s.line, s.col, s.w, s.p, s.how, s.it, s.src, s.i, s.look, s.F, s.bwz, s.just, s.lit, s.clr = y, c, w, p, how, it, src, i, L, F, bwz, just, v if how in ('value', 'bare') else None, clr
            self.slots.append(s); self.prev = (y, c + w - 1)
        self.lines.append(lev + pos + lt + t + (' occurs %d' % occ if occ else '') + '.')

    # ---- the model's screen
    def shown(self, s, acc=False):
        if s.how in ('value', 'bare'): return s.lit
        if s.how == 'to': return ' ' * s.w
        v = (s.src or s.it).val[0 if s.src else s.i]
        if s.just: return v[-s.w:].rjust(s.w)       # (a MOVE to a JUSTIFIED item: 13.18.32)
        if s.p[0] in 'xa': return v[:s.w].ljust(s.w)
        return edit(s.p, v, s.bwz)

    def paint(self, g, s, text, off, n=0):
        a, f, b = s.look; rank = min([ATTR.index(x) for x in a], default=None)
        if 'secure' in s.F: text = ('*' * max(n, len(text.rstrip()))).ljust(len(text))
        for i, ch in enumerate(text): g[s.line + off[0], s.col + i + off[1]] = (ch, rank, ANSI[f] if f is not None else 7, ANSI[b] if b is not None else 0)

    def act(self, g):                           # one DISPLAY or ACCEPT: its lines, keys, and the output
        r = self.r; name = r.choice(list(self.groups)); a, b = self.groups[name]; S = self.slots[a:b]; off = (0, 0); at = ''
        if self.std >= 2002 and r.random() < .15: off = (r.randint(0, 2), r.randint(0, 3)); at = ' at line %d column %d' % (off[0] + 1, off[1] + 1)
        if any(s.col + s.w - 1 + off[1] > 80 for s in S): off, at = (0, 0), ''
        I = [s for s in S if s in self.inputs]; exc = 'move "E" to exf'; L, keys = [], ''; exf = 'N'; crt = self.crt
        shows = not I or r.random() < .3
        for s in S:
            if shows and s.clr: wipe(g, s.line + off[0], 1 if s.clr == 'line' else s.col + off[1], s.clr == 'eos')      # (ignored on an ACCEPT)
            self.paint(g, s, self.shown(s), off)
        if shows:
            ov = self.overlap(S)
            if self.std >= 2002: L.append('display %s%s on exception %s not on exception move "N" to exf end-display' % (name, at, exc)); exf = 'E' if ov else 'N'
            else: L += ['move "N" to exf', 'display %s%s' % (name, at)]
        else:
            start = None
            if r.random() < .4: s = r.choice(I); start = (s.line + off[0], s.col + off[1] + r.randint(0, s.w - 1))
            elif r.random() < .3: start = (23, 1)
            self.cur = '%03d%03d' % (start or (0, 0)); L.append('move "%s" to cur' % self.cur)
            L += ['accept %s%s on exception %s not on exception move "N" to exf end-accept' % (name, at, exc)]
            keys = self.type(g, I, off, start); exf = 'E' if self.crt != '0000' else 'N'
        L.append('perform show-%d' % self.k)
        out = picture(g) + ['%s %s %s %s' % (exf, self.crt, self.cur, self.values())]
        return L, keys, out

    def values(self): return ' '.join('[%s]' % (v if t.kind == 'x' else '%d' % abs(v * 10 ** t.d) if v >= 0 else '-%d' % abs(v * 10 ** t.d)).replace(' ', '_') for t in self.items for v in t.val)

    def type(self, g, I, off, start):           # random keys, and what the fields make of them
        r = self.r; E = []
        for s in I:
            e = Slot(); e.s = s; e.num = s.p[0] not in 'xa'; e.t = list(self.shown(s)); E.append(e); e.pos = 0; e.typed = ''; e.neg = e.sign = False; e.end = 0; e.off = e.last = False
        c = 0; keys = ''; quick = r.random() < .2
        def ln(e): return max(len(''.join(e.t).rstrip()), e.end)      # (a space typed is data)
        def enter(e, last=False):
            e.pos = 0; e.typed = ''; e.neg = e.sign = False; e.off = False; e.last = last and e.num and e.s.p[2]
            if last and not e.num: e.pos = min(ln(e), e.s.w - 1)
        def cap(e): return e.s.p[1] - (e.s.p[0] == '-')
        def show(e): self.paint(g, e.s, ''.join(e.t), off, 0 if e.num else ln(e))
        def ok(e):
            t = ''.join(e.t); F = e.s.F
            if e.num:
                z = not re.search('[1-9]', t)
                if 'required' in F and z: return False
                return not ('full' in F and not z and e.s.p[0] in 'z-' and sum(q.isdigit() for q in t) < cap(e) + e.s.p[2])
            if 'required' in F and not t.strip(): return False
            return not ('full' in F and t.strip() and (t[0] == ' ' or t[-1] == ' '))
        def leave(e):
            if e.s.just: x = ''.join(e.t).rstrip(); e.t = list(x.rjust(e.s.w)); show(e)
        if start:
            for i, e in enumerate(E):
                if e.s.line + off[0] == start[0] and e.s.col + off[1] <= start[1] < e.s.col + off[1] + e.s.w:
                    c = i
                    if not e.num: e.pos = min(start[1] - e.s.col - off[1], ln(e), e.s.w - 1)
        def go(i, last=False): nonlocal c; i == c or leave(E[c]); c = i; enter(E[c], last)
        n = 0
        while True:
            e = E[c]; n += 1; x = r.random()
            if n == 1 and getattr(self.m, 'esc', False): k = 'enter'; self.m.esc = False        # (Escape and what follows it may be one key)
            elif n > 40: k = 'f3'
            elif quick or x < .08: k = 'enter'
            elif x < .10: k = r.choice(['f1', 'f3', 'f7', 'f12', 'pgup', 'pgdn'])
            elif x < .105: k = 'esc'
            elif x < .25: k = r.choice(['tab', 'tab', 'down', 'btab', 'up', 'home'])
            elif x < .32 and not e.num: k = r.choice(['left', 'right'])
            elif e.num and e.s.p[2] and (e.last or len(e.typed) >= cap(e)): k = 'tab'      # (the fraction: scrnum's own tests)
            elif e.num and r.random() < .15: k = r.choice('---+')
            elif e.num and r.random() < .9: k = r.choice('0123456789' if e.s.p[0] == '9' or e.typed else '123456789')
            else: k = r.choice('abcdxyZ' if e.num else 'abcdxyZ 05')
            keys += KEY.get(k, k); stat = '0000'
            if k in STAT:
                stat = STAT[k]
                if k == 'esc': keys = keys[:-1]; self.m.esc = True
                break
            if k == 'enter':
                if ok(e): break
            elif k in ('tab', 'down', 'btab', 'up', 'home'):
                if ok(e): go((c + 1) % len(E) if k in ('tab', 'down') else 0 if k == 'home' else (c - 1) % len(E))
            elif k == 'left':
                e.off = False
                if e.pos: e.pos -= 1
                elif c and ok(e): go(c - 1, True)
            elif k == 'right':
                if not e.off and e.pos < ln(e):
                    if e.pos < e.s.w - 1: e.pos += 1
                    else: e.off = True
                elif c + 1 < len(E) and ok(e): go(c + 1)
            else:
                if e.num and k in '+-':         # the sign, of the value there or of the number typed next
                    if e.s.p[0] != '-': continue
                    e.neg, e.sign = k == '-', True; t = ''.join(e.t).replace(' ', '').lstrip('-')
                    v = Fr(int(e.typed)) if e.typed else Fr(t or 0)
                    e.t = list(edit(e.s.p, -v if e.neg else v, False)); show(e); continue
                if e.num and not k.isdigit() or e.s.p[0] == 'a' and not (k.isalpha() or k == ' '): continue
                if e.num:                       # docs/screen.md, "natural entry": the digits push left from the point
                    if len(e.typed) >= cap(e): continue
                    if not e.typed and not e.sign: e.neg = False
                    e.typed += k; e.t = list(edit(e.s.p, Fr(-int(e.typed) if e.neg else int(e.typed)), False)); last = len(e.typed) == cap(e) and not e.s.p[2]
                else: e.t[e.pos] = k; last = e.off = e.pos == e.s.w - 1; e.end = max(e.end, e.pos + 1)
                show(e)
                if not last: e.pos += 1
                elif 'auto' in e.s.F and ok(e):
                    if c + 1 < len(E): go(c + 1)
                    else: break
        e = E[c]; self.cur = '%03d%03d' % (e.s.line + off[0], e.s.col + off[1] + (e.pos if not e.num else self.numcur(e, cap(e)))); self.crt = '%s' % stat
        if k == 'esc': return keys
        leave(e)
        for e in E:
            if e.num:
                t = ''.join(e.t).strip(); e.s.it.put(e.s.i, Fr(t.replace(' ', '')) if t else Fr(0))
            else: e.s.it.put(e.s.i, ''.join(e.t))
        return keys

    def numcur(self, e, cap):                   # on the point, the last column without one; past it when the integer part is full
        n, d = e.s.p[1:]
        if e.last: return e.s.w - 1                 # (come into by Left: on the last digit)
        return n - 1 if not d else n + (len(e.typed) >= cap)

    def build(self):
        self.crt, self.cur = '0000', '000000'; g = {}; L, K, O = [], '', []
        self.init = [(i, list(i.val)) for i in self.items]
        L = self.setup() + ['move "0000" to crt-st move "000000" to cur', 'display "@@cls@@"', 'display cls']
        for _ in range(self.r.randint(1, 4)):
            if self.r.random() < .3 and self.items:
                i = self.r.choice(self.items); j = self.r.randrange(len(i.val)); i.val[j] = i.val[self.r.randrange(len(i.val))] if self.r.random() < .3 else (Fr(0) if i.kind != 'x' else ' ' * i.n)
                sub = '(%d)' % (j + 1) if i.occ else ''; v = i.val[j]
                L.append('move %s to %s%s' % ('"%s"' % v if i.kind == 'x' else ('-' if v < 0 else '') + '%d.%02d' % divmod(int(abs(v) * 100), 100), i.name, sub))
            a, k, o = self.act(g); L += a; K += k; O += o
        return L, O, K


class Prog:
    def __init__(self, seed):
        r = self.r = random.Random(seed); self.std = r.choice([85, 2002, 2014, 2023]); self.stmts = []
        for k in range(r.randint(3, 6)):
            for _ in range(300):
                try: s = Scene(self, k + 1); L, O, K = s.build(); self.stmts.append((L, O, K, s)); break
                except Again: pass
        self.answer = [o for s in self.stmts for o in s[1]]

    def keys(self, only=None): return ''.join(s[2] for s in only or self.stmts)

    def post(self, out):
        t = Term(); res = []; out = out.replace('\7', '')
        parts = re.split(r'@@([^@]*)@@\r?\n', out)
        for i in range(0, len(parts) - 1, 2):
            if parts[i + 1] == 'cls': t = Term(); continue
            t.feed(parts[i]); res += picture(t.c) + [parts[i + 1]]
        return res

    def about(self, s): return s[3].decls() + ['keys %r' % s[2]]

    def source(self, only=None):
        S = [s[3] for s in only or self.stmts]
        L = ['identification division.', 'program-id. scr.', 'environment division.', 'configuration section.', 'special-names.', '    cursor is cur', '    crt status is crt-st.',
             'data division.', 'working-storage section.', '01 cur pic 9(6) value 0.', '01 crt-st pic x(4) value "0000".', '01 exf pic x value "N".', '01 ed pic -(12)9.', '01 line-out pic x(400).', '01 lp pic 9(4).', '01 q pic 99.']
        for s in S: L += s.data()
        L += ['screen section.', '01 cls.', '   05 blank screen foreground-color 7 background-color 0.']
        for s in S: L += s.lines
        L += ['procedure division.', 'main-1.']
        for s in only or self.stmts: L += ['    ' + t for t in s[0]] + []
        L += ['    stop run.']
        L += ['show-num.', '    move 1 to q perform until ed (q:1) not = space add 1 to q end-perform', '    string "[" ed (q:) "] " delimited by size into line-out pointer lp.']
        for s in S: L += s.shower()
        return '\n'.join(L + [''])


def data(self):
    L = list(self.idents)
    for i, v0 in self.init:
        if i.occ:
            L += ['01 t-%s.' % i.name, '   05 %s %s.' % (i.name, i.decl())]
        else: L.append('01 %s %s.' % (i.name, i.decl()))
        L[-1] += ''
    return L


def setup(self):                                # the items' first values
    L = []
    for i, v0 in self.init:
        for j, v in enumerate(v0): L.append('move %s to %s%s' % ('"%s"' % v if i.kind == 'x' else ('-' if v < 0 else '') + '%d.%02d' % divmod(int(abs(v) * 100), 100), i.name, '(%d)' % (j + 1) if i.occ else ''))
    return L


def shower(self):
    L = ['show-%d.' % self.k, '    move 1 to lp move spaces to line-out', '    string "@@" exf " " crt-st " " cur " " delimited by size into line-out pointer lp']
    for i in self.items:
        for j in range(len(i.val)):
            n = i.name + ('(%d)' % (j + 1) if i.occ else '')
            if i.kind == 'x': L.append('    inspect %s replacing all " " by "_" string "[" %s "] " delimited by size into line-out pointer lp inspect %s replacing all "_" by " "' % (n, n, n))
            else: L += ['    compute ed = %s * %d' % (n, 10 ** i.d), '    perform show-num']
    return L + ['    display line-out (1: lp - %d) "@@".' % (2 if self.items else 1)]


Scene.data, Scene.shower, Scene.setup = data, shower, setup
Scene.decls = lambda self: self.data() + self.lines


if __name__ == '__main__':
    cobfn.Prog, cobfn.__doc__ = Prog, __doc__
    sys.exit(cobfn.main('cobscr'))
