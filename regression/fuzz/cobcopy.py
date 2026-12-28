#!/usr/bin/env python3
"""cobcopy.py -- random COPY REPLACING and REPLACE statements (cobol ISSUES-175).

Library texts of data-names, literals, numbers, subscripts and :TAG:- names,
copied into the middle of DISPLAY statements with REPLACING phrases of every
kind -- pseudo-text, words, literals, identifiers, LEADING and TRAILING partial
words, empty replacements -- library texts that copy others, and REPLACE,
ALSO, LAST OFF and OFF over the lot.  Every name a replacement can make is
declared, and its value is itself, so the output is the text the compiler
read.  The model is 7.2.3.4 and 7.2.4.4 of the 2023 text over text-words.

  cobcopy.py run [-n N] [-s FIRST] [-j J] [--emu E]
  cobcopy.py show SEED
  cobcopy.py reduce SEED [-o F]
"""
import sys, random, re, itertools
import cobfn

PARTS = ['aa', 'bb', 'cc']
NAMES = PARTS + ['-'.join(p) for n in (2, 3) for p in itertools.product(PARTS, repeat=n)]
TOK = re.compile(r'''[xX]"[^"]*"|"(?:[^"]|"")*"|'(?:[^']|'')*'|[():]|[^\s():"';,]+|[;,]''')


class Again(Exception): pass


def words(t):                                   # text-words: (as written, space before)
    t = re.sub(r'\*>.*', ' ', t); out, end = [], 0
    for m in TOK.finditer(t):
        sp = m.start() > end or m.start() == 0; end = m.end(); out.append((m[0], sp))
    return out


def key(w):                                     # what a text-word is compared as
    if w[0] in '"\'': return ('lit', w[1:-1].replace(w[0] * 2, w[0]))
    return w.upper()


def apply(ws, ops):                             # 7.2.3.4 rule 9
    out, i = [], 0
    while i < len(ws):
        w, sp = ws[i]
        if w in ',;': out.append(('', True)); i += 1; continue
        for kind, a, b in ops:
            if kind == 'whole':
                pat, j, n = [key(x) for x, _ in a if x not in ',;'], i, 0
                while n < len(pat) and j < len(ws):
                    if ws[j][0] in ',;': j += 1; continue
                    if key(ws[j][0]) != pat[n]: break
                    n += 1; j += 1
                if n == len(pat):
                    out += [(x, s if k else sp) for k, (x, s) in enumerate(b)] or [('', sp)]
                    if not b and j < len(ws) and sp: ws = ws[:j] + [(ws[j][0], True)] + ws[j + 1:]
                    i = j; break
            else:
                u, p = w.upper(), a.upper()
                if w[0] in '"\'' or w in '():' or len(u) < len(p): continue
                if u.startswith(p) if kind == 'leading' else u.endswith(p):
                    x = b + w[len(p):] if kind == 'leading' else w[:-len(p)] + b
                    out.append((x, sp)); i += 1; break
        else: out.append((w, sp)); i += 1
    return out


def text(ws): return ''.join((' ' if s else '') + w for w, s in ws)


def value(ws):                                  # what DISPLAY of these operands prints
    t = [w for w, _ in words(text(ws)) if w not in ',;']; out, i = '', 0
    if not t: raise Again
    def num(k):
        if k < len(t) and t[k].isdigit(): return int(t[k])
        raise Again
    while i < len(t):
        w = t[i]; i += 1
        if w[0] in '"\'': out += key(w)[1]; continue
        if re.fullmatch('[xX]"41"', w): out += 'A'; continue
        if w.isdigit(): out += w; continue
        n = w.lower(); par = i < len(t) and t[i] == '('
        if n == 'tt' and par:
            k = num(i + 1)
            if not 1 <= k <= 9 or t[i + 2:i + 3] != [')']: raise Again
            out += 't%d' % k; i += 3; continue
        if n not in NAMES: raise Again
        v = n.upper()
        if par:
            a, b = num(i + 1), num(i + 3)
            if t[i + 2] != ':' or t[i + 4:i + 5] != [')'] or not 1 <= a <= len(v) or not 1 <= b <= len(v) - a + 1: raise Again
            v = v[a - 1:a - 1 + b]; i += 5
        out += v
    if len(out) > 400: raise Again
    return out


class Prog:
    def __init__(self, seed):
        r = self.r = random.Random(seed); self.std = r.choice([85, 2002, 2014, 2023])
        self.files, self.books, self.stmts = {}, {}, []
        for i in range(r.randint(2, 4)): self.book('bk%d' % (i + 1))
        for k in range(r.randint(8, 16)):
            for _ in range(200):
                try: self.stmts.append(self.statement(k + 1)); break
                except (Again, IndexError): pass
        self.answer = [o for s in self.stmts for o in s[1]]

    def case(self, w): return w if self.r.random() < .7 or w[0] in '"\'' else self.r.choice([w.upper(), w.capitalize()])

    def item(self, tags=True):
        r = self.r; x = r.random()
        if x < .5: return self.case(r.choice(NAMES if r.random() < .5 else PARTS))
        if x < .6: return self.case(r.choice(PARTS)) + r.choice(['', ' ']) + '(%d%s:%s%d)' % (r.randint(1, 2), r.choice(['', ' ']), r.choice(['', ' ']), r.randint(1, 2))
        if x < .7: return 'tt' + r.choice(['', ' ']) + '(%d)' % r.randint(1, 3)
        if x < .8: return r.choice(['"aa"', "'aa'", '"b""b"', "'b\"b'", '"AA"', '"b, c"', 'x"41"', '"(1:2)"', '"a  b"', "'it''s'", '"it\'s"'])
        if x < .88: return r.choice(['1', '2', '3', '12', '21'])
        if tags: return r.choice([':T:', ':U:']) + r.choice(['-aa', '-bb', '-aa-cc', ''])
        return 'aa'

    def lib(self, n, tags=True):
        r = self.r; t = ''
        for i in range(n):
            t += self.item(tags) + r.choice([' '] * 7 + [', ', '; ', '   ', '\n    ', '\n', ' *> aa bb "x\n   ', ',\n'])
        return t.rstrip(' ,;') if '*>' not in t.rsplit('\n', 1)[-1] else t + '\n'

    def ops(self, only=False):                              # REPLACING operands: their text and what they are
        r = self.r; T, O = [], []; only = only or self.std >= 2023       # (2023 E.2 item 1 took the others out)
        for _ in range(r.choice([1, 1, 2, 2, 3, 4])):
            x = r.random()
            def pseudo(lo, hi):
                t = r.choice(['', ' ']) + r.choice([' ', '  ', ', ', '\n   ']).join(self.item() if r.random() < .8 else r.choice(['(', ')', ':', '(1:', ':2)', '-cc', 'aa']) for _ in range(r.randint(lo, hi))) + r.choice(['', ' '])
                return t
            if x < .3 and self.std >= 2002:
                k = r.choice(['leading', 'trailing']); a = r.choice(['aa', 'bb', 'aa-', 'bb-', 'a', 'aa-bb'] if k == 'leading' else ['cc', '-cc', '-aa', 'a', '-bb-cc', 'bb'])
                b = r.choice(['', 'cc', 'bb-cc', 'cc-' if k == 'leading' else '-cc'] + (['aa-'] if k == 'leading' else ['-bb'])); a = self.case(a)
                T.append('%s ==%s== by ==%s==' % (k, a, b)); O.append((k, a, b)); continue
            if x < .55: a = '==%s==' % r.choice([':T:', ':U:', ':t:']); al = words(a.strip('='))
            elif x < .8 or only: t = pseudo(1, 3); a = '==%s==' % t; al = words(t)
            else:
                a = self.item(False)
                while ':' in a and a[0] not in '"\'': a = self.item(False)
                al = words(a)
            if only or r.random() < .6 or a[:2] == '==': t = pseudo(0 if r.random() < .2 else 1, r.choice([1, 1, 2])); b = '==%s==' % t; bl = words(t)
            else:
                b = self.item(False)
                while ':' in b and b[0] not in '"\'': b = self.item(False)
                bl = words(b)
            if not [w for w, _ in al if w not in ',;']: raise Again
            T.append('%s by %s' % (a, b)); O.append(('whole', al, bl))
        return r.choice(['\n        ', ' ']).join(T), O

    def book(self, name):
        r = self.r
        for _ in range(100):
            a = self.lib(r.randint(2, 7)); ws = words(a)
            if self.books and r.random() < .35:
                n = r.choice(list(self.books)); b = self.lib(r.randint(1, 3)); a += '\n copy %s.\n ' % n + b; ws += [('', True)] + self.books[n] + [('', True)] + words(b)
            self.books[name] = ws; self.files[name + '.cpy'] = a + '\n'; return

    def copy(self):
        r = self.r; n = r.choice(list(self.books)); ws = self.books[n]
        if r.random() < .8: t, o = self.ops(); return 'copy %s replacing %s.' % (n, t), apply([(w, s) for w, s in ws if w], o)
        return 'copy %s.' % n, ws

    def statement(self, k):
        r = self.r; L, ws, active, queue, out = ['display "%d"' % k + '.'], [], None, [], [str(k)]
        for _ in range(r.choice([1, 2, 2, 3])):
            x = r.random()
            if x < .55:
                also = self.std >= 2002 and r.random() < .5; t, o = self.ops(True)      # (REPLACE: pseudo-text only)
                L.append('replace %s%s.' % ('also ' * also, t))
                if also and active is not None: queue.append(active); active = o + active
                else: active, queue = o, []
            elif x < .7:
                last = self.std >= 2002 and r.random() < .6; L.append('replace %soff.' % ('last ' * last))
                if last and active is not None: active = queue.pop() if queue else None
                elif not last: active, queue = None, []
            t, w = '    display ', []
            for _ in range(r.choice([1, 1, 2])):
                if r.random() < .7: a, b = self.copy(); t += a + '\n        '; w += [('', True)] + b + [('', True)]
                if r.random() < .5: a = self.lib(r.randint(1, 3), active is not None); t += a + ' '; w += [('', True)] + words(a)
            w = [(x, s) for x, s in glue(w)]
            if active: w = apply(w, active)
            v = value(w)
            L += (t + '\n    .').split('\n'); out.append(v)
        L.append('replace off.')
        return L, out

    def source(self, only=None):
        L = ['identification division.', 'program-id. cpy.', 'data division.', 'working-storage section.', '01 tb value "t1t2t3t4t5t6t7t8t9".', '   05 tt pic xx occurs 9.']
        L += ['01 %s pic x(%d) value "%s".' % (n, len(n), n.upper()) for n in NAMES] + ['procedure division.', 'main-par.']
        for s in only or self.stmts: L += ['    ' + t for t in s[0]]
        return '\n'.join(L + ['    stop run.', ''])

    def about(self, s): return ['%s: %s' % (n, t) for n, t in self.files.items() if any(n[:-4] in l for l in s[0] + list(self.files.values()))]


def glue(ws):                                   # the empty words a deletion left: a space, or nothing
    out, sp = [], False
    for w, s in ws:
        if not w: sp = sp or s; continue
        out.append((w, s or sp)); sp = False
    return out


if __name__ == '__main__':
    cobfn.Prog, cobfn.__doc__ = Prog, __doc__
    sys.exit(cobfn.main('cobcopy'))
