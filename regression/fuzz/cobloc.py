#!/usr/bin/env python3
"""cobloc.py -- random locale work for cobol/'s s32-cobc, on a model.

A program names locales in SPECIAL-NAMES in several spellings, starts in one
the environment names (or names wrongly), switches categories with SET LOCALE,
saves and restores locales through pointers, has called programs switch them,
and all the while compares strings with LOCALE-COMPARE and STANDARD-COMPARE and
formats dates and times -- of literals, items, parts and other functions,
alphanumeric and national -- then does more with the exception conditions
checked, until one ends it.

The model follows 2023 8.2, 14.6.6, 14.9.39, 15.51-15.54 and 15.85.  The order
of strings is ICU's, macOS's own library (CLDR 48 there, 46 here: they agree on
what is written here); the patterns and names of months are
cobol/libcob/locale_data.h's, which `icu` holds to ICU's.  Mac only.

    cobloc.py run [-n N] [-s FIRST] [-j JOBS] [--emu E]
    cobloc.py show SEED
    cobloc.py reduce SEED
    cobloc.py icu               the table's patterns and names beside ICU's own
"""
import ctypes as C, datetime, os, random, re, sys, threading, unicodedata
import cobsql
from cobsql import Op, ROOT

# ---- the oracle

try: ICU = C.CDLL('/usr/lib/libicucore.dylib')
except OSError: sys.exit('cobloc.py: no /usr/lib/libicucore.dylib (macOS only)')
for f in ('ucol_open', 'udat_open'): getattr(ICU, f).restype = C.c_void_p
ICU.udat_format.argtypes = [C.c_void_p, C.c_double, C.c_void_p, C.c_int32, C.c_void_p, C.POINTER(C.c_int)]
ICU.udat_open.argtypes = [C.c_int, C.c_int, C.c_char_p, C.c_void_p, C.c_int32, C.c_void_p, C.c_int32, C.POINTER(C.c_int)]
ICU.ucol_strcoll.argtypes = [C.c_void_p, C.c_void_p, C.c_int32, C.c_void_p, C.c_int32]
ICU.ucol_setAttribute.argtypes = [C.c_void_p, C.c_int, C.c_int, C.POINTER(C.c_int)]
ICU.udat_toPattern.argtypes = [C.c_void_p, C.c_int8, C.c_void_p, C.c_int32, C.POINTER(C.c_int)]
LOCK = threading.Lock(); CACHE = {}


def u16(s): b = s.encode('utf-16-le'); return b, len(b) // 2


def opened(kind, loc, arg, make):
    k = (kind, loc, arg)
    if k not in CACHE:
        e = C.c_int(0); CACHE[k] = make(e)
        if e.value > 0 or not CACHE[k]: raise RuntimeError('ICU %s %s: %d' % (kind, loc, e.value))
    return CACHE[k]


def collate(loc, a, b, level=0):
    """-1, 0, 1: at the first level levels, or all and then by code point"""
    def make(e):
        c = ICU.ucol_open(b'root' if loc == 'POSIX' else loc.encode(), C.byref(e))
        for at, v in ((1, 21), (4, 17), (5, (level or 3) - 1 if level < 4 else 2)): ICU.ucol_setAttribute(c, at, v, C.byref(e))
        return c
    with LOCK:
        r = ICU.ucol_strcoll(opened('col', loc, level, make), *u16(a), *u16(b))
    if r == 0 and level in (0, 4):
        x, y = (unicodedata.normalize('NFC', t).encode() for t in (a, b)); r = (x > y) - (x < y)
    return r


def icu_date(loc, pattern, when, styles=None):
    def make(e):
        tz, nz = u16('UTC')
        if styles: return ICU.udat_open(styles[1], styles[0], loc.encode(), tz, nz, None, 0, C.byref(e))
        p, n = u16(pattern); return ICU.udat_open(-2, -2, (b'en' if loc == 'POSIX' else loc.encode()), tz, nz, p, n, C.byref(e))
    with LOCK:
        f = opened('date', loc, pattern or styles, make); out = C.create_string_buffer(600); e = C.c_int(0)
        if when is None: n = ICU.udat_toPattern(f, 0, out, 300, C.byref(e))
        else: n = ICU.udat_format(f, (when - datetime.datetime(1970, 1, 1)).total_seconds() * 1000.0, out, 300, None, C.byref(e))
    return out.raw[:2 * n].decode('utf-16-le')


def table():
    """locale_data.h: name -> (date pattern, time pattern, am, pm, [months, short])"""
    t = open(os.path.join(ROOT, 'cobol', 'libcob', 'locale_data.h')).read()
    S = r'"((?:[^"\\]|\\.)*)"'
    un = lambda s: re.sub(rb'\\([0-7]{3})', lambda m: bytes([int(m[1], 8)]), s.encode()).decode()
    return {m[0]: tuple(un(x) for x in m[1:5]) + ([un(x) for x in re.findall(S, m[5])],) for m in re.findall(r'\{ %s,\n\s+%s, %s, %s, %s,\n\s+\{([^\n]*)\},\n' % (S, S, S, S, S), t)}


TAB = table(); NAMES = list(TAB)
CATS = ['lc_collate', 'lc_ctype', 'lc_messages', 'lc_monetary', 'lc_numeric', 'lc_time']


def spell(r, name):
    """one of the ways to write a locale"""
    if name == 'POSIX': return r.choice(['C', 'POSIX', 'C.UTF-8', 'posix'])
    n = r.choice([name, name.replace('_', '-'), name.upper(), name.lower()])
    if '_' not in name and name not in ('de', 'fr', 'sr') and r.random() < .5: n += r.choice(['-', '_']) + r.choice(['XX', 'SE', 'US'])
    return n + r.choice(['', '', '.UTF-8', '@euro', '.utf8@x'])


def expand(loc, p, y=0, mo=0, d=0, h=0, m=0, s=0):
    """a CLDR pattern, with the table's names: ICU's are of another CLDR (cobloc.py icu)"""
    out, i = '', 0
    while i < len(p):
        if p[i] == "'": j = p.index("'", i + 1); out += p[i + 1:j]; i = j + 1; continue
        j = i
        while j < len(p) and p[j] == p[i]: j += 1
        c, n = p[i], j - i; i = j
        if c == 'a': out += TAB[loc][2 if h < 12 else 3]
        elif c == 'M' and n > 2: out += TAB[loc][4][mo - 1]
        elif c == 'y' and n == 2: out += '%02d' % (y % 100)
        elif c in 'yMdHhms': out += '%0*d' % (n, {'y': y, 'M': mo, 'd': d, 'H': h, 'h': h % 12 or 12, 'm': m, 's': s}[c])
        else: out += c * n
    return out


def fmt_date(loc, t):
    if len(t) != 8 or not t.isdigit() or not t.isascii(): return None
    try: d = datetime.date(int(t[:4]), int(t[4:6]), int(t[6:]))
    except ValueError: return None
    return expand(loc, TAB[loc][0], d.year, d.month, d.day) if d.year >= 1601 else None


def fmt_time(loc, t):
    if len(t) != 6 or not t.isdigit() or not t.isascii(): return None
    h, m, x = int(t[:2]), int(t[2:4]), int(t[4:])
    return expand(loc, TAB[loc][1], h=h, m=m, s=x) if h <= 24 and m <= 59 else None


# ---- the model

class Ends(Exception): pass


class Model:
    def __init__(s, p):
        s.p = p; env = p.env; s.check = False
        def of(v):
            if not v: return None
            w = re.split(r'[.@]', v)[0].replace('-', '_').lower()
            if w in ('', 'c', 'posix'): return ('POSIX', False)
            while True:
                for n in NAMES:
                    if n.lower() == w: return (n, False)
                if '_' not in w: return ('POSIX', True)
                w = w.rsplit('_', 1)[0]
        s.ud = [of(env.get('LC_ALL')) or of(env.get(c.upper())) or of(env.get('LANG')) or ('POSIX', False) for c in CATS]
        s.cur = list(s.ud); s.ptr = [None] * 3; s.items = {}

    def need(s, cat):
        """the category's locale, for an operation"""
        n, missing = s.cur[cat]
        if missing: s.raises('EC-LOCALE-MISSING')
        return n

    def raises(s, name):
        if s.check: raise Ends(name)


class Prog:
    fixed = False

    def __init__(s, seed):
        s.r = r = random.Random(seed); s.std = r.choice([2002, 2014, 2014, 2023])
        s.locs = [r.choice(NAMES) for _ in range(r.randint(2, 5))]
        s.spelled = [spell(r, n) for n in s.locs]
        s.env = {}
        for v, x in (('LANG', .6), ('LC_ALL', .15), ('LC_COLLATE', .2), ('LC_TIME', .2), ('LC_CTYPE', .1)):
            if r.random() < x: s.env[v] = r.choice([spell(r, r.choice(NAMES)), spell(r, r.choice(NAMES)), 'tlh_KL.UTF-8', 'zz', ''])
        s.items = []                                # (name, national?, size)
        for i in range(4): s.items.append(('x%d' % i, False, r.choice([6, 8, 20, 40])))
        for i in range(3): s.items.append(('n%d' % i, True, r.choice([6, 8, 20])))
        s.subs = []
        n = r.randint(6, 22)
        s.checking = False; s.stmts = [s.statement() for _ in range(n)]
        s.checking = True
        def on(m): m.check = True; return []
        s.stmts.append(Op(['>>turn ec-locale-missing ec-locale-invalid-ptr ec-order-not-supported ec-argument-function checking on'], on))
        s.stmts += [s.statement() for _ in range(r.randint(2, 8))]

    # ---- text

    def word(s):
        r = s.r
        P = ['a', 'b', 'c', 'e', 'h', 'i', 'l', 'n', 'o', 's', 'u', 'z', 'ch', 'll', 'aa', 'ij', 'dz', 'lj', 'cs', 'dd', 'ss', 'ae', 'oe', 'rr', 'ä', 'å', 'ö', 'ø', 'æ', 'ñ', 'ü', 'é', 'è', 'ê', 'ç', 'č', 'ć',
             'š', 'ž', 'đ', 'ı', 'i̇', 'ğ', 'ş', 'ł', 'ő', 'ű', 'þ', 'ð', 'ß', 'ŋ', 'á', 'e\u0301', 'a\u030a', 'o\u0308', 'ї', 'і', 'и', 'й', 'ґ', 'г', 'ё', 'е', 'є', 'ў', 'у', 'α', 'ά', 'ω', '1', '12', '9', ' ', '-']
        w = ''.join(r.choice(P) for _ in range(r.randint(1, 4)))
        return w.upper() if r.random() < .15 else w.capitalize() if r.random() < .2 else w

    def near(s, w):
        """a word like it: case, accents, a letter, spaces"""
        r = s.r; x = r.random()
        if x < .2: return w.swapcase()
        if x < .4: return ''.join(c for c in unicodedata.normalize('NFD', w) if not unicodedata.combining(c)) or w
        if x < .55: return unicodedata.normalize(r.choice(['NFC', 'NFD']), w)
        if x < .7: return w + s.word()
        if x < .8 and w: i = r.randrange(len(w)); return w[:i] + s.word() + w[i + 1:]
        return s.word()

    def arg(s, w, depth=0):
        """an operand with the value w: its lines before, its source, its value"""
        r = s.r; x = r.random()
        q = lambda nat, t: ('n' if nat else '') + '"%s"' % t
        if x < .4 or not w.strip(): return [], q(r.random() < .3, w or ' '), w or ' '
        fits = [i for i in s.items if len(w.encode('utf-16-be' if i[1] else 'utf-8')) // (2 if i[1] else 1) <= i[2] and i[0] not in s.used]
        if not fits: return [], q(False, w), w
        n, nat, size = r.choice(fits); s.used.add(n)
        k = len(w.encode('utf-16-be')) // 2 if nat else len(w.encode())
        pre = ['move %s to %s' % (q(nat, w), n)]
        if x < .65 or w[-1] == ' ' or w[0] == ' ': return pre, n, w
        if x < .8: return pre, '%s (1:%d)' % (n, k), w
        if s.std >= 2014: return pre, 'function trim (%s)' % n, w
        return pre, n, w

    # ---- expressions: a comparison's or a format's source, and a function giving its value

    def loc(s):
        if s.r.random() < .5: return '', None
        i = s.r.randrange(len(s.locs)); return ' l%d' % i, s.locs[i]

    @staticmethod
    def trim(w): return w.rstrip(' ') or (' ' if w else '')

    def compare(s, depth=0):
        r = s.r; w = s.word(); v = s.near(w)
        if r.random() < .15: w += '  '
        std = r.random() < .3; pre, src, val = [], [], []
        for t in (w, v):
            if depth < 1 and r.random() < .12:
                p, q, f, _ = s.compare(depth + 1) if r.random() < .6 else s.format(depth + 1)
                pre += p; src.append(q); val.append(f)
            else:
                p, q, t = s.arg(t); pre += p; src.append(q); val.append(lambda m, t=t: t)
        if std:
            lv = r.choice([None, 1, 2, 3, 4] + ([5, 0, 9] if s.checking else [])); ot = r.random() < .3
            if 'lev' in s.used: lv = r.choice([None, 1, 2, 3, 4])
            it = lv is not None and 'lev' not in s.used and r.random() < .3
            if it or lv in (0, 5, 9): s.used.add('lev')
            if it: pre.append('move %d to lev' % lv)
            q = 'function standard-compare (%s %s%s%s)' % (*src, ' ot' if ot else '', '' if lv is None else ' lev' if it else ' %d' % lv)
            if lv in (0, 5, 9) and not it: q = q.replace(' %d)' % lv, ' lev)'); pre.append('move %d to lev' % lv)
        else: tail, named = s.loc(); q = 'function locale-compare (%s %s%s)' % (*src, tail)
        def f(m):
            a, b = [s.trim(g(m)) for g in val]
            if std:
                if lv is not None and not 1 <= lv <= 4: m.raises('EC-ORDER-NOT-SUPPORTED')
                c = collate('POSIX', a, b, lv or 0)
            else: c = collate(named or m.need(0), a, b)
            return '=><'[c]
        return pre, q, f, 1

    def format(s, depth=0):
        r = s.r; tail, named = s.loc(); x = r.random(); pre = []
        if x < .3 and s.std >= 2014:
            n = r.choice([0, 1, 43199, 43200, 86399, r.randrange(86400), r.randrange(86400)]); bad = r.random() < .08
            if bad: n = r.choice([86400, -1, 99999])
            fr = r.choice(['', '', '.5', '.999'])
            if r.random() < .5 or 'secs' in s.used: q = '%d%s' % (n, fr)
            else: s.used.add('secs'); pre = ['move %d%s to secs' % (n, fr)]; q = 'secs'
            q = 'function locale-time-from-seconds (%s%s)' % (q, tail)
            g = lambda loc: None if bad else fmt_time(loc, '%02d%02d%02d' % (n // 3600, n // 60 % 60, n % 60))
        else:
            date = r.random() < .55
            if date:
                y, mo = r.choice([1601, 1900, 2000, 2024, 9999, r.randint(1601, 9999), r.randint(1990, 2030)]), r.randint(1, 12)
                t = '%04d%02d%02d' % (y, mo, r.randint(1, 28))
                if r.random() < .15: t = r.choice(['20240229', '20230229', '19000229', '20241301', '20240100', '20240431', '16001231', '2024 101', '00000000'])
            else:
                t = '%02d%02d%02d' % (r.choice([0, 11, 12, 13, 23, r.randint(0, 23)]), r.randint(0, 59), r.randint(0, 59))
                if r.random() < .2: t = r.choice(['240000', '235960', '000099', '250000', '126000', '12:000', '244599'])
            nat = r.random() < .25
            if r.random() < .5: q = '%s"%s"' % ('n' if nat else '', t)
            else:
                fit = [i for i in s.items if i[1] == nat and i[2] >= len(t) and i[0] not in s.used]
                if fit:
                    i = r.choice(fit); s.used.add(i[0]); pre = ['move %s"%s" to %s' % ('n' if nat else '', t, i[0])]; q = i[0] if i[2] == len(t) else '%s (1:%d)' % (i[0], len(t))
                else: q = '"%s"' % t
            q = 'function locale-%s (%s%s)' % ('date' if date else 'time', q, tail)
            g = lambda loc: (fmt_date if date else fmt_time)(loc, t)
        def f(m):
            v = g(named or 'POSIX')
            if v is None: m.raises('EC-ARGUMENT-FUNCTION'); return ''
            return v if named else g(m.need(5))
        return pre, q, f, 0

    # ---- the statements

    def statement(s):
        r = s.r; s.used = set()
        return r.choices([lambda: s.show(s.compare()), lambda: s.show(s.format()), s.set, s.save, s.restore, s.called], [7, 5, 4, 1.2, 1.5, .8])[0]()

    def show(s, e):
        r = s.r; pre, q, f, one = e; x = r.random() * (.4 if s.checking else 1)
        if one and x < .2:
            c = r.choice('<=>')
            return Op(pre + ['if %s = "%s" display "yes" else display "no" end-if' % (q, c)], lambda m: ['yes' if f(m) == c else 'no'])
        if x < .4: return Op(pre + ['move %s to big' % q, 'display "[" big "]"'], lambda m: ['[%s]' % (lambda v: v + ' ' * (60 - len(v.encode())))(f(m))])
        if x < .5 and not one: return Op(pre + ['move function length (%s) to len' % q, 'display len'], lambda m: ['%03d' % len(f(m).encode())])
        if x < .65:
            p2, q2, f2, _ = s.compare() if r.random() < .5 else s.format()
            return Op(pre + p2 + ['display "[" %s "|" %s "]"' % (q, q2)], lambda m: ['[%s|%s]' % (f(m), f2(m))])
        return Op(pre + ['display "[" %s "]"' % q], lambda m: ['[%s]' % f(m)])

    def switch(s):
        """a SET LOCALE: its text, and what it does"""
        r = s.r; ud = r.random() < .2; c = r.choice([-1, -1, 0, 0, 5, 5, r.randrange(6)]); x = r.random()
        head = 'set locale %s to ' % ('user-default' if ud else 'lc_all' if c < 0 else CATS[c])
        cats = range(6) if c < 0 or ud else [c]
        if x < .6: i = r.randrange(len(s.locs)); to, get = 'l%d' % i, lambda m, k: (s.locs[i], False)
        elif x < .8 or ud: to, get = 'system-default', lambda m, k: ('POSIX', False)
        else: to, get = 'user-default', lambda m, k: m.ud[k]
        def do(m):
            for k in cats: (m.ud if ud else m.cur)[k] = get(m, k)
            if to == 'user-default' and any(m.cur[k][1] for k in cats): m.raises('EC-LOCALE-MISSING')
            return []
        return head + to, do

    def set(s): t, do = s.switch(); return Op([t], do)

    def save(s):
        r = s.r; i = r.randrange(3); ud = r.random() < .3
        def do(m): m.ptr[i] = list(m.ud if ud else m.cur); return []
        return Op(['set p%d to locale %s' % (i, 'user-default' if ud else 'lc_all')], do)

    def restore(s):
        r = s.r; i = r.randrange(3); ud = r.random() < .25; c = r.choice([-1, -1, 0, 5, r.randrange(6)])
        def do(m):
            if m.ptr[i] is None: m.raises('EC-LOCALE-INVALID-PTR'); return []
            for k in range(6) if c < 0 or ud else [c]: (m.ud if ud else m.cur)[k] = m.ptr[i][k]
            return []
        return Op(['set locale %s to p%d' % ('user-default' if ud else 'lc_all' if c < 0 else CATS[c], i)], do)

    def called(s):
        """a program that switches the locale: the switch stays (14.6.6 rule 9)"""
        if s.checking: return s.set()
        t, do = s.switch(); s.subs.append(t); return Op(['call "s%d"' % (len(s.subs) - 1)], do)

    # ---- the program

    def about(s, body): return ['env %s' % ' '.join('%s=%s' % x for x in s.env.items())] + ['l%d is "%s"' % (i, n) for i, n in enumerate(s.spelled) if 'l%d' % i in body or 'call' in body] + ['s%d: %s' % x for x in enumerate(s.subs) if '"s%d"' % x[0] in body] + [
        '%s: %s(%d)' % (n, 'n' if nat else 'x', z) for n, nat, z in s.items if re.search(r'\b%s\b' % n, body)]

    def answer(s, ops=None):
        m = Model(s); out = []
        for i, o in enumerate(s.stmts if ops is None else ops):
            out.append('%d' % i)
            try: out += o.do(m)
            except Ends as e: out += ['condition ' + str(e), 'EXIT 3 libcob: fatal exception condition ' + str(e)]; break
        return [x.rstrip() for x in out]

    def names(s): return ['environment division.', 'configuration section.', 'special-names.'] + ['    locale l%d is "%s"' % x for x in enumerate(s.spelled)]

    def source(s, ops=None):
        L = ['identification division.', 'program-id. p.'] + s.names() + ['    order table ot is "ISO_14651_2020_TABLE1".', 'data division.', 'working-storage section.']
        L += ['01 %s pic %s(%d).' % (n, 'n' if nat else 'x', z) for n, nat, z in s.items]
        L += ['01 p%d usage pointer.' % i for i in range(3)] + ['01 lev pic s9(4) comp.', '01 len pic 999.', '01 big pic x(60).', '01 secs pic s9(6)v9(3).', 'procedure division.', 'declaratives.']
        for i, c in enumerate(['locale-missing', 'locale-invalid-ptr', 'order-not-supported', 'argument-function']):
            L += ['d%d section.' % i, '    use after exception condition ec-%s.' % c, 'dp%d.' % i, '    display "condition EC-%s".' % c.upper()]
        L += ['end declaratives.', 'main-s section.', 'main-1.', '    set p0 p1 p2 to null.']
        for i, o in enumerate(s.stmts if ops is None else ops): L += ['    display "%d"' % i] + ['    ' + x for x in o.src]
        L += ['    stop run.', 'end program p.']
        # the directive's text goes on: not into these
        L += ['>>turn ec-locale-missing ec-locale-invalid-ptr ec-order-not-supported ec-argument-function checking off']
        for i, t in enumerate(s.subs): L += ['identification division.', 'program-id. s%d.' % i] + s.names() + ['    .', 'procedure division.', 'm.', '    %s' % t, '    exit program.', 'end program s%d.' % i]
        return '\n'.join(L) + '\n'


ours = cobsql.run_ours


def run_ours(p, d, emu, ops=None):
    env = {k: v for k, v in os.environ.items() if k != 'LANG' and not k.startswith('LC_')}
    return ours(p, d, emu, ops, dict(env, **p.env))


def icu():
    """what the table says beside what ICU does"""
    for n in NAMES[1:]:
        for m in range(12):
            a, b = TAB[n][4][m], icu_date(n, 'd MMM', datetime.datetime(2000, m + 1, 1))[2:]
            if a != b: print('%-8s month %2d  here %r  ICU %r' % (n, m + 1, a, b))
        for h in (1, 13):
            a, b = TAB[n][3 if h > 12 else 2], icu_date(n, 'a', datetime.datetime(2000, 1, 1, h))
            if a != b: print('%-8s %s  here %r  ICU %r' % (n, 'pm' if h > 12 else 'am', a, b))
        for i, st in ((0, (2, -1)), (1, (-1, 2))):
            p = icu_date(n, None, None, st)
            if p != TAB[n][i]: print('%-8s %s  here %r  ICU %r' % (n, 'date' if not i else 'time', TAB[n][i], p))


if __name__ == '__main__':
    if sys.argv[1:] == ['icu']: icu(); sys.exit(0)
    cobsql.Prog = Prog; cobsql.run_ours = run_ours
    sys.exit(cobsql.main('cobloc'))
