#!/usr/bin/env python3
"""cobfile.py -- random COBOL file programs, each with one answer.

Each seed makes a program of some 90 file statements over two or three
files -- indexed (alternate keys, with and without DUPLICATES), relative,
sequential (fixed and variable records) and line sequential -- each file
seen through one to three SELECTs of different access modes, opened,
closed and opened again.  The generator runs the statements itself, on a
model of the files written from the standard (ISO/IEC 1989:2023 9.1.13
and 14.9), not from libcob, so it knows every line the program must
print: after each statement the I-O status, which of AT END / INVALID
KEY / NOT ... ran, whether the USE procedure did, the INTO item, the
RELATIVE KEY item and the DEPENDING ON item.

About a quarter of the statements are ones that must fail: in the wrong
open mode, with no READ before them, on keys that are absent or taken,
out of order, of a length not allowed.

What the standard leaves open is not generated: the record area after a
WRITE or a failed READ (every statement sets what it needs), START with
< or <= on a key with duplicates, READ PREVIOUS straight after a START
on one, 02 or 00 on a READ PREVIOUS (its first digit is shown), a
sequential WRITE of the key just written (21 or 22), and OPEN OUTPUT of
an absent OPTIONAL file (00 or 05).

  cobfile.py run [-n N] [-s FIRST] [-j JOBS] [--emu EMULATOR]
  cobfile.py show SEED          the program, and what it must print
  cobfile.py reduce SEED [-o F] the fewest statements that still fail
  cobfile.py gnu [-n N] [-s FIRST]
        the same programs through GnuCOBOL in its container: a count and
        the differences.  A report on the model as much as on GnuCOBOL,
        which departs from the text in places (cobol/docs/oracles.md).
"""
import argparse, concurrent.futures as cf, os, random, shutil, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))
WLEN = 24


class Skip(Exception):
    """the statement's outcome here is not one the standard fixes"""


# ---- the files ------------------------------------------------------------

class Phys:
    """a physical file: its layout, and its records"""
    def __init__(self, n, rng):
        self.n = n
        self.org = rng.choices(['idx', 'rel', 'seq', 'ls'], [9, 6, 4, 2])[0]
        self.exists = False
        self.recs = {}          # idx: prime -> [data, arrivals]; rel: number -> data
        self.lines = []         # seq, ls: data
        self.arrival = 0
        self.dep = False
        self.short = 0
        self.alts = []
        if self.org == 'idx':
            self.klen = rng.choice([2, 3, 4])
            for _ in range(rng.choice([0, 1, 1, 2])):
                self.alts.append((rng.choice([1, 2]), rng.random() < .6))
            # the fields in a random order, then the data
            f = [('k', self.klen)] + [('a%d' % i, a[0]) for i, a in enumerate(self.alts)]
            rng.shuffle(f)
            self.off = {}
            o = 0
            for name, ln in f:
                self.off[name] = (o, ln)
                o += ln
            self.fields = f
            self.keyend = o
            self.size = o + rng.randint(2, 6)
            form = rng.random()
            if form < .3: self.dep = True
            elif form < .6: self.short = rng.randint(o, self.size - 1)
            self.minlen = o if self.dep else 0
        else:
            self.keyend = 1
            self.size = rng.randint(4, 9)
            form = rng.random()
            if self.org != 'ls' and form < .35: self.dep, self.minlen = True, rng.randint(1, 3)
            elif form < .6: self.short = rng.randint(1, self.size - 1)
        self.varying = self.dep or (self.org == 'seq' and self.short > 0)

    def key(self, name, data):
        o, ln = self.off[name]
        return data[o:o + ln]


class Conn:
    """a file connector: a SELECT of a physical file"""
    def __init__(self, ph, i, rng, optional):
        self.ph, self.i = ph, i
        self.name = 'f%d%d' % (ph.n, i)
        if ph.org in ('seq', 'ls'): self.access = 'S'
        else: self.access = rng.choice('SRDDD')
        self.optional = optional
        self.rkdig = 0
        if ph.org == 'rel' and (self.access != 'S' or rng.random() < .7):
            self.rkdig = rng.choice([1, 2, 2, 2])
        self.use = rng.random() < .4
        self.reset()

    def reset(self):
        self.mode = None        # I O E IO
        self.pos = None         # ('open',) ('at', key, arrival) ('after', key, arrival) ('bad',) ('absent',)
        self.ref = 'k'
        self.last = None        # the record the last statement, a READ, delivered
        self.rk = 0
        self.dl = 0
        self.wpos = 0


KCH = 'ABC'


class Model:
    def __init__(self, seed):
        self.rng = rng = random.Random(seed)
        self.phys = [Phys(i, rng) for i in range(rng.choice([2, 2, 3]))]
        self.conns = []
        for ph in self.phys:
            opt = rng.random() < .25
            ph.optional = opt
            for i in range(rng.choice([1, 2, 3])):
                self.conns.append(Conn(ph, i, rng, opt))

    def restart(self):
        for ph in self.phys:
            ph.exists, ph.recs, ph.lines, ph.arrival = False, {}, [], 0
        for c in self.conns: c.reset()

    # ---- keys along the key of reference

    def entries(self, c):
        """(key, arrival, id) in order; for a unique key the arrival is 0"""
        ph = c.ph
        if ph.org == 'rel': return [(n, 0, n) for n in sorted(ph.recs)]
        if ph.org in ('seq', 'ls'): return [(i, 0, i) for i in range(len(ph.lines))]
        if c.ref == 'k': return [(k, 0, k) for k in sorted(ph.recs)]
        ai = int(c.ref[1:])
        dups = ph.alts[ai][1]
        return sorted((ph.key(c.ref, r[0]), r[1][ai] if dups else 0, k) for k, r in ph.recs.items())

    def data(self, c, ident):
        if c.ph.org == 'idx': return c.ph.recs[ident][0]
        if c.ph.org == 'rel': return c.ph.recs[ident]
        return c.ph.lines[ident]

    # ---- the statements: each returns (status, INTO text or None)

    def do(self, c, op, a):
        """run one statement; the status, and the record a READ delivered"""
        last, c.last = c.last, None
        if op in ('open', 'close'):
            c.last = last if c.mode and op == 'open' else None
            return self.openclose(c, op, a), None
        st, rec = getattr(self, 'do_' + op)(c, a, last)
        return st, rec

    def openclose(self, c, op, a):
        ph = c.ph
        if op == 'close':
            if not c.mode: return '42'
            c.mode = None
            return '00'
        if c.mode:
            raise Skip          # 41, which leaves the file as it was: whether it counts as the last statement is open
        if any(o is not c and o.ph is ph and o.mode for o in self.conns): raise Skip
        if a == 'O':
            if ph.optional and not ph.exists: raise Skip
            ph.exists, ph.recs, ph.lines = True, {}, []
            st = '00'
        elif not ph.exists:
            if not ph.optional: return '35'
            st = '05'
            if a != 'I': ph.exists, ph.recs, ph.lines = True, {}, []
        else: st = '00'
        c.mode = a
        c.ref = 'k'
        c.pos = ('open',) if ph.exists else ('absent',)
        c.wpos = max(ph.recs) if a == 'E' and ph.org == 'rel' and ph.recs else 0
        c.wkey = max(ph.recs) if a == 'E' and ph.org == 'idx' and ph.recs else None
        return st

    def deliver(self, c, e, ident):
        """a READ delivers a record: position, key items, length"""
        c.pos = ('after', e[0], e[1])
        c.last = ident
        d = self.data(c, ident)
        if c.ph.dep: c.dl = len(d)
        if c.ph.org == 'rel' and c.rkdig: c.rk = ident
        return d

    def dup02(self, c, i, step, es):
        """02: the next record along a key with duplicates has the same value"""
        if c.ph.org != 'idx' or c.ref == 'k' or not c.ph.alts[int(c.ref[1:])][1]: return '00'
        j = i + step
        return '02' if 0 <= j < len(es) and es[j][0] == es[i][0] else '00'

    def do_next(self, c, a, last):
        """READ NEXT, or PREVIOUS when a['prev']"""
        prev = a.get('prev')
        if c.mode not in ('I', 'IO'): return '47', None
        if c.pos[0] == 'bad': return '46', None
        if c.pos[0] == 'absent':
            c.pos = ('bad',)
            return '10', None
        es = self.entries(c)
        keep = c.pos
        idx = c.ph.org == 'idx'
        dups = idx and c.ref != 'k' and c.ph.alts[int(c.ref[1:])][1]
        i = None
        if c.pos[0] == 'open':
            if prev and idx: i = None
            elif es: i = 0
        else:
            p = c.pos[1:3]
            if c.pos[0] == 'at':
                if prev and dups: raise Skip
                if not prev or not idx:
                    if prev and not any(e[:2] == p for e in es): raise Skip
                    i = next((n for n, e in enumerate(es) if e[:2] >= p), None)
                else: i = next((n for n in reversed(range(len(es))) if es[n][:2] <= p), None)
            elif prev: i = next((n for n in reversed(range(len(es))) if es[n][:2] < p), None)
            else: i = next((n for n, e in enumerate(es) if e[:2] > p), None)
        if i is None:
            c.pos = ('bad',)
            return '10', None
        e = es[i]
        if c.ph.org == 'rel' and c.rkdig and e[2] >= 10 ** c.rkdig:
            c.pos = ('bad',)
            return '14', None
        st = self.dup02(c, i, 1, es)
        d = self.deliver(c, e, e[2])
        return ('0?' if prev and dups else st), d

    def do_read(self, c, a, last):
        """the random READ: by a['key'] of value a['val']"""
        if c.ph.org == 'rel': c.rk = a['val']
        if c.mode not in ('I', 'IO'): return '47', None
        if c.ph.org == 'idx': c.ref = a['key']
        es = self.entries(c)
        i = next((n for n, e in enumerate(es) if e[0] == a['val']), None)
        if i is None:
            c.pos = ('bad',)
            return '23', None
        st = self.dup02(c, i, 1, es)
        return st, self.deliver(c, es[i], es[i][2])

    def do_start(self, c, a, last):
        if c.ph.org == 'rel' and 'val' in a: c.rk = a['val']
        if c.mode not in ('I', 'IO'): return '47', None
        rel, v = a['rel'], a.get('val')
        idx = c.ph.org == 'idx'
        if idx: c.ref = a.get('key', 'k')
        es = self.entries(c)
        n = len(v) if idx and v is not None else 0
        cut = (lambda k: k[:n]) if idx else (lambda k: k)
        if rel in ('<', '<=') and idx and c.ref != 'k' and c.ph.alts[int(c.ref[1:])][1]: raise Skip
        if rel == 'first': hit = es[:1]
        elif rel == 'last': hit = es[-1:]
        elif rel == '=': hit = [e for e in es if cut(e[0]) == v][:1]
        elif rel == '>': hit = [e for e in es if cut(e[0]) > v][:1]
        elif rel == '>=': hit = [e for e in es if cut(e[0]) >= v][:1]
        elif rel == '<': hit = [e for e in es if cut(e[0]) < v][-1:]
        else: hit = [e for e in es if cut(e[0]) <= v][-1:]
        if not hit:
            c.pos = ('bad',)
            return '23', None
        c.pos = ('at',) + hit[0][:2]
        return '00', None

    def length_ok(self, c, d):
        return not c.ph.dep or c.ph.minlen <= len(d) <= c.ph.size

    def alt_clash(self, ph, d, me):
        """(an alternate without duplicates is taken, one with them is shared)"""
        bad = shared = False
        for i, (_, dups) in enumerate(ph.alts):
            v = ph.key('a%d' % i, d)
            if any(k != me and ph.key('a%d' % i, r[0]) == v for k, r in ph.recs.items()):
                if dups: shared = True
                else: bad = True
        return bad, shared

    def do_write(self, c, a, last):
        ph, d = c.ph, a['data']
        if ph.dep: c.dl = a['dl']
        if ph.org == 'rel' and c.access != 'S': c.rk = a['val']
        if c.mode not in (('O', 'E') if c.access == 'S' else ('O', 'IO')): return '48', None
        if ph.dep and not ph.minlen <= a['dl'] <= ph.size:
            if ph.org == 'idx' and (ph.key('k', d) in ph.recs or c.access == 'S'): raise Skip
            if ph.org == 'rel' and (c.access == 'S' or a['val'] in ph.recs): raise Skip
            return '44', None
        if ph.org in ('seq', 'ls'):
            ph.lines.append(d.rstrip(' ') if ph.org == 'ls' else d)
            return '00', None
        if ph.org == 'rel':
            if c.access == 'S':
                n = c.wpos + 1
                if c.rkdig and n >= 10 ** c.rkdig: return '24', None
                c.wpos = n
                if c.rkdig: c.rk = n
            else:
                n = a['val']
                if n in ph.recs: return '22', None
            ph.recs[n] = d
            return '00', None
        k = ph.key('k', d)
        if c.access == 'S':
            if c.wkey is not None and k == c.wkey: raise Skip
            if c.wkey is not None and k < c.wkey: return '21', None
        if k in ph.recs: return '22', None
        bad, shared = self.alt_clash(ph, d, k)
        if bad: return '22', None
        ph.arrival += 1
        ph.recs[k] = [d, [ph.arrival] * len(ph.alts)]
        c.wkey = k
        return ('02' if shared else '00'), None

    def do_rewrite(self, c, a, last):
        ph, d = c.ph, a['data']
        if ph.dep: c.dl = a['dl']
        if ph.org == 'rel' and c.access != 'S': c.rk = a['val']
        if c.mode != 'IO': return '49', None
        long = ph.dep and not ph.minlen <= a['dl'] <= ph.size
        if c.access == 'S' and last is None:
            if long: raise Skip         # 43 and 44 both hold; which is given is open
            return '43', None
        if ph.org == 'seq':
            if ph.varying and a.get('dl', len(d)) != len(ph.lines[last]): return '44', None
            ph.lines[last] = d
            return '00', None
        if long:
            if (last if c.access == 'S' else a['val'] if ph.org == 'rel' else ph.key('k', d)) not in ph.recs: raise Skip
            return '44', None
        if ph.org == 'rel':
            n = last if c.access == 'S' else a['val']
            if n not in ph.recs: return '23', None
            ph.recs[n] = d
            return '00', None
        k = ph.key('k', d)
        if c.access == 'S':
            if k != last: return '21', None
        elif k not in ph.recs: return '23', None
        bad, shared = self.alt_clash(ph, d, k)
        if bad: return '22', None
        old, arr = ph.recs[k]
        ph.arrival += 1
        arr = [arr[i] if ph.key('a%d' % i, old) == ph.key('a%d' % i, d) else ph.arrival for i in range(len(arr))]
        ph.recs[k] = [d, arr]
        return ('02' if shared else '00'), None

    def do_delete(self, c, a, last):
        ph = c.ph
        if ph.org == 'rel' and c.access != 'S': c.rk = a['val']
        if c.mode != 'IO': return '49', None
        if c.access == 'S':
            if last is None: return '43', None
            k = last
        else: k = a['val']
        if k not in ph.recs: return '23', None
        del ph.recs[k]
        return '00', None

    # ---- choosing statements

    def rkey(self, ln):
        return ''.join(self.rng.choice(KCH) for _ in range(ln))

    def some_key(self, ph, name):
        """a value for a key: often one the file has"""
        ln = ph.off[name][1]
        if ph.recs and self.rng.random() < .65: return ph.key(name, self.rng.choice(list(ph.recs.values()))[0])
        return self.rkey(ln)

    def some_num(self, c):
        ph, top = c.ph, min(14, 10 ** c.rkdig - 1)
        have = [n for n in ph.recs if n <= top]
        if have and self.rng.random() < .65: return self.rng.choice(have)
        return self.rng.randint(1, top)

    def record(self, c, prime=None):
        """(data, which 01, DEPENDING ON value) of a new record"""
        ph, rng = c.ph, self.rng
        dl = None
        if ph.dep:
            dl = rng.randint(ph.minlen, ph.size)
            if rng.random() < .06: dl = rng.choice([ph.minlen - 1, ph.size + 1])
            n = max(1, min(dl, ph.size))
        elif ph.short and rng.random() < .5: n = ph.short
        else: n = ph.size
        full = ''.join(rng.choice('abcdefghijklmnop0123456789') for _ in range(ph.size))
        if ph.org == 'idx':
            for name, _ in ph.fields:
                o, ln = ph.off[name]
                v = prime if name == 'k' and prime is not None else self.rkey(ln)
                full = full[:o] + v + full[o + ln:]
        elif ph.org == 'ls' and rng.random() < .2:
            full = full[:rng.randint(0, 2)].ljust(ph.size)
        r = {'data': full[:n], 'o1': 2 if n == ph.short and not ph.dep else 1}
        if ph.dep: r['full'], r['dl'] = full, dl
        return r

    def choose(self):
        """a statement: (connector, op, arguments)"""
        rng = self.rng
        opened = [c for c in self.conns if c.mode]
        if not opened or rng.random() < .05:
            idle = [c for c in self.conns if not c.mode and not any(o.ph is c.ph and o.mode for o in self.conns)]
            if idle:
                c = rng.choice(idle)
                if rng.random() < .04: return self.other(c)
                if rng.random() < .1: m = rng.choice(['I', 'IO', 'O'])
                elif not c.ph.exists: m = 'O' if not c.optional else rng.choice(['I', 'IO'])
                else: m = rng.choices(['I', 'IO', 'O', 'E'], [3, 8, 1, 2])[0]
                if c.ph.org == 'ls' and m == 'IO': m = 'I'
                if m == 'E' and c.access != 'S': m = 'IO'
                return c, 'open', m
        if not opened: return None
        c = rng.choice(opened)
        stuck = c.pos == ('bad',) and c.access == 'S' or c.pos == ('absent',)      # only a START or an OPEN gets past it
        if rng.random() < (.3 if stuck else .10 if c.mode in ('O', 'E') else .04): return c, 'close', None
        return self.other(c)

    def other(self, c):
        rng, ph, org = self.rng, c.ph, c.ph.org
        if c.mode in ('O', 'E') and rng.random() < .92: op = 'write'
        else:
            w = {'next': 9, 'prev': 4, 'read': 6, 'start': 4, 'write': 4, 'rewrite': 5, 'delete': 3}
            if c.access == 'S': w['read'] = 0; w['write'] = 1
            if c.access == 'R': w['next'] = w['prev'] = w['start'] = 0
            if org in ('seq', 'ls'): w['delete'] = 0; w['start'] = 1
            if org == 'ls' or (org == 'seq' and ph.varying): w['prev'] = 0
            if org == 'ls': w['rewrite'] = w['start'] = 0
            if c.mode != 'IO': w['write'] = .3; w['rewrite'] = w['rewrite'] and .3; w['delete'] = w['delete'] and .3
            op = rng.choices(list(w), list(w.values()))[0]
        a = {'form': rng.randrange(4)}
        if op in ('next', 'prev'):
            a['prev'] = op == 'prev'
            return c, 'next', a
        if op == 'read':
            if org == 'rel': a['val'] = self.some_num(c)
            else:
                a['key'] = rng.choice(['k', 'k'] + ['a%d' % i for i in range(len(ph.alts))])
                a['val'] = self.some_key(ph, a['key'])
            return c, op, a
        if op == 'start':
            if org == 'seq' or rng.random() < .12: a['rel'] = rng.choice(['first', 'last'])
            elif org == 'rel':
                if not c.rkdig: return self.other(c)
                a['rel'], a['val'] = rng.choice(['=', '>', '>=', '<', '<=']), self.some_num(c)
            else:
                a['key'] = rng.choice(['k', 'k'] + ['a%d' % i for i in range(len(ph.alts))])
                a['rel'], v = rng.choice(['=', '>', '>=', '<', '<=']), self.some_key(ph, a['key'])
                if len(v) > 1 and rng.random() < .3: v = v[:1]
                a['val'] = v
            return c, op, a
        if op == 'delete':
            if c.access != 'S': a['val'] = self.some_num(c) if org == 'rel' else self.some_key(ph, 'k')
            return c, op, a
        prime = None
        if org == 'idx':
            if op == 'rewrite': prime = c.last if c.access == 'S' and c.last is not None and rng.random() < .85 else self.some_key(ph, 'k')
            elif c.access == 'S' and c.mode in ('O', 'E') and rng.random() < .85:
                prime = max((self.rkey(ph.klen) for _ in range(1)), default=None)
                cur = getattr(c, 'wkey', None)
                if cur is not None:
                    n = 0
                    for ch in cur: n = n * 3 + KCH.index(ch)
                    n = min(n + rng.randint(1, max(1, 3 ** ph.klen // 9)), 3 ** ph.klen - 1)
                    prime = ''.join(KCH[n // 3 ** i % 3] for i in reversed(range(ph.klen)))
                else: prime = 'A' + prime[1:]
        a.update(self.record(c, prime))
        if op == 'rewrite' and org == 'seq' and ph.varying and c.last is not None and rng.random() < .7:
            n = len(ph.lines[c.last])
            if ph.dep: a['dl'], a['data'] = n, a['full'][:n]
            elif n == ph.short: a['data'], a['o1'] = a['data'][:n], 2
            elif len(a['data']) < n: a['data'], a['o1'] = a['data'].ljust(n, 'z'), 1
        if org == 'rel' and c.access != 'S': a['val'] = self.some_num(c)
        return c, op, a

    def generate(self, n):
        ops = []
        self.restart()
        while len(ops) < n:
            o = self.choose()
            if o is None: continue
            snap = self.save()
            try: self.do(*o)
            except Skip:
                self.load(snap)
                continue
            ops.append(o)
        return ops

    def save(self):
        return ([(p.exists, {k: (v if isinstance(v, str) else [v[0], list(v[1])]) for k, v in p.recs.items()}, list(p.lines), p.arrival) for p in self.phys],
                [dict(c.__dict__) for c in self.conns])

    def load(self, s):
        for p, (e, r, l, a) in zip(self.phys, s[0]): p.exists, p.recs, p.lines, p.arrival = e, r, l, a
        for c, d in zip(self.conns, s[1]):
            c.__dict__.clear()
            c.__dict__.update(d)

    # ---- what the program prints

    def expect(self, ops):
        self.restart()
        out = []
        for i, (c, op, a) in enumerate(ops):
            st, rec = self.do(c, op, a)
            cl, use = '-', '-'
            form = a['form'] if isinstance(a, dict) else 0
            has, hasnot = form & 1, form & 2
            cond = st[0] in '12'
            if op not in ('open', 'close') and self.phrase(c, op):
                if cond and has: cl = 'C'
                elif st[0] == '0' and hasnot: cl = 'N'
                if c.use and st[0] != '0' and not (cond and has): use = 'U'
            elif c.use and st[0] != '0': use = 'U'
            s = st if st != '0?' else '0'
            out.append('%d %s %s%s [%s] %s %s' % (i + 1, s, cl, use, (rec if rec is not None else '.' * WLEN).ljust(WLEN),
                                                  '%02d' % c.rk if c.rkdig else '-', '%02d' % c.dl if c.ph.dep else '-'))
        return out

    def phrase(self, c, op):
        """the conditional phrase the statement may have: at end, invalid key"""
        org = c.ph.org
        if op == 'next': return 'at end'
        if op in ('read', 'start'): return 'invalid key'
        if org in ('seq', 'ls'): return None
        if org == 'rel' and c.access == 'S' and op in ('rewrite', 'delete'): return None
        if op == 'delete' and c.access == 'S': return None
        return 'invalid key'

    # ---- the program

    def source(self, ops):
        L = ['identification division.', 'program-id. cobfile.', 'environment division.', 'input-output section.', 'file-control.']
        for c in self.conns:
            ph = c.ph
            s = '    select %s%s assign to "cf%d.dat"' % ('optional ' if c.optional else '', c.name, ph.n)
            s += {'idx': ' organization indexed', 'rel': ' organization relative', 'seq': ' organization sequential', 'ls': ' organization line sequential'}[ph.org]
            if ph.org in ('idx', 'rel'): s += '\n        access mode is ' + {'S': 'sequential', 'R': 'random', 'D': 'dynamic'}[c.access]
            if ph.org == 'idx':
                s += '\n        record key is %s-k' % c.name
                for i, (_, d) in enumerate(ph.alts): s += '\n        alternate record key is %s-a%d%s' % (c.name, i, ' with duplicates' if d else '')
            if c.rkdig: s += '\n        relative key is %s-rk' % c.name
            L.append(s + '\n        file status is %s-st.' % c.name)
        L += ['data division.', 'file section.']
        for c in self.conns:
            ph = c.ph
            L.append('fd  %s%s.' % (c.name, ' record is varying in size from %d to %d depending on %s-dl' % (ph.minlen, ph.size, c.name) if ph.dep else ''))
            if ph.org == 'idx':
                L.append('01  %s-r1.' % c.name)
                for name, ln in ph.fields:
                    L.append('    05  %s-%s.' % (c.name, name))
                    L.append('        10  %s-%s-1 pic x.' % (c.name, name))
                    if ln > 1: L.append('        10  filler pic x(%d).' % (ln - 1))
                L.append('    05  filler pic x(%d).' % (ph.size - ph.keyend))
            else: L.append('01  %s-r1 pic x(%d).' % (c.name, ph.size))
            if ph.short: L.append('01  %s-r2 pic x(%d).' % (c.name, ph.short))
        L += ['working-storage section.', '01  w pic x(%d).' % WLEN, '01  c pic x.', '01  u pic x.']
        for c in self.conns:
            L.append('01  %s-st pic xx.' % c.name)
            if c.rkdig: L.append('01  %s-rk pic %s value 0.' % (c.name, '9' * c.rkdig))
            if c.ph.dep: L.append('01  %s-dl pic 99 value 0.' % c.name)
        L.append('01  s2 pic 99.')
        L.append('procedure division.')
        if any(c.use for c in self.conns):
            L.append('declaratives.')
            for c in self.conns:
                if c.use: L += ['%s-us section.' % c.name, '    use after standard error procedure on %s.' % c.name, '%s-up.' % c.name, '    move "U" to u.']
            L.append('end declaratives.')
        L += ['main-s section.', 'main-p.']
        for i, (c, op, a) in enumerate(ops): L += self.stmt(i, c, op, a)
        L.append('    stop run.')
        return '\n'.join(L) + '\n'

    def stmt(self, i, c, op, a):
        n, ph, L = c.name, c.ph, ['    move all "." to w move "-" to c u']
        if op == 'open': s = 'open %s %s' % ({'I': 'input', 'O': 'output', 'E': 'extend', 'IO': 'i-o'}[a], n)
        elif op == 'close': s = 'close ' + n
        elif op == 'next': s = 'read %s %s into w' % (n, 'previous' if a['prev'] else 'next')
        elif op == 'read':
            if ph.org == 'rel': L.append('    move %d to %s-rk' % (a['val'], n)); s = 'read %s into w' % n
            else:
                L.append('    move "%s" to %s-%s' % (a['val'], n, a['key']))
                s = 'read %s into w%s' % (n, '' if a['key'] == 'k' and i % 2 else ' key is %s-%s' % (n, a['key']))
        elif op == 'start':
            if a['rel'] in ('first', 'last'): s = 'start %s %s' % (n, a['rel'])
            elif ph.org == 'rel': L.append('    move %d to %s-rk' % (a['val'], n)); s = 'start %s key is %s %s-rk' % (n, a['rel'], n)
            else:
                f = '%s-%s' % (n, a['key'])
                if len(a['val']) < ph.off[a['key']][1]: f += '-1'
                L.append('    move "%s" to %s' % (a['val'], f)); s = 'start %s key is %s %s' % (n, a['rel'], f)
        elif op == 'delete':
            s = 'delete %s record' % n
            if c.access != 'S':
                if ph.org == 'rel': L.append('    move %d to %s-rk' % (a['val'], n))
                else: L.append('    move "%s" to %s-k' % (a['val'], n))
        else:
            if ph.org == 'rel' and c.access != 'S': L.append('    move %d to %s-rk' % (a['val'], n))
            r = '%s-r%d' % (n, a['o1'])
            if ph.dep: L.append('    move "%s" to %s move %d to %s-dl' % (a['full'], r, a['dl'], n)); s = '%s %s' % (op, r)
            elif i % 3 and ph.org != 'idx': s = '%s %s from "%s"' % (op, r, a['data'])
            else:
                # the area past a short record holds something else
                if a['o1'] == 2: L.append('    move all "#" to %s-r1' % n)
                L.append('    move "%s" to %s' % (a['data'], r)); s = '%s %s' % (op, r)
        L.append('    ' + s)
        if op not in ('open', 'close') and self.phrase(c, op):
            p = self.phrase(c, op)
            if a['form'] & 1: L.append('        %s move "C" to c' % p)
            if a['form'] & 2: L.append('        not %s move "N" to c' % p)
            if a['form']: L.append('    end-%s' % ('read' if op == 'next' else op))
        st = n + '-st'
        if op == 'next' and a['prev'] and ph.org == 'idx': st = None
        L2 = '    display "%d " %s " " c u " [" w "] " ' % (i + 1, '%s-st' % n if st else '%s-sx' % n)
        if c.rkdig: L.append('    move %s-rk to s2' % n); L2 += 's2 " " '
        else: L2 += '"- " '
        L2 += '%s-dl' % n if ph.dep else '"-"'
        if st is None: L2 = L2.replace('%s-sx' % n, '%s-st' % n)
        L.append(L2 + '.')
        return L


# ---- running ----------------------------------------------------------------

def norm(want, got):
    """a status shown as its first digit alone is compared as that"""
    out = []
    for w, g in zip(want, got):
        p, q = w.split(' ', 2), g.split(' ', 2)
        if len(p) == 3 and len(q) == 3 and len(p[1]) == 1: q[1] = q[1][:1]
        out.append(' '.join(q))
    return out + got[len(want):]


def run_ours(src, d, emu, std='-std=2002'):
    f = os.path.join(d, 'p.cbl')
    open(f, 'w').write(src)
    for x in os.listdir(d):
        if x.endswith('.dat'): os.remove(os.path.join(d, x))
    p = subprocess.run(['bash', os.path.join(ROOT, 'cobol', 'compile.sh'), '-free', std, f, '-o', os.path.join(d, 'p.s32x')], capture_output=True, text=True)
    if p.returncode: return ['BUILD ' + (p.stdout + p.stderr).strip()[:600]]
    try: p = subprocess.run([emu, '-q', 'p.s32x'], cwd=d, capture_output=True, text=True, errors='replace', timeout=60)
    except subprocess.TimeoutExpired: return ['TIMEOUT']
    out = p.stdout.splitlines()
    if p.returncode or p.stderr.strip(): out.append('EXIT %d %s' % (p.returncode, p.stderr.strip()[:200]))
    return out


def first_diff(want, got):
    got = norm(want, got)
    for i in range(max(len(want), len(got))):
        w, g = want[i] if i < len(want) else '(nothing)', got[i] if i < len(got) else '(nothing)'
        if w != g: return i, w, g
    return None


def describe(m, ops, i):
    if i >= len(ops): return ''
    c, op, a = ops[i]
    return '%s %s access %s%s, open %s' % (op if not (op == 'next' and a['prev']) else 'previous', c.ph.org, c.access, ' varying' if c.ph.varying else '', opened_as(m, ops, i))


def opened_as(m, ops, i):
    m.restart()
    for o in ops[:i]: m.do(*o)
    return ops[i][0].mode or 'not'


def check(seed, n, emu, tmp):
    d = tempfile.mkdtemp(prefix='cf%d-' % seed, dir=tmp)
    try:
        m = Model(seed)
        ops = m.generate(n)
        df = first_diff(m.expect(ops), run_ours(m.source(ops), d, emu))
        if df is None: return seed, None
        return seed, '%s\n    want %s\n    got  %s' % (describe(m, ops, df[0]), df[1], df[2])
    finally: shutil.rmtree(d, ignore_errors=True)


def reduce(seed, n, emu, tmp):
    m = Model(seed)
    ops = m.generate(n)
    d = tempfile.mkdtemp(prefix='cfr-', dir=tmp)

    def bad(o):
        try: want = m.expect(o)
        except (Skip, KeyError, IndexError): return False
        df = first_diff(want, run_ours(m.source(o), d, emu))
        return df is not None and not df[2].startswith('BUILD')
    try:
        if not bad(ops): return None
        df = first_diff(m.expect(ops), run_ours(m.source(ops), d, emu))
        if bad(ops[:df[0] + 1]): ops = ops[:df[0] + 1]
        step = max(1, len(ops) // 2)
        while True:
            i, cut = 0, False
            while i < len(ops):
                t = ops[:i] + ops[i + step:]
                if t and bad(t): ops, cut = t, True
                else: i += step
            if step > 1: step //= 2
            elif not cut: break
        used = [c for c in m.conns if any(o[0] is c for o in ops)]
        m.conns = used
        return m, ops, run_ours(m.source(ops), d, emu)
    finally: shutil.rmtree(d, ignore_errors=True)


def gnu(first, n, nops, image, tmp):
    """the programs through GnuCOBOL, one container for all"""
    d = tempfile.mkdtemp(prefix='cfgnu-', dir=tmp)
    try:
        for s in range(first, first + n):
            m = Model(s)
            os.mkdir(os.path.join(d, str(s)))
            open(os.path.join(d, str(s), 'p.cbl'), 'w').write(m.source(m.generate(nops)))
        subprocess.run(['podman', 'run', '--rm', '-v', d + ':/w', '-w', '/w', '--entrypoint', 'timeout', image, '-k', '5', '600', 'sh', '-c',
                        'ls | xargs -P 6 -I{} sh -c \'cd {} && if cobc -x -free p.cbl -o p 2>cc; then timeout 20 ./p > out 2>&1; else (echo BUILD; head -3 cc) > out; fi\''],
                       stdout=subprocess.DEVNULL)
        same, diffs = 0, []
        for s in range(first, first + n):
            m = Model(s)
            ops = m.generate(nops)
            got = open(os.path.join(d, str(s), 'out'), errors='replace').read().splitlines()
            df = first_diff(m.expect(ops), got)
            if df is None: same += 1
            else: diffs.append((s, describe(m, ops, df[0]), df[1], df[2]))
        return same, diffs
    finally: shutil.rmtree(d, ignore_errors=True)


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    sub = ap.add_subparsers(dest='cmd', required=True)
    r = sub.add_parser('run')
    r.add_argument('-n', type=int, default=500)
    r.add_argument('-j', type=int, default=8)
    g = sub.add_parser('gnu')
    g.add_argument('-n', type=int, default=100)
    g.add_argument('--image', default='gnucobol:4.0-builder')
    for p in (r, g): p.add_argument('-s', type=int, default=1)
    sh, rd = sub.add_parser('show'), sub.add_parser('reduce')
    for p in (sh, rd): p.add_argument('seed', type=int)
    rd.add_argument('-o')
    for p in (r, g, sh, rd):
        p.add_argument('--ops', type=int, default=90)
        p.add_argument('--emu', default=os.path.join(ROOT, 'tools', 'emulator', 'slow32-fast'))
    a = ap.parse_args()
    a_tmp = os.path.join(ROOT, 'cobol', 'out')       # under $HOME, which the container can mount; not in git
    os.makedirs(a_tmp, exist_ok=True)
    if a.cmd == 'show':
        m = Model(a.seed)
        ops = m.generate(a.ops)
        print(m.source(ops) + '\n'.join('*> ' + x for x in m.expect(ops)))
        return 0
    if a.cmd == 'reduce':
        r = reduce(a.seed, a.ops, a.emu, a_tmp)
        if not r: print('seed %d does not fail' % a.seed); return 0
        m, ops, got = r
        want = m.expect(ops)
        text = m.source(ops) + ''.join('*> want %s\n' % x for x in want) + ''.join('*> got  %s\n' % x for x in got)
        if a.o: open(a.o, 'w').write(text)
        print(text, end='')
        return 1
    if a.cmd == 'gnu':
        same, diffs = gnu(a.s, a.n, a.ops, a.image, a_tmp)
        for s, what, w, g in diffs: print('seed %d: %s\n    want %s\n    gnu  %s' % (s, what, w, g))
        print('cobfile gnu: %d of %d programs as the model has them' % (same, a.n))
        return 0
    bad = 0
    with cf.ThreadPoolExecutor(a.j) as ex:
        for s, why in ex.map(lambda s: check(s, a.ops, a.emu, a_tmp), range(a.s, a.s + a.n)):
            if why: bad += 1; print('seed %d: %s' % (s, why), flush=True)
    print('cobfile: %d programs, %d wrong' % (a.n, bad))
    return 1 if bad else 0


if __name__ == '__main__':
    sys.exit(main())
