#!/usr/bin/env python3
"""cobfile.py -- random COBOL file programs, each with one answer.

Each seed makes a program of some 90 file statements over two or three
files -- indexed (alternate keys, with and without DUPLICATES, and split
keys), relative, sequential (fixed and variable records), line sequential
and LINAGE print files -- each file seen through one to three SELECTs of
different access modes, opened, closed and opened again; nearly half of
the files with those SELECTs open at once, under every sharing and lock
mode.  A third of the statements stand in a loop of one turn, where the
compiler makes other code of them.  The generator runs the statements itself, on a
model of the files written from the standard (ISO/IEC 1989:2023 9.1.13
and 14.9), not from libcob, so it knows every line the program must
print: after each statement the I-O status, which of AT END / INVALID
KEY / NOT ... ran, whether the USE procedure did, the INTO item, the
RELATIVE KEY item and the DEPENDING ON item, LINAGE-COUNTER; and at the
end the pages of the LINAGE files.

About a quarter of the statements are ones that must fail: in the wrong
open mode, with no READ before them, on keys that are absent or taken,
out of order, of a length not allowed.

What the standard leaves open is not generated: the record area after a
WRITE or a failed READ (every statement sets what it needs), START with
< or <= on a key with duplicates, READ PREVIOUS straight after a START
on one, 02 or 00 on a READ PREVIOUS (its first digit is shown), a
sequential WRITE of the key just written (21 or 22), OPEN OUTPUT of an
absent OPTIONAL file (00 or 05), two connectors in EXTEND at once, and
lines read while their writer is still open.  Nor, because cobc refuses
them or no one has: SUPPRESS WHEN, READ PREVIOUS of variable sequential
records, DELETE FILE, BEFORE and AFTER both by item.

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
        self.org = rng.choices(['idx', 'rel', 'seq', 'ls', 'lin'], [9, 6, 5, 2, 3])[0]
        self.shared = self.org != 'lin' and rng.random() < .45      # several connectors open at once, with sharing modes and locks
        self.clear()
        self.papers = []        # lin: (the OPEN's statement number, the paper)
        self.split = False
        self.dep = False
        self.short = 0
        self.alts = []
        if self.org == 'idx':
            self.klen = rng.choice([2, 3, 4])
            for _ in range(rng.choice([0, 1, 1, 2])):
                self.alts.append((rng.choice([1, 2]), rng.random() < .6))
            # the fields in a random order, then the data
            self.split = rng.random() < .35
            if self.split:
                # keys SOURCE IS their parts: any parts in any order, a part in several keys
                f = [('p%d' % i, rng.choice([1, 1, 2])) for i in range(rng.randint(2, 4))]
                names = [n for n, _ in f]
                w = dict(f)
                self.parts = {'k': rng.sample(names, rng.randint(1 if w[names[0]] > 1 else 2, len(names)))}
                if sum(w[n] for n in self.parts['k']) < 2: self.parts['k'] = names[:]
                for i, (_, d) in enumerate(self.alts):
                    self.parts['a%d' % i] = p = rng.sample(names, rng.randint(1, len(names)))
                    self.alts[i] = (sum(w[n] for n in p), d)
                self.klen = sum(w[n] for n in self.parts['k'])
            else:
                f = [('k', self.klen)] + [('a%d' % i, a[0]) for i, a in enumerate(self.alts)]
                self.parts = {n: [n] for n, _ in f}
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
            if form < .3 and not self.split: self.dep = True
            elif form < .6: self.short = rng.randint(o, self.size - 1)
            self.minlen = o if self.dep else 0
        else:
            self.keyend = 1
            self.size = rng.randint(4, 9)
            form = rng.random()
            if self.org not in ('ls', 'lin') and form < .35: self.dep, self.minlen = True, rng.randint(1, 3)
            elif form < .6: self.short = rng.randint(1, self.size - 1)
        if self.org == 'lin':
            # LINAGE's four values: a literal, an item, or (all but the first) no phrase
            page = rng.randint(1, 7)
            self.lin = {'p': (rng.choice(['lit', 'item']), page)}
            for what, v in (('f', rng.randint(1, page)), ('t', rng.randint(0, 2)), ('b', rng.randint(0, 2))):
                self.lin[what] = (rng.choice(['no', 'lit', 'item']), v)
            if self.lin['p'][0] == 'item' and self.lin['f'][0] == 'lit': self.lin['f'] = ('item', self.lin['f'][1])
        self.varying = self.dep or (self.org == 'seq' and self.short > 0)

    def clear(self):
        self.exists = False
        self.recs = {}          # idx: prime -> [data, arrivals]; rel: number -> data
        self.lines = []         # seq, ls: data
        self.arrival = 0
        self.uid = {}           # which writing of a record each identity is
        self.locks = {}         # identity -> the connector that holds the record's lock

    def key(self, name, data):
        return ''.join(data[self.off[p][0]:sum(self.off[p])] for p in self.parts[name])

    def keylen(self, name): return sum(self.off[p][1] for p in self.parts[name])

    def put(self, name, data, v):
        """the record with a key's value in its parts"""
        for p in self.parts[name]:
            o, ln = self.off[p]
            data, v = data[:o] + v[:ln] + data[o + ln:], v[ln:]
        return data


class Conn:
    """a file connector: a SELECT of a physical file"""
    def __init__(self, ph, i, rng, optional):
        self.ph, self.i = ph, i
        self.name = 'f%d%d' % (ph.n, i)
        if ph.org in ('seq', 'ls', 'lin'): self.access = 'S'
        else: self.access = rng.choice('SRDDD')
        self.optional = optional
        self.rkdig = 0
        if ph.org == 'rel' and (self.access != 'S' or rng.random() < .7):
            self.rkdig = rng.choice([1, 2, 2, 2])
        self.use = ph.org != 'lin' and rng.random() < .4
        self.share, self.lock, self.multi = None, None, False
        if ph.shared:
            self.share = rng.choices([None, 'all', 'ro', 'no'], [4, 6, 1.5, .5])[0]
            self.lock = rng.choices([None, 'man', 'auto'], [1 if self.share else 0, 4, 3])[0]
            self.multi = bool(self.lock and self.access != 'S' and rng.random() < .5)
        self.reset()

    def reset(self):
        self.mode = None        # I O E IO
        self.pos = None         # ('open',) ('at', key, arrival) ('after', key, arrival) ('bad',) ('absent',)
        self.ref = 'k'
        self.last = None        # the record the last statement, a READ, delivered
        self.rk = 0
        self.dl = 0
        self.wpos = 0
        self.wkey = None
        self.lastuid = None
        self.unlocked = False   # an UNLOCK since the last READ
        self.osh = None         # the sharing mode of this opening
        self.pend = None        # ls: the lines from here on may not have reached the file
        self.it = {k: v[1] for k, v in self.ph.lin.items()} if self.ph.org == 'lin' else {}
        self.ctr, self.lbad = 0, False

    def locking(self):
        """record locks have an effect for this connector (12.4.5.9.4)"""
        return bool(self.mode and self.lock and self.osh != 'no')


KCH = 'ABC'
SHARE = {'all': 'all other', 'ro': 'read only', 'no': 'no other'}


class Model:
    def __init__(self, seed):
        self.rng = rng = random.Random(seed); self.seed = seed
        self.phys = [Phys(i, rng) for i in range(rng.choice([2, 2, 3]))]
        self.conns = []
        self.std = '-std=2023' if rng.random() < .3 else '-std=2002'
        self.i = 0
        for ph in self.phys:
            opt = not ph.shared and ph.org != 'lin' and rng.random() < .25
            ph.optional = opt
            for i in range(1 if ph.org == 'lin' else rng.choice([2, 3, 3]) if ph.shared else rng.choice([1, 2, 3])):
                self.conns.append(Conn(ph, i, rng, opt))

    def restart(self):
        for ph in self.phys:
            ph.clear()
            ph.papers = []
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
        if op == 'unlock':
            # 14.9.47: the connector's locks go; whether it is an input-output
            # statement for a REWRITE after it (43) is open
            if not c.mode: return '42', None
            c.last, c.unlocked = last, True
            self.release(c)
            return '00', None
        if op in ('rewrite', 'delete') and c.access == 'S' and last is not None and c.mode == 'IO':
            if c.unlocked: raise Skip
            if c.ph.uid.get(last) != c.lastuid: raise Skip      # deleted, or written again, through another connector
        return getattr(self, 'do_' + op)(c, a, last)

    # ---- record locks (9.1.16, 12.4.5.9)

    def release(self, c, but=None):
        for k in [k for k, o in c.ph.locks.items() if o is c and k != but]: del c.ph.locks[k]

    def held(self, c, ident):
        """locked by another file connector, for a statement that minds"""
        return c.locking() and c.ph.locks.get(ident, c) is not c

    def locked(self, c, ident, a, read):
        """after a successful READ, WRITE or REWRITE of the record"""
        if not c.locking(): return
        lk = a.get('lk')
        if not c.multi: self.release(c)
        if lk == 'nolock':
            if c.ph.locks.get(ident) is c: del c.ph.locks[ident]
        elif lk == 'lock' or read and c.lock == 'auto': c.ph.locks[ident] = c

    def begin(self, c, target=None):
        """single-record locking: any statement but START lets go of a lock,
        of the record a REWRITE or DELETE is for only when it is done"""
        if c.locking() and not c.multi: self.release(c, target)

    def others(self, c): return [o for o in self.conns if o is not c and o.ph is c.ph and o.mode]

    def conflict(self, c, m, sh):
        """Table 19: may this OPEN proceed beside the connectors open there?"""
        for o in self.others(c):
            if o.osh == 'no' or sh == 'no': return True
            if m == 'O': return True
            if o.osh == 'ro' and m != 'I': return True
            if sh == 'ro' and o.mode != 'I': return True
        return False

    def openclose(self, c, op, a):
        ph = c.ph
        if op == 'close':
            if not c.mode: return '42'
            self.release(c)
            c.mode = None
            return '00'
        if c.mode:
            raise Skip          # 41, which leaves the file as it was: whether it counts as the last statement is open
        a, _, sh = a.partition(' ')
        sh = sh or c.share or ('all' if c.lock else None)
        if ph.shared:
            if self.conflict(c, a, sh): return '61'
        elif self.others(c): raise Skip
        c.osh = sh
        if ph.org == 'lin':
            c.mode, c.paper, c.at, c.lbad = a, [], 0, False
            ph.papers.append((self.i, c.paper))
            self.lin_values(c)
            return '00'
        if a == 'O':
            if ph.optional and not ph.exists: raise Skip
            ph.clear()
            ph.exists = True
            st = '00'
        elif not ph.exists:
            if not ph.optional: return '35'
            st = '05'
            if a != 'I': ph.exists, ph.recs, ph.lines = True, {}, []
        else: st = '00'
        c.mode = a
        c.ref = 'k'
        c.pend = len(ph.lines) if ph.org == 'ls' and a in 'OE' else None
        c.pos = ('open',) if ph.exists else ('absent',)
        c.wpos = max(ph.recs) if a == 'E' and ph.org == 'rel' and ph.recs else 0
        c.wkey = max(ph.recs) if a == 'E' and ph.org == 'idx' and ph.recs else None
        return st

    def deliver(self, c, e, ident):
        """a READ delivers a record: position, key items, length"""
        c.pos = ('after', e[0], e[1])
        c.last = ident
        c.lastuid, c.unlocked = c.ph.uid.get(ident), False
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
        self.begin(c)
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
        minds = a.get('lk') != 'ign'
        while a.get('adv') and i is not None and self.held(c, es[i][2]):
            if c.ph.org == 'rel' and c.rkdig and es[i][2] >= 10 ** c.rkdig: raise Skip     # read, it would be 14
            i += -1 if prev else 1              # ADVANCING ON LOCK: as if it were read, and then the next
            if not 0 <= i < len(es): i = None
        if c.ph.org == 'ls':
            # when a line written through a connector still open reaches the file is the implementor's
            p = min([o.pend for o in self.others(c) if o.pend is not None], default=None)
            if p is not None and len(es) > p and (i is None or i >= p): raise Skip
        if i is None:
            c.pos = ('bad',)
            return '10', None
        e = es[i]
        if minds and self.held(c, e[2]):
            if c.ph.org == 'rel' and c.rkdig and e[2] >= 10 ** c.rkdig: raise Skip
            return '51', None                   # rule 10: the position and the key of reference stay
        if c.ph.org == 'rel' and c.rkdig and e[2] >= 10 ** c.rkdig:
            c.pos = ('bad',)
            return '14', None
        st = self.dup02(c, i, 1, es)
        d = self.deliver(c, e, e[2])
        self.locked(c, e[2], a, True)
        return ('0?' if prev and dups else st), d

    def do_read(self, c, a, last):
        """the random READ: by a['key'] of value a['val']"""
        if c.ph.org == 'rel': c.rk = a['val']
        self.begin(c)
        if c.mode not in ('I', 'IO'): return '47', None
        ref = c.ref
        if c.ph.org == 'idx': c.ref = a['key']
        es = self.entries(c)
        i = next((n for n, e in enumerate(es) if e[0] == a['val']), None)
        if i is None:
            c.pos = ('bad',)
            return '23', None
        if a.get('lk') != 'ign' and self.held(c, es[i][2]):
            c.ref = ref
            return '51', None
        st = self.dup02(c, i, 1, es)
        d = self.deliver(c, es[i], es[i][2])
        self.locked(c, es[i][2], a, True)
        return st, d

    def do_start(self, c, a, last):
        if c.ph.org == 'rel' and 'val' in a: c.rk = a['val']
        if c.mode not in ('I', 'IO'): return '47', None
        rel, v = a['rel'], a.get('val')
        idx = c.ph.org == 'idx'
        if idx: c.ref = a.get('key', 'k')
        es = self.entries(c)
        n = len(v) if idx and v is not None else 0
        if 'len' in a:
            n = a['len']                        # WITH LENGTH: outside 1 to the key's, 23 (rule 14)
            if not 1 <= n <= len(v):
                c.pos = ('bad',)
                return '23', None
            v = v[:n]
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
        self.begin(c)
        if ph.org == 'lin': return self.lin_write(c, a), None
        if c.mode not in (('O', 'E') if c.access == 'S' else ('O', 'IO')): return '48', None
        if ph.dep and not ph.minlen <= a['dl'] <= ph.size:
            if ph.org == 'idx' and (ph.key('k', d) in ph.recs or c.access == 'S'): raise Skip
            if ph.org == 'rel' and (c.access == 'S' or a['val'] in ph.recs): raise Skip
            return '44', None
        if ph.org in ('seq', 'ls'):
            if any(o.mode in ('O', 'E') for o in self.others(c)): raise Skip     # rule 19: in no fixed order
            ph.lines.append(d.rstrip(' ') if ph.org == 'ls' else d)
            self.wrote(c, len(ph.lines) - 1, a)
            return '00', None
        if ph.org == 'rel':
            if c.access == 'S':
                n = c.wpos + 1
                if c.mode == 'E' and (n in ph.recs or ph.recs and max(ph.recs) > n): raise Skip     # another's records: rule 29a, the numbers ascend, and no more is said.  (OUTPUT: from 1, consecutive)
                if c.rkdig and n >= 10 ** c.rkdig: return '24', None
                c.wpos = n
                if c.rkdig: c.rk = n
            else:
                n = a['val']
                if n in ph.recs: return '22', None      # whatever locks it has (rule 33)
            ph.recs[n] = d
            self.wrote(c, n, a)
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
        self.wrote(c, k, a)
        return ('02' if shared else '00'), None

    def wrote(self, c, ident, a):
        c.ph.arrival += 1
        c.ph.uid[ident] = c.ph.arrival
        self.locked(c, ident, a, False)

    # ---- LINAGE (13.18.34, 14.9.51.4 rules 25-28): the paper is its lines,
    # each what was printed on it in order; the device stands on one of them

    def lin_values(self, c):
        """the values for the page to come, or the condition of rule 6"""
        v = {k: (how, c.it[k] if how == 'item' else n) for k, (how, n) in c.ph.lin.items()}
        c.lines, c.foot = v['p'][1], v['f'][1] if v['f'][0] != 'no' else None
        top, c.bot = (v[k][1] if v[k][0] != 'no' else 0 for k in 'tb')
        if c.lines < 1 or c.foot is not None and not 1 <= c.foot <= c.lines:
            c.lbad, c.ctr = True, 0
            return
        c.at += top
        c.ctr = 1

    def lin_page(self, c):
        c.at += c.lines - c.ctr + 1 + c.bot
        self.lin_values(c)

    def lin_move(self, c, n):
        """True when the page overflowed"""
        if n == 'page': self.lin_page(c)
        elif c.ctr + n > c.lines:
            self.lin_page(c)
            return True
        else:
            c.at += n
            c.ctr += n
        return False

    def lin_write(self, c, a):
        """the status, then E or N as the end-of-page condition was or was not"""
        c.it = dict(c.it, **a['set'])
        if c.mode != 'O': return '48'
        if c.lbad: return '00-'
        after, before = a['after'], a['before']
        if after is None and before is None: after = 1
        over = False
        if after is not None: over = self.lin_move(c, after)
        if c.lbad: return '00-'
        text = a['data'].rstrip(' ')
        if text:
            while len(c.paper) <= c.at: c.paper.append([])
            c.paper[c.at].append(text)
        if before is not None: over = self.lin_move(c, before) or over
        if c.lbad: return '00-'
        return '00E' if over or c.foot and c.ctr >= c.foot else '00N'

    def do_rewrite(self, c, a, last):
        ph, d = c.ph, a['data']
        if ph.dep: c.dl = a['dl']
        if ph.org == 'rel' and c.access != 'S': c.rk = a['val']
        if 'junk' in a: c.rk = a['junk']
        t = self.target(c, a, last, ph.key('k', d) if ph.org == 'idx' else None)
        self.begin(c, t)
        if c.mode != 'IO': return '49', None
        long = ph.dep and not ph.minlen <= a['dl'] <= ph.size
        if t is not None and self.held(c, t):
            if long or ph.org == 'seq' and len(d) != len(ph.lines[t]) or ph.org == 'idx' and (ph.key('k', d) != t or self.alt_clash(ph, d, t)[0]): raise Skip
            return '51', None
        if c.access == 'S' and last is None:
            if long: raise Skip         # 43 and 44 both hold; which is given is open
            return '43', None
        if ph.org == 'seq':
            if ph.varying and a.get('dl', len(d)) != len(ph.lines[last]): return '44', None
            ph.lines[last] = d
            self.locked(c, t, a, False)
            return '00', None
        if long:
            if (last if c.access == 'S' else a['val'] if ph.org == 'rel' else ph.key('k', d)) not in ph.recs: raise Skip
            return '44', None
        if ph.org == 'rel':
            n = last if c.access == 'S' else a['val']
            if n not in ph.recs: return '23', None
            ph.recs[n] = d
            self.locked(c, t, a, False)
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
        self.locked(c, t, a, False)
        return ('02' if shared else '00'), None

    def target(self, c, a, last, prime):
        """the record a REWRITE or DELETE is for, if there is one"""
        if c.mode != 'IO': return None
        k = last if c.access == 'S' else prime if prime is not None else a['val']
        return k if k in c.ph.recs or c.ph.org == 'seq' else None

    def do_delete(self, c, a, last):
        ph = c.ph
        if ph.org == 'rel' and c.access != 'S': c.rk = a['val']
        if 'junk' in a and ph.org == 'rel': c.rk = a['junk']
        t = self.target(c, a, last, None)
        self.begin(c, t)
        if c.mode != 'IO': return '49', None
        if t is not None and self.held(c, t): return '51', None
        if c.access == 'S':
            if last is None: return '43', None
            k = last
        else: k = a['val']
        if k not in ph.recs: return '23', None
        if ph.locks.get(k, c) is not c: raise Skip      # through a connector that has no locks
        del ph.recs[k]
        ph.uid.pop(k, None)
        ph.locks.pop(k, None)
        return '00', None

    # ---- choosing statements

    def rkey(self, ln):
        return ''.join(self.rng.choice(KCH) for _ in range(ln))

    def some_key(self, ph, name):
        """a value for a key: often one the file has"""
        ln = ph.keylen(name)
        if ph.locks and self.rng.random() < .35: return ph.key(name, ph.recs[self.rng.choice(list(ph.locks))][0])
        if ph.recs and self.rng.random() < .65: return ph.key(name, self.rng.choice(list(ph.recs.values()))[0])
        return self.rkey(ln)

    def some_num(self, c):
        ph, top = c.ph, min(14, 10 ** c.rkdig - 1)
        have = [n for n in ph.recs if n <= top]
        lkd = [n for n in ph.locks if n <= top]
        if lkd and self.rng.random() < .35: return self.rng.choice(lkd)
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
                full = full[:o] + self.rkey(ln) + full[o + ln:]
            if prime is not None: full = ph.put('k', full, prime)
        elif ph.org == 'ls' and rng.random() < .2:
            full = full[:rng.randint(0, 2)].ljust(ph.size)
        r = {'data': full[:n], 'o1': 2 if n == ph.short and not ph.dep else 1}
        if ph.dep: r['full'], r['dl'] = full, dl
        return r

    def choose(self):
        """a statement: (connector, op, arguments)"""
        rng = self.rng
        opened = [c for c in self.conns if c.mode]
        beside = [c for c in self.conns if not c.mode and c.ph.shared and self.others(c)]
        if not opened or rng.random() < (.12 if beside else .05):
            idle = [c for c in self.conns if not c.mode and (c.ph.shared or not self.others(c))]
            if beside and rng.random() < .7: idle = beside
            if idle:
                c = rng.choice(idle)
                if rng.random() < .04: return self.other(c)
                if rng.random() < .1: m = rng.choice(['I', 'IO', 'O'])
                elif not c.ph.exists: m = 'O' if not c.optional else rng.choice(['I', 'IO'])
                else: m = rng.choices(['I', 'IO', 'O', 'E'], [3, 8, 1, 2])[0]
                if c.ph.org == 'ls' and m == 'IO': m = 'I'
                if m == 'E' and c.access != 'S': m = 'IO'
                if c.ph.org == 'lin': m = 'O'
                if c.ph.shared and rng.random() < .15: m += ' ' + rng.choice(['all', 'all', 'ro', 'no'])
                return c, 'open', m
        if not opened: return None
        c = rng.choice(opened)
        stuck = c.pos == ('bad',) and c.access == 'S' or c.pos == ('absent',)      # only a START or an OPEN gets past it
        if rng.random() < (.3 if stuck else .03 if c.ph.org == 'lin' else .10 if c.mode in ('O', 'E') else .04): return c, 'close', None
        return self.other(c)

    def other(self, c):
        c, op, a = self.other1(c)
        rng, org = self.rng, c.ph.org
        if op == 'unlock' or org == 'lin': return c, op, a
        if c.access == 'S' and op in ('rewrite', 'delete') and rng.random() < .3 and (org == 'idx' and op == 'delete' or org == 'rel' and c.rkdig):
            a['junk'] = rng.randint(1, 9) if org == 'rel' else self.rkey(c.ph.klen)      # the record is the one read, not the key's
        if c.lock == 'man' and op != 'start' and op != 'delete' and rng.random() < .55:
            a['lk'] = rng.choice(['lock', 'lock', 'lock', 'nolock'] + (['ign'] if op in ('next', 'read') else []))
        if c.lock and op == 'next' and rng.random() < .2 and a.get('lk') != 'ign': a['adv'] = True
        if c.lock and rng.random() < .05 and 'adv' not in a and a.get('lk') != 'ign': a['retry'] = True
        return c, op, a

    def lin_other(self, c):
        rng, ph = self.rng, c.ph
        a = {'form': rng.randrange(4), 'after': None, 'before': None, 'set': {}}
        how = rng.random()
        n = lambda: rng.choices([0, 1, 2, 3, 5], [2, 6, 4, 2, 1])[0]
        if how < .45: a['after'] = n()
        elif how < .7: a['before'] = n()
        elif how < .78: a['after'] = 'page'
        elif how < .84: a['before'] = 'page'
        elif how < .92 and self.std == '-std=2023': a['after'], a['before'] = n(), n()
        a['byitem'] = rng.random() < .3 and None in (a['after'], a['before'])     # both by item: refused by name
        if 'page' in (a['after'], a['before']): a['form'] = 0
        items = [k for k, (h, _) in ph.lin.items() if h == 'item']
        if items and rng.random() < .15:
            page = rng.randint(1, 7) if ph.lin['p'][0] == 'item' else ph.lin['p'][1]
            new = {'p': page, 'f': rng.randint(1, page), 't': rng.randint(0, 2), 'b': rng.randint(0, 2)}
            if rng.random() < .06: new[rng.choice('pf')] = rng.choice([0, 9])
            a['set'] = {k: new[k] for k in items}
        a.update(self.record(c))
        if rng.random() < .15: a['data'] = ' ' * len(a['data'])
        return c, 'write', a

    def other1(self, c):
        rng, ph, org = self.rng, c.ph, c.ph.org
        if org == 'lin': return self.lin_other(c)
        if ph.shared and rng.random() < .04: return c, 'unlock', {'form': 0}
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
                if not c.rkdig: return self.other1(c)
                a['rel'], a['val'] = rng.choice(['=', '>', '>=', '<', '<=']), self.some_num(c)
            else:
                a['key'] = rng.choice(['k', 'k'] + ['a%d' % i for i in range(len(ph.alts))])
                a['rel'], v = rng.choice(['=', '>', '>=', '<', '<=']), self.some_key(ph, a['key'])
                if rng.random() < .2: a['len'] = rng.randint(0, len(v) + 1)
                elif not ph.split and len(v) > 1 and rng.random() < .3: v = v[:1]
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
        return ([(p.exists, {k: (v if isinstance(v, str) else [v[0], list(v[1])]) for k, v in p.recs.items()}, list(p.lines), p.arrival, dict(p.uid), dict(p.locks)) for p in self.phys],
                [dict(c.__dict__) for c in self.conns])

    def load(self, s):
        for p, (e, r, l, a, u, k) in zip(self.phys, s[0]): p.exists, p.recs, p.lines, p.arrival, p.uid, p.locks = e, r, l, a, u, k
        for c, d in zip(self.conns, s[1]):
            c.__dict__.clear()
            c.__dict__.update(d)

    # ---- what the program prints

    def expect(self, ops):
        self.restart()
        out = []
        for i, (c, op, a) in enumerate(ops):
            self.i = i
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
            if len(st) == 3:                    # a LINAGE file's WRITE
                cl = 'C' if st[2] == 'E' and has else 'N' if st[2] == 'N' and hasnot else '-'
                st = st[:2]
            s = st if st != '0?' else '0'
            out.append('%d %s %s%s [%s] %s %s' % (i + 1, s, cl, use, (rec if rec is not None else '.' * WLEN).ljust(WLEN),
                                                  '%02d' % c.rk if c.rkdig else '%02d' % c.ctr if c.ph.org == 'lin' and c.mode else '-', '%02d' % c.dl if c.ph.dep else '-'))
        for n, i, p in sorted((ph.n, i, p) for ph in self.phys for i, p in ph.papers):
            while p and not p[-1]: p.pop()
            out.append('page cf%d-%d.prn %s' % (n, i + 1, '|'.join('^'.join(x) for x in p)))
        return out

    def phrase(self, c, op):
        """the conditional phrase the statement may have: at end, invalid key"""
        org = c.ph.org
        if op == 'unlock': return None
        if org == 'lin': return 'at end-of-page'
        if op == 'next': return 'at end'
        if op in ('read', 'start'): return 'invalid key'
        if org in ('seq', 'ls'): return None
        if org == 'rel' and c.access == 'S' and op in ('rewrite', 'delete'): return None
        if op == 'delete' and c.access == 'S': return None
        return 'invalid key'

    # ---- the program

    def source(self, ops):
        self.linopen, on = [], {}
        for c, op, a in ops:
            if op in ('open', 'close'): on[c] = op == 'open'
            self.linopen.append(on.get(c, False))
        L = ['identification division.', 'program-id. cobfile.', 'environment division.', 'input-output section.', 'file-control.']
        for c in self.conns:
            ph = c.ph
            s = '    select %s%s assign to %s' % ('optional ' if c.optional else '', c.name, '%s-nm' % c.name if ph.org == 'lin' else '"cf%d.dat"' % ph.n)
            s += {'lin': '', 'idx': ' organization indexed', 'rel': ' organization relative', 'seq': ' organization sequential', 'ls': ' organization line sequential'}[ph.org]
            if ph.org in ('idx', 'rel'): s += '\n        access mode is ' + {'S': 'sequential', 'R': 'random', 'D': 'dynamic'}[c.access]
            if ph.org == 'idx':
                src = lambda k: ' source is ' + ' '.join('%s-%s' % (c.name, p) for p in ph.parts[k]) if ph.split else ''
                s += '\n        record key is %s-k%s' % (c.name, src('k'))
                for i, (_, d) in enumerate(ph.alts): s += '\n        alternate record key is %s-a%d%s%s' % (c.name, i, src('a%d' % i), ' with duplicates' if d else '')
            if c.share: s += '\n        sharing with ' + SHARE[c.share]
            if c.lock: s += '\n        lock mode is %s%s' % ({'man': 'manual', 'auto': 'automatic'}[c.lock], ' with lock on multiple records' if c.multi else '')
            if c.rkdig: s += '\n        relative key is %s-rk' % c.name
            L.append(s + '\n        file status is %s-st.' % c.name)
        L += ['data division.', 'file section.']
        for c in self.conns:
            ph = c.ph
            lin = ''
            if ph.org == 'lin':
                v = lambda k: '%s-l%s' % (c.name, k) if ph.lin[k][0] == 'item' else str(ph.lin[k][1])
                lin = ' linage is %s lines' % v('p') + ''.join(' ' + w % v(k) for k, w in (('f', 'with footing at %s'), ('t', 'lines at top %s'), ('b', 'lines at bottom %s')) if ph.lin[k][0] != 'no')
            L.append('fd  %s%s%s.' % (c.name, lin, ' record is varying in size from %d to %d depending on %s-dl' % (ph.minlen, ph.size, c.name) if ph.dep else ''))
            if ph.split:
                L.append('01  %s-r1.' % c.name)
                for name, ln in ph.fields: L.append('    05  %s-%s pic x(%d).' % (c.name, name, ln))
                L.append('    05  filler pic x(%d).' % (ph.size - ph.keyend))
            elif ph.org == 'idx':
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
            if c.ph.org == 'lin':
                L.append('01  %s-nm pic x(20).' % c.name)
                for k, (how, v) in c.ph.lin.items():
                    if how == 'item': L.append('01  %s-l%s pic 99 value %d.' % (c.name, k, v))
        L.append('01  s2 pic 99.\n01  n1 pic 99.\n01  n2 pic 99.\n01  lp pic 99.')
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
        put = lambda k, v: L.append('    ' + ' '.join('move "%s" to %s-%s' % (ph.key(p, ph.put(k, '?' * ph.size, v)) if not ph.split else ph.put(k, '?' * ph.size, v)[ph.off[p][0]:sum(ph.off[p])], n, p) for p in ph.parts[k]))
        lk = ''
        if isinstance(a, dict):
            lk += ' advancing on lock' if a.get('adv') else ''
            lk += ' retry 2 times' if a.get('retry') else ''
            lk += {None: '', 'lock': ' with lock', 'nolock': ' with no lock', 'ign': ' ignoring lock'}[a.get('lk')]
        if op == 'open':
            if ph.org == 'lin': L.append('    move "cf%d-%d.prn" to %s-nm' % (ph.n, i + 1, n))
            a, _, sh = a.partition(' ')
            s = 'open %s%s %s' % ({'I': 'input', 'O': 'output', 'E': 'extend', 'IO': 'i-o'}[a], ' sharing with ' + SHARE[sh] if sh else '', n)
        elif op == 'unlock': s = 'unlock %s record' % n
        elif op == 'close': s = 'close ' + n
        elif op == 'next': s = 'read %s %s into w%s' % (n, 'previous' if a['prev'] else 'next', lk)
        elif op == 'read':
            if ph.org == 'rel': L.append('    move %d to %s-rk' % (a['val'], n)); s = 'read %s into w%s' % (n, lk)
            else:
                put(a['key'], a['val'])
                s = 'read %s into w%s%s' % (n, lk, '' if a['key'] == 'k' and i % 2 else ' key is %s-%s' % (n, a['key']))
        elif op == 'start':
            if a['rel'] in ('first', 'last'): s = 'start %s %s' % (n, a['rel'])
            elif ph.org == 'rel': L.append('    move %d to %s-rk' % (a['val'], n)); s = 'start %s key is %s %s-rk' % (n, a['rel'], n)
            else:
                f = '%s-%s' % (n, a['key'])
                if len(a['val']) < ph.keylen(a['key']):
                    f += '-1'
                    L.append('    move "%s" to %s' % (a['val'], f))
                else: put(a['key'], a['val'])
                s = 'start %s key is %s %s' % (n, a['rel'], f)
                if 'len' in a: L.append('    move %d to n1' % a['len']); s += ' with length n1'
        elif op == 'delete':
            s = 'delete %s record%s' % (n, lk)
            if 'junk' in a: put('k', a['junk']) if ph.org == 'idx' else L.append('    move %d to %s-rk' % (a['junk'], n))
            if c.access != 'S':
                if ph.org == 'rel': L.append('    move %d to %s-rk' % (a['val'], n))
                else: put('k', a['val'])
        else:
            if 'junk' in a: L.append('    move %d to %s-rk' % (a['junk'], n))
            if ph.org == 'rel' and c.access != 'S': L.append('    move %d to %s-rk' % (a['val'], n))
            r = '%s-r%d' % (n, a['o1'])
            if ph.dep: L.append('    move "%s" to %s move %d to %s-dl' % (a['full'], r, a['dl'], n)); s = '%s %s' % (op, r)
            elif i % 3 and ph.org != 'idx': s = '%s %s from "%s"' % (op, r, a['data'])
            else:
                # the area past a short record holds something else
                if a['o1'] == 2: L.append('    move all "#" to %s-r1' % n)
                L.append('    move "%s" to %s' % (a['data'], r)); s = '%s %s' % (op, r)
            if ph.org == 'lin':
                for k, v in a['set'].items(): L.append('    move %d to %s-l%s' % (v, n, k))
                for w, item in (('before', 'n1'), ('after', 'n2')):
                    if a[w] is None: continue
                    if a['byitem'] and a[w] != 'page': L.append('    move %d to %s' % (a[w], item))
                    s += ' %s advancing %s' % (w, 'page' if a[w] == 'page' else '%s lines' % (item if a['byitem'] else a[w]))
            s += lk
        L.append('    ' + s)
        if op not in ('open', 'close') and self.phrase(c, op):
            p = self.phrase(c, op)
            if a['form'] & 1: L.append('        %s move "C" to c' % p)
            if a['form'] & 2: L.append('        not %s move "N" to c' % p)
            if a['form']: L.append('    end-%s' % ('read' if op == 'next' else op))
        st = n + '-st'
        if op == 'next' and a['prev'] and ph.org == 'idx': st = None
        L2 = '    display "%d " %s " " c u " [" w "] " ' % (i + 1, '%s-st' % n if st else '%s-sx' % n)
        if ph.org == 'lin' and self.linopen[i]: L.append('    move linage-counter of %s to s2' % n); L2 += 's2 " " '
        elif c.rkdig: L.append('    move %s-rk to s2' % n); L2 += 's2 " " '
        else: L2 += '"- " '
        L2 += '%s-dl' % n if ph.dep else '"-"'
        if st is None: L2 = L2.replace('%s-sx' % n, '%s-st' % n)
        # in a loop of one turn, which the compiler makes an island of (registers for items, the phrases branches of its own)
        if (i * 7 + self.seed) % 3 == 0: L = ['    perform varying lp from 1 by 1 until lp > 1'] + ['    ' + l for l in L] + ['    end-perform']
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
        if x.endswith(('.dat', '.prn', '.key')): os.remove(os.path.join(d, x))
    p = subprocess.run(['bash', os.path.join(ROOT, 'cobol', 'compile.sh'), '-free', std, f, '-o', os.path.join(d, 'p.s32x')], capture_output=True, text=True)
    if p.returncode: return ['BUILD ' + (p.stdout + p.stderr).strip()[:600]]
    try: p = subprocess.run([emu, '-q', 'p.s32x'], cwd=d, capture_output=True, text=True, errors='replace', timeout=60)
    except subprocess.TimeoutExpired: return ['TIMEOUT']
    out = p.stdout.splitlines()
    if p.returncode or p.stderr.strip(): out.append('EXIT %d %s' % (p.returncode, p.stderr.strip()[:200]))
    return out + papers(d)


def papers(d):
    """the LINAGE files a program left: lines by '|', what one was printed over with after '^'"""
    L = []
    for x in os.listdir(d):
        if not x.endswith('.prn'): continue
        t = open(os.path.join(d, x), encoding='latin-1', newline='').read().rstrip('\n')
        L.append(([int(v) for v in x[2:-4].split('-')], 'page %s %s' % (x, t.replace('\n', '|').replace('\r', '^'))))
    return [t for _, t in sorted(L)]


def first_diff(want, got):
    got = norm(want, got)
    for i in range(max(len(want), len(got))):
        w, g = want[i] if i < len(want) else '(nothing)', got[i] if i < len(got) else '(nothing)'
        if w != g: return i, w, g
    return None


def describe(m, ops, i):
    if i >= len(ops): return ''
    c, op, a = ops[i]
    return '%s %s access %s%s, open %s' % (op if not (op == 'next' and a['prev']) else 'previous', c.ph.org, c.access, ''.join(w for w, x in ((' varying', c.ph.varying), (' split', c.ph.split), (' shared %s %s%s' % (c.share, c.lock, ' multiple' if c.multi else ''), c.ph.shared)) if x), opened_as(m, ops, i))


def opened_as(m, ops, i):
    m.restart()
    for o in ops[:i]: m.do(*o)
    return ops[i][0].mode or 'not'


def check(seed, n, emu, tmp):
    d = tempfile.mkdtemp(prefix='cf%d-' % seed, dir=tmp)
    try:
        m = Model(seed)
        ops = m.generate(n)
        df = first_diff(m.expect(ops), run_ours(m.source(ops), d, emu, m.std))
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
        df = first_diff(want, run_ours(m.source(o), d, emu, m.std))
        return df is not None and not df[2].startswith('BUILD')
    try:
        if not bad(ops): return None
        df = first_diff(m.expect(ops), run_ours(m.source(ops), d, emu, m.std))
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
        return m, ops, run_ours(m.source(ops), d, emu, m.std)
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
            got = open(os.path.join(d, str(s), 'out'), errors='replace').read().splitlines() + papers(os.path.join(d, str(s)))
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
