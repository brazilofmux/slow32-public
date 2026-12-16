#!/usr/bin/env python3
"""exprqb.py -- random expressions held to QBasic 1.1 itself.

Each program prints 24 expressions over variables of the four numeric
types, with ON ERROR GOTO telling an error's number; the interpreter and
QBasic (nbs.py) must print the same.  Three kinds of difference are known
and only counted (LANGUAGE.md, "Arithmetic"):

    digits    the 8087's 80-bit arithmetic: the last digits of a value, or
              a comparison of a power that turns on them
    order     an expression wrong twice over, where QBasic converts a left
              operand to an integer before it works out the right one
    range     a value past a DOUBLE inside an expression, or a LONG product
              of -2147483648

    exprqb.py [-n PROGRAMS] [-s FIRST-SEED]      exit 1 if any other differs
    exprqb.py --loops ...   FOR loops of random bounds and steps instead, how
                            many turns each takes and where its counter ends
                            (a DOUBLE loop's last turn is among the digits)

Its first runs (2026-12-16) found NOT refused as an operand, \\ and MOD
of a float typed by its value, powers past the range taken for
infinities, and a ^ -b ^ c read as (a ^ -b) ^ c.  Two large values that
cancel leave any digits at all: seeds 1140 and 1236 differ so.
"""
import argparse, concurrent.futures as cf, os, random, sys, tempfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import nbs

VALUES = {
    '%': '0 1 -1 2 3 -3 7 10 100 255 181 182 -181 32767 -32767 -32768 16384 200',
    '&': '0 1 -1 3 7 -7 32768 65536 100000 -100000 46340 46341 2147483647 -2147483647 16777217',
    '!': '0 1 .5 -.5 1.5 2.5 -2.5 3.1 .1 -7.7 32767.5 32768 1E10 1E+20 1E+38 1E-20 16777216',
    '#': '0 1 .5 2.5 -3.5 .1 1D15 123456789.125 1D+200 1D-200 1D+300 3.7 -2147483648.5 32767.4999',
}
BINARY = '+ - * / \\ MOD ^ AND OR XOR EQV IMP = <> < > <= >='.split()
WEIGHTS = [5, 5, 5, 5, 4, 4, 3, 2, 2, 2, 1, 1, 1, 1, 1, 1, 1, 1]
EACH = 24

def expr(r, depth):
    if depth == 0 or r.random() < .15:
        if r.random() < .25:
            return r.choice('1 2 3 10 .5 2.5 7 100 1.1 3# 1.5# 100000'.split())
        return r.choice('ab') + r.choice('%&!#')
    x = r.random()
    if x < .08: return '-' + expr(r, depth - 1)
    if x < .14: return 'NOT ' + expr(r, depth - 1)
    if x < .35: return '(' + expr(r, depth) + ')'
    op = r.choices(BINARY, WEIGHTS)[0]
    return expr(r, depth - 1) + ' ' + op + ' ' + expr(r, depth - 1)

def program(seed):
    r = random.Random(seed)
    lines = ['ON ERROR GOTO h']
    for i in range(EACH):
        lines.append(': '.join(v + t + ' = ' + r.choice(VALUES[t].split()) for v in 'ab' for t in VALUES))
        lines.append('PRINT %d; %s' % (i, expr(r, r.choice([1, 1, 2, 2, 3]))))
    return '\n'.join(lines + ['END', 'h: PRINT "E"; ERR', 'RESUME NEXT']) + '\n'

def loops(seed):
    r = random.Random(seed)
    lines = ['ON ERROR GOTO h']
    for i in range(EACH):
        step = r.choice('.1 .2 .3 .7 1.1 .01 1 2 .25 1.5 2.5 .1# .3# 1/3 -.1 -1 -.7 1/7'.split())
        first = r.choice('0 1 .5 -1 2.5 .1 1/3 100 1000 .3#'.split())
        last = '%s + %d * %s' % (first, r.choice([1, 2, 3, 5, 7, 10, 13, 30]), step)
        if r.random() < .4: last = r.choice('1 2 10 -3 1.5 .9# 101 0'.split())
        t = r.choice('%&!!!#')
        lines.append('c = 0: FOR x%s = %s TO %s STEP %s: c = c + 1: IF c > 60 THEN EXIT FOR' % (t, first, last, step))
        lines.append('NEXT: PRINT %d; c; x%s' % (i, t))
    return '\n'.join(lines + ['END', 'h: PRINT "E"; ERR', 'RESUME NEXT']) + '\n'

def answers(out):
    """the number each PRINT made, or 'E n'"""
    if isinstance(out, str): return None
    d, k = {}, None
    for line in ' \n'.join(out).split('\n'):
        t = line.split()
        if t and t[0].isdigit():
            k = int(t[0])
            d[k] = ' '.join(t[1:])
        elif t and k is not None:
            d[k] = line.strip()
    return d

def number(s):
    try: return float(s.replace('D', 'E'))
    except ValueError: return None

def kind(ours, qb, text):
    if text.startswith('NEXT'): return 'digits' if text.endswith('#') else None
    a, b = number(ours or ''), number(qb or '')
    if a is not None and b is not None:
        if any(c in text for c in '=<>') and '^' in text: return 'digits'   # (compared)
        return 'digits' if abs(a - b) <= 1e-11 * max(abs(a), abs(b), 1e-4) else None
    if (ours or '').startswith('E ') and (qb or '').startswith('E '): return 'order'
    if '#INF' in (qb or '') or qb == 'E 6' or ours in ('E 6', 'E 11'): return 'range'
    return None

def one(seed, make=program):
    src = make(seed)
    with tempfile.TemporaryDirectory() as d:
        path = os.path.join(d, 'p.bas')
        open(path, 'w').write(src)
        ours = answers(nbs.run_sbasic(path, b''))
    return seed, src.split('\n'), ours, answers(nbs.run_qbasic((src + 'SYSTEM\n').encode(), b'', nbs.qbasic_exe()))

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('-n', type=int, default=300)
    ap.add_argument('-s', type=int, default=0)
    ap.add_argument('--loops', action='store_true')
    a = ap.parse_args()
    if not nbs.qbasic_exe(): sys.exit(2)
    count = {'same': 0, 'digits': 0, 'order': 0, 'range': 0, 'DIFFER': 0}
    with cf.ThreadPoolExecutor(8) as ex:
        for seed, src, ours, qb in ex.map(lambda s: one(s, loops if a.loops else program), range(a.s, a.s + a.n)):
            if ours is None or qb is None:
                print('seed %d: no answer (%s)' % (seed, 'ours' if ours is None else 'QBasic'))
                count['DIFFER'] += 1
                continue
            for k in range(EACH):
                x, y = ours.get(k), qb.get(k)
                what = 'same' if x == y else kind(x, y, src[2 + 2 * k]) or 'DIFFER'
                count[what] += 1
                if what == 'DIFFER':
                    print('seed %d\n  %s\n  %s\n  ours %s, QBasic %s' % (seed, src[1 + 2 * k], src[2 + 2 * k], x, y))
    print('  '.join('%s %d' % c for c in count.items()))
    return 1 if count['DIFFER'] else 0

if __name__ == '__main__':
    sys.exit(main())
