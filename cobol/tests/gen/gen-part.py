#!/usr/bin/env python3
"""Generate conditions over operands whose length only the run knows
(cobol ISSUES-156; GEN=part tests/gen/run-gen.sh ...).

    gen-part.py SEED [CONDITIONS] > prog.cbl

Parts with a computed start or length, FUNCTION TRIM, and a group over an
OCCURS DEPENDING ON table, against one another, items, literals, SPACES,
ZEROS and ALL literals, in every relation.  Each answer is worked out here
(the shorter operand padded with spaces, 2023 8.8.4.2.4; a figurative
constant as long as the other operand, 8.3.3.6.4 rule 2); the program
prints the conditions it gets wrong, then "done".
"""
import random
import sys

rng = random.Random(int(sys.argv[1]))
count = int(sys.argv[2]) if len(sys.argv) > 2 else 60

print('identification division. program-id. partcmp.')
print('data division. working-storage section.')
items = []                      # (name, value)
for i in range(6):
    v = ''.join(rng.choice('  0011-AB') for _ in range(rng.randint(3, 9)))
    items.append(('a%d' % i, v))
    print('01 a%d pic x(%d) value "%s".' % (i, len(v), v))
items.append(('d1', '10010'))
print('01 d1 pic 9(5) value 10010.')
for k in range(1, 6):
    print('01 k%d pic %s value %d.' % (k, rng.choice(['9 comp', '99', '9 comp-5']), k))
odo = ''.join(rng.choice('0011A') for _ in range(rng.randint(1, 5)))
print('01 odn pic 9 value 5.')
print('01 odg. 05 odt pic x occurs 1 to 6 depending on odn.')
print('01 r pic x.')
print('procedure division.')
print('    move %d to odn move "%s" to odg.' % (len(odo), odo))


def varying():
    """an operand of run-time length: (text, value)"""
    f = rng.random()
    if f < .1: return 'odg', odo
    name, v = rng.choice(items)
    if f < .2 and name != 'd1' and v.strip(' '): return 'function trim(%s)' % name, v.strip(' ')
    s = rng.randint(1, min(len(v), 5))
    n = rng.randint(1, min(5, len(v) - s + 1))
    start = 'k%d' % s if rng.random() < .5 else str(s)
    f = rng.random()
    length = 'k%d' % n if f < .6 else 'k%d - 1' % (n + 1) if f < .75 and n < 5 else str(n)
    return '%s(%s:%s)' % (name, start, length), v[s - 1:s - 1 + n]


for q in range(count):
    x, a = varying()
    f = rng.random()
    fill = None
    if f < .4: y, b = varying()
    elif f < .55: y, fill = 'spaces', ' '
    elif f < .65: y, fill = 'zeros', '0'
    elif f < .75: y, fill = rng.choice([('all "1"', '1'), ('all "01"', '01')])
    elif f < .9:
        b = ''.join(rng.choice(' 01-A') for _ in range(rng.randint(1, 6)))
        y = '"%s"' % b
    else: y, b = rng.choice(items[:6])
    if fill: b = (fill * len(a))[:len(a)]
    if rng.random() < .4: x, a, y, b = y, b, x, a
    m = max(len(a), len(b))
    a, b = a.ljust(m), b.ljust(m)
    op, true = rng.choice([('=', a == b), ('=', a == b), ('not =', a != b), ('<', a < b), ('>', a > b), ('<=', a <= b), ('>=', a >= b)])
    print('    if %s %s %s move "T" to r else move "F" to r end-if' % (x, op, y))
    print('    if r not = "%s" display "wrong %d: %s".' % ('T' if true else 'F', q + 1, ('%s %s %s' % (x, op, y)).replace('"', "'")))
print('    display "done". stop run.')
