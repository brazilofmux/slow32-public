#!/usr/bin/env python3
"""realbits.py SEED DIR -- real literals for tests/run-realbits.sh: the hard
cases (ties, the largest double, subnormals, long digit strings) and 3,000
random ones, as DIR/RT.PAS, a Turbo program printing each one's eight
bytes, and DIR/want.txt, the bytes Python's float() (correctly rounded)
gives."""
import random, struct, sys
random.seed(int(sys.argv[1]))
import os
os.chdir(sys.argv[2])
hard = ['1e23', '1e36', '1.7976931348623157e308', '1.7976931348623158e308',
        '2.2250738585072011e-308', '2.2250738585072014e-308', '4.9e-324',
        '5e-324', '2.4703282292062328e-324', '2.4703282292062327e-324',
        '9007199254740993.0', '9007199254740995.0', '0.1', '0.3', '1.0',
        '123456789012345678901234567890.0', '3.14159265358979323846264338327950288',
        '1e-300', '1e300', '8.98846567431158e307', '1.0e22', '1.0e-22',
        '7.2057594037927933e16', '4.4501477170144023e-308',
        '2.2250738585072012e-308', '1.00000000000000011102230246251565404236316680908203125',
        '1.00000000000000011102230246251565404236316680908203124',
        '1.00000000000000011102230246251565404236316680908203126',
        '6.9294956446009195e15', '3.0e-310', '1e-320', '7e-321']
lits = list(hard)
for _ in range(3000):
    nd = random.choice([1, 2, 5, 10, 15, 16, 17, 18, 20, 25, 40])
    digs = str(random.randint(1, 9)) + ''.join(random.choice('0123456789') for _ in range(nd - 1))
    e = random.randint(-340, 300)
    lit = digs[0] + '.' + (digs[1:] or '0') + 'e' + str(e)
    try:
        v = float(lit)
    except OverflowError:
        continue
    if v == float('inf'):
        continue
    lits.append(lit)
with open('RT.PAS', 'w') as f:
    f.write('program rt;\nvar x: real; b: array [1..8] of byte absolute x;\n')
    f.write('procedure show;\nvar i: integer;\nbegin\n  for i := 1 to 8 do write(b[i], \' \');\n  writeln\nend;\nbegin\n')
    for l in lits:
        f.write('  x := %s; show;\n' % l)
    f.write('end.\n')
with open('want.txt', 'w') as f:
    for l in lits:
        f.write(' '.join(str(c) for c in struct.pack('<d', float(l))) + ' \n')
with open('lits.txt', 'w') as f:
    f.write('\n'.join(lits) + '\n')
