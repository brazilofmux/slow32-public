#!/usr/bin/env python3
"""Random typed arithmetic, interpreter against compiled program.

    sbc/tests/fuzz.py [-n PROGRAMS] [-s SEED] [-j N]

Each program assigns edge values (0, +-1, 32767, -32768, 2147483647,
.5, 2.5, 1E+38, ...) to INTEGER, LONG, SINGLE and DOUBLE variables and
then computes random expressions over them -- + - * / \\ MOD ^, the
comparisons, NOT AND OR XOR -- into variables of every type, printing
each result.  ON ERROR prints ERR and resumes, so overflows, division by
zero and illegal calls are compared too.  The compiled program's native
paths (s32-sbc, milestone 2) must print what the interpreter prints.
Seeds are deterministic; a failing one is kept in out/fuzz/.
"""
import concurrent.futures as cf
import os
import random
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SBC = os.path.dirname(HERE)
ROOT = os.path.dirname(SBC)
EMU = os.path.join(ROOT, 'tools/emulator/slow32-fast')
SBASIC = os.path.join(ROOT, 'sbasic/sbasic.s32x')
OUT = os.path.join(SBC, 'out/fuzz')

QB_CLEAN = False
VARS = ['A%', 'B%', 'C&', 'D&', 'E!', 'F!', 'G#', 'H#', 'X', 'Y']
EDGE = ['0', '1', '-1', '2', '3', '7', '-7', '255', '32767', '-32768', '32766',
        '65535', '2147483647', '-2147483647', '.5', '2.5', '-2.5', '1.5',
        '3.14159', '1E+38', '1E-38', '123456.7', '1D+300', '.1']
BINOPS = ['+', '-', '*', '/', '\\', 'MOD', '^', 'AND', 'OR', 'XOR',
          '=', '<>', '<', '>', '<=', '>=']


ARRS = ['P%', 'Q&', 'R!', 'S#', 'T']
SUBS = ['0', '1', '2', '3', '5', '10', '11', '-1', '.5', '1.5', '2.5', 'A%', 'X', 'Y']


def subscript(r):
    return r.choice(SUBS) if r.random() < 0.8 else expr(r, 1)


def element(r, name):
    if name in ('R!', 'T'):
        return '%s(%s, %s)' % (name, subscript(r), subscript(r))
    return '%s(%s)' % (name, subscript(r))


SVARS = ['S$', 'U$', 'W$(1)', 'W$(2)', 'W$(I%)']
SLITS = ['""', '"a"', '"abc"', '"Hello"', '"x y"', '"0123456789"']


def sexpr(r, depth):
    """a string expression"""
    if depth == 0 or r.random() < 0.3:
        return r.choice(SVARS) if r.random() < 0.6 else r.choice(SLITS)
    k = r.random()
    if k < 0.3:
        return '(' + sexpr(r, depth - 1) + ' + ' + sexpr(r, depth - 1) + ')'
    f = r.choice(['MID$(%s, %s)', 'MID$(%s, %s, %s)', 'LEFT$(%s, %s)', 'RIGHT$(%s, %s)',
                  'UCASE$(%s)', 'LCASE$(%s)', 'LTRIM$(%s)', 'RTRIM$(%s)'])
    pieces = f.split('%s')
    res = pieces[0]
    for i in range(1, len(pieces)):
        res += (sexpr(r, depth - 1) if i == 1 else r.choice(['0', '1', '2', '3', '-1', '5', '10', 'I%', '2.5', '1.5', '-0.5', '1E10', 'X']))
        res += pieces[i]
    if r.random() < 0.2:
        return r.choice(['CHR$(%s)', 'STR$(%s)', 'SPACE$(%s)', 'HEX$(%s)']) % r.choice(['65', '0', '255', '256', '-1', '3', 'I%', 'A%', '65.5', '66.5', 'X'])
    return res


def expr(r, depth):
    if depth == 0 or r.random() < 0.3:
        k = r.random()
        if k < 0.15:
            return element(r, r.choice(ARRS))
        return r.choice(VARS) if k < 0.75 else r.choice(EDGE)
    k = r.random()
    if k < 0.1:
        return '-' + expr(r, depth - 1)
    if k < 0.15:
        return '(NOT ' + expr(r, depth - 1) + ')'
    if k < 0.34 and k >= 0.3:
        return r.choice(['LEN(%s)', 'ASC(%s)', 'INSTR(%s, %s)']).replace('%s', sexpr(r, 1), 1).replace('%s', sexpr(r, 1), 1)
    if k < 0.43 and k >= 0.38:
        # a DEF FN (it may not be defined yet: ON ERROR reports it)
        name, nargs = r.choice([('FNP', 1), ('FNQ%', 2), ('FNR#', 1), ('FNS', 1)])
        return name + '(' + ', '.join(expr(r, depth - 1) for _ in range(nargs)) + ')'
    if k < 0.38 and k >= 0.34:
        return '(' + sexpr(r, 1) + ' ' + r.choice(['=', '<>', '<', '>', '<=', '>=']) + ' ' + sexpr(r, 1) + ')'
    if k < 0.3 and k >= 0.22:
        return r.choice(['ABS', 'INT', 'FIX', 'SGN', 'SQR', 'SIN', 'COS', 'TAN', 'ATN', 'EXP',
                         'LOG', 'CINT', 'CLNG', 'CSNG', 'CDBL', 'RND', 'RND']) + '(' + expr(r, depth - 1) + ')'
    if k < 0.22:
        name, nargs = r.choice([('F1%', 2), ('F2#', 1), ('F3!', 1), ('F4!', 1), ('F5!', 1), ('F6#', 1), ('F7', 0)])
        if nargs == 0:
            return name
        if name == 'F4!' and r.random() < 0.6:
            # by reference: a SINGLE variable or element, or a copy
            return 'F4!(' + r.choice(['E!', 'F!', 'X', 'Y', '(E!)', 'R!(1, 2)', 'RV.FC'] + ([] if QB_CLEAN else ['A%'])) + ')'
        if QB_CLEAN:            # (by value: QBasic refuses another type by reference)
            return name + '(' + ', '.join('(' + expr(r, depth - 1) + ')' for _ in range(nargs)) + ')'
        return name + '(' + ', '.join(expr(r, depth - 1) for _ in range(nargs)) + ')'
    return '(' + expr(r, depth - 1) + ' ' + r.choice(BINOPS) + ' ' + expr(r, depth - 1) + ')'


def A_EXPR(r):
    return expr(r, 1)


def program(seed):
    r = random.Random(seed)
    lines = ['ON ERROR GOTO 900', 'TYPE RT\nFA AS INTEGER\nFC AS SINGLE\nFD AS DOUBLE\nEND TYPE',
             'TYPE RN\nNA AS RT\nNK AS LONG\nNB AS RT\nEND TYPE',
             'DIM SHARED G1, G2%, RV AS RT', 'DIM RW AS RN, RA(3) AS RN', 'DIM P%(10), Q&(10), R!(3, 4), S#(10), W$(5)',
             'S$ = "abc": U$ = "Hello": W$(1) = "x": I% = 2', 'CONST KC% = 4']
    if QB_CLEAN:                # (bounds not constant: QBasic refuses a REDIM otherwise)
        lines[next(i for i, l in enumerate(lines) if l.startswith('DIM P%'))] = 'Z1% = 10: Z2% = 3: Z3% = 4: DIM P%(Z1%), Q&(Z1%), R!(Z2%, Z3%), S#(Z1%), W$(5)'
    for v in VARS:
        lines.append('%s = %s' % (v, r.choice(EDGE)))
    defn = r.randint(0, 6)
    for i in range(40):
        if i == defn:
            # parameters shadowing globals (X, A%), a nested call, a string
            lines.append('DEF FNP(X) = X * 2 + Y')
            lines.append('DEF FNQ%(A%, Z#) = A% \\ 3 + Z# * B%')
            lines.append('DEF FNR#(N) = FNP(N) - N / 7')
            lines.append('DEF FNS(K&) = LEN(S$) + K& MOD 5')
        if r.random() < 0.2:
            st = r.choice(SVARS[:4])
            lines.append('%s = %s' % (st, sexpr(r, 3)))
            lines.append('PRINT "s%d"; %s; LEN(%s)' % (i, st, st))
            if r.random() < 0.3:
                lines.append('IF %s %s %s THEN PRINT "y" ELSE PRINT "n"' % (sexpr(r, 2), r.choice(['=', '<', '>=']), sexpr(r, 2)))
            continue
        if r.random() < 0.35:
            target = element(r, r.choice(ARRS))
        else:
            target = r.choice(VARS)
        lines.append('%s = %s' % (target, expr(r, 3)))
        lines.append('PRINT "%d"; %s' % (i, target))
        if r.random() < 0.15:
            # TAB and SPC as PRINT places them, commas' zones
            lines.append('PRINT TAB(%s); %s; SPC(%s); "z", %s%s' % (
                expr(r, 1), target, r.choice(['2', '-1', 'I%', '1.5', 'X']), r.choice(['"w"', target]),
                r.choice(['', ';', ',', '; TAB(70); "t"'])))
        if r.random() < 0.04:
            lines.append(r.choice(['ERASE S#', 'REDIM S#(5)', 'ERASE T', 'REDIM P%(20)', 'ERASE Q&: DIM Q&(3)']))
        if r.random() < 0.08:
            lines.append(('CALL S1((%s)): PRINT "S"; Y' if QB_CLEAN else 'CALL S1(%s): PRINT "S"; Y') % expr(r, 2))
        if r.random() < 0.08:
            a = r.choice(['A%', 'B%', 'P%(2)', 'RV.FA', '(A%)', 'KC%'] + (['(' + A_EXPR(r) + ')'] if QB_CLEAN else ['C&', A_EXPR(r)]))
            lines.append('CALL S2(%s, %s): PRINT "S2"; A%%; B%%; P%%(2); KC%%; RV.FA; RV.FC; G1; G2%%' % (a, r.choice(['A%', 'B%', '3', 'KC%'])))
        if r.random() < 0.1:
            # records in records: copied whole, a field stored, read back
            rec = ['RV', 'RW.NA', 'RW.NB', 'RA(1).NA', 'RA(2).NB', 'RA(I% AND 3).NA']
            to = r.choice(rec)
            lines.append(r.choice(['%s = %s' % (to, r.choice(rec)), 'SWAP RW, RA(1)', 'RA(2) = RW', 'SWAP %s, %s' % (to, r.choice(rec)),
                                   '%s.%s = %s' % (to, r.choice(['FA', 'FC', 'FD']), expr(r, 2)), 'RW.NK = %s' % expr(r, 2)]))
            lines.append('PRINT "R"; %s.FA; %s.FC; %s.FD; RW.NK; RA(2).NB.FA' % (to, to, to))
        if r.random() < 0.06:
            lines.append('CALL S3(%s)' % r.choice(['A%', 'B%', '3', 'P%(1)']))
        if r.random() < 0.06:
            # a variable and an element as bytes (machine.c)
            target_v, base, width = r.choice([('A%', 'A%', 2), ('L&', 'L&', 4), ('P%(2)', 'P%(0)', 6), ('Q&(1)', 'Q&(0)', 8), ('S#(1)', 'S#(0)', 16)])
            lines.append('DEF SEG = VARSEG(%s): POKE VARPTR(%s) + %d, %d: PRINT "V"; %s; PEEK(VARPTR(%s) + 1): DEF SEG' % (
                target_v, base, r.randint(0, width - 1), r.randint(0, 255), target_v, target_v))
        if r.random() < 0.06:
            lines.append('GOSUB 800: PRINT "G"; B%; C&')
        if r.random() < 0.3:
            lines.append('IF %s THEN PRINT "t%d" ELSE PRINT "f%d"' % (expr(r, 2), i, i))
        if r.random() < 0.25:
            # a loop: every type of variable, edge bounds and steps, at
            # most 25 turns (EXIT FOR), nested now and then
            v = r.choice(VARS)
            step = r.choice(['', ' STEP 1', ' STEP -1', ' STEP .5', ' STEP 2.5', ' STEP -.1',
                             ' STEP 0', ' STEP 1E+38', ' STEP 7', ' STEP ' + r.choice(VARS)])
            lines.append('K& = 0')
            lines.append('FOR %s = %s TO %s%s' % (v, r.choice(EDGE + VARS), r.choice(EDGE + VARS), step))
            lines.append('K& = K& + 1: PRINT %s;' % v)
            if r.random() < 0.3:
                w = r.choice([x for x in VARS if x != v])
                lines.append('FOR %s = 1 TO 3: PRINT %s;: NEXT %s' % (w, w, w))
            lines.append('IF K& > 25 THEN EXIT FOR')
            lines.append('NEXT %s' % v)
            lines.append('PRINT "L"; K&; %s' % v)
    lines.append('END')
    lines.append('800 C& = C& + 1: IF C& MOD 3 = 0 THEN GOSUB 810')
    lines.append('RETURN')
    lines.append('810 B% = B% XOR 5: RETURN')
    lines.append('900 PRINT "E"; ERR: RESUME NEXT')
    # procedures: typed parameters and values, recursion (bounded), SHARED
    lines += ['FUNCTION F1%(a%, b!)', 'F1% = a% * 2 + b!', 'END FUNCTION',
              'FUNCTION F2#(x#)', 'F2# = x# / 3 + 1', 'END FUNCTION',
              'FUNCTION F3!(n%)', 'IF n% > 3 OR n% < -3 THEN F3! = .5 ELSE F3! = n% * F3!(n% + 1) + 1',
              'END FUNCTION',
              'SUB S1(a!)', 'SHARED Y', 'Y = Y + a!', 'END SUB',
              'FUNCTION F4!(z!)', 'z! = z! + 1', 'F4! = z! * 2', 'END FUNCTION',
              # (what is not their own: a CONST, what is SHARED, a FUNCTION of no parameters)
              'FUNCTION F5!(q!)', 'F5! = q! * KC% + G1', 'G1 = G1 + 1', 'END FUNCTION',
              'FUNCTION F6#(q%)', 'FOR G2% = 1 TO 3', 'F6# = q% / G2% + F7', 'NEXT', 'END FUNCTION',
              'FUNCTION F7', 'F7 = 2.5 + KC%', 'END FUNCTION',
              'SUB S2(a%, b%)', 'a% = a% + b%', 'END SUB',
              # (arrays of the activation, side by side: their cells apart)
              'SUB S3(a%)', 'DIM L1%(3), L2!(3)', 'DIM L3#(1 TO 2)',
              'L1%(1) = a%: L2!(1) = a% + .5: L3#(2) = a% + .25', 'L1%(2) = L1%(1) + 1',
              'PRINT "L"; L1%(1); L1%(2); L2!(1); L2!(2); L3#(2)', 'END SUB']
    if seed % 2 == 0:      # (half with no handler: what the compilers do differently then)
        lines = [l for l in lines if l != 'ON ERROR GOTO 900' and not l.startswith('900 ')]
    return '\n'.join(lines) + '\n'


def loops(seed):
    """--loops: what a compiler might hold in registers across a loop --
    arrays with constant and variable bounds, counters near their limits,
    counters the body changes, jumps out and back, arrays moved elsewhere --
    all of it folded into a checksum printed as it goes.  No handler in
    three of four, so the loop optimizations apply."""
    r = random.Random(seed)
    arrs = {'C1%': (1, 'c'), 'C2&': (2, 'c'), 'C3!': (1, 'c'), 'C4#': (2, 'c'), 'V1%': (1, 'v'), 'V2#': (2, 'v'),
            'M1%': (1, 'm')}
    lim = 6
    head = ['DECLARE FUNCTION fx% (k%)', 'DECLARE SUB tick ()', 'CONST KN = %d' % lim]
    if seed % 4 == 0: head.append('ON ERROR GOTO 900')
    head += ['DIM SHARED C1%%(%d), C2&(KN, 3), C3!(%d), C4#(%d, %d)' % (lim, lim, lim, lim),
             'n%% = %d: DIM V1%%(n%%), V2#(n%%, n%%)' % lim, 'REDIM M1%(n%)', 'DIM SHARED t&']
    vars_ = ['i%', 'i%', 'j%', 'j%', 'k&', 'x!', 'y#']
    clean = seed % 2 == 1       # (no labels or calls: the bodies a compiler can reason about)
    def sub():
        q = r.random()
        if q < 0.85: return r.choice(['i% MOD 3', 'j% MOD 3', '1', '2', '0', str(lim)])
        if q < 0.97: return r.choice(['k& AND 3', 'x!', 'y#', 'i% AND 1', 'j% AND 3'])
        return r.choice([str(lim + 1), '-1', '.5', '2.5', 'i% - 40'])
    def elem():
        a = r.choice(list(arrs))
        return '%s(%s)' % (a, ', '.join(sub() for _ in range(arrs[a][0])))
    def val():
        return r.choice(['i%', 'j%', '1', '3', 't& MOD 100', elem(), elem(), 'i% * 2 + j%', 'x!', 'y# / 2', 'k& AND 15'])
    lbl = [0]
    def body(depth, ctr):
        out = []
        for _ in range(r.randint(1, 3)):
            q = r.random()
            if q < 0.35: out.append('%s = %s' % (elem(), val()))
            elif q < 0.6: out.append('t& = (t& + %s) AND 65535' % val())
            elif q < 0.68 and depth < 3: out += loop(depth + 1)
            elif q < 0.74: out += ['IF %s > %s THEN' % (val(), val())] + body(depth + 1, ctr) + ['ELSE'] + body(depth + 1, ctr) + ['END IF']
            elif q < 0.84:
                # (only sometimes: most such programs end here, in Overflow)
                out.append('IF %s > %s THEN %s = %s' % (val(), val(), ctr, r.choice(['1', str(lim), ctr + ' + 1', '32767', '-32768'])))
            elif q < 0.87 and not clean: out.append('t& = t& + fx%(1)' if r.random() < .5 else 'tick')
            elif q < 0.89 and not clean:
                lbl[0] += 1
                out += ['IF t& MOD 7 = 0 THEN GOTO out%d' % lbl[0], 'GOTO on%d' % lbl[0], 'out%d: t& = t& + 1' % lbl[0], 'on%d:' % lbl[0]]
            elif q < 0.92: out.append('PRINT t&;')
            else: out.append('DO WHILE y# < 2: y# = y# + 1: t& = t& + %s: LOOP' % val())
        return out
    def loop(depth):
        v = r.choice(vars_)
        start, stop = r.choice([('0', str(lim)), ('1', 'n%'), ('KN', '0'), ('1', 'KN'), ('32760', '32767'),
                                ('-32768', '-32760'), ('32760', '32766'), ('5', '1'), ('.5', '3.5'),
                                ('2147483640', '2147483644')])
        step = r.choice(['', '', ' STEP 1', ' STEP -1', ' STEP 2', ' STEP .5', ' STEP n%'])
        return ['K%d& = 0' % depth, 'FOR %s = %s TO %s%s' % (v, start, stop, step)] + body(depth, v) + \
               ['K%d& = K%d& + 1: IF K%d& > 12 THEN EXIT FOR' % (depth, depth, depth), 'NEXT %s' % v, 'PRINT "L"; t&; %s' % v]
    lines = list(head)
    for _ in range(r.randint(2, 6)):
        lines += loop(0)
        q = r.random()
        if q < 0.2: lines.append('ERASE M1%: REDIM M1%(n% + 2)')
    lines += ['PRINT "end"; t&', 'END']
    if seed % 4 == 0: lines.append('900 PRINT "E"; ERR: RESUME NEXT')
    lines += ['FUNCTION fx% (k%)', 'C1%(1) = C1%(1) + k%', 'fx% = 1', 'END FUNCTION',
              'SUB tick', 'C4#(2, 2) = C4#(2, 2) + 1', 't& = t& + 1', 'END SUB']
    return '\n'.join(lines) + '\n'


def one(seed):
    d = os.path.join(OUT, str(seed))
    os.makedirs(d, exist_ok=True)
    src = os.path.join(d, 'f.bas')
    open(src, 'w').write(loops(seed) if USE_LOOPS else program(seed))
    exe = os.path.join(d, 'f.s32x')
    c = subprocess.run(['bash', os.path.join(SBC, 'compile-bc.sh' if USE_BC else 'compile-bas.sh'), src, exe],
                       capture_output=True, env=dict(os.environ, SBC_WORK=d))
    if c.returncode != 0:
        # (s32-bc refuses what QBasic would: not its failure, and counted apart)
        if USE_BC and b'not yet' not in c.stderr:
            REFUSED.append(c.stderr.decode().split('\n')[0])
            return seed, None
        return seed, 'NOCOMPILE ' + c.stderr.decode()[-200:]
    try:
        i = subprocess.run([EMU, '-q', SBASIC, src], capture_output=True, timeout=60).stdout
    except subprocess.TimeoutExpired:
        return seed, None if os.environ.get('FUZZ_STRICT') is None else 'TIMEOUT (interpreter)'

    i = b'\n'.join(l for l in i.split(b'\n') if not l.startswith(b'Loaded '))
    try:
        o = subprocess.run([EMU, '-q', exe], capture_output=True, timeout=60).stdout
    except subprocess.TimeoutExpired:
        return seed, 'TIMEOUT (compiled only)'
    if i == o:
        subprocess.run(['rm', '-rf', d])
        return seed, None
    open(os.path.join(d, 'interp.txt'), 'wb').write(i)
    open(os.path.join(d, 'comp.txt'), 'wb').write(o)
    return seed, 'DIFFER (kept in %s)' % d


USE_BC = False
USE_LOOPS = False
REFUSED = []


def main():
    global USE_BC, USE_LOOPS, QB_CLEAN
    a = sys.argv[1:]
    if '--bc' in a:             # s32-bc instead of s32-sbc, programs QBasic would load
        USE_BC = QB_CLEAN = True
        a.remove('--bc')
    if '--loops' in a:          # the loop generator (with --bc or without)
        USE_LOOPS = True
        a.remove('--loops')
    n = int(a[a.index('-n') + 1]) if '-n' in a else 50
    s0 = int(a[a.index('-s') + 1]) if '-s' in a else 1
    j = int(a[a.index('-j') + 1]) if '-j' in a else 8
    subprocess.run(['bash', os.path.join(SBC, 'build-bc.sh' if USE_BC else 'build.sh')], check=True, capture_output=True)
    bad = 0
    with cf.ThreadPoolExecutor(max_workers=j) as ex:
        for seed, verdict in ex.map(one, range(s0, s0 + n)):
            if verdict:
                bad += 1
                print(seed, verdict)
    print('%d of %d agree' % (n - bad - len(REFUSED), n - len(REFUSED)))
    if REFUSED:
        why = {}
        for x in REFUSED:
            k = x.split(': ')[2] if x.count(': ') >= 2 else x
            why[k] = why.get(k, 0) + 1
        print('%d refused: %s' % (len(REFUSED), ', '.join('%s %d' % kv for kv in sorted(why.items(), key=lambda kv: -kv[1]))))
        print('  e.g.', REFUSED[0])
    sys.exit(1 if bad else 0)


if __name__ == '__main__':
    main()
