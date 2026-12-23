#!/usr/bin/env python3
"""Random functions for the DBT's function tier (S32_FTIER, tools/dbt/ftier.c).

    tierfuzz.py run [-n PROGRAMS] [-s FIRST SEED] [--modes all,jit:1,...]
    tierfuzz.py show SEED

isafuzz.py makes machine code too, but not functions: its
programs keep no calling convention, and the tier takes nothing from them.
Here each program is 30 functions that keep it, and a main that calls each
many times and prints what comes back.  They are straight lines, loops,
branches forward, frame loads and stores, saves and calls, and above all
the select clang writes without a branch, F ^ ((T ^ F) & -c), whole and in
part, with registers that coincide, other uses of what it makes, and other
instructions in the middle of it.  slow32-fast says what is right; the DBT
without the tier and in each mode must print the same.  SLOW32_DBT= names
another build.  Two seconds for 100 programs.

With plan_selects broken on purpose in nine ways it fails eight: what is
kept of the set, the mask, the and and the xor, and what must not change
between them.  The ninth, that a select does not reach back over a call, it
does not see: that takes more values across the call than the host has
registers for.
"""
import argparse, os, random, subprocess, sys, tempfile
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
DBT = os.environ.get('SLOW32_DBT', ROOT + '/tools/dbt/slow32-dbt')
FAST = ROOT + '/tools/emulator/slow32-fast'
TEMPS = ['r%d' % i for i in range(1, 11)]
RRR = 'add sub xor or and sll srl sra mul mulh'.split()
SETS = 'slt sltu seq sne sgt sgtu sle sleu sge sgeu'.split()
NFUN = 30


class Fn:
    def __init__(self, r, k):
        self.r, self.k, self.out, self.lab = r, k, [], 0
        self.regs = r.sample(TEMPS, r.randint(3, 10))
        self.saved = r.sample(['r12', 'r13', 'r14', 'r15', 'r16', 'r17'], r.choice([0, 0, 1, 3, 6]))
        self.pool = self.regs + self.saved
        self.calls = k > 0 and r.random() < 0.3
        self.loop = r.random() < 0.4
        self.frame = 64

    def e(self, s): self.out.append('    ' + s)
    def reg(self): return self.r.choice(self.pool)
    def src(self): return self.reg() if self.r.random() < 0.93 else 'r0'

    def alu(self, avoid=()):
        r = self.r
        d = r.choice([x for x in self.pool if x not in avoid] or self.pool)
        q = r.random()
        if q < 0.5: self.e(f'{r.choice(RRR)} {d}, {self.src()}, {self.src()}')
        elif q < 0.6: self.set(d)
        elif q < 0.7: self.e(f'{r.choice(["slli", "srli", "srai"])} {d}, {self.src()}, {r.randint(0, 31)}')
        elif q < 0.8: self.e(f'addi {d}, {self.src()}, {r.randint(-2048, 2047)}')
        elif q < 0.88: self.e(f'{r.choice(["andi", "ori", "xori"])} {d}, {self.src()}, {r.randint(0, 2047)}')
        elif q < 0.94: self.e(f'ldw {d}, sp+{4 * r.randint(0, 3)}')
        else: self.e(f'stw sp+{4 * r.randint(0, 3)}, {self.src()}')

    def set(self, d):
        r = self.r
        if r.random() < 0.15: self.e(f'slti {d}, {self.src()}, {r.choice([0, 1, -1, r.randint(-2048, 2047)])}')
        elif r.random() < 0.15: self.e(f'sltiu {d}, {self.src()}, {r.choice([1, 2, 4095, r.randint(0, 4095)])}')
        else: self.e(f'{r.choice(SETS)} {d}, {self.src()}, {self.src()}')

    def noise(self, avoid):
        while self.r.random() < 0.22: self.alu(avoid if self.r.random() < 0.8 else ())

    def two(self, op, d, a, b):
        if self.r.random() < 0.5: a, b = b, a
        self.e(f'{op} {d}, {a}, {b}')

    def select(self):
        r = self.r
        t, f, c, m, x, y, d = (self.reg() for _ in range(7))
        if r.random() < 0.6: x = r.choice([t, f])           # in place, as the compiler does
        if r.random() < 0.6: y = r.choice([x, m])
        if r.random() < 0.5: m = c
        live = (t, f, c, m, x, y)
        how = r.random()
        early = r.random() < 0.5
        if how < 0.6 and early:
            self.two('xor', x, t, f); self.noise(live)
            if self.calls and r.random() < 0.3: self.call()
        self.set(c); self.noise(live)
        if how < 0.6 and not early: self.two('xor', x, t, f); self.noise(live)
        if r.random() < 0.95: self.e(f'sub {m}, r0, {c}')
        else: self.e(f'addi {m}, {c}, -1')
        self.noise(live)
        if how < 0.15 or 0.6 <= how < 0.75: self.e(f'andi {y}, {m}, {r.randint(0, 2047)}')
        else: self.two('and', y, x, m)
        self.noise(live)
        if how < 0.85: self.two('xor', d, r.choice([f, f, f, t]), y)
        if r.random() < 0.2: self.two('add', self.reg(), r.choice([c, m, x, y]), self.reg())    # another use

    def body(self, n, depth=0):
        r = self.r
        for _ in range(n):
            q = r.random()
            if q < 0.45: self.select()
            elif q < 0.85 or depth: self.alu()
            elif q < 0.95:
                self.lab += 1; l = f'.L{self.k}_{self.lab}'
                self.e(f'{r.choice(["beq", "bne", "blt", "bge", "bltu", "bgeu"])} {self.src()}, {self.src()}, {l}')
                self.body(r.randint(1, 4), 1)
                self.out.append(l + ':')
            elif self.calls: self.call()

    def call(self):
        r = self.r
        self.e('stw sp+16, ' + self.reg())
        for i in range(3, 11): self.e(f'addi r{i}, {r.choice(self.pool)}, {i}')
        self.e(f'jal lr, f{r.randrange(self.k)}')
        for i in range(3, 11):          # a call leaves nothing in them
            if f'r{i}' in self.regs: self.e(f'xori r{i}, r{r.choice([1, 2])}, {r.randint(0, 2047)}')
        self.e(f'ldw {self.reg()}, sp+16')

    def make(self):
        r = self.r
        self.out = [f'    .globl f{self.k}', f'f{self.k}:', f'    addi sp, sp, -{self.frame}']
        keep = self.saved + (['r11'] if self.loop else []) + (['lr'] if self.calls else [])
        for i, x in enumerate(keep): self.e(f'stw sp+{20 + 4 * i}, {x}')
        for i in range(4): self.e(f'stw sp+{4 * i}, r{3 + i}')
        for x in self.regs:
            if x in ('r1', 'r2'): self.e(f'addi {x}, r{r.randint(3, 10)}, {r.randint(-9, 9)}')
        for x in self.saved: self.e(f'addi {x}, r{r.randint(3, 10)}, {r.randint(-9, 9)}')
        self.e('stw sp+16, r3')
        if self.loop:
            self.e(f'addi r11, r0, {r.randint(1, 9)}')
            self.out.append(f'.H{self.k}:')
            self.body(r.randint(1, 5))
            self.e('addi r11, r11, -1')
            self.e(f'bne r11, r0, .H{self.k}')
        self.body(r.randint(2, 8))
        order = list(self.pool); r.shuffle(order)
        a = order[0]
        self.e(f'addi r1, {a}, 0') if a != 'r1' else None
        rest = [x for x in order[1:] if x != 'r1']
        if a != 'r1' and 'r1' in order: pass            # r1's own is lost: as good
        for x in rest: self.e('slli r2, r1, 5' if x != 'r2' and 'r2' not in rest else 'addi r1, r1, 7'); self.two('xor', 'r1', 'r1', x); 
        self.e('srli r2, r1, 3')
        for i, x in enumerate(keep): self.e(f'ldw {x}, sp+{20 + 4 * i}')
        self.e(f'addi sp, sp, {self.frame}')
        self.e('jalr r0, lr, 0')
        return '\n'.join(self.out) + '\n'


def program(seed):
    r = random.Random(seed)
    s = ['    .text', '    .globl main', 'main:', '    li sp, 0x0FFFFFF0']
    vals = [0, 1, 2, 0xFFFFFFFF, 0x80000000, 0x7FFFFFFF] + [r.getrandbits(32) for _ in range(6)] + [r.randint(0, 9) for _ in range(4)]
    s += ['    li r20, %d' % 0x12345, '    li r21, 12', 'again:']
    for k in range(NFUN):
        for i in range(3, 11):
            if r.random() < 0.6: s.append(f'    li r{i}, {r.choice(vals)}')
            else: s.append(f'    addi r{i}, r20, {r.randint(-99, 99)}')
        s += [f'    jal lr, f{k}', '    xor r20, r20, r1', '    slli r22, r20, 7', '    srli r23, r20, 25', '    or r20, r22, r23',
              '    add r20, r20, r2', '    add r3, r20, r0', '    jal lr, hex']
    s += ['    addi r21, r21, -1', '    beq r21, r0, done', '    jal r0, again', 'done:', '    halt', '',
          'hex:', '    addi r5, r0, 28', 'hexl:', '    srl r4, r3, r5', '    andi r4, r4, 15', '    slti r6, r4, 10', '    addi r4, r4, 87',
          '    beq r6, r0, hexo', '    addi r4, r4, -39', 'hexo:', '    debug r4', '    addi r5, r5, -4', '    bge r5, r0, hexl',
          '    addi r4, r0, 10', '    debug r4', '    jalr r0, lr, 0', '']
    for k in range(NFUN): s.append(Fn(random.Random(f'{seed}.{k}'), k).make())
    return '\n'.join(s) + '\n'


def sh(cmd, env=None):
    try: p = subprocess.run(cmd, stdin=subprocess.DEVNULL, capture_output=True, timeout=60, env=env)
    except subprocess.TimeoutExpired: return 'timeout'
    lines = p.stdout.decode(errors='replace').splitlines()
    return p, [l for l in lines if len(l) == 8 and all(c in '0123456789abcdef' for c in l)]


def one(seed, modes):
    with tempfile.TemporaryDirectory(prefix='ftierfuzz.') as d:
        open(d + '/p.s', 'w').write(program(seed))
        for cmd in ([ROOT + '/tools/assembler/slow32asm', d + '/p.s', d + '/p.s32o'],
                    [ROOT + '/tools/linker/s32-ld', '-o', d + '/p.s32x', d + '/p.s32o']):
            r = sh(cmd)
            if r == 'timeout' or r[0].returncode: return seed, 'does not build', 0
        want = sh([FAST, d + '/p.s32x'])
        if want == 'timeout' or len(want[1]) != 12 * NFUN: return seed, 'the interpreter does not finish it', 0
        sel = 0
        for m in modes:
            got = sh([DBT, '-v', d + '/p.s32x'], dict(os.environ, S32_FTIER='off' if m == 'none' else m))
            if got == 'timeout': return seed, m + ' hangs', 0
            if got[1] != want[1]:
                n = next((i for i, (a, b) in enumerate(zip(want[1], got[1])) if a != b), len(got[1]))
                return seed, f'{m} differs at call {n}: f{n % NFUN}', 0
            err = got[0].stderr.decode(errors='replace') + got[0].stdout.decode(errors='replace')
            if 'flags lost' in err: return seed, m + ': flags lost', 0
            for l in err.splitlines():
                if ' selects; ' in l: sel = max(sel, int(l.split(' selects; ')[0].split()[-1]))
        return seed, None, sel


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('cmd', choices=['run', 'show']); ap.add_argument('seed', nargs='?', type=int)
    ap.add_argument('-n', type=int, default=100); ap.add_argument('-s', type=int, default=1)
    ap.add_argument('--modes', default='none,all,jit:1,jit:5')
    a = ap.parse_args()
    if a.cmd == 'show': print(program(a.seed), end=''); return 0
    bad = sel = 0
    with ThreadPoolExecutor(max(2, (os.cpu_count() or 4) // 2)) as ex:
        for seed, why, n in ex.map(lambda s: one(s, a.modes.split(',')), range(a.s, a.s + a.n)):
            sel += n
            if why:
                bad += 1
                if bad <= 10: print(f'seed {seed}: {why}', flush=True)
    print(f'tierfuzz: {a.n} programs, {sel} selects, {bad} bad')
    return 1 if bad or not sel else 0


sys.exit(main())
