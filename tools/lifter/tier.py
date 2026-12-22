#!/usr/bin/env python3
"""tier.py: build a function tier for slow32-dbt from the lifter's code.

    tier.py PROG.s32x -o TIER.so FUNC...
    tier.py PROG.s32x -o TIER.so --profile PROF [--top N]

Each FUNC (a symbol or a hex address) is lifted by s32-lift -abi,
optimized by LLVM, and compiled into a shared library.  Run the program
with it:

    S32_TIER=TIER.so tools/dbt/slow32-dbt PROG.s32x

and the DBT enters each of those functions through the library instead
of translating it (docs/plans/dbt-function-tier.md).  LLVM stands in for
the optimizer an in-house tier would have; the library is the bar such a
tier has to meet, one function at a time.

With --profile (what `slow32 -p FILE` writes) the functions are chosen:
the N hottest by instructions executed that pass shape.py's check of the
calling convention, leaving out the routines the DBT already runs
natively (memcpy and its kind) and any that only assembly writes.

The library holds a hash of the program's code, and the DBT refuses it
for any other program.  A function the tier calls that is not in the
library runs in the DBT, nested; see the note for what that costs; an
indirect call goes the same way.  The DBT takes no library for a program
that unwinds, scans its own stack or switches stacks (dbt_tier_unfit).  A function whose lifted code
needs anything else -- setjmp, or the yield, debug and halt the DBT
services -- is left out, and said so.

LLVM: $LLVM_BIN, else the first opt and llc on PATH, else Homebrew's.
"""
import argparse, bisect, os, re, shutil, struct, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import shape  # noqa: E402

# routines the DBT replaces with native code already, or that are assembly
NATIVE = {'memcpy', 'memmove', 'memset', 'memcmp', 'memchr', 'strlen', 'memswap',
          'setjmp', 'longjmp', '_setjmp', '_longjmp', '__udivdi3', '__umoddi3',
          '__divdi3', '__moddi3'}


def llvm_tool(name):
    d = os.environ.get('LLVM_BIN')
    if d:
        return os.path.join(d, name)
    p = shutil.which(name)
    if p:
        return p
    for d in ('/opt/homebrew/opt/llvm/bin', '/usr/local/opt/llvm/bin'):
        if os.path.exists(os.path.join(d, name)):
            return os.path.join(d, name)
    sys.exit('tier.py: no %s (set LLVM_BIN)' % name)


def sections(path):
    """The program's code_limit, and (address, bytes) of each section loaded."""
    b = open(path, 'rb').read()
    magic, _v, _e, _m, _entry, nsec, secoff, _so, _ss, flags, code_limit = struct.unpack_from('<IHBBIIIIIII', b, 0)
    if magic != 0x53333258:
        sys.exit('tier.py: %s is not an .s32x' % path)
    if flags & 0x40:
        sys.exit('tier.py: compressed sections are not supported')
    out = []
    for i in range(nsec):
        _n, _t, vaddr, off, size, _ms, sflags = struct.unpack_from('<7I', b, secoff + 28 * i)
        if (sflags & 0x8) and size:                          # S32_SEC_FLAG_ALLOC
            out.append((vaddr, b[off:off + size]))
    return code_limit, out


def code_hash(path):
    """FNV-1a over guest memory [0, code_limit) as the program loads it."""
    code_limit, secs = sections(path)
    mem = bytearray(code_limit)
    for vaddr, b in secs:
        if vaddr < code_limit:
            n = min(len(b), code_limit - vaddr)
            mem[vaddr:vaddr + n] = b[:n]
    h = 0x811C9DC5
    for c in mem:
        h = ((h ^ c) * 0x01000193) & 0xFFFFFFFF
    return h, code_limit


def functions(prog, dis):
    insns, labels, order = shape.parse(dis)
    starts = sorted(set(i for _, i in order))
    names = {}
    for n, i in order:
        names.setdefault(i, n)
    fns = []
    for k, s in enumerate(starts):
        e = starts[k + 1] if k + 1 < len(starts) else len(insns)
        fi = insns[s:e]
        if fi:
            fns.append((names[s], fi))
    return fns, labels


def callee_check(fns, labels, data):
    """Why a function, by its address, may not be taken for how it is called
    or what it calls; [] if it may.  LLVM holds a caller's r11-r28 across a
    call, passes r3-r10 and takes back r1 and r2, whatever the callee does.
    So a callee must be seen to keep the convention, with all it ends in by
    a jump, or at least not be seen to break it (alloca hides its frame);
    must not take r1 or r2; and nothing may read r3-r10 after a call, which
    C never does -- but after a call that does not return stands code that
    other paths come to.  As conforming and private_conventions in
    tools/dbt/ftier_a64.c have it."""
    at = {x[0]: x for _n, fi in fns for x in fi}
    byaddr = {fi[0][0]: (n, fi) for n, fi in fns}
    shapes = {}

    def through_stub(a):          # the linker's: lui r1 / addi r1, r1 / jalr r0, r1
        while True:
            q = [at.get(a + 4 * k) for k in range(3)]
            if None in q or [x[2] for x in q] != ['lui', 'addi', 'jalr']:
                return a
            (_, r0, _, _), (_, r1, _, _), (_, r2, _, _) = q
            rd = (r0 >> 7) & 31
            if rd not in (1, 2) or (r1 >> 7) & 31 != rd or (r1 >> 15) & 31 != rd or \
               (r2 >> 15) & 31 != rd or (r2 >> 7) & 31 or r2 >> 20:
                return a
            imm = r1 >> 20
            a = ((r0 & 0xFFFFF000) + (imm - 4096 if imm & 0x800 else imm)) & 0xFFFFFFFF

    lives = {}

    def frame_first(a):           # addi sp, sp, -N
        raw = byaddr[a][1][0][1]
        return byaddr[a][1][0][2] == 'addi' and (raw >> 7) & 31 == 29 and (raw >> 15) & 31 == 29 and raw >> 31

    def live_ten(a):
        """r1-r10 live at the entry, and after each call: {pc: registers}"""
        if a in lives:
            return lives[a]
        fi = byaddr[a][1]
        index = {x[0]: i for i, x in enumerate(fi)}
        live = [frozenset()] * (len(fi) + 1)
        ten = set(range(1, 11))
        lives[a] = frozenset(ten), {}       # while it is being found, by one that comes round to it
        changed = True
        while changed:
            changed = False
            for i in range(len(fi) - 1, -1, -1):
                _pc, raw, op, ops = fi[i]
                rd = (raw >> 7) & 31
                t = shape.target(ops, labels) if op in shape.BR or op == 'jal' and not rd else None
                if t in index:
                    to = live[index[t]]
                elif t in byaddr and not frame_first(t):    # one that takes `...' stores all ten
                    to = live_ten(t)[0]
                else:
                    to = frozenset()
                if op == 'jal':
                    v = frozenset() if rd else to
                elif op == 'jalr' or op == 'halt':
                    v = shape.reads(op, ops) & ten
                elif op in shape.BR:
                    v = live[i + 1] | to | shape.reads(op, ops) & ten
                else:
                    d = set() if op in shape.STORES or op in shape.NOWRITE else {rd, rd + 1} if op in shape.PAIRW else {rd}
                    v = (live[i + 1] - d) | shape.reads(op, ops) & ten
                v = frozenset(v)
                if v != live[i]:
                    live[i] = v
                    changed = True
        after = {x[0]: live[i + 1] & set(range(3, 11)) for i, x in enumerate(fi) if x[2] == 'jal' and (x[1] >> 7) & 31}
        lives[a] = frozenset(live[0]), after
        return lives[a]

    callers = {}
    for _n, fi in fns:
        for pc, raw, op, ops in fi:
            if op == 'jal' and (raw >> 7) & 31:
                t = shape.target(ops, labels)
                if t is not None:
                    callers.setdefault(through_stub(t), []).append((fi[0][0], pc))

    def returns(a):
        lo, hi = a, byaddr[a][1][-1][0]
        return byaddr[a][0] not in ('longjmp', '_longjmp') and (a in ends_in or any(
            (op == 'jalr' and not (raw >> 7) & 31) or
            (op == 'jal' and not (raw >> 7) & 31 and not lo <= (shape.target(ops, labels) or 0) <= hi)
            for _pc, raw, op, ops in byaddr[a][1]))

    ends_in = set()               # those that go on in another
    into = {}                     # what ends in a function by a jump, a branch, or running on into it
    starts = sorted(byaddr)
    for k, a in enumerate(starts):
        fi = byaddr[a][1]
        hi = fi[-1][0]
        if fi[-1][2] not in ('jal', 'jalr', 'halt') and k + 1 < len(starts):
            into.setdefault(starts[k + 1], set()).add(a)
            ends_in.add(a)
        for _pc, raw, op, ops in fi:
            if op in shape.BR or (op == 'jal' and not (raw >> 7) & 31):
                t = shape.target(ops, labels)
                if t is None or a <= t <= hi:
                    continue
                t = through_stub(t)
                q = bisect.bisect_right(starts, t) - 1
                if q >= 0:
                    into.setdefault(starts[q], set()).add(a)
                    ends_in.add(a)

    def read_after(a):
        """callers that read r3-r10 after calling it, or what ends in it"""
        if a not in byaddr or not returns(a):
            return []
        out, todo, seen = set(), [a], {a}
        while todo:
            x = todo.pop()
            out |= {byaddr[f][0] for f, pc in callers.get(x, []) if live_ten(f)[1].get(pc)}
            new = into.get(x, set()) - seen
            seen |= new
            todo += new
        return sorted(out)

    def shape_ok(a):
        if a not in shapes:
            n, fi = byaddr[a]
            why = {x.split(':')[0] for x in shape.analyse(fi, a, fi[-1][0] + 4, labels)[0]} - {'table jump'}
            shapes[a] = (not why or 'sp not constant' in why) and not live_ten(a)[0] & {1, 2}
        return shapes[a]

    def jumps(a, rd):
        lo, hi = a, byaddr[a][1][-1][0]
        for _pc, raw, op, ops in byaddr[a][1]:
            if op == 'jal' and (raw >> 7) & 31 == rd:
                t = shape.target(ops, labels)
                if rd or t is None or not lo <= t <= hi:
                    yield t

    def keeps(a):
        todo, seen = [a], set()
        while todo:
            a = todo.pop()
            if a is None:
                return False
            a = through_stub(a)
            if a in seen:
                continue
            seen.add(a)
            if a not in byaddr:
                return False
            n = byaddr[a][0]
            if n in NATIVE or n.startswith('__s32hk_'):       # the DBT's own, or a hook's by its contract
                continue
            if not shape_ok(a):
                return False
            todo += jumps(a, 0)
        return True

    def name(t):
        return byaddr[t][0] if t in byaddr else '0x%x' % t if t is not None else 'an unknown address'

    def reads_link(fi):
        """Does it read the lr it was entered with, but to save it in its
        frame, bring it back and return?  (reads_link in ftier_a64.c)"""
        index = {x[0]: i for i, x in enumerate(fi)}
        to, stop = {}, set()
        for i, (_pc, raw, op, ops) in enumerate(fi):
            if op in shape.BR or (op == 'jal' and not (raw >> 7) & 31):
                to[i] = index.get(shape.target(ops, labels))
            if (op == 'jal' and not (raw >> 7) & 31) or (op == 'jalr' and not (raw >> 7) & 31) or op == 'halt':
                stop.add(i)
        orphans = [i + 1 for i in stop if i + 1 < len(fi) and i + 1 not in to.values()]
        live, slots, todo = set(), set(), [0]
        while todo:
            i = todo.pop()
            if i in live or i >= len(fi):
                continue
            live.add(i)
            _pc, raw, op, ops = fi[i]
            rd, base = (raw >> 7) & 31, (raw >> 15) & 31
            if op == 'jalr' and not rd and base == 31 and not raw >> 20:
                continue
            if 31 in shape.reads(op, ops):
                if op != 'stw' or base not in (29, 30):
                    return True
                slots.add((base, (raw >> 25) << 5 | rd))
            if (op in ('jal', 'jalr') and rd) or (op not in shape.NOWRITE and rd == 31):
                continue
            if to.get(i) is not None:
                todo.append(to[i])
            if i not in stop:
                todo.append(i + 1)
            elif op == 'jalr':                      # through a table: to what nothing else goes to
                todo += orphans
        return any(op == 'ldw' and (raw >> 7) & 31 != 31 and ((raw >> 15) & 31, raw >> 20) in slots
                   for _pc, raw, op, _ops in fi)

    link = {a for a in starts if any((r >> 15) & 31 == 31 or (r >> 20) & 31 == 31 for _p, r, _o, _t in byaddr[a][1])
            and reads_link(byaddr[a][1])}
    todo = list(link)
    while todo:                       # what ends in one hands its own address on
        new = into.get(todo.pop(), set()) - link
        link |= new
        todo += new

    def made(a):                      # its address made by lui and addi, not for the call after them
        for _n, fi in fns:
            hi = {}
            for k, (_pc, raw, op, _ops) in enumerate(fi):
                rd, base, imm = (raw >> 7) & 31, (raw >> 15) & 31, raw >> 20
                if op == 'addi' and base in hi and (hi[base] + (imm - 4096 if imm & 0x800 else imm)) & 0xFFFFFFFF == a and \
                   not (k + 1 < len(fi) and fi[k + 1][2] == 'jalr' and (fi[k + 1][1] >> 15) & 31 == rd):
                    return True
                if op == 'lui':
                    hi[rd] = raw & 0xFFFFF000
        return False
    taken = any(struct.pack('<I', a) in data or made(a) for a in link)

    def why(a):
        bad = sorted({name(t) for rd in (31, 0) for t in jumps(a, rd)
                      if not keeps(t) or (rd and read_after(through_stub(t)))})
        out = ['it calls what does not keep the calling convention: ' + ', '.join(bad)] if bad else []
        if read_after(a):
            out.append('its callers read an argument register after it: ' + ', '.join(read_after(a)))
        if live_ten(a)[0] & {1, 2}:
            out.append('it takes an argument in r1 or r2')
        if a in link:
            out.append('it reads the address it returns to')
        bad = sorted({name(through_stub(t)) for t in jumps(a, 31) if t is not None and through_stub(t) in link})
        if bad:
            out.append('it calls what reads the address it returns to: ' + ', '.join(bad))
        if taken and any(op == 'jalr' and (raw >> 7) & 31 for _pc, raw, op, _ops in byaddr[a][1]):
            out.append('it calls through a pointer, and what reads the address it returns to may be there')
        return out

    return why


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n\n')[0])
    ap.add_argument('prog')
    ap.add_argument('funcs', nargs='*')
    ap.add_argument('-o', '--output', required=True)
    ap.add_argument('--profile')
    ap.add_argument('--top', type=int, default=8)
    ap.add_argument('--keep', help='keep the intermediate files in this directory')
    a = ap.parse_args()

    work = a.keep or tempfile.mkdtemp(prefix='tier.')
    os.makedirs(work, exist_ok=True)
    dis_tool = os.path.join(HERE, '..', 'utilities', 'slow32dis')
    dis = os.path.join(work, 'prog.dis')
    with open(dis, 'w') as f:
        subprocess.run([dis_tool, a.prog], stdout=f, check=True, errors='replace', text=True)
    fns, labels = functions(a.prog, dis)
    byname = {n: fi for n, fi in fns}
    byaddr = {fi[0][0]: (n, fi) for n, fi in fns}

    code_limit, secs = sections(a.prog)
    loose = callee_check(fns, labels, b'|'.join(b for at, b in secs if at >= code_limit))

    chosen = []   # (addr, name)
    if a.profile:
        prof = {}
        for line in open(a.profile):
            p = line.split()
            if len(p) >= 2:
                prof[int(p[0], 16)] = prof.get(int(p[0], 16), 0) + int(p[1])
        ranked = sorted(((sum(prof.get(pc, 0) for pc, *_ in fi), n, fi) for n, fi in fns), key=lambda r: -r[0])
        for dyn, n, fi in ranked:
            if len(chosen) >= a.top or dyn == 0:
                break
            if n in NATIVE or n.startswith('llvm.') or n.startswith('__s32hk_'):
                continue
            reasons, _ = shape.analyse(fi, fi[0][0], fi[-1][0] + 4, labels)
            if reasons - {'table jump'}:
                print('tier.py: %s fails the shape check: %s' % (n, '; '.join(sorted(reasons))))
                continue
            bad = loose(fi[0][0])
            if bad:
                print('tier.py: %s left out: %s' % (n, '; '.join(bad)))
                continue
            chosen.append((fi[0][0], n))
    for f in a.funcs:
        if re.fullmatch(r'(0x)?[0-9a-fA-F]+', f) and f not in byname:
            addr = int(f, 16)
            if addr not in byaddr:
                sys.exit('tier.py: no function starts at %s' % f)
            n, fi = byaddr[addr]
        elif f in byname:
            fi = byname[f]
            n = f
        else:
            sys.exit('tier.py: no function %s' % f)
        reasons, _ = shape.analyse(fi, fi[0][0], fi[-1][0] + 4, labels)
        if reasons - {'table jump'}:
            sys.exit('tier.py: %s fails the shape check: %s' % (n, '; '.join(sorted(reasons))))
        bad = loose(fi[0][0])
        if bad:
            sys.exit('tier.py: %s refused: %s' % (n, '; '.join(bad)))
        chosen.append((fi[0][0], n))
    if not chosen:
        sys.exit('tier.py: no functions')

    lifted = os.path.join(work, 'lifted.ll')
    subprocess.run([os.path.join(HERE, 's32-lift'), a.prog, '-o', lifted, '-abi'],
                   check=True, stdout=subprocess.DEVNULL)

    # each candidate alone first: what its lifted code needs from outside.
    # yield, debug and halt are the DBT's to service, at its block exits
    extract = llvm_tool('llvm-extract')
    ok = []
    for addr, n in chosen:
        io = sorted(set(op for _pc, _raw, op, _ops in byaddr[addr][1] if op in ('yield', 'debug', 'halt')))
        if io:
            print('tier.py: %s left out: it has %s' % (n, ', '.join(io)))
            continue
        one = os.path.join(work, 'one.ll')
        subprocess.run([extract, lifted, '-S', '-o', one, '--func=func_0x%x' % addr], check=True)
        text = open(one).read()
        bad = [d for d in re.findall(r'^declare .*? @([\w.$]+)\(', text, flags=re.M)
               if not (d.startswith('func_0x') or d.startswith('llvm.') or d in ('s32_mmio_service', 's32_dispatch'))]
        if bad:
            print('tier.py: %s left out: its lifted code calls %s' % (n, ', '.join(bad)))
            continue
        ok.append((addr, n))
    if not ok:
        sys.exit('tier.py: nothing left')

    raw = os.path.join(work, 'extract.ll')
    subprocess.run([extract, lifted, '-S', '-o', raw] + ['--func=func_0x%x' % ad for ad, _ in ok], check=True)
    text = open(raw).read()
    text, k = re.subn(r'^@regs = .*$', '@regs = internal global [32 x i32] zeroinitializer', text, flags=re.M)
    assert k == 1, 'no @regs in the lifted code'
    # the tiered functions internal, so each inlines into its entry
    text, k = re.subn(r'^define (?:hidden |dso_local )?(\{ i32, i32 \} @func_0x)', r'define internal \1', text, flags=re.M)
    assert k == len(ok), k

    # a call to a function not in the tier: the DBT runs it, nested.  It
    # is handed guest memory although it has its own pointer to it: the
    # lifted code holds %mem noalias, and a call not given it is a call
    # LLVM may assume leaves guest memory alone -- it hoisted a loop's
    # loads over one (sqlite3BtreeNext, calling moveToChild)
    def callout(m):
        x = m.group(1)
        return ('define internal { i32, i32 } @func_0x%s(ptr %%mem, i32 %%a3, i32 %%a4, i32 %%a5, i32 %%a6, i32 %%a7, i32 %%a8, i32 %%a29) {\n'
                '  %%r9 = load i32, ptr getelementptr ([32 x i32], ptr @regs, i64 0, i64 9)\n'
                '  %%r10 = load i32, ptr getelementptr ([32 x i32], ptr @regs, i64 0, i64 10)\n'
                '  %%f = load ptr, ptr @s32_tier_callout\n'
                '  %%v = call i64 %%f(ptr %%mem, i32 %d, i32 %%a3, i32 %%a4, i32 %%a5, i32 %%a6, i32 %%a7, i32 %%a8, i32 %%a29, i32 %%r9, i32 %%r10)\n'
                '  %%lo = trunc i64 %%v to i32\n  %%sh = lshr i64 %%v, 32\n  %%hi = trunc i64 %%sh to i32\n'
                '  %%x = insertvalue { i32, i32 } poison, i32 %%lo, 0\n  %%y = insertvalue { i32, i32 } %%x, i32 %%hi, 1\n'
                '  ret { i32, i32 } %%y\n}' % (x, int(x, 16)))
    text = re.sub(r'^declare (?:hidden )?\{ i32, i32 \} @func_0x([0-9a-f]+)\(.*\)$', callout, text, flags=re.M)
    # an indirect call: the same, to the address it computed (a tiered
    # target enters through its own hook stub); the arguments are in @regs
    load = ''.join('  %%g%d = load i32, ptr getelementptr ([32 x i32], ptr @regs, i64 0, i64 %d)\n' % (r, r)
                   for r in (3, 4, 5, 6, 7, 8, 29, 9, 10))
    # a target in the library is called directly, as the lifter's own
    # dispatch does; the rest go out
    cases = ''.join('    i32 %d, label %%t_%x\n' % (ad, ad) for ad, _ in ok)
    direct = ''.join('t_%x:\n  %%c_%x = tail call { i32, i32 } @func_0x%x(ptr %%mem, i32 %%g3, i32 %%g4, i32 %%g5, i32 %%g6, i32 %%g7, i32 %%g8, i32 %%g29)\n'
                     '  ret { i32, i32 } %%c_%x\n' % (ad, ad, ad, ad) for ad, _ in ok)
    text = re.sub(r'^declare (?:hidden )?\{ i32, i32 \} @s32_dispatch\(.*\)$',
                  lambda m: ('define internal { i32, i32 } @s32_dispatch(ptr %mem, i32 %target) {\n' + load +
                             '  switch i32 %target, label %out [\n' + cases + '  ]\n' + direct + 'out:\n' +
                             '  %f = load ptr, ptr @s32_tier_callout\n'
                             '  %v = call i64 %f(ptr %mem, i32 %target, i32 %g3, i32 %g4, i32 %g5, i32 %g6, i32 %g7, i32 %g8, i32 %g29, i32 %g9, i32 %g10)\n'
                             '  %lo = trunc i64 %v to i32\n  %sh = lshr i64 %v, 32\n  %hi = trunc i64 %sh to i32\n'
                             '  %x = insertvalue { i32, i32 } poison, i32 %lo, 0\n  %y = insertvalue { i32, i32 } %x, i32 %hi, 1\n'
                             '  ret { i32, i32 } %y\n}'), text, flags=re.M)
    # a store to the MMIO doorbell: the DBT's service
    text = re.sub(r'^declare void @s32_mmio_service\(\)$',
                  'define internal void @s32_mmio_service() {\n  %f = load ptr, ptr @s32_tier_mmio\n  call void %f()\n  ret void\n}',
                  text, flags=re.M)

    h, limit = code_hash(a.prog)
    w = ['', '@s32_tier_callout = global ptr null', '@s32_tier_mmio = global ptr null']
    for addr, _ in ok:
        w.append('define internal void @tier_%x(ptr %%cr, ptr %%mem) {' % addr)
        for r in (2, 9, 10):
            w.append('  %%p%d = getelementptr i32, ptr %%cr, i64 %d' % (r, r))
            w.append('  %%v%d = load i32, ptr %%p%d' % (r, r))
            w.append('  store i32 %%v%d, ptr getelementptr ([32 x i32], ptr @regs, i64 0, i64 %d)' % (r, r))
        for r in (3, 4, 5, 6, 7, 8, 29):
            w.append('  %%q%d = getelementptr i32, ptr %%cr, i64 %d' % (r, r))
            w.append('  %%a%d = load i32, ptr %%q%d' % (r, r))
        w.append('  %%res = call { i32, i32 } @func_0x%x(ptr %%mem, i32 %%a3, i32 %%a4, i32 %%a5, i32 %%a6, i32 %%a7, i32 %%a8, i32 %%a29)' % addr)
        w.append('  %r1 = extractvalue { i32, i32 } %res, 0')
        w.append('  %r2 = extractvalue { i32, i32 } %res, 1')
        w.append('  %o1 = getelementptr i32, ptr %cr, i64 1')
        w.append('  store i32 %r1, ptr %o1')
        w.append('  store i32 %r2, ptr %p2')
        w.append('  ret void')
        w.append('}')
    # the descriptor the DBT reads (tools/dbt/tier.h)
    names = ''.join('%s\\00' % n for _, n in ok)
    nb = sum(len(n) + 1 for _, n in ok)
    w.append('@s32_tier_names = private constant [%d x i8] c"%s"' % (nb, names))
    ents = []
    off = 0
    for addr, n in ok:
        ents.append('{ i32, ptr, ptr } { i32 %d, ptr @tier_%x, ptr getelementptr (i8, ptr @s32_tier_names, i64 %d) }' % (addr, addr, off))
        off += len(n) + 1
    w.append('@s32_tier_entries = private constant [%d x { i32, ptr, ptr }] [%s]' % (len(ok), ', '.join(ents)))
    w.append('@s32_tier = constant { i32, i32, i32, i32, ptr, ptr, ptr } { i32 2, i32 %d, i32 %d, i32 %d, '
             'ptr @s32_tier_entries, ptr @s32_tier_callout, ptr @s32_tier_mmio }' % (h, limit, len(ok)))
    tier_ll = os.path.join(work, 'tier.ll')
    open(tier_ll, 'w').write(text + '\n'.join(w) + '\n')

    bc = os.path.join(work, 'tier.bc')
    obj = os.path.join(work, 'tier.o')
    subprocess.run([llvm_tool('opt'), '-O2', tier_ll, '-o', bc], check=True)
    subprocess.run([llvm_tool('llc'), '-O2', '-relocation-model=pic', '-filetype=obj', bc, '-o', obj], check=True)
    shared = ['-dynamiclib'] if sys.platform == 'darwin' else ['-shared']
    subprocess.run(['cc'] + shared + [obj, '-o', a.output], check=True)
    print('tier.py: %s: %d functions: %s' % (a.output, len(ok), ' '.join(n for _, n in ok)))
    if not a.keep:
        shutil.rmtree(work)


if __name__ == '__main__':
    main()
