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
import argparse, os, re, shutil, struct, subprocess, sys, tempfile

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


def code_hash(path):
    """FNV-1a over guest memory [0, code_limit) as the program loads it."""
    b = open(path, 'rb').read()
    magic, _v, _e, _m, _entry, nsec, secoff, _so, _ss, flags, code_limit = struct.unpack_from('<IHBBIIIIIII', b, 0)
    if magic != 0x53333258:
        sys.exit('tier.py: %s is not an .s32x' % path)
    if flags & 0x40:
        sys.exit('tier.py: compressed sections are not supported')
    mem = bytearray(code_limit)
    for i in range(nsec):
        _n, _t, vaddr, off, size, _ms, sflags = struct.unpack_from('<7I', b, secoff + 28 * i)
        if (sflags & 0x8) and vaddr < code_limit and size:   # S32_SEC_FLAG_ALLOC
            n = min(size, code_limit - vaddr)
            mem[vaddr:vaddr + n] = b[off:off + n]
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
