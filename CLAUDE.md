# CLAUDE.md - Quick Reference for AI Assistants

SLOW-32 is a 32-bit RISC CPU with complete toolchain. This file contains quick commands and context for AI assistance.

## Quick Commands

```bash
# Build everything
make

# Quick test of toolchain
./scripts/test-quick.sh

# Compile C program with helper script
./scripts/compile.sh program.c [output.s32x]

# Compile and run C program (manual method - native SLOW32 target)
~/llvm-project/build/bin/clang -target slow32-unknown-none -S -emit-llvm -O2 -Iruntime/include program.c -o program.ll
~/llvm-project/build/bin/llc -mtriple=slow32-unknown-none program.ll -o program.s
./tools/assembler/slow32asm program.s program.s32o
./tools/linker/s32-ld -o program.s32x runtime/crt0.s32o program.s32o runtime/libm.s32a runtime/libc_debug.s32a runtime/libs32.s32a
./tools/emulator/slow32 program.s32x

# The other C compiler is stage08 cc, the self-hosted one (selfhost/,
# a C11 compiler; the kit runs it on the emulator -- see slow32:kit below).

# Debug mode
./tools/emulator/slow32 -s program.s32x  # step through each instruction
./tools/emulator/slow32 -t program.s32x  # trace every instruction
./tools/emulator/slow32 -r program.s32x  # show register changes
./tools/emulator/slow32 -c 1000 program.s32x  # limit to 1000 cycles
./tools/emulator/slow32 -b 0x100 program.s32x  # break at address
./tools/emulator/slow32 -w 0x1000-0x2000 program.s32x  # watch memory range
./tools/emulator/slow32 -m program.s32x  # memcheck: uninitialised values used, dead frames, freed blocks, null reads
```

## Key Architecture Points

- 32 registers: r0=0, r1-r2=return, r3-r10=args, r29=sp, r30=fp, r31=lr
- No condition codes - comparisons return 0/1 in registers
- W^X protection - code and rodata are not writable, and fetch is only from
  code (loads from code are allowed; docs/SPEC.md 6.3), based at 0x0, whatever
  the header's W^X flag says.  The linker sizes each region to its sections
  (`--code-size`, `--rodata-size` and `--data-size` matter only with
  `--no-pack-sections`), and the emulator takes the limits from the .s32x
  header.  The address space is the header's
  `mem_size`: the linker adds the parts up, 256MB at least, 2GB at most
  (`s32-ld --mem-size` asks for more; docs/plans/memory-size.md).
- Stack at the top of it (0x0FFFFFF0 at 256MB), 1MB by default, growing down
- DEBUG instruction outputs character; MMIO ring buffers for full I/O (files, args, env)
- Five emulators from ~24 MIPS (stage00) to ~8.3 BIPS (DBT) on the M5 Max — see [docs/EMULATORS.md](docs/EMULATORS.md)

## Working Features

✅ Complete toolchain with proper linker (not concatenation!)  
✅ Object files (.s32o) with relocations and symbol tables  
✅ Executable format (.s32x) with resolved symbols  
✅ All comparison instructions (SEQ, SNE, SGT/U, SLE/U, etc.)  
✅ PHI node support for SSA form  
✅ LLVM intrinsics: memcpy, memset, lifetime, smax/smin  
✅ Varargs fully working with clang SLOW32 target!  
✅ Jump tables for switch statements (assembler, linker, LLVM backend all support)  
✅ Advanced relocations: %hi(symbol+offset), %lo(symbol+offset)  
✅ 64-bit integers: FULLY COMPLETE including:

  - ADD/SUB with carry/borrow
  - MUL via UMUL_LOHI/SMUL_LOHI custom lowering
  - DIV/REM via compiler-rt libcalls (__divdi3, __udivdi3, __moddi3, __umoddi3)
  - All logical operations (AND, OR, XOR, shifts)
  - All comparison operations (EQ, NE, LT, GT, LE, GE for both signed/unsigned)
  - Comprehensive regression test coverage

✅ Native Clang target: `-target slow32-unknown-none` (note: single dash)  
✅ XORI instruction (opcode 0x1E) for XOR immediate operations
✅ LLVM backend tracks upstream LLVM (re-pinned 2026-12-11; llvm-backend/)
✅ LLVM backend makes tail calls (Oct 2026): `jal r0, sym` / `jalr r0, r2, 0` after the epilogue; a function whose only call is a tail call has no frame
✅ LLVM backend shrink-wraps (2026-10-28): the prologue moves off early-exit paths, CFI functions included; the constant 0 is r0; a global's `%lo` folds into the loads/stores when every use shares one offset
✅ LLVM backend adds a register and an immediate into another register in one ADDI (2026-11-12): a frame with a frame pointer has `addi fp, sp, N` and `addi sp, fp, -N`, an instruction less at each end
✅ Clang driver links too: `SLOW32_HOME=~/slow-32 clang --target=slow32-unknown-none prog.c -o prog.s32x` (crt0, libc_mmio, libs32, `--mmio 64K`)
✅ Regression tests: 146 in regression/tests, all passing on every engine (run-differential.sh)
✅ Runtime libraries built as archives: libs32.s32a, libm.s32a (musl's libm, its own archive since 2026-12-14), libc_debug.s32a, libc_mmio.s32a, libs32cxx.s32a (C++ ABI), plus crt0.s32o and locales.s32o -- all tracked, so a backend change means `make -B -C runtime` and committing them
✅ MMIO support: Emulators use MMIO base from executable header, linker provides __mmio_base symbol
✅ Fixed emulator MMIO bug: no longer treats address 0x0-0xFFFF as MMIO when mmio_base=0
✅ Fixed LLVM backend stack argument bug: arguments 9+ now correctly accessed at fp+0, fp+4, etc.

✅ Runtime builds at -O2 throughout (runtime/Makefile OPT_LEVEL)

✅ clang for SLOW-32 does not contract floating point (2026-11-07): the driver passes `-ffp-contract=off` unless `-ffp-contract`, `-ffast-math` or `-ffp-model` is given.  No FMA, so `a*b+c` folded fused at compile time and rounded twice at run time -- one program, two answers.  stage08 never contracts; musl builds its libm the same way

Known issues are in docs/IMPROVEMENTS.md.


## Toolchain Notes

- **Use the linker** - programs are linked, not made by concatenating .s files
- **crt0.s32o is linked first, by name** - Contains _start at address 0 (not included in archives)
- **Link order**: crt0.s32o, program.s32o, libm.s32a, libc_debug.s32a (or libc_mmio.s32a), libs32.s32a.  The drivers link libm unasked; `s32-ld -L runtime -lm` finds it by name
- **Use -O2** - Default optimization level, -O1 also works
- **Archives available**: libs32.s32a (runtime intrinsics + 64-bit builtins), libm.s32a (math, <complex.h>, <fenv.h>), libc_debug.s32a (DEBUG I/O), libc_mmio.s32a (MMIO ring buffer I/O), libs32cxx.s32a (the runtime's C++ ABI)
- **MMIO support**: Use `--mmio SIZE` flag with linker (e.g., `--mmio 64K`), access via __mmio_base symbol

## Working C Examples

```c
// Printf with varargs
void test_printf() {
    printf("Hello, World!\n");
    printf("Number: %d\n", 42);
}

// Recursion
int factorial(int n) {
    if (n <= 1) return 1;
    return n * factorial(n - 1);
}

// Loops with PHI nodes
int sum_to_n(int n) {
    int sum = 0;
    for (int i = 1; i <= n; i++) {
        sum += i;
    }
    return sum;
}
```

## Container Support (podman/docker)

Containers provide a clean baseline for testing. The images form a
chain, repo:tag naming — the same names ~/builder's jobs build per-arch
and the ECR mirror serves; each builder round also publishes them,
both arches, as `docker.io/hurriedreformist/slow32:<variant>`. Podman is
the local engine of choice; the commands below work with `docker`
substituted 1:1.

- `slow32:emulator`: the four engines (slow32, slow32-fast, slow32-dbt,
  qemu-system-slow32) + `s32run`. ~38 MB. No compilers.
- `slow32:base` (FROM emulator): + slow32asm, s32-ld, s32-ar, slow32dump,
  slow32dis, and the runtime archives/headers under /opt/slow32. Everything
  language-independent; per-language images (COBOL, Fortran 77, Pascal, Forth)
  build FROM this, not from the LLVM image.
- `slow32:toolchain` (FROM base): + LLVM/clang (upstream main at the pinned
  commit; LLVM 24 since the 2026-10-20 re-pin), libc++/libc++abi
  (/opt/slow32/libcxx) and the `s32c++` driver (`s32c++ [--locales]
  prog.cpp -o prog.s32x`; a 16 MB heap unless `--heap-size` says
  otherwise -- s32-ld's own default is 1 MB), flang and its driver `s32flang
  prog.f90 [more.f90 more.c ...] -o prog.s32x` (Fortran 77 through 2018 as
  flang takes it; docs/plans/flang.md), cc-x64/cc-a64. The big
  one (~3.2 GB). Plain `clang --target=slow32-unknown-none prog.c -o
  prog.s32x` works too: SLOW32_HOME=/opt/slow32 is an installed prefix
  (bin/ lib/ include/), which the driver tells from a tree by runtime/.
- `slow32:cobol` (FROM base): + `s32-cobc`, `libcob.s32o` and the `s32cob`
  driver (`s32cob -free prog.cbl -o prog.s32x`, then `s32run prog.s32x`).
  Built in a stage FROM toolchain; carries no C compiler, so `.c` inputs
  need the toolchain image.
- `slow32:pascal` (FROM base): + Free Pascal's `ppcs32`, its RTL in two
  variants (`/opt/slow32/lib/fpc`, and `fpc-fpu` for `-CfSLOW32`) as
  archives, and `s32pc [--fpu] [-O2] prog.pas [prog.s32x]`.  No LLVM: FPC
  is built by a released host FPC in a stage of its own.  It was in
  slow32:toolchain until 2026-11-07.  Gate: fpc-backend/tests/run-image.sh.
- `slow32:fortran` (FROM base): + `f77`, `libf77.s32o` and the `s32f77`
  driver (`s32f77 prog.f [more.f90 ...] -o prog.s32x`, modules first, then
  `s32run prog.s32x`; Fortran 77, 90 and 95). Same
  shape as cobol: built in a stage FROM toolchain, no C compiler inside.
- `slow32:forth` (FROM base): the Forth kernel (assembled and linked from
  `forth/kernel.s` in a stage FROM base -- no C anywhere) with prelude and
  tube words, plus forthc, the native Forth compiler. `s32forth` is the
  interactive kernel (`podman run -i`), `s32forthc [--hosted] prog.fth`
  compiles a closed-world program to a standalone `.s32x`.
- `slow32:basic` (FROM base): SLOW BASIC -- `sbasic` (the interpreter,
  sbasic.s32x) and its two compilers (sbc/README.md): `s32bc prog.bas
  [out.s32x]` (s32-bc, the QuickBASIC compiler: what QBasic loads,
  straight to SLOW-32 assembly), `s32sbc prog.bas [out.s32x]` (s32-sbc,
  the SLOW BASIC compiler: anything sbasic runs, as C that stage08
  cc.s32x from slow32:kit compiles on the emulator), and `s32basic`
  (s32-bc if it takes the program, else s32-sbc); both link
  libsbasic.s32a, no LLVM.  Gate: sbc/tests/run-stage08.sh.
- `slow32:selfhost` (artifact image, FROM scratch; not on Docker Hub):
  stage08's cc.s32x, tools and libc laid out as the kit holds them
  (`/kit`), and cc-x64/cc-a64 (`/cross`), bootstrapped from the seeds
  (forth/kernel.s32x; no stage's binaries are in git) in under two minutes.  slow32:kit and slow32:toolchain copy from it.
- `slow32:llvm-<key>`, `slow32:flang-<key>` (artifact images, FROM scratch;
  not on Docker Hub): /opt/llvm with the libc++ source, and flang with the
  flang-rt source.  The key is `docker/image-key.sh llvm|flang`, a hash of
  every input; the builder builds one only when ECR lacks its key.  flang
  writes IR for llc, so backend work never rebuilds it (the 2-4 hour build).
  slow32:toolchain is assembled from them in minutes.
- `slow32:kit` (FROM base): + `/opt/slow32/kit`, the self-hosted kit
  (cc.s32x, s32-as/ld/ar.s32x, selfhost libc, and the built apps)
  and `s32kcc`, C to `.s32x` through that toolchain on the emulator, and
  `s32kbasic [--qb | --any] prog.bas [out.s32x]`, the two BASIC compilers
  built by that toolchain (`sbc/build-kit.sh`; no LLVM, no host compiler).
  Built from the tree since 2026-11-08 by `scripts/build-kit.sh`, the
  script that also makes `~/s32x` (`scripts/build-kit.sh ~/s32x`): the image
  and the Mac hold the same bytes.  Local build and gate:
  `scripts/build-kit-image.sh`.  `regal.s32x` is never in it.

```bash
# Build images (if not already built) -- in this order, it is a chain
podman build -t slow32:emulator  -f Dockerfile.emulator  .
podman build -t slow32:base      -f Dockerfile.base      .
podman build -t slow32:selfhost  -f Dockerfile.selfhost  .
podman build -t slow32:llvm      -f Dockerfile.llvm      .   # hours; the builder keys it (docker/image-key.sh)
podman build -t slow32:flang     -f Dockerfile.flang     .   # 2-4 hours; keyed likewise
podman build -t slow32:toolchain -f Dockerfile.toolchain .   # minutes, from llvm, flang, selfhost
podman build -t slow32:pascal    -f Dockerfile.pascal    .
podman build -t slow32:cobol     -f Dockerfile.cobol     .
podman build -t slow32:fortran   -f Dockerfile.fortran   .
podman build -t slow32:forth     -f Dockerfile.forth     .
podman build -t slow32:kit       -f Dockerfile.kit       .   # needs selfhost and toolchain
podman build -t slow32:basic     -f Dockerfile.basic     .   # needs slow32:kit
scripts/build-kit-image.sh   # selfhost + kit from the tree, then the kit gate

# Run programs with the emulator container (easy wrapper script;
# auto-detects podman/docker and falls back to the legacy
# slow32-emulator image name if that's what is present)
./scripts/run-in-docker.sh program.s32x              # Default engine (slow32-dbt)
./scripts/run-in-docker.sh --fast program.s32x      # Use optimized slow32-fast
./scripts/run-in-docker.sh --qemu program.s32x      # Use QEMU TCG emulator
./scripts/run-in-docker.sh -t program.s32x          # Trace mode (reference interpreter slow32 only)
./scripts/run-in-docker.sh --help                   # Show all options

# Manual commands (if you prefer)
podman run --rm -v $(pwd):/data slow32:emulator s32run program.s32x
podman run --rm -v $(pwd):/data slow32:emulator s32run --fast program.s32x
podman run --rm -v $(pwd):/data slow32:emulator s32run --qemu program.s32x

# Test against clean baseline when unsure if changes broke something
podman run --rm -v $(pwd):/workspace slow32:toolchain bash -c "cd /workspace && make"

# Run tests in clean environment
podman run --rm -v $(pwd):/workspace slow32:toolchain bash -c "cd /workspace/regression && ./run-tests.sh"

# Test specific program compilation (uses clang/llc from /usr/local/bin in container)
podman run --rm -v $(pwd):/workspace slow32:toolchain bash -c "cd /workspace && clang -target slow32-unknown-none -S -emit-llvm -O2 -Iruntime/include test.c -o test.ll && llc -mtriple=slow32-unknown-none test.ll -o test.s"
```

## Cross-Compiler (stage08-cross-x64) — Build, Test, Benchmark

The cross-compiler (`selfhost/stage08-cross-x64/`) compiles C to native x86-64 ELF.
It pulls its C frontend (parser/sema/HIR/etc.) via symlinks into `../src/` (two HIR headers come from `../stage08/`).
It has its own Makefile. The HIR pipeline is the default since GitHub issue 81 (`--hir` is accepted and is a no-op); `--tree` selects the old tree-walk codegen, which the a64 Makefile still uses as a reference in its plain smoke tests and which is known to miscompile `*p++`.

```bash
cd selfhost/stage08-cross-x64

# Build everything: cc-x64 (compiler) + s32fast-hir (emulator compiled by cc-x64)
# + dbt-x64 (the DBT compiled by cc-x64; in `all` since GitHub issue 82, when
# it had silently stopped building against the selfhost <ucontext.h>)
make

# Run all tests (27 tests)
make test

# Benchmark: compare cross-compiled emulator vs GCC-compiled emulator
make bench                    # runs s32fast-hir on benchmark_core.s32x
time tools/emulator/slow32-fast ~/s32x/benchmark_core.s32x   # GCC baseline

# Rebuild after changing hir_regalloc_x64.h or hir_codegen_x64.h:
# (Makefile tracks deps — just `make` rebuilds cc-x64 then recompiles s32fast)
make

# Manual compilation (if needed):
out/cc-x64 --hir -c somefile.c -o somefile.o     # compile to .o
out/ld-x64 -o binary out/crt0.o somefile.o out/libc_x64.a  # link

# Compare codegen quality (inspect hot function):
# NOTE: disassemble the .o — the linked out/s32fast-hir has no section headers
objdump -d out/s32fast-hir.o | sed -n '/<h_add>:/,/ret/p'    # our code
objdump -d tools/emulator/slow32-fast | sed -n '/<op_add>:/,/ret/p'  # gcc code

# Key benchmark: ~/s32x/benchmark_core.s32x (full 10M iters, 285M instructions)
# Expected checksum: 0x8d70b2b
#
# Result (Jun 2026, Xeon 8259CL / Cascade Lake): cc-x64 now reaches GCC
# parity on benchmark_core — median 1.07s vs gcc's 1.06s (was 1.39x at the
# start of this whole effort). The gap was code layout, not instruction
# selection, and it is now closed in-compiler. Two effects, both gcc does:
#   (1) DSB µop-cache packing of the hot di->handler() loop  -> loop-head
#       alignment (S32_LOOP_ALIGN, default 32).
#   (2) Jcc erratum: a branch whose bytes cross a 32B line is evicted from the
#       DSB -> branch-straddle NOP padding (S32_BRANCH32, default on; gcc's
#       -mbranches-within-32B-boundaries analogue). x64_branch_pad() in
#       x64_encode.h, applied at jump/jcc/indirect-call choke points.
# Sweep (REPS=15, pad sweep = layout robustness):
#   baseline off               spread 20.4%  median 1.25
#   ALIGN=32 only              spread  2.7%  median 1.13
#   BRANCH32 + ALIGN=32 (NOW)  spread  4.7%  median 1.07  == gcc 1.06 (parity)
#   gcc reference              spread  1.0%  median 1.06
# Source-robust (fixes every straddling branch, not one loop's lucky phase);
# behavior-neutral (27 tests byte-identical, checksum 0x8d70b2b); +3% .text NOPs.
# Disable per-knob: S32_BRANCH32=0 / S32_LOOP_ALIGN=0.
# Measuring: layout:run-noise is ~25:1, so layout-area changes are measured by
# the layout-sweep median across offsets; a single-build A/B cannot see them
# (one said loop-align did not help; the sweep said it did, and it shipped).
# The Jcc erratum is central to this result.
# Durable codegen wins also landed: branchless boolean ternary (18a172fc) + a
# latent arg-marshalling miscompile fix. Heavier BOLT-style pass not needed.
```

**Bootstrap chain**: host GCC compiles `cc-x64.c` → `out/cc-x64` (the cross-compiler binary).
Then `cc-x64 --hir` compiles everything else (libc, emulator, tests).
`out/crt0.o` and `out/libc_x64.a` are built by cc-x64 as part of `make`; `make libc` rebuilds just them.

**Architecture**: `cc-x64.c` `#include`s all headers — the compiler is a single translation unit.
Key files for codegen performance:

- `hir_regalloc_x64.h` — IRC graph-coloring register allocator
- `hir_codegen_x64.h` — x86-64 instruction emission, SIB/ADDI folds, compare-branch fusion
- `hir_burg_x64.h` — BURG instruction selection patterns
- `x64_encode.h` — raw x86-64 instruction encoding

**HIR is the default** (regalloc, SIB folds, LICM). `--tree` falls back to the tree-walk
codegen, 2x slower and a known-buggy reference (`*p++` on a parameter pointer, GitHub
issue 81); nothing should ask for it except the a64 Makefile's plain smoke rules.

## Testing Commands

```bash
# After a stage08 frontend change: host-compile the cross drivers
# (parser.h is shared by symlink; clang rejects implicit statics that
# stage08 cc accepts — GitHub issue 71).
bash selfhost/check-host-frontend.sh

# stage08's own suite, including the self-rebuild gate (gen1 -> gen2 ->
# gen3, gen2 == gen3), which is on by default since GitHub issue 75: the
# compiler passed every other gate here -- 82/82, FP differential
# bit-identical, regression 92/0, SQLite byte-identical -- while unable to
# rebuild itself, and the one check that would have said so was opt-in.
# --no-fixed-point skips it when iterating; do not commit on that run.
cd ~/slow-32/selfhost/stage08 && ./run-tests.sh

# The regression tests, run before committing a backend change
cd ~/slow-32/regression && ./run-tests.sh

# Run specific regression test
cd ~/slow-32/regression && ./run-tests.sh feature-arithmetic

# Cross-engine differential harness: every test under slow32, slow32-fast,
# slow32-dbt, and qemu, outputs diffed against the reference interpreter.
# Run after any emulator/DBT change.
cd ~/slow-32/regression && ./run-differential.sh

# ...but that suite is built entirely by clang, so it never executes a byte of
# stage08 self-hosted output. The two compilers choose visibly different
# instruction sequences, and an engine bug in a pattern only one of them emits
# is invisible to a suite built from the other. On 2026-09-01 that gap was
# hiding two wrong-code bugs at once: DBT-15 (x86-64 translating "bge zero, rX"
# backwards) and the qemu fused compare-branch clobbering its own operand on
# "seq r3, r3, r0". Both engines passed the clang suite throughout.
#
# So run both after any emulator/DBT/qemu change. This one builds the stage08
# corpus with the kit toolchain (cc.s32x -> s32-as.s32x -> s32-ld.s32x) and
# diffs every engine. Needs a kit: KIT=<dir> (default ~/s32x).
cd ~/slow-32/regression && ./run-kit-differential.sh

# And a third, complementary to (not a replacement for) the second: drive the
# kit TOOLS themselves -- cc/as/ld/ar/dis/dump -- over their own sources and
# byte-compare the artifacts each engine produced. Sharp for artifact drift
# (an artificial SLTU fault diverges 12/21 checks), but MEASURED BLIND to
# DBT-15, which the small-corpus harness above catches. Neither subsumes the
# other; the script header carries the mutation-test numbers. ~27s.
cd ~/slow-32/regression && ./run-kit-tools-differential.sh

# And a fourth, on a different axis: the three above vary the ENGINE; this
# varies the COMPILER. stage07 is the frozen compiler that builds stage08's
# libc and tools, is never exercised directly, and so its bugs surface as
# downstream mysteries (the spurious-symbol bug went unexplained for weeks;
# the experiment that put it on stage07 turned out to be one line -- compile
# the same source with stage08 cc instead -- and the cause, found a month
# later, a tail call out of a function that had passed its callee the
# address of a local: selfhost ISSUES-76). This builds stage08's tools twice, once
# with each compiler, under the same emulator, and byte-compares what the
# two tool sets produce. Mutation-tested: the reloc conversion stage07
# miscompiles shows up as "s32-as -> .s32o: 16956 bytes differ". Run it
# after touching stage07 or anything it compiles. ~2 builds, a few minutes.
cd ~/slow-32/regression && ./run-stage07-differential.sh

# And a fifth, the one that matters for stage08 FRONT-END changes: build
# pristine SQLite 3.51.0 (265,876 lines) with clang and with stage08 and
# require the two programs to print the SAME BYTES. The small suite was 60
# tiny programs then and stayed green through defects the amalgamation dies on --
# the GitHub-issue-39 batch (Sep 2026) made `#elif !defined(X) /* comment */`
# select the right branch at last, which changed which SQLITE_INT_TO_PTR
# spelling SQLite uses, and sqlite3.c stopped compiling with run-tests.sh
# still 60/60. ~2 minutes.
cd ~/slow-32/sqlite && ./check-stage08.sh

# Its companion: SLOW-32 xBase built entirely by stage08 (the interpreter,
# and the runtime plus generated C of every compiled program), held to the
# clang build -- the xbase suite on the stage08 interpreter, the xbc oracle
# on stage08 programs.  ~30,000 lines stage08 sees nowhere else, and
# stage08 code calling clang code at every call: it found the three
# defects of selfhost ISSUES-102 and the missing >2-D arrays (ISSUES-103).
# ~30 seconds.
cd ~/slow-32 && bash xbc/tests/run-stage08.sh

# xBase's .NDX files held to dBASE III PLUS 1.1 itself, byte for byte:
# random programs of appends and key changes on four indexes, run by
# dBASE under ~/x86's dos-monster and by xbase.  It found a dBASE index
# of ~1,000 entries walking out of order here, blank dates sorting first,
# and dBASE keeping equal keys in the order they came (xbase ISSUES).
# After a change to xbase/src/index.c.  Needs DBASE3=<a dBASE III PLUS
# 1.1 directory> (the script says what goes in it); exit 2 without.
cd ~/slow-32/xbase/tests/dbase3 && DBASE3=... ./ndxfuzz.py run -n 50

# Its FoxPro sibling: programs run by FoxPro 2.6 for Windows itself, on
# Windows 3.11 under dos-monster, all cases in one boot (~2 s), each
# directory back with OUT.TXT (SET ALTERNATE), ERR.TXT (ON ERROR, passed
# over) and every table, index and memo FoxPro wrote; `diff` holds xbase
# to the same OUT.TXT and error count.  A difference is a question, not a
# verdict: xbase follows dBASE III where FoxPro does not.  FoxPro needs a
# five-byte patch (fpw26/*.gft, applied with ~/graft) for its start-up
# timing loop, which overflows on a fast host.  Needs FPW26=<a FoxPro 2.6
# for Windows directory> and a Win 3.11 disk (the script says what);
# exit 2 without.
cd ~/slow-32/xbase/tests/foxpro && FPW26=... ./foxrun.py diff cases/*

# And for a C LIBRARY change -- either one: the tree has two, runtime/
# (clang-built programs) and selfhost/stage08/libc (the kit's), with some
# sources built into both (printf, dtoa, time_std.c, strerror.c).  Each
# test is built against both and the outputs must match; a test marked
# HOSTLEG is also built with the host's compiler and libc, and both
# libraries must print what that prints -- two libraries from one tree
# agree on their shared mistakes (2026-10: strtol overflow, mktime,
# strftime, freopen were wrong in runtime/ with the two in agreement).
# Arguments name tests; none runs all.  ~1 minute.
cd ~/slow-32/regression && ./run-libc-differential.sh

# And random calls on both C libraries, the host's as the oracle
# (fuzz/libcfuzz.c): printf, strto*, scanf, strings, streams, time, malloc,
# wide strings.  After a change to either library.  ~5 s for 4,000 seeds.
cd ~/slow-32/regression && ./run-libc-fuzz.sh [SEEDS [FIRST [KINDS]]]

# The C11 conformance probes, after any stage08 FRONT-END change, beside
# check-stage08.sh: every probe in selfhost/c-conformance/probes against
# its recorded verdict (verdicts.txt; clang -std=c11 as the oracle).  It
# fails when a PASS or DIAG probe becomes anything else, and names those
# that got better (record them with --update and commit verdicts.txt).
cd ~/slow-32/selfhost/c-conformance && ./probe.sh --check

# C++ on libc++/libc++abi, every engine, -O0 and -O2: after a change to the
# runtime's C++ ABI (libs32cxx), exception handling in the backend, or libc
# pieces C++ leans on.  SKIPs without the libc++ install build-libcxx.sh makes.
cd ~/slow-32/regression && ./run-libcxx.sh

# flang: gfortran's own 3,222 execute tests on SLOW-32, native gfortran as the
# oracle, held to recorded verdicts (flang/tests/gfortran-verdicts.txt); fails if
# one that agreed stops, names any that got better (--update, commit the file).
# After a change to flang, flang-rt, the backend, the C library, or the assemblers
# and linkers.  Mac only: the corpus is in ~/refs (GPL; the script says how), and
# gfortran varies by host.  Exit 2 if anything it needs is missing.  ~5 min.
cd ~/slow-32/regression && ./run-flang-corpus.sh
# A report beside it, no oracle needed: each program on all four engines under the
# machine verifier, or with --variants at other optimization levels and through
# stage08's s32-ld.  Expected differences: docs/plans/flang.md.  ~6 and ~12 min.
python3 ~/slow-32/flang/tests/gfortran-axes.py OUT [--variants]
# And reference LAPACK, its own test suite, beside gfortran with the same arithmetic: the
# corpus asks whether a program passes, this looks at numbers.  5,199,980 tests on both,
# no more over the threshold than the host, and it reports which suites print otherwise.
# After a change to flang, flang-rt, the backend or the C library.  Mac only, like the
# corpus (~/refs/lapack; run.py has the pin).  Exit 2 if anything it needs is missing.
# ~5 min.  --f77 builds SLOW-32's side with fortran/'s f77 instead (all but the
# DMD routines, which USE ISO_FORTRAN_ENV): after a change to fortran/ or the HIR
# backends.  90 of 90 suites print what gfortran's build prints.  ~5 min.
cd ~/slow-32/regression && ./run-lapack.sh
cd ~/slow-32/regression && ./run-lapack.sh --f77
# And gfortran's corpus through fortran/'s f77 (the flang gate above, with f77
# in flang's place), held to fortran/tests/gfortran-verdicts.txt.  Most of the
# corpus is past Fortran 95 and is refused by name; the ~750 it takes found
# some fifty defects on its first run (2026-11-10) with every other Fortran
# gate green -- wrong code, ENTRY bugs in Fortran 77 itself, operands of any
# type accepted.  After a change to fortran/ or the HIR backends.  Mac only,
# as the flang corpus is.  ~6 min.
cd ~/slow-32/regression && ./run-f77-corpus.sh
# And f77 itself under the address and undefined-behaviour sanitizers, over every
# Fortran source at hand (its tests, FCVS, the corpus: 8,829 files).  The gates
# above see a compiler's bad read only when an answer changes; this sees it where
# it happens, and on the paths nothing compares -- what f77 does after it has
# refused a statement.  Its first run found the instruction selector reading
# before its table on ordinary Fortran 77.  After a change to fortran/src.  ~1 min.
cd ~/slow-32/regression && ./run-f77-sanitize.sh
# And a report on the other side of a compiler -- what it takes that it should
# refuse: fmut.py changes each of fortran/tests/f77's valid programs in one place
# and asks gfortran and f77 only whether they take it.  956 of 9,030 mutants were
# taken in silence on its first run (a name typed twice, a unit with no END, a
# label on two statements).  Not a gate: docs/plans/fortran90.md says what is left.
cd ~/slow-32/regression/fuzz && ./fmut.py run OUT -n 30

# And the reads themselves, below every compiler: the reference interpreter's
# memcheck mode (slow32 -m; tools/emulator/memcheck.h says what it sees and
# what it cannot).  Addressability per byte and definedness per bit beside
# the program, which runs the same instructions and prints the same bytes;
# S32_MEMCHECK=1 in the environment turns it on under any suite that runs
# on the interpreter, with reports to the file S32_MEMCHECK_LOG names.  The
# gates above see a bad read only when the bytes it finds are wrong, and here
# they seldom are -- a dead frame still holds its values, and a null pointer
# reads crt0.  Its first day (2026-11-11), every gate green: f77 gave a
# subprogram's COMMON arrays frame bytes they never used (megabytes, on a
# 64 KB stack; the DBT does not check the stack's lower bound), spliced
# routines whose automatic arrays then had one element a dimension, and read
# an absent OPTIONAL through address 0; libcob read through a null
# descriptor and branched on an unfilled buffer; printf("%.*s") read past
# its precision; and selfhost ISSUES-76 was alive one stage down.  The
# script: seeded errors that must each be told for what they are (clang and
# the kit), then whole suites that must pass as they do without the mode and
# report nothing (regression/memcheck/known.txt lists the few that may).
# After a change to the interpreter: all of it.  After a change to a
# compiler or a run-time library: the sweep of its suite.  ~8 min; --all
# adds cobol, CCVS, the f77 corpus, xbase, xbc and islisp (~45 min); NAME ... runs
# the sweeps named; --none the seeded errors alone.
cd ~/slow-32/regression && ./run-memcheck.sh

# The host assembler and linker against the self-hosted ones: the same
# object bytes from both assemblers, the same loaded image and behaviour
# from both linkers.  After touching either side of either tool.
cd ~/slow-32/regression && ./run-as-differential.sh && ./run-ld-differential.sh

# Static functions and tables have their names in objects and executables, both
# toolchains (what a profile reads); no engine's hook binds to a program's own
# static memcpy.  After touching the assemblers, the linkers, or a hook lookup.
cd ~/slow-32/regression && ./run-local-symbols.sh

# And another axis: random programs.  cfuzz.py generates
# deterministic C with no undefined behaviour (unsigned arithmetic, masked
# array indexes, counted loops that the unroller and peeler take, switch,
# break/continue, calls; in the wide profile also globals, pointers into
# locals/arrays/fields, structs by value, 64-bit, signed in range, doubles,
# while/do, goto, calls through function-pointer tables, 2-D arrays and
# pointers to their rows in every spelling (T (*p)[N], fe * for an array
# typedef, a pointer-to-array typedef, an array parameter; selfhost
# ISSUES-124 was in that shape) -- with at most one
# call per full expression and none beside shared memory, C leaving that
# order open) and requires stage08's output to match clang's at -O2 AND -Os;
# llc runs with -verify-machineinstrs (a failure is `clang-verify`);
# when they differ it asks the host compiler, and a case where stage08
# agrees with the host is `clang-differs` (an LLVM backend bug, not ours).
# Its first day (2026-10-27) found seven stage08 defects the harnesses
# above had all passed, several in the kit for weeks.  `reduce SEED`
# shrinks a failure to a test for selfhost/stage08/tests.  ~1,400/min wide,
# ~2,200 narrow (M5; clang builds each program twice).
# The script then runs fuzz/pkfuzz.py as many times: structures and unions
# under #pragma pack, their sizes, offsets and the bytes each member's store
# leaves held to clang's (selfhost ISSUES-147).  Its first 500 found unions
# with unnamed bit-fields laid out unlike clang's, packing or not.
cd ~/slow-32/regression && ./run-stage08-fuzz.sh            # 2,000 seeds x 3 profiles, + pkfuzz
cd ~/slow-32/regression/fuzz && ./cfuzz.py reduce SEED --profile wide   # shrink one

# The same programs through the native cross-compilers, cc-a64 and cc-x64,
# whose allocators and instruction selection are their own: the ELF files run
# here where they can, in podman otherwise, and must print what the host's
# compiler makes of the program.  Its first run (2026-12-22) had 79 of 400
# wrong on cc-a64, the Fibonacci loop among them (selfhost ISSUES-149).
# After a change to selfhost/stage08-cross-*, or to selfhost/src beside the
# gates above.  ~20 s for 400.  `file` takes C files (the shared diff-test
# corpus, say), `reduce SEED` shrinks a failure.
cd ~/slow-32/regression/fuzz && ./crossfuzz.py run -n 200 && ./crossfuzz.py file ../../selfhost/stage08-cross-x64/diff-test/corpus/*.c

# Its Fortran sibling: ffuzz.py generates fixed-form Fortran 77 with one answer
# -- INTEGER, REAL, DOUBLE PRECISION, COMPLEX, COMPLEX*16 and CHARACTER, EQUIVALENCE, DATA,
# BLOCK DATA, SAVE, CHARACTER*(*) and adjustable-array arguments, 2-D arrays,
# statement functions, ENTRY, alternate RETURN, computed and assigned GO TO,
# formatted and list-directed READ from an internal file (integers kept under
# 2**15 -- flang hands LLVM overflow as undefined, and LLVM uses it -- reals
# reduced through a temporary, no complex division, explicit FORMATs only, no
# aliasing, every variable set first; the generator's header has the rest) --
# and requires fortran/'s f77 and flang to print the same bytes on slow32-dbt
# -I; where they differ, gfortran says which is wrong.  The same machine and
# libm on both sides, so there is nothing to allow for.  Its first run (2026-11-07) found selfhost ISSUES-113, wrong code
# in the fp64 pair allocator all three HIR backends share; CHARACTER found
# ISSUES-114 and adjustable arrays ISSUES-115 the same day.  ~1,800/min.
# After a change to fortran/, the HIR backends, flang or flang-rt.
cd ~/slow-32/regression/fuzz && ./ffuzz.py run -n 2000
cd ~/slow-32/regression/fuzz && ./ffuzz.py reduce SEED -o small.f

# PL/I (pli/): its suite, then three gates beside it.  corpus.py runs Rosetta
# Code's 508 PL/I programs (not in git, ~/refs/pli/rosetta) and holds pli to
# pli/tests/corpus-verdicts.txt, every difference with Iron Spring explained
# in corpus-notes.txt (~20 s).  pfuzz.py writes random Subset G programs and
# runs them itself -- the generator is the oracle, held in turn to IBM PL/I
# (F) on TK5 by `pfuzz.py plf` -- so pli must print its answer exactly
# (~8,000/min).  cbt.py compiles the CBT tape's 908 PL/I members (MVS
# programs of the '70s-'90s, IBM's dialect; not in git, ~/refs/pli/cbt,
# `cbt.py fetch` then `extract`) and holds pli to tests/cbt-verdicts.txt:
# none may crash or write assembly the assembler refuses, none that
# compiled may be refused (~2 s).  After a change to pli/, libpli or the
# HIR backends.
cd ~/slow-32/pli && tests/run-tests.sh && python3 tests/corpus.py check && python3 tests/cbt.py check
cd ~/slow-32/regression/fuzz && ./pfuzz.py run -n 5000
# And pli under ASan/UBSan over every PL/I source at hand, damaged copies of
# its tests included (~20 s); `run-memcheck.sh pli` runs the suite and pfuzz
# on the interpreter under memcheck (~15 s).  After a change to pli/src.
cd ~/slow-32/regression && ./run-pli-sanitize.sh && ./run-memcheck.sh pli

# COBOL's own suite; JOBS=N splits the same tests over N processes
# (1,350 programs with both oracles: 12 minutes, 4 with JOBS=6).
cd ~/slow-32/cobol && JOBS=6 tests/run-tests.sh

# COBOL's files: cobfile.py writes random programs of file statements --
# indexed (split keys too), relative, sequential, line sequential and LINAGE,
# several SELECTs to a file, with sharing and record locks, a quarter of the
# statements ones that must fail, a third in loops -- and runs them on a model
# written from the 2023 text, so it knows every status, phrase, INTO, RELATIVE
# KEY, DEPENDING ON, LINAGE-COUNTER and page.  GnuCOBOL is no judge here (`cobfile.py gnu`
# reports where it differs).  Its first day (2026-12-27) found eight wrong
# answers in libcob (cobol ISSUES-155); locks, LINAGE and loops found a dozen
# more and one in the compiler (ISSUES-157).  ~30 programs/s; `reduce SEED`
# shrinks one, `show SEED` prints one with its answer.  After a change to
# libcob's files, cobc's fileio.h or its islands (lower.h).
cd ~/slow-32/regression/fuzz && ./cobfile.py run -n 2500

# And for files programs share: cobext.py writes RECURSIVE programs that CALL one
# another over EXTERNAL files -- relative, variable-length, LINAGE -- each with a
# RELATIVE KEY, FILE STATUS, ASSIGN, DEPENDING ON and LINAGE item of its own, in
# WORKING-STORAGE, LOCAL-STORAGE or an EXTERNAL record.  Its first run (2026-12-30)
# found an outer activation using the inner's key (cobol ISSUES-195).  ~5,000 a
# minute.  After a change to libcob's cob_ext_ functions or cobc's driver.h or esql.h.
cd ~/slow-32/regression/fuzz && ./cobext.py run -n 3000

# Its sibling for the Report Writer: cobrpt.py writes random reports --
# pages or none, controls, every kind of group, LINE and NEXT GROUP in all
# their forms, SUM with UPON and RESET, rolling forward and crossfooting,
# GROUP INDICATE, USE BEFORE REPORTING with SUPPRESS, 2002's PRESENT WHEN --
# on a model written
# from the 1985 and 2023 texts, and compares the whole paper and every
# counter.  Its first day (2026-12-28) found twelve wrong answers and two
# refusals (cobol ISSUES-163, 164).  GENERATE in loops, added 2026-12-28, found what
# a USE procedure changed lost (ISSUES-184).  ~3,000 a minute; `reduce SEED`, `show SEED`.
# After a change to cobc's report.h, helpers.h or divisions.h, or libcob's
# cob_rw_ functions.
cd ~/slow-32/regression/fuzz && ./cobrpt.py run -n 3000

# And for SORT and MERGE: cobsort.py makes a record of random fields, files of
# every organization and length, and statements over them -- keys of every
# usage, COLLATING SEQUENCE, INPUT and OUTPUT PROCEDUREs, several GIVING
# files, tables under 2002 -- with sort memory small enough to spill.  Its
# first 9,000 (2026-12-28) found nothing; broken on purpose (the merge's
# order, equal keys' order, a record's length), it fails a fifth to a third.  ~7,000 a minute.  After a change to xsort.h, libcob's
# cob_sort_ functions or cobc's sort.h.
cd ~/slow-32/regression/fuzz && ./cobsort.py run -n 5000

# And for CALL and user-defined functions: cobcall.py writes programs and
# functions that call one another -- parameters of every usage BY REFERENCE,
# CONTENT and VALUE, OPTIONAL, ANY LENGTH, up to ten; RETURNING, REPOSITORY,
# AS NESTED, recursion, CANCEL, LOCAL-STORAGE, EXTERNAL -- on a model whose
# storage is bytes, so an item passed twice is one item.  Its first day
# (2026-12-28) found six wrong answers and nine refusals in CALL, and that
# ABS, MAX, SUM and ten more were 0 for a COMP-2 argument (cobol ISSUES-167,
# 168).  ~5,000 a minute.  After a change to cobc's call.h or udf.h.
cd ~/slow-32/regression/fuzz && ./cobcall.py run -n 3000

# And for the intrinsic functions: cobfn.py nests them at random, with
# items of every usage, ALL subscripts and expressions as arguments, in
# COMPUTE, MOVE, IF, STRING, DISPLAY and reference modification, some under a
# PROGRAM COLLATING SEQUENCE, on a model from the text -- exact fractions,
# with a bound on the error where the text says "approximation".  Its first
# run (2026-12-28) had half its programs wrong, a dozen faults: MAX of a text
# table past 64 elements, ORD and CHAR under a collating sequence (cobol
# ISSUES-169).  ~1,000 a minute.  Not yet: DECIMAL-POINT IS COMMA, locales.
# After a change to libcob's cob_fn_ functions or cobc's operand_parse.h,
# udf.h or arith_reg.h.
cd ~/slow-32/regression/fuzz && ./cobfn.py run -n 1000

# And for the layout of data: cobdata.py describes records at random -- the
# same names in many places, tables, REDEFINES, RENAMES, SYNCHRONIZED,
# JUSTIFIED, USAGE and SIGN on groups, condition-names, OCCURS DEPENDING ON,
# an EXTERNAL record two programs describe differently -- and holds every
# byte of them to a model after MOVE, ADD and SUBTRACT CORRESPONDING,
# INITIALIZE, SET and IF.  Its first run (2026-12-28) found eight faults,
# INITIALIZE of a BLANK WHEN ZERO item among them (cobol ISSUES-170, 171).
# ~2,500 a minute; `reduce SEED` shrinks the records too.  Not in it: bit
# items, pointers, TYPEDEF.  After a change to cobc's layout.h, data.h, move.h or verbs.h.
cd ~/slow-32/regression/fuzz && ./cobdata.py run -n 2000

# And for arithmetic: cobarith.py writes COMPUTE and the four verbs in every
# format, REMAINDER, MOVE and relations over every numeric usage -- P
# pictures, native binaries, FLOAT-DECIMAL and edited receivers among them --
# with every ROUNDED MODE, written or from DEFAULT ROUNDED, and in some
# programs ARITHMETIC IS STANDARD-DECIMAL, on a model in exact fractions.
# Its first run (2026-12-28) found a dozen faults, a relation whose power
# passed 18 digits among them (cobol ISSUES-172).  ~5,000 a minute.  After a
# change to libcob's stacks (cob_n*, cob_w*), kern.h, wide.h or ieee.h, or
# cobc's arith.h, arith_reg.h, expr.h or lower.h.
cd ~/slow-32/regression/fuzz && ./cobarith.py run -n 5000

# And for boolean data: cobbit.py makes records of PICTURE 1 items -- bits,
# characters, national; bit groups and tables, ALIGNED, SYNCHRONIZED -- and
# MOVE, COMPUTE, conditions, SET, INITIALIZE and EVALUATE over them, with every
# operator and computed subscripts and parts, on a model of the record's bits.
# Its first run (2026-12-28) had nearly every program wrong: COMPUTE into a
# bit table wrote over what follows it (cobol ISSUES-173).  ~4,000 a minute.
# After a change to cobc's layout.h, move.h, cond.h or args.h, or libcob's
# cob_b functions.
cd ~/slow-32/regression/fuzz && ./cobbit.py run -n 3000

# And for exception conditions: cobexc.py writes declaratives for names of all
# levels, >>TURN anywhere, RAISE and the conditions of ordinary statements, in
# IFs, loops, paragraphs and exception-checking PERFORMs, with handlers that
# end, RESUME or leave, and compares the trace.  Its first run (2026-12-28) had
# four in ten programs wrong: a MOVE whose bad subscript was handled still
# stored past the table (cobol ISSUES-174).  ~4,000 a minute.  After a change to cobc's
# control.h, goto_set.h or sort.h, or libcob's cob_ec functions.
cd ~/slow-32/regression/fuzz && ./cobexc.py run -n 3000

# And for types and allocated storage: cobtype.py nests TYPEDEFs, STRONG ones
# too, in records, tables, BASED items and parameters, and runs ALLOCATE, FREE,
# SET of addresses and pointer arithmetic over them.  ~5,000 a minute.  After a change
# to cobc's expansion of types, dispatch.h or layout.h.
cd ~/slow-32/regression/fuzz && ./cobtype.py run -n 3000

# And for COPY and REPLACE: cobcopy.py writes library texts, some copying others,
# and copies them into the middle of statements with REPLACING of every kind,
# under REPLACE, ALSO, LAST OFF and OFF, on a model over text-words.  Its first
# 4,000 (2026-12-28) found one fault, a doubled quote compared as the wrong
# character (cobol ISSUES-175).  After a change to cobc's copy.h.
cd ~/slow-32/regression/fuzz && ./cobcopy.py run -n 3000

# And for screens: cobscr.py writes SCREEN SECTIONs and DISPLAYs and ACCEPTs of
# them with random keys, reads the output with a small terminal of its own, and
# compares the cells, items, CRT STATUS and cursor with a model.  Its first run
# (2026-12-28) found ten faults in placing and inheritance (cobol ISSUES-176).
# Editing within a field is cobol/tests/scredit-differential.sh's.  ~4,000 a
# minute.  After a change to cobc's screens (divisions.h, display.h) or libcob's scr_.
cd ~/slow-32/regression/fuzz && ./cobscr.py run -n 3000

# And for embedded SQL: cobsql.py writes programs of static and dynamic SQL,
# cursors, positioned statements, transactions and WHENEVER, with host variables
# of every usage, and runs the same SQL on Python's sqlite3, binding and fetching
# by docs/esql.md's rules.  Its first day (2026-12-28) found decimals bound as
# text, so that a comparison with an expression was wrong (cobol ISSUES-177).
# ~2,500 a minute.  tests/nist-sql-run.sh beside it, ~1 min.  After a change to
# libcob/esql.c or cobc's esql.h.
cd ~/slow-32/regression/fuzz && ./cobsql.py run -n 2000
# And cobpg.py, the same for the PostgreSQL backend, which needs a server: its
# header has the container to start.  Its first run (2026-12-28) found that one
# failed statement lost the whole transaction while COMMIT said 0 (cobol
# ISSUES-180).  ~500 a minute.  After a change to libcob/pgwire.c or esql.c.

# And for subscripts and indexes: cobidx.py writes statements whose receivers
# subscript the other operands -- SET, MOVE, arithmetic, SEARCH, PERFORM VARYING,
# INSPECT, UNSTRING -- on a model that identifies each operand when the text says.
# Its first run (2026-12-28) found four that did it too late (cobol ISSUES-179).
# ~2,500 a minute.  After a change to cobc's move.h, arith.h, arith_reg.h,
# goto_set.h, string_stmt.h, or verbs.h.
cd ~/slow-32/regression/fuzz && ./cobidx.py run -n 3000

# And for locales: cobloc.py writes SET LOCALE, saved locales, LOCALE-COMPARE,
# STANDARD-COMPARE and the date and time functions, nested, with the environment's
# locale there or missing; macOS's ICU gives the order of strings, so Mac only.
# Its first run (2026-12-28) found nested ones wrong, and any function's bad
# argument reported against a later one (cobol ISSUES-182).  ~2,000 a minute;
# `icu` holds the date and time table to ICU's.  After a change to
# libcob/locale.c, its tables, or cobc's udf.h.
cd ~/slow-32/regression/fuzz && ./cobloc.py run -n 2000

# cobol/tests/gen has more, a generator to an area (its README.md): the
# suite runs a few fixed seeds of each, and other seeds find other things.
# Seeds from 5001 (2026-12-28) found PERFORM VARYING ... AFTER running a loop
# too often and decimal floating-point zeros unequal (cobol ISSUES-165, 166).
# After a change to cobc or libcob, some fresh ones: GnuCOBOL for run-gen.sh
# (arith edit cond string table flow pos part), a model for run-ref.sh
# (national stddec vary).
cd ~/slow-32/cobol && GEN=flow tests/gen/run-gen.sh FIRST 150 25
cd ~/slow-32/cobol && GEN=vary STD=2002 tests/gen/run-ref.sh FIRST 100 15

# And random MACHINE CODE, below every compiler: isafuzz.py generates SLOW-32
# assembly with every Unspecified case of docs/SPEC.md avoided by construction
# (masked memory, NaNs canonicalized, labelled jump targets; since
# 2026-12-14 conversions take any operand, their results being defined)
# and requires slow32-fast, the DBT in seven modes and qemu to print
# what the reference interpreter prints.  Compilers have habits; this reaches
# what none of them emits.  Its first run (2026-10-27) found the qemu
# translator sign-extending SLTIU's immediate.  ~4,000 programs/min x 10 runs.
cd ~/slow-32/regression/fuzz && ./isafuzz.py run -n 5000      # after any engine change
cd ~/slow-32/regression/fuzz && ./isafuzz.py reduce SEED --engines dbt

# Its sibling for the DBT's function tier (S32_FTIER): random functions
# that keep the calling convention, which isafuzz's programs do not, so the
# tier takes nothing from them.  slow32-fast says what is right.  ~3,000
# programs/min; tools/dbt/ftier-test.sh runs 300.
cd ~/slow-32/regression/fuzz && ./tierfuzz.py run -n 3000     # after a change to ftier.c or ftier_a64.c

# And after any change under llvm/lib/Target/SLOW32: the LLVM machine
# verifier over every C library clang builds for SLOW-32 (runtime, libcob,
# libf77, SQLite; 90 units).  Output-comparing gates see a backend defect
# only when some program's answer changes; the verifier sees it in every
# function.  It had been rejecting a wrong-code GPRPair spill bug all along,
# unrun, and found two more defects the day it was turned on (2026-10-27).
# Self-validating (an older llc fails it).  ~7 seconds.
cd ~/slow-32/regression && ./run-llvm-verify.sh

# Forth kernel (the stage01 bootstrap seed): the kernel's own tests, then the
# Forth 2012 suite as gforth ships it (read from the gforth install, GPL, not
# vendored; skips when absent). Run both after touching forth/kernel.s or
# prelude.fth, then selfhost/run-stages.sh --to stage06: the stage01 tools
# were written around kernel behaviour the 2026-10-10 pass made standard.
# The third is Gerry Jackson's whole suite, every word set with floating
# point and paranoia (not vendored: ~/refs/forth/forth2012-test-suite, or
# FORTH2012_SUITE; exit 2 without it).  ~2 s.
cd ~/slow-32/forth && ./tests/run-tests.sh && ./tests/run-forth2012.sh && ./tests/run-forth2012-suite.sh

# Analyze binaries
./tools/utilities/slow32dump file.s32o    # Dump object file
./tools/utilities/slow32dump file.s32x    # Dump executable
./tools/utilities/slow32dis file.s32x [start] [end]  # Disassembler

# Performance test
time ./tools/emulator/slow32 program.s32x  # ~240 MIPS (M5 Max)
time ./tools/emulator/slow32-fast program.s32x  # Optimized version
```

## Regression Testing

Before committing an LLVM backend change:

1. Run the regression suite: `cd ~/slow-32/regression && ./run-tests.sh`
2. Check that no previously passing tests now fail
3. Document any intentional behavior changes
4. Add tests for new features or bug fixes

The regression suite helps catch unintended breakage. See `~/slow-32/regression/README.md` for details.

## Public mirror — ~/slow32-public, and what stays out of it

`~/slow32-public` (github.com/brazilofmux/slow32-public) is the copy the
outside world points at; it cannot be renamed. It is **not** a git
mirror: periodically a Claude Code session in that tree is asked to
pull commits over from `~/slow-32`, re-creating them by hand. Both
trees carry this file, so this section is addressed to that session
as much as to sessions here.

The private side of this tree is `~/majesty` (the user's own ledger)
and what `cobol/`, `xbc/` and `xbase/` learned from it. The project
name and `~/majesty/...` paths are already public and fine. What must
not cross, in files **or commit messages**:

- ledger codes and the report file names built on them (the
  `*-<code>.prn` shape); say "the activity report", "one balance
  sheet".  The codes themselves stay out of this file too -- the
  public copy of this section must be crossable verbatim;
- account numbers, transaction ids, amounts and dates from the ledger
  or from majesty's test fixtures (`tests/cases/*`);
- vendor, payee and receipt names; family names other than the user's;
- anything under `cobol/out/` (gitignored here; it has held real data).

When a commit message here carries one of those, reword it on the way
over rather than skipping the commit -- and grep every message in the
range being synced rather than relying on a known list (three of the
Stage 16-56 batch needed rewording, not the one that was listed).
Scrub each commit BEFORE it is created on the public side: a
redaction commit later in the same batch cannot remove what ordered
replay already published, because history is immutable (GitHub #12).
`cobol/tests/data` is synthetic (checked 2026-08-30 against the real
files); its fixture codes were renamed to neutral ones on both sides
(AAA/BBB/ccc) so the trees converge.

## Issue Tracking — two channels, two numbering spaces

The project tracks work in two places on purpose. Know which one you are
writing to.

- **GitHub issues** — the cross-machine handoff inbox. An agent on one
  machine (Lenovo, kagura) hits a bug and files it out-of-band; whichever
  machine owns the fix picks it up and closes it. Use it for work another
  machine must act on, or when a durable external URL is wanted. That is
  how #5, #6 and #7 came to exist.
- **`ISSUES.md` (14 of them, per component) + `docs/IMPROVEMENTS.md`** —
  the in-tree engineering log: open items, and post-mortems of fixed ones
  kept next to the code they describe, versioned with it, greppable from
  any checkout. Deep debugging narratives belong here, not in a tracker —
  `eb49434c` was cracked using a lead recorded in `tools/dbt/ISSUES.md`.

Do **not** bulk-migrate the in-tree logs into GitHub issues. Hundreds of numbered
items across ~13,600 lines, many of them defensive code-review suggestions
rather than actionable bugs; filing them would destroy the tracker's signal.
Promote items one at a time, on the criteria above.

**Citing an in-tree item: name the component, not a bare `#N`.**
The two numbering spaces overlap. Commit subjects already cite in-tree item
numbers across the range #1–#60 (48 commits, 36 distinct numbers, mostly
`selfhost/ISSUES.md`), and the GitHub counter has since passed through that
whole range (it is past 120), so each such bare `#N` names a real, unrelated
GitHub issue. Consequences:

- GitHub resolves `#N` in a commit message at *render* time, so every new
  GitHub issue retroactively repoints an old in-tree reference at something
  unrelated.
- `fixes #N` / `closes #N` / `resolves #N` are GitHub auto-close keywords.
  A future commit saying `fixes #48` about a selfhost item will silently
  close GitHub issue #48 once that issue exists.

So: write in-tree items as **`selfhost ISSUES-48`**, **`DBT-14`**,
`runtime ISSUES-9` — component name plus a non-`#` number. Reserve bare
`#N` and the closing keywords exclusively for real GitHub issues.
(Historical commits using the old style are inert and stay as they are;
pushed history is not rewritten.)
