# SLOW-32 Emulators

Five emulators exist with different trade-offs between capability, speed, and portability.

## Summary

| Emulator | Type | Speed | Full ISA | Full MMIO | Intrinsic Hooks | Source |
|----------|------|-------|----------|-----------|-----------------|--------|
| s32-emu | Interpreter | ~24 MIPS | Integer only | Minimal | No | `selfhost/stage00/` |
| slow32 | Interpreter | ~240 MIPS | Yes | Yes | No | `tools/emulator/` |
| slow32-fast | Pre-decoded | ~505 MIPS | Yes | Yes | No | `tools/emulator/` |
| qemu-system-slow32 | TCG JIT | ~4 BIPS | Yes | Yes | Yes | `~/qemu` (separate repo) |
| slow32-dbt | DBT JIT | 8.26 BIPS (M5 Max, 2026-08-23) / 4.07 BIPS (Xeon 8259CL, virtualized) | Yes | Yes | Yes | `tools/dbt/` |

The four interpreter/QEMU figures are from an Apple M5 Max on 2026-10-28,
running the checked-in `~/s32x/benchmark_core.s32x` (285 M instructions);
the QEMU figure is wall time including start-up, so it is a floor. s32-emu
was built from source with `cc -O2`. On the Ryzen 5 3600 of
[benchmarks.md](benchmarks.md) (2026-02-05) an earlier build of the same benchmark measured
149 / 380 MIPS and 1.16 BIPS for slow32 / slow32-fast / QEMU.

## s32-emu (Selfhost Bootstrap Emulator)

A minimal interpretive emulator used in the selfhost bootstrap chain. Implements
enough of the ISA to run the Forth kernel and selfhost toolchain. Supports a
restricted MMIO model (ring buffer I/O with a fixed set of opcodes).

- **Build**: `make -C selfhost/stage00` (host `cc`, no dependencies). When
  `tools/dbt/slow32-dbt` exists, `make` symlinks `s32-emu` to it instead of
  compiling, so time it only from a fresh `cc s32-emu.c` build.
- **Use case**: Selfhost bootstrap, CI validation
- **Limitations**: Integer instructions only, limited MMIO

## slow32 (Reference Interpreter)

The reference emulator. Classic switch-dispatch interpreter with full instruction
set and complete MMIO ring buffer support. Supports debug flags for tracing,
stepping, breakpoints, and memory watches.

- **Build**: `make emulator` (gcc, no dependencies)
- **Run**: `./tools/emulator/slow32 program.s32x`
- **Debug flags**: `-s` step, `-t` trace, `-r` register changes, `-b ADDR` breakpoint, `-w RANGE` memory watch, `-c N` cycle limit
- **Performance**: ~240 MIPS (M5 Max, 2026-10-28)

## slow32-fast (Pre-decoded Interpreter)

Pre-decodes all instructions at load time into a decoded struct, then runs a
function-pointer dispatch loop. Eliminates shift/mask operations from the hot
path and pre-computes branch targets.

- **Build**: Built alongside slow32 by `make emulator`
- **Run**: `./tools/emulator/slow32-fast program.s32x`
- **Performance**: ~505 MIPS on the M5 Max, about 2x slow32 (2.5x on the
  Ryzen in [benchmarks.md](benchmarks.md)). An August 2025 note that the two
  ran at the same speed predates the current slow32-fast.

## qemu-system-slow32 (QEMU TCG)

A full QEMU system emulator using the Tiny Code Generator (TCG) backend.
Translates SLOW-32 basic blocks to host code on the fly. Hooks intrinsic
functions (memcpy, memset, memmove, strlen, memswap, and the math functions
the DBT hooks) for native-speed execution of common library calls; a math
stub sets the guest's errno as the library's wrapper would.  It has its own
host interface (`target/slow32/mmio.c`), without the tube service, the
`--deny`/`--allow` policy, `S32_STDIN_PREFIX`, `S32_FAULT` or
`S32_MMIO_TRACE`; it reads `S32_CLOCK`.

- **Build**: Separate `~/qemu` checkout with SLOW-32 target patches
- **Availability**: `slow32:emulator` Docker container, or build from source
- **Run**: `qemu-system-slow32 -machine slow32-tcg -nographic -kernel program.s32x`
  (`s32run --qemu` supplies these; program arguments go in `-append`)
- **Performance**: ~4 BIPS on the M5 Max, 1.16 BIPS on the Ryzen 5 3600

## slow32-dbt (Dynamic Binary Translator)

The fastest emulator. A custom dynamic binary translator that JIT-compiles
SLOW-32 code to x86-64 (or AArch64) native code. Features include:

- **Superblock compilation**: Traces across basic block boundaries
- **Register allocation**: Maps guest registers to host registers
- **Constant propagation / folding**: Eliminates redundant computation
- **Bounds check elimination**: Removes redundant memory access checks
- **Direct block chaining**: Patches jumps between translated blocks
- **Function tier** (the default since 2026-12-23): a second thread translates
  whole functions as they turn hot, each keeping its registers across blocks
  and calls ([plans/dbt-function-tier.md](plans/dbt-function-tier.md)).
  `S32_FTIER=off` turns it off, and `S32_FTIER=jit:5` translates in the
  program's own thread, the same way every time, for looking for a fault.  It
  stays off with `-I`, the paranoid modes, stages below 4, and the options that
  report on blocks (`-p`, `-d`, `-D`, `-E`, `-X`, `-Q`, `-t`), and for a
  program that throws C++ exceptions or switches stacks
- **Intrinsic hooking**: Recognizes memcpy, memset, memmove, strlen, memswap,
  memcmp and memchr plus math functions (via symbol table lookup) and replaces
  them with native host calls; a math stub sets the guest's errno by the C
  library's rule (tools/dbt/ISSUES.md, DBT-32).  `-I` turns all of it off

It is faster than QEMU TCG (about 5× on `benchmark_core`,
[benchmarks.md](benchmarks.md)) because it converts **larger**
sections and does not try to be interruptible. Control returns to
the host at YIELD, HALT, DEBUG, or a fault. A timer is a DPC queued
at the next service point, never a vector into translated code
([plans/dpc.md](plans/dpc.md), [plans/hosting.md](plans/hosting.md)).
QEMU TCG keeps blocks small so a guest IRQ can be delivered;
SLOW-32 has no guest IRQ, and the DBT does not apologize for that.

Architecture support:

| Host Arch | Status | Notes |
|-----------|--------|-------|
| x86-64 | Solid | Full feature set, well-tested |
| AArch64 | Solid | Two wrong-code bugs (shifted-EOR fold, superblock back-edge) found by the differential harness and fixed Jul 2026 |

- **Build**: `make dbt` (gcc, auto-detects host architecture)
- **Run**: `./tools/dbt/slow32-dbt program.s32x`
- **Performance**: roughly 2.3 host instructions per guest instruction. BIPS is
  strongly host-dependent, so quote it *with the machine*:

  | Host | benchmark_core @100M | Measured |
  |------|---------------:|----------|
  | Apple M5 Max | **8.26 BIPS** | 2026-08-23 (post dead-RAS removal; select fusion dormant pending idiom-canon fix, engine-room.md) |
  | Apple M5 Max | 7.50 BIPS | 2026-07-16 |
  | Xeon 8259CL (EC2 m5.xlarge, virtualized) | **4.07 BIPS** | 2026-07-18 |

  Same-day cross-reference (2026-08-23, same M5, medians of 5): the
  rv32 sibling (`~/riscv/dbt/rv32-run`) measures 8.72 BIPS on its
  benchmark_core @100M. July recorded that gap as 21% "cause unknown
  and unprofiled"; the engine-room leg-1 profile closed it to 6%
  per-guest-instruction and attributed the wall-clock remainder to
  guest codegen (+14% instructions from our LLVM backend vs GCC-rv32
  on identical kernels), not translation quality.

  Retired claims, for the record: **"~9.5 BIPS (x86-64)"** entered this file
  2026-07-02 (`c060f9c8`, the P2 doc-reconcile) with no in-repo measurement
  behind it. Its source is a Stage-5 profiling note — *"0.03s, ~9.5 BIPS"* —
  i.e. the checked-in 285M-instruction sprint (21% JIT warm-up) timed once on
  an unrecorded host. It does not reproduce on an actual Xeon (4.07, above).
  "~6 BIPS (Apple Silicon)" was likewise undated/unattributed. `TODO.md`'s
  3.5/4.6 BIPS are the same sprint arithmetic on another unstated config.
  **A BIPS figure without a machine, a build size, and a date is not a
  measurement — it's a rumor with units.**
  Best candidate for the unrecorded host, per author recollection (2026-07-18):
  a since-decommissioned Athlon x86-64, now in storage — *"it would have landed
  between the Xeon and the MacBook Pro. I think."* Untestable; recorded as a
  candidate, not a fact.

  **Do not read the x86-64 / AArch64 spread as attributing anything.** The two
  rows are different machines (Xeon vs Apple) running different translators, so
  the spread confounds hardware with translator and isolates neither. An earlier
  revision of this note blamed `translate_a64.c` for lacking `translate.c`'s
  loop pre-warm — **retracted**: the two translators use different register-cache
  designs, and each keeps loop bodies free of cold loads. `translate.c` is a
  lazy, demand-driven LRU, and the pre-warm exists to compensate for that
  laziness; `translate_a64.c` is a static prescan allocator that loads all eight
  slots once in the block prologue and takes back-edges as a bare `b.cond` — no
  flush, no reload (see the comment at `translate_a64.c:1304`). Neither owes the
  other's debts. The one clean same-host comparison available: on an M5 Max,
  `~/riscv`'s AArch64 DBT runs identical kernels 21% faster per guest
  instruction than this one (9.10 vs 7.50 BIPS) — cause unattributed,
  unprofiled. See `tools/dbt/ISSUES.md`.

  M5 Max figure: `examples/benchmark_core.c` rebuilt at `BENCH_ITERS=100000000u`,
  2,850,025,393 instructions in 0.380 s (median of 5). **Do not use the checked-in
  `benchmark_core.s32x` for cross-project comparisons** — it is built at
  `BENCH_ITERS=10000000u` (285 M instructions), and at that size 21% of the runtime
  is JIT warm-up (`slow32-dbt -p`: translate 0.010 s of a 0.047 s run). `~/riscv`'s
  copy of the same source defaults to 100M, i.e. 10x larger; comparing the two
  checked-in binaries compares a sprint to a marathon. Rebuild both at the same
  `BENCH_ITERS` on the same host. Like-for-like on the M5 Max, `~/riscv`'s `rv32-run`
  does 2,493,751,040 instructions in 0.274 s (9.10 BIPS) — 39% faster in wall time,
  on 12.5% fewer instructions for identical kernels. **That gap is not attributed.**
  Three variables are uncontrolled: the compilers differ (gcc vs this tree's LLVM
  backend), the programs differ slightly (slow-32 links a libc for `printf`, 97
  blocks translated vs 36), and the register-cache designs differ (adaptive LRU with
  warm-entry on riscv-a64 vs static prescan + eager prologue here — see above; both
  keep loops free of cold loads, neither is "incomplete"). The measurement was taken
  on a64. **The x86-64 run happened (2026-07-18, Cascade Lake Xeon), and it
  localizes the translator gap:** dbase reports came in at slow32-dbt 212.0 s vs
  rv32-run 177.7 s — ratio **1.19**, against the M5 Max's 1.38. Dividing out the
  instruction-count component (~1.14, travels with the binaries) leaves the
  per-guest-instruction translator ratio at **~1.04 on x64 vs ~1.21 on a64** —
  i.e. the two x64 backends are near parity and the "21%" is a fact about the
  two **a64** backends specifically. What survives on every host is the
  count component (compiler + fused branches, still not separable from each
  other). Caveats: both guests were rebuilt on the Xeon (updated riscv runtime;
  container LLVM for slow-32), and the count-ratio proxy comes from
  benchmark_core, not dbase. The twelve reports were byte-identical again.
  Profiling the two emitted a64 hot loops remains the open (optional) step.

  Real-workload replication (2026-07-17): the MAJESTY dBASE report suite — a
  54,481-record merge join, indexing, running balances, twelve reports — run
  end-to-end under both DBTs on the same M5 Max: slow32-dbt 55.5 s wall vs
  rv32-run 40.3 s. **Ratio 1.378 vs benchmark_core's 1.387** — two unrelated
  workloads agreeing within a point. All twelve report files byte-identical
  across the two guests. Same attribution caveats as above; the ratio is
  robust, the cause is still unassigned — but see above: the x86-64 rerun
  localizes the translator share to the a64 backends, and the rest is the
  compilers'.

  Separate flag from the same run: this Xeon executed the identical workload
  **~4x slower than the M5 Max** (177.7 s vs 40.3 s on rv; 212.0 vs 55.5 on
  s32) — while this file credits x86-64 with the DBT's best BIPS (~9.5).
  Both can be true (tight register loops are what a high-clock Xeon does
  best; a branchy indexed database is what Apple Silicon does best), but
  "both can be true" is exactly the 2-07 shape. benchmark_core on that Xeon
  at BENCH_ITERS=100M is the five-minute check. **Now done (2026-07-18), and it flipped the story.** On the same Xeon, same
  day: dbase has rv32-run ahead by 16% wall, but benchmark_core @100M has
  **slow32-dbt ahead by 14%** (0.70 s vs 0.81 s median-of-7; 4.07 vs 3.11
  BIPS; per-guest-instruction, slow32-dbt-x64 is ~31% faster on the kernels).
  So the per-instruction translator comparison is not a constant even per
  host — it is a function of (host, workload): rv +21% on M5 kernels,
  s32 +31% on Xeon kernels, near-parity on Xeon dbase. rv32-run's published
  "6.2 BIPS on a modern x86-64 host" also does not reproduce here (3.11) —
  the same rumor-with-units disease on the other side. Count-convention
  footnote: rv32-run's interpreter reports 2,518,751,041 for this build while
  its DBT stat reports 2,493,751,040 — Δ = 25,000,001 = mem_iters+1, i.e. one
  fused instruction per mem-loop iteration counted differently (~1%).
- **Verification**: `--paranoid` lockstep shadow interpreter (verifies the
  register cache and in-block loops); `regression/run-differential.sh` diffs
  all engines on the full regression corpus

See `docs/dbt/` for design documents and stage specifications.

## Docker Containers

The images form a chain (`Dockerfile.emulator` -> `Dockerfile.base` -> the
rest), published for amd64 and arm64 as `hurriedreformist/slow32:<variant>`:

- **slow32:emulator** — the four engines (slow32, slow32-fast, slow32-dbt,
  qemu-system-slow32) and `s32run`; no compilers
- **slow32:base** — + assembler, linker, archiver, dump/disassembler and the
  runtime archives and headers
- **slow32:toolchain** — + LLVM/clang, libc++, the `s32c++` driver and flang
- **slow32:cobol**, **slow32:fortran**, **slow32:pascal**, **slow32:forth**,
  **slow32:basic**, **slow32:kit** — the COBOL 85, Fortran 77, Free Pascal,
  Forth and BASIC compilers, and the self-hosted kit (CLAUDE.md lists them all)

```bash
# Run a program with the emulator container
./scripts/run-in-docker.sh program.s32x              # Default emulator
./scripts/run-in-docker.sh --fast program.s32x        # slow32-fast
./scripts/run-in-docker.sh --qemu program.s32x        # QEMU TCG
```

## A clock the test owns (`S32_CLOCK=step`)

All four engines (the three C ones through `mmio_ring.c`, and
`qemu-system-slow32` in its own `mmio.c`) read `S32_CLOCK=step`. The
guest's time then stops being the host's: it starts at a fixed instant
(`S32_CLOCK_EPOCH`, seconds since the POSIX epoch, default 2000-01-01),
moves 1 ms (`S32_CLOCK_STEP`, nanoseconds) at every service point, and
jumps rather than waits: `SLEEP` returns at once with its interval
passed, and a `POLL` or `FDPOLL` that finds nothing ready moves the
clock to the next deadline or by its timeout. Every engine reaches the
same service points in the same order, so a program that mixes input
with time (a frame loop, a timeout, a scheduler) prints the same bytes
on each, and its sleeps cost nothing. Input should come from files
(`S32_STDIN_PREFIX`, `S32_TUBE_KEYS`, a redirected stdin): live input
is not ordered against virtual time. The exact rules are SPEC §8.16;
the reasons are `docs/plans/input-queue.md`; the test is
`regression/tests/feature-clock-step`, which a regression test opts
into with `S32_CLOCK=step` in its `env.txt`.

## Putting a file in front of stdin (`S32_STDIN_PREFIX`)

The engines built in this tree (`slow32`, `slow32-fast`, `slow32-dbt`;
all C, sharing `tools/emulator/mmio_ring.c`) read
`S32_STDIN_PREFIX=FILE`: the guest's reads of fd 0 are served from FILE
first, then from the real stdin. It exists for interactive sessions that
need a prelude, such as the Forth kernel: with the prefix the emulator is
the only process on the terminal, so BYE or Ctrl-D ends the session cleanly.
`cat prelude - | emu` had a second reader holding the terminal after the
guest exited. `qemu-system-slow32` has its own MMIO implementation and does
not read the variable.
