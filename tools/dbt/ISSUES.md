# SLOW-32 DBT Emulator — Issues & Recommendations

This document tracks bugs, architectural limitations, and opportunities for improvement in the SLOW-32 Dynamic Binary Translator (`slow32-dbt`).

## Critical Bugs & Safety Issues

### 1. Out-of-Bounds Register Access for `f64` (Resolved)
The DBT's `load_f64_pair`/`store_f64_pair` and `load_u64_pair`/`store_u64_pair` helper functions access `regs[r]` and `regs[r+1]`.

- **Status**: Fixed in `64bb59b`. All register-pair access paths in `dbt_fp_helper` (including `FNEG.D`, `FABS.D`, and all 64-bit integer conversions) now use validated helper functions that check if the register index is even and < 31.

### 2. Unchecked Memory Allocations
Host-side allocations in `dbt_cpu_init`, `dbt_init_mmio`, and `translate_block` are often unchecked or only partially checked.

- **Problem**: `malloc`, `calloc`, and `mmap` failures can lead to null pointer dereferences or undefined behavior.
- **Recommendation**: Audit all allocation sites and ensure robust error handling (e.g., `exit(1)` or clean shutdown).

### 3. `dbt_write_callback` Bounds Check Overflow Risk
The check `if (size > cpu->mem_size || addr > cpu->mem_size - size)` protects against basic overflow.

- **Problem**: While correct, it's called for every section load. A large `size` close to `UINT32_MAX` could theoretically wrap in the subtraction if not careful (though `addr > ...` usually handles it).
- **Recommendation**: Use `addr + size < addr` or cast to `uint64_t` for robust overflow detection.

### 4. `yield_spin_count` False Positives
The `dbt_handle_yield` function detects a spin loop if `req_head` and `req_tail` don't change for 3 consecutive yields.

- **Problem**: Legitimate polling loops (e.g., waiting for console input or a timer) might yield frequently without new requests, triggering the "spin detected" warning incorrectly.
- **Recommendation**: Increase the threshold or only warn if `total_requests` hasn't changed over a longer period.

### 5. `lookup_table` Indexing Risk
The generated code masks the PC hash with `lookup_mask`.

- **Problem**: If `lookup_mask` is not a power of 2 minus 1, the masking logic fails. `block_cache_init` ensures power-of-2 size, but defensive programming would assert this relationship.
- **Recommendation**: Add a runtime assertion that `(size & (size - 1)) == 0`.

---

## Architectural Limitations & Performance

### 6. Single-Page `mmap` for Code Buffer
`dbt_cpu_init` allocates a fixed `STAGE1_CODE_BUFFER_SIZE` (64KB).

- **Problem**: For large programs or long-running sessions with many unique code paths, this buffer will fill up. There is no logic to flush the cache or grow the buffer.
- **Recommendation**: Implement a code buffer management strategy (e.g., ring buffer, flush-on-full, or `mremap` growth).
- **Status (2026-10-29)**: Resolved.  `CODE_BUFFER_SIZE` is 32MB
  (`block_cache.h`), flushed when full (`cache_flush`, `cache_needs_flush`
  in `block_cache.c`).

### 7. Global `mmio_state` Limits Concurrency
`mmio_state` is a static global variable in `dbt.c`.

- **Problem**: This prevents running multiple DBT instances in the same process (e.g., for testing or threaded simulation).
- **Recommendation**: Move `mmio_state` into `dbt_cpu_state_t`.

### 8. `rdtsc` Portability
The profiling code uses inline assembly `rdtsc`, which is x86-specific.

- **Problem**: The DBT won't compile on ARM64 (e.g., Apple Silicon) or other hosts.
- **Recommendation**: Use `clock_gettime` or compiler intrinsics for portable high-resolution timing.
- **Status (2026-10-29)**: Resolved.  On aarch64 `rdtsc()` reads
  `cntvct_el0` (`dbt.c`); the DBT builds and runs on Apple Silicon.

---

## Quality of Life

### 9. Hardcoded Guest Memory Size
`GUEST_MEM_SIZE` is fixed at 256MB.

- **Problem**: This limits the simulation of smaller or larger systems and wastes host memory for small programs.
- **Recommendation**: Allow configuration via command-line flags, similar to the linker's `--mem-size`.

### 10. `math_intercepts` Table Maintenance
The table manually maps string names to host function pointers.

- **Problem**: Adding new intrinsics requires manual updates to this table, `slow32-tcg.c`, and potentially other places.
- **Recommendation**: Centralize intrinsic definitions in a shared header or generate them from a macro list.

---

## Latent Correctness Bug (from RV32IM sister project)

### 11. Self-Loop Back-Edge Register Mapping Corruption

**Severity**: Data corruption — silently produces wrong results.

**File**: `stage5_codegen.c`, function `cg_emit_self_loop_branch()` (line 204).

**Summary**: The self-loop optimization emits a back-edge that jumps directly to the loop body, bypassing the prologue register reload. It builds a "shuffle plan" to move registers to their expected entry slots. The bail-out guard at line 277 (`if (shuffle_count > 6) return false`) only checks shuffle **operations**, not total **distinct guest registers** used in the loop body. When a loop uses more guest registers than `STAGE5_RA_HOST_SLOTS` (8), the register allocator spills and repurposes slots during the block. The shuffle plan accounts for the final slot state but may not correctly handle all the intermediate slot reuse that occurred — particularly when a guest register was evicted mid-block, its slot reused for another guest register, and the shuffle plan must now reconstruct the original entry mapping from a state that has diverged in ways the slot-tracking can't fully represent.

**Trigger pattern**: GCC `-O2` struct copy loops. A 260-byte struct copy (e.g., dBASE's `value_t`: 4-byte type + 256-byte union) gets unrolled into a loop copying 24 bytes/iteration with 6 LW + 6 SW, using 9 distinct guest registers:

- 6 data temporaries (t3, t1, a7, a6, a0, a1)
- 2 pointer registers (source, dest)
- 1 end-of-range marker

With only 8 host register slots, the 9th register forces an eviction. The loop appears to work but silently truncates the copy.

**Observed symptom**: Large struct copies corrupted when compiled at `-O2`. The identical binary runs correctly in the interpreter. Compiling at `-Os` (which calls `memcpy` instead of inlining the loop) works around it.

**How this was found and fixed in the sister project**: The RV32IM DBT at `~/riscv/` had an equivalent bug in its simpler LRU register cache. The self-loop pre-scan collected source registers used in the loop body. When the count exceeded `RC_NUM_SLOTS` (8), LRU evictions during translation reshuffled the guest-to-host mapping. The back-edge jumped to `warm_entry` expecting the original mapping, but host registers now held wrong guest values.

**The RV32IM fix** (commit `a5ab60e` in `~/riscv/`): After the self-loop pre-scan, count distinct source registers. If `nused > RC_NUM_SLOTS`, disable the self-loop optimization entirely and fall back to normal flush-and-exit at the back-edge. The relevant code is in `~/riscv/dbt/dbt.c` around line 1092:

```c
if (self_loop) {
    int nused = 0;
    for (int r = 1; r < 32; r++)
        if (used[r]) nused++;
    if (past_first_branch || nused > RC_NUM_SLOTS)
        self_loop = 0;
}
```

**Recommended fix for SLOW-32**: The SLOW-32 codegen is SSA-based and more sophisticated than the RV32IM LRU cache, so the fix needs to be adapted. In `cg_emit_self_loop_branch()`, before or alongside the `shuffle_count > 6` check, count the total distinct guest registers that appear in `entry_gpr_for_slot[]` plus any guest registers that were allocated to slots during the block but are NOT in the entry mapping. If that total exceeds `STAGE5_RA_HOST_SLOTS`, return false (bail out to normal two-exit translation). The existing shuffle plan handles slot-to-slot moves and memory reloads, but it may not correctly reconstruct the entry state when heavy slot reuse has occurred.

**Reproduction**: Compile a C program with a 260-byte struct returned by value, with chained `identity(identity(make_str(buf)))` calls, at `-O2`. The test program `~/riscv/examples/test_struct_copy.c` demonstrates the pattern and can be adapted for SLOW-32's toolchain.

**Status (2026-07-09): INVESTIGATED — does not reproduce; directed coverage added.**
The referenced `stage5_codegen.c` self-loop shuffle plan no longer exists (dead
Stage 5 emitter removed in `dfb65921`). The equivalent machinery in the live
translators was audited and stress-tested:

- **AArch64** (`translate_a64.c`): immune by construction — register slots are
  assigned once by prescan and never reassigned mid-block, so the back-edge
  mapping cannot drift (`flush_cached_host_regs`, the only evictor, has no
  callers).
- **x86-64** (`translate.c`): the LRU cache *can* evict mid-block, but the
  back-edge emission compares against `backedge_snapshot` and, when unstable,
  does a full flush + reload from memory rather than a shuffle plan. Verified
  empirically: the 9-11-distinct-register unrolled copy loops in
  `regression/tests/bug-dbt-backedge-regpressure/` drive the UNSTABLE
  reconciliation path (confirmed via instrumentation) and produce correct
  results on both the stable and unstable paths, across the full flag matrix,
  on both host ISAs.

---

## 12. Prescan-Invisible Back-Edge → Pending-Write Corruption (FIXED 2026-07-09)

**Severity**: silent register corruption / crash. Found because
`cpp-exception-basic` memory-faulted in the DWARF CFI interpreter under the
default Stage 4 config on AArch64 (`scripts/diff-test.sh` caught it; Stage
1/2/3, `-R`, and `-S` all masked it).

**Bug chain** (AArch64): `execute_cfa_instructions` writes `r13 = r8 + 8` where
r13 is uncached, so the value rides in scratch W0 as a *pending write*. It is
lazily flushed (`str w0 → regs[13]`) inside the emitted code for the loop head
0xD954 — *after* `pc_map` recorded that PC's host offset. The loop's backward
branch lives beyond a `jal` that the prescan stops at, but superblock jump-over
inlining translates past the `jal` and reaches it; the in-block back-edge
optimization found 0xD954 in `pc_map` and emitted a direct branch to it. Every
loop iteration then re-executed the pending-write flush with whatever the loop
tail left in W0 (a ULEB byte), silently corrupting r13.

**Invariant**: a direct back-edge may only target a PC that was *known* to be a
back-edge target when it was translated (`is_backedge_target()`), because only
then were pending write/cond flushed and const-prop/bounds-elim reset *before*
the `pc_map` offset was recorded. A back-edge the prescan cannot see (its
branch lies beyond a JAL that jump-over inlining skips) violates this.

**Fix**: gate the in-block back-edge on `is_backedge_target(ctx, taken_pc)` in
both `translate_a64.c` and `translate.c`; on x86-64 additionally tag
`backedge_snapshot` with the guest PC it was captured at and require it to
match `taken_pc` (a block with two loop heads could otherwise reconcile
against the wrong snapshot). Unknown back-edges fall back to a normal chained
block exit — correct, and benchmark_core shows no measurable cost (its loop
heads are prescan-visible).

**Regression coverage**: test 5 of
`regression/tests/bug-dbt-backedge-regpressure/` reproduces the exact shape
(pre-fix: hangs/corrupts r24; post-fix: passes), alongside `cpp-exception-basic`
in the differential suite.

## 13. Select-Fusion In-Place setcc → Wrong Condition (FIXED 2026-08-24)

**Severity**: silent wrong answers on BOTH back ends, default config. Found by
`--paranoid-lite` on `lua/tests/control.lua`, where `repeat n = n * 2 until n
> 100` printed `2` instead of `128` (one iteration instead of seven). The a64
fusion shipped in `8621ab66`, the x64 one in `3d988e84`; the bug is in the
shared recognizer logic, so both carried it.

**Bug**: `select_idiom_scan()` recognizes LLVM's branchless select

```
C  = setcc a, b
M  = sub r0, C
t2 = xor T, F
u  = and t2, M
rd = xor F, u          ; = C ? T : F
```

and replaces the final XOR with `CMP a,b` + `CSEL`/`CMOV`. That re-materialized
compare reads `a` and `b` at the *fusion point*, so both must still hold their
original values there. The recognizer checked that with `defined_between()`,
which scans defs strictly **after** the setcc — and therefore cannot see the
setcc clobbering its own compare operand:

```
addi r3, r0, 255
sgtu r3, r1, r3        # in place: r3 is now the boolean, not 255
...
xor  r17, r1, r4       # fused CMP r1, r3 compares against 0/1
```

lparser.c's `luaK_...` register-limit check does exactly this, so the fused
condition became `r1 >u 1` — nearly always true — and the select returned the
wrong arm. The same blind spot was already known and handled one level down
(the in-place inner XOR is explicitly rejected); the setcc case was missed.

**Fix**: reject the fusion when the setcc's destination aliases either compare
operand (`if (c == a || c == b) continue;`) in both `translate_a64.c` and
`translate.c`. The leaf is often rematerializable from its def *before* the
setcc (x64 already has `select_operand_route()` for the analogous
after-the-setcc case) — a future win, not needed for correctness. Cost is one
fusion on the whole lua workload (2 → 1); benchmark_core is unchanged.

**Why the flag matrix missed it**: the fusion is not gated by stage or by
`-R`/`-S`, so `-1`, `-2`, `-3`, `-R`, and `-S` all reproduced it identically.
`S32_DBT_NO_SELECT_FUSE=1` is the knob that isolates it — add it to the triage
matrix.

**Regression coverage**: `regression/tests/bug-dbt-select-fuse-inplace-setcc/`
(in-place `sgtu` with the condition false, in-place `slt` on the first
operand, plus a non-in-place control). Pre-fix both back ends print `F1`;
post-fix both print `OK`.

## 14. x86-64 Stage-4 RTRIM$ Truncation (FIXED 2026-08-25)

**Severity**: silent wrong answer, x86-64 back end only, default config.

`sbasic/tests/stringfuncs` printed `[hello  ]` instead of `[hello]` for
`RTRIM$("hello   ")` — two trailing spaces survived. AArch64 was correct
(45/45), as was the reference interpreter; only `translate.c` at full Stage 4
was wrong. Only the default (reg cache + superblocks together) failed: `-1`,
`-2`, `-3`, `-R` and `-S` each produced the correct `[hello]`, and neither
`S32_DBT_NO_SELECT_FUSE=1` nor `SLOW32_DBT_NO_CHAIN=1` helped.

**Root cause**: `reg_alloc_prescan()` inlines forward `jal r0, target` while
scanning a block (to match what the translator does), advancing `pc` to the
jump target but the `decoded[]` index by only one. From that point on `pc` and
the index are no longer in lockstep. When the prescan later found an in-block
back-edge it located the loop head arithmetically:

```c
uint32_t target_idx = (target - start_pc) / 4;   // wrong after a JAL inline
```

which overshoots by exactly the number of instructions the JAL skipped. In the
failing block (guest `0x71CC`, `jal 0x71D0 -> 0x71E4`, 4 skipped) the loop head
`0x71E8` sits at index 3 but the formula yields 7, equal to `inst_count`, so
the "registers written in the loop body" scan covered only the back-edge branch
itself — which has no `rd`. `loop_written_regs` therefore came back **0**.

That matters because a deferred side exit captures its dirty-register snapshot
at translation time. The `bne r8, r4, 0x7208` exit at `0x71F0` is translated
*before* the `addi r3, r3, -1` at `0x71F4` exists, so r3 is clean in its
snapshot; correctness depends entirely on the back-edge handler promoting
`loop_written_regs` to dirty (translate.c, "Mark registers written in the loop
as dirty in all deferred exit snapshots"). With `loop_written_regs == 0` the
promotion never fired, and the emitted exit flushed only r8:

```asm
b6:  mov  DWORD PTR [rbp+0x20],r12d   ; r8 flushed
ba:  mov  DWORD PTR [rbp+0x80],0x7208 ; pc
c4:  jmp  <shared exit>               ; esi (r3) never written back
```

The guest then read the pre-loop `len` from memory. The observed r12/r3 deltas
were the *consequence* seen at `malloc`, not the cause: paranoid-lite's first
**soft** mismatch (`SLOW32_LITE_TRACE_SOFT=1`) was three blocks earlier at
`0x000071CC`, which is where the trim loop lives.

**Fix**: locate the back-edge target's index by pc lookup over `inst_pcs[]`
instead of the linear formula.

**Why a64 was unaffected**: `translate_a64.c`'s prescan ends the block at
`OP_JAL` rather than inlining it, so its indices stay in lockstep and the same
formula is correct there. A comment now records that invariant — if JAL
inlining is ever added to the a64 prescan, it must become a pc lookup too.

**Verification**: sbasic 45/45 on x86-64 (was 44/45) and 45/45 on a64;
regression and cross-engine differential green; `--paranoid-lite` clean over
stringfuncs on both back ends; `benchmark_core` checksum `0x8d70b2b` exact on
both; both builds warning-free.

**No directed regression test.** One was attempted and dropped rather than
shipped. A synthetic block reproducing the full pattern — profile-gated
superblock extension, an inlined forward JAL whose gap is wide enough to
overshoot past the loop's write, a genuine out-of-block deferred side exit, and
the written register arriving clean as a parameter — reaches an *identical*
`flushsnap` trace (`slot r3 dirty=0 -> skip`, `lwr=0x0`) and still computes the
right answer, so at least one further ingredient (probably which host register
r3 occupies, and whether the back-edge cache-stability reconciliation happens to
flush it) was not isolated. A test that passes both pre- and post-fix is worse
than none. Real coverage is `sbasic/tests/stringfuncs` run under the x86-64
DBT, which does discriminate.

### [RETRACTED, then reopened as a question] a64 vs x64 loop handling — and an unexplained 21%

**Original claim (2026-07-16, stood for about an hour):** `translate_a64.c` is missing
the loop pre-warm that `translate.c` has (16 sites of `loop_regs`; zero on a64), and this
likely explains the ~9.5 (x86-64) vs ~6-7.5 (Apple Silicon) spread.

**Retraction, same day:** the a64 translator doesn't need the pre-warm. The two files use
different register-cache designs:

- `translate.c` (x86-64): **lazy demand-driven LRU.** Registers load at first use, so a
  loop body contains loads — the pre-warm exists to hoist them out (evict non-loop regs
  at the loop head, load loop regs, record the pc_map offset after the loads so the
  back-edge skips them; plus `backedge_snapshot` stability machinery).
- `translate_a64.c` (AArch64): **static prescan allocation, never evicts mid-block**
  (comment at :1304). All eight slots load **once in the block prologue**
  (`reg_alloc_emit_prologue`); the back-edge is a **bare `b.cond`/`cbz`** to the loop
  head, no flush, no reload — stability *"guaranteed by AArch64's static prescan-based
  allocation."*

Both designs keep loop bodies free of cold loads. **Do not port the x64 pre-warm to
a64 — it has no target.** And do not read the cross-host BIPS spread as attributing
anything: Xeon vs Apple is different machines *and* different translators.

**What remains open, and is real:** on the same host (Apple M5 Max, 2026-07-16), on
identical kernels (`benchmark_core.c` at `BENCH_ITERS=100000000u`), `~/riscv`'s AArch64
DBT does 9.10 BIPS where this one does 7.50 — **21% faster per guest instruction, cause
unknown.** Candidate differences, none verified: adaptive LRU + warm-entry vs static
top-8 (matters only if a hot loop's working set isn't the block's top-8); instruction
selection quality; superblock policy; guest instruction mix (RISC-V's fused
compare-and-branch does more work per instruction, which makes per-instruction BIPS an
awkward metric across guest ISAs). **Next step is not borrowing features — it's
profiling: dump both emitted hot loops for the same kernel and count host instructions
per iteration.** Also note the a64 static design's known theoretical weakness (working
set beyond top-8 block-wide goes to memory on every access) has not been shown to fire
on any real workload.

**Update 2026-07-18 — the x86-64 run happened, and it shrinks this question.** dbase
reports on a Cascade Lake Xeon: slow32-dbt 212.0 s vs rv32-run 177.7 s = 1.19, against
the M5 Max's 1.38. Divide out the instruction-count component (~1.14, travels with the
binaries) and the per-guest-instruction translator ratio is **~1.04 on x64 vs ~1.21 on
a64**. So: the two x64 backends are near parity; the unexplained gap is specifically
between the two **a64** backends (this tree's static-prescan design vs riscv's
LRU+warm_entry — or Apple-microarch interaction with chained exits, or superblock
policy; still unattributed). Even a full a64 catch-up would leave dbase-on-Mac at ~48 s
vs riscv's 40 s, because the count component (compiler + fused branches) survives on
every host. Remaining open step, optional: disassemble both a64 hot loops for the same
kernel and count host instructions per iteration. Caveats: guests rebuilt on the Xeon;
count-ratio proxy is benchmark_core's, not dbase's.

**Update 2026-07-18, later — benchmark_core on the same Xeon flips the ordering.**
slow32-dbt 0.70 s vs rv32-run 0.81 s (median of 7; 4.07 vs 3.11 BIPS; both rebuilt at
100M, checksum 0x27dcb1c8). Same box, same day, dbase had rv ahead by 16%. So the
translator comparison is a function of (host, workload) — rv +21%/instruction on M5
kernels, s32 +31%/instruction on Xeon kernels, ~parity on Xeon dbase — and no constant
"faster translator" exists to go looking for. The a64 hot-loop diff remains the one
bounded, optional question. Provenance of the old "~9.5 BIPS (x86-64)": a Stage-5
profiling note ("0.03s, ~9.5 BIPS") — the 285M sprint on an unrecorded host — laundered
into EMULATORS.md by the 2026-07-02 doc-reconcile. Retired there with a full note.

## 15. x86-64 Branch-Against-Zero Compared Backwards (FIXED 2026-09-01)

**Severity**: silent wrong answer, x86-64 back end only, every config
(`-1`/`-C`/`-P` all reproduced). Invisible to the whole regression suite.

The self-hosted kit's `printf`/`sprintf`/`snprintf` produced literal text with
every conversion dropped — `"R=%d-%s"` with `(7, "ok")` printed `R=-`. The
reference interpreter and `slow32-fast` on the *same host* were correct, and so
was the AArch64 translator on the same binary, so this was `translate.c` alone.

**Root cause**: `translate_branch_common()` special-cased a zero operand to
`TEST` instead of `CMP`. `Bcc rs1, rs2` needs the flags of `rs1 - rs2`:

- `rs2 == 0` → `TEST h1,h1` is exact (`CMP rs1,0` also leaves CF=OF=0).
- `rs1 == 0` → the code emitted `TEST h2,h2`, which is the flags of
  `rs2 - 0` — the **reversed** comparison.

ZF is symmetric, so BEQ/BNE survived it; SF/OF/CF are not, so BLT/BGE/BLTU/BGEU
came out **inverted**. The failing block was two instructions:

```
0x2f00: addi r13, r1, 0
0x2f04: bge  zero, r11, 0x2ff8   ; r11 = 1, so 0 >= 1 is FALSE
```

`--paranoid-lite` pinned it precisely: every register matched, only PC diverged
(shadow `0x2f08`, DBT `0x2ff8`). Fix: materialize the zero and compare in the
correct direction (`XOR EAX,EAX; CMP EAX,h2`). Cache slots never alias RAX/RCX,
so RAX is safe scratch. `translate_a64.c` already did exactly this
(`emit_cmp_w32_w32(e, WZR, s)`, "flags must reflect (0 - rs2)"), which is why
AArch64 was unaffected. The `bne_compact`/`beq_compact` copies of the same
pattern are ZF-only and stay as they are.

**Why nothing caught it**: the differential harness runs only *clang*-built
binaries, and clang never emits `bge zero, rX` — it uses the other operand
order. The stage08 self-hosted compiler does emit it. The suite passed 82/82 on
this host both before and after the fix. **The coverage gap is the real
finding: kit-built binaries were never differentially tested.**

**Cost**: one extra `XOR` only on the `rs1 == 0` path. `benchmark_core`
unchanged at 0.07 s, checksum 0x8d70b2b.

## 16. AArch64 Code-Buffer Overflow Unguarded (FIXED 2026-09-08)

**Symptom**: the stage08-built SQLite shell (`sqlite/build-stage08.sh`,
1.9MB of guest code) died with SIGSEGV inside the translator itself --
`emit_patch_rel32` writing a branch patch at a page boundary -- while the
reference emulator, slow32-fast and the same guest under `--paranoid-lite`
all ran it to a clean halt with the right output.

**Cause**: the code buffer was 4MB and the AArch64 `translate_block_cached`
never checked the emitter's `overflow` flag.  Near the end of the buffer a
block's emits are silently dropped (emit32 sets the flag and returns), the
patch writes are unconditional and land past the mapping, and the truncated
block would otherwise have been committed and executed.  `translate.c`
(x86-64) has had both guards -- a headroom flush before translation and a
flush-and-retry on overflow -- since its own overflow work; the a64 port
never received them.  The shell translates to 6.5MB of host code, so it is
simply the first guest big enough to get there; every earlier workload fit.

**Fix**: the two x64 guards, ported verbatim (`cache_needs_flush`, the
`DBT_MAX_BLOCK_HOST_BYTES` headroom flush, and the overflow flush-and-retry
with a bail if a single block cannot fit); `emit_patch_rel32` refuses a site
past the capacity and sets the flag instead of writing.  And the buffer is
32MB (`CODE_BUFFER_SIZE`): at 4MB the shell flushed three times on a
seven-statement script, retranslating its working set each time; mmap
commits lazily, so small guests pay nothing.

**Verification**: shell output identical to the clang build's under the
DBT; `run-differential.sh` 88 agree with the four known qemu-only intrinsic
divergences; `run-kit-differential.sh` all engines agree.  Same lesson as
DBT-15: the clang-built suite never produced a guest this large.

## 17. AArch64 In-Place Branch Patches Were Unbounded (FIXED 2026-09-08)

DBT-16 guarded `emit_patch_rel32` and taught `translate_block_cached` to
flush for headroom and to discard an overflowed block.  It missed that
`translate_a64.c` patches branches in eleven *other* places by writing
straight through `e->buf + off`, and it left the intrinsic path outside
both guards.

**Symptom**: the stage08-built SQLite shell, run with a deliberately small
code buffer, SIGSEGVs in `emit_mem_access_check` -- a translator crash, not
a bad guest.

**Cause**: `emit_inst` stops *writing* once a block overflows but does not
advance `offset`, so `emit_offset()` saturates at `capacity`. A patch
offset recorded there is itself in range while the four-byte write at it is
not, and it lands on the page after the mapping. Separately,
`try_emit_intrinsic_a64` ran before the flush checks, sized its emit
capacity from the unaligned `code_buffer_used` (up to 15 bytes too
generous), and committed without ever testing `overflow`.

**Fix**: every in-place patch goes through `a64_patch_ptr`, which returns a
scratch word and sets `overflow` rather than writing out of bounds; both
flushes run before the intrinsic attempt (the x64 order); the intrinsic
path sizes capacity from the aligned start and declines on overflow, so the
caller falls through to a normal translation; block and code-pointer
allocation retry once after a flush; and `cache_record_exit` drops an
out-of-range exit instead of recording one that chaining would later write
through, warning once rather than per site.

**Verification**: with `CODE_BUFFER_SIZE` cut to 256KB and
`DBT_MAX_BLOCK_HOST_BYTES` to 1KB -- a mutation that makes the buffer tail
genuinely reachable -- the shell went from SIGSEGV to correct output.  At
production sizes it is a no-op: `sqlite3.c` through the stage08 compiler is
44s both before and after, with identical block, chain and flush counts and
byte-identical assembly output; `benchmark_core` 0.03s, checksum 0x8d70b2b.

**Process note**: two intermediate readings during this work looked like a
17x regression and were reported as one. Both were the machine thrashing
under orphaned jobs left by cancelled verification runs, not the code. Kill
the children, not just the shell, and re-measure on an idle box before
believing a performance delta.

### 2026-09-13 review with fresh eyes: where the a64 translator's time goes, kernel by kernel

Measured, not read (Apple M-series, `examples/benchmark_core.c` split into one-kernel
binaries at BENCH_ITERS=300M via the `*_iters = 1u` trick; best of 3-5; `~/riscv`'s
`rv32-run` built from the same source with the header's gcc line). Guest instruction
counts from `slow32-fast`: arith 2.40G, branch 5.25G, mem 0.90G.

| kernel | slow32-dbt | rv32-run | slow32-dbt -U | -S | -U -S | -2 / -3 |
|---|---|---|---|---|---|---|
| arith  | 0.36 s | 0.36 s | 0.36 | | | |
| branch | 0.64 s | 0.47 s | 0.55 | 0.59 | 0.58 | 0.63 / 0.63 |
| mem    | 0.05 s | 0.04 s | 0.04 | | | |

So the "unexplained 21%" above is one kernel: **branch**. Arith is at parity and
dependency-chain bound (8 host insns for 8 guest, `-d` shows the loop as
`add; lsl; eor(shifted); lsr; eor(shifted); add; subs; b.ne` -- the two shifts are
dead temporaries kept alive because the block cannot see the redefinition; 1 of 8).
Mem runs 0.9G guest insns in 53 ms, correct checksum, ~3 cycles an iteration for a
load, a store and two bounds checks: the core swallows it, and `-U` buys nothing there.

**Branch, read from `-d 100` host dumps (objdump in the toolchain container):** the
loop body inside a block is 21 host insns for 17 guest. What costs is leaving the
block, which the kernel does every other iteration (its `r5 += 3 & 7` parity
alternates paths). A transition is: flush 5 cached regs, store the PC, then either a
direct `B` (if the target was already translated when this exit was emitted) or the
compact-table probe -- `mov; add; ldr; mov; cmp; b.ne; ldr x4; br x4` -- and the
target's prologue reloads all its cached regs (7 `ldr`). Two transitions per even
iteration, ~60 host insns against 21 on odd ones.

**The one structural finding:** `emit_exit_chained` (a64) emits a direct `B` only
when the target already exists; otherwise it emits the probe and leaves the *fallback*
`b` after the probe as the patch site. When the target is translated later, the probe
is never upgraded: `-S -d 100` on the branch kernel shows both edges of the
`andi; bne` block still going through the probe and an indirect `br` at the end of a
300M-iteration run. Every edge whose target came second pays ~9 instructions and an
indirect branch per traversal for the life of the process. Upgrading the patch to
overwrite the probe's first instruction with the direct `B` (the pending-patch
machinery and `cache_record_exit` already exist) is the obvious thing; whether the
prologue reload can be skipped on a chained entry with a compatible register set is
the larger design question the riscv sibling's warm-entry answers and this static
prescan design does not.

**Smaller, from the same dumps:** `sub rd, zero, rs` is `mov w0,#0; sub` (2) where
`neg` is 1; `seq/sne` + negate is `cset; mov; sub` (3) where `csetm` is 1 -- both in
the branch loop; a bounds check materialises each limit with `mov+movk` (4 of 9
insns) where a pinned register or a single unsigned range compare would do -- but
measured cost on these kernels is nil, so it is a code-size point only.

**The probe upgrade, done and measured (same day).** `emit_exit_chained` now records
the probe's first instruction as the pending patch site, so a later-translated
target turns the probe into a direct `B` (`-S -d 100` shows it). The measurement
was the lesson: a plain A/B on the full benchmark said the change was 17% SLOWER,
reproducibly, across five guest-side paddings -- and the guest paddings never
moved the host code. `DBT_LAYOUT_PAD` (new, dbt.c) shifts the translated blocks
by N*16 bytes; over eight pads the unpatched build is 0.28 s at pads 0 and 64
and 0.31 everywhere else, the patched one 0.30-0.33 everywhere: **a 64-byte
placement effect of ~10% on the hot loop, and the change itself neutral within
noise.** The `-U`/`-S` "speedups" recorded above were the same placement luck.
Rule, as for cc-x64: time emitted-code changes across pads and compare medians;
one placement is not a measurement. The probe upgrade stays because it is
strictly less code on the path (no probe, no indirect branch) and correct
(checksums, gates), not because the benchmark rewarded it -- the remaining
transition cost is the flush and the prologue reload, which this does not touch.
`DBT_CHAIN_TRACE=1` prints every resolved pending chain (source block, exit,
target, host entry, compact-table entry) and was what showed the hot edges.

**Tooling gaps hit on the way:** `-d`'s "hottest blocks" ranking counts dispatcher
entries, so a chained loop shows 0 executions and a `ret` stub shows as hottest;
`-Q` only samples whole seconds; `-X` prints nothing unless `-d` or `-O` is also
given; the host disassembly shells out to `objdump` and fails on macOS (the raw
`/tmp/slow32-dbt-host-*.bin` files are still written -- feed them to
`objdump -D -b binary -m aarch64` in the `slow32:toolchain` container).

## 18. Self-Hosted dbt-a64 Segfaults on COBOL Programs (FIXED 2026-09-30)

`selfhost/stage08-cross-a64/out/dbt-a64` exited 139 on any COBOL program.
The line that mattered: a C program linked with libc_debug ran, the same
program linked with libc_mmio crashed.  COBOL was only the first MMIO
user anyone ran.

Cause: both cross trees' libcs (`libc_a64/mmio_ring_a64.c`,
`libc_x64/mmio_ring_x64.c`) kept a hand-written mirror of
`mmio_ring_state_t`, "byte-for-byte compatible since dbt allocates
these".  The real struct had since gained the DPC indices, the timer and
posted-read arrays, the guest-memory hooks and `dpc_ring` -- ahead of
`base_addr`, `req_ring` and `data_buffer`.  dbt.c, compiled against the
real header, and the stub, against its copy, disagreed on every later
field; the stub set the ring pointers at the wrong offsets and the first
MMIO request dereferenced garbage.  Fix: the stubs include
`tools/emulator/mmio_ring.h` itself.  No copy to drift.

With the crash gone, what the crash had hidden:
- **Floating point and the intrinsic functions gave 0.**  dbt.c
  intercepts guest libm calls with host functions, and the self-hosted
  build links placeholders (`libc_a64/libc_extra.c`: exp, log, pow, sin
  ... return 0; floor returns x).  Even the real ones there, sqrt and
  fabs, came back wrong: the trampoline passes the double in d0, and a
  function cc-a64 compiled does not read it there.  Under `__S12CC__` (the
  self-hosted compilers' macro) the table is empty and the guest's own
  libm runs.
- **The clock read 1969-1970**, and SQLite's reads failed: the stubs
  answered GETTIME, READ_DIRECT, ACCESS, UNLINK, FTRUNCATE, GETCWD and
  LSTAT with ERR.  Each is now one Linux syscall, as the real ring does.
  `S32_MMIO_TRACE=1` prints each request the stub answers with an error,
  `=2` every request (op, status, offset, length, then the response).
  That is how the gaps showed themselves.

Verified: 60 of the harness's `free/` programs under dbt-a64 in
linux/arm64 (gcc:latest, podman) against the native DBT: 58 identical,
the two ESQL programs not (DBT-19).  C programs using libm, time() and
localtime agree.  Both cross trees pass `make && make test` as the
builder runs them (a64 in the container, x64 on kagura).  dbt-x64 runs
the MMIO programs too (DBT-20 for what it does next).

## 19. SQLite Fails Under the Self-Hosted dbt-a64 (FIXED 2026-09-30)

`cobol/tests/free/esqldesc` and `esqldyn` (EXEC SQL on SQLite): the
first statement fails with "malformed database schema (sqlite_master) -
invalid rootpage", and `PUBLIC.db` stays empty.  The gcc-built DBT in
the same container, and `s32fast-hir` (the interpreter cc-a64 compiles,
with its own MMIO), both run it correctly.  Ruled out, each by a
differential:
- the MMIO responses: the op/status/length sequence matches the real
  ring up to the point where the guest itself takes another path;
- the stat payload, byte for byte;
- floating point, every conversion and comparison;
- the intrinsics and hooks (-I);
- the translation stages (-1 .. -4);
- `--paranoid-skip 17000`: no divergence between translation and
  interpretation (the `fstat` block's divergence is an artifact of
  lockstep over MMIO; the native DBT shows it too);
- the shared instruction decoder: `decode_instruction` compiled by
  cc-a64 and by gcc decodes all 302,344 words of the program alike.
The guest diverges right after the `fstat` of the database file: the
real run goes on to ACCESS, SEEK and a 16-byte header READ; this one
stops.  Since translation and interpretation agree, the wrong value
comes from something both share that is compiled by cc-a64 and was not
covered by the differentials above -- or from guest memory written host
side.  Next: a guest-state checkpoint differential (registers and a
memory hash at each block exit) between the gcc DBT and dbt-a64, from
the `fstat` return on.

Fixed with that differential, done in Stage 1 (`-1`, one block per
dispatcher trip, and it still failed there): after every block, the
block PC, the next PC and a hash of the 32 registers, from the gcc DBT
and from dbt-a64, then the first line that differs. The run is under
200,000 blocks, so every block was traced.

- The first difference was not the bug: an MMIO error response. The
  real service carries the errno in `length` (mmio_fail); both cross
  trees' stubs left it 0, so every failed request reached the guest as
  EIO, here a GETENV of an unset variable (EINVAL). Fixed: the stubs
  record the kernel's errno, EBADF for an unmapped fd, EINVAL otherwise.
- With registers the same, the first control-flow split was in
  sqlite3InitCallback: `sqlite3GetUInt32(rootpage)` returned 0, which
  is "invalid rootpage". Its tail block, `seq r1, r1, r5; bne r1, zero`,
  branched correctly and left r1 (the return value) 0. The fused
  compare-branch skips materializing rd when `dead_temp_skip` says it is
  dead, and dbt-a64 read the flag at index 0 (the `andi`, truly dead)
  instead of 2. `pending_cond.inst_idx` held 2 when stored and when the
  branch began; the local copy lost it. cc-a64 had paired the loads of
  `imm` (+8) and `inst_idx` (+12) into one LDP while `inst_idx`'s value
  was spilled: ra_reg -1 encoded as register 31, `ldp w24, wzr` and
  `str wzr` to the spill slot. `hx_load_pair_safe` never checked that
  both loads had registers (the store twin did). selfhost/stage08-cross-a64
  hir_codegen_a64.h now refuses; cc-x64 has no LDP pairing.

esqldesc and esqldyn match their expected output under dbt-a64 and
dbt-x64. Found on the way, not fixed: the self-hosted libcs' printf
prints `%-2d` literally and shifts every later argument; cc-a64's
`offsetof` refuses a nested member designator (`offsetof(T, a.b)`).

## 20. Floating Point Broken in the Self-Hosted dbt-x64 (FIXED 2026-09-30)

With DBT-18 fixed, dbt-x64 (built by cc-x64, run on kagura, x86-64
Linux) runs MMIO programs, and shows its floating point is wrong: a C
`sqrt(2.0)` prints -2147483648, COBOL `FUNCTION SQRT(2)` prints
+4609047870845170000, and two programs then segfault.  The a64 DBT's
equivalents are right.  The x64 translator's FP path and
`libc_x64/fpu_ops.c` (cc-x64-compiled) are the first suspects; the
equivalent a64 bug was in the math intercepts, which are already off
here.  Nothing in the fleet runs dbt-x64 on FP code; `make test` does not.

Cause: not the translator, the compiler that built it. The DBT's C
helpers, which run the FP instructions the translator does not inline,
were miscompiled by cc-x64: `sqrt` came back as its argument's bits
converted as an integer, `(float)(int64_t)v` moved the bits across
unconverted, and the unsigned conversions (FCVT.D.WU, .S.LU, .D.LU)
took the signed ones. The segfaults were a third defect: cc-x64 pointed
every function pointer in a static initializer at the start of .data,
so hooks.c's table called into data the first time a hook ran
(`printf` of a 64-bit value, `__udivdi3`). `-H` ran on; `S32_HOOKS`
put it on the unsigned divisions.

Most of it was the shared stage08 front end, wrong on SLOW-32 too, and
fixed there with the other defects the search turned up: selfhost
ISSUES-72. fp.s32x (the FP instructions and conversions, printed as
bits) now matches the native run under dbt-x64 with hooks on, and
comp12, floatmf, intrinsics, fnreturn, fnargbad, fnvalues and intr2002
from cobol/tests match slow32-fast.

## 21. memchr Is a Native Routine (2026-10-02)

Not a defect: an addition, recorded here because it is a stub on both
hosts and the next reader of a fault in one will want to know what it
promises.

A line sequential READ in the COBOL runtime finds each record's end with
`memchr` -- 379 guest instructions a record in the reports of majesty's
batch, a sixth of what the largest of them executes.  `memcpy`,
`memset`, `memmove`, `strlen`, `memswap` and `memcmp` were native;
`memchr` was not.  It is now (`emit_native_memchr_stub` in translate.c,
`emit_native_memchr_stub_a64` in translate_a64.c), found by name as the
others are, and like them total: it cannot hand a case back.

What it promises is the guest loop's behaviour, which reads as far as
the first match and no further:

- the search is over what memory there is from `s` -- a count that
  reaches past the end of memory is not a fault when the byte is found
  before it (`memchr(p, 0, SIZE_MAX)` is how a C library spells
  rawmemchr);
- not found, and the count wanted more than memory had: the fault the
  guest's loop would take, a load at the first address past memory;
- `s` itself past memory with a count: that fault, at `s`;
- a count of zero reads nothing, whatever `s` is.

Tests: `regression/tests/stdlib-memchr` prints what every kind of call
returns (so the differential compares each engine's answer with the
reference's loop), and `bug-dbt-intrinsic-bounds-memchr` and
`-memchr-start` take the two faults.  Nine mutants of the arm64 stub,
all caught.  The x86-64 stub was run as dbt-x64 (cc-x64's build) in an
amd64 container under emulation on the arm64 Mac -- the three tests
right, and wrong when the stub was broken on purpose -- but not on
x86-64 hardware; the next builder run is that.  qemu has no such stub
and walks the bytes, but says nothing at a fault, so the two fault
tests join the known qemu-only divergences in `run-differential.sh`.


## 22. The Block-Length Exit Was Never Chained (FIXED 2026-10-03)

A translated block ends at a branch, a jump, a call -- or at
`MAX_BLOCK_INSTS` (96), and that last exit was `emit_exit(EXIT_BLOCK_END)`:
a return to the C dispatcher, which looks the next PC up and jumps to its
block.  A straight run of code longer than 96 instructions therefore paid
a dispatcher trip every time it executed, for the life of the process,
while its branch exits were chained once and never again.

Found by the COBOL islands: kmove's loop, 0.10 s under the DBT, became
0.21 s when the compiler turned its divisions by ten into the reciprocal
(mulhu, srli, mul, sub -- four instructions for two), though it ran only
4% more instructions.  The DBT's statistics said why before the
disassembly did: 3,000,000 cache lookups against 626, one per iteration,
and a new knob (`SLOW32_DBT_DISPATCH_HIST=1`, printed with the statistics)
named the PC -- the middle of straight-line code, 0x660, where nothing
jumped.  The run had passed 96 instructions.

Both translators' length exits (`translate_a64.c`, the stage-4 path and
the cached-return one) are `emit_exit_chained` now, with the exit's
branch_pc recorded: the same exit a plain jump makes, patched into a
direct B when the next block exists.  kmove 0.21 -> 0.10 s; kedit's
inline editing, 0.35 -> 0.27 s, had been paying the same.  The
differential harnesses (run-differential, run-kit-differential,
run-kit-tools-differential) all agree; the six qemu-only divergences are
the known ones.  Also: MULH and MULHU go through the register cache like
MUL and DIV (they loaded and stored the guest register file), and the
histogram knob stays.

The x86-64 translator (translate.c) never had the problem where it
matters: its cached path, `translate_block_cached`, has ended a long
block with `emit_exit_chained` since 86944bee (January).  The change
made there for DBT-22 (4e33aad7) landed in `translate_block`, which only
stage 1 calls and where a chained exit returns to the dispatcher anyway
(no cache): harmless, and it fixes nothing.  Validated on kagura
(x86_64) by a peer session the same day: run-differential 104 agree,
run-kit-tools 21 of 21, stage 1 against stage 4 on 98 binaries, and a
probe whose loop is 250 straight-line addis -- 77 lookups over a million
iterations, before and after.  The gap was AArch64's alone.  (The one
kit-differential divergence there, test_fp_convert, is a different and
older bug: FCVT_WU_S through the 32-bit cvttss2si on x86-64.)

Lesson, again: a `git stash` / `make` / `git stash pop` / `make` leaves
the popped source with the same second's mtime as the object built from
the stashed one, and `make` keeps the wrong binary.  Three differential
runs went against HEAD's DBT before `touch` showed it.  Don't stash in
this tree; build with the tree as it is.

## 23. FCVT_WU_S Wrong From 2^31 Up on x86-64 (FIXED 2026-10-03)

`translate_fp_f32_cvt_wu_s` (float -> uint32, inline SSE since 8c85423f in
February) used the 32-bit `cvttss2si`.  That instruction's range is
int32, so every value in [2^31, 2^32) came back as 0x80000000, the
"integer indefinite".  The comment above it said the 64-bit form was
used and the low word kept; the code did not.  FCVT_WU_D goes through
the C helper and was right; AArch64's `fcvtzu` was right.

Nothing exercised the range on x86-64 hardware until
selfhost/stage08/tests/test_fp_convert.c (Sep 30) check 16,
`(unsigned)3.5e9f`, which wants 0xd09dc300.  On kagura it made
run-kit-differential diverge (slow32-dbt exit 16 vs 0) and
stage08/run-tests.sh 108/109, since kagura runs that suite under the
DBT.  Found while validating DBT-22 there.

Fix: `emit_cvttss2si_r64_xmm` (F3 REX.W 0F 2C /r) in emit_x64.h; the
translator converts to 64 bits and stores the low word, exact over the
whole uint32 range.  Out-of-range inputs are undefined in C and the
test does not check them.

## 24. x / 0 Was 0 on AArch64 (FIXED 2026-10-14)

SPEC.md says DIV by zero is 0xFFFFFFFF and REM by zero the dividend.
The x86-64 translator guards both (native IDIV would trap); the AArch64
one emitted a bare SDIV, which returns 0 for a zero divisor, under a
comment saying no guard was needed.  REM came out right (SDIV's 0 times
0, subtracted from the dividend); DIV did not.  The reference
interpreter, slow32-fast and qemu all gave -1.  Nothing in the
regression suites divides by a run-time zero; it was found by a
probe written while pairing DIV and REM (item 26).

Fix: a branch around the SDIV that leaves -1 for a zero divisor
(`emit_sdiv_s32`).  A CSINV after the SDIV was the first try and cost
the pi spigot 8% on an M5 Max: the quotient was its loop-carried value,
and the CSINV sat on that chain.  The predicted branch is off it.
regression/tests/feature-dbt-divrem-pair cases C, D and H.

## 25. x86-64 Loops One Register Over the Cache Ran Through Memory (FIXED 2026-10-14)

An in-block back edge whose cache state differed from the loop head's
snapshot ("unstable": the body evicted something) flushed every dirty
slot and reloaded all eight -- every pass.  A loop that uses nine guest
registers is unstable on every pass, and the reload put its
loop-carried values through a store and a load: the pi spigot's
quotient chain gained the store-forwarding latency, 13% of its time on
a Cascade Lake.

Now the back edge reconciles slot by slot: a slot that still holds the
head's register keeps it in place, the rest are stored if dirty (all
stores first, so a register that moved between slots is in memory
before its new slot loads it) and then loaded.  One case the first
version missed, and run-differential caught at once on kagura (35 of
108 diverged): a matching slot that was clean at the head but is dirty
now must still be stored, because the body's code believes it clean and
an eviction there drops it without a writeback.  It keeps its register;
only the store is added.  The old stable path never met this -- a stable
body evicts nothing.

## 26. DIV and REM of the Same Operands Share One Divide (2026-10-14)

MOD(X,Y) and X/Y become REM and DIV of the same two registers.  x86's
IDIV gives both halves at once, AArch64's REM is SDIV then MSUB, and an
integer divider takes one divide at a time -- so the second divide was
waste, and when the remainder's went first the quotient (in the pi
spigot, the loop-carried value) waited behind it.  divrem.h: the first
of a pair computes both and holds the partner's half in a host register
nothing else uses (R10, W12); the partner becomes a move.  A lookahead
decides to pair (16 instructions, only ALU/compare/multiply/LUI/load/
store between, neither operand written, the first's destination not an
operand) and the translation loop drops a pending pair at anything the
lookahead should have stopped at, including back-edge targets.
S32_DBT_NO_DIVREM=1 turns it off.  On AArch64 the remainder's MSUB is
fed through one EOR: issued the cycle the quotient arrives it takes the
multiplier ahead of the loop-carried multiply (3.5% of the spigot).

The spigot (Doug Wegscheid's, H390-MVS; 9000 digits, 270M passes),
against native gfortran -O2 on the same host:

| host | before | after | gfortran |
|---|---:|---:|---:|
| M5 Max, slow32-dbt (arm64) | 0.78 s (by luck, see below) | 0.78 s | 0.79 s |
| Xeon 8259CL, slow32-dbt (x86-64) | 3.27 s (1.22x) | 2.81 s (1.05x) | 2.68 s |

"By luck": the old AArch64 code ran two SDIVs remainder-first, which on
an M5 costs 14% -- except that the remainder's dividend came through a
32-bit MOV the core does not eliminate, delaying it one cycle so the
quotient's divide went first.  Measured by editing gfortran's own loop
(two divides remainder-first 0.88 s; the same through a 32-bit MOV
0.757; through a 64-bit MOV, eliminated, 0.884).

regression/tests/feature-dbt-divrem-pair: both orders, the special
cases, an operand written between, the first's destination an operand,
the partner at a loop head; mutation-tested (each guard removed trips
its own case).

## 27. dbt-x64 (Built by cc-x64) Diverges on MMIO Service Tests (FIXED 2026-10-14)

The self-hosted dbt-x64 (selfhost/stage08-cross-x64, `make out/dbt-x64`)
run as SLOW32_DBT on kagura: run-differential 90 agree, 15 diverged --
feature-dpc-{poll,post-read,sched,timer}, feature-socket-basic,
feature-term-{clusters,unicode}, feature-tube-{fb,ppu,vec-keys,vec,
vec-socket}-once, stdio-{prompt,short-paths,turn} -- and
run-kit-differential test_stdio_fd exit 12 vs 0.  The gcc-built
slow32-dbt from the same sources agrees on all of them.  A dbt-x64
built from 002d4b99 (before items 24-26) diverges on the identical
list, so it is older than those.  Every test on the list uses MMIO
services beyond plain stdio (DPC, sockets, the terminal, tube), which
points at the selfhost libc or the service code as cc-x64 compiles it,
not the translator.  Not investigated; the user queued it.

Cause: neither self-hosted DBT ran tools/emulator/mmio_ring.c.  Each
cross libc carried a stub in its place (libc_x64/mmio_ring_x64.c,
libc_a64/mmio_ring_a64.c, "for initial bring-up") that served file I/O,
STAT, args and the environment and answered everything else -- DPC
timers and posted reads, sockets, the terminal, the tube -- with an
error.  Under them a DPC test printed "BAD: expected the timer", and
stdio-prompt read lines out of nothing.  dbt-a64 had the same stubs.

The real mmio_ring.c could not be compiled there: cc-x64 and cc-a64
take their headers from stage08/include, the SLOW-32 guests' own (MMIO
open flags, the MMIO stat reply as struct stat, no poll.h, termios.h or
sockets), and the cross libcs were raw syscall wrappers that set no
errno and handed the kernel a 112-byte struct for its 144- or 128-byte
stat.  Fix:

- selfhost/cross-include/: Linux host headers (fcntl, unistd, sys/stat
  with each kernel's layout, dirent, poll, sys/select, termios,
  sys/ioctl, sys/socket, netinet, sys/wait), first on the cross builds'
  include path only; SLOW-32 guests still see stage08/include.
- selfhost/cross-include/libc_linux.c: the POSIX calls over Linux
  syscalls, errno and all, one file for both hosts (the *at calls,
  ppoll, pselect6 and clone exist on both; syscall numbers differ).
  The old wrappers it replaces left libc_x64 / libc_a64.
- both cross Makefiles compile mmio_ring.c into the DBT; the stubs are
  gone.  stage08/include/signal.h gained SIGPIPE (13, Linux's, as the
  rest of its numbers are).

Verified: dbt-x64 on kagura, run-differential 106 agree / 0 diverged
(was 90 / 15), kit and kit-tools differentials agree (test_stdio_fd
fixed); dbt-a64 in a Linux arm64 container matches the native slow32-dbt
on all 109 regression programs and runs the kit's cc/as/ld to
byte-identical .s/.s32o/.s32x (s32-as.c and s32-ld.c through it);
both cross trees' make test pass (x64 on kagura, a64 in the container).
Then the same day, the three things left:

- localtime_r reads the zone: the TZif file $TZ names or /etc/localtime
  (64-bit transitions, then the footer's POSIX rule), or $TZ as a rule
  itself.  Checked against glibc on kagura and in the arm64 container
  over 1900-2100 in 17 zones and rules (both hemispheres, Dublin's
  negative DST, Chatham, Casablanca, J/n rule forms): identical, after
  copying one glibc quirk -- a bare rule counts its dates from 1970 for
  every year up to 1970, so before then it never says DST in the north.
- sigaction is real (the kernel's struct; on x86-64 a nine-byte
  rt_sigreturn restorer in a page of its own, AArch64 uses the vDSO's),
  signal() is BSD-style over it, and setitimer/getitimer exist: dbt's
  fault handler and -Q probe now work in the self-hosted DBTs.
- realpath follows symlinks (readlinkat; ELOOP at 40), and matches
  glibc on 26 cases.
The -Q probe then found a cc-x64 variadic-double bug (selfhost
ISSUES-87), fixed in the same commit.

## 28. x86-64: 15% More Dispatcher Entries From a Two-Load Reorder in One Guest Block (OPEN 2026-10-25)

Two builds of the stage08 SQLite shell differ in eleven functions, ten
of them cold (`sqlite3_initialize`, `pcache1Alloc`, ...: one global
read twice in a statement became one load, 29 instructions fewer in
all) and `sqlite3VdbeExec`, where one block has the same instructions
with two loads moved up two places and two registers swapped.  On a
200,000-row workload (a recursive-CTE insert, an index build, grouped
aggregates, a self-join, an update) both execute 6,834,216,0xx guest
instructions, write the same bytes, have the same frame traffic, the
same hottest superblocks with the same execution counts, the same
chain and side-exit counts.  Under slow32-dbt on kagura the second is
6-8% slower, every run, across all eight `DBT_LAYOUT_PAD` placements,
and padding the first build's guest code by the same 116 bytes does
not reproduce it: it is this code, not where it sits.

`-s` says why: `Cache lookups` 110,993,808 against 127,784,381.  That
counter is `cache_lookup`, called once per return to the C dispatch
loop -- a block exit that neither a chain nor the inline table
resolved.  `Inline lookup misses` (EXIT_INDIRECT) went the other way,
2,161,758 to 1,467,226, and `Chains made` is 2,187 in both.  So the
seventeen million extra dispatches are direct exits of hot blocks that
chaining left unpatched in one build and not the other, and nothing in
the printed statistics names them.  arm64 does not show it (1.56-1.58
against 1.57-1.60 s, the second build slightly faster).

Reproduce: `sqlite/build-stage08.sh` with the compiler at bff0412c and
at the commit after it (the one that keys forwarding by location),
`slow32-dbt -s sqlite3.s32x t.db < heavy.sql` with the workload above
(any 200,000-row table with an index and a GROUP BY shows it).  A
first step would be a per-exit-site count of dispatcher entries, to
see which block's exit stopped chaining.

The next compiler change (step 4 of the same plan: 21 instructions
fewer in three cold functions) took the same workload back to
112,736,085 lookups and 12.7-12.9 s, with the sqlite3VdbeExec block in
question unchanged.  So whatever stops a hot exit from chaining is
decided by something that moves with unrelated code -- a hash, an
order of translation, a threshold -- and bisecting it needs the
per-exit count, not more A/B runs.

What this means for measuring the compiler: x86-64 wall time is not
the judge when the guest work is identical.  The compiler's rule
(docs/plans/memory-model.md) now reads instruction counts, frame
traffic and the hottest-superblock profile first, both DBTs' times
after, and treats a wall-time move without a guest-work move as this
DBT's to explain.

## 29. The Kit's 64-bit Helpers Carry No Hook Symbols, So a stage08-Built Program Gets No Native div/mod (OPEN 2026-10-25)

A routine is hookable when its entry carries a second symbol
`__s32hk_<name>_<tag>` and begins with `jal r0, impl` (hooks.h); the
clang runtime's `__udivdi3`/`__umoddi3`/`__moddi3`/`__divdi3` have
them, the kit's `selfhost/stage08/builtins64.s` versions do not.
Kagura's `-p` run of the 200,000-row SQLite workload (x86-64, 2026-10-25)
shows the clang build taking 2.1 M hook calls (`__udivdi3` 562,459,
`__umoddi3` 362,556, `__moddi3` 1,200,737) and the stage08 build none;
its division helpers run as translated guest code (~98 M instructions
of 3.7 G), part of why the wall-clock ratio against clang (1.25x) is
wider than the instruction ratio (1.084x).  Fix on the kit side: give
the kit helpers the stub shape and the same tag; the tag is the cksum
of the contract source (`HK_SRC_BUILTINS` in the Makefile), which the
selfhost build would have to carry or recompute from a copy it owns
(the two-universes rule: selfhost/ builds everything itself).

## 30. Register Pairs Invisible to the Block Analyses (FIXED 2026-10-27)

A double or a 64-bit integer is a register pair (rN, rN+1), and the
instruction names only rN.  The translators' per-block analyses took what
an instruction reads and writes from rd/rs1/rs2 by format, so the hidden
half was invisible to all of them:

- **a64 dead-temporary scan** (`reg_alloc_prescan`): a value written, read
  once, then read again as a pair's high half and overwritten had its
  store skipped, and the pair instruction loaded stale memory.  `sge r25,
  ...; add r11, r25, ...; flt.d r25, r2, r24` compared against the old
  r25.  Showed in stage 1 and with the register cache off (`-1`, `-R`),
  where values go through the pending-write path.
- **Loop-written set** (both translators): `fabs.d r18, r16` writes r19,
  but the set held only r18, so the register cache kept r19's value from
  before the loop across the back-edge.  Stages 2-4 with the cache on.
- **Def search** for the select-idiom fusion (both translators):
  `inst_def_reg` returned rd only, so a pair instruction writing a
  pattern register as rd+1 between the matched instructions went unseen.
  No case hit this one; same class, fixed with the rest.

Nothing a compiler writes had shown it: the toolchain's doubles move
through pairs in patterns that never put a cached loop register or a
read-once temporary in a pair's high half.  Found by
`regression/fuzz/isafuzz.py`, 14 divergences in its first 50,000
programs, every one of them this class.  Fix: `op_writes_rd_pair`,
`op_reads_rs1_pair`, `op_reads_rs2_pair` in `translate.h`, asked by every
analysis.  Guard: `regression/tests/asm-dbt-pair-regs` (one case per
path; the old a64 DBT fails two cases at `-1`/`-R` and the other two at
`-2`..`-4`).  The x86-64 changes (loop-written set, def search) compiled
here with `-arch x86_64`; they wait on an x86-64 run.

## 31. x86-64: MULH/MULHU With rs2 = r0, and FSQRT.D Faulting (FIXED 2026-10-27)

Two x86-64-only DBT bugs isafuzz found on kagura, 1,844 of 20,000
programs between them, both much older than the fuzzer:

- **MULH/MULHU, register-cache path.** `rc_read(r0)` zeroes RAX and
  returns it; the `mov eax, h1` that loads the multiplicand then
  overwrote that zero, so `mulhu rd, rX, r0` computed rX * rX.  r0 now
  gets its own zeroed RCX (not a cache host register).
- **FSQRT.D: SIGSEGV addr 0 in every mode.** `translate_fp_r_type` called
  `dbt_fp_helper` with RSP 8 mod 16; every other host call in
  translate.c pushes once first.  Only glibc's `sqrt`, with aligned SSE
  spills, noticed, and a #GP reports as SIGSEGV at address 0.  clang
  lowers `sqrt()` to a libm call the DBT hooks natively, so no compiled
  program executed the instruction.

Validated on kagura: the reduced cases in all seven modes, isafuzz
20,000 clean, regression/engine/kit/kit-tools differentials green.  The
a64 translator had neither bug (70,000 isafuzz seeds on the M5).

## 32. Math Stubs Bypassed the errno Wrappers (FIXED 2026-12-14)

`exp(1000.0)` set `errno` to `ERANGE` on the interpreter and left it
alone here and under qemu; `sqrt(-1.0)` the same with `EDOM`.  Since
the C libraries took musl's libm (runtime/libm), the public `exp` is a
wrapper that calls `__musl_exp` and sets `errno` from the result; the
intercept table bound the host's `exp` to the public name, so the
wrapper never ran.  Found writing chapter 14 of the machine manual:
its example printed `unchanged` on two engines of four.

Fix: the stub stands in for the whole wrapper, as it did, and sets
`errno` by the wrappers' rule: a NaN from arguments that were not NaN is
`EDOM`, an infinity from finite arguments `ERANGE`, stored at the guest's
`errno` (found by name at load).  Each host function is called through a
small wrapper of the same signature (`MATH_F1` and the rest in dbt.c).
Binding `__musl_<name>` instead, the first attempt, let the wrappers run
but put host code inside musl's other functions too -- `ynf` calls
`__musl_sinf` -- and gfortran's bessel_7.f90 failed its tolerance on the
DBT and passed with `-I`.  `sqrt`, `sqrtf`, `fabs` and `fabsf` left the
table: the guest's are one instruction, and its `sqrt` sets `EDOM`
itself.  qemu's helper had the same gap and the same fix
(qemu-backend: hw/slow32/slow32-tcg.c, target/slow32/helper.c), and its
table now binds global symbols only, as the DBT's lookup does.  Guard:
`regression/tests/libm-errno`, nineteen calls and the `errno` each
leaves, on every engine.

## 33. A Stack Overflow Ran On Into the Gap (FIXED 2026-12-14)

A recursion 5 MB deep on a 1 MB stack faulted on the reference
interpreter and slow32-fast, and printed its answer here and under qemu:
the translated code checks an access against `mem_size` and the
read-only regions, not against the gap between the host window and the
stack, which belongs to no region.  docs/SPEC.md 6.2 lets an engine
leave the gaps unchecked, but stack overflow is the commonest run-time
error, and the fast engines are the ones programs run on.  Found in the
review of the machine manual's choices.

Fix: at load the gap -- from the end of the host window to `stack_end`,
when the window lies below the stack -- is mapped `PROT_NONE`, rounded
inward to host pages, and the SIGSEGV handler reports a fault there as
the guest's memory fault (`dbt_guard_fault`): the dispatcher's message,
the services' cleanup (the terminal's modes back), exit 139.  It cannot
go through the dispatcher, the fault being in the middle of translated
code, and does not need `sigsetjmp`, which the cross-built DBTs' libc
lacks.  Nothing per instruction.  With 16 KB host pages up to 16 KB at
each end of the gap stay unchecked, so an overflow a word at a time
faults a little later than on the reference, at another address (the
specification allows it).  qemu still does not check.  Guard:
`regression/tests/feature-stack-overflow`, a frame whose lowest byte is
half a megabyte into the gap, the first byte it touches.

The same day, on x86-64: FCVT.W.S and FCVT.WU.S, translated inline with
CVTTSS2SI, gave 0x80000000 for a NaN or a value past the range, and the
helper's C casts the host's answers too (DBT-23 had made FCVT.WU.S
exact within range).  docs/SPEC.md 4.7 now defines those results --
saturation, a NaN 0 -- and the inline code corrects CVTTSS2SI's from the
input's bits with two or three CMOVs; the helper and the shadow
interpreter use common/s32_fcvt.h.  AArch64's FCVTZS/FCVTZU already
gave them.  x64_insn_length learned CMOV, which the select fusion had
emitted all along; unknown, it ended every scan of a block there.
Checked under Rosetta: isafuzz, now converting any bits, diverges on 14
of 300 programs with the old x86-64 DBT and none of 2,000 in seven modes
with the new.  The DBT also builds for x86-64 macOS now (its fault
handler read the registers the Linux way).  Guard:
`regression/tests/feature-fcvt-saturate`.

## 34. The Select Fusion Lost Its Shapes, and Two Wrong Answers in It (FIXED 2026-12-21)

The mask-select fusion (docs/plans/engine-room.md, "the idiom
contract") took 9% off benchmark_core when it shipped in August.  By
December it fused nothing there and 3 times in a Lua run: clang's
allocator now writes the boolean over its own compare operand (`seq r7,
r7, r1`), T ^ F over T (`xor r8, r8, r6`), and T ^ F against a constant
as `xori t2, F, imm`, and the scans refused all three.  No gate saw it go.

Now, on AArch64, a compare operand the window destroys is copied just
before the setcc into W13 or W14, a T that does not survive just before
the inner XOR into W15, and a constant T is materialized; on x86-64,
which has no spare register, a destroyed operand is rematerialized from
its reg-op-imm definition, as later clobbers already were, and the XORI
form recovers T as t2 ^ F.  benchmark_core's branch kernel, 100M
iterations on the M5: 0.297 s -> 0.212 s (lifted through LLVM, 0.099;
native, 0.101).  The Lua run fuses 56 times, no faster.  On x86-64
(kagura) the branch kernel takes 10 fusions and is no faster either,
0.468 s before and 0.478 after; why is open.

isafuzz had never generated the idiom; it does now (a second random
stream inserts it, with overlapping registers, writes between the steps,
and loops starting inside it), and it found two wrong answers that were
already there:

- **AArch64: a loop inside the window.**  The scan never asked whether an
  in-block back-edge lands between the setcc and the final XOR.  One that
  does re-runs the XOR with a mask from before the loop, while the fused
  CMP sees the operands as they are now.  The x86-64 scan asked, but
  opened the window at the setcc; when the inner XOR comes first, a loop
  starting between them leaves t2 holding an earlier T ^ F, and both
  backends picked the current T.  The window now opens at whichever comes
  first.
- **x86-64: a compare against r0.**  `rc_read(r0)` zeroes RAX and returns
  it, which wiped an operand rematerialized into RAX: `srli r31, r2, 1;
  sle r21, r31, r0` compared 0 with 0 (DBT-31 was the same trap in
  MULH).  An r0 operand now takes its own scratch.

And one in the new code before it went in: the dead-temporary analysis
counted only the reads an instruction names, so a compare operand read
by the setcc and then overwritten was never stored, and the fused CMP,
reading it again at the XOR, found the old value in memory (Stage 1,
no register cache).  The fusion's reads now count.

Mutation-checked: each of the five checks removed in turn (carriers for
a and b, the T carrier, the back-edge test, the window's start, the
dead-temp reads) diverges within 2,000 isafuzz programs on dbt and
dbt-1.  x86-64 checked under Rosetta and on kagura.

## 35. A Hooked Routine's Fault Was Reported at the Last Pc Translated (FIXED 2026-12-21)

A routine the DBT replaces with native code (memcpy, memswap, memchr and
the rest) reports a bad range as a memory fault at `ctx->guest_pc`.
`try_emit_intrinsic_a64` and `try_emit_intrinsic` ran before the
translator set `ctx->guest_pc` for the new block, so the report named the
last instruction translated before it.  That was usually the `jal` that
reached the routine, which looked right.  A second call from elsewhere
reused the stub, so its fault named the first caller.  Under the
function tier (S32_FTIER), where the call comes from translated
functions, the report named crt0's call to `main`.  The regression
harnesses compare a fault's address, not its pc, so all of them passed.

Fix: both set `ctx->guest_pc` to the routine's entry first; a fault in
the routine is reported there, in every mode, on both hosts.  The
reference interpreter reports the instruction inside the routine, which
native code cannot.  Found comparing the regression programs with and
without the tier.

## 36. The Function Tier Lost Arguments a Function Passed On Unread (FIXED 2026-12-21)

A function of the tier (S32_FTIER) that reads only some of its
arguments and then jumps through a pointer -- `return o->f(a, b, c);`,
compiled as `ldw r2, r6+0; jalr zero, r2, 0` -- handed its callee
arguments from cr that were never stored there.  Since round 4 a caller
passes arguments in host registers and stores to cr only those it does
not pass; the register entry takes only the arguments the function
reads.  At a jump the tier cannot follow (a target not in a table) or a
call at the end, the exit stored only the registers the function itself
touched, on the old rule that the rest were still valid in cr.  The
arguments it never read were in neither place, and the code past the
jump read stale values: a correct program printed a wrong answer.

Fix: plan_live counts the arguments and sp as used at such an exit and
at a call at the end, so liveness carries them to the entry, the entry
takes them, and every caller passes them.  Test:
regression/tests/feature-args-passed-on (the 73a1d782 tier prints
`3653990640 2414408704` for `936 1603383713`).  Found when calls through
pointers began to use the register entry and `stdlib-qsort` diverged
under the tier: qsort's `qs_call_plain` is that function.

## 37. The Function Tier and What Programs Do With Their Stacks (FIXED 2026-12-22)

Five defects found by reading ftier_a64.c for what it assumes, each then
shown by a correct program.  The first gave wrong answers in silence; the
others ended the run, or reported the wrong fault.

- **A collector that scans the stack lost live objects.**  ISLISP and
  xBase call setjmp only to bring the registers into memory, and then
  scan the stack for pointers.  The tier keeps a caller's values in host
  registers and drops saves, so the scan missed them.  With ISLISP
  collecting every 25 allocations, three of its tests printed other
  answers.  Such a setjmp is recognized -- its result is never looked at,
  or a second return from it would do nothing but return -- and neither
  tier takes anything from the program (`dbt_tier_unfit`).  A scanner
  that saves its registers some other way is not recognized.
- **A longjmp past every tiered frame left its level behind.**  A main
  loop that errors come back to by longjmp ended at the 4096th.  longjmp
  is now a hook (`dbt_tier_longjmp`): the host unwinds to the level that
  ran setjmp's caller.
- **A recursion 4096 calls out deep ended the run,** as one through a
  function that calls setjmp is.  The limit is 65,536 levels now.
- **A program that switches stacks** (coroutines) ended the run.  One
  that loads sp from memory outside longjmp is refused, as above.
- **A function of more than 1 MB of host code** had conditional branches
  that did not reach, cut short without notice: a store's fault went to
  another store's stub.  Such a function is left to the blocks, and so is
  one the code buffer has no room for, which direct calls had been
  promised (it ended the run): they get an entry that goes back to the
  blocks at once.

A call to setjmp through a linker's stub was not seen as one either; now
stubs are followed.  Tests: tools/dbt/tests/ftier-stack.c and
ftier-big.sh, in ftier-test.sh; all of them fail with the tier of
615521fa.

## 38. Both Tiers Trusted Callees That Do Not Keep C's Convention (FIXED 2026-12-22)

A function of a tier holds its caller's r11-r28 in host registers, or
leaves their entry values where they were, across a call; it passes
r3-r10 and takes back r1 and r2.  A callee was judged by one thing, that
it restores r11-r28 by its own shape.  Correct assembly can do otherwise,
and each of these printed a wrong answer without notice:

- a function that ends by a jump into one that answers in r11 and r12;
- an answer in one of r3-r10, or a caller that knows its callee leaves
  one of them alone: the tier dropped what was in them at a return;
- an argument in r1 or r2, or a callee that reads its caller's r15: the
  caller had it in a host register only;
- in the LLVM tier, any callee at all: tier.py took a function on its own
  shape, whatever it called.  Some of its runs never ended.

Now `conforming` counts all that a function ends in, and refuses one that
reads a callee-saved register it has not written; and a pass over the
program (`private_conventions`) finds the functions that take r1 or r2
and those after which a caller reads r3-r10.  The first kind is called
exactly, the second left to the blocks.  tier.py and shape.py have the
same rules, and name the callee.  Of SQLite's 2,501 functions the pass
marks three, of Lua's 1,344 nine: those that never return, whose calls
have other code after them, and two that read a register before setting
it.  It takes 5 ms on SQLite.  Not seen: a read past a table's jump or a
jump to another function, a register read that some way there has
written, and a callee reached only through a pointer.

No program in the tree is known to have met any of these: compilers keep
the convention, and the kit's division helper, which does not, was called
exactly already.

One more was in round 11 of the tier (docs/plans/dbt-function-tier.md)
and never committed: the tier's functions are in the hook table, a hook
was taken to keep the convention by its contract, and round 11 began to
translate functions that do not.  run-kit-tools-differential.sh under
`jit:5` found it with every other leg green; it is in ftier-test.sh now.

Tests: tools/dbt/tests/ftier-conv.c and .s, in ftier-test.sh and
tools/lifter/tier-test.sh.  The f4fcce5c tier fails them in every mode.

## 39. A Counter Inside a Loop Left Registers Behind (FIXED 2026-12-22)

`S32_FTIER=jit` puts counters in the blocks, at functions' entries and at
loop heads.  One that runs out stores the registers that differ from the
register file and goes to the dispatcher.  In a block that holds a loop,
a register the loop writes comes round the back-edge in its host register
alone.  The counter allowed for that at the head of the loop but not at a
second loop head partway through the body, so a pass after the first left
behind what was written further down, and a correct program printed a
wrong answer: `NUMVAL-C` gave 0, and four more COBOL tests differed, all
through libcob's `numval_scan`, and only at counts that run out there
(`jit:5`, `jit:6`, `jit:20`).  In every build since the JIT's loop
counters (round 8).

Fix: `emit_ftier_count` stores what the block's loop writes wherever in
the block it stands, as the deferred exits do.  Found by running COBOL's
own suite under the tier, which no gate did.  Test:
tools/dbt/tests/ftier-count.sh, in ftier-test.sh.

## 40. Two Things the JIT's Tier Missed for Good (FIXED 2026-12-22)

Neither gave a wrong answer; both left code out of the tier that belonged
in it, and only speed or `-v` could tell.

- **A jump to a function translated later.**  A call to one looks for it
  in `ft_entries` each time (round 7); a function's last call, made by a
  jump, did not, and went back through the DBT for the rest of the run:
  28 million times in Lua when a wave took fewer functions at once, 0.50 s
  becoming 0.73.  It looks now.
- **A loop closed by a branch had its head one instruction early.**
  `jit_scan` took a branch's target from the branch, and it is from the
  instruction after it (a jump's is from the jump).  So no loop of that
  kind was counted, and none entered at its head: a program whose time is
  in one loop of `main` stayed in the blocks.  In every build since the
  loop heads (round 8); the loops that worked end in a jump.

Test: tools/dbt/tests/ftier-tail.c, in ftier-test.sh, by what `-v` counts.
The second was found by writing the test for the first.

## 41. Hooks Not Found While a Wave Was Made (FIXED 2026-12-22)

`dbt_hook_at` searches an index sorted by address.  `ft_translate` added
each function to the hook table and to the table's count at once, and the
index was made again at the end of the wave, so for the rest of the wave
the search went over entries the index did not have and could miss any
hook.  A call to `__moddi3` was then translated as one to an ordinary
function, seven times in the COBOL report.  No wrong answer: what is not
known to be a hook is called exactly.  A wave's functions are now counted
when it is installed, just before the index is made.

Found because splitting the wave for `S32_FTIER=bg` was meant to leave
`jit`'s code as it was, and the dumps of two programs differed.

## 42. A Routine's Parts Taken for Functions (FIXED 2026-12-22)

The bootstrap (`selfhost`, `make`) stopped at its first step under any
`S32_FTIER`: "Memory fault at PC=0x0004A9FF" from the Forth kernel.  Every
label of kernel.s is a symbol, and the tier takes what is between two
symbols for a function.  `dict_find` answers in r5, and its last part,
`df_store`, is reached by a branch.  `private_conventions` (DBT-38) finds
who answers in an argument register from what callers read after a call; it
passed that on to what the callee ends in by a jump, and not by a branch, nor
to what it runs on into.  So `df_store` was translated as a C function, and
the r5 it left was dropped.

Nor did it see a register read past a jump to such a part.  It did not
follow jumps to functions, because one that takes `...' stores all ten
registers, and looks like it reads them.  It follows them now unless the
function makes a frame first, as those all do.

The code made for SQLite, Lua, the COBOL report, stage08 cc and three more
is what it was.  Of the kernel the tier takes 929 functions, from 949.
The bootstrap makes the same 425 files with no tier and with `jit`, `jit:5`,
`bg` and `all`.  tier.py had the same rule and has the same fix.

In every build of the tier, wrong for assembly alone: a compiler's labels
are not symbols.  No gate ran the kernel under it.  Tests: forth/tests in
ftier-test.sh, and `usefind` and `usepast` in tests/ftier-conv.s.

## 43. A Function That Reads the Address It Returns To (FIXED 2026-12-22)

fortran/'s test f90catlive1 printed 60,000 lines too many under any
`S32_FTIER`.  libf77 keeps the temporaries of a CHARACTER expression apart
by the place in the code that asked for each
(`__builtin_return_address(0)` in `f77_cat`, `f77_repeat` and `f77_adjust`).
A function called from the tier returns to the DBT and finds the DBT's own
address in lr, the same whoever called, so two temporaries of one statement
had one block, and the second wrote over the first.

Such a function is left to the blocks now, with all that calls it or ends in
it; and so is every call through a pointer, if the address of one is in the
data or made in the code.  They are found by `reads_link`, a dataflow and
not a look for lr among the operands: once it is saved, compilers use lr
like any other register, in 254 of SQLite's functions.  SQLite has one that
reads the address (setjmp) and the tier takes 2,475 of its functions, from
2,480; the COBOL report and stage08 cc have none.  tier.py has the same rule.

Not seen: a return address found by way of a caller's frame.

In every build of the tier.  Found by running the suites of the other
languages under it.  Test: tests/ftier-link.c, in ftier-test.sh and
tier-test.sh.

## 44. A Loop Around a Function the Tier Leaves Out Runs Slower (FIXED 2026-12-22)

A call from the tier to a function in the blocks cost about 13 ns more than
one from block to block.  gfortran's read_5.f90 reads a list of a million
integers a hundred times over: `main`'s loop is a call of `f77_rd_i` and
little else, and `f77_rd_i` calls setjmp and so stays in the blocks.
0.20 s with no tier, 1.46 s with `jit` or `bg`, in every build that had them.

Each call asked again whether its target was a thunk, a native routine or a
hook, looked up its block, and saved every register three times: for
`_setjmp`, for `tier_nest` and for `execute_translated`.  Now what a target
was found to be is remembered (`tier_known`, emptied by a new hook or a
flush), and `dbt_tier_enter` saves the registers once and records where, so
that a guest longjmp comes back through the same frame.  Whatever the callee
does besides return goes on in `tier_level_run` as before.  0.69 s: about
5 ns more than a call between blocks, which a loop of nothing but such calls
still shows.  SQLite, Lua, stage08 cc and the COBOL report are as they were.
tests/ftier-out.c.

run-f77-corpus.sh under `S32_FTIER` still says WORSE for read_5.f90: the
test has a limit of its own, half a second of CPU time, and exit 2 is that
limit and not a wrong answer.

Found beside it: ftier-test.sh and tier-test.sh took their runs without the
tier from the environment as it stood, and with S32_FTIER=bg exported held
the tier to itself.  They unset it now.

## 45. The Lifter's Conversions to an Integer Had No Value Out of Range (FIXED 2026-12-22)

`s32_lift.c` wrote `fptosi` and `fptoui`, which in LLVM are poison for a NaN
or a value past the range; docs/SPEC.md 4.7 says 0, and the nearest end.
Compiled, they became arm64's own instruction, which gives those; where opt
could fold them the answer was anything (1e30 to a signed word: 2), and
x86-64's instruction gives 0x80000000 throughout.  The DBT was never wrong,
only a library made by tier.py and a program lifted whole.  Now
`llvm.fptosi.sat` and `llvm.fptoui.sat`, which are SPEC's rule exactly.
tools/lifter/tests/tier-fcvt.c, in tier-test.sh.  Found reading the lifter
for the x86-64 port.

## 46. A Function Left Out Halfway Left Its Calls to Patch Behind (FIXED 2026-12-22)

`ft_host_compile` queues each direct call for `ft_translate` to patch when
the wave is done.  A function given up after that (too large for a branch,
or an instruction refused late) took back its access table and not its
queue, and the next function was written where it had been: the old BLs were
then written into the middle of that one.  Wrong answers or a crash, from
a function that calls the tier and is then left out, with another after it
in the same wave.  The queue is taken back too.  Found by reading, by the
agent writing ftier_x64.c.  tests/ftier-big.sh now has such a pair, which
gave wrong answers under `S32_FTIER=all` before.

## 47. A Select in a Loop Compared What Its Operand Was Before the Loop (FIXED 2026-12-23)

x86-64 only.  `select_idiom_scan` turns the backend's branchless select
(setcc, 0 - c, and, xor) into CMP + CMOVcc at the last XOR.  Where a compare
operand is written again between the setcc and there, it is made again from
its def (`addi r1, r5, -4`).  With that def before a loop in the same block
and the select inside, that is right on the first turn alone: afterwards the
operand is what the loop left in it.  The guard for this looked at whether
the def's *source* was stable, which does not help; now such a back-edge
refuses the fusion.  Not seen with -R, -2 or -3.  Found by tierfuzz.py on its
first runs on x86-64 (seeds 186, 1000, 1027: 11 programs in 1,800), in the
blocks and not the tier.  regression/tests/bug-dbt-select-fuse-loop-remat.

## 48. A Flush of the Blocks Under a Function of the Tier (FIXED 2026-12-23)

The stub that calls a tier's function is in the code cache, and the function
returns into it.  The function may call out, and the blocks run for it may
fill the cache, or its tables: the flush gives the stub's bytes to other
blocks, and the return goes into the middle of one.  The cache is 32 MB, so
no program here has done it; one of 1.2 MB (`make CC="cc
-DCODE_BUFFER_SIZE=1228800"`) crashes on SQLite under `S32_FTIER=jit`.
Neither tier is free of it, S32_TIER using the same stub.

x86-64: `cache_keep` takes room from the end of the code buffer, which is
that much shorter from then on, and each function's stub is made there once
(`tier_stub`).  A flush never reaches it, and finds it again.  At 0.8 MB,
Lua and SQLite are right under all, jit, jit:5 and bg:5.  arm64 returned
into the cache in the same way (SQLite under `jit` crashed at 1.2 MB and hung
at 0.8 MB) and has the same (`tier_stub_a64`); there too both programs are
right in every mode at both sizes.  Found reading for the counters of `jit`.
