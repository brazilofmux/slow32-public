# Code Review Issues: SLOW-32 Self-Hosting Toolchain

This document captures bugs, inconsistencies, limitations, and opportunities identified during review of `./selfhost` and adjacent toolchain components.

## Reading Guide

- **Section A**: Closed items (`[FIXED]`, `[RESOLVED]`, `[NOT SUPPORTED]` design decisions).
- **Section B**: Active correctness/conformance gaps.
- **Section C**: Missing language/ABI surface (feature backlog).
- **Section D**: Optimization backlog.
- **Section E**: Documentation/process follow-ups.

Note: Original issue numbers are preserved as recorded, including historical numbering collisions (for example, two separate Issue `#17` entries).

---

## Section A: Closed / Resolved / Decisioned

### Stage 0: Emulator (`s32-emu.c`)

### 1. [FIXED] Pathname Truncation in `OP_MMIO_OPEN`
The spurious `path_buf[plen - 1] = '\0'` line has been removed. Both OPEN and STAT paths
now correctly NUL-terminate at `path_buf[plen]`.

### 2. [FIXED] `OP_MMIO_STAT` Layout Overlap and Buffer Size
Buffer is now 112 bytes. `ctime.tv_nsec` is written at offset 104, no longer overlapping
`ctime.tv_sec` at offset 96.

### 3. [FIXED] Missing Centralized Guest Memory Bounds Checks
Stage0 now routes guest memory accesses through centralized checked helpers:

- `mem_check()` for range validation and fault reporting
- `mem_read16()/mem_read32()` for checked loads
- `mem_write32()` for checked stores

These checks are now applied to instruction fetch, load/store instructions, and MMIO
ring metadata/descriptor reads and writes. Out-of-bounds guest accesses now halt cleanly
with a deterministic fault instead of touching host memory out of range.

### 4. [FIXED] Stack Allocation Risk in `load_s32x`
`load_s32x` now computes total memory as the max of header `mem_size`, `stack_base`,
and MMIO end (when MMIO is enabled). This prevents under-allocation when older artifacts
under-report `mem_size` relative to the requested stack top.

### 5. [NOT SUPPORTED] Host Endianness Dependency
The memory access helpers (`rd32`, `wr32`) use `memcpy` directly into host integers.
While this makes the emulator non-portable to Big Endian hosts, the performance benefits
of native-endian memory mapping on common architectures (x86_64, ARM64, RISC-V) outweigh
the cost of BE portability. The emulator and toolchain now explicitly check for host
endianness at startup and will exit with an error on Big Endian platforms.

### Stage 2: Forth Assembler (`asm.fth`)

### 6. [FIXED] `.byte` and `.word` Limited to Single Values
This was resolved in the v2 relocation (`selfhost/stage01/asm.fth`). `DO-BYTE` and `DO-WORD` now use a `BEGIN ... AGAIN` loop to process all tokens on a line.

### Stage 4: C Compiler (`cc.fth`)

### 8. [FIXED] String Truncation in Self-Host
This was resolved by the fix to Issue #6. The Stage 2 assembler now correctly parses comma-separated byte lists emitted by the C compiler.

### 11. [FIXED] Dead Code and Redundancy in `EMIT-LI-R2`
This was cleaned up during the v2 relocation. Both `EMIT-LI-R1` and `EMIT-LI-R2` now use identical, optimized logic without redundant temporary variables.

### Stage 4: C Compiler (`cc.fth`) — Long-Call Materialization / Array Size

### 17. [FIXED] Second Call to Auto-Declared Function Generates Variable-Access Code

**Fixed in commit 5b0a9b1** by adding `GSYM-KIND-FUNC?` helper that accepts gsym-kind=1
(definition) OR gsym-kind=2 (prototype) when resolving identifiers in call position.

**Root cause:** When cc.fth auto-declares an external function on first use, it adds the
symbol with gsym-kind=2 (prototype). On subsequent references, the identifier resolver
checked `gsym-kind = 1` (definition only), falling through to the global-variable-access
path (lui+addi+ldw) instead of the function-call path (lui+jalr or call). This caused
the second call to load instruction bytes as data and jump to a garbage address.

**Tracked repro:** `selfhost/stage01/tests/conformance/known-gaps/subset_gap01_implicit_repeat_call.c`

**Verification:** stage02 cc-min now calls fopen/fclose/fgetc/fputc/fputs directly
(no io_* wrappers needed); all 29 tests pass.

### 30. [FIXED] cc.fth Clamps Global Array Sizes to 65535 Bytes
`TYPE-SET-ARRAY` stored the array element count in bits 16-31 of the type word (16 bits,
max 65535). For `uint8_t`/`char` arrays exceeding 65535 elements, the count was silently
clamped, causing undersized `.space` directives in generated assembly.

**Impact:** The stage02 assembler (`s32-as.c`) declared `uint8_t g_text[262144]` which
was emitted as `.space 65535`. When assembling cc-min (67KB .text), bytes past offset
65536 overflowed into `g_data`, corrupting the object file.

**Fix:** Added `big-arr-count` sideband variable in cc.fth. `TYPE-SET-ARRAY` saves the
full 32-bit count before clamping. Both `.space` emission sites compute the real byte
size as `element_size * big-arr-count` when the type is an array.

Also bumped `MAX_BSS` in `s32-as.c` from 256KB to 8MB to accommodate the archiver's
4MB data buffer.

### Bootstrap Flow / Runtime Artifacts

### 15. [RESOLVED] Stage04+ Depends on Seeded Runtime Binaries
Stage04 regression scripts now assemble the bootstrap runtime from in-tree sources at
test time, using the Forth assembler (stage01). No prebuilt `runtime/*.s32o` or
`runtime/*.s32a` blobs are required. A clean checkout can run Stage00 through Stage04
using only:

- host C compiler for Stage00 `s32-emu`
- seeded `forth/kernel.s32x` + `forth/prelude.fth`

Runtime sources: `selfhost/stage01/crt0_minimal.s`, `selfhost/stage01/mmio_minimal.s`.
These are linked as direct objects (not archives) to work around Issue #16.

### 16. [FIXED] Forth Archiver Symbol Index Bugs
The Forth archiver (`selfhost/stage01/ar.fth`) had two bugs preventing archive-based
linking from working:

**Bug A: `OUTSTR-ADD` stack underflow** — In the output string table builder,
`R>` popped the string length from the return stack for the NUL-terminator write,
leaving the stack empty for the subsequent size update. Fixed by using `R@` (copy)
instead of `R>` (pop), then properly advancing `out-strsz` with `R> 1+ out-strsz +!`.

**Bug B: `BUILD-SYMINDEX` used wrong loop variable** — In the nested `?DO` loops,
`J sym-j !` stored the outer loop index (member index) where the inner loop index
(symbol index) was needed. This caused every symbol within a member to read the same
symbol table entry (at position `member_idx * 16 + sym_offset` instead of
`symbol_idx * 16 + sym_offset`). Fixed by replacing `J sym-j !` /
`sym-j @ 16 * m-tmp-off @ +` with `I 16 * m-tmp-off @ +`.

Both fixes verified by stage01 regression tests. Archive-based linking
now works correctly in the stage02 selfhost libc build.

### Stage 8: Subset C Compiler (`cc-min-pass1.c`)

### 17. [FIXED] `&&` and `||` Are Not Short-Circuiting
`&&` and `||` now short-circuit in `parse_binop`: LHS is normalized to 0/1, then a
conditional branch skips the RHS when the result is already determined. Verified by
`min_short_circuit.c` test using side-effect counters.

### 18. [FIXED] `INT_MIN` Handling in `emit_num`
Special-cased `INT_MIN` (-2147483648) to emit the literal string directly before
the negate-and-loop path. Uses `-2147483647 - 1` in the comparison to avoid
C literal overflow ambiguity.

### 19. [FIXED] Lack of Pointer Arithmetic Scaling
`ptr + int`, `int + ptr`, `ptr - int`, and `ptr - ptr` now scale by element size.
`++`/`--` and `+=`/`-=` on pointers also scale correctly.
Verified by `min_ptr_arith.c` test (int* advances by 4, char* by 1, ptr-ptr divides).

### 20. [FIXED] Small Fixed-Size Symbol Tables and Buffers
All limits bumped to support self-hosting-scale programs:

- `MAX_LOCALS` 64→128, `MAX_GLOBALS` 64→256, `MAX_FUNCS` 128→256
- `NAMESZ` 32→48, name buffers proportionally increased
- `MAX_OUTPUT` 65536→131072 (128KB), `MAX_STRINGS` 128→512, `STR_POOL_SZ` 4096→16384

### 22. [FIXED] Hardcoded Stack Frame Size
`emit_prologue` now emits a placeholder that is back-patched after the function body is
parsed. `emit_prologue_final(frame_sz)` overwrites the placeholder with the actual frame
size, computed as `((-local_offset + 15) & ~15)` with a minimum of 32 bytes. This
eliminates the fixed 256-byte frame overhead and prevents stack overflow for functions
with many locals.

### 24. [RESOLVED] Global and Local Initialization Limitations
Global variables are only allocated in `.bss` with `.space`; they cannot be initialized
at declaration. Local array initialization is also unsupported. However, BSS zero-init
is sufficient for the selfhost toolchain, and all required initialization is done via
assignment statements.

### 25. [FIXED] Empty Error Reporting
`cc_error` now prints `cc-min:<line>: error: <msg>` to stderr using `fputs`/`fput_uint`.
Example output: `cc-min:5: error: unexpected character`.

### Recent Commit Review Follow-Ups

### 26. [RESOLVED] Missing `minizork.z3` Broke Zork Tests
Commit `def868a` removed `zork/stories/minizork.z3`, while `zork/tests/run-tests.sh`
requires that exact path. The story file has now been restored in commit `694ed6a`
(`Restore minizork story blob for zork tests`).

### 27. [FIXED] Stage02 cc-min Default Emulator Priority
`choose_default_emu()` in `run-cc-spike.sh` now prefers `slow32-dbt` before `slow32-dbg`.

### 28. [RESOLVED] Unused Locals in `cc-min-pass1.c`
`lsc` and `rsc` are declared and used in `emit_ptr_add()` and `emit_ptr_sub()`, not in
`parse_binop()`. No unused locals exist; this was a false positive.

### slow32-dbt

### 31. [FIXED] Infinite Loop on SSA-Compiled gen2.s32x

**Discovered**: 2026-02-20, during Phase C (register cache) development
**Pre-existing**: Yes — reproduces on pre-cache code (commit c2eef78)

slow32-dbt enters an infinite loop (100% CPU, zero progress) when running
gen2.s32x (the SSA-compiled s12cc compiler) on inputs that include ast.h.
slow32-fast completes the same workload correctly in under 5 seconds.

**Minimal reproduction:**

```bash
# Prerequisites: gen2.s32x built via standard bootstrap
#   gen1 = stage04 s12cc compiles stage05 s12cc.c → s12cc.s32x
#   gen2 = s12cc.s32x compiles s12cc.c → gen2.s → assemble → link → gen2.s32x

# Create minimal trigger (copy c_lexer_gen.c, pp.h, ast.h to same dir)
cat > /tmp/stub_ast.c << 'EOF_INNER'
#include "c_lexer_gen.c"
#include "pp.h"
#include "ast.h"
int main(int argc, char **argv) { return 0; }
EOF_INNER

# HANGS (infinite loop, 100% CPU):
slow32-dbt gen2.s32x /tmp/stub_ast.c /tmp/out.s

# WORKS (153M instructions, ~1 second):
slow32-fast gen2.s32x /tmp/stub_ast.c /tmp/out.s
```

**Threshold:**

| Test case | dbt | fast |
|-----------|-----|------|
| gen2 + lexer+pp (1617 lines, 133M inst) | **0.13s OK** | OK |
| gen2 + lexer+pp+ast (1989 lines, 153M inst) | **INFINITE LOOP** | ~1s OK |
| gen2 + s12cc.c (6692 lines, 518M inst) | INFINITE LOOP | 4.3s OK |
| gen2 + individual files (stdio, s32-as, s32-ld, etc.) | OK | OK |
| gen1 + s12cc.c (full self-compile) | OK (~seconds) | OK |
| SSA-compiled s32-as assembling 66K-line file | OK | OK |

**Stage-level bracketing** (corrected with signal-based probe):

| Stage | Behavior | Notes |
|-------|----------|-------|
| `-1` (no cache) | **WORKS** — makes progress | Was misidentified as "hang" — just very slow (retranslates every block) |
| `-2` (block cache) | **HANGS** at PC=0x0002CAA0 (`ssa_build_cfg`) | Block cache is the trigger |
| `-3` (+ inline lookup) | HANGS | Same root cause as stage 2 |
| `-4` (+ superblock) | **HANGS** at PC=0x00037038 (`hcg_phi_copies`) | Different function but same pattern |

Flags that do NOT help: `-R`, `-P`, `-S`, `-I`, and all combinations.
The bug is in the **block cache** (translate_block_cached), not the core
instruction dispatch or JIT optimizer.

**Analysis:**

- The sharp cliff between 133M (0.13s) and 153M (infinite loop) indicates
  a hard trigger, not gradual slowdown.
- gen1 (tree-walk-compiled, 184KB) compiles s12cc.c fine on dbt (all stages).
  gen2 (SSA-compiled, 268KB) hangs on stages 2+. Same source code, different
  machine code.
- SSA codegen patterns: spill-everything ldw/stw, PHI parallel copies
  (push/pop sequences), more basic blocks with branches.
- Small SSA-compiled programs run fine on dbt. Only gen2 at scale triggers it.
- Stage 2 and 4 hang at different PCs/functions, suggesting the cached block
  translations diverge from correct execution at different points depending
  on which blocks happen to be cached first.

**Narrowing — trigger pattern (lexer/pp base + calloc + struct arrow):**

The trigger requires BOTH a large code base (~1600 lines of lexer/pp) AND a
specific pattern. With lexer+pp as base code:

| Pattern | dbt |
|---------|-----|
| `sizeof(struct Node)` only | OK |
| `n->kind = kind` only (no alloc) | OK |
| `calloc(1, 76)` + raw cast `*((int*)n) = kind` | OK |
| `get_node()` returning `Node*` + `n->kind = kind` | OK |
| `calloc(1, sizeof(Node))` + `n->kind = kind` | **HANG** |
| `malloc(sizeof(Node))` + `n->kind = kind` | **HANG** |
| Two function calls without struct | OK |

Each piece alone works. `malloc/calloc + struct->member` combined hangs.
Raw pointer cast with the same calloc call works — only the struct `->` path
through the compiler triggers it.

Without the lexer/pp base code (~1600 lines), the same calloc+arrow pattern
works fine. The base code puts gen2 in a state where the pattern triggers.

**Critical test — gen1 vs gen2:**

```
gen1 (tree-walk compiled) + test_combo.c + dbt → OK
gen2 (SSA compiled)       + test_combo.c + dbt → HANG
```

Same compiler source, same emulator, same input. Only difference: gen2's
machine code was generated by the SSA backend. This suggests the SSA codegen
produces subtly incorrect machine code that manifests as divergent behavior
between emulators. slow32-fast may tolerate the bug (e.g., a wrong value that
doesn't affect control flow on fast's memory layout), while slow32-dbt diverges
into an infinite loop.

**Probe diagnostics** (added 2026-02-20):

Signal-based probe added to slow32-dbt (`-q` flag): SIGALRM fires every N
seconds and prints cpu->pc via async-signal-safe write(). This works even when
the JIT code never returns to the dispatch loop (the signal interrupts the
native code).

Stage 4 stuck PC: `0x00037038` in `hcg_phi_copies` (PHI elimination codegen).
The code at this address is `stw fp+-300, r1` — storing the return value of
`cg_s()` (string output). The enclosing loop pushes PHI argument values via
`hcg_into()` + `cg_s()`. This is a while loop that traverses PHI nodes.

Stage 2 stuck PC: `0x0002CAA0` in `ssa_build_cfg` (SSA CFG construction).
Different function than stage 4, suggesting the block cache corruption affects
different code paths depending on cache layout.

In both cases: SP/FP/LR are constant across all probes = the loop is tight,
never calling deeper or returning. r1=0 (stage 4) or r1=1 (stage 2).

**Hypotheses (updated with probe data):**

1. **Block cache hash collision / stale block**: The block cache (used in
   stages 2-4) may serve a stale or incorrect translated block for a guest
   PC due to a hash collision or invalidation bug. The cached block jumps
   to the wrong target, creating the loop. Stage 1 (no cache) always
   retranslates fresh, so it never hits this. **Leading theory.**

2. **Block chaining mislink**: When the dbt chains blocks (direct jump from
   one translated block to the next), a chaining patch may link to the wrong
   target after a cache eviction or when two blocks share the same hash slot.

3. **SSA codegen + block cache interaction**: The SSA backend produces many
   small basic blocks with frequent branches (more blocks than tree-walk
   codegen). This increases cache pressure and collision probability, making
   a latent cache bug manifest only at scale with SSA code.

4. ~~dbt instruction emulation bug~~ — ruled out. Stage 1 (same decode
   loop, no cache) works fine.

**Root cause found (2026-02-20):**

`cache_insert()` in block_cache.c used linear probing to find an empty hash
table slot but had **no guard against a full table**. The hash table had
`BLOCK_CACHE_SIZE=4096` slots, but the block pool allowed `MAX_BLOCKS=8192`
entries. When a program with >4096 unique basic blocks was run, `cache_insert`
looped forever scanning for a NULL slot that didn't exist.

The SSA codegen creates many small basic blocks (~5897 for s12cc), easily
exceeding 4096. The tree-walk codegen creates fewer, larger blocks, staying
under the limit. This is why gen1 worked but gen2 didn't — and why only
stages 2+ (which use the block cache) were affected.

**Fix:**

1. Added `cache_needs_flush()` — returns true when load factor exceeds 75%
2. Added pre-translation check in `translate_block_cached()` to flush before
   the hash table fills up
3. Bumped `BLOCK_CACHE_SIZE` 4K→128K and `MAX_BLOCKS` 8K→128K
4. Made `block_cache_t` static (BSS) to avoid 3MB+ stack allocation

**Verification:**

- 4K cache + guard: gen2 selfhost fixed point proven (gen2.s == gen3.s)
- 128K cache + guard: gen2 selfhost fixed point proven
- Full stage05 test suite: 22/22 pass

---

## Section B: Active Correctness / Conformance Gaps

### Stage 2: Forth Assembler (`asm.fth`)

### 7. [INCONSISTENCY] PC-Relative Reference Points
The reference point for PC-relative offsets differs between instructions:

- `JAL` (0x40): Relative to `PC`.
- `BEQ/BNE/...` (0x48+): Relative to `PC + 4`.

While the assembler compensates for this in `PARSE-TARGET` vs `PARSE-BTARGET`, it is an inconsistent design that complicates manual assembly and debugging.

### Stage 6: Subset C Archiver (`s32-ar.c`)

### 12. [NARROWED] Stage02 `s32-ar.c` Needs Full Command Coverage
The Stage02 subset archiver (`selfhost/stage01/validation/s32-ar.c`) now supports bounded multi-member create and real `rc` replace-on-existing behavior with basename matching.

Remaining gap:

- Expand command surface and parity checks for `d/m/v/p` paths before Stage02 can be considered complete.

### Stage 8: Subset C Compiler (`cc-min-pass1.c`)

### 21. [FIXED] Caller-Side Argument Limit
Stage02 `cc-min-pass1.c` now handles calls with more than 8 arguments by:

- loading register arguments (`r3-r10`) from a temporary argument block
- re-packing overflow arguments to caller stack in ABI order (`arg9` at `sp+0`, `arg10` at `sp+4`, etc.)
- cleaning up caller stack space after call

Function prologues now also materialize parameters `9+` from caller stack (`fp+0`, `fp+4`, ...)
into local parameter slots, so both caller and callee sides agree for `>8` arguments.

### 23. [FIXED] Comma Operator and `for` Loop Expressions
Stage02 `cc-min-pass1.c` now parses comma-separated expression lists in all three `for`
clause slots (init/cond/step). This enables idioms like:

- `for (i = 0, j = 10; i < n, j > 0; i = i + 1, j = j - 1) { ... }`

Validation: targeted stage02 test returns expected value for mixed init/cond/step lists.

### Stage 13: Stage 07 (`selfhost/stage07/`)

### 31. [FIXED] stage07 fixed-point fails — regalloc bug from compare-and-branch fusion

**Status as of 2026-05-09**: `selfhost/stage07/run-tests.sh --fixed-point` passes
48/48, including the gen2 == gen3 byte-identical compare. The 2026-05-08 analysis
below correctly localized the surface symptom (gen1_cc miscompiles s12cc.c such
that `n` in `hl_stmt` has too short a live interval), but the root cause turned
out to be upstream of regalloc: parser local `{0}` initializers were leaving
unwritten fields uninitialized in locals (see commit `300f5833`, "zero-fill unset
fields in local {0} initializers"). Whichever struct inside the live-range path
relied on `{0}` was getting stale stack bytes, which then perturbed the live
interval scan. With `{0}` now zero-filling, the previously-corrupt path computes
`n`'s interval correctly and the spill survives.

The historical bisect notes are retained below for future reference — they
identify the *visible* miscompilation but not the actual upstream cause.

---

**Status as of 2026-05-08 (later)**: Codex's `bd04478f` lex_next dodge
has been reverted (`50b468f3`) so the symptom now surfaces honestly:
gen1 builds, fp-gen2 builds, but `fp-gen2.s32x` errors out with
`s12cc:176: expected token 51 got 0` (rc=10) when asked to compile
`s12cc.c` for fp-gen3 — the gen3 compile never produces output, so
the gen2==gen3 byte comparison is never reached.  The bug is **not**
"gen2 ≠ gen3 by N lines"; it's "gen2's compiler is internally
miscompiled and can't lex its own source."

**Diagnostic harness landed in `68dd34a6`**: `selfhost/stage07/diff-corpus.sh`

+ a 10-file corpus reproduces the smoking gun in ~1.5 s.  Smallest

signal: `01_return_const.c` (`int main(void){return 0;}`) — fp-gen2's
output drops the `addi r1, r0, 0` that `cc.s32x` and `gen1_cc.s32x`
both emit (they're byte-identical for this input).  The bug is purely
in fp-gen2 (gen1_cc's compile of s12cc.c miscompiles some function
inside s12cc.c that fp-gen2 then runs incorrectly).

**Don't-NOP probe (2026-05-08)**: patched `ra_extend_fused_cmp` to
keep the live-range extension but skip the `h_kind[cmp] = HI_NOP`
and intermediate-COPY-NOP lines.  Re-ran `--fixed-point`: same
symptom, same `expected token 51 got 0`, same 10/10 DIFFER on the
corpus, same 10-line missing-`addi r1, r0, 0` on `01_return_const`.
**The bug is not in the NOPing logic.**  Combined with the earlier
"force `hcg_identify_fusions` to early-return" experiment also
failing to restore the gate, this confirms ISSUES.md's hint:
**something between `7b9e1405` and HEAD compounds with (or
independently triggers) the same surface.**

Next bisect target: between `7b9e1405` (the fusion commit, where
the symptom first surfaces) and `be1514b4` (last commit to rebuild
the checked-in `cc.s32x` reference).  Likely suspects in that range
that touch HIR/regalloc/codegen:

- `e92607d4` HIR-codegen global-init byte/element semantics
- `f5cde4d3` register compiler-generated temp allocas with hl_ainst
- `83fc86ab` mem2reg false-rejection for allocas + verifier
- `3b865b34` hir_opt: promote single-store allocas (trivial mem2reg)

**Bisect attempt (2026-05-08, third)**: ran
`git bisect run /tmp/bisect-step.sh --disable-fusion` over the range
`cc06e0a98..df24ca02` (54 commits). First-bad: **`874483ff`** "Extend
stage07 aggregate init and PP support". But the failure mode at
`874483ff` is *different* from HEAD's symptom:

| commit | mode | observation |
| --- | --- | --- |
| `cc06e0a98` (good) | — | fp-gen2 builds, `addi r1, r0, 0` present |
| `874483ff` (first-bad) | gen1_cc parser crash | `s12cc:138: expected token 54 got 1` building fp-gen2 |
| `e92607d4` | gen1_cc PHI overflow | `s12cc: too many phi args` building fp-gen2 |
| `fafd57f1` (HIR_MAX_PARG bump) | emission bug | fp-gen2 builds, **but missing `addi r1, r0, 0`** |
| `df24ca02` (HEAD) | emission bug | same as fafd57f1 |

So `874483ff` is the first commit where the bisect script's BAD
predicate fires, but several distinct regressions are stacked in
this range:

1. **`874483ff`** changed `ps_ginit_count` semantics (element-count
   → byte-count) and `ps_ginit_pool` (element-stride → one byte per
   slot).  It updated `codegen.h:gen_data` but missed
   `hir_codegen.h:gen_data` — fixed at `e92607d4`.  However, the
   commit also touched `parser.h` (+293 lines) and `pp.h` (+94
   lines); the gen1_cc parser-crash *might* live in those rather
   than the byte-semantic miss.
2. **`e92607d4`** fixed the byte/element issue in `hir_codegen.h`
   but was masked by a `HIR_MAX_PARG=8192` overflow when self-compiling.
3. **`fafd57f1`** bumped `HIR_MAX_PARG` to 32768, unmasking the
   *emission bug* — the gen1_cc miscompilation of s12cc.c that drops
   `addi r1, r0, 0` from fp-gen2's `main`.

The emission bug is therefore *not* introduced at `fafd57f1` — that
commit is just numeric.  It's latent in earlier code (probably
something in the `874483ff..e92607d4` range or earlier still) and
only became observable once gen1_cc could finish self-compilation.

**Why the coarse bisect can't find it**: the BAD predicate
("fp-gen2 not built OR fp-gen2 missing addi") fires for both crash
and emission failures.  Across `874483ff..e92607d4`, gen1_cc cannot
build fp-gen2 (different reasons — parser limits, phi overflow), so
the emission bug is unobservable.

**Next angle**: instead of bisecting, do a *differential code path*
analysis on gen1_cc compiling some single function from s12cc.c.

- Identify which function (or functions) gen1_cc miscompiles by
  diffing fp-gen2.s against the cc.s32x-built reference.
- The session log noted `hl_stmt` lost a parameter spill — that's a
  good first target.  Ditto for whichever function emits `addi
  rN, r0, 0` for `return 0;` (likely `cg_iconst` or `gen_return`
  inside `s12cc.c` — find by grep).
- With the suspect function isolated, build a minimal C program
  that exercises only that function's pattern, and compare gen1_cc's
  output to cc.s32x's.  If gen1_cc miscompiles even a stripped-down
  version, you have a reproducer that doesn't need self-hosting.

**Reusable helper**: `/tmp/bisect-step.sh` (and the in-repo
`selfhost/stage07/bisect-step.sh` it was copied from at this commit)
is now `BISECT_ROOT`-aware so it survives `git checkout` to commits
that don't have it on disk.  Updated comment block documents the
crash-vs-emit caveat.

**Localization (2026-05-08, post-bisect)**: differential analysis on
`hl_stmt` confirms the original session's diagnosis verbatim — the
bug is in regalloc, not in the byte/element mismatch from `874483ff`.

Side-by-side dump of `hl_stmt`'s prologue, both compiles of the
identical `s12cc.c@HEAD`:

```
# cc.s32x compiled (REFERENCE — the spill survives)        # gen1_cc compiled (fp-gen2 — n is clobbered)
hl_stmt:                                                   hl_stmt:
    addi r29, r29, -216                                        addi r29, r29, -204
    ... callee-saves ...                                       ... callee-saves ...
.L8171:                                                    .L8171:
    addi r11, r3, 0          # r11 = n                         addi r11, r3, 0          # r11 = n
    stw r30, r11, -12        # SPILL n -> fp-12                seq r12, r11, r0         # !n test (no spill emitted)
    ldw r11, r30, -12        # reload                          ...
.L8174:                                                    .L8176:
    ldw r16, r30, -12        # n always reloaded              lui r1, %hi(hl_struct_ret)
    addi r15, r16, 52                                          ldw r17, r1, %lo(hl_struct_ret)
                                                               xori r11, r17, 0         # r11 CLOBBERED — was n
                                                               sne r11, r11, r0
```

The reference codegen spills `n` to fp-12 immediately and reloads on
every use, so the `&&`-chain intermediate (the `xori …` materializing
`hl_struct_ret`) freely overwrites r11 without losing `n`.  fp-gen2
keeps `n` only in r11, then assigns `xori`'s result to r11 inside the
&&-chain, clobbering `n`.  When the `else if (n->lhs)` arm runs, it
reads `n->lhs` from a corrupt r11 — sees 0 — falls through to the
no-value `else` arm and emits `HI_RET, src1=-1`, producing fp-gen2's
empty `main` (no `addi r1, r0, 0`).

So the `iconst_use: total=0` symptom is not lowering dropping the
ICONST — it's the ND_RETURN path emitting a *void* RET because the
n-corruption sends control down the wrong if/else arm.

**The miscompilation is gen1_cc's compilation of hir_regalloc.h**
(or a function it calls).  Specifically, gen1_cc must miscompile
either `ra_compute_ends` (live-range scan + `ra_extend` + cross-block
`ra_backprop`) or `ra_linear_scan`, in such a way that `n`'s live
interval is *too short* — short enough that linear-scan releases
r11 mid-function and reuses it for the &&-chain intermediate.  cc.s32x's
copy of the same source computes the long interval correctly.

**Why fusion-disable didn't help**: `ra_extend_fused_cmp` reads
`hcg_brc_fuse[]` and is a real no-op when the array is empty (the
fusion-disable patch confirmed via `BISECT-INFO` that it cleared the
array).  But the bug isn't in `ra_extend_fused_cmp`; it's in the
*regular* live-range path that runs unconditionally.  The fact that
`hl_stmt` has no fused compares in this trace (line `seq r12, r11,
r0; beq r12, r0, .L8292` — separate seq+beq, not a fused beq) makes
this concrete: fusion isn't even firing here, yet the bug is.

**Next angle**: instead of bisecting compiler commits, instrument
gen1_cc and the reference cc.s32x to dump live-interval `[start..end]`
for each value in `hl_stmt`.  Diff the dumps; the values whose
intervals differ are the ones whose regalloc decision changed.
Then walk back to whichever ra_* function computed those intervals —
if `ra_extend` saw fewer uses in fp-gen2, the bug is in the source-of-uses
scan (likely how operand references are walked); if `ra_extend` saw
the same uses but `ra_iend` ended up smaller, the bug is in `ra_extend`
itself.

A `--dump-intervals` flag on s12cc would localize this in one run
without re-bisecting.

Alternative low-cost workaround: emit an unconditional spill+reload of
every parameter at function entry (matching what cc.s32x's codegen
does today).  This makes the regalloc bug invisible because params
always go through stack.  Cost: one stw + one ldw per param at entry,
plus one ldw per use.  Acceptable as a stop-gap if root-causing the
regalloc bug stays expensive.

**Caveat about the cc.s32x reference**: `selfhost/stage07/cc.s32x`
is a checked-in binary last rebuilt at `be1514b4`.  Many commits
since then have changed `s12cc.c` and the compiler internals, so
cc.s32x is an *older version* of the compiler — not a fresh
host-LLVM build.  It's still useful as a reference (it predates
the bug), but it disagrees with `gen1_cc.s32x` on more complex
corpus inputs (5/10 in our corpus) for benign reasons (different
versions of the same source), not the gen2 miscompilation.

---

**Original session notes follow.**

Codex's commit `bd04478f` adds a hand-written
fast path in `lex_next` (whitespace + string/char literals) so gen2 now
**builds** — the visible "expected token 56 got 0" error from the prior
session is gone.  The fixed-point gate still fails (47/48): gen2 ≠ gen3.
The Codex change is a workaround for the symptom, not the root-cause fix.

**Root cause (bisected)**: `git bisect` between `ce960027` (good, 48/48)
and `bd04478f` (bad, 47/48) using `selfhost/stage07/run-tests.sh
--fixed-point` lands on:

```
7b9e1405 Add compare-and-branch fusion and fallthrough elimination to s12cc
```

The commit added:

- `hir_burg.h:hcg_identify_fusions` — marks BRC instructions whose
  condition is a single-use comparison, and their intermediate COPYs.
- `hir_regalloc.h:ra_extend_fused_cmp` — extends the fused comparison's
  operand live ranges to the BRC position, then NOPs the comparison
  (and intermediate COPYs).
- `hir_codegen.h` — direct beq/bne/blt/... emission for fused BRCs.

The live-range extension + NOP-rewrite has a soundness bug: many later
functions stop spilling parameters/locals.  Visible symptoms in
`fp-gen2.s` and `fp-gen3.s`:

- `hl_stmt`: `n` (the `Node *` parameter) is no longer spilled at
  `fp-12`.  Without the spill, `n` is reused-then-clobbered for the
  `n->lhs && hl_struct_ret && ty_is_struct(...)` short-circuit chain,
  and the `else if (n->lhs)` path reads `*(0+52)` instead of
  `*(n+52)`.
- `int main(void) { return 0; }` (and many other simple programs):
  the `addi r1, r0, 0` constant load for the return value is missing.
  Stats show `hir_burg_select: total=1` and `hir_iconst_use: total=0`
  where cc.s32x (host-LLVM build, same source) reports `total=2` /
  `total=1`.  Same source, different runtime regalloc decisions.

**Confirmation experiment**: forcing `hcg_identify_fusions` to early-return
(no candidates marked, so `ra_extend_fused_cmp` is a no-op and codegen
falls back to the unfused BRC path) does **not** restore the gate at
HEAD.  Reading: subsequent commits between `7b9e1405` and HEAD compound
with the original bug, or rely on fusion working correctly.  The clean
fix is to make `ra_extend_fused_cmp` sound rather than to disable it.

**Files changed in 7b9e1405** (start here):

- `selfhost/stage07/hir_burg.h` (`hcg_identify_fusions`, +81 lines)
- `selfhost/stage07/hir_regalloc.h` (`ra_extend_fused_cmp`, +53 lines)
- `selfhost/stage07/hir_codegen.h` (HI_BRC fusion-aware emission, +134 lines)

**What's likely wrong**: `ra_extend_fused_cmp` runs after
`ra_compute_ends` but before `ra_linear_scan`.  Extending the
comparison's *operand* live ranges to the BRC position is necessary,
but the comparison itself becoming HI_NOP changes the live-range layout
that `ra_compute_ends` already produced for everything that surrounded
it.  Likely candidates:

- The comparison's own value (the SEQ/SNE/... result) may still appear
  as a use somewhere `ra_compute_ends` recorded but
  `ra_extend_fused_cmp` doesn't account for.
- Intermediate-COPY NOPing changes the dependency chain from the
  comparison to the BRC — anything downstream computed from the
  pre-NOP state of `bg_uses` / `ra_pos` / live ends becomes stale.
- `ra_pos[BRC]` is read for `brc_pos` but other instructions' live
  ranges that incidentally cross the now-NOPed comparison may not be
  re-extended even though they should be.

**Reproducer**:

```bash
selfhost/stage07/run-tests.sh --emu tools/dbt/slow32-dbt --fixed-point \
    --keep-artifacts
# → FAIL: stage07 (47/48 tests passed, 1 failed)
WD=$(ls -dt /tmp/selfhost-v2-stage07.* | head -1)
diff $WD/fp-gen2.s $WD/fp-gen3.s | head
# → many `< addi r1, r0, X` lines (gen3 missing constants gen2 has)
```

Smaller cross-check: any host-built `cc.s32x` and stage06-built
`gen1_cc.s32x` produce identical output for `int main(void) { return 0; }`,
but `fp-gen2.s32x` (gen1's compile of s12cc.c) drops the `addi r1, r0, 0`.

**Bisect command (preserved for re-run)**: see
`/tmp/bisect-helper/run.sh` from the 2026-05-08 session — runs
`run-tests.sh --fixed-point` with a 600 s timeout and grepping
`fixed-point:` for PASS/FAIL.

### Cross-Emulator Sum Verification (2026-05-09)

A full sweep on the Lenovo ARM box rebuilt stages 01..07 under each of
`slow32`, `slow32-fast`, `slow32-dbt`, and the cc-a64-cross-compiled
`dbt-a64`, comparing SHA256 of every output `.s32x` against
`selfhost/sha256sums.md`. Only `slow32-dbt` passed end-to-end. The other
three exposed independent bugs documented below as #41/#42/#43. Verifier
script committed at `selfhost/verify-emu-sums.sh`; per-emulator logs at
`/tmp/verify-emu-sums-<label>/`.

Status as of 2026-05-14: #41 fixed (slow32 getopt). #42 fixed
(slow32-fast cap removed). #43 fixed (3 MMIO ops added to dbt-a64
cross libc, 2026-05-09). #44 fixed (cc-a64 continue-in-switch
miscompile, shared with cc-x64 Bug B, 2026-05-14) — dbt-a64 now
runs the stage02 path end-to-end with byte-identical output to
the native emulator.

**`s32fast-hir` (cc-x64 cross-compiled emulator) sweep — done.**
Stage 7 artifacts produced under `selfhost/stage08-cross-x64/out/s32fast-hir`
on AWS Xeon Platinum 8259CL match the canonical Stage 7 SHA-256s; row
added to `selfhost/sha256sums.md` in commit `30fef05e`. No outstanding
work on the s32fast-hir verification path — future sessions should not
re-run this unless the codegen or libc changes invalidate the hashes.

### 41. [FIXED] `slow32` getopt permutation consumes program flags

**Status**: fixed 2026-05-09 in `tools/emulator/slow32.c:1096` by prefixing
the optstring with `+` (`"+hstrc:b:w:"`), which switches getopt to
POSIX-style first-non-option-stops parsing. Verified by re-running the
verifier on stage02: build under `slow32` now succeeds and produces
bit-identical artifacts (s32-as, s32-ar, s32-ld, cc-min) in 99 s.

**Original symptom**: rebuilding stages with
`SELFHOST_EMU=tools/emulator/slow32` failed at stage02 cc-min link with
cascading `invalid option -- '-'` / `-- 'm'` / `-- 'o'` errors, then
`error: cannot open .../cc-min.s32x` because the linker's
`-o cc-min.s32x` was eaten as host-side options and the output path was
reinterpreted as the s32x to load.

**Root cause**: getopt's default GNU mode *permutes* `argv` to scan past
positional arguments looking for more options — so any `-X`/`--X` token
meant for the guest s32x program (here: `--mmio 64K` and
`-o cc-min.s32x` passed to `s32-ld.s32x`) was consumed by the host loop.
`slow32-fast` (`slow32-fast.c:1513+`) and `slow32-dbt` parse argv
manually and forward unknown flags to the guest, which is why they
don't hit this.

**Reproducer (pre-fix)**:
```bash
cd selfhost/stage02 && make clean
SELFHOST_EMU=$PWD/../../tools/emulator/slow32 make 2>&1 | tail -20
```

### 42. [FIXED] `slow32-fast` produces empty `.s32o` for stage05 Phase-1 `s12cc.s`

**Status**: fixed 2026-05-09 in `tools/emulator/slow32-fast.c`. Default
instruction cap was hard-coded to `10000000000` ("10B instruction limit
for debugging") with no flag to override; assembling stage05's
2.2 MB `s12cc.s` consumes ~32 billion instructions, so the assembler
hit the cap and exited with `rc=24` (1054488 mod 256) before writing
any output. Resolution: default to unlimited (`max_instructions == 0`),
add a `-c <N>` flag to opt back into a cap (matching slow32's
convention). Verified: `s12cc.s32o` produced under fixed slow32-fast is
bit-identical to the slow32-dbt reference (130 s, 32 B instructions).

**Original symptom**: with `SELFHOST_EMU=tools/emulator/slow32-fast`,
stages 01..04 produced bit-identical artifacts but stage05 failed
during `[3/4] Compile compiler` with
`assemble produced no output: /tmp/stage05-build.XXX/s12cc.s`. The
assembler ran for ~40 s, printed
`WARNING: Execution limit reached (10000000000 instructions)`, then
emitted a 0-byte `.s32o`. The build script's exit-code check
(`rc != 0 && rc != 96`) caught the failure but the message
("assemble produced no output") obscured the real cause.

**Reproducer (pre-fix)**:
```bash
cd selfhost/stage05 && make clean
SELFHOST_EMU=$PWD/../../tools/emulator/slow32-fast \
  SELFHOST_TIMEOUT=2400 make 2>&1 | tail -20
# WARNING: Execution limit reached (10000000000 instructions)
# assemble produced no output: /tmp/stage05-build.XXX/s12cc.s
```

### 43. [FIXED] `dbt-a64` (cc-a64 cross-compiled DBT) MMIO gap chain

**Status**: three MMIO operations added to `libc_a64/mmio_ring_a64.c`
on 2026-05-09 — root-cause was a deliberately stripped MMIO ring stub,
not a syscall bug. Each fix uncovered the next layer.  The follow-up
`s32-as.s32x` startup hang (tracked separately as #44) was unrelated
to MMIO — a shared cc-a64/cc-x64 codegen bug, not another shim gap.
With #44 also FIXED 2026-05-14, the end-to-end stage02 path under
dbt-a64 produces byte-identical output to the native slow32 emulator,
so this entry is closed.

**Layer 1 — STAT [FIXED]**: original symptom on Forth kernel +
selfhost stage02 was `Error line 0 : cannot stat input file`. Cross
libc's stub returned `S32_MMIO_STATUS_ERR` for STAT. Added handler
that calls `stat`/`fstat` (via newfstatat / fstat syscalls) and
repacks the AArch64 asm-generic `struct stat` (128 bytes) into the
`s32_mmio_stat_result_t` layout.

**Layer 2 — OPEN flag translation [FIXED]**: stat succeeded, then
got `Error line 0 : read error`. OPEN handler was passing
`req->status` (SLOW-32 flags: 0x01 read, 0x02 write, 0x04 append,
0x08 create, 0x10 trunc) directly to Linux `openat` as the flags
arg. SLOW-32 read=0x01 collided with Linux `O_WRONLY=1`, so files
opened "for read" were actually write-only. Added flag translation.

**Layer 3 — SEEK [FIXED]**: open/read worked, but the linker (Forth

+ link.fth, used to link libc archive) failed at `Loading archive:

libc.s32a / Error: cannot read archive header`. Cross libc had SEEK
in its stripped-out set. `AR-READ-AT` in `selfhost/stage01/ar.fth`
calls `REPOSITION-FILE` (Forth seek) before each archive read, so
without SEEK the linker silently dropped libc and emitted hundreds
of `Error: unresolved reloc symbol: strcmp/strtol/strncmp/strchr`
lines, then wrote a malformed `s32-as.s32x`. Added SEEK handler that
calls `lseek`. Bisect was clean: per-file diff against the gcc-dbt
workdir showed all `.s`/`.s32o`/`.s32a` outputs byte-identical except
`link.log` (gcc=6390 bytes vs a64=21103 bytes).

**Cumulative effect**: dbt-a64 produces canonical s32-as.s32x
(83832 bytes, sha 065f0dc9…) on stage02 step 1.  The follow-up
hang on running the freshly-built s32-as.s32x was #44, since
fixed; the full stage02 path now runs end-to-end and matches the
native emulator byte-for-byte.

**Reproducer (now passes)**:
```bash
cat forth/prelude.fth selfhost/stage01/asm.fth - <<'FTH' \
  | timeout 60 selfhost/stage08-cross-a64/out/dbt-a64 forth/kernel.s32x
S" /absolute/path/to/selfhost/stage02/crt0.s" S" /tmp/crt0.s32o" ASSEMBLE
BYE
FTH
# rc=96, no error, /tmp/crt0.s32o is 356 bytes (text=48 data=0 bss=0 syms=2)
```

### 44. [FIXED] `dbt-a64` hangs at startup running `stage02/s32-as.s32x`

**Status**: fixed by `b94598cf` ("inherit continue target across switch",
2026-05-14, originally landed as a cc-x64 self-host fix), verified
on macOS / Apple Silicon 2026-05-14 by rebuilding `dbt-a64` with the
current cc-a64 and running both the original hang reproducer and the
stage02-step-2 bootstrap workflow in a Linux ARM64 container.

**Root cause**: same cc-x64/cc-a64 codegen bug as Bug B in #49.
`selfhost/stage07/hir_lower.h` (symlinked into both
`stage08-cross-x64/` and `stage08-cross-a64/`) was lowering `continue`
inside a `case` inside a `while` to a branch targeting whichever
stale value happened to sit in `hl_cont_blk[hl_loop_depth - 1]` —
typically the function entry block.  `tools/dbt/translate.c` has
several `while (...) switch (...) case OP_X: ... continue;` shapes,
and cc-a64's miscompile of those was producing JIT prologue
re-entry loops on translation paths that only large guests
(stage02/s32-as.s32x) exercise.  Small inputs
(hello_minimal/test1) translate enough blocks via the simple
non-`continue` paths to make progress before any miscompiled site
fires, which is why they ran fine.

**Fix**: ND_SWITCH lowering now inherits the parent's continue
target on switch entry, and ND_CONTINUE fails loudly instead of
branching to a garbage block when there is no enclosing loop.
Validated by a minimal C reproducer that infinite-loops pre-fix and
prints "OK" post-fix.  Because `hir_lower.h` is symlinked into the
a64 cross-compiler tree, the cc-x64-side fix flowed straight in.

**Verification on macOS**:

- `dbt-a64 -v selfhost/stage02/s32-as.s32x` now translates 50
  blocks, reaches `main`, and prints `Usage: s32-as <input.s>
  <output.s32o>` (exit 1) instead of hanging at startup.
- `dbt-a64 selfhost/stage02/s32-as.s32x selfhost/stage02/crt0.s
  /tmp/crt0.s32o` produces a 356-byte object whose sha256 matches
  the native `slow32` emulator byte-for-byte
  (`530b91bafec90932caba5027bf328129f261efb73d3035fa0240adb0caf702db`).
- `hello_minimal.s32x` and `test1.s32x` still run correctly — no
  regression on the previously-working small inputs.

Two small Mac-only portability gaps were also fixed alongside the
verification: `3b2f0df4` declared `getenv` in `cc-a64.c` for
strict-host compilers (Apple clang), and `db130a75` added
`getrlimit`/`setrlimit` wrappers via `prlimit64` to `libc_a64`
(AArch64's asm-generic syscall table has no legacy variants;
`dbt.c`'s `RLIMIT_STACK` raise from `469f8486` needs them).  Neither
was the root-cause fix; both unblocked the rebuild.

**Reproducer (now passes)**:
```bash
cd selfhost/stage08-cross-a64 && make dbt
# Linux ARM64 container (e.g. podman/docker):
./out/dbt-a64 -v selfhost/stage02/s32-as.s32x
# → "Usage: s32-as <input.s> <output.s32o>", exit 1

./out/dbt-a64 selfhost/stage02/s32-as.s32x \
              selfhost/stage02/crt0.s /tmp/crt0.s32o
# → 356-byte /tmp/crt0.s32o, sha256 530b91ba…
```

**Followup (separate issue)**: dbt-a64's `-s` stats output prints
some format strings verbatim (`Time: %.3f seconds`, `Cache
lookups: %lu`, etc.) — integer `%d`/`%u` work but `%f` and `%lu`
don't.  Looks like a libc_a64 `printf` gap, not a JIT correctness
issue.

### 45. [FIXED] `dbt-x64` (cc-x64 cross-compiled) stage-4 reg-cache hang

**Status**: fixed by `a9e65701` ("Fix HIR lowering after terminators",
2026-05-08), verified 2026-05-09. Freshly rebuilding `out/dbt-x64`
under the current cc-x64 and running `./out/dbt-x64
../stage01/hello_minimal.s32x` (default flags = stage 4 + reg cache)
prints `!` and exits 0; previously this configuration spun in a CPU-
bound infinite loop. All other configurations (`-2`, `-3`, `-4 -R`,
`--paranoid`) also pass.

**Root cause**: `hir_lower.h`'s block walker kept lowering non-label
statements after an unconditional terminator (`goto`/`return`/`break`/
`continue`). Ragel-generated state machines emit unreachable
statements after `goto _out`, so cc-x64 produced bogus HIR for
`tools/dbt/translate.c` etc., which only manifested as runaway loops
once the stage-4 register cache extended liveness through back-edge
prewarms. Fix: in `hl_stmt`'s ND_BLOCK loop, skip statements whose
kind is not `ND_LABEL`/`ND_CASE`/`ND_DEFAULT` while
`hl_terminated()` is true (`selfhost/stage08-cross-x64/hir_lower.h:2048`).

**Reproducer (now passes)**:
```bash
cd selfhost/stage08-cross-x64 && make dbt
./out/dbt-x64 ../stage01/hello_minimal.s32x  # → "!", exit 0
```

### Verifier script (`verify-emu-sums.sh`)

Reusable harness for the above. Per-emulator: `make clean && make` each
stage, sha256sum every `*.s32x`, compare against `sha256sums.md`. Caveat:
`.s32x` files are gitignored, so a cascaded build failure leaves the
tree partial — don't rely on `git checkout` to restore. Either back up
artifacts before `make clean` or rebuild with a known-good emulator
afterwards. Live copy: `/tmp/verify-emu-sums.sh` (Lenovo box, 2026-05-09).

### 46. [LIMITATION] stage07 / cc-x64 stack-frame and recursion caveats

**Status**: open / awareness item, 2026-05-09. Not pressing — current
selfhost workloads (s12cc compiling itself, dbt-x64 compiling tools/dbt/)
fit comfortably. Captured here because larger third-party C codebases
(TCC, Lua, etc.) will likely brush against these limits.

**Frame-size scaffolding**: SLOW-32's `addi` immediate is 12-bit signed
(±2047). Stage07 codegen emits `lui+add` scaffolding for prologue /
epilogue / spill-slot offsets above 2047. Confirmed working, but it is
the path that historically misbehaves first when a regression bloats
frames. Watch points:

- `selfhost/stage07/hir_codegen.h` prologue/epilogue offset emission
- spill-slot allocation in `selfhost/stage07/hir_regalloc.h`

**Spill heuristics × frame size**: an earlier regalloc bug spilled
nearly everything, multiplying frame sizes 3–5× (`parse_stmt` went from
592 → 1968 bytes). The deep recursion in s12cc's parser then exhausted
the 256 KB heap-allocated user stack. The bug is fixed, but the
combination is fragile: any change that increases spilling on a
recursive function can re-introduce a "hang" that's actually a stack
overflow. `slow32-dbt` historically masked this (silent corruption);
`slow32-fast` catches it as a clean crash — prefer the latter when
chasing recursion-depth issues.

**256 KB user stack**: the runtime allocates a fixed 256 KB stack at
load time. Deep recursion (TCC's parser, Lua's parser, anything with
heavy AST nesting) can hit it. Recovery: bump the runtime stack size
(linker `--stack-size`) or refactor the offending pass to be iterative.

**Output buffer**: `CG_MAX_OUT` was bumped to 4 MB (stage04) to unblock
stage05; stage07 inherits this. Programs that produce > 4 MB of asm in
a single TU will silently truncate. Not a current concern but worth
noting.

**Not in scope here**: the hardware ISA's 12-bit immediate isn't going
to change. The work item, if/when forced, is making the regalloc spill
less aggressively and/or reducing parser recursion depth in s12cc
itself.

### 48. [FIXED] cc-a64 PHI codegen clobbered `r_status` in mmio_process SEEK path

**Status**: fixed 2026-05-15 in `hir_codegen_a64.h:hx_phi_copies` by
skipping dead PHIs (those whose `ra_iend[i] <= ra_pos[i]`).  The
`fflush(0)` workaround in `s32-fast-x64.c:OP_MMIO_SEEK` has been
removed.  Originally surfaced 2026-05-09 while sweeping
cc-a64-cross-compiled `s32fast-hir` across stages 1-7 (stage02 step 2
hung running stage02's freshly-built `s32-as.s32x`).

**Symptom**: under cc-a64-built `s32fast-hir` only, stage02 `s32-as.s32x`
went into an infinite loop in the alignment-pad write at `s32-as.c:909`
(`while (((uint32_t)ftell(g_out) & 3u) != 0) fputc(0, g_out)`). The
output file grew unbounded (~250KB-7MB) with valid header bytes
followed by an infinite zero-fill. gcc-built `slow32-fast`, gcc-built
`slow32-dbt`, and `tools/emulator/slow32` all ran the same
`s32-as.s32x` correctly.

**Root cause**: not actually regalloc — the regalloc was correct.
Standard SSA construction (Cytron-style placement at iterated
dominance frontiers) introduces PHIs for every variable stored on any
incoming edge, regardless of whether the joined value is ever read.
In `mmio_process`, the SEEK arm stores to locals like `pos`, `whence`,
`dist` that are never read after the inner `if (pos == -1)` join, so
the post-join block gets dead PHIs for those locals.

The regalloc correctly sees these PHIs as dead (`ra_iend == ra_pos`)
and reuses their dst registers for other live values.  But
`hx_phi_copies` still emitted parallel-copies for them anyway,
writing each dead PHI's incoming value into the shared dst register
— which clobbers the live value the regalloc placed there.

For the SEEK path specifically: a dead PHI for `whence` and one for
the lseek raw return both share register `W0` with the live r_status
PHI chain.  At the inner `if (pos == -1)` join, the codegen emitted
`mov w0, w1` (dead-PHI for `pos` raw) and `mov w0, w21` (dead-PHI for
`whence`) right after the live r_status PHI's copy, overwriting it
with `whence`.  Several PHI levels later that corrupted value reached
the response-write block; on the first iteration it happened to read
back as `1` (matching `next_head` only by coincidence — the bug isn't
register-aliasing with `next_head`, it's `whence == 1` for `SEEK_CUR`,
which is what the assembler uses).

**Fix** (`hir_codegen_a64.h:1295` and surrounding): in the parallel-copy
collection loop, skip PHIs where `ra_iend[i] <= ra_pos[i]`.  The
regalloc has already proven these have no users, so their move is
pure dead code with a register-clobber side effect.  Skipping makes
the codegen consistent with the regalloc's view.

cc-x64's sibling `hx_phi_copies` doesn't have this bug because it
materializes through a stack push/pop sequence rather than direct
reg-to-reg moves — the dead-PHI dst is still written but the live
value's storage isn't shared (it's pushed first, popped to the live
dst last).  The a64 codegen's greedy reg-to-reg fast path is what
exposed the issue.

**Reproducer (confirms fix)**:
```bash
cd ~/slow-32/selfhost/stage08-cross-a64 && make s32fast
cd ~/slow-32 && echo -e '.text\n.global _start\n_start:\n    halt' > /tmp/min.s
selfhost/stage08-cross-a64/out/s32fast-hir \
    selfhost/stage02/s32-as.s32x /tmp/min.s /tmp/min.s32o
# Now: rc=0, 108-byte output, byte-identical to gcc-built slow32 reference
# (sha256 b5a9b2e7271f9a0b1dcd68a17e5f4cc93c83e1dfada2f2f1d9bdfd965734274b).
```

### 49. [FIXED] `dbt-x64` (cc-x64 cross-compiled) stage02 — all `-1`..`-4` modes pass on Linux with 64MB RLIMIT_STACK

**Status as of 2026-05-14 (later 4)**: investigation resolved into
four cc-x64 / shim / environment issues, all four addressed:

  - Bug A: MMIO shim gaps (STAT/SEEK/OPEN flags). FIXED in 40ef705f.
  - Bug B: cc-x64 miscompiles `continue` inside `case` inside `switch`
    inside `while`. ROOT-CAUSED and FIXED in b94598cf
    (`selfhost/stage07/hir_lower.h`).  The `ND_SWITCH` lowering was
    bumping `hl_loop_depth` (to make `break` work) without setting
    `hl_cont_blk[]` at the new depth, so `continue` read whichever
    stale value was at that index — often the function entry block.
    Fix inherits the enclosing loop's continue target on switch entry
    and hardens the ND_CONTINUE check to fail loudly instead of
    branching to a garbage block when there is no enclosing loop.
    Validated by a minimal C reproducer that infinite-loops pre-fix
    and prints "OK" post-fix. Earlier use-site workarounds (8884f7a3,
    f124c661) are now redundant for this shape but left in place; they
    will be removed once the dust settles.
  - Bug C: `superblock_enabled = true` SEGV.  RE-DIAGNOSED 2026-05-14
    as **stack exhaustion**, not a cc-x64 codegen bug.  Caught with
    gdb-multiarch + qemu-x86_64 user-mode emulation: the crash is
    inside a function prologue (`sub $0x7f0, %rsp; mov %rbx, -0x7b8(%rbp)`)
    writing to a stack address below the bottom of the mapped stack
    region.  Setting `qemu-x86_64-static -s 67108864` (64MB stack)
    makes every `-4` mode pass on the asm.fth + stage02/crt0.s
    reproducer (sha matches the canonical 530b91ba… bootstrap).
    On real Linux the equivalent fix is the 469f8486 setrlimit
    (`RLIMIT_STACK = 64MB at startup`) — but that runs from the
    guest binary, while qemu user-mode allocates the host stack at
    qemu startup time and doesn't honor a later `setrlimit` from
    inside.  Earlier "Bug C" symptoms on test1.s32x were actually
    Bug D's narrow-load corruption presenting at a different address
    (memory-layout-dependent surface), so they cleared once Bug D was
    fixed.  No outstanding cc-x64 work for Bug C.
  - Bug D: `peephole_enabled = true` triggered an independent cc-x64
    miscompile in `nop_compact_x64`'s displacement fix-up.  ROOT-CAUSED
    and FIXED in f7f7725f (`selfhost/stage08-cross-x64/hir_codegen_x64.h`):
    the SIB+ALU fold pass fused single-use SIB-form HI_LOADs into a
    32-bit memory-operand `add reg, [base+idx*scale]` regardless of
    the load's element width.  For `(int32_t)uint16_t_array[i]` that
    produced a 4-byte dword load — which read the next uint16 entry
    as garbage high bits and, on the nop_compact_x64 hot path,
    corrupted JIT cache displacements by ≈ +0x60000.  Fix mirrors
    the narrow-load guard already present at the frame-relative
    fold site (line 970-972) onto the SIB+ALU fold (line 2266+):
    char/short loads now decline to fuse and route through the
    regular SIB load path which emits `movzx_rm{8,16}_sib` /
    `movsx_rm{8,16}_sib` correctly.  Use-site workaround in
    `tools/dbt/translate.c` nop_compact_x64 (887414ea patch 3) is now
    redundant and removed in 9629758f; the other two patches in
    887414ea (Phase 3 rel8 restore, Phase 5 patch_site save) are
    real correctness fixes and stay.

  - Tangential cc-x64 codegen fix not on the dbt-x64 critical path
    but caught by the same shape-search: the RMW fold (STORE addr,
    ADD(LOAD(addr), ICONST) → `addl $imm, disp(%base)`) had the same
    missing narrow-type guard.  For `uint8_t`/`uint16_t` field
    increments cc-x64 was emitting a 32-bit `addl r/m32, imm` writing
    4 bytes to a 1- or 2-byte field, silently clobbering 1-3
    adjacent struct bytes.  Subtle: the corruption only became
    visible when the overwritten bytes were observably different
    from what they'd be after a +1 byte add propagated carries —
    typical struct layouts with following uninitialized padding
    happened to look correct.  Fixed in the same general area as
    the SIB+ALU narrow-load guard.

**Mode-by-mode after Bug A + B + D fixes + Bug C re-diagnosis**:

| dbt-x64 mode | guest input          | rc  | output                                         |
| ---          | ---                  | --- | ---                                            |
| `-2`         | stage02/crt0.s       | 96  | 356 bytes ✓                                    |
| `-3`         | stage02/crt0.s       | 96  | **356 bytes ✓ (fixed by f124c661)**            |
| `-1`         | stage02/crt0.s       | 0   | `DBT: Memory fault at PC=0x7280, addr=0x48` (clean) |
| `-4` / `-5`  | stage02/crt0.s       | 96  | **356 bytes ✓** (needs 64MB stack — qemu user-mode emulation requires `-s 64M`; native Linux uses 469f8486's RLIMIT_STACK) |
| `-4 -S`      | stage02/crt0.s       | 96  | 356 bytes ✓ (Bug D fixed in f7f7725f)          |
| `-4 -P -S`   | stage02/crt0.s       | 96  | 356 bytes ✓                                    |
| `default`    | stage01/crt0_minimal.s | 96 | 356 bytes ✓                                   |
| gcc `slow32-dbt` | stage02/crt0.s   | 96  | 356 bytes ✓ (reference)                        |

**Feature bisection for `-4` crash** (after Bug D fix in f7f7725f
and 64MB stack):

| flags relative to `-4` default | result |
| --- | --- |
| (default)            | WORKS |
| `-S`                 | WORKS |
| `-R`                 | WORKS |
| `-P`                 | WORKS |
| `-P -R`              | WORKS |
| `-P -S`              | WORKS |
| `-P -R -S`           | WORKS |
| `-R -S`              | WORKS |

→ All eight bisection cells pass.  output sha 530b91ba… is
byte-identical to the canonical bootstrap reference and matches
the in-tree `runtime/crt0.s32o`.

**Bug A — MMIO shim gaps in `selfhost/stage08-cross-x64/libc_x64/mmio_ring_x64.c`** (FIXED, 40ef705f):
the x64 MMIO shim was the dbt-a64 #43 fix's missing twin. Three problems:

  - `OP_MMIO_STAT` returned ERR for both path and fd variants — added
    `stat`/`fstat` calls and repacking of the Linux x86-64 kernel
    `struct stat` byte layout into `s32_mmio_stat_result_t`.
  - `OP_MMIO_SEEK` was unimplemented — wired up to `lseek` with the
    guest-supplied whence/distance.
  - `OP_MMIO_OPEN` passed `req->status` (SLOW-32 flags: 0x01 read /
    0x02 write / 0x04 append / 0x08 create / 0x10 trunc) directly to
    Linux `open(2)` — a guest R/O open became Linux `O_WRONLY`.
    Translation table added.

After Bug A's fix the `-2` mode produces the expected 356-byte
output, so the original "silent miscompile" framing was a host-I/O
failure, not a JIT correctness bug.

**Bug B — cc-x64 miscompiles `continue` in `tools/dbt/translate.c`** (WORKED-AROUND, 8884f7a3):
three sites where `continue` produced wrong control flow under cc-x64:

  - `reg_alloc_prescan`: `continue` inside `case OP_JAL` of a `switch`
    inside a `while` jumped back into the function init block
    (re-running prologue with scratch regs already reused), instead
    of restarting the while iteration. Reworked to a
    `pc_already_advanced` flag + `break` out of the switch, gating
    the post-switch `pc += 4` increment.
  - Back-edge prewarm in `translate_block` and the `retry_translate`
    copy: the `if (!(warm & (1u<<r))) continue;` chain miscompiled
    into reusing the same reg-cache slot index across iterations,
    corrupting the loop_regs snapshot. Inverted into nested
    `if (warm & (1u<<r)) { ... }` so the control flow is
    straight-line.

After Bug B's workaround, `-1` no longer SIGSEGVs (now clean
memory-fault diagnostic). The `-3/-4/-5` SIGSEGV remains: crashes
in `translate_block_cached` while copying the back-edge register-cache
snapshot, with a corrupted loop/local index — same cc-x64 codegen
family (likely another `continue`-shaped or for-loop iteration bug),
distinct surface.

**Comparison to #44**: as of 2026-05-14 dbt-a64 has overtaken
dbt-x64 on the stage02 path — once cc-a64 picked up the shared
`hir_lower.h` Bug B fix (continue-in-switch), dbt-a64 runs
`s32-as.s32x` end-to-end and produces byte-identical output to the
native emulator (#44 FIXED).  dbt-x64 still SIGSEGVs at `-4`/`-5`
due to Bugs C and D, which surface on cc-x64 codegen paths the
a64 backend doesn't share.

**Reproducer** (unchanged from original):
```bash
cd ~/slow-32 && cd selfhost/stage08-cross-x64 && make dbt && cd ../..
WORK=$(mktemp -d)
cat forth/prelude.fth selfhost/stage01/asm.fth - <<FTH \
    | timeout 60 selfhost/stage08-cross-x64/out/dbt-x64 -2 forth/kernel.s32x \
        > "$WORK/log" 2>&1
S" selfhost/stage02/crt0.s" S" $WORK/crt0.s32o" ASSEMBLE
BYE
FTH
# -2 now: rc=96, /tmp/.../crt0.s32o is 356 bytes
# default (or -3/-4/-5): rc=139, SIGSEGV in translate_block_cached
```

**Remaining work**:

- Bug C (superblock crash): localise the cc-x64 miscompile in
  `translate_branch_common`'s `can_extend` path (translate.c:3266+),
  or somewhere downstream of it that only runs when superblocks are
  emitted. Likely another `continue`-style or for-loop iteration
  miscompile.
- Bug D (peephole crash): localise the miscompile in
  `peephole_optimize_x64` (translate.c:3917..4292). 11 `continue`
  sites inside `if`-chains inside `while`. Either turn the pattern
  matcher into a switch-free goto chain, or build a minimal cc-x64
  reproducer for `if (...) { ... continue; } else if (...) {
  ... continue; }` inside `while`, then patch cc-x64.
- Underlying cc-x64 codegen bug for `continue` (in switch/while and
  in chained-early-out loops) remains latent — Bug B is a
  workaround at the use site, not a fix in the compiler.

### 50. [FIXED] cc-a64 (and cc-x64) truncated 64-bit integer literals

**Status**: fixed 2026-05-14.  The bug was where suspected — the
shared lexer accumulated digits into a 32-bit `int val` in
`lex_parse_num` (c_lexer_gen.c).  ULL/LL suffix parsing didn't
exist at all; the type stamp on ND_NUM was always `TY_INT`.

**Fix** (single commit, touches the shared frontend so it applies to
cc-a64, cc-x64, and the SLOW-32 native s12cc):

  - Lexer: widen `val` accumulator to `long long`; add `lex_val_hi`,
    `lex_val_ll`, `lex_val_u` globals; parse trailing
    `L`/`l`/`U`/`u` suffix bytes after the digit loop and set
    `lex_val_ll` when at least two `L`s appear (loose-order
    acceptance: `LLU`, `ULL`, `LuL`, etc. all valid).
  - Parser TK_NUM site: when the lexer reports either `LL` suffix or
    a nonzero hi word, build the node via a new `nd_num64(lo, hi,
    ty)` with `ty = TY_LLONG (+ TY_UNSIGNED)`.  Otherwise plain
    `nd_num(lo)` with TY_INT — keeps every existing call site
    unaffected.
  - pp's TK_NUM emit path (`#define X 123` expansion): explicit
    `lex_val_hi = lex_val_ll = lex_val_u = 0` so stale state from a
    prior 64-bit literal doesn't bleed in.
  - HIR lowering for ND_NUM with TY_LLONG: mirror the ND_FNUM
    native-f64 pattern — alloca 8 bytes, store lo at +0 and hi at +4,
    load as TY_LLONG.  On 64-bit hosts (cc-x64 / cc-a64) the
    codegen's spill-load collapse makes the alloca virtual when the
    value lands in a register.  On slow32 native (no S12CC_X64_HOST)
    the lo/hi pair flows through the existing `hl_hi` side channel.

**Verification**: probe with five literal shapes prints all
correctly:
```
dec=12345678901234   (decimal, > 2^32)
hex=deadbeefcafe     (hex, > 2^32)
neg=-9223372036854775808   (signed min 64-bit, was previously 0)
mask=7fffffffffffffff      (was previously ffffffff)
small=42                    (plain int, regression check)
```

Full cc-a64 test suite (encoder, ELF/obj/crt0 writers, all cc_*
tests, test-toolchain, test-archive) passes in Ubuntu 22.04 ARM64.
cc-x64 compiles cleanly with the shared changes.  dbt-a64 stage02
step 2 byte-match (sha 530b91ba…) preserved.

**Side effect / latent x64 bug now closed**: `tools/dbt/translate.c`
has two 64-bit literals — `0x8000000000000000ull` (sign-bit toggle
in OP_FNEG_D) and `0x7FFFFFFFFFFFFFFFull` (sign-bit mask in
OP_FABS_D).  With the pre-fix lexer, cc-x64 truncated the first to
0 (so `bits ^= 0` was a no-op — OP_FNEG_D returned its input
unchanged) and the second to 0xFFFFFFFF (so OP_FABS_D zeroed the
high half of the double, mangling any double whose magnitude
exceeded ~2^32).  Both now compile correctly.

### 51. [FIXED] Struct-by-value parameter passing miscompiled on cc-x64 and cc-a64

**Status**: fixed 2026-05-15.  Originally surfaced 2026-05-15 while
extending the diff-test corpus (d25_compound_literal_scalar.c)
against gcc on aarch64 and x86_64-linux-gnu.

**Root cause**: callee-side HIR lowering in
`selfhost/stage07/hir_lower.h` `hl_func_lower` didn't have a branch
for struct-typed parameters.  Caller-side already passed the source
struct's address in the arg register (the standard "struct ND_VAR
returns its address" path).  Callee emitted `HI_PARAM(ty=pp->ty, ...)`
with the struct type and a single `HI_STORE(pp->ty, slot, param_reg)`,
which codegen lowered to a 4-byte spill of the *low half of the arg
register* — interpreting the caller's pointer as the first int field
and reading the "second field" from uninitialized stack.  Each
target had different downstream codegen for the truncated value, so
the wrong-value shape differed across cc-a64 (--hir 176, tree-walk
96), cc-x64 (--hir 144), where gcc returns 21.

**Why no existing test caught it**: every prior selfhost struct test
passed structs through `struct foo *` (`hir_test7.c` `add_point`,
`d08_struct_passing.c` `churn`, `test_phase30` `sum_pair`).  The
struct-by-value param shape was never end-to-end tested.

**Fix**: chosen ABI is "caller passes source struct's address in one
arg register; callee copies bytes into the local slot at `pp->offset`
on entry."  The copy mirrors the inline byte-copy loop already used
on the struct-return path (4-byte chunks then 1-byte tail).  Single
new branch in `hl_func_lower`'s param-emit loop:

```c
if (ty_is_struct(pp->ty)) {
    param_ptr  = hi_emit(HI_PARAM, HL_ADDR_TY, ..., phys_idx, NULL);
    local_addr = hl_get_alloca(pp->offset, pp->ty);
    /* copy ty_size(pp->ty) bytes from [param_ptr] to local_addr */
    phys_idx = phys_idx + 1;
}
```

References to `pp` in the body still resolve via the existing
`fp + pp->offset + member_offset` path, so callee mutations stay local
and pass-by-value semantics hold.  No codegen changes — both
HI_PARAM(HL_ADDR_TY) and HI_LOAD/HI_STORE(TY_INT) already work.

**Regression coverage**:
`selfhost/stage08-cross-x64/diff-test/corpus/d31_struct_byval.c` exercises
8 patterns: 2-int struct, 4-int struct, mixed scalar+struct args,
struct with char fields and padding, callee-side mutation isolated
from caller, `swap(p)` struct-return composed with struct-param,
and `swap(swap(p)) == p` nested calls.  All match gcc on both
cc-x64 (qemu-x86_64) and cc-a64 (native aarch64); 31/31 diff-test
entries PASS on each target.

**Implications for Section C #38**: still applies to stage06
(`s12cc.c`); stage07 now supports struct-by-value through the
private caller-pointer ABI on cc-x64 and cc-a64.

### 52. [FIXED] Static struct initializer rejected `char` literal in char-array brace-list

**Status**: fixed 2026-05-15.  Originally surfaced 2026-05-15
alongside #51 while extending the diff-test corpus.

**Root cause**: `parse_const_primary` in `selfhost/stage07/parser.h`
accepted `TK_NUM` but not `TK_CHARLIT` on the static const-eval
path.  Char literals are integer constants in C, and the parser's
case-label evaluator already treated them as equivalent
(`lex_tok == TK_NUM || lex_tok == TK_CHARLIT`); the static
initializer evaluator just hadn't been updated.

**Fix** (one line):

```c
-    if (lex_tok == TK_NUM) {
+    if (lex_tok == TK_NUM || lex_tok == TK_CHARLIT) {
         ci = lex_val;
         next();
         return ci;
     }
```

(The lexer stores the resolved char value in `lex_val` for
`TK_CHARLIT`, same as for `TK_NUM`.)

**Regression coverage**:
`selfhost/stage08-cross-x64/diff-test/corpus/d30_designated_strings.c`
exercises every previously-broken form -- `.tag = { 'b','e','t','a', 0, 0, 0, 0 }`,
`.tag = { [0]='g', [2]='m', [4]='a', [6]='!' }`, and nested char
designators inside array-of-structs entries -- at file scope, in
both cc-x64 and cc-a64 (corpus is symlinked).  All 30/30 diff-test
entries PASS on both targets.

---

## Section C: Language / ABI Surface (live map)

> **Source of truth for planning:** [`docs/DIALECT.md`](docs/DIALECT.md)
> (2026-08). The bullets below are a short index. Historical stage06
> snapshots lag `src/`; do not plan new work against frozen stage copies.

### Closed / implemented on the live frontend (`selfhost/src/`)

| ID | Topic | Notes |
|----|--------|--------|
| **#33** | `long long` | Full ladder + builtins |
| **#34** | `float` / `double` | HIR + host FP / soft builtins |
| **#35** | Preprocessor core | **Stale claim.** `pp.h` has object + function-like macros, `__VA_ARGS__`, `#undef`, `#if`/`#elif`/`#ifdef`, `defined`, `#include`. See DIALECT.md. |
| **#38** | Struct by value | **Stale claim for stage07+.** Fixed as `#51` (hidden pointer + callee copy). Stage06 snapshot only is still limited. |
| **#39** | `for` expressions | Resolved (comma in init/cond/step) |
| **#47** bulk | Anon aggregates, designated init, compound literals, flex arrays, `_Atomic`/`typeof`/`__attribute__`, GNU stmt exprs | Landed; phase27–30 + corpus d21–d34 |
| **#48** GP | Variadic int/ptr/`long long` | x64 + a64; d32_varargs |
| **#51** | Struct-by-value miscompile | Fixed; d31_struct_byval |
| **#52** | Char lit in static brace init | Fixed; d30 |

Bitfields have **parse + HIR load/store** (`hl_bf_*`, `test_bitfields.c`); not “unimplemented,” though edge cases vs gcc may remain.

### Still open (live)

| ID | Topic | Status |
|----|--------|--------|
| **#35b residual** | PP polish | `#line`/`#pragma` skipped; nested-include `__FILE__` stack not tracked. Stringize/`##` + `#error` + predefs landed (2026-08). |
| **#48 FP / #49** | FP varargs + `%f` | **Landed (2026-08):** dual GP/FP control-block `va_list` on a64+x64; crude `%.Nf` in cross libc (not full dtoa). |
| **#47 residual** | C99 external-`inline` semantics | `inline` accepted as no-op |
| **#47 headers** | Host-shaped ports | Add shims only when a real port needs them (`dlfcn`, richer `sys/*`, …) |
| **#46** | Frame/stack limits | Ops limit when compiling huge TUs — not a missing syntax feature |

2026-10-29: selfhost ISSUES-35b's residual (`#line`, nested-include `__FILE__`) closed with docs/TYPES.md S4.

### TCC probe (historical)

2026-05: first non-header failure was anonymous struct/union (since fixed).
Remaining “TCC scale” work is PP paste/stringize, headers, and ABI edge
cases — multi-session, not a bootstrap blocker.

### #48 / #49 detail (unchanged technical notes)

**GP + FP varargs (2026-08):** `va_list` is a pointer to a frame control
block with independent GP/FP cursors and a shared stack overflow pointer.
Prologue saves X0..X7 (or SysV 6 GP) and V0..V7 / XMM0..XMM7.  Tests:
`d32_varargs.c` (GP); FP covered by libc `%.Nf` path.

**`%f` (crude):** cross `fmt_core` / `snp_core` implement fixed-point
`%.Nf` (precision default 6, cap 9).  Not a full dtoa; `%e`/`%g` reuse
the fixed path.

---

## Section D: Optimization Backlog

### Stage 6: Subset C Compiler (`s12cc.c`)

### 32. [IMPLEMENTED] `switch` Comparison Chain → tree + jump table
Originally `ND_SWITCH` lowered to a linear `HI_SEQ`+`HI_BRC` chain (O(N)).

**Status (2026-06-01): implemented.** `hir_lower.h` now selects, in order:

1. **Dense, non-fall-through switch → O(1) jump table** (`HI_JMPTAB`). Used when
   `sw_n >= 5`, span `<= 4*sw_n`, span `<= 1024`, and no case falls through.
2. **>= 6 cases → balanced binary search tree** (`hl_sw_emit_bsearch`, O(log N)).
3. **otherwise → linear chain** (`hl_sw_emit_chain`).

Jump-table mechanics (stage08 only):

- `HI_JMPTAB` terminator with a dedicated `hjt_target[]`/`hjt_base[]`/`hjt_span[]`
  side table (kept out of `h_carg`); wired through CFG successor enumeration
  (deduped), the dead-block reachability walk, terminator scans, and liveness.
- The CFG successor representation was generalized from a fixed 2-per-block layout
  to a CSR-style flat pool (`ssa_soff[]`) to allow N successors.
- Critical-edge safety: the lowering routes every jump-table edge to a
  single-predecessor block (case blocks under the no-fall-through guard; one
  trampoline `BR default` for table holes), so the un-splittable dispatch edge
  never needs a phi copy. The default's phi copies ride the bounds-check BRC.
- Codegen: `slli/lui+addi(%hi/%lo)/add/ldw/jalr` dispatch + a 4-byte-aligned
  `.LJTn: .word .Lblk...` table in `.data` (absolute reloc; `.text` is execute-only).

Landed across four commits (CFG N-successors → `HI_JMPTAB` infra → lowering+codegen).
Validated via host build of `s12cc`: libc byte-identical (no qualifying switches),
the ragel lexer in `s12cc.c` yields 2 jump tables and compiles cleanly, and an
execution test with holes + out-of-range inputs matches the comparison-tree build
(exit 172) in fewer instructions. Authoritative SLOW-32 bootstrap + perf
measurement (Stage 5) pending on the x86-64 side.

### 36. [IMPLEMENTED] Register Allocation: Caller-Saved Registers
The original gap: `hir_regalloc.h` only allocated callee-saved registers (`r11-r28`),
forcing every function to save/restore in the prologue/epilogue even for short live
intervals.

**Status (2026-06-01): implemented and enabled by default.** The IRC allocator now
uses a 26-register pool — 18 callee-saved (`r11-r28`, colors 0..17) plus 8 caller-saved
(`r3-r10`, colors 18..25). Values whose live range does *not* cross a call may be colored
into the cheap caller-saved pool; values that cross a call are kept in the callee-saved
range. Key pieces in `selfhost/stage07/hir_regalloc.h` (and the identical stage08 fork):

- `ra_caller_saved_enabled_count = 8` knob (set `0` to revert to callee-only).
- `ra_crosses_call[]` / `ra_mark_call_crossing()` — the live-cross classification.
- `ra_prefers_caller_for_inst()` — gates caller-pool eligibility.
- `gc_select()` — two-pass coloring (HI_PARAMs first so they seed their ABI registers
  `r3+N` for zero-copy entry), then operand-reuse bias and a caller-range-first fallback.

Landed in `963f7277` (infrastructure) → `db94abcc` / `6a97f2f3` (enable, knob=8) →
`1a92d5f9` (hints + visibility), bootstrap-verified end-to-end. Measured ~73% of colored
values landing in the caller pool when the compiler compiles itself. Spot-check
(2026-06-01): a pure-leaf 4-temp function compiles to `r3-r8` only with no callee-save
prologue; a value held across a `jal` is correctly placed in a saved `r11`.

**Remaining sub-opportunities (minor):**

- A handful of identity self-moves (`addi rN, rN, 0`) still survive — ~7 across ~3800
  instructions of libc (~0.2%). Every explicit copy path already guards `dst != src`, so
  these originate in spill/scratch interactions, not the copy emitters.
- In call-heavy functions, some non-call-crossing values still land in the callee-saved
  range (the caller-range-first fallback can be pre-empted by the `used[]` mask once the
  call's argument/return registers are live). Squeezing these is a tuning exercise on
  `gc_select`; treat with care (see Issue #31 / the a64 regalloc-hazard notes — gc_select
  changes can pass the test suite yet regress real workloads).

### 37. [OPPORTUNITY] SSA Optimization: Memory SSA & GVN
Current SSA optimizations are mostly local or simple algebraic folds. Promotion to SSA is limited to scalar locals.
**Recommendation**: Implement Memory SSA to track memory state, allowing for global CSE across loads/stores and better dead store elimination. Implement Global Value Numbering (GVN) for more powerful redundancy removal.

### 40. [OPPORTUNITY] Tail Call Optimization (TCO)
Self-hosted compilers, especially those handling recursive descent (like `s12cc`), can benefit significantly from TCO.
**Recommendation**: Detect tail calls in `hir_opt.h` and rewrite to jumps to function start.

---

## Section E: Documentation and Process Follow-Ups

### Stage 4: C Compiler (`cc.fth`)

### 9. [DOC] Misleading Type Encoding Comments
Comments in `cc.fth` claim that `TY-STRUCT` indices and array counts overlap in the type word (bits 16-31), but the code actually uses disjoint ranges (14-21 for structs, 22-31 for arrays). The comments should be updated to reflect the actual (correct) implementation.

### Documentation Opportunities

### 10. `ISA-ENCODING.md` Errors and Discrepancies

- The "Operation" column for `SLTI` is a copy-paste error from `ADDI` (or rather, `SLTI` is missing from the I-Type table while appearing in other sections).
- Opcode ranges for R-type vs I-type are not clearly defined. Instructions `0x18` (SGT) through `0x1D` (SGEU) are R-type (using `rs2`) but reside in the `0x10-0x1F` range typically reserved for I-type arithmetic.
- **Major Discrepancy:** The instruction format diagrams show `funct7` (bits 25-31) and `f3` (bits 12-14) fields, but the Stage 0 emulator (`s32-emu.c`) and Forth assembler (`asm.fth`) use a flat 7-bit opcode space, effectively ignoring or zeroing these fields. This should be clarified to avoid confusion for developers familiar with standard RISC-V.

### 13. [DOC] Stale Implementation Status in `STAGE0-EMULATOR.md`
The `STAGE0-EMULATOR.md` file lists several instructions as "deferred" or "not needed by Forth kernel" (e.g., `DIV/REM`, `BLTU/BGEU`, `LDH/STH`, `MULH`), but these are already fully implemented in the actual `s32-emu.c` source. The documentation should be updated to reflect that the Stage 0 emulator is more capable than initially planned, while still maintaining the "intentional subset" philosophy (no floating-point, no 64-bit integers).

### 14. [DOC] Intentional Subset Alignment
While `./docs/INSTRUCTION-SET.md` defines a rich set including floating-point and 64-bit conversions, the `./selfhost` toolchain intentionally targets a minimal integer-only subset. This boundary is mostly respected, but the documentation in `selfhost/docs/` should more explicitly cross-reference the main ISA spec to clarify that self-hosting is a "reduced surface" effort.

### Recent Commit Review Follow-Ups

### 29. [DOC] Commit Message vs Touched Files Audit Trail
Commit `a851552` message says it fixes issues `#1/#2/#19/#25`, but touched files are:

- `selfhost/ISSUES.md`
- `selfhost/stage01/cc.fth`
- `selfhost/stage02/*`

No Stage0 emulator source file is touched in that commit. If Stage0 fixes were landed
earlier, the message should clarify that this commit updates tracking/docs for #1/#2
rather than containing those code changes directly.

### 30. While Stage 4 slow32-dbt on ARM produces the correct artifacts, it does not execute the stage 06 compiler correctly itself. This is being investigated.

### 53. [FIXED] cc.fth: global aggregate initializer hangs as the first declarator

`int a[3] = {1, 2, 3};` at the top of a translation unit made `cc.fth` loop
forever. `PARSE-TOP-LEVEL` must parse the first declarator itself (it needs the
next token to tell a function from a variable), so it could not delegate to
`PARSE-GLOBAL-VAR`, which begins with `PARSE-DECLARATOR`. It therefore carried an
inlined copy of the initializer emitter and handed only the post-comma
declarators to `PARSE-GLOBAL-VAR`. The inlined copy handled `TK-NUM` and `TK-STR`
but had no `P-LBRACE` case, so `{` fell to the default arm, which emitted a
`.word 0` and called `PARSE-ASSIGN-EXPR` — which does not consume `{`, does not
advance the token, and loops.

Two copies; one missing a branch. `PARSE-GLOBAL-VAR` had the brace handling all
along, which is why the workaround was to declare a dummy variable first and push
the array past the comma.

Fix: factor the initializer emitter into `PARSE-GLOBAL-INIT` and call it from
both sites, so the paths cannot diverge again. Added an EOF guard to the brace
loop while there (an unterminated `{` at EOF hung on both paths before).

Verified: six forms went HANG -> OK (`int a[3]={1,2,3}`, `static`, nested braces,
negative literals, `char *s[2]={"x","y"}`, post-comma). `IF`/`THEN` delta
unchanged, hardened kernel reports no imbalance. Regression 9/9, subset
conformance 14/14 with a new `subset14_global_aggregate_init.c`.

Note: this was the "global aggregate-initializer hang" referenced as a known gap
in `49f62669`.

### 54. [RESOLVED 2026-10-10] cc.fth: `P-MINUS` arm in the aggregate initializer is unreachable

`int n[2] = {-7, 3};` compiles but emits the wrong bytes:

```
n:
    .word 0     <- the '-' becomes a spurious zero
    .word 7     <- positive 7, not -7
    .word 3
```

`-` is `TK-PUNCT`, so it is caught by the outer `tok-type @ TK-PUNCT = IF` and
handled by that branch's "unknown punctuation" default (`.word 0`). The
`P-MINUS` arm sits further down the *outer* ELSE chain and can never execute.
Pre-existing on both paths; not introduced by #53. Fix is to test `P-MINUS`
inside the `TK-PUNCT` branch. Deliberately excluded from
`subset14_global_aggregate_init.c`.

Fixed 2026-10-10: the arm is inside the `TK-PUNCT` branch (`-` must be
followed by a number, else a diagnostic), the dead outer arm is gone, and
unknown punctuation or tokens in an initializer are now diagnosed rather than
silently emitted as `.word 0`.  Test: `subset15_negative_aggregate_init.c`
(`{-7, 3}`, `-2147483647`, static) in the subset manifest, and
`tests/conformance/reject/init_minus_name.c`.

### 55. [RESOLVED 2026-10-10] cc.fth: multi-level array declarators hang

`int m[2][2];` hangs in `PARSE-DECLARATOR` with or without an initializer.
Multi-level arrays are not part of the Subset-C contract — that support arrives
at a later stage — so this is a feature gap. It should reject with a diagnostic
rather than loop. Tracked under the general hardening goal (#56).

Fixed 2026-10-10: `PARSE-DECLARATOR` consumes any further `[...]` with
"multi-dimensional arrays are not supported (Subset-C has one dimension)".
The hang was in the caller: the leftover `[` was a token `PARSE-TOP-LEVEL`
could not place, and it came round without consuming it.  Tests:
`tests/conformance/reject/multidim_array_{global,local}.c`.

### 56. [OPEN, hardening landed 2026-10-10] Forth toolchain: be well-behaved about what is and isn't supported

The Forth toolchain deliberately targets the lowest level of C it can get away
with. Its failure mode for out-of-contract input, however, is frequently an
infinite loop rather than a diagnostic (#54, #55). The goal: no hangs, clear
error messages, and an explicit boundary between supported and unsupported.

Specifically, and separately from the hardening: **global aggregate initializers
are not in the Subset-C contract at all.** `SUBSET-C.md`'s scope does not list
initializers; `stage02`'s sources use zero of them; and cc-min (#24) does not
support them by design, on the grounds that BSS zero-init is sufficient for the
selfhost toolchain. `PARSE-GLOBAL-VAR`'s brace loop is therefore support for a
feature above the floor cc.fth aims at, with no customer — which is why the
`PARSE-TOP-LEVEL` half could be missing for the project's entire life without
anyone noticing (#53), and why the dead `P-MINUS` arm inside it (#54) went
unseen.

The considered alternative to #53 was to reject `{` in both paths with a clean
diagnostic, matching the contract and cc-min. Blast radius measured: **zero**
global aggregate initializers exist anywhere cc.fth compiles (baseline, subset,
subset-idioms, validation, stage02). Scalar global initializers *are* used
(`test3`, `test4`, `test5`, `test9`, `idiom03`, `idiom05`) and must be kept;
local initializers (`char s[] = "a b"`, `subset01`) are a separate path.
Deferred by decision, 2026-07-16: unify first (#53), revisit rejection later.

2026-10-10, the hang half: `COMPILE-FILE`'s loop now measures progress
(`tok-serial`, +1 per `CC-TOKEN`, -1 per `UNGET-TOKEN`); a `PARSE-TOP-LEVEL`
round that consumed nothing is "cannot parse this declaration; skipping a
token", and past 50 errors the compiler gives up.  `] int x;` and a stray `@`
after `main` both hung before; both are diagnosed now.  `run-reject-tests.sh`
(in the stage walk after the subset conformance) compiles every
`tests/conformance/reject/*.c` and requires "Compilation failed" inside the
time limit -- a hang or a silent acceptance fails the gate.  Still open: the
contract question above (whether `{` initializers should be refused), and
hangs deeper than the top level, which the gate is the place to pin as they
are found.

### Build / Portability Follow-Ups

### 57. [RESOLVED 2026-08-08] Host cross-compiler builds depended on `-fpermissive`; frontend libc prototypes now gated for GCC/Clang
The `stage08-cross-{x64,a64}` host bootstrap (`cc-x64.c`/`cc-a64.c` and the shared
frontend they `#include`) declares K&R-style libc prototypes with SLOW-32 signatures
(`char *calloc(int, int)`, `char *malloc(int)`, `char *memcpy(char *, char *, int)`,
`char *strdup`, …). Assigning those `char *` returns to typed pointers
(`Node *n = calloc(...)` in `ast.h:nd_new`, etc.) is `-Wincompatible-pointer-types`,
which **GCC 14 (Alpine 3.21) promotes to a hard error that `-w` no longer suppresses**.
This is why the slow32 toolchain build broke: green on 2026-07-16 (older GCC), red on
2026-08-08 once the builders picked up GCC 14.

**Current state (workaround landed):** both cross Makefiles carry
`-fpermissive` in `CFLAGS`, which downgrades the GCC-14 permerrors back to warnings
(then silenced by `-w`). Unblocks the build; does not make the code clean.

**Proper fix (this issue):** gate the libc prototype blocks so host builds use real
system headers (`<stdlib.h>`/`<string.h>`/`<unistd.h>`/`<fcntl.h>`) while the slow32
self-host path keeps the `char *` K&R decls (slow32 `cc` has no system headers). A host
macro already exists (`S12CC_X64_HOST`, currently gating codegen only, not libc) and can
be reused or paired with a dedicated one. Then drop `-fpermissive`.

**Blast radius (measured 2026-08-08, alpine:3.21 / GCC 14.2.0):** with the fake `char *`
prototypes replaced by real headers, `cc-x64.c` compiles under `-Wall` with **0 errors**
and **85 warnings, all `-Wunused-variable`/`-Wunused-but-set-variable`** in the shared
frontend (`parser.h`, `pp.h`, `hir_lower.h`, `c_lexer.rl`). No pointer/int-conversion/
implicit-declaration diagnostics remain — the entire modern-compiler incompatibility is
the fake libc prototypes, not the compiler's own logic.

**Resolution (2026-08-08):** the driver prologues (`cc-x64.c`, `cc-a64.c`) now define
`S12CC_HOSTED` under `#ifdef __GNUC__` (Clang defines it too; no SLOW-32 self-host
compiler does) and include the real system headers; the K&R dialect decls live in the
`#else`, byte-for-byte. The lexer's own decl block is guarded with
`#ifndef S12CC_HOSTED` — in BOTH `c_lexer.rl` and, surgically, the checked-in
`c_lexer_gen.c` (see #58 for why regeneration was not an option). `-fpermissive`
removed from both Makefiles. Verified: macOS clang builds both trees clean;
alpine:3.21 / GCC 14.2.0 builds both trees clean (the original failure environment);
a64 test-cc runs identically before/after (its one failure is pre-existing, see #59);
stage08 native suite gates the guest-dialect parse of the guarded lexer.
Deliberately deferred: the 85 `-Wunused-variable` warnings stay silenced by `-w` —
cleaning them edits the shared frontend, which changes guest-built artifacts and the
sha256 pins; that is a separate pass with a sums refresh, not a rider on this fix.

**Manage carefully:**

- Some prototypes are **generated** — `c_lexer_gen.c` comes from `c_lexer.rl` via Ragel.
  Gate them in `c_lexer.rl` + the gen step, not by hand-editing the generated file.
- The **self-host path can only be validated by the toolchain build** (slow32 `cc`
  compiling the shared frontend). Gating keeps that path byte-for-byte unchanged, which
  is what makes the change low-risk; validate host-side locally in `alpine:3.21`, then
  run one toolchain build to confirm self-host.
- LLVM/GCC object interop is a goal, so aligning host warnings/errors is desirable — but
  the 85 unused-variable warnings should be cleaned or deliberately silenced as part of
  the same pass, not left to mask future real diagnostics.


### 58. [RESOLVED 2026-08-08] `c_lexer_gen.c` had been hand-edited past its Ragel source; the `.rl` is the source of truth again

`src/c_lexer_gen.c` contains `TK_OFFSETOF` / `TK_STATIC_ASSERT` handling
(`__builtin_offsetof`, `offsetof`, `_Static_assert` keyword recognition) that does
**not exist in `src/c_lexer.rl`**. Regenerating via `gen_lexer.sh` silently deletes
that support — discovered 2026-08-08 when the #57 fix tried to add its guard "in the
.rl + the gen step" per this file's own advice, and the regen came back 97/−99 with
real functionality stripped. The generated file has quietly become the source of
truth. Fix direction: back-port the offsetof/_Static_assert recognition into
`c_lexer.rl` (it's a keyword-table addition), confirm regen reproduces the checked-in
file modulo `#line`, and only then trust `gen_lexer.sh` again. Until that lands,
**do not regenerate**; edit the generated file surgically and mirror the edit in the
`.rl` (as #57's guard now does).

**Resolution (2026-08-08, same day):** the drift was exactly bounded — two token
defines (`TK_OFFSETOF` 44, `TK_STATIC_ASSERT` 45) and the `c == 95` / `c == 111`
tails of the keyword classifier, all plain C in the `.rl`'s verbatim section.
Back-ported into `c_lexer.rl`, regenerated, and acid-tested: the regen matches the
previously checked-in file **byte-for-byte modulo `#line` renumbering and one
whitespace-only line** (regen emits four spaces where the hand-maintained file had a
bare blank). The checked-in `c_lexer_gen.c` is now verbatim `gen_lexer.sh` output —
generator output is canonical again, and regeneration is safe. Guest impact: none —
the s12cc PP skips `#line` directives wholesale and whitespace is lexer-invisible, so
the guest token stream is exactly what the stage08 55/55 gate validated an hour
earlier. Host gates: both cross trees rebuild (macOS clang; alpine:3.21/GCC 14 for
cc-x64), `s32fast-hir` reproduces at the identical 55,045 text bytes.
**Standing rule going forward: edit the `.rl`, run `gen_lexer.sh`, and if the diff to
the checked-in file is anything other than your change plus `#line` churn, stop —
that's new drift.**

### 59. [RESOLVED-BY-INVESTIGATION 2026-09-01] `cc_fp_varargs` fails when `cc-a64` is built by GCC 14 (musl/alpine); passes when built by clang (macOS)

`stage08-cross-a64/tests/cc_fp_varargs.c` (added 2026-08-08 with the dual FP varargs
work) exits 1 (`one_double` leg) when the compiling `cc-a64` binary was built by
GCC 14.2.0 in alpine:3.21 — and passes when `cc-a64` was built by macOS clang.
Discriminated at pristine HEAD (with `-fpermissive`, before the #57 gating), so it is
not a #57 regression: the same source produces a compiler that miscompiles (or
correctly exposes a latent bug in) the FP-varargs lowering depending on which host
compiler built it. That is the same failure signature as the 2026-06 x64 SIB-fold
bug (uninitialized local / UB in the compiler's own source that one host optimizer
exploits and another doesn't). Suspect first: uninitialized fields in the new
FP-varargs frame-control-block codegen paths (`hir_codegen_a64.h`, 523af572).
Repro: alpine:3.21, `make && make test-cc` in `stage08-cross-a64`.

**2026-09-01: does not reproduce at HEAD.** Rebuilt under the exact recorded
conditions -- alpine:3.21, gcc 14.2.0, musl, native aarch64 (podman on the M-series
Mac, so no emulation) -- and `cc_fp_varargs (--hir): ok`. The full suite is 36/36,
including the cc-a64-vs-gcc differential. The test is not vacuous: it returns 1 on the
`one_double` leg and 2 on `sum_mix`, and `ok` means exit 0.

The specific fixing commit was NOT identified, so "fixed" is an inference from the
symptom being gone, not a proven cause. `aa00380f` (init unused SIB arrays to -1) has
the right shape but predates the report by two months.

**What the investigation did find is more useful than the original symptom.** The
issue's own hypothesis was UB in the compiler's own source that one host optimizer
exploits and another does not. Running `cc-a64` under ASan+UBSan over the whole
44-source test corpus found exactly that -- twice, and neither in the suspected file:

- `a64_encode.h` shifted into the sign bit of a signed `int` in the logical-immediate
  encoder: `elem << r` (UBSan: "left shift of 2 by 30 places") and `(1 << ones) - 1`
  with `ones` reaching 31. The surrounding code masks the result, so the wrapping
  unsigned shift was always the intent. **Fixed** -- the rotate and mask now run in
  `unsigned int`; 36/36 still passes under gcc 14/musl.
- The shared lexer invokes signed overflow on any hex literal with the high bit set.
  Filed as ISSUES-64.

So the UB class this issue pointed at was real and still live at HEAD; it simply was
not where the report guessed, and no longer manifests as this particular failure.

### 60. [RESOLVED 2026-08-09] stage08 `cc.s32x` sum pinned a stale (pre-PP-predefs) build

**Report:** three different sha256s for stage08 `cc.s32x` — the old pin
(`71d36389`), a kagura rebuild that re-pinned it (`3518d180`, commit `f2af1067`),
and a Mac rebuild matching neither (`e1a44c22`). Suspected reproducibility break.

**Not a reproducibility break.** Determinism is what identified it: rewinding
`src/pp.h`, `src/parser.h` and `stage08/s12cc.c` to their **pre-`e6c3ee6c`** state
(commit `b817d2e1`) and rebuilding on the *Mac* reproduced `3518d180` **exactly**,
byte for byte, 477,029 bytes. You cannot hit a 256-bit target by accident. The
pinned artifact was simply built from sources predating the PP-predefs commit and
pinned after the tree had moved on.

Each `pp.h` state has its own signature — verified on this Mac:

| source state | sha256 (first 8) | bytes |
|---|---|---|
| `@b817d2e1` (pre-PP-predefs) | `3518d180` | 477,029 |
| `@e6c3ee6c` (predefs, pre-stringize) | `11464468` | 478,799 |
| current (`f2af1067`) | `e1a44c22` | 480,523 |

**Cross-host agreement is intact, and was measured rather than assumed:** Mac and
kagura are byte-identical at every step — same HEAD, same `stage07` inputs, same
frontend sources, and identical output for all 18 build intermediates (`s12cc.s` at
2,475,295 bytes, every libc `.s`/`.s32o`, `crt0`, `mmio_no_start`, both builtins).
Engines agree too: `slow32`, `slow32-fast` and `slow32-dbt` all produce `e1a44c22`
on the Mac (a64) and on kagura (x64). Both build paths agree: `make` and
`build-s12cc.sh` both give `e1a44c22`.

**Why only `cc.s32x` moved:** `s12cc.c` is the only stage08 source that includes
`pp.h`/`parser.h`/`c_lexer_gen.c`. The other five tools don't, so they reproduce
their pins across the change — which is exactly what kagura observed and correctly
reported.

**Fix:** re-pinned to `e1a44c22`, the value reproducible on two hosts, three
engines, and two build paths.

**Latent hazard found while investigating (not the cause here):** `make clean` in
`stage08` removes `cc.s32x`, the five tools and the stamps, but leaves **12
`lib/*.s32o`** — the phase-2 gen1-compiled libc — in place. Those do not feed
`cc.s32x` (phase 1 links fresh `WORKDIR` objects), so they did not cause this. But
a "clean" that leaves generated objects behind is a staleness trap of the same
family; worth extending the `clean` target or documenting the exclusion
deliberately.

**Rule this reinforces:** re-pin only from a build whose tree state you have
verified, and prefer re-pinning from a build you can reproduce twice. A sum file is
a claim about a specific input state; pinning after a pull silently changes which
state the claim refers to.

### 61. [RESOLVED 2026-08-30] stage08 cc: a block-scope declarator list ended at a brace initializer (GitHub #8)

`cob_num a = { getv(), 2 }, b = st[nsp - 1];` inside a function was
rejected with `expected token 56 got 57` (`;` wanted, `,` found); so were
`int a[2] = { 1, 2 }, b = 3;`, `int a = 1, b[2];` and `int k = { 1 };`.
File scope took all of them. Found on Kagura, building `cobol/libcob/libcob.c`
through `cctool.sh`'s self-hosted fallback (no LLVM there); worked around in
957b5a29 by splitting the two declarations.

**Cause:** the block-scope declaration parser in `parser.h` was a chain of
early-return special cases -- fn-ptr, extern, static scalar, array, scalar --
and only the scalar case looped on `,`; the array case had a private loop
that took `name[N]` continuations only, and the brace-initializer cases
returned straight after `expect(TK_SEMI)`.

**Fix:** the non-static array and scalar/struct shapes moved into
`parse_local_declarator(nm, ty)` (dimensions via `parse_local_array_dims`,
shared with the static-array case), which allocates the local, parses its
initializer and returns the initializing statements without touching the
`;`. `parse_stmt` loops over declarators -- stars, qualifiers, name, then
the helper -- appending each one's statements in declaration order. Braces
around a scalar initializer (C89) are taken too. `tests/test_phase32.c`
holds every row of the issue's table; suite 57/57 with `--fixed-point`; the
unsplit `libcob.c` compiles through `cc.s32x`. The kit `~/s32x/cc.s32x`
carries the fix once the kit is rebuilt.

### 62. [RESOLVED 2026-08-30] stage08 cc: a file-scope long long array initializer repeated the low word (GitHub #11)

`static const long long ga[3] = { 1LL, 10LL, -5LL };` came out as
`01 00 00 00 01 00 00 00 ...` -- each element's 32-bit encoding written twice
-- and `static long long g = 5000000000LL;` lost its high word.  libcob's
`pow10tab[19]` is exactly the first shape, so on a host that builds libcob with
this compiler (Kagura, no LLVM) every COBOL division returned 0.

**Cause:** two things.  `ps_ginit_store_int_at(v, sz)` takes a 32-bit `v` and
shifts it by `i * 8` for `i < sz`; a shift by 32 or more wraps on SLOW-32, so
bytes 4..7 repeat bytes 0..3.  And the constant-expression evaluator is 32-bit
throughout: the lexer's `lex_val_hi` never reached a global initializer (the
scalar path only sign-extended the low word).

**Fix:** the evaluator keeps a side channel -- `pc_hi`/`pc_wide` set by a long
long literal in `parse_const_primary`, negated with the low word by unary minus,
and `pc_nleaf` counting leaves so `parse_const_ll_hi` can tell one literal from
an expression (which stays 32-bit and is sign-extended).  An 8-byte element or
global stores two words from it.  `tests/test_phase33.c`; suite 58/58 with
`--fixed-point`; the COBOL harness runs 46/46 with libcob and its C bridge built
by `cc.s32x` through `cctool.sh`'s fallback (`LLVM_BIN=/nonexistent`).  The kit
`~/s32x/cc.s32x` carries this once rebuilt.

### 63. [RESOLVED 2026-09-01] Guest argv silently capped at 32 arguments, and the librarian's ceilings

Two ceilings on the same path, found by lifting the lower one and
discovering it was never reachable.

**`s32-ar` (selfhost/src/tools/s32-ar.c).** Fixed arrays: 128 members,
three 64KB string tables, a flat 4MB data buffer, and an 8192-entry
symbol index -- 4.3MB of BSS that crt0 memset at every startup whether
the archive needed it or not. All are now grow-on-demand via
`s32vec.h`, which is what the HOST `s32-ar` has always done; this is
parity, not a new policy.

The symbol index was the live bug: past 8192 entries it **silently
dropped** the rest.

```c
if (g_nsidx < MAX_SIDX) {        /* else: entry discarded, nothing said */
```

An archive with more global symbols than that linked with phantom
"undefined symbol" errors and nothing pointed at the archiver.
Reproducer: 100 members x 100 globals = 10,000 entries. Before,
408,164 bytes; after, 422,628 -- byte-identical to the host archiver.

**`start.c` (selfhost/stage08/libc), the ceiling underneath.** With the
member limit lifted, `s32-ar rc lib.s32a <50 files>` still printed its
usage banner. The guest startup fetched argv into a fixed 4KB blob with
`MAX_ARGC 32`, and *any* overflow -- too many arguments or too many
bytes -- fell through the guard with `argc = 0`:

```c
if (arg_count > 0 && total > 0 && total <= ARGS_BLOB_SIZE && arg_count <= MAX_ARGC) {
```

So the program saw no arguments at all and said nothing about why. The
128-member ceiling had never been reachable from a command line. Both
buffers are now sized from what the host actually staged, and the blob
is fetched in chunks: one `ARGS_DATA` request moves at most
`S32_MMIO_DATA_CAPACITY` (48KB), the 4th argument of
`s32_mmio_request` lands in the descriptor's `status` word, which the
handler reads as the source offset. The host cap is 64KB
(`S32_MMIO_ARGS_MAX_BYTES`), so a single chunk was never enough by
construction.

Verified: 3/50/280-member archives all build on target and the
280-member and 10,000-symbol archives are byte-identical to the host
archiver's. Old and new agree byte-for-byte *under* the old ceiling, so
the change is backward compatible. Built by the frozen stage07
compiler (`sizeof` and pointer casts are accepted by both it and the
kit compiler; `sizeof(member_t)`=24, `sizeof(arc_member_t)`=12 verified
before use). Full stage08 `make`, 84/84 regression, and all three
differentials green.

Related: `tools/dbt/ISSUES.md` DBT-15 and `tools/emulator/ISSUES.md` 12
are the same *shape* of defect in the engines -- a capacity or
special-case path that fails silently instead of loudly.

### 64. [RESOLVED 2026-09-01] Shared lexer invoked signed overflow on any hex literal with the high bit set

`selfhost/src/c_lexer.rl` accumulates numeric literals into a signed
`long long val`:

```c
if (ch >= 48 && ch <= 57) val = val * 16 + (ch - 48);
```

Any literal that crosses 2^63 overflows a signed type, which is undefined.
This is not a garbage-input case -- it fires on ordinary 64-bit masks.
`stage08-cross-a64/tests/cc_alu_imm.c` line 11 has

```c
unsigned long mask_low12(unsigned long p) { return p & 0xFFFFFFFFFFFFF000UL; }
```

and UBSan reports `c_lexer.rl:354:57: signed integer overflow:
1152921504606846720 * 16 cannot be represented in type 'long long'`. All three
accumulator loops are affected (hex x16, octal x8, decimal x10).

Found 2026-09-01 by running `cc-a64` under ASan+UBSan over its own test corpus
while investigating ISSUES-59; it is the same UB class that issue suspected.

**Fix**: accumulate in `unsigned long long` and convert once at the end --
wrapping is defined there, and it is what the code already assumes.
`unsigned long long` is accepted by stage08 cc (checked), so the construct is
expressible in the dialect.

**Blast radius was bounded**: the frozen stages 05/06/07 keep their OWN
`c_lexer_gen.c`, so regenerating `src/c_lexer_gen.c` touched only stage08 and
the two cross trees.

**Fixed** as filed -- the accumulator is now `unsigned long long`, one line in
`src/c_lexer.rl` and the corresponding line in the regenerated
`src/c_lexer_gen.c`. The two extractions (`(int)val`, `(int)(val >> 32)`) were
left alone: they already assumed wrapping, and against an unsigned accumulator
`>> 32` is now a defined logical shift rather than an implementation-defined
arithmetic one.

Notes for anyone repeating this:

- **Ragel drift was checked first.** Regenerating with no source change
  reproduced the checked-in `c_lexer_gen.c` byte-for-byte (ragel 6.10), so the
  post-change diff is provably just the change. The comment was deliberately
  kept to a single line: a multi-line one shifts every `#line` in the generated
  file and buries a one-line fix under ~150 lines of renumbering.
- **stage07 -- not stage08 -- is the compiler that had to accept it.**  The
  original filing checked stage08 cc, but `stage08/c_lexer_gen.c` is a symlink
  to `src/`, and stage08 is built by the frozen stage07. Verified directly:
  stage07 both parses `unsigned long long` and lowers it correctly, calling
  `__muldi3` for the multiply -- the *same* helper the previous signed code
  called, so the fix adds no new runtime dependency -- and folding `>> 32` to a
  high-word load.
- **The UB was latent, not a live miscompile.** Verified in both directions: a
  sanitized build of the OLD lexer reproduces the reported
  `c_lexer.rl:354:57: signed integer overflow` on
  `stage08-cross-a64/tests/cc_alu_imm.c`, and the fixed build is clean. Old and
  new compilers then emitted **byte-identical objects for all 68 test sources
  across both cross trees**, and a full stage08 rebuild produced a `cc.s32x`
  byte-identical to the deployed kit's. The anticipated kit redeploy was
  therefore a no-op, and `crt0.s32o` matched too. gcc happened to wrap the way
  the code assumed; the fix removes the license for it not to.

Validated: stage08 58/58, regression 85/85, kit differential 44/44, kit-tools
differential 21/21, stage07 differential clean, cross-engine differential 81
agree with only the four documented qemu-only `bug-dbt-intrinsic-bounds*`
entries on the harness's own `KNOWN_DIVERGENT` list (AUDIT-2026-08, unrelated
and pre-existing). cc-a64's `test-elf` fails on macOS for exec-format reasons
only -- it runs Linux AArch64 ELF -- which is expected here, not a regression.

### 65. [RESOLVED 2026-09-03] Six stage08 defects surfaced by libutf's 503-test harness on SLOW-32

`~/utf` (libutf, Unicode 16) was built with stage08 cc and its stress
harness `tests/test_color_ops.c` (4,628 lines, 503 checks) run on SLOW-32
against the host build. The harness first would not compile, then ran to
485/503, then 501, 502, 503 -- one defect at a time, each one a construct
ordinary programs here never exercised. All six are pinned by
`stage08/tests/test_libutf_bugs.c` (runner) and the same file as
`stage08-cross-a64/tests/cc_libutf_bugs.c`; the exit code names the bit that
failed (1 sizeof, 2 define, 4 alias, 16 pool; the `_Static_assert` case is a
compile-time failure). The old kit compiler fails the test with exit 23.

1. **`_Static_assert(expr, "a" "b")` was a parse error.** Both handlers
   skipped one `TK_STRING` and demanded `)`. Ragel and table generators
   write the message as adjacent literals. Now `while (lex_tok == TK_STRING)`.
   Found only after the diagnostic was improved: `expected token 51 got 2`
   at "stream line 6946" mapped to nothing bisectable, so `expect()` and
   `p_error()` now print the offending stream line under the message.

2. **`sizeof` of a block-scope array with inferred size was rounded up to
   the frame slot** (5 bytes reported as 8, 9 as 12). `add_local` /
   `add_local_array` stored the 4-rounded slot size in `ps_lsize`, which
   `ps_sizeof_node` reads. The harness passed `sizeof(utf8)` = 12 for a
   9-byte string: `co_right` returned the 3 padding bytes ("length 7,
   expected 4"), and `co_reverse` met a padding NUL, which is a Ragel error
   state that returns its input pointer unmoved -- an infinite loop that
   walked a stack array to 0x10000000. The frame bump stays rounded; the
   recorded size is now the true one (a 5-byte struct is 5, too).

3. **A `#define` whose body is one literal was folded to a 32-bit int**, so
   `#define FP_INIT 1469598103934665603ULL` expanded to its sign-extended
   low word. Every 64-bit fingerprint had the right low half and the wrong
   high half (multiplication never feeds high bits back into low ones, so
   the chain preserved the pattern). `pp_define` now keeps the text body --
   re-lexed with the full 64-bit state -- whenever the literal carries a
   U/L suffix or has more digits than an int holds (>9 decimal, >7 hex).

4. **`ho_mem_fwd` (store-to-load forwarding) keyed entries by address
   VALUE and never invalidated on a store through a different value.**
   Unsound for any aliasing: `*p = 10; *q = 20; return *p;` returned 10
   with p == q; a union's `short` store vanished under its word; a byte
   store inside a word was lost; a struct returned by value lost a member
   stored after its compound-literal init (libutf's `co_cs_bg`: the
   return copy reused the register stored before the `sth`). Fix:
   `ho_addr_resolve` (ALLOCA / GADDR base + constant offset through ADDI,
   ADD-with-ICONST, COPY), `ho_may_alias` (unknown base aliases anything;
   distinct frame slots and frame-vs-global are disjoint; same object by
   byte range), and `ho_mem_kill_aliases` on every STORE.

5. **Identical string literals were not pooled.** The harness compares
   `co_search("abcdef", ...)` against `"abcdef" + 4` -- a second copy of
   the same literal -- which passes under clang and gcc because they pool.
   `lex_str_intern` now returns an existing pool entry with identical bytes
   (both from `lex_parse_str` and the parser's adjacent-literal concat);
   the pool bytes are given back. Not applied to literals truncated at
   `LEX_STR_SZ`, where equal recorded lengths would not mean equal text.

6. (Earlier the same day, df429e5d.) **Quoted includes were not resolved
   relative to the including file's directory**, so `utf/color_ops.h`
   including `"utf_types.h"` failed unless the header dir was on `-I`.
   `pp_splice_file` brackets each spliced file with `#s12cc_pushdir` /
   `#s12cc_popdir` marker directives that maintain a directory stack.

Result: 503/503 identical to the host under `-s 12345`; `sort_lines`,
`strip_color` x4 targets and `nearest_color` byte-identical to the host;
`nfc_check` 15/15. The a64 cross build passed the wide-define check with a
mistyped expected constant once while gen1 caught it -- the runner's gen1
verdict was the correct one, and the hand checks that agreed with it were
found to be vacuous (see runtime ISSUES-13: DEBUG-libc `exit` dropped
main's status, so `echo $?` was always 0). Validated: stage08 59/59, a64
36/36 + cc tests, stage07 differential 5/5 agree, regression 90/90.

### 66. [RESOLVED 2026-09-05] stage08 cc: a file-scope declarator list ended at an array declarator (GitHub #31)

`int a[3], b[2];` and `extern char ha[], hb[];` were parse errors
(`expected token 56 got 57`: `;` wanted, `,` found), while `extern int
a, b;` and every block-scope form were fine. In `parse_top_decl` the
scalar branch had a comma loop and the array branch ended with
`expect(TK_SEMI)`; and the scalar loop, on reading the next name, could
not hand a following `[` to the array branch. Found by the self-hosted
leg of the COBOL suite (`LLVM_BIN=/nonexistent cobol/build.sh`, the leg
kagura runs): libcob.c had gained `extern char __heap_start[],
__heap_end[];` for the sort budget, LLVM accepted it, stage08 did not,
and the suite's earlier "105 passed" on that leg had run on the stale
LLVM object -- the build failure was in the log, not in the verdict.

Fix: both branches sit in one declarator loop; on a comma either branch
reads the next name (stars, qualifiers) and goes round; the scalar loop
breaks out to the array branch when the new name is followed by `[`;
the array branch uses the declarator's own type (`xty`), so `int *p,
a[3]` types each name. The 2-D initializer path joins the common exit.
Test: stage08/tests/test_decl_list.c and cross-a64 cc_decl_list (five
shapes, exit code names the failing one). libcob.c and dfsort keep the
one-declaration-per-line form so a kit with the old compiler still
builds them.

### 68. [RESOLVED 2026-09-09] stage08 libc: getenv is a stub returning NULL

`libc/start.c` defined `getenv` as a stub that always returned NULL,
with a comment that the MMIO bootstrap exposes argv but no envp.  The
host side did answer environment queries all along -- the GETENV
request, op 0x64, which the clang runtime's `libc_mmio` uses -- so the
stub was a gap in this libc, not in the emulators.  Seen from SQLite's
shell built by stage08: it warned "cannot find home directory; cannot
read ~/.sqliterc" on every run where the clang build read HOME, and
`sqlite/check-stage08.sh` had to filter that line out before diffing.

The thing that had to be settled first was whether a real lookup could
make the compiler's OUTPUT depend on the environment: this compiler
consults `HIR_SR_DEBUG`, `HIR_CP_DEBUG` and `CC_X64_PROMO_DEBUG` in its
own sources.  Checked, and all five of those gates guard `fdputs` to
stderr and nothing else -- none reaches a transformation -- so
byte-identical rebuilds still hold and the question dissolved.

`getenv` now lives in `libc/posix_proc.c` (GitHub issue 65 split
`posix_more.c` so a getenv-only program does not link `fabs`):
the name and its NUL go in the data buffer, the reply is the value at
the same offset with its length as the status, and a static buffer
grown with `realloc` holds the returned string.  Names containing `=`
and the empty name return NULL without a request (C11 7.22.4.6).

The payoff beyond the warning: `check-stage08.sh` no longer filters
anything, so the two shells are now compared byte for byte including
their environment handling -- a strictly stronger gate than before.
`tests/test_getenv.c` pins it, with the harness setting
`S32_SELFTEST_ENV=ok`; unset it and the test returns 1.

### 69. [RESOLVED 2026-09-13] cc-x64 / cc-a64: 32-bit values flowing into 64-bit slots kept a zero upper half (GitHub issue 82)

Found by running the self-hosted DBT again.  `make dbt` in both cross
trees had not compiled since ba2b9125 (2026-08-24) because dbt.c began
reading `uc_mcontext.pc` and the selfhost `<ucontext.h>` was an opaque
blob; nothing built it.  Once the header carried glibc's real layouts
and the libcs the four symbols the DBT had grown to need, `dbt-a64`
produced the right benchmark checksum but printed "AArch64 B offset
out of range" for every chain patch and exited 43.  The gcc build was
silent.  Reduced to three shared-lowering defects on the 64-bit hosts,
none of which SLOW-32 has (its long long is a word pair and every path
below widened it explicitly):

1. `p - q` was `HI_SUB TY_INT`, a 32-bit `sub w` / `sub %esi,%edi`.
   sema types the difference as a pointer, so `(long long)(p - q)` was
   a no-op on top and `>> 2` of a negative difference came out as an
   unsigned 32-bit shift.  The SUB and the element-size DIV are
   TY_LLONG on those hosts now.
2. `(int)(ll >> 2)` returned the 64-bit value unchanged ("truncate:
   just use the lo word").  Both back ends size a compare by the
   producers of its operands, so `imm26 < -(1 << 25)` became a 64-bit
   `cmp` against a constant materialised with a 32-bit mov, i.e. zero-
   extended to +4261412864.  A truncating cast now emits SEXT32 /
   ZEXT32 typed as the destination (then char/short narrowing).
3. `long long d = -16;` -- and `d = x`, `d += x`, `d = f ? i : ll`,
   `return x` from a long long function, an inlined return -- stored
   the int without widening: 0x00000000FFFFFFF0.  `hl_widen_native64`
   (SEXT32 / ZEXT32 by signedness; pointers and long long pass) sits
   at every one of those sites.  This one is not exotic; it had been
   hiding behind values that were positive or only ever read at 32
   bits.

`diff-test/corpus/d37_int64_widen.c` covers all three against gcc on
both hosts.  `cc_ucontext_layout` checks the header's offsets on
aarch64.  `dbt` is in `all` in both cross trees so the combination is
built on every `make`.

### 67. [RESOLVED 2026-09-08] stage08 cc builds SQLite 3.51.0: the library, the smoke test and the shell, byte-identical to the clang build

The pristine amalgamation (9.4MB, 265,876 lines, `sqlite/build.sh`'s
defines) is the largest input stage08 has taken.  It compiles in under
a minute under slow32-dbt, assembles, links against the selfhost libc
and crt0, and runs: `sqlite/build-stage08.sh` builds the library, the
smoke test and SQLite's own shell, and both programs print output
byte-identical to the clang build's under all three engines.  Every
fix below is generic; `tests/test_sqlite_bugs.c` covers the front-end
and back-end ones (twelve blocks) and is compiled with `-mlong-calls`.
The first nineteen fixes landed in 796d09b0 with the smoke test still
failing; the rest are what it took from there.

Preprocessor (pp.h):
- `#if` expressions stopped at the physical newline: SQLite's allocator
  selection spans four continued lines and was never chosen.
  `pp_skip_ws` now splices backslash-newline.
- `pp_skip_line` and `pp_read_body_text` ended at the physical line
  inside a continued `#error` message or a block comment.
- Macro expansion copied the whole 9MB tail per expansion, the macro
  table was a linear scan, and `#define vfsList GLOBAL(...,vfsList)`
  expanded a million times: expansion runs backwards into the consumed
  prefix, the table is hashed, and a macro's own name is disabled
  while its expansion is rescanned.
- The disable list is keyed by buffer position; a backwards expansion
  reuses prefix that a finished expansion's entry still covered
  (ROUND8 inside assert, right after a ROUND8) -- entries ending
  strictly before the call are dropped.  And C pre-expands arguments:
  `ROUND8(SZ_VDBECURSOR(n))`, where the argument's expansion holds a
  ROUND8, must expand it.  Substituted argument text is recorded as
  regions the disable check exempts.
- Stringizing a two-line argument left a raw newline in the string;
  whitespace runs now fold to one space (C11 6.10.3.2).
- A text-bodied macro (ten-digit `SQLITE_MAX_LENGTH`) was not
  substituted in `#if`.

Parser (parser.h):
- Nested function-pointer struct members (`void (*(*xDlSym)(...))(void)`),
  functions returning function pointers, arrays of function pointers at
  file scope, abstract function-pointer declarators in casts and
  sizeof, unnamed function-pointer parameters, multiple stars,
  qualifiers after the base type and after stars, unary plus, a bare
  `signed` (as a cast and as a declaration), `offsetof` in constant
  expressions.
- A tentative definition followed by the real one emitted the label
  twice (`sqlite3WhereTrace`).
- Block-scope statics with string, floating-point or address-constant
  initializers (`static const char *zFormat1 = "..."`).
- Type encoding: SQLite declares ~600 structs; the base-type field and
  struct table were widened (TY_PTR 0x1000, TY_UNSIGNED 0x40000).

Optimizer and back end:
- Dead-code elimination counted every phi's arguments as uses, so a
  loop-header phi and a switch-join phi feeding each other never died.
  The SSA is minimal, so sqlite3VdbeExec carried one such pair per
  case-local -- 384 phis at one join copied on ~190 edges, three
  quarters of the function (829K instructions -> 57K).  Uses from a phi
  now count only once the phi is proven live.
- `sltiu` zero-extends its immediate: `x <u -1` folded to a compare
  against 4095 (four sites in SQLite's 64-bit compares).
- A char or short local promoted to a register kept its wide value:
  `sqlite3StrIHash`'s u8 accumulator returned 5443, so a column's stored
  hash never matched.  Values are narrowed at assignment, at return
  and at parameter entry (hl_narrow).  Without it the parser takes a
  wrong reduce on its second action of CREATE TABLE.
- `-mlong-calls`: a jal reaches +/-1MB and the library alone is 1.2MB.
  Direct calls form the address in r2 (free at a call).  Both crt0s and
  the libc's call to main do the same, so the layout crt0, program,
  library, libc links.  Linker veneers (linker ISSUES-11) remain the
  general fix.
- Liveness sets: static, budgeted (8MB each, intervals beyond); grown
  on the heap they stranded every earlier size in the 64MB heap the
  stage07 linker fixes, and the debug build ran it dry.
- `-fopt=MASK` selects optimizer passes (a bisection aid).
- Capacity: ~40 ceilings raised (lexer buffer 12MB, phi args 2M,
  SSA stacks, codegen edge table); the assembly output streams to the
  file instead of being held whole; s32-as counts BSS instead of
  emitting it a byte at a time (129MB of tables took eleven minutes).

Toolchain and libc:
- stage07 emits any extern object declaration (`extern int x;` or
  `extern char x[];`) as a one-byte definition.  In the libc that
  overrode the linker's absolute `__mmio_base`, and every MMIO request
  polled ordinary memory forever.  C in this libc gets the data buffer
  from `__s32_mmio_data` in mmio_no_start.s instead.
- posix_fs.c / posix_time.c / posix_math.c / posix_proc.c (split from
  posix_more.c, GitHub issue 65): access, ftruncate, time, localtime/gmtime (via the
  GETTZ op), fabs, abort, getenv, and an assert that names its
  expression; strspn/strcspn live in string_more.c; headers fcntl.h,
  sys/stat.h (struct stat as the asm fstat fills it), struct tm, F_OK..,
  FILENAME_MAX.
- The preprocessor's reported line numbers drift by a few hundred
  lines in a big file (both directions); usable, not exact.

After 796d09b0 (each found by running the stage08-built programs,
tracing under the reference emulator and symbolizing):
- The switch pre-scan registered case labels only at the top level of
  the body: OpenRead/OpenWrite's labels sit inside OP_ReopenIdx's
  braces, so the dispatch tree sent them to the loop head and the
  cursor was never opened (the OPEN item above).  hl_sw_prescan
  descends into nested statements, stopping at an inner switch.
- `BG_COST_SZ` was a literal 40960, the old 8192-instruction ceiling
  times the nonterminal count, while BG_MAX_INST had grown to 262144:
  functions past 8192 instructions read costs, rules, folds and symbol
  bases off the end of the table, and the emitter printed `%hi(` over
  bytes of whatever lay there.  Sized from the ceiling; the labeling
  and frame-offset passes run on demand (bg_label_one, bg_foff_one),
  folding is restricted to foldable kinds, and a nameless symbol base
  is an internal error rather than garbage output.
- The return-value narrowing had landed inside `#ifdef S12CC_X64_HOST`.
- An `sqlite3_int64` literal 0 passed through a function-pointer
  member (`pMethods->xTruncate(pFile, 0)`) went as one word; the
  callee read the high register as it lay, memdb saw a grow, and the
  in-memory database was "malformed".  Function-pointer members now
  record their parameter types (ps_parse_fp_params; ND_MEMBER carries
  the base in `offset`) and sema converts the arguments as for a
  direct call.
- `0x80000000` was typed int and sign-extended into the high word of
  `db->flags`, setting SQLITE_CorruptRdOnly; literals with bit 31 set
  are unsigned (C11 6.4.4.1).
- `(*pCtx->pFunc->xSFunc)(...)` (OP_Function): a function-pointer
  member is pointer-typed, so the rule that strips the no-op star
  before a call missed it and the call went through the code word the
  pointer named.  Members are flagged (is_fnptr) and the star is
  stripped for them.  Only the shell reaches OP_Function.
- `~` and `!` in constant expressions (`static long ctrlMask = ~0L`);
  a parenthesised declarator, `char *(azHelp[])`, at file scope; a
  stray `;` at file scope; 1024 adjacent string literals (was 64; the
  index array is static, since 4KB per frame of the recursive
  expression parser overran the compiler's stack).
- `-dhir=NAME` dumps one function's HIR after the optimizer and again
  before register allocation.
- libc: stat/lstat/mkdir/chdir/opendir/readdir/closedir over the MMIO
  ops, getrusage, gettimeofday, signal, fsync/utimes stubs, strtod/atof
  over dtoa (its own file: the gen1 tools link the libc without dtoa),
  and the runtime's sscanf.c and convert_extra.c (strtoll, strtoull)
  compiled as they are; headers sys/types.h, limits.h, memory.h,
  errno values, S_IS*, struct rusage, _IONBF/BUFSIZ.
- The emulator loader capped the code segment at 2MB regardless of the
  header; the debug build of the library needs more.  64MB.
- Not a compiler bug, found by the same run: the a64 DBT had no
  code-buffer overflow guard (DBT-16).  The shell is the first guest
  large enough to fill it.

Follow-on 2026-09-08, from the GitHub-issue-39 batch: fixing `#if`
whitespace so a trailing comment no longer ends the expression changed
which branch SQLite's `SQLITE_INT_TO_PTR` chain selects.  Every `#elif`
there carries one, so the compiler had been falling through to the
`#else` (`((void*)(X))`) and now correctly takes `!defined(__GNUC__)`
(`((void*)&((char*)0)[X])`) -- which the constant evaluator could not
fold, and `sqlite3.c` stopped compiling at `aBuiltinFunc` with the
suite still 60/60.  `parse_const_unary` now folds `&((T*)K)[i]` to
`K + i * sizeof(T)`, the symbol-reloc path rewinds instead of erroring
when `&` is not over a name, and the three pointer-initializer sites
fall back to a folded constant (`ps_ptr_init_at`).

`sqlite/check-stage08.sh` is now the gate: it builds the amalgamation
with both compilers and requires the two programs to print the same
bytes.  The small suite cannot stand in for it -- 265,876 lines of
someone else's C is what finds this class of defect.

Still open: the preprocessor's reported line numbers drift.  (`getenv`
was the other item here; resolved 2026-09-09, selfhost ISSUES-68.)

### 70. [RESOLVED 2026-09-29] stage08 cc: INT64_MIN in a static initializer was 0

Found by cobol's hook differential (cobol/tests/kern-differential.sh):
built on kagura, where libcob and the test go through stage08 cc, its
hash differed from the Mac's clang build.  The test's edge table held
`(-0x7FFFFFFFFFFFFFFFLL - 1)`, which stage08 emitted as 0.  That is the
usual spelling of INT64_MIN and LLONG_MIN in a header, so any static
initializer built on it was wrong, silently.

The constant evaluator is 32-bit, with a high-word side channel
(pc_wide/pc_hi) that only a lone literal, unary minus/tilde and shifts
kept.  A binary `+` or `-` threw the high word away and sign-extended
the 32-bit result: `-0x7FFF...FFFLL - 1` has low word 0, so the value
became 0.  `&`, `|` and `^` lost it the same way.  And the comparisons,
`&&`, `||` and `?:` left a stale pc_wide behind, so `(0LL - 1) == -1`
would have been 1 with a high word of -1.

Fix (src/parser.h): `+ - & | ^` compute both words when either operand
is wide; comparisons and logical operators clear the high word (their
result is 0 or 1); `?:` keeps the chosen arm's.  `* / %` stay 32-bit
and are now an error when an operand does not fit 32 bits, instead of
dropping the high word.  Still open: `< > <= >= == !=` compare the low
words only, so a comparison of wide constants that differ only in the
high word is wrong.  No known code does that in an initializer.

Gates: stage08 99/99 with the fixed point; check-host-frontend; SQLite
acceptance with the rebuilt cc.s32x; eleven wide initializers agree
with clang.

### 71. [RESOLVED 2026-09-30] stage08 cc: no __builtin_nanf / __builtin_inff, so <math.h>'s NAN and INFINITY do not link

Found building cobol's libcob on kagura, where it goes through stage08
cc: the floating-point work used `NAN`, which runtime/include/math.h
defines as `(__builtin_nanf(""))` (and `INFINITY` as
`(__builtin_inff())`). clang folds both. stage08 cc does not know the
builtins, so it emits calls to them, and the link fails with
"Undefined symbol '__builtin_nanf'". Nothing warns before the link.

libcob no longer uses NAN, so this does not block anything today. The
fix belongs in stage08: fold `__builtin_nanf`, `__builtin_nan`,
`__builtin_inff`, `__builtin_inf` and `__builtin_huge_val` to their
constants, as `__builtin_sqrt` is already special-cased. Otherwise any C
source that uses the standard macros builds with clang and fails with
the self-hosted toolchain.

Fix (src/parser.h): the names fold to their constants in both places a
value is read. In an expression they are floating literals, a quiet NaN
or an infinity, typed float for the `f` forms and double otherwise.
In a static FP initializer, which reads a literal token or an integer
constant expression and never reaches the expression parser, they go
through ps_fp_builtin_bits. The first test run found that second path.
Test: tests/test_nan_inf.c (static initializers, expressions, the bit
patterns, a NaN unequal to itself). Gates: stage08 101/101 with the
fixed point; check-host-frontend; SQLite acceptance identical.

### 72. [RESOLVED 2026-09-30] Integer <-> floating-point conversions: unsigned and long long <-> float wrong on every target (DBT-20)

Found through the self-hosted dbt-x64 (tools/dbt/ISSUES.md, DBT-20),
whose floating point was wrong: its C helpers, compiled by cc-x64, ran
FCVT.S.L and FCVT.D.WU through casts the compiler got wrong. The same
casts were wrong under stage08 cc on SLOW-32, with the same bits. A
matrix of casts against the host found the family:

- `__builtin_sqrt[f]` was typed as the implicit int of an undeclared
  function, so a caller converted the double's bits as an integer
  (src/parser.h).
- long long <-> float moved the bits across unconverted: the cast
  lowering's widening and truncating cases excluded only double, so
  `(float)(long long)1` was 1.4e-45 and `(long long)f` the float's bits.
- Unsigned sources and destinations took the signed conversions:
  `(double)3000000000u` was -1294967296.0, `(unsigned)3e9` saturated.
- Assignment converted nothing across the int/fp line (`u = d` stored
  the double's low word, `f = u` the integer's bits). Neither did float
  arithmetic with an integer operand (`f * i`), `k += 1.5` or
  `f += d`, nor a long long arm of a double ternary.

Fix (src/hir_lower.h, src/sema.h): hl_int_to_fp and hl_fp_to_int do
every width and signedness, and every conversion site goes through
them. HI_FCVT_ItoF carries the source's shape in h_val (HL_CVT_UNS,
HL_CVT_64), since an operand's h_ty need not say: x64's widening ZEXT32
is typed plain TY_LLONG. On SLOW-32 the pair conversions are new
__fp64_cvt_* names (utoD, DtoU, ultoD, DtoUL, ltoF, ultoF, FtoL, FtoUL)
that stage08/hir_codegen.h emits as one FCVT, as the old six are; the
bodies are in builtins_fp64.s too. sema casts an assignment's rhs across
the int/fp line, as it already did arguments and returns. x64 gained the
unsigned sequences SSE lacks: a 64-bit conversion for u32, the halving
trick for u64 -> fp, and a 2^63 split for fp -> u64.

Three more defects surfaced on the way, each found by the tests above:

- stage08/hir_codegen.h wrote fneg.d, fsqrt.d and fcvt.d.l/l.d into the
  operand's own register pair when it had one. When LICM had hoisted
  that operand into a callee-saved pair, the loop rewrote it every
  trip: `d > -3e9 && d < 2e9` compared against -3e9 and +3e9 on
  alternate iterations. The results now go to the scratch pair.
  fortran/src's older copy always went through r4:r5 and never had it.
- cc-x64 read an unspilled f32 constant (HI_ICONST typed TY_FLOAT) into
  an XMM register as 0: hx_load_xmm rematerialised only HI_FCONST.
- cc-x64 pointed every function pointer in a static initializer at the
  start of .data: GIRELOC_SYMBOL was emitted as DRELOC_GLOBAL, its name
  index taken for a global's. dbt-x64's hook table (tools/dbt/hooks.c)
  called into data, the segfault in DBT-20. DRELOC_SYMBOL, with the
  addend, as cc-a64 has (codegen_x64.h, obj_writer.h).

Test: stage08/tests/test_fp_convert.c, the explicit and implicit
matrices, the loop invariant and a function-pointer table, returning
the first failing check. The kit compiler fails its first check. It is
also d38_fp_convert.c in the cross trees' diff-test corpus, against gcc.
Gates: stage08 102/102 with the fixed point; check-host-frontend; SQLite
acceptance identical; cc-x64 38/38 (kagura) and cc-a64 38/38 (podman,
arm64).

### 73. [RESOLVED 2026-10-01] stage08 libc: stdio had no buffer -- every character was a request to the host

`selfhost/src/libc/stdio.c` (stage08's `libc/stdio.c` is a link to it; the
earlier stages have their own copies, untouched) wrapped the host's read
and write one call to one request:
`fputc` wrote one byte, `fgetc` read one, and so did `fdputc` and `fdgetc`,
the fd-named functions the tools are built on.  Counted on the reference
emulator (entries to `read` and `write` in `mmio_no_start.s`), stage08's
tools over the compiler's own 117,783-line assembly:

| tool | requests | under the DBT | of it in the host's kernel |
|---|---|---|---|
| cc (buffers its own output) | 517 writes, 15 reads | 2.4 s | 0.03 s |
| s32-as | 2,325,382 reads, 345,262 writes | 1.62 s | 0.85 s |
| slow32dis (of s32-as.s32x) | 583,236 writes | 0.37 s | 0.19 s |
| slow32dump | | 0.30 s | 0.15 s |
| s32-ar (the libc's objects) | 272,396 reads | 0.11 s | 0.06 s |

**Why the fd-named functions exist.**  The early stages' compilers had no
pointers to structures, so no `FILE *`; file I/O was first written as
fopen/fread/fwrite over bare descriptors, which broke the real prototypes
as soon as pointers arrived, and was redone under names that could not
collide (`fdopen_path`, `fdputc`, `fdgetc`, ...).  The tools never left
them.  That is the state this entry works in; moving stage08's tools to
`FILE *` is a separate step, and after this one it changes no behaviour.

**The fix: a real stdio.**  A stream is a descriptor and a buffer, with the
behaviours of the clang-side runtime (`runtime/stdio.c`), which
`regression/run-libc-differential.sh` now holds it to:

- output gathers in the buffer and goes out a block at a time; stdout is
  line buffered, stderr unbuffered, files fully buffered; `setvbuf`
  changes it (it was a stub);
- input is read a block at a time; `ungetc` puts a character back (it was
  a stub that did nothing); `fseek(SEEK_CUR)` and `ftell` count from where
  the program is, not from the read-ahead;
- what stdout holds is sent before stdin is read, so a prompt with no
  newline is seen before its answer is awaited;
- `exit` is C now (it was a bare `halt` in `mmio_no_start.s`): it sends
  what every stream still holds, and ends the run with the status it was
  given.  The status used to be whatever the last call had left in r1 --
  main's return when `start.c` called it, an accident otherwise;
  `exit(37)` exited 0;
- `fopen` takes `r+`, `w+`, `a+` and opens `"a"` for writing at the end
  (it opened it for reading: the flags were 9, read and create);
- `putchar` and `getchar` are stdout's and stdin's (they were the DEBUG
  instruction and the host's GETCHAR request, two channels beside the
  descriptors, which a buffer on descriptor 1 would have put out of
  order).

The fd-named functions are the same streams, reached by descriptor: one
opened by `fdopen_path` or `fopen` has a stream, kept in a table by
number, and 0, 1 and 2 are stdin, stdout and stderr.  `fdputc(c, 1)`,
`putchar(c)` and `fputc(c, stdout)` fill one buffer.  A descriptor from a
bare `open()` has no stream and goes straight to the host, as before --
which is how the compiler reads its source and writes its assembly, and
it is untouched.

`mmio_no_start.s`: `putchar`, `getchar` and `exit` are no longer defined
there (`__s32_debug_char`, `__s32_getchar` and `__s32_halt` are, the last
with the status moved into r1).  Every link already had `stdio.s32o`:
`start.c` calls `__stdio_init`.

Written for stage07, which compiles this file for the compiler and tools
(stage08 compiles it again for `lib/`).

**After.**  Every tool's output is the same bytes as before, from the same
input.  s32-as 1.62 s -> 0.31; slow32dis 0.37 -> 0.03; slow32dump 0.30 ->
0.03; s32-ar 0.11 -> under 0.01; cc unchanged, as it should be.

**Tests.**  `regression/libc-tests/stdio_stream.c` (random writes, reads,
seeks and ungetc against a model in memory; the host's C library prints
the same lines from the same source), `stdio_turn.c`, `stdio_lines.c`,
`stdio_prompt.c` -- each built by clang against the clang runtime and by
stage08 against this libc, the outputs the same.  `tests/test_stdio_fd.c`:
the fd-named functions against a model, a FILE and its descriptor written
through in turn, a bare descriptor, a descriptor number reused after a
bare close.  `tests/test_stdio_exit.c`: files and stdout left unflushed at
exit, and exit's status.  Against the old libc the fd test fails at its
ungetc check and `exit(37)` gives 0.  Sixteen mutants of the new file
caught (three of them by the toolchain no longer building); one survives
and is equivalent (setvbuf to unbuffered keeps a buffer it no longer
uses).

The libc differential itself was passing over tests the self-hosted side
could not build -- "SKIP", and a summary of agreement.  That is a failure
now, the compiler is given the include path, and a test may have a `.in`
for its standard input.

Gates: stage08 104/104 with the fixed point; the kit differential, the
kit-tools differential and the stage07 differential (a kit staged from
this build); libc, linker and assembler differentials; SQLite built by
stage08, its acceptance identical; libutf built by stage08, its 503-check
harness and examples identical to the host's; LLVM interop; ABI
conformance; bootstrap purity.

Not done: the kit in `~/s32x` and the images are from before this; the
tools still call the fd-named functions; `tmpfile` is still a stub.

### 74. [RESOLVED 2026-10-02] stage08's tools are C against <stdio.h>: the fd-named calls are gone from them

s32-as, s32-ar, s32-ld, slow32dump and slow32dis were written over
`fdopen_path` / `fdputc` / `fdgetc` / `fdwrite` / `fdread` / `fdseek` /
`fdtell` with `int` descriptors -- a port made when the compilers had no
`FILE *` (ISSUES-73 has the history), and kept long after they did:
s32-ar.c's own header lists "FILE * -> int fd" among its porting changes.
451 call sites.  Since ISSUES-73 both sets of names are the same streams,
so moving off them changes no behaviour, and they are moved:

    fdopen_path -> fopen     fdclose -> fclose    fdseek -> fseek
    fdputc -> fputc          fdgetc  -> fgetc     fdtell -> ftell
    fdputs -> fputs          fdgets  -> fgets
    fdwrite -> fwrite        fdread  -> fread
    fdputuint(f, v) -> fprintf(f, "%u", v)
    the descriptors 1 and 2 -> stdout and stderr; int handles -> FILE *

The rewrite was mechanical (a script, kept to the call sites; comments
and strings untouched), and the handles were then retyped with the host's
compiler as the checker: each tool compiled against stage08's headers
with int/pointer conversions as errors, until none.

The tools include `<stdio.h>` -- stage08's, so the builds that use the
stage07 compiler pass `-I stage08/include` for them (stage07's own stdio.h
declares less), and link `printf_varargs` for the one fprintf.  `NULL`,
`EOF`, `SEEK_*` come from the header, no longer from each tool's own
defines.  The hand-written prototypes for the string and allocation
functions stay: they are `int`-sized on purpose, and stage08's string.h
is not.

`tools/host-shim.c` is deleted: it implemented the fd names over POSIX
descriptors so a tool could be built natively, and the tools now build
natively as they are (`cc -w s32-as.c`).

**Found by it.**  Every open in the tools is followed by `if (!f)` -- the
test for a null `FILE *`, carried through the port to descriptors, where
failure is -1 and the test is never true.  A file that was not there was
never reported: `slow32dis no-such-file` printed nothing.  It is the
right test again: "cannot open input".

**Checked.**  The tools before and after, over the same inputs (the
compiler's own 117,783-line assembly; an executable; the libc's objects):
the object, the archive, its listing and its extracted members, two
linked executables, the disassembly and the dumps are the same bytes,
and so are the messages.  The natively built s32-as writes the same
object as the guest's.  Gates: stage08 104/104 with the fixed point; the
kit, kit-tools and stage07 differentials; libc, linker and assembler
differentials; SQLite built by stage08; bootstrap purity.

**Not done.**  The compiler's own diagnostics still say `fdputs(msg, 2)`
(s12cc.c, hir_codegen.h, and the front end in `src/` that cc-x64 and
cc-a64 share): moving those means the two cross libcs too, and a run on
each of their hosts.  Its file I/O is bare open/read/write on purpose.

**Seen on the way, not fixed here (fixed since: ISSUES-77): stage07
compiles 32-bit unsigned division and remainder as signed.**  `v / 10` and `v % 10` with `v`
unsigned are a `div` and a `rem`; stage08 calls `__udivsi3` /
`__umodsi3` (hir_lower.h, hl_udivmod32), stage07 has no such lowering.
Wrong for any value of 2^31 or more: `fprintf(f, "%u", 4000000000u)`
from the stage07-built printf prints `UNSNQPUNQ`.  The stage07
differential has never shown it because nothing the tools compute
reaches 2^31.  It is the frozen compiler's, repairable in place.

### 75. [RESOLVED 2026-10-02] stage08 libc: the rest of the library -- what was missing, what was pretend, and three compiler defects behind it

ISSUES-73 made stdio real.  This is the same tour of everything else.

**What was there.**  An inventory of the library against its headers and
against the clang runtime: 29 functions declared and not defined; 80
defined and not declared (every caller of `acos` or `atan2` got an `int`
back in place of its `double`); and of what a hosted C library has, none
of `setjmp`/`longjmp`, `raise`, `atexit`, `abs`, `labs`, `atol`, `div`,
`ldiv`, `rand`, `srand`, `strnlen`, `strpbrk`, `strtok`, `strtok_r`,
`memrchr`, `strcoll`, `strxfrm`, `strerror`, `mktime`, `asctime`,
`ctime`, `difftime`, `strftime`, `clock`, `clock_gettime`, `nanosleep`,
`sleep`, `fdopen`, `freopen`, `getline`, `fgetpos`, `fsetpos`, `setbuf`,
`isblank`, `iscntrl`, `isgraph`, `fabsf`.  And among what was there,
pretence: `signal` accepted a handler and forgot it, `abort` was
`exit(134)`, `tmpfile` returned NULL, `perror` printed "error", `strtol`
knew nothing of overflow, `atoi` skipped three of the six white-space
characters, and `usleep` sent the host request number 11 -- FLUSH -- so
nothing built against this library had ever slept.

**The check, first.**  `regression/run-libc-differential.sh` compared the
two libraries with each other.  Two libraries written in one tree can be
wrong the same way -- and where one source is compiled into both, their
agreement says nothing about the library at all.  So it has a third leg:
a test marked HOSTLEG is also built with the host's compiler against the
host's C library, and both libraries must print what that prints.  All
three run in one time zone, one with daylight time.  Fourteen new tests,
ten of them with the host leg; a test of this kind prints only what the
standard fixes (nothing that depends on the width of `long`, on a
locale, on the words of an error message).

The third leg found the clang runtime wrong where the two had agreed, or
would have: `strtol`'s overflow and "0x", `mktime`, `strftime`,
`freopen`, `strcasecmp`, `RAND_MAX`.  Those are runtime ISSUES-21 to 27.

**What the library has now.**

- `<stdlib.h>`: `strtol` as the standard has it (the value gathered
  below zero, so no test needs a wider type); `atoi`'s white space; `atexit` (32, the last registered first,
  one registered on the way out run next), `_Exit`, `_exit`; `abs`,
  `labs`, `atol`, `div`, `ldiv`, `system`; `rand` and `srand`, number for
  number the clang runtime's, so a program prints one sequence whichever
  compiler built it.
- `<signal.h>`: `signal` and `raise` for real -- a table, the handler
  called with the signal's number before `raise` returns, `SIG_IGN`
  honoured, the default action the end of the run with 128 + the number
  -- and `abort` through `SIGABRT`, running no `atexit` function.
  Nothing outside the program sends it a signal, so this is all there
  is; it is what the standard requires.
- `<string.h>`: `strnlen`, `strpbrk`, `strtok`, `strtok_r`, `memrchr`,
  `strcoll`, `strxfrm`; `strerror` with the words a Linux library uses.
- `<time.h>`: `mktime` (localtime's inverse, fields brought into range),
  `asctime`, `ctime`, `difftime`, `strftime` with every conversion C99
  names, `gmtime_r`, `localtime_r`, `clock` (the time since the first
  call: the host reports no processor time), `clock_gettime`,
  `nanosleep`, `sleep`.
- `<stdio.h>`: `fdopen`, `freopen` (the same `FILE`, so stdout stays
  stdout), `tmpfile` (made, opened and unlinked), `getline`, `getdelim`,
  `fgetpos`, `fsetpos`, `setbuf`, `perror` through `strerror`.
- `<setjmp.h>`: `setjmp` and `longjmp`.
- `<ctype.h>`: `isblank`, `iscntrl`, `isgraph`, `isascii`, `toascii`.
- The headers say what the library is: `const` where the standard has
  it, `size_t` and `void *` for `fread`/`fwrite`, declarations for the
  transcendentals, `qsort`, `bsearch`, the `v*printf` family, `sscanf`.

**One source where there was none.**  `mktime` and its family, and
`strerror`, were missing here and wrong or absent there, so each is
written once -- `runtime/time_std.c`, `runtime/strerror.c` -- and built
into both libraries, as dtoa and printf already are; the host leg is
what checks them.  `setjmp.s` is the clang runtime's, respelled in the
operand form both assemblers read (its object is the same bytes).  The
rest is this library's own: `libc/string_std.c`, `stdlib_std.c`,
`stdio_std.c`, built in phase 2 only, and additions to the files stage07
also compiles, kept to what it compiles.

**The compiler, 1: a function that calls setjmp.**  The library had no
`setjmp`, so no program this compiler built had called it, and the first
one to do so counted 0, 0, 0 in a `volatile int`.  `volatile` is read
and dropped; the local was in a callee-saved register, which `longjmp`
puts back as it was when `setjmp` was called.  A function that calls
`setjmp` now keeps its named locals in memory -- all of them, which
gives volatile ones what they are owed and the rest more -- including
the high word of a `long long` or `double`, which is a slot the SSA pass
makes for itself and which went on living in a register after the first
fix (the test that found it: a `volatile long long` total of
60000000000 came back 34230196224).  Two things share storage between
values whose lifetimes are disjoint along the paths the flow graph has,
and the way back from `longjmp` is not one of them: spilled values'
slots (GitHub issue 77), and the frame space of a block that has ended.
Neither is shared in such a function.  `src/hir_ssa.h`,
`stage08/hir_regalloc.h`, `src/parser.h`; `tests/test_setjmp.c`.

**The compiler, 2: an array of a typedef'd array type.**  `typedef int
jmp_buf[21]; jmp_buf handlers[4];` was four pointers: sixteen bytes for
336, and `setjmp(handlers[n])` stored through whatever a zeroed word
pointed at.  A typedef of an array type is spelled, inside the compiler,
as a pointer to the element with the dimension on the side, and every
declarator but the plain `jmp_buf env;` lost the dimension -- at file
scope, in a function, as a `static` in a function (one pointer), as a
structure member.  Nothing said so.  Each is now the two-dimensional
array it is, the typedef's dimension the inner one.

**The compiler, 3: sizeof.**  `sizeof(jmp_buf)` was 4 for the same
reason; `sizeof a[i]` of any two-dimensional array was 4, the row having
decayed before sizeof saw it; `sizeof(int[5])` did not parse.  All three
are the array's size.  `tests/test_typedef_array.c`.

**What a real strtol broke.**  s32-as read its literals with `strtol`,
and its expression reader takes a minus sign itself and negates what
follows: `.word -2147483648` was `-(strtol("2147483648"))`, right only
because the library's `strtol` let 2^31 wrap.  The standard's clamps, and
the word assembled as 0x80000001.  The stage08 suite stayed green, and
both kit differentials; the assembler differential
(`run-as-differential.sh`, the host assembler as oracle) said so, on the
one test in its corpus with that constant.  The assembler has its own
reader now, `as_word`, which says what it means: a 32-bit word, written
signed or unsigned, taken modulo 2^32.

**What the test for that found.**  Three faults put into `as_word` by
hand all passed the assembler differential: compiler output is decimal,
one value a line, and reaches the reader by one path.  So the
differential has a generated case with a word in every spelling --
signed and unsigned, hexadecimal in both cases, octal, at and around
2^31 and 2^32-1, as data and as immediates -- and the two assemblers
disagreed on it at once, on something else: **`.word` with more than
seven values assembled the first seven and said nothing about the
rest.**  A line was split into an array of eight tokens by a loop that
stopped at eight.  The deployed kit's assembler does it too; stage08 cc
writes one value a line, so nothing it produced ever lost any.  The
token array grows.  And a file the differential writes for both
assemblers is one both must take: for those a rejection is a failure,
where it was a skip.

That one-line change to `handle()` is what ISSUES-76 is about.

**What new names broke.**  SQLite's shell port carried its own `system`
and `atexit` because the libraries had none, and the link reported them
twice.  The port's are removed (its `atexit` kept what was registered
and nothing ever ran it).  And `system` is a file of its own in both
libraries, so an archive member of its own: a program that brings one
links, and uses its own.

**Also found.**  `build-s12cc.sh` assembled the library under `set -e`
without guarding the assembler's exit: when `setjmp.s` did not assemble
the script ended without a word.  It says which file.

**Not done.**

- `scanf` and `fscanf`: `sscanf` scans a string, and reading a stream
  needs it rewritten over a character source.  Locales other than "C",
  wide and multibyte characters, `tmpnam`, memory streams.
- `errno` after a failed open is EIO whatever the host said: the request
  carries no error number back.
- `time_t` is 32 bits here and 64 in the clang runtime.
- Above 127 the two libraries' `<ctype.h>` differ on purpose that is
  nobody's: the clang runtime's tables are Latin-1, this library's
  functions are the "C" locale's.  The test stops at 127.
- stages 05 to 07 carry the same `usleep` (request 11) in their own
  `mmio_no_start.s`.  Nothing in them sleeps; they are left as they are.
- `fseek` and `ftell` are declared with `int` where the standard has
  `long`: one type on SLOW-32, and the cross compilers' libraries, which
  share these headers, define them with `int` on machines where `long`
  is wider.

**Checked.**  `run-libc-differential.sh`: 20 tests agree, ten of them
with the host's library as well, three with their output written down
(`.expect`: where the host cannot be asked and both libraries build the
code from one source, a test without one compares that source with
itself -- two faults put into `strtoul` and `strftime` passed for that
reason until those files existed).

Faults put in by hand, one at a time, each with the build and the check
its change calls for: 107 across this library, the clang runtime, the
shared sources, the compiler, stage07 and the assembler.  The first
pass, of 95, let twelve through.  Seven were tests that did not look --
week 53 of a leap year that begins on a Wednesday, a zone offset with
minutes in it, `freopen` onto a descriptor with another number,
`strtoul` at exactly 2^32, three in the assembler's literal reader --
and each is caught now.  One was a comparison that could never be true,
which is removed.  Two were the harness's own: a build that did not
rebuild, and a compile error that left the previous run's binary to be
run again.  (A thirteenth made a test loop for ever and stalled the run:
the differential has a time limit per test now.)  Two remain, and are
not defects: `fdopen`'s mode, which
no test can tell from another while neither library refuses a write to
a stream opened for reading (the host refuses the transfer when the
buffer is sent); and the allocator's refusal to share spill slots in a
function that calls `setjmp`, which with every named local in memory
has nothing left to protect today.

Gates: stage07 55/55; stage08 108/108 with the fixed point; the kit,
kit-tools and stage07 differentials; libc, linker and assembler
differentials; SQLite built by stage08; libutf; LLVM interop; ABI
conformance; bootstrap purity; the host build of the front end; cc-x64
builds itself and what it compiles; cc-a64's suite on an arm64 host
(38/38).  And for the clang runtime's side: regression 100/100, the
engine differential (its four documented divergences), Fortran 30/30,
the COBOL harness 790 with majesty and CCVS unchanged, the dBASE reports
byte-identical before and after, mdfix's 95 runs.

Not run: anything cc-x64 built.  That wants an x86-64 Linux host.

### 76. [RESOLVED 2026-10-02] stage07: a tail call handed its callee a pointer into the frame it had just popped (the assembler's "spurious symbol")

Since 2026-09 the self-hosted assembler's relocation tables have been
fixed arrays with a note beside them: converting them to grow on demand
made the assembler emit one spurious symbol -- in stage07-compiled
builds only, and only once a table actually grew.  A month of work got
as far as "stage07 miscompiles `handle()`" (splicing stage08's code for
that one function into stage07's assembly fixed it) and stopped there,
with a list of things it was not: not frame under-allocation, not the
allocator, not reproducible in a small program.

ISSUES-75 changed one declaration in `handle()` -- an array of eight
token pointers became a pointer -- and the next build of the stage08
compiler did not link: five unresolved symbols with unprintable names.

**From the artifact.**  The five names were the same four bytes, F0 FE
FF 0F: the address 0x0FFFFEF0, a place on the stack.  Each came with one
JAL relocation, at a text offset where the source has an ordinary `jal
r0, .Lnnn`.  So a label's name had been read from memory that held a
stack pointer where the name's characters should be.  The same source
built natively assembles the same input to the very object the deployed
assembler writes: the source is right.  And stage07's code for
`handle()`'s `jal` case ends

    addi r5, r30, -200          # sym, a local array
    ...                         # restore the saved registers
    addi r29, r29, 1444         # pop handle()'s frame
    jal  r0, add_reloc_ex       # and jump

`return add_reloc_ex(S32O_REL_JAL, off, sym, rel_add);` as a tail call:
the frame is popped first, and `sym` is in it.  `add_reloc_ex` and what
it calls build their frames from where `handle()`'s began.  The usual
chain under it is shallow -- a few small frames, which stop short of the
array -- and the name is read intact.  When a table grows the chain
goes through `realloc` and `malloc`, reaches the array, and leaves a
saved register where the name was.  Every recorded symptom is that:
only `handle()` (the one function that passes a local array to a call
it returns), only on growth, sensitive to anything that moves a frame --
which is why reordering hid it, why swapping the allocator moved it, and
why a small reproducer with small frames was clean.

**The repair** is stage08's, which met the same thing in its own parser
(`return parse_assign(p, var.text)`) and has refused such tail calls
since: before a function's code is written, scan it for a local's
address used as anything but the address of a load or store, or passed
to a call; if there is one, make no tail calls from that function.
Ported to `stage07/hir_codegen.h` as it stands.  stage07's code for the
assembler goes from 38 tail calls to 1 (`add_reloc`, which passes on
only what it was given).

`tests/test_tail_escape.c`, in stage07's suite and stage08's: a local
array, a pointer to one, and an address computed from one, each passed
to a returned call whose callee writes a frame as large over where it
was before looking; a function with nothing of the kind, which stays a
tail call.  It fails at its first check under the compiler before the
repair.

The assembler's tables can grow now.  That conversion is not made here.

**What kept it hidden for a month** is worth a line.  The evidence was
gathered where the symptom was -- the assembler's tables, its allocator,
its frames -- by probes that moved the frames they measured.  It was
found from the other end: the garbage itself said "this was a stack
address", and the compiler's output for the one line that passes that
address said the rest.

### 77. [RESOLVED 2026-10-02] stage07: 32-bit unsigned division and remainder were signed

Recorded in ISSUES-74 as seen and not fixed.  SLOW-32's `div` and `rem`
are signed, and stage07 used them whatever the operands' type:
`4000000000u / 10` was -29496729, and the `printf` stage07 builds for
the stage08 compiler and tools printed `%u` of 4000000000 as
`UNSNQPUNQ`.  stage08 has called `__udivsi3` / `__umodsi3` for unsigned
operands since Doom's `hash % numlumps`; stage07 had no such lowering.

Ported: `hl_udivmod32` and its two uses (the binary operator and the
compound assignment) into `stage07/hir_lower.h`, and the two routines
into `stage07/builtins64.s` for programs linked against this stage's own
runtime (stage08's build links stage08's, which had them).

`tests/test_udiv32.c`, in both suites: dividends and divisors at and
above 2^31, the compound forms, signed division left signed, the
narrower unsigned types (which promote to int), and the decimal
conversion that showed it.  It fails at its first check under the
compiler before the repair.

`stage07/Makefile` did not list the `hir*.h` files among the compiler's
sources, so `make` after an edit to the code generator rebuilt nothing;
it lists everything `s12cc.c` includes.

### 78. [RESOLVED 2026-10-02] stage08 cc: a local object did not hide a typedef of the same name

```c
typedef struct { ... } host;            /* file scope */
...
    char host[128], addr[64];
    snprintf(addr, sizeof addr, "%s", v && *v ? v : (host));
```

"Is this identifier a typedef name" was the only question `is_type`
asked, so `(host)` was a cast and the expression after it did not
parse: `error: unexpected token in expression`, reported at the macro
that had produced the parentheses.  Where the cast did parse it changed
the value -- `(port) - 1` was -1 converted to `port`, `sizeof(host)` the
typedef's size and not the array's.  C99 6.2.1p4: the inner declaration
hides the outer for the rest of its block.

`is_type` now says no when the function being parsed has an object of
that name in scope (`find_local`).  Only inside a body (`ps_in_body`):
the table of locals still holds the last function's parameters while
file-scope declarations are read, and `int pg_connect(const char *host,
...)` followed by `static host g_in[128];` is exactly what the source
that showed this does.  Typedef names declared inside a function are
still file-wide here, as before.

It surfaced in `cobol/libcob/esql.c`, which this compiler builds on a
machine without LLVM (`cobol/cctool.sh`): the PostgreSQL connection
code of 2026-09-30 has a local `host` under the file's `host` type, so
that fallback had not built since.  Nothing had looked.
`cobol/tests/selfhost-libcob.sh` looks now.

`tests/test_typedef_shadow.c`: the cast that was not one, the value
that changed, `sizeof`, a block where the name is hidden and the next
where it is the type again, a parameter of the name, and the typedef at
file scope after a function whose parameters had it -- an object, a
member, a size, a cast, another function's parameter.  It does not
compile under the compiler before the repair, nor under four mutants of
it (the rule dropped, applied outside a body, the body never entered,
never left); two of those passed until the file-scope uses were added.

### 79. [RESOLVED 2026-10-03] stage08 cc: a long long product was a __muldi3 call

HIR had no high-word multiply, so `a * b` on `long long` -- and
`(long long)a * b` on two ints -- marshalled four words and called
`__muldi3`, where SLOW-32 has mulh and mulhu.  The kinds came up from
the COBOL front's copy of the HIR headers (`cobol/src/hir`, its islands
needed them first): HI_MULH and HI_MULHU in hir.h with `hi_is_binop()`
for the passes that classified binary operations by the ADD..SGEU
range, folding and CSE in hir_opt.h, BURG patterns, the allocator's
src1 reuse, mulh/mulhu in the emitter.  `hl_ll_mul` (hir_lower.h, both
the binary and the compound-assignment paths) makes the product: MUL
and MULH when both operands are sign-extended words (hl_widen64's SRA
by 31), MUL and MULHU when zero-extended, else MULHU and two MULs for
the low 64 bits of a pair product.  `(long long)a * b` is two
instructions and a frameless leaf.  SQLite's stage08 build: 97 call
sites became mulh, 226,664 static instructions -> 226,317, output
identical; stage08 109/109 with the fixed point, host front ends, FP
differential.  The 64-bit hosts' native path is untouched (the helpers
sit outside its #ifndef).  The Fortran front's copy (fortran/src) does
not have them yet.

### 80. [RESOLVED 2026-10-03] cc-x64 / cc-a64: a 64-bit global initializer kept only its low word

GitHub issue 84, found by a peer session on kagura while it validated
DBT-22.  `codegen_x64.h` and `codegen_a64.h` built a scalar global's data
from `ps_ginit[i]` alone: `static long long sn = -2;` read
0x00000000fffffffe, `0x9E3779B97F4A7C15ULL` lost its high word, and
`1ULL << 32` -- a zero low word -- was taken for uninitialized and went to
BSS as zero.  Since June; latent, because every 64-bit global in the DBT
sources is zero-initialized and the x64 diff corpus had no such case.  The
SLOW-32 backend has always emitted both words (hir_codegen.h), which is
why stage08 itself never showed it.

Both cross codegens carry the high word now (`cg_glob_init_hi`, for a
`long long` scalar), and "has an initializer" asks both words.  Tests:
`stage08-cross-a64/tests/cc_llong_ginit.c` in `make test`, and the same
program as `stage08-cross-x64/diff-test/corpus/d39_llong_ginit.c`.  On
real AArch64 Linux (podman) HEAD's cc-a64 exits 2 on it and the fixed one
1, tree and HIR pipelines both; cc-x64's object was checked on the Mac to
hold all four 64-bit values.  Confirmed on kagura (x86_64) the same day:
diff-test 39/39 with d39 at exit 1 like gcc, twelve reproducers matching
gcc (the ten with a 64-bit static or global failed before), a wider probe
(INT64_MIN, `long` -3, `unsigned long` 0xFEDCBA9876543210, `size_t` 1<<32,
a static double, a null pointer) matching too, and dbt-x64 and s32fast-hir
rebuilt by it both giving 0x8d70b2b on benchmark_core.

### 81. [RESOLVED 2026-10-07] stage08 cc: a struct member read after a call took its address reloaded from the wrong frame offset

Found 2026-10-07 by cobol's selfhost-libcob gate when libcob gained
the IEEE formats (cobol queue item 20): a FLOAT-DECIMAL-16 value came
back with its scale lost, and only in the runtime the kit's cc.s32x
built. The reproducer is eleven lines:

    typedef struct { unsigned m[4]; int neg; int scale; } W;
    static void touch(int *scale) { if (*scale > 1000) *scale = 0; }
    static void t3(void) { W w; w.scale = 3; touch(&w.scale); int k = w.scale; printf("%d\n", k); }

prints 0 (clang: 3). The emitted code puts `w` at r29+8, stores the 3 at
r29+28 (8 + the member's offset 20) and passes `addi r3, r29, 28` --
right -- then reloads the member after the call with `ldw r4, r29, 40`:
the member's offset 20 added to itself, or the struct's own offset lost.
The same with the struct copied from a pointer (`W w = *w0`) and with
`memcpy`; a plain local int, an array element (`&a[1]`), a member
through a pointer (`&w->scale`) and a pointer variable (`int *p =
&w.scale; touch(p)`) are all right -- it is the direct `&local.member`
argument, and the read of that member after the call. Not the whole
struct being address-taken: `&w` passed is fine (bt3 of the session).

Worked around in cobol/libcob/libcob.c the same day (sf_store copies the
scale to a local int before `ieee_round_digits(w.m, &sc, ...)`; the
form stays, it is fine code), then found and fixed here. The mechanism:
the BURG selects the read as LOAD(faddr) while its operand is
ADDI(alloca, 20), and takes the offset from `bg_foff[operand]` at
emission; the register allocator's call-split (`ra_new_split_copy`)
then replaces that operand with a fresh HI_COPY for the value's life
after the call -- whose `bg_foff` it initialized to 0. So the fold stood
and the offset was gone: fp + 0 + 20. The copy now carries its source's
frame-address chain (`bg_foff`) and symbol-address chain (`bg_ssym`,
`bg_soff`; the saddr path was guarded and merely lost its fold). Why
only the direct `&local.member` form showed it: a plain local or an
array element is not an ADDI chain, and `int *p = &w.scale; touch(p)`
gives the load a different operand. Test
`tests/test_member_addr_call.c` (exit 1 on the old compiler, 0 on
this); stage08's suite with the self-rebuild gate; cobol's
selfhost-libcob gate against the rebuilt kit.

### 82. [RESOLVED 2026-10-07] stage08 cc: the integer promotions were skipped -- an unsigned char operand made the result unsigned

Found 2026-10-07 by cobol's selfhost-libcob gate when libcob gained the
2014 date and time functions (cobol queue item 27): TEST-FORMATTED-
DATETIME("hhmmss.sss", "123456x78") returned 0 where the clang-built
runtime returned 7, the position of the x. The reproducer:

    static int g(const unsigned char *p)
    { return ((p[0] >= '0' && p[0] <= '9' ? p[0] - '0' : -1) < 0); }

gives 0 for "x" (clang: 1). The emitted compare is `sltiu r1, r1, 0`,
an unsigned less-than-zero, never true: the ternary's type was taken as
unsigned int because one branch is `unsigned char - '0'`, and
`sema_arith_type` passed an operand's TY_UNSIGNED straight into the
result. C's integer promotions come first (C90 6.2.1.1): a char or
short, signed or unsigned, is an int in any arithmetic, comparison,
shift or unary minus, and only an unsigned operand of int's rank or
wider makes the result unsigned. The same flag reached comparisons
(`unsigned char c; c > -1` was an unsigned compare, false), shifts
(signedness from an unsigned char LHS) and unary minus and ~.

How it hid: SQLite byte-identical, the COBOL corpus, 82 stage08 tests.
An unsigned char - constant that is then compared against zero or a
negative is rare in that code; the runtime's new scanner had it in a
macro used at every digit. Fixed in sema.h: `sema_promote` applied in
`sema_arith_type` (so the ternary and the arithmetic operators), the
comparison rule, the shift rule and unary minus / ~. Test
`tests/test_int_promote.c` (exit 1 on the old compiler, 0 on this, 0
with clang); stage08's suite with the self-rebuild gate; cobol's
selfhost-libcob gate against the rebuilt kit.

### 83. [RESOLVED 2026-10-08] stage08 cc: a hex escape stopped after two digits, and an out-of-range escape was accepted

Found 2026-10-08 when libutf's harness (`tests/test_color_ops.c`, its
new `collate_locales` table) compiled under stage08 cc and not under
clang: `{ "sv", "\xC3\xA4b", "ab", 1 }` is "hex escape sequence out of
range" to clang and gcc, because a hex escape takes every hex digit that
follows it (C90 6.1.3.4) and the `b` is one, so the escape is `\xA4b` =
0xA4B, which no char holds.  stage08's `lex_parse_esc` read at most two
digits and so produced the three bytes 0xC3 0xA4 'b' the author meant --
the program ran, 601/601 identical to the host build once the host side
was patched.  The silent leniency has two edges: `"\x0041"` was 0x00 '4'
'1' where the standard says it is the one byte 'A', and a program the
other compilers refuse went through.

`lex_parse_esc` (selfhost/src/c_lexer.rl, shared by stage08 and the two
cross compilers through symlinks) now consumes every hex digit,
saturating above 255 while it goes, and calls `p_error` for a value over
255 or for `\x` with no digit; the octal branch gets the same range check
(`\777`).  `p_error` lives in parser.h, which s12cc.c includes after the
lexer, so the lexer carries a static forward declaration.  The test for
it then tripped a sibling in `lex_parse_chr`: `'\xff'` was 255 where
clang's slow32 (char signed, as stage08's own `ldb` loads say) makes it
-1 -- C90 6.1.3.4 reads the byte as a char -- so a char constant above
127 is now sign-extended.  No source stage08 compiles carried a
high-bit char constant (SQLite's one, `#if 'A' == '\301'`, is in a
preprocessor condition, where pp.h still reads a raw byte and knows no
escapes -- an edge left as it is).  Test: `tests/test_hex_escape.c`.  libutf's own copy was fixed on the other
machine's side as `"\xC3\xA4" "b"`; scripts/build-libutf.sh links the
harness with a 4 MB stack now (co_sort_words has a 1.1 MB frame -- two
arrays of UTF_BUFSIZE/2 elements -- and the 1 MB stack faulted under
`[sort]`).

### 84. [RESOLVED 2026-10-09] stage08 cc: sizeof of a string literal is 4, the size of a pointer

Noticed 2026-10-08 writing the test for item 83: `sizeof("A")`,
`sizeof("\n\n")` and the rest all come back 4 under stage08 cc.  A string
literal is an array of char (C90 6.1.4), so `sizeof("abc")` is 4 by
accident and `sizeof("A")` is 2; the `char buf[sizeof("...")]` and
`strncmp(s, "pfx", sizeof("pfx") - 1)` idioms are both wrong here.  No
source stage08 builds today uses the form (grep over selfhost, cobol,
sqlite3.c: none), which is why nothing has tripped.  The literal's type
in sema is the pointer it decays to; sizeof (and only sizeof, and the
address-of case) wants the array.

Fixed 2026-10-09: `ps_sizeof_node` sizes an ND_STRING as its pooled
length plus the NUL (concatenated literals included).  The test found a
second defect on the same path: `sizeof ( expression )` stopped at the
closing parenthesis, so `sizeof("abc")[0]` applied `[0]` to the size
instead of sizing `("abc")[0]` -- the parenthesized expression is the
start of a postfix-expression (C90 6.3.3).  parse_postfix's loop is now
parse_postfix_from(n), and both sizeof paths (the expression parser and
the constant evaluator) continue the operand through it.  Test:
tests/test_sizeof_string.c.  Gates: stage08 112/112 with fixed-point,
check-host-frontend, SQLite stage08 == clang, libutf identical.

### 85. [RESOLVED 2026-10-10] stage01 cc.fth: STRUCT-SIZE was compiled without its TYPE-SIZE and ALIGN-UP calls

Found by the Forth 2012 pass over the kernel (forth/ISSUES.md, 2026-10-10).
`STRUCT-SIZE` (cc.fth) calls `TYPE-SIZE` and `ALIGN-UP`, both defined
later in the file; `TYPE-SIZE` calls `STRUCT-SIZE` back.  The old kernel
printed `TYPE-SIZE ?` and `ALIGN-UP ?` while loading cc.fth -- the two
lines were in every stage01 run's output -- and then carried on compiling
the rest of each line, so the compiled `STRUCT-SIZE` had no call where
either name stood: a struct's size came out as its last field's offset plus
that field's *type code*, unaligned.  Nothing in the stage02-06 C sources
depends on a nested struct's size, which is how it lived this long.

The kernel now makes an undefined word `-13 THROW`, which abandons the line
and leaves the definition hidden; cc.fth stopped loading at that point and
the defect had to be fixed: `DEFER TYPE-SIZE` before `STRUCT-SIZE`, the
real body as `(TYPE-SIZE)` with `' (TYPE-SIZE) IS TYPE-SIZE` after it (the
pattern the file already uses for PARSE-EXPR), and `ALIGN-UP` moved above.
In the same pass, every definition that called itself by name (`PARSE-NUM`
in asm.fth; `TYPE-SIZE`, `PP-EVAL-UNARY`, `CC-TOKEN`, `PARSE-UNARY` x7,
`PARSE-TERNARY` in cc.fth) now says `RECURSE`: the kernel smudges a
definition until `;`, as the standard requires, so a name inside its own
definition means the previous definition of that name.  Gate: the stage
chain `selfhost/run-stages.sh --to stage06`.

### 86. [RESOLVED 2026-10-11] stage08 cc: the dominator-tree children were stale in a function with nothing to promote, and the call-site split walked them

Found by the Fortran front at its 2026-10-11 re-sync with stage08 (the
copy in fortran/src had been taken 2026-08-31; the two trees are
identical past the banner again).  FCVS 2.1 went 192 -> 189 on the
re-synced backend; two causes.

**The stale table.**  `hir_ssa_construct` built the dominator-tree
children (`ssa_dtc`) only past its early return for `ssa_npromo == 0`,
because phi insertion was their only reader.  GitHub issue 67's
call-site splitting (`ra_split_at_calls`, `ra_csplit_on_dom`) walks
them from the allocator, long after -- so a function with nothing to
promote walked the PREVIOUS function's tree.  FM715's `CF716`, a
CHARACTER*10 function whose only locals are its hidden result pointer
and length, has three RETURN arms behind an arithmetic IF; the stale
table said the first arm dominated the other two, the split of the
result pointer at the first arm's `f77_strcpy` was rewired into them,
and they read a copy they had never executed: `f77_strcpy` wrote to
address 0.  `ssa_idom[]` itself was right (computed before the
return), which is why `licm_dominates` never misbehaved.  Fix: build
the tree before the early return.  Latent for C: a function with every
local address-taken, a value passed to a call and used after it, and a
previous function whose tree happens to cover the block numbers.
Gates: stage08 112/112 with the fixed point, SQLite byte-identical,
host frontend, FCVS 192/192.

**Code after a terminator.**  `hcg_block` takes the block's LAST
instruction as its terminator, and GitHub issue 72 drops the jump of a
RET (or BR) to the block laid out next.  So anything emitted after a
terminator in the same block RUNS.  The C lowering never does that
(`hl_stmt`'s ND_BLOCK loop skips statements after one), but the
Fortran front did, at an unlabelled statement after RETURN: in FM509
the body of the next ENTRY, parsed with phantom dummies, called through
one's address once the RET's jump was gone.  `ssa_build_cfg` already
found the FIRST terminator, with a comment allowing dead code behind
it; that tolerance is now a contract violation it reports and stops on
(`s12cc: instructions after a block's terminator`), and the Fortran
front opens a fresh block for such a statement.  The COBOL copy
(`cobol/src/hir`) carries both changes.  Fortran gate tests `entry2.f`
and `charfn1.f` reproduce the two shapes; a mutant without the fixes
faults on both.

### 87. [RESOLVED 2026-10-14] cc-x64: va_arg(double) read the XMM save area that no caller filled

cc-x64 passes every argument, a double too, in the GP sequence: HI_CALL
marshals each into the next of rdi..r9 as bits, then the stack.  The
callee side of a variadic function was SysV's: named doubles counted
against XMM0..7, and `va_arg(ap, double)` took the next XMM save slot.
No caller ever put anything in an XMM register for it, so a variadic
double was right only when XMM0 happened to hold the value -- often, it
being the last FP value computed, which is how `printf("%.2f", x)` kept
working -- and every GP argument after a double read one slot early.
Found when real sigaction (tools/dbt/ISSUES.md, DBT-27) let dbt-x64's
`-Q` probe run: its line, `"[%7.1fs] PC=0x%08X ... %s"`, printed the PC
in the SP column and faulted on the `%s`.  cc-a64 was right.

Fix (hir_codegen_x64.h): named parameters are all counted in the GP
sequence, and HI_VA_ARG takes a double from the GP slots / the stack.
Every caller of a cc-x64 variadic function is cc-x64, so the GP
sequence is the whole convention.  The same commit taught libc_x64's
printf and snprintf that `%ld`, `%lx` and `%zu` are 64 bits on an LP64
host (they read an int) and the `-` flag (it printed `%-28s` literally).
diff-test/corpus/d40_varargs_double.c: doubles first, last, among
ints, past six registers and after a named double, and a format-string
walk; it segfaults under the previous cc-x64, passes on both cross
trees (40/40).


### 88. [RESOLVED 2026-10-14] stage08 cc: phi(undefined, x) became x where x did not dominate; a frameless leaf read its stack arguments through the caller's r30

Two wrong-code bugs that fort370 (FORTRAN 77 for MVS, which carries a
copy of this optimizer) found running a real engineering program and
cut down to small tests.  Both reproduce in C under stage08.

**Phi of the undefined value.**  `ho_phi_simplify` looked for the one
distinct non-self argument with -1 as "none yet" -- but -1 is also a phi
argument, the undefined value, so phi(undefined, x) became x.  That is
sound only where x dominates the phi.  At a loop header x is the latch
value, which does not: in

    for (j = 0; j < n; j++) { if (d[j] <= vmax) continue; vmax = d[j]; best = j; }
    return best;

`best` became `j` and the function returned n.  Stage05-07 had it too
(stage07 printed the same wrong answer).  Fix: the undefined value is
counted apart, and a phi with it collapses to x only if x's block
strictly dominates the phi's (`ho_phi_sdom`).  In stage08 that costs
0.12% of s12cc.c's instructions: the pruned phi DCE (`ho_phi_vouched`)
already removes the dead phi webs the wrong rule used to remove.
Stage05-07 lacked that DCE -- the wrong rule had been standing in for
it -- and the fix alone made stage07's output for stage08's s12cc.c
48% larger (3.82 to 5.64MB), so the vouching DCE was ported to them;
the same file now comes out at 3.54MB.

That size jump found a third bug: stage07's `cg_c` dropped output past
4MB without a word, so s12cc.c was cut off mid-function and stage08's
build failed at link time with unresolved globals.  stage07 now flushes
its buffer into the open .s as stage08 does.

**Frameless leaf.**  `hcg_classify_frame` makes a leaf with no spill,
no callee-save and no live alloca frameless, and frameless code never
sets r30.  But incoming stack arguments were still addressed
r30-relative (`hcg_slot_base`), r30 being the caller's frame pointer:
a leaf with more than eight arguments read the caller's locals.
`test_many_args.c` never saw it because each of its leaves needs a
callee-saved register and keeps a frame.  Fix: a frameless function
addresses its slots from sp (`hcg_omit_fp`), where the caller left them.

Both fixes went into all three copies of the backend (selfhost/src or
stage08, fortran/src, cobol/src/hir), with fort370's dead-block ALLOCA
guard (a frame slot is not code, so ho_dead_blocks no longer NOPs one).
Tests: stage08 `test_phi_undef.c` and `test_frameless_args.c` (both fail
under the previous compiler); fortran `tests/f77/phiundef1.f` and
`leafargs1.f`.

### 89. [RESOLVED 2026-10-14] getenv's answer was overwritten by the next getenv; SSA rename's per-variable stacks had a depth ceiling

Both from reading fort370 again.  fort370 found getenv was nine tenths
of its compile time on MVS: the backend reads its debugging switches
where they act (once per macro expansion in pp.h, per spill in
hir_regalloc.h, per candidate in hir_licm.h), and libc370's getenv is
expensive.  Ours is not: a request costs about 0.13 us under slow32-dbt
and 0.9 us on slow32-fast (a million calls, measured), and stage08 cc
compiles SQLite in the same 33.5 s either way.  What the reading did
find is that both libcs answered every getenv in one shared buffer, so

    char *h = getenv("HOME"), *p = getenv("PATH");

left h pointing at PATH's value.  C and POSIX allow that; glibc does not
do it, and ported programs count on it.  Both libcs (stage08
`libc/posix_proc.c`, `runtime/envp_mmio.c`) now keep each name's answer
-- set or not -- in storage of its own: nothing changes a running
program's environment (there is no setenv).  Past 64 names, or out of
memory, the old shared buffer.  Test: regression `libc-tests/getenv_keep.c`
(.expect; the previous stage08 libc prints "HOME's answer intact after
PATH's: 0").

SSA rename kept a value stack per promoted variable, 1024 deep, indexed
`v * 1024 + top` in a 16MB table; the depth had been raised from 64 to
256 to 1024 as functions in tools/dbt hit it.  fort370, having shrunk
that table for an 8MB region, overran it.  Here it was guarded (a clean
exit, never wrong code), but the ceiling is gone now: pushes and pops
are in strict stack order along the dominator-tree walk, so each push
lives in the push-log entry that records it (variable, value, previous
top) and only the top is per variable.  stage08 cc's assembler for
SQLite is byte-identical before and after.  All three backend copies.

### 90. [RESOLVED 2026-10-14] A float passed through `...` was not promoted to double; a call through a pointer to a variadic function placed its doubles as for a fixed signature

Found timing DOOM: built by stage08 cc, `-timedemo demo1` ended "timed
5026 gametics in 84 realtics (0.000000 fps)"; clang's build printed
2377.16.  `fps` is a float handed to `I_Error(char *, ...)`.  sema
converts an argument to its declared parameter's type and left one with
no declared parameter as it was, so the float went over as its 32-bit
pattern where `va_arg(ap, double)` reads a register pair.  A plain
`printf("%f", f)` printed 0.000000 or a 40-digit number, and no test
passed a float there.  Now a float past the prototype, or to a
callee with none, is cast to double (C90 6.3.2.2) on direct calls and
calls through a known signature.

Testing the pointer case found the second bug: the indirect-call lowering
did not know whether the signature ended in `...`, so it gave a double
the aligned register pair a fixed-signature call uses, where a variadic
callee's va_arg walk expects the arguments packed.  The function-pointer
signature table records the `...` now (`ps_fpvar`), sema marks the call
(`is_varargs` on the ND_CALL_PTR node), and the lowering packs as for a
direct variadic call.

Tests: stage08 `tests/test_float_promote.c` (exits 10 under the previous
compiler, 15 with only the first fix), and
`stage08-cross-x64/diff-test/corpus/d41_float_promote.c`, which passes on
cc-x64 (kagura) and cc-a64 (arm64 container).  SQLite stays
byte-identical to clang; the stage08 DOOM build still matches clang's
demo3 frame hashes.

### 91. [RESOLVED 2026-10-25] The kit linker gave every local symbol a gsym slot; 4,000 string literals filled the table (GitHub issue 125)

`merge_symbols` in `src/tools/s32-ld.c` added an object's `LOCAL`
symbols to the global table through `gsym_add_new`, which holds
`MAX_GSYM` = 4096, and the stage08 compiler labels every string literal
(the kit's s32-as keeps those labels in the object's symbol table as
`NOTYPE LOCAL`).  A unit with 5,000 literals -- 5,003 symbols, 5,001 of
them local -- linked on the LLVM route and failed on the kit with
`error: gsym table full` 912 times.  Found porting a diceware
generator (7,776 words as an array of literals).

Locals now stay with their object: `lsym_sec`/`lsym_val` hold a defined
local's section and value while the object is merged, `sym_map` carries
`-2 - i` for local `i`, and `merge_relocs` copies the place onto each
relocation that names one (`grel_lsec`, `grel_lval`, with `grel_sym` =
`SYM_LOCAL_REL`).  `rel_va()` resolves a relocation's symbol either way
and replaces the two `gsym_va_rel(grel_sym[...])` calls; the
PCREL_HI20/LO12 pairing compares the local's place as well as the
sentinel, so two locals are never taken for one.  Nothing else read a
local's gsym entry: the output symbol table lists globals only, and the
veneer and island shifts touch linker-defined symbols only.  The gsym
table is for globals and undefineds now; a large unit's literals cost it
nothing.

Checked: the 5,000-literal unit links and runs; every program of the
kit differential corpus relinked with the old linker is byte-identical
to the new linker's output; run-kit-differential and
run-kit-tools-differential agree; stage08 run-tests with the fixed
point.  `tests/test_many_literals.c` (4,500 literals) is the guard: the
old linker refuses it.  stage07's frozen copy (`stage07/tools/s32-ld.c`)
keeps the old table; it links only stage08's tools.


### 92. [RESOLVED 2026-10-25] stage07 cut stage08's source off at 1.1MB without a word

Twice while building 2298875d, stage07 mishandled valid code added to
`stage08/hir_regalloc.h`:

- A debug block in `gc_irc` with a local `int st[5][2]` and a few
  `fdputs` literals built without complaint, but the block was not in
  the result (no output; cc.s32x the same size as before).  The same
  2D-array code compiles and runs correctly in a small file.
- With that block (rewritten with 1D arrays, and now working) still
  present, adding three small functions before `gc_select`
  (`gc_cyc_node_color`, `gc_edge_cycle`, `gc_bias_cycles`, as
  committed) failed with `s12cc:31527: expected token 56 got 50`
  (`;` expected, `(` found).  Either part alone builds; removing the
  debug block made the committed form build.

The functions compile alone with stage07, and no fixed table checked
so far is close to full: 1,317 string literals (LEX_POOL_MAX 16384),
331 macros (PP_MAX_DEFS 512), named globals well under P_MAX_GLOBALS.
So some other stage07 ceiling is being reached by s12cc.c's size, and
it is reached without a diagnostic.  Until it is found, a stage08
build that fails with a parse error on code that looks right, or that
does not change size when code was added, is this item.  Reproduce by
re-adding a block like the one above to `gc_irc`.

**Cause.**  stage07 reads the whole translation unit into `lex_src`,
`LEX_SRC_SZ` = 1,100,000 bytes, and stage08's s12cc.c with its headers
had reached 1,100,513.  `pp.h`'s include splice read at most what was
left and dropped the rest silently, so the end of `hir_codegen.h` was
cut off: the next failure named the truncated identifier outright
(`undeclared identifier 'cg_fn_l'`).  Which symptom appeared depended
on where the cut fell.  stage08's lexer had been raised to 12MB long
ago; stage07's never was.

**Fix.**  stage07's `LEX_SRC_SZ` is 4,000,000 (12MB, like stage08,
overflows stage06 s32-as's 16MB BSS ceiling), and both reads -- the
main file in `s12cc.c` and each include in `pp.h` -- now probe one byte
past the room and stop with "source too large for LEX_SRC_SZ".

The same evening the compiler's object crossed the next frozen ceiling:
stage07's `s32-ld` read each input into a 1MB `file_buf` (FILE_BUFSZ)
and said "file too large" at 1,049,684 bytes.  That one reported itself.
It is 4MB now, as `src/tools/s32-ld.c` has been; stage07's other four
tools rebuilt byte-identical.  The build chain for the compiler is:
stage07 `cc` compiles it, the *stage08* assembler built first in the
same run assembles it (stage07's `s32-as` caps BSS at 16MB and the
compiler's tables are 177MB), stage07's `s32-ld` links it.

### 93. [RESOLVED 2026-10-25] A leaf whose frame slots were reached only through folded address steps went frameless

`hcg_classify_frame` ran after BURG, and counted a frame slot as in
use when a live instruction named its ALLOCA.  BURG folds a slot's
ADDI steps into the loads' and stores' offsets and NOPs them, so a slot
addressed only through steps -- a union's high word, a struct member,
an array element -- had no live instruction naming it: the leaf went
frameless, saved no callee-saved register it used, and addressed the
slot at a negative offset from the caller's stack pointer.  Latent as
long as something else kept a frame; the dead-store pass of
docs/plans/memory-model.md step 4 removed `copysign`'s and `fmin`'s
low-word stores and left exactly that shape, found by the math values
coming out wrong in sequence (a caller's pair in r12:r13 clobbered).

Fix: `hcg_note_slots` asks, before BURG, whether any load or store
reaches a slot through any address chain (hir_alias.h's roots), and
`hcg_classify_frame` keeps the frame when one does.  `test_dead_store`
covers the shape.

### 94. [RESOLVED 2026-10-25] The kit's <math.h> did not declare fmax, fmin, fdim

`runtime/math_soft.c` defines them and the kit libc carries them, but
`selfhost/stage08/include/math.h` never declared them, so a call went
through the compiler's implicit `int` declaration and the caller
converted a stray register to double: `fmin(2.5, -3.25)` printed 2.5,
and three of them in one `printf` printed noise.  Present in every kit
since the functions arrived.  Declared now, with the float forms;
`regression/libc-tests/math_decl.c`, the header test with a host leg,
asks for them.  Declared but not defined are not added: `fma`,
`fpclassify` and `signbit` stay out until the library has them.

### 95. [RESOLVED 2026-10-25] An unsigned int beside a long long made the expression unsigned; SQLite's integer multiply went through floating point

The 200,000-row SQLite workload ran 6.83 G instructions under the
stage08 build against 3.42 G under clang's, and the per-function
profile (the reference emulator's `-p` histogram mapped through the
object symbol tables) put the excess in `sqlite3VdbeRecordCompareWithSkip`,
`sqlite3VdbeSerialGet`, `sqlite3VdbeRealValue` and `fabs` -- the sorter
was comparing the index keys as generic records, and the integer
column was being read as a double.  The outputs differed too: the
build printed every `shade` as `0.0`, where the acceptance SQL, which
never multiplies two integers, had agreed byte for byte all along.
`typeof(5*7919)` said `real`.

`OP_Multiply` calls `sqlite3MulInt64`, which tests
`iA > LARGEST_INT64/iB` and `iA < SMALLEST_INT64/iB` before
multiplying.  `LARGEST_INT64` is `(0xffffffff|(((i64)0x7fffffff)<<32))`
and `SMALLEST_INT64` is `(((i64)-1) - LARGEST_INT64)`.  `0xffffffff`
is an `unsigned int`; C99 6.3.1.8 converts it to `long long`, which
represents every unsigned int, so both constants are signed `long
long`.  `nd_binop` (ast.h) and `sema_arith_type` (sema.h) both made
the result unsigned whenever either operand was, so `SMALLEST_INT64 /
iB` went to `__udivdi3` and came back positive for every negative
dividend: `5 * 5` overflowed, and every product became a double that
the INTEGER affinity could not always fold back.  The comparison
rule had the same shape -- `-1LL < 0xffffffffU` compared unsigned, and
so did `unsigned char c; c < -1`, where the char has promoted to int.
Present in every saved compiler back to 2026-10-20 (the oldest kept);
the 64-bit regression tests are clang-built and never ran a byte of
it.

`ty_common_unsigned` in ast.h states the rule once: unsigned only when
an unsigned operand has the common type's rank.  `nd_binop`,
`sema_arith_type` and sema's comparison marking call it; the cross
backends' 64-bit comparison path reads the node's type instead of the
left operand's.  `tests/test_usual_conv.c` checks the conversions, the
divisions and SQLite's overflow test and fails on the old compiler
(18 of its lines); `sqlite/tests/acceptance.sql` now asks `typeof` of
integer products and builds an index on a 300-row integer column, so
the sorter's comparator choice is exercised by the gate.

### 96. [RESOLVED 2026-10-25] A case label inside a plain block cost the whole switch its jump table

`sqlite3VdbeExec`'s 184-case opcode switch was a balanced compare
tree: about 25 instructions per opcode dispatched, where a table
costs 6, and the tree's first levels were the run's hottest blocks.
The Duff's-device check (`hl_sw_has_nested_label`, GitHub issue 51)
refused a table for any case label nested under a statement, and
SQLite writes `case OP_ReopenIdx: { ...; goto open_cursor_set_hints; }
case OP_OpenRead: case OP_OpenWrite: { ... } }` -- OP_OpenRead's label
sits inside OP_ReopenIdx's braces so the one can fall into the other.

A label inside a plain compound statement is reached by fall-through
from that block and from the table, which is exactly what the per-case
trampolines of GitHub issue 64 handle; only a label under a loop or an
if makes the table an entry into the middle of a control structure,
and those still decline (`test_duff_jt.c` keeps its compare tree).
`hl_sw_has_nested_label` passes a plain block through and flags only
labels under control statements; `hl_sw_mark_ft` recurses in
`hl_sw_prescan`'s slot order and marks every nested label as entered
by fall-through, since `ssa_jmptab_split_multi` would give a
two-predecessor table target its trampoline anyway.  `HIR_SW_DEBUG=1`
prints each switch's decision and the label that declined it.

The 200,000-row SQLite run: 3.91 G -> 3.71 G instructions executed,
281,124 -> 280,587 static, arm64 DBT 0.95 -> 0.87 s, output unchanged.
`tests/test_jt_block_case.c` has the SQLite shape (fall-through into a
block-nested label, a label under an if that must still decline) and
the harness requires exactly one table in its assembly.

### 97. [RESOLVED 2026-10-25] Constant-size memcpy through pointers, and struct copies over 32 bytes, went out of line

`hl_small_memcpy` copied a constant-size `memcpy` inline only when one
argument was a local array (the AES state's bytes), and `hl_copy_block`
called `memcpy` for any struct over 32 bytes.  In the 200,000-row
SQLite run that was 5.04 M calls against clang's 4.29 M:
`sqlite3VdbeMemShallowCopy`'s `memcpy(pTo, pFrom, MEMCELLSIZE)` a
million times, `sqlite3IsNaN`'s eight bytes into a `u64`,
`sqlite3VdbeSerialGet`'s eight into a double -- each a call, a
sixteen-byte-at-a-time loop and a byte tail for twenty bytes.

A constant size up to `HL_COPY_INLINE` through any addresses now
copies as `hl_copy_block` copies a struct, words and a byte tail
(unaligned words are permitted by ruling), and `HL_COPY_INLINE` is 64:
sixteen word pairs at most, far from the 16 KB return-by-value that
set the old limit (regal's ReconcileResult).  The local-array path
keeps its element-typed copies so the late scalar replacement still
sees the AES state as bytes.  Call sites in `sqlite3.s` 217 -> 139;
the heavy run 3.71 G -> 3.65 G instructions executed, static 280,587
-> 280,911; arm64 DBT time within the layout sweep's spread (0.91-0.96
s both builds, measured under load).  `tests/test_memcpy_inline.c`
copies through pointers, into a double's bytes, at unaligned ends and
a 63-byte struct, and the harness requires exactly one `memcpy` call
left in it (a 100-byte struct).

### 98. [RESOLVED 2026-10-25] The pair-alloca splitter refused an 8-byte local with more than eight hi-half accesses

`ssa_split_pair_allocas` kept the `ADDI(A, 4)` nodes of an 8-byte
local in an array of eight and refused the local past that -- enough
for a loop's double, not for an `i64` a function assigns in every arm.
`sqlite3GetToken`'s `i64 i` has sixteen, so it stayed in the frame:
116 frame reloads where clang's build has two.  The cap is 256 now;
`tests/test_pair_many.c` assigns an i64 and a double in twelve arms
and the harness requires the i64's function to touch no frame slot.
`HIR_RA_DEBUG=1` reports the instruction that refuses a split
(PAIRSPLIT).

Found with it and set aside: a `++`, `--` or compound assignment on
an 8-byte local loads its old value typed as the whole `long long` or
`double` (`hl_expr`, ND_POST_INC and the compound path), an 8-byte
access the splitter also refuses, so GetToken's `i++` kept `i` in the
frame even with the cap raised.  Typing that load as a word is right
and brought GetToken to 7 reloads -- but it also promoted every i64 in
`sqlite3VdbeExec`, whose respills went 54 -> 102 and frame reloads
1,340 -> 1,840, and the 200,000-row run 3.647 G -> 3.714 G.  More live
values in a 10,000-instruction function cost more than the frame did;
that is the allocator's spill choice (memory model step 5).  The
two-line change is `scratchpad/ra/rmw_lo_ty.patch` of this session
and is described in docs/plans/memory-model.md; it lands with the
allocator work.

### 99. [RESOLVED 2026-10-28] stage08 cc put const globals, string literals and jump tables in .data, not .rodata

`gen_data` (stage08/hir_codegen.h) opens one `.data` section and emits
everything into it: jump tables, the string-literal pool (`.LS<n>`), and
initialized globals, const-qualified or not.  Under clang the same three
go to `.rodata`, which the linker places below `rodata_limit` and every
engine maps unwritable (docs/SPEC.md 6.3).  So a stage08-built program
gets no W^X protection for its constants: a write through a cast-away
const, or into a string literal, lands silently where a clang-built
program faults.  Not wrong code -- the write is undefined either way --
but the two compilers' programs behave differently on the same mistake,
and stage08's hides it.

Seen with `const int x = 14; int *y = (int *)&x; *y = 16;` (as a global):
clang -O0 faults at the store on slow32, slow32-fast, the DBT and qemu;
clang -O2 deletes the store and prints 14; stage08 cc prints 16 (its
assembly: `x: .word 14` under `.data`, and the stored 16 forwarded to
both reads).

What the fix needs:

- **String literals and jump tables** can move today: nothing about them
  depends on type information.  Emit them under `.rodata` (jump-table
  entries are absolute `.word` relocations; the kit's s32-as and s32-ld
  already take `.rodata` and relocations in it).
- **Const globals** need the front end first: `const` is lexed
  (TK_CONST) and skipped -- `parser.h` consumes it in the declarator and
  qualifier loops and records nothing, so gen_data cannot tell `const
  int x` from `int x`.  The qualifier that matters is the object's own
  (`const int x`, `const char *const p`), not a pointee's
  (`const char *p` is a writable pointer).  An object holding an address
  that needs a relocation can still go in `.rodata`; the linker resolves
  it before load.
- **Capacity:** the kit linker holds read-only data in a fixed
  `RODATA_BUFSZ` of 256 KB (src/tools/s32-ld.c), against 1 MB for data.
  SQLite's or DOOM's literal pool moving across could cross it; grow it,
  or make it grow on demand as the assembler's buffers do (sv_grow in
  src/tools/s32-as.c) -- the linker first, then the compiler.
- **Risk:** any program built with stage08 that writes into a string
  literal (old-style `mktemp("/tmp/fooXXXXXX")`, `strtok` on a literal)
  starts faulting.  That is the point, but run the whole corpus before
  landing: `run-tests.sh` (with the fixed-point gate), the kit and kit-tools
  differentials, `sqlite/check-stage08.sh`, the stage08 builds of DOOM,
  sbasic, rogue and ISLISP, and `run-stage08-fuzz.sh`.  stage07 is not
  part of this; the libc and tools it builds keep its layout.

**Resolved, the same day.**  `gen_data` emits three sections: `.rodata`
holds the jump tables, the literal pool and every global with
`ps_gconst` set (a const global with no initializer is zero-filled there
with `.space`); `.data` and `.bss` hold the rest, as before.  The
per-global emitter is `gen_global_init`, shared by the two walks.

The front end records const only as far as placement needs.
`parse_type` keeps `ps_type_constb` (const before the first star),
`ps_type_nstar` and `ps_type_constp` (const after the last star), set
once the base type is complete -- a struct body in between runs
parse_type for its members, and a member's const leaking out put a
writable struct into .rodata in a mutation run.  `parse_top_decl`
saves the base's const-ness (with a `const` among the storage-class
words, which parse_type never sees) before any initializer can run
parse_type again, and computes each declarator's: stars, const after
the last; none, the base's.  Comma declarators count their own stars.
It reaches `add_global` through `ps_decl_objconst`, which the add
consumes, so nothing leaks to a later declaration.  Left writable on
purpose: function-pointer declarators, `_Atomic(T)`, typedef'd const
types, and static locals -- a miss keeps the old behaviour, and only a
false "const" could break a program.

The kit linker's read-only buffer grows (sv_grow, as the assembler's
do) instead of stopping at 256 KB.  stage08's own build is still linked
by stage07's s32-ld, whose buffer is fixed; cc.s32x's literal pool is
17 KB.

`tests/test_rodata.c` checks, against the linker's `__rodata_start`
and `__rodata_end`, that the const objects, literals and a const array
of const pointers are read-only, and that a pointer to const, a struct
with a const member, a mixed comma declaration's writable half and an
array of pointers are not -- and writes those, so a misplaced one
faults; the harness checks the jump table follows `.rodata`.  Built by
the previous compiler it reports every const object writable.

Gates: run-tests.sh 156/156 with the fixed point; check-host-frontend;
sqlite/check-stage08.sh identical (stage08's SQLite now has 138 KB of
.rodata); run-stage08-fuzz.sh 2,000 x 2 ok; DOOM timedemo 2173 frames
on slow32-fast and the DBT; stage08 graphics; rogue's stage08 tests;
ISLISP's stage08 build identical over 23 files; interop with clang;
libc differential 27/0; stage07 differential 5/0; and, through a kit
with the new cc and tools, the kit differential 132 agree + 2 rejected
of 134, kit-tools 21/21, and selfhost-libcob 492/0.  The kit in ~/s32x
still carries the previous cc.s32x until its next batch.

### 100. [RESOLVED 2026-10-28] Wrong code the C11 survey found: d * 2, postfix ++ on a double, goto into a block, int + pointer, long long switch, main's return, octal escapes, block extern

The first batch from `c-conformance/coverage.md` (W1, W3, W4, W5, W7,
W8, W9): programs that compiled cleanly and computed the wrong thing.
Each has a probe under `c-conformance/probes/`; `probe.sh --check`
against `verdicts.txt` is the regression gate for all 516.

- **`d * 2` returned `d`** (W1).  The AST optimizer's strength reduction
  turned a multiply by an integer power of two into a shift whatever
  the operands' type; on a double the shift was lowered as a divide.
  Integer multiplies only now (`optimize.h`).  cfuzz never wrote an
  integer literal beside a double.
- **Postfix `++`/`--` on a double did nothing** (W5): the float path
  added a float 1.0 to the LO word.  `hl_postincdec_f64` does it as the
  compound-assignment path does, with `__fp64_add`/`__fp64_sub` on the
  pair.  Written inline in `hl_expr` the same code made stage07 build a
  gen1 compiler that faulted compiling `libc/string_extra.c`; as a
  separate function it is fine.  stage07 is frozen, so that is recorded
  here, not fixed: **a stage07 miscompile triggered by hl_expr's size**
  (1,850 lines, ~200 locals).  Grow hl_expr and hl_stmt by helpers.
- **A label reached only by a goto into its block emptied the function**
  (W3): the block walk skipped every statement after a terminator that
  was not itself a label, so `goto in; { in: ... }` dropped the block,
  then everything after it.  A statement holding a label anywhere
  (`hl_stmt_has_label`) is lowered into a block of its own.  A goto to a
  label never defined (or defined in another function) is now an error
  where it also emptied the function.  Known limit: the AST optimizer
  deletes `if (0) { ... }` bodies, so a goto into one is now refused.
- **`3 + p` was not scaled** (W4): only the left operand was taken as
  the pointer.  `2[a]` works with it; `2[m][1]` on a 2-D array waits for
  types that can say "pointer to array".
- **`switch` on a long long compared the low word, with 32-bit case
  values** (W7): `case` labels keep both words (`val_hi`, through
  `parse_const_ll_hi`), and a long long switch dispatches through
  `hl_sw_emit_chain64`, comparing both.
- **An unbraced switch body that is a label** (`switch (x) case 9: ...`)
  took the labelled statement as the one after the switch (W7); the
  parser now gives the switch the label and its statement as a block.
- **Falling off the end of `main` returned r1's leftover** (W8), not 0.
- **`*f` / `**f` on a function loaded through its address, and `&f`
  was refused** (W9): both are the function itself now, in a block and
  in a function-pointer initializer.

- **Octal escapes beginning `\0`** (W14): `"\001"` was NUL, '0', '1'
  -- `\0` had its own branch that stopped after the 0 unless a 1-7
  followed, then took three more digits.  One to three octal digits,
  0 among them (`c_lexer.rl`, regenerated).
- **A block-scope `extern int x;` named a visible local `x`** (W10), not
  the file-scope object: it now adds a local-table alias resolving to the
  global's name, as a static local's entry does
  (`ps_add_local_alias`, now shared by both; four older hand-written
  copies for static arrays remain, for a cleanup pass).

Probe verdicts 159 PASS / 52 WRONG -> 176 / 41, 0 worse.  Left for the
type-representation work: W2 (`_Bool`), W6 (constant folding of static
initializers -- it wants a typed constant evaluator), W10-W13.
Gates: stage08 156/156 with the fixed point, host frontend, SQLite
identical, cfuzz 2,000 x 2, DOOM, graphics, rogue, ISLISP, interop,
libc 27/0, stage07 5/0, and through a kit with the new cc: kit
differential 132 + 2 rejected of 134, kit-tools 21/21,
selfhost-libcob 492/0.

### 101. [RESOLVED 2026-10-28] Dead-static removal gave up silently when the heap was nearly full, so AST growth changed SQLite's output

`cg_dce_rewrite_text` read the whole output back with one `malloc` the
size of the file and, if that failed, returned -- keeping every dead
static function, with no message.  Compiling SQLite, stage08's heap (the
linker's default 64 MB above 185 MB of static tables) was nearly full,
and SQLite's 5.5 MB of assembly needed that buffer on top: adding three
ints to `Node` (the attributes of docs/TYPES.md S2) tipped it, and 280
inlined-and-dead statics reappeared in the output.  The compiler's own
source, smaller, never showed it.  Bisected by switching the new
attribute computation off (output still changed: the fields, not the
values), then by finding that the extra functions had no references.

The removal now streams: the kept ranges, in file order, through a fixed
32 KB buffer into `<output>.dce`, renamed over the output.  Memory no
longer grows with the output, and no path keeps dead code quietly.
Output with the attributes is byte-identical to before them.  The heap
margin itself is still thin (a SQLite-sized compile runs near 64 MB);
the static tables (185 MB of BSS) are where room would come from.

### 102. [RESOLVED 2026-10-30] Statement expressions skipped sema; a function-pointer array declared then defined was "a different type"

Found compiling SLOW-32 xBase's generated C with stage08 cc against its
clang-built runtime (`XBC_CC=stage08` in xbc/compile-prg.sh), three
defects, every one invisible while stage08 compiled both sides:

1. After a call returning a struct through the hidden pointer, stage08
   took the struct's address from r1.  A stage08 callee returns it
   there; an LLVM one leaves r1 alone.  The caller now uses its own
   temporary, whose address it passed in r3 (hir_lower.h).
2. `sema_expr` never descended into a GNU statement expression's
   statements, so every conversion sema makes was missing inside
   `({ ... })`: `({ t = val_num_dec(3, 0, 0); ... })` passed the int 3
   in r4 where the double belongs in the pair r5:r6.  xbc writes every
   Clipper expression in that shape.
3. `extern int (*const tab[])(int);` then its definition: the
   function-pointer-array path ran the redeclaration check before
   setting the declaration's type, and compared a stale one.  With that
   fixed, a use while the size was unknown loaded the table's first word
   as its address: the unsized declaration was registered with size 0,
   a pointer's, where every other unsized array gets one tentative
   element (`ps_tentative_count`).

Gates: `run-interop-llvm.sh` gains struct-ret-big and struct-ret-double
(each fails on the old compiler); tests/test_stmt_expr_conv.c and
tests/test_fnptr_array_redecl.c.  The xbc oracle with stage08 compiling
the programs went from 37 agree to 50, as with clang.

Still open then: arrays of more than two dimensions were refused
(resolved in ISSUES-103).  A missing diagnostic seen
on the way: `extern int a[2]; int a[3] = {...};` is accepted (the
initialized definition is checked with size 0).

### 103. [RESOLVED 2026-10-30] Arrays of more than two dimensions; multi-dimensional designators, member initializers and compound literals

ISSUES-102 left this open: stage08 refused every array of three or more
dimensions ("arrays of more than 2 dimensions unsupported"), at block
scope, file scope, as members, as parameters and as pointers to them.
SLOW-32 xBase declares two (label.c's row buffer, report.c's column
headers), so stage08 could not build it.  The C11 probes had no such
array and recorded no gap.

An array stays held flat.  Its node's `arr_cols` is still the elements
the first subscript steps over, so every existing reader (sizeof, the
row a subscript yields, the lowering's own scaling) is unchanged; past
two dimensions `arr_sub` names an entry in ast.h's `ast_sub_cols` /
`ast_sub_next`, the stride of the next subscript and the one after.  A
subscript of a row with an `arr_sub` is again an address.  One reader,
`ps_inner_dims`, now parses the dimensions after the first everywhere
(locals, globals, members, parameters, `T (*p)[M][K]`, compound-literal
types), and `ps_rows_cty` builds the nested C type, so `a[i] + 1`,
`*a[i]` and `&a[i]` scale by C type as for two dimensions.

Initializers: rows of rows read recursively, a braced row as rows and an
unbraced one flat (6.7.9p20).  Three forms failed for two dimensions too
and work now: a multi-dimensional member in a local struct's
initializer (the value reader asks the target's C type), designators
into rows (`[i][j]`, stepping whole rows by C type; the position is
kept in elements, so what follows a designator continues mid-row,
6.7.9p17), and compound literals of array type (`(int[][2]){...}`, the
first dimension now inferred).  A brace-elided aggregate ends before a
designator, which belongs to the enclosing list (`{ 1, .b = 3 }`).

Gates: seven new C11 probes, all PASS (327 PASS, 0 worse);
tests/test_ndim_arrays.c; xbc/tests/run-stage08.sh, which builds the
interpreter and the compiled-program runtime with stage08 and requires
the xbase suite (110/110) and the xbc oracle (50 agree) -- the majesty
reports from the stage08 interpreter are byte-identical to clang's.

A cast to a pointer-to-array type name, `(int (*)[4])p`, was refused
("pointer-to-array type name unsupported here", a stopgap from W11: the
machine type cannot say how far p[1] is).  Now the cast, and `va_arg`
of such a type, take the row width and strides from the C type
(`ps_rowptr_value`), and subscripting one is a declared pointer's.
Probe 6.5.4-cast-pointer-to-array (328 PASS).

### 104. [RESOLVED 2026-10-30] A ?: of two structures was typed int: struct returns copied nothing, by-value arguments passed one word

Found by xbc/tests/run-stage08.sh the same day it went in: SLOW-32
xBase's runtime built by stage08 printed "Error ???/???" for every error
its default handler reported, where the clang build printed "Error
BASE/1020 ...".  The handler reads the error object's fields through
`static value_t deferr_ivar(...)`, whose body is `return v ? *v :
val_nil();`.

sema typed every ?: with the usual arithmetic conversions, and two
structures came out int.  A struct-returning function's `return c ? s1 :
s2` then took the scalar path: the chosen arm's address back in r1, no
copy into the hidden buffer the caller passed in r3 -- the arm could be
the callee's own dead local, and r3 was even reused.  Until ISSUES-102
the stage08 caller copied from r1 at once and mostly got away with it;
since ISSUES-102 it reads its own buffer, as the clang convention says,
and found it empty.  An LLVM caller always did.  The same int type made
a ?: passed by value one word, not a copy (wrong before ISSUES-102 too).

sema now keeps a structure as the ?: type (6.5.15p5), hl_addr takes a
struct ?: as its chosen arm's address, and a struct return always
copies into the hidden buffer.  Gates: run-interop-llvm.sh gains
struct-ret-cond and struct-arg-cond (both fail on the compiler before
this); tests/test_struct_cond.c (fails on both earlier compilers, at
different checks).

### 105. [RESOLVED 2026-11-01] A cast or sizeof(type) in an array's dimension took the declaration's type away from it

Found while building runtime/locales.c with stage08 for the selfhost
locale layer: `static const utf_collator *found[N_NAMED_LOCALES];`
drew "conversion discards qualifiers" on every store into it, and
N_NAMED_LOCALES is `((int)(sizeof named_locales / sizeof
named_locales[0]))`.  `const char *a[(int)2]`, or `[sizeof(int)]`,
declared an array of `char *`.

parse_type leaves the type it read in globals -- the C type
(ps_type_cty), the const and volatile bits, the stars, a function-pointer
typedef's signature (ps_type_fpbase/fpn), and the declaration's
`_Alignas` and `register` -- and the declaration reads them after its
declarator.  A cast or a sizeof of a type name inside the dimension
runs parse_type again, and its state was what the declaration then read;
ps_obj_cty saw a C type that did not match and fell back to one built
from the machine type, unqualified.  Three paths reach a dimension:
file scope and static locals through parse_const_int, automatic locals
through ps_vla_ahead's look-ahead, which rewinds the tokens it read but
not the globals.  So the loss reached the alignment of `_Alignas(64)
char b[(int)8]` and the signature of `dfn table[(int)3]` as well as
const.

Both now save the eighteen globals and put them back
(ps_type_state_save/restore, a local array, so nesting holds).
tests/test_dim_type_state.c checks const through _Generic at the three
scopes, two-dimensional and sizeof forms, calls through a
function-pointer typedef array, and two _Alignas buffers; it does not
compile on the compiler before.

### 106. [RESOLVED 2026-11-01] The self-hosted s32-ld aligned .bss to 4, whatever its objects asked

Found by tests/test_dim_type_state.c the day it was written (ISSUES-105):
its `_Alignas(64) char aligned[8]` at file scope came out 16 bytes off
under the stage08 tools and right under the host linker.  The object
file said `.bss` align 64 (and the c-conformance probes 6.2.8 and 6.7.5,
which had passed since they were written, turned WRONG the same day,
when the selfhost library's .data grew and moved .bss).

merge_sections places each object's contribution at an offset aligned
for it -- relative to the merged section's start.  .rodata and .data
start on a page, so alignments up to 4096 held; .bss started at the
end of .data rounded to 4, so anything stricter held by luck.  The host
linker aligns each contribution's absolute address.

merge_sections now keeps the largest alignment asked of each merged
section, and layout_sections starts .bss on it (and .rodata or .data, in
the unlikely case one asks for more than a page).

stage07's tools, which stage08's run-tests.sh builds its tests with, had
it worse: the linker did not even round .bss to 4, and the assembler wrote
4 into every section header whatever .align said, so no alignment above 4
reached an object at all.  Both are repaired in place -- the assembler
with stage08's note_sec_align/sec_align, the linker's .bss as here -- and
the test passes under both tool sets.

### 107. [RESOLVED 2026-11-01] -(0.0) and -0.0f in a static initializer were +0

Found by the complex torture test: `double complex g3 = -I;` at file
scope had a real part of +0, where clang's is -0.  Two folds lost the
sign of a zero.  sema_fp_const negated as `a = 0.0 - a`, and 0.0 - 0.0
is +0 (so `static double y = -(0.0);` was +0; the literal `-0.0` is read
whole and was right); and sema_float_bits, widening a float constant's
bits, did the same for a negative zero or subnormal (`-0.0f` through any
float rounding).  Writing `-a` does not help: stage07, which compiles
stage08, lowers it as the subtraction.  Both now flip the sign bit
(sema_dneg), as does the complex constant folder that found them.

### 108. [RESOLVED 2026-11-01] Decimal constants one ulp off near a halfway point; float constants rounded twice; subnormal floats in static initializers 0

The C11 library survey (regression/libc-conformance, item 4) found
stage08 converting `1e23` to 0x44b52d02c7e14af7 where strtod -- and
clang -- give ...af6.  The lexer's conversion is exact on its fast path
(at most 18 digits, |exp10| <= 22, one rounding) and otherwise a
double-double ladder within a fraction of an ulp: on the wrong side of a
halfway point when the decimal lies within that fraction of one, as
1e23 does.  Past 18 significant digits the digits were dropped too.  A
float constant was the double converted to float -- rounded twice.

lex_round_exact does what David Gay's strtod does after its first
approximation: compare the decimal, exactly, with the halfway points
either side of the candidate, in big integers, and step across or stay
(ties to even), at the precision of the constant's type -- a float
constant is rounded once, from the decimal.  Gay's strtod itself
(runtime/dtoa.c) cannot be called: the compiler is stage07's build,
linked with stage07's library, and stage07 cannot compile it (it returns
doubles).  So the arithmetic is 16-bit limbs in file-scope arrays, and
the float result goes out as bits.

That last point found the other bug.  stage07's conversions between
float and double flush subnormals to zero, and the compiler made float
constants with them twice: storing a static float initializer
(ps_fp_init_store_at's (float)) and folding (sema_round_float, and
sema_float_bits, whose 2^-149 is a constant stage07's lexer wrote).  So
`static float b = 1e-45f;` was 0.  All three are integer arithmetic on
the bits now (ps_d2f_bits).

A first version handed back the previous float constant's bits for a
float zero -- `I`, __builtin_complex(0.0f, 1.0f), was 1 + 1i -- caught by
the 7.3 probes; the test now has that shape.

Gates: tests/test_fp_literals.c (1e23, ties, subnormals at both edges,
the overflow threshold, 2.2250738585072012e-308, float ties and
subnormal statics, a float zero after a float); 3,040 random and 5,122
adversarial constants (exact ties, near-ties at the 40th and 60th
digit, truncations, an 1100-digit string) bit-identical to clang, as
static initializers and as locals.

### 109. [RESOLVED 2026-11-04] A loop with hundreds of invariants took half a minute to compile, and came out worse

s32-bc, which uses this back end, took 32 s and 96 MB on battle.bas, 196
lines of BASIC.  Its GOTOs make one loop of nearly the whole program, and LICM
hoisted some 650 constants and addresses out of it: everything it could prove
invariant, with no thought for the registers, at each of the loop's back
edges.  None of that could be coloured.  The graph held 4.4M interferences,
the allocator spent its full 32 rounds at a second each, and because a failed
node with a neighbour already going to memory waits to see, each round of 600
failures spilled about five.  In plain C the same shape, 150 invariant doubles
and addresses in a loop (tests/test_hoist_budget.c), took 14.7 s for 2,974
lines of assembly.  With S12CC_NO_LICM it took s32-bc 0.3 s and 14% less code.

- LICM moves at most LICM_MAX_HOISTS (24) values out by one header, counted
  across its back edges, those used least deep staying behind (licm_trim).
- From round 20 (GC_ROUNDS_PATIENT) with at least 32 nodes failing
  (GC_ROUNDS_MANY), a failed node waits only when enough of its neighbours are
  going to memory for all its failing neighbours too.  The same rule from
  round 6 made matrix.bas 17% slower, and with no floor on the failures it put
  a parameter into memory in test_respill's round16, so both limits stay.

The test: 0.38 s, 2,091 lines.  battle.bas: 0.8 s, 12% less code.  The games'
instructions under s32-bc are unchanged (62.07M against 62.08M), every kernel
to the digit.  SQLite: 290,103 lines of assembly against 290,073, and the
smoke test 923,187 instructions against 923,155.

Gates: run-tests 184/184 with the self-rebuild, check-stage08 identical,
xbc stage08, run-stage08-fuzz 2,000 x 2, stage07 differential; the
cross-compilers share hir_licm.h, and their emulators print benchmark_core's
checksum on x86-64 (kagura) and arm64 (podman).

### 110. [RESOLVED 2026-11-05] Local names, and the tables that would not have held them

The self-hosted tools kept only globals and referenced labels, as the host
tools did, so a profile credited a static function to the global before it.
`s32-as` and `s32-ld` now keep the host's list (not `.L*`, numeric or `.set`
names).  That would have walked into three fixed tables, all gone: `s32-as`
stopped at 32,768 symbols and a 128 KB string table ("write object failed"),
and `s32-ld` refused an object of more than 8,192 symbols.  Weak definitions
were also missing from an executable's table.  Gate:
regression/run-local-symbols.sh, mutation-tested.

### 111. [RESOLVED 2026-11-06] Declared in `<unistd.h>`, defined nowhere

`sysconf`, `getpid` and `getuid` were declared by stage08's `<unistd.h>` and in
no library, so a program calling one failed at the link.  All three are defined
now, along with what flang's runtime asked for, in both C libraries:
`runtime/posix_env.c` has `setenv`, `unsetenv`, `putenv`, `mkstemp`,
`gethostname`, `times` and the user and group calls.  A guest's environment comes
from the host, so changes are an overlay that `getenv` asks first (`__env_hook`,
because the first phase of the library build has no shared files).  Gate:
`regression/libc-tests/posix_env.c`, against the host's libc as well.

The SQLite shell had its own `getuid` and `getpid` for the old gap; they are gone.
Also, `selfhost/stage08/Makefile` did not rebuild when `build-s12cc.sh` changed.

### 112. [RESOLVED 2026-11-06] A zero-sized object had no address

`struct e {}; struct e one;` and any use of `&one` failed at the link, "Undefined
symbol".  A section with no bytes was left out of the object, in both assemblers,
so a label in it had no section; and `tools/linker/s32-ld.c` skipped an empty
section other than `.bss`, which gave such a symbol the address 0.  A section now
exists if it has bytes or a label.  Found through flang, an empty derived type in
gfortran's `class_array_16`.  Gate: regression/run-local-symbols.sh, which
requires a non-null address in all four sections and the same object from both
assemblers; mutation-tested on the linker.

### 113. [RESOLVED 2026-11-07] A value in two fp64 pairs: wrong code

`ra_build_pairs` records each half of a double's partner, so the allocator can
place the two in an aligned register pair: the CALL of an fp64 result with its
CALLHI, and the lo and hi arguments of each fp64 pseudo-call.  A value can be
offered twice.  Clearing a double's sign through a union keeps its lo word and
makes a new hi, so the CALL that made the double is also the lo argument of the
next operation, with a different hi beside it.  The second pairing overwrote
`ra_pair_of` on one side only, and the table was no longer symmetric.  Pair
claiming and share-fate spilling act on the partner, and between them the hi
word's spill was stored where the lo word was made, before the hi existed: the
operation read whatever that register held.  The comment over the pair code
said it "can never produce wrong code -- only fewer or more instructions"; that
stopped being true when claiming and shared fate arrived.

A value is half of one pair now (`ra_pair_link`): the first pairing stands.
Fixed in all three copies of the allocator (here, `fortran/src`, `cobol/src/hir`),
which were identical.  fortran/ is where it showed: f77 builds `ABS(D)` that way,
and `MIN`/`MAX` of doubles select into the same shape, so `D2 - ABS(D1)` came out
`D2`.  Found by the Fortran random-program differential (regression/fuzz/ffuzz.py,
f77 against flang) on its first run, seeds 3 and 33 of 40.  COBOL's generated
code is unchanged (asm-snapshot over 1,657 programs); LINPACK under f77 is 0.2%
fewer instructions.  Gates: `tests/test_fp64_pair_shared.c` (fails on the
compiler before the fix, passes after), `fortran/tests/f77/pairabs1.f`
(likewise against f77).

### 114. [RESOLVED 2026-11-07] An address chain folded through what BURG had deleted: wrong code

A load or store folds its address chain into its displacement: the emitter
(`hcg_addr_base_off`) and the allocator (`ra_codegen_fold_base`) both walk down
through ADDIs and COPYs to a base and an offset.  BURG's phase 2 folds a
single-use child into its parent and makes the child a NOP -- an `ADDI(alloca, 4)`
taken into an `ADDI(.., -4)` above it, whose pattern then computes the frame
address itself.  The walks went on through that ADDI into the NOP, which has no
register: the store's base was r0, and `LA(1)` in a Fortran function was stored
to address -4.  Both walks now stop at an ADDI or COPY whose operand is a NOP;
that instruction is the base.  `hcg_addi_folds_away` counted a walk ending at the
ADDI itself as folding it away, and suppressed the very instruction that was now
the base; it no longer does.  The three had to change together: the emitter's
walk alone left the ADDI unemitted, and with the predicate fixed too, the
allocator, still walking to the NOP, let the ADDI's register die before its use.

The same code in all three backends (here, `fortran/src`, `cobol/src/hir`).
Found by ffuzz.py once it generated CHARACTER: 15 of 200 programs, all this,
the INDEX call holding values live across it.  Not shown reachable from C; the
shape comes from f77's 1-based subscripts.  COBOL's generated code is unchanged
(1,657 programs).  Gate: `fortran/tests/f77/foldbase1.f`, which faults on the f77
before the fix and passes after.

### 115. [RESOLVED 2026-11-07] A spilled parameter's slot was counted from where the parameter sits, not from entry

Spill slots are shared by interval: a value holds its slot from `ra_pos` to its
last reload, and a slot whose occupant has ended is taken by the next.  A
parameter is not stored at its position, though: `hcg_emit_param_entry` stores
every spilled parameter at function entry, before anything else.  f77 places the
hidden length of a CHARACTER*(*) argument late in the function, and `LDM-1`, the
column offset of an adjustable `KM(LDM,*)`, computed before that position and
dead before it, was given the same slot: it overwrote the length the entry had
just stored, and `SA = S1(4:5)//S2//S3(12:12)` wrote 3 characters of 8.  A
parameter's slot interval starts at 0 now (`ra_slot_range`).

The same code in all three backends.  stage08 puts a C function's parameters
first, so nothing is computed before one; not shown reachable from C.  Found by
ffuzz.py once it generated adjustable arrays: 1 of 3,000 programs.  Gate:
`fortran/tests/f77/lenslot1.f`, which writes 3 characters on the f77 before the fix
and all of them after.

### 116. [RESOLVED 2026-11-08] A pair partner split at a call it does not reach: wrong code

Splitting at calls (`ra_split_one`) gives a value live across a call a copy
after it, and splits the value's fp64 partner with it so the pair stays a pair.
The partner was split without asking whether it exists at the call.  A
value's partner can be made later: f77's `CONJG(GS)*X` keeps GS's imaginary lo
word and flips the sign of its hi word, and the multiply pairs the lo word with
the flipped hi.  The lo word was also an argument of an earlier call (the
`REAL(GS)**2` of `ABSSQ(GS)`, a real call), so it was split there, and its
partner went along: a copy of the flipped word was planted in a block before the
flip, its slot never written where it ran, and the product read the word the
flip came from.  S came out (2E-315, 5E-315) for (0.229, 0.458).

A value is split at a call now only when its block dominates the call's
(`ra_blk_dominates`, beside the same-block test that was there); a partner that
fails is left unpaired, which costs moves, not correctness.  Fixed in all four
copies (here, `fortran/src`, `cobol/src/hir`, `sbc/bc/hir`).  Found by LAPACK
built by f77 (`regression/run-lapack.sh --f77`): ZLARTG wrong, and with it the
ZEC, ZGG and ZGD suites.  Located by linking flang-built routines into the f77
test programs one at a time until the suite passed, then reducing ZLARTG.
COBOL's generated code is unchanged (asm-snapshot over 1,154 programs); s32-bc's
changes in 5 of 114 programs, whose output does not; stage08 184/184 with the
fixed point, SQLite identical, cfuzz 4,000 ok.  Not shown reachable from C.
Gate: `fortran/tests/f77/dcxpair1.f90`, wrong on the f77 before the fix.

### 117. [RESOLVED 2026-11-08] A pinned return value overwritten by a symbol-form store: wrong code

Return-value pinning (GitHub issue 72) computes a value whose only use is the
RET straight into r1, when nothing between it and the RET touches r1
(`hcg_retpin_clobbers_r1`).  A load or store selected in the symbol form forms
its address's upper half in r1 -- `lui r1, %hi(g+12)` -- and the check let it
by whenever the address operand had a register of its own, which it does when
the address is kept from the function's entry: f77's COMMON members, and C's
`&g.i` held in a pointer.  `r = 0` went into r1, the store of `g.i` overwrote
it, and the function returned the address's upper half.  From C:
`tests/test_retpin_saddr.c`, wrong on the stage08 before the fix.

The check now counts a load or store whose selection is the symbol form
(`hcg_addi_lnt` = BG_SADDR on a symbol base) as clobbering r1.  Fixed in all four
copies.  Found by LAPACK built by f77: the testing selector DLCTSX returned
.TRUE. for its first call, so SDIM came out wrong in the xGD suites' expert
driver (DGX: 30 of 150).  COBOL's and s32-bc's generated code are unchanged
(1,154 and 114 programs); stage08 185/185 with the fixed point, SQLite identical,
cfuzz 4,000 ok.  Gates: `tests/test_retpin_saddr.c`, `fortran/tests/f77/retpin1.f`.

### 118. [RESOLVED 2026-11-11] ISSUES-76, one stage down: stage06 still made the tail call that pops the frame its callee is handed

ISSUES-76 was repaired in `stage07/hir_codegen.h`, which compiles stage08's
tools.  stage07's own tools are compiled by stage06, whose code generator
(stage05's is the same file) had the defect unrepaired: stage07's
`s32-as.s32x` still ended `handle()`'s relocation cases with

    addi r29, r29, <frame>      # pop the frame `sym` is in
    jal  r0, add_reloc_ex       # and hand the callee a pointer into it

Nothing had gone wrong: the chain under `add_reloc_ex` in that assembler is
shallow and its tables do not grow.  It was found by the reference
interpreter's memcheck mode (`slow32 -m`, tools/emulator/memcheck.h) on its
first day, running stage08's suite: `strcmp`, `strlen` and `memcpy` reading
a label's name 72 to 140 bytes below the stack pointer, in every one of the
101 runs of the stage07 assembler.

The same scan, ported to `stage05/hir_codegen.h` and `stage06/hir_codegen.h`
(one file, two copies): a function that lets a local's address out makes no
tail calls.  The stage walk passes (stage05 to stage08), stage07's assembler
is silent under memcheck, and stage08's `cc.s32x` is the same bytes built
through the repaired stage06 as through the old one.

### 119. [RESOLVED 2026-11-15] A compiler temporary held its frame room to the end of the function: a 1.5 MB frame

The lowering's temporaries -- a structure return's slot, `&&`/`||` and `?:`
merges, an inlined callee's frame, sema's complex temporaries -- came from
`hl_temp_stack`, a count that only grew over the function.  The parser has
given a block's locals back since GitHub issue 77; these were never given
back.  xbc's programs are one `main` of many statements, each with calls
returning a `value_t`: a 4,600-line test asked for a 1.5 MB frame and wrote
past its 1 MB stack under stage08, where clang's build ran.

A temporary lives no longer than its statement, so `hl_stmt` now gives the
room a statement took back when it ends (not when the function calls
setjmp: the parser's reason, a `longjmp` back into a statement after later
ones have run).  Two things then had to change:

- Splices of inlined statics in different statements can now be shifted
  to the same place, and slot ids restart with each function: callee B's
  slot 3 would find callee A's alloca, of another type, in
  `hl_get_alloca_id` -- two variables on one alloca.  No case was found
  where that changed an answer (a build without the change passes the
  test below), but each variable keeps its own: each alloca carries the
  splice it belongs to (`hl_inl_tag`), and a lookup matches it.
- sema numbers its complex temporaries across the unit, but an inlined
  body is lowered at each splice; the number-to-slot cache is cut back
  with the room, so a later splice gets room of its own.

`tests/test_stmt_temps.c`: sixteen calls returning 256 bytes each took a
4 KB frame, held under 1 KB now; two inlined statics with locals of
different types in neighbouring statements; complex temporaries in two
statements.  The xbc test that found it (`xbc/tests/dupspan.prg`) runs
under stage08 in `xbc/tests/run-stage08.sh`.

**Follow-up (2026-11-16): cc-a64 sized its frames from the count.**  The
builder's arm64 round failed in stage08-cross-a64's diff-test:
`d40_varargs_double` and `d41_float_promote` printed wrong numbers and
died (exit 139).  The SLOW-32 and x64 code generators find the frame's
depth from the allocas themselves (`hcg_hir_frame_base`,
`hx_hir_frame_base`), but cc-a64 takes `hl_temp_stack` as lowering
leaves it, and the count now ends near the locals: spill slots and the
varargs save area landed on live temporaries.  `hl_func` now leaves the
deepest count the function reached (`hl_temp_max`) in `hl_temp_stack`,
what every backend had before.  Nothing here runs cc-a64's output (it is
Linux AArch64): `make test` under podman's arm64 Linux
(`podman run --platform linux/arm64 ... gcc:latest`, on a copy of
selfhost/) is 41/41 with this, and fails d40 as the builder did without.

### 120. [OPEN 2026-11-16] Compile time superlinear in a function's size, and far worse after nested ?: chains

xbc/tests/dupspan.prg as written in 526c10de -- 4,600 straight lines, one
xbc `main` of 9,205 lines of C (1.27 MB) -- took stage08 cc 374 s on the
M5 (slow32-dbt) and about 30 minutes on the builder's c6i, where it
became nearly all of the slow32:xbase gate (1 min the round before).  The
test is loops now (0.6 s); the compiler is not fixed.  Measured, the same
program cut down (xbc's C; stage08 cc on slow32-dbt, M5):

- straight APPEND BLANK / REPLACE pairs: 1,000 records 4,022 lines 7 s,
  2,000 records 8,020 lines 26 s -- quadratic in the function;
- 100 records then 100 `REPLACE K WITH IIF(K = "a", "c...", IIF(K = "b",
  "a...", "b..."))` (two nested ?: per line, each arm a value_t call):
  822 lines, 12 s; with 285 such lines, 1,562 lines, 13 s -- the cost is
  not per IIF line but something they set off;
- 2,000 records then the 285: 374 s.

Reproduce: the old test is `git show 526c10de:xbc/tests/dupspan.prg`;
`XBC_WORK=dir XBC_CC=stage08 bash xbc/compile-prg.sh dupspan.prg d.s32x`
leaves dir/dupspan.c.  clang compiles the same C in seconds.

Profiled (2026-11-16): `slow32 -p` over cc.s32x on the 1,000-record
straight program (39.6 G instructions), charged to functions by the
executable's symbol table.  Nearly all of it is four "for each X, look
at the whole function" loops, none of them inherent to what the pass
computes:

- 46% `ra_csplit_on_inst` / `ra_csplit_on_dom` (+2% `ra_csplit_on_phis`,
  5% `ra_after_mark`): `ra_mark_after_uses` walks every instruction a
  call dominates, once per call -- calls x instructions, in a function
  that is nearly all calls.  What it asks (which values are used after
  this call) is liveness at the call, one backward pass for all calls.
- 16% `ho_dead_slots`: an instruction with an argument list and
  `hi_nargs(i) == 0` -- meant for a kind it does not know -- marks every
  ALLOCA bad by scanning the whole function; a call with no arguments
  (`cl_append_blank()`) takes that path, so each one costs a full scan
  (and makes the pass give up on the function).
- 11% `ho_phi_drop_pred`: each dropped edge scans every instruction for
  the block's phis instead of walking the block's phi list.
- 3% `hl_get_alloca_id`: a linear search of the function's allocas per
  lookup.

The register allocator's own coloring (`gc_simplify`) is 4%.

The first two are fixed (2026-11-16).  The call splitter lists each
value's readers once (`ra_u_build`) and asks of an argument's own
readers whether each is after the call, by the same rule the walk used
(dominance from the dominator tree's preorder numbers); the dead-slot
pass keeps all only for a kind whose argument list it does not know
(`hi_args_known`), decided once.  1,000 records 7.0 s -> 2.0 s, 2,000
26.4 s -> 6.5 s, the same assembly; stage08 compiles itself to the same
bytes, with or without the dead-slot pass (-fopt).  The dead-slot pass
now runs beside calls without arguments: of stage08's tests only
test_typedef_shadow compiles differently (a register choice in main;
it still passes).

The other two followed the same day: `ho_const_fold` lists each block's
phis the first time it drops an edge (`ho_phi_list`; the fold makes and
moves no phis), and `hl_get_alloca_id` finds the first alloca with a key
through a hash of (slot, offset, splice) -- the first, as the search
found, since `hl_emit_temp_alloca` can repeat a key.  All four: 1,000
records 7.0 s -> 1.25 s, 2,000 26.4 s -> 3.6 s, the same assembly, and
the same self-compile.  2,000 still costs 2.9 times 1,000: not profiled
again.

Found on the way: `tests/test_dead_slots.c`'s check (scratch stores
nothing) passes with the dead-slot pass masked off (`-fopt` without
4096), on this compiler and the one before: a later pass drops those
stores too, so the check no longer shows the pass at work.  A test of
the zero-argument case was tried the same way and dropped for that
reason.

### 121. [OPEN 2026-11-29] Nine constraint violations stage08 cc accepted (one fixed)

The c-conformance survey's ACCEPTS verdicts: invalid C11 that clang
(`-std=c11 -pedantic-errors`) refuses and stage08 builds.  They are listed
with their probes in c-conformance/c11-*.md, but they were not tracked
here.  A side-by-side survey of another small C compiler (2026-11-29)
accepted 70 of the same probes; ours accept these nine.  Each probe is
`selfhost/c-conformance/probes/<name>.c`; `./probe.sh probes/<name>.c`
re-judges it, and a fix is recorded with `--update`.

Worst first:

1. **[FIXED 2026-11-29]** `6.7.2.2-enum-too-big` (6.7.2.2p2): `enum e { BIG =
   0x100000000LL, NEXT };` -- silent wrong values: stage08 made `BIG` 0 and
   `NEXT` 1, with no diagnostic.  ps_enum_value (parser.h) now takes the
   constant's type from sema and its full value from parse_const_ll_hi and
   refuses one int cannot represent ("enumerator value is not representable
   as int"); the enumerator list moved out of parse_type into ps_enum_body,
   which also refuses the implicit increment past INT_MAX ("enumerator value
   overflows int").  New probes 6.7.2.2-enum-unsigned-too-big (`0x80000000`
   is an unsigned int) and 6.7.2.2-enum-overflow-implicit; 24 values agree
   with clang -std=c11 -pedantic-errors, refused or accepted.
2. `6.7.3-discard-qualifier` (6.5.16.1p1): `int *p = &c;` with `const int c`
   -- the initializer discards `const`.
3. `6.5.16.1-assign-drop-const` (6.5.16.1p1): the same as an assignment,
   `p = &c;`.
4. `6.5.9-eq-mismatch` (6.5.9p2): `&x == &y` for an `int` and a `double`
   -- pointers to incompatible types compared.
5. `6.5.8-rel-ptr-int` (6.5.8p2): `p < 5` -- a pointer ordered against an
   integer.
6. `6.7.6.2-zero-size` (6.7.6.2p1): `int a[0];` -- the size must be
   greater than zero.  (`-negative-size` is refused, though with a
   misleading message.)
7. `6.7.2.3-enum-forward` (6.7.2.3p3): `enum later x;` before
   `enum later { L1 };` -- no forward enum references in C.
8. `6.7.9-string-too-long` (6.7.9p2): `char s[2] = "abc";` -- stage08
   warns ("initializer-string for char array is too long") and stores the
   two bytes that fit, which is safe; but C11 makes it a constraint
   violation, and clang an error.
9. `6.8.1-label-before-declaration` (6.8.1p1): `here: int k = n;` -- in
   C11 a label must prefix a statement.  stage08 takes the C23 form; the
   ruling may be to keep it and record it as an extension.

1-5 want diagnostics where the types are checked (sema); 6-7 are
declaration checks; 8-9 are rulings (error or keep as a warning or
extension) as much as fixes.  Whatever 2-5 become, they should come out
as errors or as warnings on the lines clang's default warnings name (the
c-conformance `expect: warnings` ruling).

### 122. [RESOLVED 2026-12-01] LICM takes a header's latches one at a time: a store on another latch's path is not seen

`licm_find_body(header, latch)` (hir_licm.h) built the loop body from one
back edge, and `hir_licm` ran `licm_mark`/`licm_hoist` once per back
edge.  A header with several latches was so taken as several loops, each
blind to the stores on the others' paths, and a load of the header could
be hoisted to the preheader past a store that reaches it.  Found by
pli's EDIT dispatch (P5b): a frame slot -- the format position -- stored
on each of five back edges, kept in memory because the function calls
setjmp, and one latch left without its store when constant folding made
it unreachable (its edge to the header stays in `ssa_pred`); that latch's
"loop" had no store, the position's load left the loop, and the loop
spun on a stale position.

Fixed in fortran/src/hir_licm.h (f77 and pli): the body is now the union
of every latch's, each back edge seeing the whole natural loop.  f77's
673 tests pass with it.  **Still open in the other copies**, which have
the same per-latch code: selfhost/src (stage08 cc and both crosses, by
symlink), cobol/src/hir, sbc/bc/hir (stage07 is frozen).  C rarely shows
it -- locals are promoted, and a loop's back edges usually meet in one
latch -- but a load through a pointer in a header with a `continue` path
that stores through it is the shape.  Port with each component's gates.

**Resolved 2026-12-01** in all four copies: fortran/src (1719cdfb),
then selfhost/src (stage08 cc and both crosses, by symlink),
cobol/src/hir and sbc/bc/hir, the same change.  What it moved:
stage08's suite 186/186 with the fixed point (gen2 == gen3); SQLite
by stage08 byte-identical to clang's; xbc by stage08 140/140 and 85/85;
SLOW BASIC by stage08 541 agree, 26 agree-reject of 567; cc-x64 and
cc-a64, built before and after, give the same objects for 168 compiles
(their libc, s32-fast, the DBT, the corpus, the tests); s32-cobc the
same assembly for all 1,657 programs of asm-snapshot.sh (the harness
1295 pass, its 3 failures GnuCOBOL's, the oracle's, not ours); s32-bc's
oracle report identical (480 agree), its fuzzers 485/485 and 300/300.
fort370 took it too (its d38dd20): one of 331 sources changed, a loop
of 141 GO TO latches, right on MVS.  stage07, frozen, keeps the old
code.


### 123. [RESOLVED 2026-12-03] `int x[16 / 2];` in a block: "unexpected token in expression"

An automatic array whose dimension began with a number followed by
`/ % << >> | ^` was refused; `static`, file scope, a struct member, a
parenthesised or enum-led bound all compiled.  Found from outside,
building a program for SLOW-32 that had `[N / 4]`-shaped bounds.

The cause was the VLA look-ahead, ps_vla_ahead, which every automatic
declarator runs and a static one does not.  It takes `[ number ]`
without parsing, but it consumed the number before seeing whether `]`
came next, then handed the rest -- `/ 2]` -- to parse_assign.  `+ - *
&` begin a unary expression, so `[16 + 1]` was judged as `[+1]` and came
out right by chance; the dimension itself is read afterwards by
parse_local_array_dims, so no size was ever wrong, only the six
operators refused.  `[*]` had the same shape for `[* n]`.

Fixed in selfhost/src/parser.h (stage08 cc and both crosses): the
number or `*` is read under a mark of its own and put back unless `]`
follows.  tests/test_dim_leading_num.c holds every operator, a leading
number in a VLA's bound, a two-dimensional and an initialised one;
the old compiler refuses it.  stage08 187/187 with the fixed point,
SQLite by stage08 byte-identical, the C11 probes 0 worse.

### 124. [RESOLVED 2026-12-03] A pointer to an array typedef was a pointer to a pointer: wrong code, silently; and long rows were int

Two defects, found from outside (a typedef int64_t fe[16] with fe p[4]
point parameters), both in the C types of pointers to arrays.

**fe * was elem \*\*.**  An array typedef's machine type is elem +
TY_PTR, and a star on it added another level, so with typedef long fe[16]
`fe *p` and a parameter `fe p[4]` were long **: p[2][3] loaded a word
from p + 8 and then read through it, sizeof *p was 4, and nothing was
said -- the C type was right, and "conversion between incompatible
pointer types" came only where such a pointer met a real long (*)[16].
Every position had it: locals, globals, static locals, members, return
types, casts, va_arg.  Now a star (or a parameter's []) on a sized
array type keeps the machine type and the row width is taken from the C
type wherever a variable, member, cast or va_arg value is made
(ps_rowptr_cols, which the cast's ps_rowptr_value became), the
representation T (*p)[N] already had.

**long rows were int.**  A C type built from the machine type has int
for long.  T (*name)[N] -- local, parameter, global, member -- built its
element that way, and so did a global long g[4][16] and an array of a
long typedef (only one array level was looked through), while a local
long q[4][16] kept long: long (*r)[16] = q refused locals and
parameters, and a global int-typed g took an int (*)[16].  The element
is now the parsed one past every dimension (ps_cty_elem_agrees,
ps_rowptr_elem_of).

tests/test_typedef_array_ptr.c, every shape above with its values and
sizes; the old compiler refuses it at line 51.  stage08 188/188 with the
fixed point, SQLite by stage08 byte-identical, C11 probes 0 worse, xbc
by stage08 87 agree, cfuzz 2,000 x 2 ok, cc-x64's tests, the kit
differential.  (cc-x64's own tests need a Linux cross gcc and were
skipped on the Mac; it builds.)

Refused as well, loudly ("expected token"), and taken since:
`typedef long (*fep)[16];` (and so a cast to fep), and a block-scope
array of pointers to arrays, `long (*r[3])[16]` -- each spelled as the
declared T (*p)[N] is.  A static one, or one at file scope, is still
refused (taken since: ISSUES-125).

### 125. [RESOLVED 2026-12-04] Parenthesized declarators: refused, or taken for function pointers (once silently wrong)

What ISSUES-124 left refused, and what turned up beside it.  The one
that was not refused is the worst: `T (*name)` with nothing after the
`)`, which is plain `T *name` (6.7.6p6), went down the
function-pointer path at both scopes -- `int (*q) = &x;` was
"conversion between incompatible pointer types" in a block, and at file
scope `int (*q) = &x;` was "expected token 56 got 52".

**Refused, and taken now:**
- a static or file-scope array of pointers to arrays,
  `static long (*r[3])[16]`, `long (*r[3])[16] = { a, b, c };`
  (refused at the `[16]`, "expected token 56 got 52");
- a block-scope `static T (*p)[N]` ("pointer to array: only a local
  T (*name)[N] is supported");
- an automatic array of function pointers, `int (*fa[2])(int)`
  ("non-static local fn-ptr arrays unsupported"; the static one was
  taken);
- grouping parentheses round the name after the stars,
  `int (*(r))[4]`;
- at block scope, a declarator list that goes on past any declarator
  opening with `(`: `int (*a)[4], (*b)[4];`, `int x, (*fp)(int);`,
  `static int (*sa[2])[4] = {...}, k = 3;`.  Every one of those paths
  ended at its own `expect(TK_SEMI)`, so the comma was "expected token
  56 got 57".  File scope has resumed such a list in a fresh call
  since `int x = 4, (*fp)(void);` (ps_decl_resume); a block now does
  the same (ps_local_decl_rest): parse_stmt entered again with the
  base type kept, the two statements one block.

The arrays of row pointers are registered as the automatic one is: the
machine type is a pointer to the element's pointer, the C type an array
of `ct_ptr(rows)`, and since `ct_mty` of a pointer to an array is the
innermost element's pointer, ps_global_cty takes the element as it
stands.  It came up when a peer reported the remaining refusal's
message, which named token numbers and nothing else.

Not all of it was loud.  The function-pointer reading of `T (*name)`
was mostly caught where the pointer met a real one, but a `void *` meets
anything: `long long (*p); p = (void *)w; return (int)p[1];` compiled and
returned 0 (clang: 9).  Narrower types were refused on the way ("invalid
operands", "pointer converted to an integer"), so the silent case needs
a 64-bit element and a `void *` source.

tests/test_paren_declarators.c holds every shape with its values and
sizes (and runs under the host's compiler); the old compiler refuses
it at line 12.  stage08 189/189 with the fixed point, SQLite by stage08
byte-identical, C11 probes 0 worse, xbc by stage08 87 agree, cfuzz
2,000 x 2 ok, the kit differential 166 agree + 2 rejected, cc-x64 and
cc-a64 build (their tests need Linux and were left to the builder).

### 126. [OPEN 2026-12-13] stage07 gives a repeated tentative definition storage of its own each time

`static int *p; ... static int *p;` is one object in C (6.9.2): two
tentative definitions of the same identifier.  stage07 emits a label
and a word for each, so the assembly defines `p` twice.  The kit's
s32-as took the second label without a word, and since it resolves
every reference after the whole file is read, all of them went to the
second word: the program was right by luck.  stage08 cc emits one.

Found when s32-as began refusing a label defined twice (writing the
machine manual's chapter on the assembler): stage08's own
hir_regalloc.h declared `ra_pair_of` and `ra_pair_lo` twice, once
ahead of their first use and once with the code that fills them, and
the stage walk stopped at the assembly of gen1_cc.  The header now
declares each once.  stage07 is frozen and left as it is; this joins
its dialect limits (no repeated tentative definition in what it
compiles), and s32-as now says so at once if one slips in.

### 127. [RESOLVED 2026-12-19] Wide string literals initialized arrays a byte an element; cc's command line

Found writing the C manual's first chapter.

**Wide strings in arrays: wrong code, silently.**  An array initialized
by a wide string literal, `wchar_t w[] = L"ab"` (or `u""`, `U""`), took
the literal's byte count less one for its element count -- six char16_t
for `u"ab"`, twelve wchar_t for `L"ab"` -- so sizeof was wrong, and a
local one was filled a byte an element: `L"ab"` gave 'a', 0, 0.  A
global's contents came out right by the little-endian accident, in an
array too big; a static local's did not.  The parser's array-from-string
paths (globals, static and automatic locals, members of either,
compound literals, rows) all read the literal's bytes; they now take
its code units (ps_str_units, ps_str_unit), and refuse a literal whose
width is not the elements' as clang does.  On the way, two refusals of
valid C: a brace-elided array of char * in a structure, `struct { char
*p[2]; int n; } s = { "a", "bc", 7 }`, whose strings the char-array
path took (it tested the base type, not the pointer); and an unsized
local array of char rows, `char m[][4] = { "ab", "c" }` ("array size
required"), whose special path is gone -- char rows take the general
rows path, which now handles strings, braced or not.  The braced form,
`{ L"ab" }`, is taken in members too.  `__FILE__`'s literal had no width
recorded, which nothing had read before.  `__STDC_UTF_16__` and
`__STDC_UTF_32__` (6.10.8.2), which <uchar.h> promised, are defined.

**The command line.**  `-DNAME` defined NAME as nothing (C compilers
make it 1), and `-DNAME=VALUE` with digits stored them as a decimal int:
`-DX=010` was 10, `-DX=3000000000` wrapped.  The value is now the text
as written.  `-D NAME`, with a space, is taken, as `-I dir` is; the
33rd `-D` was dropped without a word, and now there is no table to
fill.  An option cc did not know was taken for the input file's name
(`cc -O2 x.c x.s`: "cannot open input: -O2"; run-local-symbols.sh tried
`-O1` first for that reason), and a third file name was ignored: both
refused now.  The optimizer's twenty lines of counters on every
compile are written only when S12CC_STATS is set -- they were why
s32kcc threw cc's stderr away, warnings and all; it shows them now.

tests/test_wide_init.c (every position, the old compiler refuses it at
line 14) and tests/test_cmdline_defs.c.  stage08 191/191 with the fixed
point, C11 probes 0 worse, SQLite by stage08 byte-identical, xbc by
stage08 PASS, cfuzz 2,000 x 2 ok, local symbols 38/38.

### 128. [RESOLVED 2026-12-19] Messages without their meaning, a warning on the wrong line, and the kit tools' silent failures

Found writing the C manual's chapter 2, on using the compiler.

- A syntax error named token numbers: `expected token 56 got 31`.  It
  says `expected ';' before 'return'` now (ps_tk_spell: every keyword
  and punctuator; an identifier by name).
- A header not found was `s12cc: cannot open include: x.h`, with no file
  or line; now `prog.c:2: error: cannot find include file "x.h"`, in the
  brackets it was named with.
- A warning about a return's value gave the line of the token after the
  `;` -- the next statement's, or the closing brace's: the ND_RETURN
  node is made after the `;` is read.  It takes its value's line.
- cc ignored a `-I` at the end with nothing after it; refused.
- s32-ld took `--heap-size 5000M` as some 900 MB (the size wrapped) and
  `--mmio 64Q` as no window at all, and its usage called it s32-ld-port.
  A size past 2 GB, or one that is not a size, is refused for every
  option.
- `s32-ar t lib.s32a member` exited 1 without a word.
- s32kcc takes the kit from KIT, as s32kbasic does.

stage08's run-tests.sh has e2e-messages (the three messages, exact, and
the refused options) and two bad sizes in e2e-heap-size.  stage08
192/192 with the fixed point, C11 probes 0 worse, SQLite by stage08
byte-identical, xbc by stage08 PASS, cfuzz 2,000 x 2 ok, linker
differential 19 agree.

### 129. [RESOLVED 2026-12-19] Translation phases 1-3 and the lexical elements

Found writing the C manual's chapter 3, on the lexical elements.
Four could give a correct program a wrong answer:

- '\u0040' was the four characters 0040 (808465456), not 64: a narrow
  character constant did not decode a universal character name.
- Trigraphs were not replaced (5.2.1.1): "what??!" printed as written.
  They are, now, with clang's warning for each.
- A backslash-newline joined lines only in directives and literals.  A
  // comment ending in one did not go on, and the next line was
  compiled; an identifier or number split across lines was refused.
  pp_phase12 now does phases 1 and 2 to each file's text before
  anything reads it, putting the newlines back after the joined line so
  the line numbers stay.
- A \u name was spelled with _ (caf\u00e9 was caf_u00e9, another
  name), and \U000000e9 was not \u00e9.  pp_ucn_names now writes one
  spelling of each, with the byte 2 the scanner takes in a name and
  lex_parse_id spells $ (caf$u00e9, a label the assemblers take and no
  name a program can write); the preprocessor's own name readers take
  it too.  A \u in a name must be one of Annex D's.

And these, on programs that were not valid or that it refused:

- A character outside C's -- @, $, a backquote, a byte of UTF-8 --
  ended the file in silence, and what came before was compiled.  It is
  "stray '@' in the program"; an unterminated quote is `missing
  terminating " character`.
- 1uu, 1lul and 1.0ff were taken; 1.5e+ was 1.5 then +; 0x, 1e and 12abc
  were refused as a missing ;.  lex_num_check reads the whole
  preprocessing number and gives clang's message.
- "\u0041" (a basic character) and "\U00110000" were taken; an unknown
  escape ('\q') was taken in silence (a diagnostic is required:
  6.4.4.4p8).
- double long, long const int and unsigned volatile int were refused,
  though specifiers and qualifiers may come in any order; signed float,
  int _Bool and long _Bool were taken or refused for the wrong reason.
- A macro name past 255 characters ran past a 256-byte buffer and cc
  crashed; a longer identifier was cut to 255, so two that began alike
  were one.  Both are refused, "identifier longer than 255 characters".

stage08's run-tests.sh has test_lexical (both compilers return 0 on
it) and three more cases in e2e-messages.

### 130. [RESOLVED 2026-12-19] The preprocessor, and compound literals' sizes

Found writing the C manual's chapter 4, on the preprocessor.  Six
could give a correct program a wrong answer:

- Each macro in an #if was evaluated as an operand of its own, as if in
  parentheses: with SUM defined as 1 + 2, `#if SUM * 2 == 5` was false,
  and 1 PLUS 1 (PLUS being +), EMPTY 1 and G(3) for a G defined as F
  were refused.  pp_ev_expr now does what 6.10.1p4 says: defined and
  __has_include are replaced, then the line's macros, as text, and what
  is left is evaluated with every identifier 0.  test_pp_if_text and
  test_sqlite_bugs had recorded the old answer (9 for M * 3, M being
  1+2); clang's, and C's, is 7.
- In a group being skipped, a # in the middle of a line was taken as a
  directive: `x # else` switched groups.
- In a group being skipped, an apostrophe (it's) began a character
  constant that ran on past its line, over the #endif.
- sizeof of a compound literal was the size of a pointer: sizeof
  (int[]){0, 4, 5, 6} was 4, and the common COUNT(...) macro counted 0.
  sizeof (int[]){1, 2} without parentheses round the literal was
  refused.
- A two-dimensional compound literal with fewer rows written than its
  type has, (int[2][3]){{1}}, had only the rows written: the rest were
  past the object, neither zeroed nor counted.
- A name before a '.' in a replacement had a space put after it, so
  xstr(NAME.h) was "name .h" -- the standard's own
  `#include xstr(INCFILE(2).h)` could not find vers2.h -- and any two
  punctuators were kept apart, so "+.h" was "+ .h".  pp_glues now
  separates only what would join into another token.

And these, on programs that were not valid or that it refused:

- #if took no wide or prefixed character constants (L'a'), and no
  multi-character ones ('ab').
- `#define M -` was the number 0: the folding of a numeric body took a
  lone minus sign for a number with no digits.
- F(1) for a two-parameter macro was taken, the second argument empty;
  it is "too few arguments to function-like macro".
- #ifdef and #ifndef with no name, or a number, were taken.
- `#if` with an expression that expands to nothing was taken; 1/0 and
  1%0 in an #if were 0 where they are evaluated (they are errors there,
  and still not where && || ?: pass over them); 1 ? 2 with no : was
  taken.
- A macro call with no closing parenthesis was reported at the end of
  the file as "unexpected token"; it is "unterminated function-like
  macro invocation".

Left as they are, and in the chapter: a replacement and what follows
it are kept apart by a space where they would join into one token
(+ before =, a number before .5), which # shows and clang does not; a
## that makes two tokens is not refused.

stage08's run-tests.sh has test_preprocessor (both compilers return 0
on it) and three more cases in e2e-messages.

### 131. [RESOLVED 2026-12-19] Types: function-pointer parameters, enumerations, and checks not made

Found writing the C manual's chapter 5, on types.  Two could give a
correct program a wrong answer:

- A call through a function pointer that was a function's first
  parameter did not convert its arguments: with double (*f)(double),
  f(5) passed the int 5, and the callee read its bits as a double.  A
  later parameter was right.  The two parameter paths of
  ps_function_decl had a copy each of the declarator code, and only the
  later one had the signature recording of GitHub issues 41 and 69;
  both now call ps_fnptr_param.
- An enumeration with no negative constant had type int.  clang and GCC
  make it unsigned int (the choice is the implementation's,
  6.7.2.2p4), so with enum color { RED } c, c > -1 was true and
  (c - 1) / 2 was 0, where clang's build of the same program says false
  and 2147483647.  parse_type now records each tag's signedness; an
  enumeration with a negative constant stays int, compatible with int
  only (sema_compat had it compatible with unsigned int too, and
  _Generic chose that).

And these, on programs that were not valid or that it refused:

- Pointers to functions with different parameters were taken as
  compatible: function-pointer declarators did not keep their parameter
  lists in the C type (ps_fnptr_cty_p does now), and a global's
  initializer naming a function was never checked.  int (*fp)(int) =
  g, g an int (void), is an error, as in clang.  A (**name)(...)
  parameter had one pointer too few, which SQLite's xFindFunction
  showed as soon as the types were compared.
- An enumeration never defined (enum f x;) was an int.  It is an
  incomplete type now: a stub structure tag that no program can name.
- A function declared to return a structure not yet complete was
  refused; the type must be complete only where it is defined (6.9.1p3).
- A global of a function-pointer typedef initialized with a function,
  fn hp = h;, was refused ("expected constant integer"): the typedef's
  machine type is int, and only a pointer's took an address.  And an
  array parameter in a function pointer's list, char r[][8], was char
  **, which no char[4][8] matched once the types were compared (the
  xBase interpreter's do_hook).
- int a[]; at file scope, never given a size, has clang's warning,
  "tentative array definition assumed to have one element".
- int f(void)[3] said "expected '{' before '['"; it is "function
  cannot return array type", and (int) after the list "function cannot
  return function type".

Left as it is, and in the chapter: long long bit-fields, which clang
takes as an extension, are refused.

stage08's run-tests.sh has test_types (both compilers return 0 on it)
and three more cases in e2e-messages.

### 132. [RESOLVED 2026-12-19] Expressions: bit-field and _Bool stores, constants of floating operands

Found writing the C manual's chapter 6, on expressions.  These could
give a correct program a wrong answer:

- A compound assignment to a bit-field had as its value the result
  before it was cut to the field's width: (s.x += 1) for a 3-bit
  unsigned x holding 7 was 8, not 0.  The lowering returned the value it
  stored, not the field's.
- A compound assignment to a bit-field with a floating rhs did the
  operation in integers on the double's low word: s.x += 1.75 left x as
  it was, s.y *= 2.5 made it 0.  hl_bf_op does it as the ordinary path
  does, and in the field's promoted type, int for a field narrower than
  int (6.3.1.1p2).
- ++, -- and every compound assignment to a _Bool bit-field stored the
  low bit of the result: s.d++ on 1 was 0, s.d += 2 was 0.  The
  bit-field paths skipped hl_bool_value.
- b += 0.5 on a _Bool, bit-field or not, was 0: the floating result was
  converted to int and then tested, where 6.3.1.2 tests the floating
  value.  hl_fp_bool.
- A static initializer whose operands were floating but whose result
  was an integer -- !0.5, 0.5 || 0, (_Bool)0.5, 1.5 < 2 -- went to the
  token evaluator, which read each floating constant as an integer:
  !0.5 was 1.  sema_arith_int evaluates these arithmetic constant
  expressions (6.6p8) as the program would.
- ?: of void * and const char * was void *, and of const int * and
  volatile int * took one arm's qualifiers: the result has both arms'
  (6.5.15p6).

And these, on programs that were not valid or that it refused:

- double (*hp)() = half; hp(9.0) was "too many arguments": () in a
  function pointer's declarator was recorded as (void) since chapter 5
  made the parameters part of the type.  It is no prototype now.
- (int)(3.9 * 2) + _Alignof(int) in an initializer was "expected
  constant integer": the token evaluator did not know _Alignof.
- &(1 + 2) was the address of nothing; it is "cannot take the address
  of an rvalue".  1 ? sv : 1, a structure and an int, was taken; it is
  "incompatible operand types in ?:".
- sizeof of a function was 4 and of a void expression 1, without a
  word; both warn now, as clang does, and are 1.  One void arm of ?:
  warns too.
- a < b < c has clang's warning; clang itself refuses it by default.

stage08's run-tests.sh has test_expressions (both compilers return 0 on
it) and two more cases in e2e-messages.

### 133. [RESOLVED 2026-12-19] Declarations: nested declarators, array typedefs, linkage and enumerator clashes

Found writing the C manual's chapter 7, on declarations.  These could
give a correct program a wrong answer:

- A parameter declared double (*(*cb)(int))(double) -- a pointer to a
  function returning a pointer to a function -- lost its second
  parameter list, so cb(1)(9) passed the int 9 where a double was
  wanted.  A structure member of that shape did the same: s.mm(0)(5).
  ps_gd_parse reads a declarator of any nesting, and the global, local,
  typedef, parameter, member and type-name paths take it.
- GNU C's zero-size member, char data[0], was taken for one element: a
  structure ending in one was 8 bytes where clang's is 4, so the two
  compilers' objects disagreed.  It has no bytes now; a zero-size
  object of static storage, which was 4 bytes, is refused.

And these, on programs that were not valid or that it refused:

- Declarators nested past the shapes the parser knew were refused at
  file scope, in a block and in a typedef: int (**app)[3], double
  (*(*gfp)(int))(double).  An array of function pointers could not be a
  member, and (*p)[*] could not be a parameter.
- typedef int M[2][3] was refused, typedef vec3 mat3[2] made rows of
  pointers, and a union member int m[2][3] had no row width, so
  u.m[1][0] was "indirection requires a pointer operand".  An array
  typedef keeps every dimension now, in objects, members, arrays of it
  and parameters (a row pointer).
- A union initializer stopped after its first member, so { .c = 1,
  .n = 7 } was "expected '}'"; a later designator initializes its
  member instead (6.7.9p17).
- An inline definition (6.7.4p7) was .global, so a header's inline
  function, with the extern declaration in one file, was "multiple
  definition" at link time.  Its symbol is the file's own now.  A
  modifiable static object in one has clang's warning.
- static int a; int a; was taken and made a external; it is refused,
  as clang refuses it (6.2.2p7).
- enum { A, A }, enum { X }; int X; and int Y; enum { Y } were taken
  (6.7p3).  Enumerators record their scope now.
- int a[const 4] as a parameter was assignable; it is int *const a.
- sizeof of int t[] or extern int e[] was 4; the array is incomplete
  until a declaration sizes it (6.5.3.4p1).
- struct outer { struct inner; int y; } took inner's members,
  Microsoft's extension; it declares nothing, with clang's warning.
- [0] is taken with clang's warning, as an extension.
- _Static_assert's failure did not say the program's message.
- A static const local was in .data; it is in read-only data, as a
  file-scope const object is and as clang places it.

Left as they are: an enumerator past int is refused (clang takes it as
an extension), and so is a tentative definition of a static array with
no size (undefined; clang gives it one element).

stage08's run-tests.sh has test_declarations (both compilers return 0
on it) and five more cases in e2e-messages.

### 134. [RESOLVED 2026-12-19] Statements: clang's default warnings, declarations as substatements

Found writing the C manual's chapter 8, on statements.  None could give
a correct program a wrong answer.  stage08 and clang agreed on
everything a statement does: switch promotion and case conversion,
fall-through, Duff's device, jumps out of a VLA's scope, continue in
do-while, the scopes of for and switch, return's conversions.  What it
found was in what stage08 said:

- if (x) int y = 2; was taken.  A substatement is a statement, not a
  declaration (6.8.4, 6.8.5); ps_body_stmt refuses one.
- for (static int i ...), for (extern int i; ;) and for (typedef ...)
  were refused as "unexpected token in expression"; they are
  "declaration of non-local variable in 'for' loop" (6.8.5p3).
- None of clang's default warnings on statements was given.  stage08
  gives these now, worded as clang words them and under clang's
  conditions:
  - -Wreturn-type: the end of a function returning a value can be
    reached.  ps_fl_stmt works it out from the statements' shape;
    calls to exit, abort, longjmp and the rest, and to functions
    declared _Noreturn or noreturn (ps_fnoret), do not return.  It
    agreed with clang on 31 shapes.
  - -Wempty-body: if (x); always, and while/for only when the next
    statement is a { block or starts to the right of the loop.
  - -Wparentheses: a = as a whole condition, not in ( ) of its own.
  - -Wunused-comparison.

Left: clang's -Wswitch (an enumerator with no case).  An enum's C type
does not say which enumeration it is, so the warning would need that
first.

stage08's run-tests.sh has test_statements (both compilers return 0 on
it) and three more cases in e2e-messages.

### 135. [RESOLVED 2026-12-19] Functions: linkage from a first static declaration, main, _Noreturn, va_arg of a structure

Found writing the C manual's chapter 9, on functions.  One could give a
correct program a wrong answer:

- static int f(void); int f(void) { ... } gave f external linkage: the
  definition was .global.  It has the first declaration's internal
  linkage (6.2.2p5).  Two files with such a helper of one name could
  not be linked, and one named as a library function could take that
  function's place for the library's own calls (as the linker works;
  not tried).  Functions now record
  their linkage (ps_fstatic).

And these, on programs that were not valid or that it refused:

- A member of va_arg(ap, struct T) -- va_arg(ap, struct pair).a -- was
  "not an lvalue (hir)".  hl_addr takes its value, the address of the
  caller's copy, as it takes a returned structure's.
- static after a declaration with external linkage was taken (6.2.2p7),
  and so was a block-scope static function declaration (6.7.1p7).
- int f(int a) { int a; } was taken: the parameters are in the scope
  of the body's outer block (6.2.1p4).  A K&R parameter declared twice
  was taken (6.9.1p6).
- void main, long main, main(double) and main(int, int) were taken;
  they are refused, and main with one parameter or declared static
  warns, as clang has them.
- va_start in a function without ... was taken; it is refused.
- These warnings, clang's defaults, were not given: a _Noreturn
  function that can return (at each return, and at a reachable end);
  va_arg of a promotable type; a function with internal linkage, or
  an inline one, used and not defined.  The undefined-function
  warnings come at the end of the file, at the first use.

stage08's run-tests.sh has test_functions (both compilers return 0 on
it) and five more cases in e2e-messages.

### 136. [RESOLVED 2026-12-19] The library's framework: structure returns through pointers, <tgmath.h> and complex, names before the program

Found writing the C manual's chapter 10, on the library as a whole.
Two could give a correct program a wrong answer, or none at all:

- A call to a structure-returning function through anything but its
  name -- fp(5), (*fp)(5), tab[i](5), s->f(5), (f)(5), (0, f)(5),
  _Generic(...)(x) -- passed no return address: the callee stored the
  structure through its first argument, and the program faulted.  The
  indirect-call lowering now makes the caller's temporary and passes it,
  as the direct call does.  <tgmath.h> is all such calls, and complex
  functions return structures here, so the complex <tgmath.h> below
  faulted on every call until this was fixed.
- <tgmath.h>, in both libraries, was written before complex arithmetic
  and took real arguments only: sqrt(3+4i) was sqrt(3), 1.73205 + 0i.
  It includes <complex.h> now (7.25p1), the functions with complex
  counterparts call them for a complex argument (7.25p4; fabs calls
  cabs), and carg, cimag, conj, cproj and creal are generic (7.25p5).

And these:

- A complex operand with a long double, and ?: with a complex arm and a
  real one, had the wrong type: double _Complex for dz + ld, double
  for k ? dz : d.  The values were right; sizeof and _Generic were not
  (sizeof(k ? dz : d) was 8).  sema typed only arithmetic operands by
  the usual conversions (sema_arith_or_cplx).
- A member of a call through ?:, a comma or a cast, (t ? f : g)(x).y,
  was "'.' on non-struct type": the parser typed the call int, sema
  only later by the function (ps_fp_ret_of_callee).
- One identifier at file scope declared as two of function, object and
  typedef -- int v; int v(void); typedef int T; int T; -- was taken
  (6.7p3-p4).  "redefinition of 'v' as different kind of symbol", as
  clang has it (ps_kind_clash).
- stage08 cc declared bool, size_t, ptrdiff_t, intptr_t, uintptr_t,
  va_list and the exact-width integer types before reading a program,
  so bool b; with no header was taken, where C wants a diagnostic.  The
  kit's headers declare them all; only the cross compilers, whose host
  headers do not, keep them (S12CC_X64_HOST).
- stdin, stdout and stderr were not macros (7.21.1p3), in either
  library; NULL was 0 in the kit's headers and ((void *)0) in clang's.
  Both now as clang has them, except for stage07, which builds the kit's
  tools against these headers: it expands a self-referential macro
  forever (the first build hung there), and does not define __STDC__,
  which guards them.

Left as they are, for a ruling: both libraries' headers declare some
names C leaves to the program (getline, fileno, ssize_t, setenv,
sigaction, M_PI, PATH_MAX and others), so a program using one of them
for its own purposes while including the header is refused.

stage08's run-tests.sh has test_library (both compilers return 0 on it)
and two more cases in e2e-messages.

### 137. [RESOLVED 2026-12-20] <stdio.h>: writes to read-only streams, printf's non-finite values, sprintf's limit, fseek and ftell

Found writing the C manual's chapter 11, on <stdio.h>.  Most of these are
in the library code both compilers share (runtime/printf_enhanced.c) or
were in both libraries' stdio alike.  Three could give a correct program
a wrong answer:

- fputc, fputs, fwrite and fprintf on a stream opened for reading only
  reported success, in both libraries: the bytes went into the buffer,
  and only the fflush or fclose that followed failed.  A write to such a
  stream is now an error from the call that makes it: EOF, 0 or a
  negative count, and the error indicator set (7.21.7.3p3, 7.21.6.1p14).
- vfprintf (and so fprintf) ignored what fwrite returned, and returned
  the count when the write had failed.  printf, vprintf and vfprintf
  were three copies of one function; they are one now.  The copies also
  read past their 1024-byte stack buffer when malloc failed for a longer
  output; that is now a failure (-1).
- sprintf and vsprintf stopped storing at 65536 bytes and returned the
  whole count, as if all of it were there.  They have no limit now.

And these, in printf:

- The 0 flag padded an infinity or a NaN with zeros, 0000000inf, where
  7.21.6.1p6 excepts them: spaces, as glibc and the Mac's library do.
- A NaN with its sign bit set was nan under %f, %e and %g and -nan
  under %a.  [-]nan (7.21.6.1p8) is now -nan everywhere, as glibc and
  musl have it.  regression's feature-fcvt-saturate prints -nan_ and
  had recorded nan; it records -nan now.
- %.0a of a tie kept the leading digit: 1.5 was 0x1p+0.  Ties go to
  even, and with no fraction digits the digit kept is the leading one,
  so 0x2p+0, as glibc has it (the Mac's library prints 0x1p+0).

And in the kit's <stdio.h>:

- fseek and ftell were declared with int where the standard has long.
  They are one size on SLOW-32 but two types, and a program that
  declared either itself, or named its type, was refused.  The cross
  compilers' libraries define them with int on machines where long is
  wider, and keep that declaration (__LP64__).
- FILENAME_MAX was 4096 in the kit's header and 256 in clang's; both
  4096 now, the longest path either host opens.

Left for the namespace pass, with the POSIX names of 136: both
libraries' <stdio.h> include <stdarg.h> and <stddef.h> whole, so
va_start, offsetof, ptrdiff_t and the rest are declared to a program
that included only <stdio.h>.

regression/libc-tests has stdio_readonly (both libraries and the host)
and printf_nonfinite (both libraries, and an .expect: the host's
library differs on the NaN sign and the %a tie); stage08's
test_library declares fseek and ftell with long.

### 138. [RESOLVED 2026-12-20] <string.h>: strchr and strrchr of a character that converts to the null

Found writing the C manual's chapter 12, on <string.h> and <ctype.h>.
One defect, in both libraries, which could give a correct program a
wrong answer:

- strchr and strrchr convert their int argument to char (7.24.5.2,
  7.24.5.5), so 0x100 or -0x100 is the null character and finds the
  string's terminator.  Both libraries compared each character with
  (char)c but tested c itself, not (char)c, against 0 for the
  terminator, and returned a null pointer.  A probe of constants did
  not show it for clang, which computes strchr of constants at compile
  time; a random differential against the host's library did.

Everything else in the two headers agrees with the host's library: all
of <ctype.h> on every unsigned char value and EOF, and twenty thousand
random cases of every <string.h> function (bytes 0x01, 0x80 and 0xff,
character arguments from -300 to 300, counts past the strings' ends,
overlapping memmove both ways).

regression/libc-tests has string_char (the terminator, through a
volatile so that clang calls the library) and string_random (three
thousand of those random cases, a checksum per group of functions);
both run against the host's library too.

### 139. [RESOLVED 2026-12-20] <stdlib.h>: qsort on equal keys, strtod's nan(n), strtof's ties; string literals in initializer expressions

Found writing the C manual's chapter 13, on <stdlib.h> and <inttypes.h>,
mostly by random differentials against the host's library: the strto*
family (6,000 integer and 20,000 floating inputs, all three libraries
now print the same bits), qsort, the allocation functions.

In both libraries:

- qsort was quadratic on equal keys: its partition sent every key equal
  to the pivot to one side, and 20,000 equal keys took 200 million
  comparisons -- a program sorting a large array with few distinct keys
  all but hung.  The two copies (runtime/stdlib_extra.c and the kit's
  qsort.c) are one file now, runtime/qsort.c: introsort, Hoare's
  partition with both scans stopping on equal keys, Tukey's ninther for
  the pivot, heapsort when the partitions go 2*log2(n) deep.  Every
  shape tried -- sorted, reversed, equal, two keys, organ pipe, random --
  is under 20*n comparisons for n = 20,000.
- strtod("nan(123)") was a signalling NaN, its quiet bit clear, where
  7.22.1.3p4 has a quiet one; the payload was read as hexadecimal, and
  Gay's hexnan skipped spaces and any character up to a ')', so
  "nan(1 2)" was taken whole where C's n-char-sequence (digits, letters,
  _) ends the subject at "nan".  Now quiet, the grammar exact, and the
  payload glibc's (an integer in C's notation); strtof keeps it too.
- strtof rounded a hexadecimal tie away from even when a second point
  followed the number: "0x51cf56.4.e" was checked as 0x51cf564e, the
  point skipped and the "e" read as a digit.
- ERANGE on underflow, the implementation's choice (7.22.1.3p10), was
  three choices: set for a decimal subnormal, never for a hexadecimal
  one, and by strtof for every subnormal float, exact or not.  It is now
  IEEE's underflow everywhere, as glibc has it: a zero from a nonzero
  input, or a subnormal that is not the input exactly.

In stage08 cc:

- A string literal that begins an expression in a braced initializer --
  char c[2] = { "xyz"[i], 0 }, or { "cd" + 1 } for a member pointer --
  was taken for the { "string" } form of 6.7.9p14 and refused:
  "expected '}' before '['".  The test after the literal, whether an
  operator follows it, was + and - only and for file-scope pointers
  only (ps_string_then_offset); it is every operator now, comments
  skipped, at each place a literal may be a whole initializer
  (ps_string_then_operator).

Checked and left: malloc(0), calloc(0, n) and realloc(p, 0) give a null
pointer in both libraries (realloc freeing p), and a failed allocation
leaves errno alone; C allows both.  clang removes a malloc whose result
is only tested and freed, and reports success for any size -- the
as-if rule, not the library.

regression/libc-tests has stdlib_qsort and strtod_more, both held to
the host's library too; stage08's run-tests.sh has test_literal_elems.

### 140. [RESOLVED 2026-12-20] <math.h> and <complex.h>: the sign of a zero quotient; nan(n) without its payload

Found writing the C manual's chapter 14, on <float.h>, <math.h>,
<fenv.h>, <complex.h> and <tgmath.h>.  The oracle for the math library
was musl itself, built natively on the host from runtime/libm with the
same flags (-ffp-contract=off, and __FP_FAST_FMA undefined, since the
host has FMA and musl's log, log2 and pow take a different path with
it): 11,296 calls at the special values, both precisions, and 157,500
random ones across every function of 7.12 and 7.3, came out bit for bit
the same on SLOW-32, errno included, under both compilers -- NaN signs
aside, which the machine leaves unspecified, and lrint and lround out of
range, where the host's long is 64 bits.

- Complex division lost the sign of a zero part: (-0 + 0i) / (0 - 2i)
  had a real part of +0 where -0 + -0, over 4, is -0, as the host's
  library has it.  __divdc3 and __divsc3 (runtime/complex_rt.c) form
  each numerator with one rounding, adding back a product's rounding
  error; an error of +0 added to -0 made +0.  A zero error is no longer
  added.  Both compilers divide through these, so both were wrong.
- nan("123") was a NaN without a payload while strtod("NAN(123)", NULL)
  had one (selfhost ISSUES-139), where 7.12.11.2 makes the two the
  same: musl's nan, nanf and nanl ignore their argument.
  runtime/libm/nan.c calls strtod and strtof now; gen.py leaves musl's
  out of both libraries.

Checked and left: tgmath.h chooses as 7.25 says under both compilers,
each argument evaluated once; the classification macros evaluate once;
FLT_EVAL_METHOD 0 holds in constant expressions too; slow32-dbt's libm
hooks differ from musl in the last bit only, and keep errno.

regression/libc-tests has complex_zero and math_nan (both held to the
host's library too) and math_errno.

### 141. [RESOLVED 2026-12-20] Wide literals joined to narrow ones; MB_LEN_MAX; garbled diagnostic lines

Found writing the C manual's chapter 15, on <locale.h>, <wchar.h>,
<wctype.h> and <uchar.h>.  The library held: 4,000 random byte strings
decoded by mbrtowc, whole and a byte at a time, as Python's strict UTF-8
decoder decodes them; every code point's classes satisfy 7.30.2.1's
relations, iswctype agreeing with each function; 3,000 random wide
string operations as the host's library does them.

In stage08 cc:

- A narrow literal joined to a wide one was widened a byte at a time,
  after its characters were already UTF-8: L"a" "é" had the units
  0x61 0xc3 0xa9 where 6.4.5p5 makes the whole wide, 0x61 0xe9 (clang).
  A narrow literal with a character past ASCII now keeps its code points
  beside its bytes (lex_str_wide, c_lexer.rl), and the join uses them --
  an escape's byte is still the unit of its value, "\xc3\xa9" L"" two
  units.  Such a literal is not interned, as "é" and "\xc3\xa9"
  have the same bytes.
- Interning put a plain literal onto a u8 one of the same bytes, prefix
  and all: after u8"x" anywhere earlier, L"y" "x" was refused as joining
  different prefixes.  Only plain literals are interned onto now.
- A diagnostic on a line with a macro use showed, for the source line,
  the remains of the expansions run together ("int maf("abc", sizf(...")
  -- the lexer's buffer has them spliced in place.  The line is read from
  the file now (p_show_line), the buffer's only when it cannot be.

In both libraries:

- MB_LEN_MAX was 1 while MB_CUR_MAX is 4 in C.UTF-8, where 7.22p3 has
  MB_CUR_MAX never greater; a buffer of MB_LEN_MAX bytes for wctomb was
  too small.  It is 4.  (The manual's chapter 10 already said 4.)

Checked and left: in "C" a byte past 0x7F is an encoding error, as in
glibc; an encoding error from fgetwc leaves the error indicator alone
(7.29.3.1 asks only EILSEQ), and the next call reads on past the bad
byte -- the host's library does neither.

stage08's run-tests.sh has test_wide_concat; the libc-conformance probe
7.22.7-mb-cur-max checks a UTF-8 locale too.

### 142. [RESOLVED 2026-12-20] A handler left by longjmp, and one raising its own signal

Found writing the C manual's chapter 16, on <time.h>, <signal.h> and
<setjmp.h>.  The time functions held: 4,000 random instants through
gmtime, localtime, mktime and strftime, and 3,000 random out-of-range
struct tm through mktime, gave the same bytes in both libraries, and
the host's but where C leaves the choice (an hour the clocks repeat,
tm_isdst set against a zone that has no such time, %Y's width) or the
host fails (the Mac's mktime before 1901).  setjmp held in every
context 7.13.1.1p4 allows, with both compilers.

- The clang runtime blocked a signal while its handler ran, and put
  the mask back only when the handler returned.  A handler left by
  longjmp -- 7.13.2.1p4 allows it -- left its signal blocked for good,
  and a C program has no sigprocmask to undo it: the next raise only
  made the signal pending, and the handler never ran again.  Each
  delivery now records its frame, and the entry points take a delivery
  whose frame is below their own as finished (runtime/signal.c).
- The kit's signal neither reset a handler nor blocked its signal while
  it ran, where 7.14.1.1p3 asks for one or the other: a handler raising
  its own signal ran inside itself, as deep as it went on raising.  It
  blocks it now as runtime/ does, the raise pending until the handler
  returns (libc/posix_proc.c), longjmp included.

regression/libc-tests/signal_longjmp.c (HOSTLEG) holds both libraries
and the host to both cases.

### 143. [RESOLVED 2026-12-20] Declared and missing: the kit's headers and utimes

Found writing the C manual's chapter 17, on what the kit has past C.
A program taking the address of every function the kit's headers
declare (605 of them) linked, but for twelve; the same program over
runtime/include, with clang, linked whole.  The file and directory
calls held: open's flags, read, write, lseek, ftruncate, stat, access,
rename, opendir and readdir, chdir and getcwd, unlink and rmdir, and the
errno of each failure, as the host has them, in both libraries.

- <signal.h> declared sigaction, kill and the signal sets, <sys/mman.h>
  mmap, munmap and mprotect, <sys/resource.h> getrlimit and setrlimit,
  and <sys/time.h> setitimer and getitimer, for the DBT that the cross
  compilers build.  The kit's library has none of them, so a SLOW-32
  program that used one compiled, and then failed to link.  They are
  declared now only where __SLOW32__ is not, as realpath already was,
  their constants and types with them: a program may test SA_SIGINFO
  or MAP_ANONYMOUS and learn the truth.
- The kit's utimes returned 0 and set nothing; there is no machine
  service for a file's times.  It fails with ENOSYS now, as runtime/'s
  does.

Left as they are, and written down in the chapter: the machine creates
a file with mode 0644 less the umask, whatever open's mode argument
says (docs/SPEC.md, OPEN); read, write and lseek take and return int
in both libraries.

regression/libc-tests has posix_files (HOSTLEG) and posix_utimes.

### 144. [RESOLVED 2026-12-20] Objects of an over-aligned type, and a member's _Alignas

Found writing the C manual's chapter 18, on the machine under C.  The
representation held (byte order, structure and bit-field layout, the
sizes and alignments, both compilers alike), the calling convention
held (run-interop-llvm.sh), and every engine stops a write to read-only
memory with status 139.

- A structure or union made stronger than a word by an _Alignas member
  -- struct S { char c; _Alignas(32) int x; } -- has that alignment
  (6.7.5p1), and stage08 cc gave it the right size and _Alignof; but
  it aligned an object only for an _Alignas on the object's own
  declaration.  A local, a static or a global of such a type landed
  wherever a 4-byte object would: &s % 32 was 12, 20, 28, and a
  program that relied on the alignment (SIMD-style buffers, a cache
  line, an allocator's header) was wrong.  ps_local_alignas and
  ps_global_alignas take the type's alignment too now.  A local of
  such a type in a variadic function is refused, as an _Alignas local
  there already was.
- A member's _Alignas was left behind as the declaration's once the
  structure's body was read.  `typedef struct { _Alignas(16) double d; }
  T;` was refused as an _Alignas on a typedef, and a structure whose
  last member asked for less than an earlier one could be refused as
  asking for less than its own alignment.  parse_type keeps the
  declaration's own across a structure or union body.

stage08's run-tests.sh has test_aligned_types (the old kit refuses it).
The manual's chapter 13 said malloc's 8-byte alignment was
_Alignof(max_align_t), which is 4; and chapter 7 now says what stage08
cc refuses: _Alignas on a VLA, and a local aligned past 4 in a variadic
function.

### 145. [RESOLVED 2026-12-20] The limits: long names in the kit's assembler, its linker's fixed buffers, lists walked by recursion, and no guard under a stack

Found writing the C manual's appendix A, which measures 5.2.4.1's
limits: a program of one shape for each, at its minimum and at 8, 64
and 512 times it, built by s32kcc and run.

- The kit's assembler held a symbol in 128 bytes, and stage08 cc
  writes names of 255.  An external name past 127 characters in
  %hi(), %lo() or a call was "assemble error at line N".  AS_SYM_MAX
  (512) sizes them all.
- Making those buffers larger made the stage07-built assembler fail on
  every file.  handle()'s frame passed 2,048 bytes, and stage07
  restored a callee-saved register from past fp-2048 through r1, the
  return value: handle() returned a stack address, read as failure.
  stage08 has restored such a register through itself since 2026-08
  (sbasic's parse_primary); stage07 and stage06 had not, and do now.
  No function of stage08's compiler has such a frame, so cc.s32x's
  code is what it was.
- The kit's linker merged code, data and its input in fixed buffers
  of 8 MB, 1 MB and 4 MB: an initialized array of 1.6 MB was "section
  buffer overflow", and an object of 262,080 external names "file too
  large".  They grow now, as read-only data has since ISSUES-99.
  stage07's own tools keep their sizes; they build stage08 alone.
- The AST optimizer (opt_fold, opt_dce), the inliner's and the loop
  peeler's and unroller's walks, sema_check_folds and
  local_init_patch_offsets recursed along a list, a frame an element.
  A switch of 65,472 cases and a macro's call of 65,024 arguments
  overflowed the compiler's 16 MB stack; a block of 78,125 statements
  did.  They walk a list now and recurse only into a node's children.
  The output is byte for byte what it was (s12cc.c, sqlite3.c and
  stage08's tests).
- With --heap-size max both linkers put the host window right under
  the stack, and when a --heap-size made the address space grow, the
  window ended where the stack did.  A stack overflow wrote into the
  I/O ring and the heap in silence: cc.s32x on a nesting too deep for
  its stack failed later in its I/O, printed its usage, or passed by
  luck -- the 65,024-argument call above passed so.  64 KB under the
  stack is left unmapped now (STACK_GUARD, both linkers), and an
  overflow faults where it happens on the interpreter, slow32-fast and
  the DBT.  qemu does not check the gaps (docs/SPEC.md 6.2).
- sema_has_const_member, asked of every lvalue, scanned every member
  of the program at each level of nesting: structures nested 4,032
  deep took six minutes to compile, and now take eight seconds.  A
  complete structure's answer is kept.
- A source file's name past 511 characters, and a #line file name,
  were cut there in silence, and __FILE__ and the messages named
  another file.  Both are refused, the #line against the file it is
  in.

Left as they are, and in the appendix: names of 255 characters; a
nesting as deep as the compiler's stack holds (blocks to 11,572,
parentheses to 17,482, structures to 15,084, a chain of operators in
a line of 226,248 characters), past which it faults; the register
allocator's time, the cube of the values live at once (1,016
parameters used together take 6 seconds, 4,064 take 8 minutes); and
a jump within a compilation reaching 1 MB, which a switch of 65,472
cases passes.

stage08's run-tests.sh has test_kit_limits (255-character names and
5 MB of initialized data, end to end through stage08's own tools; the
old kit refuses it), test_long_lists and msg_linename;
c-conformance has 6.5.16-assign-nested-const-member.

### 146. [RESOLVED 2026-12-20] What J.3 leaves open: wide literals, atomic bit-fields, clock, freopen with no name

Found writing the C manual's appendix B, which answers annex J.3 item
by item, each answer checked by a program run under stage08 cc with
the kit and under clang with runtime/.

- A wide literal's hex escape took any number of digits and was cut
  to its code unit in silence: `L'\x123456789'`, `u"\x12345"`.  A
  value that does not fit is a constraint violation (6.4.4.4p9), and
  is refused now.  Octal escapes were held to 255 in a wide literal
  too, so `u'\777'` was refused; it is 511.  The escape parser takes
  the code unit's width.
- A wide character constant of several characters, `L'ab'`, was its
  first; `u'\U0001F600'` was cut to 16 bits.  Both are refused, as
  clang refuses them.  A character of UTF-8 past 127 in a narrow
  constant, `'é'`, was a multi-character constant of its bytes, and
  is refused as `'\u00e9'` already was.  A byte that begins no UTF-8
  character is kept with a warning in a narrow literal, and refused
  in a wide or `u8` one and where a narrow one is joined to a wide
  one, as by clang; it was kept in silence.
- `_Atomic int a : 3` was taken; it is refused, as by clang.
- A constant converted to a type as wide as its own, `int i =
  4294967295u`, was warned of; only its sign changes, and clang
  leaves that to -Wsign-conversion, off.
- The kit's clock() was the time of day since its first call: the
  first call said 0, and a sleep counted.  It is the processor time
  since the program began, the host's clock 2, as runtime/'s is.  The
  kit's clock_gettime took every clock id as the time of day; it asks
  the host for the clock named, and refuses an unknown one.
- freopen(NULL, mode, stream) closed the stream in the kit, so that
  freopen(NULL, "rb", stdin) lost standard input; runtime/ returned
  the stream unchanged and said yes to any mode.  Both now change the
  mode when it asks no access the stream lacks, from the file's start
  and "w" emptying it, as if the name had been given, and refuse any
  other change leaving the stream open.  ftruncate moved from
  posix_fs.c to stdio.c, which the compiler's own link takes.
- probe.sh's sed stopped on a probe with a byte that is not UTF-8; it
  runs in the C locale.

Left as they are, and in the appendix: `#pragma pack` is ignored,
and clang obeys it; `$` in a name is refused, and clang takes it.

c-conformance has nine probes (the refusals, the wide escapes' range
and the conversion warnings); stage08's run-tests.sh has msg_badbyte;
the libc differential has stdio_reopen and the processor clock in
time_sleep.

### 147. [RESOLVED 2026-12-20] #pragma pack, as clang has it; unions with unnamed bit-fields

`#pragma pack` was skipped with the pragmas stage08 does not know, and
clang obeys it: a structure under it had one layout here and another
in clang, and the two compilers' objects read each other's members at
different offsets.  C manual appendix B recorded the difference; it
is gone.

- pp.h reads `pack(n)`, `pack()`, `pack(push[, label][, n])`,
  `pack(pop[, label | n])` and `pack(show)`, as a directive and as
  `_Pragma`, the arguments macro-expanded, and keeps clang's stack.
  Each malformed form is passed over with clang's warning, word for
  word; so are a pop with nothing saved, a header that leaves the
  value changed (at its #include) and a push never popped (at the
  end, the last first).
- The value at a definition's brace caps each member's alignment, an
  `_Alignas`'s too.  Under any pack, clang puts a bit-field at the
  next free bit, whatever boundary it crosses; a `:0` still goes to
  its type's boundary.  So `unsigned char a : 7; unsigned b : 32;`
  puts b in bits 7 to 38, five bytes.  A packed aggregate's bit-field
  now has the bytes it covers as its unit (stm_bf_unit, Node
  bit_unit): one of 3 or 5 bytes is read and written as 2 or 4 and
  the byte after (hl_bf_read, hl_bf_write, which all four bit-field
  paths of the lowering now share), and a static initializer sets it
  a bit at a time.  No access touches a byte outside the field's.
- A union's unnamed bit-field gave it its type's size and alignment:
  `union { int : 15; char c; }` was 4 bytes aligned 4, and clang's is
  2 aligned 1.  As in a structure, only a named field gives its
  type's alignment, and a bit-field gives a union the bytes its bits
  take.  Packing or not; regression/fuzz/pkfuzz.py found it in its
  first 500 programs.

Not done: clang's warnings for `#pragma STDC` (an unknown one, a
malformed `ON`/`OFF`, FENV_ACCESS and FENV_ROUND "not supported on
this target"), which stage08 takes in silence as before.

regression/fuzz/pkfuzz.py generates structures and unions under
every form of the pragma and holds their sizes, offsets, member bytes,
compound assignments, copies and initializers to clang at -O2 and
-Os (cfuzz's check); run-stage08-fuzz.sh runs it after cfuzz.
stage08's run-tests.sh has test_pragma_pack and msg_pragma_pack.

### 148. [RESOLVED 2026-12-20] #pragma STDC, as clang takes it

The standard pragmas of 6.10.6p2 were taken in silence whatever they
said and wherever they stood (ISSUES-147 left this open).  pp.h reads
them now as clang does, the words not macro-expanded (6.10.6p1):

- `FP_CONTRACT` and `CX_LIMITED_RANGE` take `ON`, `OFF` or `DEFAULT`;
  anything else is "expected 'ON' or 'OFF' or 'DEFAULT' in pragma",
  and tokens after it "expected end of directive in pragma".  Both
  ask for what stage08 always does.
- `FENV_ACCESS` and `FENV_ROUND`: "'#pragma FENV_ACCESS' is not
  supported on this target - ignored", as clang says on SLOW-32.
- Any other name, or none: "unknown pragma in STDC namespace".
- A well-formed `FP_CONTRACT` or `CX_LIMITED_RANGE` is refused, as by
  clang, but at file scope or at the start of a compound statement:
  after a declaration or statement in a block, in a structure's or a
  union's definition, and inside a declaration at file scope.  The
  parser checks where it is (ps_stdc_place) when the directive has
  been read: the token before it, a block's brace just read
  (parse_block), a record's body (ps_record_kind).  With extra tokens
  clang refuses the program with the parse error its stray pragma
  makes, "expected expression" in a block and "expected identifier
  or '('" at file scope, and so does stage08.

The parser's rewind (ps_lex_rewind) reads the directives past its mark
again.  A `#pragma pack(push, 1)` after the first token of a static
bit-field's initializer was pushed twice, so the structures after it
were packed past its pop, and a `pack(show)` beside it spoke three
times.  pp_cond_save now keeps #pragma pack's value and depth, and the
count of pragmas read, and a pragma whose ordinal is not new warns
nothing (pp_pragma_fresh).  (clang refuses a pragma inside an
initializer outright; stage08 still takes it there.)

c-conformance has 6.10.6-pragma-stdc-placement and -in-struct (DIAG)
and -fenv (warnings); stage08's run-tests.sh has msg_pragma_stdc and
msg_pragma_stdc_extra, which the kit differential must see refused.

### 149. [RESOLVED 2026-12-22] cc-a64 and cc-x64 fuzzed for the first time: wrong code for the Fibonacci loop, x % y, ~x & 7, 3u & a[i], `&a[k]` in an initializer

The native cross-compilers share stage08's front end and optimizer, but
their selection, allocators and address folds are their own, and nothing
had fuzzed them: cfuzz builds for SLOW-32.  regression/fuzz/crossfuzz.py
gives cfuzz's programs to cc-a64 and cc-x64 and holds them to the host's
compiler.  Of the first 400 on cc-a64, 79 were wrong.  Each of these
could give a correct program a wrong answer:

- **PHIs sharing a register** (hir_regalloc_a64.h, gc_drop_phi_edges).
  A phi and its argument may have one register when their lives do not
  overlap; the test for it looked only at uses by instructions other than
  phis.  `t = a + b; a = b; b = t` in a loop gave 1 2 4 8 16, and
  `x = c ? 2 : v` destroyed a v wanted later through another phi.  It is
  asked exactly now, by liveness.  (GitHub issue 80 was one
  of the special cases of the rule this replaces.)  Code is a little smaller.
- **Folded addresses.**  `base + (i << 3)` read i's register at the load,
  though it was kept only as far as the add.
- **x % y.**  A constant dividend was overwritten by the quotient, and a
  spilled operand far from the frame pointer took the other scratch
  register for its address.
- **~x & 7** (and |, ^ with a constant) lost the ~.
- **Static pointers.**  `static int *p = a + 1`, `&s[1].b` and "abc" + 1
  pointed at the start of the object, an array of them too.  cc-x64 did
  this to all but names it took by symbol.
- **1u / 0xFFFFFFFFu** folded as signed (src/hir_opt.h, shared; on
  SLOW-32 that division is a call by then, and its code is unchanged).
- The native C library's printf: `%u` from 2^31 up printed nothing,
  INT_MIN "-", and snprintf's `%p` decimal digits after the 0x.

cc-a64 is right on 3,200 programs since (both profiles).  The shapes are
in the cross trees' shared corpus, diff-test/corpus/d42_fuzz_shapes.c.

cc-x64 had 45 of its first 400 wrong, all in the wide profile:

- **Addresses made in RAX.**  hx_mat built a global's address in RAX
  whatever register it was asked for, and an operand already there was
  lost: `ga[i] % 4u` with the 3 in RAX.  44 of the 45.  It is made in the
  register asked for.
- **Loads folded into their use** (`add r, [base + i*4]`, `add [p], imm`)
  passed over stores and calls: `t = a[i]; a[j] = 50; return t + x;` added
  the 50.  Neither fold looked between; hx_load_may_sink does.  The second
  also took a load of a char for one of an int, and one from another block.
  Found by reading: cfuzz seldom writes the shape.
- **A load moved out of a loop** went above the instruction computing its
  index, the index being in src2 only since it was folded.  The rule for
  where a hoisted instruction goes was written out in three places; it is
  one function now (ra_dep_local).

- **The copies of dead phis.**  A phi nothing uses has an empty interval, so
  its register may be another's, and cc-x64 wrote to it all the same: 1
  program in 2,000.  cc-a64 had skipped them since item 48.

diff-test/corpus/d43_fuzz_shapes_x64.c.  A fourth sort of difference was the
oracle's: gcc makes `0.0 - (double)n` into `-(double)n`, -0 for n = 0, at
every -O; crossfuzz and cfuzz ask the host's compiler for -frounding-math.

**Limits, both compilers.**  Tables were written past their ends, or stopped
taking entries, without a word.  More than 512 calls in one function (the
rest did not count when a value's register was chosen), 1,024 strings or
64 KB of initialized data gave a program that ran and was wrong; 1,024
globals the same or a failed link; 512 functions crashed the compiler.  The
list of calls and the interference edges now grow; the other tables are 16
to 128 times the size and refuse at the end by name (cg_limits.h), as does a
function over 1 MB on arm64, the reach of a conditional branch.
d44_large.c.

### 150. [RESOLVED 2026-12-22] stage08's optimizer read through: wrong answers from the hoister, the folders, the unroller, and conditions on 64-bit values

Every file of the middle end read (hir_alias.h, hir_licm.h, hir_opt.h,
hir_ssa.h, optimize.h, and the unroller, peeler and inliner in
hir_lower.h), each suspicion made into a small function and run against the
host's compiler.  All of it had passed every gate, cfuzz included: cfuzz
never writes these shapes.  On all three compilers unless it says:

- **A load hoisted over a store on the way into the loop.**
  `if (c) { g = 50; goto L; } goto L; L: x += g; if (--n) goto L;` read g
  before the store.  A hoisted value goes to the header's immediate
  dominator, and only the loop's own blocks were searched for stores.  Now
  a load is hoisted only when the dominator is the loop's one way in, and
  one through a pointer only when the dominator goes nowhere else.  The
  same code was in the copies: `K = 50` before a Fortran GOTO loop was
  lost too, and s32-bc has the fix.
- **`!(!!p < q)`** became `!!p`: the comparison was inverted in place, and
  the next rule, still holding the old kind, took it for a double not.
- **`*(unsigned char *)&c` of a signed char** gave -1 for 255.  A slot read
  as a type of the same size was made a register whatever the signedness;
  below a word the register is extended one way or the other (al_same_rep).
- **The AST folder:** `if`, `!` and `while` on a 64-bit constant looked at
  its low word, so `if (0x100000000LL)` was false.  `(double)(1u - 2u)` was
  -1.0, the folded constant being an int.  And an `if (0)` with a label in
  it was dropped, so a goto to it was refused.
- **The unroller and peeler** counted loops they could not: the variable
  changed through a pointer made before the loop; `int i < 5u` with i
  negative; a 64-bit bound cut to 32 bits; a `case` of a switch around the
  loop inside its body.  The two had a copy each of the analysis; it is one
  function now (hl_counted_loop).
- **cc-a64 tested 32 bits** of any long long or pointer used as a condition
  that was not a comparison: `if (x)`, `while (x)`, `x && a`.
- **cc-a64 and cc-x64:** a switch on a long long dropped the high word of
  its cases; -0.0 was true.

Found on the way: a loop's blocks past 16,384 were left out of the search
for stores (the table grows now); ho_dead_blocks's stack could pass its
table in a function of many near-empty blocks; opt_copy_node left fields
behind.  And cc.s32x as stage07 builds it passed 1 MB of code, where s32-as
refused a call from one end to the other: such a call goes to the linker,
as the host assembler has always done, and the linker has veneers.

tests/test_opt_review.c (307 checks; d45 in the cross corpus),
fortran/tests/f77/gotoloop.f, sbasic/tests/gotoloop.bas, and a third
profile for cfuzz and crossfuzz, `odd`, which writes these shapes among the
others: the compiler as it was fails 156 of its first 200 programs, 136 of
them the refused goto.  stage08 is right on 1,500 since and each cross
compiler on 400.

stage05 to stage07 are frozen and keep the older passes; nothing they
compile has been seen to depend on it.

### 151. [RESOLVED 2026-12-22] The C library read through beside runtime/

runtime ISSUES-32 has the list: this library shares printf, scanf and strtof
with runtime/ and had its own copy of the others' mistakes.  Its own were
`fseek` (a failing one dropped the read-ahead and set the error indicator),
`malloc` above 1 GB, and `remove` of a directory, which only ever unlinked.
regression/run-libc-fuzz.sh compares random calls on both with the host's.

### 152. [RESOLVED 2026-12-24] stage08 was slow on a very large function

Compile time only; the code was right, and it is the same code now, byte for
byte.  C that s32-sbc writes for BASIC sums of 250 terms (600 KB, one function
of it most of that) took ten minutes and takes five seconds; calls nested 60
deep took 26 seconds and take four.  Found by the first sizes of
sbc/tests/native/longsums.bas and deepcalls.bas.  Each of these read the whole
function, or climbed the dominator tree, once for every something:

- `ssa_split_pair_allocas`, for each 8-byte local and each address of a high
  half: three passes for all of them now.
- "does a dominate b", asked by the hoister, the optimizer and the allocator:
  the tree is numbered when it is made (`ssa_number_dtree`), and the answer is
  two comparisons.
- `hcg_addi_folds_away`, for each address, to find its users: a list of them,
  made once (`hcg_note_users`).
- `licm_split`, for each loop: it looks first for a value it could split, and
  places each block, not each use, against the loop.
- `gc_simplify`, for each node, from node zero: from the lowest that can be
  ready.
- `ra_init_phys_regs`, which rebuilt the register tables each time anything
  asked how many registers there are: when r30's use changes.

The same in cobol/src/hir, fortran/src (f77 and pli) and sbc/bc/hir.  Old and
new write the same assembly for 873 C files, SQLite, 3,345 BASIC, 1,543 COBOL,
7,113 Fortran and 536 PL/I sources.  `ho_dominates` (common subexpressions), which
gives up after 200 steps, is left as it is: looking further would change the
code.
