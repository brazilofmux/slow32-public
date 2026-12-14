# SLOW-32 Assembler — Issues & Recommendations

This document tracks bugs, architectural limitations, and potential improvements identified during the code review of the SLOW-32 assembler (`slow32asm.c`).

> **Note (Jul 2026)**: this file is largely a historical review log; several
> items below were fixed after it was written (dynamic tables, `%hi`-on-imm12
> rejection, `.byte`/`.half` symbol rejection). Verify against the code before
> acting on any item.

## Critical Bugs & Safety Issues

### 1. Buffer Overflows in Symbol and Relocation Tables (Resolved)
The assembler uses fixed-size arrays for symbols and relocations.

- **Status**: Fixed. Symbol table in `write_object_file` is now heap-allocated via `malloc` and has bounds checks on `num_symbols` in both symbol-adding loops. Relocation table already had a bounds check in `add_relocation`.

### 2. `strncpy` Null-Termination Risks (Partially Resolved)
Multiple call sites use `strncpy` or `strcpy` with lengths exactly matching the destination buffer size.

- **Status**: Partially fixed in `af5e7d8`. Added explicit null-termination to `add_relocation`.
- **Problem**: Other sites like `add_label` and `instruction_t` assignments still use `strcpy` or potentially unsafe `strncpy`.
- **Mitigating factor**: The scanner limits identifiers to 63 chars, so in practice overflow cannot occur from source code input.
- **Recommendation**: Use a safer wrapper or manually ensure null-termination for all remaining sites.

### 3. Redundant and Duplicate Section Logic (Resolved)
The handling of `.text`, `.data`, and `.bss` was duplicated in `assemble_line`.

- **Status**: Fixed. Removed dead-code duplicate handlers that were unreachable in the `else if` chain.

### 4. Token Buffer Overflow
The `token_t.sval` buffer is fixed at 256 bytes.

- **Problem**: Since `MAX_LINE` is 65536, a very long string literal or an exceptionally long identifier will overflow the `sval` buffer in `scanner_next`.
- **Mitigating factor**: `scanner_next` already limits identifiers to 63 chars and strings to 254 chars. The 256-byte buffer is safe in practice.
- **Recommendation**: Low priority. Add explicit bounds checking during scanning if needed.

### 5. `symbols` array stack overflow (Resolved)
In `write_object_file`, `symbols` was declared as `s32o_symbol_t symbols[MAX_LABELS]`.

- **Status**: Fixed. Now heap-allocated with `malloc` and freed before return.

---

## Architectural Limitations

### 6. Silent Failure on Unknown Directives
The `assemble_line` function returns `true` at the end of the directive handling block regardless of whether the directive was recognized.

- **Problem**: Unrecognized directives are silently ignored.
- **Note**: This is actually **correct behavior** — LLVM emits many metadata directives (`.cfi_startproc`, `.type`, `.size`, `.addrsig`, etc.) that the assembler correctly ignores. Making these errors would break all LLVM-compiled files.

### 7. Branch/JAL Range Check uses `exit(1)` (Resolved)
When a branch was out of range, the code called `exit(1)` immediately.

- **Status**: Fixed. Range errors now set an error flag and break out of the label-resolution loop. The assembler exits cleanly with proper error messages.

### 8. Limited Relocation Support for `.word`
The `.word` and `.long` directives do not support `%hi()` or `%lo()` modifiers.

- **Problem**: Users cannot manually construct split-address data words.
- **Note**: Nobody has needed this. `.word symbol+offset` works for data references, and `%hi`/`%lo` work on instructions.

---

## Performance & Quality

### 9. O(N^2) String Table Deduplication
`add_string` performs a linear search through the string table for every new string added.

- **Problem**: For large projects with many symbols, assembly time will grow quadratically.
- **Note**: Not a bottleneck in practice. Even the largest runtime .s files assemble instantly.

### 10. Inefficient Instruction Buffer Growth
`ensure_instruction_capacity` is called for every single instruction or data byte.

- **Note**: Non-issue. The hot path is `if (needed <= capacity) return;` which is O(1). Geometric growth amortizes realloc cost.

---

## Additional Fixes

### 11. `.long` Used Stale Codepath (Resolved)
The `.long` handler duplicated `.word` logic but used the old `parse_immediate_or_symbol_ex` API.

- **Problem**: `.long (sym1 - sym2)` silently produced garbage while `.word (sym1 - sym2)` worked correctly.
- **Status**: Fixed. `.long` is now handled by the same codepath as `.word`, supporting label-diffs and all other `.word` features. The unused `parse_immediate_or_symbol_ex` function was removed.

### 12. Branch Relaxation (Added — GitHub issue 22)
Conditional branches reach only ±4096 bytes; the assembler used to refuse a
local target further away, so every producer (cobc, handwritten `.s`) had to
relax its own branches — llc pre-relaxes, but nothing else did.

- **Status**: Implemented (Aug 2026), in both `slow32asm` and the selfhost
  `s32-as`. After parsing, an out-of-range bcond to a defined code-section
  label is rewritten as the inverted condition (opcode pairs 0x48/0x49,
  0x4A/0x4B, 0x4C/0x4D differ in bit 0) hopping over an inserted
  `jal r0, target`. The inserted word shifts all later code addresses
  (labels, relocations, diff fixups), which can push other branches out of
  range, so the pass iterates to a fixed point. This is the one place the
  assembler rewrites the program instead of encoding it verbatim;
  `--no-relax` (slow32asm) restores the old refuse-and-error behavior.
- **Deliberate limits**, both loud errors, neither reachable from current
  producers: relaxation refuses to grow a `.cfi_startproc`/`.cfi_endproc`
  region (the FDE's pc_range/advance_loc bytes are baked at parse time, and
  only llc emits CFI — pre-relaxed), and refuses to insert below a
  code-section `.align`/`.p2align` stronger than 4 bytes (padding is already
  materialized). `.equ`/`.set` constants are flagged `is_absolute` and never
  shifted.
- **Still not relaxed**: branches to undefined (external) symbols keep their
  `REL_BRANCH` relocation and are range-checked by the linker; their distance
  is unknown at assembly time.
- **Tests**: `regression/tests/asm-branch-relax` (forward + backward, near
  branch untouched) and `asm-branch-relax-cascade` (a branch in range by one
  word until another relaxation pushes it out — fails to assemble if the
  fixed-point iteration breaks).

### 13. A `.asciz` of 16 KB or more was cut off and rejected (GitHub issue 124, fixed 2026-10-25)

`tokenize()` copied each token into one of 512 slots of `MAX_TOKEN_LEN`
(16384) bytes, stopping silently at the slot's end, so a string directive
longer than that reached `process_string_literal` without its closing
quote and failed as `Invalid string literal`.  clang emits a C string
constant of any size as one `.asciz` on one line; a 62 KB word list
(a diceware port's) could not be assembled on the LLVM route,
while the kit's s32-as took the same source.  Tokens now go into a pool
the size of a line (`TOKEN_POOL`: `MAX_LINE` plus a terminator per
token), each token exactly as long as it is, so the bound is the line's
64 KB and not a slot's.  `tokens[]` became an array of pointers; the one
place that wrote into a token's slot -- swapping the register operands of
`bgt`/`ble`/`bgtu`/`bleu` -- swaps the pointers instead.  Checked: 120 .s
files in the tree assemble byte-identically before and after, the
regression suite and the cross-engine differential agree, 17 KB and 64 KB
strings assemble, and `regression/tests/asm-long-string` (a 20,000-
character constant) fails on the old binary and passes on the new.


### 14. No `.float` or `.double` directive (deferred, 2026-12-13)

Neither assembler (this one nor the kit's `s32-as`) takes a
floating-point constant in decimal; a program writes the encoding with
`.word` or `.quad`, as every compiler does.  Found writing the machine
manual's chapter on floating point, which documents it that way.
Deferred by the user: correct decimal-to-binary conversion would add a
good deal to both assemblers, and the compilers do not need it.  If it
is done, both assemblers get it together, held to each other by
`run-as-differential.sh`.

### 15. A `.space` cost a record a byte (fixed 2026-12-14)

`.space N[, FILL]` made N records of the instruction array, each some
56 bytes, so a few tens of megabytes of data passed the array's int
bound and the assembler stopped with "Instruction buffer size
overflow" (cobol ISSUES 149: a COBOL program's large WORKING-STORAGE).
A `.space` is now one record carrying its length (`run`); the
writers, five copies of one loop, are one function, `write_section`,
which writes a run in blocks.  Records added when the array grows are
zeroed, as calloc gave the first ones.  Every `.s` in the tree that
assembles -- 8,656 files -- makes the same object bytes as before.
