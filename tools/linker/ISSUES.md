# SLOW-32 Linker — Issues & Recommendations

This document tracks bugs, architectural limitations, and potential improvements identified during the code review of the SLOW-32 linker (`s32-ld.c`).

> **Note (Jul 2026)**: this file is largely a historical review log. The code
> has moved on — symbol/relocation storage is dynamic (`DARR_PUSH`), lookups
> use hash maps (`s32_hashtable.h`), untrusted-input extent math is 64-bit,
> and relocation range errors now fail the link. Verify against the code
> before acting on any item below.

## Critical Bugs & Safety Issues

### 1. Buffer Overflows in Global Tables (Resolved)
The linker used multiple fixed-size arrays for its core data structures.

- **Status**: Fixed. Symbols, relocations, and related tables are now dynamic
  arrays (`DARR_PUSH`) with hash-map indexes (`s32_hashmap_*`); insertion
  rehashes on growth.

### 2. `strncpy` and `strcpy` Safety (Resolved)
Multiple call sites used `strncpy` or `strcpy` into fixed-size buffers.

- **Status**: Fixed in `e7de1d1`. Introduced `copy_string()` helper that ensures null-termination and replaced all unsafe usage sites.

### 3. Memory Leaks in `load_archive_file`
When an archive is processed, several large buffers are allocated:

- `strings = malloc(hdr.str_size)`
- `symbols = malloc(hdr.nsymbols * ...)`
- `members = malloc(hdr.nmembers * ...)`
- **Problem**: These are not freed in the success path, only in one specific error branch. Every linked library causes a significant leak.
- **Recommendation**: Ensure `free()` is called for all three buffers before the function returns `true`.

### 4. Quadratic Complexity in Symbol/String Lookups (Mostly Resolved)
Symbol/string tables use `s32_hashmap`. Archive member selection used to call
`is_symbol_undefined` with nested O(files² × symbols²) scans.

- **Status (2026-08 Pack C)**: Archive selection now maintains
  `archive_def_map` / `archive_undef_map` as objects load; undef checks are O(1).

### 5. `sym_strtab` Stack Overflow in `write_executable` (Resolved)
`write_executable` allocated `char sym_strtab[STRING_TABLE_SIZE]` (256KB) on the stack.

- **Status**: Fixed. Now heap-allocated with `malloc`/`free`.

---

## Architectural Limitations

### 6. Minimal Alignment Support
The linker assumes 4-byte alignment for most things but does not strictly honor the `align` field of input sections in all layout paths.

- **Problem**: If an object file requests 16-byte alignment for a specific data structure (e.g., SIMD-like structures or page-aligned buffers), the linker might misalign it.
- **Recommendation**: Rigorously use `(current + align - 1) & ~(align - 1)` in `merge_sections` and `layout_sections`.
- **Status (2026-10-29)**: Resolved.  Section merging and both layouts
  (packed and `--no-pack-sections`) round to each section's `align`; a
  `.data` input with `.p2align 4` and another with `.p2align 6` link to
  16- and 64-byte-aligned symbols in both modes (`--print-map`).

### 7. Fixed Stack Base
`DEFAULT_STACK_BASE` is hardcoded at `0x0FFFFFF0`.

- **Problem**: This limits total memory usage and doesn't account for the actually available RAM in the emulator or the MMIO region.
- **Recommendation**: Allow the stack base to be configurable or calculate it based on total memory.

### 8. `PCREL_LO12` Implementation is Incomplete (Resolved)
The code for `S32O_REL_PCREL_LO12` previously used the symbol value directly and lacked pairing logic.

- **Status**: Fixed in `e7de1d1`. Added `find_pcrel_hi_pc()` to find the matching `PCREL_HI20` (AUIPC) address and correctly calculate the 12-bit delta from that address.
- **Removed** (2026-12-13).  The pairing took the first `PCREL_HI20` with the same symbol and addend, so a second pair to one symbol got the first one's distance; `%pcrel_lo(label)`, the RISC-V spelling, matched nothing, and the link printed "Error" and exited 0.  There is no AUIPC, so nothing could use the distance; no compiler wrote either operator.  The assemblers refuse `%pcrel_hi`/`%pcrel_lo`, the linkers refuse types 7 and 8, and both are reserved in `common/s32_formats.h`.

---

## Quality of Life

### 9. Vague Error Reporting
Many errors (like "Relocation offset out of bounds") do not print the filename or section where the error occurred.

- **Recommendation**: Include context (file, section, symbol name) in all error messages.

### 10. `strip_symbols` implementation
The `-s` flag is only partially implemented. It prevents global symbols from being written to the output, but the symbol table logic still spends time processing them.

- **Recommendation**: Optimize the symbol table pass to ignore non-essential symbols earlier when stripping is enabled.

### 11. JAL ±1MB veneers (GitHub issue 74) — resolved

s32-ld can punch 32KB islands at the start and end of .text and fill
them with `lui`/`addi`/`jalr` stubs for out-of-range JAL/CALL relocs.
The assembler leaves a JAL reloc when a same-file offset is past ±1MB
instead of erroring. `tools/linker/test-veneer.sh` covers a 1MB+ `.space`
gap (rc=42) and checks `__heap_start` stays locked to the header
`heap_base` after the prepend island.

Prepend used `v < heap_base` for symbols but `v <= heap_base` for the
header field, so `__heap_start` stayed 32KB low. malloc's arena started
in .data and wiped SQLite's parse tables (`near "TABLE"` with a working
tokenizer). Inclusive slide of that symbol; stage08 SQLite defaults to
short `jal`. `LONGCALLS=-mlong-calls` on `sqlite/build-stage08.sh` is
the instruction-count A/B (24,222 insns / 15% of the clang excess).


Interior islands (2026-10-04): ACAS, 115 COBOL programs linked into one
executable, has more text than a start and an end island reach, and
failed with "no reachable veneer" at about a thousand call sites.  The
linker now also punches an island between input sections whenever
S32_ISLAND_STRIDE (960KB) has passed since the last one -- still never
inside a unit -- inserted highest first so the lower boundaries keep
their coordinates; up to S32_MAX_ISLANDS (32).  A single unit longer
than the stride can still fail, as before.  test-veneer.sh's interior
case (a call from the middle of three units) fails on the old linker
and passes now.

Kit port (GitHub issue 85): the same islands live in
`selfhost/src/tools/s32-ld.c` (stage08's `s32-ld.s32x`).  test-veneer.sh
runs the host cases, then the kit source host-built (no `-r`: the kit
linker has no relocatable output).  A single unit longer than the
stride still needs `-mlong-calls` in both linkers.
