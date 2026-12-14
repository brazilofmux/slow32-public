# Objects, Archives and the Linker

An assembler writes one object file, `.s32o`, for each source file.
The archiver, `s32-ar`, collects object files into a library, `.s32a`.
The linker, `s32-ld`, reads object files and libraries and writes an
executable, `.s32x`, the file the machine loads (chapter 11).

The linker, like the assembler, comes twice: `s32-ld` in
`tools/linker` runs on the host, and `s32-ld.s32x`, the kit's, runs on
SLOW-32.  Given the same inputs they write executables that load the
same bytes and behave the same (`regression/run-ld-differential.sh`).
The host one has more options; the last section lists them.

```
s32-ld -o prog.s32x crt0.s32o prog.s32o \
    libm.s32a libc_mmio.s32a libs32.s32a
```

All three files are little-endian throughout, and every offset in them
is a byte offset from the start of the file.

## The object file

An object file begins with a 40-byte header:

| Offset | Size | Field | Value |
|---|---|---|---|
| 0x00 | 4 | magic | 0x5333324F, the bytes `O23S` |
| 0x04 | 2 | version | 1 |
| 0x06 | 1 | endian | 1, little-endian |
| 0x07 | 1 | machine | 0x32 |
| 0x08 | 4 | flags | 0 |
| 0x0C | 4 | nsections | how many sections |
| 0x10 | 4 | sec_offset | where the section table is |
| 0x14 | 4 | nsymbols | how many symbols |
| 0x18 | 4 | sym_offset | where the symbol table is |
| 0x1C | 4 | str_offset | where the string table is |
| 0x20 | 4 | str_size | its size |
| 0x24 | 4 | checksum | 0 |

The string table holds every name in the file, each ended by a zero
byte; a name is given as its offset into the table, and offset 0 is
the empty name.  The tables and the section contents may be anywhere
in the file.  The assemblers write them in the order header, section
table, symbols, relocations, strings, contents.

Each section has a 32-byte entry in the section table:

| Offset | Field | Value |
|---|---|---|
| 0x00 | name | offset of its name in the string table |
| 0x04 | type | 1 code, 2 data, 3 bss, 4 read-only data, and the others below |
| 0x08 | flags | 1 executable, 2 writable, 4 readable, 8 allocated |
| 0x0C | size | its size in bytes |
| 0x10 | offset | where its contents are; none for bss |
| 0x14 | align | its alignment, a power of 2 |
| 0x18 | nrelocs | how many relocations apply to it |
| 0x1C | reloc_offset | where they are |

Each symbol has a 16-byte entry in the symbol table:

| Offset | Size | Field | Value |
|---|---|---|---|
| 0x00 | 4 | name | offset of its name in the string table |
| 0x04 | 4 | value | its offset in its section |
| 0x08 | 2 | section | its section, counted from 1; 0 if not defined here |
| 0x0A | 1 | type | 0 none, 1 function, 2 object, 3 section; 0x10 hidden |
| 0x0B | 1 | binding | 0 local, 1 global, 2 weak, 3 common |
| 0x0C | 4 | size | its size in bytes, when known |

and each relocation a 16-byte entry:

| Offset | Size | Field | Value |
|---|---|---|---|
| 0x00 | 4 | offset | where it applies, an offset in the section |
| 0x04 | 4 | symbol | the symbol, counted from 0 in the symbol table |
| 0x08 | 4 | type | below |
| 0x0C | 4 | addend | a signed number added to the symbol's address |

## Sections

The four kinds of section correspond to the four regions of a
program's memory (chapter 11):

| Type | Name | Holds | Flags |
|---|---|---|---|
| 1 | `.text` | code | executable, readable |
| 4 | `.rodata` | constants | readable |
| 2 | `.data` | data that may be written | writable, readable |
| 3 | `.bss` | data that starts as zeros | writable, readable |

A compiler may put each function or object in a section of its own,
`.text.main` or `.rodata.str1.1`, and the linker gathers each into the
section its name begins with: `.text.`, `.rodata.`, `.data.`, `.bss.`.

A few other sections have a part to play:

- `.init_array` holds the addresses of functions to run before `main`
  (C++'s static constructors).  The linker defines
  `__init_array_start` and `__init_array_end` around it, and the C
  library's start-up code calls each function in it in turn.
- `.eh_frame` (type 0x30) holds the unwinding tables that clang writes
  for C++ exceptions, and `.gcc_except_table` (type 0x32) the tables a
  function's handlers are found by.  The linker builds `.eh_frame_hdr`
  (type 0x31), a sorted index into `.eh_frame`, itself, and defines
  `__eh_frame_start`, `__eh_frame_end`, `__eh_frame_hdr_start` and
  `__eh_frame_hdr_end`.  All three go with the read-only data.

The types 0x10, 0x11 and 0x20 to 0x22 are named in
`common/s32_formats.h` but no tool writes them.

## Symbols

A symbol names an address: a label, or a name that `.comm` declares.
Its binding says who may see it.

- A **local** symbol is the object file's own.  Another file's symbol
  of the same name is a different symbol.  The assemblers list a
  label as a local symbol unless its name begins with `.L`, and the
  linker keeps a local symbol in the executable's symbol table, so a
  profile or a disassembly can name a static function.
- A **global** symbol, one that `.globl` exports, is one symbol for
  every file in the link.  Exactly one file may define it.
- A **weak** symbol, one that `.weak` names, is global too, but it
  gives way.  A global definition takes the place of a weak one, two
  weak definitions are no error (the one linked last stands; ELF
  linkers keep the first), and a weak reference that nothing defines
  is 0 rather than an error.
- A **common** symbol is space that `.comm name, size, align` asks for
  without defining it, as C's tentative definitions and Fortran's
  common blocks do: its section is 0, its value is its alignment.
  Every common symbol of one name gets one place in `.bss`, as large and
  as aligned as the largest of them asks, unless some file defines the
  name; then that definition stands.

A symbol whose section is 0 and whose binding is global or weak is a
reference: this file uses the name and some other file must define it.

The hidden flag (0x10 in the type, `.hidden` in assembly language)
matters only to a partial link (the last section).  An executable's
symbol table never has it.

## Relocations

An assembler does not know where its sections will be in memory, so
wherever an instruction or a word holds an address it writes 0 and a
relocation, and the linker writes the address there once it has put
each section in place.  For each relocation, let S be the address of
its symbol, A its addend and P the address of the word it applies to.
Then:

| Type | Name | Written at P | Written by |
|---|---|---|---|
| 1 | `32` | the word S + A | `.word sym` |
| 2 | `HI20` | the U-type immediate, bits 31–12: (S + A + 0x800) >> 12 | `lui rd, %hi(sym)` |
| 3 | `LO12` | the I- or S-type immediate: the low 12 bits of S + A | `%lo(sym)` |
| 4 | `BRANCH` | the B-type immediate: S + A − (P + 4) | a branch to a label in another section or file |
| 5 | `JAL` | the J-type immediate: S + A − P | `jal rd, sym` |
| 6 | `CALL` | the same as `JAL` | no tool now; the linkers take it |

The fields are those of chapter 3.  `HI20` adds 0x800 because the
instruction after the `lui` adds the low 12 bits as a signed number:
to reach 0x12345F00 it adds −0x100, so the `lui` must give
0x12346000.  `LO12` writes the I-type field, bits 31–20, for every
instruction but a store, and the S-type fields, bits 31–25 and 11–7,
for `stb`, `sth` and `stw`.

The linker refuses a relocation it cannot satisfy, and writes no
executable: a branch more than 4 KB away, an odd distance for a
branch or a `jal`, or a `LO12` whose value is outside −2048 to 2047
with no `HI20` to the same symbol in the same section of the same
file.  A `jal` more
than 1 MB away is not refused; the next section but one describes what
the linker does instead.

Types 7 and 8 are reserved.  They were RISC-V's PC-relative pair,
`%pcrel_hi` and `%pcrel_lo`, which serve AUIPC there; SLOW-32 has no
AUIPC, nothing wrote them, and since December 2026 the assemblers
refuse the operators and the linkers the types.

```{.asm .refuse expect="no AUIPC"}
        lui     r3, %pcrel_hi(table)
```

## Archives

An archive is a set of object files, its *members*, with an index of
the global names they define.  It begins with a 32-byte header:

| Offset | Size | Field | Value |
|---|---|---|---|
| 0x00 | 4 | magic | 0x53333241, the bytes `A23S` |
| 0x04 | 2 | version | 1 |
| 0x06 | 1 | endian | 1 |
| 0x07 | 1 | reserved | 0 |
| 0x08 | 4 | nmembers | how many members |
| 0x0C | 4 | mem_offset | where the member table is |
| 0x10 | 4 | nsymbols | how many names in the index |
| 0x14 | 4 | sym_offset | where the index is |
| 0x18 | 4 | str_offset | where the string table is |
| 0x1C | 4 | str_size | its size |

Each index entry is 8 bytes, a name's offset in the string table and
the number of the member that defines it, counted from 0.  Each member
entry is 24 bytes: its name's offset, the offset and size of its
object file, which is held whole, then a modification time, a user
and a group, which the linker ignores.

`s32-ar` makes and changes archives:

```
s32-ar rcs libutil.s32a a.s32o b.s32o     # make or update
s32-ar t libutil.s32a                     # list the members
s32-ar x libutil.s32a a.s32o              # extract one
s32-ar d libutil.s32a b.s32o              # delete one
```

It indexes every global and weak definition, and no common symbol,
which defines nothing.

## Linking

The linker reads its inputs in the order they are named.

An object file is always linked, whole.  From an archive the linker
takes only the members a program needs: a member is linked when it
defines a name that some object file already linked refers to, by a
global or a weak reference, and that nothing has defined yet.  A
member taken in may refer to names in turn, and the linker goes
through the archive's index again until a pass takes nothing new.  It
does not go back to an archive it has finished, so a library comes
after the files that use it: `libm.s32a` before `libc_mmio.s32a`,
whose `errno` the math library sets, and the C library before
`libs32.s32a`, whose helpers it calls.

A weak reference takes a member in just as a global one does.  This
differs from ELF linkers, which leave a weak reference that only an
archive would satisfy undefined.

When every input has been read the linker resolves the names:

- a global name defined twice is an error;
- a global reference that nothing defines is an error;
- a weak reference that nothing defines is 0, the test below.

Then it lays out the sections.  Each output section is the input
sections of its kind, in the order of the inputs, each one placed at
the next multiple of its alignment; the regions they go in, and where
those are, are the next chapter's.  Last it applies the relocations,
writes the executable and, with `--print-map`, `prog.s32x.map`, a list of
where each section and symbol went.

A weak reference lets a program use a function only if something else
linked it in.  `trace_hook` here is defined nowhere, so its address is
0 and the program says so:

```{.asm .run}
        .text
        .globl  main
        .weak   trace_hook
main:   addi    sp, sp, -4
        stw     sp, r31, 0
        lui     r3, %hi(trace_hook)
        addi    r3, r3, %lo(trace_hook)
        beq     r3, r0, none
        jalr    r31, r3, 0          # call it: it is linked in
        jal     r0, done
none:   lui     r3, %hi(msg)
        addi    r3, r3, %lo(msg)
        jal     r31, puts
done:   addi    r1, r0, 0
        ldw     r31, sp, 0
        addi    sp, sp, 4
        jalr    r0, r31, 0
        .rodata
msg:    .asciz  "no trace hook"
```
```{.output}
no trace hook
```

### Calls beyond a megabyte

A `jal` reaches 1 MB either way (chapter 5).  When some call in a
program is farther than that, the linker sets aside 32 KB *islands*
in the code: one at its start, one at its end and one between input
sections about every 960 KB, never inside one.  For each call out of
reach it writes in an island within reach a *veneer*, three
instructions that reach anywhere,

```asm
        lui     r1, %hi(target)
        addi    r1, r1, %lo(target)
        jalr    r0, r1, 0
```

and points the `jal` at it.  The `jal` has already put its return
address in its own `rd`, so the callee returns to the caller as if
called directly.  The veneer uses `r1`, or `r2` when the `jal` writes
`r1`; both are changed by any call (chapter 9).  Calls to one target
share a veneer while it is within reach, and the linker says on its
standard error how many veneers it wrote.

A program whose code is under 1 MB has no islands and no veneers.  An
input section larger than about 960 KB can still have a call out of
reach of every island, and that is an error.

## Partial links

`s32-ld -r` writes an object file instead of an executable: the
inputs joined into one, with their sections merged, their symbols in
one table, and their relocations kept for the final link.  Archive
members are taken in as for a final link.

Two options go with `-r`.  `--localize-hidden` makes every hidden
definition local in the object it writes, so that a library made of
several files can keep names to itself that its files share, as a
shared library's hidden symbols stay inside it.  `--redefine-sym
OLD=NEW` renames a global symbol, definition and references both, and
may be given more than once.

## The two linkers

The kit's linker takes the options a link needs:

| Option | |
|---|---|
| `-o FILE` | the output |
| `-r`, `--relocatable` | a partial link |
| `--mmio SIZE` | a host-interface window (chapter 12) |
| `--code-size`, `--stack-size`, `--heap-size`, `--mem-size` | the sizes of chapter 11 |
| `--pack-sections`, `--no-pack-sections` | the layout of chapter 11 |

The host's takes those and also `-e SYMBOL` (the entry point, `_start`
unless it says otherwise), `-L DIR` and `-l NAME` (a library
`libNAME.s32a` searched for in the `-L` directories), `-s` (no symbol
table in the executable), `-v`, `--print-map`, `--rodata-size`,
`--data-size`, `--compact`,
`--localize-hidden` and `--redefine-sym`.  Sizes take a `K` or `M`.
