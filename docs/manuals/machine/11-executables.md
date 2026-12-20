# Executables and Loading

An executable, `.s32x`, is what the linker writes and what a machine
runs: the program's code and data, where each goes in memory, and
where the regions of chapter 2 begin and end.  This chapter describes
the file, how the linker chooses the layout, the names it defines for
a program to find the layout by, and what a machine does with the
file before the first instruction.

## The file

An executable is a 64-byte header, a section table, a string table of
section names and the sections' contents.  Unlike an object file it
has no relocations: every address in it is final.

| Offset | Size | Field | Value |
|---|---|---|---|
| 0x00 | 4 | magic | 0x53333258, the bytes `X23S` |
| 0x04 | 2 | version | 1 |
| 0x06 | 1 | endian | 1, little-endian |
| 0x07 | 1 | machine | 0x32 |
| 0x08 | 4 | entry | the address of the first instruction |
| 0x0C | 4 | nsections | how many sections |
| 0x10 | 4 | sec_offset | where the section table is |
| 0x14 | 4 | str_offset | where the string table is |
| 0x18 | 4 | str_size | its size |
| 0x1C | 4 | flags | 0x0001 W^X, 0x0080 host window |
| 0x20 | 4 | code_limit | the end of the code |
| 0x24 | 4 | rodata_limit | the end of the read-only data |
| 0x28 | 4 | data_limit | the end of the data and the uninitialised data |
| 0x2C | 4 | stack_base | the initial `sp` |
| 0x30 | 4 | mem_size | the size of the address space |
| 0x34 | 4 | heap_base | where the heap begins |
| 0x38 | 4 | stack_end | the lowest address of the stack |
| 0x3C | 4 | mmio_base | where the host window is, with flag 0x0080 |

Every region's end is exclusive, the first address past it.

The flags:

- **0x0001, W^X**, is set in every executable.  A machine protects the
  code and the read-only data whether it is set or not.  Until December
  2026 three engines let an executable without it write its code, and
  qemu did not.
- **0x0080, MMIO**, says that the program uses the host window
  (chapter 12) and that `mmio_base` is where it goes.  A program linked
  without one (`--mmio` not given) can still write with `DEBUG`.

The other bits are reserved and are 0.

Each section has a 28-byte entry:

| Offset | Field | Value |
|---|---|---|
| 0x00 | name | offset of its name in the string table |
| 0x04 | type | as in an object file (chapter 10) |
| 0x08 | vaddr | where it goes in memory |
| 0x0C | offset | where its contents are in the file |
| 0x10 | size | how many bytes the file holds |
| 0x14 | mem_size | how many bytes it takes in memory |
| 0x18 | flags | 1 executable, 2 writable, 4 readable |

A section's `size` and `mem_size` are equal except for `.bss`, whose
`size` is 0.  Two sections take no memory at all (`mem_size` 0):
`.symtab`, the program's symbols in the object file's format, and
`.sym_strtab`, their names.  They are for debuggers, profilers and
`slow32dis`, and `s32-ld -s` leaves them out.  A symbol's section
number counts differently from an object file's: 0 is the
executable's first section, and 0xFFFF marks a symbol with no
section (`__bss_start` and the others the linker defines).

## The layout

The linker puts the regions in this order, each starting where the
one before it ends:

- **Code**, from address 0: the `.text` of every input.  Its end,
  `code_limit`, is rounded up to a multiple of 4 KB.
- **Read-only data**: `.rodata`, then the exception tables
  (`.eh_frame`, `.eh_frame_hdr`, `.gcc_except_table`).  Its end,
  `rodata_limit`, is rounded up to 4 KB.
- **Data**: `.data`, then `.bss`.  `data_limit` is where `.bss` ends,
  not rounded.
- **The heap**, from `heap_base`, `data_limit` rounded up to 4 KB.
- **The host window**, if the program has one, after the heap: 1 MB
  after `heap_base` unless `--heap-size` says otherwise, 64 KB long
  (`--mmio 64K`, the size every program uses).
- **The stack**, at the top of the address space: `stack_base` is
  `mem_size` − 16, and `stack_end` is 1 MB below it unless
  `--stack-size` says otherwise.

The address space is 256 MB unless the parts need more, and then it
is their sum and 64 KB more under the stack, rounded up to 4 KB; `--mem-size` asks for more than the
parts need, and 2 GB is the most the linker gives.  A program without
a host window has no `mmio_base` (it is 0), and its heap may grow
until the stack.  `--heap-size max` puts the window 64 KB under the
stack instead, so the heap may grow over everything between; the
64 KB is left unmapped, so that a stack overflow faults there.

The entry point is `_start` (`s32-ld -e` names another).  crt0 is
linked first, so `_start` is at 0, unless the program calls beyond
1 MB: then the linker puts a veneer island of 32 KB at the start of
the code (chapter 10), and `_start` follows it, at 0x8000.

`slow32dump` prints the header.  For a C program that prints one
line:

```
  Entry Point:  0x00000000
  Flags:        0x00000081 W^X MMIO
  Memory Layout:
    Code limit:   0x00013000
    ROData limit: 0x0001B000
    Data limit:   0x0001C4D8
    Stack base:   0x0FFFFFF0
    Stack end:    0x0FEFFFF0
    Heap base:    0x0001D000
    Memory size:  0x10000000
    MMIO base:    0x0011D000
```

Two other layouts are there for those who ask.  `--no-pack-sections`
gives each region a fixed size, 1 MB unless `--code-size`,
`--rodata-size` and `--data-size` say otherwise, and refuses a program
that does not fit; in the default layout those three options do
nothing.  `--compact` puts the stack 4 KB above the heap instead of
at the top.  Until December 2026 the host linker chose that layout by
itself for a program whose code, read-only data and data each fit in
4 KB, and the kit's linker did not.

## Names the linker defines

A program can find its own layout through names the linker defines
in every executable, each unless the program defines it itself:

| Name | Value |
|---|---|
| `__code_start`, `__code_end` | 0, `code_limit` |
| `__rodata_start`, `__rodata_end` | `code_limit`, `rodata_limit` |
| `__data_start`, `__data_end` | the start and end of `.data` |
| `__bss_start`, `__bss_end` | the start and end of `.bss` |
| `__heap_start`, `__heap_end` | `heap_base`, and `mmio_base` or `stack_end` |
| `__mmio_base`, `__mmio_end` | the host window, or 0 |
| `__stack_base`, `__stack_end` | `stack_base`, `stack_end` |
| `__init_array_start`, `__init_array_end` | around `.init_array` |
| `__eh_frame_start` and the like | around the exception tables (chapter 10) |

The C library uses them: crt0 clears `.bss` by `__bss_start` and
`__bss_end`, `malloc` takes memory from `__heap_start` to `__heap_end`,
and every host-interface call finds the window by `__mmio_base`.
A few other spellings are defined too (`_end`, `etext`, `__stack_top`
and others), for code written for other systems.

This program asks where its pieces are:

```{.c .run}
#include <stdio.h>
#include <stdlib.h>

extern char __code_end[], __rodata_end[], __bss_end[];
extern char __heap_start[], __stack_end[], __stack_base[];

int counter = 1;
static const char greeting[] = "hello";

int main(void)
{
    int local;
    char *block = malloc(16);
    char *here = (char *)&local;

    printf("code before read-only data: %d\n",
           (char *)main < __code_end && greeting >= __code_end);
    printf("read-only data before data: %d\n",
           greeting < __rodata_end && (char *)&counter >= __rodata_end);
    printf("data before the heap: %d\n",
           (char *)&counter < __bss_end && block >= __heap_start);
    printf("the stack at the top: %d\n",
           here >= __stack_end && here < __stack_base);
    printf("stack size: %ld\n", (long)(__stack_base - __stack_end));
    return 0;
}
```
```{.output}
code before read-only data: 1
read-only data before data: 1
data before the heap: 1
the stack at the top: 1
stack size: 1048576
```

## Loading

A machine runs an executable in this order:

1. It reads the header and refuses the file if the magic number, the
   version or the machine is wrong, if `mem_size` is over 2 GB or more
   than the machine supports, or if the entry point is not in the code.
   (What a `mem_size` under 256 MB or not a multiple of 4 KB would mean
   is Unspecified; the linker never writes one.)
2. It makes the address space and maps the regions of chapter 2, all
   zeros.
3. It copies each section with a `mem_size` into memory at its
   `vaddr`: `size` bytes from the file, the rest left zero.  This is
   what makes `.bss` zero.
4. It protects the code and read-only data against writing, and lets
   instructions be fetched only from the code.
5. It sets every register to 0, `sp` to `stack_base` and `pc` to the
   entry point.  Nothing else is passed in registers.
6. If the program has a host window, it maps it at `mmio_base` and
   gives the host the program's arguments and environment, which the
   program asks for through the window (chapter 12).

A machine that refuses a file writes one line on its standard error
saying why, runs nothing, and exits with status 1:

```
$ slow32 notes.txt
Header error: Invalid magic: 0x65746F6E (expected 0x53333258)
```

A machine may refuse a program larger than it supports.  The
reference interpreter, slow32-fast and the DBT refuse a code region
over 64 MB, and say so; qemu does not.

## Before main

crt0's `_start` is the first instruction of a program built with the
C library.  It

1. moves `sp` down 16 bytes, so that `main`'s frame is not at the very
   top;
2. clears `.bss` from `__bss_start` to `__bss_end`, which the loader
   has already done but a program cannot know;
3. sets `fp` to 0, so a debugger walking the frames knows where they
   end;
4. calls `__slow32_start`, in the C library.

`__slow32_start` calls the functions in `.init_array` in order,
asks the host for the arguments (with no host window there are none,
and `argc` is 0), calls `main(argc, argv)`, runs C++'s static
destructors, and calls `exit` with what `main` returned.  `exit` runs
the `atexit` functions, flushes and closes the C library's files, and
stops the machine with that status (chapter 7).  If `__slow32_start`
ever returned, crt0 would `HALT`.

A program written in assembly language may skip all of it: one that
defines `_start` and is linked alone, as the examples of chapter 1
are, starts at its own first instruction, with every register 0 but
`sp`, and stops with `HALT`, its exit status in `r1`.
