# The Utilities

Three tools take objects, archives and executables apart:
`slow32dump` prints their headers, sections, symbols and
relocations; `slow32dis` disassembles their code; `s32-ar` makes and
changes archives (chapter 10).  With them goes a way to find where a
program spends its time: the reference interpreter's histogram, the
linker's map, and `s32-hotspots.py`, which puts the two together.  All
of them are in `tools/utilities`, built by `make`.

The examples use two files: `sq.c`, which defines one function, and
`main.c`, which calls it and `printf`.

```c
/* sq.c */
int square(int x) { return x * x; }

/* main.c */
#include <stdio.h>
int square(int x);
int main(void) { printf("%d\n", square(7)); return 0; }
```

## slow32dump

`slow32dump [options] FILE` prints what an object (`.s32o`) or an
executable (`.s32x`) holds, as the formats of chapters 10 and 11 lay
it out:

| Option | |
|---|---|
| `-h` | the file's header |
| `-S` | the section table |
| `-s` | the symbol table |
| `-r` | the relocations (objects) |
| `-x` | each section's contents, in hexadecimal |
| `-a` | all of these |

The object's header:

```
$ slow32dump -h sq.s32o

sq.s32o:     file format s32o-slow32

Object File Header:
  Magic:        0x5333324F (O23S)
  Version:      1
  Endianness:   Little
  Machine:      0x32 (SLOW-32)
  Flags:        0x00000000
  Sections:     1 at offset 0x28
  Symbols:      1 at offset 0x48
  String Table: 14 bytes at offset 0x58
  Checksum:     0x00000000
```

The magic is the bytes `S32O`, which a little-endian word prints
backwards.  `main.s32o`'s symbols include the two it uses and does
not define, marked `UND`, and `.L.str`, its string, local to it:

```
$ slow32dump -s main.s32o
...
Num Value    Size     Type     Bind     Sec  Name
--- -------- -------- -------- -------- ---- -----------------
  0 00000000        0 NOTYPE   GLOBAL      0 main
  1 00000000        0 NOTYPE   LOCAL       1 .L.str
  2 00000000        0 NOTYPE   GLOBAL   UND  square
  3 00000000        0 NOTYPE   GLOBAL   UND  printf
```

An object file numbers its sections from 1, keeping 0 for none;
`slow32dump` prints them from 0, as `-S` lists them, and none as
`UND`.  In an executable the symbols have addresses, `Sec` counts from
0 as well, and `ABS` marks a symbol with no section, such as
`__bss_start` (chapter 11).  And the object's relocations, one for each placeholder the linker will fill
(chapter 10):

```
$ slow32dump -r main.s32o
...
Relocation section for '.text':
Offset   Type     Symbol   Addend   Symbol Name
-------- -------- -------- -------- -----------------
00000010 HI20            1        0 .L.str
00000014 LO12            1        0 .L.str
0000000C JAL             2        0 square
0000001C JAL             3        0 printf
```

## slow32dis

`slow32dis FILE [START [END]]` disassembles the code of an object or
an executable, every instruction from START to END inclusive when they
are given.  Each line has the address, the word and the instruction
as the assembler would take it (chapter 8), with the registers by
their names; a function's name comes before its first instruction.
An object's code starts at 0, and an instruction the linker will
change shows its placeholder, with the relocation on the next line:

```
$ slow32dis main.s32o
...
main:
  0x00000000: ffce8e90  addi      sp, sp, -4
  0x00000004: 01fe803a  stw       sp+0, lr
  0x00000008: 00700190  addi      r3, zero, 7
  0x0000000c: 00000fc0  jal       lr, 0xc
                        JAL square
  0x00000010: 000001a0  lui       r3, 0x0
                        HI20 .L.str
  0x00000014: 00018190  addi      r3, r3, 0
                        LO12 .L.str
  0x00000018: 00008200  add       r4, r1, zero
  0x0000001c: 00000fc0  jal       lr, 0x1c
                        JAL printf
  0x00000020: 00000080  add       r1, zero, zero
  0x00000024: 000e8fb2  ldw       lr, sp+0
  0x00000028: 004e8e90  addi      sp, sp, 4
  0x0000002c: 000f8041  jalr      zero, lr, 0
```

In the executable the same instructions are at their addresses, with
the targets filled in: `jal lr, square`.  `slow32dis prog.s32x 0 0x20`
shows `_start`'s first nine instructions.

## s32-ar

`s32-ar OP ARCHIVE [FILES...]` makes and changes archives:

| Op | |
|---|---|
| `r` | put the files in, replacing members of the same name |
| `c` | the same as `r` |
| `t` | list the members |
| `x` | extract the members named, or all of them |
| `p` | print the members named to standard output |
| `d` | delete the members named |
| `m` | move the members named to the end |

Other letters, such as `s` and `v`, are ignored (`rcs`, `tv`), so
the commands of other systems' `ar` work.  Each change rewrites the
archive with its symbol index (chapter 10), so there is no separate
`ranlib`.  A member keeps its name and size and no date: the listing
shows the time 0 in the local zone, and the same objects make the same
archive, byte for byte.

```
$ s32-ar rcs libsq.s32a sq.s32o
$ s32-ar t libsq.s32a
     112 Dec 31 18:00 1969 sq.s32o
```

## Where the time goes

The reference interpreter counts how many times each instruction ran
(`slow32 -p FILE`, chapter 15), and the linker's `--print-map` writes
`prog.s32x.map`, where each function starts.  `s32-hotspots.py` puts
the two together, a function's instructions charged to its name:

```c
#include <stdio.h>
static __attribute__((noinline)) unsigned mix(unsigned x)
    { return x * 2654435761u ^ (x >> 7); }
__attribute__((noinline)) unsigned slow(unsigned n) {
    unsigned s = 0;
    for (unsigned i = 0; i < n; i++) s += mix(i) % 7;
    return s;
}
int main(void) { printf("%u\n", slow(2000)); return 0; }
```

```
$ s32-ld --print-map ... -o hot.s32x
$ slow32 -q -p hist hot.s32x
$ s32-hotspots.py hot.s32x.map hist
 59.93%       24024  slow
 29.93%       12000  mix
  4.43%        1777  memset
  1.31%         527  vformat
...
```

Given a function's name too, it lists the function's instructions,
each with its count, through `slow32dis`:

```
$ s32-hotspots.py hot.s32x.map hist slow
slow 0x40-0xd4: 24024 of 40088 (59.93%)
         1  0x00000040  addi      sp, sp, -24
         1  0x00000044  stw       sp+0, lr
...
```

The counts are exact: an instruction is counted each time it runs,
not sampled.  `slow32 -t` traces every instruction instead, which can
be cut to a window, the steady state after a program's start-up; the
script's header shows how.

## The kit's tools

The self-hosted kit (`~/s32x`, or `/opt/slow32/kit` in the
`slow32:kit` image) has its own `s32-ar`, `slow32dis` and
`slow32dump`, built by the self-hosted compiler and run on an engine
like any other program:

```
$ slow32-dbt ~/s32x/slow32dump.s32x -s main.s32o
```

They read the same formats and write the same archives; their
options are fewer, and their output is laid out in their own way.
`regression/run-kit-tools-differential.sh` holds them to the same
results on every engine.
