# Introduction

This chapter covers what s32-cobc is, which language it compiles
under each switch, what it leaves out on purpose, and how SLOW-32 shows
through in a program's data.  The later chapters describe the language
whole.

## The compiler and its run time

s32-cobc is a host program.  It reads one COBOL source file and
writes one SLOW-32 assembly file.  The rest is the SLOW-32 toolchain
(*SLOW-32 Principles of Operation*, chapters 8 and 10): the assembler
makes an object of the assembly, and the linker joins the objects to
libcob, COBOL's run time, and to the C library.  `cobol/compile.sh` in
the tree and `s32cob` in the container do all of it in one command
(chapter 2).

```
prog.cbl --s32-cobc--> prog.s --slow32asm--> prog.s32o
prog.s32o + libcob + libm + libc --s32-ld--> prog.s32x
```

The executable runs on any SLOW-32 engine, and on every one it does
the same thing.  What it reads and writes on the host (files, the
terminal, the command line, the environment) it reaches through the
host interface, which the engine serves.

Here is a whole program, compiled and run:

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. HELLO.
       PROCEDURE DIVISION.
           DISPLAY 'HELLO, WORLD'.
           STOP RUN.
```

```{.output}
HELLO, WORLD
```

libcob is written in C and compiled for SLOW-32: file handling, the
decimal arithmetic, the intrinsic functions, the screen, the Report
Writer's run time, exceptions and record locks.  It can be built by
either C compiler the project has, clang or the self-hosted stage08
cc, so a machine without LLVM still has it.

## One compiler, four editions

The switch `-std` says which edition a program is compiled to.  Each
edition takes the one before it, with its own additions:

| Switch | Takes | Refuses |
|---|---|---|
| `-std=85` | COBOL 85, the 1989 intrinsic functions, and the extensions this chapter lists | what is newer, naming the edition that has it |
| `-std=2002` | the above, and COBOL 2002 | what is newer, and what 2002 deleted |
| `-std=2014` | the above, and COBOL 2014 | likewise |
| `-std=2023` | the above, and COBOL 2023 | what 2023 removed from 2014 |

`-std=85` is the default.  A construct from a later edition is
refused under an earlier one, and the message names the switch that
takes it.  The exceptions are of two kinds.  A few that older programs
came to use before their edition was out, such as `FUNCTION TRIM` and
names longer than 30 characters, are taken under `-std=85`, and
`-warn-extensions` names each (appendix C).  And a few of COBOL 2023's
were implemented before `-std=2023` existed and are taken from
`-std=2002`: the exception-checking `PERFORM`, `PERFORM UNTIL EXIT`,
the `B-SHIFT` operators, `EC-I-O-WARNING` and the `>>DISPLAY`
directive.

```{.cobol .refuse expect="is COBOL 2002; compile with -std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COUNTER.
       DATA DIVISION.
       LOCAL-STORAGE SECTION.
       01  N               PIC 9(4) VALUE 7.
       PROCEDURE DIVISION.
           DISPLAY N.
           STOP RUN.
```

The same program compiles under `-std=2002`:

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COUNTER.
       DATA DIVISION.
       LOCAL-STORAGE SECTION.
       01  N               PIC 9(4) VALUE 7.
       PROCEDURE DIVISION.
           DISPLAY N.
           STOP RUN.
```

```{.output}
0007
```

Under `-std=85` a few extensions are taken as well, because the
programs s32-cobc was built for need them and they change the meaning
of nothing standard:

- free-form source, `-free` (chapter 2);
- the SCREEN SECTION and positioned `ACCEPT` and `DISPLAY`
  (chapter 13);
- `USAGE POINTER`, and `CALL` by the C calling convention, so that
  COBOL, C and Fortran link with no glue (chapter 14);
- RM/COBOL's forms, such as the device word in `ASSIGN` and `STOP
  RUN` with a value (appendix C).

`-warn-extensions` names each extension where a program uses it.

A program of the COBOL 74 era mostly compiles as COBOL 85: the 1985
text kept the old constructs as obsolete elements (`ALTER`, the
comment-entries such as `AUTHOR.`, `STOP literal`), and s32-cobc
implements them.  Two constructs mean something different in COBOL
85 than they did in COBOL 74: the order in which `PERFORM VARYING
... AFTER` resets its counters, and the size of a receiving group that
holds an item with `OCCURS DEPENDING ON`.  s32-cobc gives them their
1985 meaning.  `-warn-74` warns at each, and at each obsolete element,
so a COBOL 74 program says where it needs to be looked at.

## What the 1985 modules come to

COBOL 85 is a Nucleus and eleven modules, each with levels.  Under
`-std=85`, s32-cobc implements:

| Module | Level |
|---|---|
| Nucleus, Table Handling, Sequential I-O | 2, the highest |
| Relative I-O, Indexed I-O | 2 |
| Inter-Program Communication, Sort-Merge, Source Text Manipulation | 2 |
| Report Writer | 1, its only level |
| Intrinsic Functions (the 1989 amendment) | 1, its only level |
| Segmentation | none: segment-numbers are refused |
| Communication | none: refused |
| Debug | debugging lines only (below) |

The 1985 text made Segmentation, Communication and Debug obsolete, and
COBOL 2014 deleted the last two.  A debugging line, one with `D` in
column 7, is a comment unless `WITH DEBUGGING MODE` is written in the
`SOURCE-COMPUTER` paragraph, and then it is compiled; `USE FOR
DEBUGGING` is refused.

## What is left out, and why

Some of the standard is not implemented, on purpose.  Each is
refused, with a message that names it:

- **object orientation**: classes, objects, methods and interfaces,
  `INVOKE`, and the exception objects they raise.  Deferred: COBOL's
  object model is a language of its own, and no program in reach of
  this compiler uses it.
- **`VALIDATE`**, with its clauses.  Optional since 2014 and obsolete
  in 2023, which says no implementation built it.
- **the Communication module** (`ENTER`, the 1985 `SEND` and
  `RECEIVE`, the CD) and **the Debug module's** `USE FOR DEBUGGING`:
  removed by 2014.
- **`FORMAT` and `SELECT WHEN`** for files of mixed record formats,
  **commit and rollback**, and **asynchronous messaging**.  Deferred.
- **IBM's hexadecimal floating point.**  `COMP-1` and `COMP-2` are
  IEEE here, as Micro Focus has them (below).

Under `-std=2023`, the edition that made it obsolete:

```{.cobol .body .refuse opts="-std=2023" expect="VALIDATE is not implemented"}
       PROCEDURE DIVISION.
           VALIDATE X.
           STOP RUN.
```

JSON and XML (`JSON GENERATE`, `XML PARSE` and the rest) are IBM's,
not the standard's, and s32-cobc does not have them.

## The machine underneath

SLOW-32 is a 32-bit machine, little-endian, with IEEE binary floating
point, and its characters are bytes.  COBOL leaves much of the
representation of data to the implementor, and where s32-cobc had a
choice it took the one that lets data cross from other systems:

- **Characters.**  Alphanumeric data is bytes, in the order of their
  values: `HIGH-VALUE` is the byte `0xFF`.  Text in it is UTF-8 by
  convention, and source files are UTF-8.  National data, `PIC N`, is
  UTF-16 in big-endian order.  There is no EBCDIC in the machine, but
  a program may collate in EBCDIC's order, or read and write EBCDIC
  files, by naming the alphabet (chapter 3).
- **Binary.**  `BINARY` and `COMP` items are big-endian, as COBOL's
  data is on the systems most of it came from;
  `-fbinary-byteorder=native` makes them little-endian.
- **Decimal.**  A packed-decimal item's sign is IBM's: `C` for plus,
  `D` for minus, `F` for none.  A zoned `DISPLAY` item's sign is
  carried in its last digit, overpunched as ASCII systems do it.
- **Floating point.**  `FLOAT-SHORT` and `FLOAT-LONG` (2002), and
  `FLOAT-BINARY-32` and `-64` (2014), are the machine's IEEE single and
  double; `FLOAT-EXTENDED` is the double again.  `FLOAT-BINARY-128`
  and the decimal floating-point usages, `FLOAT-DECIMAL-16` and `-34`,
  are done in software.  `COMP-2` is an IEEE double.  `COMP-1` with a
  `PICTURE` is RM/COBOL's binary integer, and without one Micro
  Focus's IEEE single; `-fcomp1=` picks either for every `COMP-1`.

Here the bytes of a few items are shown as numbers: minus 12, unsigned
12 and plus 12 packed; minus 12 and plus 12 zoned; and 258 in binary.

```{.cobol .body .run}
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  W.
           05  P1          PIC S9(3) COMP-3 VALUE -12.
           05  P2          PIC 9(3) COMP-3 VALUE 12.
           05  P3          PIC S9(3) COMP-3 VALUE 12.
           05  Z1          PIC S9(3) VALUE -12.
           05  Z2          PIC S9(3) VALUE 12.
           05  B1          PIC 9(4) COMP VALUE 258.
       01  WX REDEFINES W  PIC X(14).
       01  I               PIC 99.
       01  V               PIC 999.
       PROCEDURE DIVISION.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 14
               COMPUTE V = FUNCTION ORD(WX(I:1)) - 1
               IF I < 14
                   DISPLAY V ' ' WITH NO ADVANCING
               ELSE
                   DISPLAY V
               END-IF
           END-PERFORM.
           STOP RUN.
```

```{.output}
001 045 001 047 001 044 048 049 114 048 049 050 001 002
```

`045` is `0x2D`, a `D` sign; `047` and `044` are `F` and `C`.  The
zoned minus 12 ends in `r`, 114, which is the digit 2 overpunched
negative.  The binary 258 is `01 02`, high byte first.

Chapter 4 gives each usage in full.

## How the chapters go

Chapter 2 is about compiling and running a program: the commands, the
options, the two source formats, `COPY`, and the compiler directives.
Chapters 3 to 8 cover the language that every program uses: the
divisions, data, the procedure division, characters, tables and the
intrinsic functions.  Chapters 9 to 13 are about input and output:
files of each organization, sorting, reports and screens.  Chapters 14
to 17 cover programs that call others, exceptions, embedded SQL and
locales, and chapter 18 the run time.  The appendices list the limits,
the reserved words and the dialects.
