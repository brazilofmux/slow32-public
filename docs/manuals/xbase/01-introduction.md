# Introduction

## The language

xBase is the language dBASE II introduced in 1981 and dBASE III PLUS
made the common tongue of the PC database.  A program in it is a list
of commands, one a line, and most of them do something to a table: a
`.DBF` file of fixed-length records, each a row of named fields.  The
language opens tables, moves through their records, changes them,
indexes them, and writes what it finds to the screen, the printer or
another file.  Beside the commands it has memory variables,
expressions, loops and procedures, as other languages do.

Clipper began in 1985 as a compiler for dBASE III programs, and by
CA-Clipper 5 had become a language of its own: local and static
variables, arrays as values, code blocks, a preprocessor and a library
of objects for screen input and browsing.  It kept nearly every dBASE
III command, so that the programs could still be compiled.

SLOW-32 xBase is both: the language of dBASE III PLUS, and as much of
Clipper 5.2's as the programs we have found use.

## A first program

```{.xbase .run}
* A table of people, made, filled and asked about
LOCAL aStru := {{"NAME", "C", 10, 0}, {"BORN", "N", 4, 0}}
DBCREATE("people", aStru)
USE people
APPEND BLANK
REPLACE name WITH "Ada", born WITH 1815
APPEND BLANK
REPLACE name WITH "Grace", born WITH 1906
APPEND BLANK
REPLACE name WITH "Edsger", born WITH 1930
GO TOP
DO WHILE .NOT. EOF()
   ? name, born, 2000 - born
   SKIP
ENDDO
COUNT FOR born > 1900 TO n
? n, "born after 1900"
USE
```

```{.output .interp}
Ada        1815   185
Grace      1906    94
Edsger     1930    70
         2 born after 1900
```

```{.output .compiled}
Ada        1815        185
Grace      1906         94
Edsger     1930         70
         2 born after 1900
```

`DBCREATE()` makes a table from an array that gives each field its
name, type, width and decimals.  `USE` opens it, `APPEND BLANK` adds
an empty record and `REPLACE` fills its fields.  `GO TOP` goes back to
the first record, and the loop shows each record and moves to the next
with `SKIP`, until `EOF()` says there are no more.  `COUNT` counts the
records for which its condition holds.

The two outputs differ in the widths of the numbers alone, which is
the most common difference between the dialects (the next section).

## Two programs, two dialects

`xbase`
:   The interpreter.  It starts at the dot prompt, where a command
    typed is run at once, and `DO name` runs the program `name.prg`.
    It does what dBASE III PLUS 1.1 does, and has most of Clipper's
    additions besides: `LOCAL` and `STATIC`, arrays, code blocks, the
    Clipper functions.

`s32xbc`
:   The compiler.  `s32xbc prog.prg` makes `prog.s32x`, a program for
    any SLOW-32 engine.  A compiled program does what the program
    compiled by Clipper 5.2 does.

Chapter 2 says how each is run.  Most programs print the same under
both.  Where they do not, the reason is one of these:

- **Numbers.**  dBASE III shows a number at a width that depends on
  how it was made: a field at its own width, a sum at the width of its
  wider operand and one more, a quotient wider still (chapter 5 has
  the rules).  Clipper shows most numbers in ten columns, and its
  quotients and products with their decimals after that.
- **Errors.**  dBASE III shows the line in error, marks the place
  and asks whether to cancel, ignore or suspend; the answer is read
  from the keyboard.  A compiled program reports the error as Clipper
  does, and stops (chapter 15).
- **Talk.**  dBASE III reports what many commands did ("3 records
  copied") unless `SET TALK OFF`.  Clipper has no `SET TALK`, and a
  compiled program accepts the command and never talks.
- **Commands Clipper changed.**  `LIST` with no expressions lists each
  record's fields under dBASE III and only its number under Clipper,
  whose `LIST` lists the expressions it is given.  Each such command is
  described where it belongs.

A program that should print the same under both can show numbers with
`STR()` or `TRANSFORM()`, which fix their widths.

## What SLOW-32 changes

A program is run as dBASE III would run it on a PC, with these
differences, each described in its chapter:

- **Files.**  The tables, memo files and indexes are dBASE III's
  formats, and dBASE III PLUS reads those SLOW-32 xBase writes.  A file
  is named as DOS names it, in capitals: `USE people` opens
  `PEOPLE.DBF`.  A name may have a directory, `data/people`, but no
  drive letter.
- **The screen.**  With a terminal, the screen is a full screen of 25
  lines of 80 columns, as on a PC.  Without one -- output to a file or
  a pipe -- what a program writes with `?` is a stream of lines, and
  what it reads comes from its input, a line at a time.
- **The printer** is a file: `PRN.TXT`, or the file named by
  `SET PRINTER TO` (chapter 14).
- **The operating system** is not DOS.  `RUN` and `!` run nothing,
  and the PC's memory, ports and interrupts are not there.

## How it is held to the authorities

The interpreter's tests are run on every change, and a program whose
behaviour was in question has been run on dBASE III PLUS 1.1 itself to
decide it.  `ndxfuzz.py` writes random programs of appends and key
changes on indexed tables, runs them under dBASE III PLUS and under
the interpreter, and requires the same index files byte for byte.
`foxrun.py` does the same with FoxPro 2.6, a third opinion where dBASE
III is silent.

Every program in the compiler's tests is also run by the interpreter
with Clipper's display, and the two must print the same bytes.  The
compiler writes C, and two C compilers compile it in the gates: clang,
and the self-hosted stage08 cc.
