# Preface {-}

SLOW-32 xBase is the language of the database programs of the 1980s:
dBASE III PLUS, the program that made it, and CA-Clipper, the compiler
that took its programs further.  A program opens tables, moves from
record to record, asks questions of them and writes reports, and the
language has commands for each of those things beside its expressions
and its loops.

Two programs run it.  `xbase` is an interpreter with a dot prompt, as
dBASE III was, and it runs programs.  `s32xbc` compiles a program to an
executable that runs on any SLOW-32 engine.  Both are in the container
`slow32:xbase`.

The two keep the two dialects of the language.  The interpreter does
what dBASE III PLUS does; a compiled program does what a program
compiled by Clipper does.  The dialects mostly agree, and this manual
says where they do not.

This manual describes the language and what its programs do.  It is
written for someone who already knows dBASE or Clipper, and it is not
a tutorial.

## The authority {-}

No standard describes this language.  The authorities are two programs
and a book:

dBASE III PLUS 1.1
:   It decides what the interpreter does.  Where this manual says what
    a command does under the interpreter, the command was run on dBASE
    III PLUS itself, on an emulated PC.

CA-Clipper 5.2
:   It decides what a compiled program does.  Clipper is no longer to
    be had, and its guides, the *CA-Clipper 5.2 Reference*, decide in
    its place.

The tables and indexes a program writes are dBASE III's, byte for
byte: dBASE III PLUS reads the `.DBF`, `.DBT` and `.NDX` files that
SLOW-32 xBase writes, and SLOW-32 xBase reads its.

A difference from those authorities that this manual does not name is
a defect in SLOW-32 xBase.

## How this manual is checked {-}

Every example in this manual marked as a program is run twice each
time the manual is checked (`python3 -I scripts/manual.py check
xbase`): compiled, and under the interpreter.  Each must write exactly
the output shown.  Where the dialects differ, the example shows each
one's output, and says which is which.  With `--engines` each also
runs on every SLOW-32 engine, and must do the same on each.

An example that reads the keyboard shows what is typed in a block of
its own.  What is typed is not shown again in the output, and the
blank line that a program's first `?` writes is left out.

## Conventions {-}

Commands, functions and other words of the language are in capitals,
as the dBASE III manual writes them; names of tables and variables are
in small letters.  A program may use either case for any of them.

dBASE and Clipper are trademarks of their owners.  SLOW-32 xBase is
not connected with them, and names them only to say what it is
compatible with.
