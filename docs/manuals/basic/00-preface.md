# Preface {-}

SLOW BASIC is the BASIC of SLOW-32.  Its language is that of
Microsoft's QBasic 1.1, the interpreter that came with MS-DOS 5 and 6,
which is QuickBASIC 4.5's language without its compiler.  To it SLOW
BASIC adds the older habits of GW-BASIC, whose programs are lines with
numbers, and a few functions of its own.

Three programs run it: an interpreter, `sbasic`, and two compilers,
`s32bc` and `s32sbc`, which make executables that run on any SLOW-32
engine.  All three are in the container `slow32:basic`.  What a program
prints does not depend on which of them it is given to.

This manual describes the language and what its programs do.  It is
written for someone who already knows a BASIC of the DOS years, and it
is not a tutorial.

## The authority {-}

No standard describes this language.  The authority is a program:

QBasic 1.1
:   It decides everything it has.  Where this manual says what a
    statement does, the statement was run on QBasic itself, on an
    emulated PC, and not taken from its documentation.

GW-BASIC
:   It decides what a program of numbered lines may do that QBasic
    refuses, which is little.

A difference from QBasic that this manual does not name is a defect in
SLOW BASIC.

ECMA-55, *Minimal BASIC*, is the standard for a much smaller language.
Its programs run here as far as they run on QBasic.

## How this manual is checked {-}

Every example in this manual marked as a program is run three times
each time the manual is checked (`python3 -I scripts/manual.py check
basic`): compiled by each compiler and under the interpreter.  Each
must write exactly the output shown.  With `--engines` each also runs
on every SLOW-32 engine, and must do the same on each.  An example that
QBasic would refuse to load is checked to be refused by `s32bc`, and
runs under the other two.

## Conventions {-}

Words of the language are in capitals, as QBasic's editor writes them.
A program may use either case, for those words and for names.
