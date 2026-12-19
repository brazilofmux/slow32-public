# Preface {-}

C is a language of functions, pointers and memory: a program is a set
of functions over objects laid out in memory, which it reaches by name
and by address, with nothing between the program and the machine that
the program did not ask for.  SLOW-32 C is C11, the 2011 edition of
the standard, as stage08 cc compiles it: the self-hosted compiler,
which runs on SLOW-32 and was built on SLOW-32, from a Forth kernel up,
by the compilers before it.

This manual describes the language as stage08 cc takes it, its
library, and what its programs do.  It follows the standard clause by
clause, and says what the standard leaves to the implementation and
what this one does.  It is written for someone who knows C; it is not
a tutorial, and it is not a copy of the standard, which it cites by
clause (6.7.9, 7.21.6.1) for the full rules.

## The authority {-}

The authority is the standard's text: ISO/IEC 9899:2011, read from
WG14's N1570, the final draft, whose clause numbers the standard
keeps.  Where the text leaves a choice to the implementation, stage08
cc makes the choice clang makes for SLOW-32: the two compilers share
the types, their sizes and layouts, and the calling convention, so
that an object from one links with an object from the other and a
program prints the same built by either.  A program that breaks a
rule the standard says must be diagnosed is told so as clang's
default settings tell it: an error where clang gives an error, a
warning where it warns.

A difference from the text that this manual does not name is a defect
in stage08 cc or its library.

## How this manual is checked {-}

Every example in this manual marked as a program is compiled by stage08
cc each time the manual is checked (`python3 -I scripts/manual.py check
c`), as `s32kcc` compiles it -- the compiler, assembler and linker
being SLOW-32 programs themselves, run on the emulator -- and must
write exactly the output shown.  With `--engines` each also runs on
every SLOW-32 engine, and must do the same on each; with `--oracle`
each is also compiled by clang, and its program must write the same
output, unless the text says why it does not.

## Conventions {-}

Code, and the names of functions, macros and headers, are written as
code: `printf`, `EOF`, `<stdio.h>`.  A clause of the standard is cited
by its number, 6.5.6 or 7.22.3.4, and a paragraph within it as
6.5.6p8.  What a program writes is shown in a block of its own after
it, and what it reads, when it reads, in a block between the two.
