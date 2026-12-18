# Preface {-}

ISLISP is the Lisp of the international standard, ISO/IEC 13816: a
small language, as Lisps go, with the object system, the condition
system and the integers of any size that the larger ones have, and
little else.  SLOW-32 ISLISP is an interpreter for it, `islisp`, a
program that runs on any SLOW-32 engine.

This manual describes the language as `islisp` takes it and what its
programs do.  It follows the standard chapter by chapter, and says
what the standard leaves to the implementation and what this one
does.  It is written for someone who knows a Lisp; it is not a
tutorial, and it is not a copy of the standard, which it cites by
section (§12.7, §29.3) for the full rules.

## The authority {-}

The authority is the standard's text.  Its working draft 23.0 of
2007, the public-domain text from which ISO/IEC 13816:2007 was made,
is the edition cited here.  Where the text leaves a choice open, this
processor takes the choice of Easy-ISLisp, an ISLISP of long standing
by Kenichi Sasagawa, so that a program prints the same under both;
where Easy-ISLisp departs from the text, the text wins, and this
manual says so.

A difference from the text that this manual does not name is a defect
in SLOW-32 ISLISP.

## How this manual is checked {-}

Every example in this manual marked as a program is run by `islisp`
each time the manual is checked (`python3 -I scripts/manual.py check
islisp`), and must write exactly the output shown.  With `--engines`
each also runs on every SLOW-32 engine, and must do the same on each;
with `--oracle` each also runs under Easy-ISLisp, and must write the
same output there, unless the text says why it does not.

## Conventions {-}

Names of the language are in small letters, as the standard writes
them; `islisp` reads them in either case, and prints a symbol's name
in capitals (chapter 3).  What a program writes is shown in a block of
its own after it.
