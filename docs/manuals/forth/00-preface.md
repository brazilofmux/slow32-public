# Preface {-}

Forth is a language of words and two stacks: a program is a list of
words, each taking its arguments from a stack and leaving its results
there, and a program grows by defining new words, which are then as
much a part of the language as those it began with.  SLOW-32 Forth is
a Forth 2012 system for SLOW-32: a kernel written in SLOW-32 assembly
language, with the rest of the language defined in Forth on top of it,
and forthc, a compiler that makes a Forth program into a SLOW-32
executable.

This manual describes the language as the kernel takes it and what its
programs do.  It follows the standard word set by word set, and says
what the standard leaves to the implementation and what this one does.
It is written for someone who knows a Forth; it is not a tutorial, and
it is not a copy of the standard, which it cites by section (6.1.0705,
9.3.5) for the full rules.

## The authority {-}

The authority is the standard's text: Forth 2012, the work of the
Forth 200x committee, which carries on from ANS Forth (ANSI X3.215-1994).
Where the text leaves a choice open, this system takes gforth's choice
where gforth makes it the same way on every host, so that a program
prints the same under both; where gforth departs from the text, the
text wins, and this manual says so.

A difference from the text that this manual does not name is a defect
in SLOW-32 Forth.

## How this manual is checked {-}

Every example in this manual marked as a program is run by the kernel
each time the manual is checked (`python3 -I scripts/manual.py check
forth`), and must write exactly the output shown.  With `--engines`
each also runs on every SLOW-32 engine, and must do the same on each;
with `--oracle` each also runs under gforth, and must write the same
output there, unless the text says why it does not.

## Conventions {-}

Words are written in capitals, as the standard writes them; the kernel
finds a name in either case (chapter 3).  A word's stack effect is
written as the standard writes it, `( n1 n2 -- n3 )`, what it takes
before the dashes and what it leaves after, the top of the stack on
the right.  What a program writes is shown in a block of its own after
it.
