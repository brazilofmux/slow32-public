# Preface {-}

pli is a PL/I compiler for SLOW-32.  It runs on the host, on Linux and
macOS, and writes SLOW-32 assembly, which is assembled and linked with
libpli, its run-time library, into an executable that runs on any
SLOW-32 engine.  In the container `slow32:pli` the whole of that is
one command, `s32pli`.

This manual describes the language pli accepts and what its programs
do.  It is written for someone who already knows PL/I, from IBM's
compilers most likely, and it is not a tutorial.

pli has a sibling, PLI370, a PL/I compiler for MVS 3.8j that began
from the same front end and still shares it.  A program means the same
to both; where the machines make them differ (character codes,
floating point, files) this manual says so.

## Three definitions {-}

Three definitions of PL/I matter here, and this manual names them
throughout:

Subset G
:   ANSI X3.74-1987, *PL/I General-Purpose Subset*: the standard, and
    the language pli was first written to.  On a matter of meaning G
    decides wherever it speaks.

PL/I (F)
:   IBM's first PL/I compiler, for OS/360 (*IBM System/360 Operating
    System PL/I (F) Language Reference Manual*, GC28-8201).  Its
    precisions, its condition codes and its storage mapping are pli's,
    so that data and results agree with it; it runs on MVS 3.8j under
    the Hercules emulator, and much of pli is held to what it prints.

IBM's later compilers
:   The *OS PL/I Optimizing Compiler* (GC33-0009), *PL/I for MVS & VM*
    (SC26-3114), *PL/I for Windows* and *Enterprise PL/I*.  Much of
    what pli takes beyond Subset G comes from them: the preprocessor,
    the DEFAULT statement, GENERIC, CONTROLLED storage, data-directed
    input and output, and the checkout conditions.

The rule that joins them is: **G where G speaks, then IBM.**  pli takes
IBM's language beyond G where programs written for IBM need it, but
never in a way that changes what a Subset G program means, and
`--strict` refuses everything beyond G (chapter 1).  Where IBM's rule
makes no sense on SLOW-32, pli does something else, and says what and
why; appendix B lists those choices with the others the standard leaves
to an implementation.

## How this manual is checked {-}

Every example in this manual marked as a program is compiled, linked
and run each time the manual is checked (`python3 -I scripts/manual.py
check pli`), and must write exactly the output shown, set aside the
blanks that end its lines: `PUT LIST` ends every item with one.  With
`--engines` each runs on every SLOW-32 engine too, and must do the
same on each.  An example said to be refused is checked to be refused,
with the message quoted.

## Citations {-}

The standard is cited as *G* and a section number, for example G
9.5.4.49 for MOD.  IBM's manuals are cited by order number.  Neither is
quoted here; read them for the full text.
