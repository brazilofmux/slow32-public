# Preface {-}

f77 is a Fortran compiler for SLOW-32.  Despite its name it takes
Fortran 77, Fortran 90 and Fortran 95.  It runs on the host, on Linux
and macOS, and writes SLOW-32 assembly, which is assembled and linked
with libf77, its run-time library, into an executable that runs on any
SLOW-32 engine.  In the container `slow32:fortran` the whole of that is
one command, `s32f77`.

This manual describes the language f77 accepts and what its programs
do.  It is written for someone who already knows Fortran, from
gfortran most likely or from a FORTRAN 77 compiler of the 1980s, and
it is not a tutorial.

f77 has a sibling, FORT370, a FORTRAN 77 compiler for MVS 3.8j.  The
two are separate programs.  f77 took from FORT370 the parts of IBM's
language that FORT370 takes (`INTEGER*2`, `LOGICAL*1`, MIL-STD-1753),
and in these the two compilers mean the same thing.  FORT370 stops at
FORTRAN 77, and f77 goes on to Fortran 95.

The tree has a second Fortran compiler, flang, LLVM's, which compiles
Fortran up to 2018 for SLOW-32 in the container `slow32:toolchain`.
This manual is not about flang, but it names flang where the two
differ, because f77 is held to flang's answers on random programs
(section 1.6).

## The definitions {-}

Several definitions of Fortran matter here, and this manual names them
throughout:

FORTRAN 77
:   ANSI X3.9-1978, *American National Standard Programming Language
    FORTRAN*: the full language, not the subset.  Its text is public as
    the federal adoption FIPS PUB 69-1.

MIL-STD-1753
:   *Military Standard FORTRAN, DOD Supplement to American National
    Standard X3.9-1978* (1978): `DO WHILE`, `END DO`, `INCLUDE`,
    `IMPLICIT NONE`, the bit functions, and octal and hexadecimal
    constants in `DATA`.  Nearly every FORTRAN 77 compiler of its day
    took it, and f77 takes all of it.

Fortran 90
:   ISO/IEC 1539:1991: free form, array expressions, modules, derived
    types, pointers, recursion and the rest.

Fortran 95
:   ISO/IEC 1539-1:1997: `FORALL`, `PURE` and `ELEMENTAL` procedures,
    default initialization, `NULL()` and `CPU_TIME`.  It deleted a few
    features of FORTRAN 77, which f77 still takes (section 1.2).

gfortran
:   GNU Fortran, the compiler most programs are tested with today.
    f77 is checked against it.  Where a standard leaves a choice to
    the processor, f77 mostly makes the choice gfortran makes, so that
    a program prints the same here as there.

The rule that joins them is: **the standard where it speaks, then
gfortran.**  Where gfortran departs from the standard, f77 follows
the standard, and appendix B lists those places with the other choices
the standards leave to a processor.

## How this manual is checked {-}

Every example in this manual marked as a program is compiled, linked
and run each time the manual is checked (`python3 -I scripts/manual.py
check fortran`), and must write exactly the output shown, setting
aside the blanks that end its lines.  With `--engines` each also runs
on every SLOW-32 engine, and must do the same on each.  An example
said to be refused is checked to be refused, with the message quoted.

## Citations {-}

FORTRAN 77 is cited by its own section numbers, as FIPS PUB 69-1
prints them: F77 11.10 is section 10 of chapter 11, the DO statement.
Fortran 90 and 95 are cited the same way, as F90 and F95.  gfortran is
cited by version where its behaviour has changed.  None is quoted at
length here; read them for the full text.
