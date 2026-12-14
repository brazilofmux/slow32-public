# Preface {-}

s32-cobc is a COBOL compiler for SLOW-32.  It runs on the host, reads
a COBOL program, and writes SLOW-32 assembly; the SLOW-32 assembler and
linker make an executable of it, joined to libcob, the run time, and
to the C library.  The executable runs on any SLOW-32 engine: the
reference interpreter, the fast interpreter, the translator to the
host's own code, or QEMU.  In a container, `s32cob` does all of it in
one command (chapter 2).

This manual describes the language s32-cobc accepts and what its
programs do.  It is written for someone who already knows COBOL.  It
is not a tutorial, and it does not repeat the standard: it says what
the standard leaves to the implementor, what this implementation
chose, and where it parts from the compilers a program was likely
written for.

**This manual is a draft.**  The compiler is far older than the
manual, and the manual's chapters are being written one at a time.
Where the manual and the compiler disagree, report it, and say which
one you think is wrong.

## Four editions and some dialects {-}

COBOL has had four standards since 1985, each taking in the one
before, and s32-cobc compiles to each of them by a switch:

COBOL 85
:   ANSI X3.23-1985, with the intrinsic functions of its amendment
    X3.23a-1989.  This is the default, `-std=85`, and the language of
    most of the programs s32-cobc was built to run.  NIST's test suite
    for it, CCVS-85, runs whole.

COBOL 2002
:   ISO/IEC 1989:2002, under `-std=2002`: recursion and local storage,
    national (Unicode) data, Boolean data, user-defined functions,
    exception conditions, and based storage.  (Free-form source, the
    SCREEN SECTION and USAGE POINTER, which 2002 made standard, are
    taken under every switch.)

COBOL 2014
:   ISO/IEC 1989:2014, under `-std=2014`: the IEEE floating-point
    usages, rounding modes, the date and time functions, and the rest
    of what 2014 added.

COBOL 2023
:   ISO/IEC 1989:2023, under `-std=2023`, which also refuses what 2023
    removed from 2014.

The dialects are the language of particular compilers: Micro Focus's,
GnuCOBOL's, RM/COBOL's and IBM's.  Their forms are taken where a
program needs them, and a form that belongs to one compiler alone is
taken only under a switch that names it (appendix C).

The rule that joins them is: **the text first, then the
implementations as witnesses.**  On a matter of meaning, the text of
the edition being compiled decides wherever it speaks.  Where it is
silent, or leaves a choice to the implementor, this manual says what
s32-cobc does, and why.  NIST's tests outrank the 1985 text where the
two differ, because the tests are what every COBOL 85 compiler was
held to.  GnuCOBOL, Micro Focus's compiler and IBM's are oracles:
where one of them disagrees with the text, the text wins.

## How this manual is checked {-}

Every example marked as a program in this manual is compiled by
s32-cobc and run by the reference interpreter each time the manual is
checked (`python3 -I scripts/manual.py check cobol`), and its output
must be what the manual shows, byte for byte.  An example said to be
refused is checked to be refused, with the message quoted.  An example
said to compile is checked to compile without a message of any kind.
An example that starts at a later division is checked with
`IDENTIFICATION DIVISION` and a `PROGRAM-ID` put before it.
With `--engines`, every program also runs on the other engines and
must do there exactly what it does on the reference.

## Citations {-}

The standards are cited by edition and section: 2023 14.9.30 is
section 14.9.30 of ISO/IEC 1989:2023.  COBOL 85 is cited by its own
part and page, as ANSI printed it: VI-104 is page 104 of part VI, the
Nucleus.  The texts are not quoted here; read them for the full
text.
