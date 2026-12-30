# Appendix C: Dialects

s32-cobc compiles the standard: COBOL 85 by default, or the edition
`-std` names.  Programs are seldom written to the standard alone,
though, and those worth keeping were written for the compilers of
their day.  This appendix says what of other dialects s32-cobc takes,
and how a program finds out where it strays from its edition.

## Extensions taken in every edition

Some forms that are not their edition's standard are taken always,
because programs use them and they change the meaning of no standard
program.  Each is a *behavior point* with an identifier, and
`-warn-extensions` names each use, where it is an extension for the
edition being compiled to:

| Point | Form | From |
|---|---|---|
| BP-E1 | the `RETURN-CODE` special register | IBM, Micro Focus |
| BP-E2 | `GOBACK` (standard from 2002) | IBM |
| BP-E3 | `COMP-1` to `COMP-6`, `COMP-X` | IBM, RM/COBOL, Micro Focus |
| BP-E4 | `SIGNED-INT`, `UNSIGNED-SHORT` and the like | GnuCOBOL |
| BP-E6 | `STOP RUN` with a status or `RETURNING` | RM/COBOL, GnuCOBOL |
| BP-E7 | positioned `DISPLAY` and `ACCEPT` (`LINE`, `POSITION`, `AT`) | RM/COBOL, Micro Focus |
| BP-E11 | free-form source (standard from 2002) | |
| BP-E12 | `ORGANIZATION LINE SEQUENTIAL` (standard from 2023) | Micro Focus |
| BP-E13 | `_` in a name | GnuCOBOL |
| BP-E26 | level-78 constants | Micro Focus |
| BP-E27 | `FUNCTION TRIM` (standard from 2014) | IBM, Micro Focus |
| BP-E30 | `$SET` directive lines | Micro Focus |
| BP-E31 | `ACCEPT ... FROM ENVIRONMENT-VALUE` and the like | X/Open |
| BP-E34 | a name longer than its edition allows, up to 63 characters | |

These are a selection; the compiler's documentation lists all
thirty-four.  A level-78 constant, Micro Focus's:

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. LEVEL78.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       78  MAX-ITEMS           VALUE 3.
       01  ITEM-TABLE.
           05  ITEMS           PIC X(5) OCCURS MAX-ITEMS.
       01  I                   PIC S9.
       PROCEDURE DIVISION.
           MOVE 'ONE' TO ITEMS(1).
           MOVE 'TWO' TO ITEMS(2).
           MOVE 'THREE' TO ITEMS(3).
           PERFORM VARYING I FROM MAX-ITEMS BY -1 UNTIL I < 1
               DISPLAY '[' ITEMS(I) ']'
           END-PERFORM
           STOP RUN.
```

```{.output}
[THREE]
[TWO  ]
[ONE  ]
```

Compiled with `-warn-extensions`, the compiler says so:

```
mf.cbl:5: warning: [BP-E26] a level 78 entry is Micro Focus's
constant-name; the standard's constant entry is 01 name CONSTANT AS
(2002 13.9; 2023 13.10)
```

RM/COBOL's `COMP-1`, a binary integer, and an IEEE single, as `COMP-1`
is elsewhere, are told apart by its picture: one with a `PICTURE` is
RM's.  `-fcomp1=binary` or `-fcomp1=float` makes every `COMP-1` one or
the other.  `-fbinary-byteorder=native` makes `BINARY` and `COMP` items
little-endian, as some compilers on PCs had them (chapter 4).

## Micro Focus: `-dialect=mf`

Some of Micro Focus's forms are taken only under `-dialect=mf`, because
they leave out what the standard requires, or bend one of its rules;
without the switch each is refused, with a message naming it:

| Point | Form |
|---|---|
| BP-D1 | `SELECT` without the `FILE-CONTROL` header, or the `INPUT-OUTPUT SECTION` header too |
| BP-D2 | a split key, `RECORD KEY IS name = item item ...` |
| BP-D3 | statements after `STOP RUN` in its sentence (never run) |
| BP-D4 | `EXIT` not a sentence by itself |
| BP-D5 | file descriptions without the `FILE SECTION` header |
| BP-D6 | `ASSIGN TO` a data-name declared nowhere, which is then declared |
| BP-D7 | a `VALUE` literal longer than its item, cut to it |
| BP-D8 | `ASSIGN TO DISK` alone, the file named by its FD's `VALUE OF FILE-ID` |
| BP-D9 | a `REDEFINES` larger than its original, which gets the room it needs |
| BP-D10 | `SELECT NOT OPTIONAL` |
| BP-D11 | `READ ... IGNORE LOCK`, for `IGNORING LOCK` |
| BP-D12 | colours 8 to 15: 0 to 7 with `HIGHLIGHT` or, for a background, `BLINK` |
| BP-D13 | Ctrl-Z padding at the end of a source file |

```{.cobol .refuse expect="compile with -dialect=mf"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MF-FORMS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
           SELECT OUT-FILE ASSIGN TO 'mf.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FD  OUT-FILE.
       01  OUT-LINE            PIC X(10).
       PROCEDURE DIVISION.
           OPEN OUTPUT OUT-FILE.
           WRITE OUT-LINE FROM 'WRITTEN'.
           CLOSE OUT-FILE.
           DISPLAY 'DONE'.
           STOP RUN.
```

With `-dialect=mf` the same program compiles, and runs:

```{.cobol .run opts="-dialect=mf"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MF-FORMS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
           SELECT OUT-FILE ASSIGN TO 'mf.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FD  OUT-FILE.
       01  OUT-LINE            PIC X(10).
       PROCEDURE DIVISION.
           OPEN OUTPUT OUT-FILE.
           WRITE OUT-LINE FROM 'WRITTEN'.
           CLOSE OUT-FILE.
           DISPLAY 'DONE'.
           STOP RUN.
```

```{.output}
DONE
```

Under `-dialect=mf`, `LABEL RECORDS` and `DATA RECORDS` are also kept
under `-std=2002`, which deleted them, and three screen behaviours
follow Micro Focus: `BLANK SCREEN` during an `ACCEPT` clears the
screen; `COLUMN PLUS n` leaves *n* blank columns, not *n* - 1; and the
CRT STATUS item may be `PIC 9(4)`, or Micro Focus's three bytes.

## GnuCOBOL: `-dialect=gnucobol`

GnuCOBOL's own forms, found in programs written for it, are taken
only under `-dialect=gnucobol`:

| Point | Form |
|---|---|
| BP-G1 | `SET ENVIRONMENT name TO value` |
| BP-G2 | the `COB-CRT-STATUS` item, declared by no one |
| BP-G3 | `ACCEPT screen WITH UPDATE` |
| BP-G4 | a screen item with a `PICTURE` and no `FROM`, `TO` or `USING`, used as storage |
| BP-G5 | a screen item with `FROM`, `TO` or `USING` and no `PICTURE` |
| BP-G6 | a `WITH` phrase on the `DISPLAY` or `ACCEPT` of a screen, ignored |
| BP-G7 | `CALL "C$JUSTIFY"` |

```{.cobol .run opts="-dialect=gnucobol"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. GNU-FORMS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  GREETING            PIC X(5).
       PROCEDURE DIVISION.
           SET ENVIRONMENT 'GREETING' TO 'HELLO'.
           ACCEPT GREETING FROM ENVIRONMENT 'GREETING'.
           DISPLAY GREETING.
           STOP RUN.
```

```{.output}
HELLO
```

Under this switch too, `BLANK SCREEN` and `COLUMN PLUS` count as
under `-dialect=mf`, and a CRT STATUS item may be `PIC 9(4)`.

## COBOL 74 programs: `-warn-74`

There is no `-std=74`.  A COBOL 74 program compiles as COBOL 85, which
kept nearly all of it, and `-warn-74` names where its meaning or its
standing changed:

- **Meaning changed** (class M).  BP-M1: in a `PERFORM VARYING ...
  AFTER`, COBOL 85 augments the outer item before it resets the inner
  one from it; COBOL 74 reset first.  BP-M2: a group holding an
  `OCCURS DEPENDING ON` table and its count receives a `MOVE` at its
  largest size, not its current one.  A program with either computes
  something different from what it did, and the warning is the only
  sign.
- **Obsolete** (class O).  `ALTER`, the comment paragraphs (`AUTHOR`,
  `DATE-WRITTEN` and the rest), `STOP literal`, `OPEN REVERSED`, `LABEL
  RECORDS`, `VALUE OF`, `DATA RECORDS`, `MEMORY SIZE`, `RERUN`,
  `MULTIPLE FILE TAPE`, debugging lines and `MOVE ALL` of several
  characters to a number.  All are taken under `-std=85`, as the 1985
  standard requires; COBOL 2002 deleted them, and under `-std=2002`
  and later each is refused, but for the comment paragraphs, which are
  taken as comments.
- **Names that became reserved** (class N): `CLASS`, `OTHER`, `TRUE`,
  `FALSE` and `ANY` as names (appendix B).

The parts of COBOL 74 that COBOL 85 dropped altogether, the
Communication module, segment numbers and `USE FOR DEBUGGING` among
them, are refused with a message saying so.

## Removed by COBOL 2023

COBOL 2023 removed some forms that earlier editions had.  They are
taken under `-std=2014` and before, and refused under `-std=2023`, the
message naming `-std=2014`: a word continued across fixed-form lines,
`CALL ... ON OVERFLOW`, `CLOSE ... WITH LOCK`, a `COPY REPLACING`
operand that is not pseudo-text, and `EXIT FUNCTION`.
