# Exception Conditions

Some statements can fail: a result too large for its receiver, a
division by zero, a subscript outside its table, a file that will not
open.  COBOL 85 gave each statement its own phrase for this (`ON SIZE
ERROR`, `ON OVERFLOW`, `INVALID KEY`, `AT END`) and files their
declaratives.  COBOL 2002 named every such failure, an *exception
condition*, and added a way to check for them throughout a program,
to handle them in declaratives, and to raise conditions of the
program's own.

## Declaratives for files

Under every `-std`, a program can name a section to run when an
input-output statement on a file fails and the statement has no phrase
of its own for it (`AT END`, `INVALID KEY`):

```
PROCEDURE DIVISION.
DECLARATIVES.
section-name SECTION.
    USE AFTER STANDARD {ERROR | EXCEPTION} PROCEDURE ON
        {file-name ... | INPUT | OUTPUT | I-O | EXTEND}.
paragraphs
END DECLARATIVES.
section-name SECTION.
...
```

The declaratives come first in the procedure division, each section
starting with its `USE`; the rest of the program follows in sections
of its own.  The `USE` names files, or every file open in a mode.
When the section ends, the program goes on after the statement that
failed, and the file's status (chapter 9) says what happened.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. FILE-ERRORS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT IN-FILE ASSIGN TO 'missing.txt'
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS FS.
       DATA DIVISION.
       FILE SECTION.
       FD  IN-FILE.
       01  IN-REC              PIC X(20).
       WORKING-STORAGE SECTION.
       01  FS                  PIC XX.
       PROCEDURE DIVISION.
       DECLARATIVES.
       IN-FILE-TROUBLE SECTION.
           USE AFTER STANDARD ERROR PROCEDURE ON IN-FILE.
       T1.
           DISPLAY 'IN-FILE STATUS ' FS.
       END DECLARATIVES.
       MAIN SECTION.
       M1.
           OPEN INPUT IN-FILE.
           IF FS = '00'
               READ IN-FILE
               CLOSE IN-FILE
           END-IF.
           DISPLAY 'DONE'.
           STOP RUN.
```

```{.output}
IN-FILE STATUS 35
DONE
```

A declarative may not `GO TO` or `PERFORM` a paragraph outside the
declaratives.  `USE GLOBAL` makes a section serve the programs
contained in this one as well.

## Exception names

From COBOL 2002 each condition has a name of three levels: `EC-ALL`
for all of them; a group, such as `EC-SIZE` or `EC-BOUND`; and the
condition itself, such as `EC-SIZE-ZERO-DIVIDE`.  Some of the ones met
most often:

| Name | Condition | Kind |
|---|---|---|
| `EC-SIZE-OVERFLOW` | a result too large for its receiver | fatal |
| `EC-SIZE-TRUNCATION` | high-order digits lost in a store | fatal |
| `EC-SIZE-ZERO-DIVIDE` | division by zero | fatal |
| `EC-SIZE-EXPONENTIATION` | an exponentiation with no defined result | fatal |
| `EC-BOUND-SUBSCRIPT` | a subscript outside its table | fatal |
| `EC-BOUND-REF-MOD` | a reference modification outside its item | fatal |
| `EC-BOUND-ODO` | an OCCURS DEPENDING ON count outside its range | fatal |
| `EC-DATA-INCOMPATIBLE` | an item's contents wrong for its class, as letters in a numeric item | fatal |
| `EC-ARGUMENT-FUNCTION` | a function argument outside its domain | fatal |
| `EC-PROGRAM-NOT-FOUND` | a `CALL` of a program that is not there | fatal |
| `EC-RANGE-SEARCH-NO-MATCH` | a `SEARCH` that found nothing | nonfatal |
| `EC-OVERFLOW-STRING` | a `STRING` that ran out of room | nonfatal |
| `EC-I-O-AT-END` | the end of a file | nonfatal |
| `EC-I-O-INVALID-KEY` | a keyed statement's invalid key | nonfatal |
| `EC-I-O-PERMANENT-ERROR` | a file statement that failed (status 3x) | fatal |
| `EC-USER-name` | a condition the program names itself | nonfatal |

The standard's Table 13 lists them all, about 130.  Some belong to
features this compiler does not have, such as object orientation, and
cannot arise.

## Turning checking on

By default no condition is checked: a subscript outside its table
reads or writes whatever bytes are there, and a division by zero gives
whatever the arithmetic gives.  The `>>TURN` directive turns checking
on, from where it is written to the end of the source or a later
`>>TURN ... OFF`:

```
>>TURN exception-name [file-name ...] ...
       CHECKING {ON [WITH LOCATION] | OFF}
```

A group name turns on every condition in it, `EC-ALL` all of them
(except `EC-I-O-WARNING`, which is turned on only by its own name).
After an `EC-I-O` name, file-names limit it to those files.  `WITH
LOCATION` keeps the place of each condition for the functions below.
`>>TURN` is COBOL 2002; it is refused under `-std=85`.

A condition checked and not handled by a phrase or a declarative has
the effect its kind gives it.  A nonfatal one is passed over, and the
statement goes on as without checking.  A fatal one ends the run, with
the message `libcob: fatal exception condition` and the name on
standard error, and exit status 3:

```{.cobol .run opts="-std=2002" status="3" stderr="fatal exception condition EC-SIZE-ZERO-DIVIDE"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. UNHANDLED.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  AMOUNT              PIC 9(3).
       01  N                   PIC 9 VALUE 0.
       PROCEDURE DIVISION.
       >>TURN EC-SIZE-ZERO-DIVIDE CHECKING ON
           DISPLAY 'BEFORE'.
           COMPUTE AMOUNT = 100 / N.
           DISPLAY 'NOT REACHED'.
           STOP RUN.
```

```{.output}
BEFORE
```

A statement's own phrase, such as `ON SIZE ERROR`, takes its
conditions first, whether checking is on or not: the statement is
then not failing, but taking a branch the program wrote for it.

## Handling conditions

```
DECLARATIVES.
section-name SECTION.
    USE AFTER EXCEPTION CONDITION exception-name ...
```

A `USE` naming conditions, or groups of them, runs its section when
one of them is raised and checked.  When the section ends, a nonfatal
condition goes on after the statement that raised it, and a fatal one
ends the run as above, unless the section says otherwise with
`RESUME`:

`RESUME AT NEXT STATEMENT`
: goes on after the statement that raised the condition, fatal or not.

`RESUME AT procedure-name`
: goes to a paragraph or section outside the declaratives, as `GO TO`.

Three functions describe the condition being handled:

| Function | Value |
|---|---|
| `EXCEPTION-STATUS` | the condition's name, in 31 characters, or spaces |
| `EXCEPTION-LOCATION` | program, paragraph, section and line, with `WITH LOCATION` |
| `EXCEPTION-STATEMENT` | the statement's verb, with `WITH LOCATION` |
| `EXCEPTION-FILE` | the status and name of the file last used, for an I-O condition |

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CHECKS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  SMALL               PIC 99 VALUE 5.
       01  TABLE-AREA.
           05  SLOT            PIC X OCCURS 3.
       01  I                   PIC 9 VALUE 5.
       PROCEDURE DIVISION.
       DECLARATIVES.
       SIZE-TROUBLE SECTION.
           USE AFTER EXCEPTION CONDITION EC-SIZE.
       S1.
           DISPLAY 'SIZE: ' FUNCTION TRIM(FUNCTION EXCEPTION-STATUS)
                   ' AT ' FUNCTION EXCEPTION-LOCATION.
           RESUME AT NEXT STATEMENT.
       BOUND-TROUBLE SECTION.
           USE AFTER EXCEPTION CONDITION EC-BOUND-SUBSCRIPT.
       B1.
           DISPLAY 'BOUND: ' FUNCTION TRIM(FUNCTION EXCEPTION-STATUS)
                   ' IN ' FUNCTION TRIM(FUNCTION EXCEPTION-STATEMENT).
           RESUME AT NEXT STATEMENT.
       END DECLARATIVES.
       MAIN SECTION.
       M1.
       >>TURN EC-SIZE EC-BOUND-SUBSCRIPT CHECKING ON WITH LOCATION
           COMPUTE SMALL = 60 + 70.
           DISPLAY 'SMALL IS ' SMALL.
           COMPUTE SMALL = 60 + 70
               ON SIZE ERROR DISPLAY 'THE PHRASE TOOK IT'
           END-COMPUTE.
           MOVE 'X' TO SLOT(I).
           DISPLAY 'CARRIED ON'.
           STOP RUN.
```

```{.output}
SIZE: EC-SIZE-TRUNCATION AT CHECKS; M1 OF MAIN; 27
SMALL IS 05
THE PHRASE TOOK IT
BOUND: EC-BOUND-SUBSCRIPT IN MOVE
CARRIED ON
```

130 does not fit `PIC 99`: the first `COMPUTE` raised
`EC-SIZE-TRUNCATION`, the declarative took it, and `SMALL` kept its
value.  The second `COMPUTE` had its own phrase, and the declarative
was not used.  Line 27 is the `COMPUTE`'s line in the source.

A declarative chosen is the first that fits, in this order: one naming
the condition, one naming its group, one naming `EC-ALL`.  A condition
raised while its declarative is already running is
`EC-FLOW-USE`, which is fatal.

## Raising conditions

```
RAISE EXCEPTION exception-name
```

`RAISE` raises a condition, if its checking is on; a condition of the
program's own is named `EC-USER-` and any suffix, and needs no
declaration.  A program can also hand a condition to its caller:
`GOBACK RAISING EXCEPTION exception-name` (or `EXIT PROGRAM RAISING
...`), or `GOBACK RAISING LAST EXCEPTION` in a declarative for the one
being handled; the PROCEDURE DIVISION header's `RAISING` phrase lists
the `EC-USER` names the program may hand on.  The caller sees the
condition raised by its `CALL`.

## The exception-checking PERFORM

COBOL 2023 added a form of `PERFORM` that turns checking on for its
own statements and handles their conditions in place, as `try` and
`catch` do in other languages:

```
PERFORM [WITH LOCATION]
    statements
WHEN EXCEPTION exception-name ...
    statements
[WHEN OTHER EXCEPTION statements]
[WHEN COMMON EXCEPTION statements]
[FINALLY statements]
END-PERFORM
```

The names in the `WHEN` phrases are checked for the statements of the
`PERFORM`, and off again after it.  A condition raised there runs its
`WHEN` phrase instead of a declarative.  Then a nonfatal condition
goes on after the statement that raised it, as before.  `WHEN OTHER
EXCEPTION` takes a condition checked by a `>>TURN` and named in no
`WHEN`, and ends the `PERFORM`.  `WHEN COMMON EXCEPTION` runs after
either.  `FINALLY` runs at the end however the `PERFORM` ended.

```{.cobol .run opts="-std=2023"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ORDERS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  QTY                 PIC 999.
       01  STOCK               PIC 999 VALUE 40.
       PROCEDURE DIVISION.
           PERFORM VARYING QTY FROM 30 BY 30 UNTIL QTY > 90
               PERFORM
                   IF QTY > STOCK
                       RAISE EXCEPTION EC-USER-SHORT
                   ELSE
                       SUBTRACT QTY FROM STOCK
                       DISPLAY 'SHIPPED ' QTY ', LEFT ' STOCK
                   END-IF
               WHEN EXCEPTION EC-USER-SHORT
                   DISPLAY 'SHORT BY ' QTY ' - ' STOCK
               FINALLY
                   DISPLAY 'ORDER ' QTY ' DONE'
               END-PERFORM
           END-PERFORM.
           STOP RUN.
```

```{.output}
SHIPPED 030, LEFT 010
ORDER 030 DONE
SHORT BY 060 - 010
ORDER 060 DONE
SHORT BY 090 - 010
ORDER 090 DONE
```

`EC-USER-SHORT` is nonfatal, so after its `WHEN` phrase the program
goes on after the `RAISE`; the shipment is in the `ELSE` so that it is
skipped.  In a `WHEN` phrase, `RESUME AT NEXT STATEMENT` does the same
for a fatal condition.
