# The Run Time

This chapter is about what happens after compiling: what a program is
made of, the code the compiler writes, the errors that end a run, the
exit statuses, and the environment variables a run reads.

## What a program is made of

s32-cobc compiles a program to SLOW-32 assembly, which is assembled
and linked with *libcob*, the COBOL run-time library, and with the C
library beneath it.  libcob does what is too large to write in place
at each statement: files, sorting, the Report Writer, the screen,
conversions between usages, the intrinsic functions and arithmetic
past 64 bits.  The rest is the program's own code: a `MOVE` between
items of the same picture is a few loads and stores, and a `PERFORM`
a call.

The result is one executable that runs on every SLOW-32 engine
unchanged.  It holds no libcob of its own to load: everything it calls
is linked in.  Its memory is fixed when it is linked, as chapter 2
says: the code, the program's data, a 256 KB stack and a 64 MB heap,
which holds files' buffers, sorts, and the storage of `ALLOCATE`.

## The code the compiler writes

Most statements become code in the order they are written, each one
by itself.  Loops and arithmetic are compiled more thoroughly: a run
of statements with a loop among them, or heavy arithmetic (decimals,
`ROUNDED`, an eight-byte item), or four or more statements in a row
that it can take, is compiled as one function through the same
optimizer and register allocator that stage08, the SLOW-32 C
compiler, uses.  Across such a loop the items it names stay in
registers, loaded on entry and stored back when the loop is done.

This changes nothing a program can see but its speed.  `-fno-hir`
turns it off, which makes a reference build: a program that prints
something different with `-fno-hir` has found a defect in the
compiler.  `-fprofile-lines` puts a label at the start of each
statement's code, so that a profile of the run can be read by source
line.

## Run-time errors

An error the program has not provided for ends the run.  libcob
writes what is left of the program's output, then `libcob:` and the
reason on standard error, closes the files left open, and ends the
run with status 3.  Chapter 2 shows the commonest, a file error with
no `FILE STATUS` and no declarative.  Some others:

| Message | What happened |
|---|---|
| `fatal exception condition EC-...` | a condition checked by `>>TURN` and not handled (chapter 15) |
| `file error (status nn) name` | an I/O statement failed, and nothing was there to receive its status |
| `reference modification: start is outside the item` | a part of an item that is not in it; also `length is outside the item` |
| `READ ... KEY: no such key` | a key that is not one of the file's |
| `SORT USING: cannot open the input file` | likewise for `GIVING`, and `MERGE` |
| `out of memory` | the heap is full |
| `more than 256 programs in one executable` | one of the run time's limits (appendix A) |

A reference modification outside its item is checked always, unlike a
subscript, which is checked only when `EC-BOUND-SUBSCRIPT` is turned
on (chapter 15).  With `EC-BOUND-REF-MOD` turned on, the error is that
exception condition instead, and a declarative can handle it.

```{.cobol .run status="3" stderr="libcob: reference modification: start is outside the item"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. REFMOD.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WORD                PIC X(5) VALUE 'HELLO'.
       01  N                   PIC 99 VALUE 7.
       01  T.
           05  E               PIC X OCCURS 3.
       PROCEDURE DIVISION.
           DISPLAY WORD(2:2).
           MOVE 'Z' TO E(N).
           DISPLAY 'SUBSCRIPT 7 STORED'.
           DISPLAY WORD(N:1).
           DISPLAY 'NOT REACHED'.
           STOP RUN.
```

```{.output}
EL
SUBSCRIPT 7 STORED
```

The `MOVE` to `E(7)` stored a `Z` four bytes past the table, over
whatever was there; the reference to `WORD(7:1)` ended the run.

## Exit statuses

| Status | Meaning |
|---|---|
| 0 | a normal end |
| *n* | `STOP RUN WITH ERROR STATUS n` or `NORMAL STATUS n`, or `RETURN-CODE` at `STOP RUN` (chapter 2) |
| 1 | `STOP RUN WITH ERROR STATUS` without a number; or `COB_CURRENT_DATE` not a date |
| 2 | standard input ran out while a screen `ACCEPT` waited for a key (chapter 13) |
| 3 | a run-time error, above |

A fault in the machine, such as a branch outside the program's code,
is reported by the engine, with a status of its own (*SLOW-32
Principles of Operation*, chapter 15); a program that compiled
cleanly does not reach one.

## Environment variables

| Variable | Effect |
|---|---|
| `COB_SWITCH_1` ... `COB_SWITCH_8` | `ON` sets the `SWITCH-n` of SPECIAL-NAMES (chapter 3) |
| `COB_CURRENT_DATE` | the date and time the run takes as now, `YYYY/MM/DD` or `YYYY/MM/DD hh:mm:ss`; the clock then stands still at it |
| `LC_ALL`, `LC_COLLATE`, `LC_TIME`, `LANG` | the user default locale (chapter 17) |
| `COB_SQL_DIR`, `COB_SQL_USER`, `COB_SQL_BACKEND`, `PG...` | embedded SQL's data and its server (chapter 16) |
| `COB_SQL_TRACE` | `1` writes each failing SQL statement's SQLCODE, SQLSTATE and message on standard error |
| `S32_SORT_MEMORY`, `S32_SORT_FAN` | the memory a sort holds and the runs it merges at once (chapter 11) |
| `S32_INDEX_CACHE` | the pages of 4 KB an indexed file keeps in memory, 16 at least; by default a sixteenth of the heap |
| `S32_IDX_STATS` | set, each indexed file says at `CLOSE`, on standard error, how its keyed lookups went |

Any other variable is the program's own, read by `ACCEPT ... FROM
ENVIRONMENT-VALUE` (chapter 2).  `COB_CURRENT_DATE` is for tests, so
that a run prints the same date every time:

```{.cobol .run opts="-std=2002" env="COB_CURRENT_DATE=2000/02/29"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TODAY.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  TODAY               PIC 9(8).
       PROCEDURE DIVISION.
           ACCEPT TODAY FROM DATE YYYYMMDD.
           DISPLAY TODAY ' ' FUNCTION CURRENT-DATE(1:8) ' '
               FUNCTION DAY-OF-INTEGER(FUNCTION INTEGER-OF-DATE(TODAY)).
           STOP RUN.
```

```{.output}
20000229 20000229 2000060
```

## Standard output

`DISPLAY` collects its line in a buffer of libcob's, and writes the
line out when it ends, so a line is never split by another program's
output.  `DISPLAY ... UPON SYSERR` writes its line to standard error,
after whatever standard output was pending, so where both go to one
place they come in the order the program wrote them.
