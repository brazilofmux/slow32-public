# Sort and Merge

`SORT` puts the records of a file in order by keys in each record.
`MERGE` combines files that are each already in that order into one
file in the same order.  Both work through a *sort file*, which is
described by an SD entry and has a record description like any other
file's.  The program never opens a sort file: records go into it from
files named in `USING`, or from an *input procedure* by `RELEASE`, and
come out of it into files named in `GIVING`, or to an *output
procedure* by `RETURN`.

Chapter 7 shows the other `SORT`, which puts the elements of a table
in order where they are.

## The sort file

```
FILE-CONTROL.
    SELECT sort-file ASSIGN TO literal.
FILE SECTION.
SD  sort-file [RECORD ...].
01  record-name ...
```

The SD takes only a `RECORD` clause; the record's description sets
its size, and the keys are items in it.  The `ASSIGN` name is the base
of the work files' names (below).  A sort file appears in no `OPEN`,
`CLOSE`, `READ` or `WRITE`.

## SORT

```
SORT sort-file
    {ON {ASCENDING | DESCENDING} KEY data-name ...} ...
    [WITH DUPLICATES IN ORDER]
    [COLLATING SEQUENCE IS alphabet-name]
    {USING file-name ...
     | INPUT PROCEDURE IS procedure [THRU procedure]}
    {GIVING file-name ...
     | OUTPUT PROCEDURE IS procedure [THRU procedure]}
```

The keys are listed most significant first, each ascending or
descending.  A numeric key is compared by value, whatever its usage
and sign; other keys are compared character by character in the
program's collating sequence, or the alphabet the `COLLATING SEQUENCE`
phrase names.  Records whose keys are all equal come out in the order
they went in, whether or not `WITH DUPLICATES IN ORDER` is written:
the standard leaves the order open without the phrase, and this sort
keeps it anyway.

`USING` reads each file named from its first record to its last, as
a sequential `READ` would, and the files must not be open.  `GIVING`
writes the sorted records to each file named, which is opened for
output, written, and closed again.  The files keep their own
organizations: a line sequential input can produce an indexed output
whose prime key is the sort's first, ascending key.

```{.file name="people.txt"}
NAVY 1952GRACE
MATHS1843ADA
MATHS1936ALAN
NAVY 1944HOWARD
LOGIC1854GEORGE
```

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BYDEPT.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT IN-FILE ASSIGN TO 'people.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OUT-FILE ASSIGN TO 'sorted.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT WORK-FILE ASSIGN TO 'sortwork'.
       DATA DIVISION.
       FILE SECTION.
       FD  IN-FILE.
       01  IN-REC              PIC X(15).
       FD  OUT-FILE.
       01  OUT-REC             PIC X(15).
       SD  WORK-FILE.
       01  WORK-REC.
           05  W-DEPT          PIC X(5).
           05  W-YEAR          PIC 9(4).
           05  W-NAME          PIC X(6).
       WORKING-STORAGE SECTION.
       01  DONE                PIC X VALUE 'N'.
       PROCEDURE DIVISION.
           SORT WORK-FILE
               ON ASCENDING KEY W-DEPT
               ON DESCENDING KEY W-YEAR
               USING IN-FILE
               GIVING OUT-FILE.
           OPEN INPUT OUT-FILE.
           PERFORM UNTIL DONE = 'Y'
               READ OUT-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END DISPLAY FUNCTION TRIM(OUT-REC)
               END-READ
           END-PERFORM.
           CLOSE OUT-FILE.
           STOP RUN.
```

```{.output}
LOGIC1854GEORGE
MATHS1936ALAN
MATHS1843ADA
NAVY 1952GRACE
NAVY 1944HOWARD
```

## Input and output procedures

An input procedure is a paragraph or section, or a range of them with
`THRU`, that the `SORT` performs before it sorts.  It builds each
record in the sort file's record area, or in another item, and hands
it over with `RELEASE`:

```
RELEASE sort-record [FROM identifier]
```

An output procedure is performed after the sort, and takes the
records in order with `RETURN`, which has an `AT END` phrase as a
sequential `READ` has:

```
RETURN sort-file [RECORD] [INTO identifier]
    [AT END statements] [NOT AT END statements]
[END-RETURN]
```

When the `SD` has `RECORD IS VARYING`, every record keeps the length it
was released with, and `RETURN` sets the `DEPENDING ON` item to it.
`USING` takes the length each record was read with, and `GIVING` a file
of variable-length records writes it at that length.

A procedure can do anything a program can except start another sort
or merge; it may read and write files of its own.  It should end by
reaching its last paragraph, not leave by `GO TO`.  `RELEASE` is allowed only in an input procedure and
`RETURN` only in an output one.  The usual use of an input procedure is
to choose or reshape the records; of an output procedure, to report
them, as here, where the keys are in an alphabet that puts the vowels
after the consonants.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TREES.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           ALPHABET VOWELS-LAST IS 'B' THRU 'D' 'F' THRU 'H'
               'J' THRU 'N' 'P' THRU 'T' 'V' THRU 'Z'
               'A' 'E' 'I' 'O' 'U'.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT WORK-FILE ASSIGN TO 'sortwork'.
       DATA DIVISION.
       FILE SECTION.
       SD  WORK-FILE.
       01  WORK-REC.
           05  W-WORD          PIC X(8).
           05  W-SEQ           PIC 9.
       WORKING-STORAGE SECTION.
       01  DONE                PIC X VALUE 'N'.
       PROCEDURE DIVISION.
       MAIN.
           SORT WORK-FILE ON ASCENDING KEY W-WORD
               WITH DUPLICATES IN ORDER
               COLLATING SEQUENCE IS VOWELS-LAST
               INPUT PROCEDURE IS PUT-WORDS
               OUTPUT PROCEDURE IS GET-WORDS.
           STOP RUN.
       PUT-WORDS.
           MOVE 'OAK' TO W-WORD MOVE 1 TO W-SEQ RELEASE WORK-REC.
           MOVE 'ELM' TO W-WORD MOVE 2 TO W-SEQ RELEASE WORK-REC.
           MOVE 'BEECH' TO W-WORD MOVE 3 TO W-SEQ RELEASE WORK-REC.
           MOVE 'OAK' TO W-WORD MOVE 4 TO W-SEQ RELEASE WORK-REC.
           MOVE 'YEW' TO W-WORD MOVE 5 TO W-SEQ RELEASE WORK-REC.
       GET-WORDS.
           PERFORM UNTIL DONE = 'Y'
               RETURN WORK-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END
                       DISPLAY FUNCTION TRIM(W-WORD) ' ' W-SEQ
               END-RETURN
           END-PERFORM.
```

```{.output}
BEECH 3
YEW 5
ELM 2
OAK 1
OAK 4
```

The two OAKs keep the order they were released in.  An input
procedure can be paired with `GIVING`, and `USING` with an output
procedure.

## MERGE

```
MERGE sort-file
    {ON {ASCENDING | DESCENDING} KEY data-name ...} ...
    [COLLATING SEQUENCE IS alphabet-name]
    USING file-name file-name ...
    {GIVING file-name ...
     | OUTPUT PROCEDURE IS procedure [THRU procedure]}
```

`MERGE` takes two or more files, each already in order on the keys
given, and produces their records in that order.  It has no input
procedure: its records come from the `USING` files.  Records with equal
keys come out in the order of the files in `USING`.

```{.file name="jan.txt"}
0102 ADA
0105 ALAN
0109 GRACE
```

```{.file name="feb.txt"}
0103 EDSGER
0105 BARBARA
0111 JOHN
```

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MONTHS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT JAN-FILE ASSIGN TO 'jan.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT FEB-FILE ASSIGN TO 'feb.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT WORK-FILE ASSIGN TO 'mergework'.
       DATA DIVISION.
       FILE SECTION.
       FD  JAN-FILE.
       01  JAN-REC             PIC X(12).
       FD  FEB-FILE.
       01  FEB-REC             PIC X(12).
       SD  WORK-FILE.
       01  WORK-REC.
           05  W-ID            PIC 9(4).
           05  FILLER          PIC X.
           05  W-NAME          PIC X(7).
       WORKING-STORAGE SECTION.
       01  DONE                PIC X VALUE 'N'.
       PROCEDURE DIVISION.
       MAIN.
           MERGE WORK-FILE ON ASCENDING KEY W-ID
               USING JAN-FILE FEB-FILE
               OUTPUT PROCEDURE IS SHOW.
           STOP RUN.
       SHOW.
           PERFORM UNTIL DONE = 'Y'
               RETURN WORK-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END
                       DISPLAY W-ID ' ' FUNCTION TRIM(W-NAME)
               END-RETURN
           END-PERFORM.
```

```{.output}
0102 ADA
0103 EDSGER
0105 ALAN
0105 BARBARA
0109 GRACE
0111 JOHN
```

The merge does not check that its inputs are in order unless asked:
a file out of order gives records out of order.  Under COBOL 2002 and
later, `>>TURN EC-SORT-MERGE-SEQUENCE CHECKING ON` (chapter 15) makes
such a record end the run with the exception.

```{.file name="jan.txt"}
0102 ADA
0109 GRACE
0105 ALAN
```

```{.cobol .run opts="-std=2002" status="3" stderr="EC-SORT-MERGE-SEQUENCE"}
       >>TURN EC-SORT-MERGE-SEQUENCE CHECKING ON
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CHECKED.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT JAN-FILE ASSIGN TO 'jan.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT FEB-FILE ASSIGN TO 'feb.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT WORK-FILE ASSIGN TO 'mergework'.
       DATA DIVISION.
       FILE SECTION.
       FD  JAN-FILE.
       01  JAN-REC             PIC X(12).
       FD  FEB-FILE.
       01  FEB-REC             PIC X(12).
       SD  WORK-FILE.
       01  WORK-REC.
           05  W-ID            PIC 9(4).
           05  FILLER          PIC X(8).
       WORKING-STORAGE SECTION.
       01  DONE                PIC X VALUE 'N'.
       PROCEDURE DIVISION.
       MAIN.
           MERGE WORK-FILE ON ASCENDING KEY W-ID
               USING JAN-FILE FEB-FILE
               OUTPUT PROCEDURE IS SHOW.
           STOP RUN.
       SHOW.
           PERFORM UNTIL DONE = 'Y'
               RETURN WORK-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END DISPLAY WORK-REC
               END-RETURN
           END-PERFORM.
```

```{.output}
```

## Rules the compiler checks

- A `SORT` or `MERGE` may not be inside an input or output procedure,
  nor in a declarative.
- Records of a `USING` file may be no longer than the sort file's
  record; a shorter record is padded with spaces.  A fixed-length
  `GIVING` file's record may be no shorter than the sort file's.
- A relative or indexed `USING` file has to be in sequential access.
  An indexed `GIVING` file's prime key has to be the sort's first key,
  ascending, in the same place in the record.
- No file is named twice in a `MERGE`.
- Keys are items of the sort file's record, not in a table, and are
  not Boolean or pointers.

## Memory and work files

A sort keeps its records in memory while they fit in half the heap:
32 MB, the heap being 64 MB (chapter 2).  Past that it sorts what it holds into a
*run*, writes the run to a work file, and starts again; at the end it
merges the runs, up to 32 at once, in more than one pass if there are
more.  A work file's name is the sort file's `ASSIGN` name with `.r`
and four digits added, in the current directory if that name has no
directory, and every work file is removed when the sort is done.  The
sort's output is the same either way; only the time differs.

Two environment variables change this, mostly for testing:

| Variable | Meaning |
|---|---|
| `S32_SORT_MEMORY` | the bytes a sort may hold, with an optional `K` or `M`; at least 4096 |
| `S32_SORT_FAN` | the number of runs merged at once, 2 to 100 |


## Not provided

IBM's special registers `SORT-RETURN`, `SORT-CORE-SIZE` and their
companions are not provided; a sort that cannot go on ends the run
with a message instead.  The `SAME SORT AREA` clause is taken and
changes nothing.
