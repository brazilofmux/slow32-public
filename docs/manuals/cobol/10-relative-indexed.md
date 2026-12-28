# Relative and Indexed Files

A sequential file is read from its first record to its last.  A
relative file is a row of numbered slots, and a program can go
straight to any one of them.  An indexed file holds its records in the
order of a key in each record, and a program can find a record by its
key, or read the records in key order from any point.  Both kinds are
declared, opened and closed as chapter 9 describes; this chapter covers
what is different about them.

## Access modes

```
SELECT file-name ASSIGN TO literal
    ORGANIZATION IS {RELATIVE | INDEXED}
    [ACCESS MODE IS {SEQUENTIAL | RANDOM | DYNAMIC}]
    ...
```

The access mode decides how the program can reach the records:

`SEQUENTIAL`
: in order, by `READ` (or `READ NEXT`), as a sequential file's.  This
  is the default.

`RANDOM`
: by number or key alone: each `READ` names the record it wants.

`DYNAMIC`
: both.  A `READ` without `NEXT` or `PREVIOUS` goes by number or key;
  `READ NEXT` goes on from where the last one left off.

Keyed statements take an `INVALID KEY` phrase where sequential ones
take `AT END`: it runs when the record asked for is not there, or a
record written would take a number or key already in use.

```
READ file-name [NEXT | PREVIOUS] [RECORD] [INTO identifier]
    [KEY IS data-name]
    [INVALID KEY statements] [NOT INVALID KEY statements]
WRITE record-name [FROM identifier] [INVALID KEY ...]
REWRITE record-name [FROM identifier] [INVALID KEY ...]
DELETE file-name [RECORD] [INVALID KEY ...]
START file-name [KEY IS {= | > | >= | < | <= | ...} data-name]
    [INVALID KEY ...]
```

`START` positions the file for the next `READ NEXT`, at the first
record whose key stands in the relation given to the item named.  The
relations may be written in words, as `NOT LESS THAN` or `GREATER THAN
OR EQUAL TO`.  `REWRITE` and `DELETE` need the file open `I-O`; under
sequential access they act on the record the last `READ` delivered.

## Relative files

```
SELECT file-name ASSIGN TO literal
    ORGANIZATION IS RELATIVE
    [ACCESS MODE IS {SEQUENTIAL | RANDOM | DYNAMIC}]
    [RELATIVE KEY IS key-item]
```

The relative key is an unsigned integer item outside the file's
records: in WORKING-STORAGE, for instance.  Before a random `READ`,
`WRITE`, `REWRITE` or `DELETE` the program puts the record's number
in it; a sequential `READ` puts there the number of the record it
read, and a sequential `WRITE` the number of the slot it filled.
Under random or dynamic access the clause is required.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SEATS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SEAT-FILE ASSIGN TO 'seats.dat'
               ORGANIZATION IS RELATIVE
               ACCESS MODE IS DYNAMIC
               RELATIVE KEY IS SEAT-NO
               FILE STATUS IS FS.
       DATA DIVISION.
       FILE SECTION.
       FD  SEAT-FILE.
       01  SEAT-REC.
           05  PASSENGER       PIC X(12).
       WORKING-STORAGE SECTION.
       01  SEAT-NO             PIC 99.
       01  FS                  PIC XX.
       PROCEDURE DIVISION.
           OPEN OUTPUT SEAT-FILE.
           MOVE 3 TO SEAT-NO.
           MOVE 'ADA' TO PASSENGER.
           WRITE SEAT-REC.
           MOVE 1 TO SEAT-NO.
           MOVE 'ALAN' TO PASSENGER.
           WRITE SEAT-REC.
           MOVE 7 TO SEAT-NO.
           MOVE 'GRACE' TO PASSENGER.
           WRITE SEAT-REC.
           MOVE 3 TO SEAT-NO.
           MOVE 'EDSGER' TO PASSENGER.
           WRITE SEAT-REC
               INVALID KEY DISPLAY 'SEAT 3 IS TAKEN: ' FS
           END-WRITE.
           CLOSE SEAT-FILE.
           OPEN I-O SEAT-FILE.
           MOVE 2 TO SEAT-NO.
           READ SEAT-FILE
               INVALID KEY DISPLAY 'SEAT 2 IS EMPTY: ' FS
           END-READ.
           MOVE 7 TO SEAT-NO.
           READ SEAT-FILE.
           MOVE 'BARBARA' TO PASSENGER.
           REWRITE SEAT-REC.
           MOVE 1 TO SEAT-NO.
           DELETE SEAT-FILE.
           MOVE 1 TO SEAT-NO.
           START SEAT-FILE KEY IS NOT LESS THAN SEAT-NO.
           PERFORM UNTIL FS NOT = '00'
               READ SEAT-FILE NEXT
                   AT END CONTINUE
                   NOT AT END
                       DISPLAY SEAT-NO ' ' FUNCTION TRIM(PASSENGER)
               END-READ
           END-PERFORM.
           CLOSE SEAT-FILE.
           STOP RUN.
```

```{.output}
SEAT 3 IS TAKEN: 22
SEAT 2 IS EMPTY: 23
03 ADA
07 BARBARA
```

`READ NEXT` passes over the empty slots.  A `WRITE` under sequential
access fills the slot after the last one in the file, and `OPEN
EXTEND` positions the file after its last slot.

## Indexed files

```
SELECT file-name ASSIGN TO literal
    ORGANIZATION IS INDEXED
    [ACCESS MODE IS {SEQUENTIAL | RANDOM | DYNAMIC}]
    RECORD KEY IS key-name [SOURCE IS data-name ...]
    [ALTERNATE RECORD KEY IS key-name [SOURCE IS data-name ...]
        [WITH DUPLICATES]] ...
```

The record key, or prime key, is an item in the file's record, and no
two records may have the same value in it.  An alternate key is
another item in the record by which the program can also find and
order records; `WITH DUPLICATES` lets several records share a value,
and those come back in the order they were written.

A random `READ` finds the record whose key equals the key item's
value: the prime key's, or with `KEY IS` an alternate's.  That key
becomes the *key of reference*, which `READ NEXT` then follows, until a
`START` or another keyed `READ` names another.  Under sequential
access, records must be written in ascending order of the prime key,
and a `WRITE` out of order is status 21.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STAFF.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT STAFF-FILE ASSIGN TO 'staff.dat'
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS STAFF-ID
               ALTERNATE RECORD KEY IS STAFF-DEPT WITH DUPLICATES
               FILE STATUS IS FS.
       DATA DIVISION.
       FILE SECTION.
       FD  STAFF-FILE.
       01  STAFF-REC.
           05  STAFF-ID        PIC X(4).
           05  STAFF-NAME      PIC X(10).
           05  STAFF-DEPT      PIC X(5).
       WORKING-STORAGE SECTION.
       01  FS                  PIC XX.
       PROCEDURE DIVISION.
           OPEN OUTPUT STAFF-FILE.
           MOVE 'S030GRACE     NAVY ' TO STAFF-REC.
           WRITE STAFF-REC.
           MOVE 'S010ADA       MATHS' TO STAFF-REC.
           WRITE STAFF-REC.
           MOVE 'S020ALAN      MATHS' TO STAFF-REC.
           WRITE STAFF-REC.
           DISPLAY 'SECOND MATHS:  ' FS.
           MOVE 'S010JOHN      ARMY ' TO STAFF-REC.
           WRITE STAFF-REC.
           DISPLAY 'SECOND S010:   ' FS.
           CLOSE STAFF-FILE.
           OPEN I-O STAFF-FILE.
           MOVE 'S020' TO STAFF-ID.
           READ STAFF-FILE.
           DISPLAY 'S020 IS        ' FUNCTION TRIM(STAFF-NAME).
           MOVE 'S099' TO STAFF-ID.
           READ STAFF-FILE
               INVALID KEY DISPLAY 'NO S099:       ' FS
           END-READ.
           MOVE 'MATHS' TO STAFF-DEPT.
           START STAFF-FILE KEY IS = STAFF-DEPT.
           PERFORM 3 TIMES
               READ STAFF-FILE NEXT
               DISPLAY 'BY DEPARTMENT  ' STAFF-REC ' ' FS
           END-PERFORM.
           MOVE 'S030' TO STAFF-ID.
           READ STAFF-FILE.
           MOVE 'LOGIC' TO STAFF-DEPT.
           REWRITE STAFF-REC.
           MOVE 'S010' TO STAFF-ID.
           DELETE STAFF-FILE.
           MOVE LOW-VALUES TO STAFF-ID.
           START STAFF-FILE KEY IS > STAFF-ID.
           PERFORM UNTIL FS NOT = '00'
               READ STAFF-FILE NEXT
                   AT END CONTINUE
                   NOT AT END DISPLAY 'BY ID          ' STAFF-REC
               END-READ
           END-PERFORM.
           CLOSE STAFF-FILE.
           STOP RUN.
```

```{.output}
SECOND MATHS:  02
SECOND S010:   22
S020 IS        ALAN
NO S099:       23
BY DEPARTMENT  S010ADA       MATHS 02
BY DEPARTMENT  S020ALAN      MATHS 00
BY DEPARTMENT  S030GRACE     NAVY  00
BY ID          S020ALAN      MATHS
BY ID          S030GRACE     LOGIC
```

Status 02 is success with a note: on `WRITE` or `REWRITE`, that the
record has an alternate key value another record already has; on
`READ`, that the next record in the key of reference has the same
value as this one.  GnuCOBOL gives 02 on the read after this one
instead.

### Split keys

COBOL 2002 lets a key be made of several items that need not be next
to each other: `RECORD KEY IS key-name SOURCE IS item-1 item-2 ...`.
The key's value is the items' contents joined in order, and the
key-name names it in `READ ... KEY IS` and `START`.  The joined value
is kept with each record in the file, after its record area.

COBOL 2002 also added `START file-name FIRST` and `LAST`, and `READ ...
PREVIOUS`, which reads backwards in the key of reference; and `START
... WITH LENGTH n`, which compares the first n characters of the key.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BOOKS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BOOK-FILE ASSIGN TO 'books.dat'
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS BOOK-KEY SOURCE IS WRITER TITLE
               FILE STATUS IS FS.
       DATA DIVISION.
       FILE SECTION.
       FD  BOOK-FILE.
       01  BOOK-REC.
           05  TITLE           PIC X(10).
           05  YEAR-OUT        PIC 9(4).
           05  WRITER          PIC X(8).
       WORKING-STORAGE SECTION.
       01  FS                  PIC XX.
       PROCEDURE DIVISION.
           OPEN OUTPUT BOOK-FILE.
           MOVE 'EMMA      1815AUSTEN  ' TO BOOK-REC.
           WRITE BOOK-REC.
           MOVE 'PERSUASION1817AUSTEN  ' TO BOOK-REC.
           WRITE BOOK-REC.
           MOVE 'BLEAK HOUS1853DICKENS ' TO BOOK-REC.
           WRITE BOOK-REC.
           MOVE 'MIDDLEMARC1871ELIOT   ' TO BOOK-REC.
           WRITE BOOK-REC.
           CLOSE BOOK-FILE.
           OPEN INPUT BOOK-FILE.
           START BOOK-FILE LAST.
           READ BOOK-FILE PREVIOUS.
           DISPLAY 'LAST      ' WRITER ' ' TITLE.
           READ BOOK-FILE PREVIOUS.
           DISPLAY 'BEFORE IT ' WRITER ' ' TITLE.
           MOVE 'AUSTEN' TO WRITER.
           START BOOK-FILE KEY IS = BOOK-KEY WITH LENGTH 8.
           PERFORM UNTIL FS NOT = '00' OR WRITER NOT = 'AUSTEN'
               READ BOOK-FILE NEXT
                   AT END CONTINUE
                   NOT AT END
                       IF WRITER = 'AUSTEN'
                           DISPLAY 'AUSTEN    ' TITLE ' ' YEAR-OUT
                       END-IF
               END-READ
           END-PERFORM.
           CLOSE BOOK-FILE.
           STOP RUN.
```

```{.output}
LAST      ELIOT    MIDDLEMARC
BEFORE IT DICKENS  BLEAK HOUS
AUSTEN    EMMA       1815
AUSTEN    PERSUASION 1817
```

## Variable-length records

A relative or indexed file may have variable-length records, declared
as a sequential file's are (chapter 9): `RECORD IS VARYING IN SIZE
FROM m TO n DEPENDING ON size-item`.  `WRITE` and `REWRITE` store the
length the `DEPENDING ON` item gives, and status 44 means a length
outside the range, with nothing written.  `READ` sets the item to the
length of the record read.  `REWRITE` may change a record's length.
An indexed file with a split key cannot yet have variable-length
records; the compiler refuses the combination.

## Keyed file status

Besides the statuses of chapter 9, keyed files have these:

| Status | Meaning |
|---|---|
| 02 | success; an alternate key value is duplicated (see above) |
| 14 | relative file, sequential `READ`: the next record's number does not fit the relative key item |
| 21 | sequence error: under sequential access, a `WRITE` out of key order, or a `REWRITE` or `DELETE` whose key is not that of the record last read |
| 22 | `WRITE` or `REWRITE`: the prime key, a unique alternate key, or the relative record number is already in use |
| 23 | `READ`, `START`, `REWRITE` or `DELETE`: no such record |
| 24 | relative file, `WRITE`: a record number of zero, or one too large for the relative key item |
| 39 | `OPEN`: the file does not match the description in the program, as a different record length or key |

The statuses of record locking, 51 to 62, are below.

## How the files are stored

The files are this implementation's own, and other COBOL systems do
not read them.

A relative file holds slot n at byte (n - 1) times (4 + the record
size).  Each slot starts with four bytes: the length of the record
plus four, most significant byte first, then two zero bytes, as in a
variable-length sequential record; an empty slot is all zeros.

An indexed file is two files on the host.  The one `ASSIGN` names
holds the records in the order they were written, each in a slot of
the record's size; a variable-length file's slots each end with the
record's length, in four bytes.  A deleted record's slot is reused.
Beside it, a file of the same name with `.key` added holds a B+ tree
for each key, in pages of 4,096 bytes, and a bitmap of the slots in
use.  The program keeps a cache of the key file's pages, and of the
whole data file when it is small enough.  `OPEN` checks the key file
against the program's description of the file: a different record
size, or a different prime key, is status 39.  A key file whose
alternate keys differ from the program's is rebuilt from the records.

`DELETE FILE` (chapter 9) removes both files of an indexed file.

## Sharing and record locks

COBOL 2002 added the rules by which several file connectors can have
one physical file open at once.  A connector is one `SELECT`'s view of
a file; two `SELECT`s in a program, or in two programs of one run, that
name the same file are two connectors.

```
SELECT ...
    [LOCK MODE IS {MANUAL | AUTOMATIC}
        [WITH LOCK ON [MULTIPLE] {RECORD | RECORDS}]]
    [SHARING WITH {ALL OTHER | NO OTHER | READ ONLY}]

OPEN {INPUT | I-O | ...} [SHARING WITH ...] file-name ...
READ file-name ... [WITH LOCK | WITH NO LOCK | IGNORING LOCK]
UNLOCK file-name
```

`SHARING` says what other connectors may do while this one has the
file open.  An `OPEN` that the modes already open forbid fails with
status 61.  Under `LOCK MODE IS AUTOMATIC` every `READ` locks the
record it reads; under `MANUAL` only a `READ ... WITH LOCK` does, or
`WRITE` and `REWRITE` `WITH LOCK`.  A record locked by one connector
cannot be read, rewritten or deleted through another: the statement
fails with status 51, and a sequential `READ` that fails so stays where
it was, to be tried again.  `IGNORING LOCK` reads it anyway.  A
connector holds one lock at a time unless the clause says `MULTIPLE`;
`UNLOCK` and `CLOSE` release them.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CLERKS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CLERK-A ASSIGN TO 'staff.dat'
               ORGANIZATION IS INDEXED ACCESS MODE IS RANDOM
               RECORD KEY IS A-ID
               LOCK MODE IS MANUAL
               FILE STATUS IS FS-A.
           SELECT CLERK-B ASSIGN TO 'staff.dat'
               ORGANIZATION IS INDEXED ACCESS MODE IS RANDOM
               RECORD KEY IS B-ID
               LOCK MODE IS MANUAL
               FILE STATUS IS FS-B.
       DATA DIVISION.
       FILE SECTION.
       FD  CLERK-A.
       01  A-REC.
           05  A-ID            PIC X(4).
           05  A-REST          PIC X(15).
       FD  CLERK-B.
       01  B-REC.
           05  B-ID            PIC X(4).
           05  B-REST          PIC X(15).
       WORKING-STORAGE SECTION.
       01  FS-A                PIC XX.
       01  FS-B                PIC XX.
       PROCEDURE DIVISION.
           OPEN OUTPUT CLERK-A.
           MOVE 'S020ALAN      MATHS' TO A-REC.
           WRITE A-REC.
           CLOSE CLERK-A.
           OPEN I-O CLERK-A CLERK-B.
           MOVE 'S020' TO A-ID.
           READ CLERK-A WITH LOCK.
           DISPLAY 'A READS WITH LOCK  ' FS-A.
           MOVE 'S020' TO B-ID.
           READ CLERK-B WITH LOCK.
           DISPLAY 'B READS WITH LOCK  ' FS-B.
           READ CLERK-B IGNORING LOCK.
           DISPLAY 'B IGNORING LOCK    ' FS-B ' ' B-REST.
           UNLOCK CLERK-A.
           READ CLERK-B WITH LOCK.
           DISPLAY 'B AFTER THE UNLOCK ' FS-B.
           CLOSE CLERK-A CLERK-B.
           STOP RUN.
```

```{.output}
A READS WITH LOCK  00
B READS WITH LOCK  51
B IGNORING LOCK    00 ALAN      MATHS
B AFTER THE UNLOCK 00
```

Sharing modes and locks are checked between the file connectors of
one run.  Two runs of a program, or two programs run at the same time,
do not see each other's locks: the host's file locking is not used.  A
connector opened with neither clause nor phrase takes no part in the
checks, so a program written before 2002 behaves as it did; once any
connector of the run is open with a sharing or lock mode, such a
connector counts as sharing with all others and holds no locks.
Two connectors of a run open on one indexed file share one image of
it, so a record written through one is read through the other at once.

`RETRY n TIMES`, `RETRY FOR n SECONDS` and `RETRY FOREVER` may follow
`OPEN` and the record statements.  Since a lock held within the run
cannot be released while the statement waits, a retry that fails at
once fails in the end too: `FOR` and `FOREVER` wait at most 60 seconds
before giving the status.
