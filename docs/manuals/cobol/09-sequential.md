# Sequential Files

A file is declared twice in a COBOL program: once in the
`FILE-CONTROL` paragraph of the ENVIRONMENT DIVISION, which connects
the file to the outside world, and once in the FILE SECTION, which
describes its records.  This chapter covers files read and written in
order from the first record to the last: text files, files of
fixed-length records, and files of variable-length records.  Relative
and indexed files are chapter 10.

## Connecting a file

```
SELECT [OPTIONAL] file-name
    ASSIGN TO {literal | data-name} [USING data-name]
    [ORGANIZATION IS] {LINE SEQUENTIAL | SEQUENTIAL}
    [ACCESS MODE IS SEQUENTIAL]
    [FILE STATUS IS status-item]
```

`ASSIGN TO` names the file on the host.  A literal is used as the path
exactly as written, relative to the directory the program runs in;
there is no mapping through the environment.  Up to 255 characters
of a name are used.

COBOL 2002's `ASSIGN USING data-name` takes the file's name from an
item instead, as the item stands when the file is opened.  One file
connector can so be opened on several files in turn.  Trailing spaces
are dropped, and an item that holds only spaces makes the `OPEN` fail
with status 31.  With both a literal and `USING`, the item names the
file when it holds a name and the literal when it is spaces.  The
older spelling `ASSIGN TO data-name` works the same way.  A device
word before the name, as in `ASSIGN TO DISK 'data.txt'` or RM/COBOL's
`ASSIGN TO PRINT 'PRINTER'`, is accepted and has no effect.

`OPTIONAL` lets a file that is opened for input or extension be
absent.  `OPEN INPUT` of an absent optional file succeeds with status
05, and the first `READ` is at end.  `OPEN EXTEND` creates it.

The organization decides how records lie in the file:

`LINE SEQUENTIAL`
: a text file, each record a line ending in a newline.  It is not in
  the standard, but every COBOL for a byte-stream system has it, and
  it is what a program shares with editors and other tools.

`SEQUENTIAL`
: records one after another with nothing between them, each the
  length of its record description; or, when the records vary in
  length, each with a four-byte length in front of it.

`BLOCK CONTAINS` is accepted and ignored: blocking means nothing on a
byte-stream file.  `RECORDING MODE F` and `V` may be given for a
`SEQUENTIAL` file; `U` and `S` are refused.

## Describing the records

```
FD  file-name
    [RECORD CONTAINS n CHARACTERS]
    [RECORD IS VARYING IN SIZE [FROM m] [TO n]
        [DEPENDING ON size-item]]
    [LINAGE ...]
    [CODE-SET IS alphabet-name].
01  record-name ...
```

The record descriptions after the `FD` all share one record area: a
file with several 01s has several names for the same bytes, as if each
were a `REDEFINES` of the first.  The area holds the record just read
or about to be written, and is not available while the file is closed.
To keep a record, move it to WORKING-STORAGE, or use `READ ... INTO`.
`WRITE ... FROM` moves an item into the area before writing it.

## Reading and writing

```
OPEN {INPUT | OUTPUT | I-O | EXTEND} file-name ...
READ file-name [NEXT] [RECORD] [INTO identifier]
    [AT END statements] [NOT AT END statements] [END-READ]
WRITE record-name [FROM identifier]
    [{BEFORE | AFTER} ADVANCING {n [LINES] | PAGE}]
    [AT END-OF-PAGE statements] [END-WRITE]
REWRITE record-name [FROM identifier] [END-REWRITE]
CLOSE file-name [WITH LOCK] ...
```

`OPEN OUTPUT` creates the file, or empties one that is there.  `OPEN
EXTEND` writes after the records already in it.  `OPEN I-O` lets a
program read a record and `REWRITE` it in place.  On a `SEQUENTIAL`
file the new record must be the same length as the old one, or the
status is 44; a `REWRITE` of a `LINE SEQUENTIAL` file is refused when
the program is compiled, its lines having no fixed length.  After `CLOSE ... WITH
LOCK` the file cannot be opened again in the same run.

The program below copies a text file, showing each line as it goes.

```{.file name="people.txt"}
ADA LOVELACE   1815
ALAN TURING    1912
GRACE HOPPER   1906, AND A TAIL PAST THE RECORD

EDSGER DIJKSTRA 1930
```

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COPY-LINES.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PEOPLE ASSIGN TO 'people.txt'
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS PEOPLE-STATUS.
           SELECT COPY-FILE ASSIGN TO 'copy.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  PEOPLE.
       01  PERSON              PIC X(24).
       FD  COPY-FILE.
       01  COPY-LINE           PIC X(24).
       WORKING-STORAGE SECTION.
       01  PEOPLE-STATUS       PIC XX.
       01  END-FLAG            PIC X VALUE 'N'.
           88  AT-END          VALUE 'Y'.
       PROCEDURE DIVISION.
           OPEN INPUT PEOPLE
                OUTPUT COPY-FILE.
           PERFORM UNTIL AT-END
               READ PEOPLE
                   AT END
                       SET AT-END TO TRUE
                   NOT AT END
                       DISPLAY PEOPLE-STATUS ' [' PERSON ']'
                       WRITE COPY-LINE FROM PERSON
               END-READ
           END-PERFORM.
           DISPLAY PEOPLE-STATUS.
           CLOSE PEOPLE COPY-FILE.
           STOP RUN.
```

```{.output}
00 [ADA LOVELACE   1815     ]
00 [ALAN TURING    1912     ]
04 [GRACE HOPPER   1906, AND]
00 [                        ]
00 [EDSGER DIJKSTRA 1930    ]
10
```

A record is read from the line, and the rest of the record area is
filled with spaces; an empty line is a record of spaces.  A line
longer than the record is cut to fit, the rest of the line is passed
over, and the status is 04.  Status 04 is a successful read, so the
`NOT AT END` branch runs.  A carriage return before the newline is
dropped, so a file written on Windows reads the same.  On `WRITE`, the
record's trailing spaces are dropped, and a record of spaces is
written as an empty line.  The file `copy.txt` the program writes is
therefore the input with its third line shortened.

GnuCOBOL instead delivers the rest of a long line as more records,
with status 06.

## Variable-length records

A `SEQUENTIAL` file has variable-length records when its `FD` says
`RECORD IS VARYING` or `RECORD CONTAINS m TO n`, or `RECORDING MODE V`,
or when its 01s are of different lengths.  (If that is the only reason,
and the file has no `ORGANIZATION` clause and is written with
`ADVANCING`, it is a print file: its records are lines.)  `WRITE` writes as many
characters as the `DEPENDING ON` item says, or else the length of the
01 named.  `READ` sets the `DEPENDING ON` item to the length of the
record it read, and `READ ... INTO` moves that many characters.  A length outside the `FROM`...`TO` range on `WRITE`
gives status 44, and nothing is written.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. NOTES.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT NOTE-FILE ASSIGN TO 'notes.dat'
               ORGANIZATION IS SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  NOTE-FILE
           RECORD IS VARYING IN SIZE FROM 1 TO 40
               DEPENDING ON NOTE-LEN.
       01  NOTE-REC            PIC X(40).
       WORKING-STORAGE SECTION.
       01  NOTE-LEN            PIC 99.
       01  END-FLAG            PIC X VALUE 'N'.
       PROCEDURE DIVISION.
           OPEN OUTPUT NOTE-FILE.
           MOVE 'SHORT' TO NOTE-REC.
           MOVE 5 TO NOTE-LEN.
           WRITE NOTE-REC.
           MOVE 'A LONGER NOTE' TO NOTE-REC.
           MOVE 13 TO NOTE-LEN.
           WRITE NOTE-REC.
           CLOSE NOTE-FILE.
           OPEN INPUT NOTE-FILE.
           PERFORM UNTIL END-FLAG = 'Y'
               READ NOTE-FILE
                   AT END MOVE 'Y' TO END-FLAG
                   NOT AT END
                       DISPLAY NOTE-LEN ' ' NOTE-REC(1:NOTE-LEN)
               END-READ
           END-PERFORM.
           CLOSE NOTE-FILE.
           STOP RUN.
```

```{.output}
05 SHORT
13 A LONGER NOTE
```

Each record in the file is preceded by IBM's record descriptor word:
two bytes of length, most significant first, counting the four bytes
of the word itself, then two bytes of zero.  The file above is 26
bytes, `00 09 00 00 SHORT 00 11 00 00 A LONGER NOTE`.  This is the
form an IBM mainframe's variable-length (`V`) records take with their
blocking removed, so such a file can be carried to or from one.  The
record area past a short record keeps whatever was in it.  GnuCOBOL's
variable-length files use a different prefix, and the two cannot read
each other's.

## File status

When a `SELECT` names a `FILE STATUS` item, every statement on the file
puts a two-character code in it.  The first character is the class:
0 for success, 1 for at end, 3 for a permanent error, 4 for a logic
error (a statement the file's state does not allow).

| Status | Meaning |
|---|---|
| 00 | success |
| 04 | `READ`: the record was longer than the record area, or its length was outside the `FD`'s range |
| 05 | `OPEN` of an absent `OPTIONAL` file; `DELETE FILE` of an absent file |
| 10 | `READ`: no next record (at end) |
| 30 | an error the system reports, with no other code |
| 31 | `OPEN` of a file whose `ASSIGN USING` item holds only spaces |
| 35 | `OPEN INPUT`, `I-O` or `EXTEND` of an absent file not declared `OPTIONAL` |
| 37 | `OPEN` of a file the system will not open in that mode, such as one without permission |
| 38 | `OPEN` of a file closed `WITH LOCK` |
| 41 | `OPEN` of a file already open |
| 42 | `CLOSE` of a file not open |
| 43 | `REWRITE` without a successful `READ` before it |
| 44 | `WRITE` or `REWRITE` of a record of the wrong length |
| 46 | `READ` after the at-end condition |
| 47 | `READ` of a file not open for input or I-O |
| 48 | `WRITE` to a file not open for output or extension |
| 49 | `REWRITE` of a file not open for I-O |

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STATUSES.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ABSENT-FILE ASSIGN TO 'absent.dat'
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS FS.
           SELECT OPTIONAL MAYBE-FILE ASSIGN TO 'absent.dat'
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS FS.
           SELECT WORK-FILE ASSIGN TO 'work.dat'
               ORGANIZATION IS SEQUENTIAL
               FILE STATUS IS FS.
       DATA DIVISION.
       FILE SECTION.
       FD  ABSENT-FILE.
       01  ABSENT-REC          PIC X(10).
       FD  MAYBE-FILE.
       01  MAYBE-REC           PIC X(10).
       FD  WORK-FILE.
       01  WORK-REC            PIC X(10).
       WORKING-STORAGE SECTION.
       01  FS                  PIC XX.
       PROCEDURE DIVISION.
           OPEN INPUT ABSENT-FILE.
           DISPLAY 'OPEN ABSENT       ' FS.
           OPEN INPUT MAYBE-FILE.
           DISPLAY 'OPEN OPTIONAL     ' FS.
           READ MAYBE-FILE END CONTINUE END-READ.
           DISPLAY 'READ OPTIONAL     ' FS.
           CLOSE MAYBE-FILE.
           OPEN OUTPUT WORK-FILE.
           WRITE WORK-REC FROM 'FIRST'.
           WRITE WORK-REC FROM 'SECOND'.
           READ WORK-FILE END CONTINUE END-READ.
           DISPLAY 'READ OUTPUT FILE  ' FS.
           CLOSE WORK-FILE.
           OPEN I-O WORK-FILE.
           REWRITE WORK-REC FROM 'X'.
           DISPLAY 'REWRITE, NO READ  ' FS.
           READ WORK-FILE END CONTINUE END-READ.
           REWRITE WORK-REC FROM 'CHANGED'.
           DISPLAY 'REWRITE           ' FS.
           READ WORK-FILE END CONTINUE END-READ.
           READ WORK-FILE END CONTINUE END-READ.
           DISPLAY 'AT END            ' FS.
           READ WORK-FILE END CONTINUE END-READ.
           DISPLAY 'PAST END          ' FS.
           CLOSE WORK-FILE.
           STOP RUN.
```

```{.output}
OPEN ABSENT       35
OPEN OPTIONAL     05
READ OPTIONAL     10
READ OUTPUT FILE  47
REWRITE, NO READ  43
REWRITE           00
AT END            10
PAST END          46
```

A program must deal with each condition somewhere: in the statement's
own `AT END`, through a `FILE STATUS` item it tests, or in a `USE`
procedure (chapter 15).  When an error, other than at end, meets a
file with no `FILE STATUS` and no `USE` procedure, the run ends with
status 3 and a message naming the status and the file.  The at-end
condition is not an error: with no `AT END` phrase and no `USE`
procedure, the program goes on to the next statement, with status 10
in the `FILE STATUS` item if it has one, and the record area as it
was.

```{.cobol .run status="3" stderr="file error (status 35) nothere.dat"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. NO-STATUS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT IN-FILE ASSIGN TO 'nothere.dat'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  IN-FILE.
       01  IN-REC              PIC X(10).
       PROCEDURE DIVISION.
           DISPLAY 'BEFORE'.
           OPEN INPUT IN-FILE.
           DISPLAY 'NOT REACHED'.
           STOP RUN.
```

```{.output}
BEFORE
```

## Printed output

`WRITE ... ADVANCING` writes a file meant for a printer, or for a
program that treats a file as one.  `AFTER ADVANCING n LINES` moves
down n lines and then prints the record; `BEFORE ADVANCING n` prints
it and then moves down.  `PAGE` moves to the top of a new page, which
in the file is a form feed.  A `WRITE` without the phrase is `AFTER
ADVANCING 1 LINE`, so plain writes and advancing ones mix as a printer
would print them.

The file is laid out as a printer would print it: each line's newline
is written when the next movement happens.  A record printed on a line
that already holds one, as `AFTER ADVANCING 0 LINES` or a `BEFORE`
after an `AFTER` does, is written after a carriage return, so that a
printer or a terminal prints it over the first.  GnuCOBOL leaves out
the carriage return, putting the second record after the first.

### LINAGE

The `LINAGE` clause divides the file into logical pages:

```
LINAGE IS n LINES [WITH FOOTING AT f]
    [LINES AT TOP t] [LINES AT BOTTOM b]
```

Each page is t blank lines, a page body of n lines, and b blank
lines.  The special register `LINAGE-COUNTER` holds the line of the
page body the program is on, from 1.  A `WRITE` that reaches the
footing line f, or that would go past the page body, raises the
end-of-page condition, and its `AT END-OF-PAGE` phrase runs; a `WRITE`
past the end of the body goes on to the next page first.  A program
uses the phrase to print its footings and the next page's headings.
After `OPEN` the device stands on the first line of the body, so a
first `WRITE ... AFTER ADVANCING 1 LINE`, or a first `WRITE` with no
phrase, prints on the second.  Records are written as on any print
file: without their trailing spaces, and over a line already printed
after a carriage return.

GnuCOBOL lays a `LINAGE` file out one line higher than this: its `AFTER
n` writes the record after n-1 lines, and a `WRITE` with no phrase is
its `BEFORE 1`.  The layout here is the standard's, and the one the
CCVS-85 test programs require.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAGES.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PRINT-FILE ASSIGN TO 'pages.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT SHOW-FILE ASSIGN TO 'pages.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  PRINT-FILE
           LINAGE IS 4 LINES WITH FOOTING AT 4
               LINES AT TOP 1 LINES AT BOTTOM 1.
       01  PRINT-LINE          PIC X(12).
       FD  SHOW-FILE.
       01  SHOW-LINE           PIC X(12).
       WORKING-STORAGE SECTION.
       01  ITEM-NO             PIC 99.
       01  LINE-NO             PIC 99 VALUE 0.
       01  END-FLAG            PIC X VALUE 'N'.
       PROCEDURE DIVISION.
           OPEN OUTPUT PRINT-FILE.
           PERFORM VARYING ITEM-NO FROM 1 BY 1 UNTIL ITEM-NO > 6
               WRITE PRINT-LINE FROM ITEM-NO
                   AT END-OF-PAGE
                       DISPLAY 'END OF PAGE AFTER ' ITEM-NO
               END-WRITE
           END-PERFORM.
           CLOSE PRINT-FILE.
           OPEN INPUT SHOW-FILE.
           PERFORM UNTIL END-FLAG = 'Y'
               READ SHOW-FILE
                   AT END MOVE 'Y' TO END-FLAG
                   NOT AT END
                       ADD 1 TO LINE-NO
                       DISPLAY LINE-NO ' |' SHOW-LINE(1:8) '|'
               END-READ
           END-PERFORM.
           CLOSE SHOW-FILE.
           STOP RUN.
```

```{.output}
END OF PAGE AFTER 03
END OF PAGE AFTER 04
01 |        |
02 |        |
03 |01      |
04 |02      |
05 |03      |
06 |        |
07 |        |
08 |04      |
09 |05      |
10 |06      |
```

Each page here is six lines: a blank line at the top, four lines of
body, and a blank line at the bottom.  The device starts on line 1 of
the body, so item 1, written after advancing one line, is on line 2.
Item 3 is written on line 4, the footing, which raises the end-of-page
condition.  Item 4 would go past the body: that is the end of the page
too, and the device moves to the next page, where item 4 is written on
the first line of the body.  The second page's bottom margin is not
written, as the file is closed before the page is finished.

## Other forms

`CODE-SET IS alphabet-name` on a `SEQUENTIAL` file translates its
records as they are written and read.  With `ALPHABET name IS EBCDIC`
in SPECIAL-NAMES, the file holds EBCDIC (code page 037), and the
program sees the same characters it would in any other file.  Only
the characters EBCDIC has are carried correctly.

A `LINE SEQUENTIAL` file whose records are national (`PIC N`) holds
UTF-8 text: each record is converted on `WRITE` and `READ`.

COBOL 2002 added `START file-name FIRST` and `LAST` for a `SEQUENTIAL`
file, to go to either end of it, and `READ ... PREVIOUS`, to read
backwards; `READ PREVIOUS` needs fixed-length records.  `OPEN INPUT ... REVERSED`,
the 1985 way of reading backwards, is taken under `-std=85` only.

COBOL 2023's `DELETE FILE file-name` removes a closed file from the
host.  Its status is 00, or 05 when the file was not there.

```{.cobol .run opts="-std=2023"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DAY-FILES.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT DAY-FILE ASSIGN USING DAY-NAME
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS FS.
       DATA DIVISION.
       FILE SECTION.
       FD  DAY-FILE.
       01  DAY-LINE            PIC X(20).
       WORKING-STORAGE SECTION.
       01  FS                  PIC XX.
       01  DAY-NAME            PIC X(20).
       PROCEDURE DIVISION.
           MOVE 'monday.txt' TO DAY-NAME.
           OPEN OUTPUT DAY-FILE.
           WRITE DAY-LINE FROM 'MONDAY'.
           CLOSE DAY-FILE.
           MOVE 'tuesday.txt' TO DAY-NAME.
           OPEN OUTPUT DAY-FILE.
           WRITE DAY-LINE FROM 'TUESDAY'.
           CLOSE DAY-FILE.
           MOVE 'monday.txt' TO DAY-NAME.
           OPEN INPUT DAY-FILE.
           READ DAY-FILE END CONTINUE END-READ.
           DISPLAY FUNCTION TRIM(DAY-LINE).
           CLOSE DAY-FILE.
           DELETE FILE DAY-FILE.
           DISPLAY 'DELETE ' FS.
           DELETE FILE DAY-FILE.
           DISPLAY 'AGAIN  ' FS.
           MOVE SPACES TO DAY-NAME.
           OPEN INPUT DAY-FILE.
           DISPLAY 'NO NAME ' FS.
           STOP RUN.
```

```{.output}
MONDAY
DELETE 00
AGAIN  05
NO NAME 31
```

When a run ends, by `STOP RUN` or at the end of the main program, the
files still open are closed, so their last records reach the host.
