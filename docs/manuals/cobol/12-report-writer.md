# The Report Writer

A report is mostly bookkeeping: headings at the top of each page,
detail lines, a subtotal whenever a department or an account changes,
a grand total at the end, page numbers, and lines counted so nothing
falls off the bottom of the paper.  The Report Writer has the program
describe the report's lines once, in the REPORT SECTION, and then
produce it with three statements: `INITIATE`, `GENERATE` for each
detail, and `TERMINATE`.  Headings, footings, control breaks, sums and
page changes follow from the description.

## The parts of a report

The report is written to a print file, whose FD names it:

```
FD  file-name REPORT IS report-name.
```

The FD has no record description; the report's lines are its records.
One FD may name several reports (`REPORTS ARE report-1 report-2`),
whose lines then share the file.

In the REPORT SECTION, an RD entry describes the report as a whole,
and the 01 entries after it are its *report groups*:

```
RD  report-name
    [CONTROL IS [FINAL] data-name ...]
    [PAGE LIMIT IS n LINES
        [HEADING h] [FIRST DETAIL f] [LAST DETAIL l] [FOOTING g]].
```

`CONTROL` names the *control items*, data items outside the report,
most significant first, whose changes make *control breaks*.  `FINAL`
is a control above all of them that breaks only at the end.  `PAGE`
divides the report into pages of n lines: page headings from line h,
the body of the report from line f to line l, control footings down to
line g, and page footings below g.  A report without `PAGE` is one
long page.

Each report group has a type:

| Type | Printed |
|---|---|
| `REPORT HEADING` (`RH`) | once, at the start |
| `PAGE HEADING` (`PH`) | at the top of each page |
| `CONTROL HEADING` item or `FINAL` (`CH`) | at the start, and after each break in that control |
| `DETAIL` (`DE`) | by each `GENERATE` of it |
| `CONTROL FOOTING` item or `FINAL` (`CF`) | at each break in that control, and at the end |
| `PAGE FOOTING` (`PF`) | at the bottom of each page |
| `REPORT FOOTING` (`RF`) | once, at the end |

A group is made of lines, and a line of printable items:

```
01  [group-name] TYPE IS type [LINE ...] [NEXT GROUP ...].
    05  LINE {n | PLUS n | NEXT PAGE}.
        10  [name] COLUMN n PIC ...
                {VALUE literal | SOURCE identifier | SUM identifier ...}
                [GROUP INDICATE].
```

`LINE n` puts a line on line n of the page, `LINE PLUS n` n lines
below the last line printed; `LINE PLUS 0` prints over that line, its
characters replacing the ones there except where it has spaces.  `COLUMN n` puts an item's first
character in column n.  An item shows a `VALUE`, a `SOURCE` (any data
item, moved to the item's picture as by `MOVE` each time the line is
printed), or a `SUM`.  A group with one line may put `LINE` and the
items straight under the 01.

## A first report

`GENERATE` of a detail group does the work: it checks the control
items for a break, prints the footings and headings a break calls
for, adds the detail into the sums, starts a new page if the detail
will not fit, and prints the detail.  `TERMINATE` prints the last
footings.

```{.file name="pay.txt"}
MATHS ADA     0150
MATHS ALAN    0200
NAVY  GRACE   0300
NAVY  HOWARD  0125
NAVY  JOHN    0075
```

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PAYROLL.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PAY-FILE ASSIGN TO 'pay.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT REPORT-FILE ASSIGN TO 'report.txt'.
           SELECT SHOW-FILE ASSIGN TO 'report.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  PAY-FILE.
       01  PAY-REC.
           05  P-DEPT          PIC X(6).
           05  P-NAME          PIC X(8).
           05  P-AMOUNT        PIC 9(4).
       FD  REPORT-FILE REPORT IS PAY-REPORT.
       FD  SHOW-FILE.
       01  SHOW-LINE           PIC X(30).
       WORKING-STORAGE SECTION.
       01  DONE                PIC X VALUE 'N'.
       01  LINE-NO             PIC 99 VALUE 0.
       REPORT SECTION.
       RD  PAY-REPORT
           CONTROLS ARE FINAL P-DEPT
           PAGE LIMIT IS 12 LINES
               HEADING 1 FIRST DETAIL 3 LAST DETAIL 9 FOOTING 10.
       01  TYPE PAGE HEADING.
           05  LINE 1.
               10  COLUMN 1   PIC X(12) VALUE 'PAY BY DEPT'.
               10  COLUMN 20  PIC X(5) VALUE 'PAGE'.
               10  COLUMN 25  PIC Z9 SOURCE PAGE-COUNTER.
       01  TYPE CONTROL HEADING P-DEPT.
           05  LINE PLUS 1.
               10  COLUMN 1   PIC X(6) SOURCE P-DEPT.
       01  PAY-LINE TYPE DETAIL.
           05  LINE PLUS 1.
               10  COLUMN 3   PIC X(8) SOURCE P-NAME.
               10  COLUMN 14  PIC Z,ZZ9 SOURCE P-AMOUNT.
       01  TYPE CONTROL FOOTING P-DEPT.
           05  LINE PLUS 1.
               10  COLUMN 3   PIC X(5) VALUE 'TOTAL'.
               10  DEPT-TOTAL COLUMN 14  PIC Z,ZZ9 SUM P-AMOUNT.
       01  TYPE CONTROL FOOTING FINAL.
           05  LINE PLUS 2.
               10  COLUMN 1   PIC X(11) VALUE 'GRAND TOTAL'.
               10  COLUMN 14  PIC Z,ZZ9 SUM DEPT-TOTAL.
       01  TYPE PAGE FOOTING.
           05  LINE 11.
               10  COLUMN 10  PIC X(10) VALUE '- MORE -'.
       PROCEDURE DIVISION.
           OPEN INPUT PAY-FILE OUTPUT REPORT-FILE.
           INITIATE PAY-REPORT.
           PERFORM UNTIL DONE = 'Y'
               READ PAY-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END GENERATE PAY-LINE
               END-READ
           END-PERFORM.
           TERMINATE PAY-REPORT.
           CLOSE PAY-FILE REPORT-FILE.
           MOVE 'N' TO DONE.
           OPEN INPUT SHOW-FILE.
           PERFORM UNTIL DONE = 'Y'
               READ SHOW-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END
                       ADD 1 TO LINE-NO
                       DISPLAY LINE-NO ' |' SHOW-LINE(1:26) '|'
               END-READ
           END-PERFORM.
           CLOSE SHOW-FILE.
           STOP RUN.
```

```{.output}
01 |PAY BY DEPT        PAGE  1|
02 |                          |
03 |MATHS                     |
04 |  ADA          150        |
05 |  ALAN         200        |
06 |  TOTAL        350        |
07 |NAVY                      |
08 |  GRACE        300        |
09 |  HOWARD       125        |
10 |                          |
11 |         - MORE -         |
12 |                          |
13 |PAY BY DEPT        PAGE  2|
14 |                          |
15 |  JOHN          75        |
16 |  TOTAL        500        |
17 |                          |
18 |GRAND TOTAL    850        |
19 |                          |
20 |                          |
21 |                          |
22 |                          |
23 |         - MORE -         |
24 |                          |
```

Some things to notice:

- Each page is twelve lines, written out in full: the file holds
  blank lines, not form feeds.
- The first `GENERATE` printed the page heading and the heading for
  MATHS before the first detail.  When the department changed to NAVY,
  the next `GENERATE` printed MATHS's footing, then NAVY's heading.
- JOHN would have gone on line 10, past `LAST DETAIL 9`, so the page
  ended there: the page footing on line 11, then a new page and its
  heading.
- `SUM P-AMOUNT` adds the detail's amount into the department total
  at each `GENERATE`, and the total is set back to zero after its
  footing prints.  The final footing sums `DEPT-TOTAL`, the name the
  department total was given: sums roll up.
- In a control footing the control items hold their *previous*
  values, so a `SOURCE P-DEPT` there shows the department that ended,
  not the one that broke it.

`PAGE-COUNTER` and `LINE-COUNTER` are special registers of each
report: the page number, from 1, and the line last printed, or where
`NEXT GROUP` has moved it.  With more
than one report, they are qualified: `LINE-COUNTER OF report-name`.

## More clauses

`GROUP INDICATE` on an item of a detail group prints it only the
first time the group prints after a control break or a new page, so a
column of repeated values shows only its first.  `NEXT GROUP PLUS n`
on a group leaves n blank lines after it; `NEXT GROUP n` moves to line
n, or to line n of the next page if this one is past it; the next group
follows that line.  `NEXT GROUP NEXT PAGE` starts a new page.  On a control footing
it takes effect only at its own break, not when a higher control's
break runs through it.

`GENERATE report-name` instead of a detail group's name is *summary
reporting*: breaks are checked and sums are added, but no detail is
printed.  A report that is only totals is written that way.  If the
report has one detail group, its `USE BEFORE REPORTING` procedure and
the sums `UPON` it work as if it had been named.

Here both appear, in two reports on one file.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TWO-REPORTS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PAY-FILE ASSIGN TO 'pay.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT REPORT-FILE ASSIGN TO 'two.txt'.
           SELECT SHOW-FILE ASSIGN TO 'two.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  PAY-FILE.
       01  PAY-REC.
           05  P-DEPT          PIC X(6).
           05  P-NAME          PIC X(8).
           05  P-AMOUNT        PIC 9(4).
       FD  REPORT-FILE REPORTS ARE LIST-REPORT TOTAL-REPORT.
       FD  SHOW-FILE.
       01  SHOW-LINE           PIC X(30).
       WORKING-STORAGE SECTION.
       01  DONE                PIC X VALUE 'N'.
       01  ONE                 PIC 9 VALUE 1.
       REPORT SECTION.
       RD  LIST-REPORT CODE 'L ' CONTROL IS P-DEPT.
       01  LIST-LINE TYPE DETAIL LINE PLUS 1.
           05  COLUMN 1   PIC X(6) SOURCE P-DEPT GROUP INDICATE.
           05  COLUMN 8   PIC X(8) SOURCE P-NAME.
           05  COLUMN 17  PIC 9(4) SOURCE P-AMOUNT.
       01  TYPE CONTROL FOOTING P-DEPT NEXT GROUP PLUS 1.
           05  LINE PLUS 1.
               10  COLUMN 8   PIC X(6) VALUE 'PEOPLE'.
               10  COLUMN 19  PIC Z9 SUM ONE.
       RD  TOTAL-REPORT CODE 'T ' CONTROL IS P-DEPT.
       01  TOTAL-DETAIL TYPE DETAIL LINE PLUS 1.
           05  COLUMN 1   PIC X VALUE 'X'.
       01  TYPE CONTROL FOOTING P-DEPT LINE PLUS 1.
           05  COLUMN 1   PIC X(6) SOURCE P-DEPT.
           05  COLUMN 8   PIC ZZ,ZZ9 SUM P-AMOUNT.
       PROCEDURE DIVISION.
           OPEN INPUT PAY-FILE OUTPUT REPORT-FILE.
           INITIATE LIST-REPORT TOTAL-REPORT.
           PERFORM UNTIL DONE = 'Y'
               READ PAY-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END
                       GENERATE LIST-LINE
                       GENERATE TOTAL-REPORT
               END-READ
           END-PERFORM.
           TERMINATE LIST-REPORT TOTAL-REPORT.
           CLOSE PAY-FILE REPORT-FILE.
           MOVE 'N' TO DONE.
           OPEN INPUT SHOW-FILE.
           PERFORM UNTIL DONE = 'Y'
               READ SHOW-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END DISPLAY '|' SHOW-LINE(1:22) '|'
               END-READ
           END-PERFORM.
           CLOSE SHOW-FILE.
           STOP RUN.
```

```{.output}
|L MATHS  ADA      0150|
|L        ALAN     0200|
|L        PEOPLE      2|
|L                     |
|L NAVY   GRACE    0300|
|T MATHS     350       |
|L        HOWARD   0125|
|L        JOHN     0075|
|L        PEOPLE      3|
|T NAVY      500       |
```

Each report prints when its own groups come due, so their lines are
mixed in the file: MATHS's total is printed by the `GENERATE` that
follows GRACE's line, which is the first to see NAVY.  The `CODE`
clause puts its two characters at the start of every line of its
report, so the lines can be sorted apart later; it applies to every
report of the file or to none.  The blank line `NEXT GROUP PLUS 1` asks for
after NAVY's count is not written: a report without `PAGE` moves the
paper only when its next line prints, and the list printed none.  A
`SUM` counts what it is given, so summing an item of value 1 counts
the details.  GnuCOBOL prints MATHS and NAVY on every line of the
list, ignoring `GROUP INDICATE` here.

## USE BEFORE REPORTING

A declarative section can run just before a group prints:

```
DECLARATIVES.
section-name SECTION.
    USE BEFORE REPORTING group-name.
paragraph.
    statements
END DECLARATIVES.
```

The section can change what the group's `SOURCE` items will show, and
`SUPPRESS PRINTING` in it stops the group from printing this time.  A
suppressed control footing still adds its sums upward and sets them
back to zero.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BIG-DEPTS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PAY-FILE ASSIGN TO 'pay.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT REPORT-FILE ASSIGN TO 'big.txt'.
           SELECT SHOW-FILE ASSIGN TO 'big.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  PAY-FILE.
       01  PAY-REC.
           05  P-DEPT          PIC X(6).
           05  P-NAME          PIC X(8).
           05  P-AMOUNT        PIC 9(4).
       FD  REPORT-FILE REPORT IS BIG-REPORT.
       FD  SHOW-FILE.
       01  SHOW-LINE           PIC X(30).
       WORKING-STORAGE SECTION.
       01  DONE                PIC X VALUE 'N'.
       REPORT SECTION.
       RD  BIG-REPORT CONTROLS ARE FINAL P-DEPT.
       01  DEPT-FOOT TYPE CONTROL FOOTING P-DEPT LINE PLUS 1.
           05  COLUMN 1   PIC X(6) SOURCE P-DEPT.
           05  DEPT-SUM COLUMN 8 PIC ZZ,ZZ9 SUM P-AMOUNT.
       01  TYPE CONTROL FOOTING FINAL LINE PLUS 1.
           05  COLUMN 1   PIC X(5) VALUE 'ALL'.
           05  COLUMN 8   PIC ZZ,ZZ9 SUM DEPT-SUM.
       PROCEDURE DIVISION.
       DECLARATIVES.
       SMALL-DEPTS SECTION.
           USE BEFORE REPORTING DEPT-FOOT.
       CHECK-SIZE.
           IF DEPT-SUM < 400
               SUPPRESS PRINTING
           END-IF.
       END DECLARATIVES.
       MAIN SECTION.
       BEGIN.
           OPEN INPUT PAY-FILE OUTPUT REPORT-FILE.
           INITIATE BIG-REPORT.
           PERFORM UNTIL DONE = 'Y'
               READ PAY-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END GENERATE BIG-REPORT
               END-READ
           END-PERFORM.
           TERMINATE BIG-REPORT.
           CLOSE PAY-FILE REPORT-FILE.
           MOVE 'N' TO DONE.
           OPEN INPUT SHOW-FILE.
           PERFORM UNTIL DONE = 'Y'
               READ SHOW-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END DISPLAY '|' SHOW-LINE(1:15) '|'
               END-READ
           END-PERFORM.
           CLOSE SHOW-FILE.
           STOP RUN.
```

```{.output}
|NAVY      500  |
|ALL       850  |
```

MATHS's footing was suppressed, and its 350 still reached the final
total.  A sum counter with a data-name, as `DEPT-SUM` here, can be
read by the program like any numeric item.

## COBOL 2002 additions

COBOL 2002 added these to report groups, taken under `-std=2002` and
later:

- `COLUMN RIGHT n` ends the item at column n, and `COLUMN CENTER n`
  centres it on column n; `COLUMN LEFT n` is the plain form.
  `COLUMN PLUS n` puts the item n columns after the last one printed
  on the line.
- `PRESENT WHEN condition` on an item, a line or a group prints it
  only when the condition is true.
- `OCCURS` on an item or a line repeats it, with `STEP` for the
  distance between repetitions and `VARYING` for a counter that steps
  with them; a line may also have several numbers, `LINES 5 7 9`.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. FLAGS.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PAY-FILE ASSIGN TO 'pay.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT REPORT-FILE ASSIGN TO 'flags.txt'.
           SELECT SHOW-FILE ASSIGN TO 'flags.txt'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  PAY-FILE.
       01  PAY-REC.
           05  P-DEPT          PIC X(6).
           05  P-NAME          PIC X(8).
           05  P-AMOUNT        PIC 9(4).
       FD  REPORT-FILE REPORT IS FLAG-REPORT.
       FD  SHOW-FILE.
       01  SHOW-LINE           PIC X(30).
       WORKING-STORAGE SECTION.
       01  DONE                PIC X VALUE 'N'.
       REPORT SECTION.
       RD  FLAG-REPORT.
       01  TYPE REPORT HEADING LINE PLUS 1.
           05  COLUMN CENTER 12 PIC X(14) VALUE 'LARGE PAYMENTS'.
       01  PAY-LINE TYPE DETAIL LINE PLUS 1.
           05  COLUMN 1         PIC X(8) SOURCE P-NAME.
           05  COLUMN RIGHT 14  PIC Z,ZZ9 SOURCE P-AMOUNT.
           05  COLUMN 16        PIC X(3) VALUE '<<<'
                   PRESENT WHEN P-AMOUNT > 175.
       PROCEDURE DIVISION.
           OPEN INPUT PAY-FILE OUTPUT REPORT-FILE.
           INITIATE FLAG-REPORT.
           PERFORM UNTIL DONE = 'Y'
               READ PAY-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END GENERATE PAY-LINE
               END-READ
           END-PERFORM.
           TERMINATE FLAG-REPORT.
           CLOSE PAY-FILE REPORT-FILE.
           MOVE 'N' TO DONE.
           OPEN INPUT SHOW-FILE.
           PERFORM UNTIL DONE = 'Y'
               READ SHOW-FILE
                   AT END MOVE 'Y' TO DONE
                   NOT AT END DISPLAY '|' SHOW-LINE(1:19) '|'
               END-READ
           END-PERFORM.
           CLOSE SHOW-FILE.
           STOP RUN.
```

```{.output}
|     LARGE PAYMENTS|
|ADA        150     |
|ALAN       200 <<< |
|GRACE      300 <<< |
|HOWARD     125     |
|JOHN        75     |
```

## Where the output differs from GnuCOBOL

Where the standard and GnuCOBOL 4 disagree, this compiler follows the
standard:

- A report footing goes in the footing area of the last page when it
  fits there; GnuCOBOL always starts a new page for it.
- `LINE n NEXT PAGE` on a detail starts a new page even when the page
  already has body groups on it; GnuCOBOL ignores it then.
- A sum with `UPON detail-name` adds only when that detail is
  generated; GnuCOBOL adds at every `GENERATE`.
- A sum counter is set to zero when its footing has been processed,
  `TERMINATE` included; GnuCOBOL keeps the last value.
- On a report without `PAGE`, `LINE-COUNTER` counts the lines used;
  GnuCOBOL keeps it at 0.
