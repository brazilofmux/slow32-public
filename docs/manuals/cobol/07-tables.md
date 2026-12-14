# Tables

A table is an item repeated: the `OCCURS` clause on a data
description entry makes that entry, and everything under it, occur a
number of times.  This chapter covers how tables are described and
referenced, indexes, `SEARCH`, tables whose size changes, and sorting
a table in place.

## OCCURS and subscripts

```
level name ... OCCURS n TIMES
    [{ASCENDING | DESCENDING} KEY IS key-name ...] ...
    [INDEXED BY index-name ...]
```

`OCCURS` may not be written at level 01, 66, 77 or 88; a table is
always part of a record.  An element is referenced with a subscript in
parentheses, counted from 1: an integer literal, a numeric item, an
index-name, or a data-name or index-name plus or minus an integer
literal, such as `RATE(RX - 1)`.  COBOL 2002 allows any arithmetic
expression.  A table inside a table takes one subscript for each
level, outermost first, `GRID-CELL(R, C)`; seven levels is the limit.
An item under the table's entry is subscripted like the entry.

An intrinsic function that takes a list of arguments takes a whole
table, or a row or column of one, with `ALL` in place of a subscript
(1989): `FUNCTION SUM(GRID-CELL(ALL, 2))` adds the second column.

A table can be given its contents by redefining a list of `FILLER`
items that have values, as below; `VALUE` on the entry itself gives
every occurrence the same value.  COBOL 2002 can also give the
elements different values; that is the next section.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TABLES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  MONTH-NAMES.
           05  FILLER          PIC X(9) VALUE 'JANUARY'.
           05  FILLER          PIC X(9) VALUE 'FEBRUARY'.
           05  FILLER          PIC X(9) VALUE 'MARCH'.
       01  MONTH-TABLE REDEFINES MONTH-NAMES.
           05  MONTH-NAME      PIC X(9) OCCURS 3 TIMES.
       01  GRID.
           05  GRID-ROW        OCCURS 2 TIMES.
               10  GRID-CELL   PIC 99 OCCURS 3 TIMES.
       01  COUNTS.
           05  CNT             PIC 99 OCCURS 4 TIMES VALUE 5.
       01  R                   PIC 9.
       01  C                   PIC 9.
       01  RESULT              PIC ZZ9.
       PROCEDURE DIVISION.
           DISPLAY MONTH-NAME(2) '|' MONTH-NAME(3).
           PERFORM FILL-CELL
               VARYING R FROM 1 BY 1 UNTIL R > 2
                 AFTER C FROM 1 BY 1 UNTIL C > 3.
           DISPLAY GRID.
           DISPLAY GRID-CELL(2, 3) ' ' GRID-ROW(1).
           MOVE 1 TO R.
           DISPLAY GRID-CELL(R + 1, 1).
           COMPUTE RESULT = FUNCTION SUM(GRID-CELL(ALL, 2)).
           DISPLAY 'COLUMN 2 ADDS TO ' RESULT.
           COMPUTE RESULT = FUNCTION MAX(GRID-CELL(2, ALL)).
           DISPLAY 'ROW 2 PEAKS AT   ' RESULT.
           DISPLAY COUNTS.
           INITIALIZE COUNTS.
           DISPLAY COUNTS.
           STOP RUN.
       FILL-CELL.
           COMPUTE GRID-CELL(R, C) = R * 10 + C.
```

```{.output}
FEBRUARY |MARCH    
111213212223
23 111213
21
COLUMN 2 ADDS TO  34
ROW 2 PEAKS AT    23
05050505
00000000
```

A subscript written as a literal is checked when the program is
compiled: `CNT(5)` is refused.  A computed one is checked when the
program runs only if `EC-BOUND-SUBSCRIPT` is checked (chapter 15);
unchecked, an element outside the table is undefined, and the
statement reads or writes whatever lies there.

```{.cobol .run opts="-std=2002" status="3" stderr="EC-BOUND-SUBSCRIPT"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SUBSCRIPTS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  T.
           05  V               PIC 9 OCCURS 3 VALUE 7.
       01  I                   PIC 9 VALUE 4.
       PROCEDURE DIVISION.
       >>TURN EC-BOUND-SUBSCRIPT CHECKING ON
           MOVE 1 TO V(I).
           DISPLAY 'NOT REACHED'.
           STOP RUN.
```

```{.output}
```

## Values by occurrence

COBOL 2002 adds a form of `VALUE` for an entry in a table, giving
its elements values one by one:

```
VALUE[S] {literal ... FROM (subscript ...) [TO (subscript ...)]} ...
```

The subscripts are integer literals, one for each `OCCURS` over the
entry and its own, as a reference would write them.  The literals go
into the elements in order from the `FROM` element, the last
subscript varying fastest.  When they run out they are used again from
the first, up to the `TO` element, or to the end of the table when
there is no `TO` phrase.  A later phrase replaces what an earlier one
put in an element.  An element that no phrase reaches starts as an
item without a `VALUE` would.  `INITIALIZE ... TO VALUE` gives each
element its own literal again, and leaves alone an element that has
none.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BY-OCCURRENCE.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  DAYS-TABLE.
           05  DAY-NAME        PIC X(3) OCCURS 7 TIMES
               VALUES ARE 'MON' 'TUE' 'WED' 'THU' 'FRI' FROM (1)
                          'SAT' 'SUN' FROM (6).
       01  STRIPES.
           05  STRIPE          PIC X OCCURS 9 VALUE 'R' 'W' FROM (1).
       01  GRID.
           05  GRID-ROW        OCCURS 3 TIMES.
               10  CELL        PIC 99 OCCURS 4 TIMES
                   VALUE 1 2 FROM (1 2) TO (2 3)
                         99 FROM (3 1) TO (3 2).
       01  I                   PIC 9.
       PROCEDURE DIVISION.
           DISPLAY DAYS-TABLE.
           DISPLAY STRIPES.
           DISPLAY GRID.
           MOVE ALL '*' TO DAYS-TABLE.
           MOVE 6 TO I.
           INITIALIZE DAY-NAME(I) ALL TO VALUE.
           DISPLAY DAYS-TABLE.
           STOP RUN.
```

```{.output}
MONTUEWEDTHUFRISATSUN
RWRWRWRWR
000102010201020099990000
***************SAT***
```

`MON` through `FRI` would go round again into elements 6 and 7, but
the second phrase puts `SAT` and `SUN` there.  In the grid, elements
(1, 1), (2, 4) and the end of the last row are reached by no phrase and start
at zero.  This form of `VALUE` is not taken in a table of `OCCURS
DYNAMIC`.

## Indexes

`INDEXED BY` names one or more indexes for the table.  An index is not
a data item: it holds an occurrence of its table, and is used as a
subscript, set with `SET`, varied by `PERFORM VARYING` and `SEARCH`,
and compared in conditions.  It cannot be displayed or moved; `SET`
an integer item from it instead.  `USAGE INDEX` describes a data item
that can hold an index's value, to save and restore it.

```
SET index ... TO {index | integer item | literal}
SET index ... {UP | DOWN} BY {integer item | literal}
SET integer item ... TO index
```

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. INDEXES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  T.
           05  V               PIC X OCCURS 5 INDEXED BY X1 X2.
       01  N                   PIC 9.
       01  SAVED               USAGE INDEX.
       PROCEDURE DIVISION.
           MOVE 'ABCDE' TO T.
           SET X1 TO 2.
           SET X2 TO X1.
           SET X2 UP BY 2.
           DISPLAY V(X1) V(X2) V(X1 + 1) V(X2 - 3).
           SET SAVED TO X2.
           SET X1 TO SAVED.
           SET N TO X1.
           DISPLAY N.
           PERFORM VARYING X1 FROM 5 BY -1 UNTIL X1 < 1
               DISPLAY V(X1) WITH NO ADVANCING
           END-PERFORM.
           DISPLAY ' '.
           STOP RUN.
```

```{.output}
BDCA
4
EDCBA 
```

## SEARCH and SEARCH ALL

`SEARCH` looks through a table from the occurrence its first index
holds, one occurrence at a time, until a `WHEN` condition is true or
the table ends:

```
SEARCH table [VARYING {index | item}]
    [AT END statements]
    WHEN condition statements ...
END-SEARCH
```

The program sets the index first, usually to 1.  When a `WHEN` is
true its statements run, and the index is left on that occurrence;
when none is, the `AT END` statements run.  `VARYING` steps another
index, or an integer item, along with it.

`SEARCH ALL` is a binary search of the whole table.  The table needs a
`KEY` phrase in its `OCCURS` clause and an index, and its elements
must be in that key's order; if they are not, which element it finds
is undefined.  Each `WHEN` condition is an equality between a key and
a value, joined by `AND`, the keys taken from the most significant.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SEARCHES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  RATES-DATA          PIC X(42) VALUE
           'AUD0065CAD0073EUR0108GBP0127JPY0007USD0100'.
       01  RATES REDEFINES RATES-DATA.
           05  RATE            OCCURS 6 TIMES
                               ASCENDING KEY IS RATE-CODE
                               INDEXED BY RX.
               10  RATE-CODE   PIC XXX.
               10  RATE-VALUE  PIC 9V999.
       01  COLORS.
           05  COLOR-ENTRY     PIC X(6) OCCURS 4 TIMES
                               INDEXED BY CX.
       01  WANTED              PIC XXX.
       01  N                   PIC 9.
       PROCEDURE DIVISION.
           MOVE 'RED   GREEN BLUE  WHITE ' TO COLORS.
           SET CX TO 1.
           SEARCH COLOR-ENTRY
               AT END DISPLAY 'NO BLUE'
               WHEN COLOR-ENTRY(CX) = 'BLUE'
                   SET N TO CX
                   DISPLAY 'BLUE IS ENTRY ' N
           END-SEARCH.
           MOVE 'GBP' TO WANTED.
           SEARCH ALL RATE
               AT END DISPLAY 'NO RATE FOR ' WANTED
               WHEN RATE-CODE(RX) = WANTED
                   DISPLAY WANTED ' ' RATE-VALUE(RX)
           END-SEARCH.
           MOVE 'XYZ' TO WANTED.
           SEARCH ALL RATE
               AT END DISPLAY 'NO RATE FOR ' WANTED
               WHEN RATE-CODE(RX) = WANTED
                   DISPLAY WANTED ' ' RATE-VALUE(RX)
           END-SEARCH.
           STOP RUN.
```

```{.output}
BLUE IS ENTRY 3
GBP 0.127
NO RATE FOR XYZ
```

## Tables of varying size

`OCCURS m TO n TIMES DEPENDING ON item` describes a table whose
current number of occurrences is the item's value, between *m* and
*n*.  The record's size follows it: a `MOVE` or `DISPLAY` of the
record, `FUNCTION LENGTH`, `SEARCH` and an `ALL` subscript take only
the occurrences there are now.  Storage is always kept for *n*.  Such
a table comes last in its record, and only items under it may follow
it.

COBOL 2014 adds tables with no fixed size:

```
OCCURS DYNAMIC [CAPACITY IN cap-name] [FROM m] [TO n] [INITIALIZED]
```

A dynamic table grows when the program stores into an element past
its end, and the elements in between are made too; `cap-name` holds
the current number, and `SET cap-name UP BY`, `DOWN BY` or `TO`
changes it.  With `INITIALIZED` new elements start at their `VALUE`s,
otherwise at spaces and zeros.  The limit is 16,777,215 elements.
Reading an element past the end is `EC-BOUND-SUBSCRIPT`.  A dynamic
table may not be in the file section, and in this release it may not
be inside another table.

```{.cobol .run opts="-std=2014"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DYNAMIC-TABLE.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  NAMES.
           05  NAME-ENTRY      PIC X(8) OCCURS DYNAMIC
                               CAPACITY IN NAME-COUNT
                               INITIALIZED.
       01  I                   PIC 99.
       PROCEDURE DIVISION.
           DISPLAY 'CAPACITY ' NAME-COUNT.
           MOVE 'ADA' TO NAME-ENTRY(1).
           MOVE 'GRACE' TO NAME-ENTRY(3).
           DISPLAY 'CAPACITY ' NAME-COUNT.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > NAME-COUNT
               DISPLAY I ' [' NAME-ENTRY(I) ']'
           END-PERFORM.
           SET NAME-COUNT DOWN BY 1.
           DISPLAY 'CAPACITY ' NAME-COUNT.
           STOP RUN.
```

```{.output}
CAPACITY 0000000000
CAPACITY 0000000003
01 [ADA     ]
02 [        ]
03 [GRACE   ]
CAPACITY 0000000002
```

## Sorting a table

COBOL 2002 sorts a table in place:

```
SORT table [ON {ASCENDING | DESCENDING} KEY [key-name] ...] ...
    [WITH DUPLICATES IN ORDER]
    [COLLATING SEQUENCE IS alphabet-name]
```

The keys are items in the element.  With no key-name after `KEY`, the
whole element is the key; with no `KEY` phrase at all, the keys are
those of the table's `OCCURS` clause.  A table with `DEPENDING ON` is
sorted to its current size.  s32-cobc keeps equal elements in the
order they had, with `DUPLICATES` or without.  `SORT` of files is
chapter 11.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. VARYING-TABLE.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  ITEM-COUNT          PIC 99 VALUE 0.
       01  ORDER-REC.
           05  ORDER-ID        PIC X(4) VALUE 'A100'.
           05  ORDER-LINE      OCCURS 1 TO 10 TIMES
                               DEPENDING ON ITEM-COUNT.
               10  LINE-QTY    PIC 999.
               10  LINE-SKU    PIC X(5).
       01  SCORES.
           05  SCORE           PIC 999 OCCURS 6 TIMES.
       01  TOTAL               PIC ZZZ9.
       PROCEDURE DIVISION.
           MOVE 3 TO ITEM-COUNT.
           MOVE 5 TO LINE-QTY(1). MOVE 'BOLTS' TO LINE-SKU(1).
           MOVE 12 TO LINE-QTY(2). MOVE 'NUTS' TO LINE-SKU(2).
           MOVE 9 TO LINE-QTY(3). MOVE 'WASHR' TO LINE-SKU(3).
           DISPLAY FUNCTION LENGTH(ORDER-REC) ' [' ORDER-REC ']'.
           SORT ORDER-LINE DESCENDING KEY LINE-QTY.
           MOVE 2 TO ITEM-COUNT.
           DISPLAY FUNCTION LENGTH(ORDER-REC) ' [' ORDER-REC ']'.
           COMPUTE TOTAL = FUNCTION SUM(LINE-QTY(ALL)).
           DISPLAY 'TOTAL ' TOTAL.
           MOVE '042007093018055061' TO SCORES.
           SORT SCORE DESCENDING.
           DISPLAY SCORES.
           STOP RUN.
```

```{.output}
28 [A100005BOLTS012NUTS 009WASHR]
20 [A100012NUTS 009WASHR]
TOTAL   21
093061055042018007
```
