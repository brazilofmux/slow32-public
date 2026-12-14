# The Procedure Division

This chapter covers the procedure division's structure, conditions,
the statements that choose and repeat, the ways a run ends, `MOVE`
and `INITIALIZE`, arithmetic and its rounding, and `ACCEPT` and
`DISPLAY` on the standard streams.  Strings are chapter 6, tables
chapter 7, files chapters 9 to 11, and `CALL` chapter 14.

## Sections, paragraphs and sentences

```
PROCEDURE DIVISION [USING ...] [RETURNING ...].
[DECLARATIVES. ... END DECLARATIVES.]
[section-name SECTION.]
paragraph-name.
    statement ... .
```

A paragraph is a name and the sentences after it, up to the next
paragraph or section.  A section is a run of paragraphs, named so that
`PERFORM` can run them all.  A sentence is one or more statements
ending in a period.

A conditional statement (`IF`, `EVALUATE`, a statement with `AT END`
or `ON SIZE ERROR`) runs to its scope terminator (`END-IF`,
`END-EVALUATE`, `END-ADD` and the rest) or to the period, whichever
comes first.  COBOL 74 had only the period, and a program written
for it ends a nested `IF` there.  The terminators are COBOL 85's, and
let a conditional statement stand inside another.  `CONTINUE` is a
statement that does nothing, for a branch that must hold one.

`DECLARATIVES` hold the procedures that run when an I-O error or an
exception occurs (chapters 9 and 15).

## Conditions

| Condition | True when |
|---|---|
| `a = b`, `<`, `>`, `<=`, `>=`, `NOT =`, also spelled `IS EQUAL TO` and the like | the relation holds |
| `item IS [NOT] NUMERIC`, `ALPHABETIC`, `ALPHABETIC-LOWER`, `ALPHABETIC-UPPER`, or a `CLASS` of `SPECIAL-NAMES` | every character is of the class |
| `item IS [NOT] POSITIVE`, `NEGATIVE`, `ZERO` | the value's sign |
| a condition-name | its item holds one of its values |
| a switch's condition-name | the switch is in that state (chapter 3) |
| `NOT`, `AND`, `OR`, parentheses | as in logic; `NOT` binds first, then `AND`, then `OR` |

Numbers compare by value, whatever their usages.  Two alphanumeric
operands compare character by character in the program's collating
sequence, the shorter padded with spaces, so `'SMITH'` equals
`'SMITH   '`.  A number compared with an alphanumeric item compares as
its digits.

A combined condition may leave out a subject and relation that repeat:
`B > 10 AND < 50` is `B > 10 AND B < 50`.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CONDS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  A               PIC S9(3) VALUE -5.
       01  B               PIC 9(3) VALUE 40.
       01  NAME            PIC X(8) VALUE 'SMITH'.
       01  CODE-X          PIC X(3) VALUE '12A'.
       PROCEDURE DIVISION.
           IF A IS NEGATIVE AND B IS POSITIVE
               DISPLAY 'SIGNS'
           END-IF.
           IF NAME IS ALPHABETIC AND CODE-X IS NOT NUMERIC
               DISPLAY 'CLASSES'
           END-IF.
           IF B > 10 AND < 50 AND NOT = 45
               DISPLAY 'ABBREVIATED'
           END-IF.
           IF NAME = 'SMITH'
               DISPLAY 'PADDED COMPARE'
           END-IF.
           IF NOT (A > 0 OR B < 0)
               DISPLAY 'NOT'
           END-IF.
           STOP RUN.
```

```{.output}
SIGNS
CLASSES
ABBREVIATED
PADDED COMPARE
NOT
```

## IF and EVALUATE

```
IF condition [THEN] statements [ELSE statements] [END-IF]
```

`EVALUATE` chooses among several cases.  Its subjects, separated by
`ALSO`, are compared with the objects of each `WHEN` in turn, and the
first `WHEN` whose objects all match runs.  A subject may be an
item, an expression, `TRUE` or `FALSE`; an object may be a value, a
range `a THRU b`, a condition (against `TRUE` or `FALSE`), `ANY`, or
`NOT` before any of these.  `WHEN OTHER` runs when none matched.  Two
`WHEN`s in a row share the statements of the second.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. EVALS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  AGE             PIC 99.
       01  MEMBER          PIC X.
       01  I               PIC 9.
       PROCEDURE DIVISION.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 4
               EVALUATE I
                   WHEN 1 MOVE 15 TO AGE MOVE 'Y' TO MEMBER
                   WHEN 2 MOVE 30 TO AGE MOVE 'Y' TO MEMBER
                   WHEN 3 MOVE 70 TO AGE MOVE 'N' TO MEMBER
                   WHEN OTHER MOVE 40 TO AGE MOVE 'N' TO MEMBER
               END-EVALUATE
               EVALUATE TRUE ALSO MEMBER
                   WHEN AGE < 18 ALSO ANY
                       DISPLAY AGE ' CHILD'
                   WHEN AGE >= 65 ALSO 'N'
                       DISPLAY AGE ' SENIOR'
                   WHEN AGE >= 18 ALSO 'Y'
                       DISPLAY AGE ' MEMBER'
                   WHEN OTHER
                       DISPLAY AGE ' GUEST'
               END-EVALUATE
           END-PERFORM.
           STOP RUN.
```

```{.output}
15 CHILD
30 MEMBER
70 SENIOR
40 GUEST
```

## PERFORM

`PERFORM` runs a paragraph or section, or a range of them
(`PERFORM A THRU B`), and comes back; or, written inline, the
statements up to `END-PERFORM`.  Either form may repeat:

| Phrase | Repeats |
|---|---|
| `n TIMES` | *n* times |
| `UNTIL condition` | until the condition is true, tested before each time, or after with `WITH TEST AFTER` |
| `VARYING i FROM a BY b UNTIL condition` | stepping *i*; `AFTER j FROM ...` nests a loop inside it, as many deep as wanted |
| `UNTIL EXIT` | (2023, taken from `-std=2002`) until an `EXIT PERFORM` leaves it |

Inside an inline `PERFORM`, `EXIT PERFORM` (2002) leaves the loop and
`EXIT PERFORM CYCLE` ends this time round.  In COBOL 85 an inline
`PERFORM VARYING` has no `AFTER` phrase; COBOL 2002 allows one.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PERFORMS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  I               PIC 9.
       01  J               PIC 9.
       01  N               PIC 99 VALUE 0.
       PROCEDURE DIVISION.
       MAIN-LINE.
           PERFORM STEP-A THRU STEP-B.
           PERFORM STEP-B 2 TIMES.
           PERFORM SHOW-PAIR VARYING I FROM 1 BY 1 UNTIL I > 2
                   AFTER J FROM 1 BY 1 UNTIL J > 2.
           PERFORM WITH TEST AFTER UNTIL N > 3
               ADD 2 TO N
           END-PERFORM.
           DISPLAY 'N=' N.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 5
               IF I = 2
                   EXIT PERFORM CYCLE
               END-IF
               IF I = 4
                   EXIT PERFORM
               END-IF
               DISPLAY 'I=' I
           END-PERFORM.
           STOP RUN.
       STEP-A.
           DISPLAY 'A'.
       STEP-B.
           DISPLAY 'B'.
       SHOW-PAIR.
           DISPLAY I J.
```

```{.output}
A
B
B
B
11
12
21
22
N=04
I=1
I=3
```

COBOL 2023 also has an exception-checking `PERFORM`, whose `WHEN`
phrases take the exceptions its statements raise; s32-cobc takes it
from `-std=2002`, and chapter 15 describes it.

When control falls into the end of a paragraph that a `PERFORM` is
running, it returns there.  When it reaches the end of a paragraph
no `PERFORM` is running, it goes on into the next.  A `PERFORM` of a
range that is already under way, from inside it, is undefined by the
standard.  s32-cobc treats the range under way as abandoned, as if it
had been left by `GO TO`, so control does not come back to the earlier
`PERFORM`: a paragraph that performs itself returns once, to the
innermost `PERFORM`, and the next time it reaches its end it goes on
into the paragraph after it.  GnuCOBOL instead returns to
each in turn.  A paragraph that should repeat itself wants a loop, or a
`RECURSIVE` program (chapter 14).

## GO TO, EXIT and ALTER

`GO TO paragraph` sends control there for good.  `GO TO p1 p2 ...
DEPENDING ON n` goes to the *n*th, and on to the next statement when
*n* is out of range.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BRANCHES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  CHOICE          PIC 9.
       PROCEDURE DIVISION.
       START-HERE.
           MOVE 2 TO CHOICE.
           GO TO ONE TWO THREE DEPENDING ON CHOICE.
           DISPLAY 'OUT OF RANGE'.
           GO TO FINISH.
       ONE.
           DISPLAY 'ONE'.
           GO TO FINISH.
       TWO.
           DISPLAY 'TWO'.
       THREE.
           DISPLAY 'THREE, FALLEN INTO'.
       FINISH.
           STOP RUN.
```

```{.output}
TWO
THREE, FALLEN INTO
```

`EXIT` alone, in a paragraph by itself, does nothing: it gives a
`PERFORM ... THRU` a place to end.  COBOL 2002 added `EXIT PARAGRAPH`
and `EXIT SECTION`, which go to the end of the paragraph or section
they are in.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. EXITS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  N               PIC 9 VALUE 0.
       PROCEDURE DIVISION.
       MAIN-PART SECTION.
       FIRST-STEP.
           PERFORM WORK-PART.
           DISPLAY 'BACK, N=' N.
           STOP RUN.
       WORK-PART SECTION.
       W1.
           ADD 1 TO N.
           IF N = 1
               EXIT PARAGRAPH
           END-IF.
           DISPLAY 'NOT REACHED'.
       W2.
           ADD 1 TO N.
           EXIT SECTION.
       W3.
           DISPLAY 'NOT REACHED EITHER'.
```

```{.output}
BACK, N=2
```

`ALTER p1 TO PROCEED TO p2` changes the `GO TO` that is the whole of
paragraph *p1* to go to *p2*.  It is obsolete in COBOL 85, deleted in
2002, taken under `-std=85` and refused under the later switches;
`-warn-74` names it.

## Ending a run

| Statement | Does |
|---|---|
| `STOP RUN` | ends the run unit; the exit status is `RETURN-CODE` |
| `STOP RUN WITH ERROR STATUS n` / `NORMAL STATUS` | (2002) ends the run with status *n*, or 0 |
| `GOBACK` | returns to the caller, or ends the run in the main program |
| `EXIT PROGRAM` | returns to the caller; in the main program it does nothing, and the next statement runs |
| `STOP literal` | writes the literal and goes on; obsolete in 85, deleted in 2002 |

Chapter 2 gives the exit status of a run, and chapter 14 what a called
program's `GOBACK` and `EXIT PROGRAM` return.

## MOVE

`MOVE a TO b c ...` copies *a* into each receiver, converting it to
the receiver's category:

- **Alphanumeric to alphanumeric:** from the left, padded with spaces
  or cut on the right; `JUSTIFIED RIGHT` reverses both.
- **Numeric to numeric:** aligned on the decimal point, with digits
  that do not fit lost at either end, and the sign kept only when the
  receiver is signed.  No `ROUNDED`: a `MOVE` truncates.
- **Numeric to numeric-edited:** aligned and then edited (chapter 4).
- **Alphanumeric to numeric:** the characters read as an unsigned
  integer.
- **Numeric to alphanumeric:** an integer's digits as characters,
  with no sign.  A number with a fraction cannot be moved there.
- **Group items:** moved as alphanumeric, byte for byte, whatever is
  inside them.

`MOVE CORRESPONDING a TO b` moves each item of group *a* to the item
of the same name in group *b*, wherever it sits within it.  `INITIALIZE`
sets each elementary item of a group to spaces or zero by its category,
leaving `FILLER` alone, or to what a `REPLACING` phrase gives for a
category.  `INITIALIZE ... ALL TO VALUE` (2002) sets the items with `VALUE`
clauses to those values instead.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MOVES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  SHORT-X         PIC X(3).
       01  LONG-X          PIC X(8).
       01  NUM             PIC 9(3)V9.
       01  SNUM            PIC S9(3).
       01  REC-IN.
           05  ID-NO       PIC 9(4) VALUE 17.
           05  QTY         PIC 9(3) VALUE 5.
           05  NOTE-1      PIC X(5) VALUE 'HELLO'.
       01  REC-OUT.
           05  QTY         PIC ZZ9.
           05  FILLER      PIC X VALUE '/'.
           05  ID-NO       PIC Z(5)9.
       01  REC-INIT.
           05  R-NAME      PIC X(4) VALUE 'ABCD'.
           05  R-AMT       PIC 9(3) VALUE 123.
           05  R-ED        PIC ZZ9.
       PROCEDURE DIVISION.
           MOVE 'ABCDEF' TO SHORT-X.
           MOVE 'XY' TO LONG-X.
           DISPLAY '[' SHORT-X '][' LONG-X ']'.
           MOVE 12345.67 TO NUM.
           DISPLAY NUM.
           MOVE -7 TO NUM.
           DISPLAY NUM.
           MOVE '42' TO SNUM.
           DISPLAY SNUM.
           MOVE CORRESPONDING REC-IN TO REC-OUT.
           DISPLAY '[' REC-OUT ']'.
           INITIALIZE REC-INIT.
           DISPLAY '[' REC-INIT ']'.
           INITIALIZE REC-INIT REPLACING ALPHANUMERIC BY '*'
                                         NUMERIC BY 9.
           DISPLAY '[' REC-INIT ']'.
           STOP RUN.
```

```{.output}
[ABC][XY      ]
345.6
007.0
+042
[  5/    17]
[    000  0]
[*   009  0]
```

## Arithmetic

```
ADD a b ... TO c d ...
ADD a b ... [TO c] GIVING d ...
SUBTRACT a b ... FROM c ...
SUBTRACT a b ... FROM c GIVING d ...
MULTIPLY a BY b ...
MULTIPLY a BY b GIVING c ...
DIVIDE a INTO b ...
DIVIDE a {INTO | BY} b GIVING c ... [REMAINDER r]
COMPUTE c ... = expression
```

Each receiver may be followed by `ROUNDED`.  An expression has `+`,
`-`, `*`, `/` and `**`, with parentheses, and the usual precedence:
`**` first, then `*` and `/`, then `+` and `-`, left to right among
equals.  The result goes to each receiver as a `MOVE` would put it,
aligned on the decimal point, its fraction cut to the receiver's
digits or rounded.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ARITH.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  A               PIC 9(3) VALUE 100.
       01  B               PIC 9(3) VALUE 7.
       01  Q               PIC 9(3).
       01  R               PIC 9(3).
       01  T               PIC 9(3)V99.
       PROCEDURE DIVISION.
           ADD 5 TO A.
           SUBTRACT 3 FROM A GIVING Q.
           MULTIPLY B BY 2 GIVING R.
           DISPLAY A ' ' Q ' ' R.
           DIVIDE A BY B GIVING Q REMAINDER R.
           DISPLAY Q ' ' R.
           COMPUTE T = (A + B) / 3 ** 2.
           DISPLAY T.
           ADD 1 2 3 TO A Q.
           DISPLAY A ' ' Q.
           STOP RUN.
```

```{.output}
105 102 014
015 000
012.44
111 021
```

### SIZE ERROR

A result too large for its receiver, or a division by zero, is a
size error.  Without `ON SIZE ERROR` the high digits are lost, as in
a `MOVE`, and a division by zero leaves the receiver as it was.  With
it, the receiver keeps its old value and the phrase's statements
run; `NOT ON SIZE ERROR` runs when there was none.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SIZES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  SMALL           PIC 99 VALUE 95.
       01  Q               PIC 99.
       PROCEDURE DIVISION.
           ADD 10 TO SMALL
               ON SIZE ERROR DISPLAY 'SIZE ERROR, STILL ' SMALL
               NOT ON SIZE ERROR DISPLAY 'FITS'
           END-ADD.
           ADD 10 TO SMALL.
           DISPLAY 'TRUNCATED ' SMALL.
           DIVIDE SMALL BY 0 GIVING Q
               ON SIZE ERROR DISPLAY 'DIVIDE BY ZERO'
           END-DIVIDE.
           STOP RUN.
```

```{.output}
SIZE ERROR, STILL 95
TRUNCATED 05
DIVIDE BY ZERO
```

### Rounding

`ROUNDED` alone rounds half away from zero, as COBOL always has.
COBOL 2014 added `ROUNDED MODE IS` with eight modes; the `OPTIONS`
paragraph's `DEFAULT ROUNDED MODE` sets which one `ROUNDED` alone
means (chapter 3).  Here is what each makes of five values stored in
a one-digit receiver:

| Mode | 2.5 | 3.5 | -2.5 | 2.7 | -2.3 |
|---|---|---|---|---|---|
| `AWAY-FROM-ZERO` | 3 | 4 | -3 | 3 | -3 |
| `NEAREST-AWAY-FROM-ZERO` (`ROUNDED` alone) | 3 | 4 | -3 | 3 | -2 |
| `NEAREST-EVEN` | 2 | 4 | -2 | 3 | -2 |
| `NEAREST-TOWARD-ZERO` | 2 | 3 | -2 | 3 | -2 |
| `TOWARD-GREATER` | 3 | 4 | -2 | 3 | -2 |
| `TOWARD-LESSER` | 2 | 3 | -3 | 2 | -3 |
| `TRUNCATION` (no `ROUNDED`) | 2 | 3 | -2 | 2 | -2 |
| `PROHIBITED` | error | error | error | error | error |

`PROHIBITED` makes any value that would need rounding, as each of
these does, a size error,
raising `EC-SIZE-TRUNCATION`, and leaves the receiver unchanged.

### Precision

COBOL 85 arithmetic holds 18 digits, and s32-cobc computes it in 64-bit
integers scaled by a power of ten.  Under `-std=2002` and later a
statement whose items could hold more than 18 digits computes on 128
bits, to 31 digits in its items and 38 in its intermediate results.
The floating-point usages compute in binary floating point, and the
`FLOAT-DECIMAL` usages and `ARITHMETIC IS STANDARD-DECIMAL` in decimal
(chapter 4).

A quotient is made to the fraction digits its statement's receivers
keep, one more for a `ROUNDED` one, and never fewer than nine or than
the operands' larger scale plus six; the receiver then truncates or
rounds it.  A division inside an expression gets the same digits, so
an expression that divides and then multiplies keeps what its
receiver can show:

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. QUOTIENTS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  ONE             PIC 9 VALUE 1.
       01  THREE           PIC 9 VALUE 3.
       01  R17             PIC 9V9(17).
       01  R2              PIC 9V99.
       PROCEDURE DIVISION.
           DIVIDE ONE BY THREE GIVING R17.
           DISPLAY R17.
           COMPUTE R17 = ONE / THREE * 3.
           DISPLAY R17.
           COMPUTE R2 = ONE / THREE * 3.
           DISPLAY R2.
           STOP RUN.
```

```{.output}
0.33333333333333333
0.99999999999999999
0.99
```

## ACCEPT and DISPLAY

`DISPLAY a b ...` writes its operands one after another, and a
newline, to standard output; `UPON` names another device (chapter 3),
and `WITH NO ADVANCING` leaves out the newline.  `ACCEPT item` reads a
line from standard input into the item, as an alphanumeric `MOVE`
would; at the end of the input the item is left as it was.  A numeric
item receives the line read as an unsigned integer.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TALK.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           SYSERR IS ERRORS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WHO             PIC X(10).
       01  HOW-MANY        PIC 9(3).
       PROCEDURE DIVISION.
           ACCEPT WHO.
           ACCEPT HOW-MANY.
           DISPLAY 'HELLO, ' WHO WITH NO ADVANCING.
           DISPLAY '!'.
           COMPUTE HOW-MANY = HOW-MANY * 2.
           DISPLAY 'TWICE ' HOW-MANY.
           DISPLAY 'TO STANDARD ERROR' UPON ERRORS.
           ACCEPT WHO.
           DISPLAY 'AT THE END: [' WHO ']'.
           STOP RUN.
```

```{.input}
ADA
21
```

```{.output}
HELLO, ADA       !
TWICE 042
AT THE END: [ADA       ]
```

`ACCEPT item FROM` reads the clock and the calendar:

| `FROM` | Gives |
|---|---|
| `DATE` | `YYMMDD`; `DATE YYYYMMDD` (2002) with the four-digit year |
| `DAY` | `YYDDD`, the day of the year; `DAY YYYYDDD` (2002) likewise |
| `DAY-OF-WEEK` | 1 for Monday to 7 for Sunday |
| `TIME` | `HHMMSShh`, to hundredths of a second |

They are the local time of the host.  `FUNCTION CURRENT-DATE` (chapter 8)
gives all of it at once, with the offset from UTC.  `ACCEPT ... FROM`
a device name reads that device, and the screen section's `ACCEPT` is
chapter 13's.
