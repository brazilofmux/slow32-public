# Screens

A program can treat the terminal as a screen: put text and fields at
given lines and columns, and let the operator move between the fields,
type into them, and press Enter.  COBOL 2002 standardized this with
the SCREEN SECTION, which describes a screen the way a record is
described, and with forms of `DISPLAY` and `ACCEPT` that take a
position.  Both are taken under every `-std`.

## The terminal

On SLOW-32 the terminal is the emulator's: a program's screen output
is the ANSI escape sequences of a VT100-style terminal, written to
standard output, and its keys are read from standard input, which the
run puts in raw mode when it is a terminal.  The screen is 24 lines of
80 columns, numbered from 1.

A screen program can be run with its keys in a file:

```
printf '\tLONDON\t2500\r' > form.keys
slow32 form.s32x < form.keys
```

What it writes is then the escape sequences, and is best looked at in
a terminal.  If the keys run out while an `ACCEPT` is waiting, the run
ends with the message `libcob: end of input on ACCEPT` and exit status
2: a program that asks again would otherwise ask for ever.

The examples in this chapter are compiled but, unlike the others in
this manual, not run with their output compared; each is followed by
the screen it leaves when run with the keys shown.

## The SCREEN SECTION

The SCREEN SECTION comes last in the DATA DIVISION.  Each 01 entry is
a screen; the entries under it are its fields:

```
SCREEN SECTION.
01  screen-name [BLANK SCREEN] [attributes].
    05  [name] [LINE [NUMBER IS] [PLUS | MINUS] n]
               [COLUMN [NUMBER IS] [PLUS | MINUS] n]
               {VALUE literal
                | PIC picture {FROM item | TO item | USING item}}
               [attributes].
```

A field is placed by `LINE` and `COLUMN`:

- `LINE n` and `COLUMN n` are absolute: line n of the screen, column
  n of the line.
- `PLUS n` and `MINUS n` are relative to the field before: `COLUMN
  PLUS 1` is the column just after it.
- A field with `LINE` alone starts at column 1; one with neither goes
  just after the field before, on its line.

`n` may be an integer or an unsigned integer item, read each time the
screen is displayed or accepted.

What a field shows, and where its input goes:

| Clause | The field |
|---|---|
| `VALUE literal` | shows the literal; no picture |
| `FROM item` | shows the item, through the field's picture |
| `TO item` | takes input into the item; starts as spaces, or zeros for a numeric picture |
| `USING item` | shows the item and takes input back into it |
| `FROM item TO item` | shows one item and takes input into the other |

The picture can differ from the item's: a numeric-edited picture over
a numeric item shows the value edited, and the value keyed is moved
back as by `MOVE`.  A group entry with a name and no picture or value
is itself a screen, which can be displayed or accepted on its own.

### Attributes

| Clause | Effect |
|---|---|
| `BLANK SCREEN` | clears the screen before the `DISPLAY` |
| `BLANK LINE` | clears the field's line before it is shown |
| `ERASE EOL`, `ERASE EOS` | clears from the field to the end of the line, or of the screen |
| `HIGHLIGHT`, `LOWLIGHT` | bold, or dim |
| `UNDERLINE`, `REVERSE-VIDEO`, `BLINK` | as named |
| `FOREGROUND-COLOR n`, `BACKGROUND-COLOR n` | 0 black, 1 blue, 2 green, 3 cyan, 4 red, 5 magenta, 6 yellow, 7 white |
| `BELL` | sounds the bell once when the screen is displayed |
| `AUTO` | moves to the next field when this one is full |
| `SECURE` | shows an asterisk for each character typed |
| `REQUIRED` | the field may not be left empty (zero, if numeric) |
| `FULL` | the field may be left only empty or full |
| `JUSTIFIED RIGHT`, `BLANK WHEN ZERO`, `SIGN` | as in the DATA DIVISION |

An attribute on a group reaches the fields under it, and a field's own
clause wins over its group's.  A field is painted with one attribute:
when several are written, the first of `REVERSE-VIDEO`, `UNDERLINE`,
`HIGHLIGHT`, `LOWLIGHT` and `BLINK` is used.

`OCCURS n` on a field repeats it, each repetition placed by the same
`LINE` and `COLUMN` clauses, which have to be relative; over a `FROM`,
`TO` or `USING` item that is a table element, each repetition takes
the next element.

## DISPLAY and ACCEPT of a screen

```
DISPLAY screen-name [AT LINE n COLUMN m]
ACCEPT screen-name [AT LINE n COLUMN m]
    [ON EXCEPTION statements] [NOT ON EXCEPTION statements]
```

`DISPLAY` paints every field of the screen.  `ACCEPT` paints it too,
without clearing it (`BLANK SCREEN` is ignored during an `ACCEPT`),
then puts the cursor in the first field that takes input and lets the
operator edit:

| Key | Effect |
|---|---|
| a character | typed over the one under the cursor; the cursor moves right |
| Left, Right, Home, End | move within the field |
| Backspace, Delete | take a character out, closing the gap |
| Tab, Down | the next input field, wrapping round |
| Shift-Tab, Up | the field before |
| Enter | ends the `ACCEPT` |
| Escape | ends the `ACCEPT`, changing nothing |
| F1 to F12, Page Up, Page Down | end the `ACCEPT` |

A numeric field is edited as a number: digits typed fill the integer
part from the right, the decimal point moves to the fraction, `+` and
`-` set the sign if the picture has one, and the field shows the
value through its picture after every key.  The first digit typed
replaces the field's value.  A key the picture cannot take is refused
with the bell.

When the `ACCEPT` ends other than by Escape, each input field's value
is moved to its `TO` or `USING` item: a numeric picture's value as by
`NUMVAL`, a numeric-edited one's as by `NUMVAL-C`, any other by
`MOVE`.  `REQUIRED` and `FULL` hold the cursor in a field it has been
in, against Tab and Enter alike; a field the cursor never entered is
not checked.  A function key ends the `ACCEPT` whatever the field
holds.

### How it ended: CRT STATUS

```
SPECIAL-NAMES.
    CRT STATUS IS status-item
    CURSOR IS cursor-item.
```

The CRT STATUS item, four alphanumeric characters, says how the last
`ACCEPT` ended:

| Status | Ending |
|---|---|
| 0000 | Enter, or the last `AUTO` field filling |
| 1001 to 1012 | function keys F1 to F12 |
| 2001, 2002 | Page Up, Page Down |
| 2005 | Escape |
| 8000 | no field took input |

The cursor item, six digits (line then column, three each) or a group
of two three-digit items, puts the cursor where it says when an
`ACCEPT` starts, if that is in an input field, and is set to where the
cursor stood when it ended.  GnuCOBOL and Micro Focus programs declare
the status item `PIC 9(4)`; that is taken under `-dialect=gnucobol` and
`-dialect=mf`.

## An entry form

```{.cobol .compile}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTOMER-FORM.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           CRT STATUS IS KEY-STATUS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  CUST-NAME           PIC X(20) VALUE 'ADA'.
       01  CUST-CITY           PIC X(12).
       01  CUST-LIMIT          PIC 9(5)V99 VALUE 1500.
       01  KEY-STATUS          PIC X(4).
       SCREEN SECTION.
       01  CUST-SCREEN BLANK SCREEN.
           05  LINE 1 COLUMN 10 VALUE 'CUSTOMER' HIGHLIGHT.
           05  LINE 3 COLUMN 1  VALUE 'NAME:'.
           05  COLUMN 8         PIC X(20) USING CUST-NAME
                                UNDERLINE.
           05  LINE 4 COLUMN 1  VALUE 'CITY:'.
           05  COLUMN 8         PIC X(12) TO CUST-CITY
                                UNDERLINE REQUIRED.
           05  LINE 5 COLUMN 1  VALUE 'LIMIT:'.
           05  COLUMN 8         PIC ZZ,ZZ9.99 USING CUST-LIMIT
                                UNDERLINE.
       01  DONE-SCREEN.
           05  LINE 7 COLUMN 1  VALUE 'SAVED'.
           05  COLUMN PLUS 2    PIC X(20) FROM CUST-NAME.
           05  LINE 8 COLUMN 1  VALUE 'ENDED BY'.
           05  COLUMN PLUS 2    PIC X(4) FROM KEY-STATUS.
       PROCEDURE DIVISION.
           DISPLAY CUST-SCREEN.
           ACCEPT CUST-SCREEN.
           DISPLAY DONE-SCREEN.
           STOP RUN.
```

With the keys Tab, `LONDON`, Tab, `2500`, Enter, the screen is left
like this:

```
         CUSTOMER

NAME:  ADA
CITY:  LONDON
LIMIT:  2,500.00

SAVED ADA
ENDED BY 0000
```

Tab passed over the name, keeping ADA; the city was typed into its
empty field; the first digit typed into the limit replaced 1,500.00,
and the field showed each value through its picture as the digits
came.  With Escape alone, the fields keep their values and `ENDED BY`
shows 2005; with F3, 1003.  With Enter alone the `ACCEPT` ends at
once: the cursor was never in the city field, so `REQUIRED` does not
hold it.

## Positioned DISPLAY and ACCEPT

Without a SCREEN SECTION, a `DISPLAY` or `ACCEPT` of an item can name
its place:

```
DISPLAY {identifier | literal} [AT] LINE n [COLUMN m] ...
DISPLAY {identifier | literal} AT rrcc ...
ACCEPT identifier [AT] LINE n [COLUMN m] [WITH UPDATE] [attributes]
```

Each operand of a `DISPLAY` takes its own phrases: one with no place
goes just after the one before.  `AT rrcc` gives line and column as
one four-digit number (six digits, `rrrccc`, also work).  An `ACCEPT`
edits the item where it stands, by the rules above, from spaces or
zeros, or from its value `WITH UPDATE`; the attribute phrases are the
screen clauses' names (`HIGHLIGHT`, `REVERSE-VIDEO`, `SECURE`, `AUTO`,
and the rest).

```{.cobol .compile}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ASK.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  ANSWER              PIC X(10).
       01  QTY                 PIC 999 VALUE 7.
       PROCEDURE DIVISION.
           DISPLAY 'WHAT IS YOUR NAME?' AT LINE 2 COLUMN 3.
           ACCEPT ANSWER AT LINE 2 COLUMN 22.
           DISPLAY 'HOW MANY?' AT LINE 3 COLUMN 3.
           ACCEPT QTY AT LINE 3 COLUMN 22 WITH UPDATE.
           DISPLAY 'HELLO, ' AT LINE 5 COLUMN 3 ANSWER.
           DISPLAY QTY AT LINE 6 COLUMN 3.
           STOP RUN.
```

With the keys `GRACE`, Enter, `12`, Enter:

```

  WHAT IS YOUR NAME? GRACE
  HOW MANY?          012

  HELLO, GRACE
  012
```

The quantity started as 007 and the first digit typed replaced it.

The forms of RM/COBOL, from before the standard had any, are taken
too: `DISPLAY x LINE n POSITION m [ERASE [EOS | EOL]] [HIGH | LOW |
REVERSE] [SIZE k]` and `ACCEPT x LINE n POSITION m [PROMPT ["c"]]
[UPDATE] [NO BEEP]`.  Once a positioned statement has painted, a
plain `DISPLAY` goes to the next line at column 1, as RM's did; in a
program with a SCREEN SECTION it stays in the output stream.

## Other statements

`SET screen-name ATTRIBUTE HIGHLIGHT ON UNDERLINE OFF ...` turns
attributes of a screen or a group on and off for later `DISPLAY`s.

`CALL 'CBL_GET_SCR_SIZE' USING lines columns` puts the terminal's size
in two one-byte binary items (`PIC X COMP-X`, or `USAGE BINARY-CHAR
UNSIGNED`).

A `DISPLAY` or `ACCEPT` that puts a field at column 0, or past the
screen's edge, leaves the field out and raises
`EC-SCREEN-STARTING-COLUMN` or `EC-SCREEN-LINE-NUMBER`; two fields on
one cell raise `EC-SCREEN-FIELD-OVERLAP`, the later winning.  These
are not fatal, and the statement's `ON EXCEPTION` phrase, a COBOL 2002
form, is taken (chapter 15).

## Where this differs from GnuCOBOL and Micro Focus

Three rules of the standard are followed by default, and the dialects'
behaviour under `-dialect=gnucobol` and `-dialect=mf`:

- `BLANK SCREEN` is ignored during an `ACCEPT`; they clear the screen.
- `COLUMN PLUS n` leaves n - 1 blank columns after the field before;
  they leave n.
- The CRT STATUS item is `PIC X(4)`; they declare `PIC 9(4)`.

Enter ends an `ACCEPT` from any field, as in both; it does not move to
the next field.
