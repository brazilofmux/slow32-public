# The screen and the keyboard {#screen}

`PRINT` and `WRITE` write to the screen, `INPUT` and its relatives read
the keyboard, and a group of statements treat the screen as rows and
columns of characters.  Files have the same statements with a `#` and a
number; they are in chapter 11.

The screen is standard output, and the keyboard is standard input, so
both can be a terminal, a file or a pipe.

## PRINT {#print}

```
PRINT [item] [{; | ,} item] ... [{; | ,}]
```

`PRINT` writes its items, numbers or strings, and then ends the line.
`?` is short for `PRINT`.  What stands between two items decides where
the second one goes:

| | |
|---|---|
| `;` | directly after the first |
| `,` | at the next print zone: zones start at columns 1, 15, 29, 43 and 57 |
| nothing | as `;`, where the two can be told apart |

A `;` or `,` at the end of the statement keeps the line open, and the
next `PRINT` goes on from there.  `PRINT` alone ends the line.

```{.basic .run}
a = 7
PRINT "a ="; a, "a * a ="; a * a
PRINT "one"; "two", , "three"
PRINT "no ";
PRINT "new line"
PRINT -1; 2; -3
```

```{.output}
a = 7         a * a = 49 
onetwo                      three
no new line
-1  2 -3 
```

### How numbers are written {#number-format}

A number has a space before it, or its minus sign, and a space after it.

- An `INTEGER` or a `LONG` has all its digits.
- A `SINGLE` has up to 7 digits and a `DOUBLE` up to 16, without zeros at
  the end and without a zero before the point.
- A number that would need more places than that has an exponent: `E` in a
  `SINGLE`, `D` in a `DOUBLE`.

```{.basic .run}
PRINT 100; .5; -.25; 1 / 3; 1# / 3
PRINT 1234567!; 12345678!; .0000001; 1D+20; 2 ^ 40
```

```{.output}
 100  .5 -.25  .3333333  .3333333333333333 
 1234567  1.234568E+07  .0000001  1D+20  1.099512E+12 
```

`STR$` (chapter 9) gives the same text without
the space after it.

### The end of the line {#line-end}

The line is 80 columns, or 40 after `WIDTH 40`.  An item that does not
fit in what is left of it starts on the next line.  A string longer than
a whole line runs on from one line to the next.  A `,` with no whole zone
left goes to a new line.  On an 80-column line the zone at column 57 is
the last, and one item in it can run as far as column 80.

When the last column is filled, the cursor waits there.  The next
character goes on the next line, and a `PRINT` that ends there leaves no
empty line.

### TAB and SPC {#tab-spc}

| | |
|---|---|
| `TAB(n)` | goes to column *n*; on the next line, if the cursor is past it |
| `SPC(n)` | writes *n* spaces |

They are items of `PRINT`, `LPRINT` and `PRINT #`, and can be used
nowhere else.  An *n* below 1 counts as column 1 for `TAB` and as no
spaces for `SPC`.  An *n* larger than the line is reduced to the
remainder after dividing by the line's width.  A `PRINT` that ends with
one of them keeps the line open.

```{.basic .run}
FOR i = 1 TO 3
    READ n$, p
    PRINT n$; TAB(12); p; TAB(20); "|"; SPC(i); "|"
NEXT
DATA tea, 2.5, coffee, 3, chocolate, 4.25
```

```{.output}
tea         2.5    | |
coffee      3      |  |
chocolate   4.25   |   |
```

## PRINT USING {#print-using}

```
PRINT [items] USING format$; item [{; | ,} item] ... [{; | ,}]
```

`PRINT USING` writes each item in a field that the format lays out.  The
characters of the format that are not part of a field are written as they
are.  When the items are more than the fields, the format starts again.
When they are fewer, the format stops at the first field without an item.
Between items a `,` does the same as a `;`.

The fields for numbers:

| | |
|---|---|
| `#` | the place of a digit; a number is set to the right |
| `.` | the decimal point |
| `,` | anywhere before the point: a comma between each three digits, and a place more |
| `+` | at the start or the end: the sign, plus or minus |
| `-` | at the end: a minus sign after a negative number, a space after another |
| `**` | at the start: stars in the empty places, and two places more |
| `$$` | at the start: a dollar sign before the number, and one place more |
| `**$` | both, and two places more |
| `^^^^` | at the end: an exponent; `^^^^^` for one of three digits |

The fields for strings:

| | |
|---|---|
| `!` | the first character |
| `\  \` | as many characters as the two `\` and the spaces between them |
| `&` | the whole string |

A `_` makes the character after it an ordinary one.

```{.basic .run}
PRINT USING "###.## "; 1.005; 22.456; -3
PRINT USING "##,###,###.##"; 1234567.891#
PRINT USING "**$###.## $$###.##"; 12.5; 12.5
PRINT USING "+## ##- ##-"; 5; 5; -5
PRINT USING "##.##^^^^ #.##^^^^^"; 12345; 12345
PRINT USING "[!] [\  \] [&]"; "apple"; "apple"; "apple"
PRINT USING "Item _##: & "; 1; "nut"; 2; "bolt"
```

```{.output}
  1.00  22.46  -3.00 
 1,234,567.89
***$12.50   $12.50
 +5  5   5-
 1.23E+04 0.12E+005
[a] [appl] [apple]
Item #1: nut Item #2: bolt 
```

The number is rounded to the places the field has.  One that does not
fit in its field is written whole with a `%` before it.

```{.basic .run}
PRINT USING "##.#"; 123.45; 9.96; 99.96
```

```{.output}
%123.410.0%100.0
```

A string for a number's field, or a number for a string's, is error 13.
A format without any field, an empty one among them, is error 5.

## WRITE {#write}

```
WRITE [item] [, item] ...
```

`WRITE` writes the items with a comma between them, strings in quotes and
numbers without spaces, and ends the line.  `INPUT` can read such a line
back.  A `;` between items is the same as a `,`.

```{.basic .run}
WRITE 1.5, "a, b", -3
```

```{.output}
1.5,"a, b",-3
```

## LPRINT {#lprint}

```
LPRINT [items]
LPRINT USING format$; items
LPOS(n)
WIDTH LPRINT columns
```

`LPRINT` is `PRINT` for the printer.  There is none here, and what it
writes goes to standard error, where it can be sent to a file with `2>`.
Its line is 80 columns, or what `WIDTH LPRINT`, or `WIDTH "LPT1:",
columns`, sets, from 1 to 255.  `LPOS(n)` is the column the next
character goes to.  Its *n* is the printer's number, from 0 to 3, and
there is one answer for all of them.

## INPUT {#input}

```
INPUT [;] ["prompt" {; | ,}] variable [, variable] ...
```

`INPUT` writes the prompt, reads a line, and gives each variable one of
the line's fields.  A `;` after the prompt adds a question mark and a
space, and so does having no prompt; a `,` adds nothing.  A `;` directly
after `INPUT` leaves the cursor at the end of the line that was typed.

```{.basic .run}
INPUT "Name and age"; n$, age
INPUT "Town: ", t$
PRINT n$; " is"; age; "and lives in "; t$
```

```{.input}
"Doe, Jane", 41
 Paris
```

```{.output}
Name and age? "Doe, Jane", 41
Town:  Paris
Doe, Jane is 41 and lives in Paris
```

The commas of the line separate the fields.

- For a string, a field is the text without the spaces around it.  In
  quotes it can hold commas and spaces of its own.
- For a number, spaces do not count, wherever they are.  A number can have
  a sign, a point and an exponent, or start with `&H` or `&O`.  It can end
  with one of the type characters `%`, `&`, `!` and `#`.  Nothing at all
  is 0.

A line that does not suit the variables is asked for again.  `INPUT`
writes an empty line, then what is in this table, and then the prompt,
and no variable has changed:

| The line | The message |
|---|---|
| has too few fields, or too many | `Redo from start` |
| has a field for a number that is not one | `Redo from start` |
| has a number too large for its variable | `Overflow` and `Redo from start` |
| has a number that its own `%` or `&` does not hold, as `1.5%` | `Type mismatch` and `Redo from start` |

```{.basic .run}
INPUT "Whole number"; n%
PRINT n% * 2
```

```{.input}
ten
99999
&H10
```

```{.output}
Whole number? ten

Redo from start
Whole number? 99999

Overflow
Redo from start
Whole number? &H10
 32 
```

When standard input is not a terminal, the line that was read is written
to the screen, as above, so that the output reads as if it had been
typed.  When there is nothing left to read, `INPUT` is error 62, `Input
past end of file`.

## LINE INPUT {#line-input}

```
LINE INPUT [;] ["prompt" {; | ,}] variable$
```

`LINE INPUT` gives the variable the whole line as it is, with its commas,
its quotes and its spaces.  It never adds a question mark.

```{.basic .run}
LINE INPUT "> "; a$
PRINT LEN(a$); a$
```

```{.input}
 "x", y
```

```{.output}
>  "x", y
 7  "x", y
```

## Single keys {#keys}

| | |
|---|---|
| `INPUT$(n)` | waits for *n* keys and gives them as a string |
| `INKEY$` | the next key, or an empty string if none is waiting |

Neither shows the key, and neither waits for Enter, which is `CHR$(13)`.
`INKEY$` gives two characters for a key that has none of its own:
`CHR$(0)` and the key's number.

| Key | Number | Key | Number |
|---|---|---|---|
| Up | 72 | F1 to F10 | 59 to 68 |
| Down | 80 | F11 | 133 |
| Left | 75 | F12 | 134 |
| Right | 77 | | |

```{.basic .compile}
PRINT "Arrow keys move, Esc ends"
DO
    DO: k$ = INKEY$: LOOP WHILE k$ = ""
    SELECT CASE k$
        CASE CHR$(0) + CHR$(72): PRINT "up"
        CASE CHR$(0) + CHR$(80): PRINT "down"
        CASE CHR$(27): EXIT DO
    END SELECT
LOOP
```

When standard input is not a terminal, both read its characters, the
line ends as Enter.  At its end `INPUT$` gives what there was and
`INKEY$` gives the empty string.

## Rows and columns {#text-screen}

The screen has 25 rows of 80 columns.  Rows and columns are counted from 1 at
the top left.  `PRINT` uses rows 1 to 24, and when the last of them is
full those rows move up by one.  Row 25 stays as it is, and only `LOCATE`
reaches it.

| | |
|---|---|
| `CLS [n]` | clears the screen |
| `LOCATE [row] [, [column] [, [cursor] [, start [, stop]]]]` | moves the cursor |
| `COLOR [fore] [, [back] [, border]]` | sets the colours of what is written next |
| `VIEW PRINT [top TO bottom]` | sets the rows that `PRINT` uses |
| `WIDTH [columns] [, rows]` | sets the size |
| `CSRLIN` | the cursor's row |
| `POS(n)` | the cursor's column; *n* does not matter |
| `SCREEN(row, column [, n])` | the code of the character there; if *n* is not 0, its colours |

```{.basic .compile}
CLS
COLOR 14, 1
LOCATE 12, 35: PRINT " Hello "
COLOR 7, 0
LOCATE 25, 1: PRINT "Press a key";
k$ = INPUT$(1)
```

The program keeps its own copy of the screen.  `CSRLIN`, `POS` and
`SCREEN` therefore work with any output, also a file.  On a terminal the
statements move the cursor with the terminal's control sequences, and in
a file those sequences are part of the output.

```{.basic .run}
PRINT "abc"; : c = POS(0): PRINT
PRINT c; CSRLIN; CHR$(SCREEN(1, 2)); SCREEN(1, 2, 1)
```

```{.output}
abc
 4  2 b 7 
```

### CLS {#cls}

| | |
|---|---|
| `CLS` | clears the rows of `VIEW PRINT`, and the last row |
| `CLS 0` | clears the whole screen |
| `CLS 1` | does nothing in text; clears the graphics viewport (chapter 12) |
| `CLS 2` | clears the rows of `VIEW PRINT` only |

The cursor goes to the first row of `VIEW PRINT`.  The cleared places
take the colours in force.  Another number is error 5.

### LOCATE {#locate}

What is left out stays as it was.  The row must be one of `VIEW PRINT`'s
rows or the last row, and the column must be on the screen, or it is
error 5 and the cursor stays.

The last three arguments are the look of the PC's cursor: 0 or 1 to hide
or show it, and the first and the last line of its shape, from 0 to 31.
They are checked, and have no other effect here.

### COLOR {#color}

| | | | |
|---|---|---|---|
| 0 black | 4 red | 8 grey | 12 light red |
| 1 blue | 5 magenta | 9 light blue | 13 light magenta |
| 2 green | 6 brown | 10 light green | 14 yellow |
| 3 cyan | 7 white | 11 light cyan | 15 bright white |

*fore* is a colour from this table, or one plus 16, which blinks on a PC
and is steady here.  *back* is a number from 0 to 15, and colours 8 to 15
are shown as 0 to 7.  *border* is from 0 to 15, and is not shown.  The colours at
the start are 7 and 0.  Other numbers, and `COLOR` alone, are error 5.

`SCREEN(row, column, 1)` gives both colours in one number: *fore* from 0
to 15, plus 16 times *back* from 0 to 7, plus 128 if it blinks.

### VIEW PRINT {#view-print}

After `VIEW PRINT 5 TO 20`, `PRINT` writes in rows 5 to 20, and only they
move.  What is in the other rows stays.  The cursor goes to the first of
the rows.  `VIEW PRINT` alone gives back all the rows but the last.

### WIDTH {#width}

*columns* is 40 or 80, and *rows* 25, 43 or 50; other numbers are error
5.  A change clears the screen, ends `VIEW PRINT`, and puts the cursor at
the top.  The same size as before changes nothing.

`WIDTH "SCRN:", columns` is the same as `WIDTH columns`.

### Control characters {#control-characters}

These characters move the cursor when they are printed:

| | |
|---|---|
| `CHR$(7)` | beeps |
| `CHR$(9)` | spaces to the next column after a multiple of 8 |
| `CHR$(10)` `CHR$(13)` | the next line |
| `CHR$(11)` | the first row and column of `VIEW PRINT` |
| `CHR$(12)` | clears, as `CLS` |
| `CHR$(28)` `CHR$(29)` | one column right, left |
| `CHR$(30)` `CHR$(31)` | one row up, down |

The rest, from 0 to 27, are characters like others, each with a place on
the screen.  A PC shows a small picture for each of them.  A terminal has
none, and shows a space.  `CHR$(27)` is sent to the terminal as it is.

### Pages {#pages}

```
SCREEN [mode] [, [burst] [, [apage] [, vpage]]]
PCOPY from, to
```

Text has 8 pages, 0 to 7.  Each page is a screen with its own text and its own
cursor.  Everything that is written goes to the page *apage*, and the
page *vpage* is shown; at the start both are 0.  *vpage* left out is the
same as *apage*.  A picture can thus be made out of sight and then be
shown at once:

```{.basic .compile}
SCREEN , , 1, 0                 ' write page 1, show page 0
FOR i = 1 TO 20
    PRINT TAB(i); "*"
NEXT
SCREEN , , 1, 1                 ' show it
```

`PCOPY` copies the text of one page to another, but not the cursor.

A `SCREEN` that changes the page sets the colours back to 7 and 0.
*mode* 0 is text, and the other modes are in chapter 12.  `SCREEN 0` in
text changes nothing.  *burst*, from 0 to 255, belonged to the PC's first
colour adapter: going from 0 to another number, or back, clears every page
and has no other effect.

### The line of keys {#key-line}

```
KEY n, text$
KEY ON
KEY OFF
KEY LIST
```

`KEY ON` shows in the last row the texts of the function keys F1 to F10,
six characters of each, and `KEY OFF` clears that row.  While it is
shown, `LOCATE` does not reach the row.  `KEY LIST` prints the texts of
F1 to F12 one under another.

`KEY n, text$` sets a text of up to 15 characters.  *n* is 1 to 10 for F1
to F10, 30 for F11 and 31 for F12.  The numbers 15 to 25 are for the
event traps in chapter 13.

## Differences from QBasic {#screen-differences}

- `PRINT USING` with an exponent writes wrong digits in QBasic for some
  `DOUBLE`s.  Here they are right.
- `LPRINT` writes to standard error, and `LPOS` follows what it wrote.
- A function key with a text does not type that text into `INPUT`.  In
  QBasic it does.
- The editing keys of QBasic's `INPUT`, such as Home and Insert, are those
  of the terminal here, usually only Backspace.
- `INPUT` of `&H` with more than 8 digits is `Overflow`.  QBasic gives a
  `SINGLE` or a `DOUBLE` some number.
- Blinking characters, the border, the shape of the cursor and the
  pictures of the control characters are not shown.
