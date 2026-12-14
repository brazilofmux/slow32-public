# Character Data

This chapter covers the statements that work on text: `INSPECT`,
`STRING` and `UNSTRING`, reference modification and the `&` operator;
then how s32-cobc holds text that is not ASCII, in UTF-8 and in
national items; and Boolean data.  The intrinsic functions on text
(`TRIM`, `UPPER-CASE`, `SUBSTITUTE` and the rest) are chapter 8's.

## INSPECT

`INSPECT` counts, replaces or converts characters in an item, from
left to right.

```
INSPECT item TALLYING counter FOR {ALL | LEADING} text [where] ...
                              FOR CHARACTERS [where]
INSPECT item REPLACING {ALL | LEADING | FIRST} text BY text [where]
                       CHARACTERS BY char [where] ...
INSPECT item CONVERTING from-chars TO to-chars [where]

where:  {BEFORE | AFTER} INITIAL x
```

`ALL` takes every occurrence, `LEADING` only those at the start,
`FIRST` the first.  `BEFORE INITIAL x` stops at the first *x*, and
`AFTER INITIAL x` starts after it.  `CONVERTING` changes each
character of the first string to the character in the same place in
the second.  The counters are added to, not set: they start where
the program left them.

`INSPECT` makes one pass.  At each position it tries the phrases in the
order they are written, and the first that matches takes the
characters there; the scan then moves past them.  So below, the
`CHARACTERS` phrase counts only the nine characters before the comma
that are not `A`, because the `ALL 'A'` phrase takes the other three
first.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. INSPECTS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  TEXT-1          PIC X(20) VALUE 'BANANA SPLIT, BANANA'.
       01  N-A             PIC 99 VALUE 0.
       01  N-LEAD          PIC 99 VALUE 0.
       01  N-CHARS         PIC 99 VALUE 0.
       01  AMOUNT          PIC X(10) VALUE '0000123.50'.
       01  CODE-X          PIC X(8) VALUE 'abc-def!'.
       PROCEDURE DIVISION.
           INSPECT TEXT-1 TALLYING N-A FOR ALL 'A'
                          N-CHARS FOR CHARACTERS BEFORE INITIAL ','.
           DISPLAY N-A ' ' N-CHARS.
           INSPECT AMOUNT TALLYING N-LEAD FOR LEADING '0'.
           INSPECT AMOUNT REPLACING LEADING '0' BY SPACE.
           DISPLAY N-LEAD ' [' AMOUNT ']'.
           INSPECT TEXT-1 REPLACING ALL 'ANA' BY 'ini'
                                    AFTER INITIAL ','.
           DISPLAY TEXT-1.
           INSPECT CODE-X CONVERTING 'abcdef' TO 'ABCDEF'.
           DISPLAY CODE-X.
           STOP RUN.
```

```{.output}
06 09
04 [    123.50]
BANANA SPLIT, BiniNA
ABC-DEF!
```

In `BANANA` after the comma, `ANA` matches at the second letter and is
replaced; the scan goes on from the fifth, where `NA` alone does not
match.  A replacement must be the same length as what it replaces.

## STRING

`STRING` joins its sending items into one receiver, from the left:

```
STRING {item ... DELIMITED BY {SIZE | delimiter}} ...
    INTO receiver [WITH POINTER p]
    [ON OVERFLOW statements] [NOT ON OVERFLOW statements]
END-STRING
```

`DELIMITED BY SIZE` sends the whole item; `DELIMITED BY` a literal or
item sends what comes before it.  The receiver keeps what was in it
past the last character sent: `STRING` does not pad with spaces.  A
`POINTER` gives the position to start at, and is left one past the
last character stored.  When the receiver is full, or the pointer is
outside it, the overflow phrase runs.

## UNSTRING

`UNSTRING` takes an item apart at its delimiters:

```
UNSTRING item [DELIMITED BY [ALL] delimiter [OR [ALL] delimiter] ...]
    INTO receiver [DELIMITER IN d] [COUNT IN c] ...
    [WITH POINTER p] [TALLYING IN t]
    [ON OVERFLOW statements] [NOT ON OVERFLOW statements]
END-UNSTRING
```

Each part goes to the next receiver as a `MOVE` would put it.
`DELIMITER IN` receives the delimiter that ended the part, `COUNT IN`
the part's length, and `TALLYING IN` is added the number of receivers
filled.  `ALL` makes a run of the same delimiter count as one; without
it two delimiters in a row give an empty part.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STRINGS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  FIRST-N         PIC X(10) VALUE 'ADA'.
       01  LAST-N          PIC X(10) VALUE 'LOVELACE'.
       01  FULL            PIC X(20) VALUE SPACES.
       01  SHORT-OUT       PIC X(8) VALUE SPACES.
       01  PTR             PIC 99.
       01  CSV             PIC X(30) VALUE 'SMITH,,42,LONDON  UK'.
       01  F1              PIC X(8).
       01  F2              PIC X(8).
       01  F3              PIC X(8).
       01  F4              PIC X(8).
       01  D1              PIC X.
       01  C1              PIC 99.
       01  FIELDS          PIC 99 VALUE 0.
       PROCEDURE DIVISION.
           STRING LAST-N DELIMITED BY SPACE
                  ', '   DELIMITED BY SIZE
                  FIRST-N DELIMITED BY SPACE
               INTO FULL
           END-STRING.
           DISPLAY '[' FULL ']'.
           MOVE 1 TO PTR.
           STRING 'TOO LONG FOR IT' DELIMITED BY SIZE
               INTO SHORT-OUT WITH POINTER PTR
               ON OVERFLOW DISPLAY 'OVERFLOW AT ' PTR
           END-STRING.
           DISPLAY '[' SHORT-OUT ']'.
           UNSTRING CSV DELIMITED BY ',' OR ALL SPACE
               INTO F1 COUNT IN C1
                    F2 DELIMITER IN D1
                    F3 F4
               TALLYING IN FIELDS
           END-UNSTRING.
           DISPLAY '[' F1 '] ' C1 ' [' F2 '] [' D1 '] [' F3 '] ['
                   F4 '] ' FIELDS.
           STOP RUN.
```

```{.output}
[LOVELACE, ADA       ]
OVERFLOW AT 09
[TOO LONG]
[SMITH   ] 05 [        ] [,] [42      ] [LONDON  ] 04
```

The empty part between the two commas goes to `F2`, as spaces; the run
of spaces after `LONDON` is one delimiter, and `UK` is left over, for
want of a fifth receiver.

## Reference modification

`item(start:length)` is part of an item: *length* characters from
position *start*, counted from 1.  Without a length it runs to the end.
Both may be expressions.  A part may be a receiver, and a numeric
`DISPLAY` item may be taken apart as its digits.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. REFMODS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WORD            PIC X(12) VALUE 'ABCDEFGHIJKL'.
       01  P               PIC 99 VALUE 4.
       01  L               PIC 99 VALUE 3.
       01  DT              PIC 9(8) VALUE 20261214.
       PROCEDURE DIVISION.
           DISPLAY WORD(4:3) ' ' WORD(P:L) ' ' WORD(10:).
           MOVE '***' TO WORD(1:3).
           DISPLAY WORD.
           DISPLAY DT(7:2) '/' DT(5:2) '/' DT(1:4).
           STOP RUN.
```

```{.output}
DEF DEF JKL
***DEFGHIJKL
14/12/2026
```

A part that does not lie inside its item is an error.  Written as
literals, it is refused when the program is compiled.  Computed, it
raises `EC-BOUND-REF-MOD` when that exception is checked (chapter 15),
and a declarative may take it; unchecked, the exception ends the run
with status 3.  Unchecked, the result is undefined, as with a
subscript outside its table: a computed length that does not fit still
ends the run, but a computed start with a written length is taken as
it is, and the statement reads or writes past the item.

```{.cobol .run opts="-std=2002" status="3" stderr="EC-BOUND-REF-MOD"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. OUTSIDE.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WORD            PIC X(12) VALUE 'ABCDEFGHIJKL'.
       01  P               PIC 99 VALUE 11.
       01  PART            PIC X(3).
       PROCEDURE DIVISION.
       >>TURN EC-BOUND-REF-MOD CHECKING ON
           MOVE WORD(P:3) TO PART.
           DISPLAY 'NOT REACHED'.
           STOP RUN.
```

```{.output}
```

A part of length zero is allowed only under the
`>>REF-MOD-ZERO-LENGTH ON` directive of COBOL 2023; s32-cobc takes the
directive from `-std=2014`, whose zero-length items it completes.

## The & operator

`&` (2002) joins literals into one, wherever a literal may be written:
`'AB' & 'CD'` is `'ABCD'`.  It is how a literal too long for one line
is written without a continuation line.

## Text that is not ASCII

COBOL describes an alphanumeric character position as one character of
the implementor's coded character set.  On SLOW-32 that is a byte, and
text is UTF-8, as the source, the terminal and files are: `PIC X(10)`
holds ten bytes, which may be fewer than ten letters.  Positions,
lengths, `INSPECT`, `STRING`, `UNSTRING` and reference modification of
an alphanumeric item all count bytes, so a part may cut a letter in
two, and `FUNCTION LENGTH` of `'año'` is 4.  `UPPER-CASE` and
`LOWER-CASE` change the letters of UTF-8 text, not only those of ASCII.

National items count characters instead.  A national character is one
UTF-16 code unit, two bytes, stored big-endian as IBM's Enterprise
COBOL has it, so national data from z/OS reads unchanged.

| | Alphanumeric | National (2002) |
|---|---|---|
| Picture | `X` | `N` |
| Literal | `'...'` | `N'...'`, or `NX'...'` in hexadecimal code units |
| A position | a byte of UTF-8 | a UTF-16 code unit |
| `FUNCTION LENGTH` | bytes | characters |
| `FUNCTION BYTE-LENGTH` | bytes | twice the characters |

Text moved or compared between the two is converted: alphanumeric is
read as UTF-8, and a national item is written as UTF-8 by `DISPLAY` and
by `FUNCTION DISPLAY-OF`.  `FUNCTION NATIONAL-OF` converts the other
way.  A national item cannot be moved to an alphanumeric one; that is
what `DISPLAY-OF` is for.  A byte that is not part of valid UTF-8 is
taken as malformed data and becomes U+FFFD, and with
`EC-DATA-CONVERSION` checked the `MOVE` raises it.  Data in another
code, such as Latin-1 or EBCDIC, is converted where it comes in
(`CODE-SET`, chapter 9), never guessed at.

A character above U+FFFF takes two national positions, a surrogate
pair, as the standard and IBM have it; not splitting one is the
program's care.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. NATIONALS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  ALNUM           PIC X(10) VALUE 'café'.
       01  NAT             PIC N(10).
       01  NAT2            PIC N(4) VALUE N'日本語'.
       01  BACK            PIC X(12).
       01  N1              PIC 99 VALUE 0.
       PROCEDURE DIVISION.
           DISPLAY '[' ALNUM(1:5) '] '
                   FUNCTION LENGTH(FUNCTION TRIM(ALNUM)) ' ['
                   FUNCTION UPPER-CASE(ALNUM) ']'.
           MOVE ALNUM TO NAT.
           DISPLAY '[' NAT '] ' FUNCTION LENGTH(NAT) ' '
                   FUNCTION BYTE-LENGTH(NAT).
           DISPLAY '[' NAT(1:4) '] [' NAT2(2:2) '] '
                   FUNCTION LENGTH(FUNCTION TRIM(NAT2)).
           INSPECT NAT TALLYING N1 FOR ALL N'é'.
           MOVE FUNCTION DISPLAY-OF(NAT2) TO BACK.
           DISPLAY N1 ' [' BACK '] '
                   FUNCTION LENGTH(FUNCTION TRIM(BACK)).
           IF NAT2 = N'日本語'
               DISPLAY 'EQUAL'
           END-IF.
           STOP RUN.
```

```{.output}
[café] 5 [CAFÉ     ]
[café      ] 10 20
[café] [本語] 3
01 [日本語   ] 9
EQUAL
```

`café` is five bytes, so `ALNUM(1:5)` is the whole word; as national
text it is four characters, and `NAT(1:4)` is the word again.  `日本語`
is three national characters and nine bytes of UTF-8.

Where national text goes into the columns of a report or a screen, it
is placed by the width a terminal gives it: two columns for an East
Asian wide character or an emoji, one for most others, none for a
combining mark (chapters 12 and 13).

## Boolean data

COBOL 2002's Boolean category holds bits.  A Boolean item has a
picture of `1`s, one for each bit, and a literal is written `B'1010'`,
or `BX'A'` in hexadecimal.  With `USAGE DISPLAY`, the default, each bit
is a character, `0` or `1`; with `USAGE BIT` the bits are packed, eight
to a byte.  The operators `B-NOT`, `B-AND`, `B-XOR` and `B-OR`, in that
order of precedence, combine Boolean operands in `COMPUTE` and in
conditions, and COBOL 2023 adds the shifts `B-SHIFT-L`, `B-SHIFT-R`,
`B-SHIFT-LC` and `B-SHIFT-RC` (the last two rotate).
`FUNCTION BOOLEAN-OF-INTEGER` and `INTEGER-OF-BOOLEAN` convert between
bits and numbers.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BOOLEANS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  FLAGS           PIC 1(8) VALUE B'10110101'.
       01  MASK            PIC 1(8) VALUE B'11110000'.
       01  RESULT          PIC 1(8).
       01  PACKED-BITS     PIC 1(8) USAGE BIT VALUE B'00000101'.
       PROCEDURE DIVISION.
           COMPUTE RESULT = FLAGS B-AND B-NOT MASK.
           DISPLAY RESULT.
           COMPUTE RESULT = FLAGS B-XOR MASK.
           DISPLAY RESULT.
           DISPLAY FUNCTION BYTE-LENGTH(FLAGS) ' '
                   FUNCTION BYTE-LENGTH(PACKED-BITS) ' '
                   FUNCTION INTEGER-OF-BOOLEAN(PACKED-BITS).
           IF FLAGS(1:1) = B'1'
               DISPLAY 'FIRST BIT SET'
           END-IF.
           STOP RUN.
```

```{.output}
00000101
01000101
8 1 5
FIRST BIT SET
```
