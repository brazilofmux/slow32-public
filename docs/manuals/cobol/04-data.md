# The Data Division

This chapter covers how data is described: the data division's
sections, level-numbers, `PICTURE`, `USAGE` and the representation of
each usage on SLOW-32, `VALUE`, `REDEFINES` and `RENAMES`, and the
clauses COBOL 2002 and 2014 added for constants, types and items of
varying length.  Tables (`OCCURS`) are chapter 7, national and Boolean
data chapter 6, and the screen and report sections chapters 13 and 12.

## The sections

```
DATA DIVISION.
[FILE SECTION. ...]
[WORKING-STORAGE SECTION. ...]
[LOCAL-STORAGE SECTION. ...]
[LINKAGE SECTION. ...]
[REPORT SECTION. ...]
[SCREEN SECTION. ...]
```

FILE
:   The records of the program's files (chapter 9).

WORKING-STORAGE
:   Items that exist for the whole run, set to their `VALUE`s when the
    run begins, and keep their contents from one call of the program
    to the next unless the program is `INITIAL` (chapter 3).

LOCAL-STORAGE
:   (COBOL 2002) Items made anew, with their `VALUE`s, each time the
    program is called, and gone when it returns.  A `RECURSIVE`
    program's activations each have their own (chapter 14).

LINKAGE
:   Items that describe data the program is given: the `USING` items
    of a `CALL`, or storage whose address it sets (`BASED`, below, and
    `SET ADDRESS OF`).  They have no storage of their own.

## Level-numbers

A record is a group item, level 01, with items under it at higher
levels, 02 to 49.  An item with items under it is a group; its value
is the characters of all of them, one after another.  An item with
none is elementary, and must have a `PICTURE` or a usage that implies
one.

| Level | What it is |
|---|---|
| 01 | a record, or an elementary item standing alone |
| 02-49 | an item within a record; `1` to `9` may be written for `01` to `09` |
| 66 | `RENAMES`: another name for items of the record before it |
| 77 | an elementary item standing alone, as an 01 that has no subordinates |
| 88 | a condition-name: a name for values of the item before it |
| 78 | Micro Focus's constant, taken as an extension (below) |

`FILLER`, or no name at all, describes an item the program does not
refer to by name.

A condition-name is true when its item holds one of the values its
`VALUE` clause lists; a value may be a range, `THRU` another.  `SET
condition-name TO TRUE` moves its first value into the item.

`REDEFINES` describes the same storage again, another way.  It names
an item at the same level that comes just before it, and is no longer
than it.  `RENAMES` (level 66) gives one name to an item, or to a run
of items from one to another, in the record just described.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. LEVELS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  CUSTOMER.
           05  CUST-ID         PIC 9(5) VALUE 42.
           05  FILLER          PIC X VALUE '/'.
           05  CUST-NAME.
               10  FIRST-NAME  PIC X(6) VALUE 'ADA'.
               10  LAST-NAME   PIC X(8) VALUE 'LOVELACE'.
           05  CUST-STATUS     PIC X VALUE 'A'.
               88  ACTIVE      VALUE 'A'.
               88  CLOSED      VALUE 'C' 'X'.
               88  VALID-STATUS VALUE 'A' THRU 'C' 'X'.
       66  FULL-NAME RENAMES FIRST-NAME THRU LAST-NAME.
       01  CUST-DATE           PIC 9(8) VALUE 20261214.
       01  CUST-DATE-PARTS REDEFINES CUST-DATE.
           05  YYYY            PIC 9(4).
           05  MM              PIC 99.
           05  DD              PIC 99.
       PROCEDURE DIVISION.
           DISPLAY CUSTOMER.
           DISPLAY '[' FULL-NAME ']'.
           IF ACTIVE AND VALID-STATUS
               DISPLAY 'ACTIVE'
           END-IF.
           SET CLOSED TO TRUE.
           DISPLAY CUST-STATUS.
           DISPLAY DD '.' MM '.' YYYY.
           STOP RUN.
```

```{.output}
00042/ADA   LOVELACEA
[ADA   LOVELACE]
ACTIVE
C
14.12.2026
```

## PICTURE

`PICTURE` (or `PIC`) gives an elementary item's category and size,
one symbol for each character position: `X(10)` is ten `X`s.  The
categories are:

| Category | Symbols | Holds |
|---|---|---|
| alphabetic | `A` | letters and spaces |
| alphanumeric | `X`, or `A` and `9` with `X` | any characters |
| numeric | `9`, `S`, `V`, `P` | a number |
| numeric-edited | `9` with editing symbols | a number, formatted to be read |
| alphanumeric-edited | `X` or `A` with `B`, `0`, `/` | characters with insertions |
| national | `N` | (2002) UTF-16 characters (chapter 6) |
| boolean | `1` | (2002) bits (chapter 6) |

In a numeric picture `9` is a digit, `S` says the item is signed, `V`
is where the decimal point falls (it takes no position), and `P` is a
digit position that is not stored, scaling the number: `9(3)PP` holds
12300 as `123`.  A numeric item holds at most 18 digits under
`-std=85`, and 31 under `-std=2002` and later:

```{.cobol .body .refuse expect="more than 18 digits"}
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  N               PIC 9(19).
       PROCEDURE DIVISION.
           STOP RUN.
```

A picture string itself is at most 30 characters in COBOL 85, 50 in
2002 and 63 in 2014 and 2023, counting `X(10)` as five.

### Editing

A numeric-edited item formats a number moved into it.  Its symbols:

| Symbol | Does |
|---|---|
| `Z` | a digit, or a space where it would be a leading zero |
| `*` | a digit, or `*` where it would be a leading zero (cheque protection) |
| `.` `,` | the decimal point, and a comma inserted (swapped by `DECIMAL-POINT IS COMMA`) |
| `B` `0` `/` | a space, a zero or a slash inserted |
| `+` `-` | the sign: `+` shows plus or minus, `-` minus or a space; repeated, it floats to the first digit |
| `$` | the currency symbol; repeated, it floats likewise |
| `CR` `DB` | at the right, shown when the number is negative |

`BLANK WHEN ZERO` makes the whole item spaces when the value is zero.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. EDITS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  V               PIC S9(5)V99.
       01  E1              PIC ZZ,ZZ9.99.
       01  E2              PIC $$$,$$9.99CR.
       01  E3              PIC -(5)9.99.
       01  E4              PIC ***,**9.99.
       01  E5              PIC +9(5).99.
       01  E6              PIC 99/99/99.
       01  E7              PIC 999B999B99.
       01  E8              PIC ZZZZ9.99 BLANK WHEN ZERO.
       PROCEDURE DIVISION.
           MOVE -1234.5 TO V.
           MOVE V TO E1 E2 E3 E4 E5.
           DISPLAY '[' E1 '] [' E2 '] [' E3 '] [' E4 '] [' E5 ']'.
           MOVE 123199 TO E6.
           MOVE 12345678 TO E7.
           MOVE 0 TO E8.
           DISPLAY '[' E6 '] [' E7 '] [' E8 ']'.
           STOP RUN.
```

```{.output}
[ 1,234.50] [ $1,234.50CR] [ -1234.50] [**1,234.50] [-01234.50]
[12/31/99] [123 456 78] [        ]
```

`E1` and `E4` have no sign position, so the minus is lost, as the
standard says.

## USAGE

`USAGE` says how an item's value is held.  The standard leaves the
representation of most usages to the implementor; s32-cobc chose the
forms that let data cross from the systems COBOL programs come from.

| Usage | Holds | Size |
|---|---|---|
| `DISPLAY` (the default) | a character per digit; the sign overpunched in the last | one byte a position |
| `BINARY`, `COMP`, `COMP-4` | two's complement, big-endian; at most the picture's digits | 2, 4 or 8 bytes for 1-4, 5-9 and 10-18 digits |
| `COMP-5` | two's complement, little-endian; as much as the bytes hold | 1, 2, 4 or 8 bytes for 1-2, 3-4, 5-9 and 10-18 digits |
| `PACKED-DECIMAL`, `COMP-3` | two digits a byte, the sign in the last half-byte | digits / 2 + 1 |
| `COMP-6` | packed decimal with no sign (Micro Focus) | (digits + 1) / 2 |
| `COMP-X` | unsigned binary, big-endian (Micro Focus) | `PIC X(n)`: *n* bytes; `PIC 9(n)`: the fewest that hold it |
| `BINARY-CHAR`, `-SHORT`, `-LONG`, `-DOUBLE` | two's complement, little-endian, no picture | 1, 2, 4, 8 |
| `COMP-1` | with a `PICTURE`, RM/COBOL's binary integer; without, an IEEE single | as `COMP`; 4 |
| `COMP-2`, `FLOAT-LONG` | an IEEE double | 8 |
| `FLOAT-SHORT` | an IEEE single | 4 |
| `FLOAT-EXTENDED` | an IEEE double again | 8 |
| `FLOAT-BINARY-32`, `-64`, `-128` | (2014) IEEE binary32, binary64 and binary128 | 4, 8, 16 |
| `FLOAT-DECIMAL-16`, `-34` | (2014) IEEE decimal64 and decimal128 | 8, 16 |
| `NATIONAL` | (2002) UTF-16, big-endian | two bytes a character |
| `BIT` | (2002) a bit a position | as many bits as the picture says |
| `INDEX` | a table index (chapter 7) | 4 |
| `POINTER`, `PROGRAM-POINTER`, `FUNCTION-POINTER` | an address | 4 |

`-fbinary-byteorder=native` makes `BINARY`, `COMP` and `COMP-4`
little-endian, as the machine's own order is.  `COMP-5`, the
`BINARY-CHAR` family, `POINTER` and `INDEX` are always little-endian,
so that C reads them as its own integers.  The binary floating-point
usages are in the machine's order unless the item's own phrase or the
`OPTIONS` paragraph says otherwise; `FLOAT-BINARY-128` and the decimal
floating-point usages are computed in software, the others by the
machine's floating point.

`FUNCTION BYTE-LENGTH` (2002) gives an item's size in bytes:

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SIZES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  D4              PIC S9(4).
       01  B4              PIC S9(4) BINARY.
       01  B9              PIC S9(9) BINARY.
       01  B18             PIC S9(18) BINARY.
       01  P7              PIC S9(7) PACKED-DECIMAL.
       01  C5              PIC 9(4) COMP-5.
       01  FS              USAGE FLOAT-SHORT.
       01  FL              USAGE FLOAT-LONG.
       01  NA              PIC N(4).
       01  PT              USAGE POINTER.
       01  BL              USAGE BINARY-LONG.
       PROCEDURE DIVISION.
           DISPLAY FUNCTION BYTE-LENGTH(D4) ' '
                   FUNCTION BYTE-LENGTH(B4) ' '
                   FUNCTION BYTE-LENGTH(B9) ' '
                   FUNCTION BYTE-LENGTH(B18) ' '
                   FUNCTION BYTE-LENGTH(P7) ' '
                   FUNCTION BYTE-LENGTH(C5) ' '
                   FUNCTION BYTE-LENGTH(FS) ' '
                   FUNCTION BYTE-LENGTH(FL) ' '
                   FUNCTION BYTE-LENGTH(NA) ' '
                   FUNCTION BYTE-LENGTH(PT) ' '
                   FUNCTION BYTE-LENGTH(BL).
           STOP RUN.
```

```{.output}
4 2 4 8 4 2 4 8 8 4 4
```

A `BINARY` item holds no more than its picture's digits: a value too
large loses its high digits, as it would in `DISPLAY`.  A `COMP-5`
item holds what its bytes can, whatever its picture, as Micro Focus
and GnuCOBOL have it; `DISPLAY` shows all the digits its bytes could
hold.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BINARIES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  BIN             PIC 9(4) BINARY.
       01  NAT             PIC 9(4) COMP-5.
       PROCEDURE DIVISION.
           MOVE 12345 TO BIN NAT.
           DISPLAY BIN ' ' NAT.
           COMPUTE NAT = 9999 + 1.
           DISPLAY NAT.
           STOP RUN.
```

```{.output}
2345 12345
10000
```

### DISPLAY of a number

`DISPLAY` writes a numeric item as text: a sign first when its
picture is signed, every digit of its picture, and a decimal point
where `V` falls.  This is GnuCOBOL's form, and Micro Focus's for
the most part; the standard leaves it to the implementor.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SHOWS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  A               PIC S9(3) VALUE -12.
       01  B               PIC 9V99 VALUE 1.5.
       01  C               PIC S9(3)V9 VALUE 12.5.
       01  D               PIC S9(4) COMP VALUE -5.
       01  F               PIC S9(3) COMP-3 VALUE 7.
       PROCEDURE DIVISION.
           DISPLAY A. DISPLAY B. DISPLAY C. DISPLAY D. DISPLAY F.
           STOP RUN.
```

```{.output}
-012
1.50
+012.5
-0005
+007
```

### SIGN

A signed `DISPLAY` item carries its sign overpunched in its last
digit, unless `SIGN` says otherwise: `SIGN IS LEADING` or `TRAILING`
puts it on the first or last digit, and `SEPARATE CHARACTER` gives it
a position of its own, `+` or `-`.  An overpunched negative digit is
`p` to `y`, as Micro Focus and GnuCOBOL write it; a positive one is
the plain digit.  The EBCDIC convention, `{`, `A`-`I`, `}`, `J`-`R`,
is not read, so data converted from a mainframe needs its signs
converted too.

### SYNCHRONIZED

`SYNCHRONIZED` (or `SYNC`) on a binary, pointer, index or
floating-point item aligns it on a boundary of its own size, up to 8
bytes, counted from the start of its record, with unused slack bytes
before it.  In a table an occurrence ends with slack bytes too, if the
next one's items need them.  On any other item it does nothing.  Under `-std=2023` it
may be written on a group, and applies to each item in it.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ALIGNS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  PLAIN.
           05  C1          PIC X.
           05  N1          PIC S9(9) BINARY.
       01  AREC.
           05  C2          PIC X.
           05  N2          PIC S9(9) BINARY SYNCHRONIZED.
       PROCEDURE DIVISION.
           DISPLAY FUNCTION LENGTH(PLAIN) SPACE FUNCTION LENGTH(AREC).
           STOP RUN.
```

```{.output}
5 8
```

SLOW-32 itself loads and stores at any address, aligned or not, so
`SYNCHRONIZED` changes a record's layout, not what a program may do.

### JUSTIFIED

`JUSTIFIED RIGHT` on an alphabetic or alphanumeric item puts what is
moved into it at the right, filling with spaces on the left, and cuts
a longer value on the left instead of the right.

## VALUE

`VALUE` gives an item its value when its storage is made: at the
start of the run for working storage, at each call for local storage.
The value is a literal or a figurative constant (`ZERO`, `SPACE`,
`HIGH-VALUE`, `LOW-VALUE`, `QUOTE`, `ALL literal`); in a group's
`VALUE`, the group's whole contents, as characters.  An item with no
`VALUE` starts as spaces if it is alphanumeric and zero if it is
numeric.  Under `-std=2023`, the `OPTIONS` paragraph's `INITIALIZE`
clause may say otherwise.

A numeric-edited item's `VALUE` is a literal of the edited form, such
as `' $1.00'`; a number there is COBOL 2023's, and refused under the
earlier switches.

## Constants and types

COBOL 2002 has a constant entry, a level 01 with `CONSTANT AS` and a
literal, which names the literal.  Micro Focus's level 78 entry does
the same, and is taken as an extension.  A constant may stand wherever
its literal could, in a `PICTURE`'s repetition count or an `OCCURS`
as well as in the procedure division.

`TYPEDEF` (2002) makes an entry a type rather than an item: it has no
storage, and `TYPE name` on another entry describes that entry as if
the type's description were written in its place.  `TYPEDEF STRONG` on
a group makes a type whose items may be moved only to and from one
another.  `SAME AS item`, also 2002's, copies the description of an
item rather than a type.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TYPES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  MAX-ITEMS       CONSTANT AS 3.
       01  GREETING        CONSTANT AS 'HELLO'.
       01  MONEY           TYPEDEF PIC S9(7)V99.
       01  ADDRESS-T       TYPEDEF.
           05  STREET      PIC X(10).
           05  CITY        PIC X(8).
       01  PRICE           TYPE MONEY VALUE 19.99.
       01  HOME            TYPE ADDRESS-T.
       01  WORK            TYPE ADDRESS-T.
       01  BIG             PIC S9(31).
       PROCEDURE DIVISION.
           DISPLAY GREETING ' ' MAX-ITEMS ' ' PRICE.
           MOVE 'MAIN ST' TO STREET OF HOME.
           MOVE 'SPRINGS' TO CITY OF WORK.
           DISPLAY '[' STREET OF HOME '][' CITY OF WORK ']'.
           COMPUTE BIG = 9999999999999999 * 999999999999999.
           DISPLAY BIG.
           STOP RUN.
```

```{.output}
HELLO 3 +0000019.99
[MAIN ST   ][SPRINGS ]
+9999999999999989000000000000001
```

The last line is a product of 31 digits, which `-std=2002` holds
exactly.

## Items of varying size

`BASED` (2002) describes storage that the item does not own: its
address is set by `SET ADDRESS OF`, or by `ALLOCATE`, which also
makes the storage; `FREE` releases it.  Until then the item has no
storage.  Using it then raises `EC-DATA-PTR-NULL` when that exception
is checked (chapter 15).  Unchecked, it is a reference through
address 0, which the engine reports as a memory fault.  `ANY LENGTH` on a linkage item
takes the length of whatever is passed (chapter 14).

`DYNAMIC LENGTH` (2014) on an alphanumeric or national item makes its
length the length of what was last moved into it, with storage that
grows as it must; a `LIMIT` phrase gives it a most.

```{.cobol .run opts="-std=2014"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DYNAMIC.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  TEXT-ITEM       PIC X DYNAMIC LENGTH.
       PROCEDURE DIVISION.
           MOVE 'SHORT' TO TEXT-ITEM.
           DISPLAY '[' TEXT-ITEM '] ' FUNCTION LENGTH(TEXT-ITEM).
           MOVE 'A MUCH LONGER VALUE' TO TEXT-ITEM.
           DISPLAY '[' TEXT-ITEM '] ' FUNCTION LENGTH(TEXT-ITEM).
           STOP RUN.
```

```{.output}
[SHORT] 5
[A MUCH LONGER VALUE] 19
```

`EXTERNAL` and `GLOBAL`, which share an item between programs, are
chapter 14's.
