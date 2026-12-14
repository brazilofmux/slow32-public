# Programs and the Environment Division

This chapter covers how a source file is divided into programs, the
identification division, and the environment division's
configuration section: the computer paragraphs, `SPECIAL-NAMES` and
the `OPTIONS` paragraph.  The environment division's input-output
section, which describes files, is chapter 9.

## Programs in a source file

A program is four divisions, in order: `IDENTIFICATION`,
`ENVIRONMENT`, `DATA` and `PROCEDURE`.  The environment and data
divisions may be left out; s32-cobc requires the other two, so the
smallest program is a `PROGRAM-ID` and a `PROCEDURE DIVISION` header.

A source file may hold more than one program, in either of two ways:

- **one after another.**  Each is a separate program, and the first
  is the main program, the one the run starts in.  The others are
  subprograms it may `CALL`.
- **one inside another.**  A *contained* program is written inside
  its container, after the container's procedure division and before
  the container's `END PROGRAM`.

`END PROGRAM name` closes a program.  It may be left off only by a
program that is the last in its file and contains no other; a
program that follows one without it is read as contained in it, and
refused for want of its own `END PROGRAM`.  RM/COBOL
programs end with a bare `END PROGRAM`, and s32-cobc takes that too.

A file compiled as a further `.cbl` on the command line (chapter 2)
has no main program: every program in it is a subprogram.

## The identification division

```
IDENTIFICATION DIVISION.
PROGRAM-ID. program-name [AS literal]
    [IS {COMMON | INITIAL | RECURSIVE} ... PROGRAM].
```

The program-name is a word.  It is the name `CALL` uses, and the
name of the program's entry in the executable, which other languages
use: the name in lower case, with each hyphen written as an
underscore, so `PAY-CALC` is the symbol `pay_calc`.  `AS literal`
(COBOL 2002) gives the entry the literal's spelling instead, case
kept, with any character a symbol cannot hold written as an
underscore.  `main` is the executable's own entry, where the run
begins, so a program named `MAIN` has the symbol `main.cob`, which no
COBOL name can spell.

Because a program's symbol is in C's namespace, a program may not be
named like a function or variable of the run-time libraries: a
program named `TIME`, `GETENV` or `COB-INIT` is refused, since its
entry would collide with the library's own `time`, `getenv` or
`cob_init`.  A contained program has no symbol outside its container,
so the rule does not apply to it.

```{.cobol .refuse expect="which the run-time library defines"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TIME.
       PROCEDURE DIVISION.
           GOBACK.
```

The three attributes:

COMMON
:   A contained program that its container's other contained programs
    may call as well as its container.  Without it, only the program
    directly containing it may call it.

INITIAL
:   The program's working storage is set to its initial values each
    time it is called, as if it had never run.

RECURSIVE
:   (COBOL 2002) The program may be called while it is active: from
    itself, or from a program it called.  Its `LOCAL-STORAGE` is new
    for each call (chapter 14).

Here a contained program counts with an item its container declares
`GLOBAL`, and calls a sibling, which it may do because the sibling is
`COMMON`:

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. OUTER.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  SHARED-COUNT    PIC 9 VALUE 0 GLOBAL.
       PROCEDURE DIVISION.
           CALL 'COUNTER'.
           CALL 'COUNTER'.
           DISPLAY 'OUTER SEES ' SHARED-COUNT.
           STOP RUN.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COUNTER.
       PROCEDURE DIVISION.
           ADD 1 TO SHARED-COUNT.
           CALL 'REPORTER'.
       END PROGRAM COUNTER.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. REPORTER IS COMMON.
       PROCEDURE DIVISION.
           DISPLAY 'REPORTER SEES ' SHARED-COUNT.
       END PROGRAM REPORTER.
       END PROGRAM OUTER.
```

```{.output}
REPORTER SEES 1
REPORTER SEES 2
OUTER SEES 2
```

And here the difference `INITIAL` makes.  `KEEPS` remembers its count
from one call to the next; `FRESH` starts again each time:

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MAIN.
       PROCEDURE DIVISION.
           CALL 'KEEPS'. CALL 'KEEPS'.
           CALL 'FRESH'. CALL 'FRESH'.
           STOP RUN.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. KEEPS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  N               PIC 9 VALUE 0.
       PROCEDURE DIVISION.
           ADD 1 TO N.
           DISPLAY 'KEEPS ' N.
       END PROGRAM KEEPS.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. FRESH IS INITIAL.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  N               PIC 9 VALUE 0.
       PROCEDURE DIVISION.
           ADD 1 TO N.
           DISPLAY 'FRESH ' N.
       END PROGRAM FRESH.
       END PROGRAM MAIN.
```

```{.output}
KEEPS 1
KEEPS 2
FRESH 1
FRESH 1
```

The paragraphs that follow `PROGRAM-ID` in COBOL 85, `AUTHOR`,
`INSTALLATION`, `DATE-WRITTEN`, `DATE-COMPILED`, `SECURITY` and
`REMARKS`, are comment-entries: their text, to the next paragraph, is
not read.  They are obsolete in COBOL 85 and deleted in 2002, but
s32-cobc takes them as comments under every switch.  `-warn-74` and
`-warn-extensions` name them.

A COBOL 2002 user-defined function begins with `FUNCTION-ID` in place
of `PROGRAM-ID`; chapter 14 describes it.

## The configuration section

```
ENVIRONMENT DIVISION.
CONFIGURATION SECTION.
[SOURCE-COMPUTER. [computer-name] [WITH DEBUGGING MODE].]
[OBJECT-COMPUTER. [computer-name]
    [PROGRAM COLLATING SEQUENCE IS alphabet-name].]
[SPECIAL-NAMES. clause ... .]
[REPOSITORY. ...]
```

A computer-name is any word, and documents the program.  `WITH
DEBUGGING MODE` compiles the debugging lines, those with `D` in
column 7, which are otherwise comments:

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DEBUGGED.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. SLOW-32 WITH DEBUGGING MODE.
       PROCEDURE DIVISION.
      D    DISPLAY 'DEBUGGING LINE'.
           DISPLAY 'ALWAYS'.
           STOP RUN.
```

```{.output}
DEBUGGING LINE
ALWAYS
```

`PROGRAM COLLATING SEQUENCE` names an alphabet of `SPECIAL-NAMES`
(below).  Comparisons of alphanumeric data then follow that alphabet's
order, as do condition-names and the control breaks of a report, and
`SORT` and `MERGE` keys unless the statement names its own sequence.
A contained program follows its container's sequence unless it names
its own.  `MEMORY SIZE` and `SEGMENT-LIMIT` are read past; the first is
obsolete, and is refused under `-std=2002`.

`REPOSITORY` (COBOL 2002) names the functions and program prototypes
a program uses; chapters 8 and 14 describe it.

## SPECIAL-NAMES

`SPECIAL-NAMES` gives names to things outside the program and
changes some of the language's defaults.  Its clauses may come in any
order, and the paragraph ends with one period.

| Clause | What it does | Where |
|---|---|---|
| a device name `IS` mnemonic-name | names a device for `ACCEPT`, `DISPLAY` and `WRITE ... ADVANCING` | below |
| `SWITCH-n` | names an external switch and its states | below |
| `ALPHABET` | a collating sequence, or a code for `CODE-SET` | below |
| `SYMBOLIC CHARACTERS` | names a character by its position | below |
| `CLASS` | a class of characters, for the class condition | below |
| `CURRENCY SIGN` | the currency symbol of `PICTURE` | below |
| `DECIMAL-POINT IS COMMA` | swaps the roles of comma and period | below |
| `CURSOR`, `CRT STATUS` | the screen's cursor and status items | chapter 13 |
| `LOCALE`, `ORDER TABLE` | (2002) locales and their collation | chapter 17 |
| `DYNAMIC LENGTH STRUCTURE` | (2014) the form of a dynamic-length item | chapter 4 |

### Devices

| Device name | Is |
|---|---|
| `SYSIN`, `STDIN`, `SYSIPT` | standard input |
| `SYSOUT`, `STDOUT`, `CONSOLE`, `SYSLST`, `SYSPRINT` | standard output |
| `SYSERR`, `STDERR` | standard error |
| `C01`, `FORMFEED`, `CSP` | the top of a new page, for `WRITE ... ADVANCING` |

A device name may be used as it is, `DISPLAY ... UPON SYSERR`, or
given a mnemonic-name by `SPECIAL-NAMES` and used by that.

### Switches

`SWITCH-1` to `SWITCH-8` are external switches, set before the run
begins.  A switch is on when the environment variable
`COB_SWITCH_1`, and so on, is `ON`, as GnuCOBOL has it.  Each switch
may be given a mnemonic-name, and condition-names for its two states,
which the program tests as it would a condition-name of its own.

### Classes, the currency sign and the decimal point

`CLASS name IS` a list of characters and ranges of them defines a
class, and `item IS name` is true when every character of the item is
in it.  `CURRENCY SIGN IS literal` makes the literal the currency
symbol of `PICTURE` strings in place of `$`.  In COBOL 85 it is one
character, and one byte.  In COBOL 2002 a longer currency string, or
one in UTF-8 such as `£`, is written with a `PICTURE SYMBOL` that
stands for it in the pictures.  `DECIMAL-POINT IS COMMA` makes the
comma the decimal point, in pictures and in numeric literals, and the
period the separator of thousands.

Here a program uses all of these, with the switch turned on in its
environment:

```{.cobol .run opts="-std=2002" env="COB_SWITCH_1=ON"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SPECIAL.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           SYSERR IS ERROR-OUT
           SWITCH-1 IS TRACE-SWITCH ON STATUS IS TRACING
           CLASS HEX-DIGIT IS '0' THRU '9' 'A' THRU 'F'
           CURRENCY SIGN IS '£' WITH PICTURE SYMBOL 'L'
           DECIMAL-POINT IS COMMA.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  PRICE           PIC LLL9,99.
       01  AMOUNT          PIC 9(3)V99 VALUE 12,5.
       01  CODE-IN         PIC X(4) VALUE '1F2A'.
       PROCEDURE DIVISION.
           MOVE AMOUNT TO PRICE.
           DISPLAY PRICE.
           IF CODE-IN IS HEX-DIGIT
               DISPLAY 'HEX'
           END-IF.
           IF TRACING
               DISPLAY 'TRACING'
           END-IF.
           DISPLAY 'DONE' UPON ERROR-OUT.
           STOP RUN.
```

```{.output}
 £12,50
HEX
TRACING
```

`DONE` went to standard error, which is not shown.

### Alphabets and symbolic characters

`ALPHABET name IS` gives a name to a character code, which a program
then uses as its collating sequence, or with `CODE-SET` to read and
write a file in that code (chapter 9):

- `NATIVE`, `STANDARD-1` and `STANDARD-2` are the machine's own
  order: byte values, which for ASCII text is ASCII's order.
- `EBCDIC` is IBM's code page 037.  As a collating sequence it sorts
  lower case before upper case and letters before digits, as a
  mainframe does.
- A list of literals gives an order of its own: the characters listed
  first, in the order listed, with `THRU` for a range and `ALSO` for
  characters of equal rank, and every character not listed after
  them, in the native order.

`SYMBOLIC CHARACTERS name IS n` makes the name a figurative constant
for the character at ordinal position *n*, counted from 1: the byte
value *n* − 1, or in the alphabet named by an `IN` phrase, the
character at that position of the alphabet.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COLLATE.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       OBJECT-COMPUTER. SLOW-32
           PROGRAM COLLATING SEQUENCE IS MAINFRAME.
       SPECIAL-NAMES.
           ALPHABET MAINFRAME IS EBCDIC
           SYMBOLIC CHARACTERS STAR IS 43.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  LOWER-A         PIC X VALUE 'a'.
       01  UPPER-A         PIC X VALUE 'A'.
       01  DIGIT-1         PIC X VALUE '1'.
       PROCEDURE DIVISION.
           IF LOWER-A < UPPER-A AND UPPER-A < DIGIT-1
               DISPLAY STAR 'EBCDIC ORDER: a < A < 1' STAR
           END-IF.
           STOP RUN.
```

```{.output}
*EBCDIC ORDER: a < A < 1*
```

Position 43 is the byte 42, `*`.

### Not taken

RM/COBOL's `NUMERIC SIGN IS TRAILING [SEPARATE]`, which changes the
default form of a signed item, is refused as not implemented; the
sign is the standard's, overpunched in the last digit.  An unknown
clause is refused by name.

## The OPTIONS paragraph

COBOL 2002 put an `OPTIONS` paragraph after the identification
division's `PROGRAM-ID`, to set defaults for the arithmetic and data
of the program and the programs it contains:

| Clause | Edition | What it does |
|---|---|---|
| `ARITHMETIC IS NATIVE` | 2002 | the implementor's arithmetic; the default |
| `ARITHMETIC IS STANDARD-DECIMAL` | 2014 | 34-digit decimal arithmetic throughout (chapter 5) |
| `DEFAULT ROUNDED MODE IS mode` | 2014 | the mode of a `ROUNDED` that names none |
| `ENTRY-CONVENTION IS COBOL` | 2002 | the one convention there is |
| `FLOAT-BINARY DEFAULT IS ...` | 2014 | the byte order of the binary floating-point usages |
| `FLOAT-DECIMAL DEFAULT IS ...` | 2014 | the encoding and byte order of the decimal ones |
| `INTERMEDIATE ROUNDING IS mode` | 2014 | how intermediate results are rounded |
| `INITIALIZE section TO value` | 2023 | the value of items with no `VALUE` clause |

`ARITHMETIC IS STANDARD`, obsolete in 2014 and removed in 2023, is
refused, as is `STANDARD-BINARY`.  `DEFAULT ROUNDED` and `ROUNDED MODE`
are taken under `-std=2002` as well, as an extension:

```{.cobol .run opts="-std=2014"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ROUNDS.
       OPTIONS.
           DEFAULT ROUNDED MODE IS NEAREST-EVEN.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  N               PIC 9.
       PROCEDURE DIVISION.
           COMPUTE N ROUNDED = 2.5.
           DISPLAY N.
           COMPUTE N ROUNDED = 3.5.
           DISPLAY N.
           COMPUTE N ROUNDED MODE IS AWAY-FROM-ZERO = 2.5.
           DISPLAY N.
           STOP RUN.
```

```{.output}
2
4
3
```
