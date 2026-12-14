# Intrinsic Functions

An intrinsic function is written `FUNCTION name` with its arguments in
parentheses, and stands for a value wherever an item of its class
could be used as a sending operand.  The 1989 amendment to COBOL 85
brought 42 functions; COBOL 2002, 2014 and 2023 added the rest, and
s32-cobc takes each from the edition that introduced it.  User-defined
functions are chapter 14.

## Writing a function reference

```
FUNCTION name [( argument ... )] [(start:length)]
```

Arguments are separated by spaces or commas.  An argument may be a
literal, an item, an arithmetic expression where a number is wanted,
or another function.  Where a function takes a list of numbers or of
strings, `ALL` in place of a subscript passes every element of a
table (chapter 7).  An alphanumeric or national function's value may
be reference-modified like an item.

COBOL 2002 lets the word `FUNCTION` be left out when the program's
`REPOSITORY` paragraph says so: `FUNCTION ALL INTRINSIC`, or `FUNCTION
name ... INTRINSIC` for some.  The names then become reserved words in
that program.

There are four kinds of function: alphanumeric, national and Boolean
functions, whose values are strings of those classes; numeric
functions; and integer functions, numeric functions whose value is
always an integer.  A numeric function may be used anywhere a numeric
sending item may.  Where an integer is required, as in another
function's integer argument, only an integer function or an integer
item is taken.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STRINGS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  NAME                PIC X(12) VALUE '  Ada Byron'.
       01  CODE-1              PIC 999.
       PROCEDURE DIVISION.
           DISPLAY '[' FUNCTION UPPER-CASE(NAME) ']'.
           DISPLAY '[' FUNCTION TRIM(NAME) ']'.
           DISPLAY '[' FUNCTION TRIM(NAME LEADING) ']'.
           DISPLAY '[' FUNCTION REVERSE(FUNCTION TRIM(NAME)) ']'.
           DISPLAY FUNCTION LENGTH(FUNCTION TRIM(NAME)).
           DISPLAY FUNCTION UPPER-CASE(FUNCTION TRIM(NAME))(1:3).
           MOVE FUNCTION ORD('A') TO CODE-1.
           DISPLAY CODE-1 ' ' FUNCTION CHAR(CODE-1 + 1).
           STOP RUN.
```

```{.output}
[  ADA BYRON ]
[Ada Byron]
[Ada Byron ]
[noryB adA]
9
ADA
066 B
```

`ORD` and `CHAR` count from 1: the character with code 65, `A`, has
ordinal 66.

## How a numeric value is held

A numeric function's value is a number of up to 38 digits, kept to
the digits it needs.  The functions that a double-precision
calculation gives (the trigonometric functions, `SQRT`, `LOG`, `EXP`
and the rest of those marked "15 digits" below) are exact to 15
significant digits; past those the value is zeros, so that every
engine gives the same answer.  `PI` and `E` have 31 decimals.  The
statistical functions, `MEAN` and the others, are exact decimal
arithmetic.

How such a value looks when it is displayed directly is the
implementor's choice, and s32-cobc shows its sign, nine digits before
the point and its fraction; an integer function shows a sign and 18
digits; the calendar functions and `LENGTH` show their digits without
a sign.  To print a value in a form of your own, move it, or compute
into, an item with the picture you want.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. NUMBERS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  RESULT              PIC -(5)9.9(4).
       01  WHOLE               PIC -(5)9.
       01  AMOUNT-TEXT         PIC X(12) VALUE ' $1,234.50 '.
       01  BAD-TEXT            PIC X(12) VALUE '12.3.4'.
       PROCEDURE DIVISION.
           DISPLAY FUNCTION SQRT(2).
           DISPLAY FUNCTION MOD(-7 3) ' ' FUNCTION REM(-7 3).
           COMPUTE RESULT = FUNCTION SQRT(2).
           DISPLAY '[' RESULT ']'.
           COMPUTE WHOLE = FUNCTION INTEGER(-1.5).
           DISPLAY '[' WHOLE ']'.
           COMPUTE WHOLE = FUNCTION INTEGER-PART(-1.5).
           DISPLAY '[' WHOLE ']'.
           COMPUTE RESULT = FUNCTION NUMVAL-C(AMOUNT-TEXT) * 2.
           DISPLAY '[' RESULT ']'.
           COMPUTE RESULT = FUNCTION PI.
           DISPLAY '[' RESULT ']'.
           DISPLAY FUNCTION TEST-NUMVAL(BAD-TEXT).
           STOP RUN.
```

```{.output}
+000000001.41421356237310
+000000000000000002 -000000001.000000000
[     1.4142]
[    -2]
[    -1]
[  2469.0000]
[     3.1415]
+000000000000000005
```

`INTEGER` is the greatest integer not above its argument, and
`INTEGER-PART` drops the fraction.  `MOD` takes the divisor's sign and
`REM` the dividend's.  `TEST-NUMVAL` gives 0 for a string `NUMVAL`
takes, and otherwise the position of the first character in error.

## When an argument is wrong

An argument outside a function's rules, such as `MOD(1 0)` or the
`SQRT` of a negative number, raises `EC-ARGUMENT-FUNCTION` when that
exception is checked (chapter 15).  Unchecked, the value is the
implementor's, and s32-cobc returns 0.  An argument of the wrong class,
such as `SQRT` of an alphanumeric item, is refused when the program is
compiled.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ZERO-DIVISOR.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  D                   PIC 9 VALUE 0.
       01  R                   PIC -9.
       PROCEDURE DIVISION.
           COMPUTE R = FUNCTION MOD(7 D).
           DISPLAY '[' R ']'.
           STOP RUN.
```

```{.output}
[ 0]
```

## Dates and times

The calendar functions count days from 1 January 1601, day 1, in the
Gregorian calendar, to 31 December 9999.  `INTEGER-OF-DATE` takes a
date as an integer `YYYYMMDD` and `INTEGER-OF-DAY` one as `YYYYDDD`;
`DATE-OF-INTEGER` and `DAY-OF-INTEGER` turn a day number back.  The
difference of two day numbers is the days between the dates, and a
day number's remainder by 7 is its day of the week: 1 for Monday
through 6 for Saturday, 0 for Sunday.  A date outside the range is an
incorrect argument (see above).
`TEST-DATE-YYYYMMDD` and `TEST-DAY-YYYYDDD` (2002) check a date: 0 if
it is valid, 1 if the year is wrong, 2 the month and 3 the day.

`CURRENT-DATE` is 21 characters: `YYYYMMDDhhmmsscc` and the offset
from UTC, `+hhmm` or `-hhmm`.  `WHEN-COMPILED` has the same form, for
when the program was compiled.  COBOL 2014's `FORMATTED-DATE`,
`FORMATTED-TIME`, `FORMATTED-DATETIME` and `FORMATTED-CURRENT-DATE`
write a date or a time in an ISO 8601 form given as a literal, and
`INTEGER-OF-FORMATTED-DATE`, `SECONDS-FROM-FORMATTED-TIME` and
`TEST-FORMATTED-DATETIME` read one.

```{.cobol .run opts="-std=2014"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. DATES.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  DAY-1               PIC 9(7).
       01  DAY-2               PIC 9(7).
       01  DAYS-BETWEEN        PIC ZZZ9.
       01  WEEKDAY             PIC 9.
       PROCEDURE DIVISION.
           COMPUTE DAY-1 = FUNCTION INTEGER-OF-DATE(20260101).
           COMPUTE DAY-2 = FUNCTION INTEGER-OF-DATE(20261214).
           COMPUTE DAYS-BETWEEN = DAY-2 - DAY-1.
           COMPUTE WEEKDAY = FUNCTION MOD(DAY-2 7).
           DISPLAY DAYS-BETWEEN ' DAYS, WEEKDAY ' WEEKDAY.
           DISPLAY FUNCTION DATE-OF-INTEGER(DAY-1 + 90).
           DISPLAY FUNCTION DAY-OF-INTEGER(DAY-2).
           DISPLAY FUNCTION FORMATTED-DATE('YYYY-MM-DD' DAY-2).
           DISPLAY FUNCTION FORMATTED-DATE('YYYY-Www-D' DAY-2).
           DISPLAY FUNCTION FORMATTED-TIME('hh:mm:ss' 45296).
           DISPLAY FUNCTION TEST-DATE-YYYYMMDD(20260230).
           STOP RUN.
```

```{.output}
 347 DAYS, WEEKDAY 1
20260401
2026348
2026-12-14
2026-W51-1
12:34:56
+000000000000000003
```

## Statistics

`MAX`, `MIN`, `MEAN`, `MEDIAN`, `MIDRANGE`, `RANGE`, `SUM`,
`VARIANCE` and `STANDARD-DEVIATION` take any number of numeric
arguments, and `ORD-MAX` and `ORD-MIN` give the position of the
largest or smallest.  `MAX`, `MIN`, `ORD-MAX` and `ORD-MIN` also take
strings, all of one class.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. STATISTICS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  SCORES-DATA         PIC X(15) VALUE '072085091064088'.
       01  SCORES REDEFINES SCORES-DATA.
           05  SCORE           PIC 999 OCCURS 5.
       01  SHOW                PIC ZZ9.99.
       01  POS                 PIC 9.
       PROCEDURE DIVISION.
           COMPUTE SHOW = FUNCTION MEAN(SCORE(ALL)).
           DISPLAY 'MEAN   ' SHOW.
           COMPUTE SHOW = FUNCTION MEDIAN(SCORE(ALL)).
           DISPLAY 'MEDIAN ' SHOW.
           COMPUTE SHOW = FUNCTION STANDARD-DEVIATION(SCORE(ALL)).
           DISPLAY 'STDDEV ' SHOW.
           COMPUTE SHOW = FUNCTION RANGE(SCORE(ALL)).
           DISPLAY 'RANGE  ' SHOW.
           COMPUTE POS = FUNCTION ORD-MAX(SCORE(ALL)).
           DISPLAY 'BEST IS SCORE ' POS.
           DISPLAY FUNCTION MAX('PEAR' 'APPLE' 'PLUM').
           STOP RUN.
```

```{.output}
MEAN    80.00
MEDIAN  85.00
STDDEV  10.29
RANGE   27.00
BEST IS SCORE 3
PLUM
```

## COBOL 2023's string functions

COBOL 2023 adds functions for strings that programs used to write by
hand: `CONCAT` joins its arguments, `SUBSTITUTE` replaces every
occurrence of one string with another, `FIND-STRING` gives the
position of a string in another, `BASECONVERT` changes a number
written in one base to another, and `CONVERT` turns text into its
hexadecimal digits and back.

```{.cobol .run opts="-std=2023"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. NEWER.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  PATH                PIC X(20) VALUE '/usr/local/bin'.
       PROCEDURE DIVISION.
           DISPLAY FUNCTION CONCAT('ABC' '-' 'DEF').
           DISPLAY FUNCTION SUBSTITUTE(FUNCTION TRIM(PATH) '/' '\').
           DISPLAY FUNCTION FIND-STRING(PATH 'local').
           DISPLAY FUNCTION BASECONVERT('FF' 16 2).
           DISPLAY FUNCTION CONVERT('Hi' ANUM ANUM HEX).
           STOP RUN.
```

```{.output}
ABC-DEF
\usr\local\bin
6
11111111
4869
```

## The functions

The table lists every function s32-cobc takes, with the edition that
brought it: 1989 is the amendment to COBOL 85, taken under every
`-std`.  "Integer" and "numeric" are the kinds above; "15 digits"
marks a value computed in double precision.  A function takes its
arguments in the order shown; `[ ]` marks one that may be left out,
and `...` a list.

| Function | Since | Value |
|----------------------------------------|-------|-------------------------------------------|
| `ABS(n)` | 2002 | numeric: the absolute value |
| `ACOS(n)` | 1989 | numeric, 15 digits: the arc cosine, in radians |
| `ANNUITY(rate periods)` | 1989 | numeric, 15 digits: the payment ratio of an annuity |
| `ASIN(n)` | 1989 | numeric, 15 digits: the arc sine |
| `ATAN(n)` | 1989 | numeric, 15 digits: the arc tangent |
| `BASECONVERT(text from to)` | 2023 | alphanumeric: the number in another base |
| `BOOLEAN-OF-INTEGER(n [len])` | 2002 | Boolean: the bits of an integer |
| `BYTE-LENGTH(x)` | 2002 | integer: the size in bytes |
| `CHAR(n)` | 1989 | alphanumeric: the character of ordinal *n* |
| `CHAR-NATIONAL(n)` | 2002 | national: the national character of ordinal *n* |
| `COMBINED-DATETIME(day seconds)` | 2014 | numeric: a day number and seconds as one number |
| `CONCAT(x ...)` | 2023 | alphanumeric or national: the arguments joined |
| `CONVERT(x from to)` | 2023 | the text in another representation, such as hexadecimal |
| `COS(n)` | 1989 | numeric, 15 digits: the cosine |
| `CURRENT-DATE` | 1989 | alphanumeric: the date, time and UTC offset, 21 characters |
| `DATE-OF-INTEGER(day)` | 1989 | integer: `YYYYMMDD` |
| `DATE-TO-YYYYMMDD(date [window [year]])` | 2002 | integer: a `YYMMDD` date with its century |
| `DAY-OF-INTEGER(day)` | 1989 | integer: `YYYYDDD` |
| `DAY-TO-YYYYDDD(date [window [year]])` | 2002 | integer: a `YYDDD` date with its century |
| `DISPLAY-OF(national [replacement])` | 2002 | alphanumeric: national text as UTF-8 |
| `E` | 2002 | numeric: *e*, to 31 decimals |
| `EXCEPTION-FILE`, `-FILE-N` | 2002 | alphanumeric, national: the file status and name of the last I-O exception |
| `EXCEPTION-LOCATION`, `-LOCATION-N` | 2002 | where the last exception was raised |
| `EXCEPTION-STATEMENT` | 2002 | alphanumeric: the statement that raised it |
| `EXCEPTION-STATUS` | 2002 | alphanumeric: its name |
| `EXP(n)` | 2002 | numeric, 15 digits: *e* to the power *n* |
| `EXP10(n)` | 2002 | numeric, 15 digits: 10 to the power *n* |
| `FACTORIAL(n)` | 1989 | integer: *n*!, exact to 33! |
| `FIND-STRING(text what [LAST] [START AFTER n] [ANYCASE])` | 2023 | integer: where *what* starts in *text*, 0 if nowhere |
| `FORMATTED-CURRENT-DATE(format)` | 2014 | the current date and time in an ISO 8601 form |
| `FORMATTED-DATE(format day)` | 2014 | a day number as an ISO 8601 date |
| `FORMATTED-DATETIME(format day seconds [offset])` | 2014 | the two together |
| `FORMATTED-TIME(format seconds [offset])` | 2014 | seconds past midnight as an ISO 8601 time |
| `FRACTION-PART(n)` | 2002 | numeric: the part after the point, with the sign |
| `HIGHEST-ALGEBRAIC(item)` | 2002 | numeric: the greatest value the item can hold |
| `INTEGER(n)` | 1989 | integer: the greatest integer not above *n* |
| `INTEGER-OF-BOOLEAN(b)` | 2002 | integer: the bits as a number |
| `INTEGER-OF-DATE(date)` | 1989 | integer: the day number of `YYYYMMDD` |
| `INTEGER-OF-DAY(date)` | 1989 | integer: the day number of `YYYYDDD` |
| `INTEGER-OF-FORMATTED-DATE(format text)` | 2014 | integer: the day number of an ISO 8601 date |
| `INTEGER-PART(n)` | 1989 | integer: *n* without its fraction |
| `LENGTH(x)` | 1989 | integer: the length in characters |
| `LOCALE-COMPARE(a b [locale])` | 2002 | `<`, `=` or `>` by a locale's collation (chapter 17) |
| `LOCALE-DATE(date [locale])` | 2002 | a date as a locale writes it |
| `LOCALE-TIME(time [locale])` | 2002 | a time as a locale writes it |
| `LOCALE-TIME-FROM-SECONDS(s [locale])` | 2014 | likewise, from seconds past midnight |
| `LOG(n)` | 1989 | numeric, 15 digits: the natural logarithm |
| `LOG10(n)` | 1989 | numeric, 15 digits: the logarithm to base 10 |
| `LOWER-CASE(x)` | 1989 | the text in lower case |
| `LOWEST-ALGEBRAIC(item)` | 2002 | numeric: the least value the item can hold |
| `MAX(x ...)` | 1989 | the greatest argument |
| `MEAN(n ...)` | 1989 | numeric: the arithmetic mean |
| `MEDIAN(n ...)` | 1989 | numeric: the middle value |
| `MIDRANGE(n ...)` | 1989 | numeric: the mean of the greatest and least |
| `MIN(x ...)` | 1989 | the least argument |
| `MOD(n m)` | 1989 | integer: *n* modulo *m*, with *m*'s sign |
| `MODULE-NAME(kind)` | 2023 | alphanumeric: the name of this program or another in its run |
| `NATIONAL-OF(text [replacement])` | 2002 | national: UTF-8 text as national |
| `NUMVAL(text)` | 1989 | numeric: a number written as text |
| `NUMVAL-C(text [currency])` | 1989 | numeric: likewise, with a currency sign and commas |
| `NUMVAL-F(text)` | 2002 | numeric: likewise, a floating-point form such as `1.5E+3` |
| `ORD(c)` | 1989 | integer: the character's ordinal, its code plus 1 |
| `ORD-MAX(x ...)`, `ORD-MIN(x ...)` | 1989 | integer: the position of the greatest or least |
| `PI` | 2002 | numeric: π, to 31 decimals |
| `PRESENT-VALUE(rate amount ...)` | 1989 | numeric, 15 digits: the amounts discounted |
| `RANDOM([seed])` | 1989 | numeric: a number from 0 up to 1 |
| `RANGE(n ...)` | 1989 | numeric: greatest less least |
| `REM(n m)` | 1989 | numeric: the remainder, with *n*'s sign |
| `REVERSE(x)` | 1989 | the text backwards |
| `SECONDS-FROM-FORMATTED-TIME(format text)` | 2014 | numeric: an ISO 8601 time as seconds |
| `SECONDS-PAST-MIDNIGHT` | 2014 | numeric: now, in seconds |
| `SIGN(n)` | 2002 | integer: -1, 0 or 1 |
| `SIN(n)` | 1989 | numeric, 15 digits: the sine |
| `SMALLEST-ALGEBRAIC(item)` | 2023 | numeric: the least positive value the item can hold |
| `SQRT(n)` | 1989 | numeric, 15 digits: the square root |
| `STANDARD-COMPARE(a b [order [level]])` | 2002 | `<`, `=` or `>` by the ISO 14651 ordering |
| `STANDARD-DEVIATION(n ...)` | 1989 | numeric, 15 digits |
| `SUBSTITUTE(text from to ...)` | 2023 | each *from* replaced by its *to* |
| `SUM(n ...)` | 1989 | numeric: the total |
| `TAN(n)` | 1989 | numeric, 15 digits: the tangent |
| `TEST-DATE-YYYYMMDD(date)` | 2002 | integer: 0 if valid, else the part in error |
| `TEST-DAY-YYYYDDD(date)` | 2002 | integer: likewise |
| `TEST-FORMATTED-DATETIME(format text)` | 2014 | integer: 0, or the position in error |
| `TEST-NUMVAL(text)`, `-C`, `-F` | 2002 | integer: 0, or the position in error |
| `TRIM(x [LEADING or TRAILING])` | 2014 | the text without its leading or trailing spaces |
| `UPPER-CASE(x)` | 1989 | the text in upper case |
| `VARIANCE(n ...)` | 1989 | numeric: the variance |
| `WHEN-COMPILED` | 1989 | alphanumeric: when the program was compiled, as `CURRENT-DATE` |
| `YEAR-TO-YYYY(year [window [year]])` | 2002 | integer: a two-digit year with its century |

`TRIM` is taken under `-std=85` and `-std=2002` too, as programs of
those editions came to use it; `-warn-extensions` names it there.
