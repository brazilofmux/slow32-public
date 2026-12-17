# Functions {#functions}

This chapter has the functions that work on numbers and strings, and
those for the date, the time and the environment.  The functions that
belong to the screen, to files and to the machine are with their
subjects:

| Functions | Chapter |
|---|---|
| `LBOUND` `UBOUND` | 8, arrays |
| `TAB` `SPC` `POS` `CSRLIN` `INKEY$` `INPUT$` `SCREEN` | 10, the screen |
| `EOF` `LOF` `LOC` `SEEK` `FREEFILE` `INPUT$` | 11, files |
| `POINT` `PMAP` `PLAY` | 12, graphics and sound |
| `ERR` `ERL` | 13, errors |
| `PEEK` `INP` `VARPTR` `VARSEG` `SADD` `FRE` `STICK` `STRIG` `PEN` | 14, the machine |

A function takes its arguments in parentheses after its name.  One that
takes none is written without them: `TIMER`, `DATE$`, `RND`.  A name that
ends in `$` gives a string.

In what follows *x* is a number, *n* a number that is rounded to a whole
one, and *s$* a string.  A rounded argument must fit an `INTEGER`, or it
is error 6, `Overflow`.  A number where a string should be, or a string
for a number, is error 13, `Type mismatch`, which `s32bc` finds before
the program runs.

## Arithmetic {#numeric-functions}

| Function | Value | Type |
|---|---|---|
| `ABS(x)` | *x* without its sign | that of *x* |
| `SGN(x)` | -1, 0 or 1, as *x* is negative, zero or positive | `INTEGER` |
| `INT(x)` | the greatest whole number not above *x* | that of *x* |
| `FIX(x)` | *x* without its fraction | that of *x* |
| `CINT(x)` | *x* rounded | `INTEGER` |
| `CLNG(x)` | *x* rounded | `LONG` |
| `CSNG(x)` | *x* | `SINGLE` |
| `CDBL(x)` | *x* | `DOUBLE` |
| `SQR(x)` | the square root | real |
| `EXP(x)` | e to the power *x* | real |
| `LOG(x)` | the natural logarithm | real |
| `SIN(x)` `COS(x)` `TAN(x)` | of an angle in radians | real |
| `ATN(x)` | the angle whose tangent is *x*, from -pi/2 to pi/2 | real |

A function whose type is *real* gives a `DOUBLE` if *x* is a `DOUBLE` or
a `LONG`, and otherwise a `SINGLE`.

There are four ways to a whole number, and they differ for fractions and
for negative numbers.  Rounding takes an exact half to the even
neighbour:

```{.basic .run}
PRINT "x", "INT", "FIX", "CINT"
FOR i = 1 TO 4
    READ x
    PRINT x, INT(x), FIX(x), CINT(x)
NEXT
DATA 2.5, 3.5, -2.5, -3.7
PRINT SQR(2); SQR(2#); ATN(1) * 4; ATN(1#) * 4
```

```{.output}
x             INT           FIX           CINT
 2.5           2             2             2 
 3.5           3             3             4 
-2.5          -3            -2            -2 
-3.7          -4            -3            -4 
 1.414214  1.414213562373095  3.141593  3.141592653589793 
```

`INT` and `FIX` keep the type, so they work on numbers that no `LONG`
can hold.  `CINT` and `CLNG` of a number too large for their type are
error 6.

`SQR` of a negative number, and `LOG` of zero or a negative number, are
error 5, `Illegal function call`.  `EXP` is error 6 where the result is
too large: above 88.7 for a `SINGLE`, above 709.7 for a `DOUBLE`.  `ABS`
of -32768 in an `INTEGER` is error 6 too.

The other functions of trigonometry come from these:

```{.basic .run}
pi# = 4 * ATN(1#)
PRINT USING "##.####"; SIN(30 * pi# / 180)
x = .5
PRINT USING "##.####"; ATN(x / SQR(1 - x * x)); pi# / 6
PRINT USING "##.####"; LOG(1000) / LOG(10)
```

```{.output}
 0.5000
 0.5236 0.5236
 3.0000
```

## Random numbers {#random}

```
RND [(x)]
RANDOMIZE [x]
```

`RND` gives a `SINGLE` from 0 up to but not including 1.  The numbers are
QBasic's, in QBasic's order, and a program gets the same ones every time
it runs, unless `RANDOMIZE` has started the series elsewhere.

| | |
|---|---|
| `RND`, `RND(x)` with *x* above 0 | the next number |
| `RND(0)` | the last number again |
| `RND(x)` with *x* below 0 | starts the series at a place *x* decides, and gives its first number |

`RANDOMIZE x` starts the series at a place that *x* decides together with
where the series is.  `RANDOMIZE TIMER` makes each run different.
`RANDOMIZE` alone asks for a number: `Random-number seed (-32768 to
32767)?`.

A whole number from *a* to *b* is `INT(RND * (b - a + 1)) + a`:

```{.basic .run}
PRINT RND; RND; RND(0)
FOR i = 1 TO 10
    PRINT INT(RND * 6) + 1;
NEXT
PRINT
```

```{.output}
 .7055475  .533424  .533424 
 4  2  2  5  1  5  5  5  1  3 
```

For the same series each time, whatever came before, use `x = RND(-1)`
and then `RANDOMIZE` with a number.

## Parts of strings {#string-functions}

| Function | Value |
|---|---|
| `LEN(s$)` | how many characters |
| `LEFT$(s$, n)` | the first *n* characters |
| `RIGHT$(s$, n)` | the last *n* characters |
| `MID$(s$, start)` | from character *start* to the end |
| `MID$(s$, start, n)` | *n* characters from there |
| `INSTR([start,] s$, t$)` | where `t$` first is in `s$`, or 0 |

Characters are counted from 1.  Where the string has fewer than asked
for, the result is as many as there are, and it is empty if *start* is
past the end:

```{.basic .run}
a$ = "structure"
PRINT LEFT$(a$, 6); " "; RIGHT$(a$, 3); " "; MID$(a$, 3, 4)
PRINT LEN(a$); LEN(LEFT$(a$, 20)); LEN(MID$(a$, 10))
PRINT INSTR(a$, "u"); INSTR(5, a$, "u"); INSTR(a$, "x")
```

```{.output}
struct ure ruct
 9  9  0 
 4  7  0 
```

A negative *n*, and a *start* below 1, are error 5.

`INSTR` looks from *start* on, or from 1, and its answer counts from the
start of `s$` in either case.  It tells capitals from small letters.  An
empty `t$` is found at *start*, unless *start* is past the end of `s$`,
when the answer is 0.

This takes a line apart into words:

```{.basic .run}
s$ = "the quick brown fox"
DO
    k = INSTR(s$, " ")
    IF k = 0 THEN PRINT s$: EXIT DO
    PRINT LEFT$(s$, k - 1); ",";
    s$ = MID$(s$, k + 1)
LOOP
```

```{.output}
the,quick,brown,fox
```

`LEN` of a variable, an element or a field that is not a string is the
number of bytes it takes: 2 for an `INTEGER`, 4 for a `LONG` or a
`SINGLE`, 8 for a `DOUBLE`, and for a record the sum of its fields.

### MID$ as a statement {#mid-statement}

```
MID$(target, start [, n]) = string
```

This stores characters over those that are in the target, a string
variable, element or field, from *start* on.  The target's length does
not change.  As many are stored as the string on the right has, or *n*,
or as there are to the target's end, whichever is least.

```{.basic .run}
a$ = "1999-01-31"
MID$(a$, 6) = "12": PRINT a$
MID$(a$, 1, 2) = "2026": PRINT a$
MID$(a$, 9) = "25th": PRINT a$
```

```{.output}
1999-12-31
2099-12-31
2099-12-25
```

A *start* that is not a character of the target is error 5; so is any
when the target is empty.

## Making and changing strings {#string-making}

| Function | Value |
|---|---|
| `UCASE$(s$)` | `s$` in capitals |
| `LCASE$(s$)` | `s$` in small letters |
| `LTRIM$(s$)` | `s$` without the spaces at its start |
| `RTRIM$(s$)` | `s$` without the spaces at its end |
| `SPACE$(n)` | *n* spaces |
| `STRING$(n, m)` | *n* times the character of code *m* |
| `STRING$(n, s$)` | *n* times the first character of `s$` |
| `CHR$(n)` | the character of code *n*, 0 to 255 |
| `ASC(s$)` | the code of the first character of `s$` |

`UCASE$` and `LCASE$` change the letters A to Z only.  The trims take off
spaces only, not tabs or characters of code 0.

```{.basic .run}
PRINT UCASE$("mixed Case"); LEN(RTRIM$("  ab  "))
PRINT STRING$(5, "*"); SPACE$(3); STRING$(5, 45)
PRINT ASC("A"); CHR$(66); CHR$(34); "quoted"; CHR$(34)
```

```{.output}
MIXED CASE 4 
*****   -----
 65 B"quoted"
```

`ASC` of an empty string is error 5, as are a code outside 0 to 255, a
negative count, and an empty `s$` in `STRING$`.

## Numbers as text {#conversion-functions}

| Function | Value |
|---|---|
| `STR$(x)` | *x* as `PRINT` writes it, without the space after |
| `VAL(s$)` | the number that `s$` begins with, a `DOUBLE` |
| `HEX$(x)` | *x* rounded, in base 16 |
| `OCT$(x)` | *x* rounded, in base 8 |

`STR$` of a number that is not negative begins with a space, where its
sign would be; `LTRIM$(STR$(x))` is without it.

`VAL` passes over spaces, also those inside the number, and stops at the
first character that cannot be part of one.  If there is no number, it is
0.  It reads what may be written in a program: an exponent with `E` or
`D`, and `&H` and `&O`:

```{.basic .run}
PRINT VAL("12.5 kg"); VAL("- 1 000"); VAL("1.5E3"); VAL("none")
PRINT VAL("&H1F"); VAL("&O17"); VAL("&HFFFF"); VAL("&HFFFF&")
PRINT "["; STR$(5); "]"; "["; STR$(-.5); "]"
PRINT HEX$(255); " "; OCT$(8); " "; HEX$(-1); " "; HEX$(70000)
```

```{.output}
 12.5 -1000  1500  0 
 31  15 -1  65535 
[ 5][-.5]
FF 10 FFFF 11170
```

Base 16 and base 8 have no sign.  A negative number that an `INTEGER`
holds is written as its 16 bits, and any other as its 32, and `VAL` reads
them so: four digits from `8000` up are negative, unless `&` follows.
A number past what a `LONG`
holds is error 6.

## Numbers as bytes {#byte-functions}

These turn a number into the bytes it is kept as, and back.  They are for
the fields of random-access files (chapter 11), and for files that other
programs wrote.

| To a string | Back | Bytes | Type |
|---|---|---|---|
| `MKI$(x)` | `CVI(s$)` | 2 | `INTEGER` |
| `MKL$(x)` | `CVL(s$)` | 4 | `LONG` |
| `MKS$(x)` | `CVS(s$)` | 4 | `SINGLE` |
| `MKD$(x)` | `CVD(s$)` | 8 | `DOUBLE` |
| `MKSMBF$(x)` | `CVSMBF(s$)` | 4 | `SINGLE`, Microsoft's form |
| `MKDMBF$(x)` | `CVDMBF(s$)` | 8 | `DOUBLE`, Microsoft's form |

The last two pairs use the form that GW-BASIC and QuickBASIC before
version 4 kept their numbers in.

```{.basic .run}
s$ = MKI$(1000) + MKS$(2.5)
PRINT LEN(s$); CVI(s$); CVS(MID$(s$, 3))
m$ = MKSMBF$(2.5)
FOR i = 1 TO 4: PRINT ASC(MID$(m$, i, 1)); : NEXT
PRINT CVSMBF(m$)
```

```{.output}
 6  1000  2.5 
 0  0  32  130  2.5 
```

A string with fewer bytes than the number needs is error 5; more are
passed over.  A number that does not fit is error 6.

## Date and time {#date-time}

| | |
|---|---|
| `DATE$` | the date, `mm-dd-yyyy` |
| `TIME$` | the time, `hh:mm:ss`, from 00 to 23 hours |
| `TIMER` | the seconds since midnight, with a fraction |

```
DATE$ = string
TIME$ = string
```

These two statements set the clock that `DATE$`, `TIME$` and `TIMER`
read.  It is the program's own: it goes on from what it is set to, and
the machine's clock stays as it is.  A date is the month, the day and the
year, with `-` or `/` between.  A year of two digits is 1980 to 2079.  A
time is hours and minutes, and seconds if wanted, with `:` between.

```{.basic .run}
DATE$ = "2-29-1996"
TIME$ = "7:08"
PRINT DATE$; " "; LEFT$(TIME$, 5); INT(TIMER / 60)
month = VAL(DATE$): day = VAL(MID$(DATE$, 4, 2))
PRINT month; day; VAL(RIGHT$(DATE$, 4))
```

```{.output}
02-29-1996 07:08 428 
 2  29  1996 
```

What is no date from 1980 to 2099, or no time, is error 5.

`TIMER` goes back to 0 at midnight, which a program that measures time
over it must allow for:

```{.basic}
t = TIMER
' ... the work ...
t = TIMER - t
IF t < 0 THEN t = t + 86400
```

## The environment {#environment}

| | |
|---|---|
| `ENVIRON$(s$)` | the value of the environment's variable `s$`, or an empty string |
| `ENVIRON$(n)` | the *n*th of them, `NAME=value`, or an empty string after the last |

```
ENVIRON string
```

`ENVIRON "NAME=value"` sets one, for the rest of the program.  With
nothing after the `=` it takes the name away.

```{.basic .run}
ENVIRON "COLOUR=green"
PRINT ENVIRON$("COLOUR")
ENVIRON "COLOUR="
PRINT "["; ENVIRON$("COLOUR"); "]"
```

```{.output}
green
[]
```

Capitals and small letters are different in a name.  An empty name, an
*n* outside 1 to 255, and an `ENVIRON` string with no `=` are error 5.

## Functions QBasic does not have {#extra-functions}

`sbasic` and the compilers have more, each described in chapter 15:

> `ACOS` `ACOSH` `ASIN` `ASINH` `ATANH` `ATN2` `BIN$` `CEIL` `COSH`
> `FLOOR` `INSTRREV` `JOIN$` `LOG10` `LOG2` `MAX` `MIN` `REPLACE$`
> `REVERSE$` `ROUND` `SINH` `TANH` `TRIM$`

Their names are not kept.  A program that has a variable, an array or a
procedure of such a name has that, and not the function.

## Differences from QBasic {#function-differences}

- The last digit of a `DOUBLE` from `SIN`, `COS`, `TAN`, `EXP`, `LOG` and
  `ATN` may differ, since QBasic computes with more digits than it keeps.
- `SIN`, `COS` and `TAN` of a number past 2^63 are error 5 in QBasic.
  Here they have a value.
- `EXP` gives the very small numbers below 2.2D-308, where QBasic gives
  0.
- `DATE$ =` and `TIME$ =` set the machine's clock in QBasic.
- `ENVIRON` adds what there is memory for.  In QBasic the room is DOS's,
  and a new name is usually error 7, `Out of memory`.
- A string can have 32767 characters.  QBasic may run out of string
  space first, which is error 14.
- `LEN` of a number's variable is an `INTEGER`; QBasic's is a `LONG`.
- `MID$(a$, 2) = a$`, a string stored over itself, stores what `a$` was.
  QBasic copies characters it has already changed.
- `COMMAND$` is in QuickBASIC and here (chapter 14), not in QBasic.
