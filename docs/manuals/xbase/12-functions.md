# The functions

A function is called by its name and its arguments in parentheses,
`SUBSTR(name, 1, 3)`, anywhere an expression may stand.  Both programs
have every function in this book, 293 of them: the 70 of dBASE III
PLUS, those of CA-Clipper 5.2, some of FoxPro's and dBASE IV's, and a
few of SLOW-32's own ([the last section](#index) lists them all by
where they come from).  Where the two dialects give a function
different answers the interpreter's are dBASE III's and a compiled
program's Clipper's, and the sections below say which.

A name is known by its first ten characters, as in Clipper:
`ORDLISTCLEAR()` and `ORDLISTCLEA()` are the same function.  An
argument of the wrong type is an error, dBASE III's 11 "Invalid
function argument" under the interpreter and Clipper's argument error
in a compiled program, its subcode the function's (`BASE/1110` for
`SUBSTR()`); [chapter 15](15-errors.md) has both.  Arguments left out
from the end take their defaults, and `NIL` in the middle stands for
one left out: `ASORT(a, , , block)`.

This chapter has the functions of text, numbers, dates, arrays and
values, and those of the environment.  The functions of tables,
indexes and files are in chapters [8](08-tables.md) to
[11](11-files.md), those of the screen and the keyboard in
[chapter 13](13-screen.md), and the error system's in
[chapter 15](15-errors.md); [the last section](#index) says where.

## Text {#text}

| Function | Returns |
|-------------------------------|---------------------------------------|
| `LEN(s)` | the length of `s` (an array's elements, too) |
| `SUBSTR(s, i [, n])` | `n` characters of `s` from the `i`th, all to its end without `n` |
| `LEFT(s, n)`, `RIGHT(s, n)` | the first, or the last, `n` characters |
| `AT(t, s)`, `RAT(t, s)` | where `t` first, or last, begins in `s`; 0 if nowhere |
| `STUFF(s, i, n, t)` | `s` with `n` characters from the `i`th replaced by `t` |
| `STRTRAN(s, t [, u [, i [, n]]])` | `s` with `t` replaced by `u` ("" without it): every one, or `n` from the `i`th |
| `CHRTRAN(s, from, to)` | `s` with each character of `from` replaced by `to`'s in that place, or taken out |
| `OCCURS(t, s)` | how many times `t` is in `s` |
| `UPPER(s)`, `LOWER(s)` | `s` in capitals, or in small letters |
| `PROPER(s)` | each word of `s` with a capital and then small letters |
| `TRIM(s)`, `RTRIM(s)` | `s` without its trailing blanks |
| `LTRIM(s)`, `ALLTRIM(s)` | without its leading blanks, or without both |
| `SPACE(n)`, `REPLICATE(s, n)` | `n` blanks, or `s` `n` times |
| `PADL(v, n [, c])`, `PADR`, `PADC` | `v` in `n` columns, filled with `c` on the left, the right or both |
| `ASC(s)`, `CHR(n)` | the code of `s`'s first character, or the character of code `n` |
| `ISALPHA(s)`, `ISDIGIT(s)` | `.T.` if `s` begins with a letter, or a digit |
| `ISUPPER(s)`, `ISLOWER(s)` | `.T.` if `s` begins with a capital, or a small letter |
| `LIKE(p, s)` | `.T.` if `s` matches `p`, where `*` is any characters and `?` any one |
| `SOUNDEX(s)`, `DIFFERENCE(s, t)` | `s`'s sound code, or how alike two sound (0 to 4) |

```{.xbase .run}
? SUBSTR("abcdef", 2, 3), LEFT("abc", 2), RIGHT("abc", 2)
? AT("cd", "abcdef"), RAT("a", "banana"), OCCURS("a", "banana")
? STUFF("ABCDEF", 2, 3, "xyz"), CHRTRAN("abc", "ab", "xy")
? "[" + TRIM("  a  ") + "]", "[" + ALLTRIM("  a  ") + "]"
? PROPER("hello WORLD"), LIKE("a*c", "abbc"), SOUNDEX("Robert")
? STRTRAN("To compute, or not to compute?", "compute", "be", 2)
```

```{.output}
bcd ab bc
         3          6          3
AxyzEF xyc
[  a] [a]
Hello World .T. R163
To compute, or not to be?
```

`SUBSTR()` parts the dialects at the ends of its string.  Clipper
counts a negative start from the end (`-2` is the last two
characters), gives the null string for a start past the end, and
nothing for a negative length.  dBASE III takes no start before the
first character or past the last, its error 62 "Start point out of
range", gives the null string for a start of 0, and the rest of the
string for a negative length:

```{.xbase .run}
ON ERROR ? "error", ERROR()
? SUBSTR("abcdef", -2)
? "[" + SUBSTR("abcdef", 0, 2) + "]"
? "[" + SUBSTR("abcdef", 2, -1) + "]"
ON ERROR
```

```{.output .interp}

error         62
[]
[bcdef]
```

```{.output .compiled}
ef
[ab]
[]
```

`SPACE()` of a negative number is dBASE III's error 60 under the
interpreter, the null string compiled, and `CHR()` of a code outside 0
to 255 its error 57.  `SPACE()` and `REPLICATE()` make 65,535
characters at most under the interpreter, any number compiled; a string
joined from others may be longer in both, where dBASE III stopped at
254 ([chapter 4](04-data.md));
`CHR(0)` is a character like any other, where dBASE III's was no
character at all.  `UPPER()`, `LOWER()`, `ISALPHA()` and the others
know the letters of the code page, `A` to `Z` in CP437, as dBASE III
did; in UTF-8 every letter, and `LEN()`, `SUBSTR()` and the others
count characters, not bytes ([chapter 1](01-introduction.md)).

`PADL()`, `PADR()` and `PADC()` take a number, padded as `?` shows it
less its leading blanks, and a date, as `DTOC()` gives it.  A value
longer than the width is cut to its first characters, by all three:

```{.xbase .run}
? "[" + PADL("ab", 5) + "]", "[" + PADC("ab", 5, "*") + "]"
? "[" + PADR(12, 5) + "]", "[" + PADL("abcdef", 3) + "]"
```

```{.output}
[   ab] [*ab**]
[12   ] [abc]
```

## Numbers {#numbers}

| Function | Returns |
|-------------------------------|---------------------------------------|
| `ABS(n)` | `n` without its sign |
| `INT(n)` | `n`'s whole part, toward zero |
| `ROUND(n, d)` | `n` rounded to `d` places (`d` below 0: to tens, hundreds ...) |
| `MOD(n, d)` | the remainder of `n / d`, with `d`'s sign |
| `MAX(a, b)`, `MIN(a, b)` | the larger, or the smaller (two dates too, compiled) |
| `SQRT(n)` | the square root |
| `EXP(n)`, `LOG(n)` | e to the `n`, or the natural logarithm |

`ROUND()` rounds as [chapter 5](05-expressions.md#rounding) says, a
half up under the interpreter and away from zero compiled.  `MOD()`
takes the sign of the divisor, as dBASE III's does and as Clipper's
own `MOD.PRG` gives it, not C's: `MOD(-7, 3)` is 2.  `MOD(n, 0)` is
`n`.  The `%` operator is Clipper's remainder, with the dividend's
sign; dBASE III had no `%`.

```{.xbase .run}
? MOD(-7, 3), MOD(7, -3), -7 % 3, INT(-3.7), ABS(-3.25)
? ROUND(1234.567, -2), MAX(3, 4.5), MIN(3, 4.5), SQRT(16), EXP(1)
```

```{.output .interp}
  2 -2  -1   -3  3.25
 1200.000 4.5 3.0  4.00          2.72
```

```{.output .compiled}
         2         -2         -1.00         -3          3.25
      1200          4.5          3          4.00          2.72
```

Under the interpreter `SQRT()` of a negative number is dBASE III's
error 61, and `LOG()` of zero or less its 58: execution errors, which
give a value that is no number, shown as asterisks, and let the line
finish before `ON ERROR`'s handler runs ([chapter
15](15-errors.md#execution)).  Clipper's `SQRT()` gives 0, and its
`LOG()` the overflow `?` shows as asterisks:

```{.xbase .run}
ON ERROR ? "error", ERROR()
? SQRT(-4)
? LOG(0)
ON ERROR
```

```{.output .interp}
*****
error         61
****
error         58
```

```{.output .compiled}
         0.00
*************
```

A number a function makes is shown as [chapter 5](05-expressions.md#numbers)
says: under the interpreter with dBASE III's widths, which a function
sets by what it is (`MOD()` its dividend's width and one, `ASC()` four
columns, `ROW()` and `INKEY()` three), and compiled with Clipper's ten.

## Dates and times {#dates}

| Function | Returns |
|-------------------------------|---------------------------------------|
| `DATE()`, `TIME()` | today, and the time as `hh:mm:ss` |
| `SECONDS()` | the seconds since midnight, to the hundredth |
| `CTOD(s)`, `DTOC(d)` | a date from text in `SET DATE`'s form, and back |
| `DTOS(d)` | `d` as `YYYYMMDD`, eight blanks for the blank date |
| `DAY(d)`, `MONTH(d)`, `YEAR(d)` | its numbers, 0 for the blank date |
| `DOW(d)` | the day of the week, 1 for Sunday, 0 for the blank date |
| `CDOW(d)`, `CMONTH(d)` | the day's and the month's names |
| `GOMONTH(d, n)` | `n` months on, the day kept if the month has it |
| `DMY(d)`, `MDY(d)` | "06 January 1985", "January 06, 1985" |

`CTOD()` reads a date as [chapter 4](04-data.md#types) says, and
gives the blank date for text that is none.  `00/00/00` is the blank
date in both programs.  Of the blank date `CDOW()` and `CMONTH()` give
"Unknown" under the interpreter, as dBASE III does, and the null
string compiled:

```{.xbase .run}
d = CTOD("01/06/85")
? CDOW(d), CMONTH(d), DOW(d), DAY(d), YEAR(d), DTOS(d)
? GOMONTH(CTOD("01/31/85"), 1), DMY(d), MDY(d)
? CTOD("00/00/00"), CDOW(CTOD("")), DAY(CTOD(""))
```

```{.output .interp}
Sunday January  1   6  1985 19850106
02/28/85 06 January 1985 January 06, 1985
  /  /   Unknown   0
```

```{.output .compiled}
Sunday January   1   6  1985 19850106
02/28/85 06 January 1985 January 06, 1985
  /  /      0
```

## Numbers and text {#conversion}

| Function | Returns |
|-------------------------------|---------------------------------------|
| `STR(n [, w [, d]])` | `n` as text, `w` wide with `d` decimals |
| `VAL(s)` | the number `s` begins with, 0 if none |
| `TRANSFORM(v, picture)` | `v` as text, shaped by the picture |

`STR()` with no width gives ten columns under the interpreter, the
number with no decimals; compiled, the number as `?` shows it.  A
number too wide for `w` is asterisks.  Under the interpreter decimals
past 15, or not fewer than the width, are dBASE III's error 63; a
width of 0 gives the null string and a negative one ten columns.  A
width past 19, dBASE III's widest, is taken.  `VAL()` reads a number from the start of its text, past
leading blanks (a sign, digits, a point, an exponent), and stops at
anything else.

```{.xbase .run}
? "[" + STR(3.14159) + "]", "[" + STR(3.14159, 6, 2) + "]"
? "[" + STR(1234.5, 3) + "]", VAL("12.5abc"), VAL("  -3"), VAL("abc")
```

```{.output .interp}
[         3] [  3.14]
[***]      12.50   -3.00   0.00
```

```{.output .compiled}
[         3.14159] [  3.14]
[***]    12.5   -3   0
```

### Pictures

`TRANSFORM()` shapes a value by a picture, as `@ ... SAY ... PICTURE`
does ([chapter 13](13-screen.md)).  A picture is its functions, `@`
and letters, then a blank and its template; either may be missing.
The functions:

| Function | |
|-----|---------------------------------------------------------|
| `@B` | a number's digits to the left |
| `@C` | ` CR` after a number above zero |
| `@X` | ` DB` after a negative number, its minus taken out |
| `@(` | a negative number in parentheses |
| `@Z` | zero as blanks |
| `@E` | a number in the European way, `1.234,50` (dBASE III's `@E` is a date's) |
| `@!` | text in capitals |
| `@R` | the template's other characters put in, not over the text |

and the template's characters:

| Character | |
|-----|---------------------------------------------------------|
| `9`, `#` | a digit (in text, any character) |
| `.`, `,` | the point, and a comma once the digits have begun |
| `*`, `$` | a digit, its place an asterisk or a dollar sign while there is none |
| `!` | a character in capitals |
| `A`, `N`, `X` | a character |
| `L`, `Y` | a logical value, `T` or `F`, `Y` or `N` |
| others | themselves (over the text, without `@R`) |

A number too wide for the template is asterisks in its digit places.
Text longer than the template is cut to it.  With no template a number
is as `?` shows it compiled, and under the interpreter ten digits and
`SET DECIMALS`' decimals, as dBASE III shapes it:

```{.xbase .run}
? TRANSFORM(1234.5, "9,999.99"), TRANSFORM(1234567, "999")
? TRANSFORM("abc", "@!"), TRANSFORM("5551234", "@R 999-9999")
? "[" + TRANSFORM(5, "@C 999") + "]"
? "[" + TRANSFORM(-5, "@X 999") + "]"
? "[" + TRANSFORM(0, "@Z 999") + "]"
? "[" + TRANSFORM(12, "@B 9999") + "]"
```

```{.output}
1,234.50 ***
ABC 555-1234
[  5 CR]
[  5 DB]
[   ]
[12  ]
```

The dialects part on the digits.  Clipper rounds a number to the
template's decimals.  dBASE III rounds it to `SET DECIMALS` and then
cuts it to the template's, so that `1.99` in `99` is 1 and `1.996` in
`9.99` is 2.00; the interpreter does the same.  Its rounding there is
the 8087's, a half to the even digit (`1.5` and `2.5` are both 2 under
`SET DECIMALS TO 0`), and the minus goes only when the number rounded
to zero.

```{.xbase .run}
? TRANSFORM(1.99, "99"), TRANSFORM(1.56, "9.9")
? TRANSFORM(1.996, "9.99"), TRANSFORM(-0.006, "99.99")
? TRANSFORM(-0.004, "99.99")
```

```{.output .interp}
 1 1.5
2.00 -0.01
 0.00
```

```{.output .compiled}
 2 1.6
2.00 -0.01
 0.00
```

They part on `@(` as well.  dBASE III puts the number's field between
parentheses, two columns wider (between blanks for a number not
negative), and keeps a place in it for the sign, so that `-500` does
not fit `999`; a `$` or `*` anywhere in the template fills every blank
before the first digit.  Clipper puts the parenthesis in the field's
first place:

```{.xbase .run}
? "[" + TRANSFORM(-5, "@( 999") + "]"
? "[" + TRANSFORM(5, "@( 999") + "]"
? "[" + TRANSFORM(-500, "@( 999") + "]"
? "[" + TRANSFORM(12, "9$99") + "]"
```

```{.output .interp}
[(  5)]
[   5 ]
[(***)]
[$$12]
```

```{.output .compiled}
[( 5)]
[  5]
[(**)]
[ $12]
```

`TRANSFORM()` of a date or a logical value, Clipper's, is taken by the
interpreter too; dBASE III's took only text and numbers.

## Memo text {#memo}

A memo, or any long string, is read as lines of a width, words kept
whole: `MLCOUNT()` counts them, `MEMOLINE()` gives one, padded with
blanks to the width.  A carriage return and line feed (or a line feed)
ends a line; `MEMOEDIT()` writes a soft return, `CHR(141)`, where it
wrapped a line.  Without word wrap (`.F.` for its argument) a line is
cut at the width and the rest of it passed over, the next beginning
after the next hard return.

| Function | Returns |
|-------------------------------|---------------------------------------|
| `MLCOUNT(s [, w [, tab [, wrap]]])` | how many lines `s` has at width `w` (79) |
| `MEMOLINE(s [, w [, n [, tab [, wrap]]]])` | line `n` (1), "" past the last |
| `MLPOS(s, w, n)` | where line `n` begins in `s` |
| `MLCTOPOS(s, w, line, col)` | where in `s` a line and column are |
| `MPOSTOLC(s, w, pos)` | the line and column of a place, as an array |
| `MEMOTRAN(s [, hard [, soft]])` | `s` with its returns replaced, by `;` and a blank |
| `HARDCR(s)` | `s` with its soft returns made hard |

```{.xbase .run}
m = "The quick brown fox jumps over the lazy dog" + CHR(13) + CHR(10) ;
   + "Line two"
? MLCOUNT(m, 20), MLCOUNT(m, 20, 4, .F.)
FOR i = 1 TO MLCOUNT(m, 20)
   ? "[" + MEMOLINE(m, 20, i) + "]"
NEXT
? MEMOTRAN(m)
```

```{.output}
         4          2
[The quick brown fox ]
[jumps over the lazy ]
[dog                 ]
[Line two            ]
The quick brown fox jumps over the lazy dog;Line two
```

`MEMOREAD()` and `MEMOWRIT()` read and write a file whole
([chapter 11](11-files.md#files)).

## Arrays {#arrays}

| Function | Returns |
|-------------------------------|---------------------------------------|
| `ARRAY(n [, m ...])` | an array of `n` NILs (of arrays of `m` ...) |
| `AADD(a, v)` | `v`, added to the end of `a` |
| `ASIZE(a, n)` | `a`, made `n` long, NILs added or the end cut |
| `AINS(a, i)`, `ADEL(a, i)` | `a`, a NIL put in at `i` (the last pushed off), or `i` taken out (a NIL at the end) |
| `AFILL(a, v [, i [, n]])` | `a`, its elements from `i` set to `v` |
| `ACOPY(a, b [, i [, n [, j]]])` | `b`, `n` of `a`'s elements from `i` copied in from `j` |
| `ACLONE(a)` | a copy, its arrays copied too |
| `ASCAN(a, v [, i [, n]])` | where `v` is first, or where a block given each element first returns `.T.`; 0 if nowhere |
| `ASORT(a [, i [, n [, block]]])` | `a`, sorted, by the block when one is given |
| `AEVAL(a, block [, i [, n]])` | `a`, the block given each element and its place |
| `ATAIL(a)` | the last element |
| `ALEN(a)` | `LEN()`'s, FoxPro's name |
| `DIRECTORY(spec)`, `ADIR(spec, ...)` | the files matching `spec`, their names, sizes, dates and times |
| `AFIELDS(names, ...)` | the open table's fields, in arrays |

`ASCAN()` compares as `=` does, so that under `SET EXACT OFF` the
element need only begin with the text sought.  `ASORT()` puts numbers,
dates and text in their order, text by its codes; a block given two
elements returns `.T.` when the first goes before the second.  `LEN()`,
`AADD()` and `ACLONE()` are in [chapter 4](04-data.md#arrays), with
arrays themselves.

```{.xbase .run}
a = {3, 1, 2}
b = ASORT(ACLONE(a), , , {|x, y| x > y})
? b[1], b[2], b[3], ASCAN(a, 2), ASCAN(a, {|x| x > 2})
? ASCAN({"abc", "ab"}, "ab"), ATAIL(a)
n = 0
AEVAL(a, {|x| n := n + x})
? n
```

```{.output}
         3          2          1          3          1
         1          2
         6
```

## Values {#values}

| Function | Returns |
|-------------------------------|---------------------------------------|
| `TYPE(s)` | the type of the expression in text `s`: `C`, `N`, `D`, `L`, `M`, `A`, `B`, `U` |
| `VALTYPE(v)` | the type of a value |
| `EMPTY(v)` | `.T.` for blanks, 0, `.F.`, the blank date, `{}` and NIL |
| `IIF(c, a, b)`, `IF(c, a, b)` | `a` if `c` is true, else `b` |
| `BETWEEN(v, lo, hi)` | `.T.` if `lo <= v <= hi`, of any one type |
| `DESCEND(v)` | `v` turned about, for a key in falling order |
| `FIELDBLOCK(name)`, `FIELDWBLOCK(name, area)` | a block that gets a field, or sets it given a value |
| `MEMVARBLOCK(name)` | a block that gets a variable, or sets it |
| `I2BIN(n)`, `L2BIN(n)` | a number as 2 or 4 bytes |
| `BIN2I(s)`, `BIN2W(s)`, `BIN2L(s)` | the number in 2 bytes, signed or not, or 4 |

`TYPE()` takes the expression as text, so that it can ask after a
variable that may not be there; under the interpreter an expression
that is not one is `U`, as in dBASE III, and compiled `UE`, Clipper's.
Given anything but text it is an error in both, as in dBASE III and
Clipper.  `VALTYPE()` takes the value.  `IIF()` takes two values of
different types, as Clipper does; dBASE III would not.

```{.xbase .run}
x = 5
? TYPE("x"), TYPE("nosuch"), TYPE("DATE()"), VALTYPE(x), VALTYPE(NIL)
? EMPTY(""), EMPTY(0), EMPTY(CTOD("")), EMPTY("a"), IIF(x > 3, "big", 0)
? BETWEEN("m", "a", "z"), BIN2I(I2BIN(-5)), DESCEND("A") < DESCEND("B")
```

```{.output}
N U D N U
.T. .T. .T. .F. big
.T.         -5 .F.
```

## Tables, as functions {#tables}

Clipper gives the commands of [chapters 8](08-tables.md) and
[9](09-records.md) a form as functions, for code blocks and for
expressions, each doing what its command does:

| Function | Does what this does |
|-------------------------------|---------------------------------------|
| `DBUSEAREA(new, driver, file, alias)` | `USE file ALIAS alias`, in a new area if `new` is `.T.` |
| `DBCLOSEAREA()`, `DBCLOSEALL()` | `USE`, `CLOSE DATABASES` |
| `DBSELECTAREA(area)` | `SELECT area`, a number or an alias |
| `DBGOTO(n)`, `DBGOTOP()`, `DBGOBOTTOM()` | `GO n`, `GO TOP`, `GO BOTTOM` |
| `DBSKIP([n])` | `SKIP n` |
| `DBAPPEND()` | `APPEND BLANK` |
| `DBDELETE()`, `DBRECALL()` | `DELETE`, `RECALL` |
| `DBCOMMIT()`, `DBCOMMITALL()` | `COMMIT`, for the current area or for all |
| `DBEVAL(block, for, while, next, record, rest)` | the block for each record of the scope, as `LIST` walks them |
| `DBSETFILTER(block, text)`, `DBCLEARFILTER()` | `SET FILTER TO`; `DBFILTER()` gives its text |
| `DBSETRELATION(alias, block, text)`, `DBCLEARRELATION()` | `SET RELATION TO`; `DBRELATION(n)` and `DBRSELECT(n)` give its key and area |
| `DBUNLOCK()`, `DBUNLOCKALL()` | `UNLOCK`, `UNLOCK ALL` |

`DBCREATE()` and `DBSTRUCT()` are in [chapter 8](08-tables.md#structures),
and `DBSEEK()`, `DBSETINDEX()` and the rest of the index's in
[chapter 10](10-indexes.md).

`COMMIT` writes every open table's record and header to the disk, as a
table's closing would.

The locks are a network's, and there is one user here: a lock is
always had, and only kept, for `DBRLOCKLIST()` to tell.  `RLOCK()` (and
dBASE III's `LOCK()`) releases the area's other locks and locks the
current record; `FLOCK()` releases them and locks the table.
`DBRLOCK(n)` adds record `n` to the area's locks, or, with no `n`, does
as `RLOCK()` does; it is `.F.` for a record the table has not.
`DBRUNLOCK(n)` releases one, `DBRUNLOCK()` every record's, `UNLOCK`
the area's locks and `UNLOCK ALL` every area's.  Closing a table
releases its own.

| Function | Returns |
|-------------------------------|---------------------------------------|
| `RLOCK()`, `LOCK()`, `FLOCK()` | `.T.` |
| `DBRLOCK([n])` | `.T.`, or `.F.` for no such record |
| `DBRLOCKLIST()` | the records locked, in the order they were |
| `DBRUNLOCK([n])` | NIL |
| `RDDLIST([type])` | the drivers: `DBFNDX`; `SDF` and `DELIM` (type 2), which only `APPEND FROM` and `COPY TO` use |
| `RDDNAME()` | the area's driver, `DBFNDX`, or "" with no table |
| `RDDSETDEFAULT([name])`, `DBSETDRIVER([name])` | `DBFNDX`, the one driver: tables with `.NDX` indexes; a name changes nothing |

```{.xbase .run}
DBCREATE("locks", {{"N", "N", 3, 0}})
USE locks
APPEND BLANK
APPEND BLANK
APPEND BLANK
GO 2
? RLOCK(), DBRLOCK(3), DBRLOCK(9), LEN(DBRLOCKLIST())
DBRUNLOCK(2)
? DBRLOCKLIST()[1], RDDNAME()
UNLOCK
? LEN(DBRLOCKLIST())
USE
ERASE locks.dbf
```

```{.output}
.T. .T. .F.          2
         3 DBFNDX
         0
```

## The environment {#environment}

| Function | Returns |
|-------------------------------|---------------------------------------|
| `OS()`, `VERSION()` | `SLOW-32`, and the program's name and version |
| `GETENV(name)` | an environment variable, "" if it is not there |
| `CURDIR()` | the current directory, without its leading `/` |
| `DISKSPACE()` | the bytes free on its disk |
| `MEMORY(n)` | memory free, in kilobytes: 640, as DOS had it |
| `NETNAME()`, `NETERR()` | "" and `.F.`: no network |
| `ISCOLOR()`, `ISPRINTER()` | `.F.` |
| `FKMAX()`, `FKLABEL(n)` | the function keys: dBASE III's 9, `F2` to `F10`; Clipper's 40, `F1` up |
| `ERRORLEVEL([n])` | the exit status ([chapter 2](02-using.md)) |
| `DOSERROR()` | the last DOS error, 0 |
| `SYS(n)` | FoxPro's: the few of its numbers asked of it |
| `PROGRAM()`, `LINENO()` | where an error stopped the program |
| `CPCURRENT()`, `CPDBF()` | the code page, and the table's |
| `BLEN(s)`, `BSUBSTR(s, i [, n])`, `BASC(s)`, `BCHR(n)` | `LEN()`, `SUBSTR()`, `ASC()` and `CHR()` in bytes, whatever the code page |

The byte functions are SLOW-32's, for text that is bytes rather than
characters, a `SAVESCREEN()` string or a record read whole, which in
UTF-8 the character functions would read as characters
([chapter 1](01-introduction.md)).

## Every function {#index}

By where they come from.  The interpreter has Clipper's functions as
well as dBASE III's, and a compiled program dBASE III's as well as
Clipper's.

dBASE III PLUS: `ABS`, `ASC`, `AT`, `BOF`, `CDOW`, `CHR`, `CMONTH`,
`COL`, `CTOD`, `DATE`, `DAY`, `DBF`, `DELETED`, `DISKSPACE`, `DOW`,
`DTOC`, `EOF`, `ERROR`, `EXP`, `FIELD`, `FILE`, `FKLABEL`, `FKMAX`,
`FOUND`, `GETENV`, `IIF`, `INKEY`, `INT`, `ISALPHA`, `ISCOLOR`,
`ISLOWER`, `ISUPPER`, `LEFT`, `LEN`, `LOG`, `LOWER`, `LTRIM`,
`LOCK`, `LUPDATE`, `MAX`, `MESSAGE`, `MIN`, `MOD`, `MONTH`, `NDX`, `OS`,
`PCOL`, `PROW`, `READKEY`, `RECCOUNT`, `RECNO`, `RECSIZE`,
`REPLICATE`, `RIGHT`, `ROUND`, `ROW`, `RTRIM`, `SPACE`, `SQRT`, `STR`,
`STUFF`, `SUBSTR`, `TIME`, `TRANSFORM`, `TRIM`, `TYPE`, `UPPER`,
`VAL`, `VERSION`, `YEAR`.

CA-Clipper 5.2, besides those: the text, number, date, array and
value functions above; `ALIAS`, `DBCREATE`, `DBSTRUCT`, `FCOUNT`,
`FIELDGET`, `FIELDPUT`, `FIELDNAME`, `FIELDPOS`, `FIELDBLOCK`,
`FIELDWBLOCK`, `MEMVARBLOCK`, `HEADER`, `LASTREC`, `SELECT`, `USED`,
`FLOCK`, `RLOCK`, `DBUNLOCK`, `DBUNLOCKALL`, `DBRLOCK`,
`DBRLOCKLIST`, `DBRUNLOCK`, `RDDLIST`, `RDDNAME`, `RDDSETDEFAULT`, and
the table commands' functions above, `DBUSEAREA`, `DBCLOSEAREA`, `DBCLOSEALL`,
`DBSELECTAREA`, `DBGOTO`, `DBGOTOP`, `DBGOBOTTOM`, `DBSKIP`,
`DBAPPEND`, `DBDELETE`, `DBRECALL`, `DBCOMMIT`, `DBCOMMITALL`,
`DBEVAL`, `DBSETFILTER`, `DBCLEARFILTER`, `DBFILTER`,
`DBSETRELATION`, `DBCLEARRELATION`, `DBRELATION`, `DBRSELECT`,
`DBSETDRIVER` ([chapter 8](08-tables.md), [chapter 9](09-records.md));
`DBSEEK`, `INDEXEXT`, `INDEXKEY`, `INDEXORD`, `DBSETINDEX`,
`DBSETORDER`, `DBREINDEX`, `DBCREATEINDEX`, `DBCLEARINDEX`,
`ORDBAGEXT`, `ORDBAGNAME`, `ORDCREATE`, `ORDDESTROY`, `ORDFOR`,
`ORDKEY`, `ORDLISTADD`, `ORDLISTCLEAR`, `ORDLISTREBUILD`, `ORDNAME`,
`ORDNUMBER`, `ORDSETFOCUS` ([chapter 10](10-indexes.md)); `FOPEN`,
`FCREATE`, `FCLOSE`, `FREAD`, `FREADSTR`, `FWRITE`, `FSEEK`,
`FERROR`, `FERASE`, `FRENAME`, `MEMOREAD`, `MEMOWRIT`, `DIRECTORY`
([chapter 11](11-files.md)); `EVAL`,
`PCOUNT`, `PROCNAME`, `PROCLINE` ([chapter 7](07-procedures.md));
`ERRORBLOCK`, `ERRORNEW`, `BREAK`, `ALTD` ([chapter 15](15-errors.md));
and the screen's and the keyboard's, `SETPOS`, `DEVPOS`, `DEVOUT`,
`DISPOUT`, `DEVOUTPICT`, `QOUT`, `QQOUT`, `SETCOLOR`, `COLORSELECT`, `SAVESCREEN`,
`RESTSCREEN`, `SCROLL`, `DISPBOX`, `DISPBEGIN`, `DISPEND`, `DISPCOUNT`,
`MAXROW`, `MAXCOL`, `SETCURSOR`, `SETBLINK`, `SETMODE`, `NOSNOW`,
`SETPRC`, `LASTKEY`, `NEXTKEY`, `SETKEY`, `SETCANCEL`, `TONE`,
`OUTSTD`, `OUTERR`, `ACHOICE`, `ALERT`, `MEMOEDIT`, `DBEDIT`,
`BROWSE`, `TBROWSENEW`, `TBROWSEDB`, `TBCOLUMNNEW`, `DBSKIPPER` (the
skip block `TBROWSEDB()` gives, as Clipper's sample has it), `GETNEW`,
`GETACTIVE`, `GETAPPLYKEY`, `GETPREVALIDATE`, `GETPOSTVALIDATE`,
`GETREADER`, `GETDOSETKEY`, `RANGECHECK`, `READMODAL`, `READEXIT`,
`READINSERT`, `READKILL`, `READVAR`, `UPDATED`, `READUPDATED`,
`READFORMAT` ([chapter 13](13-screen.md)); and
`SET`, the settings' function ([chapter 16](16-settings.md)).

FoxPro and dBASE IV: `ALEN`, `BETWEEN`, `CHRTRAN`, `DIFFERENCE`,
`DMY`, `GOMONTH`, `LIKE`, `MDY`, `OCCURS`, `PROPER`; `FSIZE(field)`
(a field's width), `KEY(n)` (an index's key), `ORDER()` (the
controlling index's name, in capitals), `SEEK(v)` (`SEEK` as a
function), `LOOKUP(field, v, key)`; `PROGRAM`, `LINENO`, `SYS`; and
the menus' `BAR`, `PAD`, `POPUP` and `PROMPT` ([chapter 13](13-screen.md)).

SLOW-32's: `FIELDNUM` (`FIELDPOS()`'s other name), `KEYCHAR(n)` (the
character a key number stands for), `WORD` (Clipper's undocumented
pass-through), `CPCURRENT`, `CPDBF` and the byte functions `BLEN`,
`BSUBSTR`, `BASC` and `BCHR`.
