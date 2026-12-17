# Extensions {#extensions}

This chapter has what SLOW BASIC has and QBasic does not.  A program that
uses any of it will not load in QBasic.

| | `sbasic` | `s32sbc` | `s32bc` |
|---|---|---|---|
| the functions of section \ref{more-functions} | yes | yes | yes |
| `$INCLUDE` (section \ref{include}) | yes | yes | yes |
| `OPTION EXPLICIT` | yes | yes | no |
| `&` between strings | yes | yes | no |
| `SPLIT` and `JOIN$` | yes | yes | no |
| `EXIT WHILE`, a `DO` with two conditions | yes | yes | no |
| `TRACE` | yes | yes | no |

`s32bc` compiles QBasic's language and names what is not in it:

```{.basic .refuse expect="not-qb"}
PRINT "page " & 5
```

`s32basic` chooses the compiler that takes the program (chapter 2).

## OPTION EXPLICIT {#option-explicit}

```
OPTION EXPLICIT
```

With this statement every variable and array has to be declared.  A name that
is not is an error before the program runs, so a misspelled name cannot pass
for a new variable:

```{.basic .refuse expect="Undefined variable"}
OPTION EXPLICIT
DIM total, i
FOR i = 1 TO 3
    total = totl + i
NEXT i
PRINT total
```

The interpreter then says

```
Error in line 4: Undefined variable (TOTL)
```

and the compilers refuse the program with the same words.

It holds for the whole program, wherever it stands; the first line is the
usual place.  Only the first such name is told.

These declare a name:

- `DIM`, `REDIM`, `COMMON`, `CONST` and `STATIC`;
- a parameter, in its procedure or `DEF FN`;
- `SHARED` in a procedure, if the main program declares the name;
- `SPLIT`, its array.

A declaration counts in its own program or procedure only.  Those with
`SHARED`, and `CONST`s, are in every procedure, as always (section
\ref{scope}).  A variable and an array of one name are declared apart, and so
are `a%` and `a$`.  A `FOR`'s counter, and a variable that `READ` or `INPUT`
gives a value, need a `DIM` like any other.

The declaration may come later in the text than the use.

## Strings joined with & {#ampersand}

`&` joins two values into a string.  A number among them is written as `PRINT`
writes it, but with no space before or after:

```{.basic .any .run}
n = 3
PRINT "row " & n & " of " & 10 & ": " & n / 10
a$ = 1 & 2
PRINT a$
```

```{.output}
row 3 of 10: .3
12
```

`&` ranks with `+` and `-`, and these go from left to right, so a sum after
one needs parentheses: `"n = " & (a + b)`.  Without them it is `("n = " & a) +
b`, a string and a number added, and error 13.

Right behind a number or a name, `&` is the suffix of a `LONG` (section
\ref{types}).  Put a space before it.

## Loops {#extra-loops}

`EXIT WHILE` leaves the innermost `WHILE` loop, as `EXIT DO` leaves a `DO`:

```{.basic .any .run}
WHILE 1
    n = n + 1
    IF n * n > 50 THEN EXIT WHILE
WEND
PRINT n
```

```{.output}
 8 
```

A `DO` may have a condition at both ends.  Each is looked at when its turn
comes:

```{.basic .any .run}
DO WHILE k < 10
    k = k + 1
LOOP UNTIL k * k = 16
PRINT k
```

```{.output}
 4 
```

## SPLIT and JOIN$ {#split}

```
SPLIT s$, separator$, array$()
JOIN$(array$() [, separator$])
```

`SPLIT` cuts *s\$* at each *separator\$* and puts the pieces in the array.  The
array is made for them: from `OPTION BASE`'s number, 0 or 1, up to as many as
there are.  It needs no `DIM`, and one that exists is made anew.

`JOIN$` is the reverse.  It gives the array's strings as one, with *separator\$*
between them, or nothing when that is left out.

```{.basic .any .run}
SPLIT "red,green,,blue", ",", c$()
FOR i = 0 TO UBOUND(c$)
    PRINT i; "["; c$(i); "]"
NEXT i
PRINT JOIN$(c$(), " / ")
```

```{.output}
 0 [red]
 1 [green]
 2 []
 3 [blue]
red / green /  / blue
```

Two separators together have an empty piece between them.  *s\$* without the
separator is one piece, and so is an empty *s\$*, so the array always has an
element.  An empty *separator\$* cuts nothing.

`JOIN$` takes every element of the array, those still empty too.  Error 9 is
an array that was never made, 13 one that is not of strings, and 5 a result
past 32767 characters.

`SPLIT` is a statement only where one begins with a string or a name after
it.  A program with a `SUB` of that name has the `SUB`.

## More functions {#more-functions}

The names of these are not kept.  A program that has a variable, an array or a
procedure of such a name has that and not the function.  For a variable this
can be mixed: after `max = 5`, `max` alone is the variable and `MAX(1, 2)` the
function.

The results of those that take numbers are `SINGLE` or `DOUBLE` as `SIN`'s are
(chapter 9).  A value a function has no answer for is error 5, and a result too
large error 6.

### Numbers {#extra-numbers}

| | |
|---|---|
| `MIN(a, b, ...)`, `MAX(a, b, ...)` | the smallest, the largest, of two or more |
| `FLOOR(x)` | the largest whole number not above *x*, as `INT` |
| `CEIL(x)` | the smallest whole number not below *x* |
| `ROUND(x)` | the nearest whole number |
| `ROUND(x, n)` | *x* to *n* decimals; for a negative *n*, to tens, hundreds and so on |

`ROUND` takes a half up, towards the larger number.  `CINT` takes it to the
even one.

```{.basic .run}
PRINT MAX(3, 9, 4); MIN(3, 9, 4)
PRINT FLOOR(-2.5); CEIL(-2.5)
PRINT ROUND(2.5); ROUND(-2.5); CINT(2.5)
PRINT ROUND(2.71828, 3); ROUND(1984, -2)
```

```{.output}
 9  3 
-3 -2 
 3 -2  2 
 2.718  2000 
```

Most decimals have no exact value in the computer, so a half that is written
may not be one.  `ROUND(1.005, 2)` is 1, since 1.005 is stored as a little less.

### Mathematics {#extra-math}

| | | *x* |
|---|---|---|
| `ASIN(x)`, `ACOS(x)` | arc sine and arc cosine, in radians | from -1 to 1 |
| `ATN2(y, x)` | the angle of the point *x*, *y*, from $-\pi$ to $\pi$ | any; `ATN2(0, 0)` is 0 |
| `SINH(x)`, `COSH(x)`, `TANH(x)` | the hyperbolic functions | any |
| `ASINH(x)` | the inverse of `SINH` | any |
| `ACOSH(x)` | the inverse of `COSH` | 1 or more |
| `ATANH(x)` | the inverse of `TANH` | between -1 and 1 |
| `LOG10(x)`, `LOG2(x)` | logarithms to the base 10 and 2 | more than 0 |

`ATN2` knows the quarter, which `ATN(y / x)` cannot, and *x* may be 0:

```{.basic .run}
deg = 45 / ATN(1)
PRINT ATN(-1 / -1) * deg; ATN2(-1, -1) * deg; ATN2(1, 0) * deg
PRINT LOG10(1000); LOG2(1024)
```

```{.output}
 45 -135  90 
 3  10 
```

### Strings {#extra-strings}

| | |
|---|---|
| `TRIM$(s$)` | *s\$* without the spaces at both ends |
| `REVERSE$(s$)` | *s\$* from its end to its start |
| `REPLACE$(s$, old$, new$)` | *s\$* with each *old\$* made *new\$* |
| `INSTRREV(s$, t$)` | where the last *t\$* in *s\$* begins, or 0 |
| `INSTRREV(s$, t$, n)` | the last that begins at *n* or before |
| `BIN$(n)` | *n* in binary |

`REPLACE$` goes from left to right and does not look at what it has put in.
Capitals and small letters differ.  An empty *old\$* replaces nothing.  Unlike
`INSTR`, `INSTRREV` does not find an empty *t\$*: it gives 0.

`BIN$` rounds *n* as `HEX$` does, and gives a negative `INTEGER` 16 digits and
any other negative number 32.

```{.basic .run}
PRINT "["; TRIM$("  two words "); "]"
PRINT REPLACE$("banana", "an", "o"); " "; REVERSE$("stressed")
path$ = "C:\GAMES\DATA\SCORES.TXT"
PRINT MID$(path$, INSTRREV(path$, "\") + 1)
PRINT BIN$(10); " "; BIN$(-2)
```

```{.output}
[two words]
booa desserts
SCORES.TXT
1010 1111111111111110
```

### Files {#extra-files}

| | |
|---|---|
| `FILEEXISTS(name$)` | -1 if there is a file or a directory of that name, else 0 |
| `DIR$(pattern$)` | the first name that fits, or an empty string |
| `DIR$` | the next one, and an empty string after the last |
| `CURDIR$` | the current directory |

*pattern\$* is as `FILES` takes it (section \ref{directories}).  The names come
without their directory, in no promised order, and directories are among
them.

```{.basic .run}
OPEN "one.tmp" FOR OUTPUT AS #1: CLOSE #1
OPEN "two.tmp" FOR OUTPUT AS #1: CLOSE #1
PRINT FILEEXISTS("one.tmp"); FILEEXISTS("three.tmp")
f$ = DIR$("*.tmp")
DO WHILE f$ <> ""
    n = n + 1
    f$ = DIR$
LOOP
PRINT n; "files"
KILL "*.tmp"
```

```{.output}
-1  0 
 2 files
```

## TRACE {#trace}

`TRACE ON` writes the number of each line, in brackets, as it runs, and `TRACE
OFF` ends that.  Chapter 2 has an example.
