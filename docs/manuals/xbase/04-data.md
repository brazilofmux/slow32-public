# Data

A value has one of a few types, and a variable holds a value.  This
chapter covers the types, then memory variables (who can see one and
for how long), then arrays and macros.

## The types {#types}

| Letter | Type | Literal | Holds |
|--------|------|---------|-------|
| C | character | `"abc"`, `'abc'`, `[abc]` | a string of bytes |
| N | numeric | `42`, `3.25`, `1E3` | a number |
| D | date | `CTOD("12/17/26")` | a day, or the blank date |
| L | logical | `.T.`, `.F.`, `.Y.`, `.N.` | true or false |
| M | memo | (a field's only) | the text of a memo field (chapter 8) |
| A | array | `{1, "two", .T.}` | values in order (Clipper) |
| B | code block | `{|x| x + 1}` | an expression to call (chapter 7) |
| U | NIL | `NIL` | no value (Clipper) |

`TYPE()` takes the text of an expression and gives the letter of what
it would yield; U says no such name.  `VALTYPE()`, Clipper's, takes the
value itself:

```{.xbase .run}
c = "abc"
n = 12.5
d = CTOD("12/17/26")
l = .T.
? TYPE("c"), TYPE("n"), TYPE("d"), TYPE("l"), TYPE("nosuch")
? VALTYPE(n), VALTYPE({1, 2}), VALTYPE(NIL)
```

```{.output}
C N D L U
N A U
```

Text that is not an expression is U to the interpreter, as it is to
dBASE III, and UE to a compiled program, as it is to Clipper.

### Character strings

A string holds any bytes, of any length, under both programs.  dBASE
III held 254 at most ("Concatenated string too large"), and Clipper
65,535; a program that leans on either limit to stop it finds none
here.  `+` joins two strings; `-` joins them with the first one's
trailing blanks moved to the end:

```{.xbase .run}
first = "Ada   "
? first + "Lovelace" + "|"
? first - "Lovelace" + "|"
? LEN(REPLICATE("x", 1000))
```

```{.output}
Ada   Lovelace|
AdaLovelace   |
      1000
```

### Numbers

A number is held as a binary double, about fifteen decimal digits.  It
keeps the decimals of how it was written or computed, which say how it
is shown (chapter 5).

Under the interpreter, two numbers are compared as dBASE III compares
them: a difference smaller than the forty-fourth binary place of the
larger is no difference, so arithmetic that ought to come out equal
does.  A compiled program compares the doubles exactly:

```{.xbase .run}
? 0.1 + 0.2 = 0.3, 1/3 * 3 = 1
x = 0.7 + 0.1
? x * 10 = 8, INT(x * 10)
```

```{.output .interp}
.T. .T.
.T.               7
```

```{.output .compiled}
.F. .T.
.F.          7
```

`INT()` cuts the digits off the double it is given, which is 7.9999...,
under both programs and in dBASE III alike: round first when a number
computed with fractions is to be cut, `INT(ROUND(x * 10, 0))`.

### Dates

A date is a day, or the blank date that an empty field holds.  `CTOD()`
reads the text of a date as `SET DATE` lays it out (`MM/DD/YY` until
set otherwise), `DTOC()` writes it, and `+` and `-` count days:

```{.xbase .run}
d = CTOD("12/17/26")
? d + 30, d - CTOD("01/01/26"), DOW(d), CMONTH(d)
? CTOD(""), EMPTY(CTOD("")), CTOD("12/17")
```

```{.output .interp}
01/16/27        350  5 December
  /  /   .T.   /  /  
```

```{.output .compiled}
01/16/27        350   5 December
  /  /   .T.   /  /  
```

Text without all three numbers is the blank date.  A two-digit year
below 50 is in the 2000s, and from 50 on in the 1900s; `SET EPOCH`
moves the line, and `SET CENTURY ON` shows four digits.  dBASE III put
every two-digit year in the 1900s.

A day or month past its range is carried over by the interpreter, as
dBASE III carries it: February 30 is March 2.  A compiled program
gives the blank date for it, as Clipper does:

```{.xbase .run}
? CTOD("02/30/26"), CTOD("13/01/26"), CTOD("02/29/24")
```

```{.output .interp}
03/02/26 01/01/27 02/29/24
```

```{.output .compiled}
  /  /     /  /   02/29/24
```

### Logical values and NIL

`.T.` and `.F.` are true and false, and `.Y.` and `.N.` are the same
two (dBASE III's spellings).  `NIL` is Clipper's value for nothing: an
unset `LOCAL` holds it, a parameter not passed holds it, and it equals
only itself.

## Memory variables {#memvars}

A memory variable comes into being when it is first given a value, by
`=`, `:=` or `STORE`; a name that has never had one is an error to use.
A name may be a variable's and a field's at once.  Then the name alone
is the field, and `M->name` the variable:

```{.xbase .run}
DBCREATE("people", {{"NAME", "C", 10, 0}})
USE people
APPEND BLANK
REPLACE name WITH "field"
name = "variable"
? name, M->name
REPLACE name WITH M->name
? name
USE
ERASE people.dbf
```

```{.output}
field      variable
variable  
```

`=` and `STORE` give a value to the variable, never to the field;
`REPLACE` gives one to the field.

### Who sees a variable

A variable is PUBLIC or PRIVATE.  A PRIVATE variable is seen by the
procedure that made it and by every procedure that procedure calls,
and is released when the procedure that made it returns.  A PUBLIC
variable is seen everywhere and lasts until released.

| Statement | Does |
|-----------|------|
| `PUBLIC a, b` | makes `a` and `b` PUBLIC, `.F.` until given a value |
| `PRIVATE a, b` | hides the caller's `a` and `b`, until this procedure returns |
| `PRIVATE ALL` | hides every variable the caller has |
| `PRIVATE ALL LIKE p*` | hides those whose names match |
| `PRIVATE ALL EXCEPT p*` | hides those whose names do not |
| `RELEASE a, b` | releases `a` and `b` |
| `RELEASE ALL [LIKE | EXCEPT skel]` | releases this procedure's variables, or those that match |
| `CLEAR MEMORY` | releases every PRIVATE and PUBLIC, the callers' too |

In a skeleton, `?` stands for one character and `*` for any number of
them.  A variable hidden by `PRIVATE` is not there until the procedure
gives it a value of its own, and comes back as it was, PUBLIC if it was
PUBLIC, when the procedure returns:

```{.xbase .run}
p1 = 1
q1 = 3
DO change
? "after:", p1, q1
RETURN

PROCEDURE change
PRIVATE ALL LIKE p?
? "inside:", TYPE("p1"), TYPE("q1")
p1 = 10
q1 = 30
RETURN
```

```{.output}
inside: U N
after:          1         30
```

`p1` was hidden, so the procedure's `p1` was its own; `q1` was not, so
the procedure changed the caller's.

`PUBLIC` of a name that is already a visible PRIVATE does nothing, as in
Clipper (dBASE III called it a syntax error).  In a compiled program,
`PUBLIC clipper` starts as `.T.`, not `.F.`: a program written for both
dBASE III and Clipper tests it to choose what only Clipper has.  Under
the interpreter it is `.F.`, as under dBASE III.

`DISPLAY MEMORY` lists the variables in the order they were made, each
with its scope, its type and value (a number also to eight places) and,
from column 68, the program that made it if it is PRIVATE; then the
count and the bytes dBASE III would use for them.  A variable hidden by
a `PRIVATE` is shown, marked so:

```{.xbase .run .interp}
PUBLIC price, name, flag
price = 12.5
name = "Ada"
DO show
RETURN

PROCEDURE show
PRIVATE name
DISPLAY MEMORY
RETURN
```

```{.output}
PRICE       pub   N          12.5  (        12.50000000)
NAME        pub   (hidden)  C  "Ada"
FLAG        pub   L  .F.
    3 variables defined,       16 bytes used
  254 variables available
```

This is the interpreter's layout, which is dBASE III's except for its
last line: dBASE III also counted the bytes left of the 6,000 it kept
for variables, and here there is no such pool.

### SAVE and RESTORE

`SAVE TO file` writes variables to `file.mem`, and `RESTORE FROM file`
reads them back as PRIVATEs of the procedure running, releasing every
variable first, the callers' and PUBLICs too, unless `ADDITIVE` is
given.  `SAVE ALL LIKE skel TO file` and `SAVE ALL EXCEPT skel TO file`
choose which.  The file is dBASE III's: either program reads a file
the other wrote, and dBASE III reads both.  Arrays and code blocks are
not saved.

```{.xbase .run}
price = 12.345
count = 3
SAVE ALL LIKE price TO prices
RELEASE ALL
RESTORE FROM prices
? price * 2, TYPE("count")
ERASE prices.mem
```

```{.output .interp}
          24.690 U
```

```{.output .compiled}
        24.690 U
```

A restored number keeps its decimals, as it had them when saved.

### LOCAL and STATIC

Clipper's two other kinds of variable, which both programs take:

- `LOCAL a, b := 5` makes variables seen only by the procedure or
  function that declares them; not by the ones it calls, and not
  through a macro.  They are released when it returns.  One not
  given a value holds `NIL`.
- `STATIC n := 0` makes a variable of one function that keeps its value
  between calls; its value is set once, the first time.

```{.xbase .run}
? counter(), counter(), counter()
RETURN

FUNCTION counter
STATIC k := 0
k++
RETURN k
```

```{.output}
         1          2          3
```

A `LOCAL` hides a PRIVATE or PUBLIC of its name from its own function,
which reaches the other one as `M->name`.  `TYPE()` does not see a
`LOCAL` (it reads its text as a macro does); `VALTYPE()` does.

## Arrays {#arrays}

An array, Clipper's, holds values of any types in order, counted from
1.  `{...}` writes one, `DECLARE a[n]` (or `DIMENSION`) makes one of
`n` NILs, and `DECLARE a[r, c]` one of `r` arrays of `c`; `a[i, j]` and
`a[i][j]` are the same element.  `LEN()` counts the elements, `AADD()`
adds one to the end, and chapter 12 has the rest of the array functions.

An array is held by reference: giving it to another variable, or to a
procedure, gives the same array, and `ACLONE()` makes a copy:

```{.xbase .run}
a = {1, 2, 3}
b = a
b[1] = 10
c = ACLONE(a)
c[1] = 99
AADD(a, "four")
? a[1], c[1], LEN(a), a[4]
DECLARE grid[2, 3]
grid[2, 3] = "x"
? LEN(grid), LEN(grid[1]), grid[2][3], VALTYPE(grid[1, 1])
```

```{.output}
        10         99          4 four
         2          3 x U
```

An index outside the array is an error ("Array index out of bounds",
Clipper's "Bound error").

## Macros {#macros}

`&name`, where `name` is a character variable, stands for the text the
variable holds: the line is read as if that text were written in its
place.  A period ends the name when letters follow it, and a macro in a
string is replaced too.  `&name` where `name` is no variable, or not a
character one, stays as written:

```{.xbase .run}
col = "amount"
&col = 5
? amount
stem = "amo"
? &stem.unt * 2
expr = "1 + 2"
? &expr, "is &expr", "not &nosuch"
cmd = "? 'a command'"
&cmd
```

```{.output .interp}
         5
          10
 3 is 1 + 2 not &nosuch
a command
```

```{.output .compiled}
         5
        10
         3 is 1 + 2 not &nosuch
a command
```

`&(expression)` is Clipper's form: the expression is evaluated, and
its value, a string, is read as an expression.

The text of a macro is read when its line runs, so it sees what a
running program sees, with one exception: no name in a macro is a
`LOCAL` (Clipper's rule, kept by both programs).  `&name = value` gives
the value to the PRIVATE or PUBLIC of the name, making one if there is
none; `value` itself is read where it is written, and sees `LOCAL`s.
