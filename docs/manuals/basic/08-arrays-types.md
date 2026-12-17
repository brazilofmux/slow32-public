# Arrays and records {#arrays-types}

An array is many values of one type under one name, told apart by
number.  A record is several values of different types under one name,
told apart by name.  The elements of an array may be records, and the
fields of a record may be records too.

## DIM {#dim-arrays}

```
DIM [SHARED] name(bounds [, bounds]...) [AS type] [, ...]

bounds:  [lower TO] upper
```

The upper bound is the last subscript, not the number of elements.  The
lower bound, where it is not given, is 0, so `DIM a(3)` has four:

```{.basic .run}
DIM a(3), t(1 TO 2, -1 TO 1) AS INTEGER, day$(1 TO 7)
PRINT LBOUND(a); UBOUND(a)
FOR i = LBOUND(t) TO UBOUND(t)
    FOR j = LBOUND(t, 2) TO UBOUND(t, 2)
        t(i, j) = i * 10 + j
        PRINT t(i, j);
    NEXT
NEXT
PRINT
day$(2) = "Monday"
PRINT day$(2); LEN(day$(1))
```

```{.output}
 0  3 
 9  10  11  19  20  21 
Monday 0 
```

`LBOUND(a)` and `UBOUND(a)` give the bounds of the first dimension, and
`LBOUND(a, n)` and `UBOUND(a, n)` those of dimension *n*.  The array's
name is written there without parentheses.

Every element starts as 0, or as the empty string.

The type is that of the name, as for a variable (chapter 4): by its
suffix, by `AS`, or by its first letter.  `a`, `a%` and `a$` may each be
an array in one program, and an array and a variable may share a name.
If one of those two is declared with `AS`, the other must be too.

There may be up to 8 dimensions.

A subscript is a numeric expression, rounded to a whole number as
everywhere (chapter 5): `a(2.5)` is `a(2)`.  One outside the bounds is
error 9, `Subscript out of range`.

**OPTION BASE.**  `OPTION BASE 1` makes 1 the lower bound wherever none
is given.  It is written once, before any array, and `OPTION BASE 0` is
how things are without it.

**Without DIM.**  In the main program an array may be used with no
`DIM`.  It has then the dimensions its first use shows, each with
subscripts up to 10:

```{.basic .run}
OPTION BASE 1
score(3) = 7
PRINT score(3); LBOUND(score); UBOUND(score)
```

```{.output}
 7  1  10 
```

In a procedure an array of its own must have its `DIM`, unless the
procedure is `STATIC`.

## Static and dynamic arrays {#static-dynamic}

An array whose `DIM` has numbers or constants for bounds, and one used
without a `DIM`, is *static*: it is there from the start of the program
to its end.  One with a variable in its bounds is *dynamic*: it is made
when its `DIM` runs.  `REDIM` always makes a dynamic one.  A
metacommand, `'$DYNAMIC`, makes every array `DIM`med after it dynamic,
and `'$STATIC` ends that.

The difference matters to three statements.

```
REDIM [SHARED] name(bounds [, bounds]...) [AS type] [, ...]
ERASE name [, name]...
```

`REDIM` makes a dynamic array anew, with other bounds if they are
other.  What it held is gone.  The number of dimensions and the type stay
as they were.

`ERASE` makes the elements of a static array 0 or empty again.  A dynamic
array it takes away, and the next `REDIM` or `DIM` makes it anew.

`DIM` of a dynamic array that is there is error 10, `Duplicate
definition`.

```{.basic .run status="1"}
DIM fixed(3)
n = 2
REDIM grows(n)
fixed(1) = 5: grows(1) = 5
ERASE fixed
PRINT fixed(1); UBOUND(fixed)
REDIM grows(n * 3)
PRINT grows(1); UBOUND(grows)
ERASE grows
PRINT grows(1)
```

```{.output}
 0  3 
 0  6 
Error in line 10: Subscript out of range
```

A static array cannot be `REDIM`med.  `s32bc` says so before the program
runs, and so does QBasic.

In a procedure an array is made at each call and gone when the call
returns, whatever its bounds, unless it is `STATIC` (chapter 4).  This is
how to get an array of a size that the caller decides:

```{.basic .run}
reverse "stressed"
reverse "abc"
END

SUB reverse (s$)
    DIM c$(LEN(s$))
    FOR i = 1 TO LEN(s$)
        c$(i) = MID$(s$, i, 1)
    NEXT
    FOR i = UBOUND(c$) TO 1 STEP -1
        PRINT c$(i);
    NEXT
    PRINT
END SUB
```

```{.output}
desserts
cba
```

**REDIM PRESERVE.**  `REDIM PRESERVE name(bounds)` keeps the elements
that the old array and the new one both have.  It comes from later
versions of BASIC, and QBasic does not have it.  `sbasic` and `s32sbc`
take it; `s32bc` does not.

```{.basic .run .any}
n = 2
REDIM a(n)
a(1) = 10: a(2) = 20
REDIM PRESERVE a(5)
a(5) = 50
PRINT a(1); a(2); a(3); a(5)
```

```{.output}
 10  20  0  50 
```

## Strings of a fixed length {#fixed-strings}

`STRING * n` is a string of exactly *n* characters, always.  *n* is a
number or a constant.

```
DIM name AS STRING * n
DIM name(bounds) AS STRING * n
```

It starts as *n* characters of code 0, which are not spaces.  A string
stored in it is cut at *n* characters, or filled with spaces at its end:

```{.basic .run}
DIM code AS STRING * 5
PRINT LEN(code); ASC(code)
code = "abcdefgh": PRINT code; "."
code = "ab": PRINT code; "."; LEN(code)
PRINT code = "ab"; RTRIM$(code) = "ab"
```

```{.output}
 5  0 
abcde.
ab   . 5 
 0 -1 
```

The spaces count in a comparison, as the last line shows, so `RTRIM$` is
wanted before most of them.

Such strings are for fields of records and for files, where every item
must have the same size.  A variable `AS STRING` is better elsewhere.

### LSET and RSET {#lset-rset}

```
LSET target = string
RSET target = string
```

These store a string at the left or at the right end of one that is
there, and fill the rest with spaces.  The target keeps its length,
whether it is of a fixed length or not, and what does not fit is cut off
at the right end.

```{.basic .run}
DIM amount AS STRING * 8
RSET amount = "12.50": PRINT "["; amount; "]"
LSET amount = "12.50": PRINT "["; amount; "]"
w$ = "-----"
RSET w$ = "ab": PRINT "["; w$; "]"
```

```{.output}
[   12.50]
[12.50   ]
[   ab]
```

The target is a variable, an array's element or a record's field.  `MID$`
on the left of `=`, which stores in the middle of a string, is in
chapter 9.

## TYPE {#type}

```
TYPE name
    field AS type
    ...
END TYPE
```

A `TYPE` gives a new type a name and lists its fields.  It makes no
record; `DIM` does, with the new type after `AS`.  A field is then
written after its record and a period:

```{.basic .run}
TYPE book
    title AS STRING * 20
    year AS INTEGER
    price AS SINGLE
END TYPE
DIM b AS book, shelf(1 TO 10) AS book
b.title = "Middlemarch"
b.year = 1871
b.price = 7.5
shelf(3) = b
shelf(3).price = shelf(3).price * 2
PRINT RTRIM$(shelf(3).title); shelf(3).year; shelf(3).price
PRINT b.price; LEN(b)
```

```{.output}
Middlemarch 1871  15 
 7.5  26 
```

A field's type is `INTEGER`, `LONG`, `SINGLE`, `DOUBLE`, `STRING * n` or
another `TYPE`.  A string of any length and an array cannot be fields.

`TYPE` belongs to the main program, and stands before anything that uses
it.  The names of its fields are its own: two types may each have a field
`x`, and a variable `x` is neither.  A field's name has no suffix and no
period, and is not a word of the language: `name`, `len` and `print` will
not do.  Where the field is used, the suffix of its type may be added,
and `b.year%` is `b.year`.

Every field starts as 0, or as characters of code 0.

Because a record's field is written with a period, a variable whose own
name has one, like `total.sum`, cannot begin with the name of a record.

### Records in records {#nested-records}

A field may be a record itself.  Its `TYPE` stands before the one it is
in, and the periods follow one another:

```{.basic .run}
TYPE spot
    x AS INTEGER
    y AS INTEGER
END TYPE
TYPE box
    corner AS spot
    size AS spot
    label AS STRING * 8
END TYPE
DIM b AS box, page(1 TO 5) AS box, s AS spot
b.corner.x = 10: b.corner.y = 20
b.size.x = 3
page(2) = b
page(2).size = page(2).corner
page(2).size.x = page(2).size.x + 1
s = page(2).size
PRINT s.x; s.y; b.size.x; LEN(b); LEN(b.corner)
```

```{.output}
 11  20  3  16  4 
```

## Whole records {#whole-records}

A record is treated as one thing in these places:

- `r = s` copies every field.  Both must be of one `TYPE`, and the copy
  is a copy: a later change to `s` does not reach `r`.
- `SWAP r, s` exchanges two of one `TYPE`.
- As an argument, it is passed by reference to a parameter `AS` its
  `TYPE` (chapter 7).
- `GET` and `PUT` read and write one in a file (chapter 11).
- `LEN(r)` is its size in bytes.
- `LSET r = s` copies bytes, whatever the two types are.

In each, *r* and *s* may be variables, elements of arrays, or fields that
are records.

Whole records cannot be compared, printed, read by `INPUT` or `READ`, or
used in an expression, and no `FUNCTION` gives one.  Those are done field
by field.

**LSET of records.**  `LSET r = s` copies the bytes of `s` over the first
bytes of `r`, as many as the shorter of the two has, and leaves the
others.  It is used to look at the same bytes as two types:

```{.basic .run}
TYPE whole
    n AS LONG
END TYPE
TYPE halves
    low AS INTEGER
    high AS INTEGER
END TYPE
DIM w AS whole, h AS halves
w.n = 65536 * 3 + 7
LSET h = w
PRINT h.low; h.high
```

```{.output}
 7  3 
```

## Sizes {#sizes}

Fields follow each other in a record with nothing between them, in the
order of the `TYPE`, and take what their types take: `INTEGER` 2 bytes,
`LONG` 4, `SINGLE` 4, `DOUBLE` 8, `STRING * n` *n*, and a record the sum
of its own.  A record in a random-access file is these bytes, the same
as QBasic writes.

`LEN` gives the size of any variable or element, not of an array.  For a
`STRING` it is the number of characters.

The elements of an array of more dimensions than one lie with the first
subscript changing fastest, as far as `VARPTR`, `PEEK`, `BSAVE` and the
graphics `GET` and `PUT` can tell.

## Order of events {#dim-order}

`DIM` with `AS`, and every `DIM` with constant bounds, is a declaration.
What it declares is there from the start of the program or of the
procedure's call, at 0, and the statement does nothing when it runs.  So
a procedure called before the main program's `DIM SHARED` runs finds the
variable, and a `DIM` in a loop does not clear it:

```{.basic .run}
TYPE tally
    hits AS INTEGER
END TYPE
CALL count
DIM SHARED t AS tally
CALL count
PRINT t.hits
FOR i = 1 TO 3
    DIM seen(5)
    seen(1) = seen(1) + 1
NEXT
PRINT seen(1)
END

SUB count
    t.hits = t.hits + 1
END SUB
```

```{.output}
 2 
 3 
```

In the text the order counts all the same: the `DIM` is to stand before
the main program's other uses of the name, and `s32bc` and QBasic refuse
one that does not.

## CLEAR {#clear}

`CLEAR` starts the program's data over, and goes on with the next
statement:

- every variable, array, record and `STATIC` variable is 0 or empty
  again;
- dynamic arrays are gone;
- files are closed, and the next `READ` takes the first `DATA`;
- the error handler, the event traps and the `GOSUB`s not returned from
  are forgotten.

A `CONST` keeps its value.

```{.basic .run}
CONST limit = 5
DIM total AS LONG
READ a
total = 70000
CLEAR
READ b
PRINT limit; total; a; b
DATA 1, 2
```

```{.output}
 5  0  0  1 
```

In a procedure `CLEAR` is error 5, `Illegal function call`.  The numbers
that may follow it, for the size of the stack, change nothing (section
\ref{fre}).

## Errors {#array-errors}

| Error | What is wrong |
|---|---|
| 5 Illegal function call | `CLEAR` in a procedure |
| 6 Overflow | a number too large for an `INTEGER` or `LONG` field or element |
| 7 Out of memory | no room for the array |
| 9 Subscript out of range | a subscript outside its bounds; an array that was `ERASE`d; a dimension it does not have; an upper bound below the lower |
| 10 Duplicate definition | `DIM` of a dynamic array that is there; `REDIM` of a parameter whose array is static |

```{.basic .run}
ON ERROR GOTO trouble
DIM a(1 TO 3)
n = 4
a(n) = 1
PRINT UBOUND(a, n)
DIM b(n)
DIM b(n)
END
trouble:
PRINT "error"; ERR
RESUME NEXT
```

```{.output}
error 9 
error 9 
error 10 
```

`s32bc` finds what the text shows before the program runs: a wrong number
of subscripts, a static array `DIM`med twice, a field that the `TYPE`
does not have, records of two types in one assignment.

```{.basic .refuse expect="dims-mismatch"}
DIM grid(8, 8)
grid(3) = 1
```

## Differences from QBasic {#array-differences}

- An array has 8 dimensions at most, where QBasic takes 60.
- An array may be larger than 64K bytes, and its bounds and subscripts
  may be past 32767, up to the memory there is (`--heap-size`, chapter
  2).  QBasic stops with `Subscript out of range` or `Overflow` there.  A
  subscript outside the bounds is always error 9 here, and in QBasic
  error 6 if it is also past 32767.
- `LBOUND(a, 0)` and `UBOUND(a, 0)` are error 9.  QBasic gives numbers
  that mean nothing.
- `SHARED r AS type` in a procedure must name something the main program
  declares.  QBasic also makes such a variable when the main program has
  none, and the procedures share it.
- `sbasic` and `s32sbc` let pass much of what the text shows to be
  wrong, and the first of it to run stops the program: an unknown field,
  a wrong number of subscripts.  They `REDIM` a static array.  `s32bc`
  refuses these, as QBasic does.
- `SPLIT` and `JOIN$`, which work on arrays of strings, are not QBasic's.
  They are in chapter 15.
