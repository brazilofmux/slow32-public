# Formats and editing

A formatted `READ` or `WRITE` turns characters into values or values
into characters.  It does so under a **format**, or under `*`, where the
items themselves say how (F77 13, F90 10).

## A format

A format is a list of **edit descriptors** in parentheses.  It is written
in a labelled `FORMAT` statement or is the value of a `CHARACTER`
expression, and the two mean the same:

```{.fortran .free .run}
program two
  implicit none
  character(len=20) :: f
  write (*, 10) 7, 2.5
10 format (' n =', i3, f6.2)
  write (*, '('' n ='', i3, f6.2)') 7, 2.5
  f = "(' n =', i3, f6.2)"
  write (*, f) 7, 2.5
end program two
```

```{.output}
 n =  7  2.50
 n =  7  2.50
 n =  7  2.50
```

Blanks in a format count only inside its strings, and letters may be
small or capital.  f77 checks a format it can see when it compiles the
program, and one made at run time when it is used; a bad one is an error
that `IOSTAT=` and `ERR=` take.

The **data** descriptors each take an item:

| Descriptor | Item | Field |
|---|---|---|
| `Iw`, `Iw.m` | `INTEGER` | decimal, *m* digits at least |
| `Bw.m`, `Ow.m`, `Zw.m` | `INTEGER` | binary, octal, hexadecimal |
| `Fw.d` | `REAL` | *d* digits after the point |
| `Ew.d`, `Ew.dEe`, `Dw.d` | `REAL` | a fraction and an exponent |
| `ESw.d`, `ENw.d` | `REAL` | the same, scientific and engineering |
| `Gw.d`, `Gw.dEe` | any | whichever suits the value |
| `Lw` | `LOGICAL` | `T` or `F` |
| `A`, `Aw` | `CHARACTER` | the characters |

Here *w* is the width of the field, and `REAL` is any real type.  A
`COMPLEX` item is two reals and takes two descriptors.  An array is its
elements and a structure its components.

The **control** descriptors take none:

| Descriptor | Effect |
|---|---|
| `nX`, `TRn`, `TLn`, `Tn` | move *n* columns right, or left, or to column *n* |
| `/`, `r/` | end the record, *r* times |
| `:` | stop here if no items are left |
| `'text'`, `"text"`, `nHtext` | write the text |
| `kP` | set the scale factor |
| `S`, `SP`, `SS` | plus signs: none, all, none |
| `BN`, `BZ` | blanks in input fields: ignored, or zeros |

A data descriptor or a group in parentheses may have a **repeat count**:
`3I4` is `I4, I4, I4`, and `2(I2, F5.1)` is the group twice.

## Items and descriptors

The format is gone through from left to right.  Control descriptors act
as they are met, and each data descriptor takes the next item.  When the
items are used up the format stops at the next data descriptor, or at a
`:`, or at its end.

If the format ends first, the record ends too, and the format is used
again from the last group that is not inside another, with its repeat
count, or from its start if it has no group:

```{.fortran .free .run}
program again
  implicit none
  integer :: i
  print '(2(i3, '',''), i3)', (i, i = 1, 7)
  print '(i3, (1x, a, f5.1))', 1, 'x', 1.0, 'y', 2.0
  print '(3(i2, :, '',''))', 1, 2
end program again
```

```{.output}
  1,  2,  3
  4,  5,  6
  7,
  1 x  1.0
 y  2.0
 1, 2
```

A descriptor of the wrong type for its item is an error.  Older
compilers converted the value or printed its bits, and a program that
relied on either will stop here:

```{.fortran .free .run status="2" stderr="f77: WRITE: I editing is not for a REAL item"}
program wrong
  implicit none
  print '(i3)', 1.5
end program wrong
```

```{.output}
```

f77 makes these exceptions, all of them extensions:

- `A` takes an item of any type, as the characters its bytes hold, for
  programs from before `CHARACTER`;
- `B`, `O` and `Z` take reals, as their bits;
- `L` takes an `INTEGER`, where zero is `F`.

## Numbers on output

A number is put at the right of its field, with a minus sign if it needs
one.  A field too narrow is filled with asterisks:

```{.fortran .free .run}
program fields
  implicit none
  print '(i5, i5.3, i2, i0)', 42, 42, 421, 42
  print '(b8, o8, z8.8)', 10, 64, 255
  print '(f8.3, f8.0, f4.2, f0.2)', 2.71828, 2.71828, 271.8, 0.25
end program fields
```

```{.output}
   42  042**42
    1010     100000000FF
   2.718      3.****.25
```

A width of 0 is the smallest field that holds the number (F95 10.2.1).
The zero before a decimal point is left out when the field has no room
for it, and always under `F0.d`.

The E family differ in where the digits stand:

```{.fortran .free .run}
program family
  implicit none
  print '(e12.4, es12.4, en12.4)', 2718.28, 2718.28, 27182.8
  print '(e12.4e3, d12.4)', 2718.28, 2718.28d0
end program family
```

```{.output}
  0.2718E+04  2.7183E+03 27.1828E+03
 0.2718E+004  0.2718D+04
```

An exponent has two digits, or three with no letter, `0.1000+101`; or
*e* of them under `Ew.dEe`, and one that needs more fills the field with
asterisks.

`Gw.d` shows *d* significant digits, as `F` would if the value is
at least 0.1 and less than 10 to the *d*, with four blanks where the
exponent would be, and as `E` if not.  For an `INTEGER` it is `Iw`, for a
`LOGICAL` `Lw`, and for a `CHARACTER` `Aw`.

```{.fortran .free .run}
program general
  implicit none
  print '(g12.4, ''|'')', 0.05, 0.5, 5000.0, 50000.0
  print '(g5.2, g5.2, g5.2)', 3, .true., 'abc'
end program general
```

```{.output}
  0.5000E-01|
  0.5000    |
   5000.    |
  0.5000E+05|
    3    T  abc
```

Values are rounded from their exact binary value, to even at a tie:
`F4.1` of 0.25 is 0.2.  Infinities and NaNs are written `Infinity` or
`Inf`, and `NaN`.

**The scale factor** `kP` holds for every descriptor after it, until
another.  Under `F` it multiplies what is written by 10 to the *k*; under
`E`, `D`, and `G` where it writes as `E`, it moves the point and changes
the exponent to match, so `1P` gives one digit before the point.
Programs often forget it is still set:

```{.fortran .free .run}
program scale
  implicit none
  print '(1pe12.4, f8.2)', 2718.28, 1.25
  print '(1pe12.4, 0pf8.2)', 2718.28, 1.25
end program scale
```

```{.output}
  2.7183E+03   12.50
  2.7183E+03    1.25
```

## Characters and positions

`A` writes the whole item, and `Aw` its first *w* characters, or the item
at the right of a wider field.

```{.fortran .free .run}
program text
  implicit none
  print '(a3, ''|'', a, ''|'', a8)', 'Fortran', 'Fortran', 'Fortran'
  print '(a, t10, a, t5, a)', 'abcdefghijk', 'XX', 'YY'
  print '(a, 3x, a, tl2, a)', 'ab', 'cdef', 'ZZ'
end program text
```

```{.output}
For|Fortran| Fortran
abcdYYghiXX
ab   cdZZ
```

`T`, `TL`, `TR` and `X` only move: what they pass over stays, and
blanks they leave at the end of a record are not written.  The first
character of a record is written like any other; f77 does not take it
for a printer's carriage control.

## Input fields

On input `w` is how many characters the field has, and must not be 0.
A record shorter than its fields is taken to go on with blanks.

- `I` takes an optional sign and digits.
- `F`, `E`, `D`, `G`, `ES` and `EN` are all the same: a number with or
  without a point and an exponent.  With no point, the last *d* digits
  are after it.  With no exponent, a scale factor *k* divides by 10 to
  the *k*.
- `L` takes `T` or `F`, with a point before it or not, and ignores the
  rest.
- `A` takes the characters, and `Aw` wider than the variable takes the
  rightmost.
- A blank field is zero, or false, and blanks within a number are
  ignored, or zeros under `BZ`.
- A string in the format is an error.

```{.fortran .free .run}
program columns
  implicit none
  integer :: i, j
  real :: x
  character(len=10) :: s
  s = '12345'
  read (s, '(i2, f3.1)') i, x
  print *, i, x
  s = '1 2'
  read (s, '(bn, i3)') i
  read (s, '(bz, i3)') j
  print *, i, j
end program columns
```

```{.output}
          12   34.5000000
          12         102
```

A comma ends a numeric field early, so `1,2` can be read by `2I5`.  This
is an extension.  A field that is no number of its kind, or is past the
range of an `INTEGER`, is an error.

## List-directed input

Under `*` a `READ` takes values separated by blanks, a comma or the end
of a record, from as many records as it needs.

- `3*5` is 5 three times, and `3*'a b'` likewise.
- Nothing between two commas is a **null value**, which leaves its item
  as it was, and `3*` is three of them.
- A `/` ends the statement, and the items left are as they were.
- `CHARACTER` values are in quotes of either kind.  The quotes may be
  left out if the value has no blank, comma or slash in it.
- A `COMPLEX` value is `(1.0, 2.0)`.
- An `INTEGER` value has no point or exponent.  A quoted value is for a
  `CHARACTER` item only.

```{.fortran .free .run}
program free
  implicit none
  integer :: k(4)
  character(len=4) :: c(3)
  character(len=30) :: s
  k = 0
  s = '1,,2*7'
  read (s, *) k
  print *, k
  s = "2*'a b' end / 9"
  read (s, *) c
  print *, c
end program free
```

```{.output}
           1           0           7           7
 a b a b end
```

## List-directed output

Each record starts with a blank, and each item has a width of its own
type's, gfortran's widths:

| Type | Columns |
|---|---|
| `INTEGER` | 12 |
| `REAL`, `DOUBLE PRECISION` | 17 and 26, with 9 and 17 significant digits |
| `LOGICAL` | 2 |
| `CHARACTER` | its length, after a blank unless the item before is `CHARACTER` too |
| `COMPLEX` | `(re,im)` in 36, or 54 for double precision |

A real is written as `F` would from 0.1 up to 10 to the 9th, or the 17th
for double precision, and otherwise with an exponent.  That is enough
digits to read the same value back.

```{.fortran .free .run}
program list
  implicit none
  print *, 1, 'a', 'b', .true.
  print *, 100000.0, 0.1, 0.09
  print *, 1.0d0 / 3
end program list
```

```{.output}
           1 ab T
   100000.000      0.100000001       9.00000036E-02
  0.33333333333333331
```

`DELIM=` in an `OPEN` puts quotes around `CHARACTER` items, so that
`READ` can take them back.

## What f77 does and does not take

Beyond the standard, f77 takes `X` for `1X`, a comma left out between any
two descriptors or one too many, `F8` for `F8.0`, and `G0`, Fortran
2008's `G` of the smallest width.

It does not take:

- `$` and `\`, other compilers' way to hold the line: use
  `ADVANCE='NO'`;
- `Q`, or a letter with no width, `I` for `I12`;
- Fortran 2003's `DT`, `DC`, `DP` and the rounding descriptors, and
  Fortran 2008's `*(...)`.
