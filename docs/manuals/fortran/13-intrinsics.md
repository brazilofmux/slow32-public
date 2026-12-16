# Intrinsic procedures

An **intrinsic** procedure is one the language supplies (F77 15.10,
F90 13).  f77 has all of those of Fortran 77 and Fortran 95, and the
`COMPLEX*16` functions by the names IBM and gfortran give them.

## Using them

An intrinsic function needs no declaration.  Most are **generic**: the
result has the type of the argument, so `SQRT` of a `DOUBLE PRECISION`
is a `DOUBLE PRECISION` square root.  Most are **elemental** too: given
an array, they give the array of results.

An argument may be given by keyword, as a module procedure's may.  The
tables of this chapter show each function with the names its arguments
have:

```{.fortran .free .run}
program calls
  implicit none
  integer :: v(3) = (/ 7, -7, 12 /)
  print *, sqrt(2.0), sqrt(2d0)
  print *, mod(v, 5), modulo(p=5, a=v)
  print *, index('banana', 'an'), index('banana', 'an', back=.true.)
end program calls
```

```{.output}
   1.41421354       1.4142135623730951
           2          -2           2           2           3           2
           2           4
```

An argument in brackets may be left out.  `KIND` is a constant, 4 or 8
for a real or complex result and 4 for an integer one.

An array, statement function or procedure of the program with the name
of an intrinsic takes its place where it is declared, so a program may
have a function `SCAN` of its own.  To pass an intrinsic function as an
actual argument, name it in an `INTRINSIC` statement and use its
specific name (section 13.11).

An argument of the wrong type is refused.  So is `SQRT(4)`: the
mathematical functions take no `INTEGER`, and `SQRT(4.0)` is meant.
The arguments of `MAX`, `MIN`, `MOD`, `SIGN` and their like are all
integers or all reals; f77 takes a `REAL` beside a `DOUBLE PRECISION`
and gives a `DOUBLE PRECISION` result.

```{.fortran .free .refuse expect="SQRT needs a REAL argument, not an INTEGER"}
program wrong
  print *, sqrt(4)
end program wrong
```

## Conversion and rounding

| Function | Result |
|---|---|
| `INT(A [, KIND])` | `A` cut off toward zero |
| `NINT(A [, KIND])` | the nearest integer, a half away from zero |
| `CEILING(A [, KIND])`, `FLOOR(A [, KIND])` | the next integer up, or down |
| `AINT(A [, KIND])`, `ANINT(A [, KIND])` | as `INT` and `NINT`, the result real |
| `REAL(A [, KIND])` | a `REAL` |
| `DBLE(A)` | a `DOUBLE PRECISION` |
| `CMPLX(X [, Y] [, KIND])` | a `COMPLEX`, `Y` zero if absent |
| `DCMPLX(X [, Y])` | a `COMPLEX*16` |
| `LOGICAL(L [, KIND])` | `L` |

```{.fortran .free .run}
program rounds
  implicit none
  real :: x(4) = (/ 2.5, -2.5, 2.4, -2.6 /)
  print *, int(x)
  print *, nint(x)
  print *, ceiling(x)
  print *, floor(x)
  print *, cmplx(1.5, -2.0), real((1.5, -2.0))
end program rounds
```

```{.output}
           2          -2           2          -2
           3          -3           2          -3
           3          -2           3          -2
           2          -3           2          -3
            (1.50000000,-2.00000000)   1.50000000
```

`CMPLX` gives a single precision result whatever its arguments, as the
standard has it: `CMPLX(D, KIND=8)` keeps a `DOUBLE PRECISION` value
whole.  `REAL` of a `COMPLEX*16` is `DOUBLE PRECISION`, as in gfortran.
A value too large for an `INTEGER` becomes the largest there is, or the
smallest.

## Arithmetic

| Function | Result |
|---|---|
| `ABS(A)` | the absolute value; of a complex number its modulus |
| `MAX(A1, A2, ...)`, `MIN(A1, A2, ...)` | the largest, the smallest |
| `MOD(A, P)` | the remainder of `A/P`, with the sign of `A` |
| `MODULO(A, P)` | the same with the sign of `P` |
| `SIGN(A, B)` | the size of `A` with the sign of `B` |
| `DIM(X, Y)` | `X - Y`, or zero if that is negative |
| `DPROD(X, Y)` | the `DOUBLE PRECISION` product of two `REAL`s |
| `AIMAG(Z)` | the imaginary part |
| `CONJG(Z)` | the conjugate |

```{.fortran .free .run}
program arith
  implicit none
  print *, mod(-7, 3), modulo(-7, 3), mod(7.5, 2.0)
  print *, sign(3, -1), dim(5, 2), dim(2, 5), max(3, 8, 5)
  print *, abs((3.0, 4.0)), conjg((3.0, 4.0)), aimag((3.0, 4.0))
end program arith
```

```{.output}
          -1           2   1.50000000
          -3           3           0           8
   5.00000000                (3.00000000,-4.00000000)   4.00000000
```

`MODULO` of an integer by zero stops the program with a message.  `MOD`
by zero does not stop it, and its result means nothing.

## Mathematical functions

| Function | Arguments | |
|---|---|---|
| `SQRT(X)` | real, complex | square root |
| `EXP(X)` | real, complex | *e* to the power `X` |
| `LOG(X)` | real, complex | natural logarithm |
| `LOG10(X)` | real | logarithm to base 10 |
| `SIN(X)`, `COS(X)` | real, complex | of an angle in radians |
| `TAN(X)` | real | tangent |
| `ASIN(X)`, `ACOS(X)`, `ATAN(X)` | real | the angle |
| `ATAN2(Y, X)` | real | the angle of the point `X`, `Y` |
| `SINH(X)`, `COSH(X)`, `TANH(X)` | real | hyperbolic functions |

An argument outside a function's domain gives a NaN, and the logarithm
of zero minus infinity; neither stops the program:

```{.fortran .free .run}
program maths
  implicit none
  real :: zero = 0.0, two = 2.0
  print *, atan2(1.0, -1.0), exp(1d0)
  print *, sqrt((-4.0, 0.0))
  print *, sqrt(-two), asin(two), log(zero)
end program maths
```

```{.output}
   2.35619450       2.7182818284590451
             (0.00000000,2.00000000)
              NaN              NaN        -Infinity
```

`SQRT` is exactly rounded.  The last digit of the others may differ
from another compiler's, and between the engines that run the program
(section 14.7 says more).

## Characters

| Function | Result |
|---|---|
| `LEN(STRING)` | the length |
| `LEN_TRIM(STRING)` | the length without blanks at the end |
| `TRIM(STRING)` | the string without them |
| `ADJUSTL(STRING)`, `ADJUSTR(STRING)` | the text moved to the left, or right |
| `REPEAT(STRING, NCOPIES)` | copies, end to end |
| `INDEX(STRING, SUBSTRING [, BACK])` | where `SUBSTRING` is, or 0 |
| `SCAN(STRING, SET [, BACK])` | the first character that is in `SET`, or 0 |
| `VERIFY(STRING, SET [, BACK])` | the first that is not, or 0 |
| `ICHAR(C)`, `IACHAR(C)` | the code of one character |
| `CHAR(I [, KIND])`, `ACHAR(I)` | the character with that code |
| `LGE`, `LGT`, `LLE`, `LLT(STRING_A, STRING_B)` | comparison in the ASCII order |

With `BACK=.TRUE.` the search is from the end; the position is still
counted from the start.  Characters are ASCII, so `ICHAR` and `IACHAR`
are the same, as are `CHAR` and `ACHAR`, and `LGT(A, B)` is `A > B`.

```{.fortran .free .run}
program chars
  implicit none
  character(len=8) :: s = '  a-b  '
  print *, '[', adjustl(s), '] [', trim(s), '] [', adjustr(s), ']'
  print *, len(s), len_trim(s), scan(s, 'ab'), scan(s, 'ab', .true.)
  print *, verify('12a4', '0123456789'), ichar('A'), char(66)
  print *, '[', repeat('ab', 3), ']', llt('a', 'b')
end program chars
```

```{.output}
 [a-b     ] [  a-b] [     a-b]
           8           5           3           5
           3          65 B
 [ababab] T
```

## Bits

An `INTEGER`'s bits are numbered from 0, the lowest, to 31.

| Function | Result |
|---|---|
| `IAND(I, J)`, `IOR(I, J)`, `IEOR(I, J)`, `NOT(I)` | and, or, exclusive or, not |
| `BTEST(I, POS)` | true if bit `POS` is 1 |
| `IBSET(I, POS)`, `IBCLR(I, POS)` | `I` with the bit 1, or 0 |
| `IBITS(I, POS, LEN)` | the `LEN` bits from bit `POS` up |
| `ISHFT(I, SHIFT)` | shifted left, or right if `SHIFT` is negative |
| `ISHFTC(I, SHIFT [, SIZE])` | the lowest `SIZE` bits, or all, rotated |
| `BIT_SIZE(I)` | 32 |

`CALL MVBITS(FROM, FROMPOS, LEN, TO, TOPOS)` copies `LEN` bits of
`FROM` into `TO`.

```{.fortran .free .run}
program bits
  implicit none
  integer :: i = 10, n
  print '(3b9.8)', i, ishft(i, 2), iand(not(i), 255)
  print '(3b9.8)', ibset(i, 0), ibits(i, 1, 3), ishftc(i, 1, 4)
  n = 0
  call mvbits(i, 0, 4, n, 4)
  print '(b9.8)', n
end program bits
```

```{.output}
 00001010 00101000 11110101
 00001011 00000101 00000101
 10100000
```

## The numbers themselves

`HUGE(X)`, `TINY(X)`, `EPSILON(X)`, `DIGITS(X)`, `PRECISION(X)`,
`RANGE(X)`, `RADIX(X)`, `MINEXPONENT(X)`, `MAXEXPONENT(X)` and
`KIND(X)` ask about the type of `X` and not its value.  Chapter 4 has
their answers.  `SELECTED_INT_KIND(R)` and
`SELECTED_REAL_KIND([P] [, R])` give the kind with that many digits and
that range of exponents, or a negative number if there is none.

These take a real number apart:

| Function | Result |
|---|---|
| `EXPONENT(X)`, `FRACTION(X)` | its two parts: `X` is `FRACTION(X) * 2.0**EXPONENT(X)` |
| `SCALE(X, I)` | `X * 2.0**I` |
| `SET_EXPONENT(X, I)` | `FRACTION(X) * 2.0**I` |
| `NEAREST(X, S)` | the next number, up or down by the sign of `S` |
| `SPACING(X)` | the distance between the numbers near `X` |
| `RRSPACING(X)` | `X` over that distance |

```{.fortran .free .run}
program model
  implicit none
  print *, exponent(10.0), fraction(10.0), scale(0.625, 4)
  print *, nearest(1.0, 1.0), spacing(1.0)
  print *, selected_int_kind(9), selected_real_kind(12), &
           selected_real_kind(20)
end program model
```

```{.output}
           4  0.625000000       10.0000000
   1.00000012       1.19209290E-07
           4           8          -1
```

## Arrays

These reduce an array to one value:

| Function | Result |
|---|---|
| `SUM(ARRAY [, DIM] [, MASK])`, `PRODUCT` | the sum, the product |
| `MAXVAL(ARRAY [, DIM] [, MASK])`, `MINVAL` | the largest, the smallest |
| `MAXLOC(ARRAY [, DIM] [, MASK])`, `MINLOC` | the first place that value is |
| `COUNT(MASK [, DIM])` | how many are true |
| `ANY(MASK [, DIM])`, `ALL` | whether one is, or all are |
| `DOT_PRODUCT(VECTOR_A, VECTOR_B)` | the scalar product |

`DIM` reduces that one dimension, and the result has one rank less.
`MASK` picks the elements that count; it is an array of the same shape,
or a scalar, which picks all or none.  `MAXLOC` without `DIM` gives an
array of subscripts, one for each dimension, counted from 1 whatever the
lower bounds are.

With no elements the sum is 0 and the product 1, `ANY` is false and
`ALL` true, `MAXLOC` is 0, and `MAXVAL` is the lowest number there is.

```{.fortran .free .run}
program reduce
  implicit none
  integer :: a(2, 3)
  a = reshape((/ 3, 9, 4, 1, 5, 2 /), (/ 2, 3 /))
  print *, sum(a), sum(a, dim=1)
  print *, sum(a, 2), maxval(a)
  print *, maxloc(a), maxloc(a, dim=1)
  print *, sum(a, mask=a > 3), count(a > 3), any(a > 9), all(a > 0)
end program reduce
```

```{.output}
          24          12           5           7
          12          12           9
           2           1           2           1           1
          18           3 F T
```

These ask about an array: `SIZE(ARRAY [, DIM])`, `SHAPE(SOURCE)`,
`LBOUND(ARRAY [, DIM])`, `UBOUND(ARRAY [, DIM])` and
`ALLOCATED(ARRAY)`.  And these make one:

| Function | Result |
|---|---|
| `MATMUL(MATRIX_A, MATRIX_B)` | the matrix product |
| `TRANSPOSE(MATRIX)` | rows and columns exchanged |
| `RESHAPE(SOURCE, SHAPE [, PAD] [, ORDER])` | the elements in another shape |
| `SPREAD(SOURCE, DIM, NCOPIES)` | copies along a new dimension |
| `MERGE(TSOURCE, FSOURCE, MASK)` | from one or the other by `MASK` |
| `PACK(ARRAY, MASK [, VECTOR])` | the elements picked, as a vector |
| `UNPACK(VECTOR, MASK, FIELD)` | the reverse |
| `CSHIFT(ARRAY, SHIFT [, DIM])` | shifted round |
| `EOSHIFT(ARRAY, SHIFT [, BOUNDARY] [, DIM])` | shifted off the end |

```{.fortran .free .run}
program shapes
  implicit none
  integer :: m(2, 2), v(4) = (/ 1, 2, 3, 4 /)
  m = reshape(v, (/ 2, 2 /))
  print *, matmul(m, m)
  print *, transpose(m)
  print *, spread((/ 1, 2 /), dim=1, ncopies=2)
  print *, pack(v, v /= 2)
  print *, merge(v, 0, v > 2)
  print *, cshift(v, 1)
  print *, eoshift(v, -1, boundary=9)
end program shapes
```

```{.output}
           7          10          15          22
           1           3           2           4
           1           1           2           2
           1           3           4
           0           0           3           4
           2           3           4           1
           9           1           2           3
```

`DIM` is a constant, except in `SIZE`, `LBOUND` and `UBOUND`:

```{.fortran .free .refuse expect="DIM= of a reduction of an array of rank above 1 is supported only as a constant"}
program vardim
  real :: a(2, 2) = 1.0
  integer :: k = 1
  print *, sum(a, dim=k)
end program vardim
```

Shapes that are constant and do not fit are refused in `MATMUL`.  Those
known only at run time are not checked, and neither is a `RESHAPE` with
too few elements and no `PAD`: the program must see to it.

## Other functions

| Function | Result |
|---|---|
| `PRESENT(A)` | whether an `OPTIONAL` argument was given (chapter 10) |
| `ASSOCIATED(POINTER [, TARGET])` | whether a pointer is associated (chapter 9) |
| `NULL()` | a pointer's initial value, or a null pointer assigned |
| `TRANSFER(SOURCE, MOLD [, SIZE])` | the bits of `SOURCE` as the type of `MOLD` |

`TRANSFER` is an array if `MOLD` is one or `SIZE` is given.  A structure
as `MOLD` is not supported.

```{.fortran .free .run}
program moves
  implicit none
  print '(z9.8)', transfer(1.0, 0)
  print *, transfer((/ 1.0, 2.0 /), (/ (0.0, 0.0) /))
end program moves
```

```{.output}
 3F800000
             (1.00000000,2.00000000)
```

## Subroutines

| Subroutine | Effect |
|---|---|
| `CPU_TIME(TIME)` | the processor time used, in seconds |
| `SYSTEM_CLOCK([COUNT] [, COUNT_RATE] [, COUNT_MAX])` | a clock of 1000 counts a second |
| `DATE_AND_TIME([DATE] [, TIME] [, ZONE] [, VALUES])` | the date and time |
| `RANDOM_NUMBER(HARVEST)` | numbers from 0 up to but not 1 |
| `RANDOM_SEED([SIZE] [, PUT] [, GET])` | sets or reads the generator's state |
| `MVBITS(FROM, FROMPOS, LEN, TO, TOPOS)` | section 13.6 |

`DATE_AND_TIME` gives `DATE` as `ccyymmdd`, `TIME` as `hhmmss.sss` and
`ZONE` as the difference from UTC, `+hhmm`.  `VALUES` has eight elements
or more: the year, month, day, difference from UTC in minutes, hour,
minute, second and thousandths.

`RANDOM_NUMBER` fills a `REAL` or `DOUBLE PRECISION` variable or array.
A program gets the same numbers each time it runs until it calls
`RANDOM_SEED` with no arguments, which starts from the clock.  The state
is four integers, so `SIZE` is 4:

```{.fortran .free .run}
program dice
  implicit none
  integer :: n, seed(4) = (/ 1, 2, 3, 4 /)
  real :: x(3), y(3)
  call random_seed(size=n)
  call random_seed(put=seed)
  call random_number(x)
  call random_seed(put=seed)
  call random_number(y)
  print *, n, all(x == y), all(x >= 0.0 .and. x < 1.0)
end program dice
```

```{.output}
           4 T T
```

The numbers are not those gfortran gives for the same seed.

## Specific names

Fortran 66 and 77 gave each type its own function.  Those names remain,
and each takes its own type only.  A name marked † may not be passed as
an actual argument.  Nor may `CHAR`, `ICHAR`, `INT`, `REAL`, `DBLE`,
`CMPLX`, `LGE`, `LGT`, `LLE`, `LLT`, or a function that Fortran 90
added, as the standard says.

| Generic | Specific names |
|---|---|
| `ABS` | `IABS`, `DABS`, `CABS`, `CDABS`†, `ZABS`† |
| `INT` | `IFIX`†, `IDINT`† |
| `REAL` | `FLOAT`†, `SNGL`† |
| `DBLE` | `DFLOAT`†, `DREAL`† |
| `AINT`, `ANINT`, `NINT` | `DINT`, `DNINT`, `IDNINT` |
| `MAX` | `MAX0`†, `AMAX1`†, `DMAX1`†, `AMAX0`†, `MAX1`† |
| `MIN` | `MIN0`†, `AMIN1`†, `DMIN1`†, `AMIN0`†, `MIN1`† |
| `MOD` | `AMOD`, `DMOD` |
| `SIGN` | `ISIGN`, `DSIGN` |
| `DIM` | `IDIM`, `DDIM` |
| `SQRT` | `DSQRT`, `CSQRT`, `CDSQRT`†, `ZSQRT`† |
| `EXP` | `DEXP`, `CEXP`, `CDEXP`†, `ZEXP`† |
| `LOG` | `ALOG`, `DLOG`, `CLOG`, `CDLOG`†, `ZLOG`† |
| `LOG10` | `ALOG10`, `DLOG10` |
| `SIN` | `DSIN`, `CSIN`, `CDSIN`†, `ZSIN`† |
| `COS` | `DCOS`, `CCOS`, `CDCOS`†, `ZCOS`† |
| `TAN`, `ATAN2` | `DTAN`, `DATAN2` |
| `ASIN`, `ACOS`, `ATAN` | `DASIN`, `DACOS`, `DATAN` |
| `SINH`, `COSH`, `TANH` | `DSINH`, `DCOSH`, `DTANH` |
| `AIMAG`, `CONJG` | `DIMAG`†, `DCONJG`† |

`AMAX0` and `AMIN0` take integers and give a `REAL`; `MAX1` and `MIN1`
take `REAL`s and give an `INTEGER`.

## What is left out

Fortran 2003 and 2008 added functions and arguments that f77 does not
have: `ERF`, `GAMMA`, `NORM2`, `FINDLOC` and others, a `KIND` argument
on `SIZE`, `LEN`, `INDEX` and `ICHAR`, and `MAX` and `MIN` of
`CHARACTER`.  f77 takes an unknown function for an external one, so a
program that uses `ERF` is refused when it is linked unless it
supplies one.
