# Data types and constants

## The types

f77 has Fortran's five intrinsic types in the kinds this table gives,
and IBM's two narrow lengths.  Derived types, built from these, are in
chapter 9.

| Type | Also written | Kind | Bytes | Holds |
|---|---|---:|---:|---|
| `INTEGER` | `INTEGER*4` | 4 | 4 | -2147483648 to 2147483647 |
| `INTEGER*2` | | 4 | 2 | -32768 to 32767 |
| `REAL` | `REAL*4` | 4 | 4 | IEEE single: 6 to 9 decimal digits |
| `DOUBLE PRECISION` | `REAL*8` | 8 | 8 | IEEE double: 15 to 17 decimal digits |
| `COMPLEX` | `COMPLEX*8` | 4 | 8 | two `REAL`s, the real part first |
| `DOUBLE COMPLEX` | `COMPLEX*16` | 8 | 16 | two `DOUBLE PRECISION`s |
| `LOGICAL` | `LOGICAL*4` | 4 | 4 | `.TRUE.`, held as 1, or `.FALSE.`, 0 |
| `LOGICAL*1` | | 4 | 1 | the same in a byte |
| `CHARACTER*n` | `CHARACTER(LEN=n)` | 1 | n | n characters |

A kind may be given in parentheses after the type, `REAL(KIND=8)` or
`REAL(8)`, and a length after a star, `REAL*8`, either after the type
or after a name: `REAL A*8, B` makes `A` double precision and `B`
not.  A kind or a length that the table does not give, `INTEGER*8`,
`REAL(16)`, `LOGICAL(2)`, is refused (section 1.4).

A name not given a type by a declaration has the type its first letter
gives it: `I` to `N` `INTEGER`, the rest `REAL`, unless `IMPLICIT`
says otherwise (chapter 5).

## Kinds

A kind is the number the table gives: the type's size in bytes, as
gfortran numbers kinds.  `KIND(X)` gives it, and the selecting
functions find it from a range and a precision:

- `SELECTED_INT_KIND(R)` is 4 for `R` up to 9, and -1 past it: there is
  no integer kind of more than 32 bits.
- `SELECTED_REAL_KIND(P, R)` is 4 for a precision `P` up to 6 and a
  range `R` up to 37, 8 for `P` up to 15 and `R` up to 307, and -1
  past either.

A program written to ask for its kinds, as most Fortran 90 is, gets
the right ones:

```{.fortran .free .run}
program kinds
  implicit none
  integer, parameter :: dp = selected_real_kind(15, 300)
  integer, parameter :: big = selected_int_kind(12)
  real(dp) :: x
  x = 1.0_dp / 3.0_dp
  print *, dp, big, x
  print *, kind(1), kind(1.0), kind(1d0), kind((1.0, 0.0)), &
           kind(.true.), kind('a')
end program kinds
```

```{.output}
           8          -1  0.33333333333333331
           4           4           8           4           4           1
```

`INTEGER*2` and `LOGICAL*1` are widths and not kinds: the kind of
either is 4, and anything computed from one is an `INTEGER` or a
`LOGICAL` (section 1.3).  gfortran gives them kinds 2 and 1.

## Integers

An `INTEGER` is 32 bits in two's complement.  Arithmetic that goes
past its range wraps, without a message: 2147483647 + 1 is
-2147483648.  Division truncates toward zero, `MOD` takes the sign of
its first argument and `MODULO` of its second, and a division by zero
gives -1 for the quotient and the dividend for the remainder, as the
machine defines them (section 1.5).

An `INTEGER*2` is 16 bits.  It takes two bytes in an array, in
`COMMON`, in `EQUIVALENCE` and in an unformatted record, and a value
stored in one, by assignment or by `READ`, keeps its low 16 bits,
sign extended: 40000 is -25536.

## Floating point

`REAL` and `DOUBLE PRECISION` are IEEE 754's binary32 and binary64, and
the arithmetic on them is IEEE's, rounded to nearest, with no other
rounding mode, no extended precision and no fused multiply-add: an
expression gives the same bits on every engine and on any host.

| | `REAL` | `DOUBLE PRECISION` |
|---|---|---|
| `DIGITS` | 24 | 53 |
| `PRECISION` | 6 | 15 |
| `RANGE` | 37 | 307 |
| `HUGE` | 3.40282347E+38 | 1.7976931348623157E+308 |
| `TINY` | 1.17549435E-38 | 2.2250738585072014E-308 |
| `EPSILON` | 1.19209290E-07 | 2.2204460492503131E-16 |
| `MINEXPONENT`, `MAXEXPONENT` | -125, 128 | -1021, 1024 |

Below `TINY` the numbers are subnormal, down to 1.4E-45 and 4.9E-324,
and below those zero.  Past `HUGE` they are infinite, and an invalid
operation gives a NaN; neither stops the program, and both print as
gfortran prints them.

## Complex

A `COMPLEX` is two `REAL`s, the real part and then the imaginary, and
a `DOUBLE COMPLEX` two `DOUBLE PRECISION`s.  A `COMPLEX` operand with
a `DOUBLE PRECISION` one gives a `DOUBLE COMPLEX` result, as gfortran
has it.  Chapter 13 lists the functions that take them.

## Logical

A `LOGICAL` is 4 bytes, 1 for `.TRUE.` and 0 for `.FALSE.`, and a
`LOGICAL*1` a byte holding the same.  A logical value made any other
way, by `EQUIVALENCE` or `TRANSFER`, is true if it is not 0.

## Character

A `CHARACTER*n` item is `n` characters; `CHARACTER` alone is
`CHARACTER*1`, and `n` may be 0 in Fortran 90.  The length is an
integer constant, a constant expression in parentheses, or `(*)` for a
dummy argument, a named constant or a function whose length its caller
gives:

```{.fortran}
      CHARACTER*8 NAME, LINE*132
      CHARACTER*(2*N+1) FIELD          ! N a named constant
      CHARACTER*(*) TEXT               ! a dummy argument
      CHARACTER(LEN=20) :: TITLE       ! Fortran 90
```

A character is a byte, and a character value any bytes, those above
127 too; comparisons of character values compare bytes as unsigned
numbers, in ASCII's order for ASCII, so `.LT.` and `LLT` agree.  The
shorter of two values compared is taken as padded with blanks, so
`'AB' .EQ. 'AB  '`.  A character item may be as long as memory
allows; one longer than 64 KB is static, unless it is in a `RECURSIVE`
procedure (section 2.6).

## Constants

An **integer constant** is digits, and may have a kind after an
underscore: `0`, `42`, `2147483647`, `7_4`.  A larger one is refused,
but `2147483648` is taken after a minus, so that `-2147483648` may be
written.

A **real constant** has a decimal point, an exponent, or both: `1.0`,
`1.`, `.5`, `2E10`, `1.5E-3`.  A **double precision constant** has a
`D` exponent, `1D0`, or a kind of 8, `1.0_8` or `1.0_DP` for a named
constant `DP` of 8.  A decimal constant is the nearest value of its
type to the decimal number, rounded once, as gfortran's are; a
constant past the type's largest value is refused, and one below its
smallest subnormal is zero.

A **complex constant** is two integer or real constants in
parentheses, `(1.0, -2.5)`.  If either is double precision, so is the
constant: `(1.0D0, 0.0)` is a `DOUBLE COMPLEX`.

A **logical constant** is `.TRUE.` or `.FALSE.`, with a kind of 4 if
any: `.TRUE._4`.

A **character constant** is characters between apostrophes or between
quotation marks, the one that encloses it written twice to stand for
itself: `'IT''S'` and `"IT'S"` are the four characters `IT'S`.  A kind
before it, `1_'ABC'`, is refused.

A **Hollerith constant** is `nH` and the `n` characters after it,
blanks and all: `5HHELLO`.  FORTRAN IV's way of writing text, it may
be used in `DATA`, where it fills its item from the left as `A`
editing would, as an actual argument, and in a `FORMAT`.

A **binary, octal or hexadecimal constant** is `B'1010'`, `O'17'` or
`Z'FF'`, and may be used only in `DATA`, where it gives its item its
bits, right-justified, zeros on the left.  MIL-STD-1753 and Fortran 90
allow only an integer item; f77 also takes a real or logical one, as
FORTRAN H did with its `Z` constants, so that `DATA X /Z'3F800000'/`
makes `X` 1.0.  gfortran refuses that.  A constant of more than 64
bits is refused.

A **named constant** is given by `PARAMETER` (chapter 5), and may be
used wherever a constant of its type may, and as a kind.

This program shows a narrow integer's wrap, a `REAL`'s bits, a
`DOUBLE COMPLEX` made from a constant with a `D` part, and a quote in a
constant:

```{.fortran .run}
      PROGRAM CONSTS
      INTEGER*2 H
      REAL R
      INTEGER IR
      DOUBLE COMPLEX Z
      CHARACTER*4 C
      EQUIVALENCE (R, IR)
      H = 32767
      H = H + 1
      R = 0.1
      Z = (1.0D0, 2.0) / 3.0
      C = 'IT''S'
      WRITE (*, 10) H, IR
      WRITE (*, 20) Z, C
   10 FORMAT (' ', I7, 1X, Z8)
   20 FORMAT (' ', 2F10.6, 1X, A)
      END
```

```{.output}
  -32768 3DCCCCCD
   0.333333  0.666667 IT'S
```
