# Expressions and assignment

An expression is operands and operators, and its value has a type, a
kind and, for an array expression, a shape.  This chapter gives the
intrinsic operators and what assignment does with the value; the
intrinsic functions are in chapter 13, operators that a program defines
for itself in chapter 10, and pointer assignment in chapter 9.

## Arithmetic expressions

The arithmetic operators, from the first done to the last (F77 6.1,
F90 7.2.1):

| Operator | | |
|---|---|---|
| `**` | exponentiation | from the right: `A**B**C` is `A**(B**C)` |
| `*`, `/` | multiplication, division | from the left |
| `+`, `-` | addition, subtraction, and the signs | from the left |

So `-A**2` is `-(A**2)`, and `A/B*C` is `(A/B)*C`.  The standard does
not let two operators stand together; f77 takes a sign right after
another operator, `A*-B` and `2**-1`, as applying to the operand after
it, as gfortran does with a warning.

An operation on two operands of one type gives that type.  On two of
different types, the operand of the lower type is converted to the
higher first:

    INTEGER  <  REAL  <  DOUBLE PRECISION
                COMPLEX  <  DOUBLE COMPLEX

A `COMPLEX` operand with a `DOUBLE PRECISION` one gives a `DOUBLE
COMPLEX` (section 4.4).  An `INTEGER*2` or `LOGICAL*1` operand is a
whole `INTEGER` or `LOGICAL` in an expression, so `KIND(H*H)` of an
`INTEGER*2 H` is 4, where gfortran says 2.

**Integer division** truncates toward zero: `7/2` is 3, `-7/2` is -3,
and `2/3*3` is 0.  `MOD(-7, 2)` is -1, with the sign of the first
argument, and `MODULO(-7, 2)` is 1, with the sign of the second.  An
integer overflow wraps and a division by zero gives -1, without a
message (section 1.5).

**Exponentiation.**  `I**J` of two integers is an integer: `2**10` is
1024; `2**(-1)` is 0, as is any `I**J` with `J` negative and `|I|`
more than 1; `1**J` is 1 and `(-1)**J` is 1 or -1.  `X**I` with an
integer `I` is repeated multiplication, and `X**(-I)` is `1/X**I`, so a
negative `X` has a power here.  `X**Y` with a real `Y` is the C
library's `pow`: a negative `X` gives a NaN, and `0.0**(-1)` an
infinity.  A `COMPLEX` base takes an integer or a complex exponent.
`0**0` and `0.0**0` are 1.

```{.fortran .free .run}
program arith
  implicit none
  integer :: i, j
  real :: x
  i = 7; j = -7
  print *, i/2, j/2, 2/3*3, mod(j, 2), modulo(j, 2)
  print *, 2**10, 2**(-1), (-2)**3, (-1)**(-3)
  x = 2.0
  print *, x**3, x**(-2), -x**2, 2.0**3**2
  print *, (1.0, 2.0)**2
end program arith
```

```{.output}
           3          -3           0          -1           1
        1024           0          -8          -1
   8.00000000      0.250000000      -4.00000000       512.000000
            (-3.00000000,4.00000000)
```

## Relational expressions

A relational expression compares two values and is `LOGICAL`.  Each
operator has FORTRAN 77's spelling and Fortran 90's (F90 7.2.3):

| Operator | Also | Meaning |
|---|---|---|
| `.LT.` | `<` | less than |
| `.LE.` | `<=` | less than or equal |
| `.EQ.` | `==` | equal |
| `.NE.` | `/=` | not equal |
| `.GT.` | `>` | greater than |
| `.GE.` | `>=` | greater than or equal |

Both spellings may be used in either source form.  Numeric values of
different types are converted as for an arithmetic operation and then
compared.  `COMPLEX` values may be compared only for equality.  Two
`LOGICAL` values are compared with `.EQV.` and `.NEQV.`, not `.EQ.`
and `.NE.`, which are refused between them.

Two `CHARACTER` values are compared character by character in ASCII's
order, the shorter taken as padded on the right with blanks: `'AB' ==
'AB  '` is true.  In ASCII the digits come before the upper-case
letters and those before the lower-case, so `'A1' < 'AB'` and `'Z' <
'a'`.  `LLT`, `LLE`, `LGT` and `LGE` compare in ASCII's order on any
processor, and here give the same answers as the operators (chapter
13).

## Logical expressions

The logical operators, from the first done to the last, all after the
relational ones (F90 7.2.4):

| Operator | Value |
|---|---|
| `.NOT.` | true if its operand is false |
| `.AND.` | true if both are true |
| `.OR.` | true if either is true |
| `.EQV.`, `.NEQV.` | true if the two are the same, or are different |

Their operands are `LOGICAL`.  VAX FORTRAN's extensions are not taken:
`.XOR.`, and the logical operators on `INTEGER` operands, which `IAND`,
`IOR`, `IEOR` and `NOT` do bit by bit (chapter 13).

```{.fortran .free .run}
program logic
  implicit none
  logical :: p, q
  p = .true.
  q = 3 > 4
  print *, p .and. q, p .or. q, p .neqv. q, .not. p
  print *, 1 < 2, 3 == 3.0, 'AB' == 'AB  ', 'A1' < 'AB', 'Z' < 'a'
end program logic
```

```{.output}
 F T T F
 T T T T T
```

## Character expressions

`//` joins two `CHARACTER` values: `'ABC' // 'DE'` is `'ABCDE'`.  A
**substring** is part of a character variable, array element or
constant, `NAME(I:J)` the characters from the `I`th to the `J`th,
numbered from 1; `NAME(:J)` begins at the first and `NAME(I:)` ends at
the last.  A substring whose first position is past its last has no
characters, wherever its bounds are (F90 6.1.1): `NAME(3:2)` is `''`.
Otherwise the bounds are within the string.  Bounds that are constants
are checked when the program is compiled; others are not checked when
it runs.  A substring may stand wherever a variable may, on either side
of an assignment.

```{.fortran .run}
      PROGRAM PIECES
      CHARACTER*12 WORD, OUT
      WORD = 'FORTRAN'
      OUT = WORD(1:4) // '-' // WORD(5:)
      OUT(10:) = 'IV'
      WRITE (*, 10) OUT, LEN(OUT), INDEX(OUT, '-'), LEN(WORD(3:2))
   10 FORMAT (1X, A, '|', 3I3)
      END
```

```{.output}
 FORT-RAN IV | 12  5  0
```

## Array expressions

An operator with an array operand is done element by element, and
gives an array of the same shape: `2.0*A + B` for arrays `A` and `B` of
one shape is the array whose elements are `2.0*A(I) + B(I)`.  A scalar
operand goes with every element.  Two array operands must have the same
shape (F90 7.1.5), which is not checked when the program runs.
Chapter 8 has arrays, their sections and the functions on them.

## Evaluation

f77 evaluates an expression as it is written.  It keeps the order its
operators and parentheses give: it does not reassociate `A + B + C`,
nor fuse a multiplication and an addition (section 4.4), so a
floating-point expression gives the same bits on every engine.  Both
operands of `.AND.` and `.OR.` are evaluated, and a function named in
an expression is called, though the standard lets a processor skip
what does not change the value (F90 7.1.7).  A program should not
depend on either: a function that changes its arguments, its `COMMON`
or a module's variables should not be named where its call or its
order would change a statement's value.

An integer constant expression is worked out when the program is
compiled as the machine would work it out when it runs: `2**31` and
`HUGE(1) + 1` are -2147483648.  gfortran refuses them.

## Assignment

`v = e` assigns the value of `e` to `v`, a variable, an array element,
a substring, an array or an array section (F77 10, F90 7.5.1).  An
arithmetic `e` is converted to `v`'s type:

| To | From | |
|---|---|---|
| `INTEGER` | `REAL`, `DOUBLE PRECISION` | truncated toward zero: `I = -2.7` gives -2 |
| `INTEGER` | `COMPLEX` | its real part, truncated |
| `INTEGER*2` | `INTEGER` | its low 16 bits: 70000 gives 4464 |
| `REAL` | `DOUBLE PRECISION` | rounded to the nearest `REAL` |
| `REAL`, `DOUBLE PRECISION` | `COMPLEX` | its real part |
| `COMPLEX` | a real or integer value | with an imaginary part of zero |

A real value past the range of `INTEGER` gives `HUGE(1)` or
`-HUGE(1)-1`, whichever is nearer, and a NaN gives 0: that is what the
machine's conversion does (docs/SPEC.md), and gfortran on an AArch64
host gives the same.  The standard leaves both undefined.

A `LOGICAL` `v` takes a `LOGICAL` `e`, and a numeric `v` a numeric
`e`: a `LOGICAL` value for a numeric variable, or the reverse, is
refused, though gfortran converts a `LOGICAL` to an `INTEGER` with a
warning.  A `CHARACTER` `v` takes a `CHARACTER` `e`, padded with
blanks on the right if shorter and cut on the right if longer.  `e`
may overlap `v` (F90 7.5.1.5): `S(2:4) = S(1:3)` of `'ABCD'` gives
`'AABC'`, the value of `e` being taken whole first.

```{.fortran .free .run}
program assign
  implicit none
  integer :: i
  integer*2 :: h
  real :: x
  character(len=4) :: s
  x = -2.7; i = x
  print *, i, nint(x)
  i = 70000; h = i
  print *, h
  x = 3.0e9; i = x
  print *, i
  s = 'ABCD'
  s(2:4) = s(1:3)
  print *, s
end program assign
```

```{.output}
          -2          -3
   4464
  2147483647
 AABC
```

A character value cannot be assigned to a numeric variable, nor a
numeric value to a `CHARACTER` one: under FORTRAN 77 text in a numeric
variable is read with `A` editing or given by `DATA`.

```{.fortran .refuse expect="CHARACTER value where a numeric one is needed"}
      PROGRAM HOLLER
      INTEGER WORD
      WORD = 'ABCD'
      END
```

An array assignment's `e` has `v`'s shape or is a scalar, which goes
to every element; `e` is evaluated whole before any element of `v`
changes, so `A(2:N) = A(1:N-1)` shifts `A` (chapter 8).
