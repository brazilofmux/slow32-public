# Specification statements

The specification statements give names their types, shapes, storage
and initial values.  They come after a program unit's header and its
`USE` statements and before its first executable statement (section
3.7).  They compile to no instructions, except where a size or a
length is worked out when the program runs.

## Type declarations

A type statement gives the names in its list a type, and may give each
its dimensions, its length and an initial value.  FORTRAN 77's form
names the type and then the list (F77 8.4):

```{.fortran}
      INTEGER I, J, K(10)
      REAL*8 X, Y(3,3)
      DOUBLE PRECISION D
      COMPLEX Z, W*16
      LOGICAL*1 FLAGS(80)
      CHARACTER*8 NAME, LINES(60)*132
```

Fortran 90's puts attributes after the type and `::` before the list,
and lets each name have an initial value after `=` (F90 5.1):

```{.fortran .free}
      integer, parameter :: n = 3
      real, dimension(n) :: a = 0.0, b
      integer :: k(2,2) = reshape((/ 1, 2, 3, 4 /), (/ 2, 2 /))
      character(len=20), save :: title = 'NONE'
```

FORTRAN IV's initial values, a value list between slashes after a
name, are taken too, as `DATA` would give them (section 5.11):

```{.fortran}
      REAL X/1.0/, Y(3)/3*2.0/
      INTEGER*4 N/100/
```

A name may be given a type once in a unit.  A type statement may name
a function, to give its result that type (chapter 10), and a dummy
argument, whose type it then is.

## Attributes

An attribute in a type statement, or a statement of the attribute's
own name that lists the names, gives a name a property beside its type
(F90 5.1.2, 5.2).  These are the attributes f77 takes:

| Attribute | Its own statement | What it says | Where |
|---|---|---|---|
| `PARAMETER` | `PARAMETER (N = 3)` | a named constant | 5.6 |
| `DIMENSION(...)` | `DIMENSION A(10)` | an array's shape | 5.4 |
| `SAVE` | `SAVE A, /BLK/` | kept from one call to the next | 5.9 |
| `EXTERNAL` | `EXTERNAL F` | a procedure outside the program | 5.10 |
| `INTRINSIC` | `INTRINSIC SIN` | an intrinsic function | 5.10 |
| `ALLOCATABLE` | `ALLOCATABLE A(:)` | allocated when the program says | chapter 8 |
| `POINTER` | `POINTER P` | a pointer | chapter 9 |
| `TARGET` | `TARGET T` | something a pointer may point to | chapter 9 |
| `INTENT(IN)`, `(OUT)`, `(INOUT)` | `INTENT(IN) A` | how a dummy argument is used | chapter 10 |
| `OPTIONAL` | `OPTIONAL A` | a dummy argument that may be left out | chapter 10 |
| `PUBLIC`, `PRIVATE` | `PRIVATE X` | seen outside its module or not | chapter 10 |

The attribute statements may have `::` after the keyword or not.  This
program gives its names their attributes both ways:

```{.fortran .free .run}
program attrs
  implicit none
  real, target :: t(2) = (/ 1.0, 2.0 /)
  real, pointer :: p(:)
  real :: z
  dimension z(2)
  integer :: w
  allocatable :: w(:)
  p => t
  allocate (w(3))
  w = 4
  z = 3.0
  print *, p, size(w)
  call twice(1.5, z(1))
  print *, z
contains
  subroutine twice(a, b)
    real :: a, b
    intent(in) :: a
    intent(out) :: b
    b = 2.0 * a
  end subroutine twice
end program attrs
```

```{.output}
   1.00000000       2.00000000               3
   3.00000000       3.00000000
```

## IMPLICIT

A name that no type statement gives a type has the type its first
letter gives it: `I` to `N` `INTEGER` and the rest `REAL`.  `IMPLICIT`
gives a letter, or a range of letters, another type (F77 8.5):

```{.fortran}
      IMPLICIT DOUBLE PRECISION (A-H, O-Z)
      IMPLICIT INTEGER*2 (I-K), CHARACTER*8 (C), LOGICAL (L)
```

A letter may be given a type once in a unit.  `IMPLICIT NONE`, from
MIL-STD-1753 and Fortran 90, gives no letter a type, so that every
name must be given one; a name used without one is refused:

```{.fortran .refuse expect="X is not declared (IMPLICIT NONE)"}
      PROGRAM STRICT
      IMPLICIT NONE
      INTEGER I
      I = 1
      X = 2.0
      END
```

`IMPLICIT NONE` is the only `IMPLICIT` statement of a unit that has
it.  `IMPLICIT` statements come before every other specification but
`PARAMETER` (section 3.7), and one after a type statement is refused.
An internal or module procedure has its host's implicit typing,
`IMPLICIT NONE` included, unless it says otherwise itself.

## Arrays and DIMENSION

An array has up to seven dimensions, each given as a lower and an
upper bound, `L:U`, or as an upper bound alone, the lower then being
1 (F77 5.1, F90 5.1.2.4).  The bounds may be negative, and a dimension
whose upper bound is below its lower has no elements.  The dimensions
are given in a type statement, in `DIMENSION`, in `COMMON` or by the
`DIMENSION` attribute, once:

```{.fortran}
      DIMENSION A(100), GRID(-5:5, 0:10)
      REAL B(3,3,3)
      COMMON /TABLE/ T(1000)
```

An array is held in column order: the first subscript varies fastest.
`A(I,J)` of an `A(M,N)` is element `I + M*(J-1)` from the start.  A
subscript outside an array's bounds is not checked when the program
runs (section 1.5).

A dummy argument's bounds may be integer expressions of the
subprogram's other dummy arguments, its `COMMON` and its host's
variables: an **adjustable array**, its shape fixed at each call.  Its
last upper bound may be `*`, an **assumed-size array**, which takes
whatever size the actual argument has.  An array that is not a dummy
argument may have such bounds too, in a subprogram: an **automatic
array**, made at each call with the bounds that the call gives and gone
at its return.  Fortran 90's **assumed-shape** dummies, `A(:,:)`, take
the shape of the actual argument; chapter 10 says how they are passed.
An **allocatable** array or a pointer has its shape deferred, `(:)`,
until the program gives it one (chapters 8 and 9).

```{.fortran .run}
      PROGRAM ADJ
      REAL X(3,2)
      DATA X /1.0, 2.0, 3.0, 4.0, 5.0, 6.0/
      CALL SCALE(X, 3, 2, 10.0)
      PRINT *, X(3,2)
      END
      SUBROUTINE SCALE(A, LDA, N, S)
      INTEGER LDA, N
      REAL A(LDA, *), S, WORK(LDA)
      DO 20 J = 1, N
         DO 10 I = 1, LDA
            WORK(I) = A(I,J)
            A(I,J) = WORK(I) * S
   10    CONTINUE
   20 CONTINUE
      END
```

```{.output}
   60.0000000
```

A local array of more than 64 KB is static rather than on the stack,
unless its unit is `RECURSIVE`, and so are a main program's arrays
(section 2.6).  An automatic array is on the heap.

## Character lengths

A `CHARACTER` item's length is given after `*` or by `LEN=`, for the
type or for one name:

```{.fortran .free}
      character*8 name, line*132
      character(len=20) :: title
      character(20) :: other
      character(len=*), parameter :: banner = 'RESULTS'
```

The length is one of three things:

- An integer constant expression, which may be 0.
- `*`, for a dummy argument, which takes its length from the actual
  argument; for a named constant, which takes it from its value; and
  for a function, which takes it from the caller's declaration of it.
- In a subprogram, an integer expression of its dummy arguments,
  `COMMON`, host or module variables, or `LEN` of an assumed-length
  dummy: an **automatic** length, worked out at each call, with a
  negative value giving a length of 0.  A dummy argument may be given
  one too, and is then that long whatever the actual argument is.

```{.fortran .free .run}
program autolen
  implicit none
  call pad('abc', 6)
  call pad('xy', 3)
contains
  subroutine pad(s, n)
    character(len=*), intent(in) :: s
    integer, intent(in) :: n
    character(len=n) :: t
    character(len=len(s) + 2) :: u
    t = s
    u = '[' // s // ']'
    print '(A, "|", A, "|", I3)', t, u, len(t)
  end subroutine pad
end program autolen
```

```{.output}
abc   |[abc]|  6
xy |[xy]|  3
```

A variable of automatic length may not be `SAVE`d, initialized, in
`COMMON` or in an `EQUIVALENCE`, and a main program or a module may
not have one.  An `ALLOCATABLE` or `POINTER` `CHARACTER` has a
constant length.  A function whose result has an automatic length is
not supported:

```{.fortran .free .refuse expect="a function result whose length is not a constant is not supported"}
function rep(c, n)
  character, intent(in) :: c
  integer, intent(in) :: n
  character(len=n) :: rep
  rep = repeat(c, n)
end function rep
```

## PARAMETER

`PARAMETER` gives a name to a constant, the name's type being what a
type statement before it or its first letter gives (F77 8.6, F90
5.2.9):

```{.fortran}
      PARAMETER (N = 100, M = 2*N + 1)
      PARAMETER (PI = 3.14159265, TWOPI = 2.0*PI)
      CHARACTER*(*) TITLE
      PARAMETER (TITLE = 'RESULTS')
```

The value is a constant expression, converted to the name's type.  It
may use constants, named constants already given, the arithmetic,
logical, relational and concatenation operators, a substring of a
constant, an array constructor for a named constant array, and these
intrinsic functions (chapter 13):

- of numbers: `ABS`, `MOD`, `MAX`, `MIN`, `INT`, `NINT`, `REAL`,
  `DBLE`, `CMPLX`, `DCMPLX`, `CEILING`, `FLOOR` and `SQRT`, and of
  integers `MODULO`, `SIGN`, `DIM` and the bit functions;
- of characters: `ICHAR`, `IACHAR`, `CHAR`, `ACHAR`, `INDEX`, `SCAN`,
  `VERIFY`, `LEN_TRIM`, `TRIM`, `ADJUSTL`, `ADJUSTR`, `REPEAT`, `LGE`,
  `LGT`, `LLE` and `LLT`;
- `KIND`, `SELECTED_INT_KIND`, `SELECTED_REAL_KIND`, `HUGE`, `TINY`,
  `EPSILON`, `DIGITS`, `PRECISION`, `RANGE`, `RADIX`, `MINEXPONENT`,
  `MAXEXPONENT` and `BIT_SIZE`;
- `LEN`, of a constant or of a variable of constant length, and
  `SIZE`, `LBOUND` and `UBOUND` of an array of constant shape;
- `RESHAPE`, for an array's value.

An exponent in a constant expression is an integer, as FORTRAN 77 and
Fortran 95 have it.  Another function is refused by name: most are
ones Fortran 2003 allowed here, such as `EXP`, and `TRANSFER` and
`SHAPE` are not supported.  The same functions may be in an array's
bounds, a `CHARACTER` length and a `CASE` value.

```{.fortran .run}
      PROGRAM CONSTS
      PARAMETER (N = 100, M = 2*N + 1, X = N / 8)
      CHARACTER*(*) TITLE, FULL
      PARAMETER (TITLE = 'RESULTS', FULL = TITLE // ' OF ' // 'RUN')
      DOUBLE PRECISION D
      PARAMETER (D = 1.0D0 / 3.0D0, K = MAX(N, M) / 2)
      PRINT *, N, M, X, LEN(FULL), FULL
      PRINT *, D, K
      END
```

```{.output}
         100         201   12.0000000              14 RESULTS OF RUN
  0.33333333333333331              100
```

A named constant is not a variable: assigning to one, or giving it a
value by `DATA`, is refused.

## COMMON

`COMMON` puts variables and arrays in a block of storage that every
program unit naming the block shares (F77 8.3, F90 5.5.2).  A block
has a name between slashes, or none, which is blank `COMMON`:

```{.fortran}
      COMMON /COEF/ A, B, C(10)
      COMMON X, Y               ! blank COMMON
      COMMON /COEF/ D           ! continues /COEF/ after C
```

Each unit may lay out a block differently: what the block holds is its
bytes, and a unit's names for them are its own.  The block is as long
as the longest unit makes it.  The linker sees a block as `f77c_` and
the block's name in upper case, `f77c_COEF`, and blank `COMMON` as
`f77c_`, so a block's name is never a procedure's.

The members are laid out in their order, each right after the one
before, with no padding, as FORTRAN H lays them out.  A `DOUBLE
PRECISION` member after an odd number of 4-byte ones is therefore not
on an 8-byte boundary; SLOW-32 loads and stores it there all the same.
gfortran pads such a block, so a program that looks at the bytes, by
`EQUIVALENCE` or by laying out a block differently in two units, may
see them otherwise (appendix B).  `CHARACTER` and numeric members may
share a block, as Fortran 90 and gfortran allow.

A named block may be given initial values by `DATA` in a `BLOCK DATA`
unit (section 5.12), or, as FORTRAN H and gfortran allow, in any unit.
A member may be named in `COMMON` once in a unit, and may not be a
dummy argument, a function result or an automatic or allocatable
object.

## EQUIVALENCE

`EQUIVALENCE` makes names share storage: each parenthesized list names
items that begin at the same byte (F77 8.2, F90 5.5.1).

```{.fortran}
      DIMENSION A(4), B(2)
      EQUIVALENCE (A(3), B(1)), (X, I)
```

Items of any types may be made equivalent, as FORTRAN H allows, and the
bytes are simply shared: an `INTEGER` equivalent to a `REAL` sees the
`REAL`'s bits (section 4.8 has an example).  An `EQUIVALENCE` may
lengthen a `COMMON` block at its end but not before its start, and two
lists that place one item at two places are refused:

```{.fortran .refuse expect="EQUIVALENCE extends a COMMON block backwards"}
      PROGRAM BACK
      COMMON /C/ A(2)
      DIMENSION B(4)
      EQUIVALENCE (A(1), B(2))
      END
```

## SAVE

A subprogram's variables are on its stack frame, and their values are
gone when it returns (F77 8.9).  `SAVE` keeps them from one call to
the next: with a list of names and of named blocks, `/NAME/`, the
variables and blocks listed, and alone, every variable of the unit.
A variable given an initial value, by `DATA` or in its type statement,
is saved without saying so (F90 5.1.2.5).  A main program's variables
and `COMMON` blocks keep their values in any case, and so do a
module's, which f77 keeps in static storage.

```{.fortran .run}
      PROGRAM CALLS
      CALL COUNT
      CALL COUNT
      CALL COUNT
      END
      SUBROUTINE COUNT
      INTEGER N
      SAVE N
      DATA N /0/
      N = N + 1
      PRINT *, N
      END
```

```{.output}
           1
           2
           3
```

A dummy argument, a member of a block (save the block instead), and an
automatic object may not be saved.

## EXTERNAL and INTRINSIC

`EXTERNAL` names a procedure, so that the name may be passed as an
actual argument; `INTRINSIC` names an intrinsic function for the same
purpose (F77 8.7, 8.8):

```{.fortran}
      EXTERNAL FCN
      INTRINSIC SIN, DSQRT
      CALL INTEG(FCN, 0.0, 1.0, R1)
      CALL INTEG(SIN, 0.0, 1.0, R2)
```

`EXTERNAL` also lets a program's own procedure have the name of an
intrinsic function, which it then replaces in that unit.  Chapter 10
says which intrinsic functions may be passed.

## DATA

`DATA` gives variables, array elements, arrays and substrings their
values before the program starts (F77 9, F90 5.2.10):

```{.fortran}
      DATA A, B, C /1.0, 2.0, 3.0/
      DATA TABLE /100*0.0/
      DATA (V(I), I = 1, 10, 2) /5*1.0/, NAME /'NONE'/
```

`r*c` repeats the constant `c` `r` times.  An implied `DO`, as above,
names some of an array's elements, with integer constants or named
constants for its bounds; implied `DO`s may be nested.  The values
must be exactly as many as the items, and each must suit its item:

- a numeric constant for a numeric item, converted to its type;
- a character constant for a `CHARACTER` item, padded with blanks or
  cut on the right;
- a logical constant for a `LOGICAL` item;
- a Hollerith constant, for an item of any type, or a binary, octal or
  hexadecimal one for an `INTEGER`, `REAL` or `LOGICAL` item (section
  4.8).

An item may be given a value once, whether by two `DATA` statements or
through an `EQUIVALENCE`; gfortran keeps the first value it is given,
and f77 refuses the second.  A dummy argument, a function result, a
named constant and an automatic or allocatable object may not be given
one.  FORTRAN 77 also keeps `DATA` from blank `COMMON`; f77 and
gfortran take it.

A `DATA` statement may stand among the specifications or among the
executable statements (section 3.7); either way its values are there
when the program starts.  Variables neither given a value nor
assigned one hold what their storage held: zero for static storage, and
whatever was left on the stack for a subprogram's other locals.

## BLOCK DATA

A **block data** unit gives initial values to named `COMMON` (F77 16,
F90 11.4).  It holds only specifications and `DATA`:

```{.fortran .run}
      PROGRAM PHYS
      COMMON /CONST/ C, G
      PRINT *, C, G
      END
      BLOCK DATA INIT
      COMMON /CONST/ C, G
      DATA C, G /2.9979E8, 9.80665/
      END
```

```{.output}
   299790016.       9.80665016
```

A program may have one unnamed block data unit and any number of named
ones.  A block data unit compiled in a source of its own must still be
linked with the program: nothing calls it, so name its object on the
link line, as `s32f77` and `compile.sh` do with every source they are
given.
