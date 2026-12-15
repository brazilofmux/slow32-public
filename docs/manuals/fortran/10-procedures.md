# Procedures and modules

A program is a main program and the procedures it uses.  FORTRAN 77 has
external procedures, compiled each on its own; Fortran 90 adds
**internal** procedures, inside another unit, and **module**
procedures, whose callers the compiler can hold to their interface
(F77 15, F90 12 and 11.3).

## Subroutines and functions

A **subroutine** is executed by a `CALL` statement; a **function** is
referred to in an expression and has a value.

```{.fortran .free}
subroutine name (dummies)
function name (dummies) result (r)
```

The parentheses may be left out of a `SUBROUTINE` or `CALL` with no
arguments, and not out of a `FUNCTION` or a reference to one: `F()`.
A function's value is what its **result variable** holds when it
returns.  That is the function's name, or the name `RESULT` gives.
Its type is declared in the body or written before `FUNCTION`.

`RETURN` goes back to the caller, as `END` does.  A local variable
keeps its value from one call to the next only with `SAVE` (section
5.9).

These words may stand before `SUBROUTINE` or `FUNCTION`:

- `RECURSIVE`: the procedure may call itself, directly or through
  others.  A recursive function needs `RESULT` to refer to itself.  A
  procedure without the word that calls itself is refused.
- `PURE` and `ELEMENTAL`, Fortran 95's (section 10.7).

## Arguments

The names in a procedure's heading are its **dummy arguments**; what a
reference gives for them are the **actual arguments**, matched in
order.  An argument is passed by its address.  If the actual is a
variable, an element or a section, the procedure can change it; if it
is any other expression, the procedure gets a temporary holding its
value.

An array dummy is of explicit shape, `A(N)`, of assumed size, `A(*)`, or
of assumed shape, `A(:)` (section 8.1).  The actual for the first two
may be an array of any shape, or an element, and the dummy is then the
elements from there on in storage order.  The actual for an
assumed-shape dummy is an array of its rank.

A `CHARACTER` dummy of length `*` takes its length from the actual.
Where two dummies are the same variable, or one is a variable the
procedure also reaches through `COMMON`, a host or a module, neither may
be changed (F77 15.9.3.6, F90 12.5.2.9); f77 relies on that and does not
check it.

**INTENT.**  `INTENT(IN)` says the procedure does not change the dummy,
`INTENT(OUT)` that it sets it, and `INTENT(INOUT)` that it may do both.
f77 refuses to assign to an `INTENT(IN)` dummy, read into it, or pass it
on to a dummy that is `INTENT(OUT)` or `(INOUT)`:

```{.fortran .free .refuse expect="N is INTENT(IN): its procedure cannot change it"}
subroutine count(n)
  integer, intent(in) :: n
  n = n + 1
end subroutine count
```

**OPTIONAL and keywords.**  An `OPTIONAL` dummy may be left out of a
reference, and `PRESENT(X)` says whether it was given.  An absent one
may only be asked about or passed on as an optional argument.  An
actual may name its dummy, `B=2`; after the first that does, all must.
Both need an explicit interface (section 10.6).

```{.fortran .free .run}
program greet
  implicit none
  call box(3)
  call box(3, high=2)
  call box(fill='#', wide=4)
contains
  subroutine box(wide, high, fill)
    integer, intent(in) :: wide
    integer, intent(in), optional :: high
    character(len=1), intent(in), optional :: fill
    character(len=1) :: c
    integer :: h, i
    h = 1
    c = '*'
    if (present(high)) h = high
    if (present(fill)) c = fill
    do i = 1, h
      print *, repeat(c, wide)
    end do
  end subroutine box
end program greet
```

```{.output}
 ***
 ***
 ***
 ####
```

**Procedures as arguments.**  An actual may be the name of an external
or module procedure, or of an intrinsic function.  An external one is
declared `EXTERNAL`, or by an interface body, where it is passed; an
intrinsic one `INTRINSIC`.  f77 also takes an internal procedure, which
is Fortran 2008's.  The dummy may be described by an interface body,
and must be if it has assumed-shape or optional arguments.

```{.fortran .free .run}
module quad
  implicit none
contains
  real function area(f, a, b)
    interface
      function f(x)
        real, intent(in) :: x
        real :: f
      end function f
    end interface
    real, intent(in) :: a, b
    area = (b - a) * (f(a) + 4.0*f((a + b) / 2.0) + f(b)) / 6.0
  end function area
  real function cube(x)
    real, intent(in) :: x
    cube = x**3
  end function cube
end module quad
program simpson
  use quad
  implicit none
  print *, area(cube, 0.0, 2.0)
end program simpson
```

```{.output}
   4.00000000
```

**Alternate returns.**  A `*` among a subroutine's dummies stands for a
statement label, given as `*l` in the `CALL`.  `RETURN n` goes to the
`n`th of them, and to the statement after the `CALL` if there is none
(F77 15.8.3).

## Functions with array and character values

A function with an explicit interface may have an array value: its
result variable is declared with `DIMENSION`, with bounds that may
depend on the arguments, `REAL :: W(SIZE(V))`.  A `CHARACTER` function's
length is a constant, or `*` in an external function, whose callers then
declare the length.

## Statement functions

`F(X) = expression`, after the declarations and before the first
executable statement, defines a function of one line, known in its own
unit (F77 15.4).  Its dummies are scalars.  f77 does not take one used
in an internal procedure of its unit.

## Internal procedures

After the last executable statement of a main program, or of an external
or module procedure, `CONTAINS` introduces internal procedures.  Each
has the names of its **host** by host association: its variables, types,
constants and procedures, and its `IMPLICIT` rules, except those it
declares for itself.  It is known only in its host, and has no internal
procedures of its own.

## Interfaces

A procedure's **interface** is its name, its result and its dummies with
their types.  It is **explicit** where the compiler has seen it:

- for an internal or module procedure, wherever it can be called;
- for an external or dummy procedure with an **interface body**, its
  heading and declarations repeated in an `INTERFACE` block.

A reference through an explicit interface is checked: the number of
arguments, their types, that an array goes to an array dummy and a
scalar to a scalar one, and that what `INTENT(OUT)` or `INTENT(INOUT)`
may change is a variable.

```{.fortran .free .refuse expect="the argument X of HALVE is REAL, not INTEGER"}
program mixed
  implicit none
  print *, halve(7)
contains
  real function halve(x)
    real, intent(in) :: x
    halve = x / 2.0
  end function halve
end program mixed
```

Other references, to an external procedure with no interface body, have
an **implicit** interface.  f77 does not check their arguments, even
when the procedure is in the same file, as FORTRAN 77 programs often
pass one type for another on purpose; gfortran does check them.  An
assumed-shape or `OPTIONAL` dummy and an array-valued result need the
interface explicit, and without one the call is refused if the
procedure is in the same file.

**Generic names.**  A named `INTERFACE` block gives one name to several
procedures, by interface bodies or, in a module, by `MODULE PROCEDURE`.
A reference means the one whose dummies match its actuals in type, kind
and rank.  If two match, the reference is refused.

**Operators and assignment.**  `INTERFACE OPERATOR(+)` makes functions of
one or two `INTENT(IN)` arguments the meaning of `+` for operands of
their types, and `INTERFACE OPERATOR(.NAME.)` makes a new operator.  A
new operator with one operand is done before every other operator, and
one with two after every other.  `INTERFACE ASSIGNMENT(=)` gives
subroutines of two arguments, the variable and the value.

```{.fortran .free .run}
module vectors
  implicit none
  private
  public :: vec, operator(+), operator(.dot.), assignment(=), show
  type vec
    real :: x, y
  end type vec
  interface operator(+)
    module procedure add
  end interface
  interface operator(.dot.)
    module procedure dot
  end interface
  interface assignment(=)
    module procedure both
  end interface
  interface show
    module procedure show_vec, show_int
  end interface
contains
  function add(a, b) result(c)
    type(vec), intent(in) :: a, b
    type(vec) :: c
    c = vec(a%x + b%x, a%y + b%y)
  end function add
  real function dot(a, b)
    type(vec), intent(in) :: a, b
    dot = a%x*b%x + a%y*b%y
  end function dot
  subroutine both(v, r)
    type(vec), intent(out) :: v
    real, intent(in) :: r
    v = vec(r, r)
  end subroutine both
  subroutine show_vec(v)
    type(vec), intent(in) :: v
    print '(a, 2f6.2)', ' vec', v
  end subroutine show_vec
  subroutine show_int(i)
    integer, intent(in) :: i
    print '(a, i4)', ' int', i
  end subroutine show_int
end module vectors
program use_vectors
  use vectors
  implicit none
  type(vec) :: a, b
  a = vec(3.0, 4.0)
  b = 1.0
  call show(a + b)
  call show(7)
  print '(f6.2)', a .dot. b
end program use_vectors
```

```{.output}
 vec  4.00  5.00
 int   7
  7.00
```

## PURE and ELEMENTAL procedures

A `PURE` procedure has no effect but its result and, for a subroutine,
its arguments (F95 12.6), and so may be used in a `FORALL`.  f77 holds
it to these rules:

- a function's dummies are `INTENT(IN)`, and a subroutine's say an
  `INTENT`, pointers and procedures apart;
- it does not assign to a variable of `COMMON`, of its host or of a
  module;
- it has no `STOP`, no `PAUSE`, and no input or output but `READ` and
  `WRITE` on an internal file;
- the procedures it refers to are `PURE`, where they are in the same
  file.

An `ELEMENTAL` procedure is a `PURE` one whose dummies and result are
scalars.  It may be given arrays of one shape, and is then applied to
each element.

```{.fortran .free .run}
program warm
  implicit none
  real :: c(3)
  c = (/ 0.0, 37.0, 100.0 /)
  print '(3f7.1)', fahr(c)
  print '(f7.1)', fahr(-40.0)
contains
  elemental real function fahr(t)
    real, intent(in) :: t
    fahr = 1.8*t + 32.0
  end function fahr
end program warm
```

```{.output}
   32.0   98.6  212.0
  -40.0
```

## ENTRY

`ENTRY name (dummies)` inside an external or module procedure is another
place to enter it, with its own dummies (F77 15.7).  In a function the
entry names and the function's name are one result variable, if they
have the same type.

```{.fortran .run}
      PROGRAM METER
      CALL RESET(100)
      CALL ADD(5)
      CALL ADD(7)
      END
      SUBROUTINE RESET(N)
      INTEGER N, K, TOTAL
      SAVE TOTAL
      TOTAL = N
      RETURN
      ENTRY ADD(K)
      TOTAL = TOTAL + K
      PRINT *, TOTAL
      END
```

```{.output}
         105
         112
```

## Modules

A **module** holds constants, types, variables, interfaces and
procedures for other units to use:

```{.fortran .free}
module name
   declarations
contains
   procedures
end module name
```

`USE name`, first in a unit, makes the module's public names known
there.  `USE name, ONLY: a, b` takes only those listed, and `new => old`,
in either form, gives a name another one locally.  Two modules may have
the same name for different things if the unit does not refer to it;
f77 refuses a reference, and a rename settles it.  Two generics of one
name become one.  A name that came by `USE` cannot be declared again.

A name is `PUBLIC` unless the module says `PRIVATE`: as a statement by
itself, for every name not listed `PUBLIC`; as a statement with a list;
or as an attribute, `INTEGER, PRIVATE :: K`.

A module variable is one variable for the whole program, and keeps its
value throughout, whether or not it says `SAVE`.

```{.fortran .free .run}
module tally
  implicit none
  integer, private :: total = 0
  integer, parameter :: limit = 10
contains
  subroutine add(n)
    integer, intent(in) :: n
    total = min(total + n, limit)
  end subroutine add
  integer function so_far()
    so_far = total
  end function so_far
end module tally
program count
  use tally, only: add, sum_is => so_far, limit
  implicit none
  call add(4)
  print *, sum_is(), limit
  call add(40)
  print *, sum_is()
end program count
```

```{.output}
           4          10
          10
```

A module is compiled before the units that use it: earlier in the same
file, or in a file compiled earlier, which leaves a `.mod` file in the
current directory (chapter 2).

## What f77 does not take

These are refused, each with a message that names it:

- an `ALLOCATABLE` dummy, and a function result that is `ALLOCATABLE`
  or a `POINTER`;
- `NULL()` as an actual argument;
- an array-valued function as a dummy procedure, as an operator, or
  under a generic name that has scalar ones too;
- an operator on arrays whose function is not `ELEMENTAL`;
- a function whose `CHARACTER` length is not a constant, and a module
  function of length `*`;
- `ENTRY` in an array-valued function.
