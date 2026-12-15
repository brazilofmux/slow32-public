# Derived types and pointers

Fortran 90 lets a program define types of its own, made of components
of other types, and gives any variable the `POINTER` attribute, so that
it can name other variables, or storage of its own, as the program runs
(F90 4.4, 5.1.2.7, 7.5.2).  Defined operators and assignment for a type
are in chapter 10, and the I/O of a structure in chapter 11.

## Type definitions

A **derived type** is defined by a `TYPE` block, which lists its
components:

```{.fortran .free}
type point
   real :: x, y
end type point
type circle
   type(point) :: centre
   real :: r = 1.0
   character(len=8) :: name = 'unnamed'
end type circle
```

A component is declared as a variable is, with a type, which may be a
derived type defined before, and the attributes `DIMENSION`, `POINTER`
and `ALLOCATABLE`.  An array component that is not a `POINTER` or
`ALLOCATABLE` has bounds that are constants.  A component may have an
initial value, as `R` and `NAME` have here (Fortran 95, 4.4.1), and a
`POINTER` component may be given `=> NULL()`; every structure of the
type then starts with those values.  An `ALLOCATABLE` component is
Fortran 2003's, and f77 takes it (section 9.5).

A variable of the type is declared with `TYPE(name)`: `TYPE(CIRCLE) ::
C, RING(10)`.  It is a **structure**, and its components are reached
with `%`: `C%R`, `C%CENTRE%X`, `RING(3)%NAME(1:2)`.  `RING%R` is the
array of the ten radii, and may be used as any array may.

A type defined in a module is the same type wherever the module is
used.  Two definitions of a type of the same name in two program units
are two types, unless both say `SEQUENCE` and have the same components
(F90 4.4.2).  f77 does not compare the types of a call's arguments with
the procedure's dummies (chapter 10), so the difference is not seen
there.

**SEQUENCE.**  A `SEQUENCE` statement first in the definition says the
components are stored in the order written.  A structure in `COMMON`
or `EQUIVALENCE` must be of such a type (F90 5.5.1, 5.5.2).

```{.fortran .free .refuse expect="needs SEQUENCE to be in COMMON"}
program shared
  type pair
    integer :: i, j
  end type pair
  type(pair) :: p
  common /blk/ p
end program shared
```

**PRIVATE.**  In a module, a `PRIVATE` statement in the definition, after
`SEQUENCE` if any, makes the components private: outside the module the
type may be used, but its components cannot be named, nor a structure
constructor of it written.  The type itself may be made private to the
module with `TYPE, PRIVATE :: name` (chapter 10).

```{.fortran .free .refuse expect="the components of STACK are PRIVATE to the module STACKS"}
module stacks
  type stack
    private
    integer :: top = 0
    integer :: item(100)
  end type stack
end module stacks
program peek
  use stacks
  type(stack) :: s
  print *, s%top
end program peek
```

## Structure constructors and assignment

A **structure constructor**, the type's name with a value for each
component in order, is a value of the type: `POINT(1.0, 2.0)`.  Each
value is converted to its component's type as in an assignment; a
value is needed for every component, those with initial values
included.

Assignment of one structure to another copies every component.  An
`ALLOCATABLE` component gets storage of its own, a copy of the value's;
a `POINTER` component is pointer-assigned, so the two structures point
at the same target.  `==` and the other operators are not defined for
structures, unless the program defines them (chapter 10).

```{.fortran .free .run}
module shapes
  implicit none
  type point
    real :: x, y
  end type point
  type circle
    type(point) :: centre
    real :: r = 1.0
    character(len=8) :: name = 'unnamed'
  end type circle
end module shapes
program draw
  use shapes
  implicit none
  type(point) :: p, q, pts(3)
  type(circle) :: c
  integer :: i
  p = point(1.0, 2.0)
  q = p
  q%x = 5.0
  print *, p, q
  print *, c%r, c%name
  c = circle(point(0.0, 0.0), 2.5, 'disk')
  print *, c
  pts = (/ (point(real(i), real(-i)), i = 1, 3) /)
  print *, pts%x, sum(pts%y)
end program draw
```

```{.output}
   1.00000000       2.00000000       5.00000000       2.00000000
   1.00000000     unnamed
   0.00000000       0.00000000       2.50000000     disk
   1.00000000       2.00000000       3.00000000      -6.00000000
```

## Pointers

A variable with the `POINTER` attribute, `REAL, POINTER :: P` or
`REAL, POINTER :: V(:)`, does not have storage of its own until it is
given some.  It is **associated** with a target, which it then stands
for wherever it is used, or **disassociated**, or **undefined**, as it
is when the program starts.

- **Pointer assignment**, `P => T`, associates `P` with the target `T`:
  a variable with the `TARGET` attribute, a section of one, or another
  pointer, whose target `P` then shares.  An array pointer's target has
  its rank; a section with a vector subscript cannot be a target.  The
  bounds of `V => A(2:5:2)` are 1 and 2.
- `ALLOCATE (P)` or `ALLOCATE (V(n))` makes new storage, and associates
  the pointer with it.
- `NULLIFY (P)`, or `P => NULL()`, disassociates it.
- `DEALLOCATE (P)` frees the storage `ALLOCATE` made, and disassociates
  `P`.

An ordinary assignment `P = E` assigns to the target.  `ASSOCIATED(P)`
says whether `P` is associated, and `ASSOCIATED(P, T)` whether it is
associated with `T`.  The result is undefined for an undefined pointer,
so a pointer is best given `=> NULL()` where it is declared, or
nullified, before `ASSOCIATED` asks about it.

```{.fortran .free .run}
program aim
  implicit none
  real, target :: arr(5)
  real, pointer :: pa(:), ps
  integer, target :: grid(3, 4)
  integer, pointer :: m(:, :)
  integer :: i
  arr = (/ 1., 2., 3., 4., 5. /)
  pa => arr(2:5:2)
  ps => arr(3)
  pa = 0.0
  ps = 9.0
  print '(5f5.1)', arr
  print *, associated(pa, arr(2:5:2)), size(pa), lbound(pa)
  grid = reshape((/ (i, i = 1, 12) /), (/ 3, 4 /))
  m => grid(2:3, ::2)
  print *, shape(m), m
  allocate (m(0:1, 2))
  m = 7
  print *, lbound(m), ubound(m), sum(m)
  deallocate (m)
  print *, associated(m)
end program aim
```

```{.output}
  1.0  0.0  9.0  0.0  5.0
 T           2           1
           2           2           2           3           8           9
           0           1           1           2          28
 F
```

A target a pointer still points at may cease to exist, when it is a
local of a procedure that returns, or storage another pointer
deallocates; the pointer is then undefined, and using it reads or
writes whatever is there.  Neither is checked.

`DEALLOCATE` of a pointer whose target `ALLOCATE` did not make, a
`TARGET` variable or a section, is an error (F90 6.3.3.2).  With
`STAT=` the variable is set to 2 and the pointer left as it was;
without it the program stops with a message and exit status 2.
gfortran's program aborts in either case.

```{.fortran .free .run status="2"}
program astray
  integer, target :: t(4)
  integer, pointer :: p(:)
  p => t
  print *, 'before'
  deallocate (p)
  print *, 'after'
end program astray
```

```{.output}
 before
```

f77 does not take a `POINTER` as a `DO` variable, nor a function's
result that is a `POINTER` (section 9.5).

## Linked structures

A component may point to a structure of its own type, which makes
lists and trees:

```{.fortran .free .run}
program chain
  implicit none
  type node
    integer :: val
    type(node), pointer :: next => null()
  end type node
  type(node), pointer :: head, cur
  integer :: i
  nullify (head)
  do i = 1, 3
    allocate (cur)
    cur%val = i
    cur%next => head
    head => cur
  end do
  cur => head
  do while (associated(cur))
    write (*, '(i3)', advance='no') cur%val
    cur => cur%next
  end do
  print *
  do while (associated(head))
    cur => head%next
    deallocate (head)
    head => cur
  end do
end program chain
```

```{.output}
  3  2  1
```

`ALLOCATE (CUR)` gives the new node its initial values, here `NEXT`
disassociated.

## What f77 does not take

These parts of Fortran 90 and 95 for types and pointers are refused,
each with a message that names it:

- a `POINTER` or `ALLOCATABLE` function result (the first is Fortran
  90's, the second the Fortran 95 TR's);
- a structure constructor of a type with `ALLOCATABLE` components, an
  array assignment of such structures, and an `ALLOCATABLE` component
  whose type has them in turn;
- a pointer to an `ALLOCATABLE` component;
- a `POINTER` component of an array of structures (`A%P` with `A` an
  array), and a component of an array of structures whose size does not
  divide the structure's size, a `CHARACTER*3` beside an `INTEGER`;
- `TRANSFER` to a structure.

f77 takes `ALLOCATABLE` components, which Fortran 95 does not have and
the TR that followed it, and Fortran 2003, added.
