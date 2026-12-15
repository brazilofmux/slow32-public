# Arrays

An array is a set of elements of one type, kind and length, arranged
in a rectangle of one to seven dimensions.  FORTRAN 77 has arrays and
their elements; Fortran 90 adds sections, operations on whole arrays,
constructors, arrays whose size is settled when the program runs, and
`WHERE`; Fortran 95 adds `FORALL` (F90 5.1.2.4, 6.2, 7.5.3; F95
7.5.4).  The declaration of an array is in chapter 5, an array argument
in chapter 10, a pointer to an array in chapter 9, and the intrinsic
functions on arrays in chapter 13.

## Bounds, shape and order

Each dimension of an array has a lower bound and an upper bound,
`DIMENSION X(-2:2)` or `X(5)`, whose lower bound is 1.  The number of
dimensions is the array's **rank**, and the list of its extents its
**shape**: `REAL A(3, 4)` has rank 2 and shape (3, 4), and 12
elements.  An extent may be zero, when the upper bound is less than the
lower, and the array then has no elements.

The elements are stored in **column order**, the first subscript
changing fastest: `A(1,1)`, `A(2,1)`, `A(3,1)`, `A(1,2)`, ...  That
is the order in which a whole array is read and written, given by
`DATA` and `RESHAPE`, and associated with another array by
`EQUIVALENCE` or argument association.

An array is one of these, by how its bounds are given (F90 5.1.2.4):

| | | |
|---|---|---|
| explicit shape | `REAL A(3, 4)`, `REAL A(N)` | bounds given; in a subprogram they may be expressions in its arguments and `COMMON` (an **adjustable** dummy array, or an **automatic** local one) |
| assumed size | `REAL A(*)`, `REAL A(N, *)` | a dummy argument whose last upper bound is the actual's; not to be used whole |
| assumed shape | `REAL A(:)`, `REAL A(:, :)` | a dummy argument taking its shape from the actual; needs an explicit interface (chapter 10) |
| deferred shape | `REAL, ALLOCATABLE :: A(:)`, `REAL, POINTER :: P(:)` | bounds given by `ALLOCATE`, or by pointer assignment |

`SIZE`, `SHAPE`, `LBOUND` and `UBOUND` give an array's size, shape and
bounds as the program runs.

## Elements

An element is the array's name with a subscript for each dimension,
each an `INTEGER` expression: `A(I, J+1)`.  A subscript outside its
bounds is not checked, when the program is compiled or when it runs; an
element outside its array reads or writes whatever is there.  Fortran
66 programs that declare a dummy array `X(1)` and use `X(5)` work as
they did, as the dummy is the actual's storage.

## Sections

A **section** of an array is an array itself, made of some of its
elements (F90 6.2.2.3).  In place of a subscript, a dimension may have

- a **triplet** `l:u:s`, the subscripts from `l` to `u` in steps of
  `s`.  `l` left out is the lower bound, `u` left out the upper, and
  `s` left out 1; `A(:, J)` is column `J`.  A negative `s` goes
  downwards, and `A(5:1:-2)` is `A(5)`, `A(3)`, `A(1)`.  A triplet that
  selects nothing, `A(3:2)`, makes a section of size zero.
- a **vector subscript**, an `INTEGER` array of rank 1 whose values are
  the subscripts: `V((/ 2, 2, 4 /))` is `V(2)`, `V(2)`, `V(4)`.  A
  section with a vector subscript that repeats a value may not be
  assigned to, which is not checked.

A subscript that is a scalar takes that dimension away, so `A(2, :)` of
an array of rank 2 has rank 1.  A section's lower bounds are 1.

```{.fortran .free .run}
program parts
  implicit none
  integer :: a(3, 4), i, j, v(5)
  do j = 1, 4
    do i = 1, 3
      a(i, j) = 10*i + j
    end do
  end do
  print *, a(2, :)
  print *, a(:, 3)
  print *, a(1:3:2, 2:4:2)
  print *, shape(a(2:3, :)), size(a), size(a, 2)
  v = (/ (i*i, i = 1, 5) /)
  print *, v(5:1:-2), v((/ 2, 2, 4 /))
  v((/ 5, 1 /)) = 0
  print *, v
end program parts
```

```{.output}
          21          22          23          24
          13          23          33
          12          32          14          34
           2           4          12           4
          25           9           1           4           4          16
           0           4           9          16           0
```

A section passed to a dummy array of explicit shape or assumed size is
copied into a temporary, and back again when the procedure returns, so
the dummy sees contiguous elements; one passed to an assumed-shape
dummy is not copied.

## Array expressions and assignment

The intrinsic operators, and the elemental intrinsic functions such as
`SQRT` and `MOD`, apply to arrays element by element (section 6.5).  The
operands of an operation must have the same shape, or be scalars, which
go with every element; f77 checks shapes it knows when it compiles,
and not when the program runs.

`V = E` assigns each element of `E` to the element of `V` in the same
place, or a scalar `E` to every element.  `E` is evaluated whole before
`V` changes, so `A(2:N) = A(1:N-1)` shifts `A` along by one.

```{.fortran .free .refuse expect="the shapes in an array expression do not conform"}
program misfit
  integer :: a(3), b(4)
  b = 1
  a = b
end program misfit
```

## Array constructors

An array constructor `(/ ... /)` is an array of rank 1 made from a list
of values (F90 4.5).  Each value is a scalar, an array, whose elements
are taken in column order, or an **implied DO**, `(items, I = m1, m2
[, m3])`, which gives its items once for each value of `I`.  The
values are all of one type and kind, and `CHARACTER` values all of one
length.  A constructor may be used anywhere an array expression may;
`RESHAPE` gives it another shape.

```{.fortran .free .run}
program build
  implicit none
  integer :: v(6), i, m(2, 3)
  character(len=4) :: names(3)
  v = (/ (/ 1, 2 /), (i, i = 3, 4), 5, 6 /)
  print *, v
  m = reshape((/ (10*i, i = 1, 6) /), (/ 2, 3 /))
  print *, m(2, :)
  names = (/ 'ab  ', 'cdef', 'g   ' /)
  print *, names, size((/ (i, i = 1, 7) /))
  if (all(v == (/ 1, 2, 3, 4, 5, 6 /))) print *, 'same'
end program build
```

```{.output}
           1           2           3           4           5           6
          20          40          60
 ab  cdefg              7
 same
```

An array `PARAMETER` or the initial value of an array may be given by a
constructor, and by `RESHAPE` of one (section 5.6).

## ALLOCATABLE arrays

An `ALLOCATABLE` array has its rank declared and its bounds left to
`ALLOCATE` (F90 6.3):

```{.fortran .free}
real, allocatable :: a(:), m(:, :)
allocate (a(n), m(0:n, 2))
...
deallocate (a, m)
```

`ALLOCATED(A)` says whether `A` is allocated; an array starts out
unallocated.  `ALLOCATE` of one already allocated, and `DEALLOCATE` of
one not, are errors.  With `STAT=` the statement sets the variable to
zero when it succeeds, and to a positive number when it does not, and
the program goes on; without it, the program stops with a message and
exit status 2:

```{.fortran .free .run status="2"}
program again
  real, allocatable :: w(:)
  allocate (w(2))
  print *, 'once'
  allocate (w(3))
  print *, 'twice'
end program again
```

```{.output}
 once
```

An `ALLOCATABLE` array of a subprogram that is not `SAVE`d is
deallocated when the subprogram returns, as Fortran 95 has it
(F95 6.3.3.1).  An element or section of an array that is not allocated
is not checked: a store to one stops the program with a fault, as the
first page of memory is the program's code (section 1.5).

A dummy argument and a function result cannot be `ALLOCATABLE` in
Fortran 95, and f77 refuses both: they are Fortran 2003's.  A component
of a derived type may be (chapter 9).

## WHERE

`WHERE` assigns to the elements of arrays where a `LOGICAL` array, the
**mask**, is true (F90 7.5.3, F95 7.5.3).  The statement form is `WHERE
(mask) V = E`; the construct is

```{.fortran .free}
where (mask1)
   assignments
elsewhere (mask2)
   assignments
elsewhere
   assignments
end where
```

Each assignment in the first block is done for the elements where
`mask1` is true, in the second where `mask1` is false and `mask2` true,
and in the last where none is.  The masks are evaluated once, before
any assignment, and each assignment's arrays have the mask's shape.  In
Fortran 95 a `WHERE` construct may contain other `WHERE`s, an
`ELSEWHERE` may have a mask, and a construct may have a name.

```{.fortran .free .run}
program clip
  implicit none
  real :: x(6)
  integer :: i
  x = (/ (real(i) - 3.5, i = 1, 6) /)
  where (x < -1.0)
    x = -1.0
  elsewhere (x > 1.0)
    x = 1.0
  elsewhere
    x = 0.0
  end where
  print '(6f5.1)', x
end program clip
```

```{.output}
 -1.0 -1.0  0.0  0.0  1.0  1.0
```

## FORALL

`FORALL` of Fortran 95 is an assignment to array elements chosen by
index values, optionally under a mask (F95 7.5.4):

```{.fortran .free}
forall (i = 1:n, j = 1:m, a(i, j) /= 0.0) b(i, j) = 1.0 / a(i, j)
```

Each index takes the values of its triplet; for each combination at
which the mask is true, the assignment's right side is evaluated, and
all of them are evaluated before any element is assigned.  So `FORALL
(I = 2:N) A(I) = A(I-1)` shifts `A`, where a `DO` loop would copy
`A(1)` along it.  The construct form, `FORALL (...)` ... `END FORALL`,
holds assignments, `WHERE`s and other `FORALL`s, each done for every
combination before the next begins.  A function referred to in a
`FORALL` must be `PURE` (chapter 10); f77 checks those it compiles in
the same file.  Two combinations that assign
the same element are not checked.

```{.fortran .free .run}
program shift
  implicit none
  integer :: a(5), b(5), i
  a = (/ (i, i = 1, 5) /)
  b = a
  forall (i = 2:5) a(i) = a(i - 1)
  do i = 2, 5
    b(i) = b(i - 1)
  end do
  print *, a
  print *, b
end program shift
```

```{.output}
           1           1           2           3           4
           1           1           1           1           1
```
