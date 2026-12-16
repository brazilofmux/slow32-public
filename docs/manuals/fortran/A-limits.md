# Appendix A: Limits {-}

f77 runs on the host and keeps its tables at fixed sizes, set well
above what programs need.  This appendix gives the sizes, then what
limits a running program, and last the parts of Fortran 90 and 95 that
f77 does not take.  A program that passes a limit of the compiler is
refused with a message that names the line.

A file here is one source file with the texts it includes.

## The source {-}

| | |
|---|---|
| A name | 63 characters, all of them significant |
| A statement, its continuation lines joined | 8192 characters; fixed form's blanks outside strings do not count |
| Continuation lines | any number |
| `INCLUDE` | nested 8 deep |
| `#if` | nested 63 deep |
| Program units in a file, internal and module procedures included | 4096 |
| Modules a compilation defines or uses | 1024 |

The standards' own limits are lower: names of 6 characters in Fortran
77 and 31 in Fortran 90, 19 continuation lines in the one and 39 in
free form in the other.

## Declarations {-}

| | |
|---|---|
| Names and constants in a program unit, the compiler's own temporaries included | 8192 |
| Dimensions of an array | 7, the standard's |
| `COMMON` blocks in a file | 2048 |
| Members of one `COMMON` block; a module's variables | 8192 |
| Pairs in a unit's `EQUIVALENCE` statements | 8192 |
| Derived types in a file, and their components together | 2048 and 16384 |
| `ALLOCATABLE` components of one type, those of its components included | 64 |
| `NAMELIST` groups in a unit | 512 |
| Elements one `DATA` statement names | 1048576 |
| Initial values in a file, everything they are in | 16 MB |
| Generic interfaces in a module | 512 |
| Statement functions in a unit, and the arguments of one | 1024 and 64 |
| Names in one `USE` | 1024 |

## Statements {-}

| | |
|---|---|
| Labels in a unit | 8192 |
| `FORMAT` statements in a file; `ASSIGN` statements | 8192 each |
| `ENTRY` statements in a file | 1024 |
| A procedure's arguments, and a call's alternate returns | 256 each |
| `DO`, `IF`, `SELECT CASE` and `WHERE` constructs | nested 512 deep, `WHERE` 16 |
| Values in the `CASE`s of one `SELECT CASE` | 8192 |
| Indexes of a `FORALL` and those around it | 8 |

## A program unit's size {-}

What limits a large program unit otherwise is time.  Measured with
main programs of one shape each, compiled, assembled and linked by
compile.sh (seconds, on an Apple M5 Max):

| A unit of n | 2,000 | 8,000 | 20,000 |
|---|---:|---:|---:|
| `INTEGER` assignments, a new variable each | 0.0 | 0.1 | too many symbols |
| array element assignments | 0.0 | 0.1 | 0.1 |
| labelled statements | 0.0 | 0.1 | too many labels |
| logical `IF` statements | 0.1 | 0.2 | 1.0 |
| `PRINT` statements of two items | 0.1 | 0.5 | 2.2 |
| `DOUBLE PRECISION` assignments, `D = D * 1.5D0 + E` | 0.2 | 1.6 | 9.1 |

The machine limits a unit too: a call reaches 1 MB either way, and the
linker puts what reaches further between compilations, not inside one.
A file of 40,000 such `PRINT` statements compiles and does not link:
the linker reports relocation errors.

A unit too large for a table or for patience is best split into
subprograms, and those into files of their own (section 2.2).

## A running program {-}

| | |
|---|---|
| Unit numbers | 0 to 999 |
| Files open at once | 125, with the three that are open from the start |
| A file's name | 1023 characters, trailing blanks not counted |
| A record | any length the heap holds |
| A format | 16384 characters |
| Groups in a format | nested 63 deep |
| A number in list-directed input | 1023 characters |
| Automatic arrays, array temporaries of constant size and calls | the stack, 16 MB (section 14.4) |
| `ALLOCATE` and the run time's own needs | the heap, 16 MB unless `--heap-size` says otherwise (section 2.4) |

## What f77 does not take {-}

Each of these is standard Fortran 90 or 95 and is refused with a
message that names it, unless the entry says otherwise.  Section 1.4
has the parts of later standards and of other compilers' languages.

**Kinds.**  `INTEGER` and `LOGICAL` have kind 4 only, `REAL` and
`COMPLEX` kinds 4 and 8.  A kind before a character constant,
`1_"a"`, is refused.

**Functions.**

- a `POINTER` function result;
- a `CHARACTER` result whose length is not a constant,
  `CHARACTER(LEN=N) :: F`, and a module function of assumed length;
- an `ENTRY` in an array-valued function;
- an array-valued function as an actual argument, and through a
  generic name that also has scalar functions;
- an operator whose function is array-valued, and a defined assignment
  whose subroutine takes arrays; `ELEMENTAL` ones are taken;
- an alternate return in an interface body;
- `NULL()` as an actual argument;
- a host's statement function in its internal procedures.

**Derived types.**

- for a type with an `ALLOCATABLE` component: a structure constructor,
  an initial value, the assignment of an array of them, and an
  `ALLOCATABLE` component of such a type;
- a `POINTER` component of an array of structures, `X%P`, where `X` is
  an array;
- a component of an array of structures whose size does not divide the
  structure's: a `CHARACTER(3)` beside an `INTEGER`;
- a substring of such a component, `X%C(1:2)`;
- a pointer to an `ALLOCATABLE` component;
- an array of structures as an item of a `READ`;
- an `INTENT(OUT)` assumed-shape array of a type with default
  initialization or `ALLOCATABLE` components;
- `TRANSFER` to a structure;
- a component of a structure constant in a constant expression.

**Arrays.**

- a vector subscript with a vector subscript of its own, `A(V(W))`;
- `DIM=` that is not a constant, in a reduction of an array of rank
  above 1;
- `RESHAPE`'s `PAD` and `ORDER`, and `TRANSFER`, in a constant
  expression.

**Input and output.**

- `PAD='NO'`;
- structures in a `NAMELIST`;
- an array section as an internal file.

**FORALL.**

- a `WHERE` in its body;
- an assignment that reads what it assigns, when the target is an
  assumed-size array, a `POINTER` or `ALLOCATABLE` component, or a
  structure with `ALLOCATABLE` components; a pointer assignment that
  does the same;
- an index that one of the unit's statement functions names.

**A `POINTER` as a `DO` variable.**

Each has a plain way round.  A function that is refused is a
subroutine with one more argument; an array assignment or a
constructor is a `DO` loop over the elements; and a `WHERE` in a
`FORALL` is a `WHERE` in a `DO`.
