# Appendix B: What the Standards Leave to f77 {-}

The Fortran standards leave many answers to the compiler and the
machine under it: they call them processor dependent.  This appendix
says what f77 answers, with the section of this book that has more.
A program that is to run elsewhere too should not rest on any of them.

The last two sections say where f77 and gfortran give a program
different results: first where the standards let each have its way, and
then where they do not and f77 keeps to them.

## The source and its names {-}

| Question | In f77 |
|---|---|
| Case of letters | none outside strings: `abc` and `ABC` are one name (3.4) |
| The characters of a string | any byte but a line's end; the code is ASCII (3.1) |
| What the text in `INCLUDE` means | a file's name, looked for beside the source and then in the current directory (3.8) |
| Limits on a program's size | appendix A |
| Where module information is kept | a `.mod` file, f77's own (2.2) |

## Numbers {-}

| Question | In f77 |
|---|---|
| Kinds | `INTEGER` 4; `REAL` and `COMPLEX` 4 and 8; `LOGICAL` 4; `CHARACTER` 1 (4.2) |
| `SELECTED_INT_KIND(R)` | 4 up to 9 digits, then -1 |
| `SELECTED_REAL_KIND(P, R)` | 4 up to 6 digits and a range of 37, 8 up to 15 and 307, then -1 for the digits, -2 for the range, -3 for both |
| The model of the integers | radix 2, 31 digits, `HUGE` 2147483647 |
| The model of the reals | IEEE single and double: radix 2, 24 and 53 digits, exponents -125 to 128 and -1021 to 1024 |
| Integer overflow | the low 32 bits are kept (1.5) |
| Division by zero | of integers, -1; of reals, an infinity or a NaN (1.5) |
| A `REAL` too large for an `INTEGER`; a NaN | the nearest `INTEGER`; 0 (6.7) |
| Rounding | to nearest, ties to even, in arithmetic and in conversion both ways between binary and decimal |
| Negative zero | is kept: `SIGN(1.0, -0.0)` is -1.0, and it prints with its sign |
| Precision of an expression | its type's; nothing is carried wider, and a product and a sum are rounded separately |
| `MAX(1.0, X)` where `X` is a NaN | NaN |
| `X**(-N)` where `X**N` overflows | the small number it is; gfortran gives 0 |

## Storage {-}

| Question | In f77 |
|---|---|
| Order of a word's bytes | low byte first |
| `.TRUE.` and `.FALSE.` | 1 and 0 (4.6) |
| `TRANSFER`, and `EQUIVALENCE` of different types | the bytes as they are |
| Padding in `COMMON` and in structures | none in `COMMON` (5.7); chapter 9 has structures |
| `RECL=` and `INQUIRE (IOLENGTH=)` | in bytes (11.7) |
| A local variable after `RETURN`, without `SAVE` | lost, unless `DATA` or its size made it static (14.4) |
| A variable not given a value | whatever was there |

## Characters {-}

| Question | In f77 |
|---|---|
| The order of characters | ASCII's, so `'Z' < 'a'`; `LLT` and its like agree with `<` |
| `ICHAR` | 0 to 255; `IACHAR` is the same |
| `CHAR(I)` | the character of `I`'s low 8 bits |

## Evaluation {-}

A standard lets a processor leave out part of an expression whose value
is settled without it.  f77 evaluates every function reference, as
section 6.6 has it:

```{.fortran .free .run}
program settled
  implicit none
  integer, external :: f
  integer :: n
  logical :: l
  n = 0
  l = .false. .and. f(n) > 0
  l = .true. .or. f(n) > 0
  print *, n, l
end program settled

integer function f(n)
  integer :: n
  n = n + 1
  f = n
end function f
```

```{.output}
           2 T
```

A program may not count on that, nor on the order in which the
references are made.

## Control {-}

| Question | In f77 |
|---|---|
| `STOP n` | *n* is the exit status, of which the host keeps 8 bits; nothing is written (14.1) |
| `STOP 'text'` | `STOP text` on standard error, and status 0 |
| `PAUSE` | its text on standard error, and the program goes on (7.8) |
| A run-time error | a message on standard error and status 2 (14.2) |

## Input and output {-}

| Question | In f77 |
|---|---|
| Units | 0 to 999; 5 and 6 are standard input and output, 0 standard error (11.1) |
| A file with no `FILE=` | `fort.N` |
| `IOSTAT=` | 0; -1 at the end of a file; -2 at the end of a record; 1 for any error (11.3) |
| `STAT=` of `ALLOCATE` and `DEALLOCATE` | 5014 for an array already allocated, 1 for a `DEALLOCATE` of one that is not |
| Reading again past the end | -1 again |
| `OPEN` with no `STATUS=` | `UNKNOWN`: the file that is there, or a new one |
| `OPEN` with no `ACTION=` | `READWRITE`, or `READ` for a file that can only be read |
| `OPEN` with no `POSITION=` | at the beginning |
| `RECL=` of a sequential file | 2147483647, and not enforced |
| One file on two units | not checked (11.4) |
| The first character of a printed record | written like any other: it is no carriage control |
| Records of an unformatted file | their length in four bytes before and after (11.8) |
| A field too narrow | asterisks |
| A zero before the point | written when the field has room for it |
| The exponent | two digits, and three without the letter where two do not do |
| List-directed output | gfortran's forms and widths, in lines of at most 80 columns (12.7) |
| `NAMELIST` output | IBM's form (11.11) |

A `NAMELIST` written by f77:

```{.fortran .free .run}
program group
  implicit none
  integer :: n(3) = (/ 1, 2, 3 /)
  real :: x = 0.5
  character(4) :: c = 'it''s'
  namelist /plot/ n, x, c
  write (*, plot)
end program group
```

```{.output}
 &PLOT
 N=          1,          2,          3,X= 0.50000000    ,C='it''s'
 &END
```

## Intrinsic procedures {-}

| Question | In f77 |
|---|---|
| `SIN`, `EXP` and the other functions' accuracy | the C library's, or the host's on the translating engines (1.5) |
| `RANDOM_NUMBER` with no `RANDOM_SEED` | the same numbers every run |
| `RANDOM_SEED` with no argument | a seed from the clock |
| `RANDOM_SEED(SIZE=)` | 4 |
| `SYSTEM_CLOCK` | 1000 counts a second, up to 2147483647 |
| `DATE_AND_TIME` | UTC, the zone `+0000` |

## Where f77 and gfortran choose differently {-}

The standards allow both, or do not speak.

| | f77 | gfortran |
|---|---|---|
| `INTEGER*2` arithmetic | in 32 bits, and its kind is 4 (6.1) | in 16, kind 2 |
| A `DOUBLE PRECISION` member of `COMMON` after an odd number of words | follows at once (5.7) | on an 8-byte boundary |
| `MAX(1.0, X)`, `X` a NaN | NaN | 1.0 |
| `RANDOM_NUMBER` with no `RANDOM_SEED` | the same each run | different each run |
| `IOSTAT=` for an error | 1 | a number for each kind |
| Reading again past the end of a file | -1 | an error, 5001 |
| `NAMELIST` output | IBM's form, ending `&END` | ending `/` |
| `INQUIRE (6, NAME=C)` | `C` is left alone | `stdout` |
| `DATE_AND_TIME` | UTC | the local time and its zone |
| `PAUSE` | goes on | waits for `go` |
| `DO` with a step of zero | runs no trips (7.5) | runs once |
| A constant that overflows, `HUGE(1) + 1` | wraps (6.6) | is refused |
| `INTEGER` assigned a `LOGICAL` | is refused (6.7) | is converted, with a warning |
| A jump into a `DO` | is refused (7.2) | is taken, with a warning |
| An item given two initial values | is refused (5.11) | keeps the first |
| Arguments of the wrong type to a procedure with no interface | are not checked (10.2) | are refused |

## Where gfortran departs from the standards {-}

f77 does not follow gfortran in these, and its tests hold it to the
standard.

**An assignment's right side is evaluated before anything is stored.**
That holds also when the two sides are the same storage by different
names.  gfortran stores as it goes when a pointer component is
assigned from its own target, and when a `FORALL` reads its array
through an `EQUIVALENCE`, or through a `PURE` function that has the
array from its host or a module:

```{.fortran .free .run}
program shift
  implicit none
  integer :: a(6), b(6), i
  equivalence (a, b)
  a = (/ 1, 2, 3, 4, 5, 6 /)
  forall (i = 1:5) a(i + 1) = b(i)
  print '(6i3)', a
end program shift
```

```{.output}
  1  1  2  3  4  5
```

gfortran's program prints six ones.

**An expression in parentheses is a value.**  Given `CALL S((C), C)`,
with `C` a `CHARACTER` variable, the subroutine may change its second
argument and still read the first as it was.  gfortran passes the
variable for both.

**`FORALL`.**  One may end a labelled `DO`, which gfortran refuses; and
in a `FORALL` inside another, the inner bounds may name the outer index
when the inner one has a mask or reads what it stores, where a program
gfortran compiled may fail.

**`G` editing** picks its form by the value itself, and rounds that
value once.  The `REAL` nearest 9.995 is a little less than it, so
`G10.3` gives 9.99:

```{.fortran .free .run}
program gedit
  print '(g10.3)', 9.995
end program gedit
```

```{.output}
  9.99
```

gfortran prints 10.0.

**`A` editing with a width greater than the item's length** takes the
field's rightmost characters, and a record that is too short counts as
followed followed by blanks.  So `A6` reads a record of `ab` into a
`CHARACTER(4)` as four blanks.  gfortran gives `ab`.
