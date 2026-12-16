# Introduction

This chapter is for a programmer who brings Fortran from elsewhere: it
says what f77 compiles, what it takes beyond the standards and what it
does not take, and where SLOW-32 makes a program behave differently
than on the machine it was written for.  The later chapters describe
the language whole.

## What f77 compiles

f77 compiles the full language of FORTRAN 77, not its subset, and the
language of Fortran 90 and Fortran 95 with the exceptions section 1.4
lists.  A FORTRAN 77 program is a Fortran 95 program too, apart from
the few features Fortran 95 deleted (section 1.2), so there is one
compiler and not three, and one program may mix the styles.

The measures of it are these:

- NIST's FORTRAN 77 test suite, FCVS 2.1: all 192 programs compile,
  run and pass.
- Reference LAPACK, built by f77, runs its own test suites, more than
  five million tests, and prints in all 90 suites what the same suites
  print when gfortran builds LAPACK.
- gfortran's own test programs, 3,222 of them: most are past Fortran
  95, and f77 refuses them by name.  Of the some 760 it takes, 702
  print what they print when gfortran compiles them, and each of the
  others is recorded with the reason it differs.  Most differences are
  gfortran's own choices that its tests pin (its `IOSTAT=` numbers,
  its run-time checks), and the rest are things f77 does not have
  (appendix A).
- Random programs: a generator writes FORTRAN 77 programs with one
  right answer, and f77 must print what flang prints.

Here is a FORTRAN 77 program in fixed form, as it might have been
written in 1980:

```{.fortran .run}
      PROGRAM TEMPS
C     A TABLE OF TEMPERATURES
      CHARACTER*8 LABEL
      INTEGER I
      REAL C, F
      DO 10 I = 0, 100, 25
         C = I
         F = 9.0 * C / 5.0 + 32.0
         IF (F .GT. 150.0) THEN
            LABEL = 'HOT'
         ELSE
            LABEL = 'NOT HOT'
         END IF
         WRITE (*, 100) C, F, LABEL
   10 CONTINUE
  100 FORMAT (F6.1, ' C = ', F6.1, ' F  ', A)
      END
```

```{.output}
   0.0 C =   32.0 F  NOT HOT
  25.0 C =   77.0 F  NOT HOT
  50.0 C =  122.0 F  NOT HOT
  75.0 C =  167.0 F  HOT
 100.0 C =  212.0 F  HOT
```

And here is Fortran 95, in free form, with a module, an allocatable
array, array expressions, `WHERE` and an elemental function:

```{.fortran .free .run}
module stats
  implicit none
contains
  elemental real function clip(x, lo, hi)
    real, intent(in) :: x, lo, hi
    clip = min(max(x, lo), hi)
  end function clip
end module stats

program demo
  use stats
  implicit none
  real, allocatable :: v(:)
  integer :: n
  n = 6
  allocate (v(n))
  v = (/ (real(i_sq(n)), n = 1, 6) /)
  print '(6F6.1)', v
  where (v > 10.0) v = -v
  print '(6F6.1)', v
  print '(6F6.1)', clip(v, -12.0, 12.0)
  print *, sum(v), count(v < 0.0), maxval(abs(v))
contains
  integer function i_sq(k)
    integer, intent(in) :: k
    i_sq = k * k
  end function i_sq
end program demo
```

```{.output}
   1.0   4.0   9.0  16.0  25.0  36.0
   1.0   4.0   9.0 -16.0 -25.0 -36.0
   1.0   4.0   9.0 -12.0 -12.0 -12.0
  -63.0000000               3   36.0000000
```

## Fixed form and free form

The name of a source file says its form, as it does for gfortran:
`.f`, `.for` and `.f77` are fixed form, `.f90` and `.f95` free form.
A capital letter in the extension (`.F`, `.F90`, `.F95`, `.FOR`) has
the source run through f77's preprocessor first, which takes the
conditionals `#if`, `#ifdef`, `#ifndef`, `#elif`, `#else` and `#endif`
(chapter 2).

Fortran 95 deleted five features of FORTRAN 77 (F95 B.1): a `REAL` or
`DOUBLE PRECISION` `DO` variable, a branch to an `END IF` from outside
its block, `PAUSE`, `ASSIGN` with the assigned `GO TO` and the
assigned format, and the `H` edit descriptor.  f77 still compiles each of
them and does what FORTRAN 77 says.  In free form, which is Fortran
90 or later, it says so with a warning:

```{.fortran .free .warn expect="a feature Fortran 95 deleted"}
program old
  real :: x
  do x = 0.0, 1.0, 0.5
    print *, x
  end do
end program old
```

The warning names the feature: `a DO variable or a loop control
expression that is not INTEGER is a feature Fortran 95 deleted`.  In
fixed form the same program is FORTRAN 77, and f77 compiles it in
silence:

```{.fortran .compile}
      PROGRAM OLD
      REAL X
      DO 10 X = 0.0, 1.0, 0.5
         PRINT *, X
   10 CONTINUE
      END
```

## Beyond the standards

From MIL-STD-1753, f77 takes all of it: `DO WHILE`, `END DO`,
`INCLUDE`, `IMPLICIT NONE`, the bit functions `IAND`, `IOR`, `IEOR`,
`NOT`, `ISHFT`, `ISHFTC`, `IBITS`, `BTEST`, `IBSET` and `IBCLR` and
the subroutine `MVBITS`, and octal and hexadecimal constants in
`DATA`.  Fortran 90 took all of it, and binary constants beside them,
so in free form none of it is an extension.

From IBM's FORTRAN, as FORT370 takes it, f77 takes a length after a
type: `INTEGER*2` and `LOGICAL*1`, which are two bytes and one in
storage; `INTEGER*4` and `LOGICAL*4`, the default types; `REAL*4` and
`REAL*8`, which are `REAL` and `DOUBLE PRECISION`; and `COMPLEX*8`
and `COMPLEX*16`, which are `COMPLEX` and double precision complex,
also spelled `DOUBLE COMPLEX`.  A Hollerith constant may initialize a
variable in `DATA`.

```{.fortran .run}
      PROGRAM BITS
      INTEGER*2 H
      LOGICAL*1 B
      INTEGER M
      DATA M /Z'0000FF00'/
      H = 32767
      H = H + 1
      B = .TRUE.
      PRINT *, H, B, IAND(M, 4080), ISHFT(M, -8), BTEST(M, 8)
      END
```

```{.output}
 -32768 T        3840         255 T
```

`INTEGER*2` and `LOGICAL*1` are storage widths, not kinds.  A
variable of either type holds its width, and is written at its width
in an unformatted record and in a list (seven columns for an
`INTEGER*2`, as `H` above), but anything computed from one is an
`INTEGER`: `H + H`, `ABS(H)` and `(/ H, H /)` all are.  gfortran
keeps kind 2 where every operand has it.

What else nearly every compiler of the 1980s took, f77 takes too, in
fixed form as in free: lower case, names of up to 63 characters with
underscores (Fortran 90 allows 31), a comment after `!`, a string in double quotes, and the
relations `==`, `/=`, `<`, `<=`, `>` and `>=`.

## What f77 does not take

f77 refuses what it does not take; it does not compile it as
something else.  Among what it refuses:

- **Kinds other than the defaults.**  `INTEGER` and `LOGICAL` have
  kind 4 only, `REAL` and `COMPLEX` kinds 4 and 8.  There is no 64-bit
  integer and no extended or quadruple precision.
- **Fortran 2003 and later.**  Classes and type extension, `ASSOCIATE`,
  `BLOCK`, allocatable dummy arguments and function results,
  submodules, coarrays: none is taken, and a statement f77 does not
  know is refused as `unrecognised statement`.
- **The rest of IBM's and DEC's languages.**  IBM's `DEFINE FILE`,
  `FIND`, `PUNCH` and `READ (u'r)`; DEC's `STRUCTURE`, `RECORD`,
  `BYTE`, `ACCEPT`, `TYPE`, `ENCODE` and `DECODE`; and Cray pointers.
  A program that uses these needs rewriting in the standard's terms,
  which is nearly always a matter of a line or two: `OPEN` with
  `ACCESS='DIRECT'`, a derived type, an internal file.
- **A few corners of Fortran 90 and 95.**  The likeliest to be met are
  an `ALLOCATABLE` component in a structure constructor, a pointer
  function result, and a `WHERE` inside a `FORALL`.  Appendix A lists
  them all.

A kind f77 does not have is refused by its number:

```{.fortran .free .refuse expect="kind 8 of this type is not supported"}
program big
  integer(kind=8) :: n
  n = 1
end program big
```

and a length that would mean such a kind by its name:

```{.fortran .refuse expect="INTEGER*8 is not supported"}
      PROGRAM BIG
      INTEGER*8 N
      N = 1
      END
```

## What SLOW-32 changes

SLOW-32 is a 32-bit machine with IEEE arithmetic, ASCII characters and
the bytes of a word in little-endian order, as are the machines most
Fortran now runs on, and nearly every program prints here what it
prints there.  What differs is this.

**Integer arithmetic wraps.**  An `INTEGER` sum or product that
overflows keeps its low 32 bits, as the `INTEGER*2` above kept its low
16.  Division by zero does not stop the program: the machine defines
`N / 0` as -1, and `MOD(N, 0)` as `N`.

**Floating point never stops the program either.**  Division by zero
gives an infinity and an invalid operation a NaN, as IEEE arithmetic
defines them, and they print as gfortran prints them:

```{.fortran .run}
      PROGRAM IEEE
      INTEGER I, J
      REAL X, Y
      I = 7
      J = 0
      X = 1.0
      Y = 0.0
      PRINT *, X / Y, -X / Y, Y / Y
      WRITE (*, '(F10.2, E12.4)') X / Y, Y / Y
      PRINT *, I / J, MOD(I, J)
      END
```

```{.output}
         Infinity        -Infinity              NaN
  Infinity         NaN
          -1           7
```

**Files are host files.**  A unit with no `OPEN` is the file `fort.N`
in the current directory: unit 7 is `fort.7`.  Units 5 and 6 and `*`
are standard input and output, and unit 0 is standard error.  An
unformatted sequential record carries a four-byte length before and
after it, as gfortran writes it, so such a file passes between the
two.

**`STOP n` is the exit status.**  `STOP 3` ends the program with
status 3, which a shell script can test; `STOP`, `END` and `STOP
'text'` end it with status 0, and `STOP 'text'` writes `STOP` and the
text to standard error first, as gfortran does.

```{.fortran .run status="3"}
      PROGRAM QUIT
      PRINT *, 'DONE'
      STOP 3
      END
```

```{.output}
 DONE
```

**Mathematical functions are the C library's.**  `SIN`, `EXP`, `LOG`
and the rest, and `**` with a real exponent, are calls to the C
library's functions by their C names (`sin`, `exp`, `pow`).  The
interpreters run the C library's own code for them, linked into the
program; the translating engines (`slow32-dbt` and QEMU) call the
host's instead, which is faster and may differ from it in the last
bit.  `SQRT` and arithmetic are instructions, the same on every
engine.

## gfortran and flang

f77 is held to two other compilers.  gfortran, on the host, is the
oracle for its test suite and for gfortran's own test programs: a
test passes when the program prints, compiled by f77 and run on
SLOW-32, what it prints when gfortran compiles it.  flang, compiled
for SLOW-32, is the oracle for random programs: f77 and flang must
print the same bytes on the same machine.

So where a standard leaves something to the processor, the layout of
list-directed output above all, f77 does what gfortran does, so that
the bytes agree.  Where gfortran departs from a standard, f77 does not
follow it, and its tests hold f77 to the standard instead.  The places
are few, most of them in `FORALL` and pointer assignment where gfortran
stores into an array that the same statement still reads; appendix B
lists them.
