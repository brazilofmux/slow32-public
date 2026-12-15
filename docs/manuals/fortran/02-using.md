# Using f77

This chapter says how a program is compiled and run, what f77 says when
it refuses one, and what a program meets when it runs: its files, its
exit status, its memory.

## Compiling and running

In the container `slow32:fortran`, one command compiles a program, and
another runs it:

```
s32f77 temps.f
s32run temps.s32x
```

`s32f77` names the executable after the first source, `temps.s32x`
here, unless `-o` names it, and prints its name.  `s32run` runs it on
the fastest engine at hand, the translating one (`slow32-dbt`).

In a tree of the project, `fortran/compile.sh` is the same command,
and the engines are run by name:

```
fortran/compile.sh temps.f -o temps.s32x
tools/dbt/slow32-dbt temps.s32x
tools/emulator/slow32 temps.s32x
```

The first engine translates SLOW-32 code to the host's and is the one
to use; the second is the reference interpreter, slow, which checks
everything it can and has the debugging options (`-t` traces every
instruction).  A program prints the same on every engine, apart from
the last bit of a mathematical function (section 1.5).

## Several sources and modules

A program may be in several sources, of either form, named in one
command:

```
s32f77 shapes.f90 geometry.f main.f90 -o main.s32x
```

They are compiled in the order given, each to its own object, and
linked together.  Exactly one of them holds the main program.  A
source of subprograms alone is a library, and is linked like any
other.

A module must be compiled before a source that uses it, so it comes
first in the command.  Compiling it writes a file named for the
module, in lower case and with `.mod` after it, in the current
directory, and `USE` reads it from there: `MODULE GEOMETRY` writes
`geometry.mod`.  The file is f77's own, text, and says what the module
offers; its code is in the module's object, linked as any other.  A
`.mod` file written by gfortran or flang means nothing to f77, nor
f77's to them.

Here a module is the source `consts.f90`:

```{.file name="consts.f90"}
module consts
  implicit none
  real, parameter :: pi = 3.14159265
  integer :: calls = 0
contains
  real function area(r)
    real, intent(in) :: r
    calls = calls + 1
    area = pi * r * r
  end function area
end module consts
```

and a program that uses it, compiled after it:

```{.fortran .free .run opts="consts.f90"}
program circles
  use consts
  implicit none
  print '(F8.3)', area(1.0), area(2.0)
  print *, 'calls', calls
end program circles
```

```{.output}
   3.142
  12.566
 calls           2
```

## What f77 does

`s32f77` and `compile.sh` run three programs.  f77 compiles a source to
SLOW-32 assembly; `slow32asm` assembles that to an object; and
`s32-ld` links the objects with f77's run-time library and the C
library beneath it:

```
f77 temps.f temps.s
slow32asm temps.s temps.s32o
s32-ld -o temps.s32x --mmio 64K --heap-size 16M crt0.s32o \
    temps.s32o libf77.s32o libm.s32a libc_mmio.s32a libs32.s32a
```

f77 takes a source and the name of its output, and no options: what
other compilers ask for with options, f77 takes from the source.  The
form is the extension's (below); the language is all of it at once;
and optimization is always on.  The linker's `--mmio 64K` gives the
program the window through which it reaches the host's files, and
`--heap-size 16M` gives `ALLOCATE` sixteen megabytes (section 2.6).

The external name of a subprogram is its name in upper case,
`SUBROUTINE solve` being `SOLVE`, and of a module procedure the
module's name, a dot and its own, `GEOMETRY.AREA`; the main program is
`main`.  A routine written in assembly to be called from Fortran takes
the names so.

## The form of a source

The name of a source says its form:

| Extension | Form | Preprocessed |
|---|---|---|
| `.f`, `.for`, `.f77` | fixed | no |
| `.F`, `.FOR` | fixed | yes |
| `.f90`, `.f95` | free | no |
| `.F90`, `.F95` | free | yes |

f77's preprocessor takes the conditionals of the C preprocessor, as
LAPACK's sources use them: `#if`, `#ifdef`, `#ifndef`, `#elif`,
`#else` and `#endif`, with `defined()`, integers, parentheses and the
operators `!`, `&&`, `||`, `==`, `!=`, `<`, `<=`, `>`, `>=`, `+` and
`-`.  No name is defined, so `#ifdef` of any name is false and any
name in an `#if` is 0, as it is to a compiler not asked for OpenMP or
anything else.  `#define`, `#undef` and `#include` are refused, not
ignored: a macro left unexpanded would change the program without a
word.  The lines a false condition skips, and the directives, become
comments, and the lines keep their numbers.

```{.fortran .pre .run}
#ifdef _OPENMP
      PROGRAM PAR
      PRINT *, 'IN PARALLEL'
#else
      PROGRAM SEQ
      PRINT *, 'ONE AT A TIME'
#endif
      END
```

```{.output}
 ONE AT A TIME
```

An example in this manual so marked is in fixed form and preprocessed,
as if it were a `.F` file; the others are in the form they are shown
in.

## Messages

f77 reports each error with the number of the line it is on and the
statement, as f77 read it: in upper case, with the blanks outside
strings taken out.  It goes on to the next statement, so one run
reports every error it can, and then it ends with `f77: compilation
failed` and exit status 1.  No object is written.

```{.fortran .refuse expect="CALL needs a subroutine name"}
      PROGRAM BAD
      INTEGER I
      I = 1 +
      CALL
      END
```

```
f77: line 3: bad expression
  in: I=1+
f77: line 4: CALL needs a subroutine name
  in: CALL
f77: compilation failed
```

A warning is reported the same way, with `warning:` before it, and the
program compiles; f77 warns only of what Fortran 95 deleted (section
1.2).  A line in an `INCLUDE`d file is reported with the file's name:
`f77: COMMONS line 2: ...`.

What f77 does not implement it refuses by name, and does not compile
as something else (section 1.4).

## Running a program

**Files.**  Units 5 and 6, and `*`, are standard input and standard
output, and unit 0 is standard error.  Any other unit is the file
`fort.N` in the current directory until an `OPEN` names another, and
`OPEN`'s `FILE=` is a host path, relative to the current directory.
Chapter 11 has the rest.

```{.fortran .run}
      PROGRAM SUM
      INTEGER I, N, T
      T = 0
      READ (*, *) N
      DO 10 I = 1, N
         T = T + I
   10 CONTINUE
      PRINT *, 'SUM TO', N, 'IS', T
      END
```

```{.input}
100
```

```{.output}
 SUM TO         100 IS        5050
```

**Arguments and the environment.**  Fortran 95 has no way to read a
program's arguments or its environment (`GET_COMMAND_ARGUMENT` and
`GET_ENVIRONMENT_VARIABLE` are Fortran 2003's), and f77 adds none.

**The exit status.**  A program that ends at `END` or `STOP` ends with
status 0; `STOP n` with status `n`; and one that libf77 stops for an
error at run time with status 2, after a message on standard error
that begins `f77:`.

```{.fortran .run status="2" stderr="f77: READ: 'many' is no number"}
      PROGRAM ASK
      INTEGER N
      READ (*, *) N
      PRINT *, N
      END
```

```{.input}
many
```

```{.output}
```

The errors libf77 stops a program for are those in input and output
with no `ERR=`, `END=` or `IOSTAT=` to take them, an `ALLOCATE` or
`DEALLOCATE` with no `STAT=`, and the few intrinsics with arguments
they cannot take (`MODULO(A, 0)`, `REPEAT(S, -1)`).  Chapter 14 lists
them.  Arithmetic stops nothing (section 1.5), and array subscripts
and substring bounds are not checked: an element outside an array is
storage that is not the array's, as it was on the machines Fortran
began on.

**Memory.**  A program has 16 MB of heap for `ALLOCATE` and for the
temporaries of array expressions, and 1 MB of stack, on which each
call's local variables are, and its automatic arrays.  The main
program's arrays are static, and so is what is in `COMMON`, saved or
initialized, and a subprogram's local array of more than 64 KB, as
gfortran makes it; each is as large as the program declares it.  A
large array stays on the stack in a `RECURSIVE` procedure, where each
call must have its own, and when it is automatic or of a type with
default initialization, which each call makes anew.  An `ALLOCATE` the heap cannot satisfy fails,
with `STAT=` or with the message `f77: ALLOCATE: out of memory`.
