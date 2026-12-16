# The run time

A compiled program calls on **libf77**, f77's run-time library, for what
is not done in line: input and output, `ALLOCATE`, strings whose length
is not known until the program runs, and some of the intrinsic
procedures.  It is written in C, in `fortran/runtime/libf77.c`, and
`s32f77` and `compile.sh` link it with every program.

This chapter says how a program starts and ends, what stops one and
with what message, where its storage is, and how to look for a mistake
that stops nothing.

## Start and end

Units 5, 6 and 0 are connected when the program starts.  Arrays in
static storage (section 14.4) that nothing initializes are zero, which
the standard does not promise, and other variables hold whatever was
there before.

The program ends at the main program's `END`, or at a `STOP` anywhere.
Files still open are closed as `CLOSE` would close them: what was
written last is the end of the file, and scratch files go.  The exit
status says how it ended:

| Status | The program |
|---|---|
| 0 | reached `END`, `STOP` or `STOP 'text'` |
| *n* | reached `STOP n`; the host keeps the low eight bits, so `STOP 256` is 0 |
| 2 | was stopped by libf77, for an error |
| 139 | was stopped by the engine, for a memory fault |

A program that libf77 stops has its output written and its files closed
like any other.  One stopped by a memory fault does not: what it had
written to a file and not closed may be missing from the end.

`STOP 'text'` and `PAUSE` write to standard error.  `PAUSE` does not
wait, for there is no operator to resume the program.

## Messages

libf77's messages are lines on standard error that begin `f77:`.  What
the program had printed is written first, so the two read in order on a
terminal:

```{.fortran .free .run status="2" stderr="f77: READ: 'x7' is no number"}
program tally
  implicit none
  integer :: n, total = 0
  do
    read (*, *) n
    total = total + n
    print *, 'total', total
  end do
end program tally
```

```{.input}
3
4
x7
```

```{.output}
 total           3
 total           7
```

Every message is for one of three kinds of error.

**Input and output**, when the statement has no `IOSTAT=`, `ERR=` or
`END=` that takes the error (chapter 11):

| Message | Cause |
|---|---|
| `end of file on READ` | no more records |
| `READ: 'text' is no number` | and its like, for a field that is not a value of the item's type |
| `READ: text is too large for an INTEGER` | past 2147483647 |
| `READ: I editing is not for a REAL item` | and its like: a descriptor of another type |
| `FORMAT: ...` | a format made at run time is wrong; the format follows |
| `unit n is not open for READ` | or `WRITE`; *n* is not from 0 to 999, for one |
| `OPEN ...`, `CLOSE ...` | the file is not there, or cannot be made, or a specifier's value is wrong |
| `WRITE past the end of an internal file` | more records than the array has elements |
| `record longer than RECL` | or than the internal file |
| `an I/O statement in a function referenced in another's I/O list` | `PRINT *, F(X)` where `F` prints too; `IOSTAT=` does not take this one |

**Storage**, when an `ALLOCATE` or `DEALLOCATE` has no `STAT=`, or when
no statement of the program asked for it:

| Message | Cause |
|---|---|
| `ALLOCATE: out of memory (n bytes)` | no room for the array, an automatic array, or an array expression's temporary |
| `ALLOCATE of an array already allocated` | |
| `DEALLOCATE of an array not allocated` | |
| `DEALLOCATE of a POINTER whose target ALLOCATE did not make` | chapter 9 |
| `A is not allocated: ...` | a value assigned to the whole of `A` before its `ALLOCATE` |
| `out of memory for ...` | a string, an array constructor, or an array argument copied for a call |

**Intrinsic procedures**, with an argument they cannot take:

| Message | Cause |
|---|---|
| `MODULO with P = 0` | |
| `NEAREST with S = 0` | |
| `REPEAT with NCOPIES n, less than 0` | |
| `RANDOM_SEED's PUT and GET have 4 elements at least` | |
| `DATE_AND_TIME's VALUES has 8 elements at least` | |

The messages do not give a line number.

## What stops nothing

These are errors in a program that f77 does not find, unless it can see
them as it compiles, and that libf77 does not look for:

- an integer result too large, or integer division by zero; and a real
  result that is infinite or a NaN (section 1.5);
- a subscript outside its array, or a substring outside its string;
- an array expression whose arrays, known only at run time, differ in
  shape;
- a variable used before it has a value;
- an element of an `ALLOCATABLE` array that is not allocated, or the
  target of a pointer that has none;
- a procedure compiled apart and called with the wrong arguments, when
  there is no interface to check them by.

The program goes on with whatever the storage holds, or stops with a
memory fault.  Section 14.5 is how to find such an error.

## Storage

**Static storage** holds `COMMON`, the variables of modules, the arrays
of the main program, every variable saved or initialized, and a
subprogram's arrays of more than 64 KB.  It is as large as the program declares it,
up to the machine's 2 GB.

**The stack** holds the other variables of each call, and is 16 MB.  In
a `RECURSIVE` procedure every call has its own copy of every array, so
the large ones are there too.

**The heap** holds what `ALLOCATE` makes, automatic arrays, the results
of array-valued functions, the temporaries of array expressions, and
strings whose length is not known in advance.  It is 16 MB
unless `--heap-size` says otherwise.  All but the first are freed as soon as they are done with, and an `ALLOCATABLE`
array of a subprogram when it returns, unless it is saved.

A program that needs more of the heap is compiled with `--heap-size`
(section 2.1).  A large array of constant size in the main program or a
module needs none: it is static.

When the heap has no room, `ALLOCATE` sets `STAT=` and the program can
do something else:

```{.fortran .free .run}
program room
  implicit none
  real, allocatable :: a(:)
  integer :: n, st
  n = 64000000
  do
    allocate (a(n), stat=st)
    if (st == 0) exit
    n = n / 2
  end do
  print *, 'room for', size(a)
end program room
```

```{.output}
 room for     4000000
```

Nothing is checked when the stack runs out, which recursion that does
not end will bring about.  The program stops with a memory fault.

## Finding an error

The reference interpreter, `slow32`, checks every use of storage when it
is given `-m`.  It reports a value used that was never set, an address
outside every array that `ALLOCATE` made, and a reference through an
array or pointer that has no storage, each with the place in the
program, and the program goes on.

```{.fortran .free .file name="astray.f90"}
program astray
  implicit none
  real, allocatable :: a(:)
  allocate (a(3))
  a(1:2) = 1.0
  print *, total(a, 4)
contains
  real function total(x, n)
    integer, intent(in) :: n
    real, intent(in) :: x(n)
    integer :: k
    total = 0.0
    do k = 1, n
      if (x(k) > 0.5) total = total + x(k)
    end do
  end function total
end program astray
```

```
memcheck: conditional branch on an uninitialised value (r7)
   at 0x000001A8 main.TOTAL+0x34
   by 0x00000140 main+0x100
   the value is from a block of 12 bytes allocated at 0x000010CC
memcheck: load of 4 bytes at 0x0006204C, which is not addressable
   at 0x0000019C main.TOTAL+0x28
   by 0x00000140 main+0x100
   0x0006204C is 0 bytes after a block of 12 bytes allocated at
   0x000010CC f77_allocate+0x54
   2.00000000
memcheck: 2 errors at 2 places in astray.s32x
```

The first report is `A(3)`, which was never set, and the second `A(4)`,
which is not there.  (The report is shortened here.)  Subprograms have
the names section 2.3 gives.

`-m` cannot see a subscript that leaves one array of static storage and
lands in another, for that address is in use; nor a scalar never set,
which may be in a register and not in storage.  It also makes the program many times
slower, so a small case is best.  The machine manual's chapter 15 says
more.

The interpreter's `-t` traces every instruction and `-w` watches a range
of addresses.  For most purposes a `PRINT` is quicker.

## What comes from the host

- **Files**, by the names `OPEN` gives, or `fort.N`.  A program can have
  units 0 to 999, and 125 files open at once.
- **Standard input, output and error**, as units 5, 6 and 0.
- **The clock.**  `DATE_AND_TIME` gives the time in UTC, with `+0000` as
  its zone.  `SYSTEM_CLOCK` and `RANDOM_SEED` use the same clock, and
  `CPU_TIME` the engine's.

Arguments and the environment are not there to be read (section 2.6).

## The engines

A program runs on any of SLOW-32's engines: the interpreters `slow32`
and `slow32-fast`, the translator `slow32-dbt`, which `s32run` uses
unless told otherwise, and QEMU.  Each of this manual's examples is run
on all four, and prints the same on each.

One thing can differ.  The translators call the host's mathematical
functions where the interpreters run SLOW-32's own (section 1.5), so the
last digit of a `SIN` or an `EXP` may change with the engine or the
host.  `slow32-dbt -I` uses SLOW-32's own everywhere: a program run so
gives the same answer, to the bit, on every machine.
