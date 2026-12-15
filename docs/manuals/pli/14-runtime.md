# The run time

A compiled program calls on libpli, pli's run time, for what is not
done in line: input and output, conversion between characters and
numbers, conditions and their ON-units, the mathematical built-ins,
storage, sorting.  libpli is written in C, in `pli/runtime/libpli.c`,
and compile.sh links it with the program and the C library that does
input and output through the emulator's MMIO (section 2.1).  This
chapter covers how a program starts and ends, the run time's
comments, the ONCODEs of ERROR, storage, and what the program takes
from its host.

## Start and end

Before the main procedure runs, the run time makes SYSPRINT and SYSIN
ready, and turns the program's arguments into the main procedure's
parameter when it has one (section 2.6.1).

The program ends normally at its main procedure's END or RETURN, or
at STOP anywhere.  It then raises FINISH, once, with ONCODE 4, so an
ON FINISH unit can have the last word; closes every file still open,
writing back each record dataset held in storage (section 10.2); ends
SYSPRINT's last line if it is not ended; and exits with the return
code (section 11.2).

A condition's standard system action ends it the same way, FINISH's
ONCODE then the condition's, with exit status 1.  A dump call that
ends the program, IHEDUMP, IHEDUMT, or PLIDUMP with S or E, ends it as
an ABEND does: no FINISH, but the files are closed, and exit status 1.

## Comments

The run time writes its comments on standard error, each on a line of
its own.  SYSPRINT's output up to that point is written first, so the
two read in order when both go to one terminal:

```{.pli .body .run status="1" stderr="pli: ZERODIVIDE condition raised at line 5 (ONCODE 320)"}
   DECLARE (A, B) FIXED BINARY(31);
   A = 1; B = 0;
   PUT LIST('HALF A LINE');
   A = A / B;
```

```{.output}
HALF A LINE
```

A comment's forms:

| Comment | Written by |
|---|---|
| `pli: C condition raised at line n (ONCODE k): detail` | a condition's standard system action (section 8.6); the detail where the run time has one |
| `pli: C(f) condition raised at line n (ONCODE k)` | the same for an input and output condition, naming the file |
| `pli: CONDITION(name) condition raised at line n (ONCODE 500)` | the same for a programmer's condition |
| `pli: C SNAP at line n (ONCODE k)` | an ON statement with SNAP (section 8.3) |
| `pli: what at line n` | a dump or restart call that ends the program (section 8.7) |
| `pli: no storage for what` | the run time's own storage exhausted (below) |

The line is the source line of the statement that raised the
condition; for one raised in included text, the %INCLUDE's.

## The ONCODEs of ERROR

Chapter 8's table lists the ONCODE each condition has.  ERROR has
many, one for each kind of error the run time finds.  They are PL/I
(F)'s numbers where F has one:

| ONCODE | ERROR was raised because |
|---|---|
| 3 | a program error with no code of its own: no WHEN of a SELECT applies and it has no OTHERWISE, a format item misused (an L item on a string, PAGE or LINE in input, an input item with no width), LINENO or PAGENO of a file not open for PRINT, FILEREAD or FILEWRITE of a file not open as TYPE(U) |
| 9 | SIGNAL ERROR |
| 84 | a file used after UNDEFINEDFILE's ON-unit returned without opening it |
| 1000 | LOCATE on a file not open for OUTPUT, or WRITE on one not open for OUTPUT or UPDATE |
| 1001 | READ from a file not open for INPUT or UPDATE |
| 1002 | PUT STRING past its string's length |
| 1005 | DISPLAY of an empty message |
| 1007 | REWRITE to a file not open for UPDATE, or with no record read |
| 1009 | a statement the file's attributes do not allow: a record statement on a stream file, IGNORE on a DIRECT one, NOLOCK on one not EXCLUSIVE, EVENT on a BUFFERED one, and the like |
| 1011 | a record dataset that cannot be written back at CLOSE |
| 1015 | EVENT naming an event already active |
| 1018 | input that ends inside a data item, a quoted string or an X item, or GET STRING past its string |
| 1501 | SQRT of a negative value |
| 1505 | LOG, LOG2 or LOG10 of a value not positive |
| 1511 | ATAN or ATAND of (0, 0) |
| 1515 | ATANH outside -1 to 1 |
| 1517 | ASIN or ACOS outside -1 to 1 |
| 1553 | a negative value to a power not an integer, or zero to a negative power |
| 1555, 1557 | complex zero to a power whose real part is not positive |
| 1559 | complex ATANH of 1 or -1, ATAN of 1I or -1I |
| 3006 | EDIT's picture is not a numeric picture |
| 3798 | ONSOURCE or ONCHAR assigned outside an ON-unit for CONVERSION |
| 3799 | an ON-unit for CONVERSION returned with ONSOURCE as it was (section 8.4) |
| 3900 | WAIT for an event nothing will complete (section 11.3) |
| 3904 | COMPLETION of an active event assigned |
| 3906 | an active event assigned |

An ON ERROR unit can tell them apart:

```{.pli .body .run}
   DECLARE X FLOAT DECIMAL(6) INITIAL(-4);
   ON ERROR BEGIN;
      ON ERROR SYSTEM;
      PUT LIST('ERROR, ONCODE', ONCODE());
      GO TO DONE;
   END;
   PUT LIST(SQRT(X));
DONE:
```

```{.output}
ERROR, ONCODE                     1501
```

## Storage

A program has three kinds of storage:

- **Static**: STATIC variables and constants, laid out by the linker.
- **The stack**: each block's AUTOMATIC variables, in its frame, and
  the frames of the procedures it calls.  It is 16 MB.
- **The heap**: BASED and CONTROLLED generations that ALLOCATE takes,
  areas allocated so, each open record dataset, and the run time's
  own needs (ON-units established, input being read, a sort's
  records).  It is 16 MB unless compile.sh's `--heap-size` says
  otherwise (section 2.4).

When ALLOCATE, LOCATE or READ SET finds the heap exhausted, STORAGE
is raised, ONCODE 454.  When the run time's own needs find it so, it
says `pli: no storage for ...` and the program ends at once, with
exit status 1: no FINISH, and no file closed, so a record dataset
open for output is not written back.

Nothing raises a condition when the stack is exhausted, by recursion
that does not end or by AUTOMATIC arrays too large for it.  The
emulator stops the program with a memory fault, and its exit status
is 139, the host's for a program killed by a fault.  A program that
needs more should keep its large arrays STATIC, or ALLOCATE them.

## What the program takes from its host

- **Files.**  A file's title names a host file, unless the
  environment's `DD_title` names another (section 2.6).  These are
  the only environment variables the run time reads.
- **Standard input, output and error**: SYSIN, SYSPRINT and the
  operator's messages (section 2.6).
- **The clock.**  DATE, TIME and DATETIME give the host's local time,
  as its TZ says.
- **Sleep.**  DELAY suspends the program through the emulator
  (section 11.4).
- **Arguments**, joined into the main procedure's parameter (section
  2.6.1).

Nothing else of the host is reachable: a program has no system calls
of its own to make.

## The engines

A program runs on any of SLOW-32's engines: the reference interpreter
`slow32`, the faster interpreter `slow32-fast`, the dynamic binary
translator `slow32-dbt`, which `s32run` uses by default, and QEMU.
Every example in this manual is checked on each of them, and prints
the same on all.  The reference interpreter is the slowest and checks
the most, which makes it the one to run a program on when it goes
wrong: `slow32 -m` reports a read of storage never set, and its trace
and watch options are in the machine manual's chapter 15.
