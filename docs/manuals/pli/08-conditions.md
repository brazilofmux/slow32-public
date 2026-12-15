# Conditions

A condition is an event the program can be told to watch for: an
arithmetic fault, the end of a file, a bad character in a number.
When a condition is raised, the ON-unit the program established for
it runs; without one, the standard system action runs.  This chapter
lists the conditions, how they are enabled, and how ON-units behave.

## The conditions

| Condition | Abbreviation | Raised when | ONCODE |
|---|---|---|---|
| CONVERSION | CONV | a character is not valid in a conversion | 600-615 |
| FIXEDOVERFLOW | FOFL | a FIXED DECIMAL result exceeds 15 digits, or its precision | 310 |
| OVERFLOW | OFL | a FLOAT result exceeds about 3.4E+38 (single) or 1.8E+308 (double) | 300 |
| UNDERFLOW | UFL | a FLOAT result is below about 1.2E-38 (single) or 2.2E-308 (double); it becomes 0 | 330 |
| ZERODIVIDE | ZDIV | a division by zero | 320 |
| SIZE | | a value assigned has more digits than its target holds | 340 |
| SUBSCRIPTRANGE | SUBRG | a subscript is outside its bounds | 520 |
| STRINGRANGE | STRG | SUBSTR's arguments go outside the string | 350 |
| STRINGSIZE | STRZ | a string is cut on assignment | 150 |
| AREA | | an AREA has no room for an allocation | 360-362 |
| STORAGE | | ALLOCATE finds no storage | 454 |
| ENDFILE(f) | | GET or READ reaches the end of file f | 70 |
| ENDPAGE(f) | | a PRINT file's page is full | 90 |
| KEY(f) | | a keyed operation fails: key not found, duplicate, out of order | 51-57 |
| RECORD(f) | | a record's length does not match its variable | 21, 22 |
| TRANSMIT(f) | | a record cannot be read or written | 40, 41 |
| UNDEFINEDFILE(f) | UNDF | a file cannot be opened | 84 |
| NAME(f) | | GET DATA reads a name not in its list | 10 |
| CONDITION(name) | | SIGNAL CONDITION(name) | 500 |
| ERROR | | another condition's system action, or a program error | 9, 3 |
| CHECK(name) | | a name in a CHECK prefix is changed or reached (see below) | 510, 511 |
| FINISH | | the program is ending | 4 |

The ONCODE values are PL/I (F)'s (GC28-8201, Section H).  On System/370,
ZERODIVIDE, OVERFLOW and UNDERFLOW come from the hardware's program
interrupts.  SLOW-32 has none for them: its integer division by zero
gives a result, and its floating point gives infinities and tiny
values, as IEEE arithmetic does.  pli's code tests for them instead,
each divisor before a division and each floating result after it, so
they are raised where PL/I (F) raises them, while they are enabled.  A FIXED BINARY result that exceeds 31 bits wraps
around without a condition (section 1.3.4).

The ATTENTION and PENDING conditions of later compilers are not taken.

### CHECK

A CHECK prefix on a PROCEDURE or BEGIN statement names variables,
labels and entries to watch in that block, as in PL/I (F); NOCHECK
with a list turns some of them off again in a block inside it.  CHECK
is raised for a variable after each statement that changes it
(assignment, GET, PUT STRING, READ INTO, an argument passed to a
procedure, and a DO's control variable at each value), for a label
before its statement runs, and for an entry before each call.  A
structure is checked member by member, an array as a whole.  The
standard action prints the name, and a variable's value
data-directed, on SYSPRINT (standard output), a blank line before it.  ON CHECK(name)
replaces that, and SIGNAL and REVERT CHECK(name) are taken.  ONCODE
is 511 for a variable, 510 for a label or entry.

```{.pli .run}
 (CHECK(TOTAL, NEXT)): WATCH: PROCEDURE OPTIONS(MAIN);
    DECLARE TOTAL FIXED BINARY(15) INITIAL(0), I FIXED BINARY(15);
    PUT SKIP LIST('START');
    DO I = 1 TO 3;
       TOTAL = TOTAL + I;
    END;
    ON CHECK(TOTAL) PUT SKIP LIST('TOTAL IS NOW', TOTAL);
    TOTAL = 0;
 NEXT: PUT SKIP LIST('DONE');
 END WATCH;
```

```{.output}

START

TOTAL=        1;

TOTAL=        3;

TOTAL=        6;

TOTAL IS NOW                    0

NEXT

DONE
```

A parameter, or a DEFINED or BASED variable, cannot be named in a CHECK
prefix.

## Enabling and disabling

CONVERSION, FIXEDOVERFLOW, OVERFLOW, UNDERFLOW and ZERODIVIDE are
enabled unless disabled.  SIZE, SUBSCRIPTRANGE, STRINGRANGE and
STRINGSIZE are disabled unless enabled.  The others are always
enabled.  A disabled condition is not raised: the program goes on
with whatever value results.

A condition prefix enables or disables conditions for one statement,
or for a whole block when it is on a PROCEDURE or BEGIN statement.
`NO` before the name disables it:

```{.pli .run}
SIZES: PROCEDURE OPTIONS(MAIN);
   DECLARE SMALL FIXED DECIMAL(3), BIG FIXED DECIMAL(7);
   ON SIZE BEGIN;
      PUT SKIP LIST('SIZE, ONCODE', ONCODE());
      GO TO NEXT;
   END;
   BIG = 12345;
   SMALL = BIG;
   PUT SKIP LIST('UNCHECKED:', SMALL);
   (SIZE): SMALL = BIG;
   PUT SKIP LIST('NOT REACHED');
NEXT:
END SIZES;
```

```{.output}

UNCHECKED:                 345
SIZE, ONCODE                       340
```

Without the prefix, SMALL keeps the last three digits.
`--prefix=c,...` on the command (section 2.4) enables conditions for
the whole program, which is the way to switch SUBSCRIPTRANGE checking
on for a test run without changing the source.

## ON, REVERT and SIGNAL

`ON condition unit` establishes an ON-unit: a single statement, or a
BEGIN block.  It takes effect when the ON statement runs, and lasts
until the block that ran it ends, or until another ON statement or a
REVERT for the same condition in that block.  A procedure called
from the block is covered by it too, unless it establishes its own.
`ON condition SYSTEM;` restores the standard system action, and `ON
condition SNAP ...` writes a line on standard error, naming the
condition and line, before the unit runs:

```{.pli .body .run stderr="pli: ZERODIVIDE SNAP at line 8 (ONCODE 320)"}
   DECLARE (A, B) FIXED BINARY(31);
   ON ZERODIVIDE SNAP BEGIN;
      PUT LIST('IN UNIT');
      STOP;
   END;
   A = 1; B = 0;
   A = A / B;
```

```{.output}
IN UNIT
```

`SIGNAL condition;` raises a condition as if it had occurred.  For a
disabled condition, SIGNAL does nothing.

```{.pli .run}
SCOPE: PROCEDURE OPTIONS(MAIN);
   ON ZERODIVIDE BEGIN;
      PUT SKIP LIST('OUTER ON-UNIT');
      GO TO DONE;
   END;
   CALL INNER;
DONE:
   PUT SKIP LIST('DONE');
INNER: PROCEDURE;
   DECLARE (X, Y) FLOAT DECIMAL(6);
   Y = 0;
   X = 1 / Y;
   PUT SKIP LIST('NOT REACHED');
END INNER;
END SCOPE;
```

```{.output}

OUTER ON-UNIT
DONE
```

## Leaving an ON-unit

An ON-unit ends either by reaching its end, a normal return, or by a
GO TO out of it.  What a normal return does depends on the condition:

| Condition | After a normal return |
|---|---|
| CONVERSION | the conversion is tried again, with ONSOURCE as the ON-unit left it |
| UNDERFLOW, STRINGSIZE, STRINGRANGE, ENDPAGE, CONDITION, the I/O conditions but ENDFILE | the program goes on after the point of interrupt |
| ENDFILE | the program goes on after the GET or READ |
| ERROR, FIXEDOVERFLOW, OVERFLOW, SIZE, ZERODIVIDE | an error: pli says so on standard error and ends the program |
| SUBSCRIPTRANGE | ERROR is raised |
| FINISH | the program ends |

The standard makes a normal return from the conditions in the fourth
row an error (G 6.5.3).  PL/I (F) goes on after most of them, and
after ERROR ends the program without a comment.  An ON-unit for one
of them should end with a GO TO, or with STOP.

A CONVERSION ON-unit can repair the bad characters by assigning to
the ONSOURCE pseudo-variable; the conversion is then tried again.  An
ON-unit that returns without changing ONSOURCE would loop for ever,
so pli raises ERROR instead (ONCODE 3799):

```{.pli .run}
REPAIR: PROCEDURE OPTIONS(MAIN);
   DECLARE TEXT CHARACTER(4) INITIAL('12X4'),
           N FIXED BINARY(31);
   ON CONVERSION BEGIN;
      PUT SKIP LIST('BAD:', ONSOURCE());
      PUT SKIP LIST('ONCODE', ONCODE());
      ONSOURCE() = '0';
   END;
   N = TEXT;
   PUT SKIP LIST('N =', N);
END REPAIR;
```

```{.output}

BAD:                    12X4
ONCODE                             612
N =                                  0
```

## Built-in functions for ON-units

| Built-in | Gives |
|---|---|
| ONCODE() | the code of the condition being handled, FIXED BINARY(31) |
| ONSOURCE() | the field being converted, for CONVERSION; also a pseudo-variable |
| ONCHAR() | the character of that field the conversion failed at; also a pseudo-variable, PL/I (F)'s |
| ONFILE() | the name of the file, for an I/O condition |
| ONKEY() | the key, for KEY and a keyed operation's other conditions |
| DATAFIELD() | the field GET DATA could not take, for NAME |

PL/I (F)'s ONLOC is not taken.

## The standard system action

Without an ON-unit, a condition's standard system action runs.  For
the conditions whose normal return is an error, it writes a comment
on standard error, raises ERROR, and ERROR's system action raises
FINISH and ends the program with exit status 1:

```
pli: ZERODIVIDE condition raised at line 25 (ONCODE 320)
```

The line is the source line.  The other
conditions' system actions:

- ENDFILE, KEY, RECORD, TRANSMIT and UNDEFINEDFILE: the comment, then
  ERROR, as above.
- ENDPAGE: a new page, and the output goes on.
- UNDERFLOW, STRINGRANGE, STRINGSIZE, NAME and CONDITION: the comment,
  and the program goes on.
- STORAGE: the comment, then FINISH, and the program ends with exit
  status 1.

An ON-unit for ERROR runs before the program ends, and can tidy up,
print what it knows, or set the exit status:

```{.pli .compile}
LAST: PROCEDURE OPTIONS(MAIN);
   DECLARE PLIRETC BUILTIN;
   ON ERROR BEGIN;
      ON ERROR SYSTEM;
      PUT SKIP LIST('FAILED WITH ONCODE', ONCODE());
      CALL PLIRETC(16);
      STOP;
   END;
   CALL PROCESS;
PROCESS: PROCEDURE;
   SIGNAL ERROR;
END PROCESS;
END LAST;
```

`ON ERROR SYSTEM;` inside the unit keeps an error in the unit itself
from calling it again.

## Dumps and checkpoints

PL/I (F)'s dump calls, IHEDUMC, IHEDUMJ, IHEDUMP and IHEDUMT, and the
later compilers' PLIDUMP, are taken.  An IHEDUM name is declared
ENTRY; PLIDUMP is declared BUILTIN or ENTRY, or is not declared.
SLOW-32 has no storage dump that would mean anything: a dump is what
the run time knows -- the dump's number or title, the line it was
called from, the ON-units established, latest first, and the files
open -- written to the dataset PL1DUMP (PLIDUMP's to PLIDUMP), host
files of those names unless `DD_PL1DUMP` or `DD_PLIDUMP` names others
(section 2.6):

| Call | After the dump |
|---|---|
| `IHEDUMC(n)`, `IHEDUMJ(n)` | the program goes on |
| `IHEDUMP(n)`, `IHEDUMT(n)` | the program ends, as an ABEND ends it: no FINISH, exit status 1 |
| `PLIDUMP(options, title)` | goes on, or ends with `S` or `E` |

The number n is optional.  PLIDUMP's options are IBM's letters: `T`
the calling trace (none is kept), `F` the files, `S` or `E` end the
program, `C` go on; `NT` and `NF` leave the trace or files out.
A dump that cannot be written ends the program with a comment on
standard error and exit status 1, as F's ends with U3000.

```{.pli .run status="1" stderr="IHEDUMT ends the program at line 6"}
TRACE: PROCEDURE OPTIONS(MAIN);
   DECLARE (IHEDUMC, IHEDUMT) ENTRY;
   ON CONVERSION SYSTEM;
   CALL IHEDUMC(1);
   CALL PLIDUMP('NTF C', 'AFTER THE FIRST');
   CALL IHEDUMT(2);
   PUT LIST('NOT REACHED');
END TRACE;
```

```{.output}
```

It leaves PL1DUMP holding

```
PL/I DUMP 1, IHEDUMC at line 4
  calling trace: none kept
  ON-units established, the latest first:
    CONVERSION SYSTEM
  files open:

PL/I DUMP 2, IHEDUMT at line 6
  calling trace: none kept
  ON-units established, the latest first:
    CONVERSION SYSTEM
  files open:
```

and PLIDUMP the dump with the title.

No checkpoint is taken.  IHECKPS and PLICKPT set their code argument
(the fourth) to what PL/I (F) returns when the checkpoint data set's
DD is missing, since SLOW-32 has no checkpoint data set: 12 when the ddname is left empty, so SYSCHK, and 8 when
one is named.  IHECKPT, IHERESN and PLICANC do nothing.  IHEREST and
PLIREST end the program with a comment on standard error and exit
status 1,
as F's end it (U4092) when no restart can be made.
