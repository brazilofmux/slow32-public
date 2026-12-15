# Services

This chapter covers what a program asks of the system around it: the
return code that becomes its exit status, events and WAIT, and DELAY.
The other services have their own sections: the program's arguments
in section 2.6.1, the dump and checkpoint calls in section 8.7,
DISPLAY in section 9.7, and sorting in section 10.5.

## Other languages

On MVS, PLI370 calls routines in assembler, and system services, that
use the standard OS linkage, declared `ENTRY OPTIONS(ASSEMBLER)`.
SLOW-32 has no such linkage for a PL/I program to call through, and
pli refuses the declaration:

```{.pli .body .refuse expect="is MVS's linkage: pli370 takes it, not SLOW-32"}
   DECLARE ASMADD ENTRY OPTIONS(ASSEMBLER);
   CALL ASMADD;
```

A SLOW-32 program is PL/I throughout: its procedures and packages are
compiled by pli and linked with libpli, pli's run time (section 2.2).

## The return code

`CALL PLIRETC(n)` sets the program's return code, n converted to
FIXED BINARY(31), and `PLIRETV()` returns it, 0 until something sets
it.  When the program ends normally, by its END, a RETURN from the
main procedure, or STOP, the return code is its exit status.  The
host keeps what it keeps of that, commonly the low eight bits, so
keep return codes from 0 to 255; IBM's convention of 0, 4, 8, 12 and
16 fits:

```{.pli .body .run status="4"}
   DECLARE (PLIRETC, PLIRETV) BUILTIN;
   PUT LIST('BEFORE', PLIRETV());
   CALL PLIRETC(4);
   PUT SKIP LIST('AFTER', PLIRETV());
```

```{.output}
BEFORE                               0
AFTER                                4
```

A program ended by a condition's system action has exit status 1,
whatever the return code (section 8.6).  An ON-unit for ERROR can set
another with PLIRETC and end with STOP.

PLIRETC and PLIRETV are IBM's.  Declared BUILTIN, or not declared at
all, they are pli's; `--strict` refuses them.

## Events

An EVENT variable records whether something has happened: it is
complete or incomplete, and has a status, a FIXED BINARY(15) value, 0
for normal.  An event is incomplete, with status 0, when its storage
is allocated; it may be AUTOMATIC, STATIC, BASED or CONTROLLED, and a
member of a structure or an element of an array, but it takes no
INITIAL.

| Built-in | Gives, or as a pseudo-variable sets |
|---|---|
| `COMPLETION(e)` | `'1'B` when e is complete, else `'0'B` |
| `STATUS(e)` | e's status |

`E = F;` assigns one event both of another's values; an event is
assigned nothing else.  `WAIT(e1, e2, ...);` waits until every event
named is complete, and `WAIT(e1, e2, ...) (n);` until n of them are:

```{.pli .body .run}
   DECLARE (E, F) EVENT;
   PUT LIST(COMPLETION(E), STATUS(E));
   COMPLETION(E) = '1'B;
   STATUS(E) = 7;
   WAIT(E);
   F = E;
   PUT SKIP LIST(COMPLETION(F), STATUS(F));
```

```{.output}
'0'B                            0
'1'B                            7
```

A record statement's EVENT option (section 10.1) and DISPLAY's
(section 9.7) make an event active until a WAIT for it, which then
raises the conditions the statement met.  An active event may not be
given a completion or another event's values: ERROR, ONCODE 3904 and
3906.

On MVS, a WAIT goes on until another task, or the system, completes
the events.  A SLOW-32 program is one task, and nothing else will
complete an event: a WAIT that finds too few complete, once it has
completed the statements' events it names, raises ERROR, ONCODE 3900:

```{.pli .body .run status="1" stderr="ONCODE 3900): WAIT on an inactive and incomplete event"}
   DECLARE E EVENT;
   WAIT(E);
   PUT LIST('NOT REACHED');
```

```{.output}
```

PL/I (F)'s tasking -- `CALL p TASK`, the TASK attribute, PRIORITY,
and EVENT on a CALL -- is not taken, and is refused by name:

```{.pli .body .refuse expect="attaches a task -- IBM's multitasking, not supported"}
   DECLARE E EVENT;
   CALL W TASK EVENT(E);
W: PROCEDURE;
END W;
```

EVENT, WAIT, COMPLETION and STATUS are IBM's; `--strict` refuses
them.

## DELAY

`DELAY(n);` suspends the program for n milliseconds, none when n is 0
or less.  n is converted to an integer.  On SLOW-32 it is the
emulator's sleep: the program uses no time while it waits, and, being
one task, does nothing else either.

```{.pli .body .run}
   PUT LIST('WAITING A TENTH OF A SECOND');
   DELAY(100);
   PUT SKIP LIST('DONE');
```

```{.output}
WAITING A TENTH OF A SECOND
DONE
```

DELAY is IBM's; `--strict` refuses it.
