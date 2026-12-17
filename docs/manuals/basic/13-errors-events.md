# Errors and events {#errors-events}

Two things can interrupt a program between the statements it wrote: an
error in one of them, and an event, such as a key or a tick of the clock.
For both, the program can name lines of its own to run.

## ON ERROR GOTO {#on-error}

```
ON ERROR GOTO label
ON ERROR GOTO 0
```

After `ON ERROR GOTO label`, an error does not stop the program.  It goes to
*label*, where the program's **error handler** begins.  The handler ends with
`RESUME`, which goes back.

```{.basic .run}
ON ERROR GOTO trouble
INPUT "Divide 100 by"; n
PRINT 100 \ n
PRINT "done"
END

trouble:
PRINT "That is error"; ERR
RESUME NEXT
```

```{.input}
0
```

```{.output}
Divide 100 by? 0
That is error 11 
done
```

*label* is a label or a line number of the main program, also when the
`ON ERROR` is in a procedure.  There is one handler at a time: another `ON
ERROR GOTO` replaces it, and `ON ERROR GOTO 0` takes it away.  Put `END`
before the handler, or the program runs into it.

`ON ERROR RESUME NEXT` and `ON LOCAL ERROR` are not in QBasic, nor here.

### In the handler {#in-handler}

While the handler runs, up to its `RESUME`:

- another error stops the program, with that error's message;
- events wait (section \ref{event-traps});
- `ON ERROR GOTO` another label names the handler for the next error;
- `ON ERROR GOTO 0` stops the program with the message of the error being
  handled.  A handler uses it for the errors it does not expect:

```{.basic .run status="1"}
ON ERROR GOTO handler
OPEN "missing.dat" FOR INPUT AS #1
PRINT 1 \ 0
END

handler:
IF ERR = 53 THEN PRINT "No file, going on": RESUME NEXT
ON ERROR GOTO 0
```

```{.output}
No file, going on
Error in line 8: Division by zero
```

A handler that reaches the end of the program ends it.

## RESUME {#resume}

| | goes on at |
|---|---|
| `RESUME` or `RESUME 0` | the statement that failed, which runs again |
| `RESUME NEXT` | the statement after it |
| `RESUME label` | *label*, in the main program |

`RESUME` is for a handler that has put right what was wrong:

```{.basic .run}
ON ERROR GOTO bigger
size = 0
PRINT "one part is"; 12 \ size
END

bigger:
size = size + 4
RESUME
```

```{.output}
one part isone part is 3 
```

The whole statement runs again, which is why the text is printed twice.
Without a limit on the tries, `RESUME` can go round for ever.

`RESUME` with no error being handled is error 20, `RESUME without error`.  It
is an error like any other, and a handler gets it.  In a `SUB`, a `FUNCTION`
or a `DEF FN`, `RESUME` is refused before the program runs.

### Where RESUME NEXT goes {#resume-next}

"The statement after" is the next one in the line, or in the next line.
What the failed statement had done already stays done: a `PRINT` has
written the items before the bad one, and an assignment has not been made.
For a statement that decides where the program goes:

| the error is in | `RESUME NEXT` goes to |
|---|---|
| the condition of `IF`, `ELSEIF` | the first statement after `THEN` |
| the condition of `IF c THEN 100` | the statement after the `100` |
| the condition of `WHILE`, `DO` | the first statement of the loop |
| the condition of `LOOP` | the statement after the loop |
| the value of `SELECT CASE` | the statement after `END SELECT` |
| a test of a `CASE` | the first statement of that `CASE` |
| `FOR`'s start, limit or step | the first statement of the loop |

So an `IF`, `WHILE` or `DO` whose condition fails goes on into its body, even
for `DO UNTIL`.  If that is not wanted, work the value out first, in a
statement of its own.  A `FOR` that failed has set neither its counter nor
its step, and its loop may never end.

## ERR, ERL and ERROR {#err-erl}

`ERR` is the number of the error, and 0 before any and after a `RESUME`.
`ERL` is the line number of the statement that failed, or of the last line
before it that has one; 0 if none has.  `ERL` stays after a `RESUME`.

```{.basic .run}
10 ON ERROR GOTO 100
20 PRINT SQR(-4)
30 PRINT 30000 + 30000
PRINT LEFT$("abc", -1)
PRINT "now"; ERR; ERL
END
100 PRINT "error"; ERR; "at"; ERL
RESUME NEXT
```

```{.output}
error 5 at 20 
error 6 at 30 
error 5 at 30 
now 0  30 
```

A line number above 65529 is a label like any other, but `ERL` does not
count it.

`ERROR n` makes error *n*, from 1 to 255.  A program uses it to try out its
handler, or with a number that BASIC does not use for an error of its own:

```{.basic .run}
DECLARE SUB withdraw (amount!)
DIM SHARED balance
ON ERROR GOTO handler
balance = 50
withdraw 20
withdraw 80
PRINT "balance"; balance
END

handler:
IF ERR = 200 THEN PRINT "not enough": RESUME NEXT
ON ERROR GOTO 0

SUB withdraw (amount)
  IF amount > balance THEN ERROR 200: EXIT SUB
  balance = balance - amount
END SUB
```

```{.output}
not enough
balance 30 
```

Another *n* is error 5, or error 6 when an `INTEGER` cannot hold it.
Without a handler the program stops with the number's message, or with
`Unprintable error` for a number that has none.

`ERDEV` and `ERDEV$` tell of a failed device in QBasic.  Here they are always
0 and the empty string.

## Errors in procedures {#procedure-errors}

A handler serves the whole program.  For an error in a `SUB` or `FUNCTION`
the handler runs, and `RESUME` and `RESUME NEXT` go back into the procedure.
`RESUME label` leaves the procedure, and every procedure that called it, for
the label in the main program.

The handler is the main program's, so it sees the main program's variables
and not the procedure's.  What a procedure has to know is passed through a
`SHARED` variable:

```{.basic .run}
DECLARE FUNCTION there% (f$)
ON ERROR GOTO note
IF there%("nofile.dat") THEN PRINT "yes" ELSE PRINT "no"
END

note:
failed = ERR
RESUME NEXT

FUNCTION there% (f$)
  SHARED failed
  failed = 0
  OPEN f$ FOR INPUT AS #1
  IF failed = 0 THEN there% = -1: CLOSE #1
END FUNCTION
```

```{.output}
no
```

Error 28, `Out of stack space`, in a procedure stops the program even with a
handler, as it does in QBasic.

## The error numbers {#error-numbers}

These are the errors that a running program can meet.

| | | | |
|---|---|---|---|
| 2 | Syntax error (in `DATA`) | 52 | Bad file name or number |
| 3 | RETURN without GOSUB | 53 | File not found |
| 4 | Out of DATA | 54 | Bad file mode |
| 5 | Illegal function call | 55 | File already open |
| 6 | Overflow | 56 | FIELD statement active |
| 7 | Out of memory | 58 | File already exists |
| 9 | Subscript out of range | 59 | Bad record length |
| 10 | Duplicate definition | 61 | Disk full |
| 11 | Division by zero | 62 | Input past end of file |
| 13 | Type mismatch | 63 | Bad record number |
| 20 | RESUME without error | 64 | Bad file name |
| 28 | Out of stack space | 67 | Too many files |
| 40 | Variable required | 68 | Device unavailable |
| 50 | FIELD overflow | 73 | Advanced feature unavailable |
| 51 | Internal error | 75 | Path/File access error |
| 74 | Rename across disks | 76 | Path not found |

An error of `READ` leaves the value where it is, so the next `READ` gets it
again.  After error 2, read it into a string to pass over it.

## Event traps {#event-traps}

An event trap runs a subroutine of the main program when something happens.

| | the event | *n* |
|---|---|---|
| `ON TIMER(n) GOSUB label` | *n* seconds have passed, again and again | 1 to 86400 |
| `ON KEY(n) GOSUB label` | key *n* was pressed | section \ref{key-traps} |
| `ON PLAY(n) GOSUB label` | fewer than *n* notes are left to play | 1 to 32 |
| `ON PEN GOSUB label` | the light pen | |
| `ON STRIG(n) GOSUB label` | a joystick's button | 0, 2, 4 or 6 |

There is no light pen and no joystick, so the last two never happen.

`ON` only names the subroutine.  The trap has to be turned on:

| | |
|---|---|
| `TIMER ON` | the event runs the subroutine |
| `TIMER OFF` | the event is not noticed |
| `TIMER STOP` | the event is remembered, and runs the subroutine at the next `TIMER ON` |

`KEY(n)`, `PLAY`, `PEN` and `STRIG(n)` take the same three words.  `KEY(0)`
is all the keys.  At the start every trap is off.  `ON TIMER(n) GOSUB 0`
takes the subroutine away.

```{.basic .run}
ON TIMER(1) GOSUB tick
TIMER ON
start = TIMER
DO
LOOP UNTIL TIMER - start > 3.5
TIMER OFF
PRINT "ticks:"; ticks
END

tick:
ticks = ticks + 1
RETURN
```

```{.output}
ticks: 3 
```

### When the subroutine runs {#trap-when}

The program looks for events between statements, never in the middle of one.
An `INPUT` that waits, for example, holds them all until it is answered.
`SLEEP` is the exception: an event whose trap is on ends it, so `SLEEP` in a
loop waits for events without using the processor.

The subroutine can run while a procedure is going.  It is the main
program's, and sees the main program's variables.

While it runs, its own trap is stopped: an event then is remembered, once,
and runs it again after its `RETURN`.  The `RETURN` turns the trap on again,
even if the subroutine said `STOP`.  A subroutine that should run only once
says `OFF`.  While an error handler runs, every trap is stopped.

`RETURN label` goes to *label* in the main program and does not come back to
what was interrupted.

### Keys {#key-traps}

| *n* | the key |
|---|---|
| 1 to 10 | F1 to F10 |
| 11, 12, 13, 14 | up, left, right, down |
| 15 to 25 | keys the program names |
| 30, 31 | F11, F12 |

`KEY n, CHR$(shift) + CHR$(scan)` names key 15 to 25.  *scan* is the key's
number on the PC's keyboard: 1 is Esc, 2 to 11 are `1` to `0`, 16 to 25 are
`Q` to `P`, 30 to 38 are `A` to `L`, 44 to 50 are `Z` to `M`, 57 is the space
bar.  *shift* is 0 for the key alone and 1, 2 or 3 for it with Shift.

```
KEY 15, CHR$(0) + CHR$(1)
ON KEY(15) GOSUB leave
KEY(15) ON
```

A trapped key goes to its subroutine only, and `INKEY$` does not get it.

## Differences from QBasic {#event-differences}

- After an error in a `CASE` test, a plain `RESUME` does the whole `SELECT
  CASE` again.  QBasic does the test again, but has lost the value.
- After Overflow in a `NEXT`, the counter has its last good value.  In
  QBasic it has wrapped round, to a negative number for an `INTEGER`.
- Keys come from a terminal, which does not tell of Ctrl, Alt or Caps Lock:
  only Shift counts in `KEY`'s first character.
- `ERR = 5`, which QBasic refuses, is refused here too, but `ERR` in a `DIM`,
  an `INPUT` or a `FOR` is refused by `s32bc` alone.
