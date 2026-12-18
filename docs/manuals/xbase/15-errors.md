# Errors

An error is something a statement cannot do: a value of the wrong type,
a file that is not there, a name that names nothing.  The two programs
meet one in the two dialects' ways.  The interpreter is dBASE III PLUS
1.1: it reports the error, asks whether to cancel the program, and
gives `ON ERROR` the error's number and message as dBASE III numbers
and words them, each held to dBASE's own output (`test_dbase3_errors`
in `xbase/tests`).  A compiled program is CA-Clipper 5.2: the error is
an object, given to the error block that `ERRORBLOCK()` sets, and the
default block, CA's `DefError`, reports it and ends the program.  Both
programs take both dialects' tools -- `ON ERROR` in a compiled
program, `ERRORBLOCK()` and `BEGIN SEQUENCE` in the interpreter -- and
the sections below say where they differ.

## The interpreter's report {#report}

An error in a program is reported as dBASE III reports it: the
message, a `?` under the place in the line where the error was found,
the line, a line for each program the error was called from, and a
question.

```{.xbase .run .interp}
? "one"
x = 1 + "a"
? "two", TYPE("x")
```

```{.input}
I
```

```{.output}
one
Data type mismatch.
            ?
x = 1 + "a"
Called from - ex.prg
Cancel, Ignore, or Suspend? (C, I, or S) Ignore
two U
```

The answer is a key.  `C`, or Enter, cancels the program: every
program DOne is left, and the dot prompt comes back.  `I` ignores the
error: the line has done nothing (`x` was never made) and the next
one runs.  `S` suspends the program at the dot prompt, where `RESUME`
goes on with the next line and `CANCEL` ends it ([chapter
2](02-using.md#messages)).

The `?` is where dBASE III puts it for an error found at the end of a
line, one place past it: a missing argument, a condition that is not
logical, a file that is not there.  dBASE puts it after the
expression that failed when it found the error in the middle of a
line; the interpreter puts it at the end there too.  An unknown
command word is marked at the start of the line, as dBASE marks it.
At the dot prompt an error is reported with the message, the `?` and
the line, and no question; dBASE III's offer of help, "Do you want
some help? (Y/N)", is not made.

A line in error writes nothing: `?` checks the whole of its list
before it starts its new line, as dBASE III does, so that
`? "a", 1 + "x"` writes neither the `a` nor the line.

## ERROR() and MESSAGE() {#numbers}

`ERROR()` is the number of the last error, and `MESSAGE()` its
message; both are dBASE III's functions, which keep the error until the
next one.  The numbers and the words are dBASE III's, in both programs:

| `ERROR()` | `MESSAGE()` |
|------:|----------------------------------------------------|
| 1 | File does not exist. |
| 3 | File is already open. |
| 4 | End of file encountered. |
| 5 | Record is out of range. |
| 7 | File already exists. |
| 8 | Unbalanced parenthesis. |
| 9 | Data type mismatch. |
| 10 | Syntax error. |
| 11 | Invalid function argument. |
| 12 | Variable not found. |
| 13 | ALIAS not found. |
| 15 | Not a dBASE database. |
| 16 | \*\*\* Unrecognized command verb. |
| 17 | Cannot select requested database. |
| 26 | Database is not indexed. |
| 31 | Invalid function name. |
| 35 | Unterminated string. |
| 36 | Unrecognized phrase/keyword in command. |
| 37 | Not a Logical expression. |
| 38 | Beginning of file encountered. |
| 39 | Numeric overflow (data was lost). |
| 42 | CONTINUE without LOCATE. |
| 96 | Mismatched DO WHILE and ENDDO. |
| 106 | Invalid index number. |
| 107 | Invalid operator. |

and the execution errors of [the section below](#execution), 57 to
63 and 88.  An error dBASE III has no words for -- an array's index
out of bounds, a call too deep -- keeps the interpreter's own message,
with a period, and a number of its own.

An operator given an operand it cannot take is one of two errors, by
dBASE III's rule: 107, "Invalid operator.", when the type of the left
operand has no such operator at all (a string divided, a logical
added), and 9, "Data type mismatch.", when it
has the operator and the right operand is of another type (a number
plus a string).  `+` and `-` are operators of numbers, strings and
dates; `*`, `/`, `^` and `**` of numbers; the comparisons of
numbers, strings and dates (and here of logicals, as below); `$` of
strings; `.AND.`, `.OR.` and `.NOT.`
of logicals.

```{.xbase .run .interp}
ON ERROR ? "error", ERROR(), MESSAGE()
? "a" / 2
? 2 * "a"
? .T. + 1
? 1 + .T.
ON ERROR
```

```{.output}
error        107 Invalid operator.
error          9 Data type mismatch.
error        107 Invalid operator.
error          9 Data type mismatch.
```

A few things dBASE III calls errors are not errors here.  Logical
values compare, `.F.` before `.T.`, as they do in Clipper; `.AND.` and
`.OR.` do not look at an operand they do not need, so `.T. .OR. 1` is
`.T.` where dBASE III calls the `1` a type mismatch; and `STR()` takes
a width past dBASE's 19, and a string may be longer than its 254
characters ([chapter 4](04-data.md)).

## ON ERROR {#on-error}

```
ON ERROR command
ON ERROR
```

sets a command to run in place of the report, whenever an error is
met; `ON ERROR` alone turns it off.  The command is most often `DO` of
a procedure, which then runs before the program goes on with the line
after the one in error.  An error inside the procedure is reported,
not handled again.

```{.xbase .run}
ON ERROR DO trap
USE nofile
? 1 + "a"
? "after"
ON ERROR

PROCEDURE trap
? "error", ERROR(), MESSAGE()
RETURN
```

```{.output}
error          1 File does not exist.
error          9 Data type mismatch.
after
```

In the interpreter, `RETRY` in the procedure runs the line in error
again, where `RETURN` goes on after it.  dBASE III's way of repairing
an error is that: the procedure puts right what was wrong, and asks
for the line once more.

```{.xbase .run .interp}
PUBLIC tries
tries = 0
ON ERROR DO again
USE nofile
? "after", tries
ON ERROR

PROCEDURE again
tries = tries + 1
? "try", tries, MESSAGE()
IF tries < 3
   RETRY
ENDIF
RETURN
```

```{.output}
try          1 File does not exist.
try          2 File does not exist.
try          3 File does not exist.
after          3
```

Clipper 5.2 has no `ON ERROR`; a compiled program takes it all the
same, with the numbers above, but not `RETRY`, which compiled code
cannot do: the compiler refuses it.  The error block's way of asking
for the line again is [below](#retry).

## Execution errors {#execution}

Some functions given an argument out of their range report dBASE III's
execution error and go on: the message, on a line of its own, and a
value the function makes of what it was given.  There is no question,
and the program does not stop.

| `ERROR()` | The message | The value |
|----:|-------------------------------------------|--------------------------|
| 57 | `CHR() : Out of range.` | the character of the code modulo 256 |
| 58 | `LOG() : Zero or negative.` | no number |
| 59 | `SPACE() : Too large.` | 254 blanks, past 65,535 |
| 60 | `SPACE() : Negative.` | `""` |
| 61 | `SQRT() : Negative.` | no number |
| 62 | `SUBSTR() : Start point out of range.` | `""` |
| 63 | `STR() : Out of range.` | `""`, for decimals past 15 or the width |
| 88 | `REPLICATE(): String too large.` | `""`, past 65,535 |

A value that is no number is shown as asterisks, as wide as the number
would have been, and is equal to nothing.  Under `ON ERROR` the line
finishes first, its value written, and then the handler runs.

```{.xbase .run .interp}
x = SQRT(-4)
? "x", x, x = 0
c = CHR(300)
? "c", ASC(c)
? "done"
```

```{.output}
***Execution error on SQRT() : Negative.

x ******** .F.
***Execution error on CHR() : Out of range.

c   44
done
```

A compiled program has Clipper's functions, which call none of these
an error: `SQRT()` of a negative number is 0, `CHR(300)` is `CHR(44)`,
and the others are what [chapter 12](12-functions.md) gives.

## A command with no table {#no-table}

A command that needs a table, run when no table is open in the
current work area, asks for one, as dBASE III does, whether or not
`ON ERROR` is set:

```{.xbase .run .interp}
CLOSE DATABASES
LIST
? "after"
```

```{.input}

```

```{.output}
No database is in USE. Enter file name: 
after
```

An empty answer passes over the command.  A name opens that table, as
`USE` would, and the command then runs on it.  A compiled program has
Clipper's error instead, `DBCMD/2001`, "Work area not in use".

## The error block {#errorblock}

In a compiled program every error is an object of Clipper's class
`Error`, given to the block that `ERRORBLOCK()` set.  The block's value
says what happens next.  Unless a program sets its own, the block is
CA's `DefError`, which reports the error, as [chapter
2](02-using.md#messages) shows, and ends the program with the exit
status 1.  The interpreter has the class and the function too, for a
program that uses them in either dialect.

```
ERRORBLOCK([block]) -> the block it replaces
```

The object's instance variables are Clipper's:

| Variable | What it holds |
|----------------|----------------------------------------------------|
| `genCode` | the kind of error, one of Clipper's `EG_` numbers |
| `subSystem` | the part that found it: `BASE`, `DBCMD`, `DBFNTX` |
| `subCode` | the number within that part: 1081 for `+` |
| `description` | the error in words: `Argument error` |
| `operation` | the operator, function or name: `+`, `NOSUCH` |
| `args` | the operands, an array, or `NIL` |
| `filename` | the file of a file error |
| `osCode` | the operating system's error, or 0 |
| `severity` | 2, Clipper's `ES_ERROR` |
| `canRetry` | whether the block may return `.T.` |
| `canDefault` | whether it may return `.F.` |
| `canSubstitute` | whether it may return a value of its own |
| `tries` | how often this error has been retried |
| `cargo` | anything the program puts there |

```{.xbase .run .compiled}
LOCAL e
ERRORBLOCK({|o| BREAK(o)})
BEGIN SEQUENCE
   x := 1 + "a"
RECOVER USING e
   ? e:subSystem, e:subCode, e:description, e:operation
   ? e:genCode, e:severity, e:args[1], e:args[2]
   ? e:canRetry, e:canSubstitute, e:canDefault
END
BEGIN SEQUENCE
   USE nofile
RECOVER USING e
   ? e:subSystem, e:subCode, e:description, e:filename
   ? e:genCode, e:canRetry, e:canDefault
END
```

```{.output}
BASE       1081 Argument error +
         1          2          1 a
.F. .T. .F.
DBFNTX       1001 Open error nofile.dbf
        21 .T. .T.
```

### BREAK from the block {#break}

`BREAK(e)` in the block leaves the statement for the `RECOVER` of the
`BEGIN SEQUENCE` it stands in ([chapter 6](06-control.md#sequence)),
with the error as the `USING` variable's value: the usual way to
handle an error around a few lines.  The block that was in force
before is put back with the value `ERRORBLOCK()` returned when it was
replaced.  Without a block that breaks, an error inside a sequence in
a compiled program is the default block's, which ends the program, as
in Clipper; the interpreter goes to the sequence's `RECOVER` on its
own.

### Returning from the block {#retry}

A block that returns does as its value says:

- `.T.`, when `canRetry` is true: the operation is tried again -- a
  file opened again, a name looked for again;
- `.F.`, when `canDefault` is true: the operation does its default,
  most often nothing, and the program goes on;
- any other value, when `canSubstitute` is true: that value is the
  result of the operation that failed.

```{.xbase .run .compiled}
LOCAL b := ERRORBLOCK({|e| repair(e)})
? "v", undefd
? "q", 10 / 0
ERRORBLOCK(b)

FUNCTION repair(e)
   IF e:genCode == 14       // a variable that does not exist
      PUBLIC undefd := 42
      RETURN .T.
   ENDIF
   RETURN 0                 // anything else: 0 in its place
```

```{.output}
v         42
q          0
```

## Errors at compile time {#compiling}

The compiler refuses what Clipper's compiler refuses before a program
runs, with Clipper's number: a statement with text its expression does
not take (C2001), a word that is no command (C2005), a string the line
ends inside (C2007), and a block left open or closed twice.

```{.xbase .refuse expect="error C2005: statement not recognized: FOO BAR"}
? "before"
FOO BAR
```

```{.xbase .refuse expect="error C2001: syntax error: x := 1 +"}
x := 1 +
```

The interpreter, which reads a line when it comes to it, reports the
same lines when they run.  A function that is not there is found by
neither before the call: Clipper's linker would refuse it, and here
the call is the run-time error BASE/1001, `Undefined function`.
