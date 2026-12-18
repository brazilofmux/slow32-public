# Using SLOW-32 xBase

This chapter says how the interpreter and the compiler are run, what
their messages look like, and the status each leaves.

## Running a program {#running}

In the container `slow32:xbase` the interpreter runs a program at its
dot prompt:

```
xbase
. DO report
. QUIT
```

A compiled program is made by one command and run by another:

```
s32xbc report.prg
s32run report.s32x
```

Both work in the current directory: the program's `.prg` files, and the
tables, indexes and other files it opens, are the ones there, and the
files it makes are made there.

In a tree of the project, the interpreter is `xbase/xbase.s32x`, run by
an engine, and `xbc/compile-prg.sh` is the compiler:

```
tools/emulator/slow32-fast -q xbase/xbase.s32x
xbc/compile-prg.sh report.prg report.s32x
tools/dbt/slow32-dbt report.s32x
```

## The interpreter {#interpreter}

`xbase` takes no arguments.  It shows its name and the dot prompt, and
runs each command it is given, until `QUIT` or the end of its input:

```
SLOW-32 xBase
xBase interpreter 1.0

. ? 6 * 7
        42
. QUIT
```

`DO name` runs the program `name.prg` (`NAME.PRG` too), and `DO name
WITH a, b` passes it arguments for its `PARAMETERS` (chapter 7).  When
the program ends, or `RETURN`s from its top level, the dot prompt comes
back; `QUIT` in a program ends the interpreter, and `CANCEL` ends the
program.

With a terminal, the interpreter has the whole screen, as dBASE III
had: the dot prompt is on the bottom line, `@ ... SAY` writes where it
is told and the editing keys work (chapter 13).  Without one, as when
its input is a file,

```
xbase < commands.txt > listing.txt
```

it reads a line at a time and writes a stream: what `@ ... SAY` writes
comes out in the order it is written.  This is how the examples in this
manual are run:

```
SET TALK OFF
DO ex
QUIT
```

`SET TALK OFF` is there because the interpreter, as dBASE III, starts
with `TALK` on, and reports what many commands do (chapter 16).

Two variables of the environment change what the interpreter does:

`XBASE_PRN`
:   The file the printer writes to, when `SET PRINTER TO` names none
    (default `PRN.TXT`; chapter 14).

`XBASE_WIDTHS=clipper`
:   Numbers are shown as Clipper shows them, not as dBASE III does
    (chapter 5).  The interpreter then prints what a compiled program
    prints, which is how the compiler's tests compare the two.

## The compiler {#compiler}

```
s32xbc main.prg [out.s32x] [more.prg ...]
```

`s32xbc` compiles `main.prg` and every other `.prg` named after it into
one program, `main.s32x` in the current directory unless a name ending
in another extension follows `main.prg`.  It writes C and has stage08
cc, the self-hosted C compiler, compile it; in a tree,
`compile-prg.sh` has clang compile it unless `XBC_CC=stage08`.

The program's procedures and functions are compiled with it: those of
the files named, those of a file `SET PROCEDURE TO` names, and the
program of a `DO name` whose `name.prg` is beside `main.prg` when it is
compiled.  A `DO` of a file that was not there is not an error: at run
time the compiled program reads that `.prg` and has the interpreter run
it.

A compiled program starts in one of two places:

- At the first statement of `main.prg`, when it has statements before
  its first `PROCEDURE` or `FUNCTION`.  This is a dBASE III program, a
  main program with procedures after it.
- At the first procedure or function of `main.prg`, when the file is
  only procedures and functions.  This is Clipper's way.

The words after the program's name on the command line are its
arguments, each a string:

```
s32run report.s32x 2026 December
```

passes `"2026"` and `"December"` to the main program's `PARAMETERS`, or
to the first procedure's, and `PCOUNT()` says how many there were.  A
parameter with no word is `NIL`.

## Messages {#messages}

The compiler reports a structure that does not close, and stops; it
writes no program:

```
report.prg: unclosed block
report.prg:12: ENDIF without IF
```

Everything else is found when the program runs, under both programs:
a command that is not one, an expression that is not, a function that
does not exist.  A line that is never run is never reported.

### Errors under the interpreter

An error in a program is shown as dBASE III shows it: the message, a
`?` under the place in the line where it was found, the line, the
programs that called it, and a question:

```{.xbase .run .interp}
? "before"
x = NOSUCHFN(1)
? "after"
```

```{.input}
C
```

```{.output}
before
Invalid function name.
                ?
x = NOSUCHFN(1)
Called from - ex.prg
Cancel, Ignore, or Suspend? (C, I, or S) Cancel
Do cancelled
```

The answer is a key: `C` (or Enter) cancels the program and goes back
to the dot prompt, `I` goes on with the next line as if the one in
error had not been there, and `S` suspends the program, so that
commands can be typed at the dot prompt before `RESUME` takes it up
again.  Without a terminal the key is read from the input, and other
keys are passed over; at the end of the input the program is
cancelled.  The messages are dBASE III's words, and [chapter
15](15-errors.md) lists them with their numbers.

An error in a command typed at the dot prompt is shown the same way,
without the question, and the prompt comes back:

```
. FROB
*** Unrecognized command verb.
 ?
FROB
.
```

### Errors in a compiled program

A compiled program reports an error as Clipper's default error handler
does, and ends:

```{.xbase .run .compiled status="1"}
? "before"
x = NOSUCHFN(1)
? "after"
```

```{.output}
beforeError BASE/1001  Undefined function: NOSUCHFN (Quit) 
```

With a terminal the message is in a box in the middle of the screen.
Without one it is written as it is here, where the program's output
reached, with the choices after it in parentheses, and to the standard
error
with the procedure and line it was found in:

```
Error BASE/1001  Undefined function: NOSUCHFN
Called from EX(2)
```

A program may handle its errors itself (chapter 15).

## Exit status {#status}

`ERRORLEVEL(n)` sets the status a program leaves when it ends, by
`QUIT` or by coming to its end; `ERRORLEVEL()` without an argument
gives it.  It is 0 unless set.  A compiled program that ends by an
error leaves 1, as Clipper's error handler sets it.

```{.xbase .run status="3"}
ERRORLEVEL(3)
? ERRORLEVEL()
QUIT
```

```{.output}
         3
```

The interpreter leaves the same status when it ends: a program's
`ERRORLEVEL(3)` and `QUIT` end it with status 3.  dBASE III had no
`ERRORLEVEL()`; the function is Clipper's.
