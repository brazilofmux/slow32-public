# Using Forth

## Starting it

```
s32forth                         # the kernel, reading its input
s32forth lib.fth prog.fth        # each file in turn, then the input
```

`s32forth` runs the kernel on a SLOW-32 engine with the prelude loaded,
includes each file it is given, in order, and then reads its input:
the terminal, or whatever is piped to it.  `EMU` names the engine
(`slow32-fast` unless it says otherwise; `slow32-dbt` is quicker), and
`FORTH_HOME` the directory that holds `kernel.s32x` and `prelude.fth`.

In a SLOW-32 tree the same is done by hand.  The engine's
`S32_STDIN_PREFIX` names a file it gives the program as input before
its real input, and the prelude is given that way:

```
S32_STDIN_PREFIX=forth/prelude.fth \
    tools/emulator/slow32-fast forth/kernel.s32x
```

The kernel itself knows only its input.  Everything it does is the text
interpreter reading that input a line at a time, finding each word and
running it (chapter 3); the prelude is the first 1,500 or so lines.

## The terminal

When its input is a terminal, the kernel says `SLOW-32 Forth` as the
prelude finishes, and `ok> ` each time it wants a line:

```
SLOW-32 Forth
ok> 2 3 + .
5 ok> : SQUARE  DUP * ;
ok> 7 SQUARE .
49 ok> BYE
```

When its input is not a terminal, a pipe or a file, it says neither:
what is written is only what the program writes, as with the examples
of this manual.  A line of input is at most 4,096 characters.

## Files

```{.forth .run}
( In a file, a comment in parentheses
  may run on across lines. )
: SQUARE ( n -- n*n )  DUP * ;
7 SQUARE . CR
```

```{.output}
49 
```

A file given to `s32forth` is included as `INCLUDED` includes one
(11.6.1.1718): its lines are read and interpreted, and it is a file
while that is done, so `(` may run on past the end of a line, as above,
and an error says which file and line it was in.  A program includes
others the same way, by `INCLUDED` or `INCLUDE`, or by `REQUIRED` and
`REQUIRE`, which include a file only once (chapter 12).

## Input

What follows the files is the program's own input.  The text
interpreter reads it, and so do `ACCEPT` and `KEY` (6.1.0695,
6.1.1750), from the same place, a character at a time; a line one of
them reads is not there for the other.

```{.forth .run .unlike}
CREATE NAME-BUF 80 ALLOT
: GREET ( -- )
  NAME-BUF 80 ACCEPT  ." Hello, " NAME-BUF SWAP TYPE ." !" CR ;
GREET
```

```{.input}
World
```

```{.output}
Hello, World!
```

`ACCEPT` takes a line, without its end, and leaves the rest of the
line it was called from to be interpreted.  A line that ends CR LF is
one line: the CR is not kept.  At the end of the input `ACCEPT` gives
what it has, and `KEY` gives -1.

gforth writes back what `ACCEPT` reads, as a terminal would show it,
so its output here is `World Hello, World!`.

## Errors

An error is a `THROW` (chapter 10).  One that no `CATCH` takes goes
back to the text interpreter, which writes what it was, gives up the
file it was reading, if any, and every file that included it, and reads
the next line of its input.  On a terminal that is the next thing typed.

```{.forth .run .unlike status="1"}
: SQUARE ( n -- n*n )  DUP * ;
3 SQUARE . CR
4 SQAURE . CR
.( not reached) CR
```

```{.output}
9 
SQAURE ?
  in ex.fth, line 3
```

An undefined name is written as the name and `?`; another error as
`Error` and its code and what the code means, `Error -10: division by
zero`.  `ABORT"` writes its own text.  The error is written where
the program's output goes.  gforth writes the same error differently,
with the line and where in it, to its standard error.

## Leaving

`BYE` ends the kernel, and so does the end of its input.  The exit
status is 0, unless an error reached the text interpreter while its
input was not a terminal: then it is 1, though the interpreter read on
after it, so that a script can tell a run that failed.  An error
caught by `CATCH` does not count.  On a terminal the status is 0, as
errors there are the ordinary course of a session.
