# Using SLOW BASIC

This chapter says how a program is run and how it is compiled, what the
messages of the three programs look like, and what a program meets when
it runs.

## Running a program {#running}

In the container `slow32:basic`, the interpreter runs a program at once:

```
sbasic guess.bas
```

A compiled program is made by one command and run by another:

```
s32basic guess.bas
s32run guess.s32x
```

`s32basic` writes the executable in the current directory, with the
extension `.s32x`, unless a second name says where.  `s32run` runs it
on the fastest engine at hand, the translating one (`slow32-dbt`).

To look for a mistake the interpreter is the quicker way.  A program that
computes for long is better compiled.

In a tree of the project the scripts in `sbc` are the same commands, and
the engines are run by name:

```
tools/emulator/slow32-fast -q sbasic/sbasic.s32x guess.bas
sbc/compile.sh guess.bas
tools/dbt/slow32-dbt guess.s32x
```

`sbc/compile-bc.sh` is `s32bc`, and `sbc/compile-bas.sh` is `s32sbc`.
`compile.sh` and `compile-bc.sh` write the executable beside the source;
`compile-bas.sh` writes it in `sbc/out`.

## The interpreter

```
sbasic [-check | -strict] prog.bas [argument ...]
sbasic
```

With a file it runs that program.  `-check` and `-strict` are in section
2.5.

Without one it reads its standard input, line by line.  A line is added
to the program, unless it is one of these commands:

| Command | What it does |
|---|---|
| `RUN` | runs the program |
| `LIST` | writes it, its lines counted from 1 |
| `NEW` | empties it |
| `LOAD file` | reads a program in its place |
| `SAVE file` | writes it to a file |
| `DELETE n`, `DELETE n-m` | takes lines *n* to *m* out, by `LIST`'s count |
| `BYE` | ends |

So a program can come from a pipe:

```
printf 'FOR i = 1 TO 3: PRINT i * i: NEXT\nRUN\n' | sbasic
```

This is not QBasic's immediate window.  There is no prompt, and a
statement is never executed as it is typed, only by `RUN`.  A line that
starts with a number is added at the end like any other, not put in its
place or in place of an older one.  The lines after `RUN` are what the
program's `INPUT` reads, as far as it reads them.

A program that has one of these words at the start of a line of its own,
such as the statement `RUN`, has to be given as a file, where they are
not commands.

## The compilers

```
s32basic [--qb | --any] prog.bas [prog.s32x]
s32bc prog.bas [prog.s32x]
s32sbc prog.bas [prog.s32x]
```

`s32basic` gives the program to `s32bc`, and when that refuses it, to
`s32sbc`.  It says which one made the executable, and why:

```
compile.sh: s32-bc refused it (line 30: next-without-for:
NEXT closes no FOR of its own block); s32-sbc (SLOW BASIC)
instead
compile.sh: ./root.s32x by s32-sbc (SLOW BASIC)
```

(The first message is one line.)  `--qb` stops after the first
compiler, and a refusal is then an error.  `--any` goes to the second at
once.

Either compiler makes a complete program.  It needs no file of SLOW
BASIC when it runs, and no `.bas`.

What they do is different.  `s32bc` writes SLOW-32 assembly.  `s32sbc`
writes C, which the project's own C compiler compiles, itself a SLOW-32
program running on an engine; that takes longer.  Both programs are
linked with the interpreter's run time, so a number is printed, a file
opened and a circle drawn by the same code in all three.

A command that cannot be carried out, for a file that is not there or
too many names, ends with status 2; a program that is refused, with
status 1.  Neither writes an executable.  An output named `.bas` is
refused, so that a source is not written over by mistake.

## Sources of several files {#include}

A line

```
'$INCLUDE: 'file.bi'
```

is replaced by the lines of that file, as QuickBASIC's compiler does it.
(QBasic has no `$INCLUDE`.)  The apostrophe that begins the line may
also be `REM`, or be left out, and the name may be in double quotes.

```{.file name="circle.bi"}
CONST pi = 3.141593
DEF FNArea (r) = pi * r ^ 2
```

```{.basic .run}
'$INCLUDE: 'circle.bi'
PRINT FNArea(2)
```

```{.output}
 12.56637 
```

The name is relative to the current directory, not to the file it is
in.  An included file may include others, 16 deep.  A file that is not
there is an error, and nothing runs:

```
$INCLUDE file not found: circle.bi
```

Line numbers in messages count the lines after the replacement.

One program can also start another, with `RUN` or `CHAIN` (chapter 14).

## Messages {#messages}

**The interpreter** reads the whole program before it runs it, and stops
at the first thing it cannot read:

```
Error in line 2: Syntax error (Expected expression, got =)
```

The line is counted from 1 in the file, whatever numbers the program
gives its lines.  A block that is never ended is reported at the line it
starts on, `IF without END IF`.

The rest of what can be wrong with a program it finds when it gets
there.  This runs, and stops at its second line:

```{.basic .any .run status="1"}
PRINT "started"
GOTO finish
PRINT "never"
```

```{.output}
started
Error in line 2: Label not defined
```

**`s32bc`** examines the program as QBasic does when it loads one, and
refuses it for all it finds, each with its line, a word for the kind of
mistake, and the particulars:

```{.basic .refuse expect="dim-twice"}
DIM a(3)
DIM a(5)
GOTO 99
```

```
s32-bc: line 2: dim-twice: DIM A again (first at line 1)
s32-bc: line 3: label-undefined: label 99 is not defined
```

A name is in capitals in these messages, however it was written.

A message that begins `not yet` is about something QBasic takes and
`s32bc` does not compile.  Such programs are few, and `s32sbc` takes
them.

**`s32sbc`** reports what the interpreter would report before it runs
the program, and no more.

**`sbasic -check`** makes the examination of `s32bc` and does not run
the program:

```
sbasic -check twice.bas
```

```
line 2: dim-twice: DIM A again (first at line 1)
line 3: label-undefined: label 99 is not defined
check: 2 findings;
```

**`sbasic -strict`** makes it too, and runs the program if nothing was
found.

`TRACE ON` has the interpreter and `s32sbc`'s programs write the number
of each line, in brackets, as it is executed, until `TRACE OFF`.  It is
not a statement of QBasic, and `s32bc` refuses it.

```{.basic .any .run}
TRACE ON
FOR i = 1 TO 2
    x = x + i
NEXT
TRACE OFF
PRINT x
```

```{.output}
[2] [3] [3]  3 
```

`NEXT`, `IF`, `SELECT CASE` and the lines that begin and end a `WHILE`
or `DO` are not written.

## What a program meets

**Arguments.**  What follows the program's name in the command is in
`COMMAND$`, the arguments with a blank between them, in the letters they
were typed in:

```{.basic .run args="poem.txt 12"}
PRINT "["; COMMAND$; "]"
```

```{.output}
[poem.txt 12]
```

`COMMAND$` is QuickBASIC's; QBasic has no command line.

**Input and output.**  `INPUT`, `LINE INPUT` and `INKEY$` read standard
input, and `PRINT` writes standard output.  Both may be files.  When
standard input ends, `INPUT` is the error "Input past end of file".

**Files** are the host's, and a name is relative to the current
directory.

**Errors.**  The message of an error that stops a program is on standard
output, after what the program wrote, with the line of the statement it
happened in.  That is the statement in a `SUB` or `FUNCTION`, not the
one that called it:

```{.basic .run status="1"}
PRINT "half of it:"
share 10, 0
END

SUB share (n, people)
    PRINT n / people
END SUB
```

```{.output}
half of it:
Error in line 6: Division by zero
```

The line is counted from 1 in the file, as the interpreter counts it
above.  A handler has the number the program itself gives the line, in
`ERL` (chapter 13), and `TRACE ON` shows the way to it.

**The exit status** is 0 when a program ends, by `END`, `SYSTEM`, `STOP`
or the end of its text, and 1 when an error stops it or the interpreter
cannot load it.  An error that a handler takes care of does not count:

```{.basic .run}
ON ERROR GOTO trouble
OPEN "none.txt" FOR INPUT AS #1
END

trouble:
PRINT "there is no none.txt"
END
```

```{.output}
there is no none.txt
```

On standard input the status is that of the last `RUN`.  A program
cannot choose a status of its own.

## Memory {#memory}

A program has 16 MB for its strings and arrays.  An element of an array
takes 16 bytes of it, whatever its type, and a string besides these its
characters and a few bytes more.  An array of numbers can have
about a million elements.

The compilers' option `--heap-size SIZE`, before the program's name,
gives a program another size: `512K`, `64M`, `1G`.

```
s32basic --heap-size 64M survey.bas
```

It is the executable that has the size, so it needs no option to run.
The interpreter's own 16 MB cannot be changed.

What does not fit is error 7, "Out of memory", which a program can
handle like any other.  The string is then as it was, and the array is
not there:

```{.basic .run}
'$DYNAMIC
ON ERROR GOTO full
size& = 250000
DO
    REDIM grid(size&)
    IF full THEN EXIT DO
    size& = size& * 2
LOOP
PRINT size&; "elements are too many"
REDIM grid(100)
grid(1) = 5
PRINT grid(1)
END

full:
full = -1
RESUME NEXT
```

```{.output}
 2000000 elements are too many
 5 
```

Calls have 16 MB of stack.  A procedure that calls itself without end is
stopped by the error "Out of stack space", which QBasic does not let a
program handle inside a procedure, nor does SLOW BASIC.
