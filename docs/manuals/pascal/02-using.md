# Using p7

This chapter says how a program is compiled and run, how it meets its
files, what p7 says when it refuses one, and what a program meets when
it runs.

## Compiling and running {#compiling}

In the container `slow32:p7`, one command compiles a program and
another runs it:

```
s32p7 primes.pas
s32run primes.s32x
```

`s32p7` writes the executable beside the source, with the extension
`.s32x`, unless a second name says where.  `s32run` runs it on the
fastest engine at hand, the translating one (`slow32-dbt`).

A Turbo Pascal program is compiled with `--tp`:

```
s32p7 --tp breakout.pas
```

The whole of the command is

```
s32p7 [--tp] [--heap-size SIZE] prog.pas \
    [prog.s32x [segment.pas ...]]
s32p7 [--tp] -c prog.pas [prog.s32o]
```

The options come first.  `-c` compiles to an object and does not link
it.  `--heap-size` sets how much storage the program has for `new`
(section 2.6).  The executable's name must be given when there are
segments (section 2.3), and the command refuses to write its output over a file
whose name ends in `.pas`.

In a tree of the project, `pascal/compile.sh` is the same command, and
the engines are run by name:

```
pascal/compile.sh primes.pas
tools/dbt/slow32-dbt primes.s32x
tools/emulator/slow32 primes.s32x
```

The first engine translates SLOW-32 code to the host's and is the one
to use; the second is the reference interpreter, which is slow and has
the debugging options (`-t` traces every instruction).

## Files on the command line {#files}

An ISO program names its files in its heading, and whoever runs it says
which host files they are.  `input` and `output` are standard input and
standard output.  The other program parameters that are files take the
command's arguments, in the order of the heading:

```
s32p7 number.pas
s32run number.s32x poem.txt numbered.txt
```

Here `poem.txt` is `old` and `numbered.txt` is `new`:

```
program number(output, old, new);
```

Here is a program with one such file, run with the argument
`poem.txt`:

```{.file name="poem.txt"}
Tyger Tyger, burning bright,
In the forests of the night;
```

```{.pascal .run args="poem.txt"}
program number(output, old);
var
   old: text;
   c: char;
   n: integer;
begin
   reset(old);
   n := 0;
   while not eof(old) do begin
      n := n + 1;
      write(n:3, ' ');
      while not eoln(old) do begin
         read(old, c);
         write(c)
      end;
      readln(old);
      writeln
   end
end.
```

```{.output}
  1 Tyger Tyger, burning bright,
  2 In the forests of the night;
```

A relative name is relative to the current directory.  Nothing is
opened until the program's `reset` or `rewrite`, and a file that cannot
be opened then is a run-time error, `cannot open the file`.

A file with no argument is temporary, like a file that is not a program
parameter: `rewrite` and then `reset` work, and what was written is
gone when the program ends.  So a program that is run with an argument
too few loses that output without a message; `reset` of such a file is
an error, `reset of a file never written`.  Arguments past the last
file are ignored, and an ISO program has no way to see them.

A Turbo program takes the files of its heading as Turbo Pascal did,
which is not at all: it names files with `assign`, and reads its
arguments with `ParamCount` and `ParamStr` (chapter 13).

```{.pascal .turbo .run args="alpha beta"}
program args;
var
   i: integer;
begin
   for i := 1 to ParamCount do
      writeln(i, ' ', ParamStr(i))
end.
```

```{.output}
1 alpha
2 beta
```

## Programs in several sources

ISO 7185 has no separate compilation: a program is one text.  There are
two ways to have more than one source.

**Segments** are the era's (chapter 10).  A segment is a source of
routines, which the program declares `external`; both say `{$E+}`.
They are named after the executable and are compiled and linked with
the program:

```
s32p7 report.pas report.s32x stats.pas
```

```{.file name="stats.pas"}
{$E+}
segment stats;
function mean(a, b: real): real;
begin
   mean := (a + b) / 2
end;
.
```

```{.pascal .run opts="stats.pas"}
{$E+}
program report(output);
function mean(a, b: real): real; external;
begin
   writeln(mean(3, 4):4:1)
end.
```

```{.output}
 3.5
```

**Units** are Turbo Pascal's (chapter 12), and are not named in the
command.  For each unit in a `uses`, the command looks for `NAME.pas`,
in capitals or small letters, in three places: the directory of the
program, a directory `units` there, and p7's own units, which are Crt,
Dos, Objects, Printer and Strings.  Units that units use are found the
same way.  All of them are compiled each time; there is no compiled
unit to be kept, no `.TPU`.

## What the command does

`s32p7` and `compile.sh` run three programs.  p7 compiles the source
to SLOW-32 assembly; `slow32asm` assembles that to an object; and
`s32-ld` links the object with p7's run-time library and the C library
beneath it:

```
p7 primes.pas primes.s
slow32asm primes.s primes.s32o
s32-ld -o primes.s32x --mmio 64K --stack-size 64M \
    --heap-size 16M crt0.s32o primes.s32o p7rt.s32o \
    libm.s32a libc_mmio.s32a libs32.s32a
```

p7 is an ISO Pascal program, and takes the names of its files as
section 2.2 says.  It has no options: the command tells it of `--tp`
with a comment, `{$MODE TURBO}`, put before the program's first line.
In the container p7 is itself a `.s32x` and runs on an engine; in a
tree it is built for the host.  The two write the same assembly.

## Messages

p7 stops at the first error.  Its message has the number of the line
and goes to standard output, and the command ends with status 1 and
writes nothing:

```{.pascal .refuse expect="line 5: types do not match"}
program bad(output);
var
   i: integer;
begin
   i := 'x'
end.
```

```
p7: line 5: types do not match
```

An error in a unit or a segment is followed by a line that says which,
and the line number is that source's own:

```
p7: line 12: identifier not declared: total
s32p7: in segment stats.pas
```

A symbol that is missing is noticed at the one found in its place, so a
semicolon left out at the end of a line is reported at the line after
it.

A comment `{$L+}` makes p7 list the source, with line numbers, from
its own line on, and `{$L-}` stops it.  An error then stands under
its line.  p7 gives no warnings.

A command that cannot be carried out, for an unknown option or a file
that is not there, ends with status 2, and p7 does not run.

## Running a program {#running}

**The exit status** of a program that runs to its end is 0.  An ISO
program stopped by a run-time error ends with status 2, after a message
on standard error; what it had written to `output` is written out
first:

```{.pascal .run status="2" stderr="line 6: a digit was expected"}
program square(input, output);
var
   n: integer;
begin
   writeln('a number?');
   read(n);
   writeln(n * n)
end.
```

```{.input}
many
```

```{.output}
a number?
```

`halt(n)`, of the era's extensions and of Turbo Pascal, ends a program
with status *n*.  A Turbo program stopped by an error ends with the
error's number, and its message is on standard output, where Turbo
Pascal put it.  Chapter 15 lists the errors of both.

**Memory.**  A program has 16 MB of heap, for `new`, and 64 MB of
stack, for the variables and parameters of each call.  `--heap-size
64M` gives it another amount of heap: a number, with `K`, `M` or `G`
after it.  The program's own variables are in
neither, and may be larger; one array has at most 16 MB.

When the heap is used up, `new` ends the program: `out of memory` in
ISO Pascal, error 203 in Turbo Pascal.  When the stack is, a Turbo
program ends with error 202, and an ISO program with the engine's
memory fault (section 1.4).

**Standard input** is read as the program asks for it, so a program can
prompt and then read (section 1.2, E.7).  An unfinished line of
`output` is written before the program waits for input.
