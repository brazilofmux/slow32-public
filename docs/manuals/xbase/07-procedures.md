# Procedures and functions

A program is divided into procedures, which are called with `DO`, and
functions, which are called in expressions.  This chapter covers both,
how they take their parameters and give back a value, how deep they
may call one another, the code blocks that carry an expression from
one to another, and the preprocessor a compiled program is read
through.

## Programs and procedures {#procedures}

`DO name` runs a procedure, and when it returns, the line after the
`DO`.  A procedure starts at a `PROCEDURE name` line and ends where the
next one starts, or at the end of its file; a `RETURN` anywhere in it
returns, and so does its end.  A program file is a procedure of its own
name, from its first line to its first `PROCEDURE` or `FUNCTION`.

```{.xbase .run}
? "start"
DO greet
? "back"
RETURN

PROCEDURE greet
? "in greet"
RETURN
```

```{.output}
start
in greet
back
```

The interpreter looks for the procedure in the file running, then in
the file `SET PROCEDURE TO` named, then for a file of its name with
`.prg` after it.  dBASE III looked only in the procedure file and for a
file, so a program for it opens its procedures with `SET PROCEDURE TO`.
The compiler
compiles every file a program calls by name into one program, so a
procedure may be in any of them.

`RETURN TO MASTER` returns from every procedure called, to the program
that was run first, at the line after the `DO` it called from.  It is
dBASE III's, so the interpreter's only (Clipper has no such thing):

```{.xbase .run .interp}
? "master"
DO outer
? "back in master"
RETURN

PROCEDURE outer
DO inner
? "never shown"
RETURN

PROCEDURE inner
RETURN TO MASTER
```

```{.output}
master
back in master
```

`CANCEL` ends the program, from any depth, and `QUIT` ends the
interpreter too.

## Parameters {#parameters}

`DO name WITH a, b, c` passes values to a procedure, which takes them
with `PARAMETERS x, y, z` as its first statement.  The parameters are
PRIVATE variables of the procedure.  A variable passed is passed by
reference: the parameter is another name for it, and what the
procedure gives the parameter, the caller's variable has after.
Anything else is passed by value, a copy: an expression, a field, an
element of an array, and a variable in parentheses, which is an
expression:

```{.xbase .run}
a = 1
b = 1
c = 1
DO bump WITH a, (b), c + 1
? a, b, c
RETURN

PROCEDURE bump
PARAMETERS x, y, z
x = x + 10
y = y + 10
z = z + 10
RETURN
```

```{.output}
        11          1          1
```

A procedure may take fewer parameters than it names: those not passed
are not there (`TYPE()` says `U`) until given a value, and `PCOUNT()`
says how many were.  dBASE III called that, and more values than
parameters, an error.

## Functions {#functions}

A function is called in an expression, `name(a, b)`, and gives back the
value of its `RETURN`.  It is written as a procedure is, starting with
a `FUNCTION name` line, and may name its parameters there, in
parentheses:

```{.xbase .run}
? area(3, 4), area(2.5, 2)
RETURN

FUNCTION area(w, h)
RETURN w * h
```

```{.output}
        12          5.0
```

The parameters a `FUNCTION` or `PROCEDURE` line names are LOCAL
variables of it, as in Clipper; those of a `PARAMETERS` statement are
PRIVATE.  A function takes its parameters by value; `@name` passes a
variable by reference.  An array passed by value is still the same
array, so the function can change its elements, though giving the
parameter another array leaves the caller's as it was:

```{.xbase .run}
LOCAL n := 1, m := 1, list := {1, 2}
twice(n)
twice(@m)
? n, m
fill(list)
? list[1], LEN(list)
RETURN

FUNCTION twice(x)
x := x * 2
RETURN x

FUNCTION fill(arr)
arr[1] := 100
arr := {}
RETURN NIL
```

```{.output .interp}
         1          2
100          2
```

```{.output .compiled}
         1          2
       100          2
```

A parameter not passed is `NIL`, and `PCOUNT()` says how many were.  A
function whose `RETURN` has no value gives back `NIL`.  A procedure may
be called as a function, and a function with `DO`, which drops its
value.

`PROCNAME()` is the name of the procedure or function running,
`PROCNAME(1)` that of its caller, and so on up; `PROCLINE()` is the
line running in it.

A function with the name of a built-in one is called in its place, in
the program that has it:

```{.xbase .run}
? UPPER("text")
RETURN

FUNCTION upper(s)
RETURN "<" + s + ">"
```

```{.output}
<text>
```

dBASE III had no functions of a program's own; they are Clipper's, and
the interpreter takes them as the compiler does.

## How deep {#recursion}

A procedure or function may call itself:

```{.xbase .run}
? fact(20)
RETURN

FUNCTION fact(n)
IF n <= 1
  RETURN 1
ENDIF
RETURN n * fact(n - 1)
```

```{.output .interp}
                     2432902008176640000
```

```{.output .compiled}
 2432902008176640000
```

Calls may nest 512 deep under the interpreter, and in a compiled
program as deep as the stack lets them: 4 MB, which is some hundreds of
calls of a large procedure, more of a small function.  A call past
either is the error "Call stack overflow" (compiled, Clipper's
"Complexity error"), which `ON ERROR` or an error block may handle;
the calls under it are given back first.  dBASE III
stopped at twenty `DO`s ("DOs nested too deep").  `s32-ld --stack-size`
gives a compiled program more stack (chapter 2).

## Code blocks {#blocks}

A code block is an expression kept to be evaluated later, as a value:
`{|x, y| x + y}` takes two parameters and gives back their sum.
`EVAL(block, a, b)` evaluates it with `a` and `b` for its parameters;
`AEVAL(array, block)` evaluates it with each element in turn, and the
element's number after it.  A block may hold several expressions,
separated by commas, and gives back the last.  Both programs take them:

```{.xbase .run}
LOCAL add := {|x, y| x + y}, total := 0
? EVAL(add, 2, 3)
AEVAL({10, 20, 30}, {|e| total := total + e})
? total
RETURN
```

```{.output .interp}
          5
        60
```

```{.output .compiled}
         5
        60
```

A block sees the LOCAL variables of the function that made it, and
keeps them after the function has returned: each block made by
`counter()` below has its own `n`, which lasts as long as the block
does:

```{.xbase .run}
LOCAL a := counter(), b := counter()
? EVAL(a), EVAL(a), EVAL(a), EVAL(b)
RETURN

FUNCTION counter()
LOCAL n := 0
RETURN {|| n := n + 1}
```

```{.output .interp}
          1           2           3           1
```

```{.output .compiled}
         1          2          3          1
```

A block made in a macro, or in the interpreter at the dot prompt, sees
PRIVATE and PUBLIC variables only.

## The preprocessor {#preprocessor}

A compiled program is read through Clipper's preprocessor before it is
compiled.  Its lines begin with `#`:

| Line | Does |
|------|------|
| `#define NAME text` | replaces the word `NAME` with `text` |
| `#define NAME(a, b) text` | replaces `NAME(x, y)`, with `x` and `y` for `a` and `b` |
| `#undef NAME` | forgets `NAME` |
| `#ifdef NAME`, `#ifndef NAME`, `#else`, `#endif` | keep the lines between, or not |
| `#include "file"` | reads `file` in its place |
| `#command pattern => result` | rewrites a statement that matches |
| `#translate pattern => result` | rewrites the text that matches, anywhere in a line |
| `#xcommand`, `#xtranslate` | the same, with each word spelled out in full |

A `#define` name is matched with its case, unlike everything else in
the language.  The words of a `#command` or `#translate` are matched
without case and from their first four letters, as commands are.  In a
pattern, `<x>` matches an expression, `<x,...>` a list of them,
`<x:ON,OFF>` one of the words, and `<*x*>` the rest of the line;
`[...]` is optional.  In a result, `<x>` is what matched, `<"x">` it as
a string, `<(x)>` a name as a string and anything else as it is,
`<{x}>` it as a code block, and `<.x.>` whether it was there:

```{.xbase .run .compiled}
#define LIMIT 3
#define SQUARE(n) ((n) * (n))
#command SHOW <x> [AS <label>] => ;
   QOut(IIF(<.label.>, <label>, <"x">) + ":", <x>)
SHOW LIMIT
SHOW SQUARE(LIMIT + 1) AS "squared"
```

```{.output}
3:          3
squared:         16
```

A `#define` is applied first, so the `SHOW` of `LIMIT` sees `3`.

The interpreter has no preprocessor: a line beginning with `#` is not a
command, as it was not in dBASE III.
