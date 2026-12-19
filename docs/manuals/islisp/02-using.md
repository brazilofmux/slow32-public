# Running islisp

This chapter says how `islisp` runs a program, what it does with an
error that nothing handles, and how a program loads others.  The
standard leaves all of it to the implementation (§3, §9.1).

## A program

```
islisp [-l directory] file ... [-- argument ...]
```

`islisp` reads each file in turn, and each file one form at a time: a
form is read, then evaluated, then the next is read.  What one form
defines is there for the forms after it, and for the files after its
own.  When the last form of the last file is done, `islisp` ends, with
the exit status 0.

```{.islisp .run}
(defun greet (who)
  (format (standard-output) "Hello, ~A.~%" who))
(greet "world")
(greet 'islisp)
```

```{.output}
Hello, world.
Hello, ISLISP.
```

A symbol's name is printed in capitals, as it is read (chapter 3).

`islisp` is a SLOW-32 program, `islisp.s32x`, and runs under any
engine: `slow32-dbt islisp.s32x prog.lsp` on a machine with the tree,
and in the container `slow32:kit`

```
s32run /opt/slow32/kit/islisp.s32x prog.lsp
```

## Arguments

The words after `--` are the program's own; those before it are the
files to load.  `(line-argument)` gives the program's arguments as a
vector of strings, and `(line-argument n)` the `n`th of them, counted
from 0, or `nil` when there are not so many:

```{.islisp .run args="-- red green"}
(format (standard-output) "~S~%" (line-argument))
(format (standard-output) "~A ~A~%" (line-argument 1) (line-argument 2))
```

```{.output}
#("red" "green")
green NIL
```

`line-argument` is not in the standard; it is Easy-ISLisp's, and does
what it does there.

## The read-eval-print loop

With no file, `islisp` reads forms from its standard input.  It
writes the prompt `> `, reads a form, evaluates it, and writes its
value as `format`'s `~S` writes it, until the input ends; then it
ends, with the status 0.  An error that no handler takes is reported
as below, and the loop goes on with the next form.

```
> (defun square (x) (* x x))
SQUARE
> (square 12)
144
> (car 5)
Error: <DOMAIN-ERROR>: 5 is not of class <CONS>
> "done"
"done"
```

## Errors and the exit status

An error that no handler takes (chapter 14) ends the program.  What
the program has written to its standard output is written out first;
then a line on the standard error names the error's class and says
what was wrong, a second line names the file and line where the
top-level form being evaluated began, and `islisp` ends with the exit
status 1.  The forms after the one in error, and the files after its
file, are not run.

```{.islisp .run status="1" stderr="Error: <DOMAIN-ERROR>: 5 is not of class <CONS>"}
(format (standard-output) "before~%")
(car 5)
(format (standard-output) "after~%")
```

```{.output}
before
```

A form that cannot be read -- a list never closed, a `)` with no `(`
-- is a `<parse-error>`, and the line names the file and the line on
which the form begins:

```{.islisp .run status="1" stderr="in ex.lsp, line 2"}
(format (standard-output) "one~%")
(format (standard-output)
        "two~%"
```

```{.output}
one
```

A file that will not open, one named to `islisp`, `load` or `import`,
is a `<stream-error>` that names it:

```{.islisp .run status="1" stderr="cannot open"}
(load "nosuch.lsp")
```

```{.output}
```

`(exit)` ends the program at once with the status 0, and `(exit n)`
with the status `n`, an integer; what it has written, to the standard
output and to its files, is written out first.  `exit` is islisp's
own; Easy-ISLisp's is `quit`.

```{.islisp .run .unlike status="3"}
(format (standard-output) "leaving~%")
(exit 3)
(format (standard-output) "not reached~%")
```

```{.output}
leaving
```

## Loading other files

`(load "name")` reads and evaluates the forms of the file `name`, as
if they were written where the `load` is, and returns `t`.  The name
is the host's, relative to the directory `islisp` runs in.

`(import "name")` loads the file `name.lsp` of the library directory:
the directory `-l` names, or else the one the environment variable
`ISLISP_LIB` names, or else `lib` in the directory `islisp` runs in.
It loads the file each time it is called, and returns `t`.  The
library of the tree, `islisp/lib`, holds `test`, the harness of the
ISLISP verification suite.

Neither is in the standard, which has no way for a program to read
another; Easy-ISLisp has both, and does the same.

## Finding where a program stops

Two environment variables help find where a long program stops or
goes wrong.  `ISLISP_TRACE_TOP=1` writes each form, as it is read,
to the standard error, `TOP` and the form's first 160 characters;
`ISLISP_LINEBUF=1` writes the standard output a line at a time, so
that what a program wrote before it stopped is all there.
