# Time, identity, and the extensions

§30 gathers what fits nowhere else: `identity`, and the clocks.  This
chapter adds what `islisp` has beyond the standard, most of it taken
from Easy-ISLisp so that its programs and its test suite run.  The
examples print with `p`, as in chapter 10.

## identity

```
(identity obj)
```

`identity` gives its argument, the same object under `eql` (§30).  It
is for passing where a function is wanted:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (identity '(a b c)))
(p (mapcar #'identity '(1 2 3)))
(let ((x (list 1))) (p (eq x (identity x))))
```

```{.output}
(A B C)
(1 2 3)
T
```

## The clocks

```
(get-universal-time)
(get-internal-real-time)
(get-internal-run-time)
(internal-time-units-per-second)
```

`get-universal-time` gives the time as a count of seconds since
midnight at the start of 1 January 1900, Universal Time, leap seconds
not counted (§30).  It is the host's clock: the time the emulator
running `islisp` reads from the machine it runs on.  A second call
gives no smaller a number than the first.

`get-internal-real-time` gives a count of *internal time units* from
a starting point of its own; the difference of two calls is the real
time between them.  `islisp` counts in microseconds, on a clock no one
sets, so that the difference does not jump when the host's time of
day is changed.  `get-internal-run-time` gives the processor time the
program has used, in the same units: on SLOW-32, the processor time
of the emulator running it, which a `sleep` does not add to.
`internal-time-units-per-second` gives 1000000.

Each gives an integer, of any size it needs: the universal time is
past 2^31, and the internal times soon pass it.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (> (get-universal-time) 3976000000))
(p (internal-time-units-per-second))
(let ((start (get-internal-real-time))
      (run (get-internal-run-time)))
  (sleep 0.2)
  (let ((real (- (get-internal-real-time) start))
        (used (- (get-internal-run-time) run)))
    (p (>= real (quotient (internal-time-units-per-second) 5)))
    (p (< used real))))
```

```{.output}
T
1000000
T
T
```

Easy-ISLisp has `sleep` only after `(import "unistd")`; `islisp` has
it from the start, and the import is taken and does nothing.

To write the universal time as a date, take it apart with `div` and
`mod`; there is no function for it.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defun days-hms (u)
  (list (div u 86400)
        (div (mod u 86400) 3600)
        (div (mod u 3600) 60)
        (mod u 60)))
(p (days-hms 2901312000))
```

```{.output}
(33580 0 0 0)
```

That is §30's example: midnight, 33,580 days after the start of 1900,
which is 10 December 1991.

## The extensions

None of these is in the standard.  A program that uses them is an
`islisp` program, or an Easy-ISLisp one, and not a program of ISLISP.

------------------------------------------------------------------
Form                       What it does
-------------------------  ---------------------------------------
`(line-argument [n])`      the program's command-line arguments
                           (chapter 2)

`(load "file")`            reads and evaluates a file's forms;
                           gives `t` (chapter 2)

`(import "name")`          loads `name.lsp` from the library
                           directory; gives `t` (chapter 2)

`(exit [status])`          ends the program with the status, 0 if
                           none is given (chapter 2)

`(sleep seconds)`          waits; gives `t`

`(eval form)`              evaluates a form in the global
                           environment

`(gc)`                     collects the heap's garbage now; gives
                           `nil`

`(system "command")`       runs a command of the host's shell
------------------------------------------------------------------

`sleep` takes any number of seconds that is not negative, a fraction
too, and waits that long in real time.  A negative number, or one
that is not a number, is a `<domain-error>`.

`eval` evaluates `form` as a top-level form would be: it sees the
global variables, functions and classes, and not the variables of the
function that calls it.  The standard has no `eval`, since everything
it needs a form to do can be done by a function; Easy-ISLisp's test
suite uses it.

`gc` runs the collector at once.  `islisp` collects when the heap
fills; `gc` is never needed, and is for measuring.

`system` hands its string to the host's shell and gives the command's
exit status.  On SLOW-32 there is no shell, and it gives -1; it exists
so that a program written for `islisp` on the host runs.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defglobal level 'global)
(p (let ((level 'local)) (eval 'level)))
(p (eval '(+ 1 2)))
(p (sleep 0))
(p (gc))
(p (system "true"))
```

```{.output}
GLOBAL
3
T
NIL
-1
```

Easy-ISLisp's `eval` sees the variables around it, and gives `LOCAL`
in the first line; it has no `gc`; its `system` gives `t`.  Before
this chapter was written, `(sleep 0.5)` did not wait and `(sleep -1)`
waited for over a century (ISSUES 21).
