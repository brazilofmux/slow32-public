# Conditions and errors

An error is a situation in which a program cannot go on as the
standard describes it (§9).  When `islisp` finds one, it makes a
*condition*, an object whose class says what kind of error it is and
whose slots say what was wrong, and *signals* it: the active
*handler*, a function the program set up with `with-handler`, is
called with the condition, and decides where execution goes next
(§29).  With no handler, `islisp` reports the error and ends the
program (chapter 2).  The examples print with `p`, as in chapter 10.

The standard writes "an error shall be signaled" where an error must
be found, and "the consequences are undefined" where a program must
not go and an implementation need not look (§9.1).  `islisp` signals
an error in most of the second kind too; where it does not, this
manual says so.

## The condition classes

```
<serious-condition>
    <error>
        <arithmetic-error>
            <division-by-zero>
            <floating-point-overflow>
            <floating-point-underflow>
        <control-error>
        <parse-error>
        <program-error>
            <domain-error>
            <undefined-entity>
                <unbound-variable>
                <undefined-function>
        <simple-error>
        <stream-error>
            <end-of-stream>
    <storage-exhausted>
```

Each is under `<object>` as well, and each is a built-in class.
`<serious-condition>` is the class of every condition; `<error>` that
of every error a program makes; `<storage-exhausted>`, which is not an
error, is signalled when the heap is full (Appendix A).

A program makes a condition with `create` and the initialization
arguments of §29.3, of `<error>` and the classes under it (chapter 4
tells why only those).  It cannot define a class of its own under
`<error>`: §10 lets the condition classes be built-in, and a built-in
class is no superclass of a defined one.

## Signalling

```
(error error-string obj*)
(cerror continue-string error-string obj*)
(signal-condition condition continuable)
```

`error` signals a `<simple-error>` whose format string is
`error-string` and whose format arguments are the `obj`s; the report
of it is what `format` writes of them.  `cerror` does the same, but
the error is *continuable*: a handler may make `cerror` return.
`continue-string`, formatted with the same `obj`s, says what returning
will do.

`signal-condition` signals any condition.  `continuable` is `nil` for
one that cannot be continued, or a string saying what continuing does,
or `t`, which asks for the implementation's own string; `islisp`'s is
`"Continue with no special action."`.  It returns only when a handler
continues the condition, with the value given.

## Handling

```
(with-handler handler form*)
(ignore-errors form*)
(continue-condition condition [value])
(condition-continuable condition)
```

`with-handler` evaluates `handler`, which must give a function of one
argument, makes it the active handler, and evaluates the `form`s; it
gives the value of the last.  A handler set up inside the `form`s
takes the place of this one until it is left: only one handler is
active at a time.

A signalled condition is passed to the active handler.  The handler
runs where the error happened, inside the dynamic bindings there, but
with the handler that was active when it was set up -- the one
outside its `with-handler` -- so that an error in the handler goes to
that outer one.  It must not return: it leaves by `return-from`,
`throw` or `go`, or by `continue-condition`.  To pass a condition on,
a handler signals it again; the outer handler gets it.

`continue-condition` makes the `signal-condition` (or `cerror`) of a
continuable condition return, with `value`, `nil` if it is not given.
`condition-continuable` is `nil` for a condition that cannot be
continued, and its description string for one that can.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (block b
     (with-handler (lambda (c) (return-from b (list 'caught c)))
       (car 'x))))
(p (with-handler
     (lambda (c)
       (p (condition-continuable c))
       (continue-condition c 7))
     (+ 1 (cerror "use ~A" "~A is wrong" 7))))
(p (block outer
     (with-handler (lambda (c) (return-from outer
                                  (list 'outer (class-of c))))
       (with-handler (lambda (c) (signal-condition c nil))
         (div 1 0)))))
```

```{.output}
(CAUGHT #<instance of <DOMAIN-ERROR>>)
"use 7"
8
(OUTER <class division-by-zero>)
```

Easy-ISLisp writes the condition as `<instance>`, and gives the
continue-string unformatted, `"use ~A"`; §29.2.1 formats it with the
`obj`s.

`ignore-errors` evaluates its `form`s with a handler for `<error>`
that makes it give `nil` at once; otherwise it gives what the last
form gives.  A condition that is not an `<error>`, such as
`<storage-exhausted>`, goes past it to the handler outside.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (ignore-errors (car 1)))
(p (ignore-errors 1 2 3))
(p (catch 'out (ignore-errors (throw 'out 'thrown))))
```

```{.output}
NIL
3
THROWN
```

What `islisp` does where the standard leaves it open:

- A handler that returns from a continuable condition continues it,
  with the value the handler gave, as if it had called
  `continue-condition` (Easy-ISLisp's suite counts on this).
- A handler that returns from a condition that cannot be continued
  is reported ("a handler returned from a non-continuable condition")
  and then the condition is reported, and the program ends.
- `continue-condition` of a condition that cannot be continued
  signals an `<error>`.

## What a condition holds

------------------------------------------------------------------
Class                 Accessors, and initialization arguments
--------------------  --------------------------------------------
`<arithmetic-error>`  `arithmetic-error-operation`: the function;
                      `arithmetic-error-operands`: its arguments
                      (`operation`, `operands`)

`<domain-error>`      `domain-error-object`: the object;
                      `domain-error-expected-class`: the class it
                      should have been (`object`, `expected-class`)

`<parse-error>`       `parse-error-string`: the text;
                      `parse-error-expected-class`: what it should
                      have been the text of (`string`,
                      `expected-class`)

`<simple-error>`      `simple-error-format-string`,
                      `simple-error-format-arguments`
                      (`format-string`, `format-arguments`)

`<stream-error>`      `stream-error-stream`: the stream, or the
                      name of a file that would not open (`stream`)

`<undefined-entity>`  `undefined-entity-name`: the name;
                      `undefined-entity-namespace`: `variable`,
                      `dynamic-variable`, `function` or `class`
                      (`name`, `namespace`)
------------------------------------------------------------------

Each accessor of a condition not of its class is a `<domain-error>`.
A `<program-error>` and a `<control-error>` carry nothing the
standard names; `islisp` keeps in them a reason for the report.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro data (form &rest accessors)
  `(block b
     (with-handler
       (lambda (c)
         (return-from b
           (p (list ,@(mapcar (lambda (a) (list a 'c)) accessors)))))
       ,form)))
(data (div 6 0) arithmetic-error-operation arithmetic-error-operands)
(data (car 1) domain-error-object domain-error-expected-class)
(data (parse-number "1x") parse-error-string
      parse-error-expected-class)
(data (error "~A and ~A" 1 2) simple-error-format-string
      simple-error-format-arguments)
(data nosuch undefined-entity-name undefined-entity-namespace)
(data (no-such-function) undefined-entity-name
      undefined-entity-namespace)
```

```{.output}
(#<function DIV> (6 0))
(1 <class cons>)
("1x" <class number>)
("~A and ~A" (1 2))
(NOSUCH VARIABLE)
(NO-SUCH-FUNCTION FUNCTION)
```

Easy-ISLisp writes `<subr>` for the function and gives
`UNDEF-VAR` and `UNDEF-FUNC` for the names.

## report-condition

```
(report-condition condition stream)
```

`report-condition` writes a description of `condition` to `stream`
and gives `condition` (§29.2.2).  It is a generic function; the
system's method, for every condition, writes what the condition's
data say: the message of a `<simple-error>`, the object and class of
a `<domain-error>`, the reason `islisp` keeps in a `<program-error>`.
A program may add methods for the condition classes, and the report of
an error no handler takes uses them.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defun describe (thunk)
  (block b
    (with-handler
      (lambda (c)
        (let ((s (create-string-output-stream)))
          (report-condition c s)
          (return-from b (p (get-output-stream-string s)))))
      (funcall thunk))))
(describe (lambda () (error "~A is missing" "the key")))
(describe (lambda () (car 1)))
(describe (lambda () (elt "abc" 5)))
(describe (lambda () (cons 1)))
(describe (lambda () (throw 'nowhere 1)))
(defmethod report-condition ((c <simple-error>) s)
  (format s "trouble: ~A" (simple-error-format-arguments c)))
(describe (lambda () (error "x" 1 2)))
```

```{.output}
"the key is missing"
"1 is not of class <CONS>"
"index 5 is out of range for \"abc\""
"CONS takes 2 arguments, not 1"
"throw to NOWHERE, for which no catch waits"
"trouble: (1 2)"
```

Easy-ISLisp has no `report-condition`.  Before this chapter was
written neither had `islisp` (ISSUES 20).

## Which error is which

§29.4 names the errors the standard describes and the class of each.
`islisp` signals these:

------------------------------------------------------------------
The error                                  Its class
-----------------------------------------  -----------------------
an argument of the wrong class, or out of  `<domain-error>`
the range a function takes; reading from
an output stream; a character function of
a byte stream

a function called with too few or too      `<program-error>`
many arguments; an index out of range;
`apply`'s last argument not a proper list;
a constant, or a constant's value,
changed; a form of the wrong shape; no
applicable method

a variable with no binding                 `<unbound-variable>`

a function or dynamic variable with no     `<undefined-function>`,
definition                                 `<unbound-variable>`

a class with no definition                 `<undefined-entity>`

`return-from` a block already left, or     `<control-error>`
`go` into a tagbody left; `throw` with
no `catch` waiting

division by zero                           `<division-by-zero>`

a float too big or too small               `<floating-point-overflow>`,
                                           `<floating-point-underflow>`

text that is not a number for              `<parse-error>`
`parse-number`, or not an object for
`read`

the end of a stream                        `<end-of-stream>`

a file that will not open; a closed        `<stream-error>`
stream used

no storage left for an object              `<storage-exhausted>`
------------------------------------------------------------------

A form of the wrong shape, `(if)` or `(let x 1)`, is what the standard
calls a violation (§9), to be found before the program runs.
`islisp` finds it when the form is evaluated, and signals a
`<program-error>`.  A form of the wrong shape that is never evaluated
is never found.

## An error no handler takes

With no handler active, `islisp` writes out its standard output and
then two lines on the standard error: `Error:`, the condition's class
and its description, as `report-condition` writes it; then the file
and line where the top-level form being evaluated began.  It ends
with the exit status 1.  At the read-eval-print loop, the first line
alone is written, and the loop goes on with the next form.

```{.islisp .run status="1" stderr="takes 1 argument, not 2" .unlike}
(defun square (x) (* x x))
(format (standard-output) "~A~%" (square 4))

(format (standard-output) "~A~%" (square 4 5))
```

```{.output}
16
```

The standard error of this program is

```
Error: <PROGRAM-ERROR>: SQUARE takes 1 argument, not 2
  in the form at ex.lsp, line 4
```

Easy-ISLisp signals a `<domain-error>` for the wrong number of
arguments.
