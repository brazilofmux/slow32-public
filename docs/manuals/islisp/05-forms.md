# Forms and functions

A program is a sequence of forms, each evaluated in turn (§12).  This
chapter says what a form is and how one is evaluated, how functions
are made, called and named, and what the defining forms `defun`,
`defglobal`, `defconstant` and `defdynamic` do.  The examples print
with `p`, as in chapter 4.

## Forms

A form is a literal, an identifier or a compound form (§12.1).

- A **literal** -- a number, a character, a string, a vector or array,
  a quoted object -- is its own value.  `nil` and `t` are constants
  whose values are themselves.  So is a keyword, a symbol whose name
  begins with `:`, in `islisp`; the text does not say what a keyword's
  value is (§8), and Easy-ISLisp's is an `<unbound-variable>`.
- An **identifier** is a variable, and its value is the variable's.  A
  name bound nowhere is an `<unbound-variable>`.
- A **compound form** is a list, `(operator argument ...)`.  The
  operator is a special operator, a defining operator, the name of a
  function, macro or generic function, or a lambda expression.
  Anything else in its place, `(1 2)` or `((car x) y)`, is an
  `<undefined-function>`.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list 42 "s" #\c #(1 2) 'sym :key nil t))
(p ((lambda (x) (+ x x)) 4))
```

```{.output}
(42 "s" #\c #(1 2) SYM :KEY NIL T)
8
```

### Function application

A function application form evaluates its arguments from left to
right, then calls the function with their values (§12.2):

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defglobal trail nil)
(defun note (x) (setq trail (cons x trail)) x)
(p (list (note 1) (note 2) (note 3)))
(p trail)
```

```{.output}
(1 2 3)
(3 2 1)
```

A function called with the wrong number of arguments signals an
error (§9.2), a `<program-error>` in `islisp`, Easy-ISLisp's
`<domain-error>` for a built-in function:

```{.islisp .run status="1" stderr="PROGRAM-ERROR" .unlike}
(defun two (a b) (list a b))
(two 1)
```

```{.output}
```

### Special forms

A special form treats its arguments its own way, evaluating some,
none, or some more than once (§12.3).  These are the special
operators, those of the text and no more:

```
and            dynamic-let    let*           throw
assure         flet           or             unwind-protect
block          for            progn          while
case           function       quote          with-error-output
case-using     go             return-from    with-handler
catch          if             set-dynamic    with-open-input-file
class          ignore-errors  setf           with-open-io-file
cond           labels         setq           with-open-output-file
convert        lambda         tagbody        with-standard-input
dynamic        let            the            with-standard-output
```

Each has its chapter.  None is a function: `(function if)` is an
`<undefined-function>`.  The defining operators (below), the local
functions `call-next-method` and `next-method-p` (chapter 7) and
`quasiquote` (chapter 8) are special operators too in `islisp`, which
the text allows.  A wrong number of subforms -- `(if)`, `(quote 1 2)`,
`(let ((x)) x)` -- is a `<program-error>`.

## Functions

### lambda

`(lambda lambda-list form ...)` makes a function (§12.7).  Called, it
binds its parameters to the arguments and evaluates the forms, and
the last form's value is the function's; with no forms it returns
`nil`.  The body sees the variables around the `lambda` where it was
written, however long ago and from wherever it is called (chapter 4).

A lambda list names the required parameters and, after `&rest` or
`:rest`, one more that takes a list of the arguments left over:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p ((lambda (x y &rest z) z) 3 4 5 6))
(p ((lambda (x y :rest z) z) 3 4))
(p ((lambda ())))
(p (funcall (lambda (x y) (- y (* x y))) 7 3))
```

```{.output}
(5 6)
NIL
NIL
-18
```

A name given twice, a `&rest` with no name or with more than one
after it, and a reserved name (chapter 3) are each a
`<program-error>`; a parameter that is not a symbol is a
`<domain-error>`.  A rest list is always new, even when the function
was called by `apply` (§12.7 leaves that open).

### function and #'

`(function name)`, written `#'name`, is the function a name names in
the function namespace -- one of `defun`, `flet`, `labels`,
`defgeneric` or the language's -- for passing it as a value.
`functionp` is true of a function, ordinary or generic:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (funcall (function -) 3))
(p (list (functionp #'car) (functionp 'car) (functionp (lambda () 1))))
```

```{.output}
-3
(T NIL T)
```

A name with no function is an `<undefined-function>`, at
`(function name)` as at a call.

### funcall and apply

`(funcall function argument ...)` calls a function with the
arguments; `(apply function argument ... list)` calls it with the
arguments followed by the elements of the list.  A function given as
a symbol is not a function: `(funcall 'car x)` is a `<domain-error>`.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (apply #'- '(4 3)))
(p (apply (if (< 1 2) #'max #'min) 1 2 (list 3 4)))
(defun compose (f g)
  (lambda (:rest args) (funcall f (apply g args))))
(p (funcall (compose #'sqrt #'*) 12 75))
```

```{.output}
1
4
30
```

`apply`'s last argument must be a proper list: `(apply #'+ 1 2)` and
`(apply #'+ '(1 . 2))` are `<program-error>`s, and so is `(apply
#'list)` with no list at all, which Easy-ISLisp takes as an empty one.

### flet and labels

`flet` and `labels` define local functions, each in a lambda list
and body of its own, for their body forms (§12.7).  A function of
`labels` can call itself and the others of its `labels`; one of
`flet` sees only what is outside the `flet`, so a call to its own
name reaches the outer function:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (flet ((f (x) (+ x 3)))
     (flet ((f (x) (+ x (f x))))
       (f 7))))
(p (labels ((ev (n) (if (= n 0) t (od (- n 1))))
            (od (n) (if (= n 0) nil (ev (- n 1)))))
     (ev 88)))
```

```{.output}
17
T
```

A name given twice in one `flet` or `labels`, or in one `let`, is a
`<program-error>` (§12.7, §14.2); `let*` may bind a name again, each
binding shadowing the one before.

## Defining forms

A defining form gives a name a meaning in one namespace for the rest
of the program, and returns the name (§12.8):

- `(defun name lambda-list form ...)` defines a function.  Its body
  may call functions defined after it; they need only exist when it
  runs.
- `(defglobal name form)` defines a variable with the value of the
  form.
- `(defconstant name form)` defines a constant: neither `setq` nor
  another `defglobal` can change it, though `let` can bind its name
  (chapter 4).
- `(defdynamic name form)` defines a dynamic variable (chapter 6).
- `defmacro` is chapter 8's; `defclass`, `defgeneric` and `defmethod`
  chapter 7's.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defun uses-later () (later 1))
(defun later (x) (+ x 1))
(p (uses-later))
(defglobal g (+ 1 2))
(defconstant k 'x)
(defdynamic d 'y)
(p (list g k (dynamic d)))
```

```{.output}
2
(3 X Y)
```

A defining form's name must be a symbol, not a reserved one, and,
for `defun`, not a special operator's; otherwise it is a
`<program-error>`, or a `<domain-error>` when it is not a symbol at
all.

### Defining a name again

The text allows one defining form a name in each namespace (§12.8).
`islisp`, as Easy-ISLisp, lets a program define a function, a variable
or a constant of its own again, and the new definition replaces the
old, as when a file is loaded twice.  The language's constants, `*pi*`
and the others, cannot be defined again, and no constant can be
assigned:

```{.islisp .run status="1" stderr="PROGRAM-ERROR"}
(defun p (x) (format (standard-output) "~S~%" x))
(defun h () 1)
(defun h () 2)
(p (h))
(defconstant limit 10)
(defconstant limit 11)
(p limit)
(setq limit 12)
```

```{.output}
2
11
```

### Defining forms at toplevel

The text puts a defining form at toplevel only: not inside any other
form but `progn` (§12.1, §12.4).  `islisp` does not hold a program to
that, nor does Easy-ISLisp for `defun`, and a definition inside a
`let` sees the `let`'s variables:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(let ((count 0))
  (defun next () (setq count (+ count 1))))
(next)
(p (next))
```

```{.output}
2
```

A program meant for another ISLISP should keep its definitions at
toplevel, and use a `defglobal` where this one used the `let`.
