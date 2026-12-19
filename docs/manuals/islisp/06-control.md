# Predicates, variables and control

This chapter covers the truth values and the predicates that return
them, equality, the logical connectives (§13), and the control
structure of §14: constants, variables and assignment, dynamic
variables, conditionals, sequencing, iteration and non-local exits.
Every worked example of §13 and §14 gives the text's answer in
`islisp`.  The examples here print with `p`.

## Truth

`nil` is false, the only false value; anything else is true.  A
predicate returns `t` or `nil`; `and`, `or` and many functions return
some other true value where a true one will do (§13.1).  `nil` is
also the empty list, `()`, and the one instance of `<null>`.

The class predicates each take one object and ask whether it is an
instance of a class (§13.2):

```
basic-array-p     consp              general-vector-p    numberp
basic-array*-p    floatp             generic-function-p  streamp
basic-vector-p    functionp          integerp            stringp
characterp        general-array*-p   listp               symbolp
null
```

`instancep` asks the same of any class (chapter 4).

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (basic-vector-p "s") (general-vector-p "s")
         (basic-array*-p #(1)) (general-array*-p #2a((1)))))
(p (list (null nil) (listp nil) (consp nil) (symbolp nil)))
(p (list (generic-function-p #'car) (streamp (standard-output))))
```

```{.output}
(T NIL NIL T)
(T T NIL T)
(NIL T)
```

## Equality

`eq` is true of the same object; `eql` too, and of two numbers of the
same class and value, and of the same character; `equal` of objects
that look alike -- conses whose cars and cdrs are `equal`, arrays and
strings of the same dimensions whose elements are `equal`, and
otherwise what `eql` says (§13.3).  Numbers of different classes are
never `eql`; `=` compares them by value (chapter 10).

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (eql 2 2.0) (= 2 2.0) (eql 10.0 10.00)))
(p (list (eql (cons 1 2) (cons 1 2)) (equal (cons 1 2) (cons 1 2))))
(p (list (equal "abc" "abc") (equal "a" "A") (equal #(a b) #(a b))))
(p (let ((x '(a))) (eq x x)))
```

```{.output}
(NIL T T)
(NIL T)
(T NIL T)
T
```

Where the text leaves `eq` open -- on numbers and characters -- it is
`eql` in `islisp`: `(eq 1.5 1.5)` and `(eq #\a #\a)` are `t`, and so
is `eq` of two equal integers of any size.  Easy-ISLisp's is `t` for
small integers only.  `islisp` has no negative zero, which §13.3
allows: `-0.0` reads as `0.0`, and no arithmetic makes one.

## not, and, or

`(not x)` is `t` when `x` is `nil`.  `and` evaluates its forms from
left to right until one is `nil`, and returns `nil` or the last
value; `or` until one is not `nil`, and returns it.  `(and)` is `t`
and `(or)` is `nil` (§13.4).

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (not 3) (not '()) (and) (or) (and 1 2) (or nil 3)))
(p (let ((x nil)) (or x (setq x 'b))))
```

```{.output}
(NIL T T NIL 2 3)
B
```

## Constants

A number, a character, a string, a vector or an array is a literal,
and is its own value; `(quote x)`, written `'x`, is `x` without
evaluating it (§14.1).  `t`, `nil`, `*pi*`, `*most-positive-float*`,
`*most-negative-float*` and what `defconstant` defines are named
constants.  The text leaves undefined what changing a literal or a
quoted object does; `islisp` changes it, and a function that returns
a quoted list returns the changed list from then on.  The value of a
`defconstant` cannot be changed (§12.8), nor can a named constant be
assigned; each is a `<program-error>`:

```{.islisp .run status="1" stderr="PROGRAM-ERROR"}
(defun p (x) (format (standard-output) "~S~%" x))
(p (car ''a))
(defconstant greeting "hello")
(setf (elt greeting 0) #\j)
```

```{.output}
QUOTE
```

## Variables

`(setq var form)` assigns a variable, lexical or global, and returns
the value.  `(setf place form)` assigns any of the places of §14.2:

```
var                           a variable, as setq
(dynamic var)                 a dynamic variable
(aref array index ...)        an element of an array or string
(garef array index ...)       an element of a general array
(elt sequence index)          an element of a list or vector
(car cons)  (cdr cons)        the halves of a cons
(property symbol name)        a property of a symbol
(reader instance)             a slot, by its accessor (chapter 7)
```

-- or a macro form that expands to one, or `(op arg ...)` where a
generic function named `(setf op)` is defined.  The place's subforms
are evaluated first, from left to right, then the value:

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defglobal trail nil)
(defun note (x) (setq trail (cons x trail)) x)
(defglobal v (vector 0 0 0))
(setf (aref (note v) (note 1)) (note 'new))
(p v)
(p (reverse trail))
```

```{.output}
#(0 NEW 0)
(#(0 NEW 0) 1 NEW)
```

Easy-ISLisp evaluates the value first.  A variable bound nowhere
cannot be assigned: `(setq x 1)` without a `defglobal` or a binding
of `x` is an `<unbound-variable>`.

`let` and `let*` bind variables for their body (chapter 4); `let`
evaluates every initial form first, `let*` one at a time.

## Dynamic variables

`defdynamic` defines a dynamic variable and `dynamic-let` binds it
for as long as its body runs; `(dynamic var)` is its value wherever
it is read, and `(set-dynamic form var)` or `(setf (dynamic var)
form)` assigns the innermost binding (§14.3).  `dynamic-let` can bind
a name that has no `defdynamic`; reading or assigning one that has
neither is an `<unbound-variable>`.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defdynamic *depth* 0)
(defun depth () (dynamic *depth*))
(p (dynamic-let ((*depth* 1))
     (set-dynamic (+ (dynamic *depth*) 1) *depth*)
     (depth)))
(p (depth))
```

```{.output}
2
0
```

## Conditionals

`(if test then [else])` evaluates `then` when the test is true, else
`else`, or `nil` without one.  `cond` takes clauses `(test form ...)`
and evaluates the forms of the first whose test is true, returning
the last value, or the test's value when there are no forms; with no
true test it returns `nil` (§14.4).

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defun sign (n)
  (cond ((< n 0) 'negative) ((= n 0) 'zero) (t 'positive)))
(p (list (sign -2) (sign 0) (sign 7)))
(p (list (if nil 1) (cond (nil 1) (2))))
```

```{.output}
(NEGATIVE ZERO POSITIVE)
(NIL 2)
```

`(case key ((k ...) form ...) ... [(t form ...)])` evaluates the key
and runs the first clause whose list holds an object `eql` to it; a
last clause `(t ...)` takes any key.  `case-using` names the test:

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (case 3 ((1 2) 'low) ((3 4) 'mid) (t 'high)))
(p (case 9 ((1 2) 'low)))
(p (case "a" (("a") 'same) (t 'not-eql)))
(p (case-using #'equal "a" (("a") 'same) (t 'other)))
(p (case-using #'= 1.0 ((1) 'one) (t 'other)))
```

```{.output}
MID
NIL
NOT-EQL
SAME
ONE
```

Two strings are not `eql`, so `case` does not find `"a"`; Easy-ISLisp
compares strings as `equal`.  A key list that is not a list, or a `t`
clause before the last, is a `<program-error>`.

## Sequencing and iteration

`progn` evaluates its forms in order and returns the last value, or
`nil` (§14.5).  `(while test form ...)` evaluates its forms while the
test is true, and returns `nil`.  `for` has variables, each with an
initial value and a step, and ends when its end test is true:

```
(for ((var init [step]) ...)
     (end-test result-form ...)
  form ...)
```

Each time round, the forms run, then every step is evaluated with
the variables as they were, and only then are the variables
assigned; the result forms give the value, `nil` without them
(§14.6):

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (for ((i 0 (+ i 1)) (prev nil i)) ((= i 3) (list i prev))))
(p (for ((vec (vector 0 0 0 0 0)) (i 0 (+ i 1)))
        ((= i 5) vec)
     (setf (elt vec i) (* i i))))
(p (let ((i 0) (s 0))
     (while (< i 5) (setq s (+ s i)) (setq i (+ i 1)))
     s))
```

```{.output}
(3 2)
#(0 1 4 9 16)
10
```

A variable named twice in one `for` is a `<program-error>`.

## Non-local exits

Three pairs leave a form from inside it (§14.7.1):

- `(block name form ...)` and `(return-from name value)`, where the
  name is lexical: the `return-from` must be inside the block's text.
- `(catch tag-form form ...)` and `(throw tag-form value)`, where the
  tag is an object, compared with `eq`, and the `throw` may be in any
  function the `catch`'s forms call.  A number or character is no tag
  (a `<domain-error>`).
- `(tagbody tag-or-form ...)` and `(go tag)`, where the tags are the
  symbols in the body, and `go` resumes after one.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (block sum
     (for ((x '(1 a 2) (cdr x)) (s 0 (+ s (car x))))
          ((null x) s)
       (if (not (numberp (car x))) (return-from sum 'bad)))))
(defun find-it (l)
  (if (eq (car l) 'it) (throw 'found l) (find-it (cdr l))))
(p (catch 'found (find-it '(a b it c))))
(p (let ((n 0))
     (tagbody top (setq n (+ n 1)) (if (< n 3) (go top)))
     n))
```

```{.output}
BAD
(IT C)
3
```

Each has dynamic extent: a `return-from`, `throw` or `go` to a form
that has finished is a `<control-error>` (chapter 4), as is a `throw`
no `catch` awaits.  A tag in a `tagbody` is a symbol, once; a number
there is no tag, and `go` to one is a `<program-error>`.  The text
permits no other literal in a `tagbody`; `islisp` passes one over, as
Easy-ISLisp's test suite has it.

### unwind-protect

`(unwind-protect form cleanup ...)` evaluates the form, then the
cleanup forms however the form is left -- normally or by any exit
through it -- and returns the form's value (§14.7.2).  A cleanup form
may itself leave, but not to a place the exit in progress is passing
over: that is a `<control-error>`.

```{.islisp .run status="1" stderr="CONTROL-ERROR" .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defglobal log nil)
(p (catch 'done
     (unwind-protect (throw 'done 1) (setq log 'cleaned))))
(p log)
(p (block a (unwind-protect (return-from a 1) (return-from a 2))))
(block a (catch 'between
           (unwind-protect (return-from a 1) (throw 'between 2))))
```

```{.output}
1
CLEANED
2
```

The second exit to `a` replaces the first, which the text permits;
the last form's `throw` is to a `catch` the exit to `a` is passing
over.  Easy-ISLisp makes the second exit to `a` a `<control-error>`
too.
