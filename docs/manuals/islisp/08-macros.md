# Macros and coercions

A macro is a function from forms to forms: where it is named in a
form, the form it returns is evaluated in that form's place (§16).
The backquote writes such forms.  This chapter also covers `the` and
`assure`, which say what class a value is, and `convert`, which
makes an object of one class from an object of another (§17).  The
examples print with `p`.

## defmacro

```
(defmacro name lambda-list form ...)
```

defines a macro and returns its name.  A form `(name argument ...)`
calls the macro's function with the arguments unevaluated -- the
forms as written -- and evaluates the form it returns, which may be a
macro form in turn.  The lambda list is a function's, `&rest` or
`:rest` included.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro swap (a b)
  (let ((tmp (gensym)))
    `(let ((,tmp ,a)) (setq ,a ,b) (setq ,b ,tmp))))
(defglobal x 1)
(defglobal y 2)
(swap x y)
(p (list x y))
(defmacro my-inc (place) `(setf ,place (+ ,place 1)))
(defglobal v (vector 10 20))
(my-inc (aref v 1))
(p v)
```

```{.output}
(2 1)
#(10 21)
```

A macro is not a function: `(function swap)` is an
`<undefined-function>`, and it cannot be passed to `funcall` or
`mapcar`.  A macro form can be a place for `setf` (chapter 6); a
macro can expand into a defining form, and a defining form so made at
toplevel is at toplevel (§16):

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro defsquare (name) `(defun ,name (x) (* x x)))
(defsquare sq)
(p (sq 12))
```

```{.output}
144
```

`gensym` gives a symbol that no other is `eq` to (chapter 9), so a
variable the macro introduces cannot capture one of the program's.
`flet` and `labels` shadow a macro of the same name as they shadow a
function.

### When a macro is expanded

The text expands every macro while the program is prepared, before it
runs, and asks that a macro be defined before any form that uses it
and be defined once (§16).  `islisp` expands a macro form each time it
evaluates it.  So a function may use a macro defined after the
function, so long as the macro exists when the function runs, and a
macro's function runs as often as its form is evaluated:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defglobal expansions 0)
(defmacro counted (x) (setq expansions (+ expansions 1)) x)
(defun f () (counted 1))
(f)
(f)
(p expansions)
```

```{.output}
2
```

The text forbids a macro's function side effects such as the one
above; a program meant for another ISLISP should keep to that.
`defmacro` cannot name a special operator: `(defmacro if ...)` is a
`<program-error>`, as `(defun if ...)` is.

## The backquote

`` `form `` is `(quasiquote form)`: it is `form` unevaluated, except
that `,x` within it -- `(unquote x)` -- is replaced by the value of
`x`, and `,@x` -- `(unquote-splicing x)` -- by the elements of the
list that is the value of `x` (§16).  It works within lists, dotted
lists and vectors.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p `(list ,(+ 1 2) 4))
(p (let ((name 'a)) `(list name ,name ',name)))
(p `(a ,(+ 1 2) ,@(create-list 3 'x) b))
(p `((foo ,(- 10 3)) ,@(cdr '(c)) . ,(car '(cons))))
(p `#(1 ,(+ 1 1) ,@(list 3 4)))
```

```{.output}
(LIST 3 4)
(LIST NAME A (QUOTE A))
(A 3 X X X B)
((FOO 7) . CONS)
#(1 2 3 4)
```

The value after `,@` must be a proper list, or it is a
`<domain-error>`; the list is copied into the result, never shared.
A `,` or `,@` outside any backquote is an `<undefined-function>`.

Backquotes nest.  A comma belongs to the innermost backquote around
it, and only the outermost level's are replaced: `,,x` is replaced by
the value of `x` with one comma left, and `,',x` by the value quoted.
The results are written in the long form (chapter 3):

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p `(a `(b ,(+ 1 2) ,(foo ,(+ 1 3) d) e) f))
(p (let ((name1 'x) (name2 'y))
     `(a `(b ,,name1 ,',name2 d) e)))
```

```{.output}
(A (QUASIQUOTE (B (UNQUOTE (+ 1 2)) (UNQUOTE (FOO 4 D)) E)) F)
(A (QUASIQUOTE (B (UNQUOTE X) (UNQUOTE (QUOTE Y)) D)) E)
```

These are §16's examples and its answers, `` `(b ...) `` written out.
Easy-ISLisp names the inner backquote `quasi-quote`.

## the and assure

`(the class-name form)` and `(assure class-name form)` evaluate the
form and return its value, saying that the value is an instance of
the class (§17).  When it is not, `assure` is a `<domain-error>`;
`the` is undefined in the text and a `<domain-error>` too in `islisp`.
A class name that names no class is an `<undefined-entity>`.

```{.islisp .run status="1" stderr="DOMAIN-ERROR"}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (the <integer> 10) (assure <number> 10)))
(assure <float> 10)
```

```{.output}
(10 10)
```

## convert

`(convert object class-name)` makes an object of the named class
from the object (§17).  Down the side, the class of the object;
across the top, the class named; `=` returns the object itself, `-`
is a `<domain-error>`:

```
from \ to   character integer float  symbol string g-vector list
character       =        a      -      b      -       -       -
integer         c        =      d      -      e       -       -
float           -        -      =      -      f       -       -
symbol          -        -      -      =      g       -       -
string          -        h      h      i      =       j       k
g-vector        -        -      -      -      -       =       k
list            -        -      -      -      -       l       =
```

- a. The character's code: `(convert #\a <integer>)` is 97.
- b. The symbol whose name is the one character, made as `|a|` is.
- c. The character with that code, a code point of Unicode's
  (chapter 9); outside them a `<domain-error>`.
- d. The float nearest the integer (chapter 10); past the largest, a
  `<floating-point-overflow>`.
- e. The integer in decimal, as `~D` writes it: `"-5"`.
- f. The float as `~S` writes it: `"1.5"`, `"1.0e30"`.
- g. The symbol's name, as it is: `"ABC"`, `"aBc"`.
- h. The number the string is the textual representation of, as
  `parse-number` reads it (chapter 10), when it is one of the class
  named; else a `<domain-error>`.  `"#x1F"` is 31; `"12"` is no float.
- i. The symbol of that name, the case as it is: `(convert "abc"
  <symbol>)` is `|abc|`.
- j. A vector of the string's characters.
- k. A list of the elements.
- l. A vector of the list's elements.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (convert 3 <float>) (convert #\a <integer>)
         (convert 65 <character>)))
(p (list (convert "abc" <general-vector>) (convert #(a b) <list>)))
(p (list (convert "#x1F" <integer>) (convert "1.5" <float>)))
(p (list (convert 'abc <string>) (convert "abc" <symbol>)))
```

```{.output}
(3.0 97 #\A)
(#(#\a #\b #\c) (A B))
(31 1.5)
("ABC" |abc|)
```

A float is not converted to an integer: `floor`, `ceiling`, `round`
and `truncate` say which integer (chapter 10).  A character is not
converted to a string; `(create-string 1 c)` makes one.  `convert` to
`<object>` returns the object, which the text does not provide and
Easy-ISLisp refuses; to any other class it is a `<domain-error>`.

Easy-ISLisp writes the symbols `|abc|` and `|a|` without their bars,
and the strings with their quotes escaped.
