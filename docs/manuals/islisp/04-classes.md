# Classes, scope and extent

Every object in ISLISP is an instance of a class, and the classes,
the program's and the language's, form one graph (§10).  This chapter
draws that graph as `islisp` has it, then says where an identifier
means what it means -- its scope -- and how long what it names lasts --
its extent (§11).  Defining classes of one's own, with slots, generic
functions and methods, is chapter 7.

## The class of an object

`class-of` gives an object's class, the one it is a direct instance
of, and `(class name)` the class a name names.  `instancep` asks
whether an object is an instance of a class or of one under it,
`subclassp` whether one class is under another; a class is not a
subclass of itself.  The examples of this chapter print with `p`:

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (class-of 1) (class-of 1.5) (class-of #\a)))
(p (list (class-of "s") (class-of 'a) (class-of nil)))
(p (list (class-of '(1)) (class-of #(1)) (class-of #2a((1)))))
(p (list (class-of #'car) (eq (class-of 2) (class <integer>))))
```

```{.output}
(<class integer> <class float> <class character>)
(<class string> <class symbol> <class null>)
(<class cons> <class general-vector> <class general-array*>)
(<class function> T)
```

An integer of any size is an `<integer>`; Easy-ISLisp's `class-of`
gives `<fixnum>` or `<bignum>`, classes of its own below `<integer>`.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (instancep nil (class <list>))
         (instancep nil (class <symbol>))
         (instancep 1 (class <object>))))
(p (list (subclassp (class <string>) (class <basic-vector>))
         (subclassp (class <integer>) (class <integer>))))
```

```{.output}
(T T T)
(T NIL)
```

`(class name)` of a name that names no class is an
`<undefined-entity>`; `class-of` takes anything.

## The predefined classes

The classes of the language, each under the one it is indented
beneath (§10, Figure 1):

```
<object>
  <basic-array>
    <basic-array*>
      <general-array*>
    <basic-vector>
      <general-vector>
      <string>
  <built-in-class>
  <character>
  <function>
    <generic-function>
      <standard-generic-function>
  <list>
    <cons>
    <null>          also under <symbol>
  <symbol>
    <null>
  <number>
    <float>
    <integer>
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
  <standard-class>
  <standard-object>
  <stream>
```

There are no others: `islisp` adds no classes of its own, and none of
these is under another except as drawn.  `<null>`, the class of `nil`
alone, is under both `<symbol>` and `<list>`, in that order.  A
vector is a `<general-vector>`, an array of any other rank a
`<general-array*>`, a string a `<string>`.  A function made by `lambda`
or `defun` and a built-in function alike are `<function>`s; a generic
function is a `<standard-generic-function>`, which is not under
`<standard-object>` (§10.2 leaves that open).  Every stream is a
`<stream>`.

### Metaclasses

A class is an object too, and its class is its metaclass (§10.1).  A
class defined by `defclass` is a `<standard-class>`, and so is
`<standard-object>`, the class every such class is under.  Each other
predefined class is a `<built-in-class>`: a program can make no
instance of it with `create`, and `defclass` takes none of them as a
superclass.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defclass point () ())
(p (class-of (class point)))
(p (class-of (class <standard-object>)))
(p (class-of (class <integer>)))
(p (class-of (class <standard-class>)))
(p (instancep (create (class point)) (class <standard-object>)))
```

```{.output}
<class standard-class>
<class standard-class>
<class built-in-class>
<class built-in-class>
T
```

The text leaves one knot here.  §10.2 forbids `create` on a built-in
class, and §10 puts every standard class under `<standard-object>`,
which `<error>` is not -- yet §29.2 makes a condition with `(create
(class <simple-error>) ...)`.  `islisp` keeps the error classes
built-in and lets `create` make instances of `<error>` and the classes
under it, so that §29's example runs (chapter 14).  `<serious-condition>`
and `<storage-exhausted>` it will not make.

```{.islisp .run status="1" stderr="PROGRAM-ERROR" .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (class-of (create (class <simple-error>)
                    'format-string "~A"
                    'format-arguments '(1))))
(create (class <integer>))
```

```{.output}
<class simple-error>
```

Easy-ISLisp refuses both, and `defclass` inside any other form; it
writes a program's class with its name as written, `<class POINT>`, as
`islisp` does.

### Multiple inheritance

A class may have several direct superclasses, but two of them may
share no superclass other than `<standard-object>` and `<object>`
(§10).  The class precedence list, most specific first, decides which
method applies (chapter 7):

```{.islisp .run status="1" stderr="PROGRAM-ERROR" .unlike}
(defclass shape () ())
(defclass named () ())
(defclass circle (shape named) ())
(defgeneric what (x))
(defmethod what ((x named)) 'named)
(defmethod what ((x shape)) 'shape)
(format (standard-output) "~S~%" (what (create (class circle))))
(defclass square (shape) ())
(defclass both (circle square) ())
```

```{.output}
SHAPE
```

The last `defclass` is a `<program-error>`, as `circle` and `square`
are both under `shape`; it ends the program above.

## Namespaces

An identifier has a meaning in each of six namespaces at once (§11):
variable, dynamic variable, function, class, block and `tagbody` tag.
Where it stands decides which one is meant.

```{.islisp .run .unlike}
(defglobal x 'variable)
(defdynamic x 'dynamic)
(defun x () 'function)
(defclass x () ())
(defun p (x) (format (standard-output) "~S~%" x))
(p (list x (dynamic x) (x) (class-of (create (class x)))))
(p (block x (return-from x 'block)))
(p (let ((r nil))
     (tagbody (go x) (setq r 'skipped) x (setq r 'tag))
     r))
```

```{.output}
(VARIABLE DYNAMIC FUNCTION <class X>)
BLOCK
TAG
```

Easy-ISLisp mixes the function and class namespaces: there, `(x)`
after `(defclass x ...)` is an `<undefined-function>`.

## Scope

A name's scope is the text where it has its meaning.  A binding form
-- `let`, `flet`, a lambda list -- gives the name a meaning in its body
that shadows any outer one, in the same namespace only.  `let` binds
all its names at once, so its initial forms see the outer names;
`let*` binds them one by one; `flet`'s functions cannot call
themselves, `labels`' can.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (let ((x 1)) (let ((x 2) (y x)) (list x y))))
(p (let ((x 1)) (let* ((x 2) (y x)) (list x y))))
(p (let ((car 5)) (list car (car '(1)))))
(p (labels ((ev (n) (if (= n 0) t (od (- n 1))))
            (od (n) (if (= n 0) nil (ev (- n 1)))))
     (ev 10)))
```

```{.output}
(2 1)
(2 2)
(5 1)
T
```

A function sees the names around its definition, not those around
its call.  A dynamic variable is the other way: `dynamic` finds the
most recent `dynamic-let` still active, wherever it was written
(§14.3), and a name can be lexical and dynamic at once:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defglobal today 'wednesday)
(defun what-is-today () today)
(p (let ((today 'thursday)) (what-is-today)))
(defdynamic *color* 'red)
(defun what-color () (dynamic *color*))
(p (list (what-color)
         (dynamic-let ((*color* 'green)) (what-color))))
(p (let ((*color* 'blue))
     (dynamic-let ((*color* 'gray))
       (list *color* (dynamic *color*)))))
```

```{.output}
WEDNESDAY
(RED GREEN)
(BLUE GRAY)
```

The names of the language's functions, special operators and
constants are in the toplevel scope, and a program may shadow them
like any other.  A constant -- `*pi*`, `*most-positive-float*` or one
of `defconstant`'s -- can be bound by `let`, and the binding assigned,
but the constant itself cannot (§14.1):

```{.islisp .run status="1" stderr="PROGRAM-ERROR" .unlike}
(defconstant limit 10)
(defun p (x) (format (standard-output) "~S~%" x))
(p (let ((limit 3)) (setq limit 4) limit))
(p limit)
(setq limit 11)
```

```{.output}
4
10
```

Easy-ISLisp refuses the `setq` of the local binding too.

`islisp` lets `defun` define a function the language already has --
§12.8's own example defines `caar` -- and the program's definition
replaces it from then on.  A reserved name, one with `:` or `&` in it,
cannot be bound or defined at all (chapter 3), nor can `t` or `nil`.

## Extent

An object lasts while it can be reached, and the collector takes it
after (§11.4): its extent is indefinite.  So does a binding that a
function made inside its scope still refers to, after the form that
made it has returned:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defun make-counter () (let ((n 0)) (lambda () (setq n (+ n 1)))))
(defglobal c1 (make-counter))
(defglobal c2 (make-counter))
(p (list (funcall c1) (funcall c1) (funcall c2)))
```

```{.output}
(1 2 1)
```

What `block`, `catch`, `tagbody` and `dynamic-let` establish has
dynamic extent: it ends when the form does.  A function may keep a
`return-from` for a block that has ended, but calling it is a
`<control-error>` (§14.7):

```{.islisp .run status="1" stderr="CONTROL-ERROR"}
(defglobal escape nil)
(format (standard-output) "~S~%"
        (block b (setq escape (lambda () (return-from b 1))) 2))
(funcall escape)
```

```{.output}
2
```
