# Objects

A program defines classes of its own with `defclass`, operations on
them with `defgeneric` and `defmethod`, and makes instances with
`create` (§15).  Chapter 4 placed these classes in the graph of all
classes; this chapter is how they are made and used.  The examples
print with `p`.

## defclass

```
(defclass name (superclass ...) (slot-spec ...) class-option ...)
```

defines a class and returns its name.  Each superclass is a class
already defined, given at most once; with none, the class is under
`<standard-object>` alone.  A slot spec is a name, or a list of the
name and slot options:

```
:initform form       the slot's value when create supplies none
:initarg name        the name create takes the slot's value by
:reader name         a generic function that reads the slot
:writer name         one that stores into it: (name value instance)
:accessor name       a reader, and setf of (name instance) stores
:boundp name         one that asks whether the slot has a value
```

`:reader`, `:writer`, `:accessor` and `:boundp` may each be given
more than once, `:initform` and `:initarg` once.  `(slot form)` is not
short for `(slot :initform form)`; the text forbids that (§15.1), and
it is a `<program-error>`, as is a slot named twice.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defclass point ()
  ((x :initarg x :initform 0 :accessor point-x)
   (y :initarg y :initform 0 :reader point-y :writer set-point-y)
   (label :initarg label :boundp label-p)))
(defglobal pt (create (class point) 'x 3))
(p (list (point-x pt) (point-y pt) (label-p pt)))
(setf (point-x pt) 10)
(set-point-y 20 pt)
(p (list (point-x pt) (point-y pt)))
```

```{.output}
(3 0 NIL)
(10 20)
```

Easy-ISLisp's `label-p` says `T` of the slot no one gave a value.

A slot with neither an initarg in the `create` nor an `:initform` has
no value; reading it is undefined in the text and a `<program-error>`
in `islisp`.  A slot with no reader, writer or accessor cannot be
reached at all.

The `:initform` is evaluated each time a slot needs it, and only
then: not when `create` was given the slot's initarg.  It sees the
variables and functions around the `defclass`, and the dynamic
variables as `create` finds them (§15.1):

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defglobal made 0)
(defdynamic *owner* 'nobody)
(defclass ticket ()
  ((serial :initarg serial :reader serial
           :initform (setq made (+ made 1)))
   (owner :initform (dynamic *owner*) :reader owner)))
(p (serial (create (class ticket) 'serial 99)))
(p (list (serial (create (class ticket))) made))
(p (dynamic-let ((*owner* 'ann)) (owner (create (class ticket)))))
```

```{.output}
99
(1 1)
ANN
```

Easy-ISLisp evaluates the `:initform` though the initarg was given,
and in the dynamic bindings of the `defclass`.

The class options are `(:abstractp t)`, which makes a class of which
`create` makes no instance, and `(:metaclass <standard-class>)`,
the only metaclass a `defclass` can name.  Each may be given once.

### Inheritance

A class inherits every slot of its superclasses; a slot defined in
more than one of them is one slot, whose `:initform` is the most
specific one's, and whose initargs are all of theirs (§15.1.3).  The
readers and writers are methods, and are inherited as methods are.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defclass animal ()
  ((sound :initarg sound :initform 'silence :reader sound)
   (legs :initform 4 :reader legs)))
(defclass bird (animal) ((sound :initform 'tweet) (legs :initarg legs)))
(p (list (sound (create (class bird))) (legs (create (class bird)))))
(p (legs (create (class bird) 'legs 2)))
```

```{.output}
(TWEET 4)
2
```

Easy-ISLisp answers `(TWEET TWEET)`: its bird's `legs` reads the
`sound` slot.

The class precedence list of a class is the class, then each direct
superclass's list in the order the `defclass` names them, with any
class that appears twice kept only at its rightmost place (§15.1.1).
Two direct superclasses may share no superclass but
`<standard-object>` and `<object>` (chapter 4).

## Generic functions

```
(defgeneric name lambda-list option-or-method ...)
```

defines a generic function, a function whose methods are chosen by
the classes of its arguments; it returns the name, and it is a
`<standard-generic-function>` that can be called, passed and applied
as any function can.  The name may be `(setf name)`: then `(setf
(name arg ...) value)` calls it with the value first (chapter 6).  The
options, each at most once:

```
(:method-combination standard)    the default, below
(:method-combination nil)         primary methods only
(:generic-function-class <standard-generic-function>)
(:method qualifier ... profile form ...)   a method, as defmethod
```

```
(defmethod name qualifier ... profile form ...)
```

adds a method.  The profile is a lambda list in which a required
parameter can be `(var class-name)`, which the argument must be an
instance of; a bare `var` stands for `(var <object>)`.  A method's
profile must have as many required parameters as the generic
function's lambda list, and a rest parameter if and only if it does
(§15.2.2.2).  `defmethod` needs a `defgeneric` first, but for the
methods a `defclass` makes; without one it is an
`<undefined-function>`.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defgeneric describe-it (x))
(defmethod describe-it ((x <integer>)) (list 'integer x))
(defmethod describe-it ((x <string>)) (list 'string (length x)))
(defmethod describe-it (x) 'something)
(p (mapcar #'describe-it (list 5 "four" 'x)))
```

```{.output}
((INTEGER 5) (STRING 4) SOMETHING)
```

Easy-ISLisp's `mapcar` refuses a generic function.

A method can specialize on any class, the built-in ones included.
The text makes a second method with the same specializers and
qualifiers a violation (§15.2.2); `islisp` lets the new one replace the
old, as a file loaded twice would want.

## Calling a generic function

A call finds the applicable methods -- those whose every specializer
the corresponding argument is an instance of -- and orders them, most
specific first: by the first parameter whose specializers differ,
the method whose class comes earlier in that argument's class
precedence list is the more specific (§15.3.2).

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defgeneric kind (x))
(defmethod kind ((x <object>)) '(object))
(defmethod kind ((x <list>)) (cons 'list (call-next-method)))
(defmethod kind ((x <symbol>)) (cons 'symbol (call-next-method)))
(defmethod kind ((x <null>)) (cons 'null (call-next-method)))
(p (kind nil))
(p (kind '(1)))
```

```{.output}
(NULL SYMBOL LIST OBJECT)
(LIST OBJECT)
```

`nil` is an instance of `<null>`, then `<symbol>`, then `<list>`, in
that order (§10.2).  Easy-ISLisp takes no `<symbol>` specializer.
With no applicable method, or none of them a
primary one, the call is an error: an `<undefined-function>` and a
`<program-error>`, respectively, in `islisp`.

### Standard method combination

A method with no qualifier is primary; `:before`, `:after` and
`:around` methods surround the primaries (§15.3.3.2):

1. The most specific `:around` method runs; its `call-next-method`
   runs the next `:around` method, and the last one's runs the rest.
2. Every `:before` method runs, most specific first.
3. The most specific primary method runs, and its value is the call's
   (or the `call-next-method`'s in the last `:around` method); its
   `call-next-method` runs the next primary method.
4. Every `:after` method runs, least specific first.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defglobal trail nil)
(defun note (x) (setq trail (cons x trail)))
(defgeneric work (x))
(defmethod work ((x <number>)) (note 'number) 'done)
(defmethod work ((x <integer>)) (note 'integer) (call-next-method))
(defmethod work :before ((x <integer>)) (note 'before-integer))
(defmethod work :before ((x <number>)) (note 'before-number))
(defmethod work :after ((x <integer>)) (note 'after-integer))
(defmethod work :after ((x <number>)) (note 'after-number))
(defmethod work :around ((x <number>))
  (note 'around-in)
  (let ((r (call-next-method))) (note 'around-out) (list 'wrapped r)))
(p (work 7))
(mapc #'p (reverse trail))
```

```{.output}
(WRAPPED DONE)
AROUND-IN
BEFORE-INTEGER
BEFORE-NUMBER
INTEGER
NUMBER
AFTER-NUMBER
AFTER-INTEGER
AROUND-OUT
```

The `:around` method's `call-next-method` returns the primary
method's value (§15.3.3.2); Easy-ISLisp's returns what the last
`:after` method returned.

`call-next-method` passes the original arguments on, whatever the
method has since assigned to its parameters; `(next-method-p)` says
whether there is a next method.  Both are local to the method's body
and keep working in a closure that outlives it.  `call-next-method`
in a `:before` or `:after` method, or with no next method, is a
`<program-error>`, as is any qualifier but these three.

With `(:method-combination nil)` only primary methods are allowed,
and a qualified method is a `<program-error>` at its `defmethod`.

## create and initialize-object

`(create class initarg value ...)` makes an instance: it makes one
whose slots have no values, calls the generic function
`initialize-object` with the instance and the list of initargs and
values, and returns the instance (§15.4).  The system's
`initialize-object` method, on `<standard-object>`, gives each slot
without a value the value of its initarg if there is one, else of its
`:initform` if there is one.  A program's methods -- usually `:after`
methods -- do more:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defclass rect ()
  ((w :initarg w :reader w)
   (h :initarg h :reader h)
   (area :reader area :writer set-area)))
(defmethod initialize-object :after ((r rect) initargs)
  (set-area (* (w r) (h r)) r))
(p (area (create (class rect) 'w 3 'h 4)))
```

```{.output}
12
```

The initargs must come in pairs (a `<program-error>` otherwise); an
initarg no slot takes is passed over.  `create` of a class that is
not a class is a `<domain-error>`, of an abstract or built-in class a
`<program-error>` (chapter 4).  A primary method on
`initialize-object` should call `call-next-method`, or the slots go
unfilled, and must return the instance.
