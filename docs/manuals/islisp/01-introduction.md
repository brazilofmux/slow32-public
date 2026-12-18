# Introduction

## The language

ISLISP was made by ISO's working group on Lisp, and published as
ISO/IEC 13816 in 1997, then again, revised, in 2007.  It was meant to
be a Lisp that industry could standardize on: smaller than Common
Lisp, larger than Scheme, and with nothing a compiler could not
compile well.  What it has:

- **Two namespaces.**  A name may be a variable and a function at
  once, as in Common Lisp; `(function f)`, written `#'f`, is the
  function.
- **Lexical scope**, with dynamic variables named apart:
  `(dynamic x)` is the dynamic `x`, never the lexical one.
- **Integers of any size**, floats, characters, strings, vectors,
  arrays of any rank, lists.
- **An object system**, ILOS: classes with multiple inheritance,
  generic functions dispatched on every argument, and the standard
  method combination with `:before`, `:after` and `:around` methods.
- **A condition system** whose errors are objects of classes, signalled
  and handled; a handler may continue a continuable one.
- **Streams** to files, strings and the standard input and output, and
  `format`.
- **Macros**, by `defmacro` and quasiquote.

It has no continuations, no packages, and no reader macros: a program
is read the same everywhere.

## A first program

```{.islisp .run .unlike}
;; factorials, a class of shapes, and a condition handled
(defun fact (n)
  (if (= n 0) 1 (* n (fact (- n 1)))))

(format (standard-output) "20! = ~A~%" (fact 20))
(format (standard-output) "30! = ~A~%" (fact 30))

(defclass <shape> () ())
(defclass <square> (<shape>) ((side :initarg side :reader side)))
(defclass <circle> (<shape>) ((radius :initarg radius :reader radius)))

(defgeneric area (shape))
(defmethod area ((s <square>)) (* (side s) (side s)))
(defmethod area ((c <circle>)) (* *pi* (radius c) (radius c)))

(mapc (lambda (s) (format (standard-output) "~A~%" (area s)))
      (list (create (class <square>) 'side 3)
            (create (class <circle>) 'radius 1.0)))

(format (standard-output) "~A~%"
        (block done
          (with-handler (lambda (c) (return-from done (class-of c)))
            (+ 1 'a))))
```

```{.output}
20! = 2432902008176640000
30! = 265252859812191058636308480000000
9
3.141592653589793
<class domain-error>
```

`fact` is an ordinary recursive function, and its thirtieth factorial
is an integer of thirty-three digits.  `defclass` makes three classes,
and `defgeneric` and `defmethod` a generic function with a method for
each of two of them; `create` makes an instance and gives its slots
values, and `area` chooses its method by the class of what it is
given.  `(+ 1 'a)` signals a condition of the class `<domain-error>`;
the handler that `with-handler` established gets it and leaves through
the block `done`, taking the class with it.

Easy-ISLisp prints the area of the circle `3.14159`, at six digits.
`islisp` prints a float with as many digits as it takes to read it
back as the same number (chapter 10).

## The interpreter

`islisp` reads a program's forms one at a time and evaluates each as
it is read; there is no compiler.  It is written in C, and built for
SLOW-32 twice, by clang and by the self-hosted stage08 C compiler,
which make programs that print the same bytes.  It is in the SLOW-32
kit, `islisp.s32x`, and in the container `slow32:kit`.

```
islisp first.lsp
```

runs the program in `first.lsp`; `islisp` alone reads forms from its
input and prints each one's value.  Chapter 2 says how it is run.

## What SLOW-32 changes

Nothing in a program's text.  What is left to the implementation is
listed in appendix B, and among it:

- **Numbers.**  Integers are of any size.  Floats are IEEE 754 doubles,
  printed in the fewest digits that read back as the same float.
- **Files.**  A file is named as the host names it, and read and
  written through the SLOW-32 host interface.  The standard input and
  output are the program's own; with no terminal, what a program reads
  is its input, a line at a time.
- **Errors.**  An error no handler takes ends the program: its class
  and a message are written to the standard error, and the exit status
  is 1 (chapter 2).

## How it is tested

The ISLISP verification suite, the working group's tests as
Easy-ISLisp keeps them, is 23 files and 9,585 checks.  `islisp` passes
every one on the host and on SLOW-32, but for a handful that test
Easy-ISLisp's own choices rather than the text; `islisp/docs/oracle.md`
names them.  The programs of the gate are also run under Easy-ISLisp,
and must print what it prints.  And the examples of this manual are
checked as the preface says.
