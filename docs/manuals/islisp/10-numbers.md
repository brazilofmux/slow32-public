# Numbers

A number is an integer or a float, and nothing else: `<number>` has
the two classes `<integer>` and `<float>` below it, and they share no
instance (§19).  An integer is exact and of any size.  A float is an
IEEE 754 double.  The examples print with `p`, and some catch an
error with `caught`, which gives the class of what was signalled:

```
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
```

`numberp`, `integerp` and `floatp` test for the three classes;
`(numberp "17")` is `nil`, a string not being a number whatever it
holds.

## Comparison

```
(= x1 x2)   (/= x1 x2)
(< x1 x2)   (> x1 x2)   (<= x1 x2)   (>= x1 x2)
```

These compare the numbers' mathematical values (§19.1), an integer
with a float as well as two of a kind: `(= 3 3.0)` is `t`, though
`(eql 3 3.0)` is `nil`, `eql` comparing representations too.  The
comparison is exact.  `islisp` does not turn the integer into a float
first, which would round it; it takes the float's integral part as an
integer, compares that, and then the fraction.  So 2^53^ + 1, which
no double holds, is not equal to the double nearest it, and
100000000000000000001 is greater than `1e20`, whose value is
100000000000000000000 exactly:

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (= 3 3.0) (eql 3 3.0) (< 3 3.5) (> -3 -3.5)))
(p (list (= 100000000000000000001 1e20)
         (> 100000000000000000001 1e20)))
(let ((n (+ (expt 2 53) 1)))
  (p (list (= n (float n)) (< (float n) n))))
(p (< 1.0e300 (expt 10 400)))
```

```{.output}
(T NIL T T)
(NIL T)
(NIL T)
T
```

Easy-ISLisp compares through floats, and has `t` for the first `=` of
the second and third lines.  An argument that is not a number is a
`<domain-error>`.

The text gives each of these two arguments.  `islisp` lets `=`, `<`,
`>`, `<=` and `>=` take two or more, as Common Lisp does, each
argument compared with the next: `(< 1 2 3)` is `t`.  `/=` takes two.
Easy-ISLisp takes two only.

## Arithmetic

```
(+ x*)   (* x*)   (- x+)
(quotient dividend divisor+)   (reciprocal x)
```

`+` and `*` give the sum and the product of any number of
arguments, 0 and 1 for none.  `-` of one argument is its negation,
and of more, the first less each of the rest.  Integers in give an
integer out, of whatever size it needs.  A float among them makes the
answer a float, the integers converted as `float` converts them
(below):

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (+ 12 3) (+ 12 3.0) (+ 4 0.0) (+) (* 4.0 0) (*) (- 3 4 5)))
(p (* 4294967296 4294967296))
(p (- (expt 2 62) (expt 2 63)))
```

```{.output}
(15 15.0 4.0 0 0.0 1 -6)
18446744073709551616
-4611686018427387904
```

`quotient` divides the dividend by each divisor in turn.  For two
integers the answer is an integer when the divisor divides the
dividend and a float otherwise, so `(quotient 10 5)` is 2 and
`(quotient 1 2)` is 0.5.  `reciprocal` is `(quotient 1 x)`.  A zero
divisor, `0` or `0.0`, is a `<division-by-zero>`.

When the integers do not divide, `islisp` rounds the true quotient to
the nearest float, once.  Dividing the integers' floats would round
three times, and could not divide integers that have no float at all:

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(p (list (quotient 10 5) (quotient 1 2) (quotient 2 3 4)))
(p (list (quotient 2 -0.5) (reciprocal 2) (caught (quotient 0 0.0))))
(p (quotient (expt 10 30) 7))
(p (quotient (expt 10 400) (* 3 (expt 10 399))))
```

```{.output}
(2 0.5 0.16666666666666666)
(-4.0 0.5 <class division-by-zero>)
1.4285714285714285e29
3.3333333333333335
```

Easy-ISLisp makes `(quotient (expt 10 30) 7)` the integer
142857142857142857142857142857, which the text does not allow.

A float result too large for a double is a
`<floating-point-overflow>`, not an infinity: `(* 1.0e200 1.0e200)`.
One too small to be held at full precision, in the doubles' denormal
range or nothing, is a `<floating-point-underflow>`: `(* 1.0e-200
1.0e-200)`.  A sum or difference of zero is zero, and no underflow.

## max, min and abs

`(max x+)` and `(min x+)` give the greatest and the least argument,
compared by `>` and `<`.  The answer is the argument itself, so an
integer stays an integer: `(max 2.0 3)` is 3.  Among equal ones the
first is kept, which the text leaves to the implementation: `(max 2
2.0)` is 2 and `(max 2.0 2)` is 2.0.  `(abs x)` is the absolute value,
of the argument's class.

## The functions of analysis

```
(exp x)   (log x)   (expt x1 x2)   (sqrt x)
(sin x)   (cos x)   (tan x)   (atan x)   (atan2 x1 x2)
(sinh x)  (cosh x)  (tanh x)  (atanh x)
```

`*pi*` is the double nearest π, 3.141592653589793.  Angles are in
radians.  These give floats, with the exceptions the text makes for
exact answers:

- `(expt x1 x2)` of an integer and an integer not negative is an
  integer, of any size: `(expt 2 100)`.  Any other `expt` is a float.
  `(expt 0 0)` is 1, and `(expt x 0)` 1.0 for a float `x`.
- `(sqrt x)` of an integer that is a square is its root, an integer:
  `(sqrt 4)` is 2.  Of any other integer it is the float nearest the
  root, rounded once.

Where the text lets `(exp 0)`, `(sin 0)`, `(log 1)` and the rest be
`0` or `1` or their floats, `islisp` gives the float: `(exp 0)` is
1.0.  `(atan2 0 0)`, left to the implementation, is 0.0.

A number outside a function's domain is a `<domain-error>`: `(log x)`
for `x` not positive, `(sqrt x)` for `x` negative, `(atanh x)` for
`|x|` not below 1, and `(expt x1 x2)` for a negative `x1` and an
`x2` that is not an integer, or a zero `x1` and a zero float `x2`.
`(expt 0 x2)` for a negative `x2` is a `<division-by-zero>`.  A
result too large for a double is a `<floating-point-overflow>`:
`(exp 1000)`.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(p (list (expt 2 3) (expt 4 -2) (expt 100 0.5) (expt 2.0 0)))
(p (list (sqrt 4) (sqrt 2) (exp 0) (log 10)))
(p (list (sin 1) (atan2 1 1) (atan2 0.0 -0.5)))
(p (list (caught (log 0)) (caught (sqrt -1)) (caught (expt -8 0.5))))
(p (caught (exp 1000)))
```

```{.output}
(8 0.0625 10.0 1.0)
(2 1.4142135623730951 1.0 2.302585092994046)
(0.8414709848078965 0.7853981633974483 3.141592653589793)
(<class domain-error> <class domain-error> <class domain-error>)
<class floating-point-overflow>
```

Easy-ISLisp prints these to six digits, and signals errors of other
classes for `(log 0)` and `(expt -8 0.5)`.  The functions are musl's,
as the C library has them; the host build of `islisp` uses its host's,
which can differ from them in the last digit (§19 permits it).

## Floats

A float is written with digits on both sides of its point, an
exponent, or both (§19.2; chapter 3).  `*most-positive-float*` and
`*most-negative-float*` are the largest double and its negation,
±1.7976931348623157e308.  `islisp` has no negative zero, which the
text allows: `-0.0` reads as `0.0`, and `(- 0.0)` is `0.0`.

```
(float x)
(floor x)   (ceiling x)   (truncate x)   (round x)
```

`(float x)` is `x` for a float and, for an integer, the float nearest
it.  `floor`, `ceiling`, `truncate` and `round` make an integer of a
number: the nearest one toward negative infinity, toward positive
infinity, toward zero, and the nearest one, the even one when `x` is
halfway between two.  An integer is its own answer.  The answer has
whatever size it needs, so `(floor 1e30)` is the integer that `1e30`
stands for exactly:

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (float 2) (float 123456789123456789123456789)))
(p (list (floor -3.4) (ceiling -3.4) (truncate -3.9) (round -3.6)))
(p (list (round 2.5) (round 3.5) (round -0.5) (floor 7)))
(p (floor 1e30))
```

```{.output}
(2.0 1.2345678912345679e26)
(-4 -3 -3 -4)
(2 4 0 7)
1000000000000000019884624838656
```

Easy-ISLisp's `floor` and `truncate` of a float past its integers give
a float, or the largest of them.

## Integers

An integer is written in decimal, or after `#b`, `#o` or `#x` in base
2, 8 or 16 (§19.3; chapter 3), with any number of digits.  Arithmetic
on integers is exact at any size, as §19.3 requires.  An integer is
held in a word when it fits (31 bits of it on SLOW-32) and as a run
of 32-bit digits when it does not, the change made both ways as
results need it; a program sees one class, `<integer>`, and no
difference.

```
(div z1 z2)   (mod z1 z2)
(gcd z1 z2)   (lcm z1 z2)   (isqrt z)
```

`div` is the quotient rounded toward negative infinity, and `mod` the
remainder that goes with it, of the divisor's sign, so that `(= z1 (+
(* (div z1 z2) z2) (mod z1 z2)))` always holds.  A zero divisor is a
`<division-by-zero>`.  `gcd` is the greatest common divisor, never
negative, `(gcd 0 0)` being 0; `lcm` the least common multiple, never
negative.  `(isqrt z)` is the greatest integer whose square is not
more than `z`.  Each takes integers only; a float, even `4.0`, is a
`<domain-error>`.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(p (list (div -14 3) (mod -14 3) (div 14 -3) (mod 14 -3)))
(p (list (div -100000000000000000000000 7)
         (mod -100000000000000000000000 7)))
(p (list (gcd -15 24) (lcm 15 -24) (gcd 0 0) (isqrt 63)))
(p (isqrt 1000000000000002000000000000000))
(p (list (caught (div 1 0)) (caught (isqrt 4.0))))
```

```{.output}
(-5 1 -5 -1)
(-14285714285714285714286 2)
(3 120 0 7)
1000000000000000
(<class division-by-zero> <class domain-error>)
```

Easy-ISLisp takes floats in `gcd` and `isqrt`: `(isqrt 4.0)` is 2
there.

The size of an integer is limited by memory alone, with one
exception: `expt` raises an integer to a power that fits a word, and
a larger power of any integer but 0, 1 and -1 is a
`<storage-exhausted>`.

## Where integers meet floats

Wherever an integer must become a float -- `float`, `convert`, a float
among the arguments of `+`, a function of analysis, `~G` -- it becomes
the float nearest it, rounded once, as the text's coercion "as if by
`float`" asks.  An integer past the largest double has none, and is a
`<floating-point-overflow>`; it is never an infinity.

Three functions whose answer is a float work from the integer itself,
so that an integer past the doubles can still have one: `quotient`,
`sqrt` and `log`.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(p (float (+ (expt 2 95) (expt 2 42) 1)))
(p (list (caught (float (expt 10 400)))
         (caught (+ (expt 10 400) 1.0))))
(p (list (sqrt (+ (expt 10 400) 1)) (round (log (expt 10 400)))))
(p (caught (quotient 1 (expt 10 400))))
```

```{.output}
3.961408125713218e28
(<class floating-point-overflow> <class floating-point-overflow>)
(1.0e200 921)
<class floating-point-underflow>
```

The first line is the float nearest 2^95^ + 2^42^ + 1.  A float made a
digit at a time from the integer's 32-bit pieces would round at each
step and come out one unit low, as it did in `islisp` before this
chapter was written (ISSUES 16).  Easy-ISLisp converts `(expt 10 400)`
to an infinity: `(float (expt 10 400))` and `(sqrt (+ (expt 10 400)
1))` are `inf` there.

`islisp` also has two constants of its own, `*positive-infinity*` and
`*negative-infinity*`, which Easy-ISLisp has too.  They compare
beyond every number, and arithmetic on them gives what IEEE 754 does;
they print as `+Inf` and `-Inf`, which do not read back.
