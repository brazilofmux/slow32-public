# Lists

A list is `nil`, the empty list, or a cons: `<list>` has the two
classes `<null>` and `<cons>` below it (§21).  A cons holds two
objects, its car and its cdr.  A list of more than one element is
conses linked through their cdrs, the last cdr `nil`.  The examples
print with `p`, and some catch an error with `caught`, as in chapter
10.

## Conses

```
(cons obj1 obj2)   (car cons)   (cdr cons)
(set-car obj cons)   (set-cdr obj cons)
(setf (car cons) obj)   (setf (cdr cons) obj)
(consp obj)   (null obj)   (listp obj)
```

`cons` makes a cons of its two arguments, car first.  A cons whose cdr
is not a list is written with a dot, `(a . 3)`, and one whose cdr is a
list as the list it begins, `(a b c)` for `(a . (b . (c . nil)))`
(chapter 3).  `car` and `cdr` give the two halves.  Either of them of
anything but a cons is a `<domain-error>`, `nil` included: `(car
nil)` is an error in ISLISP, not `nil` as in Common Lisp.

`set-car` and `set-cdr` replace a half and give the new value, the
cons coming last; `(setf (car x) v)` is the same as `(set-car v x)`.

`consp` is `t` for a cons, `null` for `nil` alone, and `listp` for
either.  `listp` looks no further than that, so a dotted list and a
circular one are lists to it.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (cons 'a '()) (cons '(a) '(b c d)) (cons 'a 3)))
(let ((x (list 'apple 'orange)))
  (p (list x (cdr x) (setf (cdr x) 'banana) x (cdr x))))
(let ((x (list 1 2)))
  (p (list (set-car 9 x) (set-cdr 8 x) x)))
(p (list (consp '(a . b)) (consp '()) (null '()) (null 0)))
(p (list (listp '(a . b)) (listp "abc") (listp #(1 2))))
```

```{.output}
((A) ((A) B C D) (A . 3))
((APPLE . BANANA) (ORANGE) BANANA (APPLE . BANANA) BANANA)
(9 8 (9 . 8))
(T NIL T NIL)
(T NIL NIL)
```

## Making lists

```
(list obj*)   (create-list i [initial-element])
(append list*)   (reverse list)   (nreverse list)
```

`list` makes a new list of its arguments; `(list)` is `nil`.
`(create-list i x)` makes a list of `i` elements, each `x`.  Without
`x` the elements are `nil`, which the text leaves to the
implementation.  An `i` that is not an integer, or is negative, is a
`<domain-error>`.

`append` makes one list of the elements of its lists, in order, and
gives `nil` for none.  It copies the conses of every list but the
last, and the last is shared: the result ends in it, the very conses
(the text leaves this to the implementation).  Each argument must be
a list, the last one too, so `(append '(1) 2)` is a `<domain-error>`,
where Common Lisp makes `(1 . 2)`.

`reverse` gives a new list, the elements in the opposite order, and
leaves its argument alone.  `nreverse` makes its result from the
argument's own conses, which it reverses in place.  After it, the
variable that held the list holds its old first cons, now the last:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (list 'a (+ 3 4) 'c) (list) (create-list 3 17)))
(p (list (append '(a b c) '(d e f)) (append) (append '() '(1))))
(let* ((x (list 1)) (y (list 2)) (z (append x y)))
  (p (list z (eq (cdr z) y) (eq z x))))
(let* ((x (list 'a 'b 'c)) (y (nreverse x)))
  (p (list x y (reverse y) y)))
```

```{.output}
((A 7 C) NIL (17 17 17))
((A B C D E F) NIL (1))
((1 2) T NIL)
((A) (C B A) (A B C) (C B A))
```

A literal may be changed in `islisp`, as chapter 6 says, though §21.3
says `nreverse` should not be given one.

## Finding

```
(member obj list)   (assoc obj association-list)
```

`member` gives the part of the list that begins with the first element
`eql` to `obj`, or `nil`.  `assoc` takes a list of conses, an
association list, and gives the first whose car is `eql` to `obj`, or
`nil`.  Both compare by `eql`, so a string is found only as the same
string, and a number only as one of the same class:

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(p (list (member 'c '(a b c a b c)) (member 'g '(a b c))))
(p (list (member 1.0 '(1 1.0)) (member "a" '("a"))))
(p (list (assoc 'a '((a . 1) (a . 2))) (assoc 'c '((a . 1)))))
(p (caught (assoc 'c '(nil (c . 1)))))
```

```{.output}
((C A B C) NIL)
((1.0) NIL)
((A . 1) NIL)
<class domain-error>
```

An association list's elements must be conses: `nil` among them is a
`<domain-error>`, as the text says.  Easy-ISLisp finds `"a"` in
`'("a")` and passes over the `nil`.

## Mapping

```
(mapcar function list+)    (maplist function list+)
(mapc function list+)      (mapl function list+)
(mapcan function list+)    (mapcon function list+)
```

Each calls the function on one argument from each list, as many times
as the shortest list has elements, in order from the first.
`mapcar`, `mapc` and `mapcan` pass the elements; `maplist`, `mapl` and
`mapcon` pass the lists themselves and then each of their cdrs in
turn.  What comes back differs:

- `mapcar` and `maplist` give a new list of the function's results.
- `mapc` and `mapl` give their first list, the results being for their
  side effects.
- `mapcan` and `mapcon` join the results, which must be lists, into
  one, by changing their last cdrs rather than copying them.

The function must be a function object, `#'car` or a `lambda`; a
symbol, `'car`, is a `<domain-error>`, a symbol not being a function
in ISLISP.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(p (mapcar #'cons '(a b c) '(1 2 3)))
(p (let ((x 0)) (mapc (lambda (v) (setq x (+ x v))) '(3 5)) x))
(p (maplist #'append '(1 2 3 4) '(1 2) '(1 2 3)))
(p (mapcan (lambda (x) (if (> x 0) (list x))) '(-3 4 0 5 -2 7)))
(p (mapcon #'list '(1 2 3 4)))
(p (mapc #'list '(1 2) '(3)))
```

```{.output}
((A . 1) (B . 2) (C . 3))
8
((1 2 3 4 1 2 1 2 3) (2 3 4 2 2 3))
(4 5 7)
((1 2 3 4) (2 3 4) (3 4) (4))
(1 2)
```

## Lists that do not end

A list given to a function that walks it -- `reverse`, `append`,
`member`, `assoc`, the mapping functions -- must end in `nil`.  One
that ends in something else, `(a b . c)`, or never ends, its last cdr
pointing back into it, is a `<domain-error>` in each.  `islisp`
notices a circular list by walking a second pointer at half the speed
of the first, which the first meets again if the list comes round.

The sequence functions of chapter 12 are the exception the text
makes: the `length` of a dotted list is its conses, so `(length '(a b
. c))` is 2 (§25), and `elt` and `subseq` reach the elements those
conses hold.  A circular list has no length, and is a `<domain-error>`
there too:

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(let ((x (list 1 2 3)))
  (setf (cdr (cdr (cdr x))) x)
  (p (list (listp x) (caught (length x)) (caught (reverse x)))))
(p (list (caught (reverse '(a b . c))) (length '(a b . c))))
```

```{.output}
(T <class domain-error> <class domain-error>)
(<class domain-error> 2)
```

Easy-ISLisp does not return from `length` of a circular list, and
takes a dotted list in `reverse`, `append`, `member` and `mapcar`.
Before this chapter was written `islisp` did not return either, and
gave a `<program-error>` for a dotted list in all of these (ISSUES
17).  `apply`'s last argument, dotted, is still a `<program-error>`,
the text's `improper-argument-list`.  The printer has no such guard:
printing a circular list does not end.

## Running out

Every cons is storage, and storage can run out: in `islisp` on SLOW-32
the heap is 32 MB, room for some 700,000 conses and no more.  Running out is a
`<storage-exhausted>` (the text's `cannot-create-cons` and
`cannot-create-list`), which a handler can take like any other
condition.  `islisp` holds back a little storage to be used while it
signals, so the condition and the handler have some; once the handler
has left and the list it was building has become garbage, the storage
is there again:

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(p (caught (length (create-list 5000000))))
(p (caught (length (create-list 5000000))))
(p (length (create-list 1000 0)))
```

```{.output}
<class storage-exhausted>
<class storage-exhausted>
1000
```

The host build of `islisp` has its host's memory, and makes the list.
Easy-ISLisp makes it too, having more storage.
