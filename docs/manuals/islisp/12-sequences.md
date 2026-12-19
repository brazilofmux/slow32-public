# Arrays, vectors, strings and sequences

An array holds objects in places numbered by a tuple of indices, one
for each of its dimensions, counting from 0 (§22).  A vector is an
array of one dimension, and a string a vector that holds only
characters (§23, §24).  A sequence is a vector, a string or a list,
and the sequence functions take any of them (§25).  The examples print
with `p`, and some catch an error with `caught`, as in chapter 10.

## The array classes

```
<basic-array>
    <basic-vector>
        <general-vector>
        <string>
    <basic-array*>
        <general-array*>
```

The classes in the first column but one, `<basic-array>`,
`<basic-vector>` and `<basic-array*>`, are abstract: every array is an
instance of one of the three at the leaves.  A vector of any objects
is a `<general-vector>`, a string a `<string>`, and an array of 0, 2
or more dimensions a `<general-array*>`.  `islisp` has no others.
`basic-array-p`, `basic-array*-p`, `general-array*-p`,
`basic-vector-p`, `general-vector-p` and `stringp` test for them:

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defun classes (x)
  (list (basic-array-p x) (basic-vector-p x) (general-vector-p x)
        (basic-array*-p x) (general-array*-p x)))
(mapc (lambda (x) (p (classes x)))
      '((a b c) "abc" #(a b c) #1a(a b c) #2a((a) (b) (c))))
```

```{.output}
(NIL NIL NIL NIL NIL)
(T T NIL NIL NIL)
(T T T NIL NIL)
(T T T NIL NIL)
(T NIL NIL T T)
```

An array is written `#na` and its contents as nested lists, `n` the
number of dimensions (§22.2; chapter 3): `#2a((1 2) (3 4))` has two
rows of two.  A vector is written `#(a b c)`, which `#1a(a b c)` also
reads as, and a string between double quotes.  `#0a5` is an array of
no dimensions, holding the one element 5.

## Arrays

```
(create-array dimensions [initial-element])
(aref basic-array z*)   (garef general-array z*)
(set-aref obj basic-array z*)   (set-garef obj general-array z*)
(setf (aref basic-array z*) obj)   (setf (garef general-array z*) obj)
(array-dimensions basic-array)
```

`create-array` makes an array of the dimensions listed, each element
the initial element, or `nil` when none is given (the text leaves it
to the implementation).  A list of one dimension makes a
`<general-vector>`, and the empty list an array of no dimensions.
A dimension that is not an integer, or is negative, or a list that is
not a proper one, is a `<domain-error>`.

`aref` takes one index for each dimension.  An index that is not an
integer, or is negative, is a `<domain-error>`; one past its
dimension, or the wrong number of them, is a `<program-error>` (the
text's `index-out-of-range`).  `garef` is `aref` for the general
arrays alone, and of a string is a `<domain-error>`.  `set-aref` and
`set-garef` store an element and give it back, the value coming
first; `setf` of `aref` and `garef` does the same.
`array-dimensions` lists the dimensions, of strings and vectors too.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(defglobal array1 (create-array '(2 2 3) 0))
(setf (aref array1 0 1 2) 3.14)
(p array1)
(p (list (aref array1 0 1 2) (set-aref 51.3 array1 0 1 2)))
(p (list (create-array '(2) 0.0) (aref (create-array '() 19))))
(p (list (array-dimensions array1) (array-dimensions "foo")))
(p (list (caught (aref array1 0 1 3)) (caught (aref array1 0 1))))
(p (caught (garef "abc" 1)))
```

```{.output}
#3a(((0 0 0) (0 0 3.14)) ((0 0 0) (0 0 0)))
(3.14 51.3)
(#(0.0 0.0) 19)
((2 2 3) (3))
(<class program-error> <class program-error>)
<class domain-error>
```

Easy-ISLisp leaves an element made without an initial element
unfilled, printing it `<undef*>`; it takes `1.0` as an index, and
gives a `<program-error>` for `garef` of a string.

## Vectors

```
(create-vector i [initial-element])   (vector obj*)
```

`create-vector` makes a general vector of `i` elements, each the
initial element or `nil`, which Easy-ISLisp leaves unfilled.
`vector` makes one of its arguments.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (create-vector 3 17) (create-vector 2) (vector 'a 'b 'c)))
(p (list (vector) (general-vector-p (vector))))
```

```{.output}
(#(17 17 17) #(NIL NIL) #(A B C))
(#() T)
```

## Strings

```
(create-string i [initial-character])
(string= string1 string2)   (string/= string1 string2)
(string< string1 string2)   (string> string1 string2)
(string<= string1 string2)  (string>= string1 string2)
(char-index char string [start-position])
(string-index substring string [start-position])
(string-append string*)
```

A string's elements are characters, Unicode's in `islisp`, and its
indices count characters (chapter 9).  `create-string` makes a string
of `i` characters, each the initial character or a space; an initial
character that is not a character is a `<domain-error>`.

The comparisons go character by character, by the characters' codes,
and a string that is the beginning of another is less than it:
`(string< "abcd" "abcde")` is `t`.  So upper-case letters come before
lower-case ones, and a letter past ASCII after both.  The text lets
the value for a true comparison be anything but `nil`; in `islisp` it
is `t`.

`char-index` gives the index of a character in a string, and
`string-index` the index where a substring begins, or `nil` when it is
not there.  Each looks from the start position on, 0 if none is
given, and the index it gives counts from the string's beginning.
A start position must be an index of the string: one at its end or
past it is a `<program-error>`, as Easy-ISLisp's suite has it, so
`(char-index #\a "abc" 3)` is an error and not `nil`.

`string-append` makes a new string of its strings' characters in
order, `""` for none, and always a new one, even of one string.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(p (list (create-string 3 #\a) (create-string 2) (create-string 0)))
(p (list (string= "abcd" "abcd") (string< "abcd" "abcde")
         (string> "b" "abc") (string< "Z" "a") (string< "z" "λ")))
(p (list (char-index #\b "abcab") (char-index #\b "abcab" 2)
         (char-index #\B "abcab") (caught (char-index #\a "abc" 3))))
(p (list (string-index "bar" "foobar") (string-index "foo" "foobar" 1)
         (string-index "" "foo")))
(p (list (string-append "abc" "" "def") (string-append)))
```

```{.output}
("aaa" "  " "")
(T T T T T)
(1 4 NIL <class program-error>)
(3 NIL 0)
("abcdef" "")
```

§24 says a string written in a program is immutable.  `islisp` lets
it be changed, as it does every literal (chapter 6).  Easy-ISLisp
writes strings in this example with a backslash before each double
quote.

## The sequence functions

```
(length sequence)
(elt sequence z)
(set-elt obj sequence z)   (setf (elt sequence z) obj)
(subseq sequence z1 z2)
(map-into destination function sequence*)
```

`length` gives a sequence's number of elements: a vector's dimension,
a string's characters, a list's elements at its top level.  For a
dotted list it is the conses, so `(length '(a b . c))` is 2 (§25).
`elt` gives the element at an index, and `set-elt` and `setf` of
`elt` replace it.  `subseq` gives a new sequence of the same class,
of the elements from `z1` up to but not including `z2`.  An index that
is not an integer, or is negative, is a `<domain-error>`; one out of
range is a `<program-error>`.  An array of two dimensions is no
sequence.

`map-into` calls the function on an element from each sequence, in
order, and stores what it gives into the destination, as many times
as the shortest of them all has elements; it gives the destination.
With no sequences it calls the function with no arguments, once for
each element of the destination.  What it stores into a string must be
a character.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(p (list (length '(a (b) (c d e))) (length "abc") (length '(a b . c))))
(p (list (elt '(a b c) 2) (elt (vector 'a 'b 'c) 1) (elt "abc" 0)))
(let ((string (create-string 5 #\x)))
  (setf (elt string 2) #\O)
  (p string))
(p (list (subseq "abcdef" 1 4) (subseq '(a b c d e f) 1 4)
         (subseq (vector 'a 'b 'c 'd 'e 'f) 1 4)))
(p (list (caught (elt '(a b c) 3)) (caught (subseq "abc" 2 1))))
(let ((a (list 1 2 3 4)) (b (list 10 10 10 10)) (k '(one two three)))
  (p (list (map-into a #'+ a b) b))
  (p (map-into a #'cons k a))
  (let ((x 0)) (p (map-into a (lambda () (setq x (+ x 2)))))))
(p (caught (map-into (create-string 2 #\a) (lambda (x) x) '(1 2))))
```

```{.output}
(3 3 2)
(C B #\a)
"xxOxx"
("bcd" (B C D) #(B C D))
(<class program-error> <class program-error>)
((11 12 13 14) (10 10 10 10))
((ONE . 11) (TWO . 12) (THREE . 13) 14)
(2 4 6 8)
<class domain-error>
```

Before this chapter was written `islisp` gave a `<domain-error>` for
the `length` of a dotted list (ISSUES 18).  Easy-ISLisp stores `1` and
`2` into the string of the last line without complaint.

A circular list has no length, and is a `<domain-error>` in each of
these (chapter 11).
