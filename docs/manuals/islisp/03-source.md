# Source text

A program is text, read a form at a time (chapter 2).  This chapter
says how the text is divided into lexemes, how comments are written,
and how each kind of object is written so that the reader makes it --
the textual representation of §6 and §7, and the symbols of §18.1.
`format`'s `~S` and the read-eval-print loop write an object in the
same notation, so that what they write reads back as the same object
where that object can be written at all.

## Lexemes and separators

A program is made of the letters, the digits and the characters

```
+ - < > / * & = . ? _ ! $ % : @ [ ] ^ { } ~ #
```

and the lexemes `(`, `)`, `'`, `` ` `` and `,`.  Other characters may
appear in strings, in comments and in symbols written between bars.
Lexemes are separated by blanks, newlines, tabs, returns, form feeds
and comments, any of which may stand for any other.

A comment is a `;` and the rest of its line, or text between `#|` and
`|#`, which may hold others of its kind:

```{.islisp .run .unlike}
; the rest of the line
#| a comment #| inside a comment |# still the first |#
(format (standard-output) "~A~%" (+ 1 #| here too |# 2)) ; and here
```

```{.output}
3
```

A `;` or a `#|` inside a string is part of the string.  Easy-ISLisp
ends a `#|` comment at the first `|#`, so that one inside another ends
both; the text lets them nest (§6.2).

## Symbols

A symbol is written as its name.  Letters are read in either case and
made capitals, the neutral alphabetic case of this implementation, as
of Easy-ISLisp's (§18.1.2): `foo`, `Foo` and `FOO` are one symbol, and
it prints `FOO`.  Between bars the name is taken as it is written,
any characters at all, and `\` takes the next character as it is
outside them:

```{.islisp .run .unlike}
(format (standard-output) "~S ~S ~S~%" 'foo 'FoO '|foo|)
(format (standard-output) "~S ~S~%" '|two words| 'ab\c)
(format (standard-output) "~S~%" (eq 'foo '|FOO|))
```

```{.output}
FOO FOO |foo|
|two words| |ABc|
T
```

Easy-ISLisp makes `|foo|` capitals too, which the text forbids: `|foo|`
and `|FOO|` are not the same symbol in any implementation (§18.1.2).

A name without bars begins with a letter or one of `< > / * = ? _ !
$ % [ ] ^ { } ~`, and goes on with those, the digits and `+ - . : &
@`; `+`, `-`, `1+` and `1-` are names too.  `islisp`, as Easy-ISLisp,
also takes a token that begins with a digit, a sign or a point and is
not a number as a symbol: `1st`, `5.` and `1/2` are symbols.  A
program from Common Lisp should know that `5.` is not the integer 5
and `1/2` not a ratio here.

What a name holds decides how `~S` writes it: in bars when it holds a
small letter, a blank or another character that would end it, when it
is empty, when it is all points, or when it would read as a number.

```{.islisp .run .unlike}
(format (standard-output) "~S ~S ~S ~S~%" '|123| '|| '|.| '|1.5|)
(format (standard-output) "~S ~S~%" (symbolp '|123|) (symbolp '123))
```

```{.output}
|123| || |.| |1.5|
T NIL
```

Easy-ISLisp writes `|.|` the same, but refuses `||`; `islisp` takes it
as the symbol with no name.

`nil` and `()` are the same object, the empty list, and print `NIL`.
`t` is true.

### Reserved names

A symbol whose name holds a `:` or a `&` is reserved (§8), and may
not name a variable, a function, a macro or a class: `(defun a:b ...)`
and `(let ((&x 1)) ...)` are `<program-error>`s.  A name that begins
with `:` is a keyword; `&rest` and `:rest` are the words of a lambda
list (chapter 5), `:before`, `:after` and `:around` the qualifiers of
methods (chapter 7).  Easy-ISLisp takes `a:b` as an ordinary name;
`islisp` holds to the text.

## Numbers

An integer is digits, with a sign or none, in base 10; `#b`, `#o` and
`#x` (or `#B`, `#O`, `#X`) before the digits make them binary, octal
or hexadecimal, and the sign comes after the prefix.  An integer may
have any number of digits (chapter 10).  A float has digits on both
sides of its point, an exponent after `e` or `E`, or both:

```{.islisp .run}
(format (standard-output) "~S ~S ~S ~S~%" 42 -7 #x1F #b-101)
(format (standard-output) "~S~%" 123456789012345678901234567890)
(format (standard-output) "~S ~S ~S ~S~%" 1.5 -2.0e3 1E3 +12.5E-13)
```

```{.output}
42 -7 31 -5
123456789012345678901234567890
1.5 -2000.0 1000.0 1.25e-12
```

A float is written back in as few digits as read back as the same
float, with a point and a digit after it: `2000.0`, `0.001`.  From
10^16^ up and below 10^-4^ it is written with an exponent, `1.0e16`,
`1.5e-7`.  Easy-ISLisp writes six digits at most, and its exponents
otherwise: `1.2345678901234568e17` here is `1.23457e+17` there.  A
float too large for a double, `1e400`, is a `<floating-point-overflow>`
when it is read.

## Characters

A character is written `#\` and the character: `#\a`, `#\A`, `#\(`.
Two are written by name, `#\space` and `#\newline` (§7), and three
more here, as in Easy-ISLisp, `#\tab`, `#\return` and `#\null`; a name
is read in either case.

```{.islisp .run .unlike}
(format (standard-output) "~S ~S ~S ~S~%" #\a #\( #\Space #\newline)
(format (standard-output) "[~A]~%" #\space)
```

```{.output}
#\a #\( #\space #\newline
[ ]
```

Easy-ISLisp writes a character under `~S` with its backslash doubled,
`#\\a`, and the space and newline as themselves.

## Strings

A string is its characters between `"`s.  A `"` in it is written
`\"`, and a `\` is written `\\`; a `\` before any other character is
kept, with the character, as Easy-ISLisp keeps it, so `"a\nb"` is the
four characters `a`, `\`, `n` and `b`, and not a newline.  A string
may run over lines, and holds the newlines between them.

```{.islisp .run .unlike}
(format (standard-output) "~A ~S~%" "say \"hi\"" "a\\b")
(format (standard-output) "~A ~A~%" "a\nb" (length "a\nb"))
(format (standard-output) "~A~%" "two
lines")
```

```{.output}
say "hi" "a\\b"
a\nb 4
two
lines
```

Easy-ISLisp writes the backslashes too, under `~A` as under `~S`, and
`islisp` writes a string under `~A` as its characters (§27.2).
`format`'s `~%` writes a newline; `(convert 10 <character>)` is the
newline as a character.

## Lists, vectors and arrays

A list is its elements between parentheses, and a dotted list ends
with a point and its last cdr: `(a b . c)`.  A vector is `#(` and its
elements; an array of `n` dimensions is `#na` (or `#nA`) and its
elements nested `n` deep (§7), and a one-dimensional array is a
vector:

```{.islisp .run}
(format (standard-output) "~S ~S~%" '(a . (b . (c))) '(a b . c))
(format (standard-output) "~S ~S~%" #(1 "two" #\3) #1a(1 2))
(format (standard-output) "~S~%" #2a((1 2 3) (4 5 6)))
(format (standard-output) "~S~%" (aref #2a((1 2 3) (4 5 6)) 1 2))
```

```{.output}
(A B C) (A B . C)
#(1 "two" #\3) #(1 2)
#2a((1 2 3) (4 5 6))
6
```

## Quote and its kin

`'x` is read as `(quote x)`, `#'f` as `(function f)`, and `` `x ``,
`,x` and `,@x` as `(quasiquote x)`, `(unquote x)` and
`(unquote-splicing x)` (chapter 8).  They are written back in the long
form, as Easy-ISLisp writes them, though its name for the backquote's
is `quasi-quote`; the text's is `quasiquote` (§16):

```{.islisp .run .unlike}
(format (standard-output) "~S~%" ''a)
(format (standard-output) "~S~%" '(#'car `(a ,b ,@c)))
```

```{.output}
(QUOTE A)
((FUNCTION CAR) (QUASIQUOTE (A (UNQUOTE B) (UNQUOTE-SPLICING C))))
```

## What cannot be read back

Some objects have no textual representation (§7): functions,
classes, streams, instances.  `~S` writes them in a form that names
what they are, and that the reader refuses.  A symbol made by `gensym`
is in no table, and is written with `#:` before its name, so that it
is not mistaken for the symbol of that name:

```{.islisp .run .unlike}
(defun twice (x) (* 2 x))
(format (standard-output) "~S ~S~%" #'twice (class <integer>))
(format (standard-output) "~S ~S~%" (gensym) 'g2)
```

```{.output}
#<function TWICE> <class integer>
#:G1 G2
```

Easy-ISLisp writes a function `<function>` or `<subr>`.
