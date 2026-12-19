# Symbols and characters

A symbol is an object with a name, found again by its name, and
carrying properties (§18).  A character is an object of its own, not
a small integer (§20); in `islisp` the characters are Unicode's, and
strings are made of them.  The examples print with `p`.

## Symbol names

A symbol's name is a string, and one name is one symbol: `(eq 'abc
'abc)` is `t` wherever the two are read.  The reader makes a symbol of
every token that is not a number (chapter 3).  Written without bars,
its letters are read in the neutral case, which in `islisp` is upper
case, so `foo`, `Foo` and `FOO` are one symbol, `FOO`.  Between bars
the case is kept: `|foo|` is another symbol, and `|FOO|` the first one
again.  Within bars, `\|` is a bar and `\\` a backslash (§18.1.1):

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p '(foo Foo FOO |foo| |FOO|))
(p (list (eq 'abc '|ABC|) (eq 'abc '|abc|)))
(p (length (convert '|\\\\\|\\\|| <string>)))
(p (list '+ '- '1+ '1- '|1| 'a.b '|a b| '||))
```

```{.output}
(FOO FOO FOO |foo| FOO)
(T NIL)
5
(+ - 1+ 1- |1| A.B |a b| ||)
```

The printer writes bars where the name would not read back as the
same symbol without them: a letter not in upper case, a character
that separates tokens, a name that reads as a number, a name of dots
alone, the empty name.  `prin1` and `~S` write them; `princ` and `~A`
write the name alone.  Easy-ISLisp reads `|foo|` as `FOO`, and the
name of §18.1.1's example as twelve characters, not five.

Colons and ampersands may be in a name -- an implementation choice of
§18.1.1 -- so `:rest`, `&rest`, `:before` and `a:b` are symbols.  A
name beginning with a colon is a keyword: it evaluates to itself.

`nil` and `()` are the same symbol, which is also the empty list
(§18.1.3); `(symbolp nil)` and `(symbolp '())` are `t`.

## Properties

A symbol carries a property list: values filed under names, which are
symbols (§18.2).

```
(property symbol name [default])
(set-property value symbol name)
(setf (property symbol name) value)
(remove-property symbol name)
```

`property` returns the value filed under the name, or the default --
`nil` unless given -- when there is none.  `set-property` and its
`setf` form file the value, replacing one already there, and return
it.  `remove-property` removes the property and returns its value, or
`nil` when there was none.  A symbol or name that is not a symbol is a
`<domain-error>`.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(setf (property 'zeus 'daughter) 'athena)
(p (property 'zeus 'daughter))
(p (remove-property 'zeus 'daughter))
(p (property 'zeus 'daughter 'none))
(set-property 3 'zeus 'heads)
(p (property 'zeus 'heads))
```

```{.output}
ATHENA
ATHENA
NONE
3
```

`nil` and `t` have properties as any symbol does.  Easy-ISLisp takes
names that are not symbols, which the text does not.

## gensym

`(gensym)` returns a new symbol that no name reaches (§18.3): it is
`eq` to no other symbol, so a macro can bind it without capturing a
variable of the program's (chapter 8).  It is printed `#:G1`, `#:G2`,
and so on with `~S`; the `#:` says that reading the text back makes
another symbol.

```{.islisp .run}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro twice (x)
  (let ((v (gensym)))
    `(let ((,v ,x)) (+ ,v ,v))))
(p (twice 5))
(p (eq (gensym) (gensym)))
```

```{.output}
10
NIL
```

## Characters

A character is written `#\` and the character itself, or its name
(§20).  The names are `space`, `newline`, `tab`, `return` and `null`,
in any case: `#\Space` is `#\space`.  Every other character is written
as itself, `#\(` and `#\;` and `#\λ` among them; a character that does
not show -- a control character, a combining accent -- is written so
too, the bytes of the character after `#\`, and reads back.

The characters are Unicode's: a character is a code point from 0 to
#x10FFFF, less the surrogates #xD800 to #xDFFF.  `convert` makes the
code of a character and the character of a code (chapter 8); a code
outside that range is a `<domain-error>`.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (characterp #\a) (characterp "a") (characterp 'a)))
(p (list #\Space #\a #\A #\( #\λ))
(p (list (convert #\λ <integer>) (convert 8364 <character>)))
```

```{.output}
(T NIL NIL)
(#\space #\a #\A #\( #\λ)
(955 #\€)
```

### Comparing characters

```
(char= c1 c2)   (char/= c1 c2)
(char< c1 c2)   (char> c1 c2)
(char<= c1 c2)  (char>= c1 c2)
```

compare two characters by their codes, and return `t` or `nil`; an
argument that is not a character is a `<domain-error>` (§20).  So the
digits, the upper-case letters and the lower-case letters are each in
order, as §20 asks, upper case comes before lower case, and every
ASCII character before the rest.  `char=` is `eq` on characters.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (char= #\a #\a) (char= #\a #\A) (char/= #\a #\b)))
(p (list (char< #\a #\b) (char< #\a #\A) (char< #\* #\a)))
(p (list (char<= #\a #\a) (char>= #\b #\a) (char< #\z #\λ)))
```

```{.output}
(T NIL T)
(T NIL T)
(T T T)
```

The text has no case conversion and no character classes; `islisp`
adds none.

## Beyond ASCII

The text needs ninety-five printing characters and a newline; that
`islisp` has all of Unicode's is its own choice.  What follows from it:

- **Strings** hold their characters as UTF-8.  `length`, `elt`,
  `aref`, `subseq`, `char-index` and `string-index` count characters,
  and a character set into a string may take more bytes or fewer than
  the one it replaces.  `string<` and its fellows compare by code, as
  the characters do.
- **Streams** read and write UTF-8: `read-char` returns a whole
  character, `format`'s `~T` counts characters.  A byte that begins no
  character in UTF-8 -- a file in Latin-1, say -- is read as the
  character with that byte's code, so `é` from a Latin-1 file is
  `#\é`; written out, it is written in UTF-8.  Byte streams
  (`read-byte`, `write-byte`) and `file-position` count bytes.
- **Symbols** fold every letter to upper case, not only ASCII's: `'λ`
  reads as `Λ` and `'größe` as `GRÖßE`, the mapping one character to
  one, as Unicode's simple upper case has it.  So `'σ` and `'ς` are
  both `Σ`.  A name with a letter not in upper case is printed between
  bars, `|λ|` as `(convert "λ" <symbol>)` makes it.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(p (list (length "aλb") (elt "aλb" 1) (subseq "𝄞λa" 1 3)))
(let ((s (create-string 3 #\a)))
  (setf (elt s 1) #\€)
  (p (list s (length s) (char-index #\a s 1))))
(p (list 'λ (eq 'λ 'Λ) (convert "λ" <symbol>)))
(let ((in (create-string-input-stream "λμ")))
  (p (list (read-char in) (read-char in))))
```

```{.output}
(3 #\λ "λa")
("a€a" 3 2)
(Λ T |λ|)
(#\λ #\μ)
```

The case mapping and the classes behind the printer's choice of bars
are Unicode 16's, from the tables `libutf` is built from
(`runtime/utf/wctype_tables.h`), the same in every build of `islisp`.
Easy-ISLisp does not read `#\λ` or `'λ`, so the examples of this
section are `islisp`'s alone.
