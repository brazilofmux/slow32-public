# Streams, input and output, and files

A stream is where characters or bytes come from or go to: a file,
a string, or the program's standard input, output and error output
(§26).  `read`, `read-char`, `read-line`, `preview-char` and
`read-byte` take from an input stream, and `format` and its family
and `write-byte` give to an output stream (§27).  Files have names,
lengths and positions (§28).  The examples print with `p`, and some
catch an error with `caught`, as in chapter 10.

## Streams

```
(streamp obj)   (open-stream-p obj)
(input-stream-p obj)   (output-stream-p obj)
(standard-input)   (standard-output)   (error-output)
(with-standard-input stream-form form*)
(with-standard-output stream-form form*)
(with-error-output stream-form form*)
(close stream)   (finish-output stream)
```

`streamp` is `t` for a stream, open or closed; `open-stream-p` for
one not yet closed; `input-stream-p` and `output-stream-p` for one
that can be read or written.  A stream opened with `open-io-file` is
both.

`(standard-input)`, `(standard-output)` and `(error-output)` give
the streams that `islisp` starts with, the process's standard input,
output and error, until `with-standard-input`, `with-standard-output`
or `with-error-output` binds them to another stream for the forms in
its body.  The binding is dynamic: a function called from the body
sees it too.

`close` closes a stream and gives `nil`; closing it again does
nothing.  A closed stream read or written is a `<stream-error>`.
`finish-output` writes out what an output stream holds back and gives
`nil`; of an input stream it is a `<domain-error>`.  The standard
output of `islisp` is written out when it reads the standard input
and when it ends, so a prompt is seen before the reply is typed.

## String streams

```
(create-string-input-stream string)
(create-string-output-stream)
(get-output-stream-string stream)
```

A string input stream reads the characters of its string.  A string
output stream collects what is written to it, and
`get-output-stream-string` gives what was collected since it was
last asked, and empties the stream.  `get-output-stream-string` of any
other stream is a `<domain-error>`.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(let ((str (create-string-input-stream "this is a string")))
  (p (list (read str) (read str) (read str))))
(p (with-standard-input (create-string-input-stream "this is")
     (list (read) (read))))
(let ((out (create-string-output-stream)))
  (format out "This is a string")
  (let ((part1 (get-output-stream-string out)))
    (format out "right!")
    (p (list part1 (get-output-stream-string out)))))
(let ((out (create-string-output-stream)))
  (with-standard-output out (format (standard-output) "hello"))
  (p (get-output-stream-string out)))
```

```{.output}
(THIS IS A)
(THIS IS)
("This is a string" "right!")
"hello"
```

Easy-ISLisp's `with-standard-output` does not reach `format` of
`(standard-output)` in its body: the last line there is written to
the real standard output, and the string is empty.

## Reading

```
(read [input-stream [eos-error-p [eos-value]]])
(read-char [input-stream [eos-error-p [eos-value]]])
(preview-char [input-stream [eos-error-p [eos-value]]])
(read-line [input-stream [eos-error-p [eos-value]]])
(stream-ready-p input-stream)
```

Each reads from the standard input when no stream is given.  At the
end of the stream each is an `<end-of-stream>`, unless `eos-error-p`
is `nil`, when it gives `eos-value` instead, `nil` if that is not
given (§27.1).  A stream that cannot be read -- an output stream, or
a binary one for these -- is a `<domain-error>`.

`read` reads an object's text, as a program's text is read (chapter
3), and gives the object.  An object the end of the stream cuts short,
`(1 2` with no closing parenthesis, is an `<end-of-stream>` whatever
`eos-error-p` says: the object had begun.  Text that is not an object,
`)` alone, is a `<parse-error>`.

`read-char` reads a character, and `preview-char` gives the next one
without taking it.  `read-line` reads the characters up to the end of
the line and gives them as a string, the newline left out; a last
line with no newline after it is a line.  Characters are read as
UTF-8, a byte that begins no character as the Latin-1 character with
its code (chapter 9).

`stream-ready-p` is `t` when the next character can be had without
waiting: always, for a string stream with characters left or a file.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(defglobal str (create-string-input-stream "hello #(1 2 3) 123 #\\A"))
(p (list (read str) (read str) (read str) (read str)))
(p (list (read str nil "the end") (caught (read str))))
(let ((s (create-string-input-stream "foo")))
  (p (list (preview-char s) (read-char s) (read-char s))))
(p (caught (read (create-string-input-stream "(1 2") nil 'eof)))
(p (list (read-line) (read-line) (read-line (standard-input) nil 'eof)))
```

```{.input}
first line
last line
```

```{.output}
(HELLO #(1 2 3) 123 #\A)
("the end" <class end-of-stream>)
(#\f #\f #\o)
<class end-of-stream>
("first line" "last line" EOF)
```

Easy-ISLisp gives a `<program-error>` for the object cut short.

## format

```
(format output-stream format-string obj*)
(format-char output-stream char)
(format-float output-stream float)
(format-fresh-line output-stream)
(format-integer output-stream integer radix)
(format-object output-stream obj escape-p)
(format-tab output-stream column)
```

`format` writes its string, each directive in it -- a tilde and a
letter, upper or lower case -- replaced as the table says, and gives
`nil`.  `obj` is the next of the objects after the string.

------------------------------------------------------------------
Directive   Writes
----------  ------------------------------------------------------
`~A`        `obj` without escapes: a string as its characters,
            a character as itself, a symbol as its name

`~S`        `obj` as `read` would read it back: a string between
            quotes, a character after `#\`, a symbol with bars
            where it needs them

`~D`        an integer in decimal

`~B` `~O`   an integer in binary, octal, hexadecimal; `~X`'s
`~X`        letters upper case

`~nR`       an integer in radix `n`, 2 to 36

`~G`        a number as a float (chapter 10)

`~C`        a character

`~nT`       spaces to column `n`, the first column being 0; one
            space if the column is reached already

`~%`        a newline

`~&`        a newline, unless at the start of a line

`~~`        a tilde
------------------------------------------------------------------

An object of the wrong class for its directive -- `~D` of `1.5`,
`~C` of `"a"` -- is a `<domain-error>`, and so is a radix outside 2
to 36.  Too few objects for the directives, or a directive not in the
table, is a `<program-error>`; objects left over are passed over.
Columns count characters, not bytes, from the last newline written to
the stream.

Each directive is one of the functions after `format`:
`format-object` with `escape-p` `nil` is `~A` and with `t` is `~S`;
`format-integer` takes the radix; `format-tab` the column.  Each gives
`nil`.

```{.islisp .run .unlike}
(format (standard-output) "The results are ~S and ~S.~%" 1 #\a)
(format (standard-output) "~A ~S ~A ~S~%" "q" "q" '|a b| '|a b|)
(format (standard-output) "~B ~O ~X ~X ~3R ~G~%" 150 493 2989 64206
        10 1e30)
(format (standard-output) "~&Name ~10Tincome ~20Ttax~%")
(format (standard-output) "~A ~10T~D ~20T~D~%" "Grummy" 23000 7500)
(format (standard-output) "a~&~&b~%~~~%")
(format-integer (standard-output) 255 16)
(format-tab (standard-output) 6)
(format-object (standard-output) "end" t)
(format-fresh-line (standard-output))
```

```{.output}
The results are 1 and #\a.
q "q" a b |a b|
10010110 755 BAD FACE 101 1.0e30
Name      income    tax
Grummy    23000     7500
a
b
~
FF    "end"
```

Easy-ISLisp writes `~S` of a character or a string with its
backslashes doubled, refuses the second line, and writes `1e+30` for
`~G`.

## Files

```
(open-input-file filename [element-class])
(open-output-file filename [element-class])
(open-io-file filename [element-class])
(with-open-input-file (name filename [element-class]) form*)
(with-open-output-file (name filename [element-class]) form*)
(with-open-io-file (name filename [element-class]) form*)
(probe-file filename)   (file-length filename element-class)
(file-position stream)  (set-file-position stream z)
```

A file name is a string, given to the host as it is: relative to the
directory `islisp` was started in, or absolute.  `open-input-file`
opens a file to read, and one that is not there is a
`<stream-error>`.  `open-output-file` opens one to write, made empty
or made new.  `open-io-file` opens one to read and write, kept as it
is, or made new.  The `with-open-` forms open the file, bind the
stream to `name` for their forms, and close it however the forms are
left, by a `throw` or an error as well as by their end, giving what
the last form gives.

The element class is `(class <character>)`, the default, for a stream
of characters, or 8, for a stream of bytes of 8 bits.  §26.1 lets an
implementation have other sizes; `islisp` has none, and any other
class or number is a `<domain-error>`.

`probe-file` is `t` if a file of the name can be opened to read.
`file-length` gives the length of the named file in characters, for
`(class <character>)`, or in bytes of the size given, a multiple of 8
bits; it is `nil` for a file not there.

`file-position` gives a file stream's position, counted in bytes from
0 at the start, for a character stream as for a binary one, and
`set-file-position` moves to a position and gives it.  A character
read with `read-char` moves the position past each of its UTF-8
bytes.  A string stream has no file position: either function of one
is a `<domain-error>`.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(p (with-open-output-file (out "example.dat")
     (format out "This is an example~%")
     (format out "look at the output file")))
(p (with-open-input-file (in "example.dat")
     (list (read-line in) (read-line in) (read-line in nil 'eof))))
(p (list (probe-file "example.dat") (probe-file "none.dat")))
(p (list (file-length "example.dat" (class <character>))
         (file-length "example.dat" 8) (file-length "none.dat" 8)))
(p (with-open-io-file (io "example.dat")
     (list (file-position io) (read io) (file-position io)
           (set-file-position io 8) (read-char io))))
(p (caught (file-position (create-string-input-stream "abc"))))
```

```{.output}
NIL
("This is an example" "look at the output file" EOF)
(T NIL)
(42 42 NIL)
(0 THIS 4 8 #\a)
<class domain-error>
```

Easy-ISLisp does not take `(class <character>)` in `file-length`.

## Bytes

```
(read-byte input-stream [eos-error-p [eos-value]])
(write-byte z output-stream)
```

`read-byte` reads a byte, an integer from 0 to 255, from a stream
opened with element class 8; `write-byte` writes one and gives it.
An integer outside 0 to 255 is a `<domain-error>`, and so is either
function of a character stream, as a character function of a byte
stream is.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c (with-handler (lambda (e) (return-from c (class-of e)))
              ,form)))
(with-open-output-file (out "byte-ex")
  (format out "hello"))
(p (with-open-input-file (in "byte-ex" 8)
     (list (read-byte in) (read-byte in) (file-position in)
           (read-byte in) (read-byte in) (read-byte in)
           (read-byte in nil 'eof))))
(p (with-open-output-file (out "byte-ex" 8)
     (list (write-byte #b101 out) (caught (write-byte 256 out))
           (caught (format out "x")))))
(p (caught (open-input-file "byte-ex" 16)))
```

```{.output}
(104 101 2 108 108 111 EOF)
(5 <class domain-error> <class domain-error>)
<class domain-error>
```

Before this chapter was written `islisp` took 16 as an element class
and read and wrote bytes of 8 bits through it (ISSUES 19).
Easy-ISLisp refuses 16 and 256 too, with an error of no more
particular class than `<error>`, and writes text into a binary stream.
