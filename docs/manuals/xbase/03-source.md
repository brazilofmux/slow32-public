# How a program is written

A program is a text file, `name.prg`, of lines.  This chapter says what
a line may hold: commands and their words, comments, names and
literals.

## Lines and commands {#lines}

A line holds one statement: a command, an assignment, or (in Clipper's
way) an expression to be evaluated for what it does.  A command starts
with its verb and goes on with words and expressions of its own:

```{.xbase .run}
STORE 6 * 7 TO answer
? "The answer is", answer
answer = answer + 1
? answer
```

```{.output}
The answer is         42
        43
```

Commands, their words and names are the same in capitals and small
letters: `store`, `Store` and `STORE` are one command, and `answer`
and `ANSWER` one variable.  Blanks and tabs at the start of a line are
not counted, and serve only to show the program's shape.

A blank line, or one that holds only a comment, does nothing.

### Text after an expression

An expression ends where its syntax does, and a statement that has text
left after its expressions is an error.  The interpreter finds it when
the line runs:

```{.xbase .run .interp}
? 1 2
```

```{.input}
C
```

```{.output .interp}
Unrecognized phrase/keyword in command.
      ?
? 1 2
Called from - ex.prg
Cancel, Ignore, or Suspend? (C, I, or S) Cancel
Do cancelled
```

and the compiler before the program runs at all, as Clipper's compiler
does ([chapter 15](15-errors.md#compiling)):

```{.xbase .refuse expect="error C2001: syntax error: 1 2"}
? 1 2
```

Here the `2` is not a second value: a list of values needs its commas.
`IF` is the exception under the interpreter, as under dBASE III, whose
`IF` takes its condition and passes over what follows it.

### Long lines and continuation

A line that ends with a semicolon is continued on the next line, and
the two are one statement:

```{.xbase .run}
? "The first part", ;
  "and the second"
```

```{.output}
The first part and the second
```

The interpreter holds a statement of 255 characters at most,
continuations included (dBASE III, 254); past that the statement is
cut, and what is left is read as a statement of its own, as dBASE III
reads it.  A compiled program's statement may run to 2,047
characters, continuations joined; the compiler refuses a longer one,
with its line.

A compiled program takes a semicolon inside a line as the end of one
statement and the start of another, as Clipper does: `x = 1; y = 2` is
two assignments.  Under the interpreter, as under dBASE III, it is an
error.

## Comments {#comments}

A comment is text the program passes over.  There are five kinds:

| Comment | Where |
|---|---|
| `* text` | a line that begins with `*` |
| `NOTE text` | a line that begins with `NOTE` |
| `&& text` | from `&&` to the end of the line |
| `// text` | from `//` to the end of the line |
| `/* text */` | from `/*` to `*/`, which may be on a later line |

The first three are dBASE III's; `//` and `/* */` are Clipper's, and
both programs take all five.  A line that begins with `*` or `NOTE` is
a comment whatever it holds, so `/*` on such a line opens nothing.  In
a string, none of them is a comment.

```{.xbase .run}
* The price, with tax
NOTE the rate is fixed
price = 100     && dollars
tax = 7 /* percent */ * price / 100
? price + tax   // with tax
/* The rest of the program
   is not written yet */
```

```{.output .interp}
        107.00
```

```{.output .compiled}
       107.00
```

## Abbreviations {#abbreviations}

A command's verb, and the words of a command, may be shortened to their
first four letters or any more of them:

```{.xbase .run}
STOR 5 TO n
DO WHIL n > 3
   n = n - 1
ENDD
IF n = 3
   ? "three"
ENDI
```

```{.output}
three
```

Fewer than four letters are not enough: `STO` is not `STORE`.  A word
that begins more than one verb is an error ("Ambiguous command").  A
name that is four letters or more of a reserved word cannot be a
variable's: `othe = 1` is an error ("othe is a reserved keyword"),
`OTHE` being `OTHERWISE`.

## Names {#names}

A name -- of a variable, a field, a table's alias, a procedure -- is a
letter or underscore and then letters, digits and underscores.  Ten
characters of it count: a longer name is accepted and its first ten
characters are the name, as in Clipper (dBASE III refuses it).

```{.xbase .run}
first_name = "Ada"
first_nameX = "Grace"
? first_name
```

```{.output}
Grace
```

`first_name` and `first_nameX` are one name, `FIRST_NAME`, and the
second assignment replaces the first.

Chapter 4 says which names are reserved and cannot be a variable's.

## Literals {#literals}

A literal is a value written as itself.

Numbers
:   Digits, with a decimal point or without: `42`, `3.25`, `.5`, `1.`.
    An exponent may follow, `E` or `e` and a power of ten: `1E3` is
    1000 and `2.5e-1` is 0.25.  A number has no sign of its own: `-2`
    is the operator `-` and the number `2`.

Strings
:   Characters between two `"`, between two `'`, or between `[` and
    `]`: `"it's"`, `'say "hi"'`, `[both ' and "]`.  A string cannot
    hold its own delimiter, and ends on its line.

Logicals
:   `.T.` and `.F.`, and `.Y.` and `.N.`, the same values.

Dates
:   `{12/17/26}`: a month, a day and a year in braces with two like
    separators, as FoxPro writes a date.  Neither dBASE III nor Clipper
    has a date literal (in Clipper the braces would make an array), and
    a program for either writes `CTOD("12/17/26")`.  `{  /  /  }` is
    the blank date.

`NIL`
:   No value, Clipper's.

Arrays and code blocks
:   `{1, 2, 3}` and `{|x| x * 2}`, Clipper's; chapters 4 and 7.

```{.xbase .run}
? 42, 3.25, 1E3
? "it's", 'say "hi"', [both ' and "]
? .T., .N.
? DTOC({12/17/26}), VALTYPE(NIL)
```

```{.output .interp}
42 3.25 1000
it's say "hi" both ' and "
.T. .F.
12/17/26 U
```

```{.output .compiled}
        42          3.25       1000
it's say "hi" both ' and "
.T. .F.
12/17/26 U
```
