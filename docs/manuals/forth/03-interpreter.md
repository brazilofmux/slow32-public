# The Text Interpreter

Everything the kernel does, it does because the text interpreter read a
name in its input (3.4).  This chapter is that interpreter: how it
divides the input, what it does with each piece, the numbers it knows,
and the words a program uses to read the input itself.

## Names and numbers

The interpreter takes the input a line at a time, and each line a word
at a time.  A word is whatever lies between spaces: a space, a tab or
any other control character divides words, and nothing else does, so
`2+` and `."` and `$FF.` are each one word.

For each word it looks for a definition of that name, in the search
order (chapter 11).  If there is one, it is run, or, while a
definition is being compiled, compiled into it (chapter 6).  If there
is none, the word may be a number, and is pushed on the stack or
compiled as a literal.  If it is neither, it is an error, written as
the word and `?`.

```{.forth .run}
: SQUARE ( n -- n*n )  DUP * ;
7 square .  8 Square . CR
```

```{.output}
49 64 
```

Names are not case sensitive: `square`, `Square` and `SQUARE` are one
name.  A name may have from 1 to 31 characters; a definition with a
longer name is refused (error -19), and a name may be any characters
but the space and the controls.  Case is kept in everything else: in
strings, in a character a word reads, in the text `PARSE` and
`PARSE-NAME` give.

## Numbers

A word that names nothing is a number if it is written as one:

| Form | Example | Value |
|---|---|---|
| digits in `BASE` | `255`, `-12` | single-cell integer |
| `#` and decimal digits | `#255` | decimal, whatever `BASE` is |
| `$` and hexadecimal digits | `$FF`, `$-1` | hexadecimal |
| `%` and binary digits | `%1010` | binary |
| `'`, a character, `'` | `'a'` | the character's code |
| any of these, then `.` | `1.`, `$FF.` | double-cell integer (chapter 9) |
| digits, `E`, an exponent | `1E0`, `1.5E3`, `25E-1` | floating point (chapter 17) |

The sign is `-`, before the digits; with a prefix, after the prefix,
as the standard writes it (`$-1`), or before it (`-$1`).  `+` is not a
sign.  Digits past 9 are letters, `A` for 10, and may be written in
either case.  A `_` among the digits is passed over (`1_000_000`), so
that long numbers can be read; this is SLOW-32's, and gforth does not
have it.  A prefix, sign or `_` with no digit after it is not a
number.

```{.forth .run}
#10 . $10 . %10 . 'a' . $-10 . CR
HEX FF . ff 1+ . DECIMAL 1. D. CR
1E0 F. 1.5E3 F. -25E-1 F. CR
```

```{.output}
10 16 2 97 -16 
FF 100 1 
1. 1500. -2.5 
```

`BASE` (6.1.0750) is the radix for numbers read and printed, from 2
to 36; `DECIMAL` and `HEX` set it to 10 and 16.  A floating-point number
is known only when `BASE` is 10, as there `1E0` cannot be a hexadecimal
integer.  It must begin with a digit and have an `E` (12.3.7): `1.5` is
no number (gforth reads it as a double), and `.5E0` is none either.

A number too large for its cells is taken modulo 2 to the 32nd
(single) or 2 to the 64th (double): `4294967297` is 1.  The standard leaves this case to the
implementation, and gforth, with 64-bit cells, has the room.

## Compiling and interpreting

`STATE` (6.1.2250) is true while a definition is being compiled.  Then
a word the interpreter finds is compiled, not run, unless it is
immediate (chapter 6), and a number is compiled as a literal.  `[`
stops compiling for a while, and `]` goes back to it; `LITERAL`
compiles what is on the stack.

```{.forth .run}
: SECONDS-PER-DAY  ( -- n )  [ 60 60 * 24 * ] LITERAL ;
SECONDS-PER-DAY . CR
```

```{.output}
86400 
```

Some words only mean something inside a definition, `IF` and `DO` and
`;` among them.  Interpreting one is an error (-14, "interpreting a
compile-only word").

Between words, the interpreter checks the data stack: if a word took
more than was there, it says so (-4, "stack underflow").  The stack
holds 2,048 cells; going past that stops the kernel.

## Comments

| Word | |
|---|---|
| `\` | the rest of the line is a comment |
| `( text )` | a comment up to the `)` |
| `.( text )` | writes the text at once, compiling or not |

All three are words, and so need a space after them.  In a file, `(`
may run on past the end of the line, to the `)` on a later one (11.6.1.0080);
in a string given to `EVALUATE`, or a line from the terminal, it ends
with the line.

## The input

What the interpreter reads is the input source: the user input device
(the terminal, or the kernel's standard input), a file being included,
or a string given to `EVALUATE`.  A program reads the same text by the
same means.

| Word | Stack | |
|---|---|---|
| `SOURCE` | ( -- c-addr u ) | the line being read |
| `>IN` | ( -- a-addr ) | where in it: the offset of the next character |
| `SOURCE-ID` | ( -- 0 \| -1 \| fileid ) | 0 the user input, -1 a string, else the file |
| `PARSE-NAME` | ( "name" -- c-addr u ) | the next word, spaces before it skipped |
| `PARSE` | ( char "text" -- c-addr u ) | the text up to char, or the end of the line |
| `WORD` | ( char "text" -- c-addr ) | the same, as a counted string, char before it skipped |
| `CHAR` | ( "name" -- char ) | the first character of the next word |
| `REFILL` | ( -- flag ) | read the next line; false at the end, or in a string |
| `EVALUATE` | ( c-addr u -- ) | interpret a string as the input |
| `SAVE-INPUT` | ( -- xn ... x1 n ) | where the input is |
| `RESTORE-INPUT` | ( xn ... x1 n -- flag ) | go back there; true if it cannot |

A word that parses takes its text from the input after its own name,
when it runs.  `>IN` may be changed: the next word is then read from
where it points.

```{.forth .run}
: TWICE ( "name" -- )  >IN @  ' EXECUTE  >IN !  ' EXECUTE ;
: HI ." hi " ;
TWICE HI CR
: NAME. ( "name" -- )  PARSE-NAME TYPE ;
NAME. Hello  CHAR ! EMIT CR
S" 2 3 + ." EVALUATE CR
```

```{.output}
hi hi 
Hello!
5 
```

`EVALUATE` makes the string the input until the string is read, then
goes back to the input it came from, where it was; it may be nested.
`\` in a string ends the string.  `REFILL` in a file reads the file's
next line, and on the user input device its next line; a string has
no next line.  A line is at most 4,096 characters.
