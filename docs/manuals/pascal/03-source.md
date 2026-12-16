# Source text

This chapter is ISO 6.1, the lexical tokens: what names, numbers,
strings and comments look like.  Section 3.10 says how Turbo Pascal's
differ.

## Lines and characters

A source is a text file, read as lines of any length, ended by a line
feed or by a carriage return and a line feed.  Blanks, line ends and
comments separate tokens, and any number of them may stand between two
tokens.  A tab or another control character counts as a blank.

A blank must stand between two tokens that would otherwise run
together, which are names, word symbols, labels and numbers.  p7
insists on it for a number followed by a letter, as the standard does
(ISO 6.1.10):

```{.pascal .refuse expect="a number runs into what follows it"}
program close(output);
var
   i: integer;
begin
   for i := 1to 3 do
      writeln(i)
end.
```

Characters outside ASCII may stand in strings and comments, and
nowhere else.  A string holds the bytes of the source, so in a source
in UTF-8 the string `'é'` has two characters.

What follows the program's final `end.` is not read.

## Names

A name is a letter followed by letters and digits.  Small letters and
capitals are the same: `WriteLn`, `writeln` and `WRITELN` are one name.
All its characters count, however long it is, up to p7's limit of 250.

The underscore is not a letter in ISO Pascal (section 1.1).

## Word symbols {#words}

These 35 are reserved, and cannot be names:

> `and` `array` `begin` `case` `const` `div` `do` `downto` `else`
> `end` `file` `for` `function` `goto` `if` `in` `label` `mod` `nil`
> `not` `of` `or` `packed` `procedure` `program` `record` `repeat`
> `set` `then` `to` `type` `until` `var` `while` `with`

Nothing else is.  `forward` has a meaning only after a routine's
heading, and the names of the required types, constants and routines,
`integer`, `maxint`, `writeln` and the rest, are names that a program
may declare again as its own:

```{.pascal .run}
program names(output);
var
   forward, string, maxint: integer;
begin
   forward := 1;
   string := 2;
   maxint := forward + string;
   writeln(maxint:1)
end.
```

```{.output}
3
```

The era's extensions reserve nothing either.  `otherwise`, `external`,
`segment` and `halt` are names under `{$E+}` as well, for a program
that declares them.

## Numbers {#numbers}

An integer is decimal digits, and must not be larger than `maxint`,
2147483647.  A sign in front of it is an operator, not a part of the
number.  So the least integer, -2147483648, cannot be written as a
constant; `-maxint - 1` computes it.

A real has a point with a digit on each side of it, or an exponent, or
both: `1.5`, `0.001`, `1e10`, `2.5E-3`.  `1.` and `.5` are not numbers:

```{.pascal .refuse expect="digit expected"}
program point(output);
var
   x: real;
begin
   x := 1.;
   writeln(x)
end.
```

A real constant is converted to the nearest value a `real` can hold,
and all its digits are used, of which it may have 250.  One too large
for a `real` is refused, and one too small is zero.

```{.pascal .run}
program numbers(output);
const
   third = 0.33333333333333333333333333333;
begin
   writeln(1e3, 2.5E-3);
   writeln(third = 1 / 3, 007:4);
   writeln(1e-400)
end.
```

```{.output}
 1.000000000000000e+03 2.500000000000000e-03
 True   7
 0.000000000000000e+00
```

## Labels

A label is an integer from 0 to 9999, and its value is what counts:
`7` and `007` are the same label.

## Strings {#strings}

A string is characters between apostrophes.  An apostrophe in it is
written twice: `'it''s'`.  It must end on the line where it begins:

```{.pascal .refuse expect="string not closed on its line"}
program broken(output);
begin
   writeln('a string
            on two lines')
end.
```

A string of one character is a constant of type `char`.  One of *n*
characters, two or more, has the type `packed array [1..n] of char`.
There is no string of none in ISO Pascal, and `''` is refused.  A
string has at most 1,024 characters.

A control character in a string, a tab for one, is a character of the
string.

## Comments {#comments}

A comment opens with `{` or `(*` and ends at the first `}` or `*)`,
whichever it opened with (ISO 6.1.8).  So comments do not nest, and one
kind cannot be used to put the other out of action:

```{.pascal .run}
program notes(output);
{ opened by a brace, closed by a star *)
begin
   (* { one comment, not two }
   writeln('here')
end.
```

```{.output}
here
```

A comment can have any number of lines.  One that is never closed is
reported at the line where it opens.

## Other spellings

For keyboards without them, `(.` and `.)` may be written for `[` and
`]`, and `@` for `^` (ISO 6.1.9):

```{.pascal .run}
program alt(output);
var
   a: array (.1..3.) of integer;
   p: @integer;
begin
   new(p);
   p@ := 7;
   a(.2.) := p^;
   writeln(a[2]:1)
end.
```

```{.output}
7
```

## Directives in comments {#directives}

A comment whose first character is `$` is read by p7.  In ISO Pascal it
holds letters, each followed by `+` or `-`, with commas between them,
as in `{$E+,L-}`.  p7 knows two letters:

`E`
:   `{$E+}` takes the era's extensions from there on (chapter 10), and
    `{$E-}` no longer.

`L`
:   `{$L+}` and `{$L-}` start and stop the listing (section 2.5).

It passes over any others, since programs of the era have letters of
their own compilers, and passes over everything else it does not know,
as it would any comment.  That holds for Turbo Pascal's directives too:
in a program compiled without `--tp`, `{$I file}` includes nothing and
says nothing.

`{$MODE TURBO}`, before the first token of a source, makes it Turbo
Pascal, as `--tp` does.  The word is Free Pascal's; Turbo Pascal has no
such directive and refuses it.  Since the command looks for a program's
units only under `--tp`, the option is the way to compile a program
that has any.

## Turbo Pascal's tokens {#turbo-tokens}

Under `--tp` the rules above hold with these differences, each of them
Turbo Pascal 5.5's own.

**Names** may have underscores, in any place.

**Word symbols.**  These are reserved besides:

> `asm` `constructor` `destructor` `implementation` `inherited`
> `interface` `object` `shl` `shr` `string` `unit` `uses` `xor`

**Numbers.**  `$` begins an integer in hexadecimal, `$FF`, of at most 32
bits; `$FFFFFFFF` is -1.  No blank is needed between a number and a
word, and `1.e3` is a real.

**Strings.**  `''` is the empty string.  A character may be named by
its code, as `#13` or `#$0D`, and a control character by its letter, as
`^M`.  These join with each other and with strings in apostrophes into
one string, if nothing stands between them, not even a blank:

```{.pascal .turbo .run}
program strings;
const
   line_end = ^M^J;
begin
   write('It is '#34'one'#34' string', line_end);
   writeln(length('a'#9'b'), ' ', length(''), ' ', $7F)
end.
```

```{.output}
It is "one" string
3 0 127
```

**Constant expressions.**  Where ISO Pascal wants a constant, with a
sign or without, Turbo Pascal takes an expression of constants (chapter
11).

**Comments.**  A comment ends with the closer that belongs to its
opener, so `(*` and `*)` can enclose text with braces in it.  `//` does
not begin a comment; that is Delphi's.

**The other spellings** `(.` and `.)` hold, but `@` is the address of
a variable, not `^`.

**Directives.**  A directive p7 does not know is refused, as Turbo
Pascal refuses it.  Chapter 11 has the switches, and the conditionals
`{$IFDEF}`, `{$IFNDEF}`, `{$IFOPT}`, `{$ELSE}` and `{$ENDIF}`.

**The end of the source.**  A control-Z, `chr(26)`, ends a source, as
it did under DOS.
