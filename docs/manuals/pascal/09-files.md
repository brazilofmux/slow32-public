# Files

This chapter is ISO 6.6.5.2, the file procedures, and 6.9, text files.
Section 2.2 tells how the command line names a program's files, and
section 4.7 where a file variable may be.  Chapter 13 is about Turbo
Pascal's files, which are opened and named in another way.

## Writing and reading {#file-procs}

A file is a sequence of values of one type.  It is written from its
beginning to its end, and then read likewise; it is never both at once.

| Call | What it does |
|---|---|
| `rewrite(f)` | empties *f*, to be written |
| `write(f, x)` | adds the value of *x* at the end |
| `reset(f)` | goes to the beginning, to read |
| `read(f, v)` | gives *v* the next value |
| `eof(f)` | whether no value is left; true while writing |

```{.pascal .run}
program squares(output);
var
   f: file of integer;
   i: integer;
begin
   rewrite(f);
   for i := 1 to 5 do write(f, i * i);
   reset(f);
   while not eof(f) do begin
      read(f, i);
      write(i:4)
   end;
   writeln
end.
```

```{.output}
   1   4   9  16  25
```

`write` and `read` take more than one value: `write(f, a, b)` is
`write(f, a)` and then `write(f, b)`.  Without a file they are for
`output` and `input`.

A file cannot be added to later: `rewrite` empties it, and nothing else
opens it for writing.

Reading a file that is being written, or the other way round, is an
error, and caught.  So is `reset` of a file that was never written and
does not exist, and reading past the end.

## The buffer variable

`f^` is the file's buffer.  When *f* is being read it holds the next
value, which can so be looked at before it is read; `get(f)` goes on to
the one after.  When *f* is being written, `put(f)` adds what was
assigned to `f^` at the end.

| Call | Is the same as |
|---|---|
| `read(f, v)` | `v := f^; get(f)` |
| `write(f, x)` | `f^ := x; put(f)` |

`put` without a value in the buffer is an error, and caught.  At the
end of a file `f^` has no value, and using it is an error that p7 does
not catch.

## Text files {#text}

A `text` is a file of characters in lines.

| Call | What it does |
|---|---|
| `writeln(f)` | ends the line |
| `readln(f)` | goes to the beginning of the next line |
| `eoln(f)` | whether the next character is the end of the line |
| `page(f)` | writes a form feed, `chr(12)` |

Without a file they are for `output` and `input`.  `writeln(f, a, b)`
is `write(f, a, b)` and then `writeln(f)`, and `readln(f, a, b)` is
alike.

The end of a line is read as a blank, with `eoln` true before.  Every
text ends with the end of a line: if the last line written has none,
p7 supplies it.

```{.pascal .run}
program count(input, output);
var
   c: char;
   lines, chars, blanks: integer;
begin
   lines := 0;
   chars := 0;
   blanks := 0;
   while not eof do begin
      while not eoln do begin
         read(c);
         chars := chars + 1;
         if c = ' ' then blanks := blanks + 1
      end;
      readln;
      lines := lines + 1
   end;
   writeln(lines:1, ' lines, ', chars:1, ' characters, ',
      blanks:1, ' of them blanks')
end.
```

```{.input}
so much depends
upon

a red wheel
```

```{.output}
4 lines, 30 characters, 4 of them blanks
```

A loop that reads lines tests `eof` before each, as this one does.

## Reading numbers {#reading}

`read(f, v)` for a text *f* reads a `char`, an integer or a real, by the
type of *v*.  Anything else cannot be read; a string is read character
by character.

A number may have blanks and ends of lines before it, and a sign
directly before its digits.  It ends at the first character that cannot
belong to it, which is left to be read next.  A real is written as in a
program, but may be without a point and an exponent: `12`, `1.5`,
`2e-3`.  There must be a digit on both sides of a point.

```{.pascal .run}
program mixed(input, output);
var
   i, j: integer;
   r: real;
   unit: char;
begin
   read(i, j);
   readln(r, unit);
   writeln(i, j, r:8:2, ' ', unit);
   read(r);
   writeln(r:8:2)
end.
```

```{.input}
  +12
-7 2.5k and so on
1e2
```

```{.output}
         12         -7    2.50 k
  100.00
```

A number that is not there, or is too large for its type, is an error,
and caught, and so is one outside *v*'s subrange.

When *v* is an element, as in `read(i, a[i])`, its index is evaluated
after the value before it has been read.

## Writing values {#writing}

`write(f, x:w)` writes *x* in a field of *w* characters, filled with
blanks on the left.  `write(f, r:w:d)` writes a real with *d* digits
after the point.  *w* and *d* are integer expressions of at least 1;
anything less is an error, and caught.

| Value | Field without *w* | If *w* is too small |
|---|---|---|
| integer | 11 | takes what it needs |
| real | 22 | takes what it needs |
| `char` | 1 | |
| string | its length | its first *w* characters |
| Boolean | 5 | its first *w* characters |

No other type can be written.

Without *d* a real is written with an exponent, with as many digits as
the field has room for and at least two, after a minus or a blank:

```{.pascal .run}
program fields(output);
begin
   writeln('[', 42:6, '][', -42:1, '][', 'x':3, '][', 'long':2, ']');
   writeln('[', true:6, '][', 2 < 1, ']');
   writeln('[', 3.14159:8:2, '][', 1234.5:1:1, ']');
   writeln('[', 3.14159:10, '][', -3.14159:1, ']');
   writeln('[', 2 / 3, ']')
end.
```

```{.output}
[    42][-42][  x][lo]
[  True][False]
[    3.14][1234.5]
[ 3.142e+00][-3.1e+00]
[ 6.666666666666666e-01]
```

A real is rounded to the digits written, a half away from zero: 0.125
with two digits is 0.13.  It is the exact value that counts, and few
decimal fractions are exact in binary.  0.15 is a little less than it
says, and is 0.1 with one digit.

A number that rounds to zero is written without a minus.

## Standard input and output

`input` and `output` are open when the program starts.  `input` is read
only when the program asks for what comes next, so it can prompt
first.  `reset(input)` and `rewrite(output)` do nothing (section 1.2,
E.18).

A file that the program's heading does not name is temporary: it starts
out never written, and is gone when the program ends.
