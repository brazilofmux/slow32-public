# What p7 is

## The languages p7 compiles

p7 compiles ISO 7185 Pascal at level 1: all of the standard, with its
conformant array parameters.  A program the standard accepts, p7
accepts, and it means what the standard says it means:

```{.pascal .run}
program primes(output);
const
   limit = 50;
type
   range = 2..limit;
var
   sieve: set of range;
   n, m: integer;
begin
   sieve := [2..limit];
   for n := 2 to limit do
      if n in sieve then begin
         write(n:3);
         m := n + n;
         while m <= limit do begin
            sieve := sieve - [m];
            m := m + n
         end
      end;
   writeln
end.
```

```{.output}
  2  3  5  7 11 13 17 19 23 29 31 37 41 43 47
```

Two more languages are there for the asking:

- **the era's extensions**, after a comment `{$E+}` (section 1.5 and
  chapter 10).  They are additions: a standard program that does not
  use their words as names is not changed by them.
- **Turbo Pascal**, when the compile command says `--tp` (section 1.6
  and chapters 11 to 14).  It is another language, not an addition.

p7 is strict about the first.  What ISO 7185 does not have, p7 refuses
in it, however common it became later:

```{.pascal .refuse expect="character not allowed here"}
program names(output);
var
   line_count: integer;
begin
   line_count := 0;
   writeln(line_count)
end.
```

The underscore came with Turbo Pascal and its like; in the standard, a
name is letters and digits.  A program p7 takes as ISO Pascal is one
that any standard compiler should take.

The standard asks three things of a processor's documentation: how it
defines what the standard leaves it to define (Annex E), what it does
where the standard fixes nothing (Annex F), and which errors it does
not detect (ISO 5.1 f).  The next three sections are that.

## What the standard leaves p7 to define {#impl-defined}

These are the eighteen items of ISO Annex E, each with the section of
the standard that asks for it.

E.1 (ISO 6.1.7) Characters of a string
:   Each is the byte that stands in the source, an ASCII character or
    any other.

E.2 (ISO 6.1.9) Alternative symbols
:   All are provided: `(.` and `.)` for `[` and `]`, `@` for `^`, and
    `(*` and `*)` for `{` and `}`.  A comment opened by either may be
    closed by either.

E.3 (ISO 6.4.2.2) `real`
:   IEEE double precision: 53 bits, 15 to 16 significant decimal
    digits, magnitudes from about 2.2E-308, or 4.9E-324 with fewer
    digits, to 1.8E+308.  A decimal number is converted to the nearest
    value, in the source and in input.

E.4, E.5 (ISO 6.4.2.2) `char`
:   256 characters, and a character's ordinal number is its code,
    ASCII's for the first 128: `ord(' ')` is 32, `ord('0')` 48,
    `ord('A')` 65, `ord('a')` 97.

E.6 (ISO 6.4.3.5) Characters that a text file may not hold
:   None, but `chr(10)` is the end of a line, and writing it ends one.

E.7 (ISO 6.6.5.2) When `reset`, `rewrite`, `get` and `put` happen
:   Reading is lazy: `reset`, `get` and `readln` take nothing from the
    file until the program looks at `f^`, `eof` or `eoln`.  A program
    can therefore write a prompt before its first `read`, and need not
    care that the standard has `input` already at its first character.

E.8 (ISO 6.7.2.2) `maxint`
:   2147483647.  An `integer` is 32 bits.

E.9 (ISO 6.7.2.2) Accuracy of real arithmetic
:   IEEE's: each of `+`, `-`, `*`, `/` and `sqrt` gives the nearest
    value to the exact result.  `sin`, `cos`, `arctan`, `exp` and `ln`
    are the C library's (section 1.7).

E.10 to E.12 (ISO 6.9.3.1) Default field widths
:   An integer, 11; a real, 22; a Boolean, 5.

E.13, E.14 (ISO 6.9.3.4.1) A real's exponent
:   After a lower-case `e`, a sign and two digits, or three where two
    do not do.

E.15 (ISO 6.9.3.5) The Boolean values
:   `True` and `False`.

E.16 (ISO 6.9.5) `page`
:   Writes a form feed, `chr(12)`.

E.17 (ISO 6.10) Program parameters that are files
:   `input` and `output` are standard input and output.  The others are
    the host files that the command line names, in order: for `program
    copy(input, output, old, new)` the first argument is `old`'s file
    and the second `new`'s.  A file that is no program parameter is
    temporary and gone when the program ends.

E.18 (ISO 6.10) `reset` and `rewrite` of `input` and `output`
:   `reset(input)` and `rewrite(output)` do nothing.  `rewrite(input)`
    and `reset(output)` are errors.

```{.pascal .run}
program widths(output);
begin
   writeln('[', 12, ']');
   writeln('[', 1.5, ']');
   writeln('[', -2.5e100, ']');
   writeln('[', true, '][', false, ']');
   writeln(maxint)
end.
```

```{.output}
[         12]
[ 1.500000000000000e+00]
[-2.500000000000000e+100]
[ True][False]
 2147483647
```

## The order of evaluation

Annex F lists what the standard does not fix, and nearly all of it is
the order in which things are evaluated.  p7's order is left to right
everywhere: the operands of an operator, the parameters of a call, the
indexes of an array, the members of a set.  An assignment evaluates
the indexes of its variable first, and then its expression.

The right operand of `and` is evaluated only when the left is true,
and that of `or` only when the left is false (ISO 6.7.2.3 leaves it
open).  Turbo Pascal does the same, and programs written for it depend
on it:

```{.pascal .run}
program order(output);
var
   a: array [1..3] of integer;
   i, k: integer;
function f(n: integer): integer;
begin
   write(n:2);
   f := n
end;
begin
   k := f(1) - f(2) * f(3);
   writeln;
   a[f(1)] := f(2);
   writeln;
   a[2] := 0;
   a[3] := 0;
   i := 1;
   while (i <= 3) and (a[i] <> 7) do
      i := i + 1;
   writeln(k:3, i:3)
end.
```

```{.output}
 1 2 3
 1 2
 -5  4
```

The last loop ends with `i` at 4 and never looks at `a[4]`.  With a
compiler that evaluates both operands the same program is in error, so
a program that is to be portable does not do this.

A program parameter that is not a file (F.10) is an ordinary variable
of the program, joined to nothing outside it.

## Errors {#errors}

The standard calls an *error* what a program may do wrong that a
processor may leave undetected (ISO 3.1).  p7 detects these when the
program runs, and ends it with a message that names the line, on
standard error, and exit status 2:

- an array index, a value assigned to a subrange, or a set element out
  of range; `chr`, `succ` or `pred` past the end of its type;
- an integer result that does not fit in 32 bits;
- division by zero, by `div` or `/`, and `mod` by a number that is not
  positive;
- a real result too large for a `real`;
- `trunc` or `round` of a real too large for an `integer`;
- `ln` of a number that is not positive, `sqrt` of a negative one;
- a `case` whose selector matches no constant;
- `nil` dereferenced or disposed of;
- no storage left for `new`;
- reading past the end of a file, reading a file not open for reading,
  writing one not open for writing, `reset` of a file that was never
  written and is not there, `put` with nothing in the buffer, and
  input that is not a number where a number is read;
- a field width or a count of fraction digits less than 1.

```{.pascal .run status="2" stderr="line 8: index out of range"}
program edge(output);
var
   a: array [1..10] of integer;
   i: integer;
begin
   for i := 1 to 10 do a[i] := i * i;
   i := 11;
   writeln(a[i])
end.
```

```{.output}
```

The checks are always made; ISO mode has no switch to leave them out.

These p7 does not detect:

- a variable used before it has a value.  The program's own variables
  start as zeros, `nil` and `False`, but a routine's hold whatever was
  in storage;
- a function that ends without a value for its result.  One with no
  assignment to its result anywhere is refused;
- a field of one variant used while another is active, or a record
  that `new(p, tag)` made used as another variant;
- a pointer used, or disposed of again, after `dispose`;
- `f^` changed, or the file moved, while a `var` parameter or a `with`
  refers to the buffer;
- an error in the right operand of an `and` or `or` that was not
  evaluated;
- recursion without end.  The stack is 64 MB, and the engine stops a
  program that passes it with a memory fault, not with p7's message.

```{.pascal .compile}
program unseen(output);
{ an error p7 does not detect: f(0) has no value }
function f(x: integer): integer;
begin
   if x > 0 then f := 1
end;
begin
   writeln(f(0))
end.
```

Changing a `for` statement's variable inside the statement is not on
either list.  The standard makes *threatening* it a violation that can
be seen in the text (ISO 6.8.3.9), and p7 refuses it:

```{.pascal .refuse expect="the control variable of a for statement is threatened"}
program threat(output);
var
   i: integer;
begin
   for i := 1 to 10 do
      if i = 5 then i := 10
end.
```

## The era's extensions {#era}

The mainframe Pascals of 1980 each had a few things the standard lacks,
and largely the same few.  A comment `{$E+}` at the head of a source
lets p7 take them:

- `otherwise` in a `case`, for the values no constant matches;
- `external` routines, and `segment`s: routines compiled on their own
  and linked;
- `reset(f, name)` and `rewrite(f, name)`, which open the host file of
  that name;
- `halt` and `halt(n)`, which end the program with exit status 0 or
  *n*.

```{.pascal .run status="4"}
{$E+}
program grade(output);
var
   mark: char;
begin
   mark := 'E';
   case mark of
      'A', 'B': writeln('good');
      'C': writeln('fair')
      otherwise writeln('see me')
   end;
   halt(4)
end.
```

```{.output}
see me
```

Without `{$E+}` none of these words is special, and a program may use
them as names.

## Turbo Pascal {#turbo}

With `--tp` a source is Turbo Pascal 5.5: its integers of five sizes,
strings, typed constants, units, objects, files with `assign` and
`IOResult`, and the Crt and Dos units.  With it come the parts of
Borland Pascal 7 that programs use most: `break` and `continue`, open
arrays, `PChar` with the Strings unit, `private`, and the Objects unit.

```{.pascal .turbo .run}
program sizes;
const
   greeting: string = 'Hello';
var
   i: integer;
begin
   writeln(greeting, ' from ', sizeof(i), '-byte integers');
   i := maxint;
   inc(i);
   writeln(i, ' ', $FF, ' ', 7 / 2)
end.
```

```{.output}
Hello from 2-byte integers
-32768 255  3.5000000000E+00
```

Turbo's rules hold wherever the two languages differ, and not only in
what is added.  An `integer` is 16 bits and wraps, a `case` that
matches nothing does nothing, range checks are off until `{$R+}`,
`write` pads nothing it was not asked to pad, and a run-time error has
Turbo's message and number:

```{.pascal .turbo .run status="201"}
program check;
var
   a: array [1..3] of integer;
   i: integer;
begin
   i := 4;
   {$R+}
   a[i] := 0
end.
```

```{.output}
Runtime error 201 at line 8.
```

The line stands where Turbo Pascal gives an address, and the program's
exit status is the error's number.

What was not Pascal in Turbo Pascal, but the PC under it, p7 does not
take: `Mem` and `Port`, segments and offsets, `inline` machine code,
interrupt procedures, and the Graph and Overlay units.  Each is
refused by name:

```{.pascal .turbo .refuse expect="the PC's, not supported here: mem"}
program peek;
begin
   writeln(mem[$40:$17])
end.
```

An `asm` block is taken, but what it holds is SLOW-32 assembly
(chapter 14).

Two differences reach programs that keep to the language.  `real` is
IEEE double precision, 8 bytes, where Turbo's own was 6, and so are
`single`, `double`, `extended` and `comp`: a file of reals written by
Turbo Pascal cannot be read here.  And a real printed at a digit where
its value is an exact tie, 0.35 to one place, may round the other way,
since the 6-byte value lay to one side of the tie.

## What SLOW-32 changes

SLOW-32 is a 32-bit machine with IEEE arithmetic, ASCII characters and
the bytes of a word in little-endian order, so a Pascal program
written for a PC meets nothing strange.

**Integer arithmetic is checked in ISO Pascal** and wraps in Turbo
Pascal, which checks it only under `{$Q+}`.

**Real arithmetic stops at an overflow.**  The machine's arithmetic
would go on with an infinity; p7 checks each operation that can
overflow, in both languages, and ends the program as Turbo Pascal did:

```{.pascal .run status="2" stderr="line 7: real overflow"}
program big(output);
var
   x: real;
begin
   x := 1.0e200;
   writeln(x);
   x := x * x
end.
```

```{.output}
 1.000000000000000e+200
```

A result too small is zero, and no error.

**Files are host files**, named on the command line for an ISO program
and by `assign` for a Turbo one.  A line ends with a line feed.

**Mathematical functions are the C library's.**  The interpreters run
the library's own code, linked into the program; the translating
engines (`slow32-dbt` and QEMU) call the host's functions instead,
which is faster and may differ in the last bit.

## What p7 does not take

Of ISO 7185, nothing: all of it is here.

Of Turbo Pascal, besides the PC's parts: `{$I file}`, which includes a
file, and two units whose implementations use each other.

Of later languages, nothing is taken.  Delphi's classes, exceptions
and long strings are not here, nor is Extended Pascal, ISO 10206.

p7 stops at the first error it finds in a source.

## How p7 is tested {#tested}

Each language has its own authority, and p7 is held to it:

- **The Pascal Acceptance Test** of the Pascal-P5 project, 3,725 lines
  that go through every feature of ISO 7185.  Compiled by p7, it prints
  what P5 prints, line for line.
- **P5's rejection tests**, programs that are each in error in one way.
  p7 refuses every one that P5 refuses at compile time, and catches
  53 of the 76 that P5 stops at run time; section 1.4 has the rest.
- **Pascal-P5 itself**, a compiler and an interpreter of some 10,000
  lines.  Built by p7, it passes its own acceptance test.
- **p7 itself.**  Compiled by p7, it compiles its own source to the
  same bytes.
- **Turbo Pascal 5.5**, running on an emulated PC.  The tests of Turbo
  mode print what its programs print, and Borland's own demonstration
  of objects, the game BREAKOUT, compiles and plays once the four
  statements that drive the PC's hardware are taken out.
- **SWAG**, an archive of Turbo Pascal programs of the 1990s.  Of the
  1,029 parts Turbo Pascal 5.5 compiles, p7 compiles 561; all but
  one of the others drive the PC, and are refused for it.
- **Free Pascal**, for the additions of Borland Pascal 7, of which no
  free original exists.
