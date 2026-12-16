# Declarations and scope

This chapter is ISO 6.2, blocks and scope, and the declarations that
begin a block: labels, constants, types and variables.  Procedures and
functions are chapter 8.  Section 5.7 has Turbo Pascal's declarations.

## The program

A program is a heading, a block and a final period.  The heading names
the program and its parameters:

```
program report(input, output, ledger);
```

The program's name means nothing inside the program.  The parameters
are its files, as a rule (section 2.2).  Each but `input` and `output`
must be declared as a variable of the program:

```{.pascal .refuse expect="program parameter not declared as a variable: ledger"}
program report(output, ledger);
begin
   writeln('no ledger')
end.
```

The standard also wants `output` named in the heading of a program that
writes to it, and `input` in one that reads it.  p7 does not insist,
but a program for other compilers should name them.

## Blocks

A block declares, in this order, its labels, constants, types and
variables, and its procedures and functions; then come its statements.
Any part may be left out, and none may be given twice or out of its
order:

```{.pascal .refuse expect="line 4:"}
program late(output);
var
   x: integer;
const
   n = 1;
begin
   x := n
end.
```

```
p7: line 4: "begin" expected
```

## Labels

A label is declared by its number, 0 to 9999, and must then stand
before one statement, and only one, of the same block.  One that is
declared and stands nowhere is refused.

A `goto` may leave a routine for a label of a block around it.  Every
routine between ends there, and its files are closed:

```{.pascal .run}
program escape(output);
label
   9;
var
   depth: integer;
procedure dive(n: integer);
begin
   if n = 0 then goto 9;
   depth := depth + 1;
   dive(n - 1)
end;
begin
   depth := 0;
   dive(5);
   writeln('not reached');
9: writeln('out after ', depth:1, ' calls')
end.
```

```{.output}
out after 5 calls
```

It may not go into a statement from outside it.  Chapter 7 has the
rule.

## Constants

A constant is a number, a string, or the name of another constant, with
a sign if it is a number:

```{.pascal .run}
program consts(output);
const
   size = 10;
   low = -size;
   title = 'Report';
   star = '*';
   e = 2.718281828;
begin
   writeln(title, star, size:4, low:4, e:8:4)
end.
```

```{.output}
Report*  10 -10  2.7183
```

ISO Pascal has no constant expressions: `const twice = 2 * size` is
refused, here and wherever else a constant is wanted.

In a statement, p7 works out an expression of integer constants as it
compiles, and refuses one whose value does not fit an `integer`.

## Types and variables

A type definition gives a name to a type (chapter 4).  A pointer type
may name a type that comes later in the same type part.  It is that
one which is meant, even if a type of the name is known from outside:

```{.pascal .run}
program later(output);
type
   node = integer;
procedure build;
type
   link = ^node;
   node = record value: integer; next: link end;
var
   head: link;
begin
   new(head);
   head^.value := 3;
   head^.next := nil;
   writeln(head^.value:1)
end;
begin
   build
end.
```

```{.output}
3
```

The program's own variables are zeros when it starts: 0, 0.0, `false`,
`chr(0)`, `nil`, the empty set.  The standard promises nothing of the
kind, and a program should not count on it.  A routine's variables
hold whatever was in storage, until they are given values (section
1.4).  Each call of a routine has its own.

## Scope {#scope}

A name belongs to the block that declares it, from its declaration to
the block's end, and to the blocks inside, except those that declare
the name again as something else:

```{.pascal .run}
program scope(output);
var
   n: integer;
procedure inner;
var
   n: char;
begin
   n := 'x';
   writeln('inside ', n)
end;
begin
   n := 4;
   inner;
   writeln('outside ', n:1)
end.
```

```{.output}
inside x
outside 4
```

A name has one meaning in a block (ISO 6.2.2).  So it cannot be
declared twice there, the constants of an enumeration count, and a
block that has used a name from outside cannot then declare it:

```{.pascal .refuse expect="identifier used here before its declaration in this block"}
program shadow(output);
const
   n = 1;
procedure p;
const
   m = n;
   n = 2;
begin
   writeln(m, n)
end;
begin
   p
end.
```

The fields of a record are in a scope of their own, so a field may have
any name.

The required names, `integer`, `writeln` and the others, belong to a
block around the program, and any block may declare them again.

A routine must be declared before it is called, or announced by
`forward` (chapter 8).

## Turbo Pascal's declarations {#turbo-decl}

Under `--tp`:

**The heading** may be left out, and its parameters mean nothing.

**The parts of a block** may come in any order, and more than once.

**Labels** may be names as well as numbers.  A label may be declared
and not used.

**A block may use a name from outside and then declare it**, and the
first use keeps its meaning.

**A constant** may be any expression of constants.  It may use the
operators, and these functions: `abs`, `chr`, `hi`, `length`, `lo`,
`odd`, `ord`, `pred`, `round`, `sizeof`, `succ`, `swap` and `trunc`.
Integers are worked in 32 bits and wrap, and reals as doubles.
Comparisons of strings and operations on sets are not taken in a
constant, as they are in Turbo Pascal.

**A typed constant** is a variable with a first value.  In a routine it
keeps its value from one call to the next.  Arrays, records and sets
have forms of their own:

```{.pascal .turbo .run}
program typed;
type
   point = record x, y: integer end;
const
   base = 2 * 3 + ord('A');
   least = -maxlongint - 1;
   origin: point = (x: 1; y: -1);
   name: array [0..2] of string[5] = ('one', 'two', 'three');
   vowels: set of char = ['a', 'e', 'i', 'o', 'u'];
procedure count;
const
   calls: integer = 0;
begin
   inc(calls);
   write(calls, ' ')
end;
begin
   count; count; count;
   writeln(base, ' ', least);
   writeln(origin.y, ' ', name[2], ' ', 'e' in vowels)
end.
```

```{.output}
1 2 3 71 -2147483648
-1 three TRUE
```

**`absolute`** places a variable where another is:

```{.pascal .turbo .run}
program overlaid;
var
   whole: longint;
   part: array [0..3] of byte absolute whole;
begin
   whole := $01020304;
   writeln(part[0], part[1], part[2], part[3])
end.
```

```{.output}
4321
```

An address of the PC's memory after `absolute` is refused.

**`system.`** before a standard name means the standard one, where the
program has made something else of the name:

```{.pascal .turbo .run}
program own;
var
   i: integer;
procedure inc(var n: integer);
begin
   n := n + 10
end;
begin
   i := 1;
   inc(i);
   system.inc(i);
   writeln(i)
end.
```

```{.output}
12
```

A unit's name before a dot does the same for the unit's names (chapter
12).
