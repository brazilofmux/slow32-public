# Procedures and functions

This chapter is ISO 6.6: procedures, functions and their parameters,
conformant arrays among them.  The required functions are in section
6.7, and the required procedures `new` and `dispose` in section 4.6.
Section 8.7 has Turbo Pascal's routines.

## Declarations

A routine is a heading and a block.  It may have declarations of its
own, other routines too, and may use the names of the blocks around it.
It may call itself:

```{.pascal .run}
program hanoi(output);
var
   moves: integer;
procedure move(n, from, onto, by: integer);
begin
   if n > 0 then begin
      move(n - 1, from, by, onto);
      moves := moves + 1;
      move(n - 1, by, onto, from)
   end
end;
begin
   moves := 0;
   move(10, 1, 3, 2);
   writeln(moves:1)
end.
```

```{.output}
1023
```

Each call has variables of its own, on the stack.  The stack is 64 MB,
and a call that would pass its end is an error, and caught:

```{.pascal .run status="2" stderr="line 2: stack overflow"}
program endless(output);
procedure down(n: integer);
begin
   down(n + 1)
end;
begin
   down(1)
end.
```

```{.output}
```

## Functions {#functions-decl}

A function's result is what its body assigned to the function's name
last.  The result is of a simple type or a pointer type:

```{.pascal .refuse expect="a function returns a simple type or a pointer"}
program pairs(output);
type
   pair = record a, b: integer end;
function swap(p: pair): pair;
begin
   swap := p
end;
begin
end.
```

Anywhere but on the left of `:=`, the name is a call, also inside the
function.  So the body cannot look at the result it has set; a variable
of its own does that.

A function that never assigns its result is refused.  One that assigns
it on some paths only is taken, and has no defined result on the others.

## Forward

A routine must be declared before it is called.  When two call each
other, the first is announced by its heading and `forward`.  Its block
comes later, under the name alone:

```{.pascal .run}
program parity(output);
function odds(n: integer): boolean; forward;
function evens(n: integer): boolean;
begin
   if n = 0 then evens := true else evens := odds(n - 1)
end;
function odds;
begin
   if n = 0 then odds := false else odds := evens(n - 1)
end;
begin
   writeln(evens(10), odds(10))
end.
```

```{.output}
 TrueFalse
```

The parameters and the result type are not written again; p7 refuses
them.

## Value and variable parameters {#params}

A **value parameter** is a variable of the routine.  It starts with the
argument's value, and changing it does not change the argument.  The
argument is any expression that could be assigned to it (section 7.1),
so an integer will do for a real, and a subrange is checked.  Arrays and
records are copied whole.  A file cannot be a value parameter, nor can
anything with a file in it.

A **variable parameter**, marked `var`, is the argument under another
name.  The argument must be a variable, and of the same type (section
4.8), not merely one that agrees:

```{.pascal .refuse expect="types do not match"}
program bump(output);
var
   n: 1..10;
procedure inc(var i: integer);
begin
   i := i + 1
end;
begin
   n := 1;
   inc(n)
end.
```

An element of a packed array and a field of a packed record cannot be
arguments of one, and neither can a record's tag.

The argument's variable is found once, at the call.  With `p(a[i])`, a
change of *i* inside the routine does not make the parameter another
element.

```{.pascal .run}
program byname(output);
type
   list = array [1..3] of integer;
var
   x: list;
procedure change(v: list; var w: list);
begin
   v[1] := 100;
   w[1] := 200;
   writeln(v[1]:4, w[1]:4, x[1]:4)
end;
begin
   x[1] := 0;
   change(x, x);
   writeln(x[1]:4)
end.
```

```{.output}
 100 200 200
 200
```

A parameter's type is a type's name.  `array [1..3] of integer` cannot
be written in the heading, except as a conformant array.

Arguments are evaluated from left to right (section 1.3).

## Routines as parameters

A parameter may be a procedure or a function.  Its heading stands in
the list, and the argument is a routine whose parameters and result
match it:

```{.pascal .run}
program passing(output);
function total(function f(x: real): real; n: integer): real;
var
   i: integer;
   t: real;
begin
   t := 0;
   for i := 1 to n do t := t + f(i);
   total := t
end;
procedure scaled(k: real);
   function line(x: real): real;
   begin
      line := k * x
   end;
begin
   writeln(total(line, 4):7:1)
end;
begin
   scaled(1);
   scaled(2.5)
end.
```

```{.output}
   10.0
   25.0
```

`line` finds the `k` of the call of `scaled` that passed it, though
`total` is what calls it.

The lists match if they have the same number of parameters, each of the
same kind and type; their names do not matter.  The required functions
cannot be passed: write a function that calls `sin`.

## Conformant arrays {#conformant}

A conformant array parameter takes arrays of different bounds.  This
is what level 1 of the standard adds to level 0:

```{.pascal .run}
program sums(output);
var
   a: array [1..3] of integer;
   b: array [-2..2] of integer;
   k: integer;
function sum(var x: array [lo..hi: integer] of integer): integer;
var
   i, s: integer;
begin
   s := 0;
   for i := lo to hi do s := s + x[i];
   sum := s
end;
procedure backward(s: packed array [lo..hi: integer] of char);
var
   i: integer;
begin
   for i := hi downto lo do write(s[i]);
   writeln
end;
begin
   for k := 1 to 3 do a[k] := k;
   for k := -2 to 2 do b[k] := 10;
   writeln(sum(a):4, sum(b):4);
   backward('hello')
end.
```

```{.output}
   6  50
olleh
```

`lo` and `hi` have the argument's bounds.  They are no variables, and
cannot be assigned.

The argument's elements must be of the same type as the parameter's,
its bounds must lie in the index type named, and both must be packed or
neither.  A string constant is a packed array of `char`, from 1 to its
length, and can be passed to a value parameter.  One of a single
character is a `char` and cannot.

More dimensions are written `array [a..b: integer; c..d: integer] of t`.
A packed one has only one dimension.

If two parameters share one specification, `var x, y: array ...`, their
arguments must be of the same type.

A routine may pass a conformant array on.  It may go whole only to a
variable parameter (ISO 6.6.3.7.2).

## Turbo Pascal's routines {#turbo-routines}

Under `--tp`:

**The heading** may be given again in full after `forward`, and in a
unit's implementation or a method's body.  It must then be the same:
names, types, and `var`.

**Functions** may return strings.  No assignment to the result is
needed, and the result is then undefined.

**`exit`** leaves the routine.  A function's result is what it was
assigned so far.

**An untyped parameter**, `var x` with no type, takes any variable.
Within the routine it is used through a cast, `integer(x)`, or through
a variable declared `absolute` on it.

**Strings**: a `var` parameter of type `string` takes only a variable of
that type, unless `{$V-}` is given.  A value parameter cuts a string
that is too long for it.

**A procedural type** has routines as its values.  `type fn =
function(x: integer): integer` is one, and a variable or parameter of
it can be assigned a routine of the outermost level and called.  This is
how Turbo Pascal passes routines; p7 takes ISO's way too.

**Borland Pascal 7's parameters** are taken as well.  A `const`
parameter is not to be assigned, and a string or a record is not
copied for it.  An open array, `a: array of integer`, takes an array of
any bounds; in the routine its index runs from 0 to `high(a)`.

```{.pascal .turbo .run}
program tpparams;
type
   fn = function(x: integer): integer;
var
   v: array [5..8] of integer;
   i: integer;
function twice(x: integer): integer; far;
begin
   twice := 2 * x
end;
procedure apply(f: fn; var a: array of integer);
var
   i: integer;
begin
   for i := 0 to high(a) do a[i] := f(a[i])
end;
function bracket(const s: string): string;
begin
   bracket := '[' + s + ']'
end;
procedure clear(var x; size: word);
begin
   fillchar(x, size, 0)
end;
begin
   for i := 5 to 8 do v[i] := i;
   apply(twice, v);
   writeln(v[5], ' ', v[8], ' ', bracket('ok'));
   clear(v, sizeof(v));
   writeln(v[5])
end.
```

```{.output}
10 16 [ok]
0
```

**The stack** is checked, with error 202, unless `{$S-}` is given.

`far` and `near` after a heading are taken and mean nothing.
`interrupt` and `inline` routines are the PC's, and refused.  Chapter
11 has `assembler`, and chapter 12 methods.
