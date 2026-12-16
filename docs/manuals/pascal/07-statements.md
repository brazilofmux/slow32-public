# Statements

This chapter is ISO 6.8, statements.  Section 7.9 has what differs
under Turbo Pascal.  Calls of procedures are in chapter 8.

## Assignment {#assignment}

`v := e` gives the variable *v* the value of *e*.  The types must
agree:

| Type of *v* | Type of *e* |
|---|---|
| real | real or integer |
| an ordinal type | the same, or a subrange of the same |
| a set type | a set of the same or an agreeing base type |
| a string type | a string type of the same length |
| any other but a file | the same type |

Two types are the same when they have the same name or one is defined
as the other's name, not when they are merely written alike (section
4.8).  A file, or anything with a file in it, cannot be assigned.

A value assigned to a subrange must lie in it, and the members of a set
in the set's base type; p7 checks both.

The variable is found first, its indexes and pointers included, and the
expression evaluated after.  Inside a function, an assignment to the
function's name gives its result (chapter 8).

## Sequences of statements

Semicolons stand between statements, and do not end them.  The empty
statement does nothing, and is what makes a semicolon before `end`
harmless.  One before `else` ends the whole `if`, so the `else` is
refused.

`begin` and `end` make one statement of a sequence.

## `if`

```
if c then s
if c then s else t
```

An `else` belongs to the nearest `if` that has none yet.

## `case` {#case}

`case` runs the statement that has the selector's value among its
constants:

```{.pascal .run}
program cases(output);
var
   n: integer;
begin
   for n := 1 to 5 do
      case n of
         1, 3, 5: write(' odd');
         2: write(' two');
         4: { nothing }
      end;
   writeln
end.
```

```{.output}
 odd two odd odd
```

The constants are of the selector's type, any ordinal type, and each
may be given once.  A value that has no constant is an error, and
caught.  There is no default in ISO Pascal; the era's extensions have
`otherwise` (section 1.5).

```{.pascal .run status="2" stderr="line 6: no case constant matches"}
program nocase(output);
var
   n: integer;
begin
   n := 4;
   case n of
      1: writeln('one');
      2: writeln('two')
   end
end.
```

```{.output}
```

## `while` and `repeat`

`while c do s` tests *c* before each run of *s*, which may never run.
`repeat ... until c` tests after, so its statements run at least once.
They need no `begin` and `end`.

## `for` {#for}

```
for v := a to b do s
for v := a downto b do s
```

*a* and *b* are evaluated once, before the loop, and *s* runs for each
value from *a* to *b*, in steps of one.  If *a* is past *b* already it
does not run.  Changing a variable that *b* was worked out from does
not change the loop.

*v* must be a variable of an ordinal type, declared in the same block
as the statement, and not a parameter, an array's element or a record's
field.  Nothing may threaten it (ISO 6.8.3.9): neither the loop's
statement nor any routine of the block may assign to it, read into it,
pass it as a `var` parameter or use it for another `for`.  p7 refuses
all of these:

```{.pascal .refuse expect="the control variable of a for statement is threatened"}
program skip(output);
var
   i: integer;
begin
   for i := 1 to 10 do
      if i = 4 then i := 6
end.
```

After the loop *v* has no defined value.  p7 leaves the last one in it,
but a program should not count on that.  If a `goto` left the loop, *v*
keeps the value it had then.

The bounds have to fit the type of *v*, if the loop runs at all.  The
last value may be the type's last: a loop to `maxint` ends.

## `with`

`with r do s` lets the fields of the record *r* be used in *s* by their
names alone.  A field hides a variable of the same name.  `with r, t do`
is `with r do with t do`, so a field of *t* hides one of *r*.

The record is found once, when the statement begins.  What *s* does to
an index or a pointer in *r* makes no difference:

```{.pascal .run}
program once(output);
type
   pair = record a, b: integer end;
var
   x: array [1..2] of pair;
   i: integer;
begin
   x[2].b := 0;
   i := 1;
   with x[i] do begin
      a := 5;
      i := 2;
      b := 6
   end;
   writeln(x[1].a:2, x[1].b:2, x[2].b:2)
end.
```

```{.output}
 5 6 0
```

`with` statements may be 32 deep, and `for` statements 64.

## `goto`

`goto` goes on at the statement that has the label (section 5.3).  It
may leave a statement for one around it or beside it, and a routine for
a block around it.  It may not go into a statement:

```{.pascal .refuse expect="goto into a statement that does not contain it"}
program into(output);
label
   1;
var
   i: integer;
begin
   goto 1;
   for i := 1 to 3 do
      begin
1:       writeln(i)
      end
end.
```

The branches of an `if` and of a `case` count as statements of their
own, so there is no `goto` from one to another.

## Turbo Pascal's statements {#turbo-stmt}

Under `--tp`:

**Assignment** cuts an integer to the width of the variable's type.
`{$R+}` has it checked.  A string of any length goes into a
string variable, and is cut to its length.

**`case`** takes ranges, `1..5`, and an `else` at the end.  A value
that has neither a constant nor an `else` does nothing.  A constant may
come twice, and the first one counts.

**`for`** takes a variable of the program in a routine, and a value
parameter.  The loop's statement may change the variable, and the next
step goes on from there.  The loop ends only when the variable equals
*b* at the end of a turn, so a step past it goes on.  The bounds are
assigned to the variable's type before the loop begins: with *b* of
type `byte`, `for b := 1 to i` with 300 in *i* runs 44 times, or is an
error under `{$R+}`.

```{.pascal .turbo .run}
program turns;
var
   i: integer;
   b: byte;
begin
   for i := 0 to 9 do
      case i of
         1..3: write('low ');
         5: write('five ')
      else
         write('- ')
      end;
   writeln;
   for i := 1 to 8 do begin
      if i = 3 then i := 6;
      write(i, ' ')
   end;
   writeln;
   i := 300;
   for b := 1 to i do;
   writeln(b)
end.
```

```{.output}
- low low low - five - - - - 
1 2 6 7 8 
44
```

**`break`** leaves the nearest loop, and **`continue`** goes on to its
next turn.  They are Borland Pascal 7's.

**`exit`** leaves the routine, or the program if it is in no routine.
**`halt`** ends the program, and `halt(n)` gives it the status *n*.

**`goto`** may not leave a routine.  Turbo Pascal lets it go into a
statement; p7 refuses that here too.

**A function** may be called as a statement, its result dropped, as in
Borland Pascal 7.
