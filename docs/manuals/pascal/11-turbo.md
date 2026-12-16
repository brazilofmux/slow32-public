# Turbo Pascal

With `--tp` a source is Turbo Pascal 5.5.  What Turbo changes in the
parts that ISO Pascal has too is at the end of each of the chapters
before this one: its types in section 4.9, declarations and typed
constants in 5.7, arithmetic in 6.8, statements in 7.9 and parameters
in 8.7.  This chapter has what is Turbo's alone: the switches, strings,
casts, and the functions on numbers and storage.  Chapter 12 has units
and objects, 13 files, and 14 the standard units.

p7 is held to Turbo Pascal 5.5 itself: its tests carry the answers that
the original compiler's programs gave.  Where the two differ, this
manual says so.

## Switches {#switches}

A comment that begins with `$`, a letter and `+` or `-` turns a switch
on or off from there on.  Several go together with commas:
`{$R+,I-}`.

| Switch | At first | What it does when on |
|---|---|---|
| `R` | off | checks indexes, subranges and values put in smaller types |
| `S` | on | checks the stack at each call |
| `I` | on | an error in input or output ends the program |
| `B` | off | evaluates both operands of `and` and `or` |
| `V` | on | holds a `var` parameter `string` to that very type |
| `Q` | off | checks integer arithmetic (Borland Pascal 7's) |
| `N` | off | writes reals as Turbo does for the 8087 |

With `{$R+}` an index is checked, and what is assigned to a variable or
passed as a parameter, and `inc` and `dec` of a subrange or an
enumeration.  `chr`, `succ` and `pred` are not checked, nor is `inc` of
a whole type: they go round, as the rest of Turbo's arithmetic does.

An element put in a set is an integer's low byte, or with `{$R+}` an
error if there is more.  A set variable has the bytes that its base type
needs, and no check is made there: a `set of 1..5` can hold 0 to 7, and
an element beyond is dropped.

```{.pascal .turbo .run}
program round;
var
   c: char;
   s: set of 1..5;
   i: integer;
begin
   c := #255;
   writeln(ord(succ(c)));
   i := 7;
   s := [i, i + 13];
   writeln(7 in s, ' ', 20 in s)
end.
```

```{.output}
0
TRUE FALSE
```

The other letters of Turbo and Borland Pascal are taken and do nothing,
and so are the sizes in `{$M ...}`; the heap's size is given to the
command (section 2.6).

`{$L file}`, which links the PC's machine code, is refused.

```{.pascal .turbo .run status="215"}
program adding;
var
   i: integer;
begin
   i := 30000;
   writeln(i + i);
   {$Q+}
   writeln(i + i)
end.
```

```{.output}
-5536
Runtime error 215 at line 8.
```

## Including a file {#include}

`{$I name}` is replaced by the text of the file *name*.  The file is
looked for beside the one that includes it, and then beside the
program, in any case of letters; `.pas` is added to a name that has no
extension.  It can include others in turn.

```{.file name="limits.inc"}
const
   most = 3;
```

```{.pascal .turbo .run}
program including;
{$I limits.inc}
var
   i: integer;
begin
   for i := 1 to most do write(i:2);
   writeln
end.
```

```{.output}
 1 2 3
```

A comment has to end in the file that it began in.  Turbo Pascal 5.5
takes no include between `begin` and `end`; p7 does.

The compiler names the file when it finds an error in it, as in `line 3
of limits.inc`.  A run-time error gives the line only.

## Conditional compilation {#conditional}

`{$IFDEF name}` takes the source up to `{$ELSE}` or `{$ENDIF}` if *name*
is defined, and otherwise passes over it.  `{$IFNDEF name}` is the
opposite, and `{$IFOPT R+}` asks about a switch.  They may be nested.
`{$DEFINE name}` and `{$UNDEF name}` change what is defined.

At first these are defined: `VER55` and `MSDOS`, as in Turbo Pascal,
and `CPUSLOW32`, which is p7's own.  `CPU86` and `CPU87` are not.

```{.pascal .turbo .run}
program where;
begin
{$IFDEF CPUSLOW32}
   writeln('on SLOW-32')
{$ELSE}
   writeln('on a PC')
{$ENDIF}
end.
```

```{.output}
on SLOW-32
```

## Strings {#tp-strings}

A `string[n]` variable holds from 0 to *n* characters, and a `string`
up to 255.  `s[1]` is the first character, and `s[0]` is the length, as
a `char`.

A string that is too long for a variable is cut when it is assigned,
and no switch has that reported.  Strings are joined with `+` and
compared with the six operators (section 6.8).

| Function | Result |
|---|---|
| `length(s)` | the number of characters |
| `copy(s, i, n)` | *n* characters from the *i*th on, or as many as there are |
| `pos(t, s)` | where *t* first is in *s*, or 0 |
| `concat(s, t, ...)` | the same as `s + t + ...` |
| `upcase(c)` | a `char`, its small letter made a capital |

| Procedure | What it does |
|---|---|
| `delete(s, i, n)` | takes *n* characters out, from the *i*th on |
| `insert(t, s, i)` | puts *t* into *s* before the *i*th character |
| `str(x, s)` | *s* becomes what `write(x)` would write |
| `val(s, v, code)` | *v* becomes the number that *s* says |

None of them reports an error.  A position past the end gives nothing,
or inserts at the end, and one below 1 counts as if the string began
further left or as 1.

`str` takes a field, `str(x:8:2, s)`.  `val` takes blanks before the
number, but none after, and a hexadecimal integer with `$`.  It sets
*code* to 0, or to the place of the first character that is wrong; *v*
is then not to be used.

```{.pascal .turbo .run}
program words;
var
   s, t: string;
   n, code: integer;
begin
   s := 'turbo pascal';
   s[1] := upcase(s[1]);
   insert('-speed', s, 6);
   writeln(s, ' (', length(s), ')');
   writeln(copy(s, 13, 99), ' is at ', pos('pas', s));
   delete(s, 1, 12);
   writeln(s);
   str(3.14159:8:2, t);
   writeln('[', t, ']');
   val('12', n, code);
   writeln(n, ' ', code);
   val('12x', n, code);
   writeln('wrong at ', code);
   s[0] := chr(3);
   writeln(s)
end.
```

```{.output}
Turbo-speed pascal (18)
pascal is at 13
pascal
[    3.14]
12 0
wrong at 3
pas
```

Assigning to `s[i]` does not change the length.  With `{$R+}` an index
beyond the string's declared size is an error; one beyond its length is
not.

## Casts {#casts}

A type's name used like a function sees a value as another type.

**Of a value**, from one ordinal or pointer type to another: the number
is the same if it fits, and its high bits are lost if not.  `char(65)`
is `'A'`, `byte(300)` is 44 and `longint(p)` is a pointer's address.

**Of a variable**, to any type of the same size, and of an ordinal one
also to a smaller type: the same storage read as the other type.  It can be assigned to, and have a field or an
element taken:

```{.pascal .turbo .run}
program casting;
type
   colour = (red, green, blue);
   halves = record low, high: byte end;
var
   w: word;
   c: colour;
begin
   halves(w).low := 1;
   halves(w).high := 2;
   writeln(w);
   c := colour(2);
   writeln(ord(c), ' ', c = blue);
   byte(c) := 1;
   writeln(c = green)
end.
```

```{.output}
513
2 TRUE
TRUE
```

SLOW-32 stores the low byte of a number first, as the PC does.

## Numbers {#tp-numbers}

| Call | Result or effect |
|---|---|
| `inc(v)`, `dec(v)` | the ordinal variable *v* one up, one down |
| `inc(v, n)`, `dec(v, n)` | *n* up, *n* down |
| `int(x)`, `frac(x)` | a real's whole part and its fraction, as reals |
| `pi` | 3.14159..., a real |
| `hi(i)`, `lo(i)` | the high and the low byte of the low 16 bits |
| `swap(i)` | those two bytes exchanged |
| `random` | a real from 0 up to 1, without 1 |
| `random(n)` | a `word` from 0 to *n* - 1 |
| `randomize` | starts `random` from the clock |

`random` is Turbo Pascal 5.5's generator.  It starts from the variable
`randseed`, a `longint` that is 0 at first, and gives the same numbers
from the same seed, the ones that the original gives:

```{.pascal .turbo .run}
program dice;
var
   i: integer;
begin
   randseed := 1;
   for i := 1 to 10 do write(random(6) + 1, ' ');
   writeln;
   writeln(hi($1234), ' ', lo($1234), ' ', swap($1234) = $3412);
   writeln(int(-2.75):5:2, frac(-2.75):6:2, pi:8:5)
end.
```

```{.output}
5 6 5 1 2 6 2 6 3 5 
18 52 TRUE
-2.00 -0.75 3.14159
```

A real goes up to about 1e308, where Turbo Pascal's own stopped at
1.7e38.  So a program that ran into error 205 there may go on here.  In
`{$N+}` the types `single` and `comp` too are doubles, and keep more
digits than they did.

## Storage {#tp-storage}

| Call | Result or effect |
|---|---|
| `sizeof(x)` | the bytes of a variable or a type |
| `@v`, `addr(v)` | a pointer to *v* |
| `getmem(p, n)` | *p* points to *n* new bytes |
| `freemem(p, n)` | gives them back |
| `mark(p)`, `release(p)` | gives back all storage got after the `mark` |
| `memavail`, `maxavail` | the bytes that are free: always 655360 |
| `fillchar(v, n, x)` | *n* bytes from *v* on become *x* |
| `move(v, w, n)` | *n* bytes from *v* on are copied to *w* on |

`@v` goes with every pointer type.  `pointer` is the type of a pointer
to nothing in particular, and needs a cast before `^` can be followed
by a field or an index.  `fillchar` and `move` check nothing: they take
*n* at its word, also past the variable's end.  `move` is right for
storage that overlaps.

```{.pascal .turbo .run}
program blocks;
type
   row = array [1..5] of integer;
var
   a: row;
   p: pointer;
   q: ^integer;
   i: integer;
begin
   for i := 1 to 5 do a[i] := i;
   move(a[1], a[2], 4 * sizeof(integer));
   for i := 1 to 5 do write(a[i], ' ');
   writeln;
   getmem(p, sizeof(row));
   fillchar(p^, sizeof(row), 0);
   row(p^)[3] := 7;
   writeln(row(p^)[2], ' ', row(p^)[3]);
   freemem(p, sizeof(row));
   q := @a[5];
   inc(q^, 100);
   writeln(a[5])
end.
```

```{.output}
1 1 2 3 4 
0 7
104
```

When no storage is left, `new` and `getmem` end the program with error
203, unless `heaperror` points to a function that decides otherwise.

## The program and its surroundings

`paramcount` is the number of words on the command line after the
program, and `paramstr(n)` the *n*th; `paramstr(0)` is the program.

`halt(n)` ends the program with exit status *n*, and `runerror(n)` as
if error *n* had happened.  `exit` in the program's own statements ends
it too.

`exitproc` is a pointer to a procedure called when the program ends,
for whatever reason.  `exitcode` and `erroraddr` tell it why.

## What the PC has {#the-pc}

Some of Turbo Pascal was not the language but the PC.  p7 refuses it by
name, with `the PC's, not supported here`: `mem`, `memw`, `meml`,
`port` and `portw`; `seg`, `ofs`, `ptr`, `cseg`, `dseg`, `sseg` and
`sptr`; `absolute` with an address; `inline` and `interrupt` routines;
`intr`, `msdos`, `getintvec` and `setintvec`; `exec`, `keep` and
`prefixseg`; `test8087`; `{$L}`.  A pointer here is one 32-bit address,
with no segment.
