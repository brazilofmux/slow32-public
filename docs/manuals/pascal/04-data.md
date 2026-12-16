# Types

This chapter is ISO 6.4: the types, the values they have, and the
storage they take.  Storage matters to a program where it meets
something outside Pascal, such as a file of records that another
program reads.  Section 4.9 has Turbo Pascal's types.

## Ordinal types {#ordinal}

`integer`
:   The whole numbers from -2147483648 to 2147483647.  `maxint` is
    2147483647.  The standard promises only `-maxint..maxint`.

`Boolean`
:   `false` and `true`, with the ordinal numbers 0 and 1, so
    `false < true`.

`char`
:   256 characters, `chr(0)` to `chr(255)`, ASCII's first (section
    1.2, E.5).

Enumerated types
:   `(red, green, blue)`: the values in the order written, numbered
    from 0.  There is no input or output of them.

Subranges
:   `1..10`, `'a'..'z'`, `red..green`: part of another ordinal type,
    the *host* type.  Both bounds are constants, and the lower cannot
    be the greater.

A value outside a subrange is an error when it is assigned, and
caught; so is `succ` of a type's last value or `pred` of its first:

```{.pascal .run status="2" stderr="line 10: value out of range"}
program days(output);
type
   day = (mon, tue, wed, thu, fri, sat, sun);
var
   d: day;
begin
   for d := mon to fri do write(ord(d):2);
   writeln;
   d := sun;
   d := succ(d);
   writeln(ord(d))
end.
```

```{.output}
 0 1 2 3 4
```

Arithmetic on a subrange is arithmetic on integers: only the result's
assignment is checked.

## The type real

A `real` is an IEEE double (section 1.2, E.3).  It is not an ordinal
type: it cannot index an array or be a `case`'s selector.  An integer
may stand where a real is wanted.  The other way needs `trunc` or
`round`.

## Arrays {#arrays}

An array's index may be of any ordinal type with a range that can be
stored, and its elements of any type.  `array [1..3, char] of T` is
short for `array [1..3] of array [char] of T`, and the elements may be
written `a[2, 'x']` or `a[2]['x']` with either.  They are stored by
rows: the last index varies fastest.

```{.pascal .run}
program tally(output);
var
   count: array [Boolean, 0..2] of integer;
   n: integer;
   b: Boolean;
begin
   for b := false to true do
      for n := 0 to 2 do count[b, n] := 0;
   for n := 1 to 20 do
      count[odd(n), n mod 3] := count[odd(n), n mod 3] + 1;
   for n := 0 to 2 do write(count[true][n]:3);
   writeln
end.
```

```{.output}
  3  4  3
```

An array may take up to 16 MB.  One array may be assigned to another if
they are of the same type, and two types written out alike are not the
same (section 4.8).

A **string type** is a `packed array [1..n] of char` with *n* at least
2 (ISO 6.4.3.2).  It alone among arrays has constants, can be compared
and can be written.  Both sides of an assignment or a comparison must
have the same length:

```{.pascal .run}
program strings(output);
type
   name = packed array [1..6] of char;
var
   a, b: name;
begin
   a := 'Pascal';
   b := a;
   b[1] := 'R';
   writeln(a, ' ', b, ' ', a < b);
   writeln(a:10, a:3)
end.
```

```{.output}
Pascal Rascal  True
    PascalPas
```

```{.pascal .refuse expect="types do not match"}
program short(output);
var
   a: packed array [1..6] of char;
begin
   a := 'Ada'
end.
```

## Records {#records}

A record has fields, each of any type, and may end in a variant part.
The variants share storage, and the tag, if it has a name, is a field
that says which is meant.

```{.pascal .run}
program shapes(output);
type
   kind = (circle, box);
   shape = record
              name: char;
              case k: kind of
                 circle: (radius: real);
                 box: (width, height: real)
           end;
var
   s: array [1..2] of shape;
   i: integer;
begin
   with s[1] do begin
      name := 'c';
      k := circle;
      radius := 2
   end;
   with s[2] do begin
      name := 'b';
      k := box;
      width := 3;
      height := 1.5
   end;
   for i := 1 to 2 do
      with s[i] do begin
         write(name, ' ');
         case k of
            circle: writeln(3.14159 * sqr(radius):6:2);
            box: writeln(width * height:6:2)
         end
      end
end.
```

```{.output}
c  12.57
b   4.50
```

The standard wants every value of the tag's type to have a variant,
once, if only an empty one, `box: ()`.  p7 refuses a record in which
one is missing or repeated (*the tag constants must cover the tag
type, once each*).  So a tag of type `integer` is not possible, and a
subrange is needed, declared with a name of its own: `case 1..3 of` is
not taken either.

p7 does not check that a field belongs to the active variant (section
1.4).

Records are assigned whole, and cannot be compared.

## Sets {#sets}

A set is of an ordinal type whose values have ordinal numbers from 0
to 255: `set of char`, `set of 1..100`, `set of` an enumeration.  One
of `integer`, or of a subrange that goes further, is refused:

```{.pascal .refuse expect="set elements must lie in 0..255"}
program bigset(output);
var
   s: set of 0..1000;
begin
   s := []
end.
```

A constructor's members need not be in order, and a range with its
bounds the wrong way about, `[5..3]`, is empty.  Assigning a set a
member its type does not have is an error, and caught.  `x in s` is
false, and no error, for an *x* that no member could be.

```{.pascal .run}
program sets(output);
var
   vowels, seen: set of char;
   c: char;
begin
   vowels := ['a', 'e', 'i', 'o', 'u'];
   seen := ['a'..'f'];
   for c := 'a' to 'z' do
      if c in seen * vowels then write(c);
   writeln;
   writeln(['a'] <= vowels, seen = vowels, 300 in [1..5])
end.
```

```{.output}
ae
 TrueFalseFalse
```

Chapter 6 has the operators.  There is no `<` or `>` between sets.

## Pointers {#pointers}

A pointer is `nil` or identifies a variable made by `new`.  Its type
names the type it points to, `^node`, which may be declared later in
the same type part, as a list needs:

```{.pascal .run}
program list(output);
type
   link = ^node;
   node = record
             value: integer;
             next: link
          end;
var
   head, p: link;
   i: integer;
begin
   head := nil;
   for i := 1 to 5 do begin
      new(p);
      p^.value := i * i;
      p^.next := head;
      head := p
   end;
   while head <> nil do begin
      p := head;
      write(p^.value:3);
      head := p^.next;
      dispose(p)
   end;
   writeln
end.
```

```{.output}
 25 16  9  4  1
```

Two pointers of one type can be compared with `=` and `<>`, and nothing
else can be done with them.  The variable that `new` makes has no value
yet.  `new(p, t1, ...)` and `dispose(p, t1, ...)` with the tags of
variants are taken, and always make and free the room of the largest
variant.

Using `p^` when `p` is `nil` is caught; using it after `dispose(p)` is
not (section 1.4).

## Files

`file of T` is a sequence of values of type *T*, which may be any type
with no file in it, and `text` is a file of characters in lines.
Chapter 9 is about them.

A file may be an element of an array, a field of a record or a
variable made by `new`.  Files cannot be assigned.  A file belongs to
its variable: when a routine ends, or is left by a `goto`, its files
are closed, and `dispose` closes those in what it frees.

```{.pascal .run}
program scratch(output);
var
   pile: array [1..2] of text;
   i, n: integer;
begin
   for i := 1 to 2 do rewrite(pile[i]);
   for n := 1 to 9 do writeln(pile[n mod 2 + 1], n);
   for i := 1 to 2 do begin
      reset(pile[i]);
      while not eof(pile[i]) do begin
         readln(pile[i], n);
         write(n:2)
      end;
      writeln
   end
end.
```

```{.output}
 2 4 6 8
 1 3 5 7 9
```

## The same type {#same}

Two variables are of the same type if they were declared together, or
with the same type name, or with names declared equal, `type u = t`
(ISO 6.4.1).  Two types that only look alike are different:

```{.pascal .refuse expect="types do not match"}
program alike(output);
var
   a: array [1..3] of integer;
   b: array [1..3] of integer;
begin
   a := b
end.
```

That is required of a `var` parameter and its argument, and of arrays,
records and pointers in an assignment.  Ordinal types only have to be
*compatible* (ISO 6.4.5): the same, or subranges of one type.  So do
sets, by their members' types, and string types by their length.

## Storage {#storage}

| Type | Bytes |
|---|---|
| `integer`, `char`, `Boolean`, an enumeration, a subrange | 4 |
| `real` | 8 |
| a pointer | 4 |
| a set | 32 |
| an array | the sum of its elements |
| a packed array of bytes | one for each element |
| a record | the sum of its fields, with the largest variant |
| a file | 32 and an element |

Every variable, field and element begins at a multiple of 4 bytes, and
takes a multiple of 4.

`packed` changes one thing: the elements of an array, when they are
`char`, `Boolean`, an enumeration of up to 256 values or a subrange
within `0..255`, take a byte each.  Other packed arrays, and packed
records, are stored as if not packed.  `packed` is still part of the
type, and the rules about it hold.  An element of a packed array or a
field of a packed record cannot be a `var` parameter's argument, and
`pack` and `unpack` go between the two kinds of array.

A word is stored with its lowest byte first, a set as 32 bytes with
member *n* in bit *n* `mod` 8 of byte *n* `div` 8.

## Turbo Pascal's types {#turbo-types}

Under `--tp` the types and their sizes are Turbo Pascal 5.5's:

| Type | Bytes | Values |
|---|---|---|
| `shortint` | 1 | -128 to 127 |
| `byte` | 1 | 0 to 255 |
| `integer` | 2 | -32768 to 32767 |
| `word` | 2 | 0 to 65535 |
| `longint` | 4 | -2147483648 to 2147483647 |
| `char`, `boolean` | 1 | |
| an enumeration | 1 | 2 bytes past 256 values |
| a subrange | 1, 2 or 4 | the smallest integer type that holds it |
| `string[n]` | *n* + 1 | up to *n* characters, *n* to 255 |
| `string` | 256 | `string[255]` |
| a pointer, a procedural type | 4 | |
| `real`, `single`, `double`, `extended`, `comp` | 8 | an IEEE double |
| a set | 32 | |

Nothing is aligned, and fields and elements follow each other at once.
`packed` is taken and changes nothing.

The last two lines are not Turbo Pascal's.  There, the five real types
had 6, 4, 8, 10 and 8 bytes, and a set only the bytes that its type's
range touches.  Files differ too.  `sizeof` sees the difference, and so
do untyped files and `move`.

```{.pascal .turbo .run}
program sizes;
type
   rec = record c: char; i: integer; b: boolean; l: longint end;
var
   s: string[10];
   r: -5..5;
   w: 0..40000;
begin
   writeln(sizeof(rec), ' ', sizeof(s), ' ', sizeof(r), ' ', sizeof(w))
end.
```

```{.output}
8 11 1 2
```

A value stored in a smaller integer type loses its high bits without a
word, unless `{$R+}` asks for the check:

```{.pascal .turbo .run}
program wrap;
var
   b: byte;
   i: integer;
begin
   i := 300;
   b := i;
   writeln(b);
   i := 200;
   writeln(i * i)
end.
```

```{.output}
44
-25536
```

Turbo Pascal's rules are also looser in these places:

- a variant part's labels need not cover the tag's type, and the tag
  may be an `integer`;
- a string variable takes any string, cut to its length, and any
  `array of char` of characters;
- `pointer` is a type that goes with every pointer;
- a constant `succ` or `pred` may leave its type;
- an element of a packed array, a field of a packed record or a tag may
  be a `var` parameter's argument.

The types that ISO Pascal has no likeness of have chapters of their
own: strings and typed constants are in chapter 11, and objects and
procedural types in chapter 12.
