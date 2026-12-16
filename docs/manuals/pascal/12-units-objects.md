# Units and objects

A Turbo Pascal program can be built from units, each compiled on its
own, and from objects, which are records with routines of their own.
Both need `--tp`.

## Units {#units}

A unit is a source file of its own.  Its **interface** says what others
can use: constants, types, variables, and the headings of routines.  Its
**implementation** has the routines' bodies, and declarations that are
the unit's own business.

```{.file name="counter.pas"}
unit counter;
interface
var
   step: integer;
procedure count;
function total: integer;

implementation
var
   n: integer;

procedure count;
begin
   n := n + step
end;

function total;
begin
   total := n
end;

begin
   n := 0;
   step := 1
end.
```

```{.pascal .turbo .run}
program usesit;
uses counter;
begin
   count;
   step := 10;
   count;
   writeln(total)
end.
```

```{.output}
11
```

`uses` comes right after the program's heading, after `interface`, or
after `implementation`.  `n` is not in the interface, so the program
cannot name it.  A routine's heading in the implementation may leave out
the parameters and the result, or repeat them exactly.

The statements between the last `begin` and `end.` start the unit up.
Each unit's run once, before the program's own, and after those of the
units it uses.  A unit that has none ends with `end.` alone.

A unit takes its switches from its own source.  `{$R+}` and
`{$DEFINE}` in a program have no effect on the units it uses.

### Finding and compiling them {#finding-units}

Nothing has to be said to the command: `s32p7 --tp prog.pas` compiles
the units that the program uses, and those that they use, and links
them.  The unit `counter` is the file `counter.pas`, in any case of
letters, and section 2.3 says where it is looked for.  Units are
compiled from source each time, and there are no `.TPU` files.

`s32p7 --tp -c counter.pas` compiles one unit alone, to see whether it
is correct.

### Names {#unit-names}

A name is looked for in the program or unit itself first; then in the
units that its `uses` names, from the last to the first; then among the
standard names.  Units that are used only by those units do not count.

`counter.total` is the name `total` of the unit `counter`, whatever else
is called `total`.  `system.` goes before a standard name in the same
way, as in `system.upcase(c)`.

```{.file name="one.pas"}
unit one;
interface
const
   v = 1;
implementation
end.
```

```{.file name="two.pas"}
unit two;
interface
const
   v = 2;
implementation
end.
```

```{.pascal .turbo .run}
program which;
uses one, two;
begin
   writeln(v, ' ', one.v)
end.
```

```{.output}
2 1
```

### Units that use each other {#circular-units}

Two units cannot use each other.  Turbo Pascal allows it when at least
one of the two `uses` is in an implementation.  p7 does not, and refuses
them with `units use each other`.  What both need has to go into a third
unit.

## Objects {#objects}

An object type has fields, as a record has, and then **methods**, which
are routines that work on them.  The type has the methods' headings.
Their bodies come later, under the name `type.method`:

```{.pascal .turbo .run}
program account;
type
   purse = object
      cents: longint;
      procedure clear;
      procedure add(n: longint);
      function worth: longint;
   end;
var
   p: purse;

procedure purse.clear;
begin
   cents := 0
end;

procedure purse.add(n: longint);
begin
   cents := cents + n
end;

function purse.worth: longint;
begin
   worth := cents
end;

begin
   p.clear;
   p.add(250);
   with p do add(99);
   writeln(p.worth)
end.
```

```{.output}
349
```

In a method the object's fields and methods are named without the
object, as in a `with`.  The object itself is `self`: `self.cents` is
the field even where a parameter is called `cents` too.  (Turbo Pascal
refuses a parameter or a variable of a method that has a field's name;
p7 lets it hide the field.)

Object types are declared at the outermost level of a program or unit,
in a type part, with a name.  In a unit the type goes into the
interface, and the methods' bodies into the implementation.

`private` before fields and methods hides them from the programs and
units that use this one, and `public` ends that.  These are Borland
Pascal 7's.

## Inheritance {#inheritance}

`object(ancestor)` has all that its ancestor has, and more.  It may
declare a method of the ancestor's again, with a body of its own; the
old one is then `ancestor.method`, or `inherited method` in Borland
Pascal 7's words.  A field cannot be declared again.

A **descendant**, at any remove, goes where its ancestor is wanted:

- A variable of the ancestor's type can be assigned one.  It takes the
  fields that it has, and stays an ancestor.
- A pointer to the ancestor can point to one.
- A `var` parameter of the ancestor's type can be one.
- A value parameter can be given one, and is an ancestor, made from its
  fields.

It does not go the other way.

## Virtual methods {#virtual}

Which `area` is called in a method of the ancestor, or through a pointer
to it?  For an ordinary method the declared type decides, when the
program is compiled.  For a **virtual** one, the object itself decides,
when the program runs:

```{.pascal .turbo .run}
program shapes;
type
   pshape = ^tshape;
   tshape = object
      name: string[10];
      constructor init(n: string);
      destructor done; virtual;
      function area: real; virtual;
      procedure show;
   end;
   psquare = ^tsquare;
   tsquare = object(tshape)
      side: real;
      constructor init(s: real);
      function area: real; virtual;
   end;
var
   list: array [1..2] of pshape;
   i: integer;

constructor tshape.init(n: string);
begin
   name := n
end;

destructor tshape.done;
begin
   writeln(name, ' is gone')
end;

function tshape.area: real;
begin
   area := 0
end;

procedure tshape.show;
begin
   writeln(name, ' ', area:4:2)
end;

constructor tsquare.init(s: real);
begin
   tshape.init('square');
   side := s
end;

function tsquare.area: real;
begin
   area := side * side
end;

begin
   new(list[1], init('point'));
   list[2] := new(psquare, init(3));
   for i := 1 to 2 do list[i]^.show;
   for i := 1 to 2 do dispose(list[i], done)
end.
```

```{.output}
point 0.00
square 9.00
point is gone
square is gone
```

`show` is written once, and calls the `area` of the object it is given.

A virtual method that is declared again must be `virtual` again, with
the same heading; only the parameters' names may differ.

### Constructors {#constructors}

An object with virtual methods has a hidden field that says which
methods are its own, and a call of a **constructor** sets it.  So each
such object needs its constructor called before any virtual method is.
A constructor is a method otherwise.  It cannot be virtual.

If none was called, a virtual call goes astray.  `{$R+}` has each one
checked, with error 210:

```{.pascal .turbo .run status="210"}
{$R+}
program forgot;
type
   thing = object
      constructor init;
      procedure show; virtual;
   end;
var
   t: thing;
constructor thing.init;
begin
end;
procedure thing.show;
begin
   writeln('shown')
end;
begin
   t.show
end.
```

```{.output}
Runtime error 210 at line 18.
```

Assigning one object to another does not change which methods are its
own.

### On the heap {#object-heap}

`new(p, init(...))` gets storage, calls the constructor, and then
assigns `p`.  The arguments therefore see `p` as it was, so
`new(head, init(x, head))` puts a node at the head of a list.  As a
function, `new(pointertype, init(...))` gives the pointer.

`dispose(p, done)` calls the **destructor** `done` and then gives back
the storage.  With a virtual destructor, it is the right one for the
object, and the right amount of storage.

A constructor that cannot do its work calls `fail`.  The storage is
given back and the pointer is `nil`.  For an object that is a variable,
the constructor's call is a `boolean` function, and gives `false`:

```{.pascal .turbo .run}
program failing;
type
   pbuf = ^buf;
   buf = object
      size: integer;
      constructor init(n: integer);
   end;
var
   p: pbuf;
   b: buf;
constructor buf.init(n: integer);
begin
   if n <= 0 then fail;
   size := n
end;
begin
   new(p, init(-1));
   writeln(p = nil);
   writeln(b.init(80), ' ', b.init(0))
end.
```

```{.output}
TRUE
TRUE FALSE
```

### Looking at types {#typeof}

`typeof(x)`, of an object type or of an object, is a pointer that is the
same for all objects of one type.  `typeof(p^) = typeof(tsquare)` asks
what `p` points to.  The type must have a constructor or a virtual
method.

`sizeof(x)` of an object is the size of its declared type.  The hidden
field is 4 bytes, where Turbo Pascal's is 2.
