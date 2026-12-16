# The standard units

Five units come with p7, and a `uses` is all that they need.  Crt, Dos
and Printer are Turbo Pascal 5.5's.  Strings is Borland Pascal 7's, and
Objects Turbo Pascal 6's.  Their names and parameters are the original
ones, so Borland's manuals serve for them too; this chapter is the
summary, and says what is different here.

Graph, Overlay, Turbo3 and Graph3 are the PC's, and refused by name.

The last section is about `asm`, for what Pascal cannot say.

## Crt {#crt}

Crt is for programs that use the whole screen of a terminal.  The screen
is 80 columns by 25 rows, whatever size the terminal is.  Columns and
rows count from 1, and in a window from its upper left corner.

| Call | What it does |
|---|---|
| `clrscr` | clears the window; the cursor goes to its corner |
| `clreol` | clears from the cursor to the end of the line |
| `gotoxy(x, y)` | moves the cursor to column *x*, row *y* |
| `wherex`, `wherey` | where the cursor is |
| `insline`, `delline` | puts in an empty line, takes the line out |
| `window(x1, y1, x2, y2)` | has all of this, and `write`, stay in a part of the screen |
| `textcolor(c)` | the colour of the characters written from now on |
| `textbackground(c)` | the colour behind them, 0 to 7 |
| `highvideo`, `lowvideo`, `normvideo` | brighter, darker, as at first |
| `delay(ms)` | waits so many thousandths of a second |
| `readkey` | waits for a key, and is its character; nothing is shown |
| `keypressed` | whether a key waits to be read |
| `assigncrt(f)` | ties a text file to the screen |
| `textmode(m)` | clears the screen, and the window is all of it |

The colours are `black`, `blue`, `green`, `cyan`, `red`, `magenta`,
`brown`, `lightgray`, and then `darkgray`, `lightblue`, `lightgreen`,
`lightcyan`, `lightred`, `lightmagenta`, `yellow` and `white`.  `+
blink` makes a character blink.  The two colours together are the
variable `textattr`.

A key that has no character gives two: `chr(0)`, and then a code.

| Key | Code | Key | Code |
|---|---|---|---|
| up, down | 72, 80 | Home, End | 71, 79 |
| left, right | 75, 77 | Page Up, Page Down | 73, 81 |
| F1 to F10 | 59 to 68 | Insert, Delete | 82, 83 |

```{.pascal .turbo .compile}
program arrows;
uses crt;
var
   x, y: integer;
   c: char;
begin
   clrscr;
   textcolor(yellow);
   x := 40;
   y := 12;
   repeat
      gotoxy(x, y);
      write('*');
      c := readkey;
      if c = #0 then
         case readkey of
            #72: if y > 1 then y := y - 1;
            #80: if y < 24 then y := y + 1;
            #75: if x > 1 then x := x - 1;
            #77: if x < 80 then x := x + 1
         end
   until c = 'q';
   normvideo;
   clrscr
end.
```

What is different here:

- `sound` and `nosound` make no sound.
- The PC has a picture for each character below 32.  Here they leave a
  blank, but for the bell, the backspace, the line feed and the carriage
  return, which act.  Characters above 127 are sent to the terminal as
  they are, and what it shows for them is its own matter; the PC's lines
  and boxes do not come out on most.
- `textmode` takes any mode, and the screen stays as it is.
- `directvideo`, `checksnow`, `checkbreak` and `checkeof` can be set and
  do nothing.
- The program's output holds the terminal's control sequences (ANSI's),
  also when it goes to a file.

## Dos {#dos}

Dos has the date, files' names and attributes, and the environment.
Routines that can fail set the variable `doserror`: 0 for no error, 2
for no such file, 3 for no such directory, 5 for refused, 18 for no more
files.

### Date and time {#dos-time}

| Call | What it does |
|---|---|
| `getdate(y, m, d, w)` | today, *w* being 0 for Sunday |
| `gettime(h, m, s, c)` | the time, *c* the hundredths |
| `packtime(t, p)` | a `datetime` record into a `longint` |
| `unpacktime(p, t)` | and back |
| `getftime(f, p)` | when the file was changed, packed |

`setdate`, `settime` and `setftime` are refused, with error 5.

### Files {#dos-files}

| Call | What it does |
|---|---|
| `findfirst(pattern, attr, s)` | the first file that fits |
| `findnext(s)` | the next one |
| `fsplit(path, d, n, e)` | a path's directory, name and extension |
| `fsearch(name, dirs)` | a file looked for in `dirs`, separated by `;` |
| `fexpand(name)` | the name with its whole path |
| `getfattr(f, a)`, `setfattr(f, a)` | a file's attributes |
| `diskfree(0)`, `disksize(0)` | `maxlongint`: how much is not known |

```{.pascal .turbo .run}
program listing;
uses dos;
var
   s: searchrec;
   f: text;
   d: dirstr;
   n: namestr;
   e: extstr;
begin
   assign(f, 'one.dat');
   rewrite(f);
   writeln(f, 'hello');
   close(f);
   assign(f, 'two.dat');
   rewrite(f);
   close(f);
   findfirst('*.dat', anyfile, s);
   while doserror = 0 do begin
      writeln(s.name, s.size:4);
      findnext(s)
   end;
   fsplit('data/parts.txt', d, n, e);
   writeln(d, ' ', n, ' ', e);
   erase(f);
   assign(f, 'one.dat');
   erase(f)
end.
```

```{.output}
one.dat   6
two.dat   0
data/ parts .txt
```

Files come in the order of their names.  In a pattern `*` and `?` mean
what they did under DOS.  The types have DOS's lengths, 12 characters
for a whole name in `searchrec`, and 8 and 4 for the two parts in
`namestr` and `extstr`, so longer names are cut.

Of the attributes, `directory` and `readonly` are true of the host's
file, a name that begins with a dot is `hidden`, and all files are
`archive`.  Only `readonly` can be set.

`filerec` and `textrec` are the records inside a file variable, and have
the original's layout.  A program can make a text file of its own with
them, by putting its routines into `openfunc`, `inoutfunc`, `flushfunc`
and `closefunc`.

### The environment {#dos-env}

`getenv(name)` is the value of an environment variable, and `''` if
there is none.  `envcount` is how many there are, and `envstr(i)` the
*i*th, as `name=value`.  `dosversion` is 5.0.

`getcbreak`, `setcbreak`, `getverify` and `setverify` keep what they are
given, and that is all.  `exec`, `swapvectors`, `keep`, `intr`, `msdos`,
`getintvec`, `setintvec` and `registers` are the PC's, and refused by
name.

## Printer {#printer}

`lst` is a text file that stands for the printer, as in
`writeln(lst, 'Total ', t)`.  What is written to it goes into a file
`PRN` in the current directory.

## Strings {#strings-unit}

The unit is for strings that end with `chr(0)`, of any length, as C has
them.  Such a string is used through a `pchar`, a pointer to its first
character, or kept in an array of `char` whose index begins at 0.

With a `pchar` p, `p[i]` is the *i*th character from it, counted from
0; `p + n` and `p - n` are other places in the string; `p - q` is the
distance of two.  A string in apostrophes and a zero-based array can be
given where a `pchar` is wanted, and `write` writes one.

| Function | Result |
|---|---|
| `strlen(s)` | the length, without the end |
| `strcopy(d, s)`, `strcat(d, s)` | *d*, with *s* copied to it or after it |
| `strlcopy(d, s, n)`, `strlcat(d, s, n)` | the same, *d* having *n* characters at most |
| `strecopy(d, s)` | as `strcopy`, but the end of *d* |
| `strmove(d, s, n)` | *d*, with *n* characters copied |
| `strcomp(s, t)` | below 0, 0 or above 0, as *s* is less, equal or more |
| `stricomp(s, t)` | the same, capitals and small letters being alike |
| `strlcomp(s, t, n)`, `strlicomp(s, t, n)` | the same, of *n* characters at most |
| `strpos(s, t)` | where *t* is in *s*, or `nil` |
| `strscan(s, c)`, `strrscan(s, c)` | where the character *c* is first, last |
| `strend(s)` | the end |
| `strupper(s)`, `strlower(s)` | *s*, its letters changed |
| `strpas(s)` | a Turbo `string` |
| `strpcopy(d, s)` | *d*, with the Turbo `string` *s* copied to it |
| `strnew(s)` | a copy on the heap |

`strdispose(s)` gives back what `strnew` got.  The functions that write
to *d* do not know how large it is.

```{.pascal .turbo .run}
program zero;
uses strings;
const
   greeting: pchar = 'hello';
var
   a: array [0..40] of char;
   p: pchar;
begin
   strcopy(a, greeting);
   strcat(a, ', world');
   p := strscan(a, ',');
   writeln(a, strlen(a):4, p - a:4);
   strupper(a);
   writeln(p + 2)
end.
```

```{.output}
hello, world  12   5
WORLD
```

## Objects {#objects-unit}

The unit has object types to build on: collections, which are arrays of
pointers that grow, and streams, which are files that objects are
written to.

| Type | What it is |
|---|---|
| `tobject` | the ancestor of the others; `init` makes every field 0 |
| `tcollection` | pointers in the order they came |
| `tsortedcollection` | pointers in the order that `compare` says |
| `tstringcollection` | strings in alphabetical order |
| `tstrcollection` | the same for `pchar` |
| `tdosstream`, `tbufstream` | a stream that is a file |
| `tpoint`, `trect` | a point and a rectangle |

### Collections {#collections}

```{.pascal .turbo .run}
program names;
uses objects;
var
   c: pcollection;
procedure show;
   procedure one(p: pstring); far;
   begin
      write(p^, ' ')
   end;
begin
   c^.foreach(@one);
   writeln(c^.count)
end;
begin
   c := new(pstringcollection, init(10, 10));
   c^.insert(newstr('pear'));
   c^.insert(newstr('apple'));
   c^.insert(newstr('fig'));
   c^.insert(newstr('apple'));
   show;
   c^.atfree(0);
   show;
   dispose(c, done)
end.
```

```{.output}
apple fig pear 3
fig pear 2
```

`init(limit, delta)` says how many there is room for at first, and how
many more each time that is full.  `count` is how many there are, and
`at(i)` is the *i*th, counted from 0.

`insert(p)` adds one, and `indexof(p)` finds it.  `delete(p)` and
`atdelete(i)` take one out, and `free(p)` and `atfree(i)` also dispose
of it.  `done` disposes of them all.

`foreach(@q)` calls the procedure *q* for each, with the pointer as its
parameter.  `firstthat(@f)` and `lastthat(@f)` give the first or last
for which the function *f* is true, or `nil`.  These routines are
declared inside the routine that makes the call, as `one` is above; that
is how Turbo Pascal has it.

A collection disposes of its items as objects, descendants of `tobject`.
One of anything else needs a `freeitem` of its own.  A sorted collection
needs its own `compare(key1, key2)`, which gives -1, 0 or 1.  It drops
an item that is there already, unless `duplicates` is true.

`newstr(s)` is a copy of a string on the heap, and `disposestr(p)` gives
it back.

### Streams {#streams}

`init(name, mode)` opens the file, where *mode* is `stcreate`,
`stopenread`, `stopenwrite` or `stopen`.  `tbufstream` has the size of a
buffer as a third parameter.  `read(v, n)` and `write(v, n)` move *n*
bytes, `seek(p)`, `getpos` and `getsize` count bytes, and `done` closes
the file.  After an error `status` is not `stok`, and nothing more is
done until `reset`.

`put(p)` writes an object, and `get` reads it, whatever its type.  Each
type must first be registered, by a record with a number of the
program's choosing, its table, and its methods `load` and `store`:

```{.pascal .turbo .run}
program saving;
uses objects;
type
   pitem = ^titem;
   titem = object(tobject)
      n: integer;
      constructor init(i: integer);
      constructor load(var s: tstream);
      procedure store(var s: tstream);
   end;
const
   ritem: tstreamrec = (
      objtype: 1000;
      vmtlink: ofs(typeof(titem)^);
      load: @titem.load;
      store: @titem.store);
var
   s: tbufstream;
   p: pitem;
constructor titem.init(i: integer);
begin
   tobject.init;
   n := i
end;
constructor titem.load(var s: tstream);
begin
   tobject.init;
   s.read(n, sizeof(n))
end;
procedure titem.store(var s: tstream);
begin
   s.write(n, sizeof(n))
end;
begin
   registertype(ritem);
   s.init('items.dat', stcreate, 512);
   s.put(new(pitem, init(42)));
   s.done;
   s.init('items.dat', stopenread, 512);
   p := pitem(s.get);
   writeln(p^.n, ' ', s.status = stok);
   s.done
end.
```

```{.output}
42 TRUE
```

## Assembly {#asm}

`asm ... end` is a statement that holds SLOW-32 assembly, as `slow32asm`
takes it.  The 8086 assembly of the original is refused, if only by the
assembler.  A source for both can ask `{$IFDEF CPUSLOW32}`.

A routine whose heading is followed by `assembler;` has an `asm` block
for a body.

```{.pascal .turbo .run}
program lowlevel;
var
   i: longint;
function larger(a, b: longint): longint; assembler;
asm
   ldw r1, a
   ldw r2, b
   bge r1, r2, @done
   add r1, r2, r0
@done:
end;
begin
   writeln(larger(3, 9));
   i := 5;
   asm
      lui r1, %hi(i)
      ldw r2, r1+%lo(i)
      addi r2, r2, 10
      stw r1+%lo(i), r2
   end;
   writeln(i)
end.
```

```{.output}
9
15
```

In a block, these words of Pascal's have a meaning:

- A parameter or variable of the routine is its place in the frame, as
  in `ldw r1, a`.  For a `var` parameter that place holds the address.
- A variable of the program or unit is its address, for `%hi` and `%lo`.
- `v.field` is that field's place, and `type.field` its offset.
- A constant is its value, a type its size, and a routine its address.
- The name of the function that the block is in is its result's place.
- `@name` is a label of the block's own.

`#` starts a comment that goes to the end of the line, Pascal's comments
are taken as well, and `;` separates instructions on one line.

A block can use the registers `r1` to `r28` and `r31`, and must leave
`r29` and `r30` as they were.  An `assembler` function leaves its result
in `r1`, and a real in `r1` and `r2`.  A routine that a block calls
takes its parameters from `r3` on.

An `integer` is 2 bytes, for `ldh` and `sth`, not 4.  The instructions
are in the SLOW-32 machine manual.
