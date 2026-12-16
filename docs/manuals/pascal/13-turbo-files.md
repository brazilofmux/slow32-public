# Turbo Pascal's files

A Turbo Pascal program names its files itself.  `assign` ties a file
variable to a name, `reset`, `rewrite` or `append` opens the file, and
`close` closes it.  Chapter 9 has `write` and `read` with their field
widths, which are the same here; what is written for a real without a
width is in section 6.8.

There are three kinds of files: `text`, files of one type such as `file
of integer`, and untyped ones, `file` alone.

## Opening and closing {#tp-open}

| Call | What it does |
|---|---|
| `assign(f, name)` | gives *f* the name; *f* is not open |
| `reset(f)` | opens a file that exists, at its beginning |
| `rewrite(f)` | makes the file, or empties it, and opens it |
| `append(f)` | opens a text file that exists, to write at its end |
| `close(f)` | closes it; what was written is then all in the file |
| `flush(f)` | puts what a text file holds back into the file |
| `erase(f)` | deletes the file, which must not be open |
| `rename(f, name)` | gives the file another name, and *f* too |

The name is a host path.  `\` is read as `/`, so `data\x.dat` works.
Capitals and small letters differ where the host's file system has them
differ.

The empty name is the console: standard output after `rewrite`, standard
input after `reset`.  DOS's device names `CON` and `NUL` are known, and
what is written to `PRN` or `LPT1` goes to a file `PRN`.

Files that are still open when the program ends are closed.

## Text files {#tp-text}

```{.pascal .turbo .run}
program notes;
var
   f: text;
   s: string;
   n: integer;
begin
   assign(f, 'notes.txt');
   rewrite(f);
   writeln(f, 'first');
   close(f);
   append(f);
   writeln(f, 'second');
   close(f);
   reset(f);
   n := 0;
   while not eof(f) do begin
      readln(f, s);
      n := n + 1;
      writeln(n, ' ', s)
   end;
   close(f);
   erase(f)
end.
```

```{.output}
1 first
2 second
```

**Reading a string** takes the characters to the end of the line, or as
many as fit.  It does not go on to the next line: `readln` does.

**Reading a number** passes over blanks, tabs and line ends, and takes
the characters up to the next of these.  All of them must be the number,
as `val` has it (section 11.4), so an integer may be `$1F`.  Otherwise
it is error 106.  At the end of the file the number is 0, and that is
no error.

**Reading a character** at the end of a line gives `chr(13)` and then
`chr(10)`, the two that end a line under DOS.  It does so too when the
file has only `chr(10)`, as files here do.  At the end of the file it
gives `chr(26)`.

A `chr(26)` in the file ends it, whatever follows.

| Function | Result |
|---|---|
| `eof(f)` | whether the file is at its end |
| `eoln(f)` | whether it is at the end of a line, or of the file |
| `seekeof(f)` | `eof`, after passing over blanks, tabs and line ends |
| `seekeoln(f)` | `eoln`, after passing over blanks and tabs |

`seekeof` is the one to use for a list of numbers, where `eof` is not
yet true after the last if a line end follows:

```{.pascal .turbo .run}
program sum;
var
   n, total: integer;
begin
   total := 0;
   while not seekeof do begin
      read(n);
      total := total + n
   end;
   writeln(total)
end.
```

```{.input}
10 20
  30

```

```{.output}
60
```

Without a file, these and `read` are for `input`, and `write` is for
`output`.

`settextbuf(f, buffer)` is taken.

## Typed files {#tp-typed}

A `file of t` is a row of values of the type *t*, numbered from 0.
`reset` and `rewrite` both open it for reading and writing, at the
beginning.

| Call | Result or effect |
|---|---|
| `read(f, v)`, `write(f, v)` | one value at the position, which goes on |
| `seek(f, n)` | the position becomes value *n* |
| `filepos(f)` | the position |
| `filesize(f)` | how many values there are |
| `truncate(f)` | the file ends at the position |
| `eof(f)` | whether the position is at the end or past it |

```{.pascal .turbo .run}
program stock;
type
   item = record
      name: string[8];
      count: integer
   end;
var
   f: file of item;
   x: item;
procedure add(name: string; count: integer);
begin
   x.name := name;
   x.count := count;
   write(f, x)
end;
begin
   assign(f, 'stock.dat');
   rewrite(f);
   add('bolt', 10);
   add('nut', 20);
   seek(f, 1);
   read(f, x);
   x.count := x.count - 5;
   seek(f, 1);
   write(f, x);
   seek(f, 0);
   while not eof(f) do begin
      read(f, x);
      writeln(x.name, x.count:4)
   end;
   close(f);
   erase(f)
end.
```

```{.output}
bolt  10
nut  15
```

`write` takes only variables of the type, not expressions.  To write at
the end, `seek(f, filesize(f))` first.  A `seek` past the end is no
error, but reading there is.

`filemode := 0` before `reset` opens a typed or untyped file to read
only, which a file without write permission needs.

The bytes are the ones that Turbo Pascal 5.5 writes, so files can be
exchanged with it, but for reals, which have 8 bytes here and 6 there,
and for pointers.

The file buffer of ISO Pascal, `f^`, is not in Turbo Pascal, and neither
are `get` and `put`.

## Untyped files {#tp-untyped}

A `file` is read and written in blocks of bytes, whatever it holds.
`reset(f, n)` and `rewrite(f, n)` say how many bytes a block has; it is
128 if they do not.  `seek` and the functions of typed files count
blocks.

`blockread(f, v, n, got)` reads up to *n* blocks into the storage at
*v*, and *got* becomes how many there were.  `blockwrite` is alike.
Without *got*, fewer than *n* is an error.

```{.pascal .turbo .run}
program copying;
var
   a, b: file;
   t: text;
   buf: array [1..512] of byte;
   got: word;
begin
   assign(t, 'a.txt');
   rewrite(t);
   writeln(t, 'to be copied');
   close(t);
   assign(a, 'a.txt');
   reset(a, 1);
   assign(b, 'b.txt');
   rewrite(b, 1);
   repeat
      blockread(a, buf, sizeof(buf), got);
      blockwrite(b, buf, got)
   until got = 0;
   writeln(filesize(b));
   close(a);
   close(b);
   erase(a);
   erase(b)
end.
```

```{.output}
13
```

Like `move`, they do not check that *v* is large enough.

## Errors {#io-errors}

An error in input or output ends the program with a message and the
error's number as its status.  After `{$I-}` it does not.  The program
then asks `ioresult`, which is 0 if all went well, and the error's
number otherwise:

```{.pascal .turbo .run}
program careful;
var
   f: text;
begin
   assign(f, 'nosuch.txt');
   {$I-}
   reset(f);
   {$I+}
   if ioresult <> 0 then
      writeln('cannot open it')
   else
      close(f)
end.
```

```{.output}
cannot open it
```

`ioresult` also clears the error, so a second call gives 0.  Until it is
called, every further operation on any file does nothing.  That includes
`writeln` to the screen.

| Number | Error |
|---|---|
| 1 | `seek` to a negative position |
| 2 | there is no such file |
| 3 | there is no such directory |
| 5 | refused by the host; a directory; a file opened to read only; `rename` to a name that is taken |
| 100 | reading past the end of a typed or untyped file |
| 101 | not all could be written |
| 102 | no name was assigned |
| 103 | the file is not open |
| 104 | the text file is not open for reading |
| 105 | the text file is not open for writing |
| 106 | not a number |

## Directories {#directories}

`mkdir(s)` makes a directory, `rmdir(s)` removes an empty one, and
`chdir(s)` changes to one.  `getdir(0, s)` gives *s* the current
directory, a host path with `/`.  It has no drive letter, and the
drive's number is not looked at.

The unit Dos has more: searching directories, a file's date and
attributes (chapter 14).
