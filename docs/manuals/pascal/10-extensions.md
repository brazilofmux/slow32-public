# The era's extensions

The Pascals of the mainframes around 1980, Pascal/VS and Stanford
Pascal among them, added a few things to the standard.  p7 takes five
of them, as those compilers wrote them, after this comment:

```
{$E+}
```

It belongs before the first use, as a rule at the head of the source.
`{$E-}` turns the extensions off again.  Without them `otherwise`,
`halt`, `external` and `segment` are names like any other, so no
standard program is changed by there being extensions.  Even under
`{$E+}` a program that declares an `otherwise` or a `halt` of its own
gets its own.

They are extensions of ISO Pascal.  Turbo Pascal has its own ways to do
all this: `else` in a `case`, `halt`, `assign` and units.

## `otherwise`

After the last constants of a `case`, `otherwise` begins the statements
for every other value.  There may be more than one, up to the `end`,
and there is no colon:

```{.pascal .run}
{$E+}
program grade(output);
var
   score: integer;
begin
   for score := 4 to 7 do
      case score of
         5: writeln(score:1, ' pass');
         6, 7: writeln(score:1, ' good');
      otherwise
         write(score:1, ' fail');
         writeln(', try again')
      end
end.
```

```{.output}
4 fail, try again
5 pass
6 good
7 good
```

The semicolon before `otherwise` may be left out.

## `halt`

`halt` ends the program at once, from any routine, with its files
closed.  `halt(n)` ends it with the exit status *n*, of which the host
sees the last eight bits, and `halt` alone with 0:

```{.pascal .run status="4"}
{$E+}
program check(input, output);
var
   n, bad: integer;
begin
   bad := 0;
   while not eof do begin
      readln(n);
      if n < 0 then bad := bad + 1
   end;
   writeln(bad:1, ' negative');
   if bad > 0 then halt(4)
end.
```

```{.input}
12
-3
5
-8
```

```{.output}
2 negative
```

p7 itself uses status 2 for a program stopped by an error (section
2.6), so a program does well to choose others.

## Files by name {#named-files}

`reset(f, name)` and `rewrite(f, name)` open the host file of that name:

```{.pascal .run}
{$E+}
program notes(output);
type
   filename = packed array [1..12] of char;
var
   f: text;
   c: char;
   n: filename;
begin
   n := 'notes.txt   ';
   rewrite(f, n);
   writeln(f, 'remember the milk');
   reset(f, n);
   while not eoln(f) do begin
      read(f, c);
      write(c)
   end;
   writeln
end.
```

```{.output}
remember the milk
```

The name is a string, a constant or a variable, and blanks at its end
are not part of it.  A constant of one character is a `char` and will
not do.  The name is taken as it is, large and small letters apart, and
from the directory where the program was started, unless it has a path.

The file keeps the name: a later `reset(f)` or `rewrite(f)` opens the
same one.  It remains when the program ends.  *f* can be any file
variable, also one that is a program parameter, and `input` and `output`
too, which are then no longer standard input and output.

`reset` of a file that is not there is an error, and so is one that
cannot be opened.  The program cannot ask first; it ends with `cannot
open the file`.

What is written may be kept back until the file is closed or the program
ends.  To read it through another variable, do a `reset` of the first
one before.

## Segments {#segments}

A segment is a source of its own that has routines and no program.  It
begins with `segment` and a name, has a block's declarations, and ends
with a period where the statements would be:

```{.file name="tally.pas"}
{$E+}
segment tally;
var
   calls: integer;
procedure count(var n: integer);
begin
   n := n + 1;
   calls := calls + 1
end;
function counted: integer;
begin
   counted := calls
end;
.
```

A program, or another segment, declares the routines it uses with their
full headings and the directive `external`:

```{.pascal .run opts="tally.pas"}
{$E+}
program votes(output);
var
   yes, no: integer;
procedure count(var n: integer); external;
function counted: integer; external;
begin
   yes := 0;
   no := 0;
   count(yes);
   count(yes);
   count(no);
   writeln(yes:1, ' to ', no:1, ', ', counted:1, ' in all')
end.
```

```{.output}
2 to 1, 3 in all
```

Its file is named after the executable in the command (section 2.3):
`s32p7 votes.pas votes.s32x tally.pas`.

- The outermost routines of a segment are known outside.  The first 31
  characters of their names count, and two that agree in those are
  refused.
- Its constants, types and variables are its own.  What the program and
  the segment share goes through parameters.  Types are written in both.
- Its variables are zeros when the program starts and last as long as it
  does.
- Parameters may be of any kind, conformant arrays and routines too.
- It writes to the program's `output` and reads its `input`.

Nothing checks that the heading in the program is the one in the
segment.  If they differ, the routine finds other values than were
passed.  A routine that no segment has is told of when the program is
linked, with `p7e_` before its name: `Undefined symbol 'p7e_count'`.

`external` is for the outermost level only.

## What is not taken

The mainframe's `fortran` directive, for routines written in FORTRAN or
assembler, is refused: `not supported by this target`.  The rest of
Pascal/VS, its strings, `%include`, `value`, `static`, `def` and `ref`,
`leave` and `return`, is not part of p7.
