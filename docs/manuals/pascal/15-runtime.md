# The run time

A compiled program calls on p7's run-time library for what is not done
in line: files, `new`, sets, and Turbo Pascal's strings.  The library
is written in C, in `pascal/runtime/p7rt.c`, and `s32p7` links it with
every program.

This chapter says how a program starts and ends, what stops one and with
what message, where its storage is, and how to look for a mistake that
stops nothing.

## Start and end

The program's own variables are zero when it starts: 0, `false`,
`chr(0)`, `nil`, the empty set and Turbo Pascal's empty string.  ISO
7185 does not promise it.  A routine's variables, and what `new` makes,
hold whatever was there before.

A program ends at its last `end`, or at `halt`.  The files still open
are closed then, and also when a run-time error stops the program, so
what was written to them is kept.  The exit status says how it ended:

| Status | An ISO program | A Turbo program |
|---|---|---|
| 0 | reached its end, or `halt` | the same |
| *n* | reached `halt(n)` | reached `halt(n)`, or was stopped by error *n* |
| 2 | was stopped by an error | was stopped by error 2 |
| 139 | was stopped by the engine, for a memory fault | the same |

The host keeps the low eight bits of a status, so that `halt(256)` is 0.

A memory fault is an address that the machine does not have, or that the
program may not write to.  It comes of a pointer with a wrong value.
The run-time library is not asked then, and what was written to a file
and not yet closed may be missing.

## Errors in ISO Pascal {#iso-errors}

The message is a line on standard error, and gives the number of the
line in the source.  What the program had written to `output` comes
first.

```
p7: run-time error at line 8: index out of range
```

A statement on several lines is in error at the line that p7 had come to
when it wrote the instructions, which is that of the operator or the
parameter in question.  A stack overflow is told at the last line before
the routine's `begin`.  In a program made of several sources the number
is a line of the one that the error is in, and the message does not say
which.

**Values:**

| Message | Cause |
|---|---|
| `index out of range` | an index that the array does not have |
| `value out of range` | assigned to a subrange, or passed as one; `chr`, `succ` or `pred` with no result |
| `set element out of range` | not in the set's base type, or not from 0 to 255 |
| `no case constant matches the selector` | and there is no `otherwise` |
| `integer overflow` | a result not from `-maxint - 1` to `maxint` |
| `division by zero` | by `div` or `/` |
| `mod by a divisor that is not positive` | |
| `real overflow` | a result too large for a `real` |
| `ln of a number not greater than zero` | |
| `sqrt of a negative number` | |
| `trunc of a number too large`, `round of a number too large` | the result is no `integer` |

**Storage:**

| Message | Cause |
|---|---|
| `nil pointer dereferenced` | `p^` where `p` is `nil` |
| `dispose of nil` | |
| `out of memory` | `new`, with the heap used up |
| `stack overflow` | a call, with the stack used up |

**Files:**

| Message | Cause |
|---|---|
| `cannot open the file` | the host refuses it |
| `reset of a file never written` | and the host has none of that name |
| `file not open for reading`, `file not open for writing` | |
| `read past the end of a file` | also `get` and `eoln` |
| `put with the file buffer undefined` | no value was given to `f^` |
| `a digit was expected` | what was read is no number |
| `integer too large`, `real too large` | the number that was read is |
| `field width less than 1`, `fraction digits less than 1` | in `write` |

Nothing in an ISO program can catch an error.

## Errors in Turbo Pascal {#turbo-errors}

The message goes to standard output, and has Turbo Pascal's number for
the error.  Where that gave an address, this has a line:

```
Runtime error 200 at line 8.
```

| Number | Cause | Checked |
|---|---|---|
| 200 | division by zero, by `div`, `mod` or `/` | always |
| 201 | an index or a value out of range | with `{$R+}` |
| 202 | the stack is used up | unless `{$S-}` |
| 203 | the heap is used up | always |
| 204 | `dispose` or `freemem` of `nil`, or of what was disposed of before; `p^` where `p` is `nil` | always |
| 205 | a real result too large | always |
| 207 | `sqrt` or `ln` of a number that has none; `trunc` or `round` of one too large | always |
| 210 | a virtual method of an object that no constructor has set up | with `{$R+}` |
| 211 | a call of `abstract`, in the unit Objects | always |
| 212 | a type registered twice for streams, in Objects | always |
| 213 | `at` with no such item, in a collection | always |
| 214 | a collection that cannot grow | always |
| 215 | integer overflow | with `{$Q+}` |

Numbers up to 106 are those of files.  Section 13.5 lists them, and says
how `{$I-}` and `ioresult` keep one from ending the program.

Turbo Pascal does not check `p^` for `nil`.  p7 does, as nothing good
comes of address 0.

An error can be caught on the way out.  The procedure that `exitproc`
points to is called before the message is written, and can read the
error's number in `exitcode`.  If it sets `erroraddr` to `nil` there is
no message, and what it puts in `exitcode` is the exit status:

```{.pascal .turbo .run status="3"}
program tidy;
var
   before: pointer;
   i: integer;
{$F+}
procedure last;
begin
   exitproc := before;
   if exitcode = 200 then begin
      writeln('there was nothing to divide by');
      erroraddr := nil;
      exitcode := 3
   end
end;
{$F-}
begin
   before := exitproc;
   exitproc := @last;
   i := 0;
   writeln(100 div i)
end.
```

```{.output}
there was nothing to divide by
```

## What stops nothing {#unseen}

These are errors that no check finds, in either language:

- a routine's variable used before it has a value, or a function's
  result that was never set;
- a pointer used after its `dispose`.  Where another `new` has been given
  the same storage, two pointers then change one variable.  (A second
  `dispose` is error 204 in Turbo Pascal, if the storage has not been
  given out again, and is not found in ISO Pascal);
- a field of one variant read while another was set.

Turbo Pascal adds its own: an index or a value out of range without
`{$R+}`, an integer overflow without `{$Q+}`, a wrong size for `move`,
`fillchar` or `getmem`, and a pointer made from a number.

While a Turbo program is being written it is best compiled with
`{$R+,Q+}` at its head.  p7's checks cost little, and Turbo Pascal 5.5
takes `{$R+}` too.

## Storage

**The program's own variables**, its typed constants and those of its
units are as large as they are declared.

**The stack** holds the parameters and variables of each call, and is
64 MB.  The check keeps the last 4 MB back for the run-time library.

**The heap** is for `new`, `getmem` and `newstr`.  It is 16 MB, unless
`--heap-size` says otherwise (section 2.6).  Storage that was disposed of
is used again.  Nothing is disposed of unasked: a program that loses its
last pointer to a variable has lost the storage too.

`memavail` and `maxavail` do not know how much is left, and always say
655360.  A program that needs to know sets `heaperror`:

```{.pascal .turbo .run}
program room;
type
   block = array [1..30000] of integer;
var
   p: ^block;
   n: integer;
{$F+}
function full(size: word): integer;
begin
   full := 1
end;
{$F-}
begin
   heaperror := @full;
   n := 0;
   repeat
      new(p);
      if p <> nil then n := n + 1
   until p = nil;
   writeln(n > 250, ' ', n < 300)
end.
```

```{.output}
TRUE TRUE
```

The function gives 1 for `new` to be `nil`, 2 for it to try again, and 0
for error 203.

## Finding an error {#finding}

The reference interpreter, `slow32`, checks every use of storage when it
is given `-m`.  It reports a value used that was never set, and the use
of storage that was disposed of, and the program goes on.

```{.pascal .file name="astray.pas"}
program astray(output);
type
   link = ^node;
   node = record
      value: integer;
      next: link
   end;
var
   head, old: link;
procedure add(v: integer);
var
   p: link;
begin
   new(p);
   p^.value := v;
   p^.next := head;
   head := p
end;
function total: integer;
var
   p: link;
   sum: integer;
begin
   p := head;
   while p <> nil do begin
      sum := sum + p^.value;
      p := p^.next
   end;
   total := sum
end;
begin
   head := nil;
   add(1);
   add(2);
   old := head;
   head := old^.next;
   dispose(old);
   writeln(old^.value);
   if total > 0 then writeln('some')
end.
```

```
memcheck: load of 4 bytes at 0x0004FBD0, which is not addressable
   at 0x000002C4 main+0x10c
   0x0004FBD0 is 0 bytes inside a block of 8 bytes allocated at
   0x000046D4 p7_new+0x100 and freed at 0x000002A8 main+0xf0
memcheck: conditional branch on an uninitialised value (r2)
   at 0x00000168 pas_total_9+0x80
   by 0x00000308 main+0x150
   the value is from the stack frame made at 0x000000F4
   pas_total_9+0xc
memcheck: 3 errors at 3 places in astray.s32x
```

The first report is `old^`, used after `dispose(old)`, and the second is
`sum`, which never was set to 0.  (The reports are shortened here.)  A
routine is named `pas_`, its name, and a number; `main` is the program's
own statements.  An address is not a line, but a listing of the assembly
shows which instruction it is, and the routine's name is often enough.

`-m` cannot see an index that leaves one variable and lands in another,
for that storage is in use: that is what the range checks are for.  It
also makes the program many times slower, so a small case is best.  The
machine manual's chapter 15 says more.

The interpreter's `-t` traces every instruction and `-w` watches a range
of addresses.  For most purposes a `writeln` is quicker.

## The engines

A program runs on any of SLOW-32's engines: the interpreters `slow32`
and `slow32-fast`, the translator `slow32-dbt`, which `s32run` uses
unless told otherwise, and QEMU.  Each of this manual's examples is run
on all four, and prints the same on each.

One thing can differ.  The translators call the host's mathematical
functions where the interpreters run SLOW-32's own (section 1.7), so the
last digit of a `sin` or an `exp` may change with the engine or the
host.  `slow32-dbt -I` uses SLOW-32's own everywhere: a program run so
gives the same answer, to the bit, on every machine.
