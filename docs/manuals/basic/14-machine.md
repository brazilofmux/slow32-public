# Programs and the machine {#machine}

This chapter has the statements that pass from one program to another, and
those that look past BASIC at the computer: its memory, its ports and its
operating system.

QBasic's computer is an IBM PC.  SLOW-32 is not one, but many programs use a
few of the PC's addresses and ports, and those are imitated here.

## RUN {#run}

```
RUN
RUN line
RUN file$
```

`RUN` starts a program from a clean state: this one from its top, this one
from a line of the main program, or the one in a file.  It can stand
anywhere, in a procedure too.

Variables, arrays, `STATIC` variables, the error handler, event traps,
pending `GOSUB`s and the place in the `DATA` are as at a program's start.
Files are closed.  `RND`'s sequence, `DEF SEG`, `WIDTH` and `VIEW PRINT` start
again too.  What is on the screen stays, with its mode, colors and cursor, and
so do memory and the environment.

Since no variable lives through it, a program that runs itself again has to
keep what it knows elsewhere, in a file for example:

```{.basic .run}
OPEN "count.tmp" FOR APPEND AS #1
PRINT #1, "x"
CLOSE #1
OPEN "count.tmp" FOR INPUT AS #1
DO UNTIL EOF(1)
    LINE INPUT #1, a$
    n = n + 1
LOOP
PRINT "pass"; n
IF n < 3 THEN RUN
CLOSE #1
KILL "count.tmp"
```

```{.output}
pass 1 
pass 2 
pass 3 
```

*line* is a line number.  With a name, `RUN menu`, the name is that of a
variable, and it is refused or stopped by error 13, `Type mismatch`.

## CHAIN {#chain}

```
CHAIN file$
```

`CHAIN` ends this program and starts the one in *file\$*, as `RUN file$` does,
but more goes over to it:

| | after `CHAIN` | after `RUN file$` |
|---|---|---|
| variables named in `COMMON` | stay | gone |
| other variables and arrays | gone | gone |
| open files | stay open | closed |
| the sequence of `RND` | goes on | starts again |
| `DEF SEG`, `WIDTH`, `VIEW PRINT` | stay | start again |
| screen, mode, colors, cursor | stay | stay |
| memory, the environment | stay | stay |
| error handler, event traps | gone | gone |

`DEFINT` and its like, `OPTION BASE` and `CONST` belong to one program's text,
and do not go over.

### The file {#chain-file}

The file is BASIC source.  If its name has no extension, `.BAS` is added.
When there is no such file, the name is tried in small letters, since DOS made
no difference between the two.  A file that is not there is error 53, `File
not found`, and this program goes on if it handles the error.

Once the file is found there is no way back.  A mistake in the next program's
text is told as the interpreter tells it, and the run is over.

### In a compiled program {#chain-compiled}

A compiled program that has `CHAIN` or `RUN file$` carries the interpreter
with it, and the next program runs in that.  So the next file has to be there
as source, even though the first one is compiled, and it runs at the
interpreter's speed.  `RUN` with no file stays compiled.

## COMMON {#common}

```
COMMON [SHARED] [/block/] item [, item] ...
```

An *item* is a variable, or an array with empty parentheses, `a()`.  Either
can have `AS` and a type.

The variables of the first program's `COMMON`s, in the order written, are given
to the next program's in the order written there.  The place counts and the
name does not.  If one list is longer, the rest of it is left out.

`COMMON SHARED` also makes the variables known in every `SUB` and `FUNCTION`, as
`DIM SHARED` does (section \ref{scope}).

This program writes the one it chains to:

```{.basic .run}
COMMON score AS INTEGER, player$, level()
DIM level(3)
score = 90: player$ = "Ada": level(2) = 1.5: gone = 7

OPEN "PART2.BAS" FOR OUTPUT AS #1
PRINT #1, "COMMON points AS INTEGER, who$, x()"
PRINT #1, "PRINT who$; points; x(2); UBOUND(x); gone"
CLOSE #1

CHAIN "PART2"
```

```{.output}
Ada 90  1.5  3  0 
```

`COMMON` comes before the program's first statement that runs.  `DIM`,
`CONST`, `TYPE`, `DEFINT` and `DATA` do not run, so they may stand before it.
A variable is in one `COMMON` only, and is not declared by a `DIM` besides.

### The types {#common-types}

At each place both programs must have the same type, or the chain stops with
error 13, `Type mismatch`.  Not even an `INTEGER` may meet a `LONG`.

- A `STRING * n` meets only another of the same length, and not a `STRING`.
- A record meets a record of the same size in bytes.  Their fields are not
  compared: the bytes go over as they are, so both programs should have the
  same `TYPE`.
- An array meets an array, whose elements follow the same rules.

### Arrays {#common-arrays}

An array goes over with its bounds and its elements.  The first program makes
it with a `DIM` after the `COMMON`.  The next needs no `DIM`, and whether it
may have one depends on the array (section \ref{static-dynamic}):

- a static array can be in a `DIM` *before* the next program's `COMMON`, and
  that `DIM` then only declares it.  After the `COMMON`, a `DIM` is error 10,
  `Duplicate definition`;
- a dynamic array is left alone, or made anew with `REDIM`.

An array that only a `COMMON` names does not exist yet.  Using it is error 9,
`Subscript out of range`, not the array of 11 elements that any other name
would give.

### Named blocks {#common-blocks}

`COMMON /name/` was for programs of several modules linked together.
`CHAIN` passes nothing that is in a named block, as in QBasic.  The variables
are otherwise as any.

## SHELL {#shell}

`SHELL [command$]` runs another program in QBasic.  SLOW-32 cannot start one.
`SHELL` prints that, and the program goes on:

```{.basic .run}
SHELL "dir"
PRINT "and on"
```

```{.output}
SHELL not supported: dir
and on
```

For what `SHELL` is mostly used for there are statements: `FILES`, `KILL`,
`NAME`, `MKDIR` and `CHDIR` (section \ref{directories}).

## The command line {#command-line}

`COMMAND$` is the rest of the command that started the program.  Chapter 2
has an example.

There is no function for one argument, so a program takes `COMMAND$` apart:

```{.basic .run args="-n  12 poem.txt"}
rest$ = LTRIM$(RTRIM$(COMMAND$))
DO WHILE rest$ <> ""
    k = INSTR(rest$ + " ", " ")
    PRINT "["; LEFT$(rest$, k - 1); "]"
    rest$ = LTRIM$(MID$(rest$, k + 1))
LOOP
```

```{.output}
[-n]
[12]
[poem.txt]
```

After a `CHAIN` or `RUN`, `COMMAND$` is still the first program's.

## Memory {#peek-poke}

| | |
|---|---|
| `DEF SEG = segment` | the segment for what follows |
| `DEF SEG` | the segment of the program's own variables again |
| `PEEK(offset)` | the byte there, 0 to 255 |
| `POKE offset, value` | puts the low byte of *value* there |

An address has two parts, as on the PC.  The byte meant is at *segment* * 16
+ *offset*, within a megabyte.  At the start the segment is that of the
program's variables.

*segment* and *offset* are from -65536 to 65535, and only their low 16 bits
count: -1 is 65535.  *value* is an `INTEGER`.  Past these it is error 6,
`Overflow`.

```{.basic .run}
DEF SEG = &H2000
POKE 0, 77
POKE 1, 300
PRINT PEEK(0); PEEK(1)
DEF SEG = &H1FFF
PRINT PEEK(16)
DEF SEG
```

```{.output}
 77  44 
 77 
```

### What is at an address {#memory-map}

| address | what is there |
|---|---|
| below `A000:0` | 640K of memory, at first all 0, that keeps what is put there |
| where `VARSEG` says | the program's variables (section \ref{varptr}) |
| `0040:0000` | some of the BIOS's data, below |
| `A000:0000` | the pixels of `SCREEN 13`, a byte each, 320 to a row |
| `B800:0000` | the text screen |
| `F000:FFFE` | 252, which says the PC is an AT |

Everywhere else `PEEK` is 0 and `POKE` does nothing.  No address is an error.

**The text screen** has two bytes for each place: the character, then its
color, 16 times the background plus the foreground.  Rows follow one another.  What is
put there is shown at once.  A page is 4096 bytes, or 2048 with 40 columns,
so page 1 begins at offset 4096.

```{.basic .run}
PRINT "cat"
DEF SEG = &HB800
PRINT CHR$(PEEK(0)); PEEK(1); CHR$(PEEK(4))
DEF SEG
```

```{.output}
cat
c 7 t
```

**The BIOS's data** that is there, with `DEF SEG = 0`:

| offset | |
|---|---|
| `&H410` | the equipment: 32, a color display |
| `&H413`, `&H414` | kilobytes of memory, 640 |
| `&H417` | Shift, Caps Lock and the like: 0 until a `POKE` |
| `&H449` | the video mode |
| `&H44A` | columns of text |
| `&H463`, `&H464` | the display's port, `&H3D4` |
| `&H46C` to `&H46F` | ticks of the clock since midnight, 18.2 a second |
| `&H484` | rows of text, less 1 |
| `&H485` | height of a character in pixels |

The others keep what is put there.

### Where a variable is {#varptr}

| | |
|---|---|
| `VARSEG(v)`, `VARPTR(v)` | the segment and the offset of a variable |
| `SADD(s$)` | the offset of a string's characters |
| `VARPTR$(v)` | an address for `DRAW` and `PLAY` (section \ref{draw}) |

*v* is a variable, an element of an array, or a field.  A string in `SADD` is
of variable length.  The address is good until the program next makes or
changes a string or an array, so it is asked for right before it is used.

Offsets are `INTEGER`s, so one past 32767 is negative.  `PEEK` and `POKE` take
it as it is.

Behind the address a variable has the bytes it has in QBasic, the low byte of a
number first:

| type | bytes |
|---|---|
| `INTEGER`, `LONG` | 2, 4 |
| `SINGLE`, `DOUBLE` | 4, 8, in IEEE form |
| `STRING * n` | its *n* characters |
| `STRING` | 4: its length, 2 bytes, and the offset of its characters, 2 bytes |
| a record | its fields, one after another |
| an array | its elements, the first subscript varying fastest, from offset 0 of a segment of its own |

```{.basic .run}
DIM n AS LONG
n = 65538
p = VARPTR(n)
DEF SEG = VARSEG(n)
PRINT PEEK(p); PEEK(p + 1); PEEK(p + 2); PEEK(p + 3)
POKE p, 7
DEF SEG
PRINT n
s$ = "QBasic"
DEF SEG = VARSEG(s$)
POKE SADD(s$), ASC("q")
PRINT s$
```

```{.output}
 2  0  1  0 
 65543 
qBasic
```

A variable of a QBasic program can be anywhere, and a program must not rely on
the numbers `VARPTR` and `VARSEG` give.  They differ here from QBasic's, and
between the interpreter and a compiled program.

### BSAVE and BLOAD {#bsave}

```
BSAVE file$, offset, length
BLOAD file$ [, offset]
```

`BSAVE` writes *length* bytes from *offset* in the segment of `DEF SEG` to a
file.  *length* is at most 65535.  `BLOAD` puts such a file back into memory:
at *offset* in the segment of `DEF SEG`, or, with no *offset*, where it came
from, segment and all.

Their use is with arrays, above all with pictures that `GET` has put in one
(section \ref{image}):

```{.basic .run}
DIM a%(4), b%(4)
FOR i = 0 TO 4: a%(i) = i * 100: NEXT
DEF SEG = VARSEG(a%(0))
BSAVE "five.bin", VARPTR(a%(0)), 10
DEF SEG = VARSEG(b%(0))
BLOAD "five.bin", VARPTR(b%(0))
DEF SEG
PRINT b%(1); b%(4)
KILL "five.bin"
```

```{.output}
 100  400 
```

A `BLOAD` of a file that `BSAVE` did not write is error 54, `Bad file mode`.
The file is the PC's: 253, the segment, offset and length in 2 bytes each, and
the bytes.  Files that QBasic wrote can be read.

### CLEAR, FRE and SETMEM {#fre}

```
CLEAR [, [, stack]]
```

`CLEAR` with *stack* sets the size of the stack in QBasic.  Here the number is
checked, error 6 past 65535, and does nothing else.  What `CLEAR` does to the
variables is in section \ref{clear}.

`FRE` and `SETMEM` give a PC's numbers.  They are the same in every program and
have nothing to do with the memory there is (section \ref{memory}).

| | |
|---|---|
| `FRE(-1)` | 160000, the memory for arrays |
| `FRE(-2)` | 1024, the stack not yet used |
| `FRE(n)`, `FRE(s$)` | 32000, the memory for strings |
| `SETMEM(n)` | changes the first of these by *n* bytes, rounded to 16, and gives its new size, at most 160000 |

## Ports {#ports}

| | |
|---|---|
| `INP(port)` | a byte read from a port |
| `OUT port, value` | sends the low byte of *value* to a port |
| `WAIT port, and [, xor]` | waits until (`INP(port) XOR xor) AND and` is not 0 |

*port* has the range of an offset, and *value*, *and* and *xor* are `INTEGER`s.

The ports there are belong to the display:

| port | |
|---|---|
| `&H3C7` | `OUT`: the color to read next |
| `&H3C8` | `OUT`: the color to set next; `INP`: which it is |
| `&H3C9` | the color's red, green and blue, 0 to 63, one after another; then the next color's |
| `&H3DA` | the display's state: bit 3 is on during the vertical retrace, 70 times a second |

Every other port gives 255 and takes anything.  A `WAIT` for one of them goes on at
once, where a PC might wait for good.

Setting many colors through the ports is the usual way in `SCREEN 13`, shorter
than `PALETTE`:

```{.basic .run}
SCREEN 13
OUT &H3C8, 1
FOR i = 1 TO 63
    OUT &H3C9, i: OUT &H3C9, 0: OUT &H3C9, 63 - i
NEXT
OUT &H3C7, 20
r = INP(&H3C9): g = INP(&H3C9): b = INP(&H3C9)
SCREEN 0: WIDTH 80
PRINT r; g; b
```

```{.output}
 20  0  43 
```

Games wait for the retrace to keep their pace, and it works as it did:

```
WAIT &H3DA, 8, 8        ' until a retrace is over
WAIT &H3DA, 8           ' until the next begins
```

## Differences from QBasic {#machine-differences}

- Machine code does not run.  `CALL ABSOLUTE` is error 73, `Advanced feature
  unavailable`.
- `SHELL` runs nothing.
- The keyboard is not at port `&H60` or in the BIOS's buffer (`&H41A` and
  `&H41C`).  Programs that read their keys there have to use `INKEY$`.
- Of the display's ports only the four above are there.  Programs that make
  their own video modes with the others see no change.
- `IOCTL` and `IOCTL$`, for DOS's device drivers, are refused.  In the
  interpreter `IOCTL$(1)` is an element of an array.
- `TRON` and `TROFF` are accepted and trace nothing.  `TRACE ON` does.
- In QBasic, memory that nobody has written holds whatever was there.  Here it
  is 0.
