# What SLOW BASIC is

## The language

SLOW BASIC takes what QBasic 1.1 takes: lines without numbers, `SUB`
and `FUNCTION` with parameters, records, block `IF` and `SELECT CASE`,
and the types INTEGER, LONG, SINGLE, DOUBLE and STRING.

```{.basic .run}
TYPE Planet
    title AS STRING * 8
    radius AS LONG
END TYPE
DECLARE SUB Show (p AS Planet)
DIM world(1 TO 3) AS Planet

FOR i = 1 TO 3
    READ world(i).title, world(i).radius
NEXT
FOR i = 1 TO 3
    Show world(i)
NEXT
DATA Earth, 6371, Mars, 3390, Jupiter, 69911

SUB Show (p AS Planet)
    PRINT p.title; USING "##,### km"; p.radius;
    SELECT CASE p.radius
        CASE IS > 10000: PRINT "  large"
        CASE ELSE: PRINT "  small"
    END SELECT
END SUB
```

```{.output}
Earth    6,371 km  small
Mars     3,390 km  small
Jupiter 69,911 km  large
```

A program may also be what BASIC programs were ten years earlier,
numbered lines and `GOTO`:

```{.basic .run}
10 REM GUESS THE SQUARE ROOT
20 LET A = 2
30 LET X = A
40 LET Y = (X + A / X) / 2
50 IF ABS(X - Y) < .00001 THEN 80
60 LET X = Y
70 GOTO 40
80 PRINT "THE ROOT OF"; A; "IS"; Y
90 END
```

```{.output}
THE ROOT OF 2 IS 1.414214 
```

The numbers are labels.  They need not be in order, and a line without
one is as good.

What QBasic does here is meant to the digit.  `PRINT` writes a number
as QBasic writes it, `RND` gives QBasic's numbers, and arithmetic has
its types:

```{.basic .run}
PRINT 1 / 3, 1 / 3#, 100000 / 3
PRINT 2 ^ 40, 1E-9, -.5
PRINT RND; RND; RND
PRINT CINT(2.5); CINT(3.5); &HFFFF; 7 \ 2; -7 MOD 4
```

```{.output}
 .3333333      .3333333333333333           33333.33333333334 
 1.099512E+12                1E-09        -.5 
 .7055475  .533424  .5795186 
 2  4 -1  3 -3 
```

The third quotient is a DOUBLE because 100000 is a LONG, whose digits
a SINGLE could not hold.

## The three programs {#three}

`sbasic`
:   The interpreter.  It runs a program at once, and takes all of the
    language.

`s32bc`
:   The QuickBASIC compiler.  It takes what QBasic loads, and refuses
    with QBasic's reasons what QBasic refuses.  What it makes is the
    fastest of the three.

`s32sbc`
:   The SLOW BASIC compiler.  It takes whatever the interpreter runs.

`s32basic` is the one to use: it gives the program to `s32bc`, and if
that refuses it, to `s32sbc`, and says so.

QBasic examines a program before it runs a line of it, and some
programs that older BASICs ran do not pass.  It wants every `FOR` to
have a `NEXT` of its own, in the same block:

```{.basic .any .run}
10 FOR I = 1 TO 10
20 PRINT I;
30 IF I * I < 40 THEN NEXT I
40 PRINT "IS THE FIRST WHOSE SQUARE IS 40 OR MORE"
```

```{.output}
 1  2  3  4  5  6  7 IS THE FIRST WHOSE SQUARE IS 40 OR MORE
```

This is GW-BASIC's way, where `NEXT` is a statement that steps a loop
wherever it stands.  The interpreter and `s32sbc` take it.  `s32bc`
refuses it, as QBasic does:

```{.basic .refuse expect="next-without-for"}
10 FOR I = 1 TO 10
20 PRINT I;
30 IF I * I < 40 THEN NEXT I
```

Most of this manual applies to all three programs alike.  Where it
says that QBasic refuses something, `s32bc` refuses it too, and the
interpreter, which finds an error when it comes to it, may run the
program up to that point or past it.

There is one exception on purpose: a function made by `DEF FN` may be
used here before the line that defines it, in all three.  `s32bc` also
lets pass a few things QBasic would stop at, such as a variable named
`BASE`.

## Errors

An error while a program runs goes to the program's handler, if `ON
ERROR GOTO` has named one, with QBasic's number for it in `ERR`:

```{.basic .run}
ON ERROR GOTO trouble
PRINT 1 / 0
DIM a AS INTEGER
a = 30000 + 30000
OPEN "no such file" FOR INPUT AS #1
PRINT "done"
END

trouble:
PRINT "error"; ERR
RESUME NEXT
```

```{.output}
error 11 
error 6 
error 53 
done
```

Without a handler the program ends with QBasic's message:

```{.basic .run}
DIM a(10)
FOR i = 9 TO 12
    a(i) = i * i
    PRINT a(i)
NEXT
```

```{.output}
 81 
 100 
Error: Subscript out of range
```

Subscripts, integer overflow and division by zero are always checked,
in the compiled programs too.

## Differences from QBasic {#differences}

These are the differences known that a program can meet.

**Intermediate results are DOUBLEs.**  QBasic computes an expression in
the 80-bit registers of the 8087, and rounds when it stores.  Here an
expression is computed in 64 bits.  The last digit printed can differ,
of a SINGLE seldom and of a DOUBLE more often, and an intermediate
result past 1.8D+308 is an Overflow here where QBasic may go on.

**A function of several lines cannot be made with `DEF FN`.**  `DEF
FNa(x) = ...` is here, but not `DEF FNa(x)` ended by `END DEF`.  A
`FUNCTION` does the same.

**Machine code does not run.**  `CALL ABSOLUTE` is the error "Advanced
feature unavailable".  `PEEK`, `POKE`, `INP`, `OUT`, `BLOAD` and
`VARPTR` do work, on an imitation of the PC's memory that has what
BASIC programs look for in it (chapter 14).

**There is no sound.**  `SOUND` and `PLAY` are silent, but they take the
time they take in QBasic, and the events that depend on them happen.

**`SHELL` runs nothing.**  It prints that it is not supported, and the
program goes on.

**Memory is larger.**  An array may be larger than 64K, and strings do
not share one segment.  A string still has at most 32,767 characters.

**There is no editor.**  `sbasic` is given a file.  It can also take a
program on standard input, with `RUN` and `LIST` among its lines
(chapter 2).

What SLOW BASIC has and QBasic does not is in chapter 15: among it
`MIN`, `MAX`, `TRIM$`, `REPLACE$`, `SPLIT` and `OPTION EXPLICIT`.  In
QBasic these names are free, and a program that uses one for a variable,
an array or a procedure of its own has what it wrote:

```{.basic .run}
DEFINT A-Z
DIM min(3)
max = 7 / 2
min(1) = 2
PRINT max; min(1)
```

```{.output}
 4  2 
```

## What SLOW-32 changes

**Files are the host's.**  A file's name is the host's to interpret,
and whether capitals matter in it is too.  A line of a text file ends
with a line feed, where DOS had a carriage return before it, so `LOF`
of a text file is smaller by one for each line:

```{.basic .run}
OPEN "ex.tmp" FOR OUTPUT AS #1
PRINT #1, "one"
PRINT #1, "two"
PRINT LOF(1)
CLOSE
KILL "ex.tmp"
```

```{.output}
 8 
```

**The screen is a stream** until the program does something only a
screen can.  What is printed goes to standard output, and what `INPUT`
reads comes from standard input, so that a program can stand in a
pipeline.

**Graphics are drawn on the tube**, SLOW-32's own display, which a
viewer on the host shows (chapter 12).

**Mathematical functions are the C library's.**  The interpreters run
the library's own code, linked into the program; the translating
engines (`slow32-dbt` and QEMU) call the host's functions instead,
which is faster and may differ in the last bit.  In a SINGLE the
difference is nearly never seen.

## How it is tested

- **QBasic 1.1**, running on an emulated PC, is given the same programs
  and its output is compared with SLOW BASIC's, byte for byte: the 208
  tests of Minimal BASIC written at the National Bureau of Standards,
  and the 96 of *BASIC Computer Games*, among others.
- **The interpreter** is what the two compilers are held to.  More than
  400 programs are run by each, with the same keys, and must print the
  same.
- **Random programs**, of arithmetic at the edges of each type, loops,
  arrays, strings, calls and trapped errors, must print the same
  compiled and interpreted.
- **Programs of QBasic's own time**, 103 that QBasic loads, among them
  the games that came with it.  `s32bc` compiles 101.  The other two
  use a later dialect.
- **Pictures** are compared dot by dot with what QBasic draws.
