# Compiling and Running

A PL/I program becomes a SLOW-32 executable in three steps: pli
compiles each source to assembly, the assembler makes an object of
each, and the linker joins the objects to libpli and the C library.
One command does all three.  This chapter covers that command and its
options, the source program, the compiler's messages, and what a
program finds when it runs: its files, its arguments, its storage and
its exit status.

## The command

In the container `slow32:pli` the command is `s32pli`, and `s32run`
runs what it makes:

```
s32pli prog.pli -o prog.s32x
s32run prog.s32x
```

In a checkout of the tree the same command is `pli/compile.sh`, which
builds the compiler and libpli first if they are not built:

```
pli/compile.sh prog.pli -o prog.s32x
tools/dbt/slow32-dbt prog.s32x
```

Any SLOW-32 engine runs the result: the reference interpreter
`tools/emulator/slow32`, the faster `slow32-fast`, the translator
`slow32-dbt`, or qemu (the machine manual, chapter 2).  Every example
in this manual runs the same on each.

The command takes sources ending in `.pli` or `.pl1`, in either case.
Without `-o` the executable is named after the first source, with
`.s32x` in place of its suffix.  On success the command prints the
executable's name; on failure it prints the compiler's messages and
ends with a status other than 0.

## Procedures compiled separately

Each source named is compiled by itself and the objects are linked
together; one of them has the procedure with `OPTIONS(MAIN)`.  The
program that calls a procedure in another source declares it, with
its parameters and its result, so that the arguments are converted and
the result is typed as the procedure gives it:

```{.file name="hypot.pli"}
HYPOT: PROCEDURE(A, B) RETURNS(FLOAT DECIMAL(6));
   DECLARE (A, B) FLOAT DECIMAL(6);
   RETURN(SQRT(A * A + B * B));
END HYPOT;
```

```{.pli .run opts="hypot.pli"}
MAIN: PROCEDURE OPTIONS(MAIN);
   DECLARE HYPOT ENTRY(FLOAT DECIMAL(6), FLOAT DECIMAL(6))
                 RETURNS(FLOAT DECIMAL(6)) EXTERNAL;
   PUT LIST(HYPOT(3, 4));
END MAIN;
```

```{.output}
 5.00000E+00
```

The two were built with `s32pli main.pli hypot.pli`.  An external
procedure, and an EXTERNAL variable, is linked by its name, in upper
case, however long; there is no eight-character limit on SLOW-32.  An
EXTERNAL variable that no compilation gives INITIAL is made once, by
the linker, for all that declare it.

A source may also hold several external procedures, one after another,
as IBM's compilers take a batch of them.  Each is linked by its own
name, as if compiled alone, and each knows the others as entries
without declaring them (chapter 3).

## The source program

pli reads a source line by line, each line whole, in upper or lower
case: `put list` and `PUT LIST` are the same statement, and names are
folded to upper case.  A statement may run over as many lines as it
needs.  The characters are ASCII; the not sign `¬` and the broken bar
`¦` may be written in UTF-8 (chapter 3).

A program punched for IBM's compilers has text in columns 2 to 72 of
each card and sequence numbers in 73 to 80.  `--margins=L,R` reads
such a deck as IBM does: columns L to R of each line are the text, and
the lines run on into each other without a break, so that a string or
a name may go on from the last column of one card into the first of
the next, and a string's blanks to the right margin are its own.
`--margins=2,72` is for decks of fixed-length cards; `--margins=10,100`
for IBM's variable-length form, with eight-digit numbers in front.  A
deck read with `--margins=2,40`, its sequence numbers in columns 41 to
48:

```{.pli .run opts="--margins=2,40"}
 CARD: PROCEDURE OPTIONS(MAIN);         00000100
    PUT LIST('A STRING THAT GOES ON     00000200
XTO THE NEXT CARD');                    00000300
 END CARD;                              00000400
```

```{.output}
A STRING THAT GOES ON     TO THE NEXT CARD
```

The `X` in column 1 of the third card is outside the margins, and is
not read.

A line beginning `*PROCESS` or `%PROCESS` (in column 1, or the column
before the left margin) holds options for IBM's compilers.  pli passes
it over, with the lines after it when its options go on to them before
its semicolon.

`%INCLUDE NAME;` reads the text named into the program at that point.
pli looks for it beside the source that includes it, as `NAME`, then
`NAME.pli`, `name.pli`, `NAME.inc` and `name.inc`; a string,
`%INCLUDE 'common/rates.inc';`, is a path from there.  IBM's forms
`%INCLUDE A, B;` and `%INCLUDE SYSLIB(A);` are taken, the member name
being the name looked for.  Included text may include more, sixteen
deep:

```{.file name="rates.inc"}
   DECLARE RATE FIXED DECIMAL(5,2) INITIAL(4.25);
```

```{.pli .run}
INC: PROCEDURE OPTIONS(MAIN);
   %INCLUDE RATES;
   PUT LIST(RATE);
END INC;
```

```{.output}
    4.25
```

The rest of the preprocessor is in chapter 13.

## Options

| Option | What it does |
|---|---|
| `-o file` | the executable's name |
| `--strict` | refuse everything that is not Subset G (section 1.8) |
| `--margins=L,R` | read columns L to R of each line, as card images |
| `--prefix=c,...` | enable the conditions named wherever no prefix of the program disables them |
| `--heap-size SIZE` | the heap, 16M unless given: `64M`, `512K` |

`--prefix` is IBM's PREFIX option, most useful with the checkout
conditions.  With `--prefix=SUBRG` every subscript in the program is
checked, as though each procedure had `(SUBSCRIPTRANGE):` before it:

```{.pli .run opts="--prefix=SUBRG" status="1" stderr="SUBSCRIPTRANGE condition raised at line 4 (ONCODE 520)"}
PF: PROCEDURE OPTIONS(MAIN);
   DECLARE A(3) FIXED BINARY(15), I FIXED BINARY(15);
   I = 4;
   A(I) = 1;
   PUT LIST('NOT REACHED');
END PF;
```

```{.output}
```

The compiler itself, which `s32pli` and `compile.sh` run for each
source, is

```
pli [--strict] [--margins=L,R] [--prefix=c,...] [--pp]
    source.pli output.s
```

and writes SLOW-32 assembly.  `--pp` writes instead the source as the
preprocessor leaves it (chapter 13).

## Messages

Each message names the source and the line, and where it helps the
section of the standard or the IBM manual involved.  A warning says
so; anything else is an error:

```
bad.pli:3: warning: J is not declared: FIXED BINARY(15), as IBM's
    compilers declare it implicitly (G declares every name, App. D.5.2)
bad.pli:4: NOWHERE is not declared (G App. D.5.2)
bad.pli:4: GO TO names no label
bad.pli:5: SUBSTR takes 2 to 3 arguments
pli: compilation failed
```

(The first message is one line; it is folded here to fit the page.)
An error in included text names the `%INCLUDE`'s line, then the text's
name and its own line.  A program with errors of syntax gives those
first: until they are mended, its declarations are not looked at, so
a second compilation may find more.

pli ends with status 0 when it has written the assembly, warnings or
not, 1 when it has not (no output file is left), and 2 when it was
not given a source and an output.

## Running the program

A running program's standard files:

| File | On SLOW-32 |
|---|---|
| SYSPRINT | standard output: the default file of PUT.  A PRINT file of LINESIZE 120 and PAGESIZE 60, as PL/I (F)'s |
| SYSIN | standard input: the default file of GET.  At its end GET raises ENDFILE |
| the operator | standard error: DISPLAY's messages, and the comments of the run time (a condition's system action, SNAP) |

Any other file is the host file its title names: TITLE's, or the
file's own name when it has no TITLE, its trailing blanks taken off.
The environment can name another: when the variable `DD_title` is set,
its value is the file.  It takes the place of MVS's DD statements.
This program writes the dataset NUMBERS, reads it back, then reads
SYSIN:

```{.pli .run}
FILES: PROCEDURE OPTIONS(MAIN);
   DECLARE (OUT, BACK) FILE STREAM;
   DECLARE (A, B) FIXED BINARY(15);
   OPEN FILE(OUT) OUTPUT TITLE('NUMBERS');
   PUT FILE(OUT) LIST(17, 25);
   CLOSE FILE(OUT);
   OPEN FILE(BACK) INPUT TITLE('NUMBERS');
   GET FILE(BACK) LIST(A, B);
   PUT LIST(A + B);
   GET LIST(A);
   PUT SKIP LIST(A);
END FILES;
```

```{.input}
99
```

```{.output}
       42
       99
```

Run as `DD_NUMBERS=/tmp/n.txt s32run files.s32x`, it writes and reads
`/tmp/n.txt` instead.  Chapters 9 and 10 have the rest.

### Arguments

The main procedure may take one parameter, a CHARACTER VARYING string,
as IBM's do: on MVS it holds the job step's PARM, and on SLOW-32 the
program's arguments, joined by single blanks.  With none it is the
null string; past its maximum length the arguments are cut there.  A
`CHARACTER(*) VARYING` parameter takes them all:

```{.pli .run args="one two three"}
ARGS: PROCEDURE(PARM) OPTIONS(MAIN);
   DECLARE PARM CHARACTER(100) VARYING;
   PUT LIST('[' || PARM || ']', LENGTH(PARM));
END ARGS;
```

```{.output}
[one two three]                     13
```

A main procedure with another parameter, or more than one, is refused:
they are linkages of MVS (TSO's command processors, a call from
assembler) that have no meaning here.

```{.pli .refuse expect="one CHARACTER VARYING string"}
TSO: PROCEDURE(CPPL) OPTIONS(MAIN);
   DECLARE CPPL POINTER;
END TSO;
```

### Storage

A block's AUTOMATIC variables, arrays and all, are on the stack, which
is 16 MB.  ALLOCATE takes BASED and CONTROLLED storage from the heap,
where an open record file's dataset is also kept; the heap is 16 MB
unless `--heap-size` says otherwise.  When it is gone, ALLOCATE raises
STORAGE.

### The exit status

The program ends with status

- 0 when it ends normally: by its main procedure's END or RETURN, or
  by STOP;
- the value last given to `CALL PLIRETC(n)`, if it gave one;
- 1 when a condition's standard system action ended it, the comment on
  standard error saying which condition and where;
- 1 when a dump call ended it (IHEDUMP, IHEDUMT, PLIDUMP with S or E).

```{.pli .run status="4"}
CHECK: PROCEDURE OPTIONS(MAIN);
   DECLARE (BAD, TOTAL) FIXED BINARY(31);
   DECLARE PLIRETC BUILTIN;
   BAD = 0;
   DO TOTAL = 1 TO 100;
      IF MOD(TOTAL, 37) = 0 THEN BAD = BAD + 1;
   END;
   IF BAD > 0 THEN CALL PLIRETC(4);
END CHECK;
```

```{.output}
```

A shell script, or `make`, can then test the status as a later job
step tests a return code with COND.  Reading past SYSIN's end with no
ON ENDFILE unit is such an end:

```{.pli .run status="1" stderr="ENDFILE(SYSIN) condition raised at line 3"}
EOF: PROCEDURE OPTIONS(MAIN);
   DECLARE N FIXED BINARY(31);
   GET LIST(N);
END EOF;
```

```{.output}
```
