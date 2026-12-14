# Compiling and Running

A COBOL program becomes a SLOW-32 executable in three steps: s32-cobc
compiles it to assembly, the assembler makes an object of that, and
the linker joins the objects to the run time.  One command does all
three.  This chapter covers that command and its options, the
engines that run the result, the two forms a source program may be
written in, the text it may copy in, and the compiler's messages.

## The command

In the container `slow32:cobol` the command is `s32cob`, and `s32run`
runs what it makes:

```
s32cob prog.cbl -o prog.s32x
s32run prog.s32x
```

In a checkout of the tree the same command is `cobol/compile.sh`,
which builds the compiler and libcob first if they are not built:

```
cobol/compile.sh prog.cbl -o prog.s32x
tools/dbt/slow32-dbt prog.s32x
```

The first `.cbl` file named is the main program.  Each further `.cbl`
file is compiled as a module of subprograms, with no main entry
(chapter 14).  A `.c` file is compiled by the SLOW-32 C compiler and
linked in, which is how COBOL calls C; the `slow32:cobol` container
has no C compiler, so a program with C in it is built in
`slow32:toolchain`.  A `.s32o` file is an object already made, and is
linked as it is.  Without `-o`, the executable is named after the
main program's file, with `.s32x` in place of `.cbl`.

On success the command prints the executable's name.  On failure it
prints the compiler's message and ends with a status other than 0.

The executable is linked with libcob, then the mathematical library,
the C library and the machine's own run-time routines.  Its stack is
256 KB and its heap 64 MB.  A program with embedded SQL is also linked
with the SQL run time and SQLite (chapter 16), and one that uses a
locale with the collation tables (chapter 17); others are linked
without them, and are the smaller for it.

## Options

| Option | What it does |
|---|---|
| `-fixed` | the source is in reference format (the default) |
| `-free` | the source is in free form |
| `-std=85`, `-std=2002`, `-std=2014`, `-std=2023` | the edition the program is compiled to (chapter 1) |
| `-dialect=mf`, `-dialect=gnucobol` | also take that compiler's own forms (appendix C) |
| `-I dir` | a directory `COPY` looks in; repeatable |
| `-D name=value` | the value that `>>DEFINE name AS PARAMETER` takes |
| `-o file` | the executable's name |
| `-fixed-columns=bytes` | count reference-format columns in bytes, not characters |
| `-fbinary-byteorder=native` | `BINARY` and `COMP` items little-endian |
| `-fcomp1=binary`, `-fcomp1=float` | every `COMP-1` RM/COBOL's binary, or an IEEE single |
| `-fnumproc=pfd` | take every numeric item to hold what its `PICTURE` says (below) |
| `-warn-74` | warn where a COBOL 74 program needs to be looked at |
| `-warn-extensions` | warn where a program uses an extension to its edition |
| `-fno-hir` | compile without the register back end (chapter 18) |

`-fnumproc=pfd` is a promise from the programmer: that no numeric
item will ever hold a character its `PICTURE` does not allow, such as
a space in a `PIC 9` field read from a file.  With it, s32-cobc may
move and compare such items by value rather than by their bytes, and
keep more of them in registers.  Without it, an item holding such
characters carries them through moves just as other compilers do.

## Running a program

`s32run` runs a program on the translator to the host's own code,
the fastest of the engines, unless told otherwise:

| Option | Engine |
|---|---|
| (none), `-d` | slow32-dbt, the translator |
| `-f` | slow32-fast, the fast interpreter |
| `-i` | slow32, the reference interpreter |
| `-q` | qemu-system-slow32 |

Everything after the program's name goes to the program as its
command line.  The engines are described in *SLOW-32 Principles of
Operation*, chapter 15; for a COBOL program they differ only in
speed.

### The command line and the environment

A program reads its command line and its environment with `ACCEPT`,
in the forms Micro Focus and IBM gave them:

- `ACCEPT item FROM COMMAND-LINE` gives the arguments, separated by
  single spaces;
- `ACCEPT item FROM ARGUMENT-NUMBER` gives how many there are, and
  `ACCEPT item FROM ARGUMENT-VALUE` the next one, each time it is
  executed;
- `DISPLAY name UPON ENVIRONMENT-NAME`, then `ACCEPT item FROM
  ENVIRONMENT-VALUE`, give an environment variable's value.

```{.cobol .run args="ONE TWO"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ARGS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  LINE-IN         PIC X(40).
       01  ARG-COUNT       PIC 99.
       01  ARG             PIC X(3).
       PROCEDURE DIVISION.
           ACCEPT LINE-IN FROM COMMAND-LINE.
           ACCEPT ARG-COUNT FROM ARGUMENT-NUMBER.
           ACCEPT ARG FROM ARGUMENT-VALUE.
           DISPLAY ARG-COUNT ' [' LINE-IN(1:7) '] ' ARG.
           STOP RUN.
```

```{.output}
02 [ONE TWO] ONE
```

The eight switches of `SPECIAL-NAMES`, `SWITCH-1` to `SWITCH-8`, are
on when the environment variables `COB_SWITCH_1` to `COB_SWITCH_8`
are `ON`, as GnuCOBOL has them (chapter 3).

### The exit status

A program that ends with `STOP RUN`, or by running off the end of its
main program, ends with status 0, unless it has set a status of its
own:

- `STOP RUN WITH ERROR STATUS n` and `STOP RUN WITH NORMAL STATUS n`
  (COBOL 2002) end with status *n*; `WITH ERROR STATUS` alone ends
  with 1.
- `RETURN-CODE`, IBM's and Micro Focus's special register, is the
  status a bare `STOP RUN` ends with.  A `CALL` sets it from what the
  called program returned.
- `STOP RUN` followed by a number or a data item, RM/COBOL's form,
  ends with that value.

```{.cobol .body .run status="12"}
       PROCEDURE DIVISION.
           MOVE 12 TO RETURN-CODE.
           STOP RUN.
```

```{.output}
```

### Run-time errors

An error that the program has not provided for ends the run.  libcob
writes `libcob:` and the reason to standard error, closes the files
the program left open, and ends the run with status 3.  Here a file
that does not exist is opened with no `FILE STATUS` to report it in
and no declarative to handle it (chapter 9):

```{.cobol .run status="3" stderr="libcob: file error (status 35)"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. NOFILE.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT IN-FILE ASSIGN TO 'nosuch.dat'
               ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  IN-FILE.
       01  IN-RECORD       PIC X(80).
       PROCEDURE DIVISION.
           OPEN INPUT IN-FILE.
           DISPLAY 'NOT REACHED'.
           STOP RUN.
```

```{.output}
```

On standard error it writes:

```
libcob: file error (status 35) nosuch.dat
```

A fault in the machine itself, such as a store into the program's
code, is reported by the engine instead, and ends the run with the
status the engine gives it (*Principles of Operation*, chapter 15).
A COBOL program that compiled cleanly does not reach one.

## The source program

Source files are UTF-8 text.  Lines may end in a line feed or in a
carriage return and line feed.  Words may be in upper or lower case,
which are the same, and a nonnumeric literal may be in single or
double quotes.  A word may be up to 63 characters long under every
switch.  COBOL 85 allows 30, and 2002 and 2014 allow 31, so
`-warn-extensions` warns of a longer one.  Past 63 a word is refused:

```{.cobol .body .refuse opts="-free" expect="a COBOL word is at most 63"}
DATA DIVISION.
WORKING-STORAGE SECTION.
01 A-NAME-OF-SIXTY-FOUR-CHARACTERS-XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
    PIC X.
PROCEDURE DIVISION.
    STOP RUN.
```

A source file is in one of two forms.  The **reference format** is the
standard's, card images, and is the default.  **Free form** has no
columns, and is chosen by `-free`.  A program may change form part way
through: in COBOL 2002 and later with `>>SOURCE FORMAT IS FREE` or
`FIXED`, and in Micro Focus's way with `$SET SOURCEFORMAT"FREE"` in
the indicator column.

### Reference format

| Columns | Area |
|---|---|
| 1-6 | sequence number: anything, ignored |
| 7 | indicator: blank, `*`, `/`, `-`, `D` or `$` |
| 8-11 | area A |
| 12-72 | area B |
| 73 on | identification: anything, ignored |

In column 7, `*` and `/` make the line a comment; `-` continues the
line before (below); `D` marks a debugging line (chapter 1); and `$`
begins a Micro Focus directive line, of which only `$SET` is taken.

A column is a character, not a byte, so a card image whose text has
become UTF-8 keeps its layout: `é` is one column, though it is two
bytes.  `-fixed-columns=bytes` counts bytes instead, as IBM's
compilers and GnuCOBOL do.  A tab moves to the next column after a
multiple of eight, as Micro Focus and GnuCOBOL read one.

s32-cobc is not strict about the areas.  A paragraph-name may begin
in area B and a statement in area A.  The standard's rules about the
areas are worth following anyway, for any other compiler that reads
the program.

A nonnumeric literal too long for its line is continued as the
standard says: it runs to column 72 without its closing quote, and the
next line has `-` in column 7 and a quote before the rest.  Every
column up to 72 is part of the literal, blanks too, whether or not the
file holds them.  Here the first line ends in column 71, and the
blank in column 72 is the space between `IT` and `GOES`:

```{.cobol .body .run}
       PROCEDURE DIVISION.
           DISPLAY 'THE LITERAL IS TOO LONG FOR ONE LINE OF TEXT, SO IT
      -        'GOES ON HERE'.
           STOP RUN.
```

```{.output}
THE LITERAL IS TOO LONG FOR ONE LINE OF TEXT, SO IT GOES ON HERE
```

`*>` begins a comment that runs to the end of the line, anywhere a
space may be, in either form.  It is COBOL 2002's, and is taken under
every switch.

### Free form

In free form a line has no columns: all of it is program text, as
long as it needs to be.  A comment is `*>` and what follows it on the
line; there is no comment line marked in column 1 or 7, and a `*` at
the start of a line is the start of the text.  This is the free form
of COBOL 2002 and of GnuCOBOL's `-free`.

```{.cobol .run opts="-free"}
identification division.
program-id. freeform.
procedure division.
    *> a comment of a line of its own
    display "free form"  *> and one after a statement
    stop run.
```

```{.output}
free form
```

A program in reference format can turn to free form at its first
line, here with Micro Focus's directive, which every switch takes:

```{.cobol .run}
      $SET SOURCEFORMAT"FREE"
identification division.
program-id. switched.
procedure division.
    display "switched to free form".
    stop run.
```

```{.output}
switched to free form
```

## COPY and REPLACE

`COPY text-name` puts the text of a copybook in its place.  s32-cobc
looks for it first beside the source file, then in each directory
named by `-I`, in order.  In each it tries the name as written and
then upper-cased, each bare and then with `.cpy`, `.CPY`, `.cbl`,
`.CBL`, `.cob` and `.COB`, which is GnuCOBOL's list.  `COPY text-name
OF library` is taken, and the library name ignored.  A copybook may
copy others.  A copybook is read in the form in effect where its
`COPY` is written, and a `>>SOURCE FORMAT` inside it lasts only to its
end.

`REPLACING` changes the copybook's text as it is copied in: each
operand is pseudo-text between `==` marks, a word, a literal or an
identifier.  A colon is a separator, so a tag such as `:PFX:` in a
copybook is three text-words of its own, and can be replaced even
where it is part of a name:

```{.file name="custrec.cpy"}
       01  :PFX:-RECORD.
           05  :PFX:-NAME      PIC X(10).
           05  :PFX:-AMOUNT    PIC 9(5)V99.
```

```{.cobol .body .run}
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY CUSTREC REPLACING ==:PFX:== BY ==OLD==.
       COPY CUSTREC REPLACING ==:PFX:== BY ==NEW==.
       PROCEDURE DIVISION.
           MOVE 'SMITH' TO OLD-NAME.
           MOVE 12.5 TO OLD-AMOUNT.
           MOVE OLD-RECORD TO NEW-RECORD.
           DISPLAY NEW-NAME '|' NEW-AMOUNT.
           STOP RUN.
```

```{.output}
SMITH     |00012.50
```

`REPLACE` does the same to the source program itself, from where it
is written until the next `REPLACE` or `REPLACE OFF`.  It acts after
`COPY`, on the text the copybooks brought in as well:

```{.cobol .body .run}
       PROCEDURE DIVISION.
       REPLACE ==SHOW== BY ==DISPLAY==.
           SHOW 'REPLACED'.
       REPLACE OFF.
           STOP RUN.
```

```{.output}
REPLACED
```

## Compiler directives

A compiler directive is a line that begins with `>>`.  Directives are
COBOL 2002's, and are refused under `-std=85`; a COBOL 85 program
changes form with Micro Focus's `$SET` instead.  s32-cobc takes:

| Directive | What it does |
|---|---|
| `>>SOURCE FORMAT` | free or fixed form, from the next line |
| `>>DEFINE` | a compilation variable, with a value or `AS PARAMETER` |
| `>>IF`, `>>ELSE`, `>>END-IF` | compile text or leave it out |
| `>>EVALUATE`, `>>WHEN`, `>>END-EVALUATE` | the same, by cases |
| `>>TURN` | turn exception checks on or off (chapter 15) |
| `>>PROPAGATE` | exceptions passed back to the caller (chapter 15) |
| `>>CALL-CONVENTION COBOL` | the one convention there is |
| `>>DISPLAY` | the compiler writes its operands to standard error |
| `>>LEAP-SECOND` | taken; the clock has no leap seconds either way |
| `>>REF-MOD-ZERO-LENGTH` | whether `(n:0)` is taken (chapter 6) |
| `>>PUSH`, `>>POP` | save and restore a directive's setting (2023) |
| `>>COBOL-WORDS` | rename, remove or add reserved words (2023) |
| `>>FLAG-14` | warn where 2014 and 2023 differ (2023) |
| `>>PAGE`, `>>LISTING` | no effect: s32-cobc writes no listing |

A variable that is `AS PARAMETER` takes the value given by `-D` on the
command line, and is not defined if there is none:

```{.cobol .run opts="-std=2002 -D LEVEL=2"}
       >>DEFINE LEVEL AS PARAMETER
       IDENTIFICATION DIVISION.
       PROGRAM-ID. LEVELS.
       PROCEDURE DIVISION.
       >>IF LEVEL IS DEFINED
       >>IF LEVEL > 1
           DISPLAY 'VERBOSE'
       >>END-IF
       >>ELSE
           DISPLAY 'NO LEVEL GIVEN'
       >>END-IF
           STOP RUN.
```

```{.output}
VERBOSE
```

## Messages

A message names the file and the line, then says what is wrong:

```
prog.cbl:4: error: 'nowhere' is not declared
```

An error in a statement or a data description is reported, and the
compile goes on after that sentence or entry, so one compile can
report several errors.  After the thirtieth it stops.  A program with
any error yields no output, and the command ends with status 1.  An
error elsewhere, in a division header or a paragraph of the
environment division, ends the compile where it is.  A warning does
not stop it, and is written in the same form with
`warning:` in place of `error:`.  Most warnings are asked for, by
`-warn-74` or `-warn-extensions`, and begin with a tag in brackets
that names the point (appendix C).  Many errors cite the rule of the
standard that the program breaks.
