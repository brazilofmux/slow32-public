# Calls and Programs

A run is made of programs that call one another.  This chapter covers
`CALL` and its parameters; how programs are put together, in one
source file, in several, or one inside another; the data they share;
programs that call themselves; the functions a program can write for
itself; and calls between COBOL and C.

## CALL

```
CALL {literal | identifier}
    [USING {[BY REFERENCE] item ... | BY CONTENT {item | literal} ...
            | BY VALUE {item | literal} ...} ...]
    [RETURNING item]
    [ON EXCEPTION statements] [NOT ON EXCEPTION statements]
[END-CALL]
```

The called program gets control, runs, and comes back with `GOBACK`
or `EXIT PROGRAM`; the caller goes on with the statement after the
`CALL`.  `STOP RUN` in any program ends the whole run.

The called program describes its parameters in its LINKAGE SECTION
and names them in its PROCEDURE DIVISION header, in the order the
caller lists its arguments:

```
LINKAGE SECTION.
01  parameter-1 ...
PROCEDURE DIVISION USING parameter-1 parameter-2 ...
```

Each argument is passed one of three ways:

`BY REFERENCE` (the default)
: the parameter *is* the caller's item: a change made to it is a
  change to the caller's item.

`BY CONTENT`
: the parameter is a copy, which the program may change without the
  caller seeing.  A literal is passed as its characters, a numeric
  literal as its digits, so it should be written at the size of the
  parameter: `BY CONTENT 0005` for a `PIC 9(4)` parameter.

`BY VALUE`
: an integer is passed as a value, as C passes one; for calls to C,
  and for parameters declared `BY VALUE`.

Nothing checks that an argument matches its parameter, except
through a prototype (below): the parameter describes whatever bytes
the argument has.

A program keeps its WORKING-STORAGE from one call to the next.
`CANCEL program` puts it back to its first state, values as their
`VALUE` clauses set them, for its next call.

```{.cobol .run}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. MAIN-PROG.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  PRICE               PIC 9(5)V99 VALUE 120.
       01  RATE                PIC V999 VALUE .175.
       01  TAX                 PIC 9(5)V99.
       01  PROG-NAME           PIC X(8) VALUE 'NO-SUCH'.
       PROCEDURE DIVISION.
           CALL 'ADD-TAX' USING PRICE BY CONTENT RATE
                                BY REFERENCE TAX.
           DISPLAY 'PRICE ' PRICE ' TAX ' TAX ' RATE ' RATE.
           CALL 'ADD-TAX' USING PRICE BY CONTENT RATE
                                BY REFERENCE TAX.
           DISPLAY 'PRICE ' PRICE ' TAX ' TAX ' RATE ' RATE.
           CANCEL 'ADD-TAX'.
           CALL 'ADD-TAX' USING PRICE BY CONTENT RATE
                                BY REFERENCE TAX.
           CALL PROG-NAME
               ON EXCEPTION
                   DISPLAY 'NO PROGRAM ' FUNCTION TRIM(PROG-NAME)
           END-CALL.
           STOP RUN.
       END PROGRAM MAIN-PROG.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. ADD-TAX.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  CALLS               PIC 99 VALUE 0.
       LINKAGE SECTION.
       01  AMOUNT              PIC 9(5)V99.
       01  TAX-RATE            PIC V999.
       01  TAX-OUT             PIC 9(5)V99.
       PROCEDURE DIVISION USING AMOUNT TAX-RATE TAX-OUT.
           ADD 1 TO CALLS.
           COMPUTE TAX-OUT ROUNDED = AMOUNT * TAX-RATE.
           ADD TAX-OUT TO AMOUNT.
           MOVE 0 TO TAX-RATE.
           DISPLAY 'CALL ' CALLS.
           GOBACK.
       END PROGRAM ADD-TAX.
```

```{.output}
CALL 01
PRICE 00141.00 TAX 00021.00 RATE .175
CALL 02
PRICE 00165.68 TAX 00024.68 RATE .175
CALL 01
NO PROGRAM NO-SUCH
```

The price grew at each call, being passed by reference, and the rate
did not change, being passed by content.  After the `CANCEL` the count
started again.

## Putting programs together

A source file may hold several programs, one after another, each
closed by `END PROGRAM name`.  Separately compiled programs are named
together to the driver, the main program first:

```
s32cob main.cbl tax.cbl report.cbl -o payroll.s32x
```

Either way the run starts at the first program, and every program is
linked into the one executable: there is no loading of programs at run
time.  A `CALL` of a literal with no `ON EXCEPTION` phrase is resolved
by the linker, and a program that is not there is a link error.  A
`CALL` of an identifier, or of a literal with `ON EXCEPTION`, looks the
name up when it runs, and takes the `ON EXCEPTION` phrase if no such
program was linked; without the phrase the run ends.  Names are
compared without regard to case.

### Nested programs

A program can contain others, written before its own `END PROGRAM`.
A contained program can be called only by the program that contains
it, unless it says `IS COMMON`, when the other programs inside the
same container can call it too.  Data described `GLOBAL` in a program
can be used by every program it contains, without being passed.

`IS INITIAL` on a program makes every call start it afresh, as if it
had been cancelled.  `IS RECURSIVE` lets a program call itself; its
LOCAL-STORAGE SECTION is then made anew for each call, while
WORKING-STORAGE stays one copy for all of them.  `RECURSIVE` and
LOCAL-STORAGE are COBOL 2002.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. OUTER.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  TOTAL               PIC 9(4) VALUE 0 GLOBAL.
       01  N                   PIC 99.
       01  RESULT              PIC 9(6).
       PROCEDURE DIVISION.
           CALL 'COUNTER'. CALL 'COUNTER'.
           CALL 'FRESH'. CALL 'FRESH'.
           CALL 'ADDER' USING BY CONTENT 0005.
           CALL 'ADDER' USING BY CONTENT 0007.
           DISPLAY 'TOTAL ' TOTAL.
           MOVE 6 TO N.
           CALL 'FACT' USING BY CONTENT N BY REFERENCE RESULT.
           DISPLAY '6! = ' RESULT.
           STOP RUN.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. COUNTER.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  TIMES-CALLED        PIC 9 VALUE 0.
       PROCEDURE DIVISION.
           ADD 1 TO TIMES-CALLED.
           DISPLAY 'COUNTER ' TIMES-CALLED.
       END PROGRAM COUNTER.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. FRESH IS INITIAL.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  TIMES-CALLED        PIC 9 VALUE 0.
       PROCEDURE DIVISION.
           ADD 1 TO TIMES-CALLED.
           DISPLAY 'FRESH ' TIMES-CALLED.
       END PROGRAM FRESH.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. ADDER IS COMMON.
       DATA DIVISION.
       LINKAGE SECTION.
       01  AMT                 PIC 9(4).
       PROCEDURE DIVISION USING AMT.
           ADD AMT TO TOTAL.
       END PROGRAM ADDER.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACT IS RECURSIVE.
       DATA DIVISION.
       LOCAL-STORAGE SECTION.
       01  K                   PIC 99.
       01  SUB-RESULT          PIC 9(6).
       LINKAGE SECTION.
       01  FN                  PIC 99.
       01  FR                  PIC 9(6).
       PROCEDURE DIVISION USING FN FR.
           IF FN < 2
               MOVE 1 TO FR
           ELSE
               COMPUTE K = FN - 1
               CALL 'FACT' USING BY CONTENT K BY REFERENCE SUB-RESULT
               COMPUTE FR = FN * SUB-RESULT
           END-IF.
       END PROGRAM FACT.
       END PROGRAM OUTER.
```

```{.output}
COUNTER 1
COUNTER 2
FRESH 1
FRESH 1
TOTAL 0012
6! = 000720
```

A contained program's `GOBACK` is implied at the end of its
procedure division.  GnuCOBOL refuses a LOCAL-STORAGE SECTION in a
contained program; the standard does not.

### EXTERNAL data

An item described `EXTERNAL` in WORKING-STORAGE is one item for the
whole run: every program that describes an item of that name
`EXTERNAL` shares it, wherever it was compiled.  The descriptions
should agree.  A file can be `EXTERNAL` too, by the same clause in its
FD, so that programs share one open file.

```{.file name="tally.cbl"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TALLY-UP.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  RUN-TOTALS EXTERNAL.
           05  ITEMS-SEEN      PIC 9(4).
           05  LAST-ITEM       PIC X(10).
       LINKAGE SECTION.
       01  ITEM-NAME           PIC X(10).
       PROCEDURE DIVISION USING ITEM-NAME.
           ADD 1 TO ITEMS-SEEN.
           MOVE ITEM-NAME TO LAST-ITEM.
           GOBACK.
```

```{.cobol .run opts="tally.cbl"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SHOP.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  RUN-TOTALS EXTERNAL.
           05  ITEMS-SEEN      PIC 9(4).
           05  LAST-ITEM       PIC X(10).
       01  ITEM                PIC X(10).
       PROCEDURE DIVISION.
           MOVE 0 TO ITEMS-SEEN.
           MOVE 'APPLES' TO ITEM.
           CALL 'TALLY-UP' USING ITEM.
           MOVE 'PEARS' TO ITEM.
           CALL 'TALLY-UP' USING ITEM.
           DISPLAY ITEMS-SEEN ' ITEMS, THE LAST '
               FUNCTION TRIM(LAST-ITEM).
           STOP RUN.
```

```{.output}
0002 ITEMS, THE LAST PEARS
```

Here the second program is in a file of its own, compiled with the
first: `s32cob shop.cbl tally.cbl`.

## COBOL 2002 parameters

COBOL 2002 added these to the PROCEDURE DIVISION header and to `CALL`:

- `OPTIONAL` before a parameter lets the caller leave it out, either
  by writing `OMITTED` in its place or by passing fewer arguments.
  `IF parameter IS OMITTED` tells which.  Using an omitted parameter
  any other way raises `EC-PROGRAM-ARG-OMITTED` when that is checked.
- `RETURNING item` in the header names an item, described in the
  LINKAGE SECTION, that the program returns; the caller's `CALL ...
  RETURNING` receives it.  Its value when the program starts is not
  defined, so the program should set all of it.
- `BY VALUE` in the header declares a numeric parameter that is
  passed as a value.
- A program may have up to 32 parameters, and a `CALL` 16 arguments.

### User-defined functions

A function is a program that returns a value and is used in an
expression, as the intrinsic functions are:

```
IDENTIFICATION DIVISION.
FUNCTION-ID. function-name.
...
PROCEDURE DIVISION [USING parameter ...] RETURNING result.
...
END FUNCTION function-name.
```

A program that uses it names it in its REPOSITORY paragraph, and then
writes it like an intrinsic function, with or without the word
`FUNCTION`.  The function's definition comes earlier in the same
source file, or its compilation leaves a description of it,
`name.s32fn`, beside its output, where a later compilation finds it.
Arguments are converted to the parameters' descriptions, as `COMPUTE`
or `MOVE` would convert them, so a function takes any numeric
expression for a numeric parameter.

```{.cobol .run opts="-std=2002"}
       IDENTIFICATION DIVISION.
       FUNCTION-ID. CIRCLE-AREA.
       DATA DIVISION.
       LINKAGE SECTION.
       01  RADIUS              PIC 9(3)V99.
       01  AREA-OUT            PIC 9(7)V99.
       PROCEDURE DIVISION USING RADIUS RETURNING AREA-OUT.
           COMPUTE AREA-OUT ROUNDED = FUNCTION PI * RADIUS ** 2.
       END FUNCTION CIRCLE-AREA.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. MAIN-2002.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       REPOSITORY.
           FUNCTION CIRCLE-AREA.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  R                   PIC 9(3)V99 VALUE 2.5.
       01  ANSWER              PIC X(20).
       01  WHO-NAME            PIC X(10).
       PROCEDURE DIVISION.
           DISPLAY 'AREA ' CIRCLE-AREA(R).
           DISPLAY 'AREA ' FUNCTION CIRCLE-AREA(R * 4).
           MOVE 'GRACE' TO WHO-NAME.
           CALL 'GREET' USING WHO-NAME OMITTED RETURNING ANSWER.
           DISPLAY FUNCTION TRIM(ANSWER).
           MOVE 'ALAN' TO WHO-NAME.
           CALL 'GREET' USING WHO-NAME 3 RETURNING ANSWER.
           DISPLAY FUNCTION TRIM(ANSWER).
           MOVE 'ADA' TO WHO-NAME.
           CALL 'GREET' USING WHO-NAME RETURNING ANSWER.
           DISPLAY FUNCTION TRIM(ANSWER).
           STOP RUN.
       END PROGRAM MAIN-2002.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. GREET.
       DATA DIVISION.
       LINKAGE SECTION.
       01  WHO                 PIC X(10).
       01  TIMES-N             PIC 9.
       01  REPLY               PIC X(20).
       PROCEDURE DIVISION USING WHO OPTIONAL TIMES-N
                          RETURNING REPLY.
           MOVE SPACES TO REPLY.
           IF TIMES-N IS OMITTED
               STRING 'HELLO, ' DELIMITED BY SIZE
                      WHO DELIMITED BY SPACE INTO REPLY
           ELSE
               STRING 'HELLO X' TIMES-N ', ' DELIMITED BY SIZE
                      WHO DELIMITED BY SPACE INTO REPLY
           END-IF.
           GOBACK.
       END PROGRAM GREET.
```

```{.output}
AREA 0000019.63
AREA 0000314.16
HELLO, GRACE
HELLO X3, ALAN
HELLO, ADA
```

The first program in the file is a function, so the run starts at the
first *program*, MAIN-2002.

### Prototypes

A program or function can also be described without its body, by a
*prototype*: `PROGRAM-ID. name IS PROTOTYPE.` or `FUNCTION-ID. name IS
PROTOTYPE.`, with its LINKAGE SECTION and PROCEDURE DIVISION header
and nothing more.  With a prototype in the source, or a `.s32pg` or
`.s32fn` description from the program's own compilation, named in the
REPOSITORY, a `CALL` of the program is checked: the number of
arguments, each one's description, and BY VALUE against BY
REFERENCE, and arguments by content or value are converted to the
parameters' descriptions.  `AS literal` gives a program or function an
external name other than its own.

## Calling C

A program written in C is called like any other, by the name C gives
it.  In the source tree, `cobol/compile.sh prog.cbl util.c` compiles
the C file with the SLOW-32 C compiler and links it in.  The
`slow32:cobol` container image has no C compiler: there the C part is
compiled to an object elsewhere and the object named to the driver,
`s32cob prog.cbl util.s32o`.  The two share the C calling convention:

- `BY REFERENCE` and `BY CONTENT` pass a pointer to the item's first
  byte; the C side gets no length, so pass one.
- `BY VALUE` passes an integer, a C `int`.
- `RETURNING item` takes the C function's `int` result into an integer
  item; `USAGE COMP-5` or `BINARY` holds it as C does.  With an item
  of another kind, a `PIC X` say, the run stops with a message.
- COBOL text is not terminated by a zero byte, and is padded with
  spaces.

```{.file name="count.c"}
/* COBOL passes BY REFERENCE as a pointer, BY VALUE as an int */
int c_count(const char *text, int len, int ch)
{
    int n = 0;
    for (int i = 0; i < len; i++) if (text[i] == ch) n++;
    return n;
}
void c_upper(char *text, int len)
{
    for (int i = 0; i < len; i++)
        if (text[i] >= 'a' && text[i] <= 'z') text[i] -= 32;
}
```

```{.cobol .run opts="count.c"}
       IDENTIFICATION DIVISION.
       PROGRAM-ID. USE-C.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  LINE-TEXT           PIC X(30)
                               VALUE 'the cat sat on the mat'.
       01  HOW-MANY            PIC S9(9) COMP-5.
       PROCEDURE DIVISION.
           CALL 'c_count' USING LINE-TEXT
                                BY VALUE LENGTH OF LINE-TEXT
                                BY VALUE 116
                          RETURNING HOW-MANY.
           DISPLAY 'T OCCURS ' HOW-MANY ' TIMES'.
           CALL 'c_upper' USING LINE-TEXT
                                BY VALUE LENGTH OF LINE-TEXT.
           DISPLAY FUNCTION TRIM(LINE-TEXT).
           STOP RUN.
```

```{.output}
T OCCURS +0000000005 TIMES
THE CAT SAT ON THE MAT
```

116 is the code of `t`.  A C program can call a COBOL program the same
way, by its name in lower case, with pointers to its parameters:
`greet(name)` calls `PROGRAM-ID. GREET` with `name` as its first
parameter.
