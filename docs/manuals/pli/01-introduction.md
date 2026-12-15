# pli, the standard and IBM

pli compiles Subset G, and much of IBM's PL/I beyond it.  This chapter
is for the programmer who brings PL/I from elsewhere, most likely from
one of IBM's compilers, and wants to know what changes.  Most programs
mean the same.  The differences fall into five groups:

1. Where IBM departs from the standard, pli follows the standard.  The
   most important case is the defaults a declaration gets (section
   1.1).
2. Some arithmetic and some built-in functions give the standard's
   results, not IBM's (section 1.3).
3. SLOW-32 is not System/370: its characters are ASCII, its floating
   point IEEE, its words little-endian, and its files the host's
   (section 1.5).
4. A little of IBM's language is not taken: multitasking, and the
   linkage to assembler routines (section 1.6).
5. Much of IBM's language beyond G is taken, and `--strict` refuses
   all of it (sections 1.7 and 1.8).

## Declarations and their defaults

**This is the difference most likely to change a program's results.**
When a declaration does not give every attribute, the standard fills
in the rest by its own rule (G 4.5.5.3).  That rule is not IBM's:

| Declared | IBM's compilers | pli |
|---|---|---|
| `FIXED` | FIXED DECIMAL(5,0) | FIXED BINARY(15) |
| `BINARY` | FLOAT BINARY(21) | FIXED BINARY(15) |
| `DECIMAL` | FLOAT DECIMAL(6) | FIXED DECIMAL(5,0) |
| `DECIMAL(14)` | FLOAT DECIMAL(14) | FIXED DECIMAL(14,0) |
| `FLOAT` | FLOAT DECIMAL(6) | FLOAT BINARY(21) |
| `FIXED BINARY` | FIXED BINARY(15) | FIXED BINARY(15) |
| `FLOAT DECIMAL` | FLOAT DECIMAL(6) | FLOAT DECIMAL(6) |

When a declaration gives a base but no scale, G makes the scale FIXED;
when it gives a scale but no base, G makes the base BINARY.  IBM's
compilers fill in the other way round.  The precisions, once base and
scale are settled, are PL/I (F)'s: 15 binary digits, 5 decimal digits,
21 and 6 for FLOAT.  Assigned 2.75, the first four of these keep only
the integer, where under IBM's compilers all but `FIXED` would keep
2.75:

```{.pli .body .run}
   DECLARE (A FIXED, B BINARY, C DECIMAL, D DECIMAL(14),
            E FLOAT);
   A = 2.75; B = 2.75; C = 2.75; D = 2.75; E = 2.75;
   PUT LIST(A, B, C);
   PUT SKIP LIST(D, E);
```

```{.output}
        2                       2                      2
                2        2.750000E+00
```

A program is safe under every compiler if each arithmetic declaration
gives both its base and its scale:

```{.pli .run}
SAFE: PROCEDURE OPTIONS(MAIN);
   DECLARE COUNT  FIXED BINARY(15),
           AMOUNT FIXED DECIMAL(9,2),
           RATE   FLOAT DECIMAL(6);
   COUNT = 1;
   AMOUNT = 12.50;
   RATE = 0.05;
   PUT LIST(COUNT, AMOUNT, RATE);
END SAFE;
```

```{.output}
        1                      12.50             5.00000E-02
```

The maximum precisions are PL/I (F)'s too: FIXED BINARY 31, FIXED
DECIMAL 15, FLOAT BINARY 53, FLOAT DECIMAL 16.  A precision past them
is refused, not reduced:

```{.pli .body .refuse expect="FIXED DECIMAL(16) is outside 1 to 15"}
   DECLARE BIG FIXED DECIMAL(16);
```

### Names used and not declared

The standard requires every name to be declared.  A name used but not
declared is declared implicitly, as IBM's compilers do it: by its
first letter, I to N FIXED BINARY(15), any other letter FLOAT
DECIMAL(6).  pli takes the program, with a warning for each such name,
and its exit status is still 0:

```{.pli .warn expect="I is not declared: FIXED BINARY(15)"}
IMPL: PROCEDURE OPTIONS(MAIN);
   DO I = 1 TO 3;
      PUT SKIP LIST(I);
   END;
END IMPL;
```

A name that is CALLed, or used with arguments, and not declared is an
EXTERNAL ENTRY, as in IBM's compilers.  The name of a built-in
function written without its parentheses (`DATE`, `NULL`, `ONCODE`)
is that built-in, with a warning.  G wants `DATE()` or `DECLARE DATE
BUILTIN`; either form compiles without a message:

```{.pli .compile}
DAY: PROCEDURE OPTIONS(MAIN);
   DECLARE TIME BUILTIN;
   PUT SKIP LIST(DATE(), TIME);
END DAY;
```

## Structure layout

pli lays out structures as IBM's compilers do, by the structure-mapping
algorithm of GC28-8201, so that a record written by a PL/I (F) program
has the same offsets when pli reads it.  The algorithm shifts a
structure's start within its doubleword so that its members need as
little padding as possible, packs an UNALIGNED structure's members to
the byte, and its bit strings to the bit (pli's tests `p10/structmap`
and `bitpack` are held to PL/I (F)'s run):

| Declared | Offsets under both |
|---|---|
| `1 S, 2 C CHAR(1), 2 W FIXED BIN(31), 2 H FIXED BIN(15)` | W 1, H 5 |
| `1 S UNALIGNED, 2 C CHAR(1), 2 W FIXED BIN(31), 2 B BIT(3)` | W 1, B 5 |
| `1 S, 2 W FIXED BIN(31), 2 C CHAR(1)` | C 4 |
| `1 S UNALIGNED, 2 B BIT(3), 2 B2 BIT(4), 2 C CHAR(1)` | B and B2 in byte 0, C 1 |

The offsets are the same; the bytes at them are not, where a member is
binary or floating point (section 1.5).  A `CHARACTER(n) VARYING`
member takes n+2 bytes, its current length in a halfword before the
characters, as in IBM's later compilers; PL/I (F) keeps the length
outside the structure.

## Arithmetic

### Binary with decimal

When one operand is FIXED BINARY and the other FIXED DECIMAL with a
fraction, IBM's compilers convert the decimal operand to binary, and
the fraction is approximated.  The standard computes in decimal (G
9.2.3.1):

```{.pli .body .run}
   DECLARE I FIXED BINARY(15) INITIAL(7);
   PUT LIST(I + 0.5);
```

```{.output}
        7.5
```

PL/I (F) prints `7.50` for this.  Products of a decimal with a
fraction and a binary integer differ in the same way.

### Functions and their results

| Built-in | PL/I (F) | pli (the standard) |
|---|---|---|
| `MOD(17, -5)` | 2 | -3: the result takes the divisor's sign (G 9.5.4.49) |
| `MOD(7.5, -2)` | 1.5 | -0.5 |
| `ROUND(12345.67, 1)` | keeps the argument's scale: 12345.70 | the scale is the second argument: 12345.7 (G 9.5.4.61) |
| `SUM` of a FIXED array | FLOAT | FIXED, at the greatest precision (G 9.5.4.72) |
| `FLOAT(5)` | FLOAT DECIMAL(6) | the converted precision of 5 (G 9.5.4.32) |
| `LENGTH`, `INDEX`, `LBOUND`, `HBOUND`, `DIM` | FIXED BINARY(15) | FIXED BINARY(31) |
| `ALLOCATION(x)` | BIT(1), whether there is a generation | FIXED BINARY(31), how many there are |

```{.pli .body .run}
   PUT LIST(MOD(17, -5), MOD(7.5, -2), ROUND(12345.67, 1));
```

```{.output}
  -3                     -0.5                      12345.7
```

The standard leaves the precision of LENGTH, INDEX and the bound
built-ins to the implementation (G 1.5.2, item 19), and the only
visible effect of pli's wider one is a wider field when it is printed.
ALLOCATION is IBM's, not the standard's; pli counts the generations,
as PL/I for MVS & VM does.

### Division of binary integers

G does not let `/` divide one FIXED BINARY value by another (G
9.4.2.5): it wants DIVIDE, which says the result's precision, or MOD.
IBM's compilers allow it, with a scaled FIXED BINARY result, and pli
takes it as they do, but refuses it under `--strict`:

```{.pli .body .run}
   DECLARE (I, J) FIXED BINARY(15);
   I = 7; J = 2;
   PUT LIST(I / J, DIVIDE(I, J, 15));
```

```{.output}
       3.50000                  3
```

### Overflow

FIXEDOVERFLOW is raised for a FIXED DECIMAL result with more digits
than its precision allows (ONCODE 310).  A FIXED BINARY result past 31
bits wraps around, as the machine's word does, and raises nothing; the
standard makes the condition optional for that case:

```{.pli .body .run}
   DECLARE W FIXED BINARY(31) INITIAL(2147483647);
   W = W + 1;
   PUT LIST(W);
```

```{.output}
   -2147483648
```

### An array assigned a value that reads it

When an array is assigned an expression with no array in it, the
standard computes the value once and assigns it to every element (G
7.6.3).  PL/I (F) computes it again for each element, so when the
expression reads the array, the later elements see the earlier ones'
new values:

```{.pli .body .run}
   DECLARE D(3) FIXED BINARY(31) INITIAL(1, 2, 3);
   D = D(1) * 10 + 1;
   PUT LIST(D);
```

```{.output}
            11                      11                      11
```

PL/I (F) prints 11, 111 and 111.  An expression with an array in it,
such as `D = D / D(1)`, is computed element by element under both.

## Procedures and calls

PL/I (F) gives a function call the attributes the function's *name*
has by default, unless an ENTRY declaration with RETURNS is in scope.
A function named `ITEMS` that returns CHARACTER is called as if it
returned FIXED BINARY(15), by the letter I, and PL/I (F) prints
garbage (its message IEM0567I).  pli gives every call the procedure's
own RETURNS (G 2.4.13).

In the same way, PL/I (F) passes an argument to an internal procedure
as it is: `CALL WORK(4)` passes a FIXED DECIMAL(1) 4 to a parameter
declared FIXED BINARY.  pli converts the argument to the parameter's
attributes, through a dummy argument (G 6.4.7.1.2):

```{.pli .run}
CALLS: PROCEDURE OPTIONS(MAIN);
   PUT LIST(ITEMS(3));
ITEMS: PROCEDURE(N) RETURNS(CHARACTER(20) VARYING);
   DECLARE N FIXED BINARY(15);
   RETURN('ITEMS: ' || CHARACTER(N));
END ITEMS;
END CALLS;
```

```{.output}
ITEMS:         3
```

For an external procedure, which is compiled separately, declare it
`ENTRY(...) RETURNS(...)` in the calling program, as PL/I (F) also
requires.

## SLOW-32 is not System/370

PL/I was made for the System/360, and some of what a PL/I program sees
is the machine's.  The language is the same on SLOW-32; these are not.

**Characters are ASCII.**  The collating sequence is the character
codes' (G 1.5.2, item 14), so digits come before letters and upper
case before lower, where EBCDIC has both the other way round.  A
program that sorts, or compares strings with `<` and `>`, may give a
different order than on the mainframe:

```{.pli .body .run}
   IF '1' < 'A' THEN PUT SKIP LIST('DIGITS FIRST');
   IF 'a' > 'A' THEN PUT SKIP LIST('LOWER AFTER UPPER');
   PUT SKIP LIST(UNSPEC('A'));
```

```{.output}

DIGITS FIRST
LOWER AFTER UPPER
'01000001'B
```

(The first line of output is empty: `PUT SKIP` before anything is
printed begins a new line, as on IBM's printer files.)

**Floating point is IEEE**, single precision for FLOAT BINARY up to 21
and FLOAT DECIMAL up to 6, double above that; System/370's is
hexadecimal.  The values computed are not PL/I (F)'s, and OVERFLOW
comes past about 3.4E+38 for a short float and 1.8E+308 for a long
one, not at 7.2E+75.  A value converted to decimal digits is rounded, as the
standard requires (G 9.6.1.6); PL/I (F) truncates:

```{.pli .body .run}
   DECLARE X FLOAT DECIMAL(6), Y FLOAT DECIMAL(16);
   X = 1; X = X / 3; Y = 1; Y = Y / 3;
   PUT SKIP LIST(X, Y);
   X = 0.0025;
   PUT SKIP LIST(X);
```

```{.output}

 3.33333E-01             3.333333333333333E-01
 2.50000E-03
```

**Words are little-endian.**  FIXED BINARY(31) is a word, as on
System/370, but its low-order byte comes first, and UNSPEC, which
gives storage as it lies in memory, shows it so:

```{.pli .body .run}
   DECLARE W FIXED BINARY(31) INITIAL(1);
   PUT LIST(UNSPEC(W));
```

```{.output}
'00000001000000000000000000000000'B
```

Packed decimal, characters and bit strings lie in memory as they do
on System/370.  A binary or floating-point field in a record written
on the mainframe must be converted before pli's program reads it.

**Files are the host's.**  A file's title names a host file, and
SYSPRINT and SYSIN are standard output and input; the DD statements of
MVS become environment variables (chapter 9).  The operator is
standard error: DISPLAY writes its message there.

**A program ends with an exit status**: 0, or the value it gave
PLIRETC, or 1 after an error with no ON-unit (section 1.7, chapter
14).

## What pli does not take

These parts of IBM's PL/I are refused by name.  A program that uses
them needs changes before pli compiles it.

| IBM's PL/I | In pli |
|---|---|
| Multitasking: `CALL` with TASK, EVENT or PRIORITY; the TASK attribute; the PRIORITY built-in | refused, and not planned: one program in the CBT tape's 908 attaches a task, and none of Rosetta Code's 508 |
| `ENTRY OPTIONS(ASSEMBLER)`, INTER and RETCODE | refused: they are MVS's linkage, which PLI370 takes |
| FETCH and RELEASE | refused: a SLOW-32 program is linked whole |
| The built-ins ONLOC, ONCOUNT and PRIORITY | refused: declare an ENTRY if the name is a procedure of yours |

```{.pli .body .refuse expect="ONLOC is PL/I (F)'s built-in"}
   PUT SKIP LIST(ONLOC());
```

Some of IBM's facilities are taken but work differently, since a
SLOW-32 program is one task: a record statement's EVENT option does
its input or output at once, and WAIT on an event nothing will
complete is ERROR, ONCODE 3900, as under PL/I (F); DELAY waits on the
host's clock; and a dump (PLIDUMP) is what the run time knows, not
storage (chapter 11).

## Conditions

Conditions are raised where PL/I (F) raises them, with PL/I (F)'s
ONCODE values (GC28-8201, Section H).  A condition with no ON-unit
writes its comment on standard error, in pli's own words, with the
source line:

```{.pli .body .run status="1" stderr="pli: ZERODIVIDE condition raised at line 5 (ONCODE 320)"}
   DECLARE (A, B) FIXED BINARY(31);
   A = 1; B = 0;
   PUT LIST('BEFORE');
   A = A / B;
   PUT LIST('AFTER');
```

```{.output}
BEFORE
```

After the comment come ERROR, then FINISH, and the program ends with
exit status 1.  (The line is 5 because the example is the body of a
procedure whose first line is its PROCEDURE statement.)  An ON-unit
for ERROR that returns normally is an error in the standard (G 6.5.3);
pli says so and ends the program.  Chapter 8 has the rest.

## What pli takes beyond the standard

The standard is from 1987, PL/I (F) from 1966, and the programs that
matter were written for IBM's compilers between and after.  pli takes:

- **Subset G's own language**: SELECT, LEAVE, DO WHILE and UNTIL, DO
  LOOP, ENTRY variables, UNION, `RETURNS(CHARACTER(*))`, BASED
  variables with extents given by expressions, and the 1987
  built-ins: TRIM, SEARCH, VERIFY with a starting position, TALLY,
  and the others.
- **IBM's language**, for programs written for it: the preprocessor
  (%DECLARE, %IF, %DO, %PROCEDURE), the DEFAULT statement, GENERIC,
  DO FOREVER and REPEAT, ITERATE, several specifications in one DO,
  PUT and GET DATA, CONTROLLED storage, LIKE, assignment BY NAME, the
  ENTRY statement, several procedures in one source, COMPLEX data,
  character-string and floating-point pictures, the checkout
  conditions SUBSCRIPTRANGE, STRINGRANGE, STRINGSIZE and CHECK, and
  condition prefixes on any statement.
- **IBM's services**, as far as they mean something on SLOW-32:
  PLIRETC and PLIRETV for the exit status, DISPLAY, DELAY, EVENT and
  WAIT, the sort interface (IHESRTA and its siblings, PLISRTA), and
  the dump calls.

None of it changes what a Subset G program means.  Where IBM's rule
and G's disagree, as in the defaults of section 1.1, a program gets
G's rule whether it uses IBM's language or not.

## Keeping a program to the standard

`--strict` (on pli, compile.sh and s32pli) refuses everything pli
takes that is not Subset G, each refusal giving the section of the
standard that leaves it out.  With it, a program that compiles is a
Subset G program.  Without it, each of these compiles:

```{.pli .body .refuse opts="--strict" expect="DO FOREVER is not Subset G"}
   DO FOREVER;
      LEAVE;
   END;
```

```{.pli .body .refuse opts="--strict" expect="CONTROLLED is IBM's, not Subset G"}
   DECLARE STACK FIXED BINARY(31) CONTROLLED;
   ALLOCATE STACK;
   FREE STACK;
```

```{.pli .body .refuse opts="--strict" expect="I is not declared (G App. D.5.2)"}
   I = 1;
```
