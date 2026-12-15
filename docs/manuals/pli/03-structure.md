# Program structure

This chapter covers how a program is written: its characters, names,
constants and comments, its statements, and the blocks and procedures
that hold them.  The rules are Subset G's (G chapters 2 and 3), with
IBM's additions where programs written for IBM's compilers need them.

## Characters

A source is ASCII text.  Outside strings, lower-case letters are taken
as their upper-case equivalents, so `total`, `Total` and `TOTAL` are
one name.  Blanks, tabs and line ends separate the parts of a
statement and are otherwise of no account.

The letters are A to Z and the three extralingual characters `$`, `#`
and `@`, as in PL/I (F).  The digits are 0 to 9, and the break
character `_` may appear in a name after its first character.

The operators, with the other spellings pli takes:

Operator                  Meaning                 Also written
------------------------  ----------------------  --------------------
`+ - * /`                 arithmetic
`**`                      exponentiation
`||`                      concatenation           `!!`
`^`                       not                     `~`, `¬`
`&`                       and
`|`                       or                      `!`, `¦`
`= ^= < <= > >= ^< ^>`    comparison              `~` or `¬` for `^`
`->`                      locator qualification

On System/370, NOT and OR are single EBCDIC characters that show as
`¬` or `^`, and `|` or `¦`, by the code page.  ASCII has `^` and `|`,
and pli also takes `¬` and `¦` written in UTF-8, so that a program
moved from the mainframe in any of its spellings reads the same:

```{.pli .body .run}
   DECLARE (A, B) BIT(1), (S, T) CHARACTER(2);
   A = '1'B; B = '0'B; S = 'AB'; T = 'CD';
   PUT SKIP LIST(S || T, S !! T);
   PUT SKIP LIST(^A, ¬A);
   PUT SKIP LIST(A ¦ B, 1 ~= 2);
```

```{.output}

ABCD                    ABCD
'0'B                    '0'B
'1'B                    '1'B
```

PL/I (F)'s 48-character set, which spells the operators as words
(`GT`, `CAT`, `NOT`), is not read.

Inside a string any character may be written, and a string holds
bytes: a character of UTF-8 past ASCII is two bytes or more of it, and
counts so in LENGTH and SUBSTR.  Outside a string, a character PL/I
does not have is refused.

```{.pli .body .run}
   PUT LIST(LENGTH('café'), 'café');
```

```{.output}
             5          café
```

## Names

A name (an identifier) begins with a letter and goes on with letters,
digits and `_`.  A name may be of any length, and every character
counts; external names too are linked whole (section 2.2).

PL/I's keywords are not reserved.  A program may name a variable `IF`
or `END` if it wishes, and pli tells the keyword from the name by
where it stands:

```{.pli .run}
KEYS: PROCEDURE OPTIONS(MAIN);
   DECLARE (IF, THEN) FIXED BINARY(15);
   IF = 1;
   THEN = 1;
   IF IF = THEN THEN THEN = 2;
   PUT LIST(IF, THEN);
END KEYS;
```

```{.output}
        1                       2
```

Doing so is legal, not wise.

Many keywords have abbreviations, all PL/I (F)'s:

| Keyword | Abbreviation | Keyword | Abbreviation |
|---|---|---|---|
| ALLOCATE | ALLOC | EXTERNAL | EXT |
| AUTOMATIC | AUTO | INITIAL | INIT |
| BINARY | BIN | INTERNAL | INT |
| BUFFERED | BUF | NONVARYING | NONVAR |
| CHARACTER | CHAR | PARAMETER | PARM |
| COMPLEX | CPLX | PICTURE | PIC |
| DECIMAL | DEC | POINTER | PTR |
| DECLARE | DCL | POSITION | POS |
| DEFAULT | DFT | PRECISION | PREC |
| DEFINED | DEF | PROCEDURE | PROC |
| DESCRIPTORS | DESC | SEQUENTIAL | SEQL |
| DIMENSION | DIM | UNALIGNED | UNAL |
| ENVIRONMENT | ENV | UNBUFFERED | UNBUF |
| EXCLUSIVE | EXCL | VARYING | VAR |

Condition names have theirs too, listed in chapter 8.

## Constants

| Kind | Examples | Its type |
|---|---|---|
| decimal fixed-point | `12`, `3.14159`, `.5` | FIXED DECIMAL, of the digits written |
| decimal floating-point | `1E0`, `6.02E+23`, `1.5E-3` | FLOAT DECIMAL, of the digits of the mantissa |
| binary fixed-point | `101B` | FIXED BINARY, of the digits written |
| imaginary | `2I`, `1.5E3I`, `101BI` | COMPLEX, its real part 0, the rest as without the I |
| character string | `'ABC'`, `'IT''S'`, `''` | CHARACTER, of the length written |
| bit string | `'1010'B`, `''B` | BIT, of the length written |

A quote in a character string is written twice.  Only the single
quote encloses a string; the double quote is an ordinary character.

A string may have a repetition factor, IBM's form: `(3)'AB'` is
`'ABABAB'` and `(8)'0'B` is eight zero bits.  The factor is an integer
constant directly before the string:

```{.pli .body .run}
   PUT LIST((3)'AB', (8)'0'B);
   PUT SKIP LIST(101B, 'IT''S');
```

```{.output}
ABABAB                  '00000000'B
    5                   IT'S
```

PL/I (F)'s binary constants with a fraction or an exponent, `1.1B` and
`1.1E2B`, are taken too (chapter 4).  The hexadecimal strings of IBM's
later compilers, `'C1'X`, and their bit strings in other radixes,
`'F'B4`, are not:

```{.pli .body .refuse expect="a string in hexadecimal or another radix"}
   PUT LIST('C1'X);
```

## Comments

A comment begins with `/*` and ends with the next `*/`.  It can stand
wherever a blank can, and can span lines.  Comments do not nest: the
first `*/` ends the comment, whatever came before it:

```{.pli .run}
NOTES: PROCEDURE OPTIONS(MAIN);
   /* A comment, which may run on
      over several lines. */
   DECLARE N FIXED BINARY(15);   /* or end a line */
   /* /* not a nested comment */ N = 1;
   PUT LIST(N);
END NOTES;
```

```{.output}
        1
```

## Statements

A statement ends with a semicolon.  It may have labels before it, and
a condition prefix, each followed by a colon:

```
   (SIZE): TOTAL = TOTAL + AMOUNT;
   AGAIN: GET LIST(N);
```

A statement may have several labels, and an element of a LABEL array
can be a label, IBM's forms:

```{.pli .run}
LABELS: PROCEDURE OPTIONS(MAIN);
   DECLARE STEP(2) LABEL, K FIXED BINARY(15);
   K = 2;
   GO TO STEP(K);
STEP(1): PUT LIST('ONE');
   GO TO DONE;
STEP(2): TWO: PUT LIST('TWO');
DONE: ;
END LABELS;
```

```{.output}
TWO
```

A semicolon alone is a null statement.

A condition prefix holds for its statement alone, or for the whole
block on a PROCEDURE or BEGIN statement.  It may not be on a DECLARE,
DEFAULT, ENTRY, FORMAT or END statement:

```{.pli .body .refuse expect="a condition prefix is not on a DECLARE"}
   (NOZERODIVIDE): DECLARE X FIXED BINARY(15);
```

PL/I (F) wants the prefix before the labels, and ignores one written
after them.  pli takes either order.

## Groups and blocks

A **group** is a DO or SELECT statement, the statements after it, and
the END that closes it.  A **block** is a PROCEDURE or a BEGIN
statement, the statements after it, and its END.  A block has its own
declarations; a group does not.

Each END closes exactly one group or block.  An END with a label names
the group or block it closes, and pli refuses it if the label names
another.  PL/I (F) let one labelled END close several groups at once
(multiple closure); pli does not:

```{.pli .refuse expect="does not close the group or block"}
EX: PROCEDURE OPTIONS(MAIN);
   DECLARE (I, J) FIXED BINARY(15);
   DO I = 1 TO 2;
      DO J = 1 TO 2;
END EX;
```

### Procedures

A program is one or more external procedures.  The one that runs
first has `OPTIONS(MAIN)`.  A procedure written inside another is an
internal procedure, known only within the procedure that holds it.
An internal procedure may be written anywhere among its container's
statements: control passes around it, not into it.

A procedure that is called while it is already active must be
declared RECURSIVE (G 6.3.1):

```{.pli .run}
FACT: PROCEDURE OPTIONS(MAIN);
   PUT LIST(F(10));
F: PROCEDURE(N) RETURNS(FIXED BINARY(31)) RECURSIVE;
   DECLARE N FIXED BINARY(31);
   IF N <= 1 THEN RETURN(1);
   RETURN(N * F(N - 1));
END F;
END FACT;
```

```{.output}
       3628800
```

Without RECURSIVE, pli refuses the call when it can see it, as it can
here:

```{.pli .refuse expect="F is called while active and is not RECURSIVE"}
FACT: PROCEDURE OPTIONS(MAIN);
   PUT LIST(F(10));
F: PROCEDURE(N) RETURNS(FIXED BINARY(31));
   DECLARE N FIXED BINARY(31);
   IF N <= 1 THEN RETURN(1);
   RETURN(N * F(N - 1));
END F;
END FACT;
```

The Optimizer's REORDER and ORDER options may follow a procedure's
parameters, and are passed over.

### Several procedures in a source

Subset G compiles one external procedure at a time (G 2.4.1).  IBM's
compilers took a batch of them, one after another, and pli does too:
each is linked by its own name, as if compiled alone, and each knows
the others as entries without declaring them.  `*PROCESS` lines
between them are passed over.  `--strict` refuses a second procedure.

```{.pli .run}
FIRST: PROCEDURE OPTIONS(MAIN);
   CALL SECOND;
END FIRST;
SECOND: PROCEDURE;
   PUT LIST('IN SECOND');
END SECOND;
```

```{.output}
IN SECOND
```

### Packages

A package is Subset G's own way of putting procedures together (G
2.4.1): a PACKAGE statement, declarations its procedures share,
the procedures, and an END.  Those named in EXPORTS are external, and
the rest are known only within the package:

```{.file name="shapes.pli"}
SHAPES: PACKAGE EXPORTS(AREA_OF);
   DECLARE PI FLOAT DECIMAL(6) STATIC INITIAL(3.14159);
AREA_OF: PROCEDURE(R) RETURNS(FLOAT DECIMAL(6));
   DECLARE R FLOAT DECIMAL(6);
   RETURN(PI * SQUARE(R));
END AREA_OF;
SQUARE: PROCEDURE(X) RETURNS(FLOAT DECIMAL(6));
   DECLARE X FLOAT DECIMAL(6);
   RETURN(X * X);
END SQUARE;
END SHAPES;
```

```{.pli .run opts="shapes.pli"}
USE: PROCEDURE OPTIONS(MAIN);
   DECLARE AREA_OF ENTRY(FLOAT DECIMAL(6))
                   RETURNS(FLOAT DECIMAL(6)) EXTERNAL;
   PUT LIST(AREA_OF(2));
END USE;
```

```{.output}
 1.25664E+01
```

`EXPORTS(*)` exports every procedure of the package.  A source of
several procedures (above) is read as such a package, with no
declarations of its own.

### BEGIN blocks

A BEGIN block is a block that is entered when control reaches it, not
called.  It is the way to give a few statements their own
declarations, or a condition prefix, in the middle of a procedure.
Here TABLE's bounds are evaluated when the block is entered:

```{.pli .body .run}
   DECLARE N FIXED BINARY(15);
   N = 3;
   BEGIN;
      DECLARE TABLE(N) FLOAT DECIMAL(6);
      TABLE = 1.5;
      PUT LIST(SUM(TABLE));
   END;
```

```{.output}
 4.50000E+00
```

### Scope

A name declared in a block is known throughout that block, including
the statements before its DECLARE, and in every block within it that
does not declare the name again:

```{.pli .body .run}
   PUT LIST(X);
   DECLARE X FIXED BINARY(15) INITIAL(7);
```

```{.output}
        7
```

Declaring a name twice in one block is refused:

```{.pli .body .refuse expect="is already declared in this block"}
   DECLARE A FIXED BINARY(15);
   DECLARE A CHARACTER(1);
```

A name declared EXTERNAL is the same variable or entry in every block
and every compilation that declares it EXTERNAL.

### Ending a program

A program ends when its main procedure reaches its END or executes a
RETURN, or when any procedure executes STOP.  It also ends after the
system action for a condition, which raises ERROR and then FINISH.
The exit status these give is in section 2.6.

PL/I (F)'s EXIT statement, which ends a task, ends the program as STOP
does, since the program is the one task.  The Checkout compiler's
`HALT;` is a null statement, as it is in batch under IBM's other
compilers:

```{.pli .body .run}
   HALT;
   PUT LIST('AFTER HALT');
   EXIT;
   PUT LIST('NOT REACHED');
```

```{.output}
AFTER HALT
```
