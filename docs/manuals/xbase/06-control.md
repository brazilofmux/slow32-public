# Control

A program runs its lines in order.  This chapter covers what changes
that order: the choices (`IF` and `DO CASE`), the loops (`DO WHILE`,
`FOR` and `SCAN`), and the sequences that a `BREAK` leaves.  Calling a
procedure or a function is chapter 7.

Every structure opens and closes on lines of its own, and structures
nest inside one another and through the calls between them: 1,024 deep
in one program or procedure under the interpreter, and 256 in a
compiled function ([appendix A](A-limits.md)).  Each closing word may carry text after it, which is ignored, as
dBASE III ignores it: `ENDIF last record` closes an `IF`.

## Conditions {#conditions}

`IF`, `CASE`, `DO WHILE` and `IIF()` take a logical value.  Anything
else is an error, under both programs.  Under the interpreter it is
dBASE III's error 37, "Not a Logical expression"; compiled, it is
Clipper's BASE/1066, "Argument error: conditional".  A number is not
true for being other than 0.

```{.xbase .run status="1"}
n = 1
IF n
   ? "never shown"
ENDIF
```

```{.input}
C
```

```{.output .interp}
Not a Logical expression.
     ?
IF n
Called from - ex.prg
Cancel, Ignore, or Suspend? (C, I, or S) Cancel
Do cancelled
```

```{.output .compiled}
Error BASE/1066  Argument error: conditional (Quit) 
```

What the interpreter does after the error is what dBASE III does.  When
an `ON ERROR` routine takes it, the line that failed has done nothing,
and the lines after it run: an `IF`'s first branch, a `CASE`'s lines,
a `DO WHILE`'s lines once (its `ENDDO` is then error 96, "Mismatched DO
WHILE and ENDDO").  When the error is answered with Ignore, an `IF` or
a `DO CASE` is passed over whole.

## IF {#if}

```
IF condition
   lines
[ELSE
   lines]
ENDIF
```

The lines after `IF` run when the condition is true, those after
`ELSE` when it is false.  Clipper's `ELSEIF condition` may come
between them, as many times as needed: the first true one runs its
lines, and the rest are passed over.  dBASE III has no `ELSEIF`; the
interpreter takes it all the same.

```{.xbase .run}
FOR n = 1 TO 4
   IF n = 2
      ?? " two"
   ELSEIF n = 3
      ?? " three"
   ELSE
      ?? n
   ENDIF
NEXT
```

```{.output}
         1 two three         4
```

## DO CASE {#do-case}

```
DO CASE
CASE condition
   lines
[CASE condition
   lines ...]
[OTHERWISE
   lines]
ENDCASE
```

The conditions are tried in order, and the lines of the first true one
run; the rest are not tried.  When none is true, the lines after
`OTHERWISE` run, if there are any.  Lines between `DO CASE` and the
first `CASE` are never run.  A `DO CASE` may stand inside a branch of
another.

```{.xbase .run}
FOR n = 1 TO 4
   DO CASE
   CASE n = 1
      ?? "one "
   CASE n < 4
      DO CASE
      CASE n = 2
         ?? "two "
      OTHERWISE
         ?? "three "
      ENDCASE
   OTHERWISE
      ?? "more"
   ENDCASE
NEXT
```

```{.output}
one two three more
```

## DO WHILE {#do-while}

```
DO WHILE condition
   lines
   [LOOP]
   [EXIT]
ENDDO
```

The condition is tried before each pass, the first too: a loop whose
condition is false at the start runs no lines.  `LOOP` goes back to
the condition at once, and `EXIT` leaves the loop for the line after
its `ENDDO`.  Both leave whatever `IF`s and `DO CASE`s they stand in.
`WHILE` may begin the loop without `DO`, and `END` may close it, as
Clipper allows; `END` closes an `IF` or a `DO CASE` too.

```{.xbase .run}
i = 0
DO WHILE .T.
   i = i + 1
   IF i % 2 = 0
      LOOP
   ENDIF
   IF i > 7
      EXIT
   ENDIF
   ?? i
ENDDO
? "left at", i
```

```{.output}
         1         3         5         7
left at          9
```

A loop over a table's records tests `EOF()` and moves with `SKIP`, as
chapter 1's first program does; `SCAN` below does both.

## FOR {#for}

```
FOR variable = start TO end [STEP step]
   lines
   [LOOP]
   [EXIT]
NEXT [variable]
```

The variable is given `start`, and the lines run while it is no more
than `end`; after each pass `NEXT` adds `step`, 1 if none is given.  A
negative step counts down, and the lines run while the variable is no
less than `end`.  A loop whose start is already past its end runs no
lines.  The variable keeps the value that ended the loop, the first one
past `end`.  `LOOP` goes on to the next value, `EXIT` leaves the loop.
Clipper's `FOR i := 1 TO n` is taken too.

`end` and `step` are worked out again before each pass, as Clipper's
guide says: a loop that changes them changes its own course.

```{.xbase .run}
FOR i = 10 TO 1 STEP -4
   ?? i
NEXT
? "after", i
last = 3
?
FOR i = 1 TO last
   last = 5
   ?? i
NEXT
```

```{.output}
        10         6         2
after         -2
         1         2         3         4         5
```

The variable is a variable as an assignment makes one, and under the
interpreter it has a variable's ten columns.  A step with decimals
gives the variable its decimals:

```{.xbase .run}
FOR x = 0 TO 1 STEP 0.25
   ?? x
NEXT
```

```{.output}
         0         0.25         0.50         0.75         1.00
```

## SCAN {#scan}

```
SCAN [scope] [FOR condition] [WHILE condition]
   lines
   [LOOP]
   [EXIT]
ENDSCAN
```

`SCAN` runs its lines once for each record of the table in use that
its clauses take, in the order of the controlling index if there is
one, with the record pointer on that record.  It is `DO WHILE .NOT.
EOF()` with the `SKIP` and the tests written for you.  The scope is
all the records unless it says otherwise, or from the current record
on when there is a `WHILE`; scopes and the two conditions are chapter 9's.

When the records run out, the pointer is past the last of them and
`EOF()` is true.  A `WHILE` that fails leaves the pointer on the record
that failed it, and `EXIT` on the record it was on.  A `SKIP` in the
lines moves the pointer, and `SCAN` goes on from where it was left.

```{.xbase .run}
DBCREATE("nums", {{"N", "N", 3, 0}})
USE nums
FOR k = 1 TO 6
   APPEND BLANK
   REPLACE n WITH k
NEXT
SCAN FOR n % 2 = 0
   ?? n
ENDSCAN
? EOF(), RECNO()
GO 2
?
SCAN WHILE n < 5
   ?? n
ENDSCAN
? RECNO()
USE
```

```{.output}
  2  4  6
.T.          7
  2  3  4
         5
```

dBASE III PLUS has no `SCAN`; it comes from dBASE IV and FoxPro, and
SLOW-32 xBase is held to FoxPro 2.6's for it.  Clipper 5.2 has none
either, and compiled programs take it all the same.

## BEGIN SEQUENCE {#sequence}

```
BEGIN SEQUENCE
   lines
   [BREAK [value]]
[RECOVER [USING variable]]
   lines
END [SEQUENCE]
```

`BREAK` leaves the sequence at once, for the lines after `RECOVER`, or
for the line after `END` when there is no `RECOVER`.  It leaves every
loop, `IF` and `DO CASE` it stands in, and every procedure and function
called since the sequence began.  `RECOVER USING` gives the variable
the value the `BREAK` carried.  When the sequence's own lines end
without a `BREAK`, the lines after `RECOVER` are passed over.

```{.xbase .run}
BEGIN SEQUENCE
   FOR i = 1 TO 10
      IF i = 3
         BREAK i * 100
      ENDIF
      ?? i
   NEXT
   ? "not shown"
RECOVER USING got
   ? "broke with", got
END SEQUENCE
? "after"
```

```{.output .interp}
         1         2
broke with            300
after
```

```{.output .compiled}
         1         2
broke with        300
after
```

Sequences are Clipper's, and the interpreter takes them.  In the
interpreter an error inside a sequence goes to it as a `BREAK` would,
with the error itself as the value; a compiled program, as Clipper's,
needs an error block that says so, `ERRORBLOCK({|e| BREAK(e)})`.
[Chapter 15](15-errors.md#break) has that, and `ON ERROR`.
