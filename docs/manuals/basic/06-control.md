# Control flow {#control}

Statements run in the order in which they are written, until one of the
statements of this chapter chooses, repeats or jumps.  Procedures are
chapter 7, and the jumps that errors and events make are chapter 13.

A condition is a number: zero is false, and anything else is true
(chapter 5).

## IF {#if}

```
IF condition THEN statements [ELSE statements]

IF condition THEN
    statements
[ELSEIF condition THEN
    statements]...
[ELSE
    statements]
END IF
```

**On one line**, the statements after `THEN` run if the condition is
true, and those after `ELSE` if it is not.  There may be several on each
side, with colons between them, and the whole of it ends with the line:

```{.basic .run}
n = 4
IF n > 3 THEN PRINT "big"; : PRINT n ELSE PRINT "small"
IF n > 5 THEN PRINT "never": PRINT "nor this"
IF n > 3 THEN IF n > 9 THEN PRINT "huge" ELSE PRINT "middling"
```

```{.output}
big 4 
middling
```

An `ELSE` belongs to the nearest `IF` that has none, as the last line
shows.  A line number alone after `THEN` or `ELSE` is a jump to it, and
`IF condition GOTO label` needs no `THEN`.  `THEN` or `ELSE` may have
nothing after it, which does nothing.

**The block form** has nothing after the `THEN` of its first line,
except perhaps a comment.  The conditions are tried in order, the statements of
the first true one run, and the rest is skipped:

```{.basic .run}
FOR t = 5 TO 35 STEP 10
    IF t < 10 THEN
        PRINT t; "cold"
    ELSEIF t < 20 THEN
        PRINT t; "cool"
    ELSEIF t < 30 THEN
        PRINT t; "warm"
    ELSE
        PRINT t; "hot"
    END IF
NEXT
```

```{.output}
 5 cold
 15 cool
 25 warm
 35 hot
```

The `IF`, `ELSEIF`, `ELSE` and `END IF` of a block each begin their
line, after a label or not.  `sbasic` and `s32sbc` do not mind where they
stand; `s32bc` refuses what QBasic refuses:

```{.basic .run .any}
PRINT "start": IF 1 THEN
    PRINT "in the block"
END IF
```

```{.output}
start
in the block
```

`ENDIF` may be written for `END IF`.

## SELECT CASE {#select-case}

```
SELECT CASE expression
CASE test [, test]...
    statements
[CASE ELSE
    statements]
END SELECT
```

The expression is computed once, and the statements of the first `CASE`
with a test that it meets are run.  No other `CASE` is tried after that,
and there is nothing to write at the end of a case's statements.

| Test | Met when the expression |
|---|---|
| `value` | equals it |
| `low TO high` | is from `low` to `high`, both included |
| `IS > value` | compares so; `=` `<>` `<` `<=` `>` `>=` |

```{.basic .run}
FOR n = 1 TO 6
    PRINT n;
    SELECT CASE n
    CASE 1
        PRINT "one"
    CASE 2, 4
        PRINT "two or four"
    CASE 3 TO 5
        PRINT "from three to five"
    CASE IS > 5
        PRINT "more"
    END SELECT
NEXT
```

```{.output}
 1 one
 2 two or four
 3 from three to five
 4 two or four
 5 from three to five
 6 more
```

If no test is met, the statements of `CASE ELSE` run, or none do.  A
`CASE ELSE` ends the search, so it goes last: a `CASE` after it is never
reached.  In a range with `low` above `high` there is nothing.

The values may be any expressions, and strings where the expression is a
string.  Strings compare as they do with `<` and `=`, by their
characters' codes:

```{.basic .run}
FOR i = 1 TO 3
    READ w$
    SELECT CASE w$
    CASE "a" TO "m": PRINT w$; " is in the first half"
    CASE "n" TO "z": PRINT w$; " is in the second half"
    CASE ELSE: PRINT w$; " is in neither"
    END SELECT
NEXT
DATA apple, zebra, Apple
```

```{.output}
apple is in the first half
zebra is in neither
Apple is in neither
```

`"zebra"` is in neither half, since it comes after `"z"`.

**An INTEGER or LONG expression** makes each value its own type before
it compares.  So a fraction in a `CASE` is rounded, and a value past the
range is an "Overflow":

```{.basic .run}
i% = 3
SELECT CASE i%
CASE 3.4: PRINT "equal to 3.4"
CASE ELSE: PRINT "not equal"
END SELECT
IF i% = 3.4 THEN PRINT "equal" ELSE PRINT "but not by ="
```

```{.output}
equal to 3.4
but not by =
```

## FOR and NEXT {#for}

```
FOR variable = start TO limit [STEP step]
    statements
NEXT [variable [, variable]...]
```

The variable, the loop's **counter**, is set to the start.  The
statements run while the counter is not past the limit, and `NEXT` adds
the step to it, or 1 if there is no `STEP`.  With a negative step, past
the limit is below it.

```{.basic .run}
FOR i = 1 TO 3: PRINT i;: NEXT i: PRINT "then"; i
FOR i = 10 TO 1 STEP -4: PRINT i;: NEXT i: PRINT "then"; i
FOR i = 1 TO 0: PRINT i;: NEXT i: PRINT "none"; i
```

```{.output}
 1  2  3 then 4 
 10  6  2 then-2 
none 1 
```

The test comes before the first turn, so a loop may run no times.  After
the loop the counter has the first value past the limit.

The counter is a numeric variable of any type, not an array element or a
field of a record.  The statements may change it, and `NEXT` goes on
from what they left.

A `NEXT` with no variable ends the loop begun last.  `NEXT j, i` ends
two, the inner one named first:

```{.basic .run}
FOR i = 1 TO 2
    FOR j = 1 TO 3
        PRINT i * j;
NEXT j, i
PRINT
```

```{.output}
 1  2  3  2  4  6 
```

**The start, limit and step are computed once**, before the first turn,
and each is made the counter's type.  Changing a variable that was in
them does not change the loop.  With an INTEGER counter they are
rounded, a half to the even number:

```{.basic .run}
FOR i% = 1 TO 3.5: PRINT i%;: NEXT: PRINT
FOR i% = 1 TO 6 STEP 1.5: PRINT i%;: NEXT: PRINT
n = 3
FOR i% = 1 TO n: n = 10: PRINT i%;: NEXT: PRINT
```

```{.output}
 1  2  3  4 
 1  3  5 
 1  2  3 
```

A step that rounds to 0 makes a loop that does not end by itself.

**The sum must fit the counter**, the last one included.  An INTEGER
counter cannot pass 32767, so a loop up to that is an "Overflow" when it
has run:

```{.basic .run status="1"}
FOR i% = 32766 TO 32767
    PRINT i%
NEXT
```

```{.output}
 32766 
 32767 
Error in line 3: Overflow
```

A LONG or SINGLE counter has the room.

**Steps with a fraction** are seldom exact, for the reasons of chapter
5, and the errors add up:

```{.basic .run}
FOR x = 0 TO 1 STEP .1: PRINT x;: NEXT: PRINT
FOR x = 0 TO 1 STEP .2: PRINT x;: NEXT: PRINT
turns = 0
FOR x = 100 TO 100.1 STEP .1: turns = turns + 1: NEXT
PRINT turns; "turn"
```

```{.output}
 0  .1  .2  .3  .4  .5  .6  .7  .8000001  .9000001 
 0  .2  .4  .6  .8 
 1 turn
```

None of the three reaches its limit.  `NEXT` compares the sum before it
is rounded to a SINGLE, and 100 and the SINGLE `.1` make a little more
than the SINGLE `100.1`.  QBasic does the same.  Where the number of
turns matters, count with whole numbers:

```{.basic .run}
FOR i% = 10 TO 11
    x = i% / 10
    PRINT x;
NEXT
PRINT
```

```{.output}
 1  1.1 
```

## WHILE and WEND {#while}

```
WHILE condition
    statements
WEND
```

The statements run as long as the condition is true.  It is tested
before each turn, the first included.

```{.basic .run}
n = 27: steps = 0
WHILE n <> 1
    IF n MOD 2 THEN n = 3 * n + 1 ELSE n = n / 2
    steps = steps + 1
WEND
PRINT steps
```

```{.output}
 111 
```

## DO and LOOP {#do}

```
DO [WHILE condition | UNTIL condition]
    statements
LOOP [WHILE condition | UNTIL condition]
```

`WHILE` goes on as long as the condition is true, and `UNTIL` as long as
it is false.  After `DO` the condition is tested before each turn, and
after `LOOP` at the end of each, so that the first always runs:

```{.basic .run}
n = 5
DO WHILE n < 5: PRINT "before": LOOP
DO: PRINT "after": LOOP WHILE n < 5
DO UNTIL n = 8: PRINT n;: n = n + 1: LOOP
PRINT
```

```{.output}
after
 5  6  7 
```

With no condition at either place the loop ends only by an `EXIT DO` or
another jump.  A condition at both is an extension, which `sbasic` and
`s32sbc` take.

## EXIT {#exit}

| Statement | Goes to the statement after |
|---|---|
| `EXIT FOR` | the innermost `FOR` loop around it |
| `EXIT DO` | the innermost `DO` loop around it |
| `EXIT SUB`, `EXIT FUNCTION`, `EXIT DEF` | the call (chapter 7) |

```{.basic .run}
FOR i = 2 TO 12
    FOR j = 2 TO i - 1
        IF i MOD j = 0 THEN EXIT FOR
    NEXT j
    IF j = i THEN PRINT i;
NEXT i
PRINT
```

```{.output}
 2  3  5  7  11 
```

A `FOR` loop left by `EXIT FOR` leaves its counter as it was, which is
how this one knows a prime number.

`WHILE` has no exit in QBasic.  `EXIT WHILE` is an extension, and
`s32bc` refuses it.

```{.basic .run .any}
WHILE 1
    n = n + 1
    IF n = 3 THEN EXIT WHILE
WEND
PRINT n
```

```{.output}
 3 
```

## GOTO {#goto}

`GOTO label` goes on at the line with that label or line number
(chapter 3).  The label is in the same procedure as the `GOTO`, or both
are in the main program.

```{.basic .run}
again:
n = n + 1
IF n < 3 THEN GOTO again
PRINT n
```

```{.output}
 3 
```

A `GOTO` may leave a loop or a block, and the loop is then forgotten.
One that enters a loop gives it no limit and no step, so such a program
seldom does what was meant.  QBasic takes it, and it does the same here.

## GOSUB and RETURN {#gosub}

`GOSUB label` goes to the label as `GOTO` does, and `RETURN` comes back
to the statement after the `GOSUB`.  The routine shares every variable
with its caller, and one may call another, or itself.

```{.basic .run}
FOR i = 1 TO 3
    GOSUB stars
NEXT
END

stars:
    FOR j = 1 TO i: PRINT "*";: NEXT
    PRINT
    RETURN
```

```{.output}
*
**
***
```

The `END` keeps the program from running on into the routine.  A
`RETURN` with no `GOSUB` to come back from is the error "RETURN without
GOSUB":

```{.basic .run status="1"}
PRINT "start"
RETURN
```

```{.output}
start
Error in line 2: RETURN without GOSUB
```

`RETURN label` gives up the place to come back to, and goes to the label
instead.

## ON ... GOTO and ON ... GOSUB {#on-goto}

```
ON number GOTO label [, label]...
ON number GOSUB label [, label]...
```

The number chooses a label, 1 the first.  With 0, or with more than
there are labels, the program goes on at the next statement.  A fraction
is rounded, and a number below 0 or above 255 is an "Illegal function
call".

```{.basic .run status="1"}
FOR n = 0 TO 3
    PRINT n;
    ON n GOSUB first, second
NEXT
PRINT
ON -1 GOSUB first
END
first: PRINT "first";: RETURN
second: PRINT "second";: RETURN
```

```{.output}
 0  1 first 2 second 3 
Error in line 6: Illegal function call
```

`SELECT CASE` does the same work without the labels.

## Ending the program {#end}

`END` ends the program, and so do `SYSTEM`, `STOP` and the end of the
main program's text.  All close the files that are open.  In QBasic
`STOP` goes to the editor, which is not here.

```{.basic .run}
PRINT "one"
END
PRINT "two"
```

```{.output}
one
```

## Loops matched as they run {#loose-loops}

In QBasic every `FOR` has one `NEXT`, in the same block, and the two are
matched when the program is loaded.  `s32bc` takes only such programs.

GW-BASIC matched them while the program ran, and its programs may have a
`NEXT` inside an `IF`, or two for one `FOR`.  `sbasic` and `s32sbc` run
those too:

```{.basic .run .any}
10 FOR I = 1 TO 5
20 IF I MOD 2 = 0 THEN NEXT I
30 PRINT I;
40 NEXT I
50 PRINT
```

```{.output}
 1  3  5 
```

In a main program or a procedure with such a `NEXT`, each `NEXT` steps
the loop of its variable that was begun last, and loops begun inside
that one are dropped.

## Differences from QBasic {#control-differences}

- A `FOR` loop with a DOUBLE counter can have one turn more or fewer
  than in QBasic, where its limit was computed from values with
  fractions.  QBasic added in 80 bits and SLOW-32 adds in 64.  SINGLE
  counters agree.
- An INTEGER counter that overflows below -32768 keeps its last value.
  In QBasic it has wrapped to a positive one, which a program sees only
  after an `ON ERROR`.
- QBasic takes a second `ELSE` in one block `IF`.  It is an error here.
