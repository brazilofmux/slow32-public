# Control Structures

The control structures are immediate words that compile branches.
They are used only inside definitions; interpreting one is error -14.
(Outside a definition, `[IF]`, `[ELSE]` and `[THEN]` choose which text
is interpreted at all; chapter 19.)

## IF

```
flag IF  true-part  THEN
flag IF  true-part  ELSE  false-part  THEN
```

`IF` takes a flag: anything but 0 is true.

```{.forth .run}
: SIGN. ( n -- )
  DUP 0< IF ." negative"
  ELSE DUP 0= IF ." zero" ELSE ." positive" THEN
  THEN DROP CR ;
-5 SIGN.  0 SIGN.  7 SIGN.
```

```{.output}
negative
zero
positive
```

## Indefinite loops

```
BEGIN  body  flag UNTIL               \ until the flag is true
BEGIN  test  flag WHILE  body  REPEAT  \ while the flag is true
BEGIN  body  AGAIN                     \ for ever, or until EXIT
```

```{.forth .run}
: GCD ( a b -- n )  BEGIN DUP WHILE TUCK MOD REPEAT DROP ;
: DIGITS ( u -- n )  0 SWAP BEGIN 10 / SWAP 1+ SWAP DUP 0= UNTIL DROP ;
48 18 GCD .  12345 DIGITS . CR
```

```{.output}
6 5 
```

A loop may have more than one `WHILE`; each `WHILE` after the first
needs a `THEN` (or `ELSE` and `THEN`) after the `REPEAT`, for where it
goes when its flag is false.

```{.forth .run}
: FIND-ODD ( n -- )   \ count up from n while below 10 and even
  BEGIN DUP 10 < WHILE DUP 1 AND 0= WHILE 1+ REPEAT
    ." odd " ELSE ." ten " THEN . CR ;
4 FIND-ODD  10 FIND-ODD
```

```{.output}
odd 5 
ten 10 
```

## Counted loops

```
limit start DO   body  LOOP
limit start DO   body  n +LOOP
limit start ?DO  body  LOOP
```

`DO` (6.1.1240) runs its body first with the index at start, and `LOOP`
adds one to it and goes round again until it reaches the limit.  `I` is
the index, and `J` the index of the loop around this one.

`+LOOP` adds n, which may be negative, and goes round again unless the
index has just crossed the boundary between the limit minus one and the
limit, from either side (6.1.0140).  Counting up, the last index is
below the limit; counting down, the last is the limit itself.

```{.forth .run}
: UP    10 0 DO I . 3 +LOOP CR ;
: DOWN  0 10 DO I . -3 +LOOP CR ;
: TABLE 4 1 DO 4 1 DO I J * 3 .R LOOP CR LOOP ;
UP DOWN TABLE
```

```{.output}
0 3 6 9 
10 7 4 1 
  1  2  3
  2  4  6
  3  6  9
```

`DO` with start and limit equal runs its body 2 to the 32nd times,
round the whole of the cell; `?DO` runs it no times.  Write `?DO`
wherever the count may be zero.

| Word | |
|---|---|
| `I` | the innermost loop's index |
| `J` | the next loop out's index |
| `LEAVE` | leave the loop now, going on after its `LOOP` |
| `UNLOOP` | drop the loop's parameters, before an `EXIT` |

```{.forth .run}
: FIRST-SQUARE-OVER ( n -- )
  100 1 DO I I * OVER > IF I . LEAVE THEN LOOP DROP CR ;
: FOUND? ( n -- flag )
  10 0 DO DUP I = IF DROP UNLOOP TRUE EXIT THEN LOOP DROP FALSE ;
50 FIRST-SQUARE-OVER  3 FOUND? .  30 FOUND? . CR
```

```{.output}
8 
-1 0 
```

The loop keeps its parameters on the return stack: inside a loop,
`>R` and `R>` must pair within one pass, and `I` is not what `>R` put
there.

## CASE

```
n CASE
  v1 OF  part1  ENDOF
  v2 OF  part2  ENDOF
  default-part
ENDCASE
```

`CASE` (6.2.0873) compares n with each `OF`'s value in turn and runs
the part of the first that is equal, without n.  If none is, the
default part runs with n on the stack, and `ENDCASE` drops it.

```{.forth .run}
: DAY ( n -- )
  CASE
    0 OF ." Sunday" ENDOF
    6 OF ." Saturday" ENDOF
    ." weekday " DUP .
  ENDCASE CR ;
0 DAY  3 DAY  6 DAY
```

```{.output}
Sunday
weekday 3 
Saturday
```

## Mistakes the compiler finds

`;` checks that every structure opened is closed, and each closing
word checks that what it closes is the kind it closes: `THEN` an `IF`
or `ELSE`, `UNTIL` and `AGAIN` and `REPEAT` a `BEGIN`, `LOOP` and
`+LOOP` a `DO`, `ENDOF` an `OF`, `ENDCASE` a `CASE`, and `LEAVE` needs
a `DO` around it.  A mismatch is error -22 ("control structure
mismatch"), and the definition is never found.

## The control-flow stack

At compile time, `IF`, `BEGIN` and the rest leave their unresolved
branches on the control-flow stack, which is the data stack (3.2.3.2):
an orig, a forward branch to be resolved, or a dest, a place to branch
back to.  `AHEAD` (an unconditional forward branch), `CS-PICK` and
`CS-ROLL` let a program build structures of its own from these pieces.

```{.forth .run}
: UNLESS ( flag -- )  POSTPONE 0= POSTPONE IF ; IMMEDIATE
: MY-WHILE ( flag -- )  POSTPONE IF  1 CS-ROLL ; IMMEDIATE
: COUNTDOWN ( n -- )  BEGIN DUP MY-WHILE DUP . 1- REPEAT DROP CR ;
3 COUNTDOWN
```

```{.output}
3 2 1 
```

`MY-WHILE` is `WHILE` as the standard defines it: an `IF`, its orig
rolled under the `BEGIN`'s dest so that `REPEAT` finds the dest first.
