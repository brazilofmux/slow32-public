# Exceptions

## CATCH and THROW

`THROW` (9.6.1.2275) takes a number, the throw code.  If it is 0,
nothing happens.  If not, the program goes back at once to the most
recent `CATCH` still running, through every word between, and that
`CATCH` gives the code.

`CATCH` (9.6.1.0875) takes an execution token and runs it.  If it
finishes, `CATCH` gives 0 after what it left.  If something it calls
throws, `CATCH` gives the code, with the data stack as deep as it was
before, less the token; what those cells hold is not to be relied on,
and they are usually dropped.

```{.forth .run}
: CHECKED-SQRT ( n -- n' )
  DUP 0< IF -24 THROW THEN   \ invalid numeric argument
  0 BEGIN 1+ 2DUP DUP * < UNTIL 1- NIP ;
: TRY ( n -- )
  ['] CHECKED-SQRT CATCH ?DUP IF ." error " . DROP ELSE . THEN CR ;
50 TRY  -50 TRY
```

```{.output}
7 
error -24 
```

What `THROW` puts back, to where `CATCH` began:

- the data stack's depth, the floating-point stack's depth, and the
  return stack;
- the input source, with `>IN`: a `THROW` out of `EVALUATE` or out of
  an included file returns to the text being read when `CATCH` ran;
- the locals frames (chapter 16).

It does not put back memory, variables, `BASE`, `STATE` or the search
order.  A `CATCH` is often paired with a cleanup that runs whatever
happened, then passes the error on:

```{.forth .run}
: WITH-BASE ( xt base -- )   \ run xt in a base, and restore BASE after
  BASE @ >R  BASE !  CATCH  R> BASE !  THROW ;
: HEX. ( n -- )  ['] . 16 WITH-BASE ;
255 HEX.  255 . CR
```

```{.output}
FF 255 
```

`THROW` with nothing to go back to is an uncaught error: the text
interpreter reports it, and goes on (chapter 2).

## Codes

A code is any number but 0.  The standard reserves -1 to -255 (9.3.5),
of which it defines -1 to -79; a program uses others for its own.

| Code | Meaning | | Code | Meaning |
|---|---|---|---|---|
| -1 | `ABORT` | | -24 | invalid numeric argument |
| -2 | `ABORT"` | | -32 | invalid name argument |
| -4 | stack underflow | | -36 | invalid file position |
| -8 | dictionary overflow | | -37 | file I/O exception |
| -9 | invalid memory address | | -38 | non-existent file |
| -10 | division by zero | | -39 | unexpected end of file |
| -11 | result out of range | | -42 | floating-point divide by zero |
| -13 | undefined word | | -43 | floating-point result out of range |
| -14 | interpreting a compile-only word | | -44, -45 | floating-point stack overflow, underflow |
| -18 | parsed string overflow | | -46 | floating-point invalid argument |
| -19 | definition name too long | | -52 | control-flow stack overflow |
| -21 | unsupported operation | | -58 | `[IF]`, `[ELSE]` or `[THEN]` exception |
| -22 | control structure mismatch | | -59 to -79 | `ALLOCATE`, the file words, xchars (chapters 12, 15, 18) |

These are among the codes SLOW-32 Forth throws itself.  The report of
an uncaught error gives the code and, for any of -1 to -79, its meaning:
`Error -10: division by zero`.  An undefined word is reported as its
name and `?`, and a compile-only one as its name and "is
compile-only", whether it was thrown at once or caught and thrown
again.

## ABORT

`ABORT` (9.6.2.0670) is `-1 THROW`.  `ABORT"` (9.6.2.0680), compiled
into a definition, takes a flag: if it is true, it keeps its text and
throws -2.  Uncaught, -1 is reported with nothing, as an `ABORT` is
meant to be quiet, and -2 with the text.

```{.forth .run .unlike status="1"}
: WITHDRAW ( balance amount -- balance' )
  2DUP < ABORT" insufficient funds"  - ;
100 30 WITHDRAW . CR
100 300 WITHDRAW . CR
.( not reached: the file is given up) CR
```

```{.output}
70 
insufficient funds
  in ex.fth, line 4
```

gforth writes the same report differently, to its standard error.
