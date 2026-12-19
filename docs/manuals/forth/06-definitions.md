# Definitions

## Colon definitions

`:` (6.1.0450) reads a name and starts compiling: the words after it
are compiled into the new definition, not run, until `;` ends it.  The
new name cannot be found while it is being defined, so a definition may
use an earlier one of the same name, and extend it.

```{.forth .run}
: GREET ( -- )  ." hello" ;
: GREET ( -- )  GREET ." , world" ;
GREET CR
```

```{.output}
hello, world
```

The newer definition hides the older from then on; words compiled
before it keep the one they were compiled with.

`EXIT` leaves the definition at once (inside a `DO` loop, after
`UNLOOP`).  `RECURSE` calls the definition being compiled, which its
name cannot yet do.

`;` checks that every control structure the definition opened is
closed: an `IF` without its `THEN`, a `BEGIN` without its end, a `DO`
without its `LOOP`, or a closing word with nothing to close, is error
-22 ("control structure mismatch").  When an error stops a definition
half made, as an undefined word in it does, the name is never found;
the interpreter goes back to interpreting, unless a `CATCH` took the
error, which leaves `STATE` as it was.

## Execution tokens

A word's execution token, its xt, is a cell that stands for it.
`'` (tick) reads a name and gives its xt, `[']` does the same inside a
definition, as the definition is compiled, and `EXECUTE` runs an xt.

| Word | Stack | |
|---|---|---|
| `'` | ( "name" -- xt ) | interpreting |
| `[']` | ( "name" -- ) ( -- xt ) | compiling: the xt is compiled as a literal |
| `EXECUTE` | ( i\*x xt -- j\*x ) | run it |
| `COMPILE,` | ( xt -- ) | compile it into the current definition |
| `:NONAME` | ( -- xt ) | start a definition with no name, and give its xt |

```{.forth .run}
: APPLY ( n xt -- n' )  EXECUTE ;
5 ' DUP APPLY * .
:NONAME ( n -- n' )  DUP 1 > IF DUP 1- RECURSE * THEN ;
6 SWAP APPLY . CR
```

```{.output}
25 720 
```

`'` of a name that is not defined is error -13.

## Immediate words

A word marked `IMMEDIATE` (6.1.1710), after its `;`, runs when the
compiler meets it, instead of being compiled.  That is how `IF`, `."`
and `(` work, and how a program extends the compiler.  `[` and `]`
leave and resume compiling within a definition (chapter 3), and
`LITERAL` compiles a number that was worked out there.

`POSTPONE` (6.1.2033) reads a name and puts off what the compiler
would have done with it: for an immediate word, it compiles it, so that
the new word does what that one does when the new word is run; for any
other word, it compiles code that will compile it.  Either way, the new
word behaves, inside another definition, as the name would there.

```{.forth .run}
: UNLESS ( flag -- )  POSTPONE 0= POSTPONE IF ; IMMEDIATE
: CHECK ( n -- )  0< UNLESS ." not negative" CR THEN ;
5 CHECK  -5 CHECK
```

```{.output}
not negative
```

`[COMPILE]` is the older form of `POSTPONE`, for immediate words only.

## CREATE and DOES>

`CREATE` makes a word that gives the address of its data (chapter 5).
`DOES>` (6.1.1250), in the definition of a defining word, ends the part
that is run to make each new word and begins the part each new word
runs: it is given the address of its own data, and does the rest.

```{.forth .run}
: COUNTER ( "name" -- )  CREATE 0 ,  DOES> ( -- n )  1 OVER +! @ ;
COUNTER TICKS  COUNTER TOCKS
TICKS . TICKS . TOCKS . TICKS . CR

: TABLE ( n0 .. nk k "name" -- )  CREATE 0 DO , LOOP
  DOES> ( i -- n )  SWAP CELLS + @ ;
30 20 10 3 TABLE TENS
0 TENS . 2 TENS . CR
```

```{.output}
1 2 1 3 
10 30 
```

`>BODY` gives a `CREATE`d word's data address from its xt, `DOES>` or
no `DOES>`.

## Deferred words

A deferred word (6.2.1173) is a name whose action is set later, and may
be changed: for a word that must be called before it can be written,
or a hook a program can redirect.

| Word | Stack | |
|---|---|---|
| `DEFER` | ( "name" -- ) | make a deferred word |
| `IS` | ( xt "name" -- ) | set its action |
| `ACTION-OF` | ( "name" -- xt ) | its action |
| `DEFER!` | ( xt2 xt1 -- ) | set the action of the deferred word xt1 |
| `DEFER@` | ( xt1 -- xt2 ) | the action of xt1 |

```{.forth .run}
DEFER REPORT
: QUIET ( n -- )  DROP ;
: LOUD ( n -- )  ." value: " . CR ;
' LOUD IS REPORT   42 REPORT
' QUIET IS REPORT  43 REPORT
```

```{.output}
value: 42 
```

`IS` and `ACTION-OF` work interpreted or compiled.  A deferred word
run before it has an action is an error (-2, "deferred word not set");
gforth writes a like warning.

## Other ways to make words

| Word | Stack | |
|---|---|---|
| `SYNONYM` | ( "new" "old" -- ) | new is another name for old (15.6.2.2264) |
| `MARKER` | ( "name" -- ) | name: forget everything defined after it |

```{.forth .run .unlike}
SYNONYM TWICE 2*
MARKER SCRATCH
: TEMPORARY 1 ;
SCRATCH
21 TWICE . CR
```

```{.output}
42 
```

After `SCRATCH`, `TEMPORARY` and `SCRATCH` itself are gone and their
data space given back.  So is everything else since the `MARKER`: the
words of every word list, word lists made since, and changes to the
search order and the compilation word list (chapter 11).
gforth 0.7.3 has no `SYNONYM`.
