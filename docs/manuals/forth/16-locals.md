# Locals

A definition that juggles four or five values on the stack is hard to
write and harder to read.  The Locals word set (13) is complete: a
definition may name values that live only while it runs.

## {: and :}

`{:` declares locals, up to `:}`:

```
{: args | vals -- outs :}
```

- the args take their values from the data stack, the last named
  from the top;
- the vals, after `|`, start as 0 (the standard leaves them
  undefined);
- what follows `--` is a comment, the stack effect's outputs, and is
  passed over.

A local's name gives its value, and `TO name` sets it.  (gforth 0.7.3
spells `{:` and `:}` as `{` and `}`; the examples with `{:` are run
here alone.)

```{.forth .run .unlike}
: QUADRATIC {: a b c x -- y :}   \ a*x*x + b*x + c
  a x * b + x * c + ;
2 3 4 5 QUADRATIC . CR
: SUM-SQUARES {: n | sum -- s :}   \ 1*1 + 2*2 + ... + n*n
  n 1+ 1 ?DO  I I * sum + TO sum  LOOP  sum ;
10 SUM-SQUARES . CR
```

```{.output}
69 
385 
```

## Where locals may be

- Locals are declared inside a colon definition, `:NONAME` and
  `DOES>` included, and not inside a control structure: in `IF` or
  `BEGIN` or `DO` it is error -22.
- A definition may declare more than once; each declaration adds to
  the first.
- There are 64 locals to a definition (`#LOCALS`, through
  `ENVIRONMENT?`), and a 65th is error -8.  A name is at most 31
  characters.
- A local's name hides any word of the same name until the
  definition ends, and is found ahead of the search order.  Names are
  found without regard to case, as words are.

Locals are kept on a stack of their own.  `>R`, `R>` and the loop
words do not move them, so a local can be used inside `DO` and
between `>R` and `R>`, and `I` and `J` work as without locals:

```{.forth .run .unlike}
: TABLE {: rows cols :}
  rows 0 DO  cols 0 DO  J cols * I + 3 .R  LOOP CR  LOOP ;
3 4 TABLE
```

```{.output}
  0  1  2  3
  4  5  6  7
  8  9 10 11
```

`EXIT` and `;` give the locals back, and so does a `THROW` to a
`CATCH` outside the definition; `RECURSE` makes a new set for each
call.

```{.forth .run .unlike}
: FACTORIAL {: n -- n! :}
  n 2 < IF 1 EXIT THEN  n 1- RECURSE n * ;
10 FACTORIAL . CR
```

```{.output}
3628800 
```

## LOCALS|

`LOCALS| a b c |` (13.6.2.1795) is the older form, kept by the
standard as obsolescent: the names are taken from the stack the other
way round, the first named from the top.

```{.forth .run}
: OLD-WAY LOCALS| c b a |  a . b . c . CR ;
1 2 3 OLD-WAY
```

```{.output}
1 2 3 
```

## In forthc

forthc does not take locals yet; a program that uses them runs in
the kernel (chapter 21).
