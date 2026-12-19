# Data Space

## HERE and ALLOT

Data space is the memory a program reserves for its own data, in the
dictionary beside its definitions (3.3.3).  `HERE` is the address of
its next free byte; `ALLOT` reserves bytes there, and `,` and `C,`
reserve a cell or a byte and store a value in it.

| Word | Stack | |
|---|---|---|
| `HERE` | ( -- addr ) | the next free byte |
| `ALLOT` | ( n -- ) | reserve n bytes; a negative n gives them back |
| `,` | ( x -- ) | reserve a cell and store x |
| `C,` | ( char -- ) | reserve a byte and store char |
| `ALIGN` | ( -- ) | make `HERE` a cell's address |
| `ALIGNED` | ( addr -- a-addr ) | the next cell's address from addr |
| `UNUSED` | ( -- u ) | the bytes still free |

After the prelude some 1.9 MB are free.  `ALLOT` past the end, or
back past the beginning, is error -8 ("dictionary overflow"), and
nothing is reserved.  A program that wants more memory than that, or
memory to give back in any order, takes it from the heap with
`ALLOCATE` (chapter 15).

A cell is aligned when its address is a multiple of 4, and `ALIGN`
and `ALIGNED` make it so.  The standard leaves `@` and `!` at an
unaligned address undefined; SLOW-32 reads and writes such a cell as
any other (little-endian), but `,` does not align `HERE` for itself,
and a program that keeps its cells aligned is portable.

## Memory

| Word | Stack | |
|---|---|---|
| `@` `!` | ( a-addr -- x ) ( x a-addr -- ) | fetch, store a cell |
| `C@` `C!` | ( c-addr -- char ) ( char c-addr -- ) | a byte |
| `2@` `2!` | ( a-addr -- x1 x2 ) ( x1 x2 a-addr -- ) | two cells, x2 at a-addr |
| `+!` | ( n a-addr -- ) | add n to the cell |
| `MOVE` | ( addr1 addr2 u -- ) | copy u bytes, overlapping or not |
| `CMOVE` | ( c-addr1 c-addr2 u -- ) | copy from the low address up |
| `CMOVE>` | ( c-addr1 c-addr2 u -- ) | copy from the high address down |
| `FILL` | ( c-addr u char -- ) | store char in u bytes |
| `ERASE` | ( addr u -- ) | store 0 in u bytes |
| `BLANK` | ( c-addr u -- ) | store spaces in u bytes |

`MOVE` copies as if through a buffer, so that the bytes arrive as they
were even when the two areas overlap.  `CMOVE` and `CMOVE>` copy a byte
at a time, in their direction, and so repeat a pattern when the source
is below (`CMOVE`) or above (`CMOVE>`) the destination.

```{.forth .run}
CREATE M 8 ALLOT
S" abcdef" M SWAP MOVE   M M 2 + 4 MOVE   M 6 TYPE CR
S" abcdef" M SWAP MOVE   M M 2 + 4 CMOVE  M 6 TYPE CR
```

```{.output}
ababcd
ababab
```

`PAD` is a scratch area that no word of the system uses; it is the
program's own (6.2.2000).  It lies 128 bytes past `HERE`, and so moves
when `HERE` does: what is kept there is lost to a definition or an
`ALLOT` that reaches it.

## Variables, constants and values

| Word | Stack | |
|---|---|---|
| `VARIABLE` | ( "name" -- ) | name: ( -- a-addr ), a cell |
| `2VARIABLE` | ( "name" -- ) | name: ( -- a-addr ), two cells |
| `CONSTANT` | ( x "name" -- ) | name: ( -- x ) |
| `2CONSTANT` | ( x1 x2 "name" -- ) | name: ( -- x1 x2 ) |
| `VALUE` | ( x "name" -- ) | name: ( -- x ) |
| `2VALUE` | ( x1 x2 "name" -- ) | name: ( -- x1 x2 ) |
| `TO` | ( x "name" -- ) | give a value (or a local) a new x |
| `BUFFER:` | ( u "name" -- ) | name: ( -- addr ), u bytes |

A variable gives its address, and is used with `@` and `!`.  A
constant gives its value, which does not change.  A value gives its
value too, but `TO` changes it, compiled or interpreted, and reads more
plainly than a variable for something mostly read.  A variable starts
at 0 here (and in gforth), though the standard does not promise it.
`TO` with a name that is not a value is error -32 ("invalid name
argument").

```{.forth .run}
VARIABLE COUNT-OF   0 COUNT-OF !
: TALLY ( -- )  1 COUNT-OF +! ;
TALLY TALLY TALLY  COUNT-OF @ . CR

60 CONSTANT MINUTE
5 VALUE LIMIT
: CHECK ( n -- )  LIMIT > IF ." over" ELSE ." fine" THEN CR ;
7 CHECK   10 TO LIMIT  7 CHECK   MINUTE . CR
```

```{.output}
3 
over
fine
60 
```

`FVARIABLE`, `FCONSTANT` and `FVALUE` are the same for floating-point
numbers (chapter 17).

## CREATE

`CREATE` (6.1.1000) makes a word that gives the address of the data
space after it, which nothing has yet been reserved in; the words
after it reserve and fill it.  It is how a table, an array or a record
is made, and with `DOES>` how new kinds of word are (chapter 6).

```{.forth .run}
CREATE PRIMES  2 , 3 , 5 , 7 , 11 ,
: PRIME ( i -- n )  CELLS PRIMES + @ ;
3 PRIME .  0 PRIME . CR
CREATE GREETING  CHAR h C, CHAR i C,
GREETING 2 TYPE CR
```

```{.output}
7 2 
hi
```

`>BODY` gives, from the execution token of a word `CREATE` made, the
same address the word itself gives.

## Structures

The Facility word set's structure words (10.6.2) name the fields of a
record by their offsets.  Between `BEGIN-STRUCTURE` and `END-STRUCTURE`
each field word adds its size to the running offset and defines a word
that adds the field's offset to an address; the structure's name is
then a constant, its size.

| Word | Stack | |
|---|---|---|
| `BEGIN-STRUCTURE` | ( "name" -- addr 0 ) | name: ( -- u ), the size |
| `END-STRUCTURE` | ( addr n -- ) | |
| `+FIELD` | ( n1 n2 "name" -- n3 ) | a field of n2 bytes, not aligned |
| `FIELD:` | ( n1 "name" -- n2 ) | a cell, aligned |
| `CFIELD:` | ( n1 "name" -- n2 ) | a byte |
| `FFIELD:` | ( n1 "name" -- n2 ) | a float, aligned |

```{.forth .run}
BEGIN-STRUCTURE POINT
  FIELD: P.X
  FIELD: P.Y
END-STRUCTURE
CREATE ORIGIN  POINT ALLOT
3 ORIGIN P.X !  4 ORIGIN P.Y !
ORIGIN P.X @ DUP *  ORIGIN P.Y @ DUP * + . CR
```

```{.output}
25 
```

A float is aligned to 4 bytes, as a SLOW-32 double is: `FALIGNED`,
`DFALIGNED` and `SFALIGNED` are `ALIGNED`.
