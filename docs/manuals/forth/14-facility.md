# The Terminal, Time and Structures

The Facility word set (10) is complete.  Its words are of three
kinds: the terminal, the time, and data structures.

## The terminal

| Word | Stack | |
|---|---|---|
| `KEY` | ( -- char ) | the next character of the input, waiting for it |
| `KEY?` | ( -- flag ) | true if a character is there to be read |
| `EKEY` | ( -- x ) | the next key, a character or another key |
| `EKEY?` | ( -- flag ) | true if a key is there to be read |
| `EKEY>CHAR` | ( x -- x false \| char true ) | the key as a character, if it is one |
| `EKEY>FKEY` | ( x -- u flag ) | true if the key is not a character |
| `EMIT?` | ( -- flag ) | true: `EMIT` never waits here |
| `AT-XY` | ( u1 u2 -- ) | move the cursor to column u1, row u2, from 0 |
| `PAGE` | ( -- ) | clear the screen, the cursor at 0 0 |

`KEY` and `KEY?` read the same input the text interpreter reads: a
program run as `s32forth prog.fth < answers.txt` reads its answers
from the file.

```{.forth .run}
: ASK ( -- flag )   \ y or n, the rest of the line passed over
  ." Continue? " KEY DUP EMIT CR
  BEGIN KEY? WHILE KEY 10 = UNTIL THEN
  [CHAR] y = ;
: GO  ASK IF ." going on" ELSE ." stopped" THEN CR ;
GO
```

```{.input}
yes
```

```{.output}
Continue? y
going on
```

`AT-XY` and `PAGE` write the ANSI escape sequences that terminals
since the VT100 take: ESC `[` row `;` column `H`, and ESC `[2J`.

A terminal sends the keys that are not characters as escape
sequences, ESC `[` or ESC `O` and then more.  `EKEY` reads them
whole, and gives a number above every character, one of the
standard's names:

| Keys | Words |
|---|---|
| arrows | `K-UP` `K-DOWN` `K-LEFT` `K-RIGHT` |
| the others | `K-HOME` `K-END` `K-PRIOR` `K-NEXT` `K-INSERT` `K-DELETE` |
| function keys | `K-F1` to `K-F12` |
| held with them | `K-SHIFT-MASK` `K-CTRL-MASK` `K-ALT-MASK`, ORed in |

So Ctrl+Up is `K-UP K-CTRL-MASK OR`.  A sequence for a key with no
name gives `$40000000`, which is no character; ESC followed by
anything else gives ESC, and the character after it comes from the
next `EKEY`.

```{.forth}
: MOVE-CURSOR ( -- )
  EKEY EKEY>CHAR IF ." the character " EMIT EXIT THEN
  CASE K-UP OF ." up" ENDOF  K-DOWN OF ." down" ENDOF
       K-UP K-CTRL-MASK OR OF ." to the top" ENDOF
       ." another key" ENDCASE ;
```

## Time

| Word | Stack | |
|---|---|---|
| `MS` | ( u -- ) | wait u milliseconds |
| `TIME&DATE` | ( -- +n1 +n2 +n3 +n4 +n5 +n6 ) | second, minute, hour, day, month, year |

`TIME&DATE` gives the host's local time, the year in full.  `MS`
takes an unsigned number: `-1 MS` waits some 49 days.

```{.forth}
: .TIME ( -- )   \ hh:mm:ss
  TIME&DATE DROP DROP DROP
  2 0 .R [CHAR] : EMIT  2 0 .R [CHAR] : EMIT  2 0 .R ;
```

(`.R` pads with spaces; for zeros, pictured output, chapter 4:
`0 <# # # #> TYPE`.)

## Structures

`BEGIN-STRUCTURE` and `END-STRUCTURE` name a structure, the size of it
a constant, and the words between name its fields, each a word that
adds the field's offset to an address.

| Word | Stack | |
|---|---|---|
| `BEGIN-STRUCTURE` | ( "name" -- struct-sys 0 ) | name gives the size, when done |
| `END-STRUCTURE` | ( struct-sys +n -- ) | |
| `+FIELD` | ( n1 n2 "name" -- n3 ) | a field of n2 characters, at n1 |
| `FIELD:` `CFIELD:` | ( n1 "name" -- n2 ) | a cell, aligned; a character |
| `FFIELD:` `SFFIELD:` `DFFIELD:` | ( n1 "name" -- n2 ) | floating-point fields (chapter 17) |

```{.forth .run .unlike}
BEGIN-STRUCTURE POINT
  FIELD: P.X
  FIELD: P.Y
END-STRUCTURE
BEGIN-STRUCTURE PERSON
  CFIELD: AGE
  FIELD:  HEIGHT        \ aligned: three characters are passed over
  20 +FIELD FULL-NAME
END-STRUCTURE
POINT . PERSON . CR
CREATE ORIGIN POINT ALLOT  3 ORIGIN P.X !  4 ORIGIN P.Y !
ORIGIN P.X @ ORIGIN P.Y @ + . CR
0 AGE . 0 HEIGHT . 0 FULL-NAME . CR
```

```{.output}
8 28 
7 
0 4 8 
```

gforth, with cells of 8 characters, gives 16 for `POINT`, 36 for
`PERSON`, and 0 8 16.
