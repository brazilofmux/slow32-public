# The Stacks and Arithmetic

## Cells

A cell is 32 bits.  The same cell is a signed number, from -2147483648
to 2147483647, an unsigned one, from 0 to 4294967295, an address, a
character or a flag, as the word that takes it decides (3.1).  A
double number is two cells, the high cell on top (chapter 9).  A flag
is false when it is 0; a word that gives a flag gives -1, all bits set,
for true, and `TRUE` and `FALSE` are those two.

Arithmetic on cells is modulo 2 to the 32nd: `2147483647 1+` is
-2147483648, and nothing says so.  Only division reports its errors.

## The data stack

Words take their arguments from the data stack and leave their results
there.  A stack comment, `( before -- after )`, says what a word takes
and leaves, the top of the stack on the right.

| Word | Stack |
|---|---|
| `DUP` | ( x -- x x ) |
| `DROP` | ( x -- ) |
| `SWAP` | ( x1 x2 -- x2 x1 ) |
| `OVER` | ( x1 x2 -- x1 x2 x1 ) |
| `ROT` | ( x1 x2 x3 -- x2 x3 x1 ) |
| `-ROT` | ( x1 x2 x3 -- x3 x1 x2 ) |
| `NIP` | ( x1 x2 -- x2 ) |
| `TUCK` | ( x1 x2 -- x2 x1 x2 ) |
| `?DUP` | ( x -- 0 \| x x ) |
| `PICK` | ( xu ... x0 u -- xu ... x0 xu ) |
| `ROLL` | ( xu xu-1 ... x0 u -- xu-1 ... x0 xu ) |
| `DEPTH` | ( -- n ) |
| `2DUP` `2DROP` `2SWAP` `2OVER` | the same, on pairs |
| `2ROT` | ( x1 x2 x3 x4 x5 x6 -- x3 x4 x5 x6 x1 x2 ) |

`.S` writes the stack without changing it: the depth in angle brackets,
then the cells from the bottom up, as gforth writes it.

```{.forth .run}
1 2 3 ROT .S CR
4 1 ROLL .S CR
2 PICK . DEPTH . CR
```

```{.output}
<3> 2 3 1 
<4> 2 3 4 1 
3 4 
```

The data stack holds 2,048 cells.  Taking more than it holds is said
between words (-4, "stack underflow", chapter 3); putting more on it
stops the kernel, as the engine refuses the write.

## The return stack

The return stack holds where each word goes back to when it is done,
and the parameters of `DO` loops.  A definition may keep a cell there
for a while, if it takes it back before it ends, and before a loop
that was entered after it ends; `I` and `J` are the loops' counters,
not what was put there (6.1.0580).

| Word | Stack |
|---|---|
| `>R` | ( x -- ) ( R: -- x ) |
| `R>` | ( -- x ) ( R: x -- ) |
| `R@` | ( -- x ) ( R: x -- x ) |
| `2>R` `2R>` `2R@` | the same, on a pair |
| `N>R` | ( xn .. x1 n -- ) ( R: -- xn .. x1 n ) |
| `NR>` | ( -- xn .. x1 n ) ( R: xn .. x1 n -- ) |

```{.forth .run}
: 3DUP ( a b c -- a b c a b c )  >R 2DUP R@ -ROT R> ;
1 2 3 3DUP .S CR
```

```{.output}
<6> 1 2 3 1 2 3 
```

The standard does not say what these words do outside a definition,
and a program should use them only inside one.  The return stack holds
2,048 cells, and recursion deeper than it allows
stops the kernel.

## Arithmetic

| Word | Stack | |
|---|---|---|
| `+` `-` `*` | ( n1 n2 -- n3 ) | modulo 2 to the 32nd |
| `/` `MOD` | ( n1 n2 -- n3 ) | quotient, remainder |
| `/MOD` | ( n1 n2 -- rem quot ) | both |
| `*/` | ( n1 n2 n3 -- n4 ) | n1 times n2, divided by n3, the product in two cells |
| `*/MOD` | ( n1 n2 n3 -- rem quot ) | the same, and the remainder |
| `NEGATE` `ABS` | ( n -- n' ) | |
| `MIN` `MAX` | ( n1 n2 -- n3 ) | signed |
| `1+` `1-` | ( n -- n' ) | |
| `2*` `2/` | ( x -- x' ) | `2/` keeps the sign |
| `M*` | ( n1 n2 -- d ) | the whole product, signed |
| `UM*` | ( u1 u2 -- ud ) | the whole product, unsigned |
| `UM/MOD` | ( ud u -- urem uquot ) | |
| `SM/REM` | ( d n -- rem quot ) | symmetric |
| `FM/MOD` | ( d n -- rem quot ) | floored |
| `S>D` | ( n -- d ) | |
| `M+` | ( d n -- d' ) | |

`*/` does not lose the product's high cell: `100000 100000 1000 */`
is 10000000, though 100000 times 100000 is far past a cell.

### Division

The standard lets `/`, `MOD`, `/MOD`, `*/` and `*/MOD` divide either
way, and SLOW-32 divides symmetrically, as the machine's divide
instruction does: the quotient is truncated toward zero, and the
remainder has the dividend's sign.  `FM/MOD` divides floored, the
quotient rounded toward minus infinity and the remainder taking the
divisor's sign; `SM/REM` is the symmetric one.  gforth, by default,
divides floored, so the two differ when the signs do.

```{.forth .run .unlike}
-7 2 /MOD . . CR
-7 S>D 2 SM/REM . . CR
-7 S>D 2 FM/MOD . . CR
```

```{.output}
-3 -1 
-3 -1 
-4 1 
```

Dividing by zero is error -10 ("division by zero"), and a quotient
too large for its cell, as `-2147483648 -1 /` would be, error -11
("result out of range"), from every division word.  Both may be
caught (chapter 10).  `MOD` of -2147483648 by -1 is 0.

## Comparison and logic

| Word | Stack | |
|---|---|---|
| `=` `<>` | ( x1 x2 -- flag ) | |
| `<` `>` | ( n1 n2 -- flag ) | signed |
| `U<` `U>` | ( u1 u2 -- flag ) | unsigned |
| `0=` `0<>` `0<` `0>` | ( n -- flag ) | |
| `WITHIN` | ( n lo hi -- flag ) | lo <= n < hi, signed or unsigned alike |
| `AND` `OR` `XOR` | ( x1 x2 -- x3 ) | bit by bit |
| `INVERT` | ( x -- x' ) | every bit |
| `LSHIFT` `RSHIFT` | ( x u -- x' ) | `RSHIFT` fills with zeros |

Since true is all bits set, `AND`, `OR` and `INVERT` combine flags as
well as bits; `0=` is the way to turn any number into a flag that is
its logical negation.

A shift by 32 or more is left by the standard to the implementation:
here the count is taken modulo 32, as the machine takes it, so `1 32
LSHIFT` is 1.

## Cells and characters in memory

| Word | Stack | |
|---|---|---|
| `CELLS` | ( n -- n*4 ) | the bytes in n cells |
| `CELL+` | ( a-addr -- a-addr+4 ) | |
| `CHARS` | ( n -- n ) | a character is a byte |
| `CHAR+` | ( c-addr -- c-addr+1 ) | |

A program that writes `CELLS` where it means 4 runs as well under
gforth, whose cells are 8 bytes.
