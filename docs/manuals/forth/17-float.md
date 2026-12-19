# Floating Point

The Floating-Point word set (12) is complete, its extension words
included.  A float is an IEEE double, as C's `double` is on SLOW-32:
53 bits of significand, about 16 decimal digits, from about 1E-308 to
1E308.

## The floating-point stack

Floats have a stack of their own, 1024 deep; the data stack never
holds them.  A word's stack effect shows them after `F:`:

```
F+   ( F: r1 r2 -- r3 )
F>S  ( -- n ) ( F: r -- )
```

An empty floating-point stack is error -45, a full one -44.
`FDEPTH` gives how many it holds, and `THROW` puts its depth back as
it does the data stack's (chapter 10).

## Numbers

A number with an `E` in it is a float (12.3.7): digits, perhaps a
point and more digits, `E`, and perhaps a sign and an exponent.
`1E`, `1.5E0`, `-2.5E-3`, `25E-1` are floats; `1.5` with no `E` is a
double-cell integer (chapter 9).  Floats are read only while `BASE` is
ten.

`>FLOAT` ( c-addr u -- true | false ) ( F: -- r | ) reads a float from
a string, a little more freely: the `E` may be left out (`S" 1.5"`),
and a string of spaces is 0.

## Output

| Word | Example, for 1234.5 |
|---|---|
| `F.` | `1234.5` |
| `FS.` | `1.23450000000000E3`, one digit before the point |
| `FE.` | `1.23450000000000E3`, the exponent a multiple of 3 |

`PRECISION` is the number of significant digits these write, 15 to
start with, and `SET-PRECISION` sets it.  `F.` leaves off the zeros at
the end, and writes the number without an exponent however large or
small it is.  Infinities and NaNs are written `inf`, `-inf` and `nan`.

```{.forth .run}
1E 3E F/ FDUP F. FDUP FS. FE. CR
6 SET-PRECISION  2E FSQRT F.  1E9 7E F/ F.  CR  15 SET-PRECISION
12345.678E FE.  0.000123E FE. CR
```

```{.output}
0.333333333333333 3.33333333333333E-1 333.333333333333E-3 
1.41421 142857000. 
12.3456780000000E3 123.000000000000E-6 
```

`REPRESENT` ( c-addr u -- n flag1 flag2 ) ( F: r -- ) gives the
digits themselves, for a program that formats its own: u digits at
c-addr, the exponent n, flag1 true if r is negative, and flag2 true
if the digits are valid.

## Arithmetic and functions

| Words | |
|---|---|
| `F+` `F-` `F*` `F/` `FNEGATE` `FABS` | |
| `F**` `FSQRT` `FEXP` `FEXPM1` `FLN` `FLNP1` `FLOG` `FALOG` | powers and logarithms; `FALOG` is 10 to the r |
| `FSIN` `FCOS` `FTAN` `FSINCOS` `FASIN` `FACOS` `FATAN` `FATAN2` | in radians |
| `FSINH` `FCOSH` `FTANH` `FASINH` `FACOSH` `FATANH` | |
| `FMAX` `FMIN` `FROUND` `FTRUNC` `FLOOR` | `FROUND` rounds a half to the even neighbour |
| `F0<` `F0=` `F<` `F~` | comparisons |

Arithmetic follows IEEE 754: division by zero gives an infinity, and
an invalid operation, such as the square root of -1, a NaN; neither
throws.

`F~` ( F: r1 r2 r3 -- ) ( -- flag ) compares with a tolerance r3: if
r3 is positive, true if |r1 - r2| < r3; if 0, true if r1 and r2 are
the same bits; if negative, true if |r1 - r2| < |r3| times |r1| + |r2|,
a relative tolerance.

```{.forth .run}
: HYPOT ( F: a b -- c )  FDUP F* FSWAP FDUP F* F+ FSQRT ;
3E 4E HYPOT F. CR
-1E FACOS FDUP F. 4E F/ FTAN F. CR
0.1E 0.2E F+ 0.3E 0E F~ .  0.1E 0.2E F+ 0.3E 1E-12 F~ . CR
```

```{.output}
5. 
3.14159265358979 1. 
0 -1 
```

With a tolerance of 0, `F~` asks for the same bits, and 0.1 + 0.2 is
not 0.3 in binary, as in C; with a small one, it is near enough.

## Conversions

| Word | Stack |
|---|---|
| `S>F` `D>F` | ( n -- ) or ( d -- ), ( F: -- r ) |
| `F>S` `F>D` | ( F: r -- ), ( -- n ) or ( -- d ), toward zero |

A float out of range of the integer gives the largest or smallest
integer.

## Memory and definitions

| Words | |
|---|---|
| `F@` `F!` | a float at an aligned address |
| `SF@` `SF!` `DF@` `DF!` | an IEEE single (4 characters) or double (8) |
| `FLOATS` `FLOAT+` `FALIGN` `FALIGNED` | and the `SF` and `DF` forms of each |
| `FVARIABLE` `FCONSTANT` `FVALUE` `FLITERAL` | as their cell forms; `TO` sets an `FVALUE` |
| `FFIELD:` `SFFIELD:` `DFFIELD:` | fields of a structure (chapter 14) |

A float is 8 characters, aligned to the cell.  `SF!` rounds to the
nearest single: `2.1E PAD SF! PAD SF@ F.` gives `2.09999990463257`.

```{.forth .run}
3 CONSTANT N
CREATE XS  N FLOATS ALLOT
1.5E XS F!  2.5E XS FLOAT+ F!  4E XS 2 FLOATS + F!
: MEAN ( -- ) ( F: -- r )
  0E  N 0 DO  XS I FLOATS + F@ F+  LOOP  N S>F F/ ;
MEAN F. CR
```

```{.output}
2.66666666666667 
```

## In forthc

forthc does not take floating point; a program that uses it runs in
the kernel (chapter 21).
