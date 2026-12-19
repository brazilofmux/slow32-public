# Double Numbers

A double number is two cells, 64 bits, the high cell on top of the
stack (3.1.4): from -9223372036854775808 to 9223372036854775807 signed,
and up to 18446744073709551615 unsigned.  A stack comment writes one as
`d` (or `ud`), and it takes two places on the stack.

A number written with a `.` at its end is a double (chapter 3):
`1.` is 1 as a double, and `$FF.` 255.  `S>D` makes a single number a
double, and `D>S` a double a single, when it fits in one.

## The Double-Number word set

| Word | Stack | |
|---|---|---|
| `D+` `D-` | ( d1 d2 -- d3 ) | modulo 2 to the 64th |
| `DNEGATE` `DABS` | ( d -- d' ) | |
| `D2*` `D2/` | ( d -- d' ) | `D2/` keeps the sign |
| `DMAX` `DMIN` | ( d1 d2 -- d3 ) | |
| `M+` | ( d n -- d' ) | add a single number |
| `M*/` | ( d n1 +n2 -- d' ) | d times n1 over n2, the product in three cells |
| `D=` `D<` | ( d1 d2 -- flag ) | |
| `DU<` | ( ud1 ud2 -- flag ) | unsigned |
| `D0=` `D0<` | ( d -- flag ) | |
| `D>S` | ( d -- n ) | |
| `D.` | ( d -- ) | write it, then a space |
| `D.R` | ( d width -- ) | right-aligned |
| `2CONSTANT` | ( d "name" -- ) | name: ( -- d ) |
| `2VARIABLE` | ( "name" -- ) | name: ( -- a-addr ), two cells |
| `2VALUE` | ( d "name" -- ) | name: ( -- d ); `TO` changes it |
| `2LITERAL` | ( d -- ) ( -- d ) | compile a double |
| `2ROT` | ( d1 d2 d3 -- d2 d3 d1 ) | |

With the Core's `M*` and `UM*`, which give a double product, and
`UM/MOD`, `SM/REM` and `FM/MOD`, which divide one (chapter 4), these
are the whole of double arithmetic.  There is no double divided by a
double.

```{.forth .run}
\ a population, grown by 3% a year for 10 years
2VARIABLE PEOPLE  8000000000. PEOPLE 2!
: GROW ( -- )  PEOPLE 2@ 103 100 M*/ PEOPLE 2! ;
: YEARS ( n -- )  0 ?DO GROW LOOP ;
10 YEARS  PEOPLE 2@ D. CR
PEOPLE 2@ 1000000. D< . CR
```

```{.output}
10751331032 
0 
```

`M*/` keeps the product of d and n1 in three cells before it divides,
so that `8000000000. 103 100 M*/` loses nothing in between.  Its
quotient is rounded as `/` rounds, toward zero (chapter 4): gforth
rounds it floored, toward minus infinity, so the two differ when the
product is negative and does not divide evenly.

```{.forth .run .unlike}
-100. 3 7 M*/ D. CR
```

```{.output}
-42 
```

## Double numbers as text

`D.` and `D.R` write a double in `BASE`; `<#`, `#`, `#S` and `#>`
(chapter 8) work on doubles already, and write one as easily as a
single.

```{.forth .run}
: COMMAS ( ud -- )   \ with a comma between each three digits
  <# BEGIN 2DUP 1000. DU< 0= WHILE # # # [CHAR] , HOLD REPEAT
  #S #> TYPE ;
1234567890123. COMMAS CR
```

```{.output}
1,234,567,890,123
```
