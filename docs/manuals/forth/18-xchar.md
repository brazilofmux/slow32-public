# Extended Characters

The Extended-Character word set (18) is complete.  An xchar is a
Unicode code point, and text in memory is UTF-8: one to four
characters an xchar, the characters of the rest of this manual being
bytes.

Strings stay what they were.  `S"`, `TYPE`, `COMPARE`, `SEARCH` and
the file words move and count bytes, and UTF-8 passes through them
unchanged; `S" é" NIP` is 2.  The words of this chapter are for a
program that needs to see the xchars themselves.

```{.forth .run}
S" naïve café" 2DUP TYPE SPACE NIP . CR
: XCOUNT ( c-addr u -- n )   \ xchars in a string
  0 -ROT OVER + SWAP ?DO 1+ I XC@+ DROP I - +LOOP ;
S" naïve café" XCOUNT . CR
```

```{.output}
naïve café 12 
10 
```

## The words

| Word | Stack | |
|---|---|---|
| `XC@+` | ( xc-addr1 -- xc-addr2 xchar ) | the xchar at xc-addr1, and the address after it |
| `XC!+` | ( xchar xc-addr1 -- xc-addr2 ) | store it as UTF-8 |
| `XC!+?` | ( xchar xc-addr1 u1 -- xc-addr2 u2 flag ) | store it if it fits in u1 |
| `XC,` | ( xchar -- ) | compile it |
| `XC-SIZE` | ( xchar -- u ) | its size in UTF-8, 1 to 4 |
| `X-SIZE` | ( xc-addr u1 -- u2 ) | the size of the first xchar of a string |
| `XCHAR+` `XCHAR-` | ( xc-addr1 -- xc-addr2 ) | the next xchar, the one before |
| `+X/STRING` | ( xc-addr1 u1 -- xc-addr2 u2 ) | the string without its first xchar |
| `X\STRING-` | ( xc-addr u1 -- xc-addr u2 ) | the string without its last |
| `-TRAILING-GARBAGE` | ( xc-addr u1 -- xc-addr u2 ) | without an xchar cut short at the end |
| `XEMIT` | ( xchar -- ) | write it |
| `XKEY` `XKEY?` | ( -- xchar ), ( -- flag ) | read one; is one there |
| `XC-WIDTH` | ( xchar -- n ) | its width on a terminal: 0, 1 or 2 |
| `X-WIDTH` | ( xc-addr u -- n ) | a string's width |
| `XHOLD` | ( xchar -- ) | `HOLD` for an xchar (chapter 4) |
| `EKEY>XCHAR` | ( x -- xchar true \| x false ) | a key as an xchar |

With this word set, `CHAR` and `[CHAR]` give the xchar their name
begins with, `PARSE` takes an xchar as its delimiter, and `EKEY` reads
a whole xchar; `EKEY>CHAR` is true only of the characters below 128.
(gforth 0.7.3 has no `XC,` or `XC!+`.)

```{.forth .run .unlike}
CHAR € .  $1F600 XC-SIZE . CR
: EURO ( n -- )  0 <# #S [CHAR] € XHOLD #> TYPE ;
42 EURO CR
CREATE SMILE  $1F600 XC,
SMILE 4 TYPE SPACE  SMILE 4 X-WIDTH . CR
```

```{.output}
8364 4 
€42
😀 2 
```

## Widths

`XC-WIDTH` gives how many columns a terminal gives an xchar: 0 for
the marks that combine with the xchar before them, 2 for the wide
ones of East Asian scripts and most emoji, 1 for the rest.  The
widths are from the Unicode 16.0 data; `X-WIDTH` adds them up, which
is what lining text up in columns wants.  (gforth 0.7.3's `X-WIDTH`
counts bytes, and lines these up wrongly.)

```{.forth .run .unlike}
: COLUMN ( c-addr u width -- )   \ the text, then spaces to the width
  >R 2DUP TYPE X-WIDTH R> SWAP - 0 MAX SPACES ;
: ROW ( c-addr u c-addr2 u2 -- )  2SWAP 8 COLUMN TYPE CR ;
S" tea" S" 1.50" ROW
S" café" S" 2.75" ROW
S" 日本茶" S" 3.00" ROW
```

```{.output}
tea     1.50
café    2.75
日本茶  3.00
```

## Names

Words may have names in UTF-8.  A name is found without regard to
the case of the letters a to z, but other letters must match as they
are written: `é` and `É` name two words.

## Malformed text

The words read UTF-8 as it should be written.  A byte that cannot
begin an xchar is an xchar of its own; what an ill-formed sequence
reads as, or where `XCHAR-` goes in one, is not defined (an
ambiguous condition, 18.3).  `-TRAILING-GARBAGE` is the way to
deal with text cut off in the middle of an xchar, as a fixed-size
buffer may cut it.
