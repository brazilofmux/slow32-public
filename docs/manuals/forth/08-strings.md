# Characters and Strings

## Characters

A character is a byte, and a character's address any byte's address
(3.1.2).  `CHAR` and `[CHAR]` give the first character of the next
word, interpreting and compiling; `'a'` is the same as a number
(chapter 3).  `BL` is the space, 32.

| Word | Stack | |
|---|---|---|
| `EMIT` | ( char -- ) | write a character: the low byte of the cell |
| `TYPE` | ( c-addr u -- ) | write u characters |
| `CR` | ( -- ) | end the line |
| `SPACE` | ( -- ) | write a space |
| `SPACES` | ( n -- ) | write n spaces, none if n is not positive |
| `KEY` | ( -- char ) | read a character (chapter 2) |

Text read and written is bytes; UTF-8 passes through as it is, and
the Extended-Character words (chapter 18) count it in characters.

## Strings

A string is an address and a length on the stack, `( c-addr u )`.  A
counted string is an address whose first byte is the length, and the
characters after it; `COUNT` turns one into the other form.

| Word | Stack | |
|---|---|---|
| `S" text"` | ( -- c-addr u ) | the text |
| `S\" text"` | ( -- c-addr u ) | the text, with escapes |
| `C" text"` | ( -- c-addr ) | a counted string, compiled only |
| `." text"` | ( -- ) | write the text |
| `.( text)` | ( -- ) | write the text now, compiling or not |
| `COUNT` | ( c-addr1 -- c-addr2 u ) | a counted string's characters |
| `SLITERAL` | ( c-addr u -- ) ( -- c-addr u ) | compile a string |

Inside a definition, `S"` compiles the text into it; outside one, it
keeps the text in one of four buffers of 256 characters, which later
strings reuse in turn (the standard asks for two, 11.3.4), so a string
made outside a definition lasts for the next three.  A longer one is
error -18 ("parsed string overflow"); inside a definition there is no
limit but the line.

`S\"` (6.2.2266) takes these escapes:

| Escape | | Escape | |
|---|---|---|---|
| `\a` | bell, 7 | `\n` `\l` | line feed, 10 |
| `\b` | backspace, 8 | `\m` | carriage return and line feed |
| `\e` | escape, 27 | `\q` `\"` | `"` |
| `\f` | form feed, 12 | `\r` | carriage return, 13 |
| `\t` | tab, 9 | `\v` | vertical tab, 11 |
| `\z` | 0 | `\\` | `\` |
| `\x`hh | the byte hh, in hexadecimal | | |

`\x` takes the hexadecimal digits that follow it, up to two.  A
backslash before any other character is passed over, and the character
kept.

```{.forth .run}
S" plain" TYPE CR
S\" tab\there, \"quoted\", \x41\x42" TYPE CR
: GREETING ( -- c-addr u )  S" compiled in" ;
GREETING TYPE  GREETING NIP . CR
```

```{.output}
plain
tab	here, "quoted", AB
compiled in11 
```

## Working with strings

| Word | Stack | |
|---|---|---|
| `/STRING` | ( c-addr u n -- c-addr+n u-n ) | drop n characters from the front |
| `-TRAILING` | ( c-addr u -- c-addr u' ) | drop the spaces at the end |
| `COMPARE` | ( c-addr1 u1 c-addr2 u2 -- n ) | -1, 0 or 1, as the first sorts before, with or after the second |
| `SEARCH` | ( c-addr1 u1 c-addr2 u2 -- c-addr3 u3 flag ) | find the second in the first |
| `BLANK` | ( c-addr u -- ) | fill with spaces |
| `CMOVE` `CMOVE>` `MOVE` | | copy (chapter 5) |

`COMPARE` compares byte by byte, as unsigned numbers, and a string that
is the beginning of a longer one sorts first.  `SEARCH` gives, when it
finds the second string, the first from where it was found, and true;
when not, the first as it was, and false.

```{.forth .run}
S" hello world" S" wor" SEARCH . TYPE CR
S" apple" S" apricot" COMPARE .  S" pear" S" pea" COMPARE . CR
S" ##data  " 2 /STRING -TRAILING TYPE .( |) CR
```

```{.output}
-1 world
-1 1 
data|
```

### Substitution

The String word set's substitution words (17.6.2) replace names between
`%` signs in a text by strings a program has given for them.

| Word | Stack | |
|---|---|---|
| `REPLACES` | ( c-addr1 u1 c-addr2 u2 -- ) | the name c-addr2 u2 stands for c-addr1 u1 |
| `SUBSTITUTE` | ( c-addr1 u1 c-addr2 u2 -- c-addr2 u3 n ) | copy the text into the buffer c-addr2 u2, replacing names; n substitutions, or less than 0 if it did not fit |
| `UNESCAPE` | ( c-addr1 u1 c-addr2 -- c-addr2 u2 ) | double every `%`, so `SUBSTITUTE` leaves it alone |

A name not given is left as it is, `%` signs and all; `%%` is one `%`.

```{.forth .run .unlike}
CREATE OUT 80 ALLOT
S" world" S" who" REPLACES
S" hello %who%, 100%% of you" OUT 80 SUBSTITUTE . TYPE CR
```

```{.output}
1 hello world, 100% of you
```

gforth 0.7.3 has no `REPLACES` or `SUBSTITUTE`.

## Numbers as text

| Word | Stack | |
|---|---|---|
| `.` | ( n -- ) | signed, then a space |
| `U.` | ( u -- ) | unsigned, then a space |
| `.R` | ( n width -- ) | signed, right-aligned in width, no space |
| `U.R` | ( u width -- ) | unsigned, the same |
| `D.` `D.R` | ( d -- ) ( d width -- ) | a double number (chapter 9) |
| `?` | ( a-addr -- ) | the cell there, as `.` writes it |

All write in `BASE`.  A number wider than its width is written whole.

### Pictured output

`<#` begins a number's text, built from the right; `#` adds its next
digit, `#S` all that are left (at least one), `HOLD` and `HOLDS` add a
character or a string, `SIGN` a `-` if a number is negative, and `#>`
ends it and gives the text as a string.  The number is a double, as `#`
divides it by `BASE` each time; a single number is made one with `0`,
or `S>D`.

```{.forth .run}
: CENTS ( n -- )   \ a sum in cents, as dollars
  DUP ABS 0  <# # # [CHAR] . HOLD #S [CHAR] $ HOLD ROT SIGN #>
  TYPE ;
123456 CENTS SPACE  -5 CENTS SPACE  0 CENTS CR
: HH:MM ( minutes -- )
  0 <# # 6 BASE ! # DECIMAL [CHAR] : HOLD #S #> TYPE ;
75 HH:MM SPACE 605 HH:MM CR
```

```{.output}
$1234.56 -$0.05 $0.00
1:15 10:05
```

The text is built in a buffer of its own, apart from `PAD` and the
input; it lasts until the next number is written.

## Errors in another base

The text interpreter writes its error reports, the code and the line,
in decimal whatever `BASE` is, and leaves `BASE` as it was.
