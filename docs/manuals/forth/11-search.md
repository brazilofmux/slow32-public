# Word Lists and the Search Order

The dictionary is made of word lists.  The text interpreter looks for a
name in the word lists of the search order, the first one first, and
new definitions go into the compilation word list.  At the start both
are FORTH, `FORTH-WORDLIST`, which holds every word of the system
(16.2).

A word list is named by its wid, a cell.  `WORDLIST` makes a new,
empty one; a program usually keeps its wid in a constant.

## The Search-Order word set

| Word | Stack | |
|---|---|---|
| `FORTH-WORDLIST` | ( -- wid ) | the system's word list |
| `WORDLIST` | ( -- wid ) | a new, empty word list |
| `GET-ORDER` | ( -- widn .. wid1 n ) | the search order, wid1 searched first |
| `SET-ORDER` | ( widn .. wid1 n -- ) | set it; -1 for the minimum, FORTH alone |
| `GET-CURRENT` | ( -- wid ) | the compilation word list |
| `SET-CURRENT` | ( wid -- ) | set it |
| `SEARCH-WORDLIST` | ( c-addr u wid -- 0 \| xt 1 \| xt -1 ) | look in one word list; 1 for an immediate word |
| `FIND` | ( c-addr -- c-addr 0 \| xt 1 \| xt -1 ) | look in the search order, for a counted string |
| `DEFINITIONS` | ( -- ) | the first in the order becomes the compilation word list |
| `ALSO` | ( -- ) | repeat the first in the order |
| `ONLY` | ( -- ) | the minimum order, FORTH alone |
| `PREVIOUS` | ( -- ) | drop the first in the order |
| `FORTH` | ( -- ) | make the first in the order FORTH |
| `ORDER` | ( -- ) | write the order and the compilation word list |

The search order holds up to eight word lists, the standard's minimum
(16.3.3); a ninth is error -49 ("search-order overflow").  `ORDER`
writes FORTH and the system's ASSEMBLER and EDITOR by name, and a
program's word lists by their wids.

`ALSO` and `PREVIOUS` push and pop: `ALSO` copies the first word list
so that something may replace the copy, and `PREVIOUS` takes it away
again.  A word that sets the first word list, as `FORTH` does, is
the other half of `ALSO`:

```{.forth .run}
WORDLIST CONSTANT ENGLISH  WORDLIST CONSTANT FRENCH
: SPEAKING ( wid -- )  >R GET-ORDER NIP R> SWAP SET-ORDER ;
ENGLISH SET-CURRENT  : HELLO ." hello" ;  : BYE ." goodbye" ;
FRENCH SET-CURRENT   : HELLO ." bonjour" ;
FORTH-WORDLIST SET-CURRENT
ALSO ENGLISH SPEAKING  HELLO SPACE BYE CR
FRENCH SPEAKING        HELLO CR
PREVIOUS
```

```{.output}
hello goodbye
bonjour
```

`SPEAKING` replaces the first word list, as `FORTH` does.  `BYE` in
the English list hides the system's `BYE` while `ENGLISH` is first,
and the system's is found again after `PREVIOUS`.

The order and the compilation word list stay as they are through an
error: the text interpreter goes on reading with them, as gforth does.

## Libraries and private words

A program keeps its helpers out of the way by defining them in a word
list of their own, and only the words it means to be used in FORTH:

```{.forth .run}
WORDLIST CONSTANT STACK-PRIVATE
GET-ORDER STACK-PRIVATE SWAP 1+ SET-ORDER  STACK-PRIVATE SET-CURRENT
CREATE ITEMS 16 CELLS ALLOT  VARIABLE SP0  0 SP0 !
FORTH-WORDLIST SET-CURRENT
: PUSH ( n -- )  ITEMS SP0 @ CELLS + !  1 SP0 +! ;
: POP ( -- n )  -1 SP0 +!  ITEMS SP0 @ CELLS + @ ;
PREVIOUS
1 PUSH 2 PUSH 3 PUSH  POP . POP . CR
S" ITEMS" STACK-PRIVATE SEARCH-WORDLIST . DROP
S" ITEMS" PAD PLACE PAD FIND NIP . CR
```

```{.output}
3 2 
-1 0 
```

`PUSH` and `POP` were compiled while `STACK-PRIVATE` was in the
order, and keep the words they found there; afterwards `ITEMS` is
found only by asking that word list for it.

## Markers

`MARKER` (chapter 6) puts the search order and the compilation word
list back as they were, and empties every word list of what was
defined after it, the word lists made since included.
