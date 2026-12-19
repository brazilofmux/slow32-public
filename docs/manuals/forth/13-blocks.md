# Blocks

Before Forth ran under operating systems it kept everything, source
and data alike, in blocks: 1024 characters each, numbered from 1, read
and written whole.  The Block word set (7) is complete here, and the
blocks are kept in a file: `blocks.fb` in the current directory, made
when a block is first wanted, unless `OPEN-BLOCKS` names another.
Block u is at (u-1)\*1024 in it.

## Buffers

`BLOCK` ( u -- a-addr ) gives the address of a buffer holding block u,
reading it in if it is not in one.  The block is there until the next
`BLOCK` or `BUFFER` call, after which the address is not to be relied
on: a program fetches it again rather than keeping it.

| Word | Stack | |
|---|---|---|
| `BLOCK` | ( u -- a-addr ) | block u, read in if need be |
| `BUFFER` | ( u -- a-addr ) | a buffer for block u, not read in |
| `UPDATE` | ( -- ) | the last block given has been changed |
| `SAVE-BUFFERS` | ( -- ) | write every changed block |
| `FLUSH` | ( -- ) | write them, and unassign every buffer |
| `EMPTY-BUFFERS` | ( -- ) | unassign every buffer, writing nothing |
| `OPEN-BLOCKS` | ( c-addr u -- ) | flush, and use the file named |
| `USE` | ( "name" -- ) | the same, the name from the input |
| `LOAD` | ( i*x u -- j*x ) | interpret block u |
| `THRU` | ( i*x u1 u2 -- j*x ) | load u1 to u2 |
| `LIST` | ( u -- ) | write block u as sixteen lines of 64 |
| `BLK` | ( -- a-addr ) | the block being interpreted, 0 if none |
| `SCR` | ( -- a-addr ) | the block last `LIST`ed |

`OPEN-BLOCKS` and `USE` are gforth's; the rest are the standard's.

There are eight buffers.  For a block in none of them, `BLOCK` takes
the one used longest ago, writing it first if `UPDATE` marked it; the
block being interpreted keeps its buffer.  A block past the end of
the file reads as spaces, and writing one makes the file longer.
Block 0 is error -35, "invalid block number".

`UPDATE` marks the block, and the block is written when its buffer is
taken, by `SAVE-BUFFERS` or `FLUSH`, or when the program ends: `BYE`
and the end of the input write every block still marked, as gforth
does.  If one cannot be written, the program says so and its exit
status is 1.

```{.forth .run}
S" notes.fb" OPEN-BLOCKS
: NOTE! ( c-addr u blk -- )   \ a block's text, spaces after it
  BUFFER DUP 1024 BL FILL SWAP MOVE UPDATE ;
: NOTE. ( blk -- )   \ its text up to the first two spaces
  BLOCK 1024 BEGIN 2DUP S"   " SEARCH NIP NIP WHILE 1- REPEAT
  -TRAILING TYPE CR ;
S" Buy milk." 1 NOTE!  S" Call home." 2 NOTE!  FLUSH
2 NOTE.  1 NOTE.
```

```{.output}
Call home.
Buy milk.
```

## Source in blocks

`LOAD` interprets a block as one line of 1024 characters, with `BLK`
the block's number.  `\` in a block ends at the end of its line of 64,
so a block is written as sixteen lines.  `THRU` loads several, and
`REFILL` in a block goes on to the next.

```{.forth .run}
S" source.fb" OPEN-BLOCKS
: LINE! ( c-addr u blk line -- )   \ one line of 64 into a block
  64 * SWAP BLOCK + SWAP MOVE UPDATE ;
1 BUFFER 1024 BL FILL UPDATE  2 BUFFER 1024 BL FILL UPDATE
S" \ squares and cubes" 1 0 LINE!
S" : SQUARE ( n -- n*n ) DUP * ;" 1 1 LINE!
S" : CUBE ( n -- n*n*n ) DUP SQUARE * ;" 2 0 LINE!
1 2 THRU  3 SQUARE . 3 CUBE . CR
```

```{.output}
9 27 
```

Blocks were the whole file system of early Forths, and a block editor
the way to change them; here files serve for source, and blocks are
for a program that wants storage of fixed-size records, or for old
code kept in them.
