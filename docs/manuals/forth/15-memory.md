# Memory Allocation

The dictionary grows at one end only, and what is `ALLOT`ted stays
until a marker takes it away.  For memory that comes and goes, the
Memory-Allocation word set (14) is complete: regions taken from a heap
of 32 megabytes, and given back in any order.

| Word | Stack | |
|---|---|---|
| `ALLOCATE` | ( u -- a-addr ior ) | a region of u characters, its contents undefined |
| `FREE` | ( a-addr -- ior ) | give it back |
| `RESIZE` | ( a-addr1 u -- a-addr2 ior ) | make it u characters, perhaps moved |

The address is aligned for any use, a floating-point number's
included (to 8).  `ALLOCATE` of 0 gives an address all the same, that
`FREE` takes.  When the heap cannot give what is asked, `ALLOCATE`
gives ior -59 ("ALLOCATE failed") and `RESIZE` -61; after a `RESIZE`
that failed, a-addr2 is a-addr1, the region as it was.  `RESIZE` keeps
the contents, up to the smaller of the two sizes, wherever the region
goes.

```{.forth .run}
: GROW ( a-addr u -- a-addr' )   \ RESIZE, or a THROW
  RESIZE THROW ;
0 VALUE TEXT  0 VALUE LEN
: APPEND ( c-addr u -- )   \ add to TEXT, making room
  TEXT LEN 2 PICK + GROW TO TEXT
  TUCK TEXT LEN + SWAP MOVE  LEN + TO LEN ;
16 ALLOCATE THROW TO TEXT
S" Mary had " APPEND  S" a little " APPEND  S" lamb." APPEND
TEXT LEN TYPE CR
TEXT FREE THROW
```

```{.output}
Mary had a little lamb.
```

A region is the program's until it is given back, whatever happens
between: `THROW` does not free it, nor does a marker.  A word that may
throw after it allocates uses `CATCH` to give the region back first,
as chapter 10's clean-up did for `BASE`:

```{.forth}
: WITH-BUFFER ( xt u -- )   \ xt ( a-addr -- ), with a region of u
  ALLOCATE THROW  DUP >R  SWAP CATCH  R> FREE DROP  THROW ;
```

`FREE` of an address that `ALLOCATE` or `RESIZE` did not give, or of
one already freed, is an ambiguous condition (14.6.1.1605): here it
may spoil the heap without a word.  Under the reference emulator's
memcheck mode (`slow32 -m`) such a mistake is reported where it
happens.
