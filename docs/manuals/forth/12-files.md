# Files

The File-Access word set (11) is complete.  A file is named by a
string, as the host names it, and a relative name is taken from the
directory the program was started in.  An open file is a fileid, a
cell.

## Results

Every file word gives an ior, an I/O result: 0 for success, and
otherwise a code that `THROW` takes (chapter 10), from -62 ("CLOSE-FILE
failed") to -76.  The usual way is to `THROW` it and let a `CATCH`
further out decide:

```{.forth}
S" data.txt" R/O OPEN-FILE THROW  VALUE FID
```

## The words

| Word | Stack |
|---|---|
| `R/O` `W/O` `R/W` | ( -- fam ), the access method: read, write, both |
| `BIN` | ( fam -- fam' ), the same for binary; it changes nothing here |
| `CREATE-FILE` | ( c-addr u fam -- fileid ior ), a new, empty file, or an old one emptied |
| `OPEN-FILE` | ( c-addr u fam -- fileid ior ) |
| `CLOSE-FILE` | ( fileid -- ior ) |
| `READ-FILE` | ( c-addr u1 fileid -- u2 ior ), u2 less than u1 at the end |
| `READ-LINE` | ( c-addr u1 fileid -- u2 flag ior ) |
| `WRITE-FILE` | ( c-addr u fileid -- ior ) |
| `WRITE-LINE` | ( c-addr u fileid -- ior ), with a line feed after |
| `FILE-POSITION` | ( fileid -- ud ior ) |
| `REPOSITION-FILE` | ( ud fileid -- ior ) |
| `FILE-SIZE` | ( fileid -- ud ior ) |
| `RESIZE-FILE` | ( ud fileid -- ior ), cut short or filled with zeros |
| `FLUSH-FILE` | ( fileid -- ior ) |
| `FILE-STATUS` | ( c-addr u -- x ior ), ior 0 if the file exists |
| `DELETE-FILE` | ( c-addr u -- ior ) |
| `RENAME-FILE` | ( c-addr1 u1 c-addr2 u2 -- ior ) |
| `INCLUDE-FILE` `INCLUDED` `INCLUDE` | interpret a file (below) |
| `REQUIRED` `REQUIRE` | the same, if not done before |
| `S"` `S\"` `(` | as in chapter 8, and `(` across lines in a file |
| `SOURCE-ID` | ( -- 0 \| -1 \| fileid ), what is being interpreted |
| `REFILL` | ( -- flag ), the next line of it |

Positions and sizes are double numbers (chapter 9).

## Lines

`READ-LINE` reads up to the end of a line, or u1 characters if the
line is longer, and gives how many it put in the buffer, without the
line's end.  The flag is false only when there was nothing left to
read.  A line may end with a line feed or with a carriage return and a
line feed; the last line need not end at all.  A line longer than
the buffer comes back in pieces, one call each.

```{.forth .run}
CREATE LINE 80 ALLOT  0 VALUE FID
: WRITE-POEM ( -- )
  S" poem.txt" W/O CREATE-FILE THROW TO FID
  S" The fog comes" FID WRITE-LINE THROW
  S" on little cat feet." FID WRITE-LINE THROW
  FID CLOSE-FILE THROW ;
: SHOW ( c-addr u -- )   \ each line numbered
  R/O OPEN-FILE THROW TO FID  1
  BEGIN LINE 80 FID READ-LINE THROW WHILE
    OVER 2 .R SPACE  LINE SWAP TYPE CR  1+
  REPEAT 2DROP  FID CLOSE-FILE THROW ;
WRITE-POEM  S" poem.txt" SHOW
S" poem.txt" R/O OPEN-FILE THROW TO FID
FID FILE-SIZE THROW D.  FID CLOSE-FILE THROW
S" poem.txt" DELETE-FILE THROW  S" poem.txt" FILE-STATUS NIP 0<> . CR
```

```{.output}
 1 The fog comes
 2 on little cat feet.
34 -1 
```

## Errors

A file that is not there makes `OPEN-FILE` give a nonzero ior and a
fileid that means nothing.  With `CATCH`, a word can try and say what
went wrong:

```{.forth .run .unlike}
: OPEN? ( c-addr u -- )
  2DUP TYPE  R/O OPEN-FILE ?DUP IF
    NIP ."  cannot be opened, ior " . CR
  ELSE ."  opened" CR CLOSE-FILE THROW THEN ;
S" no-such-file.txt" OPEN?
S" ex.fth" OPEN?
```

```{.output}
no-such-file.txt cannot be opened, ior -69 
ex.fth opened
```

gforth gives the host's error number in place of -69.

## Including files

`INCLUDED` ( i*x c-addr u -- j*x ) opens a file and interprets it line
by line, as the text interpreter interprets the terminal; `INCLUDE`
takes the name from the input.  `INCLUDE-FILE` ( i*x fileid -- j*x )
does it for a file already open.  `REQUIRED` and `REQUIRE` include a
file only if it was not included before, under the same name.

A relative name given in a file being included is looked for beside
that file first, and then from the directory the program was started
in, as gforth looks.  A library can then include its own parts by
their bare names wherever it is:

```{.forth}
\ lib/stack.fth
REQUIRE stack-core.fth      \ lib/stack-core.fth
REQUIRE stack-print.fth     \ lib/stack-print.fth
```

Files may be included eight deep, one inside another, and a line in
one may be 4096 characters long.  An error in an included file that
is not caught gives up that file and every file that included it,
with the name of the file and the line (chapter 2).

The standard's `S"`, `S\"` and `(` (11.6.1) work in files as they do at
the terminal, and `(` may go on across lines, to the first `)`.
