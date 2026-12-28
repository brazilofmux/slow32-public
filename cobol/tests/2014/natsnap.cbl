identification division.
*> A sending part evaluated once for several receivers (cobol ISSUES-173):
*> national parts of computed length kept their class.  No oracle: GnuCOBOL
*> counts bytes in a national part, not characters.
program-id. natsnap.
data division.
working-storage section.
01 t. 05 a pic x(5) occurs 3.
01 tn. 05 an pic n(5) occurs 3.
01 i pic 9 value 1. 01 j pic 9 value 2.
01 x pic x(6). 01 y pic x(6).
01 n pic n(6). 01 m pic n(6).
procedure division.
  move "abcdefghijklmno" to t
  move n"abcde" to an(1) move n"fghij" to an(2) move n"klmno" to an(3)
  move a(i + 1)(2:j) to x y display "[" x "][" y "]"
  move an(2)(2:j) to j n display "[" n "]" move 2 to j
  move an(2)(2:j) to n m display "[" n "][" m "]"
  move an(i + 1)(2:j) to n m display "[" n "][" m "]"
  move a(i + 1)(i + j:) to x y display "[" x "][" y "]"
  move 1 to j move a(i + j)(2:j + 1) to x y display "[" x "][" y "]"
  move an(i + j)(2:j + 1) to n m display "[" n "][" m "]"
  move an(i + j)(2:3) to n m display "[" n "][" m "]"
  stop run.
