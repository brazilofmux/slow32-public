identification division.
program-id. tvrules.
*> The rules on a table's VALUE clause (2023 13.18.63.3 rules 18-21),
*> each entry reported on its own (an image's error ends its record).
data division.
working-storage section.
01 t.
   05 a pic x value "A" "B" from (1).
   05 b pic x occurs 3 value "A" from (1 1).
   05 c pic x occurs 3 value "A" from (4).
   05 d pic x occurs 3 value "A" from (2) to (1).
01 t2.
   05 e pic x occurs 3 value "AB" "C" from (1).
01 t3.
   05 f pic 9 occurs 3 value "A" 1 from (1).
01 t4.
   05 g occurs 2 value "AB" "CD" from (1).
      10 g1 pic x value "Z".
      10 g2 pic x.
procedure division.
    stop run.
