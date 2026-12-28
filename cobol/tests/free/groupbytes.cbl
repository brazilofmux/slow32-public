*> A MOVE with a group on either side takes the bytes as they are (85 VI-104
*> general rule 4), a group of varying length too: it made digits of the
*> number.  And INITIALIZE of an item that is itself a REDEFINES (2023
*> 14.9.20.4 rule 5a3) set only its numeric and alphanumeric items by
*> default, REPLACING none (cobol ISSUES-171).
identification division.
program-id. groupbytes.
data division.
working-storage section.
01 k pic 9 value 3.
01 g.
  05 g1 pic x(3).
  05 t pic x occurs 1 to 5 depending on k.
01 p pic 9(3)pp value 25400.
01 v pic s9(3) value -12.
01 e pic zz9.9 value "  1.5".
01 n pic 9(4) value 1.
01 b.
  05 b1 pic x(6) value "zzzzzz".
01 c redefines b.
  05 c1 pic x(2).
  05 c2 pic zz9.
  05 c3 pic 9.
procedure division.
  move p to g display "[" g "]"
  move v to g display "[" g "]"
  move e to g display "[" g "]"
  move "0042xx" to g move g to e display "[" e "]"
  move g to n if n = 42 display "42" end-if
  initialize c display "[" b "]"
  initialize c replacing numeric-edited data by 7 alphanumeric data by "q" display "[" b "]"
  stop run.
