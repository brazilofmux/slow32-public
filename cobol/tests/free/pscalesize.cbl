*> The P positions of a PICTURE are not counted in the size of the item
*> (X3.23-1985 VI-30 5.9.4 rule 8): packed and binary ones had room for
*> them (cobol ISSUES-172).  No oracle: GnuCOBOL agrees but for the size
*> of the binary 9(2)P(3), a byte there; the 1985 scale here starts at two.
identification division.
program-id. pscalesize.
data division.
working-storage section.
01 q1x pic 9(2)p(3) comp-3 value 12000.
01 q2x pic svp(3)9(2) comp-3 value -0.00012.
01 q3x pic 9(2)p(3) comp value 99000.
01 q4x pic 9(4)p comp value 12340.
01 r pic 9(6).
01 ed pic -9.9(6).
procedure division.
  display function length(q1x) " " function length(q2x) " " function length(q3x) " " function length(q4x)
  move q1x to r display r move q3x to r display r move q4x to r display r
  move q2x to ed display ed
  add 1000 to q1x move q1x to r display r
  add 1000 to q3x on size error display "size error" end-add
  stop run.
