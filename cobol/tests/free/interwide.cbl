*> Intermediate results past 18 digits are kept whole (cobol ISSUES-172):
*> fraction digits were dropped to make room, and a relation whose power
*> or product did not fit took the wrong branch.  MULTIPLY and DIVIDE with
*> several receivers evaluate the multiplier and the divisor once, before
*> the first store (X3.23-1985's own example of MULTIPLY a(i) BY i, a(i)).
*> No oracle: GnuCOBOL reads x again for y after changing it.
identification division.
program-id. interwide.
data division.
working-storage section.
01 wa pic 9v9(6) value 9.999999.
01 wb pic s9(8)v9(4) value 95997095.3545.
01 r pic 9(7)v9(3).
01 x pic 9(4)v99 value 12.5.
01 y pic 9(4)v99 value 3.
01 k5x pic s9(3)v9(9) comp-5 value 1.
01 big pic 9(12) value 828571364075.
procedure division.
  compute r = (wa ** 3) ** 2 display r
  if 5 - wb ** 3 > 7 display "wrong" else display "less" end-if
  if wb * wb * wb < 1 display "wrong" else display "more" end-if
  multiply x by x y display x " " y
  move 12.5 to x move 100 to y
  divide x into x y display x " " y
  compute k5x = big * 4 on size error display "size error" not on size error display "wrong" end-compute
  stop run.
