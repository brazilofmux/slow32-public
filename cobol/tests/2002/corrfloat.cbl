*> ADD and SUBTRACT CORRESPONDING with a floating-point receiver, refused
*> as more than 18 digits; a float to an alphanumeric item is no MOVE
*> (2023 Table 16: not an integer), so the pair does not correspond
*> (14.7.6 rule 2) -- it moved zeros (cobol ISSUES-171).  No oracle: GnuCOBOL
*> refuses the statement for that pair.
identification division.
program-id. corrfloat.
data division.
working-storage section.
01 a.
  05 x comp-2 value 12.5.
  05 y pic 9(3) value 7.
  05 z pic s9(15)v9(3) value 2.125.
01 b.
  05 x pic x(4) value "----".
  05 y comp-2 value 0.25.
  05 z pic s9(2)v9(16) value 1.
01 e pic -(4)9.999.
procedure division.
  move corr a to b display "[" x of b "]" move y of b to e display e
  add corr a to b on size error display "size error" not on size error display "fine" end-add
  move y of b to e display e move z of b to e display e
  subtract corr a from b
  move y of b to e display e
  stop run.
