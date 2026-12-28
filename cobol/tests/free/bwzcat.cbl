*> A numeric PICTURE with BLANK WHEN ZERO is a numeric-edited item
*> (X3.23-1985 5.4.4 rule 2; 2023 13.18.8.4 rule 2): INITIALIZE leaves it
*> blank, a relation compares its characters, a RENAMES alias has the
*> clause -- and JUSTIFIED -- too (cobol ISSUES-171).  No oracle: GnuCOBOL's
*> REPLACING takes it for numeric, and its level 66 loses both clauses.
identification division.
program-id. bwzcat.
data division.
working-storage section.
01 r.
  05 a pic 9(4) blank when zero value "0356".
  05 c pic x value "c".
66 s renames a.
01 q.
  05 j pic x(5) just value "12".
66 k renames j.
procedure division.
  move 0 to a display "[" r "]"
  move 7 to a display "[" r "]"
  initialize r display "[" r "]"
  move 7 to a initialize r replacing numeric data by 0 display "[" r "]"
  initialize r replacing numeric-edited data by 3 display "[" r "]"
  if a = 3 display "same" else display "differ" end-if
  if a = "0003" display "same" else display "differ" end-if
  move 0 to a if a = zero display "zero" else display "not zero" end-if
  move 5 to s display "[" r "]" move 0 to s display "[" r "]"
  move "abc" to k display "[" q "]"
  stop run.
