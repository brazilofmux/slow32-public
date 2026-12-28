*> MOVE ALL literal to an alphanumeric-edited item: the literal repeated to
*> the item's size, then edited (X3.23-1985 IV-11, VI-104; cobol
*> ISSUES-173).  No oracle: GnuCOBOL fills the item, insertions and all.
identification division.
program-id. alledit.
data division.
working-storage section.
01 x1 pic xx/xx.
01 x2 pic xbx0x.
procedure division.
  move all "AB" to x1 display "[" x1 "]"
  move all "Q" to x2 display "[" x2 "]"
  move quote to x1 display "[" x1 "]"
  stop run.
