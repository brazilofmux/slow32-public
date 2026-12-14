identification division.
program-id. tv85.
*> A table's VALUE clause (literals FROM subscripts) is COBOL 2002's.
data division.
working-storage section.
01 t.
   05 a pic x occurs 3 value "A" "B" from (1).
procedure division.
    stop run.
