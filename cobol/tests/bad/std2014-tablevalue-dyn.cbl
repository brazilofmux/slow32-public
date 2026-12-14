identification division.
program-id. tvdyn.
*> A table's VALUE clause in a dynamic-capacity table (2023 13.18.63.3
*> rules 22-23, general rule 16) is not implemented.
data division.
working-storage section.
01 t.
   05 a pic x occurs dynamic to 4 value "B" "C" from (1) to (2).
procedure division.
    stop run.
