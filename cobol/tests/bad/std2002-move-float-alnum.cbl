identification division.
program-id. mvfa.
data division.
working-storage section.
01 c comp-2 value 12.5.
01 x pic x(12).
procedure division.
  move c to x
  stop run.
