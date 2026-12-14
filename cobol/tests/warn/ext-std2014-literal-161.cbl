*> No BP-E20 under -std=2014: a literal of 161 positions is within the
*> 8,191 that 2014 and 2023 allow (the note was given in every edition).
identification division.
program-id. p.
data division.
working-storage section.
01 i pic x(200) value "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa".
procedure division.
    stop run.
