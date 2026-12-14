*> A COBOL word is at most 63 characters in every edition (2023
*> 8.3.2.1); 30 and 31 in the older ones, which BP-E34 warns of.
identification division.
program-id. wordlen.
data division.
working-storage section.
01 a-name-of-sixty-four-characters-xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx pic x.
procedure division.
    stop run.
