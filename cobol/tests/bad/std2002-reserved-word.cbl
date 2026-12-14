identification division.
program-id. p-reserved-word.
*> The words COBOL 2002 reserved (8.9) cannot name a data item under
*> -std=2002 (cobol ISSUES-151): RESUME, a statement's verb, was declared
*> and then misread where it was used.
data division.
working-storage section.
01 resume pic x(3).
procedure division.
    display "x"
    stop run.
