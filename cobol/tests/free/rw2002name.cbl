*> A word COBOL 2002 reserved is a name under -std=85, which did not
*> reserve it (cobol ISSUES-151 reserves it under -std=2002 alone).
identification division.
program-id. rw2002name.
data division.
working-storage section.
01 resume pic x(3) value "one".
01 typedef pic x(3) value "two".
procedure division.
    move typedef to resume
    display resume " " typedef
    stop run.
