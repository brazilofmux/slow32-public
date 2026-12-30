identification division.
program-id. badcol.
data division.
working-storage section.
screen section.
01 s1.
   03 line 2 column 3 value "A" foreground-color 15.
procedure division.
a.
    display s1
    stop run.
