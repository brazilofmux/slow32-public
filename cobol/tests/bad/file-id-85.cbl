identification division.
program-id. badfid.
environment division.
input-output section.
file-control.
    select f assign disk organization sequential.
data division.
file section.
fd f value of file-id "x.dat".
01 r pic x.
procedure division.
a.
    stop run.
