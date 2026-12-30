*> A report on an EXTERNAL file, printed by two programs on the one
*> connector: the second's lines follow the first's.  No oracle.
identification division.
program-id. extrpt.
environment division.
input-output section.
file-control.
    select prt assign to "extfilereport.lst" organization line sequential.
data division.
file section.
fd prt is external report is r1.
working-storage section.
77 n pic 99 value 7.
report section.
rd r1.
01 d1 type detail line plus 1.
   05 column 1 value "main".
   05 column 6 pic z9 source n.
procedure division.
main-1.
    open output prt
    initiate r1 generate d1 terminate r1
    call "extrpt2"
    initiate r1 generate d1 terminate r1
    close prt
    call "extrpt3"
    stop run.
end program extrpt.
identification division.
program-id. extrpt2.
environment division.
input-output section.
file-control.
    select prt assign to "extfilereport.lst" organization line sequential.
data division.
file section.
fd prt is external report is r2.
working-storage section.
77 n pic 99 value 42.
report section.
rd r2.
01 d1 type detail line plus 1.
   05 column 1 value "sub".
   05 column 6 pic z9 source n.
procedure division.
sub-1.
    initiate r2 generate d1 terminate r2
    goback.
end program extrpt2.
identification division.
program-id. extrpt3.
environment division.
input-output section.
file-control.
    select lst assign to "extfilereport.lst" organization line sequential.
data division.
file section.
fd lst.
01 lst-rec pic x(20).
working-storage section.
77 eof pic x value "n".
procedure division.
sub-1.
    open input lst
    perform until eof = "y"
        read lst at end move "y" to eof not at end display "[" lst-rec "]" end-read
    end-perform
    close lst
    goback.
end program extrpt3.
