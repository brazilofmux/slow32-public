*> SORT and MERGE open their USING and GIVING files as OPEN statements
*> would (X3.23-1985 SORT general rules 8 and 11; 2023 14.9.40.4 rule 12;
*> cobol ISSUES-174): a USING file that is not there has status 35 and
*> gives no records, its USE procedure runs, and the statement goes on --
*> without a FILE STATUS it read for ever.
identification division.
program-id. sortnofile.
environment division.
input-output section.
file-control.
    select nofile assign to "sortnofile-1.dat" file status st-1.
    select nouse assign to "sortnofile-2.dat".
    select okfile assign to "sortnofile.tmp" file status st-3.
    select outfile assign to "sortnofile.out" file status st-4.
    select swork assign to "sortnofile.srt".
data division.
file section.
fd nofile. 01 rec-1 pic x(5).
fd nouse. 01 rec-2 pic x(5).
fd okfile. 01 rec-3 pic x(5).
fd outfile. 01 rec-4 pic x(5).
sd swork. 01 srec pic x(5).
working-storage section.
01 st-1 pic xx value "--". 01 st-3 pic xx value "--". 01 st-4 pic xx value "--".
01 eof pic 9 value 0.
procedure division.
declaratives.
use-2 section.
    use after standard error procedure on nouse.
use-2-p.
    display "USE procedure of the second file".
end declaratives.
main section.
main-1.
    open output okfile
    move "bbbbb" to rec-3 write rec-3
    move "aaaaa" to rec-3 write rec-3
    close okfile
    sort swork on ascending key srec using nofile okfile giving outfile
    display "status " st-1 " " st-3 " " st-4
    perform show-out
    sort swork on ascending key srec using okfile nouse giving outfile
    perform show-out
    stop run.
show-out.
    move 0 to eof
    open input outfile
    perform until eof = 1
        read outfile at end move 1 to eof not at end display rec-4 end-read
    end-perform
    close outfile.
