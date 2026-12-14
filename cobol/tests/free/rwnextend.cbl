identification division.
program-id. rwnextend.
*> NEXT GROUP PLUS on a report without PAGE (2023 13.18.37.4 rule 2):
*> the clause sets LINE-COUNTER after its group prints, and the paper
*> moves only when another line of the report is printed.  After the
*> last group nothing follows, so the file ends with the footing's own
*> line; the blank lines were written at once before (cobol
*> ISSUES-148).  Between groups they appear as before.
environment division.
input-output section.
file-control.
    select rpt-file assign to 'tmp/rwnextend.txt'.
    select show-file assign to 'tmp/rwnextend.txt'
        organization is line sequential.
data division.
file section.
fd  rpt-file report is lst.
fd  show-file.
01  show-line pic x(30).
working-storage section.
01  dept   pic x(5).
01  amt    pic 99.
01  n      pic 99 value 0.
01  done   pic x value 'n'.
report section.
rd  lst control is dept.
01  det type detail line plus 1.
    05 column 1 pic x(5) source dept.
    05 column 8 pic z9 source amt.
01  type control footing dept next group plus 2.
    05 line plus 1.
       10 column 8 pic zz9 sum amt.
procedure division.
    open output rpt-file
    initiate lst
    move 'AAA' to dept move 1 to amt generate det
    move 2 to amt generate det
    display 'after a detail: ' line-counter of lst
    move 'BBB' to dept move 3 to amt generate det
    display 'after a break:  ' line-counter of lst
    terminate lst
    close rpt-file
    open input show-file
    perform until done = 'y'
        read show-file at end move 'y' to done
            not at end add 1 to n
                display n ' [' show-line(1:10) ']'
        end-read
    end-perform
    close show-file
    stop run.
