identification division.
program-id. rwnopage.
*> A report without PAGE: a group's first line is LINE-COUNTER plus its
*> integer, the first body group's too (X3.23-1985 XIII first print line
*> rule 4d, 2023 13.18.35.4 rule 5c).  cobol ISSUES-161.
environment division.
input-output section.
file-control.
    select prt assign to "tmp/rwnopage.prn" organization line sequential.
    select chk assign to "tmp/rwnopage.prn" organization line sequential.
data division.
file section.
fd prt reports are r q.
fd chk.
01 chk-line pic x(20).
working-storage section.
77 e pic 9 value 0.
77 n pic 99 value 0.
77 k pic 9 value 1.
report section.
rd r control is final.
01 type control heading final line plus 2. 05 column 1 value "CH". 05 column 5 pic z9 source line-counter of r.
01 d type detail line plus 1. 05 column 1 value "D". 05 column 5 pic z9 source line-counter of r.
rd q.
01 type report heading line plus 1. 05 column 1 value "RH". 05 column 5 pic z9 source line-counter of q.
01 f type detail line plus 3. 05 column 1 value "F". 05 column 5 pic z9 source line-counter of q.
procedure division.
    open output prt.
    initiate r. generate d. generate d. terminate r.
    initiate q. generate f. generate f. terminate q.
    close prt. open input chk.
    perform until e = 1
        read chk at end move 1 to e
            not at end add 1 to n display n " " chk-line(1:6) "|"
        end-read
    end-perform.
    stop run.
