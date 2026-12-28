identification division.
program-id. rwupon.
*> An entry's SUM clauses and their UPON phrases (2023 13.18.54.2, 13.18.54.4
*> rule 7; X3.23-1985 XIII 3.19): each SUM has its own UPON, all add into the
*> entry's one counter; a detail named twice is added twice; UPON detail OF
*> report-name; a counter qualified by its group and report; the entry's other clauses after them.  cobol ISSUES-160.
*> No oracle: GnuCOBOL refuses a second UPON name, and a name qualified by the report.
environment division.
input-output section.
file-control.
    select prt assign to "tmp/rwupon.prn" organization line sequential.
    select chk assign to "tmp/rwupon.prn" organization line sequential.
data division.
file section.
fd prt report is r.
fd chk.
01 chk-line pic x(60).
working-storage section.
77 e pic 9 value 0.
77 k pic 9 value 1.
77 a pic 999 value 0.
77 b pic 999 value 0.
report section.
rd r controls are final k page limit 20 heading 1 first detail 1 last detail 18 footing 20.
01 dx type detail line plus 1. 05 column 1 value "X". 05 column 3 pic zz9 source a. 05 column 8 pic zz9 source b.
01 dy type detail line plus 1. 05 column 1 value "Y". 05 column 3 pic zz9 source a. 05 column 8 pic zz9 source b.
01 kf type control footing k.
    05 kl line plus 1. 10 tot column 1 pic zzz9 sum a. 10 cnt column 6 pic zzz9 sum b upon dy.
01 lf type control footing final.
    05 line plus 1.
    10 tot column 1 pic zzz9 sum tot of kf. 10 column 6 pic zzz9 sum cnt of kl in kf of r.
    10 column 11 pic zzz9 sum tot of kf in r, tot of kf.
    05 line plus 1.
    10 column 1 pic zzz9 sum a upon dx sum b upon dy.
    10 column 6 pic zzz9 sum a upon dx, dx.
    10 column 11 pic zzz9 sum a sum b upon dy of r.
    10 column 16 sum a upon dy, dx, dy blank when zero pic zzz9.
    10 column 21 pic zzz9 sum a b upon dx.
    10 column 26 pic zzz9 sum a, a.
procedure division.
    open output prt. initiate r.
    move 1 to a. move 10 to b. generate dx.
    move 2 to a. move 20 to b. generate dy.
    move 4 to a. move 40 to b. generate dx.
    terminate r. close prt.
    open input chk.
    perform until e = 1
        read chk at end move 1 to e
            not at end if chk-line not = spaces display chk-line(1:30) "|" end-if
        end-read
    end-perform.
    stop run.
