identification division.
program-id. rwfit.
*> Where a body group goes on the page (X3.23-1985 XIII tables 2 and 3,
*> fit test rules 3a-3c, first print line rules 4a-4b, final LINE-COUNTER
*> rule 6; cobol ISSUES-158).  Lines shown as page/line.  No oracle:
*> GnuCOBOL's page fit is its own (docs/oracles.md).
environment division.
input-output section.
file-control.
    select prt assign to "tmp/rwfit.prn" organization line sequential.
    select chk assign to "tmp/rwfit.prn" organization line sequential.
data division.
file section.
fd prt reports are r q p.
fd chk.
01 chk-line pic x(20).
working-storage section.
77 e pic 9 value 0.
77 n pic 99 value 0.
77 pg pic 99 value 1.
77 c pic 9 value 1.
77 amt pic 99 value 5.
report section.
rd r page limit 10 heading 1 first detail 3 last detail 8 footing 9.
01 type page heading line 1. 05 column 1 value "HEAD".
01 a5 type detail line 5. 05 column 1 value "abs 5".
01 a5b type detail. 05 line 5 column 1 value "five". 05 line 7 column 1 value "seven".
01 d1 type detail line plus 1. 05 column 1 value "one".
01 s6 type detail line plus 1 next group 6. 05 column 1 value "save 6".
01 d3 type detail. 05 line plus 1 column 1 value "3a". 05 line plus 1 column 1 value "3b". 05 line plus 1 column 1 value "3c".
01 np type detail line 4 next page. 05 column 1 value "next page".
rd q controls are final c page limit 10 heading 1 first detail 3 last detail 6 footing 9.
01 type report heading line 1 next group next page. 05 column 1 value "REPORT".
01 type page heading line 1. 05 column 1 value "Q".
01 type control heading c. 05 line plus 1 column 1 value "ch".
01 qd type detail line plus 1. 05 column 1 value "qd".
01 type control footing c next group plus 2.
   05 line plus 1 column 1 value "cf".
   05 line plus 2.
      10 column 1 value "cf, total".
      10 t1 pic zz9 sum amt upon qd column 12.
01 type control footing final.
   05 line plus 1.
      10 column 1 value "final".
      10 pic zz9 sum t1 column 12.
rd p control is final.
01 pd type detail line plus 1. 05 column 1 value "no page".
01 type report footing line plus 2. 05 column 1 value "end".
procedure division.
main.
    open output prt.
    initiate r.
*>  an absolute line the page is past begins a page
    generate a5. generate a5. generate d1. generate a5b.
    generate d1.
*>  NEXT GROUP 6: ahead, LINE-COUNTER is 6; behind, 6 is kept for the next page
    generate s6. generate d1. generate d1. generate d1.
    generate d1. generate s6. generate a5. generate d1.
    generate s6. generate s6.
*>  and three lines after line 6 do not fit: a page more, without it
    generate d3.
*>  NEXT PAGE on a page nothing is on yet is that page
    generate np. generate np.
    terminate r.
*>  a control footing goes down to FOOTING, whole
    initiate q.
    generate qd. generate qd.
    move 2 to c. generate qd. generate qd. generate qd.
    move 3 to c. generate qd.
    terminate q.
*>  a report footing without a PAGE clause
    initiate p. generate pd. terminate p.
    close prt. open input chk.
    perform until e = 1
        read chk at end move 1 to e
            not at end
                add 1 to n
                if chk-line not = spaces display pg "/" n " " chk-line end-if
                if n = 10 move 0 to n add 1 to pg end-if
        end-read
    end-perform.
    stop run.
