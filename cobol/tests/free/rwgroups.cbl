*> no oracle: GnuCOBOL has LINE PLUS 0 pending, and none of the rest as the text has it.
*> What random reports found (regression/fuzz/cobrpt.py; cobol ISSUES-163),
*> X3.23-1985 XIII: LINE-COUNTER after NEXT GROUP (table 3, rule 6);
*> LINE PLUS 0 over the line before (3.15.4 rule 4); LAST DETAIL alone
*> gives FOOTING its value (3.8.4 rule 2e); GENERATE report-name of a
*> report with one detail feeds the detail's UPON sums and performs its
*> USE procedure (3.20.4 rule 11); groups with no LINE at all; a REPORT
*> HEADING below line 1 counts from HEADING (table 1, rule 3b); and a
*> REPORT FOOTING with NEXT PAGE has a page of its own (table 5).
identification division.
program-id. rwgroups.
environment division.
input-output section.
file-control.
    select prt assign to "tmp/rwgroups.prn" organization line sequential.
    select prr assign to "tmp/rwgroups.prn" organization line sequential.
data division.
file section.
fd prt report is rpt.
fd prr.
01 prr-rec pic x(60).
working-storage section.
01 c1 pic 9 value 1.
01 amt pic 99 value 5.
01 lc pic 999.
01 pc pic 999.
01 n pic 999 value 0.
01 ed pic zzz9.
01 done pic 9 value 0.
report section.
rd rpt controls are final c1
    page limit is 12 lines heading 2 first detail 4 last detail 9.
01 type report heading.
  02 line plus 1.
    03 column 1 pic x(7) value "heading".
01 dt type detail next group next page.
  02 line plus 1.
    03 column 1 pic x(6) value "detail".
  02 line plus 0.
    03 column 3 pic x(3) value "TAI".
    03 column 11 pic zz9 source amt.
01 type control footing c1 next group plus 3.
  02 tot pic 999 sum amt upon dt.
  02 line plus 2.
    03 column 1 pic x(5) value "total".
    03 column 11 pic zz9 source tot.
01 type control footing final.
  02 pic 999 sum tot.
01 rf type report footing.
  02 line 4 on next page.
    03 column 1 pic x(3) value "end".
    03 column 11 pic zz9 source page-counter.
procedure division.
declaratives.
u section.
    use before reporting dt.
u1.
    move line-counter to lc
    display "use " lc.
end declaratives.
main section.
m1.
    open output prt
    initiate rpt
    generate dt perform show-it
    generate rpt perform show-it
    move 2 to c1
    generate rpt perform show-it
    move 3 to c1
    generate dt perform show-it
    terminate rpt
    close prt
    open input prr
    perform until done = 1
        read prr at end move 1 to done
            not at end add 1 to n move n to ed display ed " |" function trim(prr-rec trailing) "|"
        end-read
    end-perform
    close prr
    stop run.
show-it.
    move line-counter to lc move page-counter to pc
    display "at " lc " " pc.
