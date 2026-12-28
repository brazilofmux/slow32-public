*> no oracle: GnuCOBOL generates C that does not compile for PRESENT WHEN here.
*> PRESENT WHEN in reports (2023 13.18.41.4), from random reports (cobol
*> ISSUES-164): an absent SUM entry is not reset, nor added on, so its
*> total waits for the next footing that has it (rule 3g); an absent
*> group has no NEXT GROUP, keeps its GROUP INDICATE and no USE procedure
*> is performed for it (rule 2b); a PAGE FOOTING whose absolute line is
*> absent counts from FOOTING (13.18.35.4 rule 5b4); and INITIATE sets every
*> sum counter to 0 (13.18.54.4 rule 2).
identification division.
program-id. rwpresent.
environment division.
input-output section.
file-control.
    select prt assign to "tmp/rwpresent.prn" organization line sequential.
    select prr assign to "tmp/rwpresent.prn" organization line sequential.
data division.
file section.
fd prt report is rpt.
fd prr.
01 prr-rec pic x(60).
working-storage section.
01 c1 pic 9 value 1.
01 amt pic 99 value 5.
01 show-tot pic 9 value 0.
01 n pic 999 value 0.
01 ed pic zzz9.
01 done pic 9 value 0.
report section.
rd rpt controls are final c1
    page limit is 14 lines first detail 2 last detail 9 footing 10.
01 dt type detail next group plus 2 present when amt not = 7.
  02 line plus 1.
    03 column 1 pic x(6) value "detail" group indicate.
    03 column 11 pic zz9 source amt.
01 type control footing c1.
  02 line plus 1 present when show-tot = 1.
    03 column 1 pic x(5) value "total".
    03 tot column 11 pic zz9 sum amt.
  02 cnt pic 99 sum amt.
01 type control footing final.
  02 line plus 1.
    03 column 1 pic x(5) value "final".
    03 fin column 11 pic zz9 sum tot.
    03 column 21 pic zz9 sum cnt.
01 type page footing.
  02 line 11 present when show-tot = 0.
    03 column 1 pic x(5) value "never".
  02 line plus 2.
    03 column 1 pic x(4) value "foot".
procedure division.
declaratives.
u section.
    use before reporting dt.
u1.
    display "use " amt.
end declaratives.
main section.
m1.
    open output prt
    initiate rpt
    move 7 to amt generate dt
    move 5 to amt generate dt
    move 2 to c1 move 1 to amt generate dt
    move 3 to c1 move 1 to show-tot move 2 to amt generate dt
    display "tot " tot " cnt " cnt
    terminate rpt
    display "fin " fin
    move 9 to tot
    initiate rpt
    display "tot " tot
    terminate rpt
    close prt
    open input prr
    perform until done = 1
        read prr at end move 1 to done
            not at end add 1 to n move n to ed
                if prr-rec not = spaces display ed " |" function trim(prr-rec trailing) "|" end-if
        end-read
    end-perform
    display "lines " n
    close prr
    stop run.
