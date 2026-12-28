*> A hundred and twenty GENERATEs of one report, whose code was made anew at each
*> (cobol ISSUES-185): 2 MB and more, past what a call reaches, and the program
*> did not link.
*> No oracle: GnuCOBOL puts other lines on a page (cobrpt.py's model has ours).
identification division.
program-id. rwmanygen.
environment division.
input-output section.
file-control.
    select prt assign to "rwmanygen.prn" organization line sequential.
data division.
file section.
fd prt report is rpt.
working-storage section.
01 c1 pic 9 value 0.
01 c2 pic 9 value 0.
01 amt pic s9(3)v99 value 0.
01 k pic 9(4) comp value 0.
01 ed pic -(6)9.99.
report section.
rd rpt controls are final c1 c2 page limit 30 lines heading 1 first detail 6 last detail 24 footing 26.
01 ph1 type page heading.
   02 line 1.
      03 column 1 pic x(6) value "HEAD".
      03 column 13 pic zz9 source page-counter.
      03 column 25 pic 9 source c1.
      03 column 37 pic x(6) value "HEAD".
      03 column 49 pic zz9 source page-counter.
   02 line 2.
      03 column 1 pic zz9 source page-counter.
      03 column 13 pic 9 source c1.
      03 column 25 pic x(6) value "HEAD".
      03 column 37 pic zz9 source page-counter.
      03 column 49 pic 9 source c1.
   02 line 3.
      03 column 1 pic 9 source c1.
      03 column 13 pic x(6) value "HEAD".
      03 column 25 pic zz9 source page-counter.
      03 column 37 pic 9 source c1.
      03 column 49 pic x(6) value "HEAD".
   02 line 4.
      03 column 1 pic x(6) value "HEAD".
      03 column 13 pic zz9 source page-counter.
      03 column 25 pic 9 source c1.
      03 column 37 pic x(6) value "HEAD".
      03 column 49 pic zz9 source page-counter.
01 pf1 type page footing.
   02 line 27.
      03 column 1 pic x(6) value "FOOT".
      03 column 13 pic zz9 source page-counter.
      03 column 25 pic 9 source c2.
      03 column 37 pic x(6) value "FOOT".
      03 column 49 pic zz9 source page-counter.
   02 line 28.
      03 column 1 pic zz9 source page-counter.
      03 column 13 pic 9 source c2.
      03 column 25 pic x(6) value "FOOT".
      03 column 37 pic zz9 source page-counter.
      03 column 49 pic 9 source c2.
   02 line 29.
      03 column 1 pic 9 source c2.
      03 column 13 pic x(6) value "FOOT".
      03 column 25 pic zz9 source page-counter.
      03 column 37 pic 9 source c2.
      03 column 49 pic x(6) value "FOOT".
01 hc1 type control heading c1.
   02 line plus 1.
      03 column 1 pic x(6) value "CH".
      03 column 13 pic 9 source c1.
      03 column 25 pic x(6) value "CH".
      03 column 37 pic 9 source c1.
      03 column 49 pic x(6) value "CH".
   02 line plus 1.
      03 column 1 pic 9 source c1.
      03 column 13 pic x(6) value "CH".
      03 column 25 pic 9 source c1.
      03 column 37 pic x(6) value "CH".
      03 column 49 pic 9 source c1.
01 hc2 type control heading c2.
   02 line plus 1.
      03 column 1 pic x(6) value "CH".
      03 column 13 pic 9 source c2.
      03 column 25 pic x(6) value "CH".
      03 column 37 pic 9 source c2.
      03 column 49 pic x(6) value "CH".
   02 line plus 1.
      03 column 1 pic 9 source c2.
      03 column 13 pic x(6) value "CH".
      03 column 25 pic 9 source c2.
      03 column 37 pic x(6) value "CH".
      03 column 49 pic 9 source c2.
01 de1 type detail.
   02 line plus 1.
      03 column 1 pic x(6) value "DET".
      03 column 13 pic -(4)9.99 source amt.
      03 column 25 pic 9 source c1.
      03 column 37 pic 9 source c2.
      03 column 49 pic x(6) value "DET".
   02 line plus 1.
      03 column 1 pic -(4)9.99 source amt.
      03 column 13 pic 9 source c1.
      03 column 25 pic 9 source c2.
      03 column 37 pic x(6) value "DET".
      03 column 49 pic -(4)9.99 source amt.
   02 line plus 1.
      03 column 1 pic 9 source c1.
      03 column 13 pic 9 source c2.
      03 column 25 pic x(6) value "DET".
      03 column 37 pic -(4)9.99 source amt.
      03 column 49 pic 9 source c1.
01 fc2 type control footing c2.
   02 line plus 1.
      03 column 1 pic x(6) value "CF".
      03 tc2 column 12 pic -(6)9.99 sum amt.
01 fc1 type control footing c1.
   02 line plus 1.
      03 column 1 pic x(6) value "CF".
      03 tc1 column 12 pic -(6)9.99 sum tc2.
01 ffinal type control footing final.
   02 line plus 1.
      03 column 1 pic x(6) value "CF".
      03 tfinal column 12 pic -(6)9.99 sum tc1.
procedure division.
main-1.
    open output prt.
    initiate rpt.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 1 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 2 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 1 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 2 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 3 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    move 3 to c1 move 4 to c2 add 1.25 to amt add 1 to k generate de1.
    display "lines " line-counter " page " page-counter " count " k.
    move tc1 to ed display "c1 " ed.
    move tfinal to ed display "final " ed.
    terminate rpt.
    move tfinal to ed display "final " ed.
    close prt.
    stop run.
