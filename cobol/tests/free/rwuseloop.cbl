*> A USE BEFORE REPORTING procedure that changes, and reads, items of the loop
*> its GENERATE is in (cobol ISSUES-184): an in-line PERFORM keeps such items in
*> registers, and the procedure's part in them has to be known -- directly,
*> through a performed paragraph, and for a page heading's procedure.
*> No oracle: GnuCOBOL runs the heading's procedure for some of the pages only.
identification division.
program-id. rwuseloop.
environment division.
input-output section.
file-control.
    select prt assign to "rwuseloop.prn" organization line sequential.
data division.
file section.
fd prt report is rpt.
working-storage section.
01 n   pic s9(9) comp value 0.
01 i   pic s9(9) comp value 0.
01 m   pic s9(9) comp value 0.
01 z   pic s9(9) comp value 0.
01 p   pic s9(9) comp value 0.
01 ed  pic -(9)9.
report section.
rd rpt page limit 8 lines heading 1 first detail 3 last detail 7.
01 ph1 type page heading.
   02 line 1.
      03 column 1 pic x(4) value "HEAD".
01 de1 type detail.
   02 line plus 1.
      03 column 1 pic 9(4) source z.
procedure division.
declaratives.
u1 section.
    use before reporting de1.
u1p.
    add 100 to n.
    add i to p.
u2 section.
    use before reporting ph1.
u2p.
    add 1000 to n.
end declaratives.
main-s section.
m1.
    open output prt.
    initiate rpt.
    perform varying i from 1 by 1 until i > 12
        add i to n
        add n to m
        add 1 to z
        if z > 1000 subtract 7 from z end-if
        generate de1
        add n to m
    end-perform.
    perform show-it.
    perform varying i from 1 by 1 until i > 12
        add i to n
        add n to m
        perform gen-one
        add n to m
        if m > 100000 subtract 99999 from m end-if
    end-perform.
    perform show-it.
    terminate rpt.
    close prt.
    stop run.
gen-one.
    generate de1.
show-it.
    move n to ed display "n " ed.
    move m to ed display "m " ed.
    move z to ed display "z " ed.
    move p to ed display "p " ed.
