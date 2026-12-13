*> A figurative constant stands wherever a format has a literal
*> (X3.23-1985 IV-12), a report field's VALUE among them: ALL literal
*> fills the field, ZERO edits as a number, the others fill with their
*> character.  Reads its own print file back.
identification division.
program-id. rwfig.
environment division.
input-output section.
file-control.
    select prt assign to 'rwfig.prn' organization line sequential.
    select chk assign to 'rwfig.prn' organization line sequential.
data division.
file section.
fd prt report is rp.
fd chk.
01 chk-line pic x(40).
working-storage section.
01 eof pic x value 'n'.
report section.
rd rp.
01 dl type detail line plus 1.
    05 column 1 pic x(5) value all '-'.
    05 column 7 pic x(3) value space.
    05 column 10 pic 9(3) value zero.
    05 column 14 pic x(2) value quote.
    05 column 17 pic x(5) value all 'ab'.
    05 column 23 pic zz9 value zeros.
    05 column 27 pic x(2) value all '*'.
    05 column 30 pic x(4) value '<>'.
procedure division.
    open output prt initiate rp
    generate dl
    terminate rp close prt
    open input chk
    perform until eof = 'y'
        read chk at end move 'y' to eof
            not at end display '[' chk-line ']'
        end-read
    end-perform
    close chk
    stop run.
