*> CALL ... RETURNING an alphanumeric item, of a program that returns nothing
*> (2023 14.8.3 has the two agree): the item was left as it was, in silence;
*> the run now ends with a message (exit 3).  No oracle.
identification division.
program-id. callnoresult.
data division.
working-storage section.
77 a pic x(2) value "zz".
procedure division.
main-1.
    display "before"
    call "noresult" returning a
    display "after " a
    stop run.
end program callnoresult.
identification division.
program-id. noresult.
procedure division.
sub-1.
    display "called"
    goback.
end program noresult.
