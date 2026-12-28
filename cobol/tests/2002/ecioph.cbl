*> AT END and INVALID KEY take their conditions, which are raised when
*> checking is on -- the last exception -- and no declarative runs
*> (2023 14.6.13.1.4 rules 1 and 3; cobol ISSUES-174); without the phrase
*> the declarative does, and RESUME there ends the statement.
*> No oracle: GnuCOBOL 4 does not implement exception declaratives.
identification division.
program-id. ecioph.
environment division.
input-output section.
file-control.
    select f assign to "tmp/ecioph.dat" organization relative access dynamic relative key k.
data division.
file section.
fd f.
01 frec pic x(4).
working-storage section.
01 k pic 9(4) value 1.
procedure division.
declaratives.
d1 section.
    use after exception condition ec-i-o.
d1-p.
    display "declarative: " function exception-status(1:18) " " function exception-file.
    resume at next statement.
end declaratives.
main section.
main-1.
    open output f
    write frec from "one" invalid key display "not expected" end-write
    close f
    open i-o f
>>TURN EC-I-O CHECKING ON WITH LOCATION
    read f next record at end display "not expected" not at end display "read " frec end-read
    read f next record at end display "at end" end-read
    display function exception-status(1:18) " " function exception-file " " function exception-statement(1:4)
    move 7 to k
    read f invalid key display "invalid key" not invalid key display "not expected" end-read
    display function exception-status(1:18) " " function exception-file
    read f not invalid key display "not expected" end-read
    delete f record
    display "on"
    close f
    stop run.
