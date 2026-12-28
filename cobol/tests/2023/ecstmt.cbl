*> A condition ends the statement it arises in (2023 14.6.13.1.3,
*> 14.9.33.4 rule 2a; cobol ISSUES-174): after RESUME AT NEXT STATEMENT
*> the statement stores nothing more, a loop whose UNTIL raised is over,
*> a SORT is over, and what the statement's arithmetic had begun is gone.
*> A phrase of the statement (ON SIZE ERROR) takes the condition, which is
*> then the last exception all the same.  A nonfatal RESUME does not make a
*> later fatal condition one the run survives.  A condition a program
*> hands back while its caller is not checking is not a later CALL's.
*> No oracle: GnuCOBOL 4 has no RESUME.
identification division.
program-id. ecstmt.
environment division.
input-output section.
file-control.
    select nofile assign to "ecstmt-none.dat".
    select sorted assign to "ecstmt.tmp".
    select swork assign to "ecstmt.srt".
data division.
file section.
fd nofile. 01 nrec pic x(5).
fd sorted. 01 orec pic x(5).
sd swork. 01 srec pic x(5).
working-storage section.
01 grp value "abc".
   05 el pic x occurs 3.
01 after-grp pic x(3) value "xyz".
01 nine pic 9 value 9.
01 zed pic 9 value 0.
01 num pic 9(4) value 5.
01 i pic 99.
01 keep pic 9 value 0.
procedure division.
declaratives.
bnd section.
    use after exception condition ec-bound-subscript.
bnd-1.
    if keep = 1 display "the run ends after this" else resume at next statement end-if.
usr section.
    use after exception condition ec-user.
usr-1.
    display "handed back: " function exception-status(1:9).
    resume at next statement.
io section.
    use after error procedure on nofile.
io-1.
    display "no such file".
end declaratives.
main section.
main-1.
>>TURN EC-BOUND-SUBSCRIPT EC-SIZE CHECKING ON WITH LOCATION
    move "Q" to el(nine)
    display "1 " grp after-grp
    perform varying i from 1 by 1 until el(i) = "?"
        display "2 " el(i)
    end-perform
    display "2 i=" i
    perform 300 times
        compute num = 7 + 3 * function ord(el(nine))
    end-perform
    display "3 num=" num
    if el(nine) = "Q" display "not expected" else display "not expected" end-if
    divide 10 by zed giving num on size error display "4 size error" end-divide
    display "4 " function exception-status(1:19) " " function exception-statement(1:6)
    sort swork on ascending key srec using nofile giving sorted
    display "5 after the SORT"
    call "exuser"
    display "6 not checked"
>>TURN EC-USER CHECKING ON WITH LOCATION
    call "nothing"
    display "7 nothing raised"
    call "exuser"
    display "8 " function exception-statement(1:4)
>>TURN EC-USER-X CHECKING OFF
    call "exuser"
    display "9 off by its name"
    move 1 to keep
    move "Q" to el(nine)
    display "not reached"
    stop run.
end program ecstmt.
identification division.
program-id. exuser.
procedure division raising ec-user-x.
    goback raising exception ec-user-x.
end program exuser.
identification division.
program-id. nothing.
procedure division.
    goback.
end program nothing.
