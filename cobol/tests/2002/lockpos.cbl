identification division.
program-id. lockpos.
*> Several connectors of a run unit on one file (cobol ISSUES-157), what
*> regression/fuzz/cobfile.py found and what it leaves out as open.
*> No oracle: GnuCOBOL's locks are between processes.
environment division.
input-output section.
file-control.
    select a assign to "tmp/lkpos.idx" organization indexed access dynamic
        record key ak alternate record key aa with duplicates file status st
        lock mode is manual with lock on multiple records.
    select b assign to "tmp/lkpos.idx" organization indexed access dynamic
        record key bk alternate record key ba with duplicates file status st
        lock mode is manual.
    select s assign to "tmp/lkpos.idx" organization indexed access sequential
        record key sk alternate record key sa with duplicates file status st
        sharing with all other.
    select ra assign to "tmp/lkpos.rel" organization relative access sequential
        file status st sharing with all other.
    select rb assign to "tmp/lkpos.rel" organization relative access dynamic
        relative key rbk file status st sharing with all other.
    select qa assign to "tmp/lkpos.seq" organization sequential file status st
        lock mode is automatic.
    select qb assign to "tmp/lkpos.seq" organization sequential file status st
        lock mode is automatic.
data division.
file section.
fd a.
01 ar. 05 ak pic x(2). 05 aa pic x. 05 ad pic x(3).
fd b.
01 br. 05 bk pic x(2). 05 ba pic x. 05 bd pic x(3).
fd s.
01 sr. 05 sk pic x(2). 05 sa pic x. 05 sx pic x(3).
fd ra.
01 rar pic x(4).
fd rb.
01 rbr pic x(4).
fd qa.
01 qar pic x(4).
fd qb.
01 qbr pic x(4).
working-storage section.
01 st pic xx.
01 rbk pic 99.
procedure division.
declaratives.
d section. use after standard error procedure on b.
d1. display "  USE for b, " st.
end declaratives.
main section.
m1.
    unlock b.
    display "unlock, not open: " st.
    open output a.
    move "10xone" to ar write ar.
    move "20ytwo" to ar write ar.
    move "30ytre" to ar write ar.
    move "40zfor" to ar write ar with lock.
    open input s.
    display "input beside output: " st.
    open i-o b.
    display "i-o beside output and input: " st.
    close a.
    open i-o a.
*>  a sequential READ that meets a lock stays where it is
    move "20" to ak read a with lock.
    read b next. display "b next " st " " br.
    read b next. display "b next, locked " st.
    read b next. display "b next again " st.
    unlock a.
    read b next. display "b next, unlocked " st " " br.
*>  the lock is the record's, whichever key finds it
    move "20" to ak read a with lock.
    move "20" to bk move "z" to ba.
    read b key is ba. display "b by z " st " " br.
    move "10" to bk move "y" to ba.
    read b key is ba. display "b by y, locked " st.
    read b next. display "b next, by the key before: " st.
    move "10" to bk move "z" to ba.
    read b key is ba. display "b by z " st " " br.
*>  a key that is taken is 22, locked or not; a deleted record has no lock
    move "20ynew" to br write br. display "b writes 20 " st.
    delete a. display "a deletes 20 " st.
    move "20ynew" to br write br. display "b writes 20 " st.
*>  the record read, deleted and another written, all by another connector
    close s. open i-o s.
    read s. display "s read " st " " sr.
    move "10" to bk delete b. display "b deletes 10 " st.
    move "50qfiv" to br write br. display "b writes 50 " st.
    delete s. display "s deletes what it read " st.
    move "50" to bk read b. display "50 is there " st " " br.
    close s.
*>  EXTEND goes on from the highest key there was at its OPEN
    open extend s. display "s extend " st.
    move "90qnin" to br write br. display "b writes 90 " st.
    move "60qsix" to sr write sr. display "s writes 60 " st.
    move "55qlow" to sr write sr. display "s writes 55 " st.
    close a b s.
*>  relative: EXTEND steps over a record another connector put in its way
    open output ra. move "r1" to rar write rar. close ra.
    open extend ra. open i-o rb.
    move 2 to rbk move "rb 2" to rbr write rbr. display "rb writes 2 " st.
    move "ra" to rar write rar. display "ra writes " st.
    move 2 to rbk read rb. display "2 is " rbr.
    move 3 to rbk read rb. display "3 is " rbr.
    close ra rb.
*>  sequential: what one connector rewrites the other reads
    open output qa. move "q1" to qar write qar. move "q2" to qar write qar. close qa.
    open i-o qa. open i-o qb.
    read qb. display "qb " st " " qbr.
    read qa. display "qa, locked " st.
    move "Q1" to qbr rewrite qbr.
    read qa. display "qa " st " " qar.
    read qb. display "qb " st " " qbr.
    close qa qb.
    stop run.
