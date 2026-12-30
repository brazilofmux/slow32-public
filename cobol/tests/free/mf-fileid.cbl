identification division.
program-id. mffileid.
*> Micro Focus's file naming (BP-D8), SELECT NOT OPTIONAL (BP-D10) and READ
*> IGNORE LOCK (BP-D11): the FD's VALUE OF FILE-ID names the file, from an
*> item as it stands at OPEN or a literal, over what ASSIGN says; with
*> neither, ASSIGN DISK is the file-name itself.
environment division.
input-output section.
file-control.
    select f1 assign disk organization line sequential file status st.
    select f2 assign to disk
        organization line sequential file status st.
    select not optional f3 assign "mffid-no.txt" organization line sequential file status st.
    select mffidown assign disk organization line sequential file status st.
    select r1 assign "mffid-a.txt" organization line sequential file status st.
    select r2 assign "mffid-b.txt" organization line sequential file status st.
    select r3 assign "mffid-c.txt" organization line sequential file status st.
    select r4 assign "mffidown" organization line sequential file status st.
    select k1 assign disk organization indexed access dynamic record k1-key
        lock mode is manual file status st.
data division.
file section.
fd f1 value of file-id w-name.
01 f1-r pic x(20).
fd f2 value of file-id is "mffid-c.txt".
01 f2-r pic x(20).
fd f3 label records are standard value of file-id "mffid-b.txt".
01 f3-r pic x(20).
fd mffidown.
01 f4-r pic x(20).
fd r1.
01 r1-r pic x(20).
fd r2.
01 r2-r pic x(20).
fd r3.
01 r3-r pic x(20).
fd r4.
01 r4-r pic x(20).
fd k1 value of file-id "mffid-k.dat".
01 k1-r.
   05 k1-key pic 9(3).
   05 k1-v pic x(5).
working-storage section.
01 w-name pic x(20) value "nowhere.txt".
01 st pic xx.
procedure division.
main-1.
    move "mffid-a.txt" to w-name
    open output f1 display "f1 " st
    move "changed.txt" to w-name
    move "one" to f1-r write f1-r close f1
    open output f2 move "two" to f2-r write f2-r close f2 display "f2 " st
    open output f3 move "three" to f3-r write f3-r close f3 display "f3 " st
    open output mffidown move "four" to f4-r write f4-r close mffidown display "f4 " st
    open input r1 read r1 display "r1 " st " " r1-r close r1
    open input r2 read r2 display "r2 " st if st = "00" display r2-r end-if close r2
    open input r3 read r3 display "r3 " st " " r3-r close r3
    open input r4 read r4 display "r4 " st " " r4-r close r4
    open output k1
    move 5 to k1-key move "five" to k1-v write k1-r
    move 7 to k1-key move "seven" to k1-v write k1-r
    close k1
    open i-o k1
    move 5 to k1-key
    read k1 ignore lock invalid key display "bad" end-read
    display "k1 " st " " k1-v
    read k1 next with ignore lock at end display "end" end-read
    display "k1 " st " " k1-v
    read k1 next ignore lock at end display "end" end-read
    close k1
    stop run.
