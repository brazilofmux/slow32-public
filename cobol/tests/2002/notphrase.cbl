identification division.
program-id. notphrase.
*> A failed I-O statement that is not the phrase's condition runs neither
*> the phrase nor its NOT (2023 14.9.30.4, 9.1.12), in a loop as out of
*> one: the loop, an island, ran NOT AT END (cobol ISSUES-157).
environment division.
input-output section.
file-control.
    select f assign to "tmp/notphrase.dat" organization sequential file status st.
    select x assign to "tmp/notphrase.idx" organization indexed access dynamic
        record key xk file status st.
data division.
file section.
fd f.
01 r pic x(4).
fd x.
01 xr. 05 xk pic x(2). 05 xd pic x(2).
working-storage section.
01 st pic xx.
01 i pic 99.
01 n pic 99 value 0.
01 e pic 99 value 0.
procedure division.
main.
    perform varying i from 1 by 1 until i > 3
        read f at end add 1 to e not at end add 1 to n end-read
        display "read " st " " e " " n
        read x key is xk invalid key add 1 to e not invalid key add 1 to n end-read
        display "read key " st " " e " " n
        write xr invalid key add 1 to e not invalid key add 1 to n end-write
        display "write " st " " e " " n
    end-perform
    read f at end add 1 to e not at end add 1 to n end-read
    display "read " st " " e " " n
    open output f
    move "one" to r write r
    close f
    open input f
    perform varying i from 1 by 1 until i > 3
        read f at end add 1 to e not at end add 1 to n end-read
        display "read " st " " e " " n
    end-perform
    close f
    stop run.
