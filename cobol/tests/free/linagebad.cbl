identification division.
program-id. linagebad.
*> LINAGE values out of range at a new page (2023 13.18.34.4 rule 6; cobol
*> ISSUES-157): the WRITE goes on with the statement after it, neither
*> END-OF-PAGE phrase run, LINAGE-COUNTER 0 until CLOSE; and a WRITE that
*> fails (48) runs neither phrase.  No oracle: GnuCOBOL stops the run.
environment division.
input-output section.
file-control.
    select p assign to "tmp/linagebad.prn" file status st.
    select back assign to "tmp/linagebad.prn" organization line sequential.
data division.
file section.
fd p linage is n lines with footing at m lines at top 1 lines at bottom 1.
01 r pic x(8).
fd back.
01 br pic x(8).
working-storage section.
01 st pic xx.
01 n pic 99 value 3.
01 m pic 99 value 3.
01 i pic 9.
01 eof pic x value "n".
procedure division.
main.
    move "closed" to r
    perform put
    open output p
    perform varying i from 1 by 1 until i > 5
        move i to r
        if i = 3 move 0 to n end-if
        perform put
    end-perform
    move 3 to n
    move "still" to r
    perform put
    close p
    open input back
    perform until eof = "y"
        read back at end move "y" to eof
            not at end display "[" br "]"
        end-read
    end-perform
    close back
    stop run.
put.
    display r with no advancing
    write r after advancing 1 line
        at end-of-page display " eop" with no advancing
        not at end-of-page display " not eop" with no advancing
    end-write
    display " " st " " linage-counter.
