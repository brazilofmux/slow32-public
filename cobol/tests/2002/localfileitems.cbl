*> A file whose items are in LOCAL-STORAGE, of a program active twice: when
*> the inner activation has returned, the outer's statements use the outer's
*> RELATIVE KEY, DEPENDING ON and LINAGE items again (each activation has
*> its own, 2023 8.6.4).  No oracle.
identification division.
program-id. localfileitems.
procedure division.
main-1.
    call "lfi" using by content "1"
    stop run.
end program localfileitems.
identification division.
program-id. lfi recursive.
environment division.
input-output section.
file-control.
    select relf assign to "localfileitems-r.dat" organization relative access dynamic relative key rk file status rs.
    select varf assign to "localfileitems-v.dat" file status rs.
    select linf assign to "localfileitems-l.dat" file status rs.
data division.
file section.
fd relf.
01 rel-rec pic x(5).
fd varf record varying 1 to 9 depending on vl.
01 var-rec pic x(9).
fd linf linage is lp lines.
01 lin-rec pic x(4).
working-storage section.
77 n pic 9.
local-storage section.
77 rk pic 9(4) value 1.
77 rs pic xx value "--".
77 vl pic 99 value 4.
77 lp pic 99 value 2.
linkage section.
77 lev pic 9.
procedure division using lev.
main-1.
    if lev = 1
        open output relf
        move 1 to rk write rel-rec from "ONE"
        move 2 to rk write rel-rec from "TWO"
        close relf open i-o relf
        open output varf open output linf
        move 1 to rk
        call "lfi" using by content "2"
        read relf
        display "outer: asked 1, got " rel-rec " " rs
        write var-rec from "abcdefghi" close varf open input varf
        move 0 to vl
        read varf display "inner's " var-rec (1:vl) " " vl
        read varf display "outer's " var-rec (1:vl) " " vl
        close varf
        move 3 to lp
        perform varying n from 1 by 1 until n > 5
            write lin-rec from "x" at eop display "eop " n end-write
        end-perform
        close linf relf
    else
        move 2 to rk move 7 to vl move 5 to lp
        read relf
        display "inner: asked 2, got " rel-rec " " rs
        write var-rec from "123456789"
    end-if
    goback.
end program lfi.
