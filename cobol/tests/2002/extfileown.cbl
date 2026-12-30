*> An EXTERNAL file whose programs each name items of their own: the RELATIVE
*> KEY, FILE STATUS, ASSIGN and RECORD VARYING ... DEPENDING ON items a
*> statement uses are its own program's, with a program active twice too, and
*> LINAGE-COUNTER is the file's in every program (2023 13.4.5.4 rule 3).  The
*> standard asks for external items (12.4.5.3 rule 1, 14.8.4.2), which is
*> EC-EXTERNAL-DATA-MISMATCH where checked.  No oracle: GnuCOBOL's own way
*> with the items is not this.
identification division.
program-id. efmain.
environment division.
input-output section.
file-control.
    select relf assign to "extfileown-rel.dat" organization relative access dynamic relative key efmain-key file status efmain-st.
    select varf assign to efmain-name file status efmain-st.
    select linf assign to "extfileown-lin.dat" file status efmain-st.
data division.
file section.
fd relf is external.
01 rel-rec pic x(5).
fd varf is external record varying 1 to 9 depending on efmain-len.
01 var-rec pic x(9).
fd linf is external linage is efmain-lines lines.
01 lin-rec pic x(4).
working-storage section.
77 efmain-key pic 9(4) comp-5 value 0.
77 efmain-name pic x(30) value "extfileown-efmain.dat".
77 efmain-len pic 99 value 7.
77 efmain-lines pic 99 value 5.
77 efmain-st pic xx value "--".
77 depth pic 9 value 0.
procedure division.
main-1.
    open output relf
    move 1 to efmain-key write rel-rec from "ONE"
    move 2 to efmain-key write rel-rec from "TWO"
    move 3 to efmain-key write rel-rec from "THREE"
    close relf
    open i-o relf
    open output varf
    move "main" to var-rec move 4 to efmain-len write var-rec
    close varf
    move 2 to efmain-key
    call "efsub"
    display "main: key " efmain-key " len " efmain-len " status " efmain-st
    read relf
    display "main: asked 2, got " rel-rec " " efmain-st
    open input varf read varf
    display "main: " var-rec(1:efmain-len) " len " efmain-len
    close varf relf
    open output linf
    write lin-rec from "a" write lin-rec from "b"
    call "eflin"
    display "main: linage-counter " linage-counter
    close linf
    stop run.
end program efmain.
identification division.
program-id. efsub recursive.
environment division.
input-output section.
file-control.
    select relf assign to "extfileown-rel.dat" organization relative access dynamic relative key efsub-key file status efsub-st.
    select varf assign to efsub-name file status efsub-st.
    select linf assign to "extfileown-lin.dat" file status efsub-st.
data division.
file section.
fd relf is external.
01 rel-rec pic x(5).
fd varf is external record varying 1 to 9 depending on efsub-len.
01 var-rec pic x(9).
fd linf is external linage is efsub-lines lines.
01 lin-rec pic x(4).
working-storage section.
77 efsub-key pic 9(4) comp-5 value 0.
77 efsub-name pic x(30) value "extfileown-efsub.dat".
77 efsub-len pic 99 value 7.
77 efsub-lines pic 99 value 9.
77 efsub-st pic xx value "--".
01 depth pic 9 is external.
procedure division.
sub-1.
    add 1 to depth
    move 1 to efsub-key
    read relf
    display "sub " depth ": asked 1, got " rel-rec " " efsub-st
    if depth = 1
        open output varf
        move "sub" to var-rec move 3 to efsub-len write var-rec
        close varf
        open input varf move 0 to efsub-len read varf
        display "sub: " var-rec(1:efsub-len) " len " efsub-len
        close varf
        call "efmid"
        move 3 to efsub-key
        move "--" to efsub-st
        read relf
        display "sub: asked 3, got " rel-rec " " efsub-st
    end-if
    goback.
end program efsub.
identification division.
program-id. efmid.
environment division.
input-output section.
file-control.
    select relf assign to "extfileown-rel.dat" organization relative access dynamic relative key efmid-key file status efmid-st.
    select varf assign to efmid-name file status efmid-st.
    select linf assign to "extfileown-lin.dat" file status efmid-st.
data division.
file section.
fd relf is external.
01 rel-rec pic x(5).
fd varf is external record varying 1 to 9 depending on efmid-len.
01 var-rec pic x(9).
fd linf is external linage is efmid-lines lines.
01 lin-rec pic x(4).
working-storage section.
77 efmid-key pic 9(4) comp-5 value 0.
77 efmid-name pic x(30) value "extfileown-efmid.dat".
77 efmid-len pic 99 value 7.
77 efmid-lines pic 99 value 9.
77 efmid-st pic xx value "--".
77 depth pic 9 value 0.
procedure division.
mid-1.
    move 3 to efmid-key
    read relf
    display "mid: asked 3, got " rel-rec " " efmid-st
    call "efsub"
    move 2 to efmid-key
    read relf
    display "mid: asked 2, got " rel-rec " " efmid-st
    goback.
end program efmid.
identification division.
program-id. eflin.
environment division.
input-output section.
file-control.
    select relf assign to "extfileown-rel.dat" organization relative access dynamic relative key eflin-key file status eflin-st.
    select varf assign to eflin-name file status eflin-st.
    select linf assign to "extfileown-lin.dat" file status eflin-st.
data division.
file section.
fd relf is external.
01 rel-rec pic x(5).
fd varf is external record varying 1 to 9 depending on eflin-len.
01 var-rec pic x(9).
fd linf is external linage is eflin-lines lines.
01 lin-rec pic x(4).
working-storage section.
77 eflin-key pic 9(4) comp-5 value 0.
77 eflin-name pic x(30) value "extfileown-eflin.dat".
77 eflin-len pic 99 value 7.
77 eflin-lines pic 99 value 9.
77 eflin-st pic xx value "--".
77 depth pic 9 value 0.
procedure division.
lin-1.
    display "lin: linage-counter " linage-counter
    write lin-rec from "c"
    display "lin: linage-counter " linage-counter
    goback.
end program eflin.
