*> READ PREVIOUS and NEXT after a DELETE, a WRITE of the same key and a START,
*> indexed and relative (2023 14.9.30.4 rule 21; cobol ISSUES-154).
identification division. program-id. fileprev. environment division. input-output section. file-control.
 select f assign to "fileprev.dat" organization indexed access dynamic record key k alternate record key a with duplicates file status st.
 select r assign to "fileprevr.dat" organization relative access dynamic relative key rk file status st.
 select g assign to "fileprevg.dat" organization indexed access sequential record key gk file status st.
data division. file section.
fd f. 01 r1. 05 k pic x(3). 05 a pic x. 05 t pic x(3).
fd r. 01 q1 pic x(3).
fd g. 01 g1. 05 gk pic x(3).
working-storage section. 01 st pic xx. 01 rk pic 99.
procedure division. m0.
 open output f. move "001xaaa" to r1 write r1. move "002xbbb" to r1 write r1. move "003xccc" to r1 write r1. move "004yddd" to r1 write r1. close f.
 open i-o f. move "003" to k. read f. delete f. display "del " st. read f previous. display "prev " st " " r1 " (002)".
 move "002" to k. read f. delete f. move "002xnew" to r1. write r1. read f previous. display "prev " st " " r1 " (001)".
 read f next. display "next " st " " r1 " (002xnew)". read f next. display "next " st " " r1 " (004)".
 move "002" to k. start f key = k. read f previous. display "start, prev " st " " r1 " (002)". read f previous. display "prev " st " " r1 " (001)".
 read f previous. display "prev " st " (10)". read f previous. display "prev " st " (46)". read f next. display "next " st " (46)".
 move "x" to a. read f key a. display "alt " st " " r1. read f next. display "next " st " " r1. read f previous. display "prev " st " " r1.
 close f.
 open output r. move 1 to rk move "aaa" to q1 write q1. move 2 to rk move "bbb" to q1 write q1. move 3 to rk move "ccc" to q1 write q1. close r.
 open i-o r. move 2 to rk. read r. delete r. read r previous. display "rl prev " st " " q1 " (aaa)". read r next. display "rl next " st " " q1 " (ccc)". rewrite q1. read r previous. display "rl prev " st " " q1 " (aaa)".
 move 3 to rk. start r key = rk. read r previous. display "rl start, prev " st " " q1 " (ccc)". close r.
 open output g. move "aaa" to gk write g1. close g. open i-o g. read g. move "bbb" to gk. write g1 invalid key continue end-write. display "seq write i-o " st " (48)". close g.
 stop run.
