*> What must come before a REWRITE, a DELETE and a sequential READ: a READ
*> of its own (43), a valid position (46).  2023 9.1.13.5, 14.9.30.4 rules
*> 18 and 21, 14.9.41.4 rule 7 (cobol ISSUES-154).  Expected in parentheses.
identification division. program-id. filepos. environment division. input-output section. file-control.
 select f assign to "filepos.dat" organization indexed access sequential record key k file status st.
 select r assign to "fileposr.dat" organization relative access sequential file status st.
 select d assign to "fileposr.dat" organization relative access dynamic relative key rk file status st.
 select s assign to "fileposs.dat" organization sequential file status st.
 select e assign to "filepose.dat" organization indexed access dynamic record key ek file status st.
data division. file section.
fd f. 01 r1. 05 k pic x(3). 05 t pic x(3).
fd r. 01 q1 pic x(3).
fd d. 01 d1 pic x(3).
fd s. 01 s1 pic x(3).
fd e. 01 e1. 05 ek pic x(3). 05 et pic x(3).
working-storage section. 01 st pic xx. 01 rk pic 99.
procedure division. m0.
 open output f. move "001aaa" to r1 write r1. move "002bbb" to r1 write r1. move "003ccc" to r1 write r1. close f.
 open i-o f. read f. move "zzz" to t. rewrite r1. display "ix rewrite " st. rewrite r1 invalid key continue end-rewrite. display "ix rewrite again " st " (43)".
 read f. rewrite r1. delete f. display "ix delete after rewrite " st " (43)".
 read f. move "009" to k. start f key = k invalid key continue end-start. delete f. display "ix delete after start " st " (43)". 
 close f.
 open output r. move "aaa" to q1 write q1. move "bbb" to q1 write q1. move "ccc" to q1 write q1. move "ddd" to q1 write q1. move "eee" to q1 write q1. close r.
 open i-o r. read r. rewrite q1. display "rl rewrite " st. rewrite q1. display "rl rewrite again " st " (43)". delete r. display "rl delete " st " (43)".
 close r.
 open i-o d. move 3 to rk. read d. display "rd 3 " st " " d1. delete d. read d next. display "after delete, next " st " " d1 " (ddd)".
 move 9 to rk. read d invalid key continue end-read. display "read 9 " st. read d next. display "next " st " (46)".
 move 9 to rk. start d key = rk invalid key continue end-start. display "start 9 " st. read d next. display "next " st " (46)".
 move 2 to rk. read d. display "read 2 " st. read d next. display "next " st " " d1 " (ddd)". read d next. read d next at end display "end " st. read d next at end display "again " st " (46)".
 close d.
 open output s. move "aaa" to s1 write s1. move "bbb" to s1 write s1. close s.
 open i-o s. read s. rewrite s1. rewrite s1. display "sq rewrite again " st " (43)". close s.
*> the record deleted and written again under its key is not the next one
 open output e. move "001aaa" to e1 write e1. move "002bbb" to e1 write e1. move "003ccc" to e1 write e1. close e.
 open i-o e. move "007" to ek. read e invalid key continue end-read. display "read 007 " st. read e next. display "next " st " (46)".
 move "008" to ek. start e key = ek invalid key continue end-start. display "start 008 " st. read e next. display "next " st " (46)".
 move "002" to ek. read e. delete e. move "002new" to e1. write e1. display "write again " st. read e next. display "next " st " " e1 " (003ccc)". close e.
*> a key changed by REWRITE is 21, and the DELETE after it 43
 open i-o f. read f. move "009" to k. rewrite r1 invalid key continue end-rewrite. display "other key " st " (21)". delete f. display "delete " st " (43)".
*> WRITE in sequential access needs OUTPUT or EXTEND
 move "010new" to r1. write r1 invalid key continue end-write. display "write i-o " st " (48)". close f.
 stop run.
