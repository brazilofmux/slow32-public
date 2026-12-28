*> The length of a record written is that of the 01 named, and INTO moves the
*> length read (2023 13.18.43.4 rules 13 and 16; cobol ISSUES-154): nothing
*> of an earlier record comes along.
identification division. program-id. filereclen. environment division. input-output section. file-control.
 select f assign to "filereclen.dat" organization indexed access dynamic record key k file status st.
 select r assign to "filereclenr.dat" organization relative access dynamic relative key rk file status st.
 select o assign to "filerecleno.dat" file status st.
 select l assign to "filereclenl.txt" organization line sequential.
 select v assign to "filereclenv.dat".
 select p assign to "filereclenp.txt".
 select pb assign to "filereclenp.txt" organization line sequential.
 select sd1 assign to "srt".
data division. file section.
fd f. 01 r1. 05 k pic x(3). 05 t pic x(9). 01 r2 pic x(5).
fd r. 01 q1 pic x(12). 01 q2 pic x(5).
fd o. 01 o1. 05 n pic 9. 05 c pic x occurs 1 to 9 depending on n.
fd l. 01 l1 pic x(4). 01 l2 pic x(12).
fd v record varying from 3 to 12 depending on len. 01 va pic x(5). 01 vb12 pic x(12).
fd p. 01 p1 pic x(10). 01 p2 pic x(4).
fd pb. 01 pb1 pic x(12).
sd sd1. 01 s1 pic x(4). 01 s2. 05 sk pic x(2). 05 filler pic x(8).
working-storage section. 01 len pic 99. 01 st pic xx. 01 w pic x(14). 01 rk pic 99. 01 wj pic x(14) justified right.
procedure division. m0.
 open output f. move "001aaaaaaaaa" to r1 write r1. move "002bb" to r2 write r2. close f.
 open i-o f. move all "-" to w. read f next into w. display "ix1 [" w "]". move all "-" to w. read f next into w. display "ix2 [" w "]".
 move "001cc" to r2. rewrite r2. move all "-" to w move "001" to k read f into w. display "ix3 [" w "]". close f.
 open output r. move 1 to rk. move "Raaaaaaaaaaa" to q1 write q1. move 2 to rk move "Sbbbb" to q2 write q2. close r.
 open i-o r. move 1 to rk. read r into w. display "rl1 [" w "]". move 2 to rk. read r into w. display "rl2 [" w "]".
 read r into wj. display "rlj [" wj "]".
 move 1 to rk. move "Tcccc" to q2. rewrite q2. read r into w. display "rl3 [" w "]".
 close r.
 open output o. move 3 to n. move "a" to c(1) move "b" to c(2) move "c" to c(3). write o1. move 1 to n. move "z" to c(1). write o1. close o.
 open output l. move "abcdefghijkl" to l2 write l2. move "wxyz" to l1 write l1. close l.
 open input l. move all "-" to w. read l into w. display "ls1 [" w "]". read l into w. display "ls2 [" w "]". close l.
*> DEPENDING ON's value is the length INTO moves
 open output v. move 10 to len. move "abcdefghij" to vb12. write vb12. move 3 to len. write vb12. close v.
 open input v. read v into w. display "va1 [" w "] " len. read v into w. display "va2 [" w "] " len. move all "-" to w. close v.
*> 01s of two lengths and ADVANCING: print lines
 open output p. move "0123456789" to p1. write p1 after advancing 1 line. move "abcd" to p2. write p2 after advancing 1 line. close p.
 open input pb. move 0 to len. perform until len = 99 read pb at end move 99 to len not at end if pb1 not = spaces display "pr [" pb1 "]" end-if end-read end-perform. close pb.
 sort sd1 ascending key sk input procedure s-in output procedure s-out.
 stop run.
s-in. move "zz12345678" to s2 release s2. move "aa34" to s1 release s1.
s-out. return sd1 into w at end continue end-return. display "ret [" w "]". return sd1 into w at end continue end-return. display "ret [" w "]".
