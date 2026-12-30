identification division.
program-id. mfredlrg.
*> A redefinition larger than what it redefines, below level 01 (BP-D9):
*> Micro Focus reserves room for the largest, and what follows starts past
*> it -- in a group, in a table's element, and after two redefinitions.
data division.
working-storage section.
01 a.
   05 a1 pic x(3) value "abc".
   05 a2 redefines a1 pic x(5).
   05 a3 pic x(2) value "yz".
01 b.
   05 b0 occurs 3.
      10 b1 pic x(2).
      10 b2 redefines b1.
         15 b21 pic x(2).
         15 b22 pic 9(2).
      10 b3 redefines b1 pic x(3).
      10 b4 pic x.
01 c.
   05 c1 pic x(2).
   05 c2 redefines c1 pic x occurs 6.
   05 c3 pic s9(4) comp.
   05 c4 pic x.
01 i pic 9.
01 n pic 99.
procedure division.
main-1.
    move function length (a) to n display "a " n
    move "12345" to a2 display a1 " " a2 " " a3
    move "Q" to a1 display a2 " " a3
    move function length (b) to n display "b " n
    perform varying i from 1 by 1 until i > 3
        move "gh" to b21 (i) move i to b22 (i) move "z" to b4 (i)
    end-perform
    display b
    move "123" to b3 (2) display b
    move function length (c) to n display "c " n
    move 1234 to c3 move "e" to c4
    perform varying i from 1 by 1 until i > 6 move i to c2 (i) end-perform
    display c1 " " c2 (6) " " c3 " " c4
    stop run.
