* chapter 13: @ ... SAY compiled, as Clipper: past the right edge it is cut
CLEAR
@ 1,0 SAY "abc"
@ 1,10 SAY 12.5
@ 1,20 SAY CTOD("01/06/85")
@ 1,30 SAY .T.
@ 2,0 SAY "x" PICTURE "@!"
@ 2,5 SAY 1234.5 PICTURE "9,999.99"
@ 2,20 SAY -5 PICTURE "@( 999"
@ 2,30 SAY "abcdef" PICTURE "XX-XX"
@ 2,40 SAY "5551234" PICTURE "@R 999-9999"
@ 3,0 SAY "row/col"
x = STR(ROW(), 3) + STR(COL(), 3)
@ 3,10 SAY x
@ 4,5 TO 8,30
@ 5,7 TO 7,20 DOUBLE
@ 6,40 SAY "abcdefghij"
@ 6,43 CLEAR TO 6,45
@ 9,0 SAY "line9 full of text here"
@ 9,5
@ 10,0 SAY "ten"
?? "more"
? "q1"
?? "q2"
@ 13,70 SAY "wraps past the edge of screen"
@ 15,0 SAY ""
? ROW(), COL()
@ 18,10 SAY 3
@ ROW()+1, COL() SAY "next"
