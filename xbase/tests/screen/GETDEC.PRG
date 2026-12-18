* an invalid date, "." in a number, typing past the end
CLEAR
d = CTOD("")
n = 12.5
p = SPACE(8)
@ 2,0 SAY "D" GET d
@ 3,0 SAY "N" GET n PICTURE "999.99"
@ 4,0 SAY "P" GET p PICTURE "999-9999"
READ
@ 6,0 SAY d
@ 7,0 SAY n
@ 8,0 SAY p + "|"
@ 9,0 SAY READKEY()
