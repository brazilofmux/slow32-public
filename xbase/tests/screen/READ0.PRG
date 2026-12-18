* a READ with no GETs waits for a key
CLEAR
@ 1,0 SAY "x"
READ
@ 2,0 SAY "after"
@ 3,0 SAY READKEY()
@ 4,0 SAY INKEY()
