* READ: Right past a GET's end to the next, Left past its start to the GET
* before; Left before the first GET ends the READ (READKEY() 0), Right
* past the last's end (READKEY() 1)
CLEAR
a="ab"
b="cd"
@ 2,0 GET a
@ 3,0 GET b
READ
@ 10,0 SAY a + b + STR(READKEY())
@ 2,0 GET a
@ 3,0 GET b
READ
@ 11,0 SAY a + b + STR(READKEY())
