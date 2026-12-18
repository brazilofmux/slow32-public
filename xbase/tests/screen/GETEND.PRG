* Esc, Up from the first GET, Down from the last
CLEAR
a = "hello   "
b = "world   "
@ 2,0 SAY "A" GET a
@ 3,0 SAY "B" GET b
READ
@ 6,0 SAY a + "|" + b + "|"
@ 7,0 SAY READKEY()
