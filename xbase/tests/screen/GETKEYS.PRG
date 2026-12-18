* the editing keys; Up and Down keep the cursor's place
CLEAR
a = "hello   "
b = "world   "
c = "again   "
@ 2,0 SAY "A" GET a
@ 3,0 SAY "B" GET b
@ 4,0 SAY "C" GET c
READ
@ 6,0 SAY a + "|" + b + "|" + c + "|"
@ 7,0 SAY READKEY()
