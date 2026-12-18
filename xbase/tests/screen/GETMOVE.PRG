* Up and Down keep the cursor's place in the field
CLEAR
a = "hello   "
b = "world   "
@ 2,0 SAY "A" GET a
@ 3,0 SAY "BBBB" GET b
READ
@ 6,0 SAY a + "|" + b + "|"
