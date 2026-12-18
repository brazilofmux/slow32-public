* chapter 13: READ compiled, as GETSYS: Up from the first GET and Down from the
* last stay there (READEXIT() off); READKEY() as CA's READKEY.PRG gives it
CLEAR
a = "hello   "
b = "world   "
@ 2,0 SAY "A" GET a
@ 3,0 SAY "B" GET b
READ
@ 6,0 SAY a + "|" + b + "|"
@ 7,0 SAY READKEY()
