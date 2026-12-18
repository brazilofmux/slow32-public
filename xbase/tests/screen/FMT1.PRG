* SET FORMAT TO: READ clears the screen and runs the format
CLEAR
@ 10,0 SAY "before"
name = "bob   "
age = 5
SET FORMAT TO T
READ
@ 12,0 SAY name + "|"
@ 13,0 SAY age
@ 14,0 SAY READKEY()
