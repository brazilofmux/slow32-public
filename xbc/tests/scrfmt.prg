* chapter 13: SET FORMAT TO compiled: SCRFMT.FMT compiled in as a procedure,
* READ calls it first, and the screen is not cleared (Clipper)
* oracle-skip: the interpreter is dBASE III's -- the .FMT file read, the screen cleared
CLEAR
@ 10,0 SAY "before"
name = "bob   "
age = 5
SET FORMAT TO SCRFMT
READ
@ 12,0 SAY name + "|"
@ 13,0 SAY age
@ 14,0 SAY READKEY()
