* a format of two pages: PgDn, PgUp; CLOSE FORMAT
CLEAR
a = "aaa"
b = "bbb"
SET FORMAT TO T2
READ
@ 12,0 SAY a + "|" + b + "|"
@ 13,0 SAY READKEY()
CLOSE FORMAT
@ 14,0 SAY "after close"
READ
@ 15,0 SAY "done"
