' ERROR's numbers, RESUME with no error, ERL's line numbers, ERDEV; and a
' value READ cannot use is still the next one (each probed on QBasic 1.1)
10 ON ERROR GOTO h
20 ERROR 0
ERROR 256: ERROR -1: ERROR 40000: ERROR 255
30 RESUME
PRINT "on"
RESUME NEXT
RESUME 40
40 PRINT ERR; ERL; ERDEV; "["; ERDEV$; "]"
65529 ERROR 9
65530 ERROR 10
100000 ERROR 11
DATA 40000, x, 3, 4, 1e39, 5
DIM a(3)
READ a%
READ a: PRINT a
READ a, b, c: PRINT a; b; c
READ a$, a(9): PRINT a$
READ a(1), a(2): PRINT a(1); a(2)
READ c
READ a$, b: PRINT a$; b
READ b: PRINT "none"
SYSTEM
h: PRINT ERR; ERL: RESUME NEXT
