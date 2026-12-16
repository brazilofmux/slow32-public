' DEF FNx = expression: its names but its parameters are the main program's
' wherever it is used -- in a SUB, a FUNCTION, another DEF FN (QBasic 1.1)
DECLARE SUB S ()
DECLARE FUNCTION F (x)
DIM a(5)
x = 100: k = 3: k$ = "m": a(1) = 7
DEF FNB (y) = y + x
DEF FNA (x) = FNB(1)
DEF FNTimes (y) = y * k
DEF FNArr (y) = a(y) + k
DEF FNStr$ (y$) = y$ + k$
DEF FNInt (n AS INTEGER) = n * 2
PRINT FNA(5); FNTimes(2); FNArr(1); FNStr$("a"); FNInt(2.6)
S
PRINT F(2)
SUB S
    DIM a(5)
    x = 1: k = 50: k$ = "s": a(1) = 9
    PRINT FNA(5); FNTimes(2); FNArr(1); FNStr$("a"); FNInt(2.6); x; k
END SUB
FUNCTION F (x)
    k = 50
    F = FNTimes(x) + FNB(x)
END FUNCTION
