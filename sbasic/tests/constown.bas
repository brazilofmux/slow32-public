' a procedure's CONST of a name the main program has: its own (QBasic 1.1)
DECLARE SUB S ()
DECLARE SUB T ()
DECLARE FUNCTION F (x)
CONST j = 4, w$ = "four"
DIM SHARED v
v = 8
S
PRINT j; w$; v
PRINT F(1); j; F(1)
T
DEF FNJ (x)
    CONST j = 11
    FNJ = j + x
END DEF
PRINT FNJ(1); j
SUB S
    CONST j = 3, k = j + 1, w$ = "three", v = 2.5
    PRINT j; k; w$; v
END SUB
FUNCTION F (x)
    CONST j = 3.5
    F = j * 2
END FUNCTION
SUB T
    CONST k = j + 1
    PRINT j; k; w$; v
END SUB
