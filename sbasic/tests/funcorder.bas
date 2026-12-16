' a FUNCTION of no parameters is called where its name stands, before
' what follows it, and is no variable afterwards; a DOUBLE past its range
' does not get into a procedure
DIM SHARED k$
PRINT seven + (1 + 2); seven + (seven * 2); seven
PRINT p$ + r$: PRINT p$ + (r$ + "x"): PRINT k$ + p$; " "; k$
IF p$ < r$ THEN PRINT "less"
show seven: show seven + 1
ON ERROR GOTO trouble
d# = 1000: PRINT one((EXP(d#)))
END
trouble: PRINT "error"; ERR: RESUME NEXT
FUNCTION seven
    seven = 7
END FUNCTION
FUNCTION p$
    PRINT "p"; : k$ = k$ + "1": p$ = "P"
END FUNCTION
FUNCTION r$
    PRINT "r"; : k$ = k$ + "2": r$ = "R"
END FUNCTION
SUB show (x)
    PRINT x: x = 0: PRINT seven
END SUB
FUNCTION one (x#)
    PRINT "in": one = 1
END FUNCTION
