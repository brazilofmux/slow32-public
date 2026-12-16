' a FUNCTION of no parameters that names itself in an expression calls
' itself again; its name set, read into or counted with is its value
DIM SHARED n, k$
n = 5: PRINT fact
k$ = "abc": PRINT rev$
PRINT counted
PRINT outer
FUNCTION fact
    IF n <= 1 THEN fact = 1: EXIT FUNCTION
    m = n: n = n - 1
    fact = m * fact
END FUNCTION
FUNCTION rev$
    IF k$ = "" THEN EXIT FUNCTION
    c$ = LEFT$(k$, 1): k$ = MID$(k$, 2)
    rev$ = rev$ + c$
END FUNCTION
FUNCTION counted
    FOR counted = 1 TO 3: NEXT
END FUNCTION
FUNCTION outer
    n = n + 1
    IF n > 4 THEN outer = n ELSE show outer
    outer = n
END FUNCTION
SUB show (x)
    PRINT "got"; x
END SUB
