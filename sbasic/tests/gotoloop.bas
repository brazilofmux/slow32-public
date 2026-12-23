' K% = 50 is on one way into the loop, in no line of it (selfhost ISSUES-150)
DEFINT A-Z
DECLARE FUNCTION f (ic, n)
DIM SHARED k
PRINT f(1, 3); f(0, 3)
END
FUNCTION f (ic, n)
k = 1: m = n: x = 0
IF ic = 0 THEN GOTO lp
k = 50
lp:
x = x + k
m = m - 1
IF m > 0 THEN GOTO lp
f = x
END FUNCTION
