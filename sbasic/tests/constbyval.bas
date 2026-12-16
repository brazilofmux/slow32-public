REM a CONST as an argument is a value; a name that hides one is a variable
DECLARE FUNCTION f% (x%)
DECLARE SUB t (a)
DECLARE SUB u (x)
DECLARE SUB v ()
DECLARE SUB w (x%)
CONST a = 1.5, n = 5
PRINT f%(n); n
t 7
PRINT a
v

FUNCTION f% (x%)
x% = x% + 1: f% = x%
END FUNCTION

SUB t (a)
u a
PRINT a
END SUB

SUB u (x)
x = x + 1
END SUB

SUB v
STATIC n%
n% = 3
w n%: PRINT n%; n
w n: PRINT n%; n
END SUB

SUB w (x%)
x% = x% * 2
END SUB
