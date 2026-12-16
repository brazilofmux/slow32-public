REM a parameter or a STATIC may hide a FUNCTION declared before it
DECLARE FUNCTION g$ (a)
DECLARE FUNCTION h ()
SUB t (g)
STATIC h
g = g + 1: h = g
END SUB
FUNCTION g$ (a)
END FUNCTION
FUNCTION h
END FUNCTION
