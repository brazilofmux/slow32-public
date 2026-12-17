REM SLOW BASIC's own functions: how many arguments, what is out of range
ON ERROR GOTO failed
PRINT MIN(3, 2, 1); MAX(1, 2, 3); MAX(1, 5, 2, 4); MIN(.5, 7)
PRINT ROUND(2.5); ROUND(-2.5); ROUND(2.345, 2); ROUND(1250, -2); ROUND(5, 400); ROUND(5, -400)
PRINT ROUND(.49999999999999994#); ROUND(4503599627370497#); ROUND(1D300, 2)
PRINT FLOOR(-2.5); CEIL(-2.5); CEIL(3)
PRINT BIN$(-1); " "; BIN$(5); " "; BIN$(0); " "; LEN(BIN$(-1&))
PRINT REVERSE$("abc"); LEN(REVERSE$("a" + CHR$(0) + "b"))
PRINT ASIN(2)
PRINT ACOS(-1.5)
PRINT ASINH(-1D9); ASINH(1D200); ACOSH(1D200); ATANH(1D-10)
z$ = "a" + CHR$(0) + "b;c"
SPLIT z$, ";", p$()
PRINT UBOUND(p$); LEN(p$(0)); p$(1); LEN(JOIN$(p$(), "--"))
n = 5
SPLIT n, ";", p$()
SPLIT z$, n, p$()
DIM k(3)
PRINT JOIN$(k(), ",")
PRINT JOIN$(never$(), ",")
END
failed:
PRINT "error"; ERR
RESUME NEXT
