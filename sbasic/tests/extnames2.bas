' the same names as functions, where a program does not take them
max = MAX(3, 9): PRINT max; MIN(4, 2); ROUND(2.5)
IF MAX(1, 2) = 2 THEN PRINT "two"
PRINT TRIM$("  x  "); "|"; BIN$(5)
DIM p$(10)
SPLIT "a,b", ",", p$()
PRINT p$(0); p$(1)
TRACE OFF
IF 1 THEN SPLIT "c;d", ";", p$(): PRINT p$(1)
