' names QuickBASIC leaves to the program and SLOW BASIC has functions and
' statements for (MAX, TRIM$, TRACE, SPLIT): the program's, as in QBasic 1.1
DEFINT A-Z
DIM floor(4)
max = 5 / 2: PRINT max; max%; MAX!
floor(1) = 7 / 2: PRINT floor(1); floor%(1)
READ min(1), min(2): PRINT min(1); min(2); min(3)
ceil(2) = 5: PRINT ceil(2)
dir$(1) = "d": PRINT dir$(1)
bin$ = "q": PRINT bin$
trace = 3: PRINT trace
CALL half(asin): PRINT asin
PRINT round(5)
replace$(1) = ")": PRINT "max(1) = ("; replace$(1) ' max(1) = 2
FOR log2 = 1 TO 2: PRINT log2; : NEXT log2: PRINT log2%
Split "a b"
GOTO trace
PRINT "not here"
trace: PRINT "end"
DATA 4, 5.5
SUB half (cosh)
cosh = 7 / 2
END SUB
FUNCTION round (x)
round = x / 2 + 100
END FUNCTION
SUB Split (a$)
PRINT "["; a$; "]"
END SUB
