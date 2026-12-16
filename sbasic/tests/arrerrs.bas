' what a run finds wrong with an array
DECLARE SUB Param (b())
DECLARE SUB Dims (b())
ON ERROR GOTO 900
DIM a(3), s(2, 2)
REDIM d(3)
n = 4: PRINT a(n): a(n) = 1
n = -1: PRINT a(n)
n = 2: PRINT UBOUND(a, n)
n = 0: PRINT LBOUND(s, 3)
n = -1: DIM e(n)
PRINT UBOUND(e)
n = 2: DIM g(n)
DIM g(n)
ERASE d: PRINT d(1)
REDIM d(5): PRINT UBOUND(d)
Param a(): PRINT UBOUND(a)
Param d(): PRINT UBOUND(d)
Dims d(): PRINT UBOUND(d)
END
900 PRINT "error"; ERR: RESUME NEXT
SUB Dims (b())
PRINT b(1, 2)
REDIM b(2, 2)
END SUB
SUB Param (b())
REDIM b(9)
END SUB
