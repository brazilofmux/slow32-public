REM === OPTION EXPLICIT: every way to declare a name ===
OPTION EXPLICIT
DECLARE SUB show (n, a$())
DECLARE FUNCTION twice (x)
CONST LIMIT = 2
TYPE point
    x AS INTEGER
    y AS INTEGER
END TYPE
COMMON carried AS LONG, list() AS INTEGER
DIM SHARED total AS LONG, names$(3)
COMMON SHARED common1
DIM y AS INTEGER, n$, fixed AS STRING * 4, p AS point, ps(2) AS point
DIM i, k%, v(5), later, f$, a
DEF FNhalf (q) = q / LIMIT + y
REDIM r(3) AS DOUBLE
DEF FNsum (b)
    STATIC calls
    DIM t
    calls = calls + 1
    t = b + y
    FNsum = t * calls
END DEF

y = 100: n$ = "hello": fixed = "abcdef": k% = 7
PRINT y%; n$; fixed; k%
p.x = 3: ps(1).y = 4: PRINT p.x; ps(1).y
FOR i = 1 TO LIMIT: v(i) = i: NEXT i
PRINT v(2); UBOUND(v); FNhalf(8); FNsum(1); FNsum(1)
r(1) = .5: PRINT r(1)
READ later: PRINT later
SPLIT "a,b", ",", w$()
PRINT w$(1); JOIN$(w$(), "+")
names$(1) = "one": total = 5: common1 = 6: carried = 7
show 9, names$()
PRINT total; twice(4); t; ERR; TIMER > 0
DATA 42
END

SUB show (n, a$())
    SHARED y, v()
    STATIC count
    DIM z
    count = count + 1: z = n + count + LIMIT
    PRINT a$(1); z; y; v(1); total; common1
    total = total + 1
END SUB

FUNCTION twice (x)
    twice = x * 2
END FUNCTION
