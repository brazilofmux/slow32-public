' DEF FN of several lines, as QBasic 1.1 runs it: its parameters its own and
' by value, its other names the main program's, STATIC and CONST its own
DECLARE SUB Report ()
DECLARE SUB Tenfold (a AS INTEGER)
TYPE pair
    n AS INTEGER
END TYPE
DIM p AS pair
DIM b(5)
i = 50: x = 9: y = 4: p.n = 4

DEF FNA (x)
    t = x * 2
    x = x + 100
    FNA = t + 1
END DEF
PRINT FNA(y); t; x; y

DEF FNNone$ (x)
END DEF
PRINT "["; FNNone$(3); "]"

DEF FNCount (x)
    STATIC i, n AS INTEGER
    i = i + x
    n = n + 1.6
    FNCount = i * 100 + n
END DEF
PRINT FNCount(3); FNCount(4); i

DEF FNLeave (x)
    FNLeave = 1
    IF x > 2 THEN EXIT DEF
    FNLeave = 2
END DEF
PRINT FNLeave(3); FNLeave(1)

DEF FNOne (x): FNOne = x * 3: END DEF
PRINT FNOne(3)

DEF FNFive
    CONST five = 5
    FNFive = five
END DEF
PRINT FNFive; FNFive + 1; five

DEF FNRev$ (s$)
    r$ = ""
    FOR i = LEN(s$) TO 1 STEP -1
        r$ = r$ + MID$(s$, i, 1)
    NEXT i
    FNRev$ = r$
END DEF
PRINT FNRev$("hello"); i

' arrays, records, DIM and DATA: the main program's
DEF FNArr (x)
    DIM d(5), w AS INTEGER
    DATA 7, 8
    READ q
    b(1) = x: c(2) = x: d(3) = d(3) + x: w = x + .6
    p.n = p.n + x
    FNArr = b(1) + c(2) + d(3) + q
END DEF
PRINT FNArr(2); FNArr(2); b(1); c(2); d(3); w; p.n; q

' labels and GOSUB of its own; a SUB called; AS; a name spaced
DEF FN Steps (n AS INTEGER, s AS STRING)
    k = 0
again: k = k + 1
    GOSUB add
    IF k < n THEN GOTO again
    Tenfold n
    FN Steps = k + n + LEN(s)
    EXIT DEF
add: total = total + k
    RETURN
END DEF
PRINT FN Steps(3.6, "abc"); total

' more than 8 parameters, of a one-line one too
DEF FNTen (a, b, c, d, e, f, g, h, i, j) = a + j * 10
DEF FNMany (a, b, c, d, e, f, g, h, i, j)
    FNMany = a + j * 10
END DEF
PRINT FNTen(1, 2, 3, 4, 5, 6, 7, 8, 9, 10); FNMany(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)

' called from a SUB: still the main program's names
DEF FNSum (x)
    t = t + x
    FNSum = t
END DEF
t = 10
Report
PRINT t

' evaluated where it stands in the expression
t = 1
PRINT t + FNSum(1); FNSum(1) + t; t * FNSum(1) + t

' an error in it, trapped
ON ERROR GOTO handler
DEF FNBad (x)
    z = 1 / x
    FNBad = 7
END DEF
PRINT FNBad(0)
END
handler:
PRINT "error"; ERR
RESUME NEXT

SUB Report
    t = 100
    PRINT FNSum(3); t
END SUB

SUB Tenfold (a AS INTEGER)
    a = a * 10
END SUB
