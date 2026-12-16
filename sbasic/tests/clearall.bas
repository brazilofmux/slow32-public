' CLEAR: variables, arrays and records as they started, CONSTs kept, the
' files closed, DATA from its start, the handler and the GOSUBs forgotten
TYPE pair
    x AS INTEGER
    s AS STRING * 2
END TYPE
DECLARE SUB Count ()
DECLARE SUB Inside ()
CONST k = 5
DIM SHARED r AS pair, n
DIM v(2) AS pair, f AS STRING * 3, a(3), d AS DOUBLE
Count
Count
r.x = 3: n = 4: v(1).x = 5: f = "abc": a(1) = 6: t$ = "t": d = 1.5
READ b
OPEN "clearall.tmp" FOR OUTPUT AS #1
GOSUB 100
100 CLEAR
OPEN "clearall.tmp" FOR INPUT AS #1: PRINT LOF(1): CLOSE #1: KILL "clearall.tmp"
PRINT k; r.x; ASC(r.s); n; v(1).x; LEN(v(1).s); ASC(f); LEN(f); a(1); t$; "."; d
r.x = 8: f = "z": PRINT r.x; f; "."
Count
READ b: PRINT b
ON ERROR GOTO 900
Inside
RETURN
PRINT "end"
END
900 PRINT "error"; ERR: RESUME NEXT
DATA 11, 12
SUB Count
STATIC c
c = c + 1: PRINT c
END SUB
SUB Inside
CLEAR
PRINT "inside"; n
END SUB
