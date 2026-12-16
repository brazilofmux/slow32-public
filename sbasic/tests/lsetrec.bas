' LSET and RSET of elements and fields; LSET of one record into another
TYPE pt
    x AS INTEGER
    y AS SINGLE
END TYPE
TYPE two
    a AS pt
    b AS pt
    n AS STRING * 6
END TYPE
DIM p AS pt, t AS two, a$(2), f(2) AS STRING * 5
a$(1) = "xxxxx"
LSET a$(1) = "ab": PRINT a$(1); "."
RSET a$(1) = "cd": PRINT a$(1); "."
RSET t.n = "end": PRINT t.n; "."
LSET f(1) = "q": PRINT f(1); "."; ASC(f(2))
p.x = 7: p.y = 1.5
LSET t = p: PRINT t.a.x; t.a.y; t.b.x
t.a.x = 9: LSET p = t: PRINT p.x; p.y
LSET t.b = t.a: PRINT t.b.x
