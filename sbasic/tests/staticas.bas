' STATIC names given types by AS or by a DIM: records, STRING * n and
' numbers kept from call to call; arrays made by use in a SUB ... STATIC;
' SHARED in a block
TYPE pt
    x AS INTEGER
    s AS STRING * 2
END TYPE
FOR i = 1 TO 2: kept: allkept: NEXT
IF 1 THEN shares: PRINT mine
SUB kept
    STATIC p AS pt, t AS STRING * 3, n AS LONG
    PRINT p.x; p.s; "]"; t; "]"; LEN(t); n
    p.x = p.x + 1: p.s = "qrs": t = "wxyz": n = n + 70000
END SUB
SUB allkept STATIC
    DIM q AS pt, u AS STRING * 3, m AS DOUBLE
    q.x = q.x + 2: m = m + 1 / 3: c(2) = c(2) + 1
    PRINT q.x; m; c(2); u; "]"
    u = "longer"
END SUB
SUB shares
    IF 1 THEN
        SHARED mine
        mine = 4
    END IF
END SUB
