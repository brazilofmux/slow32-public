' COMMON over CHAIN: records by their bytes, the fields another program's;
' arrays of them, STRING * n, from inside a SUB; a named block stays behind;
' the next program in another directory, named without its extension
DECLARE SUB go ()
TYPE inner
    c AS INTEGER
    d AS INTEGER
END TYPE
TYPE rec
    a AS INTEGER
    s AS STRING * 3
    i AS inner
END TYPE
COMMON r AS rec, f AS STRING * 4, l AS LONG, w() AS inner, z() AS STRING * 2
COMMON /block/ hidden
COMMON last#
DIM SHARED away$
DIM w(3) AS inner
REDIM z(2) AS STRING * 2
r.a = 5: r.s = "abc": r.i.c = 1: r.i.d = 2: f = "wxyz": l = 70000
w(1).c = 7: w(2).d = 1: z(1) = "qr": hidden = 9: last# = 2.5
MKDIR "CHRDIR.X"
OPEN "CHRDIR.X\NEXT.BAS" FOR OUTPUT AS #9
PRINT #9, "DECLARE SUB show ()"
PRINT #9, "TYPE other"
PRINT #9, "  a AS INTEGER"
PRINT #9, "  s AS STRING * 3"
PRINT #9, "  both AS LONG"
PRINT #9, "END TYPE"
PRINT #9, "TYPE one"
PRINT #9, "  n AS LONG"
PRINT #9, "END TYPE"
PRINT #9, "COMMON SHARED q AS other, g AS STRING * 4, m AS LONG, v() AS one, y() AS STRING * 2"
PRINT #9, "COMMON /block/ hidden"
PRINT #9, "COMMON tail#"
PRINT #9, "show"
PRINT #9, "PRINT hidden; tail#"
PRINT #9, "y(0) = " + CHR$(34) + "long" + CHR$(34) + ": PRINT y(0)"
PRINT #9, "KILL " + CHR$(34) + "CHRDIR.X\NEXT.BAS" + CHR$(34)
PRINT #9, "RMDIR " + CHR$(34) + "CHRDIR.X" + CHR$(34)
PRINT #9, "SYSTEM"
PRINT #9, "SUB show"
PRINT #9, "  PRINT q.a; q.s; q.both; g; m"
PRINT #9, "  PRINT v(1).n; v(2).n; UBOUND(v); y(1); UBOUND(y)"
PRINT #9, "  q.both = 3: v(0).n = 8: PRINT q.both; v(0).n"
PRINT #9, "END SUB"
CLOSE #9
away$ = "CHRDIR.X\NEXT"
go

SUB go
    r = 1
    CHAIN away$
END SUB
