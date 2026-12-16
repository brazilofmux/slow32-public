' 9 to 16 arguments, in a program that traps errors
DECLARE SUB S (a, b, c, d, e, f, g, h, i)
DECLARE SUB T (a%, b$, c, d#, e, f, g, h, i%, j$, k&, l, m, n#, o, p$)
DECLARE FUNCTION F8 (a, b, c, d, e, f, g, h)
DECLARE FUNCTION F16$ (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p$)
ON ERROR GOTO handler
S 1, 2, 3, 4, 5, 6, 7, 8, 9
T 1, "b", 3, 4.5#, 5, 6, 7, 8, 9, "j", 70000, 12, 13, 14.25#, 15, "p"
PRINT F8(1, 2, 3, 4, 5, 6, 7, 8)
PRINT F16$(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, "p")
END
handler:
PRINT "error"; ERR
RESUME NEXT
SUB S (a, b, c, d, e, f, g, h, i)
    PRINT a; b; c; d; e; f; g; h; i
    PRINT 1 / (a - 1)
    PRINT a; i
END SUB
SUB T (a%, b$, c, d#, e, f, g, h, i%, j$, k&, l, m, n#, o, p$)
    PRINT a%; b$; c; d#; e; f; g; h; i%; j$; k&; l; m; n#; o; p$
END SUB
FUNCTION F8 (a, b, c, d, e, f, g, h)
    F8 = a * 100 + h
END FUNCTION
FUNCTION F16$ (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p$)
    F16$ = p$ + STR$(a + o * 100) + STR$(h)
END FUNCTION
