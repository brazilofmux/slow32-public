' a FUNCTION of up to 16 parameters
DECLARE FUNCTION F (a, b, c, d, e, g, h, i, j)
DECLARE FUNCTION G$ (a, b, c, d, e, g, h, i, j, k, l, m, n, o, p, q$)
PRINT F(1, 2, 3, 4, 5, 6, 7, 8, 9)
x = 5: q$ = "end"
PRINT G$(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, x, q$); x; q$
FUNCTION F (a, b, c, d, e, g, h, i, j)
    F = a + j * 10
END FUNCTION
FUNCTION G$ (a, b, c, d, e, g, h, i, j, k, l, m, n, o, p, q$)
    p = p + o
    q$ = q$ + STR$(a)
    G$ = STR$(i + n) + q$
END FUNCTION
