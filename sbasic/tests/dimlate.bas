' a DIM is a declaration: what it declares is there before it runs, or if
' it never does
TYPE pair
    x AS INTEGER
    y AS SINGLE
END TYPE
DECLARE SUB Early ()
DECLARE SUB Maybe (n!)
Early

DIM SHARED r AS pair, v(3) AS pair, i AS INTEGER, f AS STRING * 3, g(2) AS STRING * 2
PRINT r.x; v(1).x; i; f; "."; LEN(g(1)); ASC(g(2))
n = 1
IF n = 2 THEN
    DIM q AS pair, h AS STRING * 4, k AS INTEGER, w(2)
END IF
q.x = 4: k = 2.6: PRINT q.x; LEN(h); k; UBOUND(w)
Maybe 1: Maybe 2
GOTO past
DIM z AS pair
past: z.x = 5: PRINT z.x
END
SUB Early
r.x = 3: v(1).x = 4: i = 2.6: f = "abcdef"
END SUB
SUB Maybe (n)
IF n = 2 THEN
    DIM e AS STRING * 3, a(n) AS INTEGER
    e = "hello": a(1) = 5: PRINT e; a(1)
ELSE
    PRINT LEN(e)
END IF
END SUB
