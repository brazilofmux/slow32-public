' places and counts in strings: INTEGERs, a place from 1
ON ERROR GOTO 900
a$ = "hello": big& = 40000
PRINT MID$(a$, 0)
PRINT MID$(a$, 0, 2)
PRINT MID$(a$, -1)
PRINT MID$(a$, big&)
PRINT MID$(a$, 1, big&)
PRINT LEFT$(a$, big&)
PRINT RIGHT$(a$, big&)
PRINT CHR$(big&)
PRINT INSTR(big&, a$, "l")
PRINT LEN(MKI$(big&))
d# = 1D+300: PRINT LEN(MKS$(d#))
PRINT MID$(a$, 6); MID$(a$, 5, 9); INSTR(6, a$, ""); INSTR(5, a$, "")
PRINT VAL("&H8000"); VAL("&H8000&"); VAL("&HFFFF&"); VAL("&HFFFF"); VAL("&O17&")
MID$(a$, 2, 3) = "EYXX": PRINT a$
MID$(a$, 0) = "x": PRINT a$
MID$(a$, 6) = "x": PRINT a$
MID$(a$, 2, -1) = "x": PRINT a$
MID$(a$, 9) = told$("z"): PRINT a$
MID$(e$, 1) = "x": PRINT e$; "."
MID$(a$, 2, 0) = "x": PRINT a$
END
900 PRINT "error"; ERR: RESUME NEXT
FUNCTION told$ (s$)
PRINT "told ";
told$ = s$
END FUNCTION
