' The text screen, read back with SCREEN: the control characters (1 to 27 in
' a cell, 11 home, 12 CLS, 28 to 31 the cursor), CLS's modes about a VIEW
' PRINT, the checks of LOCATE, COLOR, WIDTH, SCREEN, PCOPY and LPOS, WIDTH's
' and SCREEN's clearing, and the colors they leave.  Held to QBasic 1.1.
DECLARE SUB see (n!)
DIM SHARED r$(40)
ON ERROR GOTO oops
PRINT "a"; CHR$(1); CHR$(27); "b"; CHR$(8); "c";
r$(1) = STR$(POS(0)) + STR$(SCREEN(1, 2)) + STR$(SCREEN(1, 3)) + STR$(SCREEN(1, 5))
PRINT CHR$(12); "x"; CHR$(31); "y"; CHR$(29); CHR$(29); "z"; CHR$(30); "u"; CHR$(28); "v"; CHR$(11); "h";
see 2
CLS : LOCATE 3, 1: PRINT CHR$(29); "a"; CHR$(28); "b"; : see 3
VIEW PRINT 5 TO 7: PRINT "in"; CHR$(30); CHR$(11); "I": LOCATE 25, 1: PRINT "last"; : CLS 2: see 4
LOCATE 25, 1: PRINT "w"; : CLS 1: see 5
CLS : see 6
VIEW PRINT: CLS : PRINT "top": VIEW PRINT 5 TO 7: PRINT "in": CLS 0: see 7
VIEW PRINT: CLS
n$ = "8": LOCATE , , 2: LOCATE , , 1, 32: LOCATE , , , , 5: LOCATE , , 1, 31, 31: LOCATE 1, 81
r$(8) = n$
n$ = "9": COLOR : COLOR 32: COLOR , , 16: COLOR , , 3: COLOR 1, 16: COLOR 40000: r$(9) = n$
n$ = "10": WIDTH 60: WIDTH "nul", 40: WIDTH "SCRN:", 60: WIDTH "LPT1:", 0: WIDTH LPRINT 256: WIDTH 40000: r$(10) = n$
n$ = "11": SCREEN 0, , 8: SCREEN 0, 300: PCOPY 8, 0: PCOPY 0, -1: SCREEN 40000: SCREEN : VIEW PRINT 1 TO 40000: r$(11) = n$
n$ = "12": i = LPOS(4): i = LPOS(-1): i = LPOS(0): r$(12) = n$
COLOR 30, 2: PRINT "a"; : r$(13) = STR$(SCREEN(1, 1, 1)) + STR$(SCREEN(9, 9, 1))
CLS : r$(14) = STR$(SCREEN(9, 9, 1))
COLOR 4, 1: PRINT "a": SCREEN 0: PRINT "b": WIDTH 80: see 15
WIDTH 40: r$(16) = STR$(CSRLIN) + STR$(SCREEN(9, 9, 1)): PRINT "c": r$(16) = r$(16) + STR$(SCREEN(1, 1, 1))
WIDTH 80: PRINT "a": SCREEN 0, 0: r$(17) = STR$(CSRLIN): PRINT "b": r$(17) = r$(17) + STR$(SCREEN(1, 1, 1)): SCREEN , 0: PRINT "c": see 18
SCREEN 0, 1: COLOR 7, 0: CLS
FOR i = 1 TO 18: PRINT i; r$(i): NEXT
WRITE 1; "two"; 3
SYSTEM
oops: n$ = n$ + STR$(ERR): RESUME NEXT

SUB see (n)
  s$ = STR$(CSRLIN) + STR$(POS(0))
  FOR r = 1 TO 25
    l$ = ""
    FOR c = 1 TO 80: l$ = l$ + CHR$(SCREEN(r, c)): NEXT
    IF RTRIM$(l$) <> "" THEN s$ = s$ + " /" + STR$(r) + "," + STR$(81 - LEN(LTRIM$(l$))) + ":" + LTRIM$(RTRIM$(l$))
  NEXT
  r$(n) = LEFT$(s$, 70)
END SUB
