' SCREEN's text pages, each with its text and its cursor, the one printed to
' and the one shown; PCOPY; the keys' row (KEY ON), its texts and what it
' keeps; KEY LIST.  Held to QBasic 1.1.
DECLARE FUNCTION row$ (n!)
DIM r$(20)
ON ERROR GOTO oops
PRINT "zero": SCREEN , , 1, 0: r$(1) = STR$(CSRLIN) + row$(1): PRINT "one": PRINT "more"
SCREEN , , 0, 0: r$(2) = STR$(CSRLIN) + row$(1): PRINT "zero2"
PCOPY 1, 0: r$(3) = STR$(CSRLIN) + row$(1) + row$(2): PRINT "after"
SCREEN , , 1: r$(4) = STR$(CSRLIN) + row$(1) + row$(3)
PCOPY 0, 2: SCREEN , , 2, 2: r$(5) = STR$(CSRLIN) + row$(1) + row$(3)
SCREEN , , 0, 0
COLOR 4, 1: SCREEN , , 1, 0: PRINT "p": r$(6) = STR$(SCREEN(CSRLIN - 1, 1, 1)): COLOR 4, 1: SCREEN , , 0, 0: PRINT "p": r$(7) = STR$(SCREEN(CSRLIN - 1, 1, 1))
KEY 1, "abcdefgh" + CHR$(13): KEY 2, "go" + CHR$(13): KEY 10, "ten": KEY 30, "eleven"
KEY ON: r$(8) = row$(25): LOCATE 25, 1: CLS : r$(9) = row$(25)
KEY 3, "new": r$(10) = row$(25)
COLOR 14, 1: KEY ON: r$(11) = STR$(SCREEN(25, 1, 1)) + STR$(SCREEN(25, 2, 1)) + STR$(SCREEN(25, 7, 1)) + STR$(SCREEN(25, 8, 1)) + STR$(SCREEN(25, 26, 1)): COLOR 7, 0
KEY OFF: r$(12) = row$(25) + e$
CLS
FOR i = 1 TO 12: PRINT i; r$(i): NEXT
KEY LIST
SYSTEM
oops: e$ = e$ + STR$(ERR): RESUME NEXT

FUNCTION row$ (n)
  FOR c = 1 TO 80
    s = SCREEN(n, c)
    IF s = 27 THEN s = 60
    l$ = l$ + CHR$(s)
  NEXT
  row$ = " [" + RTRIM$(l$) + "]"
END FUNCTION
