' Text in a graphics mode's picture, as QBasic 1.1 draws it: each mode's
' characters, their color on 0, scrolling, SCREEN(row, col) reading them
' back, KEY ON's line, and WIDTH's rows that end the mode
DECLARE SUB look (a$)
DIM SHARED o$(60), n
DATA 1, 2, 7, 8, 9, 11, 12, 13
ON ERROR GOTO oops
FOR m = 1 TO 8
  READ md: SCREEN md
  LINE (0, 0)-(99, 60), 1, BF
  LOCATE 2, 2: PRINT "Ag"; CHR$(1); CHR$(219); CHR$(255); "{": o$(n) = STR$(md)
  look "Ag"
NEXT
SCREEN 9: WIDTH 80, 43: PRINT "Ag": look "9, 43"
SCREEN 12: WIDTH 80, 60: PRINT "Ag": look "12, 60"
SCREEN 13: COLOR 200: PRINT "Ag": look "200"
SCREEN 7: VIEW PRINT 2 TO 4: LINE (1, 1)-(99, 60), 3, BF
COLOR 4, 2: FOR i = 1 TO 5: PRINT i; "x": NEXT: look "scroll"
VIEW PRINT: COLOR 5: VIEW (10, 10)-(60, 40), 2: PRINT "ab"; : CLS : PRINT "c": look "view"
VIEW: PRINT "ab"; CHR$(9); "c"; CHR$(12); "d": look "12"
PRINT "abc": PSET (9, 4), 0: LINE (16, 0)-(23, 7), 4, BF: look "read"
KEY 1, "dir": KEY ON: FOR i = 1 TO 12: o$(n) = o$(n) + CHR$(SCREEN(25, i)): NEXT
KEY OFF: o$(n) = o$(n) + STR$(SCREEN(25, 1)): look "key"
SCREEN , , 1, 0: PRINT "p": SCREEN , , 0, 0: PRINT "q": PCOPY 1, 0: look "page"
WIDTH , 43: o$(n) = "rows": LOCATE 43, 1: PSET (1, 1): n = n + 1
SCREEN 12: WIDTH 40, 25: o$(n) = "cols": LOCATE 25, 40: LOCATE 1, 41: PSET (1, 1): n = n + 1
SCREEN 0: WIDTH 80, 25: CLS
FOR k = 0 TO n - 1: PRINT o$(k): NEXT
SYSTEM
oops: o$(n) = o$(n) + " E" + LTRIM$(STR$(ERR)): RESUME NEXT

' the first row's characters, the pixels of the corner, then all cleared
SUB look (a$)
  o$(n) = o$(n) + " " + a$ + ":"
  FOR x = 1 TO 6: o$(n) = o$(n) + STR$(SCREEN(1, x)): NEXT
  o$(n) = o$(n) + STR$(SCREEN(2, 3)) + STR$(SCREEN(2, 3, 1)) + STR$(CSRLIN) + " n"
  FOR y% = 0 TO 40: FOR x% = 0 TO 70
    p% = POINT(x%, y%)
    IF p% THEN c = c + 1: s& = (s& * 31 + p% + 7 * x% + 13 * y%) MOD 1000003
  NEXT: NEXT
  o$(n) = o$(n) + STR$(c) + STR$(s&): n = n + 1: CLS
END SUB
