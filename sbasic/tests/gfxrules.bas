' Drawing's small rules, as QBasic 1.1 has them: colors by their low byte,
' the last point, coordinates of 16 bits, what CLS clears, DRAW's and
' PLAY's numbers, palettes; each line its answers, then its errors
DECLARE SUB look (w%, h%)
DIM SHARED o$(60), n
DIM a(255) AS LONG, b(800) AS INTEGER
ON ERROR GOTO oops
SCREEN 13
PSET (1, 1), -3: PSET (2, 1), 300: LINE (1, 3)-(4, 3), -1: o$(n) = o$(n) + " color": look 9, 9
CIRCLE (30, 30), -5: o$(n) = o$(n) + " circle": CIRCLE (9, 9), 3, -7: CIRCLE (40, 40), 40000: look 40, 40
PSET (65545, 1): o$(n) = o$(n) + " wrap": LINE (5, 5)-(33000, 5): look 9, 9
o$(n) = o$(n) + " palette"
FOR k = 0 TO 255: a(k) = k MOD 64: NEXT: a(2) = -1: PALETTE USING a
OUT &H3C7, 1: FOR k = 1 TO 12: o$(n) = o$(n) + STR$(INP(&H3C9)): NEXT
a(9) = 64: a(1) = 5: PALETTE USING a: PALETTE USING b: PALETTE USING a(1)
PALETTE: OUT &H3C7, 40: FOR k = 1 TO 12: o$(n) = o$(n) + STR$(INP(&H3C9)): NEXT: n = n + 1
SCREEN 7
LINE (1, 1)-(99, 99), 2, BF: VIEW (10, 10)-(60, 40): LOCATE 5, 5: PSET (3, 3)
CLS : o$(n) = o$(n) + " cls" + STR$(CSRLIN): VIEW SCREEN (9, 9)-(20, 20): look 70, 50
LINE (1, 1)-(99, 99), 2, BF: VIEW PRINT 3 TO 5: CLS 2: o$(n) = o$(n) + " cls 2": look 50, 50
VIEW PRINT: LINE (1, 1)-(99, 99), 2, BF: VIEW (10, 10)-(60, 40): CLS 0: o$(n) = o$(n) + " cls 0": look 50, 50
DRAW "BM40,40 U-5 R+6 D 1 1 L1;C300 M+-3,4": o$(n) = o$(n) + " draw": look 60, 60
DRAW "BM40,40 U5;;D9": o$(n) = o$(n) + " draw ;": look 60, 60
DRAW "BM40,40 S0": DRAW "AT5": DRAW ";U5": DRAW "S8 U2 N": o$(n) = o$(n) + " draw s": look 60, 60
DRAW "S4 BM40,40 T A45 U9 TA0": o$(n) = o$(n) + " draw ta": look 60, 60
LINE (2, 2)-(9, 9), 3, B: GET (2, 2)-(9, 9), b: VIEW (10, 10)-(60, 40): PUT (45, 9), b: o$(n) = o$(n) + " put": look 70, 50
VIEW: GET (-3, 2)-(9, 9), b: o$(n) = o$(n) + " get": look 30, 30
CIRCLE (30, 30), 9, 4: PAINT (30, 30), STRING$(255, 170), 4: o$(n) = o$(n) + " tile": look 50, 50
COLOR 3, 4: COLOR 2, 0, 1: COLOR 3, 16: COLOR : o$(n) = o$(n) + " color 7": look 1, 1
SCREEN 9: COLOR 3, 63: COLOR 3, 64: VIEW: o$(n) = o$(n) + " screen 9": look 1, 1
SCREEN 1: COLOR 17, 255: COLOR 256: o$(n) = o$(n) + " screen 1": look 1, 1
PLAY "MBT255L64C5 5C + 8O+3;C;D": PLAY "C;;D": PLAY ";": SOUND 0, 0: SOUND 36, 1: o$(n) = o$(n) + " play": look 1, 1
SCREEN 0: WIDTH 80
FOR k = 0 TO n - 1: PRINT o$(k): NEXT
SYSTEM
oops: o$(n) = o$(n) + " E" + LTRIM$(STR$(ERR)): RESUME NEXT

' the last point, and the pixels from 0, 0 to w, h: how many, a hash, then
' the screen cleared
SUB look (w%, h%)
  s$ = " last" + STR$(POINT(0)) + STR$(POINT(1)): VIEW
  FOR y% = 0 TO h%: FOR x% = 0 TO w%
    p% = POINT(x%, y%)
    IF p% THEN c = c + 1: s& = (s& * 31 + p% + 7 * x% + 13 * y%) MOD 1000003
  NEXT: NEXT
  o$(n) = o$(n) + s$ + " n" + STR$(c) + STR$(s&): n = n + 1: CLS
END SUB
