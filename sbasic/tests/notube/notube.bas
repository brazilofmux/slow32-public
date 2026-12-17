' With no tube (--deny tube) the graphics statements do nothing, and none
' is an error
DIM c(255) AS LONG
FOR i = 0 TO 255: c(i) = 65536 * INT(i / 4): NEXT
SCREEN 13
PALETTE USING c: PALETTE 1, 63: PSET (1, 1): LINE -(5, 5), 2, BF
VIEW (1, 1)-(50, 50), 1, 2: WINDOW (0, 0)-(1, 1): CIRCLE (9, 9), 3
PAINT (1, 1), "ab": DRAW "U5": GET (1, 1)-(5, 5), c: PUT (1, 1), c
SCREEN 7, , 1, 0: PCOPY 1, 0: SCREEN 0
PRINT POINT(1, 1); "done"
SYSTEM
