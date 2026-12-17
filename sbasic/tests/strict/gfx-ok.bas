' graphics statements QBasic loads
DIM a(255) AS LONG, b%(50), c(9)
IF 1 = 2 THEN
  PALETTE USING a
  PALETTE USING a(0)
  PALETTE USING b%(1)
  PAINT (1, 1), "ab", , CHR$(0)
  PAINT (1, 1), , 3
  PUT (1, 1), c, PSET
  GET STEP(1, 1)-STEP(2, 2), b%(2)
  VIEW (1, 1)-(9, 9), , 3
  LINE -STEP(1, 1), , BF, 5
  CIRCLE (1, 1), 2, , , , 3
  SCREEN , , 1, 0
END IF
SYSTEM
