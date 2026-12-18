* oracle-skip: CONTROL6's procedures, not a program
PROCEDURE mk
CLOSE DATABASES
DBCREATE("sc", {{"N", "N", 3, 0}, {"S", "C", 5, 0}})
USE sc
FOR k = 1 TO 6
  APPEND BLANK
  REPLACE n WITH k, s WITH IIF(k % 2 = 0, "even", "odd")
NEXT
USE
RETURN

PROCEDURE eh
? "err", ERROR()
RETURN

PROCEDURE lvl3
PARAMETERS n
PRIVATE a, b, c
FOR a = 1 TO 1
  FOR b = 1 TO 1
    FOR c = 1 TO 1
      IF n < 30
        DO lvl3 WITH n + 1
      ELSE
        ? "deepest loops", n
      ENDIF
    NEXT
  NEXT
NEXT
RETURN

PROCEDURE seq
PARAMETERS n
BEGIN SEQUENCE
  IF n < 30
    DO seq WITH n + 1
  ELSE
    ? "deepest sequence", n
    BREAK
  ENDIF
  IF n % 10 = 0
    ? "not after break", n
  ENDIF
END SEQUENCE
RETURN
