' Where RESUME NEXT goes (each probed on QBasic 1.1): past END SELECT from
' SELECT CASE's value, into a CASE's own body from its test, past the jump
' of IF c THEN 100; RESUME 0 is RESUME
ON ERROR GOTO h
SELECT CASE 1 \ z
CASE 0: PRINT "zero"
CASE ELSE: PRINT "else"
END SELECT
PRINT "after the value"
FOR i = 1 TO 4
  SELECT CASE 5
  CASE 1
    PRINT "one"
  CASE IS > i \ z
    PRINT "its own body"; i
  CASE 5
    PRINT "five"
  END SELECT
NEXT
SELECT CASE LEFT$("a", -1)
CASE ""
  PRINT "empty"
END SELECT
SELECT CASE 5
CASE 1, 2
  PRINT "a"
CASE 3 TO 1 \ z, 5
  PRINT "b"
CASE 5
  PRINT "c"
END SELECT
DIM k AS INTEGER
SELECT CASE k
CASE 1: PRINT "one"
CASE 40000: PRINT "too large for k"
END SELECT
IF 1 \ z THEN 100
PRINT "not 100"
IF 1 \ z THEN 100 ELSE PRINT "e"
IF 1 \ z THEN 100: PRINT "q"
IF 1 \ z GOTO 100
IF 0 THEN 100 ELSE IF 1 \ z THEN 100 ELSE PRINT "e"
IF 1 \ z THEN PRINT "the THEN part" ELSE PRINT "e"
IF 1 \ z THEN GOTO 90
PRINT "wrong"
90 PRINT "THEN GOTO is a statement"
ON ERROR GOTO h2
PRINT 6 \ y
insub
SYSTEM
100 PRINT "wrong: 100"
SYSTEM
h: PRINT "E"; ERR; : RESUME NEXT
h2: IF y = 0 THEN y = 2: RESUME 0
RESUME NEXT
SUB insub
  SELECT CASE 1 \ w
  CASE 0: PRINT "wrong"
  END SELECT
  PRINT "sub: after"
  SELECT CASE 1
  CASE 2: PRINT "wrong"
  CASE VAL("1") \ w2: PRINT "its own"
  CASE 1: PRINT "wrong"
  END SELECT
END SUB
