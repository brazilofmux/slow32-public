* Control: chapter 6 of the manual, each part held to dBASE III PLUS
* (FOR and SCAN to FoxPro 2.6, which have them)
* oracle-skip: dBASE III's LIST layout, error prompts and Ignore
SET PROCEDURE TO ctlproc
* -- w2
DO mk
USE sc
GO 2
SUM n WHILE n < 5 TO t
? t, RECNO()
GO 2
AVERAGE n WHILE n < 5 TO t
? t, RECNO()
GO 3
REPLACE s WITH "x" WHILE n < 5
GO 2
DELETE WHILE n < 4
GO 1
LIST
GO 1
RECALL WHILE n < 3
GO 1
LIST
? RECNO()
GO 2
LOCATE FOR n > 3 WHILE n < 5
? FOUND(), RECNO()
GO 2
LOCATE FOR n > 4 WHILE n < 5
? FOUND(), RECNO(), EOF()
GO 2
COPY TO sc2 WHILE n < 4
? RECNO()
USE sc2
LIST
USE sc
GO 5
DISPLAY WHILE n < 7
? RECNO(), EOF()
GO 4
COUNT FOR n > 100 WHILE n < 7 TO k
? k, RECNO(), EOF()
GO 2
REPLACE ALL n WITH n * 10 WHILE n < 4
GO 1
LIST
USE
* -- w5
DO mk
USE sc
GO 2
DELETE
LIST OFF
LIST n
LIST s, n
GO 2
DISPLAY
DISPLAY OFF
LIST n+1
LIST FOR n < 4 WHILE n < 3
GO 2
LIST FOR n > 3 WHILE n < 3
? RECNO()
USE
* -- w7
DO mk
USE sc
GO 2
LOCATE NEXT 2 FOR n > 100
? FOUND(), RECNO(), EOF()
GO 2
COUNT NEXT 2 TO k
? k, RECNO(), EOF()
GO 2
SUM n NEXT 2 TO k
? k, RECNO(), EOF()
GO 2
LIST NEXT 2
? RECNO(), EOF()
GO 2
COPY TO sc3 NEXT 2
? RECNO(), EOF()
GO 2
COPY TO sc4 WHILE n < 4 FOR n > 2
? RECNO(), EOF()
GO 2
REPLACE NEXT 2 s WITH "q"
? RECNO(), EOF()
GO 2
REPLACE s WITH "w" WHILE n < 4
? RECNO(), EOF()
GO 5
REPLACE REST s WITH "r"
? RECNO(), EOF()
GO 2
LOCATE FOR n > 4 WHILE n < 5
? FOUND(), RECNO(), EOF()
CONTINUE
? FOUND(), RECNO(), EOF()
GO 1
LIST
USE sc3
LIST
USE sc4
LIST
USE
* -- w8
DO mk
USE sc
GO 3
DELETE
GO 2
SORT ON s TO so1 WHILE n < 5 FOR n > 2
? RECNO(), EOF()
GO 2
SORT ON s TO so2 NEXT 3
? RECNO(), EOF()
GO 2
TOTAL ON s TO to1 WHILE n < 5
? RECNO(), EOF()
GO 2
TOTAL ON s TO to2 NEXT 3 FOR n > 2
? RECNO(), EOF()
USE so1
LIST
USE so2
LIST
USE to1
LIST
USE to2
LIST
COPY STRUCTURE TO ap
USE ap
APPEND FROM sc FOR n > 3
LIST
USE
* -- w9
DO mk
USE sc
k = 2
GO 3
LIST NEXT k
GO 2
LIST NEXT k + 1
GO 1
LIST RECORD k*2
USE
* -- a scope after the list; an empty table
DO mk
USE sc
GO 3
LIST n NEXT 2
GO 2
LIST n, s RECORD 4
LIST s ALL FOR n > 4
USE
USE sc
COPY STRUCTURE TO em
USE em
LIST
LIST n
DISPLAY
? "x", EOF(), RECNO()
USE
* -- nested DO CASE
x = 1
y = 2
DO CASE
CASE x = 1
  DO CASE
  CASE y = 1
    ? "y1"
  CASE y = 2
    ? "y2"
  ENDCASE
  ? "still x1"
CASE x = 1
  ? "x1 again"
OTHERWISE
  ? "other"
ENDCASE
x = 2
DO CASE
CASE x = 1
  DO CASE
  CASE y = 2
    ? "inner, wrong"
  ENDCASE
CASE x = 2
  ? "x2"
ENDCASE
DO CASE
CASE x = 2
  IF y = 2
    DO CASE
    CASE .F.
    OTHERWISE
      ? "inner other"
    ENDCASE
  ENDIF
  ? "after inner"
OTHERWISE
  ? "outer other, wrong"
ENDCASE
* -- conditions not logical, ON ERROR
ON ERROR DO eh
IF 1
  ? "then1"
ELSE
  ? "else1"
ENDIF
? "a"
n = 0
DO WHILE n
  n = n + 1
  ? "body"
  IF n > 2
    EXIT
  ENDIF
ENDDO
? "b", n
DO CASE
CASE 2
  ? "c2"
CASE .T.
  ? "ct"
ENDCASE
? "c"
ON ERROR
* -- breaks and loops leave IFs and DO CASEs
FOR i = 1 TO 40
  BEGIN SEQUENCE
    IF .T.
      DO CASE
      CASE .T.
        BREAK
      ENDCASE
    ENDIF
  END SEQUENCE
NEXT
? "breaks", i
j = 0
DO WHILE j < 40
  j = j + 1
  DO CASE
  CASE j > 0
    IF .T.
      LOOP
    ENDIF
  ENDCASE
ENDDO
DO CASE
CASE j = 40
  ? "after loops"
CASE .T.
  ? "wrong"
ENDCASE
* -- ELSEIF (Clipper's)
FOR i := 1 TO 5
  IF i = 1
    ?? "a"
  ELSEIF i = 2
    ?? "b"
  ELSEIF i = 3
    IF .F.
      ?? "x"
    ELSEIF .T.
      ?? "c"
    ENDIF
  ELSEIF i = 3
    ?? "wrong"
  ELSE
    ?? "d"
  ENDIF
NEXT
?
IF .F.
ELSEIF .F.
ENDIF
* -- loops and sequences nested through calls
DO lvl3 WITH 1
DO seq WITH 1
? "end"
