TRACE ON
DIM a(5)
FOR i = 1 TO 2
IF i = 1 THEN
x = x + i
ELSE
PRINT "e"
END IF
NEXT
WHILE x < 3
x = x + 1
WEND
DO
x = x + 1
LOOP UNTIL x > 4
SELECT CASE x
CASE 5: y = 1
END SELECT
GOSUB 10
S 3
IF x = 5 THEN a(1) = 3
a$ = "x" + STR$(x)
GOTO 20
10 z = 1
RETURN
20 READ q: PRINT q
DATA 5
SWAP x, z
END
SUB S (n)
n = n + 1
CONST k = 3
END SUB
