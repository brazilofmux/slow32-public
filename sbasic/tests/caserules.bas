' CASE as QBasic has it: a value made the type of an INTEGER or LONG test,
' a CASE ELSE the end of the search, IS left out; and one-line IFs with
' nothing after THEN, ENDIF for END IF.
DIM i AS INTEGER, l AS LONG
i = 3: l = 3: x = 3
SELECT CASE i
CASE 2.5: PRINT "2.5"
CASE 3.4: PRINT "3.4"
CASE ELSE: PRINT "else"
END SELECT
SELECT CASE l + 0
CASE 2.6 TO 2.9: PRINT "range"
CASE ELSE: PRINT "else"
END SELECT
SELECT CASE i
CASE IS > 2.6: PRINT "above"
CASE ELSE: PRINT "not above"
END SELECT
SELECT CASE x
CASE 3.4: PRINT "3.4"
CASE 3: PRINT "3"
END SELECT
SELECT CASE ABS(i)
CASE 3.4: PRINT "3.4"
CASE ELSE: PRINT "else"
END SELECT
SELECT CASE i
CASE ELSE: PRINT "else first"
CASE 3: PRINT "never"
END SELECT
SELECT CASE i
CASE < 2, >= 5: PRINT "no"
CASE = 3: PRINT "equal"
END SELECT
ON ERROR GOTO oops
PRINT "over"
SELECT CASE i
CASE 40000: PRINT "never"
END SELECT
IF i = 3 THEN ELSE PRINT "never"
IF i = 4 THEN ELSE PRINT "else"
IF i = 4 THEN : ELSE : : PRINT "else": : PRINT "too"
IF i = 3 THEN IF x = 4 THEN ELSE PRINT "inner" ELSE PRINT "never"
IF i = 3 THEN
    PRINT "block"
ENDIF: PRINT "after"
END
oops: PRINT "error"; ERR: RESUME NEXT
