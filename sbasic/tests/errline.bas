' the line an error that stops the program names is the statement's
' where it started: in a SUB's own text, not its CALL's; and one that was
' trapped leaves nothing behind
ON ERROR GOTO trouble
x = 1 / 0: PRINT "on"
try 0
ON ERROR GOTO 0
try 1
END

trouble:
PRINT "trapped"; ERR
RESUME NEXT

SUB try (n)
    DIM a(3)
    PRINT "try"; n
    IF n = 1 THEN
        PRINT "past the end:"
        DO
            i = i + 1
        LOOP WHILE pick(i, a()) = 0
    END IF
END SUB

FUNCTION pick (i, a())
    pick = 5
    PRINT i: pick = a(i)
END FUNCTION
