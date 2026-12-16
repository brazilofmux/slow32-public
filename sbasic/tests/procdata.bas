' DATA is the program's, in the text's order, a procedure's too; RESTORE
' names a label of any procedure's
DATA 1, 2
READ a, b, c: PRINT a; b; c
take: take
RESTORE inner: READ a: PRINT a
RESTORE: READ a: PRINT a
RESTORE last: READ a$: PRINT a$
PRINT total
SUB take
    DATA 3, 4
    IF 0 THEN
        DATA 5
    END IF
inner:
    DATA 6, 7
    READ x: PRINT "take"; x
END SUB
DATA 8
FUNCTION total
    RESTORE inner
    FOR i = 1 TO 3: READ x: t = t + x: NEXT
    total = t
last: DATA "end"
END FUNCTION
