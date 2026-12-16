' calls without CALL whose first argument is in parentheses, array
' parameters with a count of dimensions, and the ENDs and EXITs that
' leave whichever procedure they are in
DIM a(2)
x = 1: y = 2
add (x), y: PRINT x; y
add (x), (y): PRINT x; y
IF x THEN add (x + 1), y: PRINT y
join2 ("a"), "b"
fill a(), 2: PRINT a(1); a(2)
PRINT half(3)
early 1: early 0
SUB add (a, b)
    b = a + b: a = 0
END SUB
SUB join2 (a$, b$)
    PRINT a$ + b$
END SUB
SUB fill (z(1), n)
    FOR i = 1 TO n: z(i) = i * i: NEXT
END FUNCTION
FUNCTION half (n)
    half = n / 2
    IF n = 3 THEN EXIT SUB
    half = 9
END SUB
SUB early (n)
    IF n THEN EXIT FUNCTION
    PRINT "late"
END SUB
