' Out of memory (error 7): strings, REDIM, records -- and what is left then
'$DYNAMIC
TYPE rec
    a AS DOUBLE
    b AS STRING * 200
END TYPE
DIM n AS LONG
ON ERROR GOTO handler
DIM t$(2000)
s$ = SPACE$(30000)
failed = 0
FOR i = 1 TO 2000
    t$(i) = s$ + "x"
    IF failed THEN EXIT FOR
NEXT i
PRINT i > 400; LEN(t$(1)); LEN(t$(i))
failed = 0
FOR j = 1 TO 2000
    u$ = STRING$(30000, "u")
    t$(i + j) = u$
    MID$(t$(i + j), 1) = "v"
    IF failed THEN EXIT FOR
NEXT j
PRINT LEN(t$(i + j + 1))
ERASE t$
REDIM a(1000)
a(5) = 7
n = 90000000
REDIM a(n)
PRINT a(5)
REDIM a(10)
a(5) = 8
PRINT a(5)
REDIM c(65535, 65534)
n = 400000
REDIM b$(n)
REDIM b$(10)
b$(3) = "k"
PRINT b$(3)
n = 100000
REDIM x(n) AS rec
REDIM y(10) AS rec
y(3).b = "l"
PRINT RTRIM$(y(3).b)
END
handler:
failed = 1
PRINT "error"; ERR
RESUME NEXT
