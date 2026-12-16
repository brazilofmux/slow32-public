REM STATIC names of any type by AS
TYPE t
x AS INTEGER
END TYPE
SUB s
STATIC r AS t, f AS STRING * 3, n AS LONG
r.x = n
END SUB
