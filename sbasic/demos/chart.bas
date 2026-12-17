' A bar chart with its labels in the picture (attach a viewer: README.md)
SCREEN 12
COLOR 14
LOCATE 3, 5: PRINT "Sales by quarter"
LINE (28, 30)-(164, 49), 4, B
FOR i = 1 TO 4
    LINE (i * 60, 300 - i * 45)-(i * 60 + 40, 300), i + 1, BF
    LOCATE 20, i * 7.5 + 2: PRINT "Q"; LTRIM$(STR$(i));
NEXT
DO: LOOP WHILE INKEY$ = ""
