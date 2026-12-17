REM An EXIT DO in no DO is told when the program is loaded
PRINT "never printed"
FOR i = 1 TO 2
    EXIT DO
NEXT i
