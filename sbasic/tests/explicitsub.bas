REM OPTION EXPLICIT, a name misspelled that is only read: told before anything runs
OPTION EXPLICIT
DECLARE SUB add (n)
DIM total
PRINT "never printed"
add 3
SUB add (n)
    SHARED total
    total = totl + n
END SUB
