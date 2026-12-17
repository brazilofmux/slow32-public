REM A function that calls itself without end: Out of stack space, in all three programs
DECLARE FUNCTION ping (n)
PRINT "start"
PRINT ping(1)
FUNCTION ping (n)
    ping = ping(n + 1) + 1
END FUNCTION
