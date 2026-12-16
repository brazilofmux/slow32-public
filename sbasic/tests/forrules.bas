' FOR as QBasic runs it: start, limit and step made the counter's type
' before it is set; NEXT looking at the sum before a SINGLE rounds it; each
' NEXT its own FOR's, whatever left a loop before its end.
DIM i AS INTEGER, l AS LONG
FOR i = 1 TO 3.5: PRINT i;: NEXT: PRINT i
FOR i = 1 TO 5 STEP 1.5: PRINT i;: NEXT: PRINT i
FOR l = 1 TO 3.5 STEP .6: PRINT l;: NEXT: PRINT l
FOR x = 0 TO 1 STEP .2: PRINT x;: NEXT: PRINT x
FOR x = 0 TO 1 STEP .1: PRINT x;: NEXT: PRINT x
FOR x = 1 TO 1.5 STEP .1: PRINT x;: NEXT: PRINT x
FOR x = 0 TO -.5 STEP -.1: PRINT x;: NEXT: PRINT x
FOR x = 0 TO .3# STEP .1#: PRINT x;: NEXT: PRINT x
FOR x# = 0 TO 1 STEP .1#: PRINT x#;: NEXT: PRINT x#
FOR x# = 0 TO .5 STEP .1: PRINT x#;: NEXT: PRINT x#
PRINT tally(0, 1, .2); tally(0, 1.5, .3); tally(100, 100.2, .1)
' a GOSUB that returns from inside its loop
FOR i = 1 TO 3
    GOSUB inner
NEXT
PRINT "out"; i
' the loop over, and its body entered again
n = 0
FOR k = 1 TO 4
body: PRINT k;
NEXT
PRINT "out"; k
n = n + 1: k = 2: IF n < 3 THEN GOTO body
' a limit and a step out of range leave the counter alone
ON ERROR GOTO oops
i = 5
FOR i = 1 TO 40000: PRINT "in"; i: NEXT
PRINT "past"; i
i = 5
FOR i = 1 TO 3 STEP 40000: PRINT "in"; i: NEXT
PRINT "past"; i
PRINT "a": ON -1 GOTO never
PRINT "b": ON 256 GOSUB never
PRINT "c": ON 255 GOTO never
PRINT "d"
never: END
inner: FOR j = 1 TO 5
    IF j = 3 THEN RETURN
    PRINT i; j;
NEXT
RETURN
oops: PRINT " error"; ERR; i
RESUME NEXT

FUNCTION tally (a, b, s)
    c = 0
    FOR v = a TO b STEP s
        c = c + 1
    NEXT
    tally = c
END FUNCTION
