' VAL, held to QBasic 1.1; and a SINGLE expression printed as the SINGLE it
' is (3 ^ 20 is 3486784401, whose nearest SINGLE is 3486784512)
ON ERROR GOTO bad
FOR i = 1 TO 34
READ a$
PRINT "["; a$; "]"; VAL(a$)
NEXT
PRINT VAL("1") / 3; VAL("&H10") / 3
PRINT VAL("1" + CHR$(0) + "2"); VAL(STRING$(200, "0") + "12")
PRINT 3 ^ 20; STR$(3 ^ 20); 1.95 ^ 23.5
PRINT 2531597 / 4; 2231541 / 4; -2531597 / 4; 9999999.6#; 9999999.5
WRITE 3 ^ 20
END
bad: PRINT "<"; ERR; ">": RESUME NEXT
DATA 3486784401, 12abc, "  12 34", 1 2 3, 1E5, 1D5, 1e, 1E+, -.5, "- 5", --5, "", abc, &H1F
DATA &HFFFF, &HFFFFF, &O17, &17, &, &HZ, 1.2.3, 1E400, 123456789012345678, -&H10, & H10
DATA 1 E5, .E5, 0x10, INF, 1d308, &HFFFFFFFF, &O177777, +5, 1E-5
