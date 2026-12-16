' Operators as QBasic has them: NOT as an operand, comparisons spaced and
' reversed, the LONG that \ MOD and the logical ones make of a float,
' 0 / 0, -32768 \ -1 and powers past the range.
ON ERROR GOTO oops
DIM i AS INTEGER, k AS INTEGER, m AS INTEGER, z AS INTEGER
DIM h AS SINGLE, d AS DOUBLE, p AS DOUBLE, l AS LONG
i = 7: k = -32768: m = -1: h = 7.7: d = 7.7: p = 1D+200: l = -2147483647 - 1
PRINT 2 * NOT 3 + 1; 2 + NOT 3 * 2; 2 ^ NOT 1 + 1; 5 = NOT 5 = 5
PRINT - NOT 5 + 2; 3 * - NOT 4; 3 ^ - NOT 1; 2 * NOT 3 AND 6
PRINT 2 ^ -2 ^ 3; 2 ^ +2 ^ 3; 2 ^ - -2 ^ 3; 2 ^ 3 ^ -1 ^ 2; 2 ^ -1 * 4
PRINT 2 =< 3; 2 => 3; 2 >< 3; 2 < > 3; 2 > = 3; 2 < = 3
PRINT (h \ 1) * 20000; (h MOD 10) * 20000; (i AND 7!) * 20000
PRINT (NOT h) * 20000; (d XOR i) * 20000; (i IMP 4!) * 20000
PRINT (h \ 1) / 3; (i AND 7) / 3
PRINT 32767 \ 1! + 1; k \ -1&; k MOD -1&; l \ -1; l MOD -1
PRINT 1; (i AND 7) * 20000
PRINT 2; k \ m
PRINT 3; k MOD m
PRINT 4; z / z
PRINT 5; i / z
PRINT 6; h / z
PRINT 7; 0! / h
PRINT 8; i ^ 46341 > 1
PRINT 9; p ^ 2 > 1
PRINT 10; m ^ 32767; m ^ 1E+10
PRINT 11; m ^ 1E+20
PRINT 12; 1 / 3 ^ 32767
PRINT 13; 3 ^ -32767
SELECT CASE i
CASE IS = < 6: PRINT "low"
CASE IS > = 7: PRINT "high"
END SELECT
PRINT scaled&(7.7)
END
oops: PRINT " error"; ERR
RESUME NEXT

FUNCTION scaled& (x)
    scaled& = (x \ 1) * 20000 + (NOT x) + x / 1
END FUNCTION
