DECLARE SUB p ()
' Lists longer than 16 names, and a NEXT of more than 8 (each was cut short once)
FOR x = 1 TO 20 STEP 19
    ON x GOTO 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20
    PRINT "fell"
1   PRINT "first"
    GOTO 50
20  PRINT "twentieth"
50 NEXT x
a19 = 7: CALL p: CALL p
REDIM k0(2), k1(2), k2(2), k3(2), k4(2), k5(2), k6(2), k7(2), k8(2), k9(2)
ERASE k0, k1, k2, k3, k4, k5, k6, k7, k8, k9
REDIM k9(5)
PRINT UBOUND(k9)
FOR i0 = 1 TO 1
FOR i1 = 1 TO 1
FOR i2 = 1 TO 1
FOR i3 = 1 TO 1
FOR i4 = 1 TO 1
FOR i5 = 1 TO 1
FOR i6 = 1 TO 1
FOR i7 = 1 TO 1
FOR i8 = 1 TO 1
FOR i9 = 1 TO 1
FOR i10 = 1 TO 1
FOR i11 = 1 TO 1
    n = n + 1
NEXT i11, i10, i9, i8, i7, i6, i5, i4, i3, i2, i1, i0
PRINT n
GOSUB 60
PRINT "back"
END
2 PRINT "label"; 2: END
3 PRINT "label"; 3: END
4 PRINT "label"; 4: END
5 PRINT "label"; 5: END
6 PRINT "label"; 6: END
7 PRINT "label"; 7: END
8 PRINT "label"; 8: END
9 PRINT "label"; 9: END
10 PRINT "label"; 10: END
11 PRINT "label"; 11: END
12 PRINT "label"; 12: END
13 PRINT "label"; 13: END
14 PRINT "label"; 14: END
15 PRINT "label"; 15: END
16 PRINT "label"; 16: END
17 PRINT "label"; 17: END
18 PRINT "label"; 18: END
19 PRINT "label"; 19: END
60 RETURN

SUB p
    SHARED a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19
    STATIC s0 AS LONG, s1 AS LONG, s2 AS LONG, s3 AS LONG, s4 AS LONG, s5 AS LONG, s6 AS LONG, s7 AS LONG, s8 AS LONG, s9 AS LONG, s10 AS LONG, s11 AS LONG, s12 AS LONG, s13 AS LONG, s14 AS LONG, s15 AS LONG, s16 AS LONG, s17 AS LONG, s18 AS LONG, s19 AS LONG
    s19 = s19 + 100000
    PRINT a19; s19
END SUB
