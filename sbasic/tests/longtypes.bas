' a LONG operand makes a floating result a DOUBLE, as in QBasic 1.1
DEFINT I
DIM a&(2)
i = 7: l& = 100007: s! = 1.5: a&(1) = l&
PRINT i / 3; l& / 3; l& / i; i / l&; l& / s!; s! * l& / 7
PRINT l& ^ .5; l& ^ 2; SQR(l&); SQR(i); LOG(l&); ATN(l&); -l& / 3
PRINT ABS(l&) / 3; INT(l&) / 3; CLNG(5) / 3; CINT(5) / 3; CSNG(l&) / 3
PRINT 100000 / 3; 1E5 / 3; 100000 * 1.1; (l& AND 7) / 3; l& MOD 10 / 3
PRINT i / i * l& / 3; a&(1) / 3
x = l& / 3: PRINT x
CONST c = 100007 / 3
PRINT c
PRINT CVD(MKD$(1# / 3)); CVD(MKD$(1D+200)); CVS(MKS$(1 / 3)); CVL(MKL$(7)) / 3
PRINT f(l&)
' files not open, and EOF of one open for output
ON ERROR GOTO bad
PRINT LOF(2)
PRINT LOC(2)
PRINT SEEK(2)
PRINT EOF(2)
OPEN "longtype.tmp" FOR OUTPUT AS #1
PRINT EOF(1)
CLOSE
KILL "longtype.tmp"
TRON: TROFF
END
bad: PRINT "<"; ERR; ">": RESUME NEXT
FUNCTION f (n&)
f = n& / 3 - 33335
END FUNCTION
