REM INPUT #'s fields, as QBasic reads them
OPEN "infield.tmp" FOR OUTPUT AS #1
PRINT #1, 5; 6
PRINT #1, "7 , 8"
PRINT #1, ""
PRINT #1, "9,,10"
PRINT #1, "1.5D2 &HF -2"
PRINT #1, "3 word"
PRINT #1, "4 "; CHR$(34); "q,r"; CHR$(34); " ,  "; CHR$(34); "s"; CHR$(34)
PRINT #1, "x y  ,  z  "
PRINT #1, ""
PRINT #1, "ab"; CHR$(34); "c"; CHR$(34)
PRINT #1, CHR$(34); "d"; CHR$(34); "e"
PRINT #1, "11"; CHR$(13); CHR$(10); "12";
CLOSE
OPEN "infield.tmp" FOR INPUT AS #1
INPUT #1, a, b: PRINT a; b
INPUT #1, a, b: PRINT a; b
INPUT #1, a: PRINT a
INPUT #1, a, b, c: PRINT a; b; c
INPUT #1, a, b%, c: PRINT a; b%; c
INPUT #1, a, a$: PRINT a; "["; a$; "]"
INPUT #1, a, a$, b$: PRINT a; "["; a$; "]["; b$; "]"
INPUT #1, a$, b$: PRINT "["; a$; "]["; b$; "]"
INPUT #1, a$: PRINT "["; a$; "]"
INPUT #1, a$: PRINT "["; a$; "]"
INPUT #1, a$, b$: PRINT "["; a$; "]["; b$; "]"
INPUT #1, a, b: PRINT a; b; EOF(1)
CLOSE
KILL "infield.tmp"
