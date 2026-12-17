' Sequential files: what is written, what is read, columns, WIDTH, places
DECLARE SUB show (f$)
OPEN "FTEXT.TMP" FOR OUTPUT AS #1
PRINT #1, "ab", "c"; TAB(20); "d"; SPC(2); "e"
PRINT #1, 1; -2; 3.5; USING "##.#"; 4; 5
WRITE #1, "q,r", 7, 1.5
PRINT #1, "x" + CHR$(9) + "y"; TAB(5); "z"
WIDTH #1, 20
PRINT #1, "abc", "def"
PRINT #1, "a"; TAB(30); "b"
CLOSE
show "FTEXT.TMP"
OPEN "I", 1, "FTEXT.TMP"
LINE INPUT #1, a$
INPUT #1, a, b, c, d
PRINT a; b; c; d; LOC(1); EOF(1)
INPUT #1, e
INPUT #1, a$, b, c
PRINT e; a$; b; c
CLOSE 1
OPEN "A", #1, "FTEXT.TMP"
PRINT #1, "last" + CHR$(26) + "unseen"
CLOSE
OPEN "FTEXT.TMP" FOR INPUT AS #1
WHILE NOT EOF(1): LINE INPUT #1, a$: n = n + 1: WEND
PRINT n; a$
SEEK #1, 1
PRINT INPUT$(2, #1); EOF(1)
CLOSE
OPEN "FTEXT.TMP" FOR APPEND AS #1       ' over the Control-Z
PRINT #1, "!"
CLOSE
' lines ended as DOS ends them, and a CR alone
OPEN "FTEXT.TMP" FOR OUTPUT AS #1
PRINT #1, "one" + CHR$(13) + CHR$(10) + "two" + CHR$(13) + "three"
CLOSE
OPEN "FTEXT.TMP" FOR INPUT AS #1
FOR i = 1 TO 3: LINE INPUT #1, a$: PRINT "<"; a$; ">"; : NEXT
PRINT EOF(1)
CLOSE
' a column is a byte, TAB and SPC go round at 255
OPEN "FTEXT.TMP" FOR OUTPUT AS #1
PRINT #1, "ab"; TAB(260); "c"; SPC(258); "d"
CLOSE
show "FTEXT.TMP"
OPEN "SCRN:" FOR OUTPUT AS #3
PRINT #3, "to the screen"; TAB(20); USING "#.##"; 2
WRITE #3, "w", 1
CLOSE
OPEN "NUL" FOR OUTPUT AS #3
PRINT #3, "nowhere"
CLOSE
KILL "FTEXT.TMP"
SYSTEM

SUB show (f$)
  OPEN f$ FOR INPUT AS #9
  WHILE NOT EOF(9)
    LINE INPUT #9, l$
    PRINT "["; l$; "]"
  WEND
  CLOSE #9
END SUB
