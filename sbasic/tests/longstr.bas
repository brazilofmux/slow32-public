' strings to 32,767 characters (QBasic's errors: 6 for a count past an
' INTEGER, 5 for a string too long)
ON ERROR GOTO bad
a$ = STRING$(20000, "a")
PRINT LEN(a$); LEN(a$ + STRING$(12767, "b")); INSTR(a$ + "b", "b")
PRINT LEN(a$ + a$)
PRINT LEN(SPACE$(32768))
PRINT LEN(STRING$(40000, "x"))
PRINT SPC(32768);
PRINT TAB(40000);
PRINT "<"; SPC(163); ">"
PRINT ASC(STRING$(2, 300))
OPEN "longstr.tmp" FOR OUTPUT AS #1
PRINT #1, a$
PRINT #1, a$; ",z"
CLOSE
OPEN "longstr.tmp" FOR INPUT AS #1
LINE INPUT #1, b$
PRINT LEN(b$); b$ = a$
INPUT #1, c$, d$
PRINT LEN(c$); d$
CLOSE
KILL "longstr.tmp"
END
bad: PRINT "<"; ERR; ">": RESUME NEXT
