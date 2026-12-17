' What INPUT takes for a number (blanks nowhere count, &H and &O, one type
' suffix, a number too large says Overflow and asks again), INPUT's and LINE
' INPUT's ; that keeps the cursor on the line, the line echoed, and Enter as
' INPUT$ has it.  Held to QBasic 1.1 (its screen, with the same keys).
DEFINT I-N
FOR i = 1 TO 13: INPUT n: PRINT n; : NEXT: PRINT
FOR i = 1 TO 9: INPUT x: PRINT x; : NEXT: PRINT
INPUT "two", a&, b$: PRINT a&; b$
INPUT ; "stay"; n: PRINT "<"; n; POS(0); CSRLIN
LINE INPUT ; "line: "; c$: PRINT "<"; c$; ">"
LINE INPUT c$: PRINT LEN(c$); CSRLIN
k$ = INPUT$(4)
FOR i = 1 TO 4: PRINT ASC(MID$(k$, i)); : NEXT: PRINT
