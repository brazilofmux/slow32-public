' USING after other items, and its format an expression, as QBasic 1.1
a$ = "##": n = 5
PRINT "x"; USING "##"; 5; 6
PRINT 1, 2; USING "##"; 5; 6;
PRINT 3
PRINT "x" USING "##"; 5
PRINT "x"; TAB(9); USING "##.#"; n; n / 3
PRINT , USING a$ + ".##"; n
PRINT USING "#" + a$; n
PRINT USING a$; n,
PRINT "z"
OPEN "using3.tmp" FOR OUTPUT AS #1
PRINT #1, "a"; USING "##"; n
PRINT #1, USING "##" + "#"; n; n
CLOSE
OPEN "using3.tmp" FOR INPUT AS #1
DO UNTIL EOF(1): LINE INPUT #1, l$: PRINT "["; l$; "]": LOOP
CLOSE
KILL "using3.tmp"
ON ERROR GOTO bad
PRINT "p"; USING ""; 1
PRINT "q"; USING "##"; "s"
PRINT "r"; USING "##";
PRINT "|"
END
bad: PRINT "<"; ERR; ">": RESUME NEXT
