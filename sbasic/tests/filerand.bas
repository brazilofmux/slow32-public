' RANDOM and BINARY files: records, places, strings, EOF
TYPE rec
  n AS INTEGER
  s AS STRING * 5
END TYPE
DIM r AS rec, i AS INTEGER, u AS LONG, f AS STRING * 3
OPEN "FRAND.TMP" FOR RANDOM AS #1 LEN = 10
r.n = 1: r.s = "one": PUT #1, , r
r.n = 2: r.s = "two": PUT #1, , r
PRINT LOC(1); SEEK(1); LOF(1)
a$ = "hello": PUT #1, 5, a$
b$ = "": GET #1, 5, b$: PRINT b$; LEN(b$)
r.n = 0: GET #1, 2, r: PRINT r.n; r.s
SEEK #1, 1: GET #1, , r: PRINT r.n; r.s; SEEK(1); EOF(1)
GET #1, 9, i: PRINT i; EOF(1): SEEK #1, 1: PRINT EOF(1)
f = "xyz": PUT #1, 3, f: GET #1, 3, f: PRINT f; LOF(1)
CLOSE
OPEN "FRAND.TMP" FOR BINARY AS #1
PRINT LOF(1); INPUT$(1, 1) = CHR$(1); LOC(1); SEEK(1)
a$ = "..": GET #1, 41, a$: PRINT CVI(a$)
a$ = SPACE$(9): GET #1, 44, a$: PRINT LEN(a$); EOF(1); LEFT$(a$, 3); ASC(MID$(a$, 5))
u = 70000: PUT #1, 61, u: u = 0: GET #1, 61, u: PRINT u; LOF(1)
SEEK #1, 61: n = 0
WHILE NOT EOF(1): c$ = INPUT$(1, 1): n = n + LEN(c$): WEND
PRINT n
CLOSE
' the record buffer: FIELD, LSET, RSET, MID$, PRINT # and INPUT #
OPEN "R", #1, "FRAND.TMP", 12
FIELD #1, 4 AS k$, 8 AS t$
FIELD #1, 2 AS k1$, 2 AS k2$
LSET k$ = "ab": RSET t$ = "right": c$ = t$: PUT #1, 1
LSET k1$ = MKI$(513): LSET t$ = MKD$(2.5): MID$(t$, 1) = MKD$(3.5): PUT #1
PRINT c$; "|"; CVI(k$); CVD(t$); ASC(k2$)
GET #1, 1: PRINT k$; "|"; t$; "|"; k2$; "|"; LEN(c$ + k$)
CALL change(k$): PRINT k$; "|"; k1$
k$ = "mine": GET #1, 2: PRINT k$; CVI(k1$); LOC(1)
PRINT #1, "a,b": PUT #1, 3: GET #1, 3: INPUT #1, x$, y$: PRINT x$; y$
WRITE #1, 1, 2: PUT #1, 4: GET #1, 4: LINE INPUT #1, x$: PRINT x$; "|"
CLOSE
PRINT LEN(t$); k$
KILL "FRAND.TMP"
SYSTEM

SUB change (x$)
  LSET x$ = "!"
END SUB
