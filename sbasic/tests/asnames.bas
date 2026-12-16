REM x AS a type is x with that type's suffix too, as in QBasic
DECLARE SUB bump (x AS INTEGER)
DECLARE SUB own (a)
DECLARE SUB own2 (a%)
DECLARE SUB fill (b() AS INTEGER)
DECLARE SUB keep ()
DECLARE SUB other ()
DECLARE SUB named ()
DIM SHARED a AS INTEGER
DIM SHARED l(3) AS LONG
DIM n AS INTEGER, s AS STRING, d AS DOUBLE, f AS STRING * 4
a% = 5: PRINT a; a%
s$ = "x": s = s + "y": PRINT s; s$
d# = 1 / 3#: PRINT d
f$ = "abcdef": PRINT f; LEN(f$)
bump a%: PRINT a
own 7.5
own2 8
DIM v(4) AS INTEGER
fill v%()
PRINT v(2); v%(2); UBOUND(v%)
v = 2.5: PRINT v
keep: keep
other
n = 1
named
PRINT n
READ n%, s$
PRINT n; s
DATA 12, word
FOR n = 1 TO 3: l&(n%) = n * 40000: NEXT n%
SWAP l(1), l&(3): PRINT l(1); l(2); l(3); n
DEF fnt (x AS INTEGER) = x% + x
PRINT fnt(3.6)
DIM t(2) AS STRING * 3
t$(1) = "pqrs": PRINT t(1); LEN(t$(1))
IF 0 THEN DIM z AS INTEGER
z = 2.5: PRINT z; z%
DEFLNG Z-W
y = 70000: PRINT y; LEN(y)
DEFINT G
DIM g AS SINGLE
g = 1.5: PRINT g!; g

SUB bump (x AS INTEGER)
x% = x% + 1: PRINT x; x%
END SUB

REM a parameter hides the shared name as it is written, no more
SUB own (a)
PRINT a; a%
END SUB

SUB own2 (a%)
PRINT a%; a
END SUB

SUB fill (b() AS INTEGER)
b%(2) = 9: b(2) = b(2) + b%(2)
END SUB

SUB keep
STATIC c AS INTEGER, m AS STRING
c% = c + 1: m$ = m + "k": PRINT c; m
END SUB

SUB other
REM n is the main program's, not shared: these are this SUB's
n = 2.5: n% = 4: PRINT n; n%
DIM s AS STRING
s$ = "q": PRINT s
END SUB

SUB named
SHARED n AS INTEGER
n% = n + 10: PRINT n
END SUB
