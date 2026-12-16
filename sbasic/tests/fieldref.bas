' a record's field passed to a procedure is passed by reference; a
' STRING * n, an element and an element's field are copied in and back,
' the last argument first
TYPE rec
    i AS INTEGER
    l AS LONG
    f AS SINGLE
    d AS DOUBLE
    s AS STRING * 4
END TYPE
DIM r AS rec, a(3) AS rec, e(3), fs AS STRING * 3
r.i = 1: r.l = 70000: r.f = .5: r.d = .1: r.s = "ab"
bumpi r.i: bumpi r.i: PRINT r.i
bumpl r.l: bumpf r.f: bumpd r.d: PRINT r.l; r.f; r.d
tails r.s: PRINT r.s; "]"
bumpi (r.i): PRINT r.i
bumpi a(2).i: bumpf a(2).f: bumpd a(2).d: tails a(2).s
PRINT a(2).i; a(2).f; a(2).d; a(2).s; "]"
whole a(3): PRINT a(3).i; a(3).d
PRINT twice(r.i); r.i
both r, r.i: PRINT r.i
e(1) = 1: three e(1), e(1), e(1): PRINT e(1)
fs = "ab": tails fs: PRINT fs; "]"
pair r.l, r.l: PRINT r.l
SUB bumpi (n%)
    n% = n% + 1
END SUB
SUB bumpl (n&)
    n& = n& * 10
END SUB
SUB bumpf (x)
    x = x + .25
END SUB
SUB bumpd (x#)
    x# = x# + 1 / 4
END SUB
SUB tails (t$)
    t$ = RIGHT$(t$, 2) + "xyz"
END SUB
SUB whole (q AS rec)
    bumpi q.i: bumpi q.i: bumpd q.d
END SUB
FUNCTION twice (n%)
    twice = n% * 2
    n% = n% + 100
END FUNCTION
SUB both (q AS rec, n%)
    q.i = 10: PRINT n%;
    n% = n% + 1: PRINT q.i
END SUB
SUB three (x, y, z)
    x = 5: y = 6: z = 7: PRINT x; y; z
END SUB
SUB pair (a&, b&)
    a& = 5: PRINT b&: b& = 6: PRINT a&
END SUB
