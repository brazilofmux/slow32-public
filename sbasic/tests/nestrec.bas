' records in records: stored, copied, passed, in arrays, in files
TYPE pt: x AS INTEGER: y AS SINGLE: END TYPE
TYPE segment
    a AS pt
    b AS pt
    n AS STRING * 4
END TYPE
TYPE drawing
    s AS segment
    t AS segment
    size AS DOUBLE
END TYPE
DECLARE SUB Move (p AS pt, dx!)
DECLARE SUB Countdown (s AS segment)
DECLARE SUB Each (v() AS segment)
DECLARE FUNCTION Area! (p AS pt)
DIM s AS segment, d AS drawing, v(3) AS segment, p AS pt
s.a.x = 3: s.a.y = 1.5: s.n = "abcdef"
s.b = s.a
s.a.x = 4
PRINT s.a.x; s.b.x; s.b.y; s.n; LEN(s); LEN(s.b); LEN(d)
d.t = s: d.s = d.t: d.t.b.x = 9
PRINT d.s.b.x; d.t.b.x; d.s.n
Move s.b, 10: PRINT s.b.x; Area(s.b); Area(d.s.a)
Countdown s: PRINT s.a.x; s.b.x
FOR i = 1 TO 3
    v(i).a.x = i: v(i).n = CHR$(64 + i)
NEXT
v(1).b = v(3).a: v(2) = v(1): v(1).a.x = 99
PRINT v(1).b.x; v(2).a.x; v(2).b.x; v(2).n
Each v(): PRINT v(2).b.y
SWAP v(1), v(3): PRINT v(1).a.x; v(3).a.x
SWAP v(1).a, v(3).b: PRINT v(1).a.x; v(3).b.x
p.x = 2: PRINT v(p.x).n
OPEN "nestrec.tmp" FOR RANDOM AS #1 LEN = LEN(v(1))
FOR i = 1 TO 3: PUT #1, i, v(i): NEXT
GET #1, 2, v(3): PRINT v(3).b.x; v(3).n; LOF(1)
CLOSE #1: KILL "nestrec.tmp"
ERASE v: PRINT v(1).a.x; ASC(v(1).n)
END
SUB Countdown (s AS segment)
s.a.x = s.a.x - 1: s.b.x = s.b.x + 10
IF s.a.x > 0 THEN Countdown s
END SUB
SUB Each (v() AS segment)
v(2).b.y = 1.5: Move v(2).b, 1: v(2).b.y = v(2).b.y * v(2).b.x
END SUB
FUNCTION Area! (p AS pt)
Area! = p.x * p.y
END FUNCTION
SUB Move (p AS pt, dx!)
p.x = p.x + dx!
END SUB
