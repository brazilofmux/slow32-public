TYPE pr
x AS INTEGER
y AS SINGLE
END TYPE
TYPE sg
a AS pr
n AS STRING * 4
END TYPE
DIM r AS pr, s AS sg
s.a = r: r = s.a: s.a.x = r.x: LSET s = r: PRINT s.a.x%; s.a.y!
CALL t(s.a, s.a.y)
SUB t (p AS pr, v!)
p.x = v!
END SUB
