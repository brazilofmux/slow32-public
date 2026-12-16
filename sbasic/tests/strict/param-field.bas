REM a field of another type than the parameter: QB says Parameter type mismatch
TYPE t
l AS LONG
END TYPE
DIM r AS t
s r.l
SUB s (n%)
END SUB
