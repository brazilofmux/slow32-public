REM a DECLARE of another TYPE: QB says Parameter type mismatch
TYPE t
x AS INTEGER
END TYPE
TYPE u
x AS INTEGER
END TYPE
DECLARE SUB s (a AS t)
SUB s (a AS u)
END SUB
