REM a DEF FN in its own body
DEF FNA (X)
IF X > 1 THEN FNA = FNA(X - 1)
END DEF
PRINT FNA(3)
