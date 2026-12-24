' Calls and elements 36 deep: a compiler that looks at an argument twice
' looks 2^36 times (s32-sbc did, until 2026-12-24).
DECLARE FUNCTION F (X)
DEF FNA (X) = X + 1
DIM A(10), B%(3, 3)
A(1) = 1: B%(1, 2) = 2
PRINT A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(A(1))))))))))))))))))))))))))))))))))))
PRINT B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, B%(1, 2))))))))))))))))))))))))))))))))))))
PRINT ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(ABS(-3))))))))))))))))))))))))))))))))))))
PRINT F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(F(0))))))))))))))))))))))))))))))))))))
PRINT FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(FNA(0))))))))))))))))))))))))))))))))))))
FUNCTION F (X)
  F = X + 1
END FUNCTION
