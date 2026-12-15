      PROGRAM LATED1
      INTEGER I
      REAL A(3)
      X = 1.0
      CALL SUB(3)
      CALL SUB(4)
      PRINT *, X + Y, A, K
      DATA Y /2.0/
      DATA A /1.0, 2.0, 3.0/, K /7/
      END
      SUBROUTINE SUB(N)
      INTEGER N
      CHARACTER*3 C
      INTEGER J(3)
      M = M + N
      PRINT *, M, C, (J(I), I = 1, 3)
   10 CONTINUE
      DATA M /100/, C /'ABC'/
      IF (N .GT. 3) GO TO 20
      DATA (J(I), I = 1, 3) /3*5/
   20 Z = 1.0
      DATA Z /9.0/
      END
