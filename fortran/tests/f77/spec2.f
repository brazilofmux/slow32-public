C     PARAMETER with //, SAVE of a block, DATA beside BLOCK DATA
      PROGRAM SPEC2
      CHARACTER*(*) A, B
      PARAMETER (A = 'AB', B = A // 'CD' // A)
      CHARACTER*8 C
      LOGICAL L
      COMMON /BLK/ X, Y
      DATA C /B/, L /.TRUE./
      CALL BUMP
      CALL BUMP
      PRINT *, C, LEN(B), L, X, Y
      END
      SUBROUTINE BUMP
      COMMON /BLK/ X, Y
      SAVE /BLK/
      X = X + 1.0
      END
      BLOCK DATA
      COMMON /BLK/ X, Y
      DATA X, Y /10.0, 20.0/
      END
