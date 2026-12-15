C     A CONSTANT'S SUBSTRING (F90 R609); A(2:N) = A(1:N-1) SHIFTS
      PROGRAM CSTSUB
      REAL A(5)
      INTEGER N
      LOGICAL L
      DATA A /1.0, 2.0, 3.0, 4.0, 5.0/
      N = 5
      A(2:N) = A(1:N-1)
      L = 1 < 2 .AND. 2 >= 2 .AND. 3 /= 4
      PRINT *, A, L, 'ABCDE'(2:3)
      CALL DIGIT(7)
      END
      SUBROUTINE DIGIT(K)
      PRINT *, '0123456789'(K+1:K+1), '0123456789'(K+1:)
      END
