C     ANOTHER ENTRY'S NAME IS THE RESULT VARIABLE (15.7.3)
      PROGRAM ENTRES
      INTEGER N1, N2, K
      PRINT *, N1(3), N1(7), N2(5)
      END
      INTEGER FUNCTION N1(A)
      INTEGER A, B, N2
      N1 = A
      IF (A .GT. 5) RETURN
      GO TO 10
      ENTRY N2(B)
      N2 = B
   10 N2 = N2 * 2
      END
