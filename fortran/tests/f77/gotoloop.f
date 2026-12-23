* A load is not hoisted over a store on the way into the loop: the
* K = 50 below is in no block of it (selfhost ISSUES-150; printed 3 3).
      PROGRAM P
      COMMON /C/ K
      INTEGER F
      WRITE(*,*) F(1,3), F(0,3)
      END
      INTEGER FUNCTION F(IC, N)
      COMMON /C/ K
      INTEGER X
      K = 1
      M = N
      X = 0
      IF (IC .EQ. 0) GOTO 10
      K = 50
   10 X = X + K
      M = M - 1
      IF (M .GT. 0) GOTO 10
      F = X
      END
