C     ';' between statements in fixed form (F90 3.3.2.4): what followed
C     the first ';' on a line was dropped without a word.
      PROGRAM FXSEMI
      PRINT *, 1; PRINT *, 2
      X = 3; PRINT *, X ;
   10 Y = 1;; Y = Y +
     1 4; PRINT *, Y  ! ; IN A COMMENT
      ; PRINT *, 'A;B'
      WRITE (*, 20)
   20 FORMAT (' ;;;')
      IF (Y .GT. 0.0) GO TO 30; PRINT *, 'NOT HERE'
   30 CONTINUE; PRINT *, 'THERE'
      STOP 0
      END
