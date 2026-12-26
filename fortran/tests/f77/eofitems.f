C     The end of a file met partway through a READ's list, or at its
C     start: END= is taken, IOSTAT= is -1, and what was not reached
C     keeps its value.  ioerr.f90 has the internal files.
      PROGRAM EOFITM
      INTEGER A(5)
      REAL X
      CHARACTER*4 C
      DATA A /5*-9/
      OPEN (11, STATUS='SCRATCH')
      WRITE (11,10) 3, 4
   10 FORMAT (I5)
      REWIND 11
      K = -9
      READ (11,*,END=20) I, J, K
      STOP 1
   20 PRINT *, 'LIST', I, J, K
C     format reversion takes the next record, and a slash does
      REWIND 11
      READ (11,10,END=30) I, J, K
      STOP 2
   30 PRINT *, 'REVERT', I, J, K
      REWIND 11
      READ (11,35,END=40) I, J, K
   35 FORMAT (I5/I5/I5)
      STOP 3
   40 PRINT *, 'SLASH', I, J, K
C     an implied DO whose count the READ itself takes
      REWIND 11
      READ (11,*,END=50) N, (A(I), I=1,N)
      STOP 4
   50 PRINT *, 'LOOP', N, A
C     IOSTAT= alone, within the list and at the start of the statement
      REWIND 11
      X = -9.0
      C = 'KEPT'
      READ (11,*,IOSTAT=IOS) I, J, X, C
      PRINT *, 'IOSTAT', IOS, I, J, X, C
      IF (IOS .NE. -1) STOP 5
      REWIND 11
      L = 0
   60 READ (11,10,IOSTAT=IOS) I
      IF (IOS .EQ. 0) THEN
         L = L + I
         GO TO 60
      END IF
      PRINT *, 'SUM', L, I, IOS
      IF (L .NE. 7) STOP 6
C     ERR= is not taken by the end of a file
      REWIND 11
      READ (11,10,ERR=95,IOSTAT=IOS) I, J, K
      PRINT *, 'NOT ERR', IOS, K
C     unformatted
      OPEN (12, STATUS='SCRATCH', FORM='UNFORMATTED')
      WRITE (12) 8
      REWIND 12
      READ (12,IOSTAT=IOS) I
      PRINT *, 'UNF', IOS, I
      READ (12,IOSTAT=IOS) I
      PRINT *, 'UNF', IOS, I
      IF (IOS .NE. -1) STOP 7
C     a READ that has all it asks for goes on
      REWIND 11
      READ (11,*,END=95,IOSTAT=IOS) I, J
      PRINT *, 'FULL', IOS, I, J
      STOP 0
   95 STOP 8
      END
