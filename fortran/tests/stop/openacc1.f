      CHARACTER*6 A
      A = 'STREAM'
      PRINT *, 'before'
      OPEN (10, STATUS='SCRATCH', ACCESS=A)
      PRINT *, 'after'
      END
