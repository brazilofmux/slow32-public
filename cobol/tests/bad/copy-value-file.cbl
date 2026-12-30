      *> An error found after the DATA DIVISION is read names the copybook
      *> its line is in, not the source or the copybook read last.
       identification division.
       program-id. badcvf.
       data division.
       working-storage section.
       copy "valfile.cpy".
       copy "valfile2.cpy".
       procedure division.
           stop run.
