       IDENTIFICATION DIVISION.
      * Paragraph-names shared by sections (cobol ISSUES-181): PERFORM,
      * GO TO DEPENDING and ALTER of a qualified one, ALTER seen from
      * inside its section, an ALTERed paragraph named by digits, and a
      * paragraph with the name of an altered one that is not altered;
      * and UNSTRING's COUNT IN, left as it was when its receiver is
      * not reached.
      * No oracle: GnuCOBOL refuses a qualified name of digits, 7 OF A-S.
       PROGRAM-ID. ALTERQUAL.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  N    PIC 9     VALUE 2.
       01  S    PIC X(9)  VALUE "ab,cde,f".
       01  A    PIC X(4).
       01  B    PIC X(4).
       01  CA   PIC 99    VALUE 77.
       01  CB   PIC 99    VALUE 77.
       PROCEDURE DIVISION.
       MAIN SECTION.
       M1.
           PERFORM P1 OF A-S.
           PERFORM P1 IN B-S.
           PERFORM P1 OF A-S THRU P2 OF A-S.
           PERFORM LOC OF B-S.
           PERFORM SW OF A-S THRU P9 OF A-S.
           ALTER SW OF A-S TO PROCEED TO P9 OF A-S
                 7 OF A-S TO P9 IN A-S.
           PERFORM SW OF A-S THRU P9 OF A-S.
           PERFORM 7 OF A-S THRU P9 OF A-S.
           PERFORM SW OF B-S.
           PERFORM INNER OF B-S THRU P9 OF B-S.
           UNSTRING S DELIMITED BY "," INTO A COUNT CA B COUNT CB.
           DISPLAY A B CA CB.
           MOVE "x" TO S.
           UNSTRING S DELIMITED BY "," INTO A COUNT CA B COUNT CB.
           DISPLAY A B CA CB.
           GO TO P9 OF A-S P8 OF B-S DEPENDING ON N.
       A-S SECTION.
       P1.
           DISPLAY "A P1".
       P2.
           DISPLAY "A P2".
       SW.
           GO TO P3 OF A-S.
       7.
           GO TO P3.
       P3.
           DISPLAY "A P3".
       P9.
           DISPLAY "A P9".
       B-S SECTION.
       P1.
           DISPLAY "B P1".
       LOC.
           PERFORM P1.
       SW.
           DISPLAY "B SW, NOT ALTERED".
           DISPLAY "B SW, SECOND SENTENCE".
       INNER.
           ALTER GT TO P9.
       GT.
           GO TO P3.
       P3.
           DISPLAY "B P3".
       P9.
           DISPLAY "B P9".
       P8.
           DISPLAY "B P8".
           STOP RUN.
