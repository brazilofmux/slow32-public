       IDENTIFICATION DIVISION.
       PROGRAM-ID. MAIN.
      * A program named MAIN: its symbol was main, which the executable's
      * own entry already is, and the assembler refused the duplicate
      * label.  Its symbol is main.cob now (call.h link_name).  Found
      * writing the COBOL manual, chapter 3.
       PROCEDURE DIVISION.
           CALL 'KEEPS'. CALL 'KEEPS'.
           CALL 'FRESH'. CALL 'FRESH'.
           STOP RUN.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. KEEPS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  N               PIC 9 VALUE 0.
       PROCEDURE DIVISION.
           ADD 1 TO N.
           DISPLAY 'KEEPS ' N.
       END PROGRAM KEEPS.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. FRESH IS INITIAL.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  N               PIC 9 VALUE 0.
       PROCEDURE DIVISION.
           ADD 1 TO N.
           DISPLAY 'FRESH ' N.
       END PROGRAM FRESH.
       END PROGRAM MAIN.
