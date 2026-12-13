      * a continued literal runs to column 72 whether or not the file
      * holds the blanks: neither line continued here does
       IDENTIFICATION DIVISION.
       PROGRAM-ID. LITPAD.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  A   PIC X(120) VALUE "ONE
      -    "TWO
      -    "THREE".
       PROCEDURE DIVISION.
       MAIN.
           DISPLAY "[" A(1:60) "]".
           DISPLAY "[" A(61:60) "]".
           STOP RUN.
