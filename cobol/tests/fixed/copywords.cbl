      *> COPY REPLACING matches whole text-words (2023 7.2.3.4 rule 9):
      *> over line ends, comment lines, continued literals and words;
      *> a separator comma is a space; a number, a picture and a
      *> literal are each one word (from the cobc370 agent; cobol
      *> ISSUES-175).  No oracle: GnuCOBOL refuses the operand list.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COPYWORDS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 A PIC X(6) VALUE "a".
       01 B PIC X(6) VALUE "b".
       01 D PIC X(6) VALUE "d".
       01 E PIC X(6) VALUE "e".
       01 BANANA PIC X(6) VALUE "banana".
       01 H. 05 C PIC X VALUE "h".
       01 K. 05 C PIC X VALUE "k".
       01 TT VALUE "123". 05 T PIC X OCCURS 3.
       01 N PIC 99 VALUE 11.
       01 I PIC 9 VALUE 3.
       COPY copywrd2 REPLACING ==9.99== BY ==9.9== ==(5)== BY ==(3)==
           ==X== BY ==9==.
       PROCEDURE DIVISION.
       MAIN-PAR.
           COPY copywrd1 REPLACING ==A B== BY ==E D== C OF H BY C OF K
               T (1) BY T (I) 'IT''S' BY 'I''M' ==N = 1== BY ==N = 12==
               1 BY 2 A BY D.
           DISPLAY A.
           COPY copywrd1 REPLACING ==A, B== BY ==E==
               ==DISPLAY A C OF H== BY
               ==DISPLAY "joined over a comment line, replaced by a long
      -        "er one that will not fit in the line it came from" D A E
               B==.
           DISPLAY Z1 " " Z2 " " Z3.
           STOP RUN.
