*> An alphanumeric item of more digits than a binary receiver's picture:
*> the picture's low digits, as if the sender were an unsigned integer
*> (X3.23-1985 IV-16, VI-105); GnuCOBOL and IBM keep the low 16 bits.
IDENTIFICATION DIVISION.
PROGRAM-ID. movealnumbin.
DATA DIVISION.
WORKING-STORAGE SECTION.
01  X8 PIC X(8) VALUE '00127384'.
01  N8 PIC 9(8) VALUE 00127384.
01  TB.
    05  B4 PIC S9(4) COMP OCCURS 2 VALUE 0.
01  I PIC 9 VALUE 2.
PROCEDURE DIVISION.
    MOVE X8 TO B4 (1).
    DISPLAY B4 (1).
    MOVE X8 TO B4 (I).
    DISPLAY B4 (I).
    MOVE N8 TO B4 (1).
    DISPLAY B4 (1).
    STOP RUN.
