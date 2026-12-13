      * Section segment numbers (Segmentation) are not supported: one
      * error naming them, not a cascade from the header misread or
      * from a PERFORM of the section.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. SEGNUM.
       PROCEDURE DIVISION.
       M SECTION.
           PERFORM S2.
           STOP RUN.
       S2 SECTION 60.
       P1.
           DISPLAY 'P1'.
