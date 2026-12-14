       IDENTIFICATION DIVISION.
      * A separate program is the symbol of its name in C's namespace:
      * one named like a function of the run-time libraries failed to
      * link (TRUNC, TIME) or replaced it for the whole run (GETENV,
      * which libcob itself calls at start-up).  cobol ISSUES-139.
       PROGRAM-ID. GETENV.
       PROCEDURE DIVISION.
           DISPLAY 'NEVER'.
           GOBACK.
