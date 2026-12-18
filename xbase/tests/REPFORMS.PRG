* test_report_forms: REPORT FORM and LABEL FORM beside their layout
* (test_dbase3_reports holds that to dBASE III's): TO FILE adds .txt and
* shows the report on the screen as well, NOCONSOLE does not; SET SAFETY
* asks before TO FILE writes over a file; HEADING takes an expression;
* SAMPLE's question; TEXT to the alternate file; LIST and DISPLAY FILES;
* a number too wide for its column, as STR() fits it -- a decimal dropped
* rounds a half to the even digit (dBASE III: 1234 3704 1235)
SET SAFETY ON
REPORT FORM REPF NOEJECT TO FILE REPOUT
? "-- again, NOCONSOLE: the question only"
REPORT FORM REPF NOEJECT NOCONSOLE TO FILE REPOUT
TYPE REPOUT.TXT
? "-- HEADING an expression, NEXT 1"
h = "Head"
GO TOP
REPORT FORM REPF HEADING h + "ing" NEXT 1 NOEJECT
? "-- SAMPLE"
LABEL FORM REPF SAMPLE
? "-- TEXT"
SET ALTERNATE TO REPALT
SET ALTERNATE ON
TEXT
  Two lines,
the first indented
ENDTEXT
SET ALTERNATE OFF
CLOSE ALTERNATE
TYPE REPALT.TXT
? "-- files"
LIST FILES LIKE REP*.TXT
DISPLAY FILES LIKE *.LBL
? STR(1234.5, 5, 1), STR(3703.5, 5, 1), STR(1234.5, 4)
ERASE REPOUT.TXT
ERASE REPALT.TXT
