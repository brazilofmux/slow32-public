' what QBasic reads in a program's text: continued lines, comments,
' names, numbers, labels after a line number
PRINT 1 + _ ' a comment after the _, or any text
  2
x = 3 + _ 99
    4
PRINT x
abc_
 = 5: PRINT abc
IF 0 THEN REM the whole IF
PRINT "after it"
IF 1 THEN PRINT "yes" ELSE REM no
DIM a[3]
a[2] = 6: PRINT a(2); MID$["abc", 2]
PRINT &17; &O17; &HF; &177777; &200000&
PRINT 2E+; 3D-; 4E1
a.b = 7: a. = 8: a..b = 9
PRINT a.b; a.; a..b
10 here: PRINT "ten"
20 IF done = 0 THEN done = 1: GOTO here
SELECT CASE 1: REM before the first CASE
CASE 1: REM x
    PRINT "one"
END SELECT
left = 1: date = 2: chr% = 3: print$ = "p"
PRINT left; date; chr%; print$
RESET: PRINT "reset"
