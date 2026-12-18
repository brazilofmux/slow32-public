* BROWSE under SET CARRY: a new row starts as the last record and is taken
* back left as it came; each answer to the question goes to the alternate
* file, Yes or No (dBASE III)
DO MKBRW
USE many
SET CARRY ON
SET MENU OFF
GO BOTTOM
SET ALTERNATE TO brwalt
SET ALTERNATE ON
BROWSE
SET ALTERNATE OFF
CLOSE ALTERNATE
CLEAR
TYPE brwalt.txt
?
? RECCOUNT()
LIST FOR RECNO() >= 29
