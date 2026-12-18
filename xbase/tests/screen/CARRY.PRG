* SET CARRY: APPEND's new record starts as the table's last, INSERT's as
* the record it follows, and either is kept as it came (dBASE III); APPEND
* BLANK and INSERT BLANK are blank
DO MKBRW
USE many
SET CARRY ON
SET MENU OFF
GO 3
APPEND BLANK
REPLACE name WITH "Hal", age WITH 99
GO 2
APPEND
GO 5
INSERT
CLEAR
LIST FOR RECNO() >= 5 .AND. (RECNO() <= 7 .OR. RECNO() > 30)
