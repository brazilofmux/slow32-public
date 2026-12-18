* BROWSE of a table with no records returns at once
DO MKBRW
SET MENU OFF
USE empty
BROWSE
? "after", RECNO(), EOF()
