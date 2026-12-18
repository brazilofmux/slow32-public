* BROWSE: Down past the last record, its question, a new record's row; Enter past its last field another; Up keeps a changed one; Ctrl-End
DO MKBRW
USE many
SET MENU OFF
GO 29
BROWSE
? RECCOUNT(), RECNO(), READKEY()
GO BOTTOM
? RECNO(), name, age
