* BROWSE: a new record left untouched is taken back, the last record current in the same field
DO MKBRW
USE many
SET MENU OFF
GO 29
BROWSE
? RECCOUNT(), RECNO(), READKEY()
GO BOTTOM
? RECNO(), name, age
