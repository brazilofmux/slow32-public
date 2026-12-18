* INSERT: Esc takes the record back, the ones after it down again
DO MKBRW
USE many
SET MENU OFF
GO 2
INSERT
? RECCOUNT(), RECNO(), READKEY()
GO 3
? RECNO(), name, age
GO 4
? RECNO(), name
