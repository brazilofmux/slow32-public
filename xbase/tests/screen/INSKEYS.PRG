* INSERT: a record after the current one, the ones after it moved up, kept as the READ ends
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
