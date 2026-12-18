* BROWSE: Esc drops the record's changes, the fields left before it too
DO MKBRW
USE many
GO 29
BROWSE
? RECNO(), name, RECCOUNT()
GO 29
? RECNO(), name, age
