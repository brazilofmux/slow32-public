* INSERT BLANK [BEFORE]: after the current record or before it; with an index open, at the end
DO MKBRW
USE many
GO 2
INSERT BLANK
? RECNO(), RECCOUNT(), name, age
GO 3
? RECNO(), name
GO 2
INSERT BLANK BEFORE
? RECNO(), RECCOUNT(), name
GO 3
? RECNO(), name
INDEX ON name TO nn
GO 5
INSERT BLANK
? RECNO(), RECCOUNT(), name
GO 6
? RECNO(), name
