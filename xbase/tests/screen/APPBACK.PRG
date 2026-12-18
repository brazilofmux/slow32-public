* APPEND: Up from an untouched new record takes it back and edits the last; past the last record a new one again; Esc ends on the last record
DO MKBRW
USE many
SET MENU OFF
APPEND
? RECCOUNT(), RECNO(), READKEY()
GO BOTTOM
? RECNO(), name, age
