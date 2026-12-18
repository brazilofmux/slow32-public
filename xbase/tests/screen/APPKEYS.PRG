* APPEND: Enter past the last field keeps the record and starts another; Enter at an untouched one's start ends APPEND, READKEY() 16
DO MKBRW
USE many
SET MENU OFF
APPEND
? RECCOUNT(), RECNO(), READKEY()
GO BOTTOM
? RECNO(), name, age
