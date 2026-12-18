* APPEND: PgUp keeps a changed new record and stays on it; PgDn past the last a new one, and PgDn on that, untouched, ends APPEND
DO MKBRW
USE many
SET MENU OFF
APPEND
? RECCOUNT(), RECNO(), READKEY()
GO BOTTOM
? RECNO(), name, age
