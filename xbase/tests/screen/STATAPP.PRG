* SET STATUS ON: APPEND's status bar on row 22, Ctrl-End keeping the new record (the bar stays)
DO MKBRW
USE many
SET MENU OFF
SET STATUS ON
APPEND
? RECCOUNT(), RECNO(), READKEY()
