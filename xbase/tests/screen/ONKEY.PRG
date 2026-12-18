* ON KEY runs its command between statements while a key waits (INKEY()
* takes it); ON ESCAPE's runs for Esc, which it takes, in place of the
* interruption (dBASE III PLUS)
CLEAR
ON ESCAPE ? "esc!", n
ON KEY ? "key!", INKEY()
n = 0
DO WHILE n < 50
   n = n + 1
ENDDO
ON KEY
ON ESCAPE
? "done", n
