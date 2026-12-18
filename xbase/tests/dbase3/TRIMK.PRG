* An index dBASE III PLUS made (INDEX ON TRIM(name) TO trimk, TRIMK.NDX):
* a key shorter than the key's length ends in a NUL, the bytes after it
* left as dBASE's buffer had them.  Read here as a key padded with blanks
* (SEEK "Cy" on it found nothing).  TRIMK.TXT is what dBASE III PLUS 1.1
* wrote running this.
SET TALK OFF
SET ALTERNATE TO TOUT
SET ALTERNATE ON
USE TRIMK INDEX TRIMK
LIST name
SEEK "Cy"
? FOUND(), RECNO()
SET EXACT ON
SEEK "Cy"
? FOUND(), RECNO()
SEEK "C"
? FOUND(), RECNO()
SET EXACT OFF
SEEK "Br"
? FOUND(), RECNO()
FIND Cy Z
? FOUND(), RECNO()
GO TOP
SKIP 3
? RECNO(), name
SKIP
? RECNO(), name
CLOSE ALTERNATE
