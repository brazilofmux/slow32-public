* TYP.DBF (every type, record 2 deleted), MANY.DBF (thirty records) and
* WIDE.DBF (wider than the screen) and EMPTY.DBF for the BROWSE tests,
* made fresh
ERASE TYP.DBF
ERASE TYP.DBT
ERASE MANY.DBF
ERASE WIDE.DBF
ERASE EMPTY.DBF
DBCREATE("typ", {{"NAME", "C", 6, 0}, {"AG", "N", 2, 0}, {"BORN", "D", 8, 0}, {"OK", "L", 1, 0}, {"NOTE", "M", 10, 0}, {"PAY", "N", 8, 2}})
USE typ
FOR i = 1 TO 4
   APPEND BLANK
   REPLACE name WITH "n" + LTRIM(STR(i)), ag WITH i, born WITH CTOD("01/0" + STR(i, 1) + "/86"), ok WITH (i % 2 = 0), pay WITH i * 1.5
NEXT
DELETE RECORD 2
DBCREATE("many", {{"NAME", "C", 10, 0}, {"AGE", "N", 3, 0}})
USE many
FOR i = 1 TO 30
   APPEND BLANK
   REPLACE name WITH "n" + LTRIM(STR(i)), age WITH i
NEXT
DBCREATE("wide", {{"A", "C", 20, 0}, {"B", "C", 20, 0}, {"C", "C", 20, 0}, {"D", "C", 20, 0}, {"E", "C", 20, 0}, {"F", "N", 5, 0}})
USE wide
FOR i = 1 TO 2
   APPEND BLANK
   REPLACE a WITH "a" + STR(i, 1), b WITH "b" + STR(i, 1), c WITH "c" + STR(i, 1), d WITH "d" + STR(i, 1), e WITH "e" + STR(i, 1), f WITH i
NEXT
DBCREATE("empty", {{"NAME", "C", 6, 0}})
