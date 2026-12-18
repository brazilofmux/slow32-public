* Chapter 10: indexes, SEEK and FIND, UNIQUE, SORT (dBASE III PLUS)
SET SAFETY OFF
DBCREATE("staff", {{"NAME", "C", 10, 0}, {"DEPT", "C", 5, 0}, ;
   {"AGE", "N", 3, 0}, {"HIRED", "D", 8, 0}})
USE staff
APPEND BLANK
REPLACE name WITH "Ada", dept WITH "SALES", age WITH 36, hired WITH CTOD("03/12/85")
APPEND BLANK
REPLACE name WITH "Brian", dept WITH "ADMIN", age WITH 7, hired WITH CTOD("01/01/86")
APPEND BLANK
REPLACE name WITH "Cy", dept WITH "SALES", age WITH 52, hired WITH CTOD("07/20/84")
APPEND BLANK
REPLACE name WITH "Dot", dept WITH "ADMIN", age WITH 41, hired WITH CTOD("09/15/83")
APPEND BLANK
REPLACE name WITH "Eve", dept WITH "DEV", age WITH 29, hired WITH CTOD("02/04/87")
APPEND BLANK
REPLACE name WITH "Cy", dept WITH "ZOO", age WITH 33
ON ERROR ? "error", ERROR()
* no index: an error
SEEK "Ada"
* a key's length from its form: TRIM(name) is the field's width
INDEX ON TRIM(name) TO tn
APPEND BLANK
REPLACE name WITH "Charlotte", dept WITH "DEV", age WITH 50
SEEK "Charlotte"
? FOUND(), RECNO()
SEEK "Charles"
? FOUND(), RECNO()
* FIND: a literal, its quotes taken off
FIND "Dot"
? FOUND(), RECNO()
FIND Eve
? FOUND(), RECNO()
* deleted records are in a new index; SEEK passes them over under
* SET DELETED, and records the filter hides
GO 3
DELETE
INDEX ON name TO bn
SET DELETED ON
SEEK "Cy"
? FOUND(), RECNO()
SEEK "Dot"
? FOUND(), RECNO()
SET DELETED OFF
SET FILTER TO dept <> "SALES"
SEEK "Ada"
? FOUND(), RECNO(), EOF()
SEEK "Cy"
? FOUND(), RECNO()
SET FILTER TO
RECALL ALL
* SET EXACT
SET EXACT ON
SEEK "Ev"
? FOUND()
SET EXACT OFF
SEEK "Ev"
? FOUND(), RECNO()
* a numeric index; FIND reads a number
INDEX ON age TO ba
FIND 41
? FOUND(), RECNO()
SEEK 40
? FOUND(), EOF()
* UNIQUE: the first record of each key, and no error for another
SET UNIQUE ON
INDEX ON dept TO ud
SET UNIQUE OFF
LIST dept, name
APPEND BLANK
REPLACE dept WITH "ADMIN", name WITH "Zed"
LIST dept, name
* GO to a record the index left out: an error, and the end
GO 4
? RECNO(), EOF()
* LIST NEXT at the end shows nothing, and stays there
LIST NEXT 2 name
? EOF()
* SET ORDER past the indexes; a key too long
SET ORDER TO 3
INDEX ON name+name+name+name+name+name+name+name+name+name+name TO big
? NDX(1) = ""
ON ERROR
* SORT on a date
USE staff
SORT ON hired TO sh
USE sh
LIST name, hired
USE
