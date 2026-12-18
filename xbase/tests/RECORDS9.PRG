* Chapter 9: scopes, FOR and WHILE, LIST, COUNT, SUM, AVERAGE (dBASE III PLUS)
SET SAFETY OFF
DBCREATE("staff", {{"NAME", "C", 10, 0}, {"DEPT", "C", 5, 0}, ;
   {"SALARY", "N", 8, 2}, {"AGE", "N", 3, 0}})
USE staff
APPEND BLANK
REPLACE name WITH "Ada", dept WITH "SALES", salary WITH 1200.50, age WITH 36
APPEND BLANK
REPLACE name WITH "Brian", dept WITH "ADMIN", salary WITH 900, age WITH 7
APPEND BLANK
REPLACE name WITH "Cy", dept WITH "SALES", salary WITH 1500, age WITH 52
APPEND BLANK
REPLACE name WITH "Dot", dept WITH "ADMIN", salary WITH 1100.25, age WITH 41
APPEND BLANK
REPLACE name WITH "Eve", dept WITH "DEV", salary WITH 2000, age WITH 29
APPEND BLANK
REPLACE name WITH "Fay", dept WITH "DEV", salary WITH 1750.75, age WITH 33
APPEND BLANK
REPLACE name WITH "Gus", dept WITH "SALES", salary WITH 980, age WITH 45
APPEND BLANK
REPLACE name WITH "Hal", dept WITH "DEV", salary WITH 2100, age WITH 61
* OFF and a scope before the list, in either order
GO BOTTOM
LIST OFF NEXT 1 name
LIST NEXT 1 OFF name, age
* a column as wide as its text as typed, the blank before a clause counted
GO 1
LIST name, age NEXT 2
LIST age, age * 1.5 FOR age > 50
* TALK's totals: the text as typed, three more for SUM; none at all
SET TALK ON
SUM salary, age FOR age > 30
SUM age * 1
AVERAGE salary, age FOR dept = "SALES"
SUM salary FOR .F.
AVERAGE age FOR .F.
COUNT FOR .F.
SET TALK OFF
* NEXT counts the records in view, and starts at the record GO left
GO 3
DELETE
SET DELETED ON
GO TOP
LIST NEXT 3 name
GO 3
LIST NEXT 2 name
GO TOP
COUNT NEXT 3 TO n
? n
SET DELETED OFF
RECALL ALL
SET FILTER TO dept = "DEV"
GO 2
LIST NEXT 2 name
? RECNO()
SET FILTER TO
* under an index, NEXT from the record GO left
INDEX ON dept + name TO staffdn
GO 5
LIST NEXT 2 name
SET INDEX TO
USE
