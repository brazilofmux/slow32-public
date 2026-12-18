// Chapter 9 compiled: scopes count the records in view, from the current one
LOCAL i, n, names := {"Ada", "Brian", "Cy", "Dot", "Eve", "Fay", "Gus", "Hal"}
LOCAL depts := {"SALES", "ADMIN", "SALES", "ADMIN", "DEV", "DEV", "SALES", "DEV"}
DBCREATE("staff9", {{"NAME", "C", 10, 0}, {"DEPT", "C", 5, 0}, {"AGE", "N", 3, 0}})
USE staff9
FOR i := 1 TO 8
   APPEND BLANK
   REPLACE name WITH names[i], dept WITH depts[i], age WITH i * 7
NEXT
GO 3
DELETE
SET DELETED ON
GO TOP
LIST NEXT 3 name
COUNT NEXT 3 TO n
? n
GO TOP
SCAN NEXT 3
   ? "scan", RECNO()
ENDSCAN
GO 3
LIST NEXT 2 name
SET DELETED OFF
SET FILTER TO dept = "DEV"
GO 2
LIST NEXT 2 name
? RECNO()
SET FILTER TO
INDEX ON dept + name TO staff9dn
GO 5
LIST NEXT 2 name
LOCATE FOR age > 40
? FOUND(), RECNO(), name
CONTINUE
? FOUND(), RECNO(), name
SUM age TO n FOR dept = "DEV"
? n
USE
