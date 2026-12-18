// Chapter 10 compiled: SEEK as Clipper has it, UNIQUE, a record out of
// the index, keys of their expression's width, SORT on a date
LOCAL i, n, b
LOCAL names := {"Ada", "Brian", "Cy", "Dot", "Eve", "Cy"}
LOCAL depts := {"SALES", "ADMIN", "SALES", "ADMIN", "DEV", "ZOO"}
LOCAL hired := {"03/12/85", "01/01/86", "07/20/84", "09/15/83", "02/04/87", "  /  /  "}
DBCREATE("staff10", {{"NAME", "C", 10, 0}, {"DEPT", "C", 5, 0}, {"HIRED", "D", 8, 0}})
USE staff10
FOR i := 1 TO 6
   APPEND BLANK
   REPLACE name WITH names[i], dept WITH depts[i], hired WITH CTOD(hired[i])
NEXT
b := ERRORBLOCK({|e| QOut("error", e:subsystem, e:subCode, e:description), BREAK(e)})
BEGIN SEQUENCE
   SEEK "Ada"
END SEQUENCE
ERRORBLOCK(b)
INDEX ON TRIM(name) TO staff10t
APPEND BLANK
REPLACE name WITH "Charlotte", dept WITH "DEV"
SEEK "Charlotte"
? FOUND(), RECNO()
SET EXACT ON
SEEK "Ev"                       // SET EXACT is no matter to SEEK
? FOUND(), RECNO()
SET EXACT OFF
? DBSEEK("Ea", .T.), RECNO(), EOF()
? DBSEEK("Ea"), RECNO(), EOF()
GO 3
DELETE
INDEX ON name TO staff10n       // deleted records too
COUNT TO n
? n
SET DELETED ON
SEEK "Cy"
? FOUND(), RECNO()
SET DELETED OFF
RECALL ALL
SET FILTER TO dept <> "SALES"
SEEK "Ada"
? FOUND(), RECNO(), EOF()
SET FILTER TO
SET UNIQUE ON
INDEX ON dept TO staff10u
SET UNIQUE OFF
APPEND BLANK
REPLACE dept WITH "ADMIN", name WITH "Zed"
LIST dept, name
GO 3                            // not in the index: Clipper goes there
DISPLAY name
USE staff10
SORT ON hired TO staff10s
USE staff10s
LIST name, hired
USE
