// Clipper 5.2 order management (ORD...()) on .NDX files: one Order to a Bag
LOCAL n, b, i
LOCAL names := {"Ada", "Brian", "Cy", "Dot", "Eve"}, depts := {"SALES", "ADMIN", "SALES", "ADMIN", "DEV"}
DBCREATE("staffo", {{"NAME", "C", 10, 0}, {"DEPT", "C", 5, 0}})
USE staffo
FOR i := 1 TO 5
   APPEND BLANK
   REPLACE name WITH names[i], dept WITH depts[i]
NEXT
? ORDBAGEXT(), "[" + ORDSETFOCUS() + "]", "[" + ORDNAME(1) + "]"
ORDCREATE("staffon", , "name")
ORDCREATE("staffod", "staffod", "dept + name", {|| dept + name})
? INDEXORD(), ORDNAME(1), ORDNAME(2), ORDKEY(1), ORDKEY("staffod")
? ORDBAGNAME(2), ORDBAGNAME("staffon"), ORDNUMBER("STAFFOD"), ORDNUMBER("staffod", "staffod")
? ORDSETFOCUS("staffon"), ORDSETFOCUS(), INDEXORD()
GO TOP
? RECNO(), name
? ORDSETFOCUS(2), INDEXORD()
? ORDSETFOCUS("nosuch"), INDEXORD()
? ORDSETFOCUS(0), INDEXORD(), "[" + ORDSETFOCUS() + "]"
ORDLISTCLEAR()
? "[" + ORDNAME(1) + "]", INDEXORD()
ORDLISTADD("staffon")
ORDLISTADD("staffod")
? INDEXORD(), ORDNAME(1), ORDNAME(2), ORDNAME(1, "staffod"), "[" + ORDNAME(2, "staffod") + "]"
? "[" + ORDFOR(1) + "]", "[" + ORDKEY(5) + "]"
REPLACE name WITH "Aaa" FOR RECNO() = 3
ORDLISTREBUILD()
GO TOP
? RECNO(), name
SET UNIQUE ON
ORDCREATE("staffou", , "dept", , .F.)
COUNT TO n
? n, ORDNAME(3), INDEXORD()
ORDCREATE("staffou2", , "dept")
COUNT TO n
? n
SET UNIQUE OFF
b := ERRORBLOCK({|e| QOut(e:subsystem, e:genCode, e:subCode, e:description, e:operation), BREAK(e)})
BEGIN SEQUENCE
   ORDDESTROY("staffon")
END SEQUENCE
BEGIN SEQUENCE
   ? ORDNUMBER("nosuch")
END SEQUENCE
ERRORBLOCK(b)
USE
