// Chapter 8 compiled: tables under Clipper 5.2's rules
LOCAL i, e
DBCREATE("people", {{"NAME", "C", 12, 0}, {"AGE", "N", 3, 0}, ;
   {"PAID", "N", 8, 2}, {"BODY", "M", 10, 0}})
USE people
? DBF(), FCOUNT(), FIELDNAME(4)
APPEND BLANK
REPLACE name WITH "Ada", age WITH 36, paid WITH 1234.5
APPEND BLANK
REPLACE name WITH "Brian", age WITH 7, body WITH REPLICATE("abcdefghij", 40)
? LEN(body), RIGHT(body, 5)
// too wide: the Data width error; Default stores asterisks, read as 0
ERRORBLOCK({|e| QOut("error", e:subSystem, e:subCode, e:description, ;
   e:canDefault), .F.})
REPLACE age WITH 1234
? age
// too many decimals is too wide (dBASE III drops them)
REPLACE paid WITH 123456.7
? paid
REPLACE paid WITH 99999.994
? paid
// a value of the wrong type: Data type error, nothing stored
REPLACE name WITH 5
FIELDPUT(2, "x")
? name, age
// GO past the end: LASTREC()+1, EOF and BOF both true, no error
GO 99
? RECNO(), LASTREC(), EOF(), BOF()
GO 1
LIST name, body
COPY STRUCTURE TO two FIELDS age, name
USE two
? FCOUNT(), FIELDNAME(1), FIELDNAME(2)
// more than dBASE III's ten work areas
FOR i := 1 TO 40
   SELECT 0
   USE people ALIAS ("P" + LTRIM(STR(i)))
NEXT
? SELECT(), ALIAS(), P17->name, P40->age
? SELECT("P3"), SELECT("NONE"), SELECT()
CLOSE DATABASES
? SELECT(), USED()
// a character field past 255 (Clipper's), whole through REPLACE, COPY TO,
// APPEND FROM and LIST
DBCREATE("wide", {{"W", "C", 300, 0}, {"K", "C", 2, 0}})
USE wide
APPEND BLANK
REPLACE w WITH REPLICATE("a", 290) + "0123456789", k WITH "z"
? LEN(w), RIGHT(w, 10), LEN(TRIM(w))
COPY TO wide2
USE wide2
APPEND FROM wide
LIST RIGHT(w, 4), k
// a record past 4,000 bytes, or past 128 fields: the create error
ERRORBLOCK({|e| QOut("error", e:subSystem, e:subCode, e:description), .F.})
DBCREATE("big", {{"A", "C", 3000, 0}, {"B", "C", 1001, 0}})
? FILE("big.dbf")
USE
