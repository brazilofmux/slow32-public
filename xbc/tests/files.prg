// Chapter 11 compiled (Clipper 5.2): APPEND FROM's FIELDS, scope and
// WHILE, its conditions asked of the source, deleted records kept
// deleted, the type error; the low-level file functions and FERROR()
LOCAL h, buf, b, i
LOCAL names := {"Ada", "Brian", "Cy", "Dot", "Eve"}, ages := {36, 7, 52, 41, 29}
SET SAFETY OFF
DBCREATE("fsrc", {{"NAME", "C", 10, 0}, {"AGE", "N", 3, 0}, {"HIRED", "D", 8, 0}})
USE fsrc
FOR i := 1 TO 5
   APPEND BLANK
   REPLACE name WITH names[i], age WITH ages[i], hired WITH CTOD("01/01/80") + i
NEXT
DELETE RECORD 2
COPY STRUCTURE TO fdst
USE fdst
APPEND FROM fsrc WHILE age < 50
? RECCOUNT()
APPEND FROM fsrc NEXT 1
APPEND FROM fsrc FIELDS name FOR RECNO() > 4
? RECCOUNT()
LIST name, age, DELETED()
SET DELETED ON
ZAP
APPEND FROM fsrc
? RECCOUNT()
SET DELETED OFF
COPY TO ffd.dat DELIMITED
ZAP
APPEND FROM ffd.dat DELIMITED FOR age > 30
LIST name, age, hired
DBCREATE("fbad", {{"NAME", "N", 3, 0}})
USE fbad
b := ERRORBLOCK({|e| QOut(e:subsystem, e:genCode, e:subCode, e:description), BREAK(e)})
BEGIN SEQUENCE
   APPEND FROM fsrc
END SEQUENCE
ERRORBLOCK(b)
USE
// low-level files: handles from 5, FERROR() as DOS has it
h := FCREATE("fbytes.dat")
? h, FERROR()
? FWRITE(h, "Hello, world" + CHR(13) + CHR(10) + "two"), FWRITE(h, "abcdef", 3)
? FSEEK(h, 0, 2), FSEEK(h, 7), FSEEK(h, -2, 1)
? FCLOSE(h), FCLOSE(h), FERROR()
h := FOPEN("fbytes.dat")
buf := SPACE(8)
? FREAD(h, @buf, 5), "[" + buf + "]"
? "[" + FREADSTR(h, 4) + "]", FSEEK(h, 0, 1)
? FWRITE(h, "x"), FERROR()
FCLOSE(h)
? FOPEN("nosuch.dat"), FERROR()
h := FOPEN("fbytes.dat", 2)
FSEEK(h, 0, 2)
? FWRITE(h, "!"), FSEEK(h, 0, 2)
FCLOSE(h)
? LEN(MEMOREAD("fbytes.dat")), MEMOWRIT("fm.dat", "memo")
? FRENAME("fm.dat", "fbytes.dat"), FERROR(), FILE("fm.dat")
? FRENAME("nosuch.dat", "x.dat"), FERROR()
? FERASE("fm.dat"), FERASE("fm.dat"), FERROR()
? FCLOSE(99), FERROR()
FERASE("fbytes.dat")
FERASE("ffd.dat")
// LIST shows a logical field as ? does (it showed "T.")
DBCREATE("flog", {{"NAME", "C", 4, 0}, {"OK", "L", 1, 0}})
USE flog
APPEND BLANK
REPLACE name WITH "a", ok WITH .T.
APPEND BLANK
REPLACE name WITH "b"
LIST name, ok, !ok
USE
