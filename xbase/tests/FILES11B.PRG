* Chapter 11: between tables and text, and files (dBASE III PLUS; the
* output is dBASE III's)
* oracle-skip: DOne by FILES11, which makes its tables
SET SAFETY OFF
ON ERROR ? "error"
USE staff
COPY TO c1 FIELDS name, age FOR age > 40
GO TOP
COPY TO c2.dat SDF FIELDS name, hired, active NEXT 3
GO TOP
COPY TO c3.dat DELIMITED FIELDS name, salary, hired, active NEXT 2
GO TOP
COPY TO c4.dat DELIMITED WITH BLANK FIELDS name, age NEXT 2
USE c1
LIST
TYPE c2.dat
TYPE c3.dat
TYPE c4.dat
* text into a table: a date as YYYYMMDD, a logical its first letter,
* the end at the ^Z, the index kept
USE staff
COPY STRUCTURE TO e1
USE e1
INDEX ON name TO e1n
APPEND FROM d1.dat DELIMITED
APPEND FROM s1.dat SDF
LIST
SEEK "Sdf"
? FOUND(), RECNO()
* only FOR and the kind of file: the rest refused
APPEND FROM staff NEXT 2
APPEND FROM staff WHILE .T.
? RECCOUNT()
* FOR is asked of the new record; a deleted record comes too, undeleted
USE staff
DELETE RECORD 2
USE e1
ZAP
APPEND FROM staff FOR RECNO() < 3 .OR. dept = "DEV"
LIST name, dept
? DELETED()
* between types
USE dst
APPEND FROM src
LIST
COPY TO dsts.dat SDF
TYPE dsts.dat
* UPDATE: the files merged in key order (Bob comes after Cy, and is
* passed over); RANDOM needs an index
USE staff
RECALL ALL
INDEX ON name TO sn
SELECT 2
USE raise
SELECT 1
UPDATE ON name FROM raise REPLACE salary WITH salary + B->salary
? RECNO()
LIST name, salary
SELECT 2
? RECNO(), EOF()
SELECT 1
SET INDEX TO
UPDATE ON name FROM raise REPLACE age WITH 0 RANDOM
CLOSE DATABASES
* files: RENAME onto a file there is an error, ERASE of one not there is not
COPY FILE note.dat TO note2.dat
RENAME note2.dat TO c1.dbf
? FILE("note2.dat")
ERASE note2.dat
? FILE("note2.dat")
ERASE nosuch.dat
TYPE nosuch.dat
USE note.dat
TYPE note.dat
ON ERROR
