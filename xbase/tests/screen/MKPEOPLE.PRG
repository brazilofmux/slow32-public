* PEOPLE.DBF for the EDIT tests, made fresh
ERASE PEOPLE.DBF
DBCREATE("people", {{"NAME", "C", 10, 0}, {"AGE", "N", 3, 0}, {"BORN", "D", 8, 0}, {"OK", "L", 1, 0}})
USE people
APPEND BLANK
REPLACE name WITH "Ann", age WITH 31, born WITH CTOD("02/03/55"), ok WITH .T.
APPEND BLANK
REPLACE name WITH "Bob", age WITH 42, born WITH CTOD("11/12/44"), ok WITH .F.
USE
