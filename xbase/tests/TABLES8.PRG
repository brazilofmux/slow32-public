* Chapter 8: tables, records, numeric fields, structure (dBASE III PLUS 1.1)
SET SAFETY OFF
CREATE struc
APPEND BLANK
REPLACE field_name WITH "NAME", field_type WITH "C", field_len WITH 12
APPEND BLANK
REPLACE field_name WITH "AGE", field_type WITH "N", field_len WITH 3
APPEND BLANK
REPLACE field_name WITH "PAID", field_type WITH "N", field_len WITH 8, field_dec WITH 2
APPEND BLANK
REPLACE field_name WITH "MEMBER", field_type WITH "L", field_len WITH 1
* the last field appended is not yet on disk: CREATE FROM sees it
CREATE PeOple FROM struc
? DBF(), FIELD(4)
APPEND BLANK
REPLACE name WITH "Ada", age WITH 36, paid WITH 1234.5
APPEND BLANK
REPLACE name WITH "Brian", age WITH 7
APPEND BLANK
REPLACE name WITH "Cy", age WITH 101
* numeric overflow: the error, asterisks stored, an overflow value read
GO 1
REPLACE age WITH 1234
? age
? age + 1, STR(age, 5)
REPLACE age WITH -99
? age
* too many decimals: dropped, as many as it takes to fit
REPLACE paid WITH 123456.7
? paid
REPLACE paid WITH 99999.996
? paid
REPLACE paid WITH 2.125
? paid
* GO out of range: the error, then the end (too high) or record 1 (below 1)
GO 9
? RECNO(), EOF(), BOF()
GO -1
? RECNO(), EOF(), BOF()
* a record number alone is GO
2
? RECNO(), name
* a value of the wrong type: nothing stored, not the pairs before it
REPLACE age WITH 9, name WITH 5
? age, name
* SKIP at the end is an error
GO BOTTOM
SKIP
SKIP
? RECNO(), EOF()
COPY STRUCTURE TO two FIELDS age, name
USE two
LIST STRUCTURE
* ZAP: an empty table at record 1, BOF and EOF true
USE people
ZAP
? RECCOUNT(), RECNO(), BOF(), EOF()
USE
