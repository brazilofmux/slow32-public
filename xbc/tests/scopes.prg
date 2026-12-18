* Scopes, FOR and WHILE, and the loops (the manual's chapter 6)
LOCAL k, n2
DBCREATE("sc", {{"N", "N", 3, 0}, {"S", "C", 5, 0}})
USE sc
FOR k := 1 TO 6
  APPEND BLANK
  REPLACE n WITH k, s WITH IIF(k % 2 = 0, "even", "odd")
NEXT
* WHILE from the current record, asked of every record FOR or not
GO 2
COUNT FOR n < 4 WHILE n < 6 TO k
? k, RECNO()
* NEXT counts what it comes to, and stays on the last
GO 2
COUNT NEXT 2 FOR n > 100 TO k
? k, RECNO(), EOF()
* NEXT and RECORD take an expression
n2 := 2
GO 3
LIST n NEXT n2
GO 1
LIST n RECORD n2 * 2
* a deleted record is marked, and copied marked
GO 3
DELETE
GO 2
COPY TO sc2 WHILE n < 5 FOR n > 2
? RECNO()
GO 2
SORT ON s TO so1 WHILE n < 5
? RECNO()
USE sc2
LIST n, s
USE so1
LIST n, s
USE sc
* SCAN to the end leaves EOF(); a WHILE leaves the record it stopped at
SCAN FOR n > 4
  ?? n
ENDSCAN
? EOF(), RECNO()
GO 2
SCAN WHILE n < 4
  ?? n
ENDSCAN
? RECNO()
USE
FERASE("sc.dbf")
FERASE("sc2.dbf")
FERASE("so1.dbf")
* TO is worked out on every pass; a step's decimals are the counter's
n2 := 3
FOR k := 1 TO n2
  n2 := 5
  ?? k
NEXT
?
FOR k := 0 TO 1 STEP 0.5
  ?? k
NEXT
?
* DO CASE inside DO CASE
k := 2
DO CASE
CASE k = 2
  DO CASE
  CASE .F.
  OTHERWISE
    ? "inner"
  ENDCASE
CASE .T.
  ? "outer again, wrong"
ENDCASE
? "end"
