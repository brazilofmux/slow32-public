* Chapter 8: a Clipper table's wide character field, and the limits
SET SAFETY OFF
DBCREATE("wide", {{"W", "C", 300, 0}, {"K", "C", 2, 0}})
USE wide
APPEND BLANK
REPLACE w WITH REPLICATE("a", 290) + "0123456789", k WITH "z"
? LEN(w), RIGHT(w, 10), LEN(TRIM(w))
COPY TO wide2
USE wide2
APPEND FROM wide
LIST RIGHT(w, 4), k
* past 4,000 bytes a record: not made
DBCREATE("big", {{"A", "C", 3000, 0}, {"B", "C", 1001, 0}})
? FILE("big.dbf")
USE
