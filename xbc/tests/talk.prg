* Clipper has no SET TALK: a compiled program accepts it and says nothing
* (it said "Database TALKT.DBF opened with 0 record(s)." and the like)
SET TALK ON
DBCREATE("talkt", {{"NAME", "C", 4, 0}})
USE talkt
APPEND BLANK
REPLACE name WITH "Ada"
COPY TO talkt2
INDEX ON name TO talktn
SET ORDER TO 1
x = 5
? "said nothing"
! echo
? "after !"
USE
ERASE talkt.dbf
ERASE talkt2.dbf
ERASE talktn.ndx
