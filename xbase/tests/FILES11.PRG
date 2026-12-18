* Chapter 11: the files FILES11B reads, made here (DBCREATE and FWRITE
* are not dBASE III's), then FILES11B, which is all dBASE III PLUS
SET SAFETY OFF
DBCREATE("staff", {{"NAME", "C", 10, 0}, {"DEPT", "C", 5, 0}, ;
   {"SALARY", "N", 8, 2}, {"AGE", "N", 3, 0}, {"HIRED", "D", 8, 0}, ;
   {"ACTIVE", "L", 1, 0}})
USE staff
APPEND BLANK
REPLACE name WITH "Ada", dept WITH "SALES", salary WITH 1200.5, age WITH 36, hired WITH CTOD("03/12/85"), active WITH .T.
APPEND BLANK
REPLACE name WITH "Brian", dept WITH "ADMIN", salary WITH 900, age WITH 7, hired WITH CTOD("01/01/86")
APPEND BLANK
REPLACE name WITH "Cy", dept WITH "SALES", salary WITH 1500, age WITH 52, hired WITH CTOD("07/20/84"), active WITH .T.
APPEND BLANK
REPLACE name WITH "Dot", dept WITH "ADMIN", salary WITH 1100.25, age WITH 41, hired WITH CTOD("09/15/83"), active WITH .T.
APPEND BLANK
REPLACE name WITH "Eve", dept WITH "DEV", salary WITH 2000, age WITH 29, hired WITH CTOD("02/04/87")
USE
DBCREATE("src", {{"CN", "C", 10, 0}, {"NC", "N", 8, 2}, {"NN", "N", 8, 2}, ;
   {"DC", "D", 8, 0}, {"CL", "C", 3, 0}, {"LC", "L", 1, 0}, {"DN", "D", 8, 0}})
USE src
APPEND BLANK
REPLACE cn WITH "123.456", nc WITH 1200.5, nn WITH 99999.99, dc WITH CTOD("03/12/85"), cl WITH "yes", lc WITH .T., dn WITH CTOD("01/01/90")
APPEND BLANK
REPLACE cn WITH "x", nc WITH 0, nn WITH -1.5, cl WITH "?", lc WITH .F.
USE
DBCREATE("dst", {{"CN", "N", 6, 1}, {"NC", "C", 10, 0}, {"NN", "N", 4, 0}, ;
   {"DC", "C", 10, 0}, {"CL", "L", 1, 0}, {"LC", "C", 2, 0}, {"DN", "N", 8, 0}})
DBCREATE("raise", {{"NAME", "C", 10, 0}, {"SALARY", "N", 8, 2}})
USE raise
APPEND BLANK
REPLACE name WITH "Ada", salary WITH 1
APPEND BLANK
REPLACE name WITH "Cy", salary WITH 2
APPEND BLANK
REPLACE name WITH "Cy", salary WITH 3
APPEND BLANK
REPLACE name WITH "Bob", salary WITH 4
APPEND BLANK
REPLACE name WITH "Eve", salary WITH 5
USE
h = FCREATE("d1.dat")
FWRITE(h, ["Zed","X",12.5,3,19850312,Y] + CHR(13) + CHR(10))
FWRITE(h, ["Q,r","Y", 7 ,,19991231,.T.] + CHR(13) + CHR(10))
FWRITE(h, ["Short"] + CHR(13) + CHR(10) + CHR(26))
FCLOSE(h)
h = FCREATE("s1.dat")
FWRITE(h, "Sdfname   DEPT1   12.50  319900101T" + CHR(13) + CHR(10) + "Tiny" + CHR(13) + CHR(10) + CHR(26))
FCLOSE(h)
h = FCREATE("note.dat")
FWRITE(h, "Line one" + CHR(13) + CHR(10) + "Line two" + CHR(13) + CHR(10) + CHR(26))
FCLOSE(h)
DO FILES11B
ERASE d1.dat
ERASE s1.dat
ERASE note.dat
ERASE c2.dat
ERASE c3.dat
ERASE c4.dat
ERASE dsts.dat
