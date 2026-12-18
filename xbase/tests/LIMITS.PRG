* The limits of appendix A, interpreted: each past where it stopped before
* oracle-skip: dBASE III's limits, which the compiled program's are not
ON ERROR ?? " ERR", ERROR(), MESSAGE()
* IFs past 32 deep, an ELSE in the deepest (the wrong branch was taken)
x = 0
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .T.
IF .F.
x = 1
ELSE
x = 2
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
ENDIF
? "if", x
* DO WITH 34 arguments (the 33rd on were lost)
DO lp WITH 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33
* 20 STATICs (those past 16 forgot their values)
? lst(), lst()
* DECLARE of no elements
DECLARE z[0]
? "declare", LEN(z)
* SUM of 40 numeric fields (32 were summed)
USE dbase3/STAFF
COPY STRUCTURE EXTENDED TO LMST
USE LMST
ZAP
i = 1
DO WHILE i <= 40
  APPEND BLANK
  REPLACE field_name WITH "F" + LTRIM(STR(i)), field_type WITH "N", field_len WITH 3
  i = i + 1
ENDDO
CREATE LMS40 FROM LMST
USE LMS40
APPEND BLANK
REPLACE f1 WITH 1, f40 WITH 7
SET TALK ON
SUM
SET TALK OFF
* an eighth index: dBASE III's error 28, the seven before it open
USE dbase3/STAFF
COPY TO LMSF
USE LMSF
INDEX ON name TO LMI0
INDEX ON name TO LMI1
INDEX ON name TO LMI2
INDEX ON name TO LMI3
INDEX ON name TO LMI4
INDEX ON name TO LMI5
INDEX ON name TO LMI6
INDEX ON name TO LMI7
USE LMSF INDEX LMI0, LMI1, LMI2, LMI3, LMI4, LMI5, LMI6, LMI7
? "seventh", NDX(7)
SET INDEX TO LMI0, LMI1, LMI2, LMI3, LMI4, LMI5, LMI6, LMI7
? "still", NDX(7)
* a relation's child carries its own relation (gc stayed where it was)
COPY TO LMGB
COPY TO LMGC
SELECT 3
USE LMGC
INDEX ON name TO LMGC
SELECT 2
USE LMGB
INDEX ON dept TO LMGB
SET RELATION TO name INTO LMGC
SELECT 1
USE LMSF
SET RELATION TO dept INTO LMGB
GOTO 5
? "chain", name, LMGB->name, LMGC->name, LMGC->age
LIST name, LMGB->name, LMGC->age
* two relations at once: dBASE III's error 10
SET RELATION TO dept INTO LMGB, name INTO LMGC
CLOSE DATABASES
* 22 prompts (20 were kept)
CLEAR
@ 0, 0 PROMPT "p0"
@ 1, 0 PROMPT "p1"
@ 2, 0 PROMPT "p2"
@ 3, 0 PROMPT "p3"
@ 4, 0 PROMPT "p4"
@ 5, 0 PROMPT "p5"
@ 6, 0 PROMPT "p6"
@ 7, 0 PROMPT "p7"
@ 8, 0 PROMPT "p8"
@ 9, 0 PROMPT "p9"
@ 10, 0 PROMPT "p10"
@ 11, 0 PROMPT "p11"
@ 12, 0 PROMPT "p12"
@ 13, 0 PROMPT "p13"
@ 14, 0 PROMPT "p14"
@ 15, 0 PROMPT "p15"
@ 16, 0 PROMPT "p16"
@ 17, 0 PROMPT "p17"
@ 18, 0 PROMPT "p18"
@ 19, 0 PROMPT "p19"
@ 20, 0 PROMPT "p20"
@ 21, 0 PROMPT "p21"
KEYBOARD CHR(18) + CHR(13)
MENU TO m
CLEAR
? "menu", m
* 300 keys typed ahead (256 were kept)
KEYBOARD REPLICATE("a", 300)
n = 0
DO WHILE INKEY() <> 0
  n = n + 1
ENDDO
? "typeahead", n
* a SORT key of 762 characters (255 at most)
USE LMST
ZAP
APPEND BLANK
REPLACE field_name WITH "A", field_type WITH "C", field_len WITH 254
APPEND BLANK
REPLACE field_name WITH "B", field_type WITH "C", field_len WITH 254
APPEND BLANK
REPLACE field_name WITH "C", field_type WITH "C", field_len WITH 254
CREATE LMW FROM LMST
USE LMW
APPEND BLANK
REPLACE a WITH "x", b WITH "y", c WITH "3"
APPEND BLANK
REPLACE a WITH "x", b WITH "y", c WITH "1"
APPEND BLANK
REPLACE a WITH "x", b WITH "y", c WITH "2"
SORT ON a, b, c TO LMW2
USE LMW2
? "sorted", TRIM(c)
SKIP
?? TRIM(c)
SKIP
?? TRIM(c)
CLOSE DATABASES
* 40 keys set (the 33rd on did nothing)
PUBLIC nk
nk = 0
i = 1
DO WHILE i <= 40
  SET KEY 64 + i TO lkey
  i = i + 1
ENDDO
KEYBOARD "hA"
k = INKEY()
k = INKEY()
? "keys", nk
RETURN

PROCEDURE lp
PARAMETERS a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33
? "with", a0, a32, a33
RETURN

FUNCTION lst
STATIC s0 := 0, s1 := 0, s2 := 0, s3 := 0, s4 := 0, s5 := 0, s6 := 0, s7 := 0, s8 := 0, s9 := 0, s10 := 0, s11 := 0, s12 := 0, s13 := 0, s14 := 0, s15 := 0, s16 := 0, s17 := 0, s18 := 0, s19 := 0
s0 = s0 + 1
s1 = s1 + 2
s2 = s2 + 3
s3 = s3 + 4
s4 = s4 + 5
s5 = s5 + 6
s6 = s6 + 7
s7 = s7 + 8
s8 = s8 + 9
s9 = s9 + 10
s10 = s10 + 11
s11 = s11 + 12
s12 = s12 + 13
s13 = s13 + 14
s14 = s14 + 15
s15 = s15 + 16
s16 = s16 + 17
s17 = s17 + 18
s18 = s18 + 19
s19 = s19 + 20
RETURN s16 + s19

PROCEDURE lkey
PARAMETERS p, l, v
nk = nk + 1
RETURN
