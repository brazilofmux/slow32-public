#translate LMLIST(<x,...>) => LEN({<x>})
// The limits of appendix A, compiled: each past where it stopped before
* oracle-skip: Clipper 5.2's limits, which the interpreter's (dBASE III's) are not
LOCAL b, i, h, n, nOk, aH := {}, nErr := 0
PUBLIC pn
ERRORBLOCK({|e| QOUT("error", e:description, e:operation), BREAK(e)})
// relations: a list, TO before one, ADDITIVE, INTO (expression), DBSETRELATION
DBCREATE("lmpa", {{"K", "N", 3, 0}, {"K2", "N", 3, 0}})
DBCREATE("lmc1", {{"K", "N", 3, 0}, {"V", "C", 5, 0}})
DBCREATE("lmc2", {{"K", "N", 3, 0}, {"W", "C", 5, 0}, {"K3", "N", 3, 0}})
DBCREATE("lmc3", {{"K", "N", 3, 0}, {"X", "C", 5, 0}})
USE lmc1 NEW
APPEND BLANK ; REPLACE k WITH 1, v WITH "one"
APPEND BLANK ; REPLACE k WITH 2, v WITH "two"
INDEX ON k TO lmc1
USE lmc3 NEW
APPEND BLANK ; REPLACE k WITH 1, x WITH "ein"
APPEND BLANK ; REPLACE k WITH 2, x WITH "zwei"
INDEX ON k TO lmc3
USE lmc2 NEW
APPEND BLANK ; REPLACE k WITH 1, w WITH "uno", k3 WITH 2
APPEND BLANK ; REPLACE k WITH 2, w WITH "dos", k3 WITH 1
INDEX ON k TO lmc2
SET RELATION TO k3 INTO lmc3
USE lmpa NEW
APPEND BLANK ; REPLACE k WITH 1, k2 WITH 2
SET RELATION TO k INTO lmc1, TO k2 INTO lmc2
GO TOP
? "list", lmc1->v, lmc2->w, lmc3->x, DBRELATION(2), DBRSELECT(2)
SET RELATION TO k2 INTO lmc1
GO TOP
? "replaced", lmc1->v, DBRELATION(2) == ""
SET RELATION TO k INTO ("lmc2") ADDITIVE
GO TOP
? "additive", lmc1->v, lmc2->w, lmc3->x
DBSETRELATION("lmc1", {|| k}, "k")
GO TOP
? "dbsetrelation", lmc1->v, DBRELATION(3)
CLOSE DATABASES
// 20 STATICs keep their values
? lst(), lst()
// a block that names 20 LOCALs of a function that has returned, and 130
? "block", EVAL(mkb())
BEGIN SEQUENCE
  b := mkbig()
RECOVER
  ? "refused"
END
// DECLARE: none, and too many
DECLARE z[0]
? "none", LEN(z)
BEGIN SEQUENCE
  DECLARE zz[100000000]
END
// strings past 65,535 characters
? "strings", LEN(REPLICATE("ab", 40000)), LEN(SPACE(70000)), LEN(PADR("x", 70000))
// 40 arguments, to a function and by DO WITH
? "args", f40(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 36, 37, 38, 39)
DO p40 WITH 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 36, 37, 38, 39
// 100 IFs in one another
n := 0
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
n := 100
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
? "nested", n
// 15 indexes, and a 16th
DBCREATE("lmix", {{"NAME", "C", 10, 0}})
USE lmix
APPEND BLANK ; REPLACE name WITH "b"
APPEND BLANK ; REPLACE name WITH "a"
INDEX ON name TO lmi0
INDEX ON name TO lmi1
INDEX ON name TO lmi2
INDEX ON name TO lmi3
INDEX ON name TO lmi4
INDEX ON name TO lmi5
INDEX ON name TO lmi6
INDEX ON name TO lmi7
INDEX ON name TO lmi8
INDEX ON name TO lmi9
INDEX ON name TO lmi10
INDEX ON name TO lmi11
INDEX ON name TO lmi12
INDEX ON name TO lmi13
INDEX ON name TO lmi14
INDEX ON name TO lmi15
USE lmix INDEX lmi0, lmi1, lmi2, lmi3, lmi4, lmi5, lmi6, lmi7, lmi8, lmi9, lmi10, lmi11, lmi12, lmi13, lmi14
? "indexes", NDX(15)
GO TOP
REPLACE name WITH "c"
SET INDEX TO lmi14
GO TOP
? "kept", name
BEGIN SEQUENCE
  SET INDEX TO lmi0, lmi1, lmi2, lmi3, lmi4, lmi5, lmi6, lmi7, lmi8, lmi9, lmi10, lmi11, lmi12, lmi13, lmi14, lmi15
END
CLOSE DATABASES
// 300 PRIVATE and PUBLIC variables
FOR i := 1 TO 300
  pn := "lmv" + LTRIM(STR(i))
  PUBLIC &pn
  &pn := i
NEXT
? "variables", lmv300
// 300 keys typed ahead
KEYBOARD REPLICATE("a", 300)
n := 0
DO WHILE INKEY() <> 0
  n++
ENDDO
? "typeahead", n
// 100 files open at once
FOR i := 1 TO 100
  h := FCREATE("lmf" + LTRIM(STR(i)) + ".txt")
  IF h >= 0
    AADD(aH, h)
  ENDIF
NEXT
? "files", LEN(aH)
FOR i := 1 TO LEN(aH)
  FCLOSE(aH[i])
  FERASE("lmf" + LTRIM(STR(i)) + ".txt")
NEXT
// a #command's list of 20 (16 were kept), and 500 operators in one expression
? "list", LMLIST(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20)
n := 0 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1 + 1
? "terms", n
// the INIT procedures, all 70 of them
? "inits", ninit()
// a SORT of 2,500 records too wide for memory at once, on a 3,990-character field
DBCREATE("lmsw", {{"S", "C", 3990, 0}, {"K", "N", 5, 0}})
USE lmsw
FOR i := 1 TO 2500
  APPEND BLANK
  REPLACE s WITH STR((i * 7919) % 2500, 5), k WITH i
NEXT
SORT ON s TO lmsw2
USE lmsw2
nOk := 0
b := ""
DO WHILE !EOF()
  IF LEFT(s, 5) >= b
    nOk++
  ENDIF
  b := LEFT(s, 5)
  SKIP
ENDDO
? "sorted", LASTREC(), nOk
// 40 keys set, by SETKEY() and SET KEY
PUBLIC nk := 0
FOR i := 1 TO 20
  SETKEY(64 + i, {|| nk++})
NEXT
FOR i := 21 TO 40
  SET KEY 64 + i TO lkey
NEXT
KEYBOARD "hAT"
INKEY()
INKEY()
INKEY()
? "keys", nk
CLOSE DATABASES
FERASE("lmsw.dbf")
FERASE("lmsw2.dbf")
RETURN

FUNCTION lst
STATIC s0 := 0, s1 := 0, s2 := 0, s3 := 0, s4 := 0, s5 := 0, s6 := 0, s7 := 0, s8 := 0, s9 := 0, s10 := 0, s11 := 0, s12 := 0, s13 := 0, s14 := 0, s15 := 0, s16 := 0, s17 := 0, s18 := 0, s19 := 0
s0 := s0 + 1
s1 := s1 + 2
s2 := s2 + 3
s3 := s3 + 4
s4 := s4 + 5
s5 := s5 + 6
s6 := s6 + 7
s7 := s7 + 8
s8 := s8 + 9
s9 := s9 + 10
s10 := s10 + 11
s11 := s11 + 12
s12 := s12 + 13
s13 := s13 + 14
s14 := s14 + 15
s15 := s15 + 16
s16 := s16 + 17
s17 := s17 + 18
s18 := s18 + 19
s19 := s19 + 20
RETURN s16 + s19

FUNCTION mkb
LOCAL v0 := 1, v1 := 2, v2 := 3, v3 := 4, v4 := 5, v5 := 6, v6 := 7, v7 := 8, v8 := 9, v9 := 10, v10 := 11, v11 := 12, v12 := 13, v13 := 14, v14 := 15, v15 := 16, v16 := 17, v17 := 18, v18 := 19, v19 := 20
RETURN {|| v0 + v1 + v2 + v3 + v4 + v5 + v6 + v7 + v8 + v9 + v10 + v11 + v12 + v13 + v14 + v15 + v16 + v17 + v18 + v19}

FUNCTION mkbig
LOCAL w0 := 1, w1 := 1, w2 := 1, w3 := 1, w4 := 1, w5 := 1, w6 := 1, w7 := 1, w8 := 1, w9 := 1, w10 := 1, w11 := 1, w12 := 1
LOCAL w13 := 1, w14 := 1, w15 := 1, w16 := 1, w17 := 1, w18 := 1, w19 := 1, w20 := 1, w21 := 1, w22 := 1, w23 := 1, w24 := 1, w25 := 1
LOCAL w26 := 1, w27 := 1, w28 := 1, w29 := 1, w30 := 1, w31 := 1, w32 := 1, w33 := 1, w34 := 1, w35 := 1, w36 := 1, w37 := 1, w38 := 1
LOCAL w39 := 1, w40 := 1, w41 := 1, w42 := 1, w43 := 1, w44 := 1, w45 := 1, w46 := 1, w47 := 1, w48 := 1, w49 := 1, w50 := 1, w51 := 1
LOCAL w52 := 1, w53 := 1, w54 := 1, w55 := 1, w56 := 1, w57 := 1, w58 := 1, w59 := 1, w60 := 1, w61 := 1, w62 := 1, w63 := 1, w64 := 1
LOCAL w65 := 1, w66 := 1, w67 := 1, w68 := 1, w69 := 1, w70 := 1, w71 := 1, w72 := 1, w73 := 1, w74 := 1, w75 := 1, w76 := 1, w77 := 1
LOCAL w78 := 1, w79 := 1, w80 := 1, w81 := 1, w82 := 1, w83 := 1, w84 := 1, w85 := 1, w86 := 1, w87 := 1, w88 := 1, w89 := 1, w90 := 1
LOCAL w91 := 1, w92 := 1, w93 := 1, w94 := 1, w95 := 1, w96 := 1, w97 := 1, w98 := 1, w99 := 1, w100 := 1, w101 := 1, w102 := 1, w103 := 1
LOCAL w104 := 1, w105 := 1, w106 := 1, w107 := 1, w108 := 1, w109 := 1, w110 := 1, w111 := 1, w112 := 1, w113 := 1, w114 := 1, w115 := 1, w116 := 1
LOCAL w117 := 1, w118 := 1, w119 := 1, w120 := 1, w121 := 1, w122 := 1, w123 := 1, w124 := 1, w125 := 1, w126 := 1, w127 := 1, w128 := 1, w129 := 1
RETURN {|| w0 + w1 + w2 + w3 + w4 + w5 + w6 + w7 + w8 + w9 + w10 + w11 + w12 + w13 + w14 + w15 + w16 + w17 + w18 + w19 + w20 + w21 + w22 + w23 + w24 + w25 + w26 + w27 + w28 + w29 + w30 + w31 + w32 + w33 + w34 + w35 + w36 + w37 + w38 + w39 + w40 + w41 + w42 + w43 + w44 + w45 + w46 + w47 + w48 + w49 + w50 + w51 + w52 + w53 + w54 + w55 + w56 + w57 + w58 + w59 + w60 + w61 + w62 + w63 + w64 + w65 + w66 + w67 + w68 + w69 + w70 + w71 + w72 + w73 + w74 + w75 + w76 + w77 + w78 + w79 + w80 + w81 + w82 + w83 + w84 + w85 + w86 + w87 + w88 + w89 + w90 + w91 + w92 + w93 + w94 + w95 + w96 + w97 + w98 + w99 + w100 + w101 + w102 + w103 + w104 + w105 + w106 + w107 + w108 + w109 + w110 + w111 + w112 + w113 + w114 + w115 + w116 + w117 + w118 + w119 + w120 + w121 + w122 + w123 + w124 + w125 + w126 + w127 + w128 + w129}

FUNCTION f40(a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39)
RETURN a0 + a39

PROCEDURE p40
PARAMETERS a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16, a17, a18, a19, a20, a21, a22, a23, a24, a25, a26, a27, a28, a29, a30, a31, a32, a33, a34, a35, a36, a37, a38, a39
? "with", a0, a39
RETURN

PROCEDURE lkey
nk++
RETURN

FUNCTION ninit
RETURN pinit

INIT PROCEDURE lminit0
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit1
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit2
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit3
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit4
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit5
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit6
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit7
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit8
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit9
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit10
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit11
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit12
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit13
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit14
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit15
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit16
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit17
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit18
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit19
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit20
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit21
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit22
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit23
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit24
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit25
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit26
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit27
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit28
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit29
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit30
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit31
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit32
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit33
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit34
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit35
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit36
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit37
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit38
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit39
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit40
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit41
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit42
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit43
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit44
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit45
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit46
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit47
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit48
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit49
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit50
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit51
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit52
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit53
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit54
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit55
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit56
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit57
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit58
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit59
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit60
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit61
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit62
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit63
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit64
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit65
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit66
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit67
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit68
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN

INIT PROCEDURE lminit69
IF TYPE("pinit") <> "N"
  PUBLIC pinit := 0
ENDIF
pinit++
RETURN
