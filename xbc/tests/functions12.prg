// Chapter 12 compiled (Clipper 5.2): STRTRAN's start and count, PAD of
// numbers and dates and its cut, the MEMOLINE family with wrap off,
// TRANSFORM's @C, @X, @B and @Z, TYPE() of a value, LOG() of zero,
// MAX() and MIN() of dates, FoxPro's BETWEEN() of any type; the record
// locks (DBRLOCK, DBRLOCKLIST, DBRUNLOCK, UNLOCK), the drivers (RDDLIST,
// RDDNAME, RDDSETDEFAULT), COMMIT, and READUPDATED, READFORMAT and
// GETDOSETKEY
LOCAL s := "To compute, or not to compute?", e
LOCAL m := "The quick brown fox jumps over the lazy dog" + CHR(13) + CHR(10) + "Line two"
? STRTRAN(s, "compute", "be")
? STRTRAN(s, "compute", "be", 2)
? STRTRAN(s, "compute", "be", 1, 1)
? STRTRAN(s, "compute")
? "[" + PADL(12, 5) + "]", "[" + PADR(CTOD("01/02/85"), 10, "*") + "]", "[" + PADC("ab", 5) + "]"
? "[" + PADL("abcdef", 3) + "]", "[" + PADR("abcdef", 3) + "]", "[" + PADC("abcdef", 3) + "]"
? MLCOUNT(m, 20), MLCOUNT(m, 20, 4, .F.)
? "[" + MEMOLINE(m, 20, 3) + "]", "[" + MEMOLINE(m, 20, 4) + "]", "[" + MEMOLINE(m, 20, 9) + "]"
? "[" + MEMOLINE(m, 20, 1, 4, .F.) + "]", "[" + MEMOLINE(m, 20, 2, 4, .F.) + "]"
? "[" + TRANSFORM(5, "@C 999") + "]", "[" + TRANSFORM(-5, "@C 999") + "]", "[" + TRANSFORM(0, "@C 999") + "]"
? "[" + TRANSFORM(-5, "@X 999") + "]", "[" + TRANSFORM(-5, "@BX 999") + "]", "[" + TRANSFORM(-5, "@X") + "]"
? "[" + TRANSFORM(0, "@Z") + "]", "[" + TRANSFORM(5, "@B") + "]", "[" + TRANSFORM(1.99, "99") + "]"
? LOG(0), MAX(CTOD("01/02/85"), CTOD("01/03/85")), MIN(CTOD("01/02/85"), CTOD("01/03/85"))
? BETWEEN("m", "a", "z"), BETWEEN(CTOD("01/02/85"), CTOD("01/03/85"), CTOD("01/04/85")), BETWEEN(5, 1, 9)
ERRORBLOCK({|x| BREAK(x)})
BEGIN SEQUENCE
   ? TYPE(5)
RECOVER USING e
   ? "TYPE(5):", e:subsystem, e:subCode, e:description
END SEQUENCE
DBCREATE("LOCKT", {{"N", "N", 3, 0}})
USE LOCKT
APPEND BLANK
APPEND BLANK
APPEND BLANK
? RDDNAME(), LEN(RDDLIST()), RDDLIST(1)[1], RDDLIST(2)[2], RDDSETDEFAULT("DBFNTX")
GO 2
? RLOCK(), LEN(DBRLOCKLIST()), DBRLOCKLIST()[1]
? DBRLOCK(3), DBRLOCK(1), DBRLOCK(9), LEN(DBRLOCKLIST())
DBRUNLOCK(3)
? DBRLOCKLIST()[1], DBRLOCKLIST()[2]
? FLOCK(), LEN(DBRLOCKLIST())
DBRLOCK(3)
UNLOCK
? LEN(DBRLOCKLIST())
DBRLOCK(3)
COMMIT
USE
? RDDNAME() + "|", LEN(DBRLOCKLIST())
FERASE("LOCKT.DBF")
? READFORMAT() == NIL, READUPDATED(.T.), READUPDATED(), UPDATED()
READUPDATED(.F.)
READFORMAT({|| QOUT("format ran")})
READMODAL({})
READFORMAT(NIL)
READMODAL({})
n := 5
g := GETNEW(1, 1, {|x| IIF(PCOUNT() > 0, n := x, n)}, "n")
GETDOSETKEY({|p, l, v| n := 9}, g)
? n, g:buffer
