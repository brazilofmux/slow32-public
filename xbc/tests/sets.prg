// SET as Clipper 5.2 has it: a toggle's (lFlag), SET DATE FORMAT's
// picture and SET(_SET_DATEFORMAT), USA, and a SET or CLEAR Clipper has
// no such command for (SET FIELDS, dBASE III PLUS's) refused
* oracle-skip: set.ch's names, and SET FIELDS, which the interpreter has
LOCAL lOn := .T.
SET EXAC (lOn)
? "abc" = "ab", SET(_SET_EXACT)
SET EXACT OFF
? "abc" = "ab"
d := CTOD("03/14/87")
SET DATE FORMAT TO "yyyy-mm-dd"
? d, SET(_SET_DATEFORMAT), CTOD("1999-12-31")
SET CENTURY OFF
? d, SET(_SET_DATEFORMAT)
SET DATE USA
? d
SET(_SET_DATEFORMAT, "dd mm yyyy")
? d, CTOD("01 02 2003")
SET DATE AMERICAN
SET CENTURY OFF
? d, DTOC(d)
BEGIN SEQUENCE
   ERRORBLOCK({|e| BREAK(e)})
   SET FOO ON
RECOVER USING e
   ? "err", e:description
END
BEGIN SEQUENCE
   SET FIELDS TO name
RECOVER USING e
   ? "err", e:description
END
BEGIN SEQUENCE
   CLEAR FIELDS
RECOVER USING e
   ? "err", e:description
END
SET DECIMALS TO 18
? 1/3
