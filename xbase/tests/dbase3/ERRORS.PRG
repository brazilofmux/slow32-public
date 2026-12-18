* Errors as dBASE III PLUS 1.1 has them (ERRORS.TXT is what it wrote
* running this): ERROR() and MESSAGE() under ON ERROR, the handler's
* RETRY and RETURN, the execution errors and the values they leave,
* which operator errors are 107 and which 9, a table open twice
SET SAFETY OFF
SET TALK OFF
SET ALTERNATE TO eout
SET ALTERNATE ON
USE staff
COPY TO notdbf.dbf SDF FIELDS name NEXT 1
USE
ON ERROR DO errh
? "1"
USE nofile
? "4"
USE staff
GO BOTTOM
SKIP
SKIP
? "5"
GO 999
? "9"
x = 1 + "a"
? "10"
? 1 +
? "11"
? SUBSTR(1, 1)
? "12"
? nosuchvar
? "13"
SELECT nosuch
? "15"
USE notdbf
? "16"
FOO BAR
? "31"
? NOFN(1)
? "35"
? "abc
? "36"
USE staff
IF 1
ENDIF
? "8"
? (1 + 2
? "37"
GO TOP
SKIP -1
SKIP -1
? "26"
SEEK "x"
? "40"
CONTINUE
? "43"
? UPPER(1)
? "45"
? FIELD(500)
? "48"
? SQRT(-1)
? "56"
? CHR(300)
? "57"
? SPACE(-1)
? "60"
? SUBSTR("abc", 0)
? "92"
? "a", 1 + "x"
? "after a line in error"
* operators: 107 when the left operand's type has no such operator,
* else 9
d = DATE()
? "a" / 2
? "a" * 2
? 2 * "a"
? 2 / "a"
? "a" - 1
? 1 - "a"
? "a" + 1
? 1 + "a"
? d * 2
? d / 2
? d - "a"
? "a" - d
? d + "a"
? .T. + 1
? 1 + .T.
? .T. * 2
? 2 ^ "a"
? "a" ^ 2
? "a" ** 2
? -"a"
? -d
? -.T.
? .NOT. "a"
? .NOT. d
? "a" .AND. .T.
? "a" < 1
? d < 1
? "a" $ 1
? 1 $ "a"
? d = "a"
? 1 = .T.
* a table open in another area; again in its own is no error
USE staff
? "u2", "STAFF" $ UPPER(DBF())
SELECT 2
USE staff
? "u4", "STAFF" $ UPPER(DBF())
SELECT 1
USE
SELECT 2
USE staff
? "u5", "STAFF" $ UPPER(DBF())
* RETRY runs the line again, RETURN goes on after it
ON ERROR DO errr
PUBLIC tries
tries = 0
USE nofile
? "after RETRY", tries
ON ERROR
* execution errors: a message, a value, and the program goes on
x = SQRT(-1)
? "t", TYPE("x"), x, x + 1, x = 0, STR(x, 10, 2), LEN(STR(x))
y = LOG(0)
? "y", y, y = 0
c = CHR(300)
? "c", ASC(c), LEN(c)
s = SPACE(70000)
? "s", LEN(s), TYPE("s")
r = REPLICATE("ab", 40000)
? "r", LEN(r), TYPE("r")
u = SUBSTR("abc", 9)
? "u", LEN(u), TYPE("u")
w = SPACE(-1)
? "w", LEN(w)
z = CHR(-1)
? "z", ASC(z), LEN(z)
? "end"
CLOSE ALTERNATE
