* Expressions as dBASE III PLUS evaluates and shows them (the xBase
* manual, chapter 5)
* oracle-skip: dBASE III PLUS widths, blank dates and STR rounding, which Clipper takes otherwise
? 2 ^ 3 ^ 2, -2 ^ 2, 2 ^ -1
? 2 ^ 3
? 2.5 ^ 2
? 2.123 ^ 2
? 1234567 ^ 2
? 123456789 ^ 2
? -(123456789 ^ 2)
? 1234567 ^ 2 * -1
SET DECIMALS TO 4
? 2 ^ 3
SET DECIMALS TO 2
? SQRT(1E18), SQRT(1E30)
? "" $ "abc", AT("", "abc"), "b" $ "abc"
d = CTOD("03/01/24")
b = CTOD("")
? b < d, b > d, d < b, b = d, b <> d, b = b, b <> b
? b + 1, b - 1, d - b, b - d
? "[" + CDOW(b) + "]", "[" + CMONTH(b) + "]"
? STR(0.125, 5, 2), STR(1.005, 5, 2), STR(2.5, 3, 0), STR(-2.5, 3, 0)
