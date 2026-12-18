* The functions of chapter 12, as dBASE III PLUS 1.1 gives them (its
* output is test_functions12's, byte for byte).
SET TALK OFF
ON ERROR ? "error", ERROR()
* SUBSTR: 0 is the null string, a negative length the rest; a start
* outside the string is error 62.  (dBASE III runs no ON ERROR for an
* error straight after another, hence y = 1.)
? "[" + SUBSTR("abcdef", 0, 2) + "]", "[" + SUBSTR("abcdef", 2, -1) + "]", "[" + SUBSTR("abcdef", 6) + "]"
x = SUBSTR("abcdef", 7)
y = 1
x = SUBSTR("abcdef", -1)
y = 1
x = SPACE(-1)
y = 1
x = CHR(256)
y = 1
x = SQRT(-1)
y = 1
x = LOG(0)
y = 1
x = STR(1, 4, 4)
y = 1
* STR: no width is ten, a negative width ten, 0 the null string
? "[" + STR(5, 0) + "]", "[" + STR(5, -1) + "]", "[" + STR(5, -1, 2) + "]", "[" + STR(5, 19, 2) + "]"
* widths: ASC four columns, FKMAX three; MOD the dividend's
? ASC("A"), FKMAX(), FKLABEL(1), FKLABEL(9), "[" + FKLABEL(10) + "]"
? MOD(7, -3), MOD(-7, 3), MOD(7.5, 2), MOD(7, 3.0)
* TRANSFORM: the number rounded to SET DECIMALS, then cut
? TRANSFORM(1.99, "99"), TRANSFORM(1.56, "9.9"), TRANSFORM(1.996, "9.99"), TRANSFORM(-0.006, "99.99"), TRANSFORM(-0.004, "99.99")
SET DECIMALS TO 0
? TRANSFORM(1.5, "9"), TRANSFORM(2.5, "9"), TRANSFORM(1.56, "9.9")
SET DECIMALS TO 4
? TRANSFORM(1.996, "9.99"), TRANSFORM(-0.006, "99.99")
SET DECIMALS TO 2
* the functions: @C after a positive number, @X after a negative one,
* @( around the field, @B left, $ filling
? "[" + TRANSFORM(5, "@C 999") + "]", "[" + TRANSFORM(-5, "@C 999") + "]", "[" + TRANSFORM(0, "@C 999") + "]"
? "[" + TRANSFORM(-5, "@X 999") + "]", "[" + TRANSFORM(-5, "@CX 999") + "]", "[" + TRANSFORM(-5, "@BX 999") + "]"
? "[" + TRANSFORM(-5, "@( 999") + "]", "[" + TRANSFORM(5, "@( 999") + "]", "[" + TRANSFORM(-500, "@( 999") + "]"
? "[" + TRANSFORM(-5, "@(B 999") + "]", "[" + TRANSFORM(5, "@C( 999") + "]", "[" + TRANSFORM(-12, "@( $999") + "]"
? "[" + TRANSFORM(12, "9$99") + "]", "[" + TRANSFORM(12, "$,$$$") + "]", "[" + TRANSFORM(12, "*999") + "]"
? "[" + TRANSFORM(5, "@B") + "]", "[" + TRANSFORM(-5, "@X") + "]", "[" + TRANSFORM(-5, "@(") + "]", "[" + TRANSFORM(5, "@C") + "]"
* dates: 00/00/00 is the blank date; a zero day or month carries back
? CTOD("00/00/00"), CTOD("00/05/85"), CTOD("05/00/85"), CTOD("02/30/85")
ON ERROR
