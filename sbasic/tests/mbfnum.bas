' Microsoft's binary numbers, as GW-BASIC's files hold them
ON ERROR GOTO 900
DEFDBL D
CALL show(MKSMBF$(.1)): CALL show(MKSMBF$(-3)): CALL show(MKSMBF$(0))
CALL show(MKDMBF$(.1#)): CALL show(MKDMBF$(-3))
x = 1.2E+38: PRINT CVSMBF(MKSMBF$(x)); CVDMBF(MKDMBF$(-.1#)); CVDMBF(MKDMBF$(1# / 3))
PRINT CVSMBF(MKSMBF$(1E-38)); CVSMBF("abcd") / 3; CVDMBF("abcdefgh") / 3
PRINT CVSMBF(CHR$(1) + CHR$(2) + CHR$(3) + CHR$(1)); CVSMBF(MKSMBF$(1.7E+38))
PRINT MKSMBF$(x * 2)
d = 1D+300: PRINT MKDMBF$(d)
PRINT CVSMBF("ab")
PRINT CVDMBF("abc")
END
900 PRINT "error"; ERR: RESUME NEXT
SUB show (s$)
FOR i = 1 TO LEN(s$): PRINT ASC(MID$(s$, i, 1)); : NEXT
PRINT
END SUB
