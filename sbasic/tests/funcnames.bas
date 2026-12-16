' a FUNCTION's type is its suffix's or the DEFtype's where it is defined,
' and its name alone is it anywhere; a parameter or a STATIC may have a
' declared FUNCTION's name, and hides it
DECLARE FUNCTION whole% (a%)
DECLARE FUNCTION frac! ()
DECLARE FUNCTION nm$ ()
DECLARE FUNCTION nine ()
DEFINT A-Z
PRINT whole(1); frac; frac * 2; nm
x! = frac: PRINT x!
hides 4: hides 4
PRINT nine
FUNCTION whole (a)
    whole = a + 1.6
END FUNCTION
FUNCTION frac!
    frac = 1.5
END FUNCTION
FUNCTION nm$
    nm = "name"
END FUNCTION
SUB hides (nine!)
    STATIC nm%
    nine! = nine! + .5: nm% = nm% + 1
    PRINT nine!; nm%
    plus nm%: PRINT nm%
END SUB
SUB plus (n)
    n = n + 10
END SUB
DEFSNG A-Z
FUNCTION nine
    nine = 9.5
END FUNCTION
