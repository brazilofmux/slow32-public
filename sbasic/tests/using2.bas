' PRINT USING's numbers, each line as QBasic 1.1 prints it
ON ERROR GOTO bad
FOR f = 1 TO 19
READ f$
RESTORE values
PRINT f$
FOR v = 1 TO 18
READ v#
PRINT "["; : PRINT USING f$; v#; : PRINT "]";
NEXT v
PRINT
RESTORE formats
FOR k = 1 TO f: READ skip$: NEXT k
NEXT f
PRINT USING "#.########## "; 1 / 3; 1# / 3; .1; .1#
' the format again, the text after a field, the line's end
PRINT USING "a## b##c "; 1; 2; 3
PRINT USING "##"; 1;
PRINT USING "!&\  \|"; "abc"; "de"; "fghijk"; "x"; ""; "y"
PRINT USING "_#_!## a\b"; 5
PRINT USING "## "; 1; TAB(10); 2; SPC(3); 3
' what it refuses
PRINT USING "abc"; 1
PRINT USING "##"; "a"
PRINT USING "!"; 5
PRINT USING "#########################"; 5
PRINT USING "##";
END
bad: PRINT "<"; ERR; ">": RESUME NEXT
formats:
DATA "#"
DATA "#.##"
DATA ".##"
DATA "+##.#"
DATA "##+"
DATA "##.#-"
DATA "$$##.##"
DATA "$$#,###.##"
DATA "**##.#"
DATA "**$##.##"
DATA "##,###.##"
DATA "##.##^^^^"
DATA "#.##^^^^"
DATA "+#.##^^^^"
DATA "##.##^^^^-"
DATA "#.###^^^^^"
DATA "+$$##.##"
DATA "########.########"
DATA "-##"
values:
DATA 0, 1, -1, 12, -12, 123, .5, -.5, .004, -.004, 9.995
DATA 1234.5, -1234.5, 12345.678, 1234567, 1E+10, -1E+10, 1E-10
