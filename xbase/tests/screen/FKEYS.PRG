* SET FUNCTION: an F-key types its string, a ; in it Enter
SET FUNCTION 2 TO "hello"
SET FUNCTION "F3" TO "abc;"
CLEAR
ACCEPT "Name: " TO n
? "got", n
x = SPACE(10)
@ 5, 0 SAY "GET" GET x
READ
@ 7, 0 SAY "x is " + x
