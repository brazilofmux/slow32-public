* ACCEPT, INPUT and WAIT start a new line, and take any expression as
* their prompt (dBASE III and Clipper alike); WAIT ends no line
p = "Who? "
?? "before"
ACCEPT p TO a
ACCEPT "X" + "Y? " TO b
?? "[" + a + b + "]"
WAIT TO c
?? "|" + c + "|"
INPUT 3 TO n
? n
