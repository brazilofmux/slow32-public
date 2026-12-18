* Text after an expression is an error, as in dBASE III (it was passed
* over: ? 1 2 printed 1, x = 1 2 set x to 1)
* oracle-skip: the compiler refuses it, as Clipper's does (C2001)
? 1 2
x = 1 2
STORE 3 4 TO y
?? "e" "f"
? "end"
