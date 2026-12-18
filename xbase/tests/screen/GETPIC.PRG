* GETs through pictures: @!, 999, a date, a logical, !X
CLEAR
name = SPACE(10)
age = 0
d = CTOD("")
ok = .F.
code = "ab"
@ 1,0 SAY "Name" GET name PICTURE "@!"
@ 2,0 SAY "Age" GET age PICTURE "999" RANGE 1, 120
@ 3,0 SAY "Date" GET d
@ 4,0 SAY "OK" GET ok
@ 5,0 SAY "Code" GET code PICTURE "!X"
READ
@ 7,0 SAY name + "|"
@ 8,0 SAY age
@ 9,0 SAY d
@ 10,0 SAY ok
@ 11,0 SAY code + "|"
