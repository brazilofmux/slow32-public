* Values as dBASE III PLUS takes them (the xBase manual, chapter 4)
* oracle-skip: dBASE III PLUS values (number comparison, CTOD, DISPLAY MEMORY, .MEM widths), which Clipper takes otherwise
? 0.1 + 0.2 = 0.3, 1/3*3 = 1, 0.1 + 0.2 > 0.3
? 1 = 1.000000000000056, 1 = 1.000000000000058, 1 > 1.00000000000005
x = 0.7 + 0.1
? INT(x * 10), x * 10 = 8
? CTOD("02/30/26"), CTOD("13/01/26"), CTOD("00/10/26"), CTOD("02/29/24")
? CTOD(" 1/ 2/ 3"), CTOD("12/17"), EMPTY(CTOD("12/17"))
? TYPE("1+"), TYPE("nosuch"), TYPE("x")
PUBLIC clipper
? clipper
RELEASE clipper
c0 = ""
n1 = 1.5
n2 = -123456.789
d1 = CTOD("12/17/26")
l1 = .F.
PUBLIC p2
p2 = 7
n3 = 12.345
SAVE ALL LIKE n3 TO data4
RELEASE n3
RESTORE FROM data4 ADDITIVE
? n3 * 2
ERASE data4.mem
DO data4sub
RETURN

PROCEDURE data4sub
PRIVATE c0
c0 = "x"
DISPLAY MEMORY
RETURN
