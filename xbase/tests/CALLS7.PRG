* Calls: chapter 7 of the manual, each part held to dBASE III PLUS
* but the recursion past its 20 DOs and the missing file's message
* oracle-skip: RETURN TO MASTER and dBASE III's numbers are not Clipper's
SET TALK OFF
SET PROCEDURE TO callproc
a = 1
b = "x"
c = 5
DO addone WITH a, (b), c + 1
? a, b, c
x = 10
DO priv
? "x now", x
DO setnew
? "made", TYPE("newvar")
d = DATE()
DO addone WITH d, b, c
? d - DATE()
v1 = 1
v2 = 2
v3 = 3
v4 = 4
v5 = 5
v6 = 6
v7 = 7
v8 = 8
v9 = 9
v10 = 10
v11 = 11
v12 = 12
v13 = 13
v14 = 14
v15 = 15
v16 = 16
v17 = 17
v18 = 18
v19 = 19
v20 = 20
v21 = 21
v22 = 22
v23 = 23
v24 = 24
v25 = 25
v26 = 26
v27 = 27
v28 = 28
v29 = 29
v30 = 30
v31 = 31
v32 = 32
v33 = 33
v34 = 34
v35 = 35
v36 = 36
v37 = 37
v38 = 38
v39 = 39
v40 = 40
v41 = 41
v42 = 42
v43 = 43
v44 = 44
v45 = 45
v46 = 46
v47 = 47
v48 = 48
v49 = 49
v50 = 50
v51 = 51
v52 = 52
v53 = 53
v54 = 54
v55 = 55
v56 = 56
v57 = 57
v58 = 58
v59 = 59
v60 = 60
v61 = 61
v62 = 62
v63 = 63
v64 = 64
v65 = 65
v66 = 66
v67 = 67
v68 = 68
v69 = 69
v70 = 70
DO hide
? v1, v33, v65, v70
DO hideall
? v1, v33, v65, v70
x = 2
y = 2.5
w = 1.125
? "3", x*x*x
? "4", x*x*x*x
? "10", x*x*x*x*x*x*x*x*x*x
? y*y*y*y
? w*w*w*w
? x*x*x*x+1
? (x*x*x*x)/x
? 1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1+1
? 2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2*2
? 1234567890123456.25
? 12345678901234567.5
? 123456789012345678.5
? 1234567890123456.125
? -1234567890123456789
? -12345678901234567890
? 1E19
? 9.9E19
? 0.5*0.0000000000000001
? 12.5*0.00000000000000001
? "["+STR(12345678901)+"]"
? "["+STR(-1234567890)+"]"
? "["+STR(1E19,19)+"]"
? "["+STR(123.456,5,2)+"]"
? "["+STR(1E25,15)+"]"
? "["+STR(1E25,5)+"]"
? "["+STR(1E25,7)+"]"
x = 2
y = x*x*x*x*x*x*x*x
? y
z = 1.125
z = z*z*z*z*z
? z
v = 12345678901234567890
? v
u = -x*x*x*x*x
? u
DO deep WITH 1
? fact(20)
* -- a DO of a file that is not there, answered with Ignore
DO nosuchprogram
? "past it"
* -- last: dBASE III's master here is its harness, which ends
y = 1
DO chain1
? "back", y
? "end"
