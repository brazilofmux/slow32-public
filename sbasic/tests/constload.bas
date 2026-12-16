REM a CONST is read, not run: its value, its type, and where it stands
DECLARE SUB p (a)
DECLARE SUB q ()
CONST a = 5, b% = 2.5, third = 1 / 3, t# = 1 / 3, w$ = "it"
PRINT a; a%; b; b%; w; w$
PRINT third * 3#; t * 3; LEN(w)
CONST s! = 16777217, l = 16777217, tenth = .1 + .2
PRINT s; s * 1#; l; tenth * 1#
CONST yes = -1, no = NOT yes, big = 200& * 200, less = 3 < 2, same = "x" = "x"
PRINT yes; no; big; less; same
GOTO 10
CONST past = 7
10 PRINT past
IF 0 THEN
CONST inner = 8
END IF
PRINT inner
CONST n = 4
TYPE r
 f AS STRING * n
 g AS INTEGER
END TYPE
DIM x AS r, y(n TO n * 2), z(3) AS STRING * n
x.f = "abcdef": x.g% = 3: z(1) = "pq"
PRINT x.f; x.g; LBOUND(y); UBOUND(y); z(1); "|"
p 7.5
q
PRINT a

SUB p (a)
PRINT a; a%
END SUB

SUB q
PRINT a; inner; w
FOR i = 1 TO 0
CONST a = 6
NEXT
PRINT a
END SUB
