* Variables hidden and given back, as dBASE III PLUS hides them (the
* xBase manual, chapter 4): PRIVATE ALL [LIKE | EXCEPT], and a PUBLIC
* hidden by a PRIVATE that is PUBLIC again when the call returns; CLEAR
* MEMORY and RESTORE release the callers' variables and PUBLICs too; a
* macro of no string variable is left as written
p1 = 1
q1 = 3
DO pa_like
? "after LIKE:", LTRIM(STR(p1)), LTRIM(STR(q1)), TYPE("pnew")
DO pa_except
? "after EXCEPT:", LTRIM(STR(p1)), LTRIM(STR(q1))
DO pa_all
? "after ALL:", LTRIM(STR(p1)), LTRIM(STR(q1))
DO pa_outer
? "PUBLIC kept:", TYPE("pubv")
DO pa_clear
RETURN

PROCEDURE pa_like
PRIVATE ALL LIKE p?
? "in LIKE:", TYPE("p1"), TYPE("q1")
p1 = 10
pnew = 5
q1 = 30
RETURN

PROCEDURE pa_except
PRIVATE ALL EXCEPT p?
? "in EXCEPT:", TYPE("p1"), TYPE("q1")
p1 = 11
q1 = 31
RETURN

PROCEDURE pa_all
PRIVATE ALL
? "in ALL:", TYPE("p1"), TYPE("q1")
p1 = 12
q1 = 32
RETURN

PROCEDURE pa_outer
PUBLIC pubv
pubv = 1
DO pa_hide
RETURN

PROCEDURE pa_hide
PRIVATE pubv
pubv = 2
RETURN

PROCEDURE pa_clear
? "a &nosuch b, &p1 c"
SAVE TO paclr
DO pa_clr2
? "CLEAR MEMORY:", TYPE("p1"), TYPE("pubv")
p1 = 1
PUBLIC pubv
DO pa_rest
? "RESTORE:", TYPE("p1"), TYPE("pubv"), TYPE("q1")
ERASE paclr.mem
RETURN

PROCEDURE pa_clr2
CLEAR MEMORY
RETURN

PROCEDURE pa_rest
RESTORE FROM paclr
? "restored:", TYPE("p1"), TYPE("pubv"), TYPE("q1")
RETURN
