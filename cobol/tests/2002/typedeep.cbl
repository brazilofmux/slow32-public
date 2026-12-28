*> Types of types, deep (cobol ISSUES-183): the levels of an expansion go
*> on past 49, and none of them is a level 66, 77, 78 or 88 entry; nor do
*> they run out at 99.  The types' own 66 and 88 entries stay theirs.
*> No oracle: GnuCOBOL's levels are its own.
identification division.
program-id. typedeep.
data division.
working-storage section.
01 t-1 typedef.
   03 a1.
      17 a2 pic x value "a".
         88 is-a value "a".
      17 a3 occurs 2.
         21 a4 pic 9(3) value 7.
   03 a5 pic x value "z".
01 t-2 typedef.
   07 b1.
      18 b2 type t-1.
      18 b3 pic x value "b".
01 t-3 typedef.
   14 c1.
      27 c2 type t-2.
      27 c3 pic x value "c".
01 t-4 typedef.
   10 d1.
      35 d2 type t-3.
      35 d3 pic x value "d".
01 t-5 typedef strong.
   40 e1.
      45 e2 type t-4.
      45 e3 pic x value "e".
01 r.
   05 r1.
      49 r2 type t-4.
      49 r3 pic x value "r".
01 q type t-5.
procedure division.
main-1.
    display function length (r) " " r
    display function length (q) " " a5 of q e3 of q c3 of q
    if is-a of r display "is a" end-if
    move 12 to a4 of r (2)
    move "y" to a2 of q
    if is-a of q display "wrong" else display "is not" end-if
    display a1 of r " " b1 of r " " d1 of r " " e1 of q
    stop run.
