identification division.
program-id. comp5move.
*> A COMP-5 integer moved to an alphanumeric item gives its PICTURE's digits,
*> as COMP does, not the field's capacity, which DISPLAY shows.  An
*> implementor usage: default dialect.
data division.
working-storage section.
77 a5 pic 9(8) comp-5 value 1234.
77 b5 pic 9(4) comp-5 value 12.
77 c5 pic 9(2) comp-5 value 7.
77 s5 pic s9(4) comp-5 value -12.
77 e5 pic s9(12) comp-5 value 345.
77 big pic 9(4) comp-5.
77 x8 pic x(8).
77 x4 pic x(4).
77 x2 pic x(2).
77 x14 pic x(14).
77 xe pic xbxxxx.
01 xj pic x(6) justified right.
procedure division.
main-1.
    move a5 to x8 display "[" x8 "]"
    move b5 to x4 display "[" x4 "]"
    move c5 to x2 display "[" x2 "]"
    move s5 to x4 display "[" x4 "]"
    move e5 to x14 display "[" x14 "]"
    move 60012 to big move big to x8 display "[" x8 "]"
    move a5 to xe display "[" xe "]"
    move b5 to xj display "[" xj "]"
    display a5 " " b5
    stop run.
