identification division.
program-id. revtrim.
*> A function's argument that is another function's result of run-time
*> length -- TRIM's -- is passed at that length.  REVERSE(TRIM(x)) was
*> as long as x, the trimmed spaces reversed onto its front; found
*> writing the manual's chapter on functions (cobol ISSUES-144).
data division.
working-storage section.
01 name pic x(12) value "  Ada Byron".
01 num  pic x(10) value "  42  ".
01 r    pic z(4)9.
procedure division.
    display "[" function reverse(function trim(name)) "]"
    move function length(function reverse(function trim(name))) to r
    display r
    display "[" function reverse(function trim(name))(1:3) "]"
    display "[" function reverse(function trim(name trailing)) "]"
    compute r = function numval(function trim(num)) + 1
    display r
    move function ord(function trim(name)) to r
    display r
    stop run.
