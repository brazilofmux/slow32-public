*> Two functions of one source, each with an ANY LENGTH parameter: each
*> parameter's length is its own argument's, before and after a call of
*> the other (cobol ISSUES-168).  No oracle: GnuCOBOL 4 dies in OUTER.
identification division.
function-id. inner.
data division.
linkage section.
01 a pic x any length.
01 r pic 9(4).
procedure division using a returning r.
  compute r = function length(a)
  goback.
end function inner.

identification division.
function-id. outer.
environment division.
configuration section.
repository.
  function inner.
data division.
linkage section.
01 a pic x any length.
01 r pic 9(4).
procedure division using a returning r.
  compute r = inner("twelve chars")
  display "[" a "] " function length(a) " " r
  compute r = function length(a)
  goback.
end function outer.

identification division.
program-id. anylentwo.
environment division.
configuration section.
repository.
  function outer.
data division.
working-storage section.
01 r pic 9(4).
01 t pic x(3) value "abc".
procedure division.
  move outer(t) to r
  display r
  stop run.
end program anylentwo.
