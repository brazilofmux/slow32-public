*> What random programs of calls found (cobol ISSUES-168; no oracle:
*> GnuCOBOL has neither the signatures nor RETURNING of a program).
identification division.
program-id. callorder.
environment division.
configuration section.
repository.
  program conv
  function bump
  function show2
  function hole
  function half.
data division.
working-storage section.
01 xr is external.
  05 xn pic s9(4).
  05 xt pic x(6).
01 t pic x(9) value "abcdefghi".
01 n pic s9(4) comp value 5.
01 f comp-2 value 3.
01 b binary-long.
01 r pic x(6).
01 len pic 9(4) value 3.
01 tb.
  05 e pic s9(4) occurs 3 value 7.
procedure division.
  *> arguments left to right, each before the function after it
  move 1 to xn
  move show2(xn + 1 bump(5)) to r display "1 " r
  move show2(bump(5) xn + 1) to r display "2 " r
  move 1 to xn
  move show2(e(xn) bump(2)) to r display "3 " r
  move 1 to xn
  call conv using by content xn + 1 bump(5) "zz" by value 1
  *> a part of an item is that item's storage
  call conv using by content 1 2 by reference t(2:4) by value 2 display "4 " t
  call conv using by content 1 2 by reference t(6:len + 1) by value 2 display "5 " t
  call conv using by content 1 2 by reference t(1:len) by value 2 display "6 " t
  *> BY VALUE as the parameter is described
  call conv using by content 1 2 "x" by value n - 9
  call conv using by content 1 2 "x" by value function rem(n, 3)
  call conv using by content 1 (n + 1) * 2 - n "x" by value f
  *> the result is the caller's after the return
  move "before" to xt
  call "res" using xt returning xt display "7 " xt
  *> a last ANY LENGTH parameter left out; a contained program's signature
  display "8 " hole() hole("abc") hole(t(1:len))
  call "inner" as nested using by content n + 0.5 "long text"
  *> a float among a function's arguments is not the statement's
  compute b = half(f + 0) * 1 display "9 " b
  stop run.
identification division.
program-id. inner.
data division.
linkage section.
01 a pic s9(3)v99 comp-3.
01 c pic x(4).
procedure division using a c.
  display "inner " a " [" c "]"
  move show2(12 0) to c
  goback.
end program inner.
end program callorder.

identification division.
program-id. conv.
data division.
working-storage section.
01 xr is external.
  05 xn pic s9(4).
  05 xt pic x(6).
linkage section.
01 a pic s9(4).
01 b pic s9(4).
01 c pic x(4).
01 v pic 9(4) comp.
procedure division using a b c by value v.
  display "conv " a " " b " [" c "] " v
  if v = 2 move "WXYZ" to c end-if
  goback.
end program conv.

identification division.
program-id. res.
data division.
working-storage section.
01 xr is external.
  05 xn pic s9(4).
  05 xt pic x(6).
linkage section.
01 a pic x(6).
01 r pic x(6).
procedure division using a returning r.
  move "after" to r
  display "res " xt " " a
  goback.
end program res.

identification division.
function-id. bump.
data division.
working-storage section.
01 xr is external.
  05 xn pic s9(4).
  05 xt pic x(6).
linkage section.
01 a pic s9(4).
01 r pic s9(4).
procedure division using a returning r.
  move a to xn
  compute r = a * 10
  goback.
end function bump.

identification division.
function-id. show2.
data division.
linkage section.
01 a pic s9(4).
01 b pic s9(4).
01 r pic x(6).
procedure division using a b returning r.
  move spaces to r
  string a(3:2) "," b(2:3) delimited by size into r
  goback.
end function show2.

identification division.
function-id. hole.
data division.
linkage section.
01 a pic x any length.
01 r pic 9.
procedure division using optional a returning r.
  if a is omitted move 0 to r else compute r = function length(a) end-if
  goback.
end function hole.

identification division.
function-id. half.
data division.
linkage section.
01 a pic s9(4)v99 comp.
01 r pic s9(3)v9.
procedure division using a returning r.
  move -0.5 to r
  goback.
end function half.
