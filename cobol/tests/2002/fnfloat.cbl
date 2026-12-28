*> The exact intrinsic functions of COMP-1 and COMP-2 arguments (cobol
*> ISSUES-167): each took such an argument for zero.  A float is taken as
*> the shortest decimal that reads back as it.  No oracle: GnuCOBOL's
*> decimals of a float are its own.
identification division.
program-id. fnfloat.
data division.
working-storage section.
01 f comp-2 value 2.
01 g comp-1 value 2.1.
01 h comp-2.
01 k comp-2 value -7.25.
01 z pic s9(4)v99 comp value 1.5.
01 d pic s9(4)v9(4).
01 n pic s9(4).
01 big comp-2 value 123456789012.
01 w pic s9(14).
procedure division.
  move 0.3 to h
  compute d = function abs(k) display "abs " d
  compute d = function abs(g) display "abs comp-1 " d
  move function abs(h) to d display "abs 0.3 " d
  if function abs(h) = h display "abs is it" else display "abs is not it" end-if
  compute d = function max(f k z) display "max " d
  compute d = function min(f k z) display "min " d
  compute n = function ord-max(z f k) display "ord-max " n
  compute n = function ord-min(z f k) display "ord-min " n
  compute d = function sum(f k z) display "sum " d
  compute d = function range(f k z) display "range " d
  compute d = function midrange(f k z) display "midrange " d
  compute d = function rem(k, f) display "rem " d
  compute n = function integer(k) display "integer " n
  compute n = function integer-part(k) display "integer-part " n
  compute d = function fraction-part(k) display "fraction-part " d
  compute n = function sign(k) display "sign " n
  compute w = function abs(big) + 1 display "big " w
  compute d = function rem(f * 2 + z, 3) display "rem of a sum " d
  stop run.
