*> MAX, MIN, ORD-MAX and ORD-MIN of strings (cobol ISSUES-169): of a
*> table of more than 64 elements, the rest left out; of functions,
*> taken for numbers; inside one another, the lists run together; of
*> results of different lengths.  And integer functions of integers.
*> No oracle: GnuCOBOL 4 refuses ALL subscripts of an unqualified table here.
identification division.
program-id. fnmaxtext.
data division.
working-storage section.
01 g.
  05 t pic x(3) occurs 100 value "bbb".
01 a pic x(4) value "Xy".
01 n pic s9(4) value 17.
01 m pic s9(4) value 5.
01 r pic s9(4).
01 k pic 9(8) comp value 3.
procedure division.
  move "zzz" to t(90) move "aaa" to t(77)
  display "[" function max(t(all)) "][" function min(t(all)) "]"
  compute r = function ord-max(t(all)) display r
  compute r = function ord-min(t(all)) display r
  display "[" function max(function reverse("abc") function upper-case("zz")) "]"
  display "[" function max(function lower-case(a)) "]"
  display "[" function min("m" function max("b" "c") function max("n" "o")) "]"
  compute r = function ord-max("a" function max("b" "z") "q") display r
  display "[" function reverse(function max(a "W")) "]"
  if function max(function char(66) "A") = "A" display "yes" else display "no" end-if
  *> MAX of integers is an integer function: MOD takes it
  compute r = function mod(function max(n m), function min(m n)) display r
  compute r = function mod(function sum(n m k), 4) display r
  display "[" function char(function range(n 80 90)) "]"
  *> five results live at once
  if function upper-case("aa") = function lower-case(function reverse(function upper-case(function reverse("AA"))))
     display "same" else display "differ" end-if
  stop run.
