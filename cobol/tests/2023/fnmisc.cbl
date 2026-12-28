*> What random programs of functions found (cobol ISSUES-169; no oracle:
*> GnuCOBOL 4 has not all of these).
identification division.
program-id. fnmisc.
data division.
working-storage section.
01 x pic x(6) value "ab cab".
01 f comp-1 value -3711.9.
01 r pic s9(8)v99.
01 q pic s9(6)v9(6).
01 k pic s9(5)v9 value 49254.8.
01 i pic 9 value 2.
procedure division.
  *> LAST with a count was the count when nothing matched
  compute r = function find-string(x "*z" last 1) display "1 " r
  compute r = function find-string(x "ab" last) display "2 " r
  *> COMBINED-DATETIME after another function's incorrect argument was 0
  compute r = function sqrt(-1) display "3 " r
  compute q = function combined-datetime(100 43200) display "4 " q
  *> a COMP-1's digits in a MOVE
  move function abs(f) to r display "5 " r
  *> a quotient that does not end
  compute q = k * function mean(1 0 0) display "6 " q
  *> a part of a function's result, or MAX's, is a string
  display "7 [" function concat(function char(79)(1:1) function max("q" x(1:2)) function trim(x)(4:3)) "]"
  display "8 [" function substitute(function max(x(4:3) "a") "a" "zz") "]"
  display "9 [" function trim(x(i:3)) function convert(function reverse(x)(1:2) anum anum hex) "]"
  *> the TEST functions: the first character no number has there; four exponent digits
  compute r = function test-numval("31d9") display "10 " r
  compute r = function test-numval("31c") display "11 " r
  compute r = function test-numval-f("1.5E+0002") display "12 " r
  compute r = function numval-f("1.5E+0002") display "13 " r
  *> PI, then an argument in parentheses
  compute q = function max(function pi, (1 + 1)) display "14 " q
  display "15 [" function display-of(function max(n"ab" n"b")) "]"
  stop run.
