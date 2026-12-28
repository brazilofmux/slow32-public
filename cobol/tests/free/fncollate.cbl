*> ORD, CHAR, MAX and MIN go by the PROGRAM COLLATING SEQUENCE (X3.23a-1989;
*> 2023 15.15.4, 15.59.4 rule 1, 15.70.4): they went by the native one
*> (cobol ISSUES-169).  CHAR gives the first character of a position two
*> have.
identification division.
program-id. fncollate.
environment division.
configuration section.
object-computer. slow-32 program collating sequence is backw.
special-names. alphabet backw is "z" thru "a" "." also "*" "0".
data division.
working-storage section.
01 r pic 9(4).
01 c pic x value "a".
procedure division.
  compute r = function ord("z") display r
  compute r = function ord("a") display r
  compute r = function ord(".") display r
  compute r = function ord("*") display r
  compute r = function ord("0") display r
  display "[" function char(1) function char(26) function char(27) function char(28) "]"
  display "[" function max("a" "m" "z") function min("a" "m" "z") "]"
  compute r = function ord-max("b" "a" "c") display r
  compute r = function ord-max("*" "." "z") display r
  if c > "z" display "a is above z" end-if
  stop run.
