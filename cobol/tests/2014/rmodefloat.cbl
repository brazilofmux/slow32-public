*> ROUNDED MODE where a floating-point item takes part (2023 14.7.4): the
*> mode was ignored (cobol ISSUES-172).  FLOAT-DECIMAL receivers round to
*> their 16 or 34 digits by it; a floating-point result goes into a decimal
*> item by it, taken at fifteen digits, so 0.1 + 0.2 is exact.  A wide
*> operand beside a floating receiver, and a quotient whose only sign of
*> being inexact is past its guard digits.  No oracle: GnuCOBOL's floats
*> are not rounded by the mode.
identification division.
program-id. rmodefloat.
data division.
working-storage section.
01 d float-decimal-16.
01 f comp-2 value 220.25.
01 g comp-2 value 0.1.
01 n pic s9(5).
01 t pic 9v9.
01 q binary-double.
01 z pic s9(3)v9(12).
01 w pic s9(7)v9(12) value -9999999.999999999999.
procedure division.
  compute d rounded mode toward-greater = 2 / 3 display d
  compute d rounded mode truncation = 2 / 3 display d
  compute d rounded mode prohibited = 2 / 3 on size error display "size error" end-compute
  divide 0.097 into f giving n display n
  divide 0.097 into f giving n rounded mode truncation display n
  divide 0.097 into f giving q rounded mode truncation display q
  compute t rounded mode toward-greater = g + 0.2 display t
  compute t rounded mode prohibited = g + 0.2 on size error display "wrong" end-compute
  divide 0.002 by w giving z rounded mode away-from-zero display z
  divide 76537 by 272606767879422 giving d display d
  stop run.
