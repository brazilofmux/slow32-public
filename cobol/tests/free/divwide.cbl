*> A quotient whose divisor is a product of functions: with their nine
*> decimals it has nineteen digits, ten times a remainder passed 64
*> bits, and the first line was 201.0400 (cobol ISSUES-169).
identification division.
program-id. divwide.
data division.
working-storage section.
01 c pic s9(6)v9(4) value -999999.9999.
01 d pic s9(3)v99 value -73.65.
01 r pic s9(8)v9(4).
procedure division.
  compute r rounded = c / (function numval("55.079") * function max(d)) display r
  compute r = c / (function numval("55.079") * function numval("-73.65")) display r
  compute r = 100000 / (function numval("9.1") * function numval("1.01")) display r
  stop run.
