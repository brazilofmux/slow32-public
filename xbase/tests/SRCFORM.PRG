* How source is written (the manual's chapter 3): each line here was
* refused, misread or passed over before 2026-12-17
// a Clipper comment, at the dot prompt's interpreter too
x = 1 /* a block comment */ + 1
/* one
   over two lines */
? x  // to the end of the line
? 1e3, 2.5E2, 1E+2, 3e-1
? .Y., .N., IIF(.y., "yes", "no")
IF x = 2
   ? "abbreviated"
ENDI
DO WHIL x < 4
   x = x + 1
ENDD
? x
DO CASE
CASE x = 0
   ? "zero"
OTHE
   ? "other"
ENDC
