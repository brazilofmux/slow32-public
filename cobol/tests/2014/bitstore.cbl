*> Storing into bit tables, bit groups and their parts (cobol ISSUES-173):
*> COMPUTE and SET ... TO TRUE wrote over the neighbours; a bit group goes
*> to an alphanumeric item as its characters; each occurrence of a
*> SYNCHRONIZED bit table starts a byte.  No oracle (docs/boolean.md).
identification division.
program-id. bitstore.
data division.
working-storage section.
01 rec.
   05 t   pic 1(3) usage bit occurs 5 value b"000".
      88 on2 value b"101".
   05 aft pic x(4) value "KEEP".
01 g group-usage bit.
   05 g1 pic 1(3) usage bit value b"110".
   05 g2 pic 1(5) usage bit value b"01101".
01 st.
   05 s pic 1(2) usage bit synchronized occurs 3.
01 sx redefines st pic x(3).
01 x pic x(1). 01 w pic x(9). 01 v pic x(9). 01 d pic 1(4).
01 i pic 9 value 1. 01 j pic 9 value 2.
procedure division.
  compute t(j) = b"111"  display t(1) t(2) t(3) " " aft
  compute t(i + j)(2:j) = b"1" b-or b"01"  display t(1) t(2) t(3) t(4) " " aft
  set on2(j + 2) to true  display t(3) t(4) t(5)
  if (on2(4)) and not on2(j) display "conditions right" else display "wrong" end-if
  compute g = b-not g  display g
  compute g(4:2) = b"01"  display g
  move g to w  display w  move g to x display x
  move t(i + 3) to w v d  display w v d
  move t(j)(j:i) to w d  display w d
  move low-values to st  compute s(3) = b"11"
  if sx = x"0000C0" display "synchronized right" else display "wrong" end-if
  move b"0110" to d
  if d(i:j) b-xor b"10" = all b"1" display "all right" else display "wrong" end-if
  if (d) = (all b"01") b-xor b"0011" display "parentheses right" else display "wrong" end-if
  stop run.
