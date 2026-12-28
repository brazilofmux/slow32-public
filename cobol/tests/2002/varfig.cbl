*> An operand whose length only the run knows -- a part, TRIM, a group over an
*> OCCURS DEPENDING ON table, ANY LENGTH -- compared: a figurative constant or
*> an ALL literal is as long as it is (2023 8.3.3.6.4 rule 2), a shorter
*> operand is padded (cobol ISSUES-156; generated ones: GEN=part).
identification division. program-id. varfig.
data division. working-storage section.
01 a pic x(6) value "11    ". 01 z pic x(6) value "00". 01 k pic 9 value 2.
01 g. 05 t pic x occurs 1 to 6 depending on k.
01 h pic x(4) value high-values. 01 n pic n(4) value n"11".
01 a2 pic x(6) value "001100". 01 b pic x(300) value all "7". 01 k9 pic 999 value 290. 01 m pic x(5) value "-1".
procedure division.
 if function trim(a) = all "1" display "1 ok" else display "1 wrong". if function trim(z) = zeros display "2 ok" else display "2 wrong".
 move all "1" to g. if g = all "1" display "3 ok" else display "3 wrong". move zeros to g. if g = zeros display "4 ok" else display "4 wrong".
 if h(1:k) = high-values display "5 ok" else display "5 wrong". if n(1:k) = all n"1" display "6 ok" else display "6 wrong".
 if a(1:k) = all "11" display "7 ok" else display "7 wrong". if a(1:k) = all "110" display "8 ok" else display "8 wrong".
 evaluate a(1:k) when all "1" display "9 ok" when other display "9 wrong" end-evaluate.
 evaluate function trim(z) when zeros display "10 ok" when other display "10 wrong" end-evaluate.
 if a(1:k) = zeros display "11 wrong" else display "11 ok". if a(1:k) < quotes display "12 wrong" else display "12 ok".
 if function trim(z) = zeros and a(1:k) not = all "1" display "13 wrong" else display "13 ok".
 if a2(1:k) = zeros display "14 ok" else display "14 wrong". if a2(3:k) = all "1" display "15 ok" else display "15 wrong".
 if zeros = a2(1:k) display "16 ok" else display "16 wrong". if a2(1:k) > zeros display "17 wrong" else display "17 ok".
 if b(1:k9) = all "7" display "18 ok" else display "18 wrong". if all "77" = b(5:k9) display "19 ok" else display "19 wrong".
 if low-values < a2(1:k9 - 288) display "20 ok" else display "20 wrong".
*> parts alone, or against something shorter or longer
 if m(1:k) = spaces display "21 wrong" else display "21 ok". if m(1:k) = "   " display "22 wrong" else display "22 ok".
 if m(1:k) = m(4:k - 1) display "23 wrong" else display "23 ok". if m(1:k) = "-1  " display "24 ok" else display "24 wrong".
 call "varfigs" using a2(1:2).
 stop run.
identification division. program-id. varfigs.
data division. linkage section. 01 p pic x any length.
procedure division using p. if p = zeros display "25 ok" else display "25 wrong". if p = all "00" display "26 ok" else display "26 wrong". goback.
end program varfigs.
end program varfig.
