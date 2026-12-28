*> STANDARD-DECIMAL under INTERMEDIATE ROUNDING TRUNCATION (2023 8.8.1.5,
*> 11.9.11): a number less something below its 34th digit is the next
*> SDIDI down, not the number (cobol ISSUES-165; gen/stddec found it on
*> seed 5113).  And zeros of different scales are equal, in STANDARD-
*> DECIMAL and as decimal floating-point items (seed 5066).
*> No oracle: GnuCOBOL marks the clause "not implemented".
identification division.
program-id. stddecsub.
options.
    arithmetic is standard-decimal
    intermediate rounding is truncation.
data division.
working-storage section.
01 r pic s9(17)v9(3).
01 w pic 9(3)v9(28).
01 z4 pic s9(5)v9(7) value 0.
01 z0 pic s9(11) value 0.
01 five pic s9(13)v9 value 5.9.
01 tiny pic v9(20) value 0.00000000000000000009.
01 q usage float-decimal-34 value 0.
01 h usage float-decimal-16 value 0.
procedure division.
    compute r = (-262) ** 4 - 0.000000000000007 ** 4  display "1 " r
    compute r = 0.000000000000007 ** 4 - (-262) ** 4  display "2 " r
    compute r = (-262) ** 4 + 0.000000000000007 ** 4  display "3 " r
    compute w = 1 - tiny * tiny                       display "4 " w
    compute w = 0 + tiny * tiny * 10 ** 39            display "5 " w
    if z0 * (z4 * five) = z0 display "6 equal" else display "6 not equal" end-if
    if (z4 - z4) * five > z0 * tiny display "7 greater" else display "7 not greater" end-if
    if z4 * tiny < z0 display "8 less" else display "8 not less" end-if
    compute q = five * z4 * tiny
    if q = h and q = z4 and q = 0 display "9 equal" else display "9 not equal" end-if
    stop run.
