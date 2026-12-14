identification division.
program-id. divscale.
*> A quotient has its receiver's fraction digits (cobol ISSUES-140):
*> every division made nine fraction digits at most, whatever the
*> receiver kept, so 1 / 3 into nine-plus places was .333333333000...
data division.
working-storage section.
01 one   pic 9 value 1.
01 three pic 9 value 3.
01 seven pic 9 value 7.
01 b3    pic 9 binary value 3.
01 r17   pic 9v9(17).
01 r12   pic 9v9(12).
01 s15   pic s9v9(15) value 2.
01 q12   pic 9v9(12).
01 rem   pic 9v9(17).
01 r2    pic 9v99.
procedure division.
    divide one by three giving r17
    display "giving      " r17
    divide seven into r17
    display "into        " r17
    divide one by seven giving r12 rounded
    display "rounded     " r12
    divide b3 into s15
    display "into binary " s15
    divide one by three giving q12 remainder rem
    display "remainder   " q12 " " rem
    compute r17 = one / three * 3
    display "expression  " r17
    compute r17 = (one + 1) / seven
    display "compute     " r17
    divide one by three giving r2 rounded
    display "two places  " r2
    stop run.
