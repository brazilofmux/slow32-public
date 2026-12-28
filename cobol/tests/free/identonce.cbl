*> When an operand is identified (cobol ISSUES-179).  INSPECT TALLYING and
*> UNSTRING identify every operand at the start, though a counter or a
*> receiver before it is its subscript (2023 14.9.22.4 rule 6, 14.6.4;
*> X3.23-1985's list of changes, 34); DIVIDE's REMAINDER is of the dividend
*> as it was, though the quotient's item subscripts it; a SEARCH whose index
*> is zero is unsuccessful at once (2023 14.9.37.4 rule 4).
*> No oracle: GnuCOBOL identifies them again.
identification division.
program-id. identonce.
data division.
working-storage section.
01 ng. 05 n pic 99 occurs 6 indexed by i.
01 a pic 99.
01 b pic 99.
01 src pic x(8) value "a,ab,,ba".
01 t3 pic x(5) value "3,5,6".
procedure division.
main-1.
    perform fill-n move 1 to a
    inspect src tallying a for all "," n (a) for all "a"
    display "inspect " a " " ng
    perform fill-n move 2 to a
    unstring t3 delimited by "," into a n (a) n (a + 1)
    display "unstring " a " " ng
    perform fill-n move 1 to a
    unstring t3 delimited by "," into a tallying in n (a)
    display "tallying " a " " ng
    perform fill-n move 4 to a
    divide n (a) by 5 giving a remainder b
    display "divide " a " " b
    perform fill-n move 3 to a
    divide 8 into n (a) giving a remainder n (a)
    display "divide " a " " ng
    set i to 1
    set i down by 1
    search n at end display "none" when n (i) not = 10 display "found" end-search
    stop run.
fill-n.
    move "102030404550" to ng.
