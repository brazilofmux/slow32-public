*> ACCEPT of a number written with a sign or a decimal point, longer than
*> the item (cobol ISSUES-174): converted, as a shorter one is.  Its
*> characters used to be stored as they came, "-3.456" as "-3.45".
*> GnuCOBOL cuts the text to the item's size first (docs/oracles.md).
identification division.
program-id. acceptnum.
data division.
working-storage section.
01 n1 pic s9(3)v99.
01 n2 pic 9(3).
procedure division.
main-1.
    accept n1 display n1
    accept n1 display n1
    accept n1 display n1
    accept n2 display n2
    stop run.
