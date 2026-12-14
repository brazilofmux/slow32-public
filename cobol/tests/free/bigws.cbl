*> WORKING-STORAGE past the 19 MB that used to stop the assembler
*> (cobol ISSUES-149): an item of 25,000,000 bytes, its initial spaces
*> written as one run, filled and read at both ends and the middle.
identification division.
program-id. bigws.
data division.
working-storage section.
01 big pic x(25000000) value spaces.
01 small pic x(4) value "TAIL".
procedure division.
    display "[" big(1:3) "] [" big(24999998:3) "] " small
    move all "AB" to big
    move "MIDDLE" to big(12500001:6)
    display big(1:4) " " big(12499999:10) " " big(24999997:4) " " small
    stop run.
