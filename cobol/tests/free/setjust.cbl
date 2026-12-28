*> SET condition-name TO TRUE puts the literal in as VALUE does, and a
*> VALUE is not affected by JUSTIFIED (X3.23-1985 SET general rule 7,
*> VALUE general rule 3; 2023 14.9.39.4 rule 6; cobol ISSUES-174): moved
*> as MOVE moves it, the condition just set was false.
*> GnuCOBOL moves it (docs/oracles.md).
identification division.
program-id. setjust.
data division.
working-storage section.
01 a1 pic x(5) justified right.
   88 k1 value "ab".
01 a2 pic x(5) justified right value "cd".
01 tb.
   05 a3 pic x(4) justified right occurs 2.
      88 k3 value "z".
procedure division.
main-1.
    set k1 to true
    display "[" a1 "]"
    if k1 display "true" else display "false" end-if
    display "[" a2 "]"
    move spaces to tb
    set k3 (2) to true
    display "[" tb "]"
    move "z" to a3 (1)
    display "[" tb "]"
    stop run.
