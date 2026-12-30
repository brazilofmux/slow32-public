identification division.
program-id. performshare.
*> Two ranges under way with one exit: PERFORM a1 THRU x1 inside PERFORM
*> b1 THRU x1.  The exit is the inner one's first, then the outer's.
procedure division.
main-1.
    perform b1 thru x1
    display "back in main"
    perform c1 thru x1 2 times
    display "back again"
    stop run.
c1.
    display "c1"
    perform b1 thru x1
    display "c1 after b1"
    go to x1.
a1.
    display "a1"
    go to x1.
b1.
    display "b1"
    perform a1 thru x1
    display "b1 after a1"
    go to x1.
x1.
    exit.
fell.
    display "fell through past x1"
    stop run.
