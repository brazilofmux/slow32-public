*> PERFORM VARYING ... AFTER: every item is set before a condition is
*> tested, an item is augmented and THEN those after it are set again from
*> their FROMs (X3.23-1985 VI-115 to VI-119; 2023 14.9.28.4 rule 13 a,
*> figures D.12 and D.14), WITH TEST BEFORE and AFTER, in line and out of
*> line (cobol ISSUES-166).  gen/vary runs random ones.
identification division.
program-id. varyafter.
data division.
working-storage section.
01 i pic 99 value 77.
01 j pic 99 value 77.
01 k pic 99 value 77.
procedure division.
main1.
    perform p varying i from 5 by 1 until i > 0 after j from 3 by 1 until j > 4.
    display "a " i " " j.
    perform p varying i from 1 by 1 until i > 3 after j from i by 1 until j > 3.
    display "b " i " " j.
    move 77 to i j k.
    perform p varying i from 1 by 1 until i > 2 after j from i by 1 until j > 2 after k from j by 1 until k > 2.
    display "c " i " " j " " k.
    move 77 to i j k.
    perform p varying i from 1 by 1 until i > 2 after j from 4 by 1 until j > 2 after k from j by 1 until k > 2.
    display "d " i " " j " " k.
    move 77 to i j k.
    perform p varying i from 1 by 1 until i = 3 or j = 2 after j from i by 1 until j > 3.
    display "e " i " " j " " k.
    move 77 to i j k.
    perform varying i from 9 by 1 until i > 2 after j from 6 by 1 until j > 2 display "never" end-perform.
    display "f " i " " j.
    display "test after".
    move 77 to k.
    perform p with test after varying i from 1 by 1 until i >= 3
        after j from i by 1 until j >= 3.
    display "a " i " " j.
    perform p with test after varying i from 1 by 1 until i >= 2
        after j from i by 1 until j >= 2
        after k from j by 1 until k >= 2.
    display "b " i " " j " " k.
    display "in line".
    move 77 to i j.
    perform varying i from 1 by 1 until i = 3 or j = 2 after j from i by 1 until j > 3
        display i " " j
    end-perform.
    display "g " i " " j.
    perform with test after varying i from 1 by 1 until i >= 3 after j from i by 1 until j >= 3
        display i " " j
    end-perform.
    display "h " i " " j.
    stop run.
p.
    display i " " j " " k.
