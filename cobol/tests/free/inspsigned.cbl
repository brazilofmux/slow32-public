*> INSPECT of a signed item: its digits, as though moved to an unsigned item;
*> a separate sign is no part of it, and the sign stays (X3.23-1985 INSPECT;
*> 2023 14.9.22.4 rule 4 d).  The same for a signed item looked for, or put
*> in, or bounding the range: -2 finds "2" (cobol ISSUES-156).
identification division. program-id. inspsigned.
data division. working-storage section.
01 n pic s9(5) sign leading separate value -12125.
01 tg. 05 t pic s9(5) sign trailing separate value -12125.
01 m pic s9(5) value -12125.
01 p1 pic s9 sign trailing separate value -2.
01 p2 pic s9 value -2.
01 r1 pic s9 sign leading separate value -7.
01 w pic x(5) value "12125".
01 c pic 99.
procedure division.
 inspect n replacing characters by "4". display n.
 inspect t replacing characters by "4". display tg.
 move -12125 to n t. inspect n replacing all "1" by "9". display n. inspect t converting "12" to "34". display tg.
 move 0 to c. inspect n tallying c for characters. display c. move 0 to c. inspect t tallying c for characters. display c.
 move 0 to c. inspect n tallying c for all "-". display c.
 move -12125 to n. inspect n replacing first "2" by "8" after "1". display n. inspect n replacing characters by "0" before "8". display n.
 inspect w replacing all p1 by r1. display w. move "12125" to w. inspect w replacing all p2 by "6". display w.
 move 0 to c. move "12125" to w. inspect w tallying c for all p1. display c. move 0 to c. inspect w tallying c for all p2. display c.
 move 0 to c. inspect w tallying c for characters before p1. display c.
 inspect m replacing characters by "4". display m.
 stop run.
