*> Screen entries: where they stand and what they inherit (cobol
*> ISSUES-176).  COLUMN PLUS counts from the end of the item before on
*> whatever line that is, the clauses in either order (2023 13.18.14.4
*> rule 15); a LINE beside a COLUMN from an item; a group's colours and
*> LINE from items; a nested group's place is its parent's; OCCURS with
*> items for LINE, COLUMN and a colour; FROM ... TO takes its group's AUTO
*> and is no overlap; REQUIRED wants a character that is not a space;
*> SECURE hides a space too.  No oracle: screens need a tty.
identification division.
program-id. screenplace.
data division.
working-storage section.
01 c58 pic 99 value 58.
01 l9 pic 99 value 9.
01 f pic x value "-".
01 two pic 9 value 2.
01 green pic 9 value 2.
01 a pic x(3) value "abc".
01 b pic x(3) value spaces.
01 r pic x(2) value spaces.
01 s pic x(5) value "p q".
screen section.
01 s1.
   05 line 5 column 10 value "five".
   05 line plus 1 column plus 5 value "six".
   05 column plus 5 line plus 1 value "seven".
   05 line 2 column c58 value "two".
   05 foreground-color green.
      10 line l9.
         15 column 4 value "nine".
         15 column plus two value "next" occurs 3.
   05 line 11.
      10 foreground-color 4.
         15 value "eleven".
      10 value "after".
   05 line plus two column 3 foreground-color green value "occ" occurs 2.
01 s2 auto.
   05 line 20 column 1 foreground-color green pic x(3) from a to b.
01 s3.
   05 line 21 column 1 pic x(2) to r required.
   05 line 22 column 1 pic x(5) using s secure.
procedure division.
main-1.
    display s1 on exception move "E" to f end-display
    display s2 on exception move "E" to f end-display
    accept s2 on exception move "E" to f end-accept
    display "[" b "]"
    accept s3
    display "[" r "] [" s "] " f
    stop run.
