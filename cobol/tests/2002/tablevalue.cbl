identification division.
program-id. tablevalue.
*> VALUE format 2, a table's values by occurrence (2002 13.16.61; 2023
*> 13.18.63 general rules 12-15): the literals from the FROM element on,
*> again from the first when they run out, to the TO element or the
*> table's end; a later phrase wins; an element no phrase reaches takes
*> its category's default.  INITIALIZE ... TO VALUE takes each element's
*> literal, by literal and by computed subscripts, and leaves an element
*> without one alone.  Not in GnuCOBOL 4 (no oracle).
data division.
working-storage section.
01 days-table.
   05 day-name pic x(3) occurs 7
      value "MON" "TUE" "WED" "THU" "FRI" from (1)
            "SAT" "SUN" from (6).
01 odds.
   05 odd pic x occurs 7 values are "A" "B" from (1).
01 grid.
   05 grid-row occurs 3.
      10 cell pic 99 occurs 4
         value 1 2 from (1 2) to (2 3) zero from (3 1)
               99 from (2 4) to (2 4).
      10 row-tag pic x value "|".
01 prices.
   05 price pic 9v99 occurs 3 value 1.25 from (2).
01 pairs.
   05 pair occurs 3 value "AB" "CD" from (1).
      10 p1 pic x.
      10 p2 pic x.
01 nats.
   05 nat pic n(2) occurs 3 value n"日本" n"é" from (2).
01 bits.
   05 bt pic 1 occurs 8 usage bit value b"1" b"0" b"1" from (2).
01 signs.
   05 sg pic s99 occurs 2 value -5 7 from (1).
01 i pic 9.
procedure division.
    display days-table
    display odds
    display grid
    display prices
    display pairs " " p2(2)
    display "[" nat(1) "][" nat(2) "][" nat(3) "]"
    display bt(1) bt(2) bt(3) bt(4) bt(5) bt(6) bt(7) bt(8)
    display sg(1) " " sg(2)
    move all "*" to days-table grid
    initialize days-table grid all to value
    display days-table
    display grid
    move all "*" to days-table
    perform varying i from 7 by -1 until i < 1
        initialize day-name(i) all to value
    end-perform
    display days-table
    move all "*" to days-table
    move 6 to i
    initialize day-name(i) all to value
    display days-table
    move all "*" to grid
    move 2 to i
    initialize cell(i, 4) cell(1, i) numeric to value
    display grid
    stop run.
