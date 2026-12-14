identification division.
program-id. sortelemkey.
*> A table SORT whose KEY phrase names no data item: the element is the
*> key (2002 14.8.38 general rule 22; 2023 14.9.40.4 rule 23).  It was
*> refused ("expected a key data-name after KEY"), found writing the
*> manual's chapter on tables.
data division.
working-storage section.
01 scores.
   05 score pic 999 occurs 6.
01 people.
   05 person occurs 4.
      10 surname pic x(6).
      10 age pic 99.
procedure division.
    move "042007093018055061" to scores
    sort score descending
    display scores
    sort score on ascending key
    display scores
    move "SMITH 40JONES 25ADAMS 33JONES 19" to people
    sort person ascending
    display people
    sort person descending key
    display people
    stop run.
