identification division.
program-id. scrbare.
*> A screen item with nothing to show: BLANK LINE, ERASE or BELL alone is
*> an elementary item (2023 13.17.3 rule 7), cleared or sounded at its own
*> place, and the place a PLUS steps from.  On a group they are its first
*> field's.  BLANK WHEN ZERO is another clause than BLANK LINE.  No oracle: the terminal codes are this library's.
data division.
working-storage section.
01 n pic 99 value 0.
screen section.
01 s1.
   03 line 5 column 1 value "OLDTEXT".
   03 line 7 column 1 value "LINE7TEXT".
01 s2.
   03 line 5 blank line.
01 s3.
   03 line 5 column 4 erase eol.
   03 line 7 column 3 value "Q".
01 s4.
   03 line 5 column 1 erase eos.
01 s5.
   03 line 6 column 9 bell.
   03 column plus 2 value "R".
01 s6.
   03 line 7 blank line.
      05 column 3 value "x".
      05 column 9 value "y".
01 s8.
   03 line 5 column 2 blank when zero pic z9 from n blank line.
01 s7.
   03 blank screen line 5 highlight.
      05 column 3 value "x".
procedure division.
main-1.
    display s1
    display s2
    display s1
    display s3
    display s1
    display s4
    display s5
    display s1
    display s6
    display s1
    display s8
    display s7
    stop run.
