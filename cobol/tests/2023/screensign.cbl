identification division.
program-id. scrsign.
*> In a screen's LINE and COLUMN, + is PLUS and - is MINUS (2023
*> 13.18.35.3 rule 1, 13.18.14.3), the number beside the sign or apart.
*> No oracle: the terminal codes are this library's.
data division.
working-storage section.
01 n2 pic 9 value 2.
screen section.
01 s1.
   03 line 10 column 10 value "A".
   03 line plus 1 column 10 value "B".
   03 line + 1 column 10 value "C".
   03 line +1 column 10 value "D".
   03 line number is + 2 column plus 3 value "E".
   03 column + 3 value "F".
   03 column +3 value "G".
   03 line minus 1 column 10 value "H".
   03 line - 1 column 10 value "I".
   03 line -1 column 10 value "J".
   03 column - 5 value "K".
   03 line + n2 column + n2 value "L".
procedure division.
main-1.
    display s1
    stop run.
