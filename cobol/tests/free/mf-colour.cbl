identification division.
program-id. mfcolour.
*> Colours 8 to 15 (BP-D12): the colour less 8, with HIGHLIGHT for a
*> foreground and BLINK for a background; in an entry, on the 01, and on a
*> positioned DISPLAY.  No oracle: the terminal codes are this library's.
data division.
working-storage section.
screen section.
01 s1.
   03 line 2 column 3 value "A" foreground-color 12.
   03 line 2 column 5 value "B" foreground-color 4 highlight.
   03 line 3 column 3 value "C" background-color 9.
   03 line 3 column 5 value "D" background-color 1 blink.
01 s2 foreground-color 15 background-color 1.
   03 line 5 column 3 value "E".
procedure division.
main-1.
    display s1
    display s2
    display "F" at line 7 column 3 with foreground-color 10
    stop run.
