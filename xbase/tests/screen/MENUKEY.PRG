* MENU TO: a prompt's first letter chooses it; SET KEY's procedure
* gets PROCNAME(), PROCLINE() and READVAR() -- the name in capitals --
* and runs inside the READ; DISPBOX takes a frame string; and a MENU TO
* at the end of the input takes the current prompt
CLEAR
DISPBOX(1, 0, 3, 4, "+-+|+-+|.")
@ 5,0 PROMPT "Add"
@ 5,5 PROMPT "Change"
@ 5,13 PROMPT "Quit"
MENU TO m
@ 6,0 SAY "chose " + LTRIM(STR(m))
SET KEY -1 TO showkey
x = "abc"
@ 8,0 GET x
READ
@ 9,0 SAY x
@ 11,0 PROMPT "One"
@ 11,5 PROMPT "Two"
MENU TO m
@ 12,0 SAY "then " + LTRIM(STR(m))
RETURN
PROCEDURE showkey
PARAMETERS p, l, v
@ 14,0 SAY p + " " + LTRIM(STR(l)) + " " + v + " " + READVAR()
RETURN
