* ACCEPT takes Backspace; INPUT asks again after a blank answer; WAIT of
* Enter or an arrow is the null string
CLEAR
ACCEPT "A: " TO n
? "[" + n + "]"
INPUT "N: " TO x
? x
WAIT "W: " TO k
? "[" + k + "]", ASC(k), LEN(k)
WAIT "W2: " TO k
? "[" + k + "]", ASC(k), LEN(k)
? "done"
