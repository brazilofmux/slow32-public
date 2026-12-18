* WAIT shows the key it takes; ACCEPT and INPUT their line as it is typed,
* INPUT asking again after a name that is not there
CLEAR
WAIT TO k
? "[" + k + "]"
WAIT "Key? " TO k2
? "[" + k2 + "]"
ACCEPT "Name: " TO n
? "[" + n + "]"
INPUT "Num: " TO x
? x, TYPE("x")
INPUT "Str: " TO y
? y, TYPE("y")
ACCEPT TO e
? "[" + e + "]", LEN(e)
