// TEXT ... ENDTEXT writes where ? writes: the screen, and the alternate
// file under SET ALTERNATE (its lines went to the screen alone)
SET ALTERNATE TO textalt
SET ALTERNATE ON
TEXT
  Two lines,
the first indented
ENDTEXT
SET ALTERNATE OFF
CLOSE ALTERNATE
? "the file:"
? STRTRAN(MEMOREAD("textalt.txt"), CHR(10), "|")
ERASE textalt.txt
