\ tube.fth's vec words, headless: a frame longer than the display list
\ holds is presented cut short, not lost (docs/manuals/forth/20-tube.md)
S" ../tube.fth" INCLUDED
TUBE-ON . CR
ALSO TUBE
WIPE 1000 1000 MOVE 3000 1000 DRAW 3000 3000 DRAW PRESENT
: MANY ( n -- ) 0 DO I 4095 AND 100 POINT LOOP ;
WIPE 70000 MANY PRESENT
PREVIOUS
TUBE-STATUS 16777215 AND . CR
TUBE-OFF
BYE
