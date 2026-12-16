' what SOUND and BEEP wait for, held to QBasic 1.1: a SOUND for the one
' before it to have begun, PLAY for its turn, BEEP for silence
t! = TIMER: SOUND 440, 18.2: SOUND 300, 9.1: CALL took(t!)
SOUND 500, 9.1: CALL took(t!)
PLAY "L4C": CALL took(t!)
BEEP: CALL took(t!)
SOUND 440, 90: SOUND 440, 0: BEEP: CALL took(t!)
SUB took (t!)
PRINT INT((TIMER - t!) * 2 + .6);
t! = TIMER
END SUB
