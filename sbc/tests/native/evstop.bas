' A trap's handler that says TIMER STOP: its RETURN turns the trap on
' again (QBasic); after TIMER OFF it stays off
ON TIMER(1) GOSUB stops
TIMER ON
t = TIMER: DO: LOOP UNTIL TIMER - t > 2.5
PRINT "stopped in it:"; n
TIMER OFF
n = 0
ON TIMER(1) GOSUB offs
TIMER ON
t = TIMER: DO: LOOP UNTIL TIMER - t > 2.5
PRINT "off in it:"; n
SYSTEM
stops: n = n + 1: TIMER STOP: RETURN
offs: n = n + 1: TIMER OFF: RETURN
