* Recursion: as deep as the stack goes, and an error past it, not a fault
LOCAL b, e
ERRORBLOCK({|e| BREAK(e)})
? fact(20)
DO deep WITH 1
? "functions", depth(150)
b := {|n| IIF(n < 1, 0, 1 + EVAL(b, n - 1))}
? "blocks", EVAL(b, 100)
BEGIN SEQUENCE
  ? runaway(1)
RECOVER USING e
  ? "stopped:", e:description
END SEQUENCE
BEGIN SEQUENCE
  ? EVAL(b, 1000000)
RECOVER USING e
  ? "stopped:", e:description
END SEQUENCE
? "end"

FUNCTION fact(n)
IF n <= 1
  RETURN 1
ENDIF
RETURN n * fact(n - 1)

PROCEDURE deep(k)
IF k < 60
  DO deep WITH k + 1
ELSE
  ? "procedures", k
ENDIF
RETURN

FUNCTION depth(n)
RETURN IIF(n <= 0, 0, 1 + depth(n - 1))

FUNCTION runaway(n)
RETURN runaway(n + 1)
