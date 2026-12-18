* IF, DO WHILE and IIF() take a logical value: a number is BASE/1066,
* "Argument error: conditional" (it was taken as .F. without a word)
LOCAL bOld := ERRORBLOCK({|e| BREAK(e)}), oErr
BEGIN SEQUENCE
  IF 1
    ? "taken"
  ELSE
    ? "skipped"
  ENDIF
RECOVER USING oErr
  ? oErr:subCode, oErr:description, oErr:operation
END SEQUENCE
BEGIN SEQUENCE
  DO WHILE "x"
    ? "loop"
    EXIT
  ENDDO
RECOVER USING oErr
  ? oErr:subCode, oErr:description, oErr:operation
END SEQUENCE
BEGIN SEQUENCE
  ? IIF(0, "a", "b")
RECOVER USING oErr
  ? oErr:subCode, oErr:description, oErr:operation
END SEQUENCE
ERRORBLOCK(bOld)
IF .T.
  ? "logic-t"
ENDIF
RETURN
