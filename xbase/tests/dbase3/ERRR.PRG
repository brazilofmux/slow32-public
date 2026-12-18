tries = tries + 1
? "errr", ERROR(), MESSAGE(), tries
IF tries < 3
  RETRY
ENDIF
RETURN
