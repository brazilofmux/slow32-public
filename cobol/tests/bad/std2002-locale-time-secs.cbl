identification division.
program-id. ltfs.
*> LOCALE-TIME-FROM-SECONDS is new in COBOL 2014 (15.54 there; not in
*> 2002's list); it was taken under -std=2002.
procedure division.
    display function locale-time-from-seconds(3600)
    stop run.
