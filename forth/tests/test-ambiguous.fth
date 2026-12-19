\ test-ambiguous.fth -- what the kernel does at some of the standard's
\ ambiguous conditions (appendix B of the manual; forth/ISSUES.md)
: CODE-OF ( c-addr u -- n )  ['] EVALUATE CATCH DUP IF NIP NIP THEN ;

\ no name for a defining word: -16
S" :" CODE-OF .  S" CREATE" CODE-OF .  S" VARIABLE" CODE-OF . CR

\ IS and ACTION-OF of a word DEFER did not make: -32, as TO's
VARIABLE V  : W 1 ;
S" ' DUP IS V" CODE-OF .  S" ' DUP IS W" CODE-OF .  S" ACTION-OF W" CODE-OF . CR
W .  CR
DEFER D  ' DUP IS D  3 D . .  ACTION-OF D ' DUP = . CR
: SET-D ['] DROP IS D ;  SET-D  1 2 D . CR

\ ROLL with fewer than u+2 items: -4, as PICK's
: R5 1 2 5 ROLL ;  ' R5 CATCH . CR
1 2 3 4 3 ROLL . . . . CR

\ IMMEDIATE after :NONAME leaves the newest named word as it was
: LAST1 5 ;  :NONAME 6 ; DROP IMMEDIATE  : T LAST1 ;  DEPTH . T . CR
