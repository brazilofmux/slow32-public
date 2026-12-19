\ lookup.fth -- names, radix and the most negative number, held to the
\ kernel (forth/ISSUES.md, chapter 21).

\ HEX or n BASE ! inside a definition changes BASE when the word runs,
\ not the radix the rest of the definition is read in
: F HEX 10 . DECIMAL ;
: H 16 BASE ! 10 . DECIMAL ;
F CR H CR 10 . CR

\ a defined word shadows a built-in and a number; a name defined again
\ means the later definition from then on
: . ( n -- ) ." <" 0 .R ." >" ;
5 . CR
: X 7 ; : X 8 ; X . CR
: ADD 1 + ; HEX 5 ADD . DECIMAL CR
: TYPE ( a u -- ) ." [" TYPE ." ]" ;  ." hi" S" yo" TYPE CR

\ the most negative number, printed and laid down as data
-2147483648 . CR
CREATE T -2147483648 , T @ . CR
-2147483648 VALUE MV MV . CR
-2147483648 16 BASE ! . DECIMAL CR

\ a constant written at the top is a compile-time value, as a number is
10 CONSTANT N
CREATE B N ALLOT  N VALUE V  V . CR

\ BYE at the top ends the program: nothing after it is read
BYE 2 . CR
