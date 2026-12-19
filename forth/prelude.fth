: \ NTIB @ TOIN ! ; IMMEDIATE
\ First definition MUST be backslash-comment.
\ Everything after this can use \ for comments.

\ --- Stack manipulation ---
: ROT    >R SWAP R> SWAP ;
: -ROT   SWAP >R SWAP R> ;
: NIP    SWAP DROP ;
: TUCK   SWAP OVER ;
: 2DUP   OVER OVER ;
: 2DROP  DROP DROP ;
: 2SWAP  >R -ROT R> -ROT ;
: 2OVER  >R >R 2DUP R> R> 2SWAP ;
: ?DUP   DUP IF DUP THEN ;

\ --- Arithmetic ---
: ABS    DUP 0< IF NEGATE THEN ;
: MIN    2DUP > IF SWAP THEN DROP ;
: MAX    2DUP < IF SWAP THEN DROP ;

\ --- Constants ---
: TRUE   -1 ;
: FALSE  0 ;
: BL     32 ;

\ --- Cell operations (32-bit, cell = 4 bytes) ---
: CELLS  4 * ;
: CELL+  4 + ;
: CHARS  ;
: CHAR+  1+ ;

\ --- Output ---
: SPACE   BL EMIT ;
: SPACES  BEGIN DUP 0 > WHILE SPACE 1- REPEAT DROP ;

\ --- Number base ---
: DECIMAL  10 BASE ! ;
: HEX      16 BASE ! ;

\ --- Memory ---
: +!  DUP @ ROT + SWAP ! ;

\ --- Comparison extensions ---
: <=  > 0= ;
: >=  < 0= ;

\ --- Defining words ---
: VARIABLE  CREATE 0 , ;
: CONSTANT  CREATE , DOES> @ ;
: 2VARIABLE  CREATE 0 , 0 , ;
: 2CONSTANT  CREATE , , DOES> 2@ ;

\ --- CASE/OF/ENDOF/ENDCASE ---
\ Usage: ( n ) CASE  1 OF ." one" ENDOF  2 OF ." two" ENDOF  ." default" ENDCASE
\ Each pushes its tag on the kernel's control-flow check, as IF and DO
\ do (4 CASE-SYS, 5 OF-SYS), so that ; and the closers find what is
\ left open or crossed (-22)
: (CF-PUSH)  \ tag --
  CF-STACK CF-DEPTH @ + C!  1 CF-DEPTH +! ;
: (CF-POP)  \ tag --
  CF-DEPTH @ IF CF-DEPTH @ 1- DUP CF-DEPTH ! CF-STACK + C@ = IF EXIT THEN ELSE DROP THEN
  0 CF-DEPTH !  -22 THROW ;
: CASE    0  4 (CF-PUSH) ; IMMEDIATE COMPILE-ONLY
: OF      POSTPONE OVER POSTPONE = POSTPONE IF POSTPONE DROP  5 (CF-PUSH) ; IMMEDIATE COMPILE-ONLY
: ENDOF   5 (CF-POP)  POSTPONE ELSE ; IMMEDIATE COMPILE-ONLY
: ENDCASE POSTPONE DROP  BEGIN ?DUP WHILE POSTPONE THEN REPEAT  4 (CF-POP) ; IMMEDIATE COMPILE-ONLY

\ --- VALUE / TO ---
\ Usage: 42 VALUE X   X .   99 TO X   X .
\ Body is at XT+8 for all CREATE/DOES> words (skip codeword + does-cell).
: VALUE   CREATE , DOES> @ ;
: TO  ' 8 +  STATE @ IF POSTPONE LIT , POSTPONE !  ELSE !  THEN ; IMMEDIATE

\ --- Deferred words ---
\ Usage: DEFER GREET   : HI ." hi" CR ;   ' HI IS GREET   GREET
\ (DEFER, below ABORT": a deferred word not yet given an action says so)
: IS         ' 8 +  STATE @ IF POSTPONE LIT , POSTPONE !  ELSE !  THEN ; IMMEDIATE
: ACTION-OF  ' 8 +  STATE @ IF POSTPONE LIT , POSTPONE @  ELSE @  THEN ; IMMEDIATE

\ --- Paren comments: this one ends with the line; the one after REFILL
\ goes on to the next line of a file (11.6.1.0080) ---
: (  BEGIN
       TOIN @ NTIB @ < WHILE
       SOURCE-PTR @ TOIN @ + C@   1 TOIN +!
       41 = IF EXIT THEN
     REPEAT ; IMMEDIATE

\ --- Compile-time literal ---
: LITERAL  ['] LIT , , ; IMMEDIATE COMPILE-ONLY

\ --- Comparison extensions ---
: 0>   0 > ;
: 0<>  0 <> ;

\ --- Memory operations ---
: FILL  ( addr u char -- )
  -ROT  0 ?DO 2DUP I + C! LOOP 2DROP ;   \ ?DO: a zero count filled 4G bytes

: ERASE  ( addr u -- )  0 FILL ;

\ MOVE is now a kernel primitive (calls memmove)

\ --- Pictured Numeric Output (double-cell) ---
: MU/MOD  ( ud u -- rem udquot )
  >R 0 R@ UM/MOD -ROT R> UM/MOD ROT ;

: #  ( ud -- ud' )
  BASE @ MU/MOD ROT
  DUP 10 < IF 48 + ELSE 10 - 65 + THEN
  HOLD ;

: #S  ( ud -- 0 0 )
  BEGIN # 2DUP OR 0= UNTIL ;

: SIGN  ( n -- )
  0< IF 45 HOLD THEN ;

: U.  ( u -- )
  0 <# #S #> TYPE SPACE ;

: .R  ( n width -- )
  SWAP DUP >R ABS 0
  <# #S R> SIGN #>
  ROT OVER - SPACES TYPE ;

: U.R  ( u width -- )
  >R 0 <# #S #> R> OVER - SPACES TYPE ;
: .S  ( -- )   \ <depth>, then the stack from the bottom up, as gforth writes it
  [CHAR] < EMIT DEPTH 0 .R ." > "  DEPTH 0 ?DO DEPTH I - 1- PICK . LOOP ;

\ --- String Utilities ---
: CMOVE  ( src dest u -- )
  DUP 0 > IF 0 DO  OVER I + C@  OVER I + C!  LOOP ELSE DROP THEN 2DROP ;

: CMOVE>  ( src dest u -- )
  BEGIN DUP 0 > WHILE
    1- >R  OVER R@ + C@  OVER R@ + C!  R>
  REPEAT DROP 2DROP ;

: /STRING  ( addr u n -- addr+n u-n )
  ROT OVER + ROT ROT - ;

: COMPARE  ( a1 u1 a2 u2 -- n )
  ROT 2DUP SWAP - >R MIN    ( a1 a2 min-len  R: u1-u2 )
  DUP 0 > IF
    0 DO
      OVER I + C@  OVER I + C@  -
      ?DUP IF
        0< IF 2DROP R> DROP -1 ELSE 2DROP R> DROP 1 THEN
        UNLOOP EXIT
      THEN
    LOOP
  ELSE DROP THEN
  2DROP
  R> DUP IF 0< IF -1 ELSE 1 THEN THEN ;

\ SEARCH is a kernel primitive (memcmp-based)

: PLACE  ( addr u dest -- )
  2DUP C!  1+ SWAP CMOVE ;

: -TRAILING  ( addr u -- addr u' )
  BEGIN DUP 0 > WHILE
    2DUP + 1- C@ BL <> IF EXIT THEN 1-
  REPEAT ;

\ --- Double-Number Arithmetic ---
: D>S  ( d -- n )  DROP ;
: DNEGATE  ( d -- -d )  INVERT SWAP INVERT SWAP 1 0 D+ ;
: DABS  ( d -- |d| )  DUP 0< IF DNEGATE THEN ;
: D0=  ( d -- flag )  OR 0= ;
: D0<  ( d -- flag )  NIP 0< ;
: D=  ( d1 d2 -- flag )  D- D0= ;
: D<  ( d1 d2 -- flag )  ROT 2DUP = IF 2DROP U< ELSE > NIP NIP THEN ;
: M+  ( d n -- d )  S>D D+ ;
: D.  ( d -- )  DUP >R DABS <# #S R> SIGN #> TYPE SPACE ;
: D.R  ( d width -- )  >R DUP >R DABS <# #S R> SIGN #> R> OVER - SPACES TYPE ;

\ --- Core Arithmetic & System ---

: SM/REM  ( d n -- rem quot )
  2DUP XOR >R              \ R: sign of quotient
  OVER >R                   \ R: sign of remainder (= sign of dividend hi)
  ABS >R DABS R>            \ make all positive: ( ud |n| )
  UM/MOD                    \ ( urem uquot ); -10 and -11 there
  R> 0< IF SWAP NEGATE SWAP THEN   \ rem gets dividend sign
  R> 0< IF                         \ quot gets combined sign, and must fit
    1 31 LSHIFT OVER U< IF -11 THROW THEN NEGATE
  ELSE DUP 0< IF -11 THROW THEN THEN ;

: FM/MOD  ( d n -- rem quot )   \ floored: the remainder takes the divisor's sign
  DUP >R  SM/REM
  OVER IF OVER 0< R@ 0< XOR IF
    DUP 1 31 LSHIFT = IF -11 THROW THEN  1- SWAP R@ + SWAP
  THEN THEN  R> DROP ;

: */MOD  ( n1 n2 n3 -- rem quot )  >R M* R> SM/REM ;   \ symmetric, as / and /MOD are (the hardware divide truncates)
: */     ( n1 n2 n3 -- n4 )  */MOD NIP ;

: >BODY  ( xt -- addr )  8 + ;

: SOURCE  ( -- addr u )  SOURCE-PTR @ NTIB @ ;

: WITHIN  ( n lo hi -- flag )  OVER - >R - R> U< ;

: ALIGNED  ( addr -- a-addr )  3 + -4 AND ;

: ALIGN  ( -- )  HERE ALIGNED HERE - ALLOT ;

\ ABORT" is -2 THROW (9.6.2.0680): a CATCH takes it, and only when none
\ does is the text displayed, by QUIT-HOOK
2VARIABLE ABORT"-TEXT
: (ABORT")  ( flag c-addr u -- )  ROT IF ABORT"-TEXT 2! -2 THROW THEN 2DROP ;
: ABORT"  ( flag "text" -- )
  (S") POSTPONE (ABORT") ; IMMEDIATE COMPILE-ONLY   \ (S") compiles the literal whatever STATE is

\ A deferred word does (DEFER-UNSET) until IS gives it an action: an
\ error that says so (-2, as ABORT" is), where it used to execute 0
: (DEFER-UNSET)  ( -- )  TRUE ABORT" deferred word not set" ;
: DEFER  ( "name" -- )  CREATE ['] (DEFER-UNSET) , DOES> @ EXECUTE ;

\ IS and ACTION-OF take a word DEFER made, and another is -32, as TO's
\ is: they used to write any word's second cell on, a variable's
\ neighbour or a colon definition's code
DEFER (A-DEFER)
' (A-DEFER) CELL+ @ CONSTANT (DEFER-DOES)
: (DEFER-BODY)  ( "name" -- addr )
  ' DUP CELL+ @ (DEFER-DOES) <> IF -32 THROW THEN 8 + ;
: IS         (DEFER-BODY)  STATE @ IF POSTPONE LIT , POSTPONE !  ELSE !  THEN ; IMMEDIATE
: ACTION-OF  (DEFER-BODY)  STATE @ IF POSTPONE LIT , POSTPONE @  ELSE @  THEN ; IMMEDIATE

: >IN  ( -- addr )  TOIN ;

\ PAD is a transient region above HERE (ANS). Separate from the kernel's
\ word_buf (WORD) and pno_buf (<# HOLD #>/.) so parse and numeric output
\ do not stomp the user pad.
: PAD  ( -- addr )  HERE 128 + ;

: >NUMBER  ( ud1 c-addr1 u1 -- ud2 c-addr2 u2 )
  BEGIN
    DUP
  WHILE
    OVER C@
    DUP 48 58 WITHIN IF 48 - ELSE
    DUP 65 91 WITHIN IF 65 - 10 + ELSE
    DUP 97 123 WITHIN IF 97 - 10 + ELSE
    DROP EXIT THEN THEN THEN
    DUP BASE @ >= IF DROP EXIT THEN
    >R 2SWAP SWAP BASE @ UM* ROT BASE @ * + R> 0 D+
    2SWAP SWAP 1+ SWAP 1-
  REPEAT ;

\ --- Utilities, Loops & Parsing ---

: 2*  ( n -- n*2 )  DUP + ;
: U>  ( u1 u2 -- flag )  SWAP U< ;

\ REFILL (6.2.2125, 11.6.2.2125): the next line becomes the input source --
\ #TIB its length, >IN zero -- or false at the end of input with the source
\ unchanged.  A string (EVALUATE) has no next line; a file's is read by
\ ACCEPT (6.1.0695): a line from the user input device into c-addr,
\ leaving the input source alone.  It ends at LF, takes no CR (so a CR LF
\ line is one line), and at the end of the input gives what it has.
: ACCEPT  ( c-addr +n1 -- +n2 )
  0 BEGIN 2DUP > WHILE                          ( c-addr n1 i )
    KEY DUP 10 = OVER 0< OR IF DROP NIP NIP EXIT THEN
    DUP 13 = IF DROP ELSE 3 PICK 2 PICK + C! 1+ THEN
  REPEAT NIP NIP ;

\ REFILL-FILE, set when the file words are.
DEFER REFILL-FILE  ( -- flag )
DEFER REFILL-BLOCK  ( -- flag )
: REFILL  ( -- flag )
  BLK @ IF REFILL-BLOCK EXIT THEN
  SOURCE-ID 0< IF FALSE EXIT THEN
  SOURCE-ID IF REFILL-FILE EXIT THEN
  TIB 4096 (ACCEPT) DUP -1 = IF DROP FALSE EXIT THEN
  TIB SOURCE-PTR !  NTIB ! 0 TOIN ! TRUE ;

\ ( in a file goes on to the next line for its ) (11.6.1.0080)
: (  ( "ccc<paren>" -- )
  BEGIN
    BEGIN TOIN @ NTIB @ < WHILE
      SOURCE-PTR @ TOIN @ + C@   1 TOIN +!
      41 = IF EXIT THEN
    REPEAT
    SOURCE-ID 1+ 2 U< BLK @ OR IF EXIT THEN    \ the user input device, a string, a block: it ends with it
    REFILL 0=
  UNTIL ; IMMEDIATE

\ MARKER keeps HERE, the FORTH word list's last word, the compilation
\ word list, the head of every other word list (WORDLIST chains them),
\ and the search order; its name puts them all back (6.2.1850)
: MARKER  ( "name" -- )
  HERE LATEST @ GET-CURRENT (WORDLISTS) @
  CREATE , , , ,                                 \ chain, current, latest, here
  (WORDLISTS) @ BEGIN ?DUP WHILE DUP @ , CELL+ @ REPEAT
  GET-ORDER DUP , 0 ?DO , LOOP                   \ n, then wid1 .. widn
  DOES>
    DUP @ (WORDLISTS) !  CELL+ DUP @ SET-CURRENT
    CELL+ DUP @ LATEST !  CELL+ DUP @ DP !  CELL+
    (WORDLISTS) @ BEGIN ?DUP WHILE               ( a wid )
      OVER @ OVER !  SWAP CELL+ SWAP CELL+ @
    REPEAT
    DUP @ SWAP CELL+ OVER CELLS +                ( n end )
    OVER 0 ?DO 1 CELLS - DUP @ -ROT LOOP DROP    ( widn .. wid1 n )
    SET-ORDER
    DICT-CACHE-CLEAR ;   \ the lookup cache may point behind the new DP

: .(  ( "text" -- )  41 PARSE TYPE ; IMMEDIATE   \ the comment's own ) must not come early: NUMBER used to swallow the leftovers as digits

: BUFFER:  ( u "name" -- )  CREATE ALLOT ;

: NOOP  ( -- ) ;

: ROLL  ( xu..x0 u -- xu-1..x0 xu )   \ fewer than u+2 items is -4, as PICK's
  DEPTH 2 - OVER <  OVER 0< OR IF -4 THROW THEN
  ?DUP IF SWAP >R 1- RECURSE R> SWAP THEN ;

: HOLDS  ( addr u -- )
  BEGIN DUP WHILE 1- 2DUP + C@ HOLD REPEAT 2DROP ;

: [DEFINED]  ( "name" -- flag )  BL WORD FIND NIP 0<> ; IMMEDIATE
: [UNDEFINED]  ( "name" -- flag )  BL WORD FIND NIP 0= ; IMMEDIATE

\ --- Conditional compilation (Tools Ext 15.6.2.2530-2533): [IF] [ELSE] [THEN]
\ nest, and skip across lines by REFILL; the names are read uppercased, as
\ the interpreter reads them ((WORD)), so [if] and [IF] are one word.
: [ELSE]  ( -- )
  1 BEGIN
    BEGIN (WORD) COUNT DUP WHILE
      2DUP S" [IF]" COMPARE 0= IF 2DROP 1+ ELSE
      2DUP S" [ELSE]" COMPARE 0= IF 2DROP 1- DUP IF 1+ THEN ELSE
      2DUP S" [THEN]" COMPARE 0= IF 2DROP 1- ELSE 2DROP THEN THEN THEN
      ?DUP 0= IF EXIT THEN
    REPEAT 2DROP
  REFILL 0= UNTIL DROP ; IMMEDIATE
: [IF]  ( flag -- )  0= IF POSTPONE [ELSE] THEN ; IMMEDIATE
: [THEN]  ( -- ) ; IMMEDIATE

\ --- Deferred words, the rest (Core Ext 6.2.1175 / 6.2.1177)
: DEFER!  ( xt2 xt1 -- )  8 + ! ;
: DEFER@  ( xt1 -- xt2 )  8 + @ ;

\ --- Double-number words, the rest (Double / Double Ext)
: D2*  ( d -- d*2 )  2DUP D+ ;
: D2/  ( d -- d/2 )  DUP 1 AND >R 2/ SWAP 1 RSHIFT R> IF 1 31 LSHIFT OR THEN SWAP ;
: DU<  ( ud1 ud2 -- flag )  ROT 2DUP = IF 2DROP U< ELSE U> NIP NIP THEN ;
: T*  ( ud u -- ut )  TUCK UM* 2SWAP UM* SWAP >R 0 D+ R> -ROT ;
: T/  ( ut u -- ud )  >R 0 R@ UM/MOD DROP R@ UM/MOD -ROT R> UM/MOD NIP SWAP ;
: M*/  ( d1 n1 +n2 -- d2 )
  >R 2DUP XOR 0< >R ABS -ROT DABS ROT T*  R> R> SWAP >R T/  R> IF DNEGATE THEN ;

DEFER (ENVIRONMENT?)  ( c-addr u -- false | i*x true )   \ the word sets after this add theirs
:NONAME  2DROP FALSE ; IS (ENVIRONMENT?)
: ENVIRONMENT?  ( c-addr u -- false | i*x true )
  2DUP S" /COUNTED-STRING" COMPARE 0= IF 2DROP 255 TRUE EXIT THEN
  2DUP S" /HOLD" COMPARE 0= IF 2DROP 128 TRUE EXIT THEN
  2DUP S" /PAD" COMPARE 0= IF 2DROP 128 TRUE EXIT THEN
  2DUP S" ADDRESS-UNIT-BITS" COMPARE 0= IF 2DROP 8 TRUE EXIT THEN
  2DUP S" CORE" COMPARE 0= IF 2DROP TRUE TRUE EXIT THEN
  2DUP S" FLOATING" COMPARE 0= IF 2DROP TRUE TRUE EXIT THEN
  2DUP S" FLOORED" COMPARE 0= IF 2DROP FALSE TRUE EXIT THEN
  2DUP S" MAX-CHAR" COMPARE 0= IF 2DROP 255 TRUE EXIT THEN
  2DUP S" MAX-D" COMPARE 0= IF 2DROP -1 2147483647 TRUE EXIT THEN
  2DUP S" MAX-N" COMPARE 0= IF 2DROP 2147483647 TRUE EXIT THEN
  2DUP S" MAX-U" COMPARE 0= IF 2DROP -1 TRUE EXIT THEN
  2DUP S" MAX-UD" COMPARE 0= IF 2DROP -1 -1 TRUE EXIT THEN
  2DUP S" RETURN-STACK-CELLS" COMPARE 0= IF 2DROP 2048 TRUE EXIT THEN
  2DUP S" STACK-CELLS" COMPARE 0= IF 2DROP 2048 TRUE EXIT THEN
  2DUP S" WORDLISTS" COMPARE 0= IF 2DROP 8 TRUE EXIT THEN
  (ENVIRONMENT?) ;

\ --- Numbers the kernel's NUMBER does not take (3.4.1.3): the interpreter
\ hands such a token to NUMBER-HOOK ( c-addr -- d 2 | n 1 | 0 ).  A number
\ ending in '.' is a double; # $ % before one (or before its '-') give it
\ the base 10, 16 or 2 whatever BASE is; and 'c' is the character's number.
: (NUMBER)  ( c-addr u -- d 2 | n 1 | 0 )   \ in BASE
  DUP 0= IF 2DROP 0 EXIT THEN
  2DUP + 1- C@ 46 = DUP >R IF 1- THEN              \ a trailing '.': a double
  DUP IF OVER C@ 45 = ELSE FALSE THEN DUP >R IF 1 /STRING THEN   \ a '-'
  DUP 0= IF 2DROP R> R> 2DROP 0 EXIT THEN
  0 0 2SWAP >NUMBER NIP IF 2DROP R> R> 2DROP 0 EXIT THEN
  R> IF DNEGATE THEN
  R> IF 2 ELSE DROP 1 THEN ;
: (DNUMBER)  ( c-addr -- d 2 | n 1 | 0 )
  COUNT
  DUP 3 = IF OVER C@ 39 = IF OVER 2 + C@ 39 = IF 2DROP (TOKEN) 1+ C@ 1 EXIT THEN THEN THEN   \ as written, not uppercased
  BASE @ >R
  DUP IF
    OVER C@ CASE 35 OF 10 ENDOF 36 OF 16 ENDOF 37 OF 2 ENDOF 0 SWAP ENDCASE
    ?DUP IF BASE ! 1 /STRING THEN
  THEN
  (NUMBER)  R> BASE ! ;
' (DNUMBER) NUMBER-HOOK !

: BLANK  ( addr u -- )  BL FILL ;

\ --- Search-Order Words ---
: DEFINITIONS  ( -- )  GET-ORDER OVER SET-CURRENT 0 ?DO DROP LOOP ;
: ALSO         ( -- )  GET-ORDER OVER SWAP 1+ SET-ORDER ;
: PREVIOUS     ( -- )  GET-ORDER SWAP DROP 1- SET-ORDER ;
: FORTH        ( -- )  GET-ORDER NIP FORTH-WORDLIST SWAP SET-ORDER ;
: ONLY         ( -- )  -1 SET-ORDER ;

\ --- Missing Core / Utility Words ---

: WORDS
  LATEST @
  BEGIN
    DUP
  WHILE
    DUP 4 + C@ 31 AND >R
    DUP 5 + R@ TYPE SPACE
    R> DROP @
  REPEAT
  DROP CR ;

: UNUSED ( -- u )
  LIMIT HERE - ;

\ --- File-Access Constants ---

1 CONSTANT R/O
2 CONSTANT W/O
3 CONSTANT R/W
6 CONSTANT W/O-APPEND
10 CONSTANT W/O-CREATE
11 CONSTANT R/W-CREATE
18 CONSTANT W/O-TRUNC

\ --- File-Access High-level Words ---

\ READ-LINE (11.6.1.2090) reads a piece of the file, takes the line from
\ it and moves the file's position back to the line's end, so nothing is
\ held back: FILE-POSITION and READ-FILE see the file as the lines read
\ left it, and two files can be read a line at a time in turn.  A file
\ that cannot be positioned (a pipe) is read a byte at a time.  A line
\ ends at LF; a CR before the LF is not part of it.
512 CONSTANT RL-CHUNK
RL-CHUNK BUFFER: RL-BUF
VARIABLE RL-DEST  VARIABLE RL-MAX  VARIABLE RL-N  VARIABLE RL-FID
2VARIABLE RL-POS
: RL-TAKE  ( n -- )  RL-BUF RL-DEST @ RL-N @ + ROT DUP RL-N +! MOVE ;
: RL-LINE  ( -- u2 true 0 )     \ the line's end: no CR before the LF
  RL-N @ IF RL-DEST @ RL-N @ + 1- C@ 13 = IF -1 RL-N +! THEN THEN
  RL-N @ TRUE 0 ;
: RL-BACK  ( u -- ior )         \ the file's position: u bytes past RL-POS
  0 RL-POS 2@ D+ RL-FID @ REPOSITION-FILE ;
: RL-CHUNKED  ( -- u2 flag ior )
  BEGIN
    RL-FID @ FILE-POSITION ?DUP IF NIP NIP 0 FALSE ROT EXIT THEN RL-POS 2!
    RL-BUF  RL-MAX @ RL-N @ - 1+ RL-CHUNK MIN  RL-FID @ READ-FILE
    ?DUP IF NIP 0 FALSE ROT EXIT THEN
    DUP 0= IF DROP RL-N @ DUP 0<> 0 EXIT THEN      \ the end of the file
    0 BEGIN 2DUP > WHILE                             ( got i )
      RL-BUF OVER + C@ 10 = IF
        NIP DUP RL-TAKE 1+ RL-BACK ?DUP IF 0 FALSE ROT EXIT THEN RL-LINE EXIT
      THEN 1+
    REPEAT DROP                                      ( got )
    RL-N @ OVER + RL-MAX @ > IF                      \ fuller than the buffer: the rest next time
      DROP RL-MAX @ RL-N @ - DUP RL-TAKE RL-BACK ?DUP IF 0 FALSE ROT EXIT THEN
      RL-N @ TRUE 0 EXIT
    THEN
    RL-TAKE
  AGAIN ;
: RL-BYTES  ( -- u2 flag ior )  \ a byte at a time: a file that cannot be positioned
  BEGIN
    RL-N @ RL-MAX @ = IF RL-N @ TRUE 0 EXIT THEN
    RL-BUF 1 RL-FID @ READ-FILE ?DUP IF NIP 0 FALSE ROT EXIT THEN
    0= IF RL-N @ DUP 0<> 0 EXIT THEN
    RL-BUF C@ 10 = IF RL-LINE EXIT THEN
    1 RL-TAKE
  AGAIN ;
: READ-LINE ( c-addr u1 fileid -- u2 flag ior )
  RL-FID ! RL-MAX ! RL-DEST ! 0 RL-N !
  RL-FID @ FILE-POSITION NIP NIP IF RL-BYTES ELSE RL-CHUNKED THEN ;

\ --- Files as the input source (11.6.1.1717 INCLUDE-FILE, 11.6.1.1718
\ INCLUDED).  Each file being included has a frame: its fileid, the
\ number of the line being interpreted, its name for the report of an
\ error, the return stack pointer (a THROW that a CATCH outside took
\ leaves the frame behind, and the next INCLUDE-FILE closes it) and a
\ line buffer.  Each line is interpreted by (EVALUATE) with SOURCE-ID
\ the fileid, and REFILL reads the next into the same buffer.  The data
\ stack is the program's: nothing of INCLUDE-FILE's is kept on it.
8 CONSTANT #INCLUDE              \ files included one inside another
4096 CONSTANT /INCLUDE-LINE      \ a line's characters
CREATE INC-BUFS  /INCLUDE-LINE #INCLUDE * ALLOT
CREATE INC-FID   #INCLUDE CELLS ALLOT
CREATE INC-LINE  #INCLUDE CELLS ALLOT
CREATE INC-RP    #INCLUDE CELLS ALLOT
CREATE INC-NAMES #INCLUDE 256 * ALLOT
CREATE INC-POS   #INCLUDE 2 * CELLS ALLOT   \ where the line being interpreted starts
VARIABLE INC-DEPTH  0 INC-DEPTH !
2VARIABLE INC-NEXT-NAME  0 0 INC-NEXT-NAME 2!
: INC  ( array -- addr )  INC-DEPTH @ 1- CELLS + ;
: INC-BUF  ( -- addr )  INC-DEPTH @ 1- /INCLUDE-LINE * INC-BUFS + ;
: INC-NAME  ( -- c-addr )  INC-DEPTH @ 1- 256 * INC-NAMES + ;
: INC-POP  ( -- )  INC-FID INC @ CLOSE-FILE DROP  -1 INC-DEPTH +! ;
: INC-POS@  ( -- a-addr )  INC-DEPTH @ 1- 2 * CELLS INC-POS + ;
: INC-READ  ( -- u flag )
  INC-FID INC @ FILE-POSITION IF 2DROP 0 0 THEN INC-POS@ 2!
  INC-BUF /INCLUDE-LINE INC-FID INC @ READ-LINE THROW
  DUP IF 1 INC-LINE INC +! THEN ;
: (REFILL-FILE)  ( -- flag )
  INC-READ IF INC-BUF SOURCE-PTR ! NTIB ! 0 TOIN ! TRUE ELSE DROP FALSE THEN ;
' (REFILL-FILE) IS REFILL-FILE
: INCLUDE-FILE  ( i*x fileid -- j*x )
  BEGIN INC-DEPTH @ WHILE INC-RP INC @ RP@ U< WHILE INC-POP REPEAT THEN
  INC-DEPTH @ #INCLUDE = IF CLOSE-FILE DROP -37 THROW THEN
  1 INC-DEPTH +!  INC-FID INC !  0 INC-LINE INC !  RP@ INC-RP INC !
  INC-NEXT-NAME 2@ 255 MIN INC-NAME PLACE  0 0 INC-NEXT-NAME 2!
  BEGIN INC-READ WHILE INC-BUF SWAP INC-FID INC @ 0 (EVALUATE) REPEAT DROP
  INC-POP ;
\ The names of the files INCLUDED, a counted string each, in a region of
\ their own: REQUIRED (11.6.2.2144.50) includes a file once
CREATE INC-SEEN 8192 ALLOT
VARIABLE INC-SEEN-END  INC-SEEN INC-SEEN-END !
: INC-SEEN?  ( c-addr u -- flag )
  INC-SEEN BEGIN DUP INC-SEEN-END @ U< WHILE
    >R 2DUP R@ COUNT COMPARE 0= IF 2DROP R> DROP TRUE EXIT THEN
    R> COUNT +
  REPEAT DROP 2DROP FALSE ;
: INC-SAW  ( c-addr u -- )
  255 MIN DUP 1+ INC-SEEN-END @ + INC-SEEN 8192 + U> IF 2DROP EXIT THEN
  INC-SEEN-END @ PLACE  INC-SEEN-END @ C@ 1+ INC-SEEN-END +! ;
\ A relative name given while a file is being included is looked for
\ beside that file first, then as it is (from the current directory),
\ as gforth looks: a library includes its own files from anywhere
: (INC-DIR)  ( -- c-addr u )   \ the including file's directory, with its /
  INC-NAME COUNT BEGIN DUP WHILE 2DUP + 1- C@ 47 = IF EXIT THEN 1- REPEAT ;
CREATE (INC-PATH) 256 ALLOT
: (INC-RESOLVE)  ( c-addr u -- c-addr' u' )
  INC-DEPTH @ 0= IF EXIT THEN  DUP 0= IF EXIT THEN  OVER C@ 47 = IF EXIT THEN
  (INC-DIR) DUP 0= IF 2DROP EXIT THEN                ( c u dc du )
  2 PICK OVER + 255 > IF 2DROP EXIT THEN
  TUCK (INC-PATH) SWAP MOVE                          ( c u du )
  >R 2DUP (INC-PATH) R@ + SWAP MOVE                  ( c u ) ( R: du )
  DUP R> + (INC-PATH) SWAP                           ( c u path pu )
  2DUP FILE-STATUS NIP IF 2DROP ELSE 2SWAP 2DROP THEN ;
: INCLUDED  ( i*x c-addr u -- j*x )
  (INC-RESOLVE)
  2DUP INC-SEEN? 0= IF 2DUP INC-SAW THEN
  2DUP R/O OPEN-FILE ?DUP IF NIP NIP THROW THEN
  -ROT INC-NEXT-NAME 2!  INCLUDE-FILE ;
: INCLUDE  ( i*x "name" -- j*x )  PARSE-NAME INCLUDED ;

: REQUIRED  ( i*x c-addr u -- i*x )
  (INC-RESOLVE) 2DUP INC-SEEN? IF 2DROP EXIT THEN  INCLUDED ;
: REQUIRE  ( i*x "name" -- i*x )  PARSE-NAME REQUIRED ;

\ --- Compile-time ---
: COMPILE,  ( xt -- )  , ;

\ ======================================================================
\ The rest of the word sets the kernel has (2026-12-19): each is whole
\ ======================================================================

\ --- Core extension: SAVE-INPUT, RESTORE-INPUT (6.2.2182, 6.2.2148).  A
\ file's line is saved by where it starts in the file and its number, and
\ restoring it reads it again; a string's or the terminal's by the buffer,
\ which must be the one in use.
: SAVE-INPUT  ( -- xn ... x1 n )
  SOURCE-ID 0> IF INC-POS@ 2@ INC-LINE INC @ >IN @ SOURCE-ID 5 EXIT THEN
  SOURCE-PTR @ NTIB @ >IN @ SOURCE-ID 4 ;
: RESTORE-INPUT  ( xn ... x1 n -- flag )
  DUP 5 = SOURCE-ID 0> AND IF DROP
    SOURCE-ID <> IF 2DROP 2DROP TRUE EXIT THEN
    >R 1- INC-LINE INC !  INC-FID INC @ REPOSITION-FILE IF R> DROP TRUE EXIT THEN
    INC-READ 0= IF DROP R> DROP TRUE EXIT THEN
    INC-BUF SOURCE-PTR ! NTIB !  R> >IN !  FALSE EXIT
  THEN
  DUP 4 = SOURCE-ID 0> 0= AND IF DROP
    SOURCE-ID <> IF 2DROP DROP TRUE EXIT THEN
    >R NTIB @ <> SWAP SOURCE-PTR @ <> OR IF R> DROP TRUE EXIT THEN
    R> >IN !  FALSE EXIT
  THEN
  0 ?DO DROP LOOP TRUE ;
: [COMPILE]  ( "name" -- )  ' COMPILE, ; IMMEDIATE COMPILE-ONLY

\ --- Double-number: the rest (8.6.1, 8.6.2)
: 2LITERAL  ( x1 x2 -- )  SWAP POSTPONE LITERAL POSTPONE LITERAL ; IMMEDIATE COMPILE-ONLY
: DMAX  ( d1 d2 -- d3 )  2OVER 2OVER D< IF 2SWAP THEN 2DROP ;
: DMIN  ( d1 d2 -- d3 )  2OVER 2OVER D< 0= IF 2SWAP THEN 2DROP ;
: 2ROT  ( x1 x2 x3 x4 x5 x6 -- x3 x4 x5 x6 x1 x2 )  2>R 2SWAP 2R> 2SWAP ;
: 2VALUE  ( x1 x2 "name" -- )  CREATE , , DOES> 2@ ;

\ TO knows a value by the code its DOES> runs: VALUE's stores a cell,
\ 2VALUE's two; the floating-point set adds FVALUE's, Locals the locals
0 VALUE (A-VALUE)  0. 2VALUE (A-2VALUE)
' (A-VALUE) CELL+ @ CONSTANT (VALUE-DOES)
' (A-2VALUE) CELL+ @ CONSTANT (2VALUE-DOES)
DEFER (TO-OTHER)  ( i*x xt -- )   \ the sets after this one: -32 THROW when none takes it
:NONAME  -32 THROW ; IS (TO-OTHER)
: (TO)  ( i*x xt -- )
  DUP CELL+ @ (VALUE-DOES) = IF >BODY STATE @ IF POSTPONE LITERAL POSTPONE ! ELSE ! THEN EXIT THEN
  DUP CELL+ @ (2VALUE-DOES) = IF >BODY STATE @ IF POSTPONE LITERAL POSTPONE 2! ELSE 2! THEN EXIT THEN
  (TO-OTHER) ;
DEFER (TO-NAME)  ( i*x "name" -- )  \ Locals looks at the name first
:NONAME  ' (TO) ; IS (TO-NAME)
: TO  ( i*x "name" -- )  (TO-NAME) ; IMMEDIATE

\ --- String: SLITERAL (17.6.1.2212) and substitution (17.6.2)
: SLITERAL  ( c-addr u -- )
  ['] (SLIT) COMPILE,  DUP ,  HERE OVER ALLOT SWAP MOVE  ALIGN ; IMMEDIATE COMPILE-ONLY
\ the substitutions REPLACES makes: a list in the heap, name and text each
\ a name matches whatever its case, as words do
: (CHAR-UPPER)  ( c -- c )  DUP 97 123 WITHIN IF 32 - THEN ;
: (SAME-NAME?)  ( c-addr1 u1 c-addr2 u2 -- flag )
  ROT OVER <> IF DROP 2DROP FALSE EXIT THEN
  0 ?DO OVER I + C@ (CHAR-UPPER) OVER I + C@ (CHAR-UPPER) <> IF 2DROP FALSE UNLOOP EXIT THEN LOOP
  2DROP TRUE ;
VARIABLE SUBST-LIST  0 SUBST-LIST !     \ node: next, name len, name addr, text len, text addr
: SUBST-FIND  ( c-addr u -- node | 0 )
  SUBST-LIST @ BEGIN DUP WHILE
    >R 2DUP R@ 2 CELLS + @ R@ CELL+ @ (SAME-NAME?) IF 2DROP R> EXIT THEN R> @
  REPEAT NIP NIP ;
: SUBST-COPY  ( c-addr u -- c-addr2 u )   \ into the heap
  DUP ALLOCATE THROW  DUP >R SWAP DUP >R MOVE R> R> SWAP ;
: REPLACES  ( c-addr1 u1 c-addr2 u2 -- )
  2DUP SUBST-FIND ?DUP IF
    NIP NIP DUP 4 CELLS + @ FREE DROP  >R SUBST-COPY R@ 3 CELLS + ! R> 4 CELLS + ! EXIT
  THEN
  5 CELLS ALLOCATE THROW >R
  SUBST-COPY R@ CELL+ ! R@ 2 CELLS + !
  SUBST-COPY R@ 3 CELLS + ! R@ 4 CELLS + !
  SUBST-LIST @ R@ ! R> SUBST-LIST ! ;
VARIABLE SB-DEST  VARIABLE SB-MAX  VARIABLE SB-N  VARIABLE SB-COUNT
: SB-PUT  ( c-addr u -- )   \ append, or note the overflow
  DUP SB-N @ + SB-MAX @ > IF 2DROP SB-MAX @ 1+ SB-N ! EXIT THEN
  TUCK SB-DEST @ SB-N @ + SWAP MOVE SB-N +! ;
: (SCAN%)  ( c-addr u -- c-addr' u' )   \ to the next %, or the end
  BEGIN DUP WHILE OVER C@ 37 <> WHILE 1 /STRING REPEAT THEN ;
: SUBSTITUTE  ( c-addr1 u1 c-addr2 u2 -- c-addr2 u3 n )
  \ the result is built in the heap and copied over at the end, so the
  \ buffers may overlap
  DUP SB-MAX !  1+ ALLOCATE THROW SB-DEST !  >R  0 SB-N ! 0 SB-COUNT !
  BEGIN DUP WHILE
    OVER C@ 37 <> IF OVER 1 SB-PUT 1 /STRING ELSE
      1 /STRING 2DUP (SCAN%)                         ( a u a' u' )
      DUP 0= IF 2DROP S" %" SB-PUT ELSE              \ no second %: the rest as it is
        2SWAP DROP  >R OVER R@ - R> SWAP             ( a' u' a len )
        DUP 0= IF 2DROP S" %" SB-PUT ELSE            \ %% is %
          2DUP SUBST-FIND ?DUP IF
            NIP NIP DUP 4 CELLS + @ SWAP 3 CELLS + @ SB-PUT 1 SB-COUNT +!
          ELSE 2>R S" %" SB-PUT 2R> SB-PUT S" %" SB-PUT THEN
        THEN
        1 /STRING
      THEN
    THEN
  REPEAT 2DROP
  SB-DEST @ R@ SB-N @ SB-MAX @ MIN DUP >R MOVE  SB-DEST @ FREE DROP
  R> R> SWAP
  SB-N @ SB-MAX @ > IF -78 ELSE SB-COUNT @ THEN ;
: UNESCAPE  ( c-addr1 u1 c-addr2 -- c-addr2 u2 )
  DUP >R 0 2SWAP OVER + SWAP ?DO
    I C@ 37 = IF 37 2 PICK 2 PICK + C! 1+ THEN
    I C@ 2 PICK 2 PICK + C! 1+
  LOOP NIP R> SWAP ;

\ --- File: CREATE-FILE, WRITE-LINE (11.6.1), FLUSH-FILE (11.6.2): a
\ write goes to the host at once, so there is nothing to flush
: CREATE-FILE  ( c-addr u fam -- fileid ior )  24 OR OPEN-FILE DUP IF DROP -63 THEN ;
CREATE (NEWLINE) 10 C,  ALIGN
: WRITE-LINE  ( c-addr u fileid -- ior )
  DUP >R WRITE-FILE ?DUP IF R> DROP EXIT THEN
  (NEWLINE) 1 R> WRITE-FILE IF -76 ELSE 0 THEN ;
: FLUSH-FILE  ( fileid -- ior )  DROP 0 ;

\ --- Facility: the terminal (10.6.1, 10.6.2), by ANSI escape sequences
: (ESC[)  ( -- )  27 EMIT 91 EMIT ;
: (.DEC)  ( n -- )  BASE @ >R DECIMAL 0 .R R> BASE ! ;
: AT-XY  ( u1 u2 -- )  (ESC[) 1+ (.DEC) 59 EMIT 1+ (.DEC) 72 EMIT ;
: PAGE  ( -- )  (ESC[) 50 EMIT 74 EMIT  (ESC[) 72 EMIT ;
: EMIT?  ( -- flag )  TRUE ;
\ EKEY gives a character as KEY does, or a key a terminal sends as an
\ escape sequence -- ESC [ or ESC O, then a letter or digits and ~ -- as
\ one of the K- numbers, which are above every character
: K-UP $40000001 ;  : K-DOWN $40000002 ;  : K-RIGHT $40000003 ;
: K-LEFT $40000004 ;  : K-HOME $40000005 ;  : K-END $40000006 ;
: K-INSERT $40000007 ;  : K-DELETE $40000008 ;  : K-PRIOR $40000009 ;
: K-NEXT $4000000A ;
: K-F1 $40000011 ;  : K-F2 $40000012 ;  : K-F3 $40000013 ;  : K-F4 $40000014 ;
: K-F5 $40000015 ;  : K-F6 $40000016 ;  : K-F7 $40000017 ;  : K-F8 $40000018 ;
: K-F9 $40000019 ;  : K-F10 $4000001A ;  : K-F11 $4000001B ;  : K-F12 $4000001C ;
: K-SHIFT-MASK $01000000 ;  : K-CTRL-MASK $02000000 ;  : K-ALT-MASK $04000000 ;
: (EKEY-TILDE)  ( n -- x )   \ ESC [ n ~
  CASE 1 OF K-HOME ENDOF 2 OF K-INSERT ENDOF 3 OF K-DELETE ENDOF 4 OF K-END ENDOF
       5 OF K-PRIOR ENDOF 6 OF K-NEXT ENDOF 7 OF K-HOME ENDOF 8 OF K-END ENDOF
       11 OF K-F1 ENDOF 12 OF K-F2 ENDOF 13 OF K-F3 ENDOF 14 OF K-F4 ENDOF
       15 OF K-F5 ENDOF 17 OF K-F6 ENDOF 18 OF K-F7 ENDOF 19 OF K-F8 ENDOF
       20 OF K-F9 ENDOF 21 OF K-F10 ENDOF 23 OF K-F11 ENDOF 24 OF K-F12 ENDOF
       $40000000 SWAP ENDCASE ;     \ a key with no K- name: above every character
: (EKEY-LETTER)  ( c -- x )
  CASE 65 OF K-UP ENDOF 66 OF K-DOWN ENDOF 67 OF K-RIGHT ENDOF 68 OF K-LEFT ENDOF
       72 OF K-HOME ENDOF 70 OF K-END ENDOF 80 OF K-F1 ENDOF 81 OF K-F2 ENDOF
       82 OF K-F3 ENDOF 83 OF K-F4 ENDOF $40000000 SWAP ENDCASE ;
\ The modifier of ESC [ n ; m: m-1 holds shift 1, alt 2, ctrl 4
: (EKEY-MODS)  ( m -- mask )
  1- 0 OVER 1 AND IF K-SHIFT-MASK OR THEN  OVER 2 AND IF K-ALT-MASK OR THEN
  SWAP 4 AND IF K-CTRL-MASK OR THEN ;
: (EKEY-NUM)  ( c -- n c' )   \ digits from c on, and the character after
  0 SWAP BEGIN DUP 48 58 WITHIN WHILE 48 - SWAP 10 * + KEY REPEAT ;
\ A character read after ESC that began no sequence: the next EKEY's
VARIABLE (EKEY-BACK)  -1 (EKEY-BACK) !
: EKEY  ( -- x )
  (EKEY-BACK) @ DUP 0< 0= IF -1 (EKEY-BACK) ! EXIT THEN DROP
  KEY DUP 27 <> IF EXIT THEN
  KEY? 0= IF EXIT THEN
  KEY DUP 91 = OVER 79 = OR 0= IF (EKEY-BACK) ! EXIT THEN 2DROP
  KEY (EKEY-NUM)                       ( n c )
  1 SWAP DUP 59 = IF 2DROP KEY (EKEY-NUM) THEN   ( n m c )
  DUP 126 = IF DROP SWAP (EKEY-TILDE) ELSE ROT DROP (EKEY-LETTER) THEN  ( m x )
  SWAP (EKEY-MODS) OR ;
: EKEY?  ( -- flag )  (EKEY-BACK) @ 0< 0= KEY? OR ;
: EKEY>CHAR  ( x -- x false | char true )  DUP $40000000 U< ;
: EKEY>FKEY  ( x -- u flag )  DUP $40000000 AND 0<> ;

\ --- Facility: structures (10.6.2)
: BEGIN-STRUCTURE  ( "name" -- struct-sys 0 )  CREATE HERE 0 0 , DOES> @ ;
: END-STRUCTURE  ( struct-sys +n -- )  SWAP ! ;
: +FIELD  ( n1 n2 "name" -- n3 )  CREATE OVER , + DOES> @ + ;
: FIELD:  ( n1 "name" -- n2 )  ALIGNED 1 CELLS +FIELD ;
: CFIELD:  ( n1 "name" -- n2 )  1 CHARS +FIELD ;

\ --- Programming tools (15.6.1, 15.6.2)
: ?  ( a-addr -- )  @ . ;
: (.HEX)  ( u n -- )  BASE @ >R HEX >R 0 <# R> 0 ?DO # LOOP #> TYPE R> BASE ! ;
: DUMP  ( addr u -- )   \ 16 bytes a line: the address, the bytes, the characters
  OVER + DUP ROT ?DO   \ the end stays below the loop, for the two 2 PICKs
    CR I 8 (.HEX) ." :"
    16 0 DO J I + DUP 2 PICK U< IF C@ SPACE 2 (.HEX) ELSE DROP ."    " THEN LOOP
    2 SPACES
    16 0 DO J I + DUP 2 PICK U< IF C@ DUP 32 127 WITHIN 0= IF DROP 46 THEN EMIT ELSE DROP THEN LOOP
  16 +LOOP DROP CR ;
\ a name token is a word's header: its link, its length and flags, its name
: NAME>STRING  ( nt -- c-addr u )  DUP 5 + SWAP 4 + C@ 31 AND ;
: (NT>XT)  ( nt -- xt )  DUP 4 + C@ 31 AND + 8 + -4 AND ;
: NAME>INTERPRET  ( nt -- xt | 0 )  (NT>XT) ;
: NAME>COMPILE  ( nt -- x xt )
  DUP (NT>XT) SWAP 4 + C@ 128 AND IF ['] EXECUTE ELSE ['] COMPILE, THEN ;
: TRAVERSE-WORDLIST  ( i*x xt wid -- j*x )
  @ BEGIN DUP WHILE
    DUP 4 + C@ 64 AND 0= IF          \ not one being defined
      2DUP 2>R SWAP EXECUTE 0= IF 2R> 2DROP EXIT THEN 2R>
    THEN @
  REPEAT 2DROP ;
VARIABLE (XT>NT-XT)  VARIABLE (XT>NT-NT)
: (XT>NT?)  ( nt -- flag )   \ TRAVERSE-WORDLIST's: go on while not found
  DUP (NT>XT) (XT>NT-XT) @ = IF (XT>NT-NT) ! FALSE ELSE DROP TRUE THEN ;
: XT>NT  ( xt -- nt | 0 )   \ in the search order, then FORTH
  (XT>NT-XT) !  0 (XT>NT-NT) !
  GET-ORDER FORTH-WORDLIST SWAP 1+ 0 ?DO
    (XT>NT-NT) @ 0= IF ['] (XT>NT?) SWAP TRAVERSE-WORDLIST ELSE DROP THEN
  LOOP (XT>NT-NT) @ ;
VARIABLE (NR-RET)   \ the caller's return address, while the items move
: N>R  ( i*n +n -- ) ( R: -- j*x +n )
  R> (NR-RET) !  DUP BEGIN DUP WHILE ROT >R 1- REPEAT DROP >R  (NR-RET) @ >R ;
: NR>  ( -- i*x +n ) ( R: j*x +n -- )
  R> (NR-RET) !  R> DUP BEGIN DUP WHILE R> -ROT 1- REPEAT DROP  (NR-RET) @ >R ;
: AHEAD  ( -- orig )  POSTPONE FALSE POSTPONE IF ; IMMEDIATE COMPILE-ONLY
\ CS-PICK and CS-ROLL move the control-flow items on the data stack, and
\ the kernel's tags for them (CF-DEPTH, and CF-STACK's byte each)
: CS-PICK  ( u -- )
  DUP >R PICK  CF-STACK CF-DEPTH @ 1- R> - + C@  CF-STACK CF-DEPTH @ + C!  1 CF-DEPTH +! ;
: CS-ROLL  ( u -- )
  DUP >R ROLL
  CF-STACK CF-DEPTH @ 1- R@ - +  DUP C@ >R          ( a ) ( R: u tag )
  DUP 1+ SWAP R> R> SWAP >R MOVE                      \ the tags above it down one
  R> CF-STACK CF-DEPTH @ 1- + C! ;
: SYNONYM  ( "newname" "oldname" -- )   \ oldname found first: no newname made without it
  >IN @ >R  PARSE-NAME 2DROP  BL WORD FIND
  DUP 0= IF DROP COUNT (THROW-NAME) PLACE  R> DROP  -13 THROW THEN
  >IN @ R> >IN !  CREATE  >IN !  SWAP ,  1 = IF IMMEDIATE THEN
  DOES> @ EXECUTE ;
: FORGET  ( "name" -- )
  ' XT>NT ?DUP 0= IF -15 THROW THEN
  DUP DP !  @ GET-CURRENT !  DICT-CACHE-CLEAR ;

\ --- The Block word set (7.6): blocks of 1024 characters, block u at
\ (u-1)*1024 in a file -- blocks.fb in the current directory, made when
\ first wanted, unless OPEN-BLOCKS or USE (gforth's words) names another.
\ Eight buffers; the one used longest ago is taken for a block not in one,
\ and written first if UPDATE marked it.  A block the file does not reach
\ reads as blanks.
1024 CONSTANT B/BUF
8 CONSTANT #BUFS
CREATE BLOCK-BUFS  B/BUF #BUFS * ALLOT
CREATE BUF-BLK   #BUFS CELLS ALLOT     \ the block each holds, 0 none
CREATE BUF-DIRTY #BUFS CELLS ALLOT
CREATE BUF-AGE   #BUFS CELLS ALLOT
VARIABLE BUF-CLOCK  0 BUF-CLOCK !
VARIABLE BUF-CUR  -1 BUF-CUR !         \ the buffer BLOCK or BUFFER gave last
VARIABLE BLOCK-FID  0 BLOCK-FID !      \ 0: not open yet
CREATE BLOCK-NAME 256 ALLOT  S" blocks.fb" BLOCK-NAME PLACE
VARIABLE SCR  0 SCR !
: (BUF-CELL)  ( i array -- a-addr )  SWAP CELLS + ;
: (BUF)  ( i -- addr )  B/BUF * BLOCK-BUFS + ;
: EMPTY-BUFFERS  ( -- )
  #BUFS 0 DO 0 I BUF-BLK (BUF-CELL) !  0 I BUF-DIRTY (BUF-CELL) !  0 I BUF-AGE (BUF-CELL) ! LOOP
  -1 BUF-CUR ! ;
EMPTY-BUFFERS
: (BLOCK-FILE)  ( -- fileid )
  BLOCK-FID @ ?DUP IF EXIT THEN
  BLOCK-NAME COUNT R/W BIN OPEN-FILE IF
    DROP BLOCK-NAME COUNT R/W BIN CREATE-FILE THROW
  THEN DUP BLOCK-FID ! ;
: (BLOCK-AT)  ( u -- ior )  1- B/BUF UM* (BLOCK-FILE) REPOSITION-FILE ;
: (WRITE-BUF)  ( i -- )
  DUP BUF-DIRTY (BUF-CELL) @ IF
    DUP BUF-BLK (BUF-CELL) @ (BLOCK-AT) IF -34 THROW THEN
    DUP (BUF) B/BUF (BLOCK-FILE) WRITE-FILE IF -34 THROW THEN
    0 OVER BUF-DIRTY (BUF-CELL) !
  THEN DROP ;
: (FIND-BUF)  ( u -- i | -1 )
  #BUFS 0 DO DUP I BUF-BLK (BUF-CELL) @ = IF DROP I UNLOOP EXIT THEN LOOP DROP -1 ;
\ A free buffer, else the one used longest ago -- but never the one
\ holding the block being interpreted: LOAD reads from it in place
: (PINNED?)  ( i -- flag )  BUF-BLK (BUF-CELL) @  BLK @ DUP 0<> -ROT = AND ;
: (AGE)  ( i -- u )  DUP (PINNED?) IF DROP -1 ELSE BUF-AGE (BUF-CELL) @ THEN ;
: (OLDEST)  ( -- i )
  0 #BUFS 1 DO I (AGE) OVER (AGE) U< IF DROP I THEN LOOP ;
: (TOUCH)  ( i -- i )  1 BUF-CLOCK +!  BUF-CLOCK @ OVER BUF-AGE (BUF-CELL) !  DUP BUF-CUR ! ;
: (ASSIGN)  ( u -- i )  (OLDEST) DUP (WRITE-BUF)  TUCK BUF-BLK (BUF-CELL) ! ;
: (BLOCK#)  ( u -- u )  DUP 1 < IF -35 THROW THEN ;
: BUFFER  ( u -- a-addr )
  (BLOCK#) DUP (FIND-BUF) DUP 0< IF DROP (ASSIGN) ELSE NIP THEN (TOUCH) (BUF) ;
: BLOCK  ( u -- a-addr )
  (BLOCK#) DUP (FIND-BUF) DUP 0< 0= IF NIP (TOUCH) (BUF) EXIT THEN DROP
  DUP (ASSIGN) (TOUCH)                                  ( u i )
  DUP (BUF) B/BUF BL FILL
  SWAP (BLOCK-AT) IF 0 OVER BUF-BLK (BUF-CELL) ! -33 THROW THEN
  DUP (BUF) B/BUF (BLOCK-FILE) READ-FILE NIP IF 0 OVER BUF-BLK (BUF-CELL) ! -33 THROW THEN
  (BUF) ;
: UPDATE  ( -- )  BUF-CUR @ 0< IF EXIT THEN  TRUE BUF-CUR @ BUF-DIRTY (BUF-CELL) ! ;
: SAVE-BUFFERS  ( -- )  #BUFS 0 DO I (WRITE-BUF) LOOP ;
: FLUSH  ( -- )  SAVE-BUFFERS EMPTY-BUFFERS ;
: OPEN-BLOCKS  ( c-addr u -- )
  FLUSH  BLOCK-FID @ ?DUP IF CLOSE-FILE DROP THEN  0 BLOCK-FID !
  255 MIN BLOCK-NAME PLACE ;
: USE  ( "name" -- )  PARSE-NAME OPEN-BLOCKS ;
\ LOAD interprets the block as one line of 1024 characters, with BLK the
\ block; after it, the block that was being interpreted is fetched again
\ (its buffer may have been taken)
: LOAD  ( i*x u -- j*x )
  DUP BLOCK B/BUF ROT >R 0 R> (EVALUATE)
  BLK @ ?DUP IF BLOCK SOURCE-PTR ! THEN ;
: THRU  ( i*x u1 u2 -- j*x )  1+ SWAP ?DO I LOAD LOOP ;
: LIST  ( u -- )   \ sixteen lines of 64, numbered
  DUP SCR ! BLOCK 16 0 DO CR I 2 .R SPACE DUP I 64 * + 64 TYPE LOOP DROP CR ;
:NONAME  ( -- flag )  1 BLK +!  BLK @ BLOCK SOURCE-PTR !  B/BUF NTIB !  0 TOIN !  TRUE ;
IS REFILL-BLOCK
\ SAVE-INPUT in a block keeps the block and >IN; RESTORE-INPUT fetches it
: SAVE-INPUT  ( -- xn ... x1 n )  BLK @ IF >IN @ BLK @ 2 EXIT THEN SAVE-INPUT ;
: RESTORE-INPUT  ( xn ... x1 n -- flag )
  DUP 2 = BLK @ 0<> AND IF DROP DUP BLK ! BLOCK SOURCE-PTR ! B/BUF NTIB ! >IN ! FALSE EXIT THEN
  RESTORE-INPUT ;
\ \ in a block ends at the end of its line of 64 (7.6.2.2535)
: \  ( -- )  BLK @ IF TOIN @ 63 + -64 AND TOIN ! ELSE NTIB @ TOIN ! THEN ; IMMEDIATE

\ --- The Locals word set (13.6): locals live on a stack of their own,
\ LP pointing at the newest, so >R and DO do not move them.  A local's
\ name is a header in LOCAL-HEADS, which the kernel's FIND searches before
\ the search order while LOCALS-LIST is not 0; the header is immediate and
\ compiles a fetch at the local's offset from LP.  Sixty-four locals a
\ definition; a second declaration in one definition adds to the first.
16384 CONSTANT /LSTACK
CREATE LSTACK  /LSTACK CELLS ALLOT
LSTACK /LSTACK CELLS + CONSTANT LSTACK-TOP
VARIABLE LP  LSTACK-TOP LP !
: (L-ENTER)  ( xn ... x1 n -- )   \ x1, the top, into the first local
  DUP CELLS NEGATE LP @ + DUP LSTACK U< IF -5 THROW THEN LP !
  0 ?DO I CELLS LP @ + ! LOOP ;
: (L-LEAVE)  ( n -- )  LP +! ;
: (L@)  ( offset -- x )  LP @ + @ ;
: (L!)  ( x offset -- )  LP @ + ! ;

64 CONSTANT #LOCALS-MAX
CREATE LOCAL-HEADS  #LOCALS-MAX 64 * ALLOT
VARIABLE LOCAL-HERE           \ the next header's place
VARIABLE LOCALS-TOTAL         \ cells the definition has on the locals stack
VARIABLE LOCALS-GROUP         \ locals in the declaration being made
VARIABLE LOCALS-GROUP-START   \ its first header
: (LOCALS-RESET)  ( -- )
  0 LOCALS-LIST !  LOCAL-HEADS LOCAL-HERE !  0 LOCALS-TOTAL !  0 LOCALS-GROUP ! ;
(LOCALS-RESET)
: (PROBE)  12345 ;
' (PROBE) @ CONSTANT (DOCOL)
' (PROBE) CELL+ @ CONSTANT (LIT-XT)
' (PROBE) 3 CELLS + @ CONSTANT (EXIT-XT)
: (LOCAL-XT?)  ( xt -- flag )  LOCAL-HEADS LOCAL-HEADS #LOCALS-MAX 64 * + WITHIN ;
\ the offset of a local from LP now: the header holds (cells on the stack
\ after its declaration) - (its place in it)
: (LOCAL-OFFSET)  ( v -- offset )  LOCALS-TOTAL @ SWAP - CELLS ;
: (COMPILE-LOCAL)  ( v -- )  (LOCAL-OFFSET) POSTPONE LITERAL POSTPONE (L@) ;
: (LOCAL)  ( c-addr u -- )
  ?DUP 0= IF DROP
    LOCALS-GROUP @ ?DUP 0= IF EXIT THEN
    DUP LOCALS-TOTAL +!                   \ each header's v: total - place
    LOCALS-GROUP-START @ BEGIN DUP LOCAL-HERE @ U< WHILE
      DUP 4 + C@ 31 AND OVER + 8 + -4 AND  2 CELLS +   ( n hdr a-v )
      LOCALS-TOTAL @ OVER @ - SWAP !
      DUP 4 + C@ 31 AND + 8 + -4 AND 5 CELLS +
    REPEAT DROP
    POSTPONE LITERAL POSTPONE (L-ENTER)  0 LOCALS-GROUP !  EXIT
  THEN
  LOCALS-TOTAL @ LOCALS-GROUP @ + #LOCALS-MAX < 0= IF -8 THROW THEN
  CF-DEPTH @ IF -22 THROW THEN    \ inside IF, DO, BEGIN...: the frame would not always be made
  DUP 31 > IF -19 THROW THEN      \ a name is at most 31 characters, as in the kernel
  LOCALS-GROUP @ 0= IF LOCAL-HERE @ LOCALS-GROUP-START ! THEN
  LOCAL-HERE @ >R
  LOCALS-LIST @ R@ !  DUP 160 OR R@ 4 + C!       \ immediate, compile-only
  R@ 5 + SWAP 0 ?DO OVER I + C@ (CHAR-UPPER) OVER I + C! LOOP 2DROP
  R@ 4 + C@ 31 AND R@ + 8 + -4 AND               ( a-xt )
  (DOCOL) OVER !  (LIT-XT) OVER CELL+ !  LOCALS-GROUP @ OVER 2 CELLS + !
  ['] (COMPILE-LOCAL) OVER 3 CELLS + !  (EXIT-XT) OVER 4 CELLS + !
  5 CELLS + LOCAL-HERE !
  R> LOCALS-LIST !  1 LOCALS-GROUP +! ;
: (LOCALS-LEAVE)  ( -- )
  LOCALS-TOTAL @ ?DUP IF CELLS POSTPONE LITERAL POSTPONE (L-LEAVE) THEN ;
: (LOCALS-DONE)  ( -- )  (LOCALS-LEAVE) (LOCALS-RESET) ;
: EXIT  ( -- )  (LOCALS-LEAVE) POSTPONE EXIT ; IMMEDIATE COMPILE-ONLY
: DOES>  ( -- )  (LOCALS-DONE) POSTPONE DOES> ; IMMEDIATE COMPILE-ONLY
: CATCH  ( i*x xt -- j*x 0 | i*x n )  LP @ >R CATCH R> LP ! ;
:NONAME  ( "name" -- )
  >IN @ BL WORD FIND IF
    DUP (LOCAL-XT?) IF
      NIP 2 CELLS + @ (LOCAL-OFFSET) POSTPONE LITERAL POSTPONE (L!) EXIT
    THEN
  THEN DROP >IN !  ' (TO) ; IS (TO-NAME)
: LOCALS|  ( "name ... |" -- )
  BEGIN PARSE-NAME 2DUP S" |" COMPARE WHILE
    DUP 0= IF -16 THROW THEN (LOCAL)
  REPEAT 2DROP 0 0 (LOCAL) ; IMMEDIATE COMPILE-ONLY
:NONAME  ( c-addr u -- false | i*x true )
  2DUP S" #LOCALS" COMPARE 0= IF 2DROP #LOCALS-MAX TRUE EXIT THEN
  [ ACTION-OF (ENVIRONMENT?) COMPILE, ] ; IS (ENVIRONMENT?)
\ {: args | vals -- outs :}: the names are kept until :}, then declared
\ last first, the vals after zeros the code pushes for them
CREATE {:-NAMES  #LOCALS-MAX 2 * CELLS ALLOT
VARIABLE {:-N
: {:-NAME  ( "name" -- c-addr u )  PARSE-NAME DUP 0= IF -16 THROW THEN ;
: {:-IS  ( c-addr u c-addr2 u2 -- c-addr u flag )  2OVER COMPARE 0= ;
: {:-DECLARE  ( -- )   \ the last name first: the top of the stack is the last
  {:-N @ 0 ?DO {:-N @ 1- I - 2 * CELLS {:-NAMES + 2@ (LOCAL) LOOP 0 0 (LOCAL) ;
: {:  ( "args [| vals] [-- outs] :}" -- )
  0 {:-N !  FALSE                              ( in-vals )
  BEGIN {:-NAME S" :}" {:-IS 0= WHILE
    S" |" {:-IS IF 2DROP DROP TRUE ELSE
    S" --" {:-IS IF 2DROP BEGIN {:-NAME S" :}" COMPARE 0= UNTIL
      DROP {:-DECLARE EXIT
    THEN
      {:-N @ #LOCALS-MAX < 0= IF -8 THROW THEN
      {:-N @ 2 * CELLS {:-NAMES + 2!  1 {:-N +!
      DUP IF 0 POSTPONE LITERAL THEN           \ a val starts as 0
    THEN
  REPEAT 2DROP DROP {:-DECLARE ; IMMEDIATE COMPILE-ONLY
: ;  ( -- )  (LOCALS-DONE) POSTPONE ; ; IMMEDIATE COMPILE-ONLY

\ --- The Floating-Point word set (12.6): IEEE doubles, on a stack of
\ their own 1024 deep (the kernel's primitives: arithmetic, compares,
\ conversions, F@ F!, the stack words; libm for the rest; dtoa and strtod
\ for text).  A float is 8 address units; float-aligned is cell-aligned.
(FSP) @ CONSTANT (FSTACK-TOP)
1024 CONSTANT (FSTACK-CELLS)
: FDEPTH  ( -- +n )  (FSTACK-TOP) (FSP) @ - 3 RSHIFT ;
: FLOATS  ( n1 -- n2 )  8 * ;
: FLOAT+  ( f-addr1 -- f-addr2 )  8 + ;
: FALIGNED  ( addr -- f-addr )  ALIGNED ;
: FALIGN  ( -- )  ALIGN ;
: DFLOATS  ( n1 -- n2 )  8 * ;
: DFLOAT+  ( df-addr1 -- df-addr2 )  8 + ;
: DFALIGNED  ( addr -- df-addr )  ALIGNED ;
: DFALIGN  ( -- )  ALIGN ;
: DF@  ( df-addr -- ) ( F: -- r )  F@ ;
: DF!  ( df-addr -- ) ( F: r -- )  F! ;
: SFLOATS  ( n1 -- n2 )  4 * ;
: SFLOAT+  ( sf-addr1 -- sf-addr2 )  4 + ;
: SFALIGNED  ( addr -- sf-addr )  ALIGNED ;
: SFALIGN  ( -- )  ALIGN ;
: FLITERAL  ( F: r -- )  ['] (FLIT) COMPILE,  HERE 8 ALLOT F! ; IMMEDIATE COMPILE-ONLY
: FCONSTANT  ( "name" -- ) ( F: r -- )  CREATE HERE 8 ALLOT F!  DOES> F@ ;
: FVARIABLE  ( "name" -- )  CREATE 8 ALLOT ;
: FVALUE  ( "name" -- ) ( F: r -- )  CREATE HERE 8 ALLOT F!  DOES> F@ ;
0 S>F FVALUE (AN-FVALUE)
' (AN-FVALUE) CELL+ @ CONSTANT (FVALUE-DOES)
:NONAME  ( i*x xt -- )
  DUP CELL+ @ (FVALUE-DOES) = IF >BODY STATE @ IF POSTPONE LITERAL POSTPONE F! ELSE F! THEN EXIT THEN
  [ ACTION-OF (TO-OTHER) COMPILE, ] ; IS (TO-OTHER)
: FFIELD:  ( n1 "name" -- n2 )  FALIGNED 1 FLOATS +FIELD ;
: DFFIELD:  ( n1 "name" -- n2 )  DFALIGNED 1 DFLOATS +FIELD ;
: SFFIELD:  ( n1 "name" -- n2 )  SFALIGNED 1 SFLOATS +FIELD ;
: FMAX  ( F: r1 r2 -- r3 )  FOVER FOVER F< IF FSWAP THEN FDROP ;
: FMIN  ( F: r1 r2 -- r3 )  FOVER FOVER F< 0= IF FSWAP THEN FDROP ;
: FLOOR  ( F: r1 -- r2 )  0 (FLIBM1) ;
: FROUND  ( F: r1 -- r2 )  1 (FLIBM1) ;   \ rint: to nearest, ties to even
: FTRUNC  ( F: r1 -- r2 )  2 (FLIBM1) ;
: FSIN  3 (FLIBM1) ;   : FCOS  4 (FLIBM1) ;   : FTAN  5 (FLIBM1) ;
: FASIN  6 (FLIBM1) ;  : FACOS  7 (FLIBM1) ;  : FATAN  8 (FLIBM1) ;
: FSINH  9 (FLIBM1) ;  : FCOSH  10 (FLIBM1) ; : FTANH  11 (FLIBM1) ;
: FASINH  12 (FLIBM1) ;  : FACOSH  13 (FLIBM1) ;  : FATANH  14 (FLIBM1) ;
: FEXP  15 (FLIBM1) ;  : FEXPM1  16 (FLIBM1) ;  : FLN  17 (FLIBM1) ;
: FLNP1  18 (FLIBM1) ; : FLOG  19 (FLIBM1) ;
: FATAN2  ( F: r1 r2 -- r3 )  0 (FLIBM2) ;   \ atan2(r1, r2): the angle of (r2, r1)
: F**  ( F: r1 r2 -- r3 )  1 (FLIBM2) ;
: FALOG  ( F: r1 -- r2 )  10 S>F FSWAP F** ;
: FSINCOS  ( F: r1 -- r2 r3 )  FDUP FSIN FSWAP FCOS ;
CREATE (F~BUF)  16 ALLOT
: F~  ( -- flag ) ( F: r1 r2 r3 -- )
  FDUP F0= IF FDROP (F~BUF) 8 + F! (F~BUF) F!  (F~BUF) 8 (F~BUF) 8 + 8 COMPARE 0= EXIT THEN
  FDUP F0< IF
    FABS FROT FROT  FOVER FOVER F- FABS          ( F: |r3| r1 r2 |r1-r2| )
    FROT FABS FROT FABS F+  FROT F* F< EXIT
  THEN
  FROT FROT F- FABS FSWAP F< ;

\ text to a float: >FLOAT's syntax (12.6.1.0558), or the text
\ interpreter's (12.3.7: digits first, an E always, no D, no bare sign);
\ checked here, then rewritten for strtod
VARIABLE (FT-BUF)  VARIABLE (FT-N)  VARIABLE (FT-P)  VARIABLE (FT-LEFT)
: (FT+)  ( c -- )  (FT-BUF) @ (FT-N) @ + C!  1 (FT-N) +! ;
: (FT-C)  ( -- c | -1 )  (FT-LEFT) @ IF (FT-P) @ C@ ELSE -1 THEN ;
: (FT-NEXT)  ( -- )  1 (FT-P) +!  -1 (FT-LEFT) +! ;
: (FT-DIGITS)  ( -- n )   \ copy the digits here, and count them
  0 BEGIN (FT-C) 48 58 WITHIN WHILE (FT-C) (FT+) (FT-NEXT) 1+ REPEAT ;
: (FT-SIGN)  ( -- )  (FT-C) DUP 43 = SWAP 45 = OR IF (FT-C) (FT+) (FT-NEXT) THEN ;
: (FT-PARSE)  ( interp? -- flag )   \ the string in (FT-P) (FT-LEFT) to (FT-BUF)
  >R  (FT-SIGN)  (FT-DIGITS)  R@ OVER 0= AND IF R> 2DROP FALSE EXIT THEN
  (FT-C) 46 = IF 46 (FT+) (FT-NEXT) (FT-DIGITS) + THEN
  0= IF R> DROP FALSE EXIT THEN                      \ no digits at all
  (FT-C) DUP 69 = OVER 101 = OR R@ 0= IF OVER 68 = OR OVER 100 = OR THEN NIP IF
    101 (FT+) (FT-NEXT) (FT-SIGN)
  ELSE
    (FT-C) -1 = IF R> 0= EXIT THEN                   \ the interpreter wants an E
    R@ IF R> DROP FALSE EXIT THEN
    (FT-C) DUP 43 = SWAP 45 = OR 0= IF R> DROP FALSE EXIT THEN
    101 (FT+) (FT-SIGN)
  THEN R> DROP
  (FT-DIGITS) 0= IF 48 (FT+) THEN
  (FT-LEFT) @ 0= ;
: (FT-BLANK?)  ( c-addr u -- flag )
  0 ?DO DUP I + C@ BL <> IF DROP FALSE UNLOOP EXIT THEN LOOP DROP TRUE ;
CREATE (FT-AREA) 260 ALLOT   \ the rewritten text: no heap, so the text interpreter needs none
: (>FLOAT)  ( c-addr u interp? -- flag ) ( F: -- r | )
  >R  2DUP (FT-BLANK?) R@ 0= AND IF 2DROP R> DROP 0 S>F TRUE EXIT THEN
  DUP 255 > IF 2DROP R> DROP FALSE EXIT THEN      \ longer than any float needs
  (FT-AREA) (FT-BUF) !  0 (FT-N) !  (FT-LEFT) ! (FT-P) !
  R> (FT-PARSE) IF 0 (FT+)  (FT-BUF) @ (STRTOD) DROP TRUE ELSE FALSE THEN ;
: >FLOAT  ( c-addr u -- flag ) ( F: -- r | )  FALSE (>FLOAT) ;
: (FNUMBER)  ( c-addr -- d 2 | n 1 | -1 | 0 )   \ -1: the float is pushed or compiled
  DUP >R (DNUMBER) ?DUP IF R> DROP EXIT THEN
  BASE @ 10 <> IF R> DROP 0 EXIT THEN
  R> COUNT TRUE (>FLOAT) 0= IF 0 EXIT THEN
  STATE @ IF POSTPONE FLITERAL THEN -1 ;
' (FNUMBER) NUMBER-HOOK !

\ a float to text: REPRESENT from dtoa, mode 2 (the u digits correctly
\ rounded); F. FS. FE. take PRECISION digits from it
: REPRESENT  ( c-addr u -- n flag1 flag2 ) ( F: r -- )
  {: c-addr u | s len decpt sign :}
  c-addr u 48 FILL
  u 1 MAX (FDTOA) TO sign TO decpt TO len TO s
  s C@ 48 = IF 0 TO sign THEN                  \ -0 is not negative (0 < 0 is false)
  s c-addr len u MIN MOVE  s (FREEDTOA)        \ the digits; the 0s after them stay
  decpt 9999 = IF                              \ infinity or NaN: inf or nan, then blanks
    c-addr C@ 73 =  c-addr u BL FILL  IF S" inf" ELSE S" nan" THEN c-addr SWAP u MIN MOVE
    0 sign FALSE EXIT THEN
  decpt sign TRUE ;
VARIABLE (PRECISION)  15 (PRECISION) !
: PRECISION  ( -- u )  (PRECISION) @ ;
: SET-PRECISION  ( u -- )  1 MAX 64 MIN (PRECISION) ! ;
CREATE (FDIG) 64 ALLOT
: (FREP)  ( F: r -- ) ( -- n flag1 flag2 )  (FDIG) PRECISION REPRESENT ;
: (F.DIGITS)  ( from n -- )   \ PRECISION digits, then 0s
  OVER + SWAP ?DO I PRECISION < IF (FDIG) I + C@ ELSE 48 THEN EMIT LOOP ;
: (F.SPECIAL)  ( n sign -- )   \ infinity or NaN: what dtoa said, as C says it
  IF 45 EMIT THEN DROP (FDIG) C@ 105 = IF ." inf " ELSE ." nan " THEN ;
: F.  ( F: r -- )
  (FREP) 0= IF (F.SPECIAL) EXIT THEN
  IF 45 EMIT THEN                                  ( n )
  PRECISION BEGIN DUP WHILE DUP 1- (FDIG) + C@ 48 = WHILE 1- REPEAT THEN  ( n k )
  OVER 0> 0= IF 48 EMIT 46 EMIT  SWAP NEGATE 0 ?DO 48 EMIT LOOP  0 SWAP (F.DIGITS) SPACE EXIT THEN
  2DUP < 0= IF DROP 0 SWAP (F.DIGITS) 46 EMIT SPACE EXIT THEN
  OVER 0 SWAP (F.DIGITS) 46 EMIT  OVER - SWAP SWAP (F.DIGITS) SPACE ;
: (.EXP)  ( n -- )  69 EMIT  BASE @ >R DECIMAL 0 .R R> BASE ! ;
: FS.  ( F: r -- )
  (FREP) 0= IF (F.SPECIAL) EXIT THEN
  IF 45 EMIT THEN
  0 1 (F.DIGITS) 46 EMIT  1 PRECISION 1- (F.DIGITS)  1- (.EXP) SPACE ;
: FE.  ( F: r -- )
  (FREP) 0= IF (F.SPECIAL) EXIT THEN
  IF 45 EMIT THEN
  1- DUP DUP 3 MOD DUP 0< IF 3 + THEN -           ( e e3 )  \ e3: a multiple of 3, not above e
  TUCK - 1+                                        ( e3 before )
  0 OVER (F.DIGITS) 46 EMIT  DUP PRECISION MAX OVER - (F.DIGITS)  (.EXP) SPACE ;

:NONAME  ( c-addr u -- false | i*x true )
  2DUP S" FLOATING-STACK" COMPARE 0= IF 2DROP (FSTACK-CELLS) TRUE EXIT THEN
  2DUP S" MAX-FLOAT" COMPARE 0= IF 2DROP $FFFFFFFF (F~BUF) ! $7FEFFFFF (F~BUF) CELL+ !
    (F~BUF) F@ TRUE EXIT THEN
  [ ACTION-OF (ENVIRONMENT?) COMPILE, ] ; IS (ENVIRONMENT?)
\ CATCH puts the float stack back as it was when it gives a THROW's code
: CATCH  ( i*x xt -- j*x 0 | i*x n )
  (FSP) @ >R CATCH DUP IF R> (FSP) ! ELSE R> DROP THEN ;

\ --- The Extended-Character word set (18.6): xchars are Unicode code
\ points, kept in memory as UTF-8.  The I/O words move bytes (pchars), as
\ 18.3.5 says; EKEY gives a whole xchar.  XC-WIDTH takes its widths from a
\ table made from the Unicode data (forth/tools/gen-xwidth.py).
: XC-SIZE  ( xchar -- u )
  DUP $80 U< IF DROP 1 EXIT THEN  DUP $800 U< IF DROP 2 EXIT THEN
  $10000 U< IF 3 ELSE 4 THEN ;
: (XLEAD-SIZE)  ( c -- u )   \ from the first byte; a stray byte is 1
  DUP $C0 U< IF DROP 1 EXIT THEN  DUP $E0 U< IF DROP 2 EXIT THEN
  DUP $F0 U< IF DROP 3 EXIT THEN  $F8 U< IF 4 ELSE 1 THEN ;
: XC!+  ( xchar xc-addr1 -- xc-addr2 )
  {: x a | n :}
  x $80 U< IF x a C! a 1+ EXIT THEN
  x XC-SIZE TO n
  n 1- 0 DO x $3F AND $80 OR  a n 1- I - + C!  x 6 RSHIFT TO x LOOP
  x  n CASE 2 OF $C0 ENDOF 3 OF $E0 ENDOF $F0 SWAP ENDCASE OR  a C!
  a n + ;
: XC!+?  ( xchar xc-addr1 u1 -- xc-addr2 u2 flag )
  2 PICK XC-SIZE OVER > IF ROT DROP FALSE EXIT THEN
  >R OVER XC-SIZE >R XC!+ R> R> SWAP - TRUE ;
: XC,  ( xchar -- )  HERE XC!+ HERE - ALLOT ;
: XC@+  ( xc-addr1 -- xc-addr2 xchar )
  COUNT DUP $C0 U< IF EXIT THEN
  DUP (XLEAD-SIZE) DUP 1 = IF DROP EXIT THEN    ( a c n )
  SWAP OVER CASE 2 OF $1F ENDOF 3 OF $0F ENDOF $07 SWAP ENDCASE AND
  SWAP 1 ?DO 6 LSHIFT SWAP COUNT $3F AND ROT OR LOOP ;
: X-SIZE  ( xc-addr u1 -- u2 )  0= IF DROP 0 EXIT THEN C@ (XLEAD-SIZE) ;
: XCHAR+  ( xc-addr1 -- xc-addr2 )  XC@+ DROP ;
: XCHAR-  ( xc-addr1 -- xc-addr2 )  BEGIN 1- DUP C@ $C0 AND $80 <> UNTIL ;
: +X/STRING  ( xc-addr1 u1 -- xc-addr2 u2 )  2DUP X-SIZE OVER MIN /STRING ;
: X\STRING-  ( xc-addr u1 -- xc-addr u2 )
  DUP 0= IF EXIT THEN  OVER + XCHAR- OVER - 0 MAX ;
: -TRAILING-GARBAGE  ( xc-addr u1 -- xc-addr u2 )
  DUP 0= IF EXIT THEN
  2DUP + 1-                                       ( a u p )  \ p back to the last xchar's start
  BEGIN 2 PICK OVER U< OVER C@ $C0 AND $80 = AND WHILE 1- REPEAT
  DUP C@ $C0 AND $80 = IF DROP DROP 0 EXIT THEN  \ no first byte at all
  DUP C@ (XLEAD-SIZE) OVER +  2 PICK 4 PICK + U> IF NIP OVER - ELSE DROP THEN ;
CREATE (XBUF) 4 ALLOT
: XEMIT  ( xchar -- )  (XBUF) XC!+ (XBUF) TUCK - TYPE ;
: (XKEY-REST)  ( c -- xchar )   \ the first byte read: the rest of the xchar
  DUP (XLEAD-SIZE) DUP 1 = IF DROP EXIT THEN
  (XBUF) ROT OVER C!  OVER 1 ?DO KEY OVER I + C! LOOP  NIP (XBUF) XC@+ NIP ;
: XKEY  ( -- xchar )  KEY (XKEY-REST) ;
: XKEY?  ( -- flag )  KEY? ;
: EKEY  ( -- x )  EKEY DUP $40000000 U< IF (XKEY-REST) THEN ;
: EKEY>CHAR  ( x -- x false | char true )  DUP $80 U< ;
: EKEY>XCHAR  ( x -- xchar true | x false )  DUP $40000000 U< ;
: CHAR  ( "name" -- xchar )  PARSE-NAME DROP XC@+ NIP ;
: [CHAR]  ( "name" -- )  CHAR POSTPONE LITERAL ; IMMEDIATE COMPILE-ONLY
: PARSE  ( xchar "ccc<xchar>" -- c-addr u )   \ a delimiter of more than one byte
  DUP $80 U< IF PARSE EXIT THEN
  {: x | n start left :}
  x (XBUF) XC!+ (XBUF) - TO n
  SOURCE >IN @ /STRING TO left TO start
  start left BEGIN DUP n < 0= WHILE                ( p u )
    OVER n (XBUF) n COMPARE 0= IF
      DROP start - DUP n + >IN +!  start SWAP EXIT
    THEN 1 /STRING
  REPEAT 2DROP
  left >IN +!  start left ;
: XHOLD  ( xchar -- )   \ HOLD puts each byte in front: the last first
  (XBUF) XC!+ BEGIN DUP (XBUF) U> WHILE 1- DUP C@ HOLD REPEAT DROP ;
VARIABLE (XW-N)
: (XW,)  ( x1 ... xn -- )   \ the whole stack into data space, x1 first
  DEPTH (XW-N) !  (XW-N) @ 0 ?DO (XW-N) @ I - 1- PICK , LOOP  (XW-N) @ 0 ?DO DROP LOOP ;
\ BEGIN xchar widths: forth/tools/gen-xwidth.py wrote this, from Unicode 16.0.0
\ (UnicodeData.txt, EastAsianWidth.txt); start end width
CREATE (XWIDTHS)
$AD $AD 0 $300 $36F 0 $483 $489 0 $591 $5BD 0 $5BF $5BF 0 $5C1 $5C2 0 (XW,)
$5C4 $5C5 0 $5C7 $5C7 0 $600 $605 0 $610 $61A 0 $61C $61C 0 $64B $65F 0 (XW,)
$670 $670 0 $6D6 $6DD 0 $6DF $6E4 0 $6E7 $6E8 0 $6EA $6ED 0 $70F $70F 0 (XW,)
$711 $711 0 $730 $74A 0 $7A6 $7B0 0 $7EB $7F3 0 $7FD $7FD 0 $816 $819 0 (XW,)
$81B $823 0 $825 $827 0 $829 $82D 0 $859 $85B 0 $890 $891 0 $897 $89F 0 (XW,)
$8CA $902 0 $93A $93A 0 $93C $93C 0 $941 $948 0 $94D $94D 0 $951 $957 0 (XW,)
$962 $963 0 $981 $981 0 $9BC $9BC 0 $9C1 $9C4 0 $9CD $9CD 0 $9E2 $9E3 0 (XW,)
$9FE $9FE 0 $A01 $A02 0 $A3C $A3C 0 $A41 $A42 0 $A47 $A48 0 $A4B $A4D 0 (XW,)
$A51 $A51 0 $A70 $A71 0 $A75 $A75 0 $A81 $A82 0 $ABC $ABC 0 $AC1 $AC5 0 (XW,)
$AC7 $AC8 0 $ACD $ACD 0 $AE2 $AE3 0 $AFA $AFF 0 $B01 $B01 0 $B3C $B3C 0 (XW,)
$B3F $B3F 0 $B41 $B44 0 $B4D $B4D 0 $B55 $B56 0 $B62 $B63 0 $B82 $B82 0 (XW,)
$BC0 $BC0 0 $BCD $BCD 0 $C00 $C00 0 $C04 $C04 0 $C3C $C3C 0 $C3E $C40 0 (XW,)
$C46 $C48 0 $C4A $C4D 0 $C55 $C56 0 $C62 $C63 0 $C81 $C81 0 $CBC $CBC 0 (XW,)
$CBF $CBF 0 $CC6 $CC6 0 $CCC $CCD 0 $CE2 $CE3 0 $D00 $D01 0 $D3B $D3C 0 (XW,)
$D41 $D44 0 $D4D $D4D 0 $D62 $D63 0 $D81 $D81 0 $DCA $DCA 0 $DD2 $DD4 0 (XW,)
$DD6 $DD6 0 $E31 $E31 0 $E34 $E3A 0 $E47 $E4E 0 $EB1 $EB1 0 $EB4 $EBC 0 (XW,)
$EC8 $ECE 0 $F18 $F19 0 $F35 $F35 0 $F37 $F37 0 $F39 $F39 0 $F71 $F7E 0 (XW,)
$F80 $F84 0 $F86 $F87 0 $F8D $F97 0 $F99 $FBC 0 $FC6 $FC6 0 $102D $1030 0 (XW,)
$1032 $1037 0 $1039 $103A 0 $103D $103E 0 $1058 $1059 0 $105E $1060 0 $1071 $1074 0 (XW,)
$1082 $1082 0 $1085 $1086 0 $108D $108D 0 $109D $109D 0 $1100 $115F 2 $135D $135F 0 (XW,)
$1712 $1714 0 $1732 $1733 0 $1752 $1753 0 $1772 $1773 0 $17B4 $17B5 0 $17B7 $17BD 0 (XW,)
$17C6 $17C6 0 $17C9 $17D3 0 $17DD $17DD 0 $180B $180F 0 $1885 $1886 0 $18A9 $18A9 0 (XW,)
$1920 $1922 0 $1927 $1928 0 $1932 $1932 0 $1939 $193B 0 $1A17 $1A18 0 $1A1B $1A1B 0 (XW,)
$1A56 $1A56 0 $1A58 $1A5E 0 $1A60 $1A60 0 $1A62 $1A62 0 $1A65 $1A6C 0 $1A73 $1A7C 0 (XW,)
$1A7F $1A7F 0 $1AB0 $1ACE 0 $1B00 $1B03 0 $1B34 $1B34 0 $1B36 $1B3A 0 $1B3C $1B3C 0 (XW,)
$1B42 $1B42 0 $1B6B $1B73 0 $1B80 $1B81 0 $1BA2 $1BA5 0 $1BA8 $1BA9 0 $1BAB $1BAD 0 (XW,)
$1BE6 $1BE6 0 $1BE8 $1BE9 0 $1BED $1BED 0 $1BEF $1BF1 0 $1C2C $1C33 0 $1C36 $1C37 0 (XW,)
$1CD0 $1CD2 0 $1CD4 $1CE0 0 $1CE2 $1CE8 0 $1CED $1CED 0 $1CF4 $1CF4 0 $1CF8 $1CF9 0 (XW,)
$1DC0 $1DFF 0 $200B $200F 0 $202A $202E 0 $2060 $2064 0 $2066 $206F 0 $20D0 $20F0 0 (XW,)
$231A $231B 2 $2329 $232A 2 $23E9 $23EC 2 $23F0 $23F0 2 $23F3 $23F3 2 $25FD $25FE 2 (XW,)
$2614 $2615 2 $2630 $2637 2 $2648 $2653 2 $267F $267F 2 $268A $268F 2 $2693 $2693 2 (XW,)
$26A1 $26A1 2 $26AA $26AB 2 $26BD $26BE 2 $26C4 $26C5 2 $26CE $26CE 2 $26D4 $26D4 2 (XW,)
$26EA $26EA 2 $26F2 $26F3 2 $26F5 $26F5 2 $26FA $26FA 2 $26FD $26FD 2 $2705 $2705 2 (XW,)
$270A $270B 2 $2728 $2728 2 $274C $274C 2 $274E $274E 2 $2753 $2755 2 $2757 $2757 2 (XW,)
$2795 $2797 2 $27B0 $27B0 2 $27BF $27BF 2 $2B1B $2B1C 2 $2B50 $2B50 2 $2B55 $2B55 2 (XW,)
$2CEF $2CF1 0 $2D7F $2D7F 0 $2DE0 $2DFF 0 $2E80 $2E99 2 $2E9B $2EF3 2 $2F00 $2FD5 2 (XW,)
$2FF0 $3029 2 $302A $302D 0 $302E $303E 2 $3041 $3096 2 $3099 $309A 0 $309B $30FF 2 (XW,)
$3105 $312F 2 $3131 $318E 2 $3190 $31E5 2 $31EF $321E 2 $3220 $3247 2 $3250 $A48C 2 (XW,)
$A490 $A4C6 2 $A66F $A672 0 $A674 $A67D 0 $A69E $A69F 0 $A6F0 $A6F1 0 $A802 $A802 0 (XW,)
$A806 $A806 0 $A80B $A80B 0 $A825 $A826 0 $A82C $A82C 0 $A8C4 $A8C5 0 $A8E0 $A8F1 0 (XW,)
$A8FF $A8FF 0 $A926 $A92D 0 $A947 $A951 0 $A960 $A97C 2 $A980 $A982 0 $A9B3 $A9B3 0 (XW,)
$A9B6 $A9B9 0 $A9BC $A9BD 0 $A9E5 $A9E5 0 $AA29 $AA2E 0 $AA31 $AA32 0 $AA35 $AA36 0 (XW,)
$AA43 $AA43 0 $AA4C $AA4C 0 $AA7C $AA7C 0 $AAB0 $AAB0 0 $AAB2 $AAB4 0 $AAB7 $AAB8 0 (XW,)
$AABE $AABF 0 $AAC1 $AAC1 0 $AAEC $AAED 0 $AAF6 $AAF6 0 $ABE5 $ABE5 0 $ABE8 $ABE8 0 (XW,)
$ABED $ABED 0 $AC00 $D7A3 2 $F900 $FAFF 2 $FB1E $FB1E 0 $FE00 $FE0F 0 $FE10 $FE19 2 (XW,)
$FE20 $FE2F 0 $FE30 $FE52 2 $FE54 $FE66 2 $FE68 $FE6B 2 $FEFF $FEFF 0 $FF01 $FF60 2 (XW,)
$FFE0 $FFE6 2 $FFF9 $FFFB 0 $101FD $101FD 0 $102E0 $102E0 0 $10376 $1037A 0 $10A01 $10A03 0 (XW,)
$10A05 $10A06 0 $10A0C $10A0F 0 $10A38 $10A3A 0 $10A3F $10A3F 0 $10AE5 $10AE6 0 $10D24 $10D27 0 (XW,)
$10D69 $10D6D 0 $10EAB $10EAC 0 $10EFC $10EFF 0 $10F46 $10F50 0 $10F82 $10F85 0 $11001 $11001 0 (XW,)
$11038 $11046 0 $11070 $11070 0 $11073 $11074 0 $1107F $11081 0 $110B3 $110B6 0 $110B9 $110BA 0 (XW,)
$110BD $110BD 0 $110C2 $110C2 0 $110CD $110CD 0 $11100 $11102 0 $11127 $1112B 0 $1112D $11134 0 (XW,)
$11173 $11173 0 $11180 $11181 0 $111B6 $111BE 0 $111C9 $111CC 0 $111CF $111CF 0 $1122F $11231 0 (XW,)
$11234 $11234 0 $11236 $11237 0 $1123E $1123E 0 $11241 $11241 0 $112DF $112DF 0 $112E3 $112EA 0 (XW,)
$11300 $11301 0 $1133B $1133C 0 $11340 $11340 0 $11366 $1136C 0 $11370 $11374 0 $113BB $113C0 0 (XW,)
$113CE $113CE 0 $113D0 $113D0 0 $113D2 $113D2 0 $113E1 $113E2 0 $11438 $1143F 0 $11442 $11444 0 (XW,)
$11446 $11446 0 $1145E $1145E 0 $114B3 $114B8 0 $114BA $114BA 0 $114BF $114C0 0 $114C2 $114C3 0 (XW,)
$115B2 $115B5 0 $115BC $115BD 0 $115BF $115C0 0 $115DC $115DD 0 $11633 $1163A 0 $1163D $1163D 0 (XW,)
$1163F $11640 0 $116AB $116AB 0 $116AD $116AD 0 $116B0 $116B5 0 $116B7 $116B7 0 $1171D $1171D 0 (XW,)
$1171F $1171F 0 $11722 $11725 0 $11727 $1172B 0 $1182F $11837 0 $11839 $1183A 0 $1193B $1193C 0 (XW,)
$1193E $1193E 0 $11943 $11943 0 $119D4 $119D7 0 $119DA $119DB 0 $119E0 $119E0 0 $11A01 $11A0A 0 (XW,)
$11A33 $11A38 0 $11A3B $11A3E 0 $11A47 $11A47 0 $11A51 $11A56 0 $11A59 $11A5B 0 $11A8A $11A96 0 (XW,)
$11A98 $11A99 0 $11C30 $11C36 0 $11C38 $11C3D 0 $11C3F $11C3F 0 $11C92 $11CA7 0 $11CAA $11CB0 0 (XW,)
$11CB2 $11CB3 0 $11CB5 $11CB6 0 $11D31 $11D36 0 $11D3A $11D3A 0 $11D3C $11D3D 0 $11D3F $11D45 0 (XW,)
$11D47 $11D47 0 $11D90 $11D91 0 $11D95 $11D95 0 $11D97 $11D97 0 $11EF3 $11EF4 0 $11F00 $11F01 0 (XW,)
$11F36 $11F3A 0 $11F40 $11F40 0 $11F42 $11F42 0 $11F5A $11F5A 0 $13430 $13440 0 $13447 $13455 0 (XW,)
$1611E $16129 0 $1612D $1612F 0 $16AF0 $16AF4 0 $16B30 $16B36 0 $16F4F $16F4F 0 $16F8F $16F92 0 (XW,)
$16FE0 $16FE3 2 $16FE4 $16FE4 0 $16FF0 $16FF1 2 $17000 $187F7 2 $18800 $18CD5 2 $18CFF $18D08 2 (XW,)
$1AFF0 $1AFF3 2 $1AFF5 $1AFFB 2 $1AFFD $1AFFE 2 $1B000 $1B122 2 $1B132 $1B132 2 $1B150 $1B152 2 (XW,)
$1B155 $1B155 2 $1B164 $1B167 2 $1B170 $1B2FB 2 $1BC9D $1BC9E 0 $1BCA0 $1BCA3 0 $1CF00 $1CF2D 0 (XW,)
$1CF30 $1CF46 0 $1D167 $1D169 0 $1D173 $1D182 0 $1D185 $1D18B 0 $1D1AA $1D1AD 0 $1D242 $1D244 0 (XW,)
$1D300 $1D356 2 $1D360 $1D376 2 $1DA00 $1DA36 0 $1DA3B $1DA6C 0 $1DA75 $1DA75 0 $1DA84 $1DA84 0 (XW,)
$1DA9B $1DA9F 0 $1DAA1 $1DAAF 0 $1E000 $1E006 0 $1E008 $1E018 0 $1E01B $1E021 0 $1E023 $1E024 0 (XW,)
$1E026 $1E02A 0 $1E08F $1E08F 0 $1E130 $1E136 0 $1E2AE $1E2AE 0 $1E2EC $1E2EF 0 $1E4EC $1E4EF 0 (XW,)
$1E5EE $1E5EF 0 $1E8D0 $1E8D6 0 $1E944 $1E94A 0 $1F004 $1F004 2 $1F0CF $1F0CF 2 $1F18E $1F18E 2 (XW,)
$1F191 $1F19A 2 $1F200 $1F202 2 $1F210 $1F23B 2 $1F240 $1F248 2 $1F250 $1F251 2 $1F260 $1F265 2 (XW,)
$1F300 $1F320 2 $1F32D $1F335 2 $1F337 $1F37C 2 $1F37E $1F393 2 $1F3A0 $1F3CA 2 $1F3CF $1F3D3 2 (XW,)
$1F3E0 $1F3F0 2 $1F3F4 $1F3F4 2 $1F3F8 $1F43E 2 $1F440 $1F440 2 $1F442 $1F4FC 2 $1F4FF $1F53D 2 (XW,)
$1F54B $1F54E 2 $1F550 $1F567 2 $1F57A $1F57A 2 $1F595 $1F596 2 $1F5A4 $1F5A4 2 $1F5FB $1F64F 2 (XW,)
$1F680 $1F6C5 2 $1F6CC $1F6CC 2 $1F6D0 $1F6D2 2 $1F6D5 $1F6D7 2 $1F6DC $1F6DF 2 $1F6EB $1F6EC 2 (XW,)
$1F6F4 $1F6FC 2 $1F7E0 $1F7EB 2 $1F7F0 $1F7F0 2 $1F90C $1F93A 2 $1F93C $1F945 2 $1F947 $1F9FF 2 (XW,)
$1FA70 $1FA7C 2 $1FA80 $1FA89 2 $1FA8F $1FAC6 2 $1FACE $1FADC 2 $1FADF $1FAE9 2 $1FAF0 $1FAF8 2 (XW,)
$20000 $2FFFD 2 $30000 $3FFFD 2 $E0001 $E0001 0 $E0020 $E007F 0 $E0100 $E01EF 0 (XW,)
HERE (XWIDTHS) - 3 CELLS / CONSTANT #XWIDTHS
\ END xchar widths
: XC-WIDTH  ( xchar -- n )   \ a binary search of the ranges
  0 #XWIDTHS                                      ( x lo hi )
  BEGIN 2DUP < WHILE
    2DUP + 2/ DUP 3 * CELLS (XWIDTHS) +           ( x lo hi mid entry )
    4 PICK OVER @ U< IF DROP NIP ELSE
    4 PICK OVER CELL+ @ U> IF DROP ROT DROP 1+ SWAP ELSE
      NIP NIP NIP NIP 2 CELLS + @ EXIT THEN THEN
  REPEAT 2DROP DROP 1 ;
: X-WIDTH  ( xc-addr u -- n )
  0 >R BEGIN DUP WHILE OVER XC@+ NIP XC-WIDTH R> + >R +X/STRING REPEAT 2DROP R> ;
:NONAME  ( c-addr u -- false | i*x true )
  2DUP S" XCHAR-ENCODING" COMPARE 0= IF 2DROP S" UTF-8" TRUE EXIT THEN
  2DUP S" MAX-XCHAR" COMPARE 0= IF 2DROP $10FFFF TRUE EXIT THEN
  2DUP S" XCHAR-MAXMEM" COMPARE 0= IF 2DROP 4 TRUE EXIT THEN
  [ ACTION-OF (ENVIRONMENT?) COMPILE, ] ; IS (ENVIRONMENT?)
\ 'x' in the text interpreter is the value of one xchar (18.3.4)
: (XNUMBER)  ( c-addr -- d 2 | n 1 | -1 | 0 )
  {: c | t x :}
  c C@ 3 7 WITHIN IF                               \ ' then 1 to 4 bytes then '
    (TOKEN) TO t
    t C@ 39 =  t c C@ + 1- C@ 39 = AND IF
      t 1+ XC@+ TO x  t c C@ + 1- = IF
        x STATE @ IF POSTPONE LITERAL -1 ELSE 1 THEN EXIT
      THEN
    THEN
  THEN c (FNUMBER) ;
' (XNUMBER) NUMBER-HOOK !

\ --- CODE, ;CODE, ASSEMBLER (15.6.2.0930, 0470, 0740) and EDITOR (1300).
\ A postfix SLOW-32 assembler: operands in the order assembly text gives
\ them, then the mnemonic with a comma -- `R1 DSP 0 LDW,` is
\ `ldw r1, r28, 0`, and a store names its base first, `DSP R1 0 STW,`
\ for `stw r28, r1, 0`.  A branch takes the address it goes to; IF,
\ THEN, ELSE, BEGIN, UNTIL, AGAIN, WHILE, REPEAT, take a condition (EQ NE
\ LT GE LTU GEU) over two registers.  NEXT, ends a code word.  The kernel
\ runs the instructions with an interpreter (SLOW-32 runs code only from
\ its code region, docs/SPEC.md 6.3); forthc assembles the same words into
\ its program.  (ASM,) and (ASM-HERE) say where the instructions go.
WORDLIST CONSTANT (ASSEMBLER-WID)
WORDLIST CONSTANT (EDITOR-WID)
: (FIRST-WID!)  ( wid -- )  >R GET-ORDER DUP 0= IF 1+ ELSE NIP THEN R> SWAP SET-ORDER ;
: ASSEMBLER  ( -- )  (ASSEMBLER-WID) (FIRST-WID!) ;
: EDITOR  ( -- )  (EDITOR-WID) (FIRST-WID!) ;

\ ORDER: the search order, first searched first, then where definitions
\ go; the system's word lists by name, a program's own by its wid
: (.WID)  ( wid -- )
  CASE FORTH-WORDLIST OF ." FORTH" ENDOF  (ASSEMBLER-WID) OF ." ASSEMBLER" ENDOF
       (EDITOR-WID) OF ." EDITOR" ENDOF  DUP 0 U.R ENDCASE ;
: ORDER  ( -- )
  ." Search:" GET-ORDER 0 ?DO SPACE (.WID) LOOP
  ."   Definitions: " GET-CURRENT (.WID) CR ;
DEFER (ASM,)  ' , IS (ASM,)
DEFER (ASM-HERE)  ' HERE IS (ASM-HERE)
GET-CURRENT  (ASSEMBLER-WID) SET-CURRENT  ALSO ASSEMBLER
 0 CONSTANT R0   1 CONSTANT R1   2 CONSTANT R2   3 CONSTANT R3
 4 CONSTANT R4   5 CONSTANT R5   6 CONSTANT R6   7 CONSTANT R7
 8 CONSTANT R8   9 CONSTANT R9  10 CONSTANT R10 11 CONSTANT R11
12 CONSTANT R12 13 CONSTANT R13 14 CONSTANT R14 15 CONSTANT R15
16 CONSTANT R16 17 CONSTANT R17 18 CONSTANT R18 19 CONSTANT R19
20 CONSTANT R20 21 CONSTANT R21 22 CONSTANT R22 23 CONSTANT R23
24 CONSTANT R24 25 CONSTANT R25 26 CONSTANT R26 27 CONSTANT R27
28 CONSTANT R28 29 CONSTANT R29 30 CONSTANT R30 31 CONSTANT R31
25 CONSTANT W  26 CONSTANT IP  27 CONSTANT RSP  28 CONSTANT DSP  31 CONSTANT LR
: (REG)  ( r -- r )  DUP 32 U< 0= IF -24 THROW THEN ;
: (RANGE)  ( n lo hi -- n )  2 PICK -ROT WITHIN 0= IF -24 THROW THEN ;
: (R,)  ( rd rs1 rs2 op -- )
  >R (REG) 20 LSHIFT SWAP (REG) 15 LSHIFT OR SWAP (REG) 7 LSHIFT OR R> OR (ASM,) ;
: (I,)  ( rd rs1 imm op -- )
  >R 4095 AND 20 LSHIFT SWAP (REG) 15 LSHIFT OR SWAP (REG) 7 LSHIFT OR R> OR (ASM,) ;
: (R-OP)  ( op "name" -- )  CREATE , DOES> @ (R,) ;
: (I-OP)  ( op "name" -- )  CREATE , DOES> @ >R -2048 2048 (RANGE) R> (I,) ;
: (IU-OP)  ( op "name" -- )  CREATE , DOES> @ >R 0 4096 (RANGE) R> (I,) ;
: (SH-OP)  ( op "name" -- )  CREATE , DOES> @ >R 0 32 (RANGE) R> (I,) ;
: (S-OP)  ( op "name" -- )   \ base src imm
  CREATE , DOES> @ >R -2048 2048 (RANGE)
  DUP 5 RSHIFT 127 AND 25 LSHIFT SWAP 31 AND 7 LSHIFT OR
  SWAP (REG) 20 LSHIFT OR SWAP (REG) 15 LSHIFT OR R> OR (ASM,) ;
: (B-IMM)  ( off -- bits )
  -4096 4096 (RANGE) DUP 1 AND IF -24 THROW THEN
  DUP 12 RSHIFT 1 AND 31 LSHIFT  OVER 5 RSHIFT 63 AND 25 LSHIFT OR
  OVER 1 RSHIFT 15 AND 8 LSHIFT OR  SWAP 11 RSHIFT 1 AND 7 LSHIFT OR ;
: (J-IMM)  ( off -- bits )
  -1048576 1048576 (RANGE) DUP 1 AND IF -24 THROW THEN
  DUP 20 RSHIFT 1 AND 31 LSHIFT  OVER 1 RSHIFT 1023 AND 21 LSHIFT OR
  OVER 11 RSHIFT 1 AND 20 LSHIFT OR  SWAP 12 RSHIFT 255 AND 12 LSHIFT OR ;
: (B,)  ( rs1 rs2 target op -- )   \ relative to the next instruction
  >R (ASM-HERE) CELL+ - (B-IMM) R> OR
  SWAP (REG) 20 LSHIFT OR SWAP (REG) 15 LSHIFT OR (ASM,) ;
: (B-OP)  ( op "name" -- )  CREATE , DOES> @ (B,) ;
$00 (R-OP) ADD,   $01 (R-OP) SUB,   $02 (R-OP) XOR,   $03 (R-OP) OR,
$04 (R-OP) AND,   $05 (R-OP) SLL,   $06 (R-OP) SRL,   $07 (R-OP) SRA,
$08 (R-OP) SLT,   $09 (R-OP) SLTU,  $0A (R-OP) MUL,   $0B (R-OP) MULH,
$1F (R-OP) MULHU, $0C (R-OP) DIV,   $0D (R-OP) REM,   $0E (R-OP) SEQ,
$0F (R-OP) SNE,   $18 (R-OP) SGT,   $19 (R-OP) SGTU,  $1A (R-OP) SLE,
$1B (R-OP) SLEU,  $1C (R-OP) SGE,   $1D (R-OP) SGEU,
$10 (I-OP) ADDI,  $11 (IU-OP) ORI,  $12 (IU-OP) ANDI, $1E (IU-OP) XORI,
$13 (SH-OP) SLLI, $14 (SH-OP) SRLI, $15 (SH-OP) SRAI,
$16 (I-OP) SLTI,  $17 (IU-OP) SLTIU,
$30 (I-OP) LDB,   $31 (I-OP) LDH,   $32 (I-OP) LDW,   $33 (I-OP) LDBU,
$34 (I-OP) LDHU,  $38 (S-OP) STB,   $39 (S-OP) STH,   $3A (S-OP) STW,
$48 (B-OP) BEQ,   $49 (B-OP) BNE,   $4A (B-OP) BLT,   $4B (B-OP) BGE,
$4C (B-OP) BLTU,  $4D (B-OP) BGEU,
$53 (R-OP) FADD.S,    $54 (R-OP) FSUB.S,    $55 (R-OP) FMUL.S,
$56 (R-OP) FDIV.S,    $57 (R-OP) FSQRT.S,   $58 (R-OP) FEQ.S,
$59 (R-OP) FLT.S,     $5A (R-OP) FLE.S,     $5B (R-OP) FCVT.W.S,
$5C (R-OP) FCVT.WU.S, $5D (R-OP) FCVT.S.W,  $5E (R-OP) FCVT.S.WU,
$5F (R-OP) FNEG.S,    $60 (R-OP) FABS.S,    $61 (R-OP) FADD.D,
$62 (R-OP) FSUB.D,    $63 (R-OP) FMUL.D,    $64 (R-OP) FDIV.D,
$65 (R-OP) FSQRT.D,   $66 (R-OP) FEQ.D,     $67 (R-OP) FLT.D,
$68 (R-OP) FLE.D,     $69 (R-OP) FCVT.W.D,  $6A (R-OP) FCVT.WU.D,
$6B (R-OP) FCVT.D.W,  $6C (R-OP) FCVT.D.WU, $6D (R-OP) FCVT.D.S,
$6E (R-OP) FCVT.S.D,  $6F (R-OP) FNEG.D,    $70 (R-OP) FABS.D,
$71 (R-OP) FCVT.L.S,  $72 (R-OP) FCVT.LU.S, $73 (R-OP) FCVT.S.L,
$74 (R-OP) FCVT.S.LU, $75 (R-OP) FCVT.L.D,  $76 (R-OP) FCVT.LU.D,
$77 (R-OP) FCVT.D.L,  $78 (R-OP) FCVT.D.LU,
: LUI,  ( rd u -- )  0 $100000 (RANGE) 12 LSHIFT SWAP (REG) 7 LSHIFT OR $20 OR (ASM,) ;
: JAL,  ( rd target -- )
  (ASM-HERE) - (J-IMM) SWAP (REG) 7 LSHIFT OR $40 OR (ASM,) ;
: JALR,  ( rd rs1 imm -- )  -2048 2048 (RANGE) $41 (I,) ;
: NOP,  ( -- )  $50 (ASM,) ;
: YIELD,  ( -- )  $51 (ASM,) ;
: DEBUG,  ( rs1 -- )  0 SWAP 0 $52 (R,) ;
: ASSERT_EQ,  ( rs1 rs2 -- )  0 -ROT $3F (R,) ;
: HALT,  ( -- )  $7F (ASM,) ;
: NEXT,  ( -- )  R0 LR 0 JALR, ;
\ structured: a condition is a branch's opcode; IF, branches on the opposite
$48 CONSTANT EQ  $49 CONSTANT NE  $4A CONSTANT LT  $4B CONSTANT GE
$4C CONSTANT LTU  $4D CONSTANT GEU
: (B-PATCH)  ( orig -- )
  DUP @ $01FFF07F AND  (ASM-HERE) 2 PICK CELL+ - (B-IMM) OR SWAP ! ;
: (J-PATCH)  ( orig -- )
  DUP @ $FFF AND  (ASM-HERE) 2 PICK - (J-IMM) OR SWAP ! ;
: IF,  ( rs1 rs2 cond -- orig )
  1 XOR >R (ASM-HERE) CELL+ R> (B,) (ASM-HERE) 1 CELLS - ;
: THEN,  ( orig -- )   \ a branch, or ELSE,'s jump (a JAL: opcode $40)
  DUP @ 127 AND $40 = IF (J-PATCH) ELSE (B-PATCH) THEN ;
: ELSE,  ( orig -- orig2 )  (ASM-HERE) R0 OVER JAL, SWAP THEN, ;
: BEGIN,  ( -- dest )  (ASM-HERE) ;
: UNTIL,  ( dest rs1 rs2 cond -- )  1 XOR >R ROT R> (B,) ;
: AGAIN,  ( dest -- )  R0 SWAP JAL, ;
: WHILE,  ( dest rs1 rs2 cond -- orig dest )  IF, SWAP ;
: REPEAT,  ( orig dest -- )  AGAIN, THEN, ;
: END-CODE  ( -- )  PREVIOUS ;
PREVIOUS SET-CURRENT
: CODE  ( "name" -- )
  CREATE  HERE 2 CELLS -  (DOCODE) OVER !  HERE SWAP CELL+ !  ALSO ASSEMBLER ;
: ;CODE  ( -- )   \ ends the definition as ; does, but for its EXIT
  (LOCALS-DONE) POSTPONE (;CODE) POSTPONE ; -1 CELLS ALLOT  ALSO ASSEMBLER ;
  IMMEDIATE COMPILE-ONLY

\ --- SEE (15.6.1.2194): a definition, read back from its thread.  The
\ runtime words are taken from probe definitions, since some are
\ headerless; a branch shows the cell it goes to, counted from the start
\ of the thread, and an EXIT before the furthest forward branch is not
\ the end.  A primitive is code, and says so.
: (SEE-P1) 12345 ;   : (SEE-P2) S" x" ;   : (SEE-P3) C" x" ;   : (SEE-P4) 1E0 ;
: (SEE-P5) CREATE DOES> ;
' (SEE-P1) @ CONSTANT (SEE-DOCOL)
' (SEE-P1) CELL+ @ CONSTANT (SEE-LIT)
' (SEE-P1) 3 CELLS + @ CONSTANT (SEE-EXIT)
' (SEE-P2) CELL+ @ CONSTANT (SEE-SLIT)
' (SEE-P3) CELL+ @ CONSTANT (SEE-CLIT)
' (SEE-P4) CELL+ @ CONSTANT (SEE-FLIT)
' (SEE-P5) 2 CELLS + @ CONSTANT (SEE-DOES)
CREATE (SEE-C)  ' (SEE-C) @ CONSTANT (SEE-DOCREATE)
(SEE-P5) (SEE-D)  ' (SEE-D) @ CONSTANT (SEE-DODOES)
CREATE (SEE-BR) ' BRANCH , ' 0BRANCH , ' (LOOP) , ' (+LOOP) , ' (?DO) ,
VARIABLE (SEE-START)   VARIABLE (SEE-FAR)
: (SEE-BRANCH?)  ( xt -- flag )
  5 0 DO DUP (SEE-BR) I CELLS + @ = IF DROP TRUE UNLOOP EXIT THEN LOOP DROP FALSE ;
: (SEE-NAME)  ( xt -- )
  DUP XT>NT ?DUP IF NIP NAME>STRING TYPE ELSE ." [$" 8 (.HEX) ." ]" THEN ;
: (SEE-TEXT)  ( c-addr u -- )  [CHAR] " EMIT SPACE TYPE [CHAR] " EMIT ;
: (SEE-STEP)  ( a -- a' flag )   \ print the cell at a; flag: the end
  DUP @ >R CELL+
  R@ (SEE-EXIT) = IF R> DROP DUP (SEE-FAR) @ U> IF ." ;" TRUE EXIT THEN ." EXIT " FALSE EXIT THEN
  R@ (SEE-LIT) = IF R> DROP DUP @ . CELL+ FALSE EXIT THEN
  R@ (SEE-SLIT) = IF R> DROP ." S" DUP CELL+ OVER @ (SEE-TEXT) SPACE
     DUP @ ALIGNED + CELL+ FALSE EXIT THEN
  R@ (SEE-CLIT) = IF R> DROP ." C" DUP COUNT (SEE-TEXT) SPACE
     DUP C@ 1+ ALIGNED + FALSE EXIT THEN
  R@ (SEE-FLIT) = IF R> DROP DUP F@ FS. 2 CELLS + FALSE EXIT THEN
  R@ (SEE-DOES) = IF R> DROP ." DOES> " FALSE EXIT THEN
  R@ ['] (;CODE) = IF R> DROP ." ;CODE ( machine code )" TRUE EXIT THEN
  R@ (SEE-BRANCH?) IF R> (SEE-NAME)
     DUP @ OVER + CELL+  DUP (SEE-FAR) @ MAX (SEE-FAR) !
     (SEE-START) @ - 2 RSHIFT ."  >" 0 .R SPACE CELL+ FALSE EXIT THEN
  R> (SEE-NAME) SPACE FALSE ;
: (SEE-THREAD)  ( a -- )
  DUP (SEE-START) !  0 (SEE-FAR) !
  10000 0 DO (SEE-STEP) IF LEAVE THEN LOOP DROP ;
: SEE  ( "name" -- )
  BL WORD FIND 0= IF COUNT (THROW-NAME) PLACE -13 THROW THEN   \ reported as the interpreter's are
  DUP XT>NT >R  DUP @
  DUP (SEE-DOCOL) = IF DROP ." : " R@ NAME>STRING TYPE SPACE CELL+ (SEE-THREAD)
     R> 4 + C@ 128 AND IF ."  IMMEDIATE" THEN CR EXIT THEN
  DUP (SEE-DOCREATE) = IF 2DROP ." CREATE " R> NAME>STRING TYPE CR EXIT THEN
  DUP (SEE-DODOES) = IF DROP ." CREATE " R> NAME>STRING TYPE ."  ( a child of DOES> ) DOES> "
     CELL+ @ (SEE-THREAD) CR EXIT THEN  NIP
  (DOCODE) = IF ." CODE " R> NAME>STRING TYPE ."  ( machine code )" CR EXIT THEN
  R> NAME>STRING TYPE ."  is code" CR ;

\ --- What an uncaught THROW says (9.6.1.2275): QUIT-HOOK runs when QUIT,
\ ABORT or a THROW no CATCH took returns to the user input device.  The
\ interpreter has said "name ?" for -13 and "name is compile-only" for
\ -14; ABORT (-1) says nothing; ABORT" (-2) its text; any other code its
\ meaning in Table 9.1, or its number.  Then where, if it was in a file,
\ and every file being included is closed.
: THROW-TEXT  ( n -- c-addr u | 0 0 )
  CASE
    -1 OF S" ABORT" ENDOF                    -2 OF S\" ABORT\"" ENDOF
    -13 OF S" undefined word" ENDOF         -14 OF S" interpreting a compile-only word" ENDOF
    -3 OF S" stack overflow" ENDOF          -4 OF S" stack underflow" ENDOF
    -5 OF S" return stack overflow" ENDOF   -6 OF S" return stack underflow" ENDOF
    -7 OF S" do-loops nested too deeply" ENDOF
    -8 OF S" dictionary overflow" ENDOF     -9 OF S" invalid memory address" ENDOF
    -10 OF S" division by zero" ENDOF       -11 OF S" result out of range" ENDOF
    -12 OF S" argument type mismatch" ENDOF -15 OF S" invalid FORGET" ENDOF
    -16 OF S" zero-length name" ENDOF
    -17 OF S" pictured numeric output string overflow" ENDOF
    -18 OF S" parsed string overflow" ENDOF -19 OF S" definition name too long" ENDOF
    -20 OF S" write to a read-only location" ENDOF
    -21 OF S" unsupported operation" ENDOF  -22 OF S" control structure mismatch" ENDOF
    -23 OF S" address alignment exception" ENDOF
    -24 OF S" invalid numeric argument" ENDOF -25 OF S" return stack imbalance" ENDOF
    -26 OF S" loop parameters unavailable" ENDOF -27 OF S" invalid recursion" ENDOF
    -28 OF S" user interrupt" ENDOF         -29 OF S" compiler nesting" ENDOF
    -30 OF S" obsolescent feature" ENDOF    -31 OF S" >BODY of a word not made by CREATE" ENDOF
    -32 OF S" invalid name argument" ENDOF  -33 OF S" block read exception" ENDOF
    -34 OF S" block write exception" ENDOF  -35 OF S" invalid block number" ENDOF
    -36 OF S" invalid file position" ENDOF  -37 OF S" file I/O exception" ENDOF
    -38 OF S" non-existent file" ENDOF      -39 OF S" unexpected end of file" ENDOF
    -40 OF S" invalid BASE for floating point conversion" ENDOF
    -41 OF S" loss of precision" ENDOF      -42 OF S" floating-point divide by zero" ENDOF
    -43 OF S" floating-point result out of range" ENDOF
    -44 OF S" floating-point stack overflow" ENDOF
    -45 OF S" floating-point stack underflow" ENDOF
    -46 OF S" floating-point invalid argument" ENDOF
    -47 OF S" compilation word list deleted" ENDOF -48 OF S" invalid POSTPONE" ENDOF
    -49 OF S" search-order overflow" ENDOF  -50 OF S" search-order underflow" ENDOF
    -51 OF S" compilation word list changed" ENDOF
    -52 OF S" control-flow stack overflow" ENDOF -53 OF S" exception stack overflow" ENDOF
    -54 OF S" floating-point underflow" ENDOF
    -55 OF S" floating-point unidentified fault" ENDOF
    -57 OF S" exception in sending or receiving a character" ENDOF
    -58 OF S" [IF], [ELSE] or [THEN] exception" ENDOF
    -59 OF S" ALLOCATE failed" ENDOF        -60 OF S" FREE failed" ENDOF
    -61 OF S" RESIZE failed" ENDOF          -62 OF S" CLOSE-FILE failed" ENDOF
    -63 OF S" CREATE-FILE failed" ENDOF     -64 OF S" DELETE-FILE failed" ENDOF
    -65 OF S" FILE-POSITION failed" ENDOF   -66 OF S" FILE-SIZE failed" ENDOF
    -67 OF S" FILE-STATUS failed" ENDOF     -68 OF S" FLUSH-FILE failed" ENDOF
    -69 OF S" OPEN-FILE failed" ENDOF       -70 OF S" READ-FILE failed" ENDOF
    -71 OF S" READ-LINE failed" ENDOF       -72 OF S" RENAME-FILE failed" ENDOF
    -73 OF S" REPOSITION-FILE failed" ENDOF -74 OF S" RESIZE-FILE failed" ENDOF
    -75 OF S" WRITE-FILE failed" ENDOF      -76 OF S" WRITE-LINE failed" ENDOF
    -77 OF S" malformed xchar" ENDOF        -78 OF S" SUBSTITUTE failed" ENDOF
    -79 OF S" REPLACES failed" ENDOF
    0 0 ROT
  ENDCASE ;
\ the report of an error no CATCH took: ABORT"'s text, an undefined or
\ compile-only word by its name, else the code and what it means
: .THROW  ( n -- )
  DUP -2 = ABORT"-TEXT @ 0<> AND IF
    DROP ABORT"-TEXT 2@ TYPE CR  0 0 ABORT"-TEXT 2! EXIT THEN
  DUP -1 = IF DROP EXIT THEN
  DUP -13 = OVER -14 = OR (THROW-NAME) C@ 0<> AND IF
    (THROW-NAME) COUNT TYPE  -13 = IF ."  ?" ELSE ."  is compile-only" THEN CR
    0 (THROW-NAME) C! EXIT THEN
  ." Error " DUP BASE @ >R DECIMAL 0 .R R> BASE !  THROW-TEXT ?DUP IF ." : " TYPE ELSE DROP THEN CR ;
: (QUIT-HOOK)  ( -- )
  THROW-CODE ?DUP IF
    (TERMINAL?) 0= IF 1 (EXIT-STATUS) ! THEN   \ the run failed, whatever comes after
    BASE @ SWAP DECIMAL                        \ the code and the line in decimal, whatever BASE is
    DUP .THROW
    -1 <> INC-DEPTH @ AND IF
      ."   in " INC-NAME COUNT ?DUP IF TYPE ELSE DROP ." a file" THEN
      ." , line " INC-LINE INC @ 0 .R CR
    THEN
    BASE !
  THEN
  BEGIN INC-DEPTH @ WHILE INC-POP REPEAT
  (LOCALS-RESET)  LSTACK-TOP LP !  (FSTACK-TOP) (FSP) ! ;
' (QUIT-HOOK) QUIT-HOOK !
\ BYE, and the end of the input, write what UPDATE marked, as gforth
\ does; if that fails, it says so and the exit status is 1
: (BYE-SAVE)  ( -- )
  ['] SAVE-BUFFERS CATCH ?DUP IF EMPTY-BUFFERS .THROW 1 (EXIT-STATUS) ! THEN ;
' (BYE-SAVE) (BYE-HOOK) !

\ Enable interactive prompts
PROMPTS-ON
