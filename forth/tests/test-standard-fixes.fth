\ Defects found while writing the Forth manual (2026-12-19), one
\ check a line; each prints what the standard says it should.
\ S" keeps a string's leading spaces, interpreted as compiled (6.1.2165)
S"  9" NIP .  : SQ S"  9" ; SQ NIP . CR
\ S" and S\" interpreted: past the 256-character buffer, -18
S" xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx" CR
S\" yyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy" CR
\ IMMEDIATE is not itself immediate
: IM1 7 ; : IM2 IMMEDIATE ; : IM3 IM1 ; DEPTH . IM3 . CR
\ +LOOP ends where the index crosses the limit, for a step near the largest
-1 1 RSHIFT CONSTANT MAXI
VARIABLE STEP
: PL ( limit start step -- n ) STEP ! 0 -ROT DO 1+ STEP @ +LOOP ;
MAXI 0 MAXI 2/ 1+ PL .  0 MAXI MAXI 2/ 1+ NEGATE PL . CR
\ number prefixes take a sign after them (3.4.1.3)
#-12 . $-F . %-101 . CR
\ 'c' is the character, not its upper case
'z' . 'Z' . CR
\ RECURSE in :NONAME
5 :NONAME DUP 1 > IF DUP 1- RECURSE * THEN ; EXECUTE . CR
\ a CASE with more than 64 OFs
: BIGCASE CASE 0 OF 0 ENDOF 1 OF 2 ENDOF 2 OF 4 ENDOF 3 OF 6 ENDOF 4 OF 8 ENDOF 5 OF 10 ENDOF 6 OF 12 ENDOF 7 OF 14 ENDOF 8 OF 16 ENDOF 9 OF 18 ENDOF 10 OF 20 ENDOF 11 OF 22 ENDOF 12 OF 24 ENDOF 13 OF 26 ENDOF 14 OF 28 ENDOF 15 OF 30 ENDOF 16 OF 32 ENDOF 17 OF 34 ENDOF 18 OF 36 ENDOF 19 OF 38 ENDOF 20 OF 40 ENDOF 21 OF 42 ENDOF 22 OF 44 ENDOF 23 OF 46 ENDOF 24 OF 48 ENDOF 25 OF 50 ENDOF 26 OF 52 ENDOF 27 OF 54 ENDOF 28 OF 56 ENDOF 29 OF 58 ENDOF 30 OF 60 ENDOF 31 OF 62 ENDOF 32 OF 64 ENDOF 33 OF 66 ENDOF 34 OF 68 ENDOF 35 OF 70 ENDOF 36 OF 72 ENDOF 37 OF 74 ENDOF 38 OF 76 ENDOF 39 OF 78 ENDOF 40 OF 80 ENDOF 41 OF 82 ENDOF 42 OF 84 ENDOF 43 OF 86 ENDOF 44 OF 88 ENDOF 45 OF 90 ENDOF 46 OF 92 ENDOF 47 OF 94 ENDOF 48 OF 96 ENDOF 49 OF 98 ENDOF 50 OF 100 ENDOF 51 OF 102 ENDOF 52 OF 104 ENDOF 53 OF 106 ENDOF 54 OF 108 ENDOF 55 OF 110 ENDOF 56 OF 112 ENDOF 57 OF 114 ENDOF 58 OF 116 ENDOF 59 OF 118 ENDOF 60 OF 120 ENDOF 61 OF 122 ENDOF 62 OF 124 ENDOF 63 OF 126 ENDOF 64 OF 128 ENDOF 65 OF 130 ENDOF 66 OF 132 ENDOF 67 OF 134 ENDOF 68 OF 136 ENDOF 69 OF 138 ENDOF 999 SWAP ENDCASE ; 0 BIGCASE . 69 BIGCASE . 70 BIGCASE . CR
\ SOURCE-ID is a value (0 here, -1 in EVALUATE); ( reads the string
SOURCE-ID .  S" SOURCE-ID ." EVALUATE  S" 1 ( c ) 2 + ." EVALUATE CR
\ an error inside EVALUATE leaves the next line to be read
S" NOSUCH-WORD" EVALUATE
42 . CR
\ ABORT" is -2 to CATCH; the file words' iors are Table 9.1's
: AB TRUE ABORT" boom" ; ' AB CATCH .  S" /nonexistent/x" R/O OPEN-FILE . DROP CR
\ uncaught THROWs say what they are
-4 THROW
\ SET-ORDER refuses a ninth word list (-49); the order is left as it was
: SO9 9 0 DO FORTH-WORDLIST LOOP 9 SET-ORDER ; ' SO9 CATCH . GET-ORDER NIP . CR
\ locals: inside a control structure they are refused (-22)
: LX IF {: a :} THEN ;
\ ... and a word with locals in an IF no longer leaves LP astray
1. 2. D+ D.  : L3 {: a :} a ; 5 L3 .  LP @ LSTACK-TOP = . CR
\ -0 is not negative to F., REPRESENT; infinities print as inf
-0E F. 1E 0E F/ F. -1E 0E F/ FS. CR
\ READ-LINE keeps a CR that is not before the LF
S" fixes-cr.tmp" W/O BIN CREATE-FILE THROW
S\" a\rb\r\nc\n" ROT DUP >R WRITE-FILE THROW R> CLOSE-FILE THROW
CREATE RL 80 ALLOT
S" fixes-cr.tmp" R/O BIN OPEN-FILE THROW
RL 80 2 PICK READ-LINE THROW . . RL 80 2 PICK READ-LINE THROW . . CLOSE-FILE THROW
S" fixes-cr.tmp" DELETE-FILE . CR
\ DUMP left the stack short (it lost the end address); SEE was missing
0 4 DUMP DEPTH . CR
: SEE-ME ( n -- ) 0 ?DO I . S" ab" TYPE LOOP ; SEE SEE-ME
: SEE-MK CREATE , DOES> @ ; SEE SEE-MK  3 SEE-MK SEE-3 SEE SEE-3  SEE DUP
\ FM/MOD floored only when the symmetric quotient was already negative
-1 S>D 2 FM/MOD . .  7 S>D -2 FM/MOD . .  1 S>D -2147483648 FM/MOD . . CR
\ a zero divisor is -10 and a quotient past a cell -11 (9.3.5), not
\ what the machine's DIV gives (-1, and MIN-N for MIN-N -1 /)
: T ( xt -- ) CATCH . DEPTH 0 ?DO DROP LOOP ;
:NONAME 7 0 / ; T  :NONAME 7 0 MOD ; T  :NONAME 7 0 0 UM/MOD ; T  :NONAME 7 1 0 */ ; T CR
:NONAME -2147483648 -1 / ; T  :NONAME 0 5 2 UM/MOD ; T  :NONAME -2147483648 S>D -1 SM/REM ; T CR
-2147483648 -1 MOD . CR
\ ACCEPT reads the next line of input, and leaves the rest of this one
CREATE AB 40 ALLOT  AB 40 ACCEPT AB SWAP TYPE .(  and the rest) CR
a line of input
\ A prefix, sign or _ with no digit is no number: $ % _ -$ are undefined (-13)
S" $" ' EVALUATE CATCH . 2DROP  S" %" ' EVALUATE CATCH . 2DROP
S" _" ' EVALUATE CATCH . 2DROP  S" -$" ' EVALUATE CATCH . 2DROP  $-5 . 1_000 . CR
\ The interpreter says an underflowed data stack (-4)
S" DROP" ' EVALUATE CATCH . 2DROP CR
\ A name past 31 characters is refused (-19), not cut short to another's
S" : NAME-OF-THIRTY-TWO-CHARACTERS-32 ;" ' EVALUATE CATCH . 2DROP
: NAME-OF-THIRTY-ONE-CHARACTERS31 31 ; NAME-OF-THIRTY-ONE-CHARACTERS31 . CR
\ .S writes <depth> and the stack from the bottom up, as gforth does
1 2 3 .S 2DROP DROP CR
\ ; finds a DO left open (-22), as it finds an IF; DO with IF still compiles
S" : OPEN-DO 3 0 DO ;" ' EVALUATE CATCH [ . 2DROP
S" : CROSSED 1 IF 3 0 DO THEN LOOP ;" ' EVALUATE CATCH [ . 2DROP
: MIXED 4 0 DO I 1 AND IF I . THEN LOOP ; MIXED CR
\ A deferred word with no action yet is an error (-2), not a jump to 0
DEFER NOT-YET  ' NOT-YET CATCH . CR
\ MARKER puts back the search order, the current word list and every list
GET-ORDER NIP GET-CURRENT
MARKER FORGET-ALL
WORDLIST CONSTANT SCRATCH-WL
ALSO  GET-ORDER NIP SCRATCH-WL SWAP SET-ORDER  SCRATCH-WL SET-CURRENT
: IN-SCRATCH 1 ;
FORGET-ALL
GET-CURRENT = . GET-ORDER NIP = .
S" SCRATCH-WL" PAD PLACE PAD FIND NIP .  S" FORGET-ALL" PAD PLACE PAD FIND NIP . CR
\ CASE and OF are checked as IF and DO are; LEAVE needs a loop (-22 each)
S" : C1 CASE ;" ' EVALUATE CATCH [ . 2DROP  S" : C2 ENDCASE ;" ' EVALUATE CATCH [ . 2DROP
S" : C3 CASE 1 OF ENDCASE ;" ' EVALUATE CATCH [ . 2DROP  S" : C4 LEAVE ;" ' EVALUATE CATCH [ . 2DROP CR
: C5 CASE 1 OF 10 ENDOF 2 OF 20 ENDOF 0 SWAP ENDCASE ; 1 C5 . 2 C5 . 3 C5 . CR
\ S\" \x takes up to two hex digits and never the closing quote
S\" \x4" DUP . DROP C@ .  S\" \x41B" TYPE  S\" \xZZ" DUP . DROP 1+ C@ EMIT CR
\ An undefined word caught and thrown again is still reported by name;
\ a program's own -13 or -2 THROW by its meaning
: RETHROW S" NOSUCH-AGAIN" ['] EVALUATE CATCH THROW ; RETHROW
-13 THROW
-2 THROW
\ An uncaught error leaves the search order and the compilation word list
WORDLIST CONSTANT KEPT-WL  GET-ORDER KEPT-WL SWAP 1+ SET-ORDER  KEPT-WL SET-CURRENT
NOSUCH-HERE
: KEPT? ( -- )  GET-CURRENT KEPT-WL = .  GET-ORDER OVER KEPT-WL = .  0 ?DO DROP LOOP ;
KEPT? PREVIOUS FORTH-WORDLIST SET-CURRENT CR
\ A file included by a relative name includes its own files beside it
S" inc/outer.fth" INCLUDED
\ A block being LOADed keeps its buffer while what it does takes the others
S" fixes-blocks.tmp" OPEN-BLOCKS
: PUT-BLOCK ( c-addr u blk -- )  BUFFER DUP 1024 BL FILL SWAP MOVE UPDATE ;
S" .( loading ) 2 BLOCK DROP 3 BLOCK DROP 4 BLOCK DROP 5 BLOCK DROP 6 BLOCK DROP 7 BLOCK DROP 8 BLOCK DROP 9 BLOCK DROP 10 BLOCK DROP .( still-loading ) 12 LOAD .( back ) CR" 1 PUT-BLOCK
S" .( nested ) " 12 PUT-BLOCK
FLUSH 1 LOAD  EMPTY-BUFFERS
S" fixes-blocks.tmp" DELETE-FILE .
S" blocks.fb" OPEN-BLOCKS CR
\ EKEY: a modifier, F1 as ESC [ 11 ~, an unnamed key, and ESC then a
\ character, which the next EKEY gives
: EKEYS 7 0 DO EKEY HEX U. DECIMAL LOOP KEY DROP ; EKEYS
[1;5A[11~[3;2~[99~xOP
CR
\ An undefined name is reported as it was written, not uppercased
noSuch-mixed
\ xchars: UTF-8 in and out, a delimiter of more than one byte
: XS ( a u -- ) OVER + SWAP ?DO I XC@+ . I - +LOOP ; S" aé€😀" XS CR
: PX [CHAR] € PARSE TYPE ; PX abc€ CR
S" aé€😀z" X-WIDTH . S" ab€" 4 MIN -TRAILING-GARBAGE NIP . CR
\ A name kept for a report goes with its error: a caught one leaves none
\ for a later -13; SEE and SYNONYM report an unknown name as the
\ interpreter does, and SYNONYM makes no word without the old one
: STALE S" stale-name" EVALUATE ; ' STALE CATCH . CR
-13 THROW
SEE see-unknown
SYNONYM SYN-NEW syn-unknown
S" SYN-NEW" PAD PLACE PAD FIND NIP . CR
