\ forthc.fth — the native Forth compiler, milestone M1.
\ docs/plans/forthc.md is the charter; this file is the front half.
\
\ Runs on the DTC kernel like asm.fth/cc.fth do, reads a closed-world
\ Forth source file, and emits SLOW-32 assembly text: subroutine-
\ threaded colon words, inlined primitives, real branches later (M2).
\ The output assembles with any of the three assemblers and links
\ standalone (its own _start, stacks, and dot routine — no libc).
\
\ Register model matches the kernel: DSP=r28 (TOS at [r28], grows
\ down), RSP=r27. Colon words save/restore r31 on the r-stack so
\ nested calls work. (Yes, leaf words could skip that — that is an
\ M3-gated optimization per the charter: measure, then shave.)
\
\ Pipeline (see compile.sh):
\   cat prelude.fth forthc.fth - <<< 'S" prog.fth" S" prog.s" FORTHC BYE'
\     | slow32-fast kernel.s32x
\   slow32asm prog.s prog.s32o && s32-ld -o prog.s32x prog.s32o

DECIMAL

\ --- buffers ---------------------------------------------------------
131072 CONSTANT INP-SZ
262144 CONSTANT OUT-SZ
CREATE inp-buf INP-SZ ALLOT
CREATE out-buf OUT-SZ ALLOT
VARIABLE inp-len   VARIABLE ipos
VARIABLE out-len
VARIABLE fc-errors
VARIABLE have-main  VARIABLE main-id
VARIABLE hosted-mode    \ emit `main` under crt0/libc_mmio, not _start
VARIABLE fc-base        \ compile-time radix (HEX / DECIMAL)
VARIABLE in-def         \ inside a colon definition: radix words act at run time only
: HOSTED TRUE hosted-mode ! ;

: FC-ERR ( addr u -- ) ." forthc: " TYPE CR 1 fc-errors +! ABORT ;

\ --- output text (cc.fth's idiom), with buffer indirection so the
\ --- implicit MAIN can collect top-level statements separately -------
65536 CONSTANT MAIN-SZ
CREATE main-buf MAIN-SZ ALLOT
VARIABLE main-len
VARIABLE obuf  VARIABLE olen  VARIABLE omax   \ current sink

: >CODE  out-buf obuf !  out-len olen !  OUT-SZ omax ! ;
: >MAINB main-buf obuf ! main-len olen ! MAIN-SZ omax ! ;

: OUT-CHAR ( ch -- )
    olen @ @ omax @ >= IF DROP S" output buffer full" FC-ERR EXIT THEN
    obuf @ olen @ @ + C!  1 olen @ +! ;
: OUT-STR ( addr u -- ) 0 ?DO DUP I + C@ OUT-CHAR LOOP DROP ;
: OUT-NL  10 OUT-CHAR ;
: SNUM ( n -- addr u )   \ n in decimal, MIN-INT too
    BASE @ >R DECIMAL  DUP >R ABS 0 <# #S R> SIGN #>  R> BASE ! ;
: OUT-SNUM ( n -- )  SNUM OUT-STR ;
: RLINE ( addr u -- )  OUT-STR OUT-NL ;              \ flush-left line
: ALINE ( addr u -- )  S"     " OUT-STR RLINE ;      \ indented line

\ --- source loading (cc.fth's idiom) ---------------------------------
: LOAD-SOURCE ( addr u -- )
    R/O OPEN-FILE IF S" cannot open source file" FC-ERR EXIT THEN >R
    R@ FILE-SIZE IF R> CLOSE-FILE DROP S" cannot stat source" FC-ERR EXIT THEN
    DROP
    DUP INP-SZ > IF DROP R> CLOSE-FILE DROP S" source too large" FC-ERR EXIT THEN
    inp-buf OVER R@ READ-FILE IF R> CLOSE-FILE DROP S" read error" FC-ERR EXIT THEN
    DUP inp-len !
    SWAP <> IF R> CLOSE-FILE DROP S" short read" FC-ERR EXIT THEN
    R> CLOSE-FILE DROP
    0 ipos ! ;

: WRITE-OUTPUT ( addr u -- )
    26 OPEN-FILE IF S" cannot open output file" FC-ERR EXIT THEN >R
    out-buf out-len @ R@ WRITE-FILE IF
        R> CLOSE-FILE DROP S" write error" FC-ERR EXIT THEN
    R> CLOSE-FILE DROP ;

\ --- tokenizer -------------------------------------------------------
CREATE tok-buf 64 ALLOT   VARIABLE tok-len

: SRC-CH ( -- ch ) inp-buf ipos @ + C@ ;
: SRC-END? ( -- f ) ipos @ inp-len @ >= ;
: UPC ( ch -- ch' ) DUP 97 123 WITHIN IF 32 - THEN ;

: SKIP-WS   BEGIN SRC-END? IF EXIT THEN SRC-CH 32 > IF EXIT THEN
            1 ipos +! AGAIN ;
: SKIP-EOL  BEGIN SRC-END? IF EXIT THEN SRC-CH 10 = IF 1 ipos +! EXIT THEN
            1 ipos +! AGAIN ;
: SKIP-PAREN BEGIN SRC-END? IF EXIT THEN SRC-CH 41 = IF 1 ipos +! EXIT THEN
            1 ipos +! AGAIN ;

: RAW-TOK ( -- addr u )   \ collect one uppercased whitespace-free token
    0 tok-len !
    BEGIN
        SRC-END? IF tok-buf tok-len @ EXIT THEN
        SRC-CH 33 < IF tok-buf tok-len @ EXIT THEN
        tok-len @ 63 >= IF S" token too long" FC-ERR THEN
        SRC-CH UPC tok-buf tok-len @ + C!  1 tok-len +!  1 ipos +!
    AGAIN ;

\ one-token pushback (for top-level number lookahead)
CREATE pb-buf 64 ALLOT  VARIABLE pb-len  VARIABLE pb-valid
: PUSHBACK ( addr u -- )
    DUP pb-len !  pb-buf SWAP CMOVE  TRUE pb-valid ! ;

: NEXT-TOK ( -- addr u )  \ u=0 at end of source; comments skipped
    pb-valid @ IF 0 pb-valid !  pb-buf pb-len @ EXIT THEN
    BEGIN
        SKIP-WS RAW-TOK
        DUP 0= IF EXIT THEN
        2DUP S" \" COMPARE 0= IF 2DROP SKIP-EOL ELSE
        2DUP S" (" COMPARE 0= IF 2DROP SKIP-PAREN ELSE
        EXIT THEN THEN
    AGAIN ;

\ raw string capture for S" / ." — skip one blank, take until quote
CREATE str-buf 256 ALLOT  VARIABLE str-len
: CAPTURE-STRING ( -- )
    0 str-len !
    SRC-END? 0= IF SRC-CH 32 = IF 1 ipos +! THEN THEN
    BEGIN
        SRC-END? IF S" unterminated string" FC-ERR EXIT THEN
        SRC-CH 34 = IF 1 ipos +! EXIT THEN
        str-len @ 255 >= IF S" string too long" FC-ERR EXIT THEN
        SRC-CH str-buf str-len @ + C!  1 str-len +!  1 ipos +!
    AGAIN ;

\ --- number parsing (fc-base radix, optional leading minus) ----------
VARIABLE num-acc  VARIABLE num-neg  VARIABLE num-ok
: DIGIT-VAL ( ch -- v true | false )   \ 0-9 A-Z
    DUP 48 58 WITHIN IF 48 - TRUE EXIT THEN
    DUP 65 91 WITHIN IF 55 - TRUE EXIT THEN
    DROP FALSE ;
: TOK-NUM ( addr u -- n true | false )
    0 num-acc !  0 num-neg !  TRUE num-ok !
    DUP 0= IF 2DROP FALSE EXIT THEN
    OVER C@ 45 = IF
        DUP 1 = IF 2DROP FALSE EXIT THEN
        1 num-neg !  1 - SWAP 1 + SWAP THEN
    0 ?DO
        DUP I + C@ DIGIT-VAL 0= IF FALSE num-ok ! LEAVE THEN
        DUP fc-base @ >= IF DROP FALSE num-ok ! LEAVE THEN
        num-acc @ fc-base @ * + num-acc !
    LOOP DROP
    num-ok @ IF num-acc @ num-neg @ IF NEGATE THEN TRUE
    ELSE FALSE THEN ;

\ --- word table: [val:cell][kind:byte][len:byte][name...] ------------
\ kind 0 = code (val is the FW label id, compiles to a call)
\ kind 1 = data (val is the FD label id, compiles to an address push)
\ kind 2 = constant (val is the value, compiles to a literal)
CREATE wtab 8192 ALLOT   VARIABLE wt-len   VARIABLE nwords
VARIABLE ndat
0 wt-len !  0 nwords !  0 ndat !

: W-ADD ( addr u val kind -- )
    >R >R                                        ( a u ) ( R: kind val )
    wt-len @ OVER + 8 + 8192 > IF S" too many words" FC-ERR THEN
    R> wtab wt-len @ + !        4 wt-len +!      \ val
    R> wtab wt-len @ + C!       1 wt-len +!      \ kind
    DUP wtab wt-len @ + C!      1 wt-len +!      \ len
    ( addr u ) DUP >R wtab wt-len @ + SWAP CMOVE R> wt-len +! ;

\ A name defined again means the later definition from then on, as in
\ the kernel; FIND-FIRST is the first, which ." wants for TYPE.
VARIABLE fw-cur  VARIABLE fw-hit  VARIABLE fw-first
: FW-LEN ( -- len ) wtab fw-cur @ + 5 + C@ ;
: FIND-ENTRY ( addr u first? -- entry | 0 )
    fw-first !  0 fw-hit !  0 fw-cur !
    BEGIN fw-cur @ wt-len @ < WHILE
        2DUP  wtab fw-cur @ + 6 +  FW-LEN  COMPARE 0= IF
            wtab fw-cur @ + fw-hit !
            fw-first @ IF 2DROP fw-hit @ EXIT THEN THEN
        FW-LEN 6 + fw-cur +!
    REPEAT 2DROP fw-hit @ ;
: ENTRY> ( entry -- val kind true | false )
    DUP 0= IF EXIT THEN  DUP @ SWAP 4 + C@ TRUE ;
: FIND-WORD  ( addr u -- val kind true | false )  FALSE FIND-ENTRY ENTRY> ;
: FIND-FIRST ( addr u -- val kind true | false )  TRUE FIND-ENTRY ENTRY> ;

\ --- .data emission buffer (appended before .bss in the postamble) ---
32768 CONSTANT DAT-SZ
CREATE dat-buf DAT-SZ ALLOT   VARIABLE dat-len
: DAT-CHAR ( ch -- )
    dat-len @ DAT-SZ >= IF DROP S" data buffer full" FC-ERR EXIT THEN
    dat-buf dat-len @ + C!  1 dat-len +! ;
: DAT-STR ( addr u -- ) 0 ?DO DUP I + C@ DAT-CHAR LOOP DROP ;
: DAT-NUM ( n -- )  SNUM DAT-STR ;
: DAT-NL 10 DAT-CHAR ;

\ --- emission --------------------------------------------------------
: EMIT-LABEL ( id -- )  S" FW" OUT-STR OUT-SNUM 58 OUT-CHAR OUT-NL ;
: EMIT-CALL  ( id -- )  S"     jal r31, FW" OUT-STR OUT-SNUM OUT-NL ;
: EMIT-DLIT  ( id -- )  \ push the address of data label FDn
    S" addi r28, r28, -4" ALINE
    DUP S"     lui r1, %hi(FD" OUT-STR OUT-SNUM S" )" OUT-STR OUT-NL
    S"     addi r1, r1, %lo(FD" OUT-STR OUT-SNUM S" )" OUT-STR OUT-NL
    S" stw r28, r1, 0" ALINE ;

\ --- local labels + control-flow stack (M2) --------------------------
VARIABLE nlabels
: NEWLBL ( -- n ) nlabels @ 1 nlabels +! ;
: OUT-LBL  ( n -- ) S" FL" OUT-STR OUT-SNUM ;
: EMIT-LBL ( n -- ) OUT-LBL 58 OUT-CHAR OUT-NL ;
: EMIT-JMP ( n -- ) S"     jal r0, " OUT-STR OUT-LBL OUT-NL ;
: EMIT-BEQZ ( n -- )  \ pop TOS, branch to FLn if it is zero
    S" ldw r1, r28, 0" ALINE  S" addi r28, r28, 4" ALINE
    S"     beq r1, r0, " OUT-STR OUT-LBL OUT-NL ;

\ Entries are [a][b][c][type], 16 bytes each.
1 CONSTANT CT-IF   2 CONSTANT CT-BEGIN
3 CONSTANT CT-WHILE  4 CONSTANT CT-DO
CREATE ctl-stk 512 ALLOT   VARIABLE ctl-sp  0 ctl-sp !

: CPUSH ( a b c type -- )
    ctl-sp @ 496 > IF S" control stack overflow" FC-ERR THEN
    ctl-stk ctl-sp @ + >R
    R@ 12 + !  R@ 8 + !  R@ 4 + !  R> !
    16 ctl-sp +! ;

: CPOP ( type -- a b c )
    ctl-sp @ 0= IF S" unbalanced control structure" FC-ERR THEN
    -16 ctl-sp +!
    ctl-stk ctl-sp @ + >R
    R@ 12 + @ <> IF S" mismatched control structure" FC-ERR THEN
    R@ @  R@ 4 + @  R> 8 + @ ;

VARIABLE cur-id     \ current definition's word id (RECURSE)
VARIABLE cur-exit   \ current definition's exit label (EXIT and ;)
VARIABLE ll-val  VARIABLE ll-valid  VARIABLE ll-prev
\ literal tracking: `n BASE !` folds n into the compile-time radix

\ --- structure words -------------------------------------------------
: C-IF    NEWLBL DUP EMIT-BEQZ 0 0 CT-IF CPUSH ;
: C-ELSE  CT-IF CPOP 2DROP NEWLBL DUP EMIT-JMP SWAP EMIT-LBL
          0 0 CT-IF CPUSH ;
: C-THEN  CT-IF CPOP 2DROP EMIT-LBL ;
: C-BEGIN NEWLBL DUP EMIT-LBL 0 0 CT-BEGIN CPUSH ;
: C-AGAIN CT-BEGIN CPOP 2DROP EMIT-JMP ;
: C-UNTIL CT-BEGIN CPOP 2DROP EMIT-BEQZ ;
: C-WHILE CT-BEGIN CPOP 2DROP NEWLBL DUP EMIT-BEQZ
          0 0 CT-WHILE CPUSH  0 0 CT-BEGIN CPUSH ;
: C-REPEAT CT-BEGIN CPOP 2DROP EMIT-JMP
           CT-WHILE CPOP 2DROP EMIT-LBL ;

\ DO frame: a=start-label b=leave-label c=skip-label.
\ rstack layout inside a loop matches the kernel: [r27]=index,
\ [r27+4]=limit; J's outer index sits at [r27+8].
: EMIT-DO-PUSH
    S" ldw r1, r28, 0" ALINE      \ index (top of data stack)
    S" ldw r2, r28, 4" ALINE      \ limit
    S" addi r28, r28, 8" ALINE
    S" addi r27, r27, -8" ALINE
    S" stw r27, r1, 0" ALINE
    S" stw r27, r2, 4" ALINE ;

: C-DO
    EMIT-DO-PUSH
    NEWLBL NEWLBL NEWLBL          ( start leave skip )
    2 PICK EMIT-LBL
    CT-DO CPUSH ;

: C-?DO
    S" ldw r1, r28, 0" ALINE
    S" ldw r2, r28, 4" ALINE
    S" addi r28, r28, 8" ALINE
    NEWLBL NEWLBL NEWLBL          ( start leave skip )
    DUP S"     beq r1, r2, " OUT-STR OUT-LBL OUT-NL
    S" addi r27, r27, -8" ALINE
    S" stw r27, r1, 0" ALINE
    S" stw r27, r2, 4" ALINE
    2 PICK EMIT-LBL
    CT-DO CPUSH ;

\ The kernel's boundary-cross test, inlined. Fallthrough exits and
\ pops the loop frame; LEAVE jumps straight to that pop.
: EMIT-LOOP-TAIL ( start leave skip -- )
    S" sub r3, r1, r2" ALINE
    S" sub r5, r4, r2" ALINE
    S" xor r6, r3, r5" ALINE
    S" slt r6, r6, r0" ALINE
    OVER S"     bne r6, r0, " OUT-STR OUT-LBL OUT-NL
    S" stw r27, r4, 0" ALINE
    ROT EMIT-JMP                  ( leave skip )
    SWAP EMIT-LBL                 ( skip )
    S" addi r27, r27, 8" ALINE
    EMIT-LBL ;

: C-LOOP
    CT-DO CPOP
    S" ldw r1, r27, 0" ALINE
    S" ldw r2, r27, 4" ALINE
    S" addi r4, r1, 1" ALINE
    EMIT-LOOP-TAIL ;

: C-+LOOP
    CT-DO CPOP
    S" ldw r7, r28, 0" ALINE      \ increment from data stack
    S" addi r28, r28, 4" ALINE
    S" ldw r1, r27, 0" ALINE
    S" ldw r2, r27, 4" ALINE
    S" add r4, r1, r7" ALINE
    EMIT-LOOP-TAIL ;

: FIND-DO ( -- leave-lbl )  \ innermost DO frame, without popping it
    ctl-sp @
    BEGIN DUP 0> WHILE
        16 -
        DUP ctl-stk + 12 + @ CT-DO = IF
            ctl-stk + 4 + @ EXIT THEN
    REPEAT
    DROP 0 S" LEAVE outside DO" FC-ERR ;
: C-LEAVE FIND-DO EMIT-JMP ;

: P-I   S" ldw r1, r27, 0" ALINE
        S" addi r28, r28, -4" ALINE  S" stw r28, r1, 0" ALINE ;
: P-J   S" ldw r1, r27, 8" ALINE
        S" addi r28, r28, -4" ALINE  S" stw r28, r1, 0" ALINE ;
: P->R  S" ldw r1, r28, 0" ALINE  S" addi r28, r28, 4" ALINE
        S" addi r27, r27, -4" ALINE  S" stw r27, r1, 0" ALINE ;
: P-R>  S" ldw r1, r27, 0" ALINE  S" addi r27, r27, 4" ALINE
        S" addi r28, r28, -4" ALINE  S" stw r28, r1, 0" ALINE ;
: P-R@  S" ldw r1, r27, 0" ALINE
        S" addi r28, r28, -4" ALINE  S" stw r28, r1, 0" ALINE ;
: P-ZCMP ( op-a op-u -- )   \ TOS := TOS <op> 0, as a Forth flag (-1/0; the kernel's since 2026-10-10)
    S" ldw r1, r28, 0" ALINE
    S"     " OUT-STR OUT-STR S"  r1, r1, r0" OUT-STR OUT-NL
    S" sub r1, r0, r1" ALINE
    S" stw r28, r1, 0" ALINE ;
: P-INC ( n -- )            \ TOS += n, in place
    S" ldw r1, r28, 0" ALINE
    S"     addi r1, r1, " OUT-STR OUT-SNUM OUT-NL
    S" stw r28, r1, 0" ALINE ;

: EMIT-LIT ( n -- )
    S" addi r28, r28, -4" ALINE
    DUP -2048 2048 WITHIN IF
        S"     addi r1, r0, " OUT-STR OUT-SNUM OUT-NL
    ELSE
        DUP 4095 AND DUP 2048 >= IF 4096 - THEN    ( n lo )
        2DUP - S"     lui r1, " OUT-STR 12 RSHIFT 1048575 AND OUT-SNUM OUT-NL
        DUP 0= IF DROP ELSE
            S"     addi r1, r1, " OUT-STR OUT-SNUM OUT-NL THEN
        DROP                                       \ the original n
    THEN
    S" stw r28, r1, 0" ALINE ;

: EMIT-PROLOGUE
    S" addi r27, r27, -4" ALINE
    S" stw r27, r31, 0" ALINE ;
: EMIT-EPILOGUE
    S" ldw r31, r27, 0" ALINE
    S" addi r27, r27, 4" ALINE
    S" jalr r0, r31, 0" ALINE
    S" " RLINE ;

\ Primitive templates: the kernel's bodies, minus `jal r0, next`.
: P-DUP   S" ldw r1, r28, 0" ALINE
          S" addi r28, r28, -4" ALINE
          S" stw r28, r1, 0" ALINE ;
: P-DROP  S" addi r28, r28, 4" ALINE ;
: P-SWAP  S" ldw r1, r28, 0" ALINE  S" ldw r2, r28, 4" ALINE
          S" stw r28, r2, 0" ALINE  S" stw r28, r1, 4" ALINE ;
: P-OVER  S" ldw r1, r28, 4" ALINE
          S" addi r28, r28, -4" ALINE
          S" stw r28, r1, 0" ALINE ;
: P-BINOP ( op-addr op-u -- )   \ TOS := second <op> top
    S" ldw r1, r28, 0" ALINE
    S" ldw r2, r28, 4" ALINE
    S" addi r28, r28, 4" ALINE
    S"     " OUT-STR OUT-STR S"  r2, r2, r1" OUT-STR OUT-NL
    S" stw r28, r2, 0" ALINE ;
: P-CMPOP ( op-addr op-u -- )   \ TOS := second <op> top, as a Forth flag (-1/0)
    S" ldw r1, r28, 0" ALINE
    S" ldw r2, r28, 4" ALINE
    S" addi r28, r28, 4" ALINE
    S"     " OUT-STR OUT-STR S"  r2, r2, r1" OUT-STR OUT-NL
    S" sub r2, r0, r2" ALINE
    S" stw r28, r2, 0" ALINE ;
: P-FETCH S" ldw r1, r28, 0" ALINE  S" ldw r1, r1, 0" ALINE
          S" stw r28, r1, 0" ALINE ;
: P-STORE S" ldw r1, r28, 0" ALINE  S" ldw r2, r28, 4" ALINE
          S" stw r1, r2, 0" ALINE   S" addi r28, r28, 8" ALINE ;
: P-CFETCH S" ldw r1, r28, 0" ALINE S" ldbu r1, r1, 0" ALINE
          S" stw r28, r1, 0" ALINE ;
: P-CSTORE S" ldw r1, r28, 0" ALINE S" ldw r2, r28, 4" ALINE
          S" stb r1, r2, 0" ALINE   S" addi r28, r28, 8" ALINE ;
: P-EMIT  S" ldw r1, r28, 0" ALINE  S" addi r28, r28, 4" ALINE
          S" debug r1" ALINE ;
: P-CR    S" addi r1, r0, 10" ALINE S" debug r1" ALINE ;
: P-DOT   S" jal r31, FDOT" ALINE ;
: P-FILL  S" jal r31, FFILL" ALINE ;
: P-2SLASH S" ldw r1, r28, 0" ALINE  S" srai r1, r1, 1" ALINE
           S" stw r28, r1, 0" ALINE ;
: P-SLMOD  \ /MOD ( a b -- rem quot ), kernel order
    S" ldw r1, r28, 0" ALINE   S" ldw r2, r28, 4" ALINE
    S" rem r3, r2, r1" ALINE   S" div r4, r2, r1" ALINE
    S" stw r28, r4, 0" ALINE   S" stw r28, r3, 4" ALINE ;

\ --- CASE family (kernel semantics: OF pops n, drops sel on match) ---
5 CONSTANT CT-CASE   6 CONSTANT CT-OF
: CPEEK ( type -- a b c )   \ read top entry without popping
    ctl-sp @ 0= IF S" unbalanced control structure" FC-ERR THEN
    ctl-stk ctl-sp @ 16 - + >R
    R@ 12 + @ <> IF S" mismatched control structure" FC-ERR THEN
    R@ @  R@ 4 + @  R> 8 + @ ;

: C-CASE  NEWLBL 0 0 CT-CASE CPUSH ;
: C-OF
    NEWLBL
    S" ldw r1, r28, 0" ALINE      \ n
    S" ldw r2, r28, 4" ALINE      \ sel
    S" addi r28, r28, 4" ALINE    \ pop n
    DUP S"     bne r1, r2, " OUT-STR OUT-LBL OUT-NL
    S" addi r28, r28, 4" ALINE    \ matched: drop sel
    0 0 CT-OF CPUSH ;
: C-ENDOF
    CT-OF CPOP 2DROP              ( skiplbl )
    CT-CASE CPEEK 2DROP EMIT-JMP  \ jump to ENDCASE's label
    EMIT-LBL ;
: C-ENDCASE
    CT-CASE CPOP 2DROP
    S" addi r28, r28, 4" ALINE    \ default path: drop sel
    EMIT-LBL ;

\ --- string literals -------------------------------------------------
: EMIT-STRING ( -- )  \ str-buf/str-len -> .data; push addr + len
    ndat @ >R  1 ndat +!
    S" FD" DAT-STR R@ DAT-NUM 58 DAT-CHAR DAT-NL
    str-len @ 0<> IF
        S" .byte " DAT-STR
        str-len @ 0 ?DO
            I 0<> IF 44 DAT-CHAR THEN
            str-buf I + C@ DAT-NUM
        LOOP DAT-NL
    ELSE S" .space 1" DAT-STR DAT-NL THEN
    R> EMIT-DLIT
    str-len @ EMIT-LIT ;

: C-SQUOTE  CAPTURE-STRING EMIT-STRING ;

\ --- M4 batch: kernel-verbatim primitives ----------------------------
: P-DEPTH
    S" lui r1, %hi(fdstack_top)" ALINE
    S" addi r1, r1, %lo(fdstack_top)" ALINE
    S" sub r1, r1, r28" ALINE
    S" srli r1, r1, 2" ALINE
    S" addi r28, r28, -4" ALINE  S" stw r28, r1, 0" ALINE ;
: P-PICK
    S" ldw r1, r28, 0" ALINE     S" slli r1, r1, 2" ALINE
    S" add r2, r28, r1" ALINE    S" ldw r1, r2, 4" ALINE
    S" stw r28, r1, 0" ALINE ;
: P-2STORE
    S" ldw r1, r28, 0" ALINE     S" ldw r2, r28, 4" ALINE
    S" ldw r3, r28, 8" ALINE     S" stw r1, r2, 0" ALINE
    S" stw r1, r3, 4" ALINE      S" addi r28, r28, 12" ALINE ;
: P-2FETCH
    S" ldw r1, r28, 0" ALINE     S" ldw r2, r1, 4" ALINE
    S" ldw r3, r1, 0" ALINE      S" stw r28, r2, 0" ALINE
    S" addi r28, r28, -4" ALINE  S" stw r28, r3, 0" ALINE ;
: P-S>D
    S" ldw r1, r28, 0" ALINE     S" slt r2, r1, r0" ALINE
    S" sub r2, r0, r2" ALINE
    S" addi r28, r28, -4" ALINE  S" stw r28, r2, 0" ALINE ;
: P-D+
    S" ldw r4, r28, 0" ALINE     S" ldw r3, r28, 4" ALINE
    S" ldw r2, r28, 8" ALINE     S" ldw r1, r28, 12" ALINE
    S" add r5, r1, r3" ALINE     S" sltu r6, r5, r1" ALINE
    S" add r7, r2, r4" ALINE     S" add r7, r7, r6" ALINE
    S" addi r28, r28, 8" ALINE
    S" stw r28, r7, 0" ALINE     S" stw r28, r5, 4" ALINE ;
: P-D-
    S" ldw r4, r28, 0" ALINE     S" ldw r3, r28, 4" ALINE
    S" ldw r2, r28, 8" ALINE     S" ldw r1, r28, 12" ALINE
    S" sltu r6, r1, r3" ALINE    S" sub r5, r1, r3" ALINE
    S" sub r7, r2, r4" ALINE     S" sub r7, r7, r6" ALINE
    S" addi r28, r28, 8" ALINE
    S" stw r28, r7, 0" ALINE     S" stw r28, r5, 4" ALINE ;
: P-UM*
    S" ldw r1, r28, 0" ALINE     S" ldw r2, r28, 4" ALINE
    S" mulhu r3, r2, r1" ALINE   S" mul r4, r2, r1" ALINE
    S" stw r28, r3, 0" ALINE     S" stw r28, r4, 4" ALINE ;
: P-M*
    S" ldw r1, r28, 0" ALINE     S" ldw r2, r28, 4" ALINE
    S" mulh r3, r2, r1" ALINE    S" mul r4, r2, r1" ALINE
    S" stw r28, r3, 0" ALINE     S" stw r28, r4, 4" ALINE ;
: P-2>R
    S" ldw r1, r28, 4" ALINE     S" ldw r2, r28, 0" ALINE
    S" addi r28, r28, 8" ALINE   S" addi r27, r27, -8" ALINE
    S" stw r27, r2, 0" ALINE     S" stw r27, r1, 4" ALINE ;
: P-2R>
    S" ldw r1, r27, 4" ALINE     S" ldw r2, r27, 0" ALINE
    S" addi r27, r27, 8" ALINE   S" addi r28, r28, -8" ALINE
    S" stw r28, r2, 0" ALINE     S" stw r28, r1, 4" ALINE ;
: P-2R@
    S" ldw r1, r27, 4" ALINE     S" ldw r2, r27, 0" ALINE
    S" addi r28, r28, -8" ALINE
    S" stw r28, r2, 0" ALINE     S" stw r28, r1, 4" ALINE ;
: P-EXECUTE
    S" ldw r1, r28, 0" ALINE     S" addi r28, r28, 4" ALINE
    S" jalr r31, r1, 0" ALINE ;

\ --- VALUE / DEFER / tick machinery ---------------------------------
: EMIT-WLIT ( id -- )   \ push the address of code word FWn
    S" addi r28, r28, -4" ALINE
    DUP S"     lui r1, %hi(FW" OUT-STR OUT-SNUM S" )" OUT-STR OUT-NL
    S"     addi r1, r1, %lo(FW" OUT-STR OUT-SNUM S" )" OUT-STR OUT-NL
    S" stw r28, r1, 0" ALINE ;
: EMIT-CELL-ADDR ( did -- )  \ FDn address into r1
    DUP S"     lui r1, %hi(FD" OUT-STR OUT-SNUM S" )" OUT-STR OUT-NL
    S"     addi r1, r1, %lo(FD" OUT-STR OUT-SNUM S" )" OUT-STR OUT-NL ;
: EMIT-CELL-FETCH ( did -- )  \ push [FDn]  (VALUE read)
    EMIT-CELL-ADDR
    S" ldw r1, r1, 0" ALINE
    S" addi r28, r28, -4" ALINE  S" stw r28, r1, 0" ALINE ;
: EMIT-CELL-STORE ( did -- )  \ pop TOS -> [FDn]  (TO / IS)
    EMIT-CELL-ADDR
    S" ldw r2, r28, 0" ALINE     S" addi r28, r28, 4" ALINE
    S" stw r1, r2, 0" ALINE ;
: EMIT-DEFER-CALL ( did -- )
    EMIT-CELL-ADDR
    S" ldw r1, r1, 0" ALINE
    S" jalr r31, r1, 0" ALINE ;
: EMIT-2CELL-FETCH ( did -- )   \ 2CONSTANT: push lo then hi
    EMIT-CELL-ADDR
    S" ldw r2, r1, 0" ALINE
    S" ldw r3, r1, 4" ALINE
    S" addi r28, r28, -8" ALINE
    S" stw r28, r2, 4" ALINE
    S" stw r28, r3, 0" ALINE ;

\ --- hosted-only primitives: C-ABI calls (r27/r28 are callee-saved,
\ --- so the guest stacks survive — the DTC kernel's own trick) -------
: ?HOSTED hosted-mode @ 0= IF
    S" this word needs --hosted (crt0 + libc_mmio)" FC-ERR THEN ;
: PUSH-R1  S" addi r28, r28, -4" ALINE  S" stw r28, r1, 0" ALINE ;
: P-TUBE-INIT   ?HOSTED S" jal r31, tube_init" ALINE PUSH-R1 ;
: P-TUBE-CLOSE  ?HOSTED S" jal r31, tube_close" ALINE PUSH-R1 ;
: P-TUBE-INFO   ?HOSTED S" jal r31, tube_info" ALINE PUSH-R1 ;
: P-TUBE-STATUS ?HOSTED S" jal r31, tube_status" ALINE PUSH-R1 ;
: P-TUBE-OPEN   ?HOSTED
    S" ldw r3, r28, 0" ALINE
    S" jal r31, tube_open" ALINE
    S" stw r28, r1, 0" ALINE ;
: P-TUBE-PRESENT ?HOSTED
    S" ldw r5, r28, 0" ALINE   S" ldw r4, r28, 4" ALINE
    S" ldw r3, r28, 8" ALINE   S" addi r28, r28, 8" ALINE
    S" jal r31, tube_present" ALINE
    S" stw r28, r1, 0" ALINE ;
: P-TUBE-KEYS ?HOSTED
    S" ldw r4, r28, 0" ALINE   S" ldw r3, r28, 4" ALINE
    S" addi r28, r28, 4" ALINE
    S" jal r31, tube_keys" ALINE
    S" stw r28, r1, 0" ALINE ;
: P-MS ?HOSTED
    S" ldw r3, r28, 0" ALINE   S" addi r28, r28, 4" ALINE
    S" addi r2, r0, 1000" ALINE
    S" mul r3, r3, r2" ALINE
    S" jal r31, usleep" ALINE ;

\ HEX/DECIMAL set the compile-time parse radix AND, when the prelude
\ has defined the BASE cell, the runtime print radix — both effects,
\ like the kernel word.
: EMIT-FBASE-ADDR
    S" lui r1, %hi(FBASE)" ALINE
    S" addi r1, r1, %lo(FBASE)" ALINE ;
: P-BASE   \ push the address of the runtime radix cell
    EMIT-FBASE-ADDR
    S" addi r28, r28, -4" ALINE  S" stw r28, r1, 0" ALINE ;
: C-RADIX ( base -- )   \ in a definition HEX changes BASE when run, not how forthc reads
    in-def @ 0= IF DUP fc-base ! THEN
    EMIT-FBASE-ADDR
    S"     addi r2, r0, " OUT-STR OUT-SNUM OUT-NL
    S" stw r1, r2, 0" ALINE ;

: WANT-KIND ( k -- val )   \ next token must be a word of kind k
    NEXT-TOK DUP 0= IF S" name expected" FC-ERR THEN
    FIND-WORD 0= IF S" unknown word name" FC-ERR THEN
    ( k val kind ) ROT <> IF S" wrong kind of word here" FC-ERR THEN ;

: C-TO        3 WANT-KIND EMIT-CELL-STORE ;
: C-IS        4 WANT-KIND EMIT-CELL-STORE ;
: C-TICK      0 WANT-KIND EMIT-WLIT ;
: C-ACTION-OF 4 WANT-KIND EMIT-CELL-FETCH ;

\ --- the compiler ----------------------------------------------------
: COMPILE-WORD ( val kind -- )
    DUP 0 = IF DROP EMIT-CALL EXIT THEN
    DUP 1 = IF DROP EMIT-DLIT EXIT THEN
    DUP 3 = IF DROP EMIT-CELL-FETCH EXIT THEN
    DUP 4 = IF DROP EMIT-DEFER-CALL EXIT THEN
    DUP 5 = IF DROP EMIT-2CELL-FETCH EXIT THEN
    DROP EMIT-LIT ;
: COMPILE-TOK ( addr u -- )
    ll-valid @ ll-prev !  FALSE ll-valid !
    2DUP FIND-WORD IF 2SWAP 2DROP COMPILE-WORD EXIT THEN
    2DUP S" DUP"  COMPARE 0= IF 2DROP P-DUP  EXIT THEN
    2DUP S" DROP" COMPARE 0= IF 2DROP P-DROP EXIT THEN
    2DUP S" SWAP" COMPARE 0= IF 2DROP P-SWAP EXIT THEN
    2DUP S" OVER" COMPARE 0= IF 2DROP P-OVER EXIT THEN
    2DUP S" +"    COMPARE 0= IF 2DROP S" add" P-BINOP EXIT THEN
    2DUP S" -"    COMPARE 0= IF 2DROP S" sub" P-BINOP EXIT THEN
    2DUP S" *"    COMPARE 0= IF 2DROP S" mul" P-BINOP EXIT THEN
    2DUP S" @"    COMPARE 0= IF 2DROP P-FETCH  EXIT THEN
    2DUP S" !"    COMPARE 0= IF 2DROP P-STORE  EXIT THEN
    2DUP S" C@"   COMPARE 0= IF 2DROP P-CFETCH EXIT THEN
    2DUP S" C!"   COMPARE 0= IF 2DROP P-CSTORE EXIT THEN
    2DUP S" EMIT" COMPARE 0= IF 2DROP P-EMIT EXIT THEN
    2DUP S" CR"   COMPARE 0= IF 2DROP P-CR   EXIT THEN
    2DUP S" ."    COMPARE 0= IF 2DROP P-DOT  EXIT THEN
    2DUP S" 1+"   COMPARE 0= IF 2DROP 1 P-INC  EXIT THEN
    2DUP S" 1-"   COMPARE 0= IF 2DROP -1 P-INC EXIT THEN
    2DUP S" ="    COMPARE 0= IF 2DROP S" seq"  P-CMPOP EXIT THEN
    2DUP S" <>"   COMPARE 0= IF 2DROP S" sne"  P-CMPOP EXIT THEN
    2DUP S" <"    COMPARE 0= IF 2DROP S" slt"  P-CMPOP EXIT THEN
    2DUP S" >"    COMPARE 0= IF 2DROP S" sgt"  P-CMPOP EXIT THEN
    2DUP S" <="   COMPARE 0= IF 2DROP S" sle"  P-CMPOP EXIT THEN
    2DUP S" >="   COMPARE 0= IF 2DROP S" sge"  P-CMPOP EXIT THEN
    2DUP S" U<"   COMPARE 0= IF 2DROP S" sltu" P-CMPOP EXIT THEN
    2DUP S" AND"  COMPARE 0= IF 2DROP S" and"  P-BINOP EXIT THEN
    2DUP S" OR"   COMPARE 0= IF 2DROP S" or"   P-BINOP EXIT THEN
    2DUP S" XOR"  COMPARE 0= IF 2DROP S" xor"  P-BINOP EXIT THEN
    2DUP S" 0="   COMPARE 0= IF 2DROP S" seq" P-ZCMP EXIT THEN
    2DUP S" 0<"   COMPARE 0= IF 2DROP S" slt" P-ZCMP EXIT THEN
    2DUP S" 0<>"  COMPARE 0= IF 2DROP S" sne" P-ZCMP EXIT THEN
    2DUP S" IF"     COMPARE 0= IF 2DROP C-IF     EXIT THEN
    2DUP S" ELSE"   COMPARE 0= IF 2DROP C-ELSE   EXIT THEN
    2DUP S" THEN"   COMPARE 0= IF 2DROP C-THEN   EXIT THEN
    2DUP S" BEGIN"  COMPARE 0= IF 2DROP C-BEGIN  EXIT THEN
    2DUP S" AGAIN"  COMPARE 0= IF 2DROP C-AGAIN  EXIT THEN
    2DUP S" UNTIL"  COMPARE 0= IF 2DROP C-UNTIL  EXIT THEN
    2DUP S" WHILE"  COMPARE 0= IF 2DROP C-WHILE  EXIT THEN
    2DUP S" REPEAT" COMPARE 0= IF 2DROP C-REPEAT EXIT THEN
    2DUP S" DO"     COMPARE 0= IF 2DROP C-DO     EXIT THEN
    2DUP S" ?DO"    COMPARE 0= IF 2DROP C-?DO    EXIT THEN
    2DUP S" LOOP"   COMPARE 0= IF 2DROP C-LOOP   EXIT THEN
    2DUP S" +LOOP"  COMPARE 0= IF 2DROP C-+LOOP  EXIT THEN
    2DUP S" LEAVE"  COMPARE 0= IF 2DROP C-LEAVE  EXIT THEN
    2DUP S" UNLOOP" COMPARE 0= IF 2DROP S" addi r27, r27, 8" ALINE EXIT THEN
    2DUP S" I"      COMPARE 0= IF 2DROP P-I  EXIT THEN
    2DUP S" J"      COMPARE 0= IF 2DROP P-J  EXIT THEN
    2DUP S" >R"     COMPARE 0= IF 2DROP P->R EXIT THEN
    2DUP S" R>"     COMPARE 0= IF 2DROP P-R> EXIT THEN
    2DUP S" R@"     COMPARE 0= IF 2DROP P-R@ EXIT THEN
    2DUP S" EXIT"    COMPARE 0= IF 2DROP cur-exit @ EMIT-JMP EXIT THEN
    2DUP S" RECURSE" COMPARE 0= IF 2DROP cur-id @ EMIT-CALL EXIT THEN
    2DUP S" FILL" COMPARE 0= IF 2DROP P-FILL EXIT THEN
    2DUP S" /"      COMPARE 0= IF 2DROP S" div"  P-BINOP EXIT THEN
    2DUP S" MOD"    COMPARE 0= IF 2DROP S" rem"  P-BINOP EXIT THEN
    2DUP S" /MOD"   COMPARE 0= IF 2DROP P-SLMOD  EXIT THEN
    2DUP S" LSHIFT" COMPARE 0= IF 2DROP S" sll"  P-BINOP EXIT THEN
    2DUP S" RSHIFT" COMPARE 0= IF 2DROP S" srl"  P-BINOP EXIT THEN
    2DUP S" 2/"     COMPARE 0= IF 2DROP P-2SLASH EXIT THEN
    2DUP S" CASE"    COMPARE 0= IF 2DROP C-CASE    EXIT THEN
    2DUP S" OF"      COMPARE 0= IF 2DROP C-OF      EXIT THEN
    2DUP S" ENDOF"   COMPARE 0= IF 2DROP C-ENDOF   EXIT THEN
    2DUP S" ENDCASE" COMPARE 0= IF 2DROP C-ENDCASE EXIT THEN
    2DUP S\" S\""    COMPARE 0= IF 2DROP C-SQUOTE  EXIT THEN
    2DUP S\" .\""    COMPARE 0= IF 2DROP
        C-SQUOTE
        S" TYPE" FIND-FIRST 0= IF S" dot-quote needs TYPE defined first" FC-ERR THEN
        DROP EMIT-CALL EXIT THEN
    2DUP S" DEPTH"   COMPARE 0= IF 2DROP P-DEPTH   EXIT THEN
    2DUP S" PICK"    COMPARE 0= IF 2DROP P-PICK    EXIT THEN
    2DUP S" 2!"      COMPARE 0= IF 2DROP P-2STORE  EXIT THEN
    2DUP S" 2@"      COMPARE 0= IF 2DROP P-2FETCH  EXIT THEN
    2DUP S" S>D"     COMPARE 0= IF 2DROP P-S>D     EXIT THEN
    2DUP S" D+"      COMPARE 0= IF 2DROP P-D+      EXIT THEN
    2DUP S" D-"      COMPARE 0= IF 2DROP P-D-      EXIT THEN
    2DUP S" UM*"     COMPARE 0= IF 2DROP P-UM*     EXIT THEN
    2DUP S" M*"      COMPARE 0= IF 2DROP P-M*      EXIT THEN
    2DUP S" 2>R"     COMPARE 0= IF 2DROP P-2>R     EXIT THEN
    2DUP S" 2R>"     COMPARE 0= IF 2DROP P-2R>     EXIT THEN
    2DUP S" 2R@"     COMPARE 0= IF 2DROP P-2R@     EXIT THEN
    2DUP S" EXECUTE" COMPARE 0= IF 2DROP P-EXECUTE EXIT THEN
    2DUP S" UM/MOD"  COMPARE 0= IF 2DROP S" jal r31, FUMMOD" ALINE EXIT THEN
    2DUP S" TO"      COMPARE 0= IF 2DROP C-TO      EXIT THEN
    2DUP S" IS"      COMPARE 0= IF 2DROP C-IS      EXIT THEN
    2DUP S" '"       COMPARE 0= IF 2DROP C-TICK    EXIT THEN
    2DUP S" [']"     COMPARE 0= IF 2DROP C-TICK    EXIT THEN
    2DUP S" ACTION-OF" COMPARE 0= IF 2DROP C-ACTION-OF EXIT THEN
    2DUP S" BASE"    COMPARE 0= IF 2DROP
        NEXT-TOK 2DUP S" !" COMPARE 0= IF 2DROP
            \ n BASE ! — store at runtime, and fold a known literal
            \ into the compile-time parse radix
            EMIT-FBASE-ADDR
            S" ldw r2, r28, 0" ALINE  S" addi r28, r28, 4" ALINE
            S" stw r1, r2, 0" ALINE
            ll-prev @ in-def @ 0= AND IF ll-val @ fc-base ! THEN
        ELSE
            DUP 0<> IF 2DUP PUSHBACK THEN 2DROP
            P-BASE
        THEN EXIT THEN
    2DUP S" HEX"     COMPARE 0= IF 2DROP 16 C-RADIX EXIT THEN
    2DUP S" DECIMAL" COMPARE 0= IF 2DROP 10 C-RADIX EXIT THEN
    2DUP S" TUBE-INIT"    COMPARE 0= IF 2DROP P-TUBE-INIT    EXIT THEN
    2DUP S" TUBE-OPEN"    COMPARE 0= IF 2DROP P-TUBE-OPEN    EXIT THEN
    2DUP S" TUBE-CLOSE"   COMPARE 0= IF 2DROP P-TUBE-CLOSE   EXIT THEN
    2DUP S" TUBE-PRESENT" COMPARE 0= IF 2DROP P-TUBE-PRESENT EXIT THEN
    2DUP S" TUBE-INFO"    COMPARE 0= IF 2DROP P-TUBE-INFO    EXIT THEN
    2DUP S" TUBE-STATUS"  COMPARE 0= IF 2DROP P-TUBE-STATUS  EXIT THEN
    2DUP S" TUBE-KEYS"    COMPARE 0= IF 2DROP P-TUBE-KEYS    EXIT THEN
    2DUP S" MS"           COMPARE 0= IF 2DROP P-MS           EXIT THEN
    2DUP TOK-NUM IF NIP NIP
        DUP ll-val !  TRUE ll-valid !
        EMIT-LIT EXIT THEN
    ." forthc: unknown word: " TYPE CR 1 fc-errors +! ABORT ;

CREATE dn-buf 64 ALLOT  VARIABLE dn-len    \ the name being defined
: COMPILE-DEF
    NEXT-TOK DUP 0= IF S" name expected after :" FC-ERR THEN
    2DUP FIND-WORD IF 2DROP ELSE
    2DUP TOK-NUM IF DROP S" word name is a number" FC-ERR THEN THEN
    2DUP dn-len ! dn-buf dn-len @ CMOVE
    nwords @ >R  1 nwords +!
    R@ cur-id !  TRUE in-def !
    NEWLBL cur-exit !
    S" # : " OUT-STR 2DUP OUT-STR OUT-NL
    R@ EMIT-LABEL
    S" MAIN" COMPARE 0= IF R@ main-id ! TRUE have-main ! THEN
    R> DROP
    EMIT-PROLOGUE
    ctl-sp @ >R
    BEGIN
        NEXT-TOK DUP 0= IF S" missing ;" FC-ERR THEN
        2DUP S" ;CODE" COMPARE 0= IF
            S" ;CODE needs defining words, which forthc does not have" FC-ERR THEN
        2DUP S" ;" COMPARE 0= IF
            2DROP
            ctl-sp @ R> <> IF S" unbalanced structure at ;" FC-ERR THEN
            dn-buf dn-len @ cur-id @ 0 W-ADD  FALSE in-def !
            cur-exit @ EMIT-LBL
            EMIT-EPILOGUE EXIT THEN
        COMPILE-TOK
    AGAIN ;

: EMIT-PREAMBLE
    S" # generated by forthc" RLINE
    S" .text" RLINE
    hosted-mode @ IF
        \ hosted: crt0 calls main; preserve the C callee-saved regs
        \ we repurpose (r27/r28) plus lr, and return 0 to crt0.
        S" .global main" RLINE
        S" main:" RLINE
        S" addi r29, r29, -16" ALINE
        S" stw r29, r31, 0" ALINE
        S" stw r29, r27, 4" ALINE
        S" stw r29, r28, 8" ALINE
        S" lui r28, %hi(fdstack_top)" ALINE
        S" addi r28, r28, %lo(fdstack_top)" ALINE
        S" lui r27, %hi(frstack_top)" ALINE
        S" addi r27, r27, %lo(frstack_top)" ALINE
        S" jal r31, FMAIN" ALINE
        S" ldw r31, r29, 0" ALINE
        S" ldw r27, r29, 4" ALINE
        S" ldw r28, r29, 8" ALINE
        S" addi r29, r29, 16" ALINE
        S" addi r1, r0, 0" ALINE
        S" jalr r0, r31, 0" ALINE
    ELSE
        S" .global _start" RLINE
        S" _start:" RLINE
        S" lui r28, %hi(fdstack_top)" ALINE
        S" addi r28, r28, %lo(fdstack_top)" ALINE
        S" lui r27, %hi(frstack_top)" ALINE
        S" addi r27, r27, %lo(frstack_top)" ALINE
        S" jal r31, FMAIN" ALINE
        S" addi r1, r0, 0" ALINE
        S" halt" ALINE
    THEN
    S" " RLINE
    S" # . : signed number in current FBASE + trailing space, via debug" RLINE
    S" FDOT:" RLINE
    S" ldw r1, r28, 0" ALINE
    S" addi r28, r28, 4" ALINE
    S" lui r5, %hi(FBASE)" ALINE
    S" addi r5, r5, %lo(FBASE)" ALINE
    S" ldw r5, r5, 0" ALINE
    S" bge r1, r0, FDOT_pos" ALINE
    S" addi r2, r0, 45" ALINE
    S" debug r2" ALINE
    S" sub r1, r0, r1" ALINE
    S" FDOT_pos:" RLINE
    S" addi r3, r0, 0" ALINE
    S" FDOT_split:" RLINE
    S" bge r1, r0, FDOT_div" ALINE
    S" # MIN-INT negated is 2^31: no unsigned divide, so halve it (the kernel's way)" RLINE
    S" srli r6, r1, 1" ALINE
    S" div r7, r6, r5" ALINE
    S" rem r4, r6, r5" ALINE
    S" add r7, r7, r7" ALINE
    S" add r4, r4, r4" ALINE
    S" div r6, r4, r5" ALINE
    S" rem r4, r4, r5" ALINE
    S" add r1, r7, r6" ALINE
    S" jal r0, FDOT_push" ALINE
    S" FDOT_div:" RLINE
    S" rem r4, r1, r5" ALINE
    S" div r1, r1, r5" ALINE
    S" FDOT_push:" RLINE
    S" addi r28, r28, -4" ALINE
    S" stw r28, r4, 0" ALINE
    S" addi r3, r3, 1" ALINE
    S" bne r1, r0, FDOT_split" ALINE
    S" FDOT_out:" RLINE
    S" ldw r4, r28, 0" ALINE
    S" addi r28, r28, 4" ALINE
    S" addi r6, r0, 10" ALINE
    S" blt r4, r6, FDOT_dec" ALINE
    S" addi r4, r4, 7" ALINE
    S" FDOT_dec:" RLINE
    S" addi r4, r4, 48" ALINE
    S" debug r4" ALINE
    S" addi r3, r3, -1" ALINE
    S" bne r3, r0, FDOT_out" ALINE
    S" addi r4, r0, 32" ALINE
    S" debug r4" ALINE
    S" jalr r0, r31, 0" ALINE
    S" " RLINE
    S" # FILL ( addr u ch -- )" RLINE
    S" FFILL:" RLINE
    S" ldw r1, r28, 0" ALINE
    S" ldw r2, r28, 4" ALINE
    S" ldw r3, r28, 8" ALINE
    S" addi r28, r28, 12" ALINE
    S" beq r2, r0, FFILL_done" ALINE
    S" FFILL_loop:" RLINE
    S" stb r3, r1, 0" ALINE
    S" addi r3, r3, 1" ALINE
    S" addi r2, r2, -1" ALINE
    S" bne r2, r0, FFILL_loop" ALINE
    S" FFILL_done:" RLINE
    S" jalr r0, r31, 0" ALINE
    S" " RLINE
    S" # UM/MOD ( ud u -- rem quot ), kernel-verbatim shift-subtract" RLINE
    S" FUMMOD:" RLINE
    S" ldw r3, r28, 0" ALINE
    S" ldw r2, r28, 4" ALINE
    S" ldw r1, r28, 8" ALINE
    S" addi r4, r0, 32" ALINE
    S" addi r6, r0, 31" ALINE
    S" FUMMOD_loop:" RLINE
    S" srl r5, r1, r6" ALINE
    S" add r1, r1, r1" ALINE
    S" add r2, r2, r2" ALINE
    S" add r2, r2, r5" ALINE
    S" sltu r7, r2, r3" ALINE
    S" bne r7, r0, FUMMOD_skip" ALINE
    S" sub r2, r2, r3" ALINE
    S" addi r1, r1, 1" ALINE
    S" FUMMOD_skip:" RLINE
    S" addi r4, r4, -1" ALINE
    S" bne r4, r0, FUMMOD_loop" ALINE
    S" addi r28, r28, 4" ALINE
    S" stw r28, r1, 0" ALINE
    S" stw r28, r2, 4" ALINE
    S" jalr r0, r31, 0" ALINE
    S" " RLINE ;

\ --- top-level (compile-time) words: forthc's own stack is the
\ --- metacompiler's interpretation stack -----------------------------
: TOP-NAME ( -- addr u )   \ read + validate a definition name
    NEXT-TOK DUP 0= IF S" name expected" FC-ERR THEN
    2DUP FIND-WORD IF 2DROP EXIT THEN
    2DUP TOK-NUM IF DROP S" name is a number" FC-ERR THEN ;

: TOP-CREATE
    TOP-NAME
    ndat @ >R
    R@ 1 W-ADD  1 ndat +!
    S" FD" DAT-STR R> DAT-NUM 58 DAT-CHAR DAT-NL ;

: TOP-ALLOT ( n -- )  S" .space " DAT-STR DAT-NUM DAT-NL ;
: TOP-COMMA ( n -- )  S" .word "  DAT-STR DAT-NUM DAT-NL ;
: TOP-CCOMMA ( n -- ) S" .byte "  DAT-STR DAT-NUM DAT-NL ;
: TOP-VARIABLE  TOP-CREATE 4 TOP-ALLOT ;
: TOP-2VARIABLE TOP-CREATE 8 TOP-ALLOT ;
: TOP-CONST ( n -- )  TOP-NAME ROT 2 W-ADD ;
VARIABLE tc-init  VARIABLE tc-kind  VARIABLE tc-hi
: TOP-CELL ( init kind -- )   \ VALUE / DEFER share an initialized cell
    tc-kind !  tc-init !
    TOP-NAME                          ( a u )
    ndat @ >R
    R@ tc-kind @ W-ADD  1 ndat +!
    S" FD" DAT-STR R> DAT-NUM 58 DAT-CHAR DAT-NL
    S" .word " DAT-STR tc-init @ DAT-NUM DAT-NL ;
: TOP-VALUE ( n -- ) 3 TOP-CELL ;
: TOP-DEFER  0 4 TOP-CELL ;
: TOP-2CONST ( lo hi -- )
    tc-hi !  5 TOP-CELL               \ lo in the first cell
    S" .word " DAT-STR tc-hi @ DAT-NUM DAT-NL ;

\ pending compile-time numbers at top level: consumed by ALLOT /
\ CONSTANT / VALUE / , / C, / 2CONSTANT, else flushed into the
\ implicit MAIN as literals, in source order.
CREATE pnum 32 ALLOT   VARIABLE pnum-n
: PNUM-FLUSH
    pnum-n @ 0 ?DO
        pnum I 4 * + @ DUP ll-val ! TRUE ll-valid !
        >MAINB EMIT-LIT >CODE
    LOOP 0 pnum-n ! ;
: PNUM-PUSH ( n -- )
    pnum-n @ 8 >= IF PNUM-FLUSH THEN
    pnum pnum-n @ 4 * + !  1 pnum-n +! ;
: PNUM-POP ( -- n )
    pnum-n @ 0= IF S" compile-time value expected" FC-ERR THEN
    -1 pnum-n +!  pnum pnum-n @ 4 * + @ ;

: EMIT-POSTAMBLE
    S" .data" RLINE
    S" FBASE: .word 10" RLINE
    dat-len @ 0<> IF
        dat-buf dat-len @ OUT-STR THEN
    S" .bss" RLINE
    S" fdstack: .space 16384" RLINE
    S" fdstack_top:" RLINE
    S" frstack: .space 16384" RLINE
    S" frstack_top:" RLINE
    S" fpad: .space 4" RLINE ;

\ CODE name ... END-CODE: the kernel prelude's assembler, run here on
\ the body's tokens (numbers in the current radix, then the ASSEMBLER
\ word list), assembles into code-buf; the words go out as .word lines
\ under the word's label, called like any colon word (jal r31) and
\ returning by NEXT, (jalr r0, r31, 0).
4096 CONSTANT CODE-MAX
CREATE code-buf CODE-MAX CELLS ALLOT   VARIABLE code-len
: FC-ASM, ( x -- )
    code-len @ CODE-MAX >= IF S" code word too long" FC-ERR THEN
    code-buf code-len @ CELLS + !  1 code-len +! ;
: FC-ASM-HERE ( -- addr )  code-buf code-len @ CELLS + ;
: CODE-TOK ( addr u -- )   \ one token of a CODE body
    2DUP TOK-NUM IF NIP NIP EXIT THEN
    2DUP (ASSEMBLER-WID) SEARCH-WORDLIST 0= IF
        S" not an assembler word in CODE" FC-ERR THEN
    NIP NIP ['] EXECUTE CATCH IF S" bad operand in CODE" FC-ERR THEN ;
: COMPILE-CODE
    TOP-NAME  2DUP dn-len ! dn-buf dn-len @ CMOVE
    nwords @ >R  1 nwords +!
    S" # CODE " OUT-STR OUT-STR OUT-NL
    R@ EMIT-LABEL
    0 code-len !
    ['] FC-ASM, IS (ASM,)  ['] FC-ASM-HERE IS (ASM-HERE)
    BEGIN
        NEXT-TOK DUP 0= IF S" missing END-CODE" FC-ERR THEN
        2DUP S" END-CODE" COMPARE WHILE
        CODE-TOK
    REPEAT 2DROP
    dn-buf dn-len @ R> 0 W-ADD
    ['] , IS (ASM,)  ['] HERE IS (ASM-HERE)
    code-len @ 0 ?DO
        S"     .word " OUT-STR code-buf I CELLS + @ OUT-SNUM OUT-NL
    LOOP ;

: FORTHC ( src-addr src-u out-addr out-u -- )
    2>R
    0 fc-errors !  FALSE have-main !  0 out-len !
    0 wt-len !  0 nwords !  0 nlabels !  0 ctl-sp !
    0 dat-len !  0 ndat !  10 fc-base !
    0 main-len !  0 pb-valid !  FALSE in-def !  >CODE
    LOAD-SOURCE
    EMIT-PREAMBLE
    0 pnum-n !
    BEGIN
        NEXT-TOK DUP 0<> WHILE
        2DUP S" :"         COMPARE 0= IF 2DROP PNUM-FLUSH COMPILE-DEF ELSE
        2DUP S" CODE"      COMPARE 0= IF 2DROP PNUM-FLUSH COMPILE-CODE ELSE
        2DUP S" CREATE"    COMPARE 0= IF 2DROP TOP-CREATE            ELSE
        2DUP S" VARIABLE"  COMPARE 0= IF 2DROP TOP-VARIABLE          ELSE
        2DUP S" 2VARIABLE" COMPARE 0= IF 2DROP TOP-2VARIABLE         ELSE
        2DUP S" CONSTANT"  COMPARE 0= IF 2DROP PNUM-POP TOP-CONST    ELSE
        2DUP S" 2CONSTANT" COMPARE 0= IF 2DROP
            PNUM-POP PNUM-POP SWAP TOP-2CONST                        ELSE
        2DUP S" VALUE"     COMPARE 0= IF 2DROP PNUM-POP TOP-VALUE    ELSE
        2DUP S" DEFER"     COMPARE 0= IF 2DROP TOP-DEFER             ELSE
        2DUP S" ALLOT"     COMPARE 0= IF 2DROP PNUM-POP TOP-ALLOT    ELSE
        2DUP S" ,"         COMPARE 0= IF 2DROP PNUM-POP TOP-COMMA    ELSE
        2DUP S" C,"        COMPARE 0= IF 2DROP PNUM-POP TOP-CCOMMA   ELSE
        2DUP S" BYE"       COMPARE 0= IF 2DROP PNUM-FLUSH
            inp-len @ ipos ! ( the kernel reads no further )          ELSE
        2DUP S" HEX"       COMPARE 0= IF 2DROP
            PNUM-FLUSH >MAINB 16 C-RADIX >CODE                       ELSE
        2DUP S" DECIMAL"   COMPARE 0= IF 2DROP
            PNUM-FLUSH >MAINB 10 C-RADIX >CODE                       ELSE
        \ a number, or a constant, is a compile-time value
        2DUP FIND-WORD IF 2 = IF TRUE ELSE DROP FALSE THEN
        ELSE 2DUP TOK-NUM THEN
        IF NIP NIP PNUM-PUSH ELSE
            \ any other word: a top-level statement for the implicit
            \ MAIN; pending numbers precede it in source order
            PNUM-FLUSH
            >MAINB COMPILE-TOK >CODE
        THEN THEN THEN THEN THEN THEN THEN THEN THEN THEN THEN THEN
        THEN THEN THEN THEN
    REPEAT 2DROP
    PNUM-FLUSH
    main-len @ 0<> have-main @ OR 0= IF S" no MAIN defined" FC-ERR THEN
    S" # entry: top-level statements, then MAIN if defined" RLINE
    S" FMAIN:" RLINE
    EMIT-PROLOGUE
    main-buf main-len @ OUT-STR
    have-main @ IF main-id @ EMIT-CALL THEN
    EMIT-EPILOGUE
    EMIT-POSTAMBLE
    2R> WRITE-OUTPUT
    ." forthc: " nwords @ . ." words, " out-len @ . ." bytes of assembly" CR ;
