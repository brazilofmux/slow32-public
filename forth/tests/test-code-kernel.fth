\ CODE and the assembler where only the kernel has them: ;CODE, floating
\ point, the interpreter's refusals, SEE, ASSEMBLER and EDITOR
\ ;CODE: the child's xt is in W, its body at W+8
: KONST CREATE , ;CODE  R1 W 8 LDW,  DSP DSP -4 ADDI,  DSP R1 0 STW,  NEXT, END-CODE
42 KONST K42  -7 KONST KM7  K42 . KM7 . CR
\ a double through FMUL.D and FSQRT.D: (r2,r3) and (r4,r5)
CODE DSQRT2 ( lo hi -- lo' hi' )  R2 DSP 4 LDW,  R3 DSP 0 LDW,
  R4 R2 R2 FADD.D,  R4 R4 R0 FSQRT.D,  DSP R4 4 STW,  DSP R5 0 STW,  NEXT, END-CODE
CREATE FB 2 CELLS ALLOT  8E0 FB F!  FB 2@ SWAP DSQRT2 SWAP FB 2!  FB F@ F. CR
\ single precision and the conversions
CODE I>S>I ( n -- n' ) R1 DSP 0 LDW, R2 R1 R0 FCVT.S.W, R2 R2 R2 FADD.S, R1 R2 R0 FCVT.W.S,
  DSP R1 0 STW, NEXT, END-CODE
21 I>S>I . -3 I>S>I . CR
\ an opcode the machine lacks is -21; an immediate out of range is -24
CODE BAD $7E ,  NEXT, END-CODE  ' BAD CATCH . CR
: TRY ( -- n ) [ ALSO ASSEMBLER ] R1 R1 5000 ADDI, [ PREVIOUS ] ;
' TRY CATCH . DEPTH . CR
\ DIV and REM never trap (docs/SPEC.md 4.1)
CODE DIVREM ( a b -- q r ) R1 DSP 4 LDW, R2 DSP 0 LDW, R3 R1 R2 DIV, R4 R1 R2 REM,
  DSP R3 4 STW, DSP R4 0 STW, NEXT, END-CODE
7 2 DIVREM . . 7 0 DIVREM . . -7 2 DIVREM . . CR
\ SEE, the search order, END-CODE leaving the order as it was
SEE KONST SEE K42  GET-ORDER NIP . CR
\ ASSEMBLER and EDITOR replace the first word list, as ONLY's sibling words do
ALSO ASSEMBLER GET-ORDER SWAP (ASSEMBLER-WID) = . . DROP PREVIOUS
ALSO EDITOR GET-ORDER SWAP (EDITOR-WID) = . . DROP PREVIOUS
GET-ORDER . FORTH-WORDLIST = . CR
