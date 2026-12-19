# Tools and the Assembler

The Programming-Tools word set (15) is complete: words for looking at
the system, conditional compilation, the control-flow stack, and an
assembler for SLOW-32 itself.

## Looking

| Word | Stack | |
|---|---|---|
| `.S` | ( -- ) | the stack, without changing it (chapter 4) |
| `?` | ( a-addr -- ) | the cell there, as `.` writes it |
| `DUMP` | ( addr u -- ) | u characters, 16 to a line, in hexadecimal and as text |
| `WORDS` | ( -- ) | the names in the first word list of the search order |
| `SEE` | ( "name" -- ) | a definition, read back |

`SEE` reads a colon definition back from its compiled form, and so
shows what the compiler made of it, not the text: control structures
come back as the branches they compile to (`0BRANCH >6` goes to cell
6 of the definition, counting from 0, a number and a branch's target
taking a cell each), `."` as `S" ..." TYPE`, a name ticked with
`[']` as the number its execution token is, and locals as the words
that keep them.  A word made by `CREATE`, `CONSTANT` or `VARIABLE`
is shown as such; a word of the kernel's is "code".

```{.forth .run .unlike}
: CUBE ( n -- n3 )  DUP DUP * * ;
: CUBES ( n -- )  0 ?DO I CUBE . LOOP ;
SEE CUBE
SEE CUBES
```

```{.output}
: CUBE DUP DUP * * ;
: CUBES 0 (?DO) >9 I CUBE . (LOOP) >4 ;
```

(gforth's `SEE` writes the source back as text, and its own way.)

`DUMP` writes the address, then the characters in hexadecimal, then
the same characters, with those that are not printable as `.`.

## Conditional compilation

| Word | Stack |
|---|---|
| `[IF]` | ( flag -- ), interpreted or compiled |
| `[ELSE]` `[THEN]` | ( -- ) |
| `[DEFINED]` `[UNDEFINED]` | ( "name" -- flag ) |

`[IF]` with a false flag passes over the text up to its `[ELSE]` or
`[THEN]`, line after line; `[IF]`s inside it nest.  It passes over by
words, as `WORD` takes them, and knows nothing of comments or
strings: a `[THEN]` inside `( ... )` ends it all the same.

```{.forth .run}
[UNDEFINED] SQUARE [IF]
  : SQUARE ( n -- n2 )  DUP * ;
[THEN]
[DEFINED] FSQRT [IF]
  : HYPOT ( F: a b -- c )  FDUP F* FSWAP FDUP F* F+ FSQRT ;
  3E 4E HYPOT F. CR
[ELSE]
  .( no floating point ) CR
[THEN]
7 SQUARE . CR
```

```{.output}
5. 
49 
```

## The control-flow stack

A definition's `IF`, `BEGIN`, `WHILE` and the rest keep their places
on a control-flow stack while it is compiled, which here is a stack of
its own, checked (chapter 7).  Three words reach it:

| Word | Stack | |
|---|---|---|
| `AHEAD` | ( C: -- orig ) | a branch always taken, resolved by `THEN` |
| `CS-PICK` | ( C: destu ... orig0\|dest0 -- ... ) ( u -- ) | copy the uth item |
| `CS-ROLL` | ( C: ... -- ... ) ( u -- ) | roll it to the top |

With them a program builds control structures of its own.  A loop
with its test in the middle, and a second way out:

```{.forth .run}
: COUNTDOWN ( n -- )
  BEGIN DUP WHILE 1- [ 0 CS-PICK ] DUP 5 = UNTIL ." five " REPEAT DROP ;
10 COUNTDOWN CR
```

```{.output}
five 
```

## Other words

| Word | Stack | |
|---|---|---|
| `SYNONYM` | ( "newname" "oldname" -- ) | another name for a word, immediate if it is |
| `N>R` `NR>` | ( i*x n -- ), ( -- i*x n ) | n cells and the count to the return stack, and back |
| `NAME>STRING` `NAME>INTERPRET` `NAME>COMPILE` | | from a name token (`TRAVERSE-WORDLIST` gives them) |
| `TRAVERSE-WORDLIST` | ( i*x xt wid -- j*x ) | call xt ( nt -- flag ) on each name, until it gives false |
| `FORGET` | ( "name" -- ) | take the name and all after it away; `MARKER` is better (chapter 6) |
| `STATE` | ( -- a-addr ) | true while compiling |
| `BYE` | ( -- ) | end the program (chapter 2) |
| `EDITOR` | ( -- ) | make the editor's word list first; it is empty |

```{.forth .run .unlike}
: .NAME ( nt -- true )  NAME>STRING TYPE SPACE TRUE ;
WORDLIST CONSTANT FRUIT
FRUIT SET-CURRENT  : APPLE ;  : PEAR ;  FORTH-WORDLIST SET-CURRENT
' .NAME FRUIT TRAVERSE-WORDLIST CR
```

```{.output}
PEAR APPLE 
```

(gforth 0.7.3 has no `TRAVERSE-WORDLIST`, `SYNONYM` or `N>R`.)  Names
come newest first, and as the dictionary keeps them, uppercased.

## CODE and the assembler

`CODE` ( "name" -- ) begins a word made of SLOW-32 instructions, and
puts the `ASSEMBLER` word list first in the search order; `END-CODE`
takes it away again.  `;CODE`, in a defining word, ends its
definition and begins the code its children run, as `DOES>` begins
Forth.

The assembler is postfix: the operands in the order assembly text
gives them, then the mnemonic with a comma.  `R1 DSP 0 LDW,` is
`ldw r1, r28, 0`; a store names its base first, `DSP R1 0 STW,` for
`stw r28, r1, 0`.  Registers are `R0` to `R31`, and `W` (r25), `IP`
(r26), `RSP` (r27), `DSP` (r28) and `LR` (r31) by the names the kernel
gives them.  Every instruction of the machine (docs/SPEC.md) has its
word: `ADD,` `ADDI,` `LDW,` `STW,` `BEQ,` `JAL,` `JALR,` `LUI,`, the
compare and floating-point instructions, and so on.

The data stack is in memory at `DSP`, the top first, growing down a
cell at a time.  A code word may use any register but r25 to r30,
which it must leave as it found them (or, for `DSP`, as the stack it
leaves), and it ends with `NEXT,`.

Branches take an address; structured words make most of them
needless.  `IF,` `UNTIL,` and `WHILE,` take two registers and a
condition, `EQ` `NE` `LT` `GE` `LTU` or `GEU`, and do what follows
when the condition holds; `ELSE,` `THEN,` `BEGIN,` `AGAIN,` and
`REPEAT,` are as in Forth.

```{.forth .run .unlike}
CODE MY+ ( a b -- a+b )
  R1 DSP 0 LDW,  R2 DSP 4 LDW,  DSP DSP 4 ADDI,
  R1 R1 R2 ADD,  DSP R1 0 STW,  NEXT,
END-CODE
CODE TRIANGLE ( n -- 0+1+...+n )
  R1 DSP 0 LDW,  R2 R0 0 ADDI,
  BEGIN,  R1 R0 NE WHILE,  R2 R2 R1 ADD,  R1 R1 -1 ADDI,  REPEAT,
  DSP R2 0 STW,  NEXT,
END-CODE
3 4 MY+ .  100 TRIANGLE . CR
```

```{.output}
7 5050 
```

SLOW-32 runs instructions only from its code region, which no program
may write (docs/SPEC.md 6.3), so the kernel cannot jump to the
instructions a `CODE` word lays down in data space.  It runs them with
an interpreter of its own, each instruction done by the same
instruction of the machine: the answers are the machine's, at some
cost in speed.  An instruction the machine lacks is error -21.  forthc
(chapter 21) assembles the same words into its program, where they run
as they are.
