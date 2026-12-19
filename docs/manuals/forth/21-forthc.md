# forthc, the Native Compiler

forthc compiles a Forth program to a SLOW-32 executable.  The kernel
is where a program is written, a word at a time at the `ok>` prompt;
forthc is how it is shipped.  It reads the whole program, and writes
it out as machine code: no dictionary, no interpreter and no kernel
go with it, only the program.

It is a Forth program itself, `forthc/forthc.fth`, run by the kernel,
and it writes assembly text, which the assembler and linker make into
a `.s32x`.  Nothing here is the standard's: the standard describes a
system that can always compile more, and a compiled program cannot.

## How it compiles

A colon definition becomes a subroutine, called with `jal`, and a
primitive such as `DUP` or `+` is written out in place, the same few
instructions the kernel's own primitive is made of.  `IF`, `BEGIN`
and `DO` become branches.  What is left is ordinary machine code,
which every engine runs well and the binary translator best: the
kernel spends most of its time going from one word to the next, and
a compiled program does not go at all.  On the benchmark in
`forthc/tests/bench.fth` a compiled program runs in about a third of
the kernel's time, and as fast as gforth's native code.

The registers are the kernel's: the data stack in r28, the return
stack in r27, both growing down, a cell each.  A loop keeps its index
and limit on the return stack as the kernel does, so `I`, `J`, `>R`
and `R>` mean what they mean there.

## Running it

```
bash forthc/compile.sh prog.fth prog.s32x
tools/emulator/slow32-fast prog.s32x
```

`compile.sh` puts `forthc/prelude-fc.fth` before the program (it
makes `prog.full.fth` of the two), runs forthc on the kernel to make
`prog.s`, and assembles and links that.  In the `slow32:forth` image
the same script is `s32forthc`:

```
podman run --rm -v $(pwd):/data slow32:forth s32forthc prog.fth
podman run --rm -v $(pwd):/data slow32:forth s32run prog.s32x
```

A program forthc cannot compile is refused with a line that begins
`forthc:` and says why, and the script's exit status is 1.

A compiled program writes with `debug`, a character at a time, to
standard output.  It has no input, ends with exit status 0 and needs
nothing linked with it.  `--hosted` links it with the C library
instead, for the words that need the host's services (below).

## A program

A program is a kernel source file: definitions, and statements
between them, which the kernel would run as it read them.  forthc
gathers those statements, in order, into the program's start; then,
if the program defines `MAIN`, it calls `MAIN`.

```{.forth .forthc .run}
: SQUARE ( n -- n*n )  DUP * ;
: SQUARES ( n -- )  1+ 1 DO I SQUARE . LOOP ;
5 SQUARES CR
```

```{.output}
1 4 9 16 25 
```

So most programs that run under the kernel compile as they are, and
print the same; this is how forthc is tested (the last section).  A
program written for forthc alone can put its work in `MAIN`:

```{.forth .forthc .run .unlike}
: MAIN  ." Hello from forthc" CR ;
```

```{.output}
Hello from forthc
```

(gforth, reading the same file, defines `MAIN` and never calls it.)

## What it compiles

Written out in place, as the kernel's primitives are:

```
DUP DROP SWAP OVER  >R R> R@ 2>R 2R> 2R@  DEPTH PICK
+ - * / MOD /MOD 1+ 1- 2/ AND OR XOR LSHIFT RSHIFT
= <> < > <= >= U< 0= 0< 0<>
@ ! C@ C! 2@ 2!  S>D D+ D- UM* M*  EXECUTE
EMIT CR  I J UNLOOP LEAVE EXIT RECURSE
```

`.`, `FILL` and `UM/MOD` are subroutines forthc writes into every
program.  The words of `prelude-fc.fth` are Forth, compiled with the
program; most are the kernel prelude's own definitions:

```
NIP TUCK ROT -ROT 2DUP 2DROP 2SWAP 2OVER ?DUP
NEGATE INVERT ABS MIN MAX 2* 0> U> WITHIN TRUE FALSE BL
CELLS CELL+ CHARS CHAR+ ALIGNED +!
D>S DNEGATE DABS D0= D0< D= D< M+
MU/MOD SM/REM FM/MOD */MOD */
CMOVE CMOVE> /STRING COMPARE PLACE -TRAILING SEARCH
SPACE SPACES TYPE COUNT ERASE BLANK
<# HOLD # #S SIGN #> D. U. D.R .R U.R
```

The structures are `IF ELSE THEN`, `BEGIN AGAIN`, `BEGIN UNTIL`,
`BEGIN WHILE REPEAT`, `DO ?DO LOOP +LOOP` and `CASE OF ENDOF
ENDCASE`.  `S" text"` and `." text"` hold up to 255 characters;
`."` types with the first `TYPE` there is, the prelude's, as the
kernel's `."` does whatever `TYPE` means later.

At the top of the program:

| Word | |
|---|---|
| `:` `;` | a definition |
| `CREATE` `ALLOT` `,` `C,` | data, in the program's data section |
| `VARIABLE` `2VARIABLE` | a cell, two cells |
| `CONSTANT` `2CONSTANT` | a number, two |
| `VALUE` `TO` | a value |
| `DEFER` `IS` `ACTION-OF` `'` `[']` | a deferred word, and what it runs |
| `HEX` `DECIMAL` `BASE` | the radix (below) |
| `CODE` `END-CODE` | a word in machine code (below) |
| `BYE` | the end of the program |

```{.forth .forthc .run}
100 CONSTANT LIMIT
CREATE PRIMES LIMIT ALLOT    \ PRIMES I + C@ is 0 for a prime
: SIFT ( -- )
  PRIMES LIMIT ERASE
  LIMIT 2 DO
    PRIMES I + C@ 0=  I DUP * LIMIT <  AND IF
      LIMIT I DUP * DO 1 PRIMES I + C! J +LOOP
    THEN
  LOOP ;
: .PRIMES ( -- )  LIMIT 2 DO PRIMES I + C@ 0= IF I . THEN LOOP ;
SIFT .PRIMES CR
```

```{.output}
2 3 5 7 11 13 17 19 23 29 31 37 41 43 47 53 59 61 67 71 73 79 83 89 97 
```

What `ALLOT`, `,`, `C,`, `CONSTANT`, `2CONSTANT` and `VALUE` take
must be known as forthc reads the program: a number, or a constant,
written just before.  `10 CELLS ALLOT` is refused, `CELLS` being a
word run only when the program runs; `40 ALLOT` is what it means.

A deferred word holds the address of a subroutine, and `'` gives one:

```{.forth .forthc .run}
DEFER GREET
: HELLO ." hello" ;   : HOWDY ." howdy" ;
' HELLO IS GREET  GREET SPACE
' HOWDY IS GREET  GREET CR
```

```{.output}
hello howdy
```

## The radix

forthc reads numbers in the radix the kernel would read them in.
`HEX` and `DECIMAL`, and `n BASE !` with a number, written at the top
of the program, change it from there on, and change `BASE` when the
program runs.  Written in a definition they change `BASE` when the
word runs, and the rest of the definition is read as before:

```{.forth .forthc .run}
: .HEX ( n -- )  HEX . DECIMAL ;
255 .HEX 255 . CR
HEX FF DECIMAL . CR
```

```{.output}
FF 255 
255 
```

That is also how the kernel reads it.  Where the two part is a word
of the program's own, run at the top, that changes `BASE`: the kernel
reads the numbers after it in the new radix, and forthc, which does
not run the program, in the old.  Change the radix with `HEX`,
`DECIMAL` or `n BASE !` written at the top.

## Names

A name defined again means the new definition from then on, as in
the kernel; uses before it keep the old.  A name of the program's own
comes before forthc's words and before a number, so a program may
have its own `.`, or a word named `ADD` that `HEX` does not make a
number.  A definition cannot call itself by name, as in the kernel:
`RECURSE` does that.

## CODE

`CODE` and `END-CODE` assemble a word of SLOW-32 instructions with
the kernel prelude's assembler, the one chapter 19 describes, and it
is called as a colon definition is.  `NEXT,` returns from it.  `;CODE`
is refused, forthc having no defining words.

```{.forth .forthc .run .unlike}
CODE MY+ ( a b -- a+b )
  R1 DSP 0 LDW,  R2 DSP 4 LDW,  DSP DSP 4 ADDI,
  R1 R1 R2 ADD,  DSP R1 0 STW,  NEXT,
END-CODE
3 4 MY+ . CR
```

```{.output}
7 
```

(gforth's assembler is for the machine gforth runs on.)

## Hosted programs

`compile.sh --hosted` links the program with `crt0` and the C library
and gives it the host's services, for the kernel's tube words of
chapter 20 (`TUBE-INIT`, `TUBE-OPEN`, `TUBE-CLOSE`, `TUBE-PRESENT`,
`TUBE-INFO`, `TUBE-STATUS`, `TUBE-KEYS`) and `MS`.  Without it they
are refused.  `forthc/demo` is the ship of chapter 20, compiled:
`demo/build.sh` makes `demo/ship.s32x`, and
`forthc/tests/run-tube-frames.sh` holds its pictures to the kernel's.

## What it does not compile

Nothing that needs the dictionary or the interpreter when the program
runs: `IMMEDIATE`, `POSTPONE`, `[` `]`, `LITERAL`, `DOES>` (and
`CREATE` in a definition), `EVALUATE`, `FIND`, `WORD`, `PARSE`, word
lists.  Nor input (`KEY`, `ACCEPT`), files, blocks, `CATCH` and
`THROW`, `ABORT`, `ALLOCATE`, locals or floating point.  A word
forthc does not have is refused by name:

```{.forth .forthc .refuse expect="unknown word: CREATE"}
: CONST ( n "name" -- )  CREATE , DOES> @ ;
```

The kernel reads numbers with a prefix (`$FF`, `#10`, `'A'`) and
doubles (`1.`); forthc reads neither, and refuses them as words.
Nor `CHAR` and `[CHAR]`: write the number.

## Where it differs from the kernel

What the standard leaves open forthc does in its own way, as the
machine does it, with no checks:

- Division by zero gives what the machine's `div` and `rem` give
  (`5 0 /` is -1), and `UM/MOD` by zero a number too; the kernel
  stops with -10.
- The stacks are 4,096 cells each.  Going past either end is not
  caught: the data stack runs into the program's data, and the
  return stack into the data stack.  A program that overflows may
  end with a fault or go on wrong.
- `BYE` at the top ends the program as the kernel's does; in a
  definition it is refused.

## How it is tested

`forthc/tests/run-tests.sh` compiles the programs in `forthc/tests`
and runs each on three engines, which must print the same bytes and
what its `.expected` file says.  `forthc/tests/run-differential.sh`
compiles every test of the kernel's own suite that forthc can, and
runs each both ways, interpreted by the kernel and compiled: the two
must print the same, byte for byte.  The kernel is the oracle; the
tests forthc cannot compile, because they use the interpreter, are
named with the word that stopped them.
