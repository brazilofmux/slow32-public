# Introduction

## The language

Forth was invented by Charles Moore.  The Forth Standards Team
published standards for it in 1979 and 1983, ANSI published ANS Forth
in 1994 (ISO took it in 1997), and the Forth 200x committee carried
that on as Forth 2012, which this system follows.  A Forth is small at
its center and grows by what is defined in it.  What it has:

- **Two stacks.**  Words take their arguments from the data stack and
  leave their results there; the return stack holds where a word goes
  back to, and loop counters, and whatever a definition puts there for
  a while.  There are no named arguments unless a definition asks for
  them (chapter 16).
- **Words and a dictionary.**  Everything is a word, found by its name
  in the dictionary: `+`, `IF`, `:` itself.  A word is defined with `:`
  and `;`, and is then used exactly as the words it was made from.
- **A text interpreter** that reads a word at a time: it runs each word
  it finds, takes what it does not find as a number, and while a
  definition is being made compiles the words instead of running them.
  A word may be marked to run even then, which is how `IF` and `LOOP`
  are made, and how a program adds control structures of its own.
- **Defining words.**  `CREATE` and `DOES>` make words that make words,
  each with data of its own and a behaviour shared among them.
- **Word sets.**  The standard is in parts: the Core, and optional word
  sets for double numbers, exceptions, files, blocks, floating point,
  locals, memory allocation, the search order, strings, extended
  characters and programming tools.  SLOW-32 Forth has every one of
  them, with its extensions.

There are no types: a cell on the stack is a number, an address, a
character or a flag as the word that takes it decides.

## A first program

```{.forth .run}
\ factorials, a defining word, and an error caught
: FACT ( n -- n! )  DUP 2 < IF DROP 1 ELSE DUP 1- RECURSE * THEN ;
: FACTS ( n -- )  1+ 1 DO I 2 .R I FACT 10 .R CR LOOP ;
10 FACTS

: ARRAY ( n "name" -- )
  CREATE CELLS ALLOT  DOES> ( i -- a-addr ) SWAP CELLS + ;
10 ARRAY SQUARES
: FILL-SQUARES ( -- )  10 0 DO I I * I SQUARES ! LOOP ;
FILL-SQUARES  7 SQUARES @ . CR

: SAFE/ ( n1 n2 -- n3 )  ['] / CATCH IF 2DROP 0 THEN ;
7 2 SAFE/ .  7 0 SAFE/ . CR
2E0 FSQRT F. CR
```

```{.output}
 1         1
 2         2
 3         6
 4        24
 5       120
 6       720
 7      5040
 8     40320
 9    362880
10   3628800
49 
3 0 
1.4142135623731 
```

`FACT` calls itself by `RECURSE`, since a definition cannot find its
own name until it is finished.  `FACTS` counts with `DO` and `LOOP`,
and prints each number right-aligned with `.R`.  `ARRAY` is a defining
word: `10 ARRAY SQUARES` runs the part before `DOES>`, making a word
`SQUARES` with ten cells of its own, and `SQUARES` then runs the part
after it, which turns an index into the address of a cell.  `SAFE/`
divides through `CATCH`: dividing by zero `THROW`s -10, the standard's
code for it, which `CATCH` returns in place of the quotient.  `F.`
prints a floating-point number, at fifteen digits.

## The kernel

The kernel is the program that runs Forth: `forth/kernel.s`, some
8,000 lines of SLOW-32 assembly language, and `forth/prelude.fth`,
some 1,500 lines of Forth it reads as it starts.  The kernel has the
text interpreter, the dictionary, and the words that must be quick or
must touch the machine; the prelude defines the rest of the language
in Forth, about 700 words in all.  The kernel is indirect-threaded: a
definition is a list of the addresses of the words it uses, and each
word's first cell holds the address of the machine code that runs it.

It is also where SLOW-32's self-hosted toolchain begins.  The
assembler, linker and first C compiler of `selfhost/` are Forth
programs the kernel runs; that assembler assembles the kernel's own
source, and the kernel so made assembles the same kernel again.

```
s32forth                   # an interactive session
s32forth prog.fth          # prog.fth, then the session
```

`s32forth` starts the kernel with the prelude loaded, on the
`slow32-fast` engine; the container `slow32:forth` has it, as
`podman run -it slow32:forth s32forth`.  Chapter 2 says how it is run,
and what it does with its files and its input.

## forthc

forthc compiles a Forth program into a SLOW-32 executable of its own,
with no kernel and no interpreter in it: each definition becomes
machine code that calls the words it uses.  It takes a closed world:
the whole program at once, defined before it is run, without words
that run at compile time.  What it takes runs three or four times as
fast as under the kernel.

```
s32forthc prog.fth prog.s32x
s32run prog.s32x
```

Chapter 21 says what forthc takes.

## What SLOW-32 changes

Nothing in a program's text that keeps to the standard.  What is left
to the implementation is listed in appendix B, and among it:

- **Cells** are 32 bits, two's complement: a single number is from
  -2147483648 to 2147483647, a double number 64 bits.  An address unit
  is a byte, a character is a byte, and memory is little-endian.
- **Division** is symmetric: `/` and `MOD` truncate toward zero, as
  the machine's divide does, and `FM/MOD` is there for the floored kind.
  A zero divisor `THROW`s -10, and a quotient too large for its cell
  -11 (chapter 4).
- **Floating-point numbers** are IEEE 754 doubles on a stack of their
  own, 1,024 deep (chapter 17).
- **Names** are found in either case, and are at most 31 characters: a
  definition with a longer one is refused (chapter 3).
- **Text** is bytes; the Extended-Character words read and write it as
  UTF-8 (chapter 18).
- **Code words.**  `CODE` assembles SLOW-32 instructions, but a SLOW-32
  program cannot run instructions it has just written, so the kernel
  interprets them; forthc makes them real instructions (chapter 19).

## How it is tested

The kernel passes Gerry Jackson's Forth 2012 test suite, which carries
on John Hayes's tests of the Core, in every word set, with its
floating-point tests and the paranoia program, which looks for flaws
in floating-point arithmetic and finds none.  It passes the copy of the
Core tests that gforth ships as well, and its own tests.  forthc's
programs are held to the kernel: each test that forthc can compile must
print the same bytes compiled as interpreted.  The self-hosted
toolchain is rebuilt from the kernel and must come out the same.  And
the examples of this manual are checked as the preface says.
