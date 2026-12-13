# Preface {-}

SLOW-32 is a 32-bit computer that exists only in software.  It has an
instruction set, an executable format, a memory map and a way of
talking to the world outside it, all fixed, and five programs that
carry out those rules: an interpreter that is the reference, a faster
interpreter, a translator to the host's own machine code, a port of
QEMU, and a small interpreter that starts the self-hosting bootstrap.  Around it is a toolchain written for it alone: an
assembler, a linker, an archiver, a C library, and compilers for C,
C++, Fortran, COBOL, PL/I, Pascal, BASIC and other languages.  Part of
the toolchain runs on SLOW-32 itself and can rebuild itself there.

This manual describes the machine and the parts of the toolchain that
every program on it shares.  It covers:

- the machine's state, its instructions and how they are encoded;
- what happens when a program faults or stops;
- the assembler's language, the calling convention, and object files,
  archives and the linker;
- the executable format and how an executable is loaded;
- the host interface, through which a program reads and writes files,
  asks the time, and uses the network;
- the run-time library that compiled programs start in;
- the engines that run programs, and the tools that take programs apart.

The languages have manuals of their own.  This one is what they
build on.

It is written for a programmer who has used an assembler before, on
any machine.  It is not a tutorial on assembly language, but every
chapter has complete programs that can be assembled and run, and
the reader is encouraged to run them.

## The specification and this manual {-}

The machine is defined by one document in the source tree,
`docs/SPEC.md`, the *SLOW-32 Machine Specification*.  It is written to
be complete enough that someone holding only it could build a machine
that runs existing SLOW-32 programs.  It is terse on purpose.

This manual covers the same ground with explanation, examples and the
toolchain around the machine, which the specification leaves out.  It
never changes a rule.  Where the two could be read differently, the
specification decides, and the difference is a defect in this manual.

Two words are borrowed from the specification:

Quirk
:   Behaviour that looks accidental but is part of the machine,
    because existing programs depend on it.  An example: a conditional
    branch is relative to the instruction after it, but a jump is
    relative to itself.

Unspecified
:   Behaviour the machine does not define.  The engines may differ,
    and a program must not depend on it.  An example: the bits of a
    NaN that an arithmetic operation produces.

## Notation {-}

Numbers are decimal unless written `0x...`, which is hexadecimal.  A
*word* is 32 bits, a *half* 16 and a *byte* 8.  Bits are numbered from
0, the least significant; `x[a:b]` is bits `a` down to `b` of `x`.
Registers are `r0` to `r31`.  Instruction names are written in capitals
in the text (ADDI, LDW) and in lower case in assembly language
(`addi`, `ldw`), where the assembler expects them so.

Commands are shown as typed in a shell at the top of the source tree:

```
./tools/emulator/slow32 -q hello.s32x
```

Every example marked as a program in this manual was assembled or
compiled, linked and run when the manual was built, and its output is
the output shown.
