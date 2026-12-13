# Instruction Encoding

Every SLOW-32 instruction is one 32-bit word, stored little-endian at
an address that is a multiple of 4.  This chapter describes how the
word is laid out.  A programmer who writes assembly language seldom
needs it, but it explains the limits the assembler enforces (why an
immediate is 12 bits, why a branch reaches only so far) and it is what
a disassembler, a debugger or a new engine works from.

## The opcode

The low seven bits of every instruction, bits 6:0, are the *opcode*,
and the opcode alone says which instruction it is.  There is nothing
like RISC-V's `funct3` and `funct7` fields that select among
instructions sharing an opcode: ADD is opcode 0x00 and SUB is 0x01.
Appendix A lists every opcode.

An opcode that names no instruction is *illegal*, and executing it
stops the program with a fault (chapter 7).  Opcode 0x00 is ADD, so a
word of zeros is `add r0, r0, r0`, which does nothing at all; it is
not a fault:

```{.asm .run}
        .text
        .globl  _start
_start:
        .word   0                   # add r0, r0, r0
        .word   0
        addi    r2, r0, 79          # 'O'
        debug   r2
        addi    r2, r0, 75          # 'K'
        debug   r2
        addi    r2, r0, 10
        debug   r2
        halt
```
```{.output}
OK
```

## The six formats

The other 25 bits hold register numbers and an immediate, in one of
six arrangements.  A register field is five bits, enough for `r0` to
`r31`, and each field is in the same place in every format that has
it:

```
     31      25 24   20 19   15 14 12 11    7 6      0
R  |  -        |  rs2  |  rs1  |  -  |  rd   | opcode |
I  |  imm[11:0]        |  rs1  |  -  |  rd   | opcode |
S  |  imm[11:5]|  rs2  |  rs1  |  -  |imm[4:0]| opcode|
B  |  imm[12|10:5]|rs2 |  rs1  |  -  |imm[4:1|11]|opcode|
U  |  imm[31:12]                     |  rd   | opcode |
J  |  imm[20|10:1|11|19:12]          |  rd   | opcode |
```

R
:   register-register: two source registers and a destination.  The
    arithmetic, logical and comparison instructions on registers, and
    every floating-point instruction.

I
:   a source register, a 12-bit immediate and a destination.  The
    arithmetic with an immediate, the shifts by a constant, the loads,
    and JALR.

S
:   a base register, a register to store and a 12-bit offset, split in
    two so that the register fields stay where they are in the other
    formats.  The stores.

B
:   two registers to compare and a 13-bit branch offset, of which bit
    0 is always zero and is not stored.  The conditional branches.

U
:   a destination and the upper 20 bits of a word.  LUI.

J
:   a destination and a 21-bit jump offset, bit 0 again not stored.
    JAL.

Bits that a format does not use (bits 14:12 everywhere, bits 31:25 of
an R-format instruction) are ignored when the instruction is
executed.  The assembler writes them as zeros.

## Immediates

An immediate is the constant inside an instruction.  The formats hold
12, 13, 20 or 21 bits of it, and the instruction makes a 32-bit value
of them:

| Format | Bits stored | Value |
|---|---|---|
| I | 12 | sign-extended, or zero-extended for four instructions |
| S | 12 | sign-extended |
| B | 12 (of 13) | sign-extended, even |
| U | 20 | placed in bits 31:12, low 12 bits zero |
| J | 20 (of 21) | sign-extended, even |

A sign-extended 12-bit immediate is a number from −2048 to 2047.

**Quirk:** four I-format instructions *zero-extend* their immediate
instead, so that it is a number from 0 to 4095: ORI, ANDI, XORI and
SLTIU.  `ori rd, rs, 0x800` sets bit 11 and nothing else, and
`andi rd, rs, 0xFFF` keeps the low 12 bits.  It also means there is no
one-instruction bitwise NOT: `xori rd, rs, -1` cannot be written,
because −1 is not a 12-bit unsigned number.  The difference shows when
bit 11 of the immediate is set:

```{.asm .run}
        .text
        .globl  _start
_start:
        ori     r2, r0, 0x800       # zero-extended: 0x00000800
        srli    r2, r2, 11          # 1
        addi    r2, r2, 48          # '1'
        debug   r2
        addi    r3, r0, -2048       # sign-extended: 0xFFFFF800
        srli    r3, r3, 31          # 1: the sign bit is set
        addi    r3, r3, 48          # '1'
        debug   r3
        addi    r3, r0, 10
        debug   r3
        halt
```
```{.output}
11
```

The assembler refuses an immediate that does not fit its field.  It
does not cut the number down to the field, which would assemble a
different instruction from the one written:

```{.asm .refuse expect="is not -2048 to 2047"}
        .text
        addi    r2, r0, 2048
```

```{.asm .refuse expect="is not 0 to 4095"}
        .text
        ori     r2, r0, -1
```

A shift amount must be 0 to 31:

```{.asm .refuse expect="shift amount 32 is not 0 to 31"}
        .text
        slli    r2, r2, 32
```

## Building a 32-bit constant

A constant that does not fit 12 bits is built in two instructions.
LUI puts 20 bits in the upper part of a register and clears the lower
12; an ORI or ADDI then supplies the lower 12.  Because ORI
zero-extends, `lui` followed by `ori` needs no adjustment: the upper
20 bits are the constant's upper 20 bits, and the lower 12 its lower
12.  `lui` followed by `addi` is what compilers emit for an address,
with `%hi` and `%lo` (chapter 8), and there the upper part is rounded
so that adding a negative lower part comes out right.

```{.asm .run}
        .text
        .globl  _start
_start:
        lui     r2, 0x12345         # r2 = 0x12345000
        ori     r2, r2, 0x678       # r2 = 0x12345678
        lui     r3, 0x12345
        addi    r3, r3, 0x678       # the same, since 0x678 < 0x800
        sub     r1, r2, r3          # 0
        halt
```
```{.output}
```

The assembler's `li` instruction (chapter 8) chooses the
instructions itself, one or two as the value needs.

## Branch and jump offsets

A conditional branch holds a 13-bit offset whose lowest bit is always
zero, so it reaches 4096 bytes back to 4094 bytes forward.  JAL holds
a 21-bit offset, reaching about a megabyte either way.  Farther than
that, a program jumps through a register with JALR.

**Quirk:** the two are measured from different places.  A branch's
offset is added to the address of the *next* instruction, PC + 4; a
JAL's is added to the address of the JAL itself.  The assembler
computes both from the label written, so this matters only to someone
encoding or decoding instructions by hand.  It is part of the machine
because every existing program depends on it.  Chapter 5 describes
the branches and jumps.

## An example, by hand

The instruction `addi r2, r0, 72` is opcode 0x10 in format I:

| Field | Bits | Value |
|---|---|---|
| imm[11:0] | 31:20 | 72 = 0x048 |
| rs1 | 19:15 | 0 |
| (unused) | 14:12 | 0 |
| rd | 11:7 | 2 |
| opcode | 6:0 | 0x10 |

Put together: `0x048 << 20 | 0 << 15 | 2 << 7 | 0x10` = `0x04800110`,
stored as the bytes `10 01 80 04`.  `slow32dis` prints the word and its
meaning side by side:

```
  0x00000000: 04800110  addi      r2, zero, 72
```
