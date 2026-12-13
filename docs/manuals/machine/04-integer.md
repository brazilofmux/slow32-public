# Integer Instructions

The integer instructions compute in registers.  Each takes its
operands from one or two registers, or from a register and an
immediate, and writes one register.  None of them touches memory, and
none of them can fault.

In assembly language the destination comes first:

```
add     rd, rs1, rs2        # rd = rs1 + rs2
addi    rd, rs1, imm        # rd = rs1 + imm
```

The examples in this chapter are `main` routines linked with the C
library, so that they can print their results with `printf`.  The
format string goes in `r3` and the values to print in `r4` onward.

## Addition and subtraction

| Instruction | Operation |
|---|---|
| `add rd, rs1, rs2` | rd = rs1 + rs2 |
| `sub rd, rs1, rs2` | rd = rs1 − rs2 |
| `addi rd, rs1, imm` | rd = rs1 + imm, imm from −2048 to 2047 |

Arithmetic is modulo 2^32.  There is no overflow trap, no carry flag
and no subtract-immediate: `addi` with a negative immediate subtracts.
The same instructions serve signed and unsigned numbers, because in
two's complement the bits of the result are the same; only comparisons
and division need to know which is meant.

A carry or an overflow, when a program needs one, is computed from the
operands and the result.  After an unsigned addition `rd = rs1 + rs2`,
the carry out is `sltu carry, rd, rs1`: the sum is smaller than an
operand exactly when the addition wrapped.  The compilers do 64-bit
addition this way, a word at a time:

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        # 0x00000001_FFFFFFFF + 0x00000000_00000001, in pairs
        addi    r5, r0, -1          # low word of a: 0xFFFFFFFF
        addi    r6, r0, 1           # high word of a
        addi    r7, r0, 1           # low word of b
        add     r5, r5, r7          # low sum: wraps to 0
        sltu    r8, r5, r7          # the carry: 1
        add     r4, r6, r8          # high sum: 1 + 0 + carry
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf         # r4 = high, r5 = low
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "0x%08x_%08x\n"
```
```{.output}
0x00000002_00000000
```

## Logical operations

| Instruction | Operation |
|---|---|
| `and rd, rs1, rs2` | bitwise AND |
| `or rd, rs1, rs2` | bitwise OR |
| `xor rd, rs1, rs2` | bitwise exclusive OR |
| `andi rd, rs1, imm` | AND with imm, 0 to 4095 |
| `ori rd, rs1, imm` | OR with imm, 0 to 4095 |
| `xori rd, rs1, imm` | exclusive OR with imm, 0 to 4095 |

The immediates of ANDI, ORI and XORI are zero-extended (chapter 3), so
they act on the low 12 bits only: `andi` clears the upper 20 bits,
and `ori` and `xori` leave them alone.

There is no NOT instruction, and XORI cannot supply the −1 it would
need.  The complement of `x` is `−x − 1`, which is what the assembler's
`not` produces: `sub rd, r0, rs` followed by `addi rd, rd, -1`.

## Shifts

| Instruction | Operation |
|---|---|
| `sll rd, rs1, rs2` | rd = rs1 << (rs2 & 31) |
| `srl rd, rs1, rs2` | rd = rs1 >> (rs2 & 31), filling with zeros |
| `sra rd, rs1, rs2` | rd = rs1 >> (rs2 & 31), filling with the sign bit |
| `slli rd, rs1, n` | shift left by n, 0 to 31 |
| `srli rd, rs1, n` | shift right by n, filling with zeros |
| `srai rd, rs1, n` | shift right by n, filling with the sign bit |

A shift by a register uses only the low five bits of the count, so a
shift by 32 is a shift by 0 and a shift by −1 is a shift by 31.  A
program that wants a shift by 32 to give zero, as C's `uint64_t`
arithmetic does when it splits a 64-bit shift, has to test the count
itself.

The immediate shifts likewise use only the low five bits of their
12-bit field.  The assembler takes a count from 0 to 31 and refuses
any other, which in a program is nearly always a mistake.

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        addi    r2, r0, -64         # 0xFFFFFFC0
        srli    r4, r2, 4           # logical: 0x0FFFFFFC
        srai    r5, r2, 4           # arithmetic: 0xFFFFFFFC, -4
        addi    r7, r0, 33
        sll     r6, r2, r7          # 33 & 31 = 1: 0xFFFFFF80
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "%08x %d %08x\n"
```
```{.output}
0ffffffc -4 ffffff80
```

## Comparisons

A comparison writes 1 to its destination if the relation holds and 0
if it does not.  There are no condition codes to set or test.

| Instruction | Writes 1 when |
|---|---|
| `seq rd, rs1, rs2` | rs1 = rs2 |
| `sne rd, rs1, rs2` | rs1 ≠ rs2 |
| `slt rd, rs1, rs2` | rs1 < rs2, signed |
| `sltu rd, rs1, rs2` | rs1 < rs2, unsigned |
| `sle rd, rs1, rs2` | rs1 ≤ rs2, signed |
| `sleu rd, rs1, rs2` | rs1 ≤ rs2, unsigned |
| `sgt rd, rs1, rs2` | rs1 > rs2, signed |
| `sgtu rd, rs1, rs2` | rs1 > rs2, unsigned |
| `sge rd, rs1, rs2` | rs1 ≥ rs2, signed |
| `sgeu rd, rs1, rs2` | rs1 ≥ rs2, unsigned |
| `slti rd, rs1, imm` | rs1 < imm, signed, imm from −2048 to 2047 |
| `sltiu rd, rs1, imm` | rs1 < imm, unsigned, imm from 0 to 4095 |

Where RISC-V has only "less than" and makes the others from it,
SLOW-32 has all ten relations on registers, so a C comparison is one
instruction.  The result can be used directly as a value, which is
how the compilers evaluate `a < b` in an expression, or tested by a
branch against `r0`.

SLTIU's immediate is zero-extended like the other unsigned ones, so it
compares against 0 to 4095.  `sltiu rd, rs, 1` writes 1 exactly when
`rs` is zero, the usual way to compute C's `!x`.

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        addi    r10, r0, -1         # -1, or 0xFFFFFFFF unsigned
        addi    r11, r0, 1
        slt     r4, r10, r11        # signed: -1 < 1
        sltu    r5, r10, r11        # unsigned: 0xFFFFFFFF < 1
        sge     r6, r11, r11        # 1 >= 1
        sltiu   r7, r0, 1           # !0
        sltiu   r8, r11, 1          # !1
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "%d %d %d %d %d\n"
```
```{.output}
1 0 1 1 0
```

## Multiplication

| Instruction | Operation |
|---|---|
| `mul rd, rs1, rs2` | low 32 bits of rs1 × rs2 |
| `mulh rd, rs1, rs2` | high 32 bits of the 64-bit product, both signed |
| `mulhu rd, rs1, rs2` | high 32 bits of the 64-bit product, both unsigned |

The low half of a product is the same whether the operands are signed
or unsigned, so there is one MUL.  The high halves differ, and MULH
and MULHU give each; together with MUL they give the full 64-bit
product.  There is no instruction for a signed operand times an
unsigned one.

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        addi    r10, r0, -1         # 0xFFFFFFFF
        mul     r4, r10, r10        # low half: 1 either way
        mulh    r5, r10, r10        # -1 x -1 = 1: high half 0
        mulhu   r6, r10, r10        # (2^32-1)^2: high half 0xFFFFFFFE
        lui     r11, 0x10           # 0x10000
        mul     r7, r11, r11        # 2^32: low half 0
        mulhu   r8, r11, r11        # high half 1
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "%d %d %08x %d %d\n"
```
```{.output}
1 0 fffffffe 0 1
```

## Division

| Instruction | Operation |
|---|---|
| `div rd, rs1, rs2` | rs1 ÷ rs2, signed, the quotient truncated toward zero |
| `rem rd, rs1, rs2` | the remainder of that division; its sign is rs1's |

DIV and REM are signed, as C's `/` and `%` are on `int`: −7 ÷ 2 is −3
with remainder −1.

Division never traps.  The two cases that have no proper answer give
fixed results instead:

| Case | DIV | REM |
|---|---|---|
| divisor 0 | −1 (0xFFFFFFFF) | rs1 |
| −2^31 ÷ −1 | −2^31 | 0 |

A program that must report division by zero tests the divisor first.
The compilers for languages that require an error do so.

There is no unsigned division instruction.  Unsigned division and
remainder, and all 64-bit division, are done by routines in
`libs32.s32a`, `__udivsi3` and `__umodsi3` among them, which the
compilers call.

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        addi    r10, r0, -7
        addi    r11, r0, 2
        div     r4, r10, r11        # -3
        rem     r5, r10, r11        # -1
        div     r6, r11, r0         # 2 / 0: -1
        rem     r7, r11, r0         # 2 % 0: 2
        lui     r12, 0x80000        # -2^31
        addi    r13, r0, -1
        div     r8, r12, r13        # -2^31
        rem     r9, r12, r13        # 0
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "%d %d %d %d %d %d\n"
```
```{.output}
-3 -1 -1 2 -2147483648 0
```

## Constants

| Instruction | Operation |
|---|---|
| `lui rd, imm` | rd = imm << 12, imm a 20-bit value |

LUI is the only instruction that writes the upper bits of a register
from a constant.  Chapter 3 shows how it pairs with ORI or ADDI to
build any 32-bit value, and with `%hi` and `%lo` to build an address.
There is no AUIPC: SLOW-32 code is not position-independent, and an
address is always built from its absolute value.

## Instructions the assembler supplies

The assembler accepts a few instructions the machine does not have and
writes them as real ones:

| Written | Assembled as |
|---|---|
| `mv rd, rs` | `add rd, rs, r0` |
| `neg rd, rs` | `sub rd, r0, rs` |
| `not rd, rs` | `sub rd, r0, rs` then `addi rd, rd, -1` |
| `li rd, value` | `addi rd, r0, value`, or `lui` then `addi` |
| `nop` | a word of zeros, `add r0, r0, r0` |

`li` uses one instruction when the value fits 12 bits signed and two
otherwise.  The machine also has a NOP instruction of its own, opcode
0x50 (chapter 7); `nop` in assembly language is the word of zeros,
which does nothing just as well.  Chapter 8 lists the rest of the
assembler's shorthand, for branches, jumps and calls.
