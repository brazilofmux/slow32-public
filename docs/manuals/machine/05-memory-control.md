# Loads, Stores and Control Transfer

This chapter covers the instructions that reach memory and the
instructions that change the flow of control: loads and stores,
conditional branches, and the two jumps.  With them come the forms
the assembler accepts for each, and what happens when an access or a
jump goes where it may not.

## Loads

A load computes an address, the sum of a register and a signed 12-bit
offset, and reads a byte, a halfword or a word from it into a
register.

| Instruction | Operation |
|---|---|
| `ldb rd, rs1+off` | a byte, sign-extended |
| `ldbu rd, rs1+off` | a byte, zero-extended |
| `ldh rd, rs1+off` | a halfword, sign-extended |
| `ldhu rd, rs1+off` | a halfword, zero-extended |
| `ldw rd, rs1+off` | a word |

The offset is from −2048 to 2047.  Memory is little-endian: the byte
at the lowest address is the least significant (chapter 2).

The assembler takes the address in three spellings, all the same
instruction:

```
ldw     r2, sp+4            # the form the compilers write
ldw     r2, 4(sp)           # the RISC-V form
ldw     r2, sp, 4           # register, then offset
```

A load needs no particular alignment.  A word may be read from any
address, and the result is the four bytes that start there.
Alignment can make a load faster on some engines, but never changes
its result.

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r10, %hi(bytes)
        addi    r10, r10, %lo(bytes)
        ldb     r4, r10+0           # 0x80, sign-extended: -128
        ldbu    r5, r10+0           # 0x80, zero-extended: 128
        ldh     r6, r10+0           # 0xFF80: -128
        ldhu    r7, r10+0           # 0xFF80: 65408
        ldw     r8, r10+1           # bytes 1 to 4, unaligned
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
bytes:  .byte   0x80, 0xFF, 0x11, 0x22, 0x33
fmt:    .asciz  "%d %d %d %d %08x\n"
```
```{.output}
-128 128 -128 65408 332211ff
```

## Stores

| Instruction | Operation |
|---|---|
| `stb rs1+off, rs2` | the low byte of rs2 |
| `sth rs1+off, rs2` | the low halfword of rs2 |
| `stw rs1+off, rs2` | the word in rs2 |

A store writes the low bits of its data register to the address
`rs1 + off`.  Like loads, stores need no alignment.  The data
register comes second in the compilers' form, after the address:

```
stw     sp+4, r2            # the form the compilers write
stw     r2, 4(sp)           # the RISC-V form: data first
stw     sp, r2, 4           # base, data, offset
```

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r10, %hi(buf)
        addi    r10, r10, %lo(buf)
        lui     r2, 0x12345
        addi    r2, r2, 0x678       # 0x12345678
        stw     r10+0, r2           # 78 56 34 12
        addi    r2, r0, -1
        stb     r10+1, r2           # 78 ff 34 12
        addi    r2, r0, 0xAB
        sth     r10+2, r2           # 78 ff ab 00
        ldw     r4, r10+0
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "%08x\n"
        .data
buf:    .word   0
```
```{.output}
00abff78
```

## Faults

An access must lie wholly in memory the program may use in that way
(chapter 2): code and read-only data can be read but not written, and
nothing can be read or written outside the regions of the executable,
its heap and its stack.  An access that breaks the rule stops the
program with a memory fault.  It does not wrap around, and the
faulting instruction has no effect.

The reference interpreter names the access and its address, and ends
with exit status 139, the status of a Unix process killed by a
segmentation fault.  The other engines end with the same status and
word the message in their own way.

```{.asm .run status="139" stderr="Failed to write 1 bytes at"}
        .text
        .globl  _start
_start:
        lui     r2, %hi(msg)
        addi    r2, r2, %lo(msg)
        stb     r2+0, r0            # read-only data: a fault
        halt

        .section .rodata
msg:    .asciz  "constant"
```
```{.output}
```

## Conditional branches

| Instruction | Branches when |
|---|---|
| `beq rs1, rs2, label` | rs1 = rs2 |
| `bne rs1, rs2, label` | rs1 ≠ rs2 |
| `blt rs1, rs2, label` | rs1 < rs2, signed |
| `bge rs1, rs2, label` | rs1 ≥ rs2, signed |
| `bltu rs1, rs2, label` | rs1 < rs2, unsigned |
| `bgeu rs1, rs2, label` | rs1 ≥ rs2, unsigned |

A branch compares two registers and, if the relation holds, goes to
its target.  The target is the address of the next instruction plus a
signed 13-bit offset: from −4096 to 4094 bytes past `PC + 4`.  JAL, in
the next section, counts its offset from its own address instead.
This difference is a fixed part of the machine (SPEC 4.5); it matters
only to someone encoding branches by hand, since the assembler and
linker compute the offsets.

A comparison against zero uses `r0`, and the assembler writes the
four missing relations by swapping the operands:

| Written | Assembled as |
|---|---|
| `bgt rs1, rs2, label` | `blt rs2, rs1, label` |
| `ble rs1, rs2, label` | `bge rs2, rs1, label` |
| `bgtu rs1, rs2, label` | `bltu rs2, rs1, label` |
| `bleu rs1, rs2, label` | `bgeu rs2, rs1, label` |

A branch whose target is too far away is assembled as the opposite
branch around a jump, which reaches a megabyte either way:

```
        beq     r2, r3, far         # far is 8,000 bytes on
# is assembled as
        bne     r2, r3, .+8         # skip the jump
        jal     r0, far
```

The loop below adds up an array of words.  The count goes down to
zero, so the test at the bottom is a comparison with `r0`:

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r10, %hi(nums)
        addi    r10, r10, %lo(nums)
        addi    r11, r0, 5          # five words
        addi    r4, r0, 0           # the sum
loop:
        ldw     r12, r10+0
        add     r4, r4, r12
        addi    r10, r10, 4
        addi    r11, r11, -1
        bne     r11, r0, loop
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
nums:   .word   3, 1, 4, 1, 5
fmt:    .asciz  "%d\n"
```
```{.output}
14
```

## Jumps and calls

| Instruction | Operation |
|---|---|
| `jal rd, label` | rd = PC + 4; go to label, within a megabyte of PC |
| `jalr rd, rs1, off` | rd = PC + 4; go to rs1 + off |

Both jumps write the address of the next instruction into `rd`, the
return address, and the program goes to the target.  With `rd` = `r0`
the return address is thrown away and the jump is a plain jump.  JALR
computes the target before it writes `rd`, so `jalr r5, r5, 0` jumps
to the old value of `r5`.

The machine has no call or return instruction of its own; the
conventions of chapter 9 make them from these two:

| Written | Assembled as | Use |
|---|---|---|
| `jal label` or `call label` | `jal r31, label` | a call |
| `ret` | `jalr r0, r31, 0` | a return |
| `j label` or `tail label` | `jal r0, label` | a jump, or a tail call |
| `jr rs` | `jalr r0, rs, 0` | a jump to an address in a register |
| `jalr rd, rs1, off` | the same | a call through a register |

A routine that calls another must save `r31` first, since the call
overwrites it.  `main` in this chapter's examples keeps it on the
stack for that reason.  A routine that calls nothing, like `square`
below, leaves `r31` where it is and returns through it.  The second
call goes through a register, as a C call through a function pointer
does:

```{.asm .run}
        .text
        .globl  main
square:
        mul     r1, r3, r3          # argument in r3, result in r1
        jalr    r0, r31, 0

main:
        addi    sp, sp, -16
        stw     sp+0, lr
        addi    r3, r0, 12
        jal     r31, square         # a direct call
        stw     sp+4, r1
        lui     r5, %hi(square)
        addi    r5, r5, %lo(square)
        addi    r3, r0, -7
        jalr    r31, r5, 0          # a call through r5
        addi    r5, r1, 0
        ldw     r4, sp+4
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "%d %d\n"
```
```{.output}
144 49
```

JALR clears bit 0 of its target and nothing else.  A target that is
not a multiple of 4 is not defined by the machine, and the toolchain
never makes one.  A target outside the code region stops the program
with an execute fault, status 139: the machine runs code only from
its code region (chapter 2).

```{.asm .run status="139" stderr="outside code segment"}
        .text
        .globl  _start
_start:
        lui     r2, %hi(data)
        addi    r2, r2, %lo(data)
        jalr    r0, r2, 0           # into read-only data: a fault
        halt

        .section .rodata
data:   .word   0x7F                # a HALT, but it may not run here
```
```{.output}
```
