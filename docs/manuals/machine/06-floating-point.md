# Floating Point

SLOW-32 computes in IEEE 754 binary32 (single precision) and binary64
(double precision), in hardware.  There are no floating-point
registers: a single lives in one general register and a double in a
pair of them, and the same loads and stores move both.  This chapter
covers where the values live, how they round, the special values, the
instructions and the conversions.

## Where the values live

A single is one register holding the 32 bits of its IEEE encoding.
`lui` builds most single constants in one instruction, because the
low 12 bits of a short value's encoding are zero: 1.0 is 0x3F800000,
so `lui r10, 0x3F800` puts 1.0 in `r10`.

A double is a pair of registers `(rN, rN+1)`, with `N` even: `rN`
holds the low 32 bits of the encoding and `rN+1` the high 32 bits, the
same order as the two words in memory (chapter 2).  Every instruction
that reads or writes a double names the pair by its even register.
`r31` cannot start a pair, and a double is never written to
`(r0, r1)`.  The assemblers refuse an odd register where a pair is
meant:

```{.asm .refuse expect="register pair"}
        .text
        .globl  _start
_start:
        fadd.d  r3, r4, r6          # r3 cannot hold a double
        halt
```

A 64-bit integer, which only the conversions of this chapter take or
make, uses a pair the same way.

The assemblers have no directive for a floating-point constant.  A
constant in memory is written as its encoding, with `.word` for a
single and `.quad` for a double, as the compilers write them.  A
double is loaded with two `ldw` instructions, low word first.

## Arithmetic

| Single | Double | Operation |
|---|---|---|
| `fadd.s rd, rs1, rs2` | `fadd.d` | rd = rs1 + rs2 |
| `fsub.s rd, rs1, rs2` | `fsub.d` | rd = rs1 − rs2 |
| `fmul.s rd, rs1, rs2` | `fmul.d` | rd = rs1 × rs2 |
| `fdiv.s rd, rs1, rs2` | `fdiv.d` | rd = rs1 ÷ rs2 |
| `fsqrt.s rd, rs1` | `fsqrt.d` | rd = √rs1 |
| `fneg.s rd, rs1` | `fneg.d` | rd = −rs1, the sign bit flipped |
| `fabs.s rd, rs1` | `fabs.d` | rd = \|rs1\|, the sign bit cleared |

Each operation computes the exact result and rounds it once, to the
nearest representable value, ties to even.  There is no other rounding
mode, no exception flags and no traps: an overflow gives an infinity,
an invalid operation such as 0 ÷ 0 gives a NaN, and the program goes
on.  Subnormal numbers are computed in full, not flushed to zero.

FNEG and FABS change only the sign bit, so they work on any encoding,
a NaN included, and `fneg.s` of +0 is −0.

The example multiplies and divides singles.  `printf` takes a double,
so each result is widened with `fcvt.d.s`, straight into the argument
registers: the first double goes in `(r4, r5)` after the format in
`r3`, the second in `(r6, r7)`.

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r10, 0x3FC00        # 1.5
        lui     r11, 0x40100        # 2.25
        fmul.s  r12, r10, r11       # 3.375, exact
        fcvt.d.s r4, r12
        lui     r10, 0x3F800        # 1.0
        lui     r11, 0x40400        # 3.0
        fdiv.s  r12, r10, r11       # 1/3, rounded to 24 bits
        fcvt.d.s r6, r12
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "%g %.9g\n"
```
```{.output}
3.375 0.333333343
```

Doubles work the same way in pairs.  0.1 and 0.2 are not exact in
binary, and their rounded sum is not the double nearest 0.3:

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r2, %hi(tenth)
        addi    r2, r2, %lo(tenth)
        ldw     r10, r2+0           # 0.1, low word
        ldw     r11, r2+4           #      high word
        ldw     r12, r2+8           # 0.2
        ldw     r13, r2+12
        fadd.d  r4, r10, r12        # 0.1 + 0.2
        lui     r15, 0x40000        # 2.0: high word 0x40000000
        addi    r14, r0, 0          #      low word 0
        fsqrt.d r6, r14
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
tenth:  .quad   0x3FB999999999999A  # 0.1
        .quad   0x3FC999999999999A  # 0.2
fmt:    .asciz  "%.17g %.17g\n"
```
```{.output}
0.30000000000000004 1.4142135623730951
```

There is no fused multiply-add: `a × b + c` is two instructions and
two roundings.  The compilers for SLOW-32 do not fuse it at compile
time either (clang's `-ffp-contract=off` is the default here), so a
program computes the same answer however it is optimized.  Remainder,
minimum and maximum, and the elementary functions are not
instructions; the C library's `fmod`, `fmin`, `sin` and the rest
compute them in software.

## Special values

The infinities, the zeros and the NaNs behave as IEEE 754 says:

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r12, 0x3F800        # 1.0
        fsub.s  r13, r12, r12       # +0.0
        fdiv.s  r4, r12, r13        # 1/0: +infinity
        fdiv.s  r14, r13, r13       # 0/0: a NaN
        feq.s   r5, r14, r14        # a NaN equals nothing
        fneg.s  r6, r13             # -0.0
        feq.s   r7, r6, r13         # -0 = +0
        addi    r15, r0, 1          # the smallest subnormal
        lui     r16, 0x3F000        # 0.5
        fmul.s  r8, r15, r16        # half of it: a tie, to even, 0
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "%08x %d %08x %d %08x\n"
```
```{.output}
7f800000 0 80000000 1 00000000
```

The machine does not define which NaN an operation produces: the
sign and the payload bits vary with the processor an engine runs on.
A program can count on a NaN being a NaN, and on nothing about its
bits.

## Comparisons

| Single | Double | Writes 1 when |
|---|---|---|
| `feq.s rd, rs1, rs2` | `feq.d` | rs1 = rs2 |
| `flt.s rd, rs1, rs2` | `flt.d` | rs1 < rs2 |
| `fle.s rd, rs1, rs2` | `fle.d` | rs1 ≤ rs2 |

A comparison writes 1 or 0 to a general register, which a branch then
tests against `r0`.  The register written is a single register, even
for the double comparisons, and may be odd.  Greater-than and
greater-or-equal are written by swapping the operands.

Every comparison with a NaN is false, so `x < y` and `x >= y` can
both be false.  A NaN is the only value not equal to itself, which
gives the usual test: `feq.d r2, rX, rX` writes 0 exactly when `rX`
holds a NaN.

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r11, 0x3FF00        # 1.0 in (r10, r11)
        addi    r10, r0, 0
        fsub.d  r12, r10, r10       # 0.0
        fdiv.d  r12, r12, r12       # 0/0: a NaN
        flt.d   r4, r12, r10        # NaN < 1
        fle.d   r5, r10, r12        # 1 <= NaN
        flt.d   r6, r10, r12        # 1 < NaN
        feq.d   r7, r12, r12        # NaN = NaN
        sltiu   r7, r7, 1           # so: is it a NaN?
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
fmt:    .asciz  "%d %d %d %d\n"
```
```{.output}
0 0 0 1
```

## Conversions

| Instruction | From | To |
|---|---|---|
| `fcvt.w.s`, `fcvt.w.d` | single, double | signed 32-bit integer |
| `fcvt.wu.s`, `fcvt.wu.d` | single, double | unsigned 32-bit integer |
| `fcvt.l.s`, `fcvt.l.d` | single, double | signed 64-bit integer, a pair |
| `fcvt.lu.s`, `fcvt.lu.d` | single, double | unsigned 64-bit integer, a pair |
| `fcvt.s.w`, `fcvt.d.w` | signed 32-bit integer | single, double |
| `fcvt.s.wu`, `fcvt.d.wu` | unsigned 32-bit integer | single, double |
| `fcvt.s.l`, `fcvt.d.l` | signed 64-bit integer, a pair | single, double |
| `fcvt.s.lu`, `fcvt.d.lu` | unsigned 64-bit integer, a pair | single, double |
| `fcvt.d.s` | single | double |
| `fcvt.s.d` | double | single |

In each name the destination comes first: `fcvt.w.d` makes a word
from a double.

A conversion to an integer truncates toward zero, as C's cast does:
−2.75 becomes −2.  A value past the integer type's range gives the
nearest end of the range, and a NaN gives 0:

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r2, %hi(vals)
        addi    r2, r2, %lo(vals)
        ldw     r10, r2+0           # 1e10
        ldw     r11, r2+4
        fcvt.w.d r4, r10            # past the top: 0x7FFFFFFF
        ldw     r12, r2+8           # -1.0
        ldw     r13, r2+12
        fcvt.wu.d r5, r12           # below an unsigned word: 0
        ldw     r14, r2+16          # a NaN
        ldw     r15, r2+20
        fcvt.w.d r6, r14            # 0
        ldw     r16, r2+24          # -1e30
        ldw     r17, r2+28
        fcvt.l.d r8, r16            # the lowest 64-bit integer
        add     r7, r9, r0          # printed high word first
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
vals:   .quad   0x4202A05F20000000  # 1e10
        .quad   0xBFF0000000000000  # -1.0
        .quad   0x7FF8000000000000  # a NaN
        .quad   0xC6293E5939A08CEA  # -1e30
fmt:    .asciz  "%08x %08x %08x %08x%08x\n"
```
```{.output}
7fffffff 00000000 00000000 8000000000000000
```

This is what AArch64's conversion instructions do, and what Java's
casts and WebAssembly's saturating conversions do; an engine on an
x86-64 host corrects what that host's instruction gives.  Until
December 2026 these results were not defined, and each engine gave
its host's.  C leaves an out-of-range conversion undefined, so a C
program cannot count on them; assembly language and the other
languages' run times can.

A conversion to floating point rounds to nearest, ties to even, when
the value has more bits than the format holds: 16,777,217 is
2^24 + 1 and becomes 16,777,216 as a single.  `fcvt.d.w`, `fcvt.d.wu`
and `fcvt.d.s` are always exact.

```{.asm .run}
        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r2, %hi(vals)
        addi    r2, r2, %lo(vals)
        ldw     r10, r2+0           # -2.75
        ldw     r11, r2+4
        fcvt.w.d r4, r10            # truncated: -2
        ldw     r12, r2+8           # 0.1
        ldw     r13, r2+12
        fcvt.s.d r5, r12            # 0.1 as a single, rounded
        ldw     r14, r2+16          # 1e10
        ldw     r15, r2+20
        fcvt.l.d r6, r14            # a 64-bit integer in (r6, r7)
        lui     r16, 0x1000
        addi    r16, r16, 1         # 2^24 + 1
        fcvt.s.w r8, r16            # rounded to 2^24
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
vals:   .quad   0xC006000000000000  # -2.75
        .quad   0x3FB999999999999A  # 0.1
        .quad   0x4202A05F20000000  # 1e10
fmt:    .asciz  "%d %08x %lld %08x\n"
```
```{.output}
-2 3dcccccd 10000000000 4b800000
```
