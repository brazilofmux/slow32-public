# Introduction

## The machine in brief

SLOW-32 is a load-store machine in the RISC tradition.  Its main
features, each described in a later chapter:

- Thirty-two general registers of 32 bits, `r0` to `r31`.  `r0` always
  reads as zero.  There are no other registers a program can name: no
  condition codes, no status register, and no separate floating-point
  registers.
- Every instruction is one 32-bit word.  Its low seven bits, the
  opcode, say which instruction it is.
- Arithmetic is done in registers.  Memory is reached only by loads and
  stores, and a load or store may use any address, aligned or not.
- Comparisons write 0 or 1 to a register, and the conditional branches
  compare two registers directly.
- Floating point, single and double precision, is IEEE 754 and is done
  in the general registers.  A double occupies an even-odd pair.
- Data is little-endian.
- One flat address space, 256 MB to 2 GB, laid out by the linker.  Code
  can be executed but not written, and data can be written but not
  executed.
- No interrupts, no privilege levels and no virtual memory.  A program
  owns the whole machine from its first instruction to its last.
- Input and output go through one of two paths: a DEBUG instruction
  that writes a byte to the host's standard output, or the *host
  interface*, a window of memory shared with the host in which the
  program posts requests (open this file, read so many bytes, what time
  is it) and the host answers them.

## The pieces

A program reaches the machine through these pieces:

| Piece | What it is | Where |
|---|---|---|
| `slow32asm` | the assembler: assembly to object files (`.s32o`) | `tools/assembler` |
| `s32-ld` | the linker: objects and archives to an executable (`.s32x`) | `tools/linker` |
| `s32-ar` | the archiver: objects into libraries (`.s32a`) | `tools/utilities` |
| `slow32dump`, `slow32dis` | take objects and executables apart | `tools/utilities` |
| `crt0.s32o` | the start-up code compiled programs begin in | `runtime` |
| `libm.s32a`, `libc_mmio.s32a`, `libs32.s32a` | the math library, the C library and the compiler's support routines | `runtime` |
| `slow32` | the reference interpreter, with tracing and debugging | `tools/emulator` |
| `slow32-fast` | a faster interpreter | `tools/emulator` |
| `slow32-dbt` | a translator to the host's machine code, the fastest engine | `tools/dbt` |
| `qemu-system-slow32` | QEMU with a SLOW-32 target | a separate tree |

The compilers produce assembly language for `slow32asm`, or, in
clang's case, through its own driver, call the assembler and linker
themselves.  Every engine runs the same executables and must produce
the same results; the differences between them are speed and the
debugging each offers.

## A first program

The smallest useful program writes a few characters and stops.  It
needs no library:

```{.asm .run status="7"}
        .text
        .globl  _start
_start:
        addi    r2, r0, 72          # 'H'
        debug   r2
        addi    r2, r0, 105         # 'i'
        debug   r2
        addi    r2, r0, 10          # a newline
        debug   r2
        addi    r1, r0, 7           # the exit status
        halt
```
```{.output}
Hi
```

`addi r2, r0, 72` adds 72 to `r0`, which is always zero, and puts the
sum in `r2`.  `debug r2` writes the low byte of `r2` to the host's
standard output.  When the program executes `halt`, the machine stops,
and the value in `r1` becomes the program's exit status.

To build and run it, put it in `hello.s` and type:

```
./tools/assembler/slow32asm hello.s hello.s32o
./tools/linker/s32-ld -o hello.s32x hello.s32o
./tools/emulator/slow32 -q hello.s32x
echo $?
```

The assembler turns the text into an object file, `hello.s32o`, holding
the instructions and the symbol `_start`.  The linker places them in
memory and writes an executable, `hello.s32x`, whose execution begins
at `_start`.  The interpreter loads the executable and runs it.  `-q`
asks it not to print its own messages around the program's output: a
banner, the number of instructions executed, and the time taken.  The
shell's `$?` shows the exit status, 7.

The program is linked alone, without the start-up code or the C
library, so `_start` is the first instruction executed, at address 0.
Chapter 11 describes how the linker lays out an executable, and
chapter 7 the ways a program can stop.

## A program that uses the C library

Most programs are linked with the run-time library.  It begins in
`crt0.s32o`, which clears the uninitialised data, collects the
program's arguments from the host and calls `main`; when `main`
returns, its result becomes the exit status.  This program prints a
line with the C library's `puts`:

```{.asm .run status="3"}
        .text
        .globl  main
main:
        addi    sp, sp, -16         # a frame of 16 bytes
        stw     sp+0, lr            # keep the return address
        lui     r3, %hi(greeting)   # the first argument: the string
        addi    r3, r3, %lo(greeting)
        jal     r31, puts           # call puts
        addi    r1, r0, 3           # main returns 3
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0          # return

        .section .rodata
greeting:
        .asciz  "Hello from assembly"
```
```{.output}
Hello from assembly
```

A few things here belong to the toolchain's conventions, not to the
machine:

- `sp` and `lr` are other names for `r29` and `r31`.  By convention
  `r29` points to the top of the stack and a call leaves its return
  address in `r31`.  The machine treats every register but `r0` the
  same.
- Arguments go in `r3` to `r10` and a result comes back in `r1`.
  Chapter 9 gives the whole calling convention.
- `jal r31, puts` jumps to `puts` and leaves the address of the
  following instruction in `r31`.  `jalr r0, r31, 0` jumps to that
  address, which is a return.
- An address is built in two instructions: `lui` loads its upper 20
  bits and `addi` adds the lower 12.  `%hi` and `%lo` ask the
  assembler and linker to split the address so that the two add up
  to it.

Because this program has no `_start` of its own, it is linked after
`crt0.s32o`, with the C library, and with a host-interface window for
`puts` to write through:

```
./tools/assembler/slow32asm greet.s greet.s32o
./tools/linker/s32-ld --mmio 64K -o greet.s32x runtime/crt0.s32o \
    greet.s32o runtime/libc_mmio.s32a runtime/libs32.s32a
./tools/emulator/slow32 -q greet.s32x
```

## A program in C

clang compiles C for SLOW-32 and, given `SLOW32_HOME`, links it too,
with the same start-up code and libraries:

```{.c .run}
#include <stdio.h>

int main(void)
{
    double r = 2.0;
    int i;

    for (i = 0; i < 4; i++)
        r = (r + 2.0 / r) / 2.0;     /* Newton's square root of 2 */
    printf("sqrt(2) is about %.12f\n", r);
    return 0;
}
```
```{.output}
sqrt(2) is about 1.414213562375
```

With the program in `root.c`, and clang built in `~/llvm-project`
(in the `slow32:toolchain` container image it is plain `clang`):

```
SLOW32_HOME=$PWD ~/llvm-project/build/bin/clang \
    --target=slow32-unknown-none -O2 root.c -o root.s32x
./tools/emulator/slow32 -q root.s32x
```

The double-precision arithmetic in this program is done by the
machine's floating-point instructions, in register pairs; chapter 6
describes them.

## Running programs on the other engines

Every engine takes the same executable:

```
./tools/emulator/slow32-fast root.s32x
./tools/dbt/slow32-dbt root.s32x
```

The reference interpreter, `slow32`, is the slowest and the one to
trust: when the engines disagree, it is right, and the others have a
defect.  It is also the one with debugging options, among them a trace
of every instruction (`-t`), breakpoints (`-b`) and a checker for reads
of memory never written (`-m`).  `slow32-dbt`, which translates the
program into the host's machine code as it runs, is twenty to forty
times faster, and is the one to use for real work.  Chapter 15
describes each engine and its options.

## The rest of this manual

Chapters 2 to 7 describe the machine: its state and memory, how
instructions are encoded, the instructions themselves, and how a
program faults and stops.  Chapters 8 to 11 describe the toolchain
every compiler shares: the assembler's language, the calling
convention, the linker and the executable format.  Chapters 12 and 13
describe the host interface, chapter 14 the run-time library, and
chapters 15 and 16 the engines and the utilities.  The appendices list
the opcodes and the host-interface requests.
