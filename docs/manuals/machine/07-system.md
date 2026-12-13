# System Instructions, Faults and Stopping

The machine runs one instruction at a time: it fetches the word at
`PC`, does what it says, and goes on to the next instruction or to
the target of a jump.  Nothing interrupts it.  There are no
interrupts, no exceptions delivered to the program, no privilege
levels and no supervisor: a program has the machine to itself until
it stops.

This chapter covers the five system instructions, the three ways a
program stops, and the faults.

## The system instructions

| Instruction | Opcode | Operation |
|---|---|---|
| `nop` | 0x50 | nothing |
| `yield` | 0x51 | a service point for the host interface |
| `debug rs1` | 0x52 | write the low byte of rs1 to standard output |
| `assert_eq rs1, rs2` | 0x3F | fault unless rs1 = rs2 |
| `halt` | 0x7F | a last service point, then stop |

**NOP** does nothing.  The assembler's `nop` is a word of zeros
instead, `add r0, r0, r0`, which also does nothing (chapter 4); the
disassembler shows opcode 0x50 as `nop` when it meets one.

**YIELD** is where the host does the work a program has asked of it.
A program that uses the host interface for files, the clock and the
rest writes its requests into a window of shared memory and then
executes YIELD; the host carries them out while the program waits,
and the program reads the answers when it goes on.  Chapter 12
describes the interface.  In a program without the window, YIELD does
nothing.  The assemblers take `yield` alone; operands after it, as
the compilers write it (`yield r0, r0, 0`), are accepted and make no
difference.

**DEBUG** writes one byte to the host's standard output, the low byte
of its register.  (The assemblers have no character constants, so a
character is written as its code.)  It needs no setup and no library, which makes it the
simplest way for a program to say anything, and the C library's
`libc_debug` builds `putchar` on it.  What DEBUG writes appears in
order with whatever else the program writes.

**ASSERT_EQ** compares two registers and faults if they differ.  It
exists for tests written in assembly language, which can check a
result in one instruction and stop at the first wrong one.

**HALT** stops the program, after one last service point so that the
host finishes any request still queued.  The exit status is whatever
`r1` holds.

```{.asm .run status="44"}
        .text
        .globl  _start
_start:
        addi    r2, r0, 72          # 'H'
        debug   r2
        addi    r2, r0, 0x169       # only the low byte: 'i'
        debug   r2
        addi    r2, r0, 10
        debug   r2
        addi    r1, r0, 300         # the exit status...
        halt                        # ...as the host sees it: 300 & 255
```
```{.output}
Hi
```

The exit status is a full 32-bit register, but a POSIX host passes on
only its low eight bits, so 300 arrives as 44.

## Stopping

A program stops in one of three ways:

1. **HALT**, with the exit status in `r1`.
2. **An exit request** through the host interface (chapter 12).  The
   host stops the program at the service point that carries the
   request, and writes the requested status into `r1`.
3. **A fault**, with an exit status that names the kind of fault.

The exit status of a C program is the value `main` returns, or the
value given to `exit`.  The C library of the clang toolchain ends a
program with an exit request when the program uses the host interface,
and with HALT when it does not; the self-hosted C library uses HALT.
Either way, `r1` holds the status when the machine stops, and the
program's output so far has been written.

A program stopped by its host rather than by itself, such as by the
reference interpreter's instruction limit (`-c`) or by its debugger,
ends with whatever `r1` holds at that moment.

## Faults

A fault stops the program at the instruction that caused it.  That
instruction has no effect: a store that faults writes nothing, and a
load that faults changes no register.  Everything the program wrote
before the fault is kept.  The host writes one line about the fault
to its standard error, and ends with an exit status of 128 plus the
number of the POSIX signal a native program would have died of:

| Fault | Status | The reference interpreter's line |
|---|---|---|
| a load from where the program may not read | 139 | `Memory fault: Failed to read N bytes at ADDR` |
| a store to where the program may not write | 139 | `Memory fault: Failed to write N bytes at ADDR` |
| a fetch outside the code region | 139 | `Execute fault: PC=ADDR outside code segment` |
| an opcode that is not an instruction | 132 | `Unknown opcode: 0xNN at PC=ADDR` |
| a failed ASSERT_EQ | 134 | `Assertion failed: rA (VALUE) != rB (VALUE)` |
| a double in an odd register pair | 132 | `f64 register fault: rN is invalid` |

139 is SIGSEGV, 132 is SIGILL and 134 is SIGABRT.  The other engines
end with the same statuses and word their lines in their own ways.

Chapter 5 shows the memory and execute faults.  Any opcode not in
this manual is illegal, but a word of zeros is not: opcode 0x00 is
ADD, and zeros run as `add r0, r0, r0`.  Executing data by mistake
therefore does not always fault at once.

```{.asm .run status="132" stderr="Unknown opcode: 0x7E"}
        .text
        .globl  _start
_start:
        .word   0x0000007E          # opcode 0x7E is no instruction
        halt
```
```{.output}
```

A failed ASSERT_EQ names both registers and their values.  The output
before it is kept:

```{.asm .run status="134" stderr="Assertion failed: r5 (0x00000003) != r6 (0x00000004)"}
        .text
        .globl  _start
_start:
        addi    r2, r0, 111         # 'o'
        debug   r2
        addi    r2, r0, 107         # 'k'
        debug   r2
        addi    r2, r0, 10
        debug   r2
        addi    r5, r0, 3
        addi    r6, r0, 3
        assert_eq r5, r6            # holds
        addi    r6, r0, 4
        assert_eq r5, r6            # does not: a fault
        halt
```
```{.output}
ok
```

The C library follows the same numbering for its own ends.  `abort`
stops the program with status 134, as a native program's SIGABRT
would, and a signal raised with its default action stops it with 128
plus the signal's number.  These are conventions of the library, not
faults of the machine: the program stops in an orderly way, by an
exit request or HALT, and the host writes no fault line.

```{.c .run status="134"}
#include <stdio.h>
#include <stdlib.h>

int main(void)
{
    printf("before\n");
    abort();
}
```
```{.output}
before
```
