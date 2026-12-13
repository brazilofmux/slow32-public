# The Machine's State and Memory

A SLOW-32 program sees three things: thirty-two registers, a program
counter, and memory.  There is nothing else to save, restore or
inquire about.

## Registers

The registers are `r0` to `r31`, each 32 bits wide.  `r0` is special in
one way: it always reads as zero, and anything written to it is lost.
The other thirty-one are all alike as far as the machine is concerned;
any of them can be an operand, a destination, a base address or a
jump target.

```{.asm .run}
        .text
        .globl  _start
_start:
        addi    r0, r0, 5           # the 5 is lost
        add     r1, r0, r0          # so r1 = 0 + 0
        halt
```
```{.output}
```

The program counter, `PC`, holds the address of the instruction being
executed.  It is not a register a program can name.  The jump
instructions write it, and the jump-and-link instructions copy it,
plus 4, into a register (chapter 5).

There are no condition codes.  A comparison writes 0 or 1 into a
register, and a branch compares two registers itself.  There are no
separate floating-point registers either: floating-point instructions
take their operands from the general registers (chapter 6).

### Conventional roles

The toolchain gives most registers a role.  These roles are a
convention among programs, which chapter 9 describes in full; the
machine enforces none of them, with one exception: when a program
stops by HALT, `r1` holds its exit status.

| Register | Name | Role |
|---|---|---|
| `r0` | `zero` | always zero |
| `r1`, `r2` | | results; `r1` is also the exit status at HALT |
| `r3`–`r10` | | arguments |
| `r11`–`r28` | | kept across calls by the called routine |
| `r29` | `sp` | stack pointer |
| `r30` | `fp` | frame pointer |
| `r31` | `lr`, `ra` | return address |

The assembler accepts the names in the second column as well as the
numbers: `sp` is `r29`, and so on.

### The registers at the start

When a program is loaded, every register is zero except `r29`, which
holds the top of the stack.  Nothing else is passed in registers: a
program asks the host for its arguments and environment through the
host interface (chapter 12).  The run-time library's start-up code
does that before it calls `main`.

## Data

The machine works on these kinds of data:

| Kind | Size | Where it is held |
|---|---|---|
| byte | 8 bits | loaded into a register sign- or zero-extended |
| half | 16 bits | loaded into a register sign- or zero-extended |
| word | 32 bits | one register |
| single | 32 bits, IEEE 754 binary32 | one register |
| double | 64 bits, IEEE 754 binary64 | an even-odd pair of registers |
| doubleword integer | 64 bits | a pair of registers, by the conversions only |

Integers are two's complement.  Whether a value is signed or unsigned
is decided by the instruction that uses it: there are signed and
unsigned comparisons, branches and loads, but one ADD for both.

A double occupies a pair of registers `(rN, rN+1)`, where `N` is even:
`rN` holds the low 32 bits and `rN+1` the high 32 bits.  The
instructions that convert between floating point and 64-bit integers
use the same arrangement for the integer.  Ordinary 64-bit integer
arithmetic is done by the compilers in pairs of 32-bit operations;
the machine has no 64-bit integer instructions.

### Byte order

Memory is a sequence of bytes, and every value of more than one byte
is stored least significant byte first: SLOW-32 is little-endian.
Instructions are stored the same way.  This program stores the word
`0x41424344` and reads it back a byte at a time:

```{.asm .run}
        .text
        .globl  _start
_start:
        lui     r2, 0x41424         # r2 = 0x41424000
        ori     r2, r2, 0x344       # r2 = 0x41424344
        stw     sp-4, r2            # store it below the stack top
        ldbu    r3, sp-4            # the byte at the lowest address
        debug   r3
        ldbu    r3, sp-3
        debug   r3
        ldbu    r3, sp-2
        debug   r3
        ldbu    r3, sp-1
        debug   r3
        addi    r3, r0, 10
        debug   r3
        halt
```
```{.output}
DCBA
```

The byte at the lowest address is `0x44`, the letter `D`: the least
significant byte of the word.

### Alignment

A load or store may use any address.  A word at an address that is
not a multiple of 4, or a half at an odd address, is read or written
exactly as the bytes it names, and is not an error:

```{.asm .run}
        .text
        .globl  _start
_start:
        lui     r2, 0x00313         # r2 = 0x00313000
        ori     r2, r2, 0x233       # r2 = 0x00313233: "321"
        stw     sp-7, r2            # 7 below the top: not aligned
        ldbu    r3, sp-5            # the third byte stored, '1'
        debug   r3
        ldhu    r3, sp-7            # an unaligned half: '3' '2'
        debug   r3                  # the low byte, '3'
        srli    r3, r3, 8
        debug   r3                  # the high byte, '2'
        addi    r3, r0, 10
        debug   r3
        halt
```
```{.output}
132
```

Aligning data is still worth doing, because the faster engines are
faster with it, and the compilers align everything they lay out.  But
no program may depend on alignment, and no engine may refuse an
unaligned access.

Instructions are different.  They are always fetched from addresses
that are multiples of 4, because every instruction is a word and
every jump target the toolchain produces is a multiple of 4.  A jump
to any other address is Unspecified.

## The address space

A program's addresses run from 0 to the size of its address space less
one.  The size is in the executable's header, chosen by the linker
from what the program needs: 256 MB at least, 2 GB at most, and a
multiple of 4 KB.  Most programs have 256 MB.

Not all of the address space is usable.  The linker divides it into
regions, records their boundaries in the executable's header, and the
machine maps those regions and nothing else:

| Region | From | To | Access |
|---|---|---|---|
| code | 0 | `code_limit` | execute, read |
| read-only data | `code_limit` | `rodata_limit` | read |
| data, uninitialised data and heap | `rodata_limit` | the host window, or the stack | read, write |
| host window | `mmio_base` | `mmio_base` + 64 KB | read, write; only in programs that use it |
| stack | `stack_end` | `stack_base` + 16 | read, write |

The heap is where `malloc` gets its memory.  It begins at `heap_base`,
the first 4 KB boundary after the program's data, and it is part of
the same region as the data.  The host window, if the program has
one, comes after the heap, and the stack is at the top of the address
space, growing down.  Between the host window and the stack there is
usually a large gap that belongs to no region.

A program linked with the C library, with 256 MB, looks like this
(the code and data sizes vary from program to program):

```
0x00000000  +-----------------------+
            | code                  |  execute, read
0x00003000  +-----------------------+  code_limit
            | read-only data        |  read
0x00004000  +-----------------------+  rodata_limit
            | data and uninit. data |  read, write
0x000045D8  +- - - - - - - - - - - -+  data_limit
0x00005000  | heap                  |  heap_base
            |                       |
0x00105000  +-----------------------+  mmio_base
            | host window (64 KB)   |
0x00115000  +-----------------------+
            |                       |
            | (no region)           |
            |                       |
0x0FFEFFF0  +-----------------------+  stack_end
            | stack (64 KB)         |  grows down
0x0FFFFFF0  +-----------------------+  stack_base (initial sp)
0x10000000                             the end of the address space
```

`slow32dump` prints these values for any executable (chapter 16).
The linker's options change the sizes: `--heap-size`, `--stack-size`
and `--mem-size`, among others (chapter 10).  A very small program,
whose code and data each fit in 4 KB, is packed tighter, with the
stack just above the heap.

### Protection

The regions are protected:

- Instructions can be fetched only from the code region.  A jump to an
  address outside it stops the program.
- The code and read-only data cannot be written.  This rule is called
  W^X: no memory is both writable and executable, so a program cannot
  modify its own code.
- Every byte an access touches must lie in one mapped region with the
  permission the access needs.

An access that breaks these rules is a *fault*.  The instruction has
no effect, the machine stops, and the host writes a line on its
standard error saying what happened.  The exit status is 139, the
status of a native program killed by a segmentation fault.  This
program tries to write over its own first instruction:

```{.asm .run status="139" stderr="Memory fault: Failed to write 4 bytes at 0x00000000"}
        .text
        .globl  _start
_start:
        addi    r2, r0, 33          # '!'
        debug   r2
        addi    r3, r0, 10          # a newline
        debug   r3
        stw     r0+0, r2            # write to address 0: code
        debug   r2                  # never reached
        halt
```
```{.output}
!
```

The output written before the fault is kept.  Chapter 7 lists every
kind of fault and its diagnostic.

An access to an address at or above the end of the address space
always faults.  An access into a gap between regions faults on the
reference interpreter, but the faster engines may not check every
access, so whether it faults there is Unspecified.  A correct program
never touches the gaps.

### The stack

The stack is an ordinary read-write region at the top of the address
space, 64 KB unless the linker is told otherwise.  `sp` starts at its
top, 16 bytes below the end of the address space, and the compilers
grow it downward.  Nothing in the machine knows it is a stack: pushing
and popping are an `addi` to `sp` and loads and stores relative to it,
and a program that goes past the bottom of the stack region faults
when it touches the gap below.
