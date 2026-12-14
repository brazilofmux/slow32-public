# The Calling Convention

The machine has no call stack of its own and no instruction that saves
registers.  `jal` puts the return address in a register, and the rest is
agreement: which registers carry the arguments and the result, which
ones a function may change, and where the stack is.  That agreement is
the calling convention, and every compiler for SLOW-32 keeps it:
clang, flang, stage08 cc, Free Pascal's `cdecl`, and the compilers for
COBOL, Fortran 77, PL/I and BASIC.  A program can be built from all of
them, and the C library is clang's, whichever language calls it.

clang defined the convention, and this chapter describes what it does.
`selfhost/stage08/run-interop-llvm.sh` holds stage08 cc to it, with
functions from each compiler calling the other's in every case the
chapter names.

## Registers

| Register | Name | Role | Across a call |
|----------|------|------|---------------|
| r0 | `zero` | always 0 | -- |
| r1, r2 | | the result | changed |
| r3--r10 | | the first arguments | changed |
| r11--r28 | | the function's own | kept |
| r29 | `sp` | the stack pointer | kept |
| r30 | `fp` | the frame pointer | kept |
| r31 | `lr` | the return address | changed |

"Kept" means a function that uses the register gives it back with the
value it had at the call.  "Changed" means the caller cannot count on
it after a call: a value it needs afterwards goes in r11--r28, or in
memory.

r30 is kept whether or not a function uses it as a frame pointer.  A
function that needs none may use it as any other kept register, and
saves it first.

r31 is changed by every call, since the call itself writes it.  A
function that calls another saves its own r31 first, and takes it back
before it returns.

## Calls and returns

A call is `jal r31, f`, or `jalr r31, rN, 0` through a register.  A
return is `jalr r0, r31, 0`.  A call as the last thing a function does
may be a jump instead: the function takes its frame down, then
`jal r0, f`, and `f` returns to the original caller.  clang does that,
and the caller cannot tell.

## Arguments

Arguments are placed left to right, in r3 to r10 and then on the stack.

- An `int`, a pointer, a `float` or anything else of 4 bytes or less
  takes the next register.
- A `long long` takes the next two registers, low word first, whichever
  they are.  With only r10 left, its low word goes in r10 and its high
  word on the stack.
- A `double` takes an even-odd pair: r3:r4, r5:r6, r7:r8 or r9:r10, the
  low word in the even register.  A `double` that comes when the next
  register is odd skips it, and the skipped register is a hole: the
  next 4-byte argument goes there.  A `double` that does not fit in a
  pair goes on the stack, and the registers left stay for what follows.

Some placements:

| Declaration | Registers |
|-------------|-----------|
| `f(int a, int b)` | a r3, b r4 |
| `f(double x, int n)` | x r3:r4, n r5 |
| `f(int n, double x)` | n r3, x r5:r6 |
| `f(int a, double x, int b)` | a r3, x r5:r6, b r4 |
| `f(int a, long long b)` | a r3, b r4 (low), r5 (high) |
| `f(int a, double x, long long b)` | a r3, x r5:r6, b r4 (low), r7 (high) |

A `char`, `short` or `_Bool` argument is widened to 32 bits by the
caller, sign-extended when its type is signed and zero-extended when
not, so the callee finds the value it expects in the register.  A
result is widened the same way by the function that returns it.

## Arguments on the stack

An argument that does not fit in r3--r10 goes in memory, at the stack
pointer at the moment of the call: the first such word at `sp+0`, the
next at `sp+4`, and so on, each argument rounded up to whole words.  A
`double` on the stack takes two words, the low one first, and needs no
alignment past 4.  The caller makes the room and takes it down after
the call.  The function finds those words above its own frame: at
`fp+0` and up if it has a frame pointer.

## Results

A result of 4 bytes or less is in r1, and a `long long` or a `double`
in r1 (low word) and r2 (high word).

## Structures

A structure passed by value never goes in a register.  The caller makes
a copy of it in its own frame and passes the copy's address on the
stack, in the place the structure would have had among the arguments
on the stack.  The registers are placed as if the structure were not
there: in `f(struct point p, int n)`, `n` is in r3, and `p`'s address
is at `sp+0`.  The function may change the copy.

A function that returns a structure, of whatever size, is given the
address to write it to, as a hidden first argument in r3; its declared
arguments start at r4.

## Variable arguments

A function with `...`, like `printf`, cannot know the types of its
variable arguments, so it saves r3--r10 to memory and walks through them
and the arguments on the stack as a single list of words.  For that list
to have no gaps, the variable arguments are placed differently:

- A `double` takes the next two registers, whatever they are: r4:r5 is
  as good as r5:r6.  With only r10 left, its low word goes in r10 and
  its high word on the stack.
- A `float` is converted to `double` first, and a `char` or `short` to
  `int`, as C requires.

Everything else is as for fixed arguments, and the fixed arguments
before the `...` are placed as always.  So `printf("%d %f", 1, 2.0)`
has the format in r3, `1` in r4 and `2.0` in r5:r6, where a fixed
`double` after two 4-byte arguments would also be in r5:r6.  But
`printf("%f", 2.0)` has `2.0` in r4:r5, where a fixed `double` would
skip r4.

## The stack

The stack is in the top of memory and grows down.  crt0 sets `sp` to
16 bytes below the end of memory before `main`.

`sp` is always a multiple of 4, and at a call that is all a function
may assume of it.  Every type the compilers know needs no more: an
`int`, a pointer, a `long long` and a `double` all align to 4.  A
function with a local aligned more strictly, by C's `_Alignas(16)` for
one, aligns its own frame: it keeps the `sp` it was called with, in
`fp` or in a frame slot, and rounds `sp` down.  clang does it with two
shifts, which need no register for a mask:

```
        srli    sp, sp, 4           # sp = sp & -16
        slli    sp, sp, 4
```

The incoming arguments are then found through the `sp` it kept, and
the locals are counted from the new one.  At the return `sp` comes
back from the one it kept.

Until December 2026 clang assumed 16, while the other compilers kept
4, and a clang function called from their code could find a local
aligned to 16 that was not.  Since every type aligns to 4, 4 became
the convention, and every compiler realigns where it asks for more.

What a function keeps in its frame, and where, is its own business: the
convention says only what is in the registers and on the stack at the
call and at the return.  clang's frame, for reference:

```
  above:     the caller's frame; arguments on the stack at fp+0 and up
  fp+-4 .. : the locals and the saved r11--r28
  sp+4     : the caller's r30, if this function saves it
  sp+0     : the return address r31, if this function saves it
```

with `fp` (when there is one) equal to `sp` at the call, and `sp`
moved down by the size of the frame.

## A call in each direction

The program below calls `jn`, the C library's Bessel function, with an
`int` and a `double`.  The `double` goes in r5:r6, the hole at r4
unused.  The result comes back in r1:r2, and goes to `printf` as a
variable argument, in r4:r5, after the format in r3.

```{.asm .run}
        .section .rodata
fmt:    .asciz  "%.6f\n"

        .text
        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        addi    r3, r0, 1           # n = 1
        addi    r5, r0, 0           # x = 1.0: low word
        lui     r6, 0x3FF00         #          high word
        jal     r31, jn             # jn(1, 1.0) in r1:r2
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        add     r4, r1, r0          # the double, in r4:r5
        add     r5, r2, r0
        jal     r31, printf
        add     r1, r0, r0          # return 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0
```
```{.output}
0.440051
```

And here the C library calls assembly: `qsort` calls `compare` with the
addresses of two elements in r3 and r4, and takes its answer from r1.
`compare` calls nothing and uses only registers it may change, so it
needs no frame.  `main` keeps its loop counter and pointer in r11 and
r12, which `printf` gives back, and saves them first, since its own
caller expects them back too.

```{.asm .run}
        .section .rodata
fmt:    .asciz  "%d\n"

        .data
nums:   .word   42, -7, 19, 0, 3

        .text
compare:                            # int compare(int *a, int *b)
        ldw     r5, r3+0
        ldw     r6, r4+0
        slt     r1, r6, r5          # *a > *b
        slt     r7, r5, r6          # *a < *b
        sub     r1, r1, r7          # 1, 0 or -1
        jalr    r0, r31, 0

        .globl  main
main:
        addi    sp, sp, -16
        stw     sp+0, lr
        stw     sp+4, r11
        stw     sp+8, r12
        lui     r3, %hi(nums)       # qsort(nums, 5, 4, compare)
        addi    r3, r3, %lo(nums)
        addi    r4, r0, 5
        addi    r5, r0, 4
        lui     r6, %hi(compare)
        addi    r6, r6, %lo(compare)
        jal     r31, qsort
        lui     r12, %hi(nums)
        addi    r12, r12, %lo(nums)
        addi    r11, r0, 5
next:   lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        ldw     r4, r12+0
        jal     r31, printf
        addi    r12, r12, 4
        addi    r11, r11, -1
        bne     r11, r0, next
        add     r1, r0, r0
        ldw     r12, sp+8
        ldw     r11, sp+4
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0
```
```{.output}
-7
0
3
19
42
```
