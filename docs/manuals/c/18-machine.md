# The Machine under C

This chapter is what lies under a C program on SLOW-32: how its
objects are represented, how functions call each other, where its
memory is, and how it reaches the host.  A program written to the
standard needs none of it.  A program that links with assembly or with
another compiler's objects, looks at the bytes of its objects, or runs
out of memory needs some.  docs/SPEC.md is the machine's own
specification, and docs/CALLING_CONVENTION.md the calling convention's.

## Representation

SLOW-32 is a 32-bit machine, little-endian, with 32 registers of 32
bits.  A C program on it is ILP32:

| Type | Size | Alignment |
|---|---|---|
| `char` | 1 | 1 |
| `short` | 2 | 2 |
| `int`, `long`, pointers | 4 | 4 |
| `long long` | 8 | 4 |
| `float` | 4 | 4 |
| `double`, `long double` | 8 | 4 |

No type is aligned to more than 4: `_Alignof(max_align_t)` is 4, and
the 8-byte types are 4 too, as clang has them for SLOW-32, so a
structure's members are where clang puts them.  A type or object made
stronger with `_Alignas` is aligned as it asks, as chapter 7 describes,
wherever it is.

Integers are two's complement.  A plain `char` is signed.  A right
shift of a negative number is arithmetic, and division truncates toward
zero.  Floating point is IEEE 754 binary32 and binary64, with
`long double` the same as `double`.

A structure's members are laid out in order, each at the next offset
its alignment allows, and the structure is padded to a multiple of its
own alignment.  Bit-fields fill their unit from the low bit up, and a
bit-field that would cross its unit's boundary starts a new unit.

```{.c .run}
#include <limits.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

struct rec { char tag; double value; short n; long long id; };
struct bits { unsigned a : 3, b : 5, c : 12; };

int main(void)
{
    union { uint32_t w; unsigned char b[4]; } u = { 0x11223344 };
    struct bits bf = { 5, 9, 0xabc };
    unsigned char by[sizeof bf];

    printf("%02x %02x %02x %02x\n", u.b[0], u.b[1], u.b[2], u.b[3]);
    printf("%zu %zu %zu %zu\n", offsetof(struct rec, value),
           offsetof(struct rec, n), offsetof(struct rec, id),
           sizeof(struct rec));
    memcpy(by, &bf, sizeof bf);
    printf("%zu: %02x %02x %02x %02x\n", sizeof bf, by[0], by[1],
           by[2], by[3]);
    printf("%d %d %d\n", CHAR_MIN, -7 >> 1, -7 / 2);
    return 0;
}
```

```{.output}
44 33 22 11
4 12 16 24
4: 4d bc 0a 00
-128 -4 -3
```

`a` is the low three bits of the first byte, 5, and `b` the five above
it, 9: `0x4d`.

## The calling convention

stage08 cc and clang call functions the same way, so an object one
compiles links with an object the other compiles, and either calls the
other (chapter 2).  The registers:

| Register | Use | Kept across a call |
|---|---|---|
| r0 | always 0 | |
| r1, r2 | the return value | no |
| r3 to r10 | the arguments | no |
| r11 to r28 | the function's own | yes |
| r29 | the stack pointer | yes |
| r30 | the frame pointer | yes |
| r31 | the return address | no |

The arguments go into r3 to r10, left to right:
- An `int`, a pointer or a `float` takes one register.  A `char`,
  `short` or `_Bool` is widened to 32 bits by the caller, by its sign
  or with zeros as its type is signed or not.
- A `double` takes two, an even-numbered register and the one after it.
  A register skipped to reach the pair is taken by the next argument
  that fits in one.
- A `long long` takes two, the low half first, wherever they are free.
- What does not fit goes on the stack, at the stack pointer, in
  4-byte slots.
- A structure is copied by the caller, and its address passed on the
  stack.

So `long long mix(int a, double b, int c, long long d)` has `a` in r3,
`b` in r5 and r6, `c` in r4, and `d` in r7 and r8.

A function returns an `int` or pointer in r1, and a `long long` or
`double` in r1 and r2, the low half in r1.  A structure is returned
through a pointer the caller passes in r3, the arguments starting in
r4.

The arguments after a prototype's `...` are packed into r3 to r10
with no registers skipped, so that `va_arg` can walk them in order:
a `double` takes the next two registers whatever they are, its high
half on the stack if only r10 is left.

The stack grows down, and the stack pointer is a multiple of 4 at every
call.  A function with a local aligned to more than 4 aligns its own
frame.

## Memory

A program's memory is one address space of 256 MB, unless it was
linked with `--mem-size`.  Its regions, from address 0 up:

| Region | Holds | Access |
|---|---|---|
| code | the instructions, `crt0` first | read, execute |
| read-only data | string literals, `const` objects with static storage | read |
| data, BSS and heap | the other static objects, then `malloc`'s | read, write |
| the host window | the MMIO ring, 64 KB | the library's |
| stack | at the top, 1 MB, growing down | read, write |

The kit links a heap of 64 MB, `--heap-size` another size; the clang
driver's default is 1 MB.  The stack is 1 MB unless `--stack-size`
says otherwise.

```{.c .run}
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

static const int ro = 1;
static int data = 2;
static int bss[4];

int main(void)
{
    int local;
    char *heap = malloc(16);
    uintptr_t c = (uintptr_t)main, r = (uintptr_t)&ro;
    uintptr_t d = (uintptr_t)&data, b = (uintptr_t)bss;
    uintptr_t h = (uintptr_t)heap, s = (uintptr_t)&local;

    printf("%d %d %d %d %d\n", c < r, r < d, d < b, b < h, h < s);
    printf("%#x\n", (unsigned)(s >> 20));
    return 0;
}
```

```{.output}
1 1 1 1 1
0xff
```

The machine checks each access.  A write to the code or the read-only
data, a store through a wild pointer, or a stack that grows past its
end, stops the program, with a message on standard error and the status
139: the run ends there, and no handler or `atexit` function runs.

```{.c .run status="139" stderr="Memory fault"}
#include <stdio.h>

int main(void)
{
    const char *s = "text";

    printf("before\n");
    *(volatile char *)s = 'T';      /* a literal is read-only */
    printf("after\n");
    return 0;
}
```

```{.output}
before
```

Two mistakes the machine does not catch:
- Reading through a null pointer reads address 0, the start of `crt0`,
  and goes on.  Writing through one faults.
- On qemu, an access between the regions is not checked
  (docs/SPEC.md 6.2), so a stack overflow there runs into whatever
  lies below.  The other engines fault.

The reference interpreter's memcheck mode, `slow32 -m`, catches more:
a read of memory never written, a read through a null pointer, an
access to a freed block or to a frame that has returned.

## The host

A C program reaches its files, its arguments, the environment and the
clock through the host window, a 64 KB area of memory where the
library and the emulator exchange requests and replies on a ring
(docs/SPEC.md 8).  `s32kcc` links every program with the window
(`--mmio 64K`).  A program uses the library, and never the window
itself.

A program linked with `libc_debug` instead has no window.  It writes
each character with the `DEBUG` instruction and has no input, files,
arguments or clock.  The clang runtime has both libraries; the kit has
the window's only.
