# The Run-Time Library

A compiled program needs more than its own code: something to start
it, something to divide 64-bit numbers on a machine that divides only
32-bit ones, and a C library to print, allocate and open files through
the host interface.  This chapter describes the pieces the compilers
link into every program, what each holds, and the behaviour of the C
library where a program can see it.

## The pieces

| File | What it is |
|---|---|
| `crt0.s32o` | `_start`, linked first, by name (chapter 11) |
| `libm.s32a` | the math library: `<math.h>`, `<complex.h>`, `<fenv.h>` |
| `libc_mmio.s32a` | the C library, over the host interface |
| `libc_debug.s32a` | the same library with console output over DEBUG, and no window |
| `libs32.s32a` | what the compilers call: division, 64-bit shifts and division, `memcpy`, `memset` |
| `libs32cxx.s32a` | the C++ run time: `new` and `delete`, exceptions, run-time type information |
| `locales.s32o` | the named locales, for a program that wants them |

They are linked in this order: crt0, the program's objects, the C++
run time for a C++ program, the math library, the C library, then
`libs32`.  The math library comes before the C library because it sets
`errno`, which the C library defines; nothing in the C library calls
into it, so a program that does no mathematics links without it.

```
s32-ld --mmio 64K -o prog.s32x crt0.s32o prog.s32o \
    libm.s32a libc_mmio.s32a libs32.s32a
```

`s32-ld` also finds a library by name: `-L runtime -lm` is
`runtime/libm.s32a`.

The clang driver does this by itself, from `SLOW32_HOME` (the tree, or
an installed prefix).  `-mdebug-io` asks it for `libc_debug` and no
window instead.  It links the math library whether or not the command
line says `-lm`, so a program written for a system where the math
library is part of the C library builds unchanged, and so does one
that says `-lm`.  (Until December 2026 the math library was inside
both C libraries, as musl has it; it was taken out so that one copy
serves both, and so that another can take its place by being linked
ahead of it.)  A C++ program gets a 16 MB heap unless it asks for
another (`-Wl,--heap-size,SIZE`).

`libc_debug` is for programs that need nothing but a console: its
`printf` and `putchar` write with DEBUG, and every request that would
need the host (files, the clock, the command line) fails.  Everything
else is the same library.

## Two C libraries

There are two C libraries in the tree.  `runtime/` is the one the
clang toolchain links, described above.  The self-hosted toolchain,
which runs on SLOW-32 and builds itself (stage08), has its own in
`selfhost/stage08/libc`, linked as `crt0.s32o`, `libm.s32a` (the same
musl code) and `libc.s32a`.
It is smaller: it has files, directories, the clock, the command line
and `<termios.h>`, but no sockets, no terminal or tube service and no
named locales.  It ends a program with HALT rather than an exit
request (chapter 12).

Some parts are the same sources built into both: `printf`, the
conversions between floating point and text, the time functions,
`strerror`, and the whole math library.  A program built by either
toolchain prints a `double` the same way.  The tree's
`run-libc-differential.sh` builds each of its tests against both
libraries and, where it can, the host's, and requires the same output
from all of them.

## What C offers

The C library is C11's, clause 7, with what POSIX adds where a
program on one machine can use it: the headers from `<assert.h>` to
`<wctype.h>`, `<complex.h>` and `<tgmath.h>` among them, and
`<unistd.h>`, `<fcntl.h>`, `<dirent.h>`, `<sys/stat.h>`, `<poll.h>`,
`<termios.h>`, `<sys/socket.h>` and `<netdb.h>`.  One of C's optional
parts is absent, as C allows: threads (`__STDC_NO_THREADS__`), because
the machine runs one.

Three headers are SLOW-32's own: `<s32dpc.h>` (timers, posted reads
and waiting; chapter 13), `<term.h>` and `<tube.h>` (the two
services).  The crypto service has OpenSSL's names, under
`<openssl/...>`.

A program that is the only one on its machine sees a few things
differently from one on Unix.  It is process 1 and has no parent.
`fork` and the `exec` family fail with `ENOSYS`, and `wait` with
`ECHILD`; `s32_execv` runs another program and waits for it.  No
signal comes from outside, so `raise`, `abort` and `kill` of itself
are the only way a handler runs; the numbers are Linux's, and a
signal's default action ends the program with 128 plus its number.

## Memory

`malloc` takes its memory from the heap, between `__heap_start` and
`__heap_end` (chapter 11): 1 MB unless the linker is told otherwise
with `--heap-size`.  Each block is aligned to 8 bytes and carries a
few bytes of bookkeeping.  Freed blocks are joined to free neighbours, so
memory freed in pieces can be had again in one piece.  When the heap
is full `malloc` returns NULL; it never asks the host for more.

```{.c .run}
#include <stdio.h>
#include <stdlib.h>

int main(void)
{
    void **list = NULL, **block;
    int blocks = 0;

    while ((block = malloc(64 * 1024)) != NULL) {
        *block = list;              /* chain them, so each is used */
        list = block;
        blocks++;
    }
    printf("64 KB blocks in a 1 MB heap: %d\n", blocks);
    while (list) {
        block = *list;
        free(list);
        list = block;
    }
    printf("after freeing them all, 900 KB: %s\n",
           malloc(900 * 1024) ? "yes" : "no");
    return 0;
}
```
```{.output}
64 KB blocks in a 1 MB heap: 15
after freeing them all, 900 KB: yes
```

(The blocks are chained through their first words because a compiler
may remove a `malloc` whose memory is never used, and would then
loop for ever.)

## Standard input and output

Standard output is line-buffered: what a program prints goes to the
host when a line is complete, when its buffer is full, before the
program reads standard input (so a prompt is seen before the answer
is awaited), or when it ends.  Standard
error is not buffered.  A file the program opens is fully buffered,
4 KB at a time, unless `setvbuf` says otherwise.  Writing with
`write` goes to the host at once, around whatever `printf` is holding:

```{.c .run}
#include <stdio.h>
#include <unistd.h>

int main(void)
{
    printf("first\n");
    write(1, "second\n", 7);
    printf("third ");
    write(1, "fourth\n", 7);
    printf("\n");
    return 0;
}
```
```{.output}
first
second
fourth
third 
```

`printf` has all of C11's conversions, `%a` among them.  Floating-point numbers are converted exactly: the
digits `printf` gives are those of the binary value, correctly
rounded, so 0.125 to two places is `0.12`, and `strtod` gives the
nearest `double` to any decimal string.

## Mathematics

The math library is musl's (version 1.2.6), compiled unchanged, with
the hardware's square root and absolute value in place of musl's.
The machine has no floating-point exception flags, so the library
reports errors through `errno`: `math_errhandling` is `MATH_ERRNO`.
A function that returns a NaN from arguments that were not NaNs sets
`EDOM`; one that returns an infinity from finite arguments, an
overflow or a pole, sets `ERANGE`.  Underflow sets nothing, as C
allows.

`<fenv.h>` has the one rounding mode the machine has, to nearest with
ties to even, and no exception flags: `fesetround` accepts
`FE_TONEAREST` and refuses every other mode, and `fetestexcept`
reports nothing.

```{.c .run}
#include <errno.h>
#include <fenv.h>
#include <math.h>
#include <stdio.h>

int main(void)
{
    double r;

    errno = 0;
    r = sqrt(-1.0);
    printf("sqrt(-1) = %f, errno %s\n", r,
           errno == EDOM ? "EDOM" : "unchanged");
    errno = 0;
    r = exp(1000.0);
    printf("exp(1000) = %f, errno %s\n", r,
           errno == ERANGE ? "ERANGE" : "unchanged");
    printf("math_errhandling = %d\n", math_errhandling);
    printf("fesetround(FE_TONEAREST) = %d\n",
           fesetround(FE_TONEAREST));
    printf("printf rounds: %.2f %.2f\n", 0.125, 0.375);
    return 0;
}
```
```{.output}
sqrt(-1) = nan, errno EDOM
exp(1000) = inf, errno ERANGE
math_errhandling = 1
fesetround(FE_TONEAREST) = 0
printf rounds: 0.12 0.38
```

The DBT and qemu run some of these functions (`exp`, `sin`, `pow` and
forty-odd more) as the host's own, for speed, and the result may
differ from the interpreter's in the last place.  `errno` is the
same on every engine.  `slow32-dbt -I` runs the program's own.

## Locales and wide characters

The C library has the `"C"` locale, which is also `"POSIX"`, and
`"C.UTF-8"`, the same with UTF-8 for its encoding.  The named locales
(53 of them, from the Unicode Consortium's CLDR, with their dates,
numbers, currency and collation) are in `locales.s32o`, which a program
links ahead of the C library to have them.  Without it `setlocale`
refuses any other name, and returns NULL, rather than pretend.  The
wide-character functions use the locale's encoding: single bytes in
`"C"`, UTF-8 in any other.

## What the compilers call

The compilers turn some operations into calls, and `libs32` has the
functions they call:

| Function | For |
|---|---|
| `__divsi3`, `__udivsi3`, `__umodsi3` | 32-bit division and remainder |
| `__divdi3`, `__udivdi3`, `__moddi3`, `__umoddi3` | 64-bit division and remainder |
| `__ashldi3`, `__ashrdi3`, `__lshrdi3` | 64-bit shifts |
| `memcpy`, `memset`, `memmove` | copying and clearing that the compiler made into a call |

Multiplication, 64-bit addition and comparisons the compilers do
inline.  The DBT recognises `memcpy`, `memset`, `memmove`, `strlen`
and the 64-bit division routines by their names and runs host code in
their place, which is why no one should hand-tune them.

## C++

A C++ program links `libs32cxx` before the C library, for what the
language itself needs: `operator new` and `delete`, the guards that
make a static local initialized once, exceptions and the unwinder that carries them up
the stack, run-time type information, and the standard exception
classes.  A program that uses the standard library links libc++ and
libc++abi instead, which the toolchain image carries; `s32c++` does
that.
