# Using the compiler

## The kit

stage08 cc and the tools it works with are SLOW-32 programs, and run
on a SLOW-32 emulator; together with the headers and the C library
they are the kit.  In the `slow32:kit` container image the kit is
`/opt/slow32/kit`:

| File | What it is |
|---|---|
| `cc.s32x` | the compiler: C to SLOW-32 assembly |
| `s32-as.s32x` | the assembler: assembly to an object, `.s32o` |
| `s32-ld.s32x` | the linker: objects and archives to an executable, `.s32x` |
| `s32-ar.s32x` | the archiver: objects to an archive, `.s32a` |
| `selfhost/include` | the headers |
| `selfhost/crt0.s32o` | the start-up code, linked first |
| `selfhost/libm.s32a` | the mathematics library |
| `selfhost/libc.s32a` | the rest of the C library |

`scripts/build-kit.sh DIR` makes the same files from the tree.  In the
tree itself they are in `selfhost/stage08`, its `lib/` holding the
library's objects one by one.

## s32kcc

`s32kcc` makes an executable from C sources in one step:

```
s32kcc [option | file]...
```

```
$ s32kcc hello.c
hello.s32x
$ s32run hello.s32x
hello, world
```

It runs the compiler, the assembler and the linker in turn, each on
the emulator, and prints the name of the file it wrote.  A file is
taken by its name's end: a `.c` file is compiled, a `.s` file
assembled, and objects (`.s32o`) and archives (`.s32a`) are linked as
they are, all in the order given, ahead of the kit's libraries.  The
program is named after the first file, ending `.s32x`, unless `-o`
names it.  The assembly and objects it makes on the way are left in a
directory of its own, and removed.

| Option | Meaning |
|---|---|
| `-o file` | the executable; with `-c`, the object, for one source |
| `-c` | compile only: an object for each source, named after it, in the current directory |
| `-I dir`, `-D name[=value]` | to the compiler (below) |
| `-L dir`, `-lNAME` | to the linker: `-lNAME` is `libNAME.s32a`, linked where it stands among the files |
| `--heap-size SIZE`, `--stack-size SIZE`, `--mem-size SIZE` | to the linker (below) |

The compiler's messages are written to standard error: a warning does
not stop the build, and an error does, with exit status 1.  The
assembler's and the linker's are written only when they fail, with
the same status.  A command line it does not take -- an option it
does not know, a file it does not know what to do with -- is exit
status 2.  `KIT` names the kit, if it is not `/opt/slow32/kit`, and
`EMU` the engine the tools run on, `slow32-dbt` unless it says
otherwise.

## The steps by hand

What `s32kcc prog.c` does, with `K` for the kit and the emulator in
front of each tool:

```
slow32-dbt $K/cc.s32x -I $K/selfhost/include prog.c prog.s
slow32-dbt $K/s32-as.s32x prog.s prog.s32o
slow32-dbt $K/s32-ld.s32x -o prog.s32x --mmio 64K \
    $K/selfhost/crt0.s32o prog.s32o \
    $K/selfhost/libm.s32a $K/selfhost/libc.s32a
```

The compiler takes one source and writes one assembly file:

```
cc.s32x [-I dir]... [-D name[=value]]... [-mlong-calls] input.c output.s
```

| Option | Meaning |
|---|---|
| `-I dir`, `-Idir` | look for headers in `dir` (below) |
| `-D name`, `-Dname` | `#define name 1` |
| `-D name=value` | `#define name value`, the value as written |
| `-mlong-calls` | form the address of every function called, and call through a register |

Any other option is refused, and so is a third file name.  A call
reaches a function within a megabyte of it; past that the linker
puts a jump to it within reach, so `-mlong-calls` is seldom wanted.

A header named in quotes, `#include "x.h"`, is looked for in the
directory of the file that includes it, then in the directory of the
source being compiled, then in each `-I` directory in order; one in
angle brackets, `#include <x.h>`, only in the `-I` directories.  After
those, both are looked for in `selfhost/stage08/include` and
`include` under the current directory.  The kit's headers are found
only through `-I`: the compiler does not know where the kit is.

`S12CC_STATS=1` in the environment has the compiler write its
optimizer's counters to standard error after the assembly.

The linker's options:

| Option | Meaning |
|---|---|
| `-o file` | the executable to write; required |
| `--mmio SIZE` | the window to the host (chapter 18); C programs need `64K` |
| `--heap-size SIZE` | the heap, or `max`: up to the stack |
| `--stack-size SIZE` | the stack, 1 MB unless this says otherwise |
| `--mem-size SIZE` | the whole address space |
| `-L dir`, `-lNAME` | find `libNAME.s32a` in the `-L` directories |

A size is a number of bytes, or of kilobytes or megabytes with `K` or
`M` after it.  The files are read in the order given: `crt0.s32o`
first, then the program's objects, then the archives, the mathematics
library before the C library, whose `errno` it sets.  A member of an
archive is linked when it defines a symbol that is wanted at that
point.

## Messages

The compiler stops at the first error.  An error names the file and
the line, says what is wrong, and shows the line when it can; the
exit status is 1, and no assembly is written.  Compiling this as
`a.c`:

```{.c .refuse expect="expected ';' before 'return'"}
int twice(int a)
{
    int b = a * 2
    return b;
}
```

```
a.c:4: error: expected ';' before 'return'
  |     return b;
```

A warning is written the same way, and compiling goes on:

```{.c .warn expect="discards qualifiers"}
char *first(const char *s)
{
    return s;
}
```

```
a.c:3: warning: conversion discards qualifiers from the pointed-to type
```

A header that cannot be found is an error at the line that names it:

```{.c .refuse expect="ex.c:2: error: cannot find include file"}
#include <stdio.h>
#include "config.h"
```

What is an error and what a warning follows clang's default settings
(chapter 1).  There is no option to turn a warning off or into an
error.

## A program of several files

Each source is compiled and assembled to an object of its own, and the
objects are linked together.  A header declares what the files share:

```{.file name="stats.h"}
struct stats { double mean; long long sum; int n; };
struct stats summarize(const int *v, int n);
```

```{.file name="stats.c"}
#include "stats.h"

struct stats summarize(const int *v, int n)
{
    struct stats s = { 0, 0, n };
    for (int i = 0; i < n; i++)
        s.sum += (long long)v[i] * v[i];
    s.mean = n ? (double)s.sum / n : 0;
    return s;
}
```

```{.c .run opts="stats.c"}
#include <stdio.h>
#include "stats.h"

int main(void)
{
    int v[] = { 3, 1, 4, 1, 5, 9, 2, 6 };
    struct stats s = summarize(v, 8);
    printf("n %d, sum of squares %lld, mean %.3f\n",
           s.n, s.sum, s.mean);
    return 0;
}
```

```{.output}
n 8, sum of squares 173, mean 21.625
```

```
$ s32kcc main.c stats.c
main.s32x
```

or a file at a time, and the objects linked:

```
$ s32kcc -c main.c stats.c
main.s32o
stats.s32o
$ s32kcc main.s32o stats.s32o
main.s32x
```

Objects used by several programs go in an archive, which the
archiver makes:

```
$ slow32-dbt $K/s32-ar.s32x rc libstats.s32a stats.s32o
$ s32kcc main.c -L . -lstats
main.s32x
```

The archiver's operation is its first argument: `r` adds the files
named, replacing a member of the same name, and `c` makes the archive
if it is not there (`rc` is the usual pair); `t` lists the members, `x`
writes them out as files, `p` writes them to standard output, `d`
deletes the members named and `m` moves them to the end.  The symbol
index the linker reads is always made.

A symbol no object defines stops the link:

```
error: unresolved symbol: summarize
error: link failed due to errors
```

## Objects from clang

clang for SLOW-32 writes the same object format, and lays out and
calls as stage08 cc does, so an object from either links with objects
from the other (chapter 18).  `stats.c` above compiled by clang links
with `main.c` compiled by stage08 cc:

```
$ clang --target=slow32-unknown-none -O2 -c stats.c -o stats.s32o
$ s32kcc main.c stats.s32o
main.s32x
```

and the program prints the same.  Linked with the kit's library, as
here, a clang object needs nothing more.  A stage08 object linked
with clang's run-time library instead (`runtime/`) needs
`selfhost/stage08/builtins64.s` assembled beside it if it multiplies
`long long`: stage08 cc calls `__muldi3` for that, which clang's
library does not have, clang doing it inline.

## Running a program

An executable runs on any SLOW-32 engine:

```
slow32-dbt prog.s32x [argument...]
```

`slow32-dbt` is the fastest, `slow32` the reference interpreter;
`s32run` in the container images chooses one.  The arguments after
the program's name are its own.  Its standard input, output and error
are the engine's, and its environment is the engine's environment.

```{.c .run args="one two" env="GREETING=hello" status="2"}
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char *argv[])
{
    for (int i = 1; i < argc; i++)
        printf("argument %d: %s\n", i, argv[i]);
    const char *g = getenv("GREETING");
    printf("GREETING is %s\n", g ? g : "not set");
    char line[80];
    if (fgets(line, sizeof line, stdin))
        printf("read: %s", line);
    return argc - 1;
}
```

```{.input}
a line of input
```

```{.output}
argument 1: one
argument 2: two
GREETING is hello
read: a line of input
```

`argv[0]` is the program's name as the engine was given it.  The value
`main` returns, or `exit` is given, is the engine's exit status, of
which the host keeps the low 8 bits: `exit(-1)` is 255, as on Unix.

A program that writes outside its memory -- through a bad pointer, or
past the end of its stack by recursing too deep -- is stopped by the
engine, with a message on standard error and exit status 139:

```
Memory fault: Failed to write 1 bytes at 0x0FEFEF70
(PC=0x00000054 SP=0x0FEFEF70)
```
