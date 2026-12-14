# The Engines

A machine, in this manual, is any program that runs a SLOW-32
executable as the earlier chapters describe.  The tree has four that
run everything, from a reference interpreter that checks every access
to a translator that runs the program as host code, and two more for
the bootstrap.  This chapter says what each is for, how to run it,
what they must agree on, and where they may differ.

## Four machines and two more

| Engine | Kind | Source | Speed |
|---|---|---|---|
| `slow32` | interpreter, the reference | `tools/emulator` | ~240 MIPS |
| `slow32-fast` | interpreter over pre-decoded instructions | `tools/emulator` | ~505 MIPS |
| `slow32-dbt` | dynamic binary translator | `tools/dbt` | ~8 BIPS |
| `qemu-system-slow32` | QEMU, with a SLOW-32 target | `qemu-backend` | ~4 BIPS |
| `s32-emu` | the bootstrap's interpreter | `selfhost/stage00` | ~24 MIPS |
| `dbt-x64`, `dbt-a64` | the DBT, compiled by the self-hosted compilers | `selfhost/stage08-cross-*` | |

The speeds are millions and billions of SLOW-32 instructions a
second on one benchmark (`benchmark_core`) on an Apple M5 Max in 2026,
and are there to give the proportions; `docs/EMULATORS.md` has the
measurements, with the machine and date of each.  A
DBT runs about thirty times as fast as the reference interpreter, and
the reference interpreter is the one to believe.

The first three are C, built by `make` in the tree, and share two
pieces: the loader (`s32x_loader.h`, chapter 11) and the host
interface (`mmio_ring.c`, chapters 12 and 13).  qemu has its own of
each.

## What they must agree on

A machine conforms if, for every executable, it writes the same bytes
to standard output and standard error as the reference and ends with
the same exit status.  Three things are excepted:

- what the specification calls **Unspecified**, which no program may
  depend on: whether an access between two regions faults, for one
  (the reference and slow32-fast fault; the DBT faults below the stack
  but a few KB later at most; qemu does not check);
- the host's own lines: a banner, statistics, and anything else the
  engine says of itself;
- the wording of a fault's diagnostic.  The kind of fault, and the
  exit status that names it (chapter 7), are the same everywhere.

A store into the code, on each:

```
$ slow32 f.s32x
Memory fault: Failed to write 4 bytes at 0x00000010 (PC=0x00000004 ...)
$ slow32-fast f.s32x
Error: Write out of bounds or to protected memory at 0x00000010
$ slow32-dbt f.s32x
DBT: Memory fault at PC=0x00000004, addr=0x00000010
$ qemu-system-slow32 -machine slow32-tcg -nographic -kernel f.s32x
Memory fault: Failed to write 4 bytes at 0x00000010 (PC=0x00000004 ...)
```

All four end with status 139.  (The reference interpreter and
slow32-fast also print their banner and statistics unless given
`-q`.)

Beyond that the engines may differ in ways a program can see only by
looking for them:

- **Mathematics.** The DBT and qemu run some math functions as the
  host's own (chapter 14), whose last bit may differ from the
  library's.  `errno` is the same everywhere; `slow32-dbt -I` runs
  the library's own functions.
- **Optional requests.** READ_DIRECT is the DBT's alone (chapter 13);
  the C library falls back without it.
- **The tube service** is not in qemu, nor the policy options, nor
  the host options other than `S32_CLOCK` (chapter 13).
- **Speed**, and so anything a program measures with the clock.  For
  tests, `S32_CLOCK=step` gives every engine the same clock.

## Running a program

Every engine takes the executable's name, then the program's
arguments:

```
slow32 [options] prog.s32x [-- args...]
slow32-fast [options] prog.s32x [args...]
slow32-dbt [options] prog.s32x [args...]
qemu-system-slow32 -machine slow32-tcg -nographic -monitor none \
    -kernel prog.s32x [-append "args..."]
```

`s32run prog.s32x [args...]` runs the DBT, and `-i`, `-f` or `-q`
chooses the reference interpreter, slow32-fast or qemu instead,
passing the arguments in the way each wants.  It is what the
container images give a program to run with.  `--deny` and `--allow`
(chapter 12) come before the program's name, on the three C engines.

## The reference interpreter

`slow32` decodes and checks each instruction as it comes: every
access against the regions of chapter 2, every fetch against the
code, every rule of the earlier chapters as they are written.  It is
the slowest of the four and the one the others are compared with.  It
is also the one to debug on:

| Option | |
|---|---|
| `-s` | stop before each instruction and wait for Enter |
| `-t` | print each instruction as it runs |
| `-r` | print each register as it changes |
| `-b ADDR` | stop at an address (up to 16 of them) |
| `-w START-END` | report every write to a range of memory |
| `-c N` | stop after N instructions |
| `-p FILE` | write how many times each address ran, for a profile |
| `-m` | memcheck (below) |
| `-q` | no banner or statistics |

**Memcheck** (`-m`, or `S32_MEMCHECK=1` in the environment) follows
every byte of memory, whether the program may use it, and every bit
in memory and the registers, whether it has been given a value.  It reports
a read of memory that is not the program's (a dead stack frame, a
freed block, address 0) and a value never set that decides a branch,
makes an address or goes to the host,
which a program's output shows only by chance.  It runs the same
instructions and prints the same bytes as without it.
`tools/emulator/memcheck.h` says what it sees and what it cannot.

## slow32-fast

`slow32-fast` decodes the whole program once, when it loads it, and
then runs the decoded instructions, about twice as fast as the
reference.  It checks every access as the reference does.  `-c N`
stops it after N instructions, `-p` samples where the program is
every second, and Ctrl-C prints the registers before it stops.

## The DBT

`slow32-dbt` translates the program, a piece at a time as it first
runs, into the host's own instructions (x86-64 or AArch64), and runs
those.  A piece is a basic block grown along its likely path into a
superblock, with the guest's busiest registers kept in host registers
and each piece chained straight to the next.  The translation returns
to the DBT itself only at YIELD, HALT, DEBUG or a fault, which is
where the host interface is serviced; SLOW-32 has no interrupts, so a
piece never has to stop in its middle.  It checks every access
against the regions, as the specification requires.  The gap below
the stack it maps inaccessible, in host pages, so that a stack
overflow faults there as on the reference, at no cost per
instruction; the few KB at either end that do not fill a host page
go unchecked.

It also runs some library routines as the host's own, found by their
names in the executable's symbol table: `memcpy`, `memset`, `memmove`,
`memcmp`, `memchr`, `strlen`, the math functions of chapter 14, and
the routines a library marks as hookable (the 64-bit division
routines, and some of the COBOL run time's).  `-I` turns all of that
off, and `-H` only the marked ones.

Its other options are for its own development: `-s` and `-p` print
statistics and where its time went, `-1` to `-4` choose simpler
stages of translation, and `--paranoid` runs the reference's logic
beside every translated block and stops at the first difference.

## qemu

`qemu-system-slow32` is QEMU with a SLOW-32 target: its own
translator (TCG) and its own host interface, written separately from
the other three.  That is its use: a second implementation of the
whole specification, whose mistakes are not the others' mistakes.  It
runs the program as QEMU's `-kernel`, its arguments as `-append`, and
has the services `term` and `crypto` but not `tube`.  Its source is a
QEMU tree; this one keeps a copy of the SLOW-32 parts in
`qemu-backend`.

## The bootstrap's machines

`s32-emu` is the first thing the self-hosted bootstrap builds: an
interpreter of about a thousand lines of portable C, which needs
nothing but a host C compiler.  It runs the Forth kernel that starts
the chain (stage01), and can run every stage after it; when the DBT
has been built the bootstrap uses that instead, for speed.  It has the
integer instructions and the host requests the stages use, and
nothing else.

The self-hosted cross compilers, `cc-x64` and `cc-a64`, compile the
DBT itself, as `dbt-x64` and `dbt-a64`: a DBT with no line of its
code compiled by a compiler from outside the tree.  They run without
the math stubs, the library's own functions in their place.

## Checking an engine

The tree's harnesses hold the engines to the reference:

- `regression/run-differential.sh` runs every regression test on
  every engine under the conditions of the specification's section 9
  and compares each with the reference.  `SLOW32_FAST=PATH` puts
  another engine in slow32-fast's place.
- `regression/run-kit-differential.sh` does the same for programs the
  self-hosted compiler built, whose instruction choices differ from
  clang's.
- `regression/fuzz/isafuzz.py` writes random machine code, every
  Unspecified case avoided, and requires every engine (the DBT in
  seven modes) to print what the reference prints.
- `selfhost/isa-conformance` checks the instructions one by one, on
  each engine, against results computed by a separate model of the
  machine.

An engine change is not done until all four agree.
