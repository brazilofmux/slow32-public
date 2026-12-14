# The Host Interface

A SLOW-32 program has no devices.  It cannot open a file, read the
keyboard or ask the time by itself: the host does each of these for
it.  The program writes a request into a window of memory it shares
with the host, executes YIELD, and finds the answer in the window
when it goes on.  This chapter describes that window and the rules
every request follows; chapter 13 describes the requests one by one.

Two things a program can do without the window.  `DEBUG` writes one
byte to the host's standard output, and `HALT` stops the machine
(chapter 7).  Everything else (files, standard input, the command
line, the environment, the clock, sockets, the terminal) goes through
the window.

## The window

A program has a window when its executable has flag 0x0080, and the
window is at `mmio_base` (chapter 11).  The linker sets both when it
is given `--mmio 64K`, as the compilers' drivers give it, and defines
`__mmio_base` there, which is how a program finds the window: it is
not at a fixed address.  The window is always 64 KB.  A program
without one that reads or writes where a window would be makes an
ordinary memory access, and usually faults.

Inside the window, by offset from `mmio_base`:

| Offset | Size | Name | Written by | |
|---|---|---|---|---|
| 0x0000 | word | `REQ_HEAD` | program | the next request slot it will fill |
| 0x0004 | word | `REQ_TAIL` | host | the next request it will take |
| 0x0010 | word | `DPC_HEAD` | host | the next completion slot it will fill |
| 0x0014 | word | `DPC_TAIL` | program | the next completion it will read |
| 0x0800 | 64 × 16 | completion ring | host | asynchronous completions |
| 0x1000 | 256 × 16 | request ring | program | requests |
| 0x2000 | word | `RESP_HEAD` | host | the next response slot it will fill |
| 0x2004 | word | `RESP_TAIL` | program | the next response it will read |
| 0x3000 | 256 × 16 | response ring | host | responses |
| 0x4000 | 48 KB | data buffer | both | what requests carry and return |

Everything in the window is 0 when the program starts.  The other
offsets below 0x4000 are unused, and a program must not count on what
they hold.  The indices and the rings are read and written as aligned
words; the data buffer may be read and written a byte, a halfword or
a word at a time.  A program never writes what the table says the
host writes.

## Requests and responses

Every entry of every ring is four words:

| Word | In a request | In a response |
|---|---|---|
| +0 `opcode` | what to do | the request's opcode |
| +4 `length` | a count of bytes, as the opcode says | a count of bytes, or the error number |
| +8 `offset` | where in the data buffer | the request's offset |
| +12 `status` | a file descriptor, flags or an argument | the result |

The indices are entry numbers, not byte offsets: entry *i* of a ring
is 16 × *i* bytes from its start, and an index counts modulo the
ring's size, 256 for requests and responses and 64 for completions.
A ring is empty when its head equals its tail and full when one more
entry would make them equal, so it holds one fewer entries than it
has slots.  A program stores an index already reduced, 255 + 1 as 0.

To make a request, a program

1. puts what the request carries in the data buffer;
2. waits, executing YIELD, while the request ring is full;
3. writes the four words of request entry `REQ_HEAD`;
4. adds 1 to `REQ_HEAD`;
5. executes YIELD until `RESP_HEAD` differs from `RESP_TAIL`;
6. reads response entry `RESP_TAIL`, and adds 1 to `RESP_TAIL`;
7. reads what the request returned from the data buffer.

The host, when its turn comes, takes every request from `REQ_TAIL` up
to `REQ_HEAD` in order, does each, writes its response at
`RESP_HEAD`, and moves both indices on.  It takes a request only when
the response ring has room for the answer, and it never changes a
request entry.

A program may queue several requests before one YIELD.  The host does
them in order, and each sees the data buffer as the ones before it
left it.  The data buffer is one scratch area for everything: the C
library puts every request's data at offset 0, has one request
outstanding at a time, and copies each answer out before the next.

The `offset` word of a request that uses the data buffer must be
under 49,152, its size, or the request fails as malformed (below).
Two requests use the word otherwise, for an address in the program's
memory, and are described with them in chapter 13.

This program makes two requests by hand, the way the C library does.
The first writes four bytes to standard output (opcode 0x03, WRITE:
`status` is the file descriptor, `length` the count, and the response
says how many were written).  The second has an opcode no host
defines:

```{.asm .run}
        .text
        .globl  main
# request: r3 opcode, r4 length, r5 offset, r6 status word.
# Returns the response's status in r1 and its length in r2.
request:
        lui     r10, %hi(__mmio_base)
        addi    r10, r10, %lo(__mmio_base)
        ldw     r11, r10+0          # REQ_HEAD
        slli    r12, r11, 4
        lui     r13, 1
        add     r12, r12, r13       # the ring is at +0x1000
        add     r12, r12, r10
        stw     r12+0, r3           # the descriptor
        stw     r12+4, r4
        stw     r12+8, r5
        stw     r12+12, r6
        addi    r11, r11, 1
        andi    r11, r11, 255
        stw     r10+0, r11          # REQ_HEAD + 1
        lui     r13, 2
        add     r13, r13, r10       # RESP_HEAD, RESP_TAIL at +0x2000
wait:
        yield
        ldw     r11, r13+0          # RESP_HEAD
        ldw     r12, r13+4          # RESP_TAIL
        beq     r11, r12, wait
        slli    r14, r12, 4
        lui     r15, 3
        add     r14, r14, r15       # the response ring is at +0x3000
        add     r14, r14, r10
        ldw     r2, r14+4           # length
        ldw     r1, r14+12          # status
        addi    r12, r12, 1
        andi    r12, r12, 255
        stw     r13+4, r12          # RESP_TAIL + 1
        jalr    r0, r31, 0

main:
        addi    sp, sp, -16
        stw     sp+0, lr
        lui     r10, %hi(__mmio_base)
        addi    r10, r10, %lo(__mmio_base)
        lui     r11, 4
        add     r11, r11, r10       # the data buffer, +0x4000
        lui     r12, %hi(hello)
        addi    r12, r12, %lo(hello)
        ldw     r13, r12+0          # "hi!\n" into the buffer
        stw     r11+0, r13
        addi    r3, r0, 0x03        # WRITE
        addi    r4, r0, 4           # 4 bytes
        addi    r5, r0, 0           # at buffer offset 0
        addi    r6, r0, 1           # to fd 1
        jal     r31, request
        stw     sp+4, r1            # bytes written
        addi    r3, r0, 0x11        # no such request
        addi    r4, r0, 0
        addi    r5, r0, 0
        addi    r6, r0, 0
        jal     r31, request
        addi    r5, r1, 0           # status
        addi    r6, r2, 0           # errno
        ldw     r4, sp+4
        lui     r3, %hi(fmt)
        addi    r3, r3, %lo(fmt)
        jal     r31, printf
        addi    r1, r0, 0
        ldw     lr, sp+0
        addi    sp, sp, 16
        jalr    r0, r31, 0

        .section .rodata
hello:  .ascii  "hi!\n"
fmt:    .asciz  "wrote %d; then status %d, errno %d\n"
```
```{.output}
hi!
wrote 4; then status -1, errno 22
```

`printf` and the WRITE both reach standard output through the same
window, each in its turn: the C library sends a line of standard
output when it is complete (chapter 14).

## Service points

The host does its work only when the program executes YIELD or HALT.
Storing to `REQ_HEAD` does nothing by itself.  At such a *service
point* the host

1. delivers the timers that are due and the reads that have finished
   to the completion ring (chapter 13);
2. does every queued request, in order;
3. delivers timers and reads again, so that a timer that expired
   while a request slept is there when the program goes on.

The program is stopped throughout.  The host may read and write the
program's memory during a service point, for the few requests that
work there directly, and at no other time.  In a program without a
window, YIELD does nothing.

## Ending a program

A program with a window can stop in two ways, and the C libraries
use both:

- **An exit request**, opcode 0x09.  The host puts the request's
  `status` word in `r1`, writes a response, and stops when the YIELD
  ends.  Requests queued after it are not done.  The clang toolchain's
  `exit` runs the `atexit` functions, flushes its files, and makes
  this request.
- **HALT.**  The host first holds a service point, so that a request
  still queued (an exit request among them) is done, and then stops.
  The self-hosted toolchain's `exit` puts the status in `r1` and halts.

Either way the program's exit status is `r1` when the machine stops,
of which a POSIX host passes on the low eight bits.  When it stops,
the host releases whatever the program had of it: it restores the
terminal, removes the files a service made for itself, and closes
every file.

## Status and errors

The `status` word of a response is the result, and its meaning is the
opcode's (0, a count of bytes, a file descriptor), except for three
values:

| `status` | Name | Meaning |
|---|---|---|
| 0xFFFFFFFF | ERR | the request failed; `length` is the error number |
| 0xFFFFFFFE | EINTR | a sleep was interrupted; what it returned is good |
| 0xFFFFFFFD | EOF | the end of a directory or of the terminal's input |

The error numbers are Linux's, whatever the host: `ENOENT` is 2,
`EINVAL` 22, `EAGAIN` 11, `ENOTEMPTY` 39.  A host on another system
translates its own (on macOS `EAGAIN` is 35 and `ENOTEMPTY` 66, and
a program still sees 11 and 39), and reports an error the table does
not have as `EIO`, 5; appendix B lists the numbers.  A request that is
malformed (a length or offset out of range, a flag or a choice no
request has) fails with `EINVAL`.  A request the host's policy
refuses (below) fails with `EPERM`, 1.  Any other failure reports its
cause: `ENOENT` for a file that is not there, `EBADF` for a file
descriptor that is not open.

Both C libraries set `errno` to the error number when a request fails
(to `EIO` if the response carries none), and leave it alone when one
succeeds.  One request breaks the
pattern: reading a character (GETCHAR) at the end of standard input
answers ERR with a `length` of 0, which is C's `EOF` and is what
existing programs test for.

## File descriptors

The host keeps a table of 128 file descriptors for the program.  At
the start, 0, 1 and 2 are the host's own standard input, output and
error, and the rest are free.  Opening a file, a directory or a
socket takes the lowest free number; files, directories and sockets
share one numbering.  Closing 0, 1 or 2 frees the number without
closing the host's stream, and the next file opened may get it.

The requests that write or read one character, and DEBUG, always use
the host's standard streams, whatever the table says.  Reading a
character, reading file descriptor 0, and the terminal service's
key reads all take bytes from the same standard input, in order, so
a program may use any mixture of them.

## Completions

A few requests finish later: a timer, a read that waits for its data,
a wait for any of several files to be ready.  Their results come
through the completion ring at offset 0x0800, which the host fills
and the program empties.  The host writes it only at a service point
and inside two requests, POLL and CLOSE, and the
program takes an entry whenever it likes, by reading it and adding 1
to `DPC_TAIL`.  Its entries are four words, like the other rings':

| Event | opcode | length | offset | status |
|---|---|---|---|---|
| a timer fired | 0x32 | 0 | the timer | the program's cookie |
| a posted read finished | 0x0E | bytes read | where they went | the program's cookie |
| a file is ready | 0x34 | 0 | the file descriptor | why |

Chapter 13 describes the three requests that make them.

## Services by name

The opcodes 0x80 to 0xEF belong to no request until a program asks
for a *service* by name and the host gives it a range of them.  There
are three services: `"term"`, a terminal for full-screen programs;
`"tube"`, a screen a program can draw on and a viewer can watch; and
`"crypto"`, the host's own cryptography (a host built without a
cryptographic library has no such service).  Five fixed requests
negotiate them:

| Opcode | Request | |
|---|---|---|
| 0xF0 | SVC_REQUEST | the service named in the data buffer, please |
| 0xF1 | SVC_RELEASE | done with it |
| 0xF2 | SVC_QUERY | would it be given? |
| 0xF3 | SVC_LIST | which services does this host have? |
| 0xF4 | SVC_VERSION | the negotiation protocol's version, 1 |

The host chooses where the range begins, the lowest place from 0x80
where it fits, and SVC_REQUEST returns, in the data buffer, the
first opcode, how many there are and the service's version; the
program then addresses the service's operations as that first opcode
plus a number of its own.  A service grows only at
the end of its range, raising its version, so a program that wants an
operation added later checks that the range it was given reaches it.

Whoever runs the host may refuse services to the program, with
`--deny` and `--allow` and a list of names.  A name on the deny list
is refused; if there is an allow list, a name not on it is refused
too.  The same names govern the fixed requests:

| Name | Requests |
|---|---|
| `fs` | files and directories, except reading and writing 0, 1 and 2 |
| `time` | the clock, sleeping, timers and waiting |
| `exec` | running another program |
| `net` | sockets |
| `env` | the environment |

The standard streams, the command line and the exit request belong to
the program and are never refused, so a program denied `fs` and `env`
can still print and read its arguments.

## Unknown opcodes

A request whose opcode no host defines, or in the range of no service
the program holds, fails with `EINVAL`, as the second request of the
example did.  Appendix B lists the opcodes that are defined.
