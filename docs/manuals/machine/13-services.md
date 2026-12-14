# The Host's Services

This chapter goes through the requests a program can make of the
host, family by family: files and the standard streams, directories,
time, timers and waiting, sockets, the command line and the
environment, and the three services a program asks for by name.  For
each it gives what a request carries and what comes back, and which C
function makes it.  Appendix B lists every opcode on one page.

The machine specification (`docs/SPEC.md`, section 8) is the last word
on every request, down to which error comes first when a request has
two things wrong with it.  This chapter gives the rules a program
needs and leaves those cases there.

## How requests are written down

In the tables below, *off* is the request's `offset` word, a place in
the data buffer; *status* and *length* are the request's words of
those names; and "returns *n*" means that the response's `status` is
*n*.  A request that fails answers ERR with an error number in
`length` (chapter 12); the tables name the errors that are particular
to a request, not the ones every request can give.

Many requests take a **path**: *length* bytes of it at *off*, which
must fit in the data buffer.  The host adds a NUL after them, so a
program may count its own NUL or not.  A relative path is relative to
the host's current directory, which `CHDIR` changes.

Numbers wider than a word are two words, the low one first.  A
**timepair** is 16 bytes: the seconds as two words, the nanoseconds
(under 10⁹) as a word, and a word of 0.

## The standard streams and files

| Op | Name | Request | Returns | C |
|---|---|---|---|---|
| 0x00 | NOP | nothing | 0 | |
| 0x01 | PUTCHAR | a byte at *off* | 0 | |
| 0x02 | GETCHAR | | 0, the byte at *off* | `getchar` |
| 0x03 | WRITE | *status* fd, *length* bytes at *off* | the count written | `write` |
| 0x04 | READ | *status* fd, *length* the most to read | the count read, at *off*; 0 at the end | `read` |
| 0x05 | OPEN | a path; *status* the flags | a new fd | `open`, `fopen` |
| 0x06 | CLOSE | *status* fd | 0 | `close` |
| 0x07 | SEEK | *status* fd; at *off* a byte of whence and, at *off* + 4, the distance | the new position | `lseek` |
| 0x09 | EXIT | *status* the exit status | (chapter 12) | `exit` |
| 0x0A | STAT | a path and *status* −1, or *status* fd | 0, a stat block at *off* | `stat`, `fstat` |
| 0x0B | FLUSH | | 0 | |
| 0x0C | READ_DIRECT | as READ, but *off* is an address in the program's memory | the count read | `fread` |
| 0x0D | FTRUNCATE | *status* fd, the new size at *off* | 0 | `ftruncate` |
| 0x0F | FCNTL | *status* fd, *length* the command, *off* its argument | as the command says | `fcntl`, `dup` |
| 0x10 | EXEC | `path\0arg\0…` at *off*; *status* −1, or an fd for the child's streams | the child's exit status | `s32_execv` |

A WRITE or a READ does one write or read on the host and may do fewer
bytes than were asked for, as the POSIX calls may.  A READ that
returns 0 is at the end of the file.  Writing to a pipe or a socket
whose other end has closed fails with `EPIPE`; the program is not
stopped by a signal.

OPEN's flags are the machine's own, not the host's:

| Bit | Meaning |
|---|---|
| 0x01 | read |
| 0x02 | write; with 0x01, read and write |
| 0x04 | append |
| 0x08 | create, if not there, with permissions 0644 less the host's umask |
| 0x10 | truncate |
| 0x20 | with create: fail with `EEXIST` if it is there |

`fopen` asks for 0x01 for `"r"`, 0x1A for `"w"`, 0x0E for `"a"`, adds
0x03 for `"+"` and 0x20 for `"x"`.

SEEK's whence is 0 from the start, 1 from where the file is and 2 from
its end.  Positions are 32 bits: a file of 2 GB or more is not
supported.

STAT's block is 112 bytes: the device and the inode, the mode (the
traditional Unix type and permission bits, 0100000 for a regular
file and 0040000 for a directory), the link count, owner and group,
the size, the block size and the number of 512-byte blocks, and the
three times, each as a seconds doubleword and a nanoseconds word.
`LSTAT` (0x24, below) fills the same block.

READ_DIRECT reads straight into the program's memory, saving a copy
through the data buffer.  It is optional: the DBT does it, the other
engines answer `EINVAL`, and the C library, on the first `EINVAL`,
uses READ for the rest of the run.

FCNTL's commands are 0 to duplicate a file descriptor (the lowest
free number at or above the argument), 1 and 2 to read and set the
close-on-exec bit, and 3 and 4 to read and set the file's flags, of
which only append (0x04) and non-blocking (0x0800) can be changed.
The host does not change the flags of 0, 1 and 2 while they are its
own streams, which it shares with whatever started it.

EXEC runs another SLOW-32 executable (it is not `exec`: the program
waits, and goes on afterwards), whose name must end in `.s32x`,
on the same engine, with the same policy (chapter 12), and waits for
it.  It takes up to eleven arguments after the path; the child sees
the path as its `argv[0]`.  It returns the child's exit status, 255
if a signal ended the child, and 127 if the child could not be
started.

FLUSH flushes the host's own standard output and error, which matters
only to what the host buffers: WRITE is not buffered on the host, and
`fflush` needs only WRITE.

This program writes a file, measures it, renames it, reads it back
and removes it:

```{.c .run}
#include <errno.h>
#include <stdio.h>
#include <sys/stat.h>

int main(void)
{
    struct stat st;
    FILE *f = fopen("notes.txt", "w");

    fputs("one\ntwo\n", f);
    fclose(f);
    stat("notes.txt", &st);
    printf("size %ld\n", (long)st.st_size);
    rename("notes.txt", "old.txt");
    f = fopen("notes.txt", "r");
    printf("open again: %s, errno %d\n", f ? "yes" : "no", errno);
    f = fopen("old.txt", "r");
    char line[16];
    while (fgets(line, sizeof line, f))
        printf("read %s", line);
    fclose(f);
    printf("remove: %d\n", remove("old.txt"));
    return 0;
}
```
```{.output}
size 8
open again: no, errno 2
read one
read two
remove: 0
```

## Directories and paths

| Op | Name | Request | Returns |
|---|---|---|---|
| 0x20 | UNLINK | a path | 0 |
| 0x21 | RENAME | `old\0new\0` at *off*, *length* in all; *status* the bytes of `old` with its NUL | 0 |
| 0x22 | MKDIR | a path; *status* the permissions, 0 for 0755 | 0 |
| 0x23 | RMDIR | a path | 0 |
| 0x24 | LSTAT | a path | 0, a stat block at *off*, of a link itself |
| 0x25 | ACCESS | a path; *status* 0 exists, or any of 1 run, 2 write, 4 read | 0 |
| 0x26 | CHDIR | a path | 0 |
| 0x27 | GETCWD | *length* the room for it | its length with the NUL, the path at *off* |
| 0x28 | OPENDIR | a path | a new fd, a directory stream |
| 0x29 | READDIR | *status* the directory's fd | 0 and an entry at *off*, or EOF |
| 0x2A | CLOSEDIR | *status* the directory's fd | 0 |
| 0x2B | REWINDDIR | *status* the directory's fd | 0 |

A directory entry is 272 bytes: the inode as a doubleword; the type
(0 unknown, 1 FIFO, 2 character device, 4 directory, 6 block device,
8 regular file, 10 symbolic link, 12 socket); the length of the name;
and 256 bytes of the name, ending in NUL.  Entries come in the host's
order and include `.` and `..`.  A directory stream has a file
descriptor but is not a file: READ and WRITE on it fail with `EBADF`,
and CLOSE closes it as CLOSEDIR does.

## Time

| Op | Name | Request | Returns |
|---|---|---|---|
| 0x30 | GETTIME | *status* the clock: 0 the time of day, 1 monotonic, 2 the processor time used | 0, a timepair at *off* |
| 0x31 | SLEEP | a timepair at *off* | 0, or EINTR with what was left at *off* |
| 0x35 | GETTZ | a timepair, an instant, at *off* | 0, the local zone at that instant at *off* |
| 0x36 | FDPOLL | up to 128 pollfds at *off*, 8 bytes each; *status* the timeout in milliseconds, negative for none | how many are ready |

The time of day is UTC since 1970.  The monotonic clock never goes
back and starts somewhere unspecified.  The processor time is the
engine's own, which is the program's.  SLEEP stops the whole machine.

GETTZ's answer is 16 bytes: the zone's offset east of UTC in seconds,
1 if daylight saving time is in force and 0 if not, and the zone's
abbreviation in 8 bytes ending in NUL (`"UTC"` if the host has none).
The zone is the host's, normally its `TZ`.

FDPOLL is C's `poll`: each entry is a file descriptor (negative to be
skipped), the events asked for and the events found, as halfwords,
with Linux's bits (0x001 input, 0x004 output, 0x008 error, 0x010
hang-up, 0x020 not open).  It waits for the first, and has nothing to
do with the completion ring.

The clocks are the host's, so a program that prints the time prints
something different at each run.  For tests the host offers a step
clock instead (below, under host options), which moves a fixed amount
at each service point and makes every run alike.

## Timers, posted reads and waiting

Three requests put their results on the completion ring (chapter 12)
rather than in the response.  The C library has them in `<s32dpc.h>`.

| Op | Name | Request | Returns |
|---|---|---|---|
| 0x32 | TIMER_START | a timepair, the interval, at *off*; *status* a cookie | the timer's number, 0 to 7 |
| 0x33 | TIMER_CANCEL | *status* the timer | 0 |
| 0x0E | POST_READ | *status* fd, *length* the most to read, *off* an address in the program's memory; a cookie at buffer offset 0 | 0 |
| 0x34 | POLL | up to 8 fds at *off* | how many completions are waiting |

A **timer** goes off once, the interval after it was started, as a
completion carrying its number and its cookie.  Eight may be armed at
once; one that has gone off is free again, and one that is cancelled
never goes off.  When several are due, the one due first comes first.

A **posted read** reads into the program's own memory, not the data
buffer, when there is something to read, and its completion says how
many bytes came and where.  If the file has data at once, the read is
done at once and completes at once; otherwise the host keeps it, up
to eight at a time, and does it at the first service point at which
the file is ready.  The memory it reads into is the host's until the
completion is taken.

**POLL** sleeps until the completion ring has something in it, and
then says how much.  It waits for the timers, for the posted reads,
and for the files it names to have something to read, which it
reports as completions of their own (chapter 12's table).  With
nothing that could ever arrive it fails at once with `EAGAIN`, rather
than sleep for ever.

This program starts three timers, cancels one, and takes what comes:

```{.c .run}
#include <stdio.h>
#include <s32dpc.h>

int main(void)
{
    s32_dpc_t d;

    s32_timer_start(0, 30000000, 3);    /* 30 ms */
    s32_timer_start(0, 10000000, 1);    /* 10 ms */
    int late = s32_timer_start(0, 20000000, 2);
    s32_timer_cancel(late);
    while (s32_dpc_wait(&d) == 1)
        printf("timer %u fired, cookie %u\n", d.id, d.cookie);
    printf("nothing armed\n");
    return 0;
}
```
```{.output}
timer 1 fired, cookie 1
timer 0 fired, cookie 3
nothing armed
```

## Sockets

The host offers IPv4 TCP, and nothing else: no UDP, no Unix-domain
sockets, no name lookup.

| Op | Name | Request | Returns |
|---|---|---|---|
| 0x40 | SOCKET | *status* family, type << 8, protocol << 16 | a new fd |
| 0x41 | CONNECT | *status* fd, an address at *off* | 0, once connected |
| 0x42 | ACCEPT | *status* the listening fd | a new fd, the peer's address at *off* |
| 0x43 | SEND | as WRITE | |
| 0x44 | RECV | as READ | |
| 0x45 | SHUTDOWN | *status* fd, *length* 0 reading, 1 writing, 2 both | 0 |
| 0x46 | BIND | *status* fd, an address at *off* | 0 |
| 0x47 | LISTEN | *status* fd, *length* the backlog | 0 |
| 0x48 | GETSOCKNAME | *status* fd | 0, its address at *off* |
| 0x49 | GETPEERNAME | *status* fd | 0, the other end's address at *off* |
| 0x4A | SETSOCKOPT | *status* fd; level, option, size and value at *off* | 0 |
| 0x4B | GETSOCKOPT | *status* fd; level, option and room at *off* | the value's size, the value after them |

The family must be 2, the type 1 (a stream) and the protocol 0 or 6.
An address is 8 bytes, not POSIX's layout: the IPv4 address as a
little-endian word (127.0.0.1 is 0x7F000001), the port as a
little-endian halfword, and the family, 2.  The C library turns
`struct sockaddr_in` into this and back.  BIND sets `SO_REUSEADDR`
first.  The options a program may set or read are `SO_REUSEADDR`,
`SO_KEEPALIVE`, `SO_SNDBUF`, `SO_RCVBUF`, `SO_LINGER`, `SO_ERROR`,
`SO_TYPE` and `TCP_NODELAY`, by Linux's numbers.

A socket waits unless FCNTL makes it non-blocking; then READ, WRITE
and ACCEPT fail with `EAGAIN` instead of waiting, and CONNECT with
`EINPROGRESS`, after which the program waits with FDPOLL for the
socket to be writable and reads `SO_ERROR`.  A socket is closed with
CLOSE.

## The command line and the environment

| Op | Name | Request | Returns |
|---|---|---|---|
| 0x60 | ARGS_INFO | | 0; at *off* the count and the total bytes |
| 0x61 | ARGS_DATA | *status* where in the arguments, *length* how much | 0; *length* bytes copied, at *off* |
| 0x62 | ENVP_INFO | | as ARGS_INFO, for the environment |
| 0x63 | ENVP_DATA | | as ARGS_DATA |
| 0x64 | GETENV | a name at *off* | its value's length, the value at *off*; `ENOENT` if not set |

The arguments are one block of strings, each ending in NUL, with
`argv[0]`, the executable's path as the host was given it, first.  A
program reads the count and the size, and then the block in pieces
the size of the data buffer or less.  The environment is the host's,
`NAME=VALUE` strings in the same form.  The host refuses to start a
program whose arguments come to more than 64 KB, and gives a program
an empty environment if the host's comes to more than 128 KB.  The C
library does this before `main` (chapter 11) and `getenv` asks with
GETENV.

```{.c .run args="alpha beta"}
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv)
{
    for (int i = 1; i < argc; i++)
        printf("argv[%d] = %s\n", i, argv[i]);
    printf("HOME is %s\n", getenv("HOME") ? "set" : "not set");
    return 0;
}
```
```{.output}
argv[1] = alpha
argv[2] = beta
HOME is set
```

## The terminal service

A program that draws a whole screen asks for `"term"` (chapter 12)
and gets 19 operations, numbered from the first opcode the host gave:

| n | Name | |
|---|---|---|
| 0 | SET_MODE | *status* nonzero raw, 0 as it was |
| 1 | GET_SIZE | rows and columns at *off* |
| 2 | MOVE_CURSOR | *status* row << 16 \| column, from 1 |
| 3 | CLEAR | *status* 0 the screen, 1 to the end of the line, 2 to the end of the screen |
| 4 | SET_ATTR | *status* an SGR number: 0 normal, 1 bold, 7 reverse |
| 5 | READ_KEY | a byte of input, waiting for it |
| 6 | KEY_AVAIL | 1 if a key can be read without waiting |
| 7 | SET_COLOR | *status* foreground << 8 \| background, ANSI 0 to 7 |
| 8 | PUTC | the byte in *status* |
| 9 | PUTS | *length* bytes at *off* |
| 10 | SAVE_SCREEN | keep the screen, up to 8 deep |
| 11 | RESTORE_SCREEN | put the last kept screen back |
| 12 | BEGIN_UPDATE | draw nothing until END_UPDATE |
| 13 | END_UPDATE | paint what changed since BEGIN_UPDATE |
| 14 | READ_CHAR | a character of input, as a code point |
| 15 | SET_CURSOR | 0 hidden, 1 the terminal's own, 2 block, 3 underline, 4 bar |
| 16 | GET_LFLAG | the local modes of the terminal *off* |
| 17 | SET_LFLAG | set them |
| 18 | SET_CHARSET | 0 UTF-8, 437 the IBM PC's code page |

Raw mode is the one a full-screen program wants: no echo, no line
editing, every key as it is typed.  The service keeps a copy of the
screen, a *shadow*, as wide as the terminal when the service was
given and never resized; what a program writes goes to the terminal
and to the shadow.  Between BEGIN_UPDATE and END_UPDATE nothing goes
to the terminal, and END_UPDATE sends only the cells that changed,
which is what keeps a redrawn screen from flickering.  SET_CHARSET 437
makes the terminal take and give bytes in code page 437, for programs
whose text is in it.  The service's output goes to the host's
standard output, and when the service is released or the program
ends, the host puts the terminal back as it found it.  The C library
offers it in `<term.h>`, and `<termios.h>` reaches the local modes.

The exact bytes the service sends, which a test may compare, are in
the specification, section 8.14.

## The tube service

`"tube"` is a screen a program draws on and a viewer watches, in
another window or another process; without a viewer, the host can
keep each frame in a file.  It has three modes: `vec`, lines and
points drawn from a display list; `fb`, a frame of pixels up to 640
by 480 with a palette; and `ppu`, tiles and sprites.  The program
describes a frame in its own memory and makes a PRESENT request; the
host copies what it needs at that service point.  Keys typed in the
viewer come back as events, which POLL can wait for.  The C library
offers it in `<tube.h>`, and `docs/TUBE.md` describes it.  qemu does
not have it.

## The crypto service

`"crypto"` computes message digests, HMACs and random bytes with the
host's own cryptographic library: CommonCrypto on macOS, OpenSSL's
elsewhere.  A host built without one has no such service.

| n | Name | |
|---|---|---|
| 0 | NEW | *status* the algorithm (1 MD5, 2 SHA-1, 3 SHA-224, 4 SHA-256, 5 SHA-384, 6 SHA-512), plus 0x100 and a key at *off* for an HMAC; returns a handle |
| 1 | UPDATE | *status* the handle, *length* bytes at *off* |
| 2 | FINAL | *status* the handle; the digest at *off*, its size returned; frees the handle |
| 3 | FREE | *status* the handle |
| 4 | RANDOM | *length* random bytes at *off* |

A program may hold 32 handles at once.  The C library offers the
service with OpenSSL's names (`<openssl/evp.h>`, `<openssl/sha.h>`
and the rest):

```{.c .run}
#include <stdio.h>
#include <openssl/sha.h>

int main(void)
{
    unsigned char md[SHA256_DIGEST_LENGTH];

    SHA256((const unsigned char *)"abc", 3, md);
    for (int i = 0; i < SHA256_DIGEST_LENGTH; i++)
        printf("%02x", md[i]);
    printf("\n");
    return 0;
}
```
```{.output}
ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad
```

## Host options

Whoever runs a program can change what it sees, by options before the
program's name and by the host's environment:

| Option | Effect |
|---|---|
| `--deny`, `--allow` | the policy of chapter 12; EXEC passes it on |
| `-q` | no banner or statistics from the host |
| `S32_CLOCK=step` | the step clock: the time of day starts at `S32_CLOCK_EPOCH` (2000-01-01 unless set), the other clocks at 0, and all move 1 ms (`S32_CLOCK_STEP` nanoseconds) at each service point; SLEEP and waits move it instead of waiting |
| `S32_STDIN_PREFIX=FILE` | FILE's bytes come first on standard input |
| `S32_FAULT=OP:N:ERR` | the Nth request of a kind (OPEN, READ, WRITE and others) fails with that error, for testing a program's handling of failure |
| `S32_MMIO_TRACE` | every request traced on the host's standard error |
| `S32_TERM_KEYMARK` | a mark before each key the terminal service reads, so a test can cut a session into screens |
| `TZ`, the umask, the current directory | as the host's own programs see them |

The specification's section 8.16 has the full list and the tube's own
options.
