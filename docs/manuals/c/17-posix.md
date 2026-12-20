# Past C: the Operating-System Services

C's library stops at streams, the clock, the environment and
`system`.  The kit has more, from POSIX: file descriptors, directories,
the working directory, terminals, command-line options.  This chapter
is what it has, and how each part differs from POSIX, where it does.
The services are the host's.  The emulator carries each request to the
machine it runs on, through the MMIO ring of docs/SPEC.md (chapter 18).

The machine runs one program, so what POSIX has for processes is not
here: no `fork`, no `exec`, no pipes, no `kill` but `raise`.  Nor are
sockets or `mmap`.  clang's library, `runtime/`, has some of those
(`runtime/include`); a program that needs them is built with clang.

| Header | What the kit declares |
|---|---|
| `<unistd.h>` | `read`, `write`, `lseek`, `close`, `ftruncate`, `fsync`, `access`, `unlink`, `rmdir`, `chdir`, `getcwd`, `isatty`, `getpid`, `getuid`, `geteuid`, `getgid`, `getegid`, `gethostname`, `sysconf`, `sleep`, `usleep`, `_exit`, `getopt` |
| `<fcntl.h>` | `open` and its flags |
| `<sys/stat.h>` | `stat`, `lstat`, `fstat`, `mkdir`, `struct stat`, the `S_IS` macros |
| `<sys/types.h>` | `ssize_t`, `off_t`, `mode_t`, `pid_t`, `uid_t`, `gid_t`, `ino_t`, `dev_t`, `nlink_t` |
| `<dirent.h>` | `opendir`, `readdir`, `closedir`, `struct dirent` |
| `<sys/time.h>` | `gettimeofday`, `utimes`, `struct timeval` |
| `<sys/times.h>` | `times`, `struct tms` |
| `<sys/resource.h>` | `getrusage` |
| `<termios.h>` | `tcgetattr`, `tcsetattr`, the local-mode flags |
| `<getopt.h>` | `getopt`, `getopt_long`, `getopt_long_only` |
| `<langinfo.h>` | `nl_langinfo` |
| `<strings.h>` | `strcasecmp`, `strncasecmp` |

The standard headers declare some more, as chapter 10 lists:
`fileno` and `fdopen` in `<stdio.h>`, `setenv` and `mkstemp` in
`<stdlib.h>`, `clock_gettime` and `nanosleep` in `<time.h>`, and the
others.

A function that fails returns -1, or a null pointer, and sets `errno`
to the host's reason, translated to Linux's numbers, which `<errno.h>`
defines: `ENOENT`, `EEXIST`, `EBADF`, `ENOTDIR` and the rest.

## File descriptors

A file descriptor is a small `int` naming an open file.  0, 1 and 2 are
standard input, output and error, `STDIN_FILENO`, `STDOUT_FILENO` and
`STDERR_FILENO`.  `open` gives the lowest number free, up to 127; past
that it fails with `EMFILE`.

`open(path, flags)` opens a file, and `open(path, flags, mode)` may
create one.  The flags are SLOW-32's own bits, not Linux's, so a
program names them and does not write numbers: one of `O_RDONLY`,
`O_WRONLY` and `O_RDWR`, with any of `O_APPEND`, `O_CREAT`, `O_TRUNC`
and `O_EXCL`.  The machine creates a file with the mode 0644, less the
host's umask: the `mode` argument is taken and not used.  (`mkdir`'s
mode is used.)

`read(fd, buf, n)` reads up to `n` bytes and returns how many, 0 at the
end of the file.  `write(fd, buf, n)` writes them and returns how many.
`lseek(fd, offset, whence)` moves the file position, `SEEK_SET`,
`SEEK_CUR` or `SEEK_END` as for `fseek`, and returns the new one.
`close(fd)` closes it.  `ftruncate(fd, length)` makes the file that
long.  `fsync` does nothing, the host having written the data already.

The sizes and offsets are `int`s where POSIX has `size_t`, `ssize_t`
and `off_t`, in both libraries: a file position past 2 GB cannot be
reached through `lseek`.

A stream has a file descriptor below it, `fileno(stream)`, and
`fdopen(fd, mode)` makes a stream over one.  A stream keeps its own
buffer, so a program that writes to both a stream and its descriptor
flushes the stream first.

```{.c .run}
#include <fcntl.h>
#include <stdio.h>
#include <unistd.h>

int main(void)
{
    char buf[32];
    int fd, n;

    fd = open("fd.txt", O_WRONLY | O_CREAT | O_TRUNC, 0644);
    write(fd, "hello, world\n", 13);
    close(fd);
    fd = open("fd.txt", O_RDWR);
    printf("%d\n", (int)lseek(fd, 0, SEEK_END));
    lseek(fd, 7, SEEK_SET);
    n = read(fd, buf, sizeof buf - 1);
    buf[n] = '\0';
    printf("%d [%s]\n", n, buf);
    printf("%d\n", (int)read(fd, buf, 1));
    close(fd);
    printf("%d\n", open("fd.txt", O_WRONLY | O_CREAT | O_EXCL, 0644));
    printf("stdio first, ");
    fflush(stdout);
    write(STDOUT_FILENO, "then the descriptor\n", 20);
    unlink("fd.txt");
    return 0;
}
```

```{.output}
13
6 [world
]
0
-1
stdio first, then the descriptor
```

## Files and directories

A path is the host's, relative to the working directory, which is the
one the emulator was started in until `chdir` changes it.  `getcwd`
returns it.

`stat(path, &st)` describes a file, `fstat(fd, &st)` an open one, and
`lstat` a symbolic link itself rather than what it points to.  The
`struct stat` has POSIX's members: `st_mode`, the type and the
permissions, `st_size`, `st_nlink`, `st_uid`, `st_gid`, `st_ino`,
`st_dev`, and the times `st_atime`, `st_mtime` and `st_ctime` as
`time_t`s.  `S_ISREG(st.st_mode)`, `S_ISDIR` and the others test the
type.

`access(path, mode)` tests whether the file may be read (`R_OK`),
written (`W_OK`) or run (`X_OK`), or is there at all (`F_OK`).
`mkdir(path, mode)` makes a directory and `rmdir` removes an empty one.
`unlink` removes a file; `rename`, C's, renames one.  `utimes` fails
with `ENOSYS`: the machine has no service to set a file's times.

`opendir(path)` opens a directory, `readdir` returns each entry in
turn, `.` and `..` among them, in the host's order, and a null pointer
at the end, and `closedir` closes it.  An entry's `d_name` is its name,
and `d_type` its type, `DT_REG`, `DT_DIR` and the others.

```{.c .run}
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

static int byname(const void *a, const void *b)
{
    return strcmp(*(char *const *)a, *(char *const *)b);
}

int main(void)
{
    char *names[8], cwd[256];
    struct dirent *e;
    struct stat st;
    DIR *d;
    int i, n = 0;

    mkdir("tree", 0755);
    mkdir("tree/sub", 0755);
    close(open("tree/file", O_WRONLY | O_CREAT, 0644));
    d = opendir("tree");
    while ((e = readdir(d)) != NULL && n < 8) {
        names[n] = malloc(strlen(e->d_name) + 3);
        sprintf(names[n++], "%s %c", e->d_name,
                e->d_type == DT_DIR ? 'd' : 'f');
    }
    closedir(d);
    qsort(names, n, sizeof names[0], byname);
    for (i = 0; i < n; i++)
        printf("[%s] ", names[i]);
    printf("\n");
    stat("tree/sub", &st);
    printf("%d %d\n", S_ISDIR(st.st_mode), access("tree/x", F_OK));
    printf("%d %d\n", rmdir("tree"), errno == ENOTEMPTY);
    chdir("tree/sub");
    getcwd(cwd, sizeof cwd);
    printf("%s\n", strrchr(cwd, '/'));
    chdir("../..");
    unlink("tree/file");
    rmdir("tree/sub");
    printf("%d\n", rmdir("tree"));
    return 0;
}
```

```{.output}
[. d] [.. d] [file f] [sub d] 
1 -1
-1 1
/sub
0
```

## The program and its host

- `getpid` gives a number for the program, and `getuid`, `geteuid`,
  `getgid` and `getegid` the host user's and group's.
- `gethostname` gives the host's name.
- `isatty(fd)` says whether the descriptor is a terminal.
- `sleep(seconds)` and `usleep(microseconds)` wait.  The whole machine
  waits with them.
- `sysconf(_SC_PAGESIZE)` is 4096 and `sysconf(_SC_CLK_TCK)` 100;
  other names fail with `EINVAL`.
- `_exit(status)` ends the program at once: no `atexit` function runs,
  and what a stream holds in its buffer is lost.

`gettimeofday(&tv, NULL)` gives the time to the microsecond, in a
`struct timeval`.  `times(&t)` and `getrusage(RUSAGE_SELF, &r)` give
the processor time the program has used.

## Terminals

When standard input is a terminal, `tcgetattr` and `tcsetattr` read
and set its local modes, `c_lflag`: `ECHO`, `ICANON`, `ISIG`, `IEXTEN`,
`ECHOE`, `ECHOK` and `ECHONL`.  The other members are not used.  Turning
off `ICANON` and `ECHO` reads each key as it is pressed, without
showing it.  On anything but a terminal both fail, with `ENOTTY`.

## Command-line options

`getopt(argc, argv, optstring)` reads the options among `main`'s
arguments, one at each call.  `optstring` lists the letters, each with
a colon after it if it takes an argument.  It returns the letter and
leaves the argument in `optarg`, returns `'?'` for a letter it does not
know, putting it in `optopt`, and returns -1 when the options are done.
`optind` is then the index of the first argument that is not one.

`getopt_long` reads long options too, `--name` and `--name=value`, from
an array of `struct option` that ends with a zeroed one.  Each gives
the name, whether it takes an argument (`no_argument`,
`required_argument` or `optional_argument`), and what to do: a null
`flag` returns `val`, and otherwise `val` is stored through `flag` and
`getopt_long` returns 0.  `getopt_long_only` takes long options after a
single `-` too.

Both take options anywhere among the arguments, as glibc's do,
putting the others after them, and stop at `--`.  Setting `opterr` to 0
keeps them from printing a message for a bad option.

```{.c .run args="-v -o out.txt input --level=3 --dry-run -- -x"}
#include <getopt.h>
#include <stdio.h>

int main(int argc, char **argv)
{
    static int dry;
    static const struct option longs[] = {
        { "level", required_argument, NULL, 'l' },
        { "dry-run", no_argument, &dry, 1 },
        { NULL, 0, NULL, 0 }
    };
    int c;

    while ((c = getopt_long(argc, argv, "vo:", longs, NULL)) != -1) {
        switch (c) {
        case 'v':
            printf("verbose\n");
            break;
        case 'o':
        case 'l':
            printf("%c = %s\n", c, optarg);
            break;
        case 0:
            break;
        default:
            return 2;
        }
    }
    printf("dry %d\n", dry);
    for (; optind < argc; optind++)
        printf("operand %s\n", argv[optind]);
    return 0;
}
```

```{.output}
verbose
o = out.txt
l = 3
dry 1
operand input
operand -x
```

## The rest

`nl_langinfo(item)` gives a string of the `LC_CTYPE` and `LC_TIME`
locale: `CODESET` is `ANSI_X3.4-1968`, ASCII, in `"C"` and `UTF-8` in
the UTF-8 locales, and `D_T_FMT`, `DAY_1`, `ABMON_1`, `RADIXCHAR`,
`YESEXPR` and the others are what `strftime`, `printf` and a program
asking yes or no would use.

`strcasecmp` and `strncasecmp` compare strings as `strcmp` and
`strncmp` do, ignoring the case of ASCII letters.

```{.c .run}
#include <langinfo.h>
#include <locale.h>
#include <stdio.h>
#include <strings.h>

int main(void)
{
    printf("%s | %s | %s\n", nl_langinfo(CODESET),
           nl_langinfo(D_T_FMT), nl_langinfo(DAY_2));
    setlocale(LC_CTYPE, "C.UTF-8");
    printf("%s\n", nl_langinfo(CODESET));
    printf("%d %d %d\n", strcasecmp("Hello", "hELLO"),
           strcasecmp("apple", "Banana") < 0,
           strncasecmp("FILE.TXT", "file.c", 5));
    return 0;
}
```

```{.output}
ANSI_X3.4-1968 | %a %b %e %H:%M:%S %Y | Monday
UTF-8
0 1 0
```
