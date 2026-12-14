# Appendix B: The Host Interface Requests

Chapter 12 describes how a program writes a request and reads its
response, and chapter 13 what each request does.  This appendix lists
them on one page, with the error numbers a failed one returns.

## The window

| Offset | | |
|---|---|---|
| 0x0000 | `REQ_HEAD` | the next request slot the program will fill |
| 0x0004 | `REQ_TAIL` | the next request the host will take |
| 0x0010 | `DPC_HEAD` | the next completion slot the host will fill |
| 0x0014 | `DPC_TAIL` | the next completion the program will read |
| 0x0800 | completion ring | 64 slots of 16 bytes |
| 0x1000 | request ring | 256 slots |
| 0x2000 | `RESP_HEAD` | the next response slot the host will fill |
| 0x2004 | `RESP_TAIL` | the next response the program will read |
| 0x3000 | response ring | 256 slots |
| 0x4000 | data buffer | 49,152 bytes |

A slot is four words: `opcode`, `length`, `offset`, `status`.  A
response's `status` is the result, or one of:

| Status | | |
|---|---|---|
| 0xFFFFFFFF | ERR | the request failed; `length` is the error number |
| 0xFFFFFFFE | EINTR | a sleep was interrupted |
| 0xFFFFFFFD | EOF | the end of a directory or of the terminal's input |

## The requests

The chapter column names chapter 13's section, or chapter 12.  Every
opcode not in the table, and every one in 0x80–0xEF that no service
has been given, fails with `EINVAL`.

| Opcode | Request | | Chapter |
|---|---|---|---|
| 0x00 | `NOP` | nothing | 13, "The standard streams and files" |
| 0x01 | `PUTCHAR` | write a byte to standard output | 13, "The standard streams and files" |
| 0x02 | `GETCHAR` | read a byte from standard input | 13, "The standard streams and files" |
| 0x03 | `WRITE` | write to a descriptor | 13, "The standard streams and files" |
| 0x04 | `READ` | read from a descriptor | 13, "The standard streams and files" |
| 0x05 | `OPEN` | open a file | 13, "The standard streams and files" |
| 0x06 | `CLOSE` | close a descriptor | 13, "The standard streams and files" |
| 0x07 | `SEEK` | move a file's position | 13, "The standard streams and files" |
| 0x08 | — | reserved |  |
| 0x09 | `EXIT` | end the program (chapter 12) | 13, "The standard streams and files" |
| 0x0A | `STAT` | a file's size, mode and times | 13, "The standard streams and files" |
| 0x0B | `FLUSH` | flush the host's own standard output and error | 13, "The standard streams and files" |
| 0x0C | `READ_DIRECT` | read into the program's memory (optional; the DBT only) | 13, "The standard streams and files" |
| 0x0D | `FTRUNCATE` | set a file's size | 13, "The standard streams and files" |
| 0x0E | `POST_READ` | a read that completes later, as a completion | 13, "Timers, posted reads and waiting" |
| 0x0F | `FCNTL` | a descriptor's flags; duplicate it | 13, "The standard streams and files" |
| 0x10 | `EXEC` | run another executable and wait for it | 13, "The standard streams and files" |
| 0x20 | `UNLINK` | remove a file | 13, "Directories and paths" |
| 0x21 | `RENAME` | rename a file | 13, "Directories and paths" |
| 0x22 | `MKDIR` | make a directory | 13, "Directories and paths" |
| 0x23 | `RMDIR` | remove a directory | 13, "Directories and paths" |
| 0x24 | `LSTAT` | as STAT, of a link itself | 13, "Directories and paths" |
| 0x25 | `ACCESS` | may the program read, write or run it? | 13, "Directories and paths" |
| 0x26 | `CHDIR` | change the current directory | 13, "Directories and paths" |
| 0x27 | `GETCWD` | the current directory | 13, "Directories and paths" |
| 0x28 | `OPENDIR` | open a directory | 13, "Directories and paths" |
| 0x29 | `READDIR` | its next entry | 13, "Directories and paths" |
| 0x2A | `CLOSEDIR` | close it | 13, "Directories and paths" |
| 0x2B | `REWINDDIR` | start it again | 13, "Directories and paths" |
| 0x30 | `GETTIME` | a clock: the time of day, monotonic, processor time | 13, "Time" |
| 0x31 | `SLEEP` | wait | 13, "Time" |
| 0x32 | `TIMER_START` | arm a timer | 13, "Timers, posted reads and waiting" |
| 0x33 | `TIMER_CANCEL` | disarm it | 13, "Timers, posted reads and waiting" |
| 0x34 | `POLL` | wait for a completion | 13, "Timers, posted reads and waiting" |
| 0x35 | `GETTZ` | the local time zone at an instant | 13, "Time" |
| 0x36 | `FDPOLL` | wait for descriptors to be ready | 13, "Time" |
| 0x40 | `SOCKET` | make a TCP socket | 13, "Sockets" |
| 0x41 | `CONNECT` | connect it | 13, "Sockets" |
| 0x42 | `ACCEPT` | take a connection | 13, "Sockets" |
| 0x43 | `SEND` | as WRITE | 13, "Sockets" |
| 0x44 | `RECV` | as READ | 13, "Sockets" |
| 0x45 | `SHUTDOWN` | stop reading, writing or both | 13, "Sockets" |
| 0x46 | `BIND` | give it an address | 13, "Sockets" |
| 0x47 | `LISTEN` | listen on it | 13, "Sockets" |
| 0x48 | `GETSOCKNAME` | its own address | 13, "Sockets" |
| 0x49 | `GETPEERNAME` | the other end's address | 13, "Sockets" |
| 0x4A | `SETSOCKOPT` | set an option | 13, "Sockets" |
| 0x4B | `GETSOCKOPT` | read an option | 13, "Sockets" |
| 0x60 | `ARGS_INFO` | how many arguments, and their size | 13, "The command line and the environment" |
| 0x61 | `ARGS_DATA` | the arguments | 13, "The command line and the environment" |
| 0x62 | `ENVP_INFO` | as ARGS_INFO, for the environment | 13, "The command line and the environment" |
| 0x63 | `ENVP_DATA` | the environment | 13, "The command line and the environment" |
| 0x64 | `GETENV` | one variable | 13, "The command line and the environment" |
| 0x80–0xEF | — | the negotiated services, where the host puts them | 13 |
| 0xF0 | `SVC_REQUEST` | ask for a service by name | 12 |
| 0xF1 | `SVC_RELEASE` | give it back | 12 |
| 0xF2 | `SVC_QUERY` | would it be given? | 12 |
| 0xF3 | `SVC_LIST` | the services this host has | 12 |
| 0xF4 | `SVC_VERSION` | the negotiation's version, 1 | 12 |
## The negotiated services

A service's requests are numbered from where the host put it, the
`base` its SVC_REQUEST returned: base + 0, base + 1 and so on, up to
the count it was given.

| | `"term"`, 19 | `"tube"`, 16 | `"crypto"`, 8 |
|---|---|---|---|
| 0 | `SET_MODE` | `INFO` | `NEW` |
| 1 | `GET_SIZE` | `OPEN` | `UPDATE` |
| 2 | `MOVE_CURSOR` | `CLOSE` | `FINAL` |
| 3 | `CLEAR` | `PRESENT` | `FREE` |
| 4 | `SET_ATTR` | `STATUS` | `RANDOM` |
| 5 | `READ_KEY` | `KEYS` | |
| 6 | `KEY_AVAIL` | | |
| 7 | `SET_COLOR` | | |
| 8 | `PUTC` | | |
| 9 | `PUTS` | | |
| 10 | `SAVE_SCREEN` | | |
| 11 | `RESTORE_SCREEN` | | |
| 12 | `BEGIN_UPDATE` | | |
| 13 | `END_UPDATE` | | |
| 14 | `READ_CHAR` | | |
| 15 | `SET_CURSOR` | | |
| 16 | `GET_LFLAG` | | |
| 17 | `SET_LFLAG` | | |
| 18 | `SET_CHARSET` | | |

The tube's 6–15 and crypto's 5–7 are reserved and fail with
`EINVAL`.  A service grows only at the end of its range, with a new
version; a program that wants a later request checks the count it was
given first.

## The error numbers

They are Linux's, whatever the host: a host on another system
translates its own numbers to these (on macOS `EAGAIN` is 35, which
the program sees as 11), and one with no number here becomes `EIO`.
The message is the C library's `strerror`.

| No. | Name | Message |
|---|---|---|
| 1 | `EPERM` | Operation not permitted |
| 2 | `ENOENT` | No such file or directory |
| 3 | `ESRCH` | No such process |
| 4 | `EINTR` | Interrupted system call |
| 5 | `EIO` | Input/output error |
| 6 | `ENXIO` | No such device or address |
| 7 | `E2BIG` | Argument list too long |
| 8 | `ENOEXEC` | Exec format error |
| 9 | `EBADF` | Bad file descriptor |
| 10 | `ECHILD` | No child processes |
| 11 | `EAGAIN` | Resource temporarily unavailable |
| 12 | `ENOMEM` | Cannot allocate memory |
| 13 | `EACCES` | Permission denied |
| 14 | `EFAULT` | Bad address |
| 15 | `ENOTBLK` | Block device required |
| 16 | `EBUSY` | Device or resource busy |
| 17 | `EEXIST` | File exists |
| 18 | `EXDEV` | Invalid cross-device link |
| 19 | `ENODEV` | No such device |
| 20 | `ENOTDIR` | Not a directory |
| 21 | `EISDIR` | Is a directory |
| 22 | `EINVAL` | Invalid argument |
| 23 | `ENFILE` | Too many open files in system |
| 24 | `EMFILE` | Too many open files |
| 25 | `ENOTTY` | Inappropriate ioctl for device |
| 26 | `ETXTBSY` | Text file busy |
| 27 | `EFBIG` | File too large |
| 28 | `ENOSPC` | No space left on device |
| 29 | `ESPIPE` | Illegal seek |
| 30 | `EROFS` | Read-only file system |
| 31 | `EMLINK` | Too many links |
| 32 | `EPIPE` | Broken pipe |
| 33 | `EDOM` | Numerical argument out of domain |
| 34 | `ERANGE` | Numerical result out of range |
| 35 | `EDEADLK` | Resource deadlock avoided |
| 36 | `ENAMETOOLONG` | File name too long |
| 38 | `ENOSYS` | Function not implemented |
| 39 | `ENOTEMPTY` | Directory not empty |
| 40 | `ELOOP` | Too many levels of symbolic links |
| 75 | `EOVERFLOW` | Value too large for defined data type |
| 84 | `EILSEQ` | Invalid or incomplete multibyte or wide character |
| 88 | `ENOTSOCK` | Socket operation on non-socket |
| 89 | `EDESTADDRREQ` | Destination address required |
| 90 | `EMSGSIZE` | Message too long |
| 91 | `EPROTOTYPE` | Protocol wrong type for socket |
| 92 | `ENOPROTOOPT` | Protocol not available |
| 93 | `EPROTONOSUPPORT` | Protocol not supported |
| 94 | `ESOCKTNOSUPPORT` | Socket type not supported |
| 95 | `EOPNOTSUPP` | Operation not supported |
| 97 | `EAFNOSUPPORT` | Address family not supported by protocol |
| 98 | `EADDRINUSE` | Address already in use |
| 99 | `EADDRNOTAVAIL` | Cannot assign requested address |
| 100 | `ENETDOWN` | Network is down |
| 101 | `ENETUNREACH` | Network is unreachable |
| 102 | `ENETRESET` | Network dropped connection on reset |
| 103 | `ECONNABORTED` | Software caused connection abort |
| 104 | `ECONNRESET` | Connection reset by peer |
| 105 | `ENOBUFS` | No buffer space available |
| 106 | `EISCONN` | Transport endpoint is already connected |
| 107 | `ENOTCONN` | Transport endpoint is not connected |
| 108 | `ESHUTDOWN` | Cannot send after transport endpoint shutdown |
| 110 | `ETIMEDOUT` | Connection timed out |
| 111 | `ECONNREFUSED` | Connection refused |
| 112 | `EHOSTDOWN` | Host is down |
| 113 | `EHOSTUNREACH` | No route to host |
| 114 | `EALREADY` | Operation already in progress |
| 115 | `EINPROGRESS` | Operation now in progress |
| 116 | `ESTALE` | Stale file handle |
| 122 | `EDQUOT` | Disk quota exceeded |
| 125 | `ECANCELED` | Operation canceled |

`EWOULDBLOCK` is `EAGAIN`, 11, and `EOPNOTSUPP` is also called `ENOTSUP`.
