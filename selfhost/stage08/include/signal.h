/* signal.h -- s12cc-compatible stub
 *
 * Just enough POSIX signal API for tools/dbt's diagnostics handlers
 * (SIGSEGV/SIGBUS/SIGILL fault dump, SIGINT, SIGALRM probe timer).
 * Implementation in libc_a64/signal_stubs.c — currently no-op stubs;
 * signals will not actually fire, which is fine for initial bring-up
 * (default kernel actions still terminate the process on faults).
 *
 * On SLOW-32 (libc/posix_proc.c) signal and raise are real, and they
 * are all there is: nothing outside the program sends it a signal, so
 * a handler runs when the program raises the signal itself (raise,
 * abort).  sigaction, kill and the signal sets are the cross
 * compilers' libraries' only, and declared for them alone.
 */
#ifndef _SIGNAL_H
#define _SIGNAL_H

#ifndef NULL
#ifdef __STDC__
#define NULL ((void *)0)    /* as clang's headers have it (7.19p3) */
#else
#define NULL 0              /* stage07, which builds the kit's tools */
#endif
#endif

typedef int sig_atomic_t;
typedef unsigned long sigset_t;

/* Linux AArch64 signal numbers (same as x86 for these). */
#define SIGINT   2
#define SIGILL   4
#define SIGABRT  6
#define SIGBUS   7
#define SIGFPE   8
#define SIGKILL  9
#define SIGSEGV 11
#define SIGPIPE 13
#define SIGALRM 14
#define SIGTERM 15

/* Function pointer type for signal handlers — declared up front so
   SIG_DFL/SIG_IGN can use a typedef cast (cc-a64's parser doesn't
   accept the full `(void (*)(int))0` form). */
typedef void (*sighandler_t)(int);

/* Special handler values. */
typedef sighandler_t sig_handler_t;

#define SIG_DFL ((sighandler_t)0)
#define SIG_IGN ((sighandler_t)1)
#define SIG_ERR ((sighandler_t)-1)

/* The cross compilers' libraries only (libc_x64, libc_a64), for the
 * DBT they build: SLOW-32's has none, and a program for it that asked
 * would compile and then fail to link (selfhost ISSUES-143). */
#ifndef __SLOW32__
/* sigaction flags (Linux ABI bits we care about). */
#define SA_SIGINFO 0x00000004

/* siginfo_t — only the fields dbt.c reads (via si_addr in the
   x86_64-only block we don't compile). Keep the struct big enough
   that dereferencing through it is safe. */
typedef struct {
    int   si_signo;
    int   si_errno;
    int   si_code;
    int   _pad0;
    void *si_addr;
    char  _pad1[112];   /* match Linux siginfo_t (~128 bytes) */
} siginfo_t;

struct sigaction {
    void (*sa_handler)(int);
    void (*sa_sigaction)(int, siginfo_t *, void *);
    sigset_t sa_mask;
    int      sa_flags;
    void   (*sa_restorer)(void);
};

int sigemptyset(sigset_t *set);
int sigfillset(sigset_t *set);
int sigaddset(sigset_t *set, int signo);
int sigaction(int signo, struct sigaction *act, struct sigaction *oldact);
int kill(int pid, int signo);
#endif

sighandler_t signal(int signo, sighandler_t handler);
int raise(int signo);

#endif
