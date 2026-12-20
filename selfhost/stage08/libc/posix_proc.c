/* posix_proc.c -- abort, assert, signal, raise, getenv.  Split from
 * posix_more.c so getenv does not drag fabs into the link
 * (GitHub issue 65).  Plain C: stage07 compiles this libc too. */

unsigned char *__s32_mmio_data(void);
int s32_mmio_request(unsigned int opcode, unsigned int length,
                     unsigned int offset, unsigned int status);
int strlen(const char *s);
int write(int fd, const void *buf, int n);
void _exit(int status);
void abort(void);
int fflush(void *stream);
extern int errno;
void *memcpy(void *d, const void *s, unsigned int n);
char *realloc(char *ptr, int size);
char *malloc(int size);
int strcmp(const char *a, const char *b);

#define MMIO_DATA           (__s32_mmio_data())
#define MMIO_DATA_CAPACITY  (48 * 1024)
#define MMIO_OP_GETENV      0x64


static void af_puts(const char *z) {
    write(2, z, strlen(z));
}

void __assert_fail(const char *expr, const char *file, int line) {
    char num[12];
    int i;
    int n;
    af_puts("assertion failed: ");
    af_puts(expr);
    af_puts(" (");
    af_puts(file);
    af_puts(":");
    n = line;
    i = 11;
    num[i] = 0;
    if (n == 0) { i = i - 1; num[i] = 48; }
    while (n > 0) { i = i - 1; num[i] = 48 + n % 10; n = n / 10; }
    af_puts(num + i);
    af_puts(")\n");
    abort();
}

/* signal and raise.  Nothing outside the program sends it a signal on
 * SLOW-32, so raise -- and abort, through it -- is the only way a
 * handler runs; but a program that installs a handler and raises the
 * signal gets what the standard says: the handler is called with the
 * signal's number before raise returns, an ignored signal is ignored,
 * and the default action ends the run with the status a shell reports
 * for a process a signal killed (128 + the number).  A handler stays
 * installed after it runs (BSD's rule, and glibc's).
 *
 * While a handler runs its signal is blocked, as 7.14.1.1p3 asks if the
 * handler is not reset: raised again, it waits, and the handler runs
 * once more when it returns, before the raise that started it does.
 * A handler left by longjmp has finished too, its signal unblocked.
 * runtime/signal.c does the same for the clang-built programs, with
 * the mask besides; regression/libc-tests/signal_longjmp.c holds the
 * two, and the host's, to one behaviour.
 *
 * The numbers are Linux's, as <signal.h> has them.  SIGKILL and SIGSTOP
 * cannot be caught; SIGCHLD, SIGCONT, SIGURG and SIGWINCH are ignored
 * by default. */
typedef void (*pm_sighandler)(int);
#define PM_NSIG 32
static pm_sighandler pm_sig_table[PM_NSIG];      /* 0 is SIG_DFL */
static unsigned long pm_blocked;
static unsigned long pm_pending;

/* The handlers running, innermost last: where each delivery's frame is,
 * and the signals blocked before it.  Past PM_ACTIVE a delivery goes
 * unrecorded, and only its handler's return unblocks its signal. */
#define PM_ACTIVE 64
static char *pm_active_frame[PM_ACTIVE];
static unsigned long pm_active_saved[PM_ACTIVE];
static int pm_nactive;

/* A delivery whose frame is below the caller's was left by longjmp. */
static void pm_left(char *frame) {
    while (pm_nactive > 0 && pm_active_frame[pm_nactive - 1] < frame) {
        pm_nactive = pm_nactive - 1;
        pm_blocked = pm_active_saved[pm_nactive];
    }
}

static int pm_ignored_by_default(int sig) {
    return sig == 17 || sig == 18 || sig == 23 || sig == 28;
}

/* Deliver each pending signal that is not blocked, lowest first, as
 * runtime/signal.c does. */
static void pm_deliver(void) {
    unsigned long ready;
    unsigned long saved;
    pm_sighandler fn;
    int sig;
    int rec;
    char here;
    ready = pm_pending & ~pm_blocked;
    while (ready != 0) {
        sig = 1;
        while ((ready & (1ul << sig)) == 0) sig = sig + 1;
        pm_pending = pm_pending & ~(1ul << sig);
        fn = pm_sig_table[sig];
        if (fn == (pm_sighandler)0) {
            if (!pm_ignored_by_default(sig)) {
                /* what was written is sent -- the standard leaves that
                 * to the library -- but no atexit function runs */
                fflush((void *)0);
                _exit(128 + sig);
            }
        } else if (fn != (pm_sighandler)1) {
            saved = pm_blocked;
            pm_blocked = pm_blocked | (1ul << sig);
            rec = pm_nactive < PM_ACTIVE;
            if (rec) {
                pm_active_frame[pm_nactive] = &here;
                pm_active_saved[pm_nactive] = saved;
                pm_nactive = pm_nactive + 1;
            }
            fn(sig);
            if (rec) pm_nactive = pm_nactive - 1;
            pm_blocked = saved;
        }
        ready = pm_pending & ~pm_blocked;
    }
}

pm_sighandler signal(int sig, pm_sighandler fn) {
    pm_sighandler prev;
    char here;
    pm_left(&here);
    if (sig < 1 || sig >= PM_NSIG || sig == 9 || sig == 19) {
        errno = 22;
        return (pm_sighandler)-1;       /* SIG_ERR */
    }
    prev = pm_sig_table[sig];
    pm_sig_table[sig] = fn;
    if (fn == (pm_sighandler)1 || (fn == (pm_sighandler)0 && pm_ignored_by_default(sig)))
        pm_pending = pm_pending & ~(1ul << sig);
    return prev;
}

int raise(int sig) {
    char here;
    pm_left(&here);
    if (sig < 1 || sig >= PM_NSIG) {
        errno = 22;
        return -1;
    }
    pm_pending = pm_pending | (1ul << sig);
    pm_deliver();
    return 0;
}

/* abort raises SIGABRT; a handler that returns does not save the program */
void abort(void) {
    pm_blocked = pm_blocked & ~(1ul << 6);     /* as runtime/ unblocks it */
    raise(6);
    pm_sig_table[6] = (pm_sighandler)0;
    raise(6);
    _exit(134);
}

/* <unistd.h> has declared this for a while; nothing defined it.  errno 22 is
 * EINVAL; the numbers are runtime/process.c's. */
long sysconf(int name) {
    if (name == 30) return 4096;   /* _SC_PAGESIZE */
    if (name == 2) return 100;     /* _SC_CLK_TCK */
    errno = 22;
    return -1;
}

/* getenv over the GETENV request (selfhost ISSUES-68, GitHub issue 55).
 * Protocol: the name (with its NUL) goes in the data buffer, length is the
 * byte count; the reply puts the value at the same offset and returns its
 * length, or fails when the name is not set.
 *
 * Each name's answer is kept, set or not (selfhost ISSUES-89).  The host does
 * not change it under a running program, and what the program changes itself
 * (setenv, runtime/posix_env.c) is asked for first.  A kept answer has storage of its
 * own, so a second getenv no longer overwrites the first one's, as
 * glibc's does not; and a name asked for again -- the compiler reads its
 * debugging switches where they act, once per macro expansion or per
 * spill -- is not another request.  Past PM_ENV_MAX names, or out of
 * memory, the request is made every time and the answer goes in the one
 * shared buffer, as before. */
#define PM_ENV_MAX 64
static char *pm_env_name[PM_ENV_MAX];
static char *pm_env_val[PM_ENV_MAX];
static int   pm_env_n;
static char *pm_env_buf;
static int   pm_env_cap;

char *(*__env_hook)(const char *name, int *found);
char ***__env_vector;

char *getenv(const char *name) {
    unsigned int len;
    int vlen;
    int i;
    const char *p;
    char *nb;
    char *kn;
    char *kv;

    if (name == 0 || name[0] == 0) return (char *)0;
    if (__env_hook != 0) {
        kv = __env_hook(name, &i);
        if (i) return kv;
    }
    i = 0;
    while (i < pm_env_n) {
        if (strcmp(pm_env_name[i], name) == 0) return pm_env_val[i];
        i = i + 1;
    }
    /* A name containing '=' can never be set (C11 7.22.4.6). */
    p = name;
    while (*p != 0) {
        if (*p == 61) return (char *)0;
        p = p + 1;
    }
    len = strlen(name) + 1;
    if (len > MMIO_DATA_CAPACITY) return (char *)0;
    memcpy(MMIO_DATA, name, len);
    vlen = s32_mmio_request(MMIO_OP_GETENV, len, 0, 0);
    if (vlen > MMIO_DATA_CAPACITY) return (char *)0;
    if (pm_env_n < PM_ENV_MAX) {
        kn = malloc(len);
        kv = (char *)0;
        if (kn != 0 && vlen >= 0) {
            kv = malloc(vlen + 1);
            if (kv == 0) kn = (char *)0;   /* leaked, once; not kept */
        }
        if (kn != 0) {
            memcpy(kn, name, len);
            if (kv != 0) {
                memcpy(kv, MMIO_DATA, vlen);
                kv[vlen] = 0;
            }
            pm_env_name[pm_env_n] = kn;
            pm_env_val[pm_env_n] = kv;
            pm_env_n = pm_env_n + 1;
            return kv;
        }
    }
    if (vlen < 0) return (char *)0;          /* not set */
    if (vlen >= pm_env_cap) {
        nb = realloc(pm_env_buf, vlen + 1);
        if (nb == 0) return (char *)0;
        pm_env_buf = nb;
        pm_env_cap = vlen + 1;
    }
    memcpy(pm_env_buf, MMIO_DATA, vlen);
    pm_env_buf[vlen] = 0;
    return pm_env_buf;
}
