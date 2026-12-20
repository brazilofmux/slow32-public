/* HOSTLEG -- a handler left by longjmp has finished (7.13.2.1p4 allows
 * the jump; 7.14.1.1p3 blocks the signal only until the handling is
 * over).  The clang runtime blocked a signal while its handler ran and
 * put the mask back only when the handler returned, so after a longjmp
 * out of it the signal stayed blocked: the next raise left it pending
 * and the handler never ran again (the C manual's chapter 16).  The
 * self-hosted library and the host's ran it each time.
 *
 * And a handler that raises its own signal: 7.14.1.1p3 has the signal
 * reset or blocked while the handler runs.  The self-hosted library did
 * neither, and the handler ran inside itself; now both block it, the
 * handler running again when it returns. */
#include <setjmp.h>
#include <signal.h>
#include <stdio.h>

static jmp_buf env;
static volatile sig_atomic_t runs;

static void handler(int sig)
{
    runs++;
    longjmp(env, sig);
}

static volatile sig_atomic_t calls, depth, deepest;

static void again(int sig)
{
    calls++;
    if (++depth > deepest)
        deepest = depth;
    if (calls < 4)
        raise(sig);
    depth--;
}

int main(void)
{
    volatile int i;
    int r;

    signal(SIGINT, handler);
    for (i = 0; i < 3; i++) {
        r = setjmp(env);
        if (r == 0) {
            raise(SIGINT);
            printf("%d: raise returned\n", i);
        } else {
            printf("%d: jumped with %d, %d runs\n", i, r, (int)runs);
        }
    }
    signal(SIGTERM, handler);
    if (setjmp(env) == 0)
        raise(SIGTERM);
    printf("SIGTERM: %d runs\n", (int)runs);
    signal(SIGTERM, again);
    raise(SIGTERM);
    printf("again: %d calls, %d deep at most\n", (int)calls, (int)deepest);
    return 0;
}
