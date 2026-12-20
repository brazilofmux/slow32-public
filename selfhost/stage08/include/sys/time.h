/* sys/time.h -- s12cc-compatible stub
 *
 * Just struct itimerval + setitimer for dbt's probe timer (SIGALRM-based
 * sampling of the dispatch loop). Implementation in libc_a64/signal_stubs.c
 * is a no-op for now.
 */
#ifndef _SYS_TIME_H
#define _SYS_TIME_H

#include <time.h>

struct timeval {
    time_t tv_sec;
    long tv_usec;
};

/* The cross compilers' libraries only (libc_x64, libc_a64), for the
 * DBT they build: SLOW-32's has none, and a program for it that asked
 * would compile and then fail to link (selfhost ISSUES-143). */
#ifndef __SLOW32__
struct itimerval {
    struct timeval it_interval;
    struct timeval it_value;
};

#define ITIMER_REAL    0
#define ITIMER_VIRTUAL 1
#define ITIMER_PROF    2

int setitimer(int which, struct itimerval *new, struct itimerval *old);
int getitimer(int which, struct itimerval *cur);
#endif
int gettimeofday(struct timeval *tv, void *tz);

int utimes(const char *path, const struct timeval times[2]);
#endif
