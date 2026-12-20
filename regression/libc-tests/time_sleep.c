/* HOSTLEG -- the clocks and the sleeps: time passes while a program
 * sleeps, by about as much as it asked for, and its processor time
 * does not (the kit's clock() was the time of day since its first
 * call, and clock_gettime gave the time of day for every clock). */
#include <errno.h>
#include <stdio.h>
#include <time.h>
#include <unistd.h>

static long long ms_between(const struct timespec *a, const struct timespec *b) {
    return ((long long)b->tv_sec - (long long)a->tv_sec) * 1000 + ((long long)b->tv_nsec - (long long)a->tv_nsec) / 1000000;
}

int main(void) {
    struct timespec t0, t1, req, rem, p0, p1;
    clock_t c0, c1;
    long long ms;
    time_t now;
    int r;

    r = clock_gettime(CLOCK_REALTIME, &t0);
    now = time(0);
    printf("clock_gettime %d, agrees with time(): %d, nanoseconds in range: %d\n", r,
           (long long)t0.tv_sec - (long long)now >= -1 && (long long)t0.tv_sec - (long long)now <= 1,
           t0.tv_nsec >= 0 && t0.tv_nsec < 1000000000);

    req.tv_sec = 0;
    req.tv_nsec = 30000000;
    rem.tv_sec = 99;
    rem.tv_nsec = 99;
    r = nanosleep(&req, &rem);
    clock_gettime(CLOCK_REALTIME, &t1);
    ms = ms_between(&t0, &t1);
    printf("nanosleep(30ms) %d, slept at least 30ms: %d, and not a second: %d\n", r, ms >= 30, ms < 1000);
    r = nanosleep(&req, 0);
    printf("nanosleep with no remainder asked for: %d\n", r);

    req.tv_nsec = 1000000000;
    errno = 0;
    r = nanosleep(&req, 0);
    printf("nanosleep with a billion nanoseconds: %s EINVAL %d\n", r != 0 ? "refused" : "ACCEPTED", errno == EINVAL);

    clock_gettime(CLOCK_REALTIME, &t0);
    r = usleep(20000);
    clock_gettime(CLOCK_REALTIME, &t1);
    ms = ms_between(&t0, &t1);
    printf("usleep(20000) %d, slept at least 20ms: %d\n", r, ms >= 20);
    printf("sleep(0) %u\n", sleep(0));
    clock_gettime(CLOCK_REALTIME, &t0);
    c0 = clock();
    r = clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &p0);
    printf("sleep(1) %u", sleep(1));
    c1 = clock();
    clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &p1);
    clock_gettime(CLOCK_REALTIME, &t1);
    ms = ms_between(&t0, &t1);
    printf(", slept at least a second: %d, and not three: %d\n", ms >= 1000, ms < 3000);
    printf("the processor clock %d, and the sleep not in it: %d; nor in clock(): %d\n",
           r, ms_between(&p0, &p1) < 500, c0 != (clock_t)-1 && c1 - c0 < CLOCKS_PER_SEC / 2);
    r = clock_gettime(CLOCK_MONOTONIC, &t0);
    printf("the monotonic clock %d\n", r);
    errno = 0;
    r = clock_gettime(12345, &t0);
    printf("clock 12345: %s EINVAL %d\n", r != 0 ? "refused" : "ACCEPTED", errno == EINVAL);
    return 0;
}
