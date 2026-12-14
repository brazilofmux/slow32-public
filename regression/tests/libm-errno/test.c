/* errno from the math library on every engine.  math_errhandling is
 * MATH_ERRNO (runtime/libm/errno.c): a domain error sets EDOM, a pole
 * error or an overflow ERANGE.  slow32-dbt and qemu run some of these
 * functions as host code; until 2026-12-14 they stood in for the public
 * function, the wrapper that sets errno, and errno was left alone. */
#include <errno.h>
#include <math.h>
#include <stdio.h>

static const char *name(int e)
{
    return e == EDOM ? "EDOM" : e == ERANGE ? "ERANGE" : e == 0 ? "0" : "?";
}

#define CHECK(expr) do { \
        volatile double r_; errno = 0; r_ = (expr); (void)r_; \
        printf("%-14s %s\n", #expr, name(errno)); \
    } while (0)

#define CHECKF(expr) do { \
        volatile float r_; errno = 0; r_ = (expr); (void)r_; \
        printf("%-14s %s\n", #expr, name(errno)); \
    } while (0)

int main(void)
{
    volatile double big = 1000.0, neg = -1.0, two = 2.0, zero = 0.0;
    volatile float bigf = 1000.0f, negf = -1.0f, zerof = 0.0f;

    CHECK(sqrt(neg));
    CHECK(exp(big));
    CHECK(log(zero));
    CHECK(log(neg));
    CHECK(log10(zero));
    CHECK(acos(two));
    CHECK(asin(two));
    CHECK(pow(neg, 0.5));
    CHECK(pow(zero, -1.5));  /* not -1.0: LLVM makes that 1/x */
    CHECK(cosh(big));
    CHECK(sinh(big));
    CHECK(fmod(two, zero));
    CHECK(exp(1.0));
    CHECK(sin(two));
    CHECKF(sqrtf(negf));
    CHECKF(expf(bigf));
    CHECKF(logf(zerof));
    CHECKF(powf(negf, 0.5f));
    CHECKF(acosf(2.0f));
    return 0;
}
