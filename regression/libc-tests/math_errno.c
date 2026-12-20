/* math_errhandling is MATH_ERRNO (runtime/include/math.h): a domain error
 * sets errno to EDOM, a pole error or an overflow to ERANGE, and an
 * underflow sets nothing (7.12.1).  The rule, in runtime/libm/errno.c,
 * is a NaN from arguments that are not NaN, an infinity from finite
 * ones.  The host's library reports these through exception flags
 * instead, so there is no host leg. */
#include <errno.h>
#include <float.h>
#include <math.h>
#include <stdio.h>

#define T(e) do { errno = 0; r = (e); printf("%-14s %-6g %s\n", #e, (double)r, \
    errno == EDOM ? "EDOM" : errno == ERANGE ? "ERANGE" : errno ? "?" : "-"); } while (0)

int main(void)
{
    volatile double z = 0, one = 1, big = DBL_MAX, inf = INFINITY, nan = NAN;
    volatile float zf = 0, bigf = FLT_MAX;
    double r;

    T(sqrt(-one));
    T(sqrtf(-1.0f + zf));
    T(log(z));
    T(log(-one));
    T(log1p(-one));
    T(acos(2 * one));
    T(asin(nan));
    T(atanh(one));
    T(pow(z, -one));
    T(pow(-one, 0.5));
    T(pow(big, 2.0));
    T(powf(bigf, 2.0f));
    T(exp(1000 * one));
    T(exp(-1000 * one));
    T(exp(inf));
    T(cosh(1000 * one));
    T(sin(inf));
    T(fmod(one, z));
    T(remainder(one, z));
    T(tgamma(z));
    T(tgamma(-one));
    T(lgamma(-one));
    T(lgamma(inf));
    T(hypot(big, big));
    T(ldexp(one, 2000));
    T(ldexp(one, -2000));
    T(fma(big, 2.0, -big));
    T(nextafter(big, inf));
    T(log(inf));
    T(atan2(z, z));
    return 0;
}
