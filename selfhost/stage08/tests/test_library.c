/* The library's framework (C11 7.1-7.5, 7.19-7.20, 7.25), as the C
 * manual's chapter 10 found it.  A call to a structure-returning
 * function through anything but its name -- fp(5), (f)(5),
 * _Generic(...)(x), (t ? f : g)(x) -- passed no return address, and
 * the callee stored through its first argument; <tgmath.h> is all such
 * calls.  <tgmath.h> took no complex arguments: sqrt(3+4i) was sqrt(3).
 * A complex operand with a long double, and ?: with a complex arm and
 * a real one, had the wrong type (sizeof, _Generic).  stdin, stdout and
 * stderr were not macros.  The <tgmath.h> checks are of its selection,
 * in _Generic and sizeof, which evaluate nothing: this suite links no
 * libm (the C manual's chapter 10 runs csqrt itself).  Chapter 11:
 * <stdio.h> gave fseek and ftell int where the standard has long, and
 * a program declaring them itself was refused.  Returns 0. */
#include <complex.h>
#include <stdio.h>
#include <tgmath.h>

long ftell(FILE *stream);
int fseek(FILE *stream, long offset, int whence);

static int fails;
static void check(int ok, int n) { if (!ok && fails == 0) fails = n; }

struct pt { int x, y, z; double d; };
static struct pt mk(int v) { struct pt p = { v, v + 1, v + 2, v / 2.0 }; return p; }
struct pt (*fp)(int) = mk;
struct hold { struct pt (*f)(int); } h = { mk };

#define N(x) _Generic((x), double: 1, long double: 2, double _Complex: 3, \
    long double _Complex: 4, float _Complex: 5, float: 6, default: 0)
#define IM(z) (((double *)&(z))[1])      /* a complex is two reals, 6.2.5p13 */

int main(int argc, char **argv)
{
    struct pt (*lp)(int) = mk;
    struct pt p = fp(5);
    double complex z = 3.0 + 4.0 * I;
    double complex r;
    float complex fz = 1.0f + 1.0f * I;
    double d = 6;
    long double ld = 1;
    int k = argc > 0;

    check(p.z == 7 && p.d == 2.5 && (*fp)(6).y == 7 && lp(7).x == 7, 1);
    check(h.f(8).z == 10 && (mk)(9).y == 10 && (0, mk)(1).z == 3, 2);
    check((k ? lp : fp)(2).y == 3 && _Generic(1, int: mk)(3).z == 5, 3);
    check(((struct pt (*)(int))(void *)mk)(4).z == 6, 4);
    check(N(sqrt(z)) == 3 && sizeof(sqrt(z)) == 16 && N(sqrt(d)) == 1, 5);
    check(N(fabs(z)) == 1 && N(fabs(fz)) == 6 && N(creal(2)) == 1 && N(conj(fz)) == 5, 6);
    check(N(sqrt(fz)) == 5 && N(exp(z)) == 3 && N(pow(z, 2)) == 3 && N(pow(2, ld)) == 2, 7);
    check(N(z + ld) == 4 && N(fz + ld) == 4 && N(k ? z : d) == 3, 8);
    check(sizeof(k ? z : d) == 16 && N(k ? z : ld) == 4, 9);
    r = k ? z : d;
    check(IM(r) == 4, 10);
    r = !k ? z : d;
    check(IM(r) == 0, 12);
#if !defined(stdin) || !defined(stdout) || !defined(stderr)
    check(0, 11);
#endif
    check(_Generic(ftell(stdin), long: 1, default: 0), 13);
    return fails;
}
