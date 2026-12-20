/* Functions (C11 6.9.1, 7.16), as the C manual's chapter 9 found them.
 * static int f(void); int f(void) { ... } gave f external linkage, so
 * two files with such a helper of one name could not be linked, and
 * one named as a library function took its place; the definition keeps
 * the first declaration's internal linkage now.  A member of
 * va_arg(ap, struct T) was "not an lvalue".  The rest -- variable
 * arguments of every kind, va_copy, a va_list passed on, K&R
 * definitions and their promotions, arguments past the registers,
 * structures by value -- stage08 and clang agreed on.  Returns 0. */
#include <stdarg.h>
#include <stdio.h>
#include <string.h>

static int fails;
static void check(int ok, int n) { if (!ok && fails == 0) fails = n; }

struct big { int a[5]; char c; };
struct small { short s; char c; };

static int helper(void);
int helper(void) { return 5; }          /* internal, from the first */

static double vsum(int n, ...)
{
    va_list ap, cp;
    double s = 0;
    va_start(ap, n);
    va_copy(cp, ap);
    for (int i = 0; i < n; i++) {
        switch (i % 5) {
        case 0: s += va_arg(ap, int); break;
        case 1: s += va_arg(ap, double); break;
        case 2: s += (double)va_arg(ap, long long); break;
        case 3: s += va_arg(ap, struct small).s; break;
        case 4: s += va_arg(ap, struct big).a[4]; break;
        }
    }
    s += va_arg(cp, int) * 1000;
    va_end(cp);
    va_end(ap);
    return s;
}
static int vfwd(const char *fmt, va_list ap)
{
    char b[64];
    vsnprintf(b, sizeof b, fmt, ap);
    return (int)strlen(b) * 100 + b[0];
}
static int fwd(const char *fmt, ...)
{
    va_list ap;
    int r;
    va_start(ap, fmt);
    r = vfwd(fmt, ap);
    va_end(ap);
    return r;
}
static int kr(a, c, f) char c; float f; int a; { return a + c + (int)(f * 10); }
static int unproto();
static int unproto(x, y) double x; int y; { return (int)(x * 4) + y; }
static int many(int a, int b, int c, int d, int e, int f, int g, int h, int i,
                long long j, double k, struct big l)
{
    return a + b + c + d + e + f + g + h + i + (int)j + (int)k + l.a[0] + l.c;
}
static struct big mkbig(int v)
{
    struct big b;
    memset(&b, 0, sizeof b);
    b.a[0] = v;
    b.a[4] = v * 2;
    b.c = 3;
    return b;
}
static void mutate(struct big b, int arr[3]) { b.a[0] = 99; arr[0] = 77; }
static int even(int n);
static int odd(int n) { return n == 0 ? 0 : even(n - 1); }
static int even(int n) { return n == 0 ? 1 : odd(n - 1); }

int main(void)
{
    struct small sm = { 7, 'x' };
    struct big b = mkbig(4);
    int arr[3] = { 1, 2, 3 };
    float fl = 2.5f;
    check(vsum(10, 1, 2.5, 3LL, sm, b, 6, 0.25, 8LL, sm, b) == 1050.75, 1);
    check(fwd("%s-%d", "ab", 42) == 597 && kr(1, 'A', 0.5f) == 71, 2);
    check(unproto(fl, 3) == 13 && many(1, 2, 3, 4, 5, 6, 7, 8, 9, 10LL, 11.9, b) == 73, 3);
    mutate(b, arr);
    check(b.a[0] == 4 && arr[0] == 77 && even(10) && odd(7), 4);
    check(helper() == 5, 5);
    return fails;
}
