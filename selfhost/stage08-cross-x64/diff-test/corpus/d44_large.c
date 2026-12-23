/* More of everything than the cross-compilers' tables once held, which was
 * dropped without a word (selfhost ISSUES-149): 512 calls in a function,
 * 512 functions, 1,024 globals and strings, 64 KB of initialized data. */
#include <stdio.h>
#define D(M, n) M(n##0) M(n##1) M(n##2) M(n##3) M(n##4) M(n##5) M(n##6) M(n##7) M(n##8) M(n##9)
#define C(M, n) D(M, n##0) D(M, n##1) D(M, n##2) D(M, n##3) D(M, n##4) D(M, n##5) D(M, n##6) D(M, n##7) D(M, n##8) D(M, n##9)
#define K(M) C(M, 1) C(M, 2) C(M, 3) C(M, 4) C(M, 5) C(M, 6) C(M, 7)
#define KK(M) K(M) C(M, 8) C(M, 9) C(M, 10) C(M, 11) C(M, 12)

static unsigned s = 1;
static unsigned step(unsigned x) { s = s * 5u + x; return s; }

/* the last calls count too: x, y and z live across them */
#define CALL(n) t ^= step(n##u);
static unsigned calls(unsigned a, unsigned b, unsigned c) {
    unsigned t = 0;
    K(CALL)
    { unsigned x = a * 3 + t, y = b ^ t, z = c - t; step(7u); step(8u); return x + y * 3 + z * 5 + step(a) + b; }
}

#define FUNC(n) static unsigned f##n(unsigned x) { return x * (2u * n##u + 1u) + n##u; }
K(FUNC)
#define USE(n) t = f##n(t);
static unsigned funcs(unsigned t) { K(USE) return t; }

#define GLOB(n) unsigned g##n = n##u * 7u;
KK(GLOB)
#define SUM(n) t = t * 3u + g##n;
static unsigned globs(void) { unsigned t = 0; KK(SUM) return t; }

#define STR(n) "string number " #n ", long enough to fill the pool, or most of it",
static const char *const strs[] = { KK(STR) };

static unsigned big[20000] = { 1, 2, 3, [19999] = 77 };
static int after[3] = { 4, 5, 6 };

int main(void) {
    unsigned t = 0;
    int i;
    const char *p;
    printf("%u\n%u\n%u\n", calls(1, 2, 3), funcs(1), globs());
    for (i = 0; i < 1200; i++) for (p = strs[i]; *p; p++) t = t * 31u + (unsigned)*p;
    printf("%u\n%u %u %d %d\n", t, big[2], big[19999], after[0], after[2]);
    return 0;
}
