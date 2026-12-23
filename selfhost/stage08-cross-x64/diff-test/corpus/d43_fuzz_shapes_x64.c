/* What regression/fuzz/crossfuzz.py found wrong in cc-x64 (selfhost
 * ISSUES-149), the shapes by hand. */
#include <stdio.h>
typedef unsigned long long fe[4];
static unsigned ga[8] = { 3, 1, 4, 1, 5, 9, 2, 6 };
static unsigned g1 = 3;

/* an address made in a register an operand already had */
static unsigned address_second(void) {
    int i;
    fe m[4];
    int z, y;
    for (z = 0; z < 4; z++) for (y = 0; y < 4; y++) m[z][y] = (unsigned long long)(z * 131u + y * 7u + 3u);
    for (i = 0; i < 12; i++)
        if (i >= 1) return (unsigned)m[((unsigned)i << 11) & 3u][ga[((unsigned)i & g1) & 7u] % 4u];
    return 0;
}

/* a load folded into its use, past a store or a call */
static unsigned add_after(unsigned i, unsigned j, unsigned x) { unsigned t = ga[i]; ga[j] = 50; return t + x; }
static unsigned xor_after(unsigned *p, unsigned i, unsigned j, unsigned x) { unsigned t = p[i]; p[j] = 70; return x ^ t; }
static unsigned bump(void) { ga[2] += 100; return 1; }
static unsigned or_call(unsigned i, unsigned x) { unsigned t = ga[i]; x += bump(); return t | x; }
struct S { int a, b; };
static int rmw(struct S *p, struct S *q) { int t = p->a; q->a = 1000; p->a = t + 5; return p->a + q->a; }
static int rmw_ptr(int *p, int *q) { int t = *p; *q = 7; *p = t + 1; return *p; }
static int rmw_narrow(void *p) { *(int *)p = *(signed char *)p + 1; return *(int *)p; }

/* a load moved out of a loop, above the index it needs */
static unsigned hoisted(unsigned p0) {
    int i0, i1;
    unsigned c = 0;
    for (i0 = 12; i0 >= 0; i0 -= 2)
        for (i1 = 3; i1 < 17; i1 += 1)
            if ((unsigned)!(unsigned)i0 >= (ga[((unsigned)!(unsigned)i0) & 7u] ^ (unsigned)i0)) c++;
    return p0 + c;
}

/* v4 and v1 have phis nothing uses: their copies went over v2's */
static unsigned dead_phi(unsigned p0) {
    int v0 = 0;
    unsigned long long v1 = 0;
    unsigned char v2 = 0;
    unsigned v4 = 0;
    unsigned char a0[16];
    int z;
    for (z = 0; z < 16; z++) a0[z] = (unsigned char)(z * 37u + p0);
    v4 = (unsigned)a0[0];
    if (v4) { v4 -= 1u; v2 -= (unsigned char)0u; }
    v1 |= (unsigned long long)(unsigned)(((unsigned long long)(unsigned)a0[(1u + v4) & 15u] * (unsigned)v0) >> 32);
    return (unsigned)v2;
}

int main(void) {
    struct S s = { 1, 2 }, u = { 3, 4 };
    int v = 5, n = 0x12345680;
    unsigned w[4] = { 1, 2, 3, 4 };
    printf("%u %u\n", address_second(), hoisted(5));
    printf("%u\n", dead_phi(16));
    printf("%u\n", add_after(2, 2, 7));
    printf("%u\n", add_after(3, 2, 7));
    printf("%u\n", xor_after(w, 1, 1, 8));
    printf("%u\n", or_call(2, 8));
    printf("%d\n", rmw(&s, &s));
    printf("%d\n", rmw(&s, &u));
    printf("%d\n", rmw_ptr(&v, &v));
    printf("%d\n", rmw_narrow(&n));
    return 0;
}
