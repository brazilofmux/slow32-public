/* Calls the functions of ftier-conv.s, each warm before its callers are, with
   as much as possible kept in callee-saved registers across every call
   (tools/dbt/ftier-test.sh: the same output with and without the tier). */
#include <stdio.h>
#include <string.h>

unsigned usepriv(unsigned, unsigned), usetail(unsigned, unsigned), usetail2(unsigned, unsigned);
unsigned useleaves(unsigned, unsigned), lands(unsigned, unsigned), paras(unsigned, unsigned);
unsigned a9(unsigned, unsigned), k7(unsigned, unsigned), i2(unsigned, unsigned), rr15(unsigned, unsigned);
unsigned usefind(unsigned, unsigned), usepast(unsigned, unsigned);
void *tailcpy(void *, const void *, unsigned);
unsigned long long taildiv(unsigned long long, unsigned long long);
long long tailmod(long long, long long);

typedef unsigned fn_t(unsigned, unsigned);

#define KEEP(name, callee) \
__attribute__((noinline)) static unsigned name(unsigned x, int n) \
{ \
    unsigned a = x, b = x * 3, c = x ^ 77, d = x + 9, e = ~x, f = x << 4, g = x >> 3, h = x * 11; \
    for (int i = 0; i < n; i++) { \
        a += callee(b, c); b ^= a + d; c = c * 5 + e; d += f ^ i; \
        e -= callee(g, i & 1); f = f * 3 + h; g ^= b; h += a; \
    } \
    return a ^ b * 3 ^ c * 5 ^ d * 7 ^ e * 11 ^ f * 13 ^ g * 17 ^ h * 19; \
}
KEEP(kpriv, usepriv)
KEEP(ktail, usetail)
KEEP(ktail2, usetail2)
KEEP(kleaves, useleaves)
KEEP(kparas, paras)
KEEP(ka9, a9)
KEEP(kk7, k7)
KEEP(ki2, i2)
KEEP(kr15, rr15)
KEEP(kfind, usefind)
KEEP(kpast, usepast)

__attribute__((noinline)) static unsigned kknown(unsigned x, int n)
{
    static char s[64], d[64];
    unsigned long long u = x * 1234567ull + 99, v = x | 1;
    long long t = -(long long)u;
    unsigned sum = 0;
    for (int i = 0; i < 60; i++) s[i] = (char)(x + i);
    for (int i = 0; i < n; i++) {
        s[i % 40] ^= i;
        sum = sum * 31 + (unsigned)((char *)tailcpy(d + i % 8, s, i % 40) - d) + (unsigned char)d[i % 50];
        u += taildiv(u, v + i); t -= tailmod(t, i + 1000003);
        sum ^= (unsigned)u ^ (unsigned)(u >> 32) ^ (unsigned)t ^ (unsigned)(t >> 32);
    }
    return sum;
}

int main(void)
{
    /* the helpers warm first, through one caller */
    unsigned w = 0;
    for (unsigned i = 0; i < 40; i++) w += usepriv(i, w) ^ lands(i, w);
    printf("%08x\n", w);
    for (unsigned r = 1; r <= 60; r++) {
        int n = r < 30 ? (int)r : 200;
        printf("%u: %08x %08x %08x %08x %08x %08x\n", r, kpriv(r, n), ktail(r, n), ktail2(r, n), kleaves(r, n),
               kparas(r, n), kknown(r, n));
        printf("%u: %08x %08x %08x %08x\n", r, ka9(r, n), kk7(r, n), ki2(r, n), kr15(r, n));
        printf("%u: %08x %08x\n", r, kfind(r, n), kpast(r, n));
    }
    return 0;
}
