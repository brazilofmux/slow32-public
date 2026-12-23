/* What regression/fuzz/crossfuzz.py found wrong in cc-a64 on its first
 * day (2026-12-22; selfhost ISSUES-149), the shapes by hand. */
#include <stdio.h>

/* a phi and its argument given one register while both were wanted */
static unsigned fib(int n) { unsigned a = 0, b = 1, t; while (n-- > 0) { t = a + b; a = b; b = t; } return a; }
static int prev(const int *p, int n) {
    int last = -1, cur = 0, i, s = 0;
    for (i = 0; i < n; i++) { s = s * 3 + last; last = cur; cur = p[i]; }
    return s + last;
}
static int rot(int n) { int a = 1, b = 2, c = 3, t; while (n--) { t = a; a = b; b = c; c = t; } return a * 100 + b * 10 + c; }
static int old_after(int i, int n) { int old, c = 0; do { old = i; i = i + 1; c += 3; } while (old < n); return c * 100 + i; }
static unsigned kept(unsigned p0, unsigned p1) {
    unsigned short v1 = 0;
    unsigned x;
    int i;
    v1 |= (unsigned short)p0;
    x = p1 > 3u ? 2u : v1;
    if (x % 6u == 2u)
        for (i = 4; i >= 0; i -= 3)
            if (i == 2) v1 = (unsigned short)(((int)(unsigned)v1 >> 22) != (0xfffff800u ^ (unsigned)i));
    return v1 + 2048u;
}

/* a static pointer's offset */
struct S { int a; long b; };
static unsigned long long gm[4][4];
static long gl[4][6];
static struct S gs[4];
static unsigned long long (*p1)[4] = gm + 1;
static long (*p2)[6] = &gl[1];
static long *p3 = &gs[1].b;
static char *p4 = "abc" + 1;
static long *tab[3] = { gl[0], gl[0] + 1, &gl[2][1] };
static char *p5 = (char *)gm + 5;
static int far(void *p, void *q) { return (int)((char *)p - (char *)q); }

static unsigned rem_of(unsigned x) { return x ? 1000u % x : 0; }
static unsigned bic_imm(unsigned x) { return (~x & 7u) + (~x | 0xf0u) + (~x ^ 0xffu); }
static unsigned udiv_const(void) { return 1u / 0xFFFFFFFFu + 7u % 0xFFFFFFFEu + 0xFFFFFFFFu / 0xFFFFFFFEu; }

/* spilled operands of %, further than 256 bytes from the frame pointer;
 * and base + (index << 3) whose index register was free by the load */
static unsigned g;
static unsigned crowd(unsigned a, unsigned b, unsigned c, unsigned d) {
    unsigned long long m[4][4], (*r)[4] = m;
    unsigned v[12], pad[80], i, j, s = 0;
    for (i = 0; i < 4; i++) for (j = 0; j < 4; j++) m[i][j] = i * 131u + j * 7u + 3u;
    for (i = 0; i < 80; i++) pad[i] = i * a;
    for (i = 0; i < 12; i++) v[i] = i * 37u + b;
    for (i = 0; i < 9; i++) {
        unsigned t0 = v[i] ^ a, t1 = v[i + 1] + b, t2 = v[i + 2] - c, t3 = v[i + 3] * 3u, t4 = t0 + t1,
                 t5 = t1 ^ t2, t6 = t2 + t3, t7 = t3 ^ t0, t8 = t4 * 5u, t9 = t5 + i, ta = t6 ^ d, tb = t7 + 1u;
        s += (unsigned)r[(0u - i) & 3u][(t0 % 3u + 0u - i) & 3u];
        g -= i;
        s ^= (unsigned)r[t1 % 3u][(0u - i) % 4u] + pad[t2 % 80u];
        s += t0 % 7u + t1 % 11u + t2 % 13u + t3 % 5u + t4 % 9u + t5 % 6u;
        s = s * 3u + (t6 % 3u) * (t7 % 10u) + (t8 % 17u) * (t9 % 19u) + (ta % 23u) + (tb % 29u) + (100000u % (t0 | 1u));
        s ^= t0 + t1 * 2u + t2 * 3u + t3 * 5u + t4 * 7u + t5 * 11u + t6 * 13u + t7 + t8 + t9 + ta + tb;
    }
    return s + g;
}

int main(void) {
    static const int v[] = { 5, 8, 13, 2, 9, 4, 1, 7, 3 };
    int i;
    for (i = 0; i < 9; i++)
        printf("%u %d %d %d %u\n", fib(i), prev(v, i), rot(i), old_after(i, 5), kept(3846475043u + (unsigned)i, (unsigned)i));
    printf("%d %d %d %s\n", far(p1, gm), far(p2, gl), far(p3, gs), p4);
    printf("%d %d %d %d\n", far(tab[0], gl), far(tab[1], gl), far(tab[2], gl), far(p5, gm));
    for (i = 0; i < 9; i++)
        printf("%u %u %u\n", rem_of((unsigned)v[i]), bic_imm((unsigned)v[i]), crowd((unsigned)i, (unsigned)v[i], 77u, 3000000000u));
    printf("%u %u %d\n", udiv_const(), 4000000000u, -2147483647 - 1);
    return 0;
}
