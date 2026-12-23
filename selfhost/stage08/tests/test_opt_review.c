/* What reading stage08's optimizer found (selfhost ISSUES-150, 2026-12-22):
 * each function here is a shape some pass had wrong, or one beside it that
 * it had right.  a: loads hoisted over a store on the way into the loop,
 * !(!!x < y), char and short locals read through a pointer of the other
 * signedness; b: the AST folder -- labels inside if (0), 64-bit constants
 * as conditions, unsigned constants cast to wider types; d, e: conditions
 * and switches on 64-bit and floating values; f: the loops the unroller
 * and the peeler count, the inliner, small copies.  want[] is the host
 * compiler's answers at -O0.  main returns 0, or 1 + the number of the
 * first check that failed (at most 125). */
#include <string.h>
static int nck, bad;
static void ck(long long v);

static int a_g = 1, h = 2;
static volatile int a_vz = 0;
/* a load hoisted out of a loop, over a store on one way into it */
static int a_hoist1(int c, int n) {
    int x = 0;
    if (c) { a_g = 50; goto L; }
    else goto L;
L:
    x += a_g;
    if (--n) goto L;
    return x;
}
static int a_hoist2(int c, int n) {
    int x = 0;
    if (c) a_g = 60;
L:  x += a_g;
    if (--n) goto L;
    return x;
}
static int a_hoist3(int c, int n, int *p) {
    int x = 0;
    switch (c) { case 1: *p = 7; goto L; case 2: *p = 9; goto L; default: goto L; }
L:  do { x += *p; } while (--n);
    return x;
}
static int a_hoist4(int c, int n) {
    int x = 0;
    if (c) { h = 5; } else { h = 6; }
    while (n--) x += h;
    return x;
}
static int a_not1(int p, int q) { int a = !p; int b = !a; return !(b < q); }
static int a_not2(int p, int q) { int a = !p; int b = !a; return !(b == q); }
static unsigned a_not3(unsigned p, unsigned q) { return !((unsigned)!!p > q); }
static int a_pun1(int x) { signed char c = (signed char)x; return *(unsigned char *)&c; }
static int a_pun2(int x) { unsigned char c = (unsigned char)x; return *(signed char *)&c; }
static int a_pun3(int x, int k) { short s = (short)x; if (k) k = 2; return *(unsigned short *)&s + k; }
static int a_pun4(int x, int k) { signed char c = (signed char)x; unsigned char *p = (unsigned char *)&c; if (k > 3) return *p; return c; }
static int a_nar1(int *q, unsigned char *p, int x) { *p = x; *q = *p; return *p + 1; }
static int a_nar2(signed char *p, int x) { return (*p = x) + *p; }
static long long a_cse1(long long x, long long y, int *o) { *o = (int)x + (int)y; return x + y; }
static long long a_cse2(long long x, long long y, int *o) { long long r = x * y; *o = (int)x * (int)y; return r; }
static int a_cse3(long long x, long long y) { return ((int)x < (int)y) * 2 + (x < y); }
static int a_cse4(long long x) { return ((int)x == 0) * 2 + (x == 0); }
static long long a_cse5(long long x, int *o) { *o = -(int)x; return -x; }
static unsigned a_sh(unsigned x) { return (x >> 31) + ((unsigned)((int)x >> 31) & 1u) * 2; }
static void a_main(void) {
    int o, q, a[2] = { 3, 4 }; unsigned char uc; signed char sc;
    { ck(a_hoist1(1, 3)); } a_g = 1; { ck(a_hoist1(0, 3)); } a_g = 1; { ck(a_hoist2(1, 3)); ck(a_g); }
    a[0] = 3; { ck(a_hoist3(1, 3, a)); } { ck(a_hoist3(2, 3, a)); } { ck(a_hoist3(3, 3, a)); }
    { ck(a_hoist4(1, 3)); ck(a_hoist4(0, 3)); }
    { ck(a_not1(5, 1)); ck(a_not1(0, 1)); ck(a_not1(5, 2)); ck(a_not1(0, 0)); }
    { ck(a_not2(5, 1)); ck(a_not2(0, 1)); ck(a_not2(5, 0)); ck(a_not2(0, 0)); }
    { ck(a_not3(5, 1)); ck(a_not3(0, 1)); ck(a_not3(5, 0)); ck(a_not3(0, 0)); }
    { ck(a_pun1(-1)); ck(a_pun2(200)); ck(a_pun3(-2, 1)); ck(a_pun4(-3, 9)); ck(a_pun4(-3, 1)); }
    { ck(a_nar1(&q, &uc, 300)); ck(q); } { ck(a_nar2(&sc, 200)); }
    { ck(a_cse1(0x100000001LL, 0x700000002LL, &o)); } { ck(o); }
    { ck(a_cse2(0x100000001LL, 3LL, &o)); } { ck(o); }
    { ck(a_cse3(0x100000001LL, 2LL)); ck(a_cse3(1LL, 0x100000000LL)); ck(a_cse4(0x100000000LL)); }
    { ck(a_cse5(0x100000001LL, &o)); } { ck(o); ck(a_sh(0x80000000u)); }
}

static int b_into_if0(int n) { int r = 0; if (n > 3) goto L; r = 1; if (0) { L: r = 2; } return r; }
static int b_into_else(int n) { int r = 0; if (n > 3) goto L; if (1) { r = 5; } else { L: r = 6; } return r; }
static int b_into_while0(int n) { int r = 0; if (n > 3) goto L; r = 9; while (0) { L: r += 2; } return r; }
static int b_into_switch(int n) { int r = 0; switch (n) { case 1: r = 1; break; if (0) { case 2: r = 2; } if (0) { default: r = 3; } r += 10; } return r; }
static int b_into_for0(int n) { int r = 0; if (n > 3) goto L; r = 9; for (; 0;) { L: r += 2; } return r; }
static int b_decl_if0(int n) { int r = 1; if (sizeof(int) == 8) { case_never: r = 7; if (n) goto case_never; } return r; }
static int b_bang64(void) { return !0x100000000LL; }
static int b_if64(void) { if (0x100000000LL) return 1; return 0; }
static int b_while64(void) { int n = 0; while (0x100000000ULL) { if (++n > 3) break; } return n; }
static int b_for64(void) { int n = 0; for (; 0x100000000ULL;) { if (++n > 3) break; } return n; }
static int b_do64(void) { int n = 0; do { if (++n > 3) break; } while (0x100000000ULL); return n; }
static int b_tern64(int a) { return 0x100000000LL ? a : -a; }
static int b_land64(int a) { return (0x100000000LL && a) + (0x100000000LL || a) * 2; }
static double b_ucast(void) { return (double)(1u - 2u); }
static double b_ucast2(void) { return (double)-1u + (double)~0u; }
static long long b_ull(void) { return (long long)(1u - 2u) + (-1u) + (long long)~5u; }
static long long b_ush(int s) { return (long long)(1u << 31) + (0x80000000u >> 1) + s; }
static int b_ucmp(int x) { return ((1u - 2u) > (unsigned)x) + (x < 3u - 4u) * 2 + (((1u - 2u) >> 28) == 15u) * 4 + ((0u - 7u) / 2u > 100u) * 8 + ((0u - 7u) % 10u == 9u) * 16; }
static unsigned b_udiv(void) { return (3u - 5u) / 3 + (3u - 5u) % 7; }
static int b_ub(unsigned char c) { return (c * 2) + (4 * c) + (-c * 8); }
static long long b_wmul(int x, unsigned u) { return (long long)x * 4 + u * 8 + 2 * (long long)u; }
static double b_dmul(double d) { return d * 2 + 4 * d; }
static float b_fsel(void) { return !0.5 + !0.0f * 2 + (0.5 ? 4 : 0) + (0.0 || 0.25) * 8; }
static int b_fif(void) { int r = 0; if (0.5) r = 1; while (0.25) { r += 2; break; } return r; }
static int b_pcond(void) { return ("a" ? 1 : 2) + (!"b") * 4; }
static unsigned b_mixed(void) { return (unsigned char)300 + (signed char)200 + (unsigned short)-1 + (short)40000; }
static int b_sizet(void) { return (sizeof(int) - 5 > 0) + (-1 < sizeof(int)) * 2 + ((-1 >> 1) == -1) * 4; }
static void b_main(void) {
    int i;
    for (i = 0; i < 6; i++) { ck(b_into_if0(i)); ck(b_into_else(i)); ck(b_into_while0(i)); ck(b_into_switch(i)); ck(b_into_for0(i)); ck(b_decl_if0(i)); }
    { ck(b_bang64()); ck(b_if64()); ck(b_while64()); ck(b_for64()); ck(b_do64()); ck(b_tern64(3)); ck(b_land64(0)); }
    { ck((long long)((b_ucast()) * 100)); ck((long long)((b_ucast2()) * 100)); ck(b_ull()); ck(b_ush(1)); }
    { ck(b_ucmp(5)); ck(b_ucmp(-1)); ck(b_udiv()); ck(b_ub(200)); ck(b_wmul(-3, 0x80000001u)); ck((long long)((b_dmul(1.5)) * 100)); }
    { ck((long long)((b_fsel()) * 100)); ck(b_fif()); ck(b_pcond()); ck(b_mixed()); ck(b_sizet()); }
}

static volatile int d_zero;
static int d_t1(long long x) { if (x) return 1; return 0; }
static int d_t2(unsigned long long x) { int n = 0; while (x) { x <<= 8; n++; } return n; }
static int d_t3(long long x, int a) { return x && a; }
static int d_t4(long long x, int a) { return x || a; }
static int d_t5(long long x) { return !x; }
static int d_t6(long long x) { return !!x; }
static int d_t7(long long x, int a, int b) { return x ? a : b; }
static int d_t8(char *p) { if (p) return 1; return 0; }
static int d_t9(double d) { if (d) return 1; return 0; }
static int d_t10(double d, float f) { return (d && f) + (d || f) * 2 + !d * 4 + !f * 8 + (d ? 16 : 0) + (f ? 32 : 0); }
static int d_t11(long long a, long long b) { int n = 0; if (a & b) n = 1; if (a ^ b) n += 2; if ((unsigned long long)a - b) n += 4; if (a >> 32) n += 8; if (!(a & b)) n += 16; return n; }
static int d_t12(long long x) { int n = 0; for (; x; x &= (long long)((unsigned long long)x - 1)) n++; return n; }
static int d_t13(long long x) { int n = 0; do { n++; x >>= 1; } while (x); return n; }
static int d_t14(long long x) { switch (x) { case 0: return 1; case 0x100000000LL: return 2; case 1: return 3; } return 4; }
static int d_t15(unsigned long long x) { _Bool b = x; return b; }
static int d_t16(double d, float f) { _Bool b = d; _Bool c = f; return b + c * 2; }
static void d_main(void) {
    static long long v[7] = { 0, 1, 0x100000000LL, -0x100000000LL, 0x8000000000000000LL, 0xffffffffLL, -1 };
    static double d[5] = { 0.0, -0.0, 0.5, 2.0, 1e-300 };
    int i;
    for (i = 0; i < 7; i++) {
        long long x = v[i];
        { ck(d_t1(x)); ck(d_t2(x)); ck(d_t3(x, 1)); ck(d_t3(x, 0)); ck(d_t4(x, 0)); ck(d_t4(x, 1)); ck(d_t5(x)); ck(d_t6(x)); ck(d_t7(x, 3, 4)); }
        { ck(d_t11(x, 0x300000000LL)); ck(d_t12(x)); ck(d_t13(x & 0x7fffffffffffffffLL)); ck(d_t14(x)); ck(d_t15(x)); ck(d_t11(x, 1)); }
    }
    { ck(d_t8((char *)0)); ck(d_t8("x")); }
    if (sizeof(char *) == 8) { ck(d_t8((char *)(unsigned long)v[2])); } else ck(1);
    for (i = 0; i < 5; i++) { ck(d_t9(d[i])); ck(d_t10(d[i], (float)d[i])); ck(d_t16(d[i], (float)d[i])); }
}

static int e_s1(long long x) { switch (x) { case 0x100000000LL: return 2; case 0: return 1; case 0x100000001LL: return 4; case 1: return 3; case -1: return 5; case 0x7fffffffffffffffLL: return 6; case 2: return 7; case 3: return 8; } return 9; }
static int e_s2(unsigned long long x) { switch (x) { case 0xffffffffULL: return 1; case -1: return 2; default: return 3; case 0x8000000000000000ULL: return 4; } }
static int e_s3(long long x, int y) { int r = 0; switch ((long long)((unsigned long long)x + 1)) { case 1: r = 1; case 2: r += 2; switch ((long long)((unsigned long long)x << 32)) { case 0x100000000LL: r += 100; } break; case 0x100000001LL: r = y; } return r; }
static void e_main(void) {
    static long long v[] = { 0, 1, 2, 3, 4, -1, 0x100000000LL, 0x100000001LL, 0x200000000LL, 0x7fffffffffffffffLL, 0x8000000000000000LL, 0xffffffffLL };
    int i;
    for (i = 0; i < 12; i++) { ck(e_s1(v[i])); ck(e_s2(v[i])); ck(e_s3(v[i], i)); }
}

static int *f_gp; static int f_cnt;
static void f_bump(void) { if (f_gp) *f_gp += 1; f_cnt++; }
static int f_u1(void) { int i, n = 0; int *p = &i; for (i = 0; i < 6; i++) { n = n * 10 + i; (*p)++; } return n; }
static int f_u2(void) { int i; f_gp = &i; f_cnt = 0; for (i = 0; i < 6; i++) f_bump(); f_gp = 0; return f_cnt; }
static int f_u3(void) { int i, n = 0; for (i = -3; i < 5u; i++) n++; return n; }
static int f_u4(void) { int i, n = 0; for (i = 5; i > -2; i--) { if (i < 3u) n += 10; n++; } return n; }
static int f_u5(void) { int i; for (i = 0; i < 0x100000005LL; i++) { if (i == 20) return i; } return -1; }
static int f_u6(int k) { int i = 2, r = 0; switch (k) { case 0: for (i = 0; i < 4; i++) { case 1: r = r * 10 + i; } } return r; }
static int f_p1(void) { int i, n = 0; int *p = &i; for (i = 0; i < 40; i++) { if (i == 39) n += 1000; n++; if (n == 5) *p = 30; } return n; }
static int f_p2(void) { int i, n = 0; for (i = 0; i < 40; i++) { if (i != 0x100000027LL) n += 1; else n += 1000; } return n; }
static int f_p3(int k) { int i = 38, r = 0; switch (k) { case 0: for (i = 0; i < 40; i++) { case 1: if (i == 39) r += 100; r++; } } return r; }
static int f_p4(void) { int i, n = 0; for (i = 38; i > -2; i--) { if (i < 1000u) n++; else n += 100; } return n; }
static int f_p5(void) { unsigned i; int n = 0; for (i = 0; i < 40; i++) { if (i > -1) n++; if (i == 39) n += 100; if (i < 39) n += 2; } return n; }
static signed char f_sc(int x) { return x; }
static unsigned char f_uc(int x) { if (x > 1000) return 7; return x; }
static _Bool f_bl(int x) { return x; }
static _Bool f_bd(double x) { return x; }
static float f_fl(double x) { return x; }
static long long f_ll(int x) { return x; }
static unsigned long long f_ul(unsigned x) { return x; }
static int f_ds(double x) { return x; }
static int f_ch(unsigned char c, short s) { return c + s; }
static int f_q3(int x) { return f_sc(x) + f_uc(x) * 3 + f_bl(x) * 5 + f_bd(x * 0.25) * 7 + (int)f_fl(x + 0.5) + (int)(f_ll(-x) >> 32) + (int)(f_ul(-x) >> 32) + f_ds(x * 1.5) + f_ch(x, x); }
static int f_rec2(int n); static int rec1(int n) { return n <= 0 ? 0 : 1 + f_rec2(n - 1); } static int f_rec2(int n) { return n <= 0 ? 0 : 2 + rec1(n - 1); }
static int f_noret(int x) { if (x) { int y = x; x = y + 1; { int y = 9; x += y; } return x + y; } return 0; }
struct s16 { signed char a; short b; int c; double d; signed char e[7]; };
static int f_mc(int k) { struct s16 a, b; signed char x[16], y[16]; int i; unsigned r = 0; short h[8]; for (i = 0; i < 16; i++) x[i] = (signed char)(i * 37 + k); memcpy(y, x, 16); memcpy(h, y + 1, 7 * 2); memcpy((char *)h + 3, x, 5);
  for (i = 0; i < 16; i++) r = r * 31 + y[i]; for (i = 0; i < 7; i++) r = r * 31 + h[i]; memset(&a, k, sizeof a); a.c = k; memcpy(&b, &a, sizeof b); memcpy(b.e, x + 2, 7); r += b.c + b.a + b.b + b.e[6];
  r += (char *)memcpy(y + 3, x, 3) - (char *)y; memcpy(&i, x + 5, 4); return r + i; }
static int f_bump_i(int *p) { return (*p)++; }
static int f_mc2(void) { char a[8], b[8]; int k = 0; memcpy(a, "abcdefg", 8); memcpy(b + f_bump_i(&k), a + f_bump_i(&k), 4); return k * 1000 + b[1 - 1 + (b[0] == 'b' ? 0 : 1)]; }
static int f_cs(int a, int b) { return (a ? 5 : -7) + (a < b ? 100 : 0) * 2 + ((a & 6) ? 1 : 1) + ((a > b) == 1 ? 0x7fffffff : 0) / 3; }
static void f_main(void) {
    int i;
    { ck(f_u1()); ck(f_u2()); ck(f_u3()); ck(f_u4()); ck(f_u5()); }
    { ck(f_u6(0)); ck(f_u6(1)); ck(f_p1()); ck(f_p2()); ck(f_p3(0)); ck(f_p3(1)); ck(f_p4()); ck(f_p5()); }
    { ck(1); ck(2); ck(rec1(9)); ck(f_noret(4)); }
    for (i = -300; i < 1100; i += 137) { ck(f_q3(i)); ck(f_mc(i)); ck(f_cs(i, 100)); }
    { ck(f_mc2() / 1000); }
}

static const long long want[307] = {
    150, 3, 180, 60, 21, 27, 27, 15, 18, 1, 0, 0, 1, 0, 1, 1, 0, 1, 1, 0, 1, 255, -56,
    65536, 253, -3, 45, 44, -112, 34359738371LL, 3, 12884901891LL, 3, 2, 1, 2,
    -4294967297LL, -1, 3, 1, 5, 9, 13, 9, 1, 1, 5, 9, 1, 9, 1, 1, 5, 9, 12, 9, 1, 1, 5, 9,
    13, 9, 1, 2, 6, 2, 13, 2, 1, 2, 6, 2, 13, 2, 1, 0, 1, 4, 4, 4, 3, 2, 429496729500LL,
    858993459000LL, 12884901880LL, 3221225473LL, 31, 28, 1431655766, -400, 4294967294LL,
    900, 1400, 3, 1, 39987, 5, 0, 0, 0, 0, 0, 1, 1, 0, 4, 22, 0, 1, 1, 0, 22, 1, 8, 1, 0,
    1, 1, 0, 1, 3, 22, 1, 1, 3, 1, 1, 1, 4, 1, 0, 1, 1, 0, 1, 3, 15, 1, 33, 2, 1, 30, 1,
    4, 1, 0, 1, 1, 0, 1, 3, 15, 32, 63, 4, 1, 30, 1, 1, 1, 0, 1, 1, 0, 1, 3, 30, 1, 1, 4,
    1, 30, 1, 8, 1, 0, 1, 1, 0, 1, 3, 22, 32, 32, 4, 1, 7, 1, 8, 1, 0, 1, 1, 0, 1, 3, 15,
    64, 63, 4, 1, 15, 0, 1, 1, 0, 12, 0, 0, 12, 0, 1, 51, 3, 1, 51, 3, 1, 26, 1, 1, 3, 3,
    3, 3, 102, 7, 3, 0, 8, 3, 0, 9, 3, 0, 5, 2, 0, 2, 3, 6, 4, 3, 0, 9, 3, 0, 6, 3, 0, 9,
    4, 0, 9, 1, 0, 24, 3, 0, 37, 20, 123, 23, 1014, 40, 140, 102, 139, 178, 1, 2, 13, 18,
    -233, -369990761, 206, -92, 513066093, 206, 816, 1496582211, 206, 954, -2111239143,
    715827888, 1863, -329101585, 715827888, 1747, 87445701, 715827888, 1888, 1324790939,
    715827888, 2796, -1283606159, 715827888, 2937, -1980941497, 715827888, 3845,
    599982109, 715827888, 3869, -310337293, 715827888, 2,
};
static void ck(long long v) {
    if (nck >= (int)(sizeof want / sizeof want[0]) || want[nck] != v) {
        if (bad == 0) bad = nck < 125 ? nck + 1 : 125;
    }
    nck++;
}
int main(void) {
    a_main(); b_main(); d_main(); e_main(); f_main();
    if (nck != sizeof want / sizeof want[0]) return 126;
    return bad;
}
