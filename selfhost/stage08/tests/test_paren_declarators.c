/* Parenthesized declarators stage08 cc refused (selfhost ISSUES-125):
 * a static or file-scope array of pointers to arrays, T (*name[N])[M],
 * and a static T (*name)[M] in a block; an automatic array of function
 * pointers; T (*name) with nothing after the ), which is T *name and
 * was taken for a function pointer; (*(name)); and, at block scope, a
 * declarator list going on past any of these -- int (*a)[4], (*b)[4];
 * int x, (*fp)(int) -- which stopped at the comma. */
typedef long long i64;
typedef long row4[4];

static i64 g0[4][3], g1[2][3];
static i64 (*fs[2])[3] = { g0, g1 };       /* file-scope static, initialized */
i64 (*fe[3])[3];                            /* tentative */
static short (*fz[2])[5];
extern long (*ex[])[4];
static long q0[2][4], q1[3][4];
long (*ex[2])[4] = { q1, q0 };
static long (*un[])[4] = { q0, q1, q0 + 1 };
static long (*pa[2])[4], (*pb[3])[4];
static unsigned char c3[2][3][5];
static unsigned char (*t3[2])[3][5] = { c3, c3 + 1 };
static int g[3][4];
int (*fq) = &g[1][0], fx = 3;               /* int *fq */
row4 (*ftq) = q0;
int (*(fr))[4] = g;

static int add1(int x) { return x + 1; }
static int dbl(int x) { return x * 2; }

static int in_block(void) {
    static i64 (*sl[2])[3] = { g1, g0 };
    static int (*sz[3])[4];
    static long (*lu[])[4] = { q1, q0 };
    static unsigned char (*l3[1])[3][5] = { c3 };
    static long (*la[2])[4], (*lb[2])[4];
    static int (*sr)[4] = g + 1, n = 5, (*sf)(int) = dbl, *sp = &g[0][0];
    int r;
    la[1] = q1;
    lb[0] = q0 + 1;
    sz[1] = g;
    n++;
    r = (int)(sl[0][1][2] + sl[1][2][1]) + sz[1][1][2] + (sz[0] == 0);
    r += (int)(lu[0][2][3] + l3[0][1][2][4] + la[1][1][1] + lb[0][0][2]);
    r += sr[0][1] + n + sf(3) + *sp;
    if (sizeof lu != 2 * sizeof lu[0] || sizeof *l3[0] != 15 || sizeof **l3[0] != 5) return -1;
    if (sizeof *sl[0] != 3 * sizeof(i64) || sizeof *sz[0] != 4 * sizeof(int)) return -2;
    return r;
}

int main(void) {
    int i, j, k;
    for (i = 0; i < 4; i++) for (j = 0; j < 3; j++) g0[i][j] = i * 10 + j + 1;
    for (i = 0; i < 2; i++) for (j = 0; j < 3; j++) g1[i][j] = 100 + i * 7 + j;
    for (i = 0; i < 2; i++) for (j = 0; j < 4; j++) q0[i][j] = i * 4 + j + 1;
    for (i = 0; i < 3; i++) for (j = 0; j < 4; j++) q1[i][j] = 50 + i * 4 + j;
    for (i = 0; i < 3; i++) for (j = 0; j < 4; j++) g[i][j] = i * 4 + j + 1;
    for (i = 0; i < 2; i++) for (j = 0; j < 3; j++) for (k = 0; k < 5; k++)
        c3[i][j][k] = (unsigned char)(i * 15 + j * 5 + k);

    /* file scope */
    if (fs[0][3][2] != 33 || fs[1][1][0] != 107) return 1;
    fe[0] = g0; fe[1] = g1; fe[2] = g0 + 1;
    if (fe[2][1][1] != 22 || (*fe[1])[2] != 102) return 2;
    if (fz[1] != 0 || sizeof *fz[0] != 5 * sizeof(short)) return 3;
    if (sizeof fs != 2 * sizeof fs[0] || sizeof fe != 3 * sizeof fe[0]) return 4;
    if (ex[0][2][1] != 59 || ex[1][1][3] != 8) return 5;
    if (sizeof un != 3 * sizeof un[0] || un[2][0][0] != 5 || un[1][2][2] != 60) return 6;
    pa[0] = q0; pb[2] = q1 + 2;
    if (pa[0][1][1] != 6 || pb[2][0][3] != 61 || pb[2] - q1 != 2) return 7;
    if (t3[1][0][2][4] != 29 || t3[0][1][1][1] != 21 || t3[1] - t3[0] != 1) return 8;
    if (sizeof *t3[0] != 15 || sizeof **t3[0] != 5) return 9;
    fs[1]++;
    if (fs[1][0][1] != 108) return 10;
    if (*fq != 5 || fx != 3 || ftq[1][2] != 7 || sizeof *ftq != sizeof(row4) || fr[2][3] != 12) return 11;

    /* block scope */
    if (in_block() != 310 || in_block() != 311) return 12;
    {
        int (*a)[4] = g, (*b)[4] = g + 2;
        int x = 7, (*fp)(int) = add1, y = 9, *(*pp)[4] = 0;
        int (*f1)(int) = dbl, (*f2)(int), z = 3;
        int (*ar[2])[4], (*fa[2])(int), w[2] = { 4, 5 }, (*bb)[4] = g + 1;
        int (*fi[2])(int) = { dbl, add1 };
        long (*lr)[4] = q0, kk = 2, (*lr2)[4] = q0 + 1;
        row4 *tp = q0, (*tq) = q0 + 1;
        int m = 1, (n) = 2, (*q) = &g[1][1], (*(r))[4] = g, (*const cq) = &g[2][3];
        f2 = add1;
        ar[0] = g + 1; ar[1] = g;
        fa[0] = dbl; fa[1] = add1;
        if (a[1][2] != 7 || b[0][3] != 12 || x != 7 || fp(y) != 10 || pp != 0) return 13;
        if (f1(z) != 6 || f2(z) != 4 || ar[0][1][1] != 10 || ar[1][2][0] != 9) return 14;
        if (fa[0](w[1]) != 10 || fa[1](w[0]) != 5 || fi[0](4) != 8 || fi[1](4) != 5) return 15;
        if (bb[1][3] != 12 || lr[1][2] != 7 || kk != 2 || lr2[0][0] != 5) return 16;
        if (tp[1][1] != 6 || tq[0][3] != 8) return 17;
        if (m + n != 3 || *q != 6 || r[2][2] != 11 || *cq != 12) return 18;
        if (sizeof fi != 2 * sizeof fi[0] || sizeof *lr != sizeof(row4)) return 19;
    }
    for (i = 0; i < 3; i++) {
        int c = i, (*rp)[4] = g + i, d = c * 2;
        if (rp[0][c] + d != i * 5 + 1 + 2 * i) return 20;
    }
    return 0;
}
