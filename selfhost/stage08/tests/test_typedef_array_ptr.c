/* A pointer to an array typedef's type: fe * for typedef long long
 * fe[16], and a parameter fe p[4], which is one.  fe * was a long long
 * **: p[1][2] loaded a pointer from the first row, sizeof *p was 4, and
 * passing a long long (*)[16] to it was "conversion between
 * incompatible pointer types".  And a long element: long (*r)[16]
 * spelled out, a struct member of that type, a global long g[4][16] and
 * an array of a long typedef had int elements in the C type, where a
 * local long q[4][16] kept long, and the two would not meet.  Last,
 * typedef long (*fep)[16] and a local array of pointers to arrays,
 * long (*r[3])[16], which were refused. */
#include <stdarg.h>

typedef long long fe[16];
typedef int row[4];
typedef long lrow[16];

struct L { long (*m)[16]; };
long lg[4][16];
lrow lgt[4];
long (*lgp)[16] = lg;
typedef long (*fep)[16];
typedef long (**fepp)[16];
fep gfp = lg;

static long via_fep(fep p, char *c) {
    fep r;
    fepp rr;
    long (*s)[16];
    r = p;
    rr = &r;
    s = (fep)c;
    return r[2][3] + (*rr)[1][2] + (long)sizeof *r + s[1][1] + gfp[3][3];
}

static long via_rows(int i) {
    long (*r[3])[16];
    r[0] = lg;
    r[1] = lg + 1;
    r[2] = &lg[2];
    return r[i][1][2] + (long)sizeof r + (long)sizeof *r[1];
}

struct S { fe *p; int tag; };

fe *gp;
static fe gtab[4];

static long long sum_p(fe *p, int n) {
    long long s;
    int i;
    int j;
    s = 0;
    for (i = 0; i < n; i++)
        for (j = 0; j < 16; j++) s = s + p[i][j];
    return s;
}

static long long sum_a(fe p[4]) {
    return p[1][2] + p[3][15];
}

static long long sum_spelled(long long (*p)[16]) {
    return p[2][3];
}

static long long first(long long *e) {
    return e[0] + e[1];
}

static long long via_va(int n, ...) {
    va_list ap;
    fe *p;
    va_start(ap, n);
    p = va_arg(ap, fe *);
    va_end(ap);
    return p[n][1];
}

int main(void) {
    fe t[4];
    long long u[4][16];
    fe *p;
    fe *q;
    fe **pp;
    fe a, *b;
    row r[3];
    row *rp;
    struct S s;
    int i;
    int j;
    for (i = 0; i < 4; i++)
        for (j = 0; j < 16; j++) {
            t[i][j] = i * 100 + j;
            u[i][j] = i * 1000 + j;
            gtab[i][j] = i * 10 + j;
        }
    p = t;
    if (sizeof *p != 16 * sizeof(long long)) return 1;
    if (sizeof p[1] != sizeof(fe)) return 2;
    if (p[1][2] != 102 || p[3][15] != 315) return 3;
    q = p + 2;
    if (q[0][3] != 203 || (*q)[4] != 204 || (*(p + 1))[5] != 105) return 4;
    if ((char *)(p + 1) - (char *)p != (int)sizeof(fe)) return 5;
    if (sum_p(t, 4) != sum_p(&t[0], 4) || sum_p(t, 1) != 120) return 6;
    if (sum_p(u, 1) != 120 || sum_a(u) != 1002 + 3015) return 7;
    if (sum_a(t) != 102 + 315) return 8;
    if (sum_spelled(p) != 203) return 9;
    if (first(*p) != 1 || first(p[3]) != 601) return 10;
    p[2][7] = 77;
    if (t[2][7] != 77) return 11;
    pp = &p;
    if ((*pp)[1][1] != 101 || pp[0][3][2] != 302) return 12;
    for (j = 0; j < 16; j++) a[j] = j * 2;
    b = &a;
    if ((*b)[5] != 10 || b[0][6] != 12) return 13;
    gp = gtab;
    if (gp[3][4] != 34 || sum_p(gp, 1) != 120) return 14;
    s.p = t;
    s.tag = 5;
    if (s.p[1][9] != 109 || (&s)->p[3][0] != 300 || s.tag != 5) return 15;
    if (((fe *)u)[1][4] != 1004) return 16;
    if (via_va(2, t) != 201) return 17;
    for (i = 0; i < 3; i++)
        for (j = 0; j < 4; j++) r[i][j] = i * 4 + j;
    rp = r;
    if (rp[2][3] != 11 || sizeof *rp != 4 * sizeof(int) || (rp + 1)[0][0] != 4) return 18;
    {
        long lq[4][16];
        lrow lt[4];
        long (*lr)[16];
        lrow *lp;
        struct L sl;
        lq[2][3] = 23;
        lt[1][5] = 15;
        lg[3][1] = 31;
        lgt[2][2] = 22;
        lr = lq;
        lp = lq;
        sl.m = lt;
        if (lr[2][3] != 23 || lp[2][3] != 23 || sl.m[1][5] != 15) return 19;
        lr = lt;
        lp = lg;
        sl.m = lgt;
        if (lr[1][5] != 15 || lp[3][1] != 31 || sl.m[2][2] != 22 || lgp[3][1] != 31) return 20;
        if (sizeof *lr != 16 * sizeof(long) || sizeof *sl.m != sizeof(lrow)) return 21;
        lg[2][3] = 1;
        lg[1][2] = 2;
        lg[1][1] = 4;
        lg[3][3] = 8;
        if (via_fep(lg, (char *)lg) != 1 + 2 + (long)sizeof(lrow) + 4 + 8) return 22;
        lg[2][2] = 5;
        lg[3][2] = 7;
        i = (int)(3 * sizeof(long *) + sizeof(lrow));
        if (via_rows(0) != 2 + i || via_rows(1) != 5 + i || via_rows(2) != 7 + i) return 23;
    }
    return 0;
}
