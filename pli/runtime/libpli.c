/* libpli.c -- the PL/I run time for SLOW-32, P1's part: the PRINT
 * file SYSPRINT, list-directed output, the conversion of fixed values
 * to characters, and the character string operations.
 *
 * Stream output follows the standard's model (X3.74-1987, 8.8.2 and
 * 8.8.3): a file has a current column (0 at the start of a line) and
 * line (1 at the top of a page); a linemark is "\n", a pagemark "\f",
 * a carriage return "\r".  What G leaves to the implementation
 * (1.5.2 items 44-46) is PL/I (F)'s, from its IHETAB: LINESIZE 120,
 * PAGESIZE 60, tab positions 25, 49, 73, 97 and 121 -- and 1, which G's
 * PUT-LIST needs to start a line's first item in column 1.
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

struct pli_file {
    int col;        /* symbols on the current line */
    int line;       /* the current line of the page, from 1 */
    int page;       /* PAGENO */
    int linesize;
    int pagesize;
    int print;
    int ntab;
    int tab[8];
    int t;          /* PUT-LIST's t: the next item's tab count */
};

struct pli_file pli_sysprint = { 0, 1, 1, 120, 60, 1, 6, { 1, 25, 49, 73, 97, 121 }, 1 };

static FILE *out_of(struct pli_file *f) { (void)f; return stdout; }

/* --- the stream items (8.8.2.7, 8.8.2.8) --- */

static void put_linemark(struct pli_file *f) {
    putc('\n', out_of(f));
    f->col = 0;
    f->line = f->line + 1;
}

static void put_pagemark(struct pli_file *f) {
    putc('\f', out_of(f));
    f->col = 0;
    f->line = 1;
    f->page = f->page + 1;
}

/* ENDPAGE's standard system action: a new page (P4 adds ON-units) */
static void raise_endpage(struct pli_file *f) {
    put_pagemark(f);
}

static void out_symbol(struct pli_file *f, int c) {
    if (f->col >= f->linesize) {
        if (f->print && f->line == f->pagesize) {
            put_linemark(f);
            raise_endpage(f);
        } else put_linemark(f);
    }
    putc(c, out_of(f));
    f->col = f->col + 1;
}

/* --- SKIP, LINE, PAGE (8.8.3.1, 8.8.2.10, 8.8.2.11) --- */

void pli_put_skip(struct pli_file *f, int w) {
    int k;
    if (w == 0) {
        putc('\r', out_of(f));
        f->col = 0;
        return;
    }
    if (w < 0) w = 1;
    if (!f->print) {
        for (k = 0; k < w; k++) put_linemark(f);
        return;
    }
    if (f->pagesize >= f->line + w || f->line > f->pagesize) {
        for (k = 0; k < w; k++) put_linemark(f);
        return;
    }
    for (k = f->line; k <= f->pagesize; k++) put_linemark(f);
    raise_endpage(f);
}

void pli_put_page(struct pli_file *f) {
    put_pagemark(f);
}

void pli_put_line(struct pli_file *f, int w) {
    int k;
    if (f->col == 0 && f->line == w) return;
    if (f->line < w && w <= f->pagesize) {
        pli_put_skip(f, w - f->line);
        return;
    }
    if ((f->pagesize > f->line && f->line >= w) || (w > f->pagesize && f->pagesize >= f->line)) {
        for (k = f->line; k <= f->pagesize; k++) put_linemark(f);
        raise_endpage(f);
        return;
    }
    pli_put_page(f);
}

/* --- PUT LIST (8.8.2.4) --- */

static void output_tab(struct pli_file *f) {
    int i;
    int tv;
    tv = -1;
    for (i = 0; i < f->ntab; i++)
        if (f->tab[i] > f->col + 1) { tv = f->tab[i]; break; }
    if (tv < 0) return;
    while (f->col < tv - 1) out_symbol(f, ' ');
}

static void tab(struct pli_file *f, int w) {
    int i;
    int n;
    if (w == 0) return;
    n = 0;
    for (i = 0; i < f->ntab; i++)
        if (f->col < f->tab[i] - 1 && f->tab[i] - 1 < f->linesize) n = n + 1;
    if (n >= w) {
        for (i = 0; i < w; i++) output_tab(f);
        return;
    }
    pli_put_skip(f, 1);
    if (f->ntab > 0 && f->tab[0] != 1) output_tab(f);
}

/* PUT-LIST Step 3, once for the statement: no tab before its first
 * item if the column is at a tab position already; every later item
 * tabs once (Step 8). */
void pli_put_list(struct pli_file *f) {
    int i;
    f->t = 1;
    if (!f->print) { f->t = f->col > 0; return; }
    for (i = 0; i < f->ntab; i++)
        if (f->col == f->tab[i] - 1) { f->t = 0; break; }
}

static void put_item(struct pli_file *f, const char *s, int n) {
    int i;
    if (f->print) tab(f, f->t);
    else if (f->t) out_symbol(f, ' ');
    f->t = 1;
    if (n > f->linesize - f->col && f->col != 0) pli_put_skip(f, 1);
    for (i = 0; i < n; i++) out_symbol(f, (unsigned char)s[i]);
}

void pli_put_char(struct pli_file *f, const char *s, int n) {
    if (n < 0) n = 0;
    if (f->print) { put_item(f, s, n); return; }
    {
        /* a non-print file: quoted, quotes doubled */
        char *b;
        int i;
        int k;
        b = malloc((size_t)n * 2 + 3);
        k = 0;
        b[k++] = '\'';
        for (i = 0; i < n; i++) { b[k++] = s[i]; if (s[i] == '\'') b[k++] = '\''; }
        b[k++] = '\'';
        put_item(f, b, k);
        free(b);
    }
}

void pli_put_bit1(struct pli_file *f, int v) {
    char b[4];
    b[0] = '\'';
    b[1] = v ? '1' : '0';
    b[2] = '\'';
    b[3] = 'B';
    put_item(f, b, 4);
}

/* CONVERT-TO-CHARACTER of FIXED DECIMAL(p,q), p >= q >= 0 (9.6.1.5):
 * the pictures '(2)B(p)-9', '-9V.(q)9' for p = q, 'B(n)-9V.(q)9'
 * with n = p-q otherwise.  The digits drift: leading zeros blank, the
 * sign just before the first digit. */
static int fix_chars(char *buf, long long v, int p, int q) {
    char d[40];
    int nd;
    int w;
    int neg;
    unsigned long long u;
    int i;
    int k;
    int ip;    /* drifting integer positions */
    neg = v < 0;
    u = neg ? (unsigned long long)(-(v + 1)) + 1 : (unsigned long long)v;
    nd = 0;
    do { d[nd++] = (char)('0' + u % 10); u = u / 10; } while (u);
    while (nd < q + 1) d[nd++] = '0';     /* the 9 before V, and the fraction */
    if (q == 0) { w = p + 3; ip = p + 1; }
    else if (p == q) { w = q + 3; ip = 2; }
    else { w = (p - q) + 1 + 1 + 1 + q; ip = p - q + 1; }
    for (i = 0; i < w; i++) buf[i] = ' ';
    k = w - 1;
    for (i = 0; i < q; i++) buf[k--] = d[i];
    if (q > 0) buf[k--] = '.';
    for (i = q; i < nd; i++) buf[k--] = d[i];
    if (neg && k >= 0) buf[k--] = '-';
    (void)ip;
    return w;
}

void pli_fix2char(char *buf, int v, int p, int q) {
    fix_chars(buf, v, p, q);
}

void pli_put_fixed(struct pli_file *f, int v, int p, int q) {
    char b[48];
    int n;
    n = fix_chars(b, v, p, q);
    put_item(f, b, n);
}

/* --- FIXED DECIMAL ---
 *
 * A FIXED DECIMAL(p,q) variable is packed decimal, as on S/370: p/2+1
 * bytes, two digits a byte, the last byte's low half the sign (C plus,
 * D minus; F and A-F read as their usual signs).  A value is passed as
 * its address and a descriptor, p | q << 8.
 *
 * The arithmetic is on digit arrays, so that a product of two fifteen-
 * digit values, or a quotient scaled to fifteen digits (G 9.4.2.5),
 * is exact before ARITHMETIC-RESULT (G 9.2.4) cuts it to the result's
 * precision: truncated toward zero to q fraction digits, and to p
 * digits in all (the high ones lost, as S/370's AP loses them; the
 * FIXEDOVERFLOW and SIZE conditions are P4's). */

#define DEC_MAX 80

typedef struct {
    int neg;
    int n;                      /* digits used */
    int q;                      /* fraction digits */
    unsigned char d[DEC_MAX];   /* d[0] the least significant */
} Dec;

static void raise_error(const char *what, int line);

static void dec_trim(Dec *x) {
    while (x->n > 0 && x->d[x->n - 1] == 0) x->n = x->n - 1;
    if (x->n == 0) x->neg = 0;
}

static void dec_unpack(Dec *x, const unsigned char *a, int desc) {
    int p;
    int nb;
    int i;
    int k;
    int s;
    p = desc & 255;
    nb = p / 2 + 1;
    x->q = (desc >> 8) & 255;
    s = a[nb - 1] & 15;
    x->neg = s == 0xD || s == 0xB;
    k = 0;
    for (i = nb - 1; i >= 0; i--) {
        if (i != nb - 1) x->d[k++] = (unsigned char)(a[i] & 15);
        x->d[k++] = (unsigned char)(a[i] >> 4);
    }
    x->n = k < p ? k : p;
    for (i = 0; i < x->n; i++) if (x->d[i] > 9) x->d[i] = 0;
    dec_trim(x);
}

/* x to scale q: drop or add fraction digits (truncation toward 0) */
static void dec_rescale(Dec *x, int q) {
    int i;
    int s;
    if (x->q > q) {
        s = x->q - q;
        for (i = 0; i + s < x->n; i++) x->d[i] = x->d[i + s];
        x->n = x->n > s ? x->n - s : 0;
    } else if (x->q < q) {
        s = q - x->q;
        if (x->n + s > DEC_MAX) s = DEC_MAX - x->n;
        for (i = x->n - 1; i >= 0; i--) x->d[i + s] = x->d[i];
        for (i = 0; i < s; i++) x->d[i] = 0;
        if (x->n > 0) x->n = x->n + s;
    }
    x->q = q;
    dec_trim(x);
}

static void dec_pack(unsigned char *r, int desc, Dec *x) {
    int p;
    int nb;
    int i;
    int k;
    unsigned char dig[DEC_MAX];
    p = desc & 255;
    nb = p / 2 + 1;
    dec_rescale(x, (desc >> 8) & 255);
    for (i = 0; i < 2 * nb; i++) dig[i] = (unsigned char)(i < x->n && i < p ? x->d[i] : 0);
    k = 0;
    for (i = nb - 1; i >= 0; i--) {
        if (i == nb - 1) {
            int nz;
            int j;
            nz = 0;
            for (j = 0; j < p && j < x->n; j++) if (x->d[j]) nz = 1;
            r[i] = (unsigned char)((dig[k++] << 4) | (x->neg && nz ? 0xD : 0xC));
        } else {
            r[i] = (unsigned char)(dig[k] | (dig[k + 1] << 4));
            k = k + 2;
        }
    }
}

static void dec_from_ll(Dec *x, long long v, int q) {
    unsigned long long u;
    x->neg = v < 0;
    u = x->neg ? (unsigned long long)(-(v + 1)) + 1 : (unsigned long long)v;
    x->n = 0;
    while (u) { x->d[x->n++] = (unsigned char)(u % 10); u = u / 10; }
    x->q = q;
}

/* the value truncated to an integer, as a long long (low digits kept) */
static long long dec_to_ll(const Dec *x, int q) {
    long long v;
    int i;
    Dec t;
    t = *x;
    dec_rescale(&t, q);
    v = 0;
    for (i = t.n - 1; i >= 0; i--) v = v * 10 + t.d[i];
    return t.neg ? -v : v;
}

static int mag_cmp(const Dec *a, const Dec *b) {
    int i;
    if (a->n != b->n) return a->n < b->n ? -1 : 1;
    for (i = a->n - 1; i >= 0; i--)
        if (a->d[i] != b->d[i]) return a->d[i] < b->d[i] ? -1 : 1;
    return 0;
}

/* a and b at one scale first */
static void dec_align(Dec *a, Dec *b) {
    int q;
    q = a->q > b->q ? a->q : b->q;
    dec_rescale(a, q);
    dec_rescale(b, q);
}

static void mag_add(Dec *r, const Dec *a, const Dec *b) {
    int i;
    int c;
    int n;
    n = a->n > b->n ? a->n : b->n;
    c = 0;
    for (i = 0; i < n || c; i++) {
        int s;
        if (i >= DEC_MAX) break;
        s = c + (i < a->n ? a->d[i] : 0) + (i < b->n ? b->d[i] : 0);
        r->d[i] = (unsigned char)(s % 10);
        c = s / 10;
    }
    r->n = i;
}

/* |a| >= |b| */
static void mag_sub(Dec *r, const Dec *a, const Dec *b) {
    int i;
    int c;
    c = 0;
    for (i = 0; i < a->n; i++) {
        int s;
        s = a->d[i] - c - (i < b->n ? b->d[i] : 0);
        c = s < 0;
        r->d[i] = (unsigned char)(s < 0 ? s + 10 : s);
    }
    r->n = a->n;
    dec_trim(r);
}

static void dec_addsub(Dec *r, Dec a, Dec b, int sub) {
    if (sub) b.neg = !b.neg && b.n > 0;
    dec_align(&a, &b);
    r->q = a.q;
    if (a.neg == b.neg) { mag_add(r, &a, &b); r->neg = a.neg; }
    else if (mag_cmp(&a, &b) >= 0) { mag_sub(r, &a, &b); r->neg = a.neg; }
    else { mag_sub(r, &b, &a); r->neg = b.neg; }
    dec_trim(r);
}

static void dec_mul(Dec *r, const Dec *a, const Dec *b) {
    int i;
    int j;
    int t[2 * DEC_MAX];
    int n;
    n = a->n + b->n;
    if (n > DEC_MAX) n = DEC_MAX;
    for (i = 0; i < n; i++) t[i] = 0;
    for (i = 0; i < a->n; i++)
        for (j = 0; j < b->n && i + j < n; j++) t[i + j] += a->d[i] * b->d[j];
    for (i = 0; i < n; i++) {
        if (i + 1 < n) t[i + 1] += t[i] / 10;
        r->d[i] = (unsigned char)(t[i] % 10);
    }
    r->n = n;
    r->q = a->q + b->q;
    r->neg = a->neg != b->neg;
    dec_trim(r);
}

/* the quotient's integer part, truncated, and the remainder:
 * magnitudes of integers (scales ignored) */
static void mag_divmod(Dec *quo, Dec *rem, const Dec *a, const Dec *b) {
    int i;
    Dec r;
    r.n = 0; r.neg = 0; r.q = 0;
    quo->n = a->n; quo->neg = 0; quo->q = 0;
    for (i = a->n - 1; i >= 0; i--) {
        int k;
        int dgt;
        /* r = r * 10 + a.d[i] */
        if (r.n > 0 || a->d[i]) {
            for (k = r.n; k > 0; k--) r.d[k] = r.d[k - 1];
            r.d[0] = a->d[i];
            r.n = r.n + 1;
            dec_trim(&r);
        }
        dgt = 0;
        while (mag_cmp(&r, b) >= 0) { Dec t; mag_sub(&t, &r, b); r = t; r.q = 0; dgt = dgt + 1; }
        quo->d[i] = (unsigned char)dgt;
    }
    dec_trim(quo);
    *rem = r;
}

/* a / b scaled to rq fraction digits, truncated (G 9.4.2.5) */
static void dec_div(Dec *r, Dec a, Dec b, int rq, int line) {
    int e;
    Dec rem;
    if (b.n == 0) raise_error("ZERODIVIDE", line);
    /* value = (A / 10^qa) / (B / 10^qb); r = trunc(A * 10^(rq+qb-qa) / B) */
    e = rq + b.q - a.q;
    a.q = 0;
    b.q = 0;
    if (e >= 0) { a.q = 0; dec_rescale(&a, e); a.q = 0; }
    else { dec_rescale(&b, -e); b.q = 0; }
    mag_divmod(r, &rem, &a, &b);
    r->neg = (a.neg != b.neg) && r->n > 0;
    r->q = rq;
}

/* v = u - w*floor(u/w) (G 9.5.4.49) */
static void dec_mod(Dec *r, Dec u, Dec w, int line) {
    Dec quo;
    Dec rem;
    Dec a;
    Dec b;
    if (w.n == 0) raise_error("ZERODIVIDE", line);
    dec_align(&u, &w);
    a = u; b = w;
    a.q = 0; b.q = 0;
    mag_divmod(&quo, &rem, &a, &b);
    rem.q = u.q;
    rem.neg = u.neg && rem.n > 0;
    /* rem has u's sign; floor wants w's */
    if (rem.n > 0 && rem.neg != w.neg) {
        Dec t;
        dec_addsub(&t, rem, w, 0);
        rem = t;
    }
    *r = rem;
}

#define DOP_ADD    0
#define DOP_SUB    1
#define DOP_MUL    2
#define DOP_DIV    3
#define DOP_MOD    4
#define DOP_MAX    5
#define DOP_MIN    6
#define DOP_NEG    7
#define DOP_ABS    8
#define DOP_CEIL   9
#define DOP_FLOOR 10
#define DOP_TRUNC 11
#define DOP_ROUND 12   /* bd: the digit count n */
#define DOP_MOVE  13

static int dec_cmp(Dec a, Dec b) {
    int m;
    dec_align(&a, &b);
    if (a.neg != b.neg) return a.neg ? -1 : 1;
    m = mag_cmp(&a, &b);
    return a.neg ? -m : m;
}

/* r(rd) = a(ad) op b(bd); the line is the statement's, for a message */
void pli_dec(int op, unsigned char *r, int rd, const unsigned char *a, int ad,
             const unsigned char *b, int bd, int line) {
    Dec x;
    Dec y;
    Dec z;
    dec_unpack(&x, a, ad);
    if (op <= DOP_MIN) dec_unpack(&y, b, bd);
    switch (op) {
    case DOP_ADD: dec_addsub(&z, x, y, 0); break;
    case DOP_SUB: dec_addsub(&z, x, y, 1); break;
    case DOP_MUL: dec_mul(&z, &x, &y); break;
    case DOP_DIV: dec_div(&z, x, y, (rd >> 8) & 255, line); break;
    case DOP_MOD: dec_mod(&z, x, y, line); break;
    case DOP_MAX: z = dec_cmp(x, y) >= 0 ? x : y; break;
    case DOP_MIN: z = dec_cmp(x, y) <= 0 ? x : y; break;
    case DOP_NEG: z = x; z.neg = !x.neg && x.n > 0; break;
    case DOP_ABS: z = x; z.neg = 0; break;
    case DOP_CEIL:
    case DOP_FLOOR:
    case DOP_TRUNC: {
        Dec t;
        int frac;
        t = x;
        dec_rescale(&t, 0);
        z = t;
        /* was anything cut off? */
        t.q = 0;
        dec_rescale(&t, x.q);
        frac = dec_cmp(t, x) != 0;
        if (frac && ((op == DOP_CEIL && !x.neg) || (op == DOP_FLOOR && x.neg))) {
            Dec one;
            dec_from_ll(&one, x.neg ? -1 : 1, 0);
            dec_addsub(&z, z, one, 0);
        }
        break;
    }
    case DOP_ROUND: {
        /* half away from zero at n fraction digits (G 9.5.4.61) */
        Dec h;
        int n;
        n = bd;
        z = x;
        if (z.q > n) {
            dec_from_ll(&h, 5, n + 1);
            h.neg = x.neg;
            dec_addsub(&z, x, h, 0);
            dec_rescale(&z, n);
        }
        break;
    }
    default:
        z = x;
        break;
    }
    dec_pack(r, rd, &z);
}

int pli_dec_cmp(const unsigned char *a, int ad, const unsigned char *b, int bd) {
    Dec x;
    Dec y;
    dec_unpack(&x, a, ad);
    dec_unpack(&y, b, bd);
    return dec_cmp(x, y);
}

/* CONVERT to FIXED BINARY: the fraction truncated (G 9.6.1.2) */
int pli_dec2int(const unsigned char *a, int ad) {
    Dec x;
    dec_unpack(&x, a, ad);
    return (int)dec_to_ll(&x, 0);
}

void pli_int2dec(unsigned char *r, int rd, int v) {
    Dec x;
    dec_from_ll(&x, v, 0);
    dec_pack(r, rd, &x);
}

int pli_dec2char(char *buf, const unsigned char *a, int ad) {
    Dec x;
    int q;
    q = (ad >> 8) & 255;
    dec_unpack(&x, a, ad);
    return fix_chars(buf, dec_to_ll(&x, q), ad & 255, q);
}

void pli_put_dec(struct pli_file *f, const unsigned char *a, int ad) {
    char b[48];
    int n;
    n = pli_dec2char(b, a, ad);
    put_item(f, b, n);
}

/* --- character strings --- */

/* dst(1:dlen) = src(1:slen), blank-padded or cut (G 7.x ASSIGN) */
void pli_cmove(char *dst, int dlen, const char *src, int slen) {
    if (slen > dlen) slen = dlen;
    if (slen > 0) memmove(dst, src, (size_t)slen);
    if (dlen > slen) memset(dst + slen, ' ', (size_t)(dlen - slen));
}

/* a VARYING target: its halfword length, then the characters */
void pli_vmove(char *dst, int max, const char *src, int slen) {
    unsigned short n;
    if (slen > max) slen = max;
    if (slen < 0) slen = 0;
    if (slen > 0) memmove(dst + 2, src, (size_t)slen);
    n = (unsigned short)slen;
    memcpy(dst, &n, 2);
}

int pli_cat(char *buf, const char *a, int al, const char *b, int bl) {
    if (al > 0) memmove(buf, a, (size_t)al);
    if (bl > 0) memmove(buf + al, b, (size_t)bl);
    return al + bl;
}

/* the shorter padded with blanks (G 9.4.2.6.1); the collating sequence
 * is the target's character codes */
int pli_ccmp(const char *a, int al, const char *b, int bl) {
    int n;
    int i;
    n = al > bl ? al : bl;
    for (i = 0; i < n; i++) {
        unsigned char x;
        unsigned char y;
        x = i < al ? (unsigned char)a[i] : ' ';
        y = i < bl ? (unsigned char)b[i] : ' ';
        if (x != y) return x < y ? -1 : 1;
    }
    return 0;
}

int pli_index(const char *s, int sl, const char *t, int tl) {
    int i;
    if (tl <= 0 || sl <= 0 || tl > sl) return 0;
    for (i = 0; i + tl <= sl; i++)
        if (memcmp(s + i, t, (size_t)tl) == 0) return i + 1;
    return 0;
}

/* --- the program --- */

void pli_start(void) {
}

/* FINISH, then the end of the program: SYSPRINT's last line ended */
void pli_finish(void) {
    if (pli_sysprint.col > 0) put_linemark(&pli_sysprint);
    fflush(stdout);
}

void pli_stop(void) {
    pli_finish();
    exit(0);
}

/* ERROR's standard system action (G 6.5.4): a comment, FINISH, the end */
static void raise_error(const char *what, int line) {
    fflush(stdout);
    fprintf(stderr, "pli: ERROR condition raised: %s (line %d)\n", what, line);
    pli_finish();
    exit(1);
}

void pli_select_error(int line) { raise_error("no WHEN of the SELECT applies and it has no OTHERWISE", line); }
void pli_no_return(int line) { raise_error("the END of a function procedure was reached", line); }
