#include "s32_formats_min.h"

/* Grow-on-demand section buffers (s32vec.h).  Declared explicitly:
 * this file is built without headers and would otherwise inherit the
 * implicit int return, which cannot hold a pointer. */
char *malloc(int size);
char *realloc(char *ptr, int size);
void exit(int status);

#include "s32vec.h"

#define MAX_LINE 65536
#define MAX_TOK 8       /* a line's tokens to begin with; the array grows */
#define MAX_LBL 32768
#define MAX_TEXT 1048576
#define MAX_RODATA 1048576
#define MAX_DATA 1048576
#define MAX_INIT_ARRAY 262144
#define MAX_BSS 251658240   /* BSS is only counted here; the 256MB address space less 16MB is the bound (stage08 cc with SQLite-sized tables asks for >16MB) */
#define LBL_POOL_SZ 524288
#define MAX_DIFF 16384

#define SEC_TEXT 0
#define SEC_RODATA 1
#define SEC_DATA 2
#define SEC_INIT_ARRAY 3
#define SEC_BSS  4

static char *g_lbl_name_pool;  static int g_lbl_pool_cap;
static int  *g_lbl_name_off;
static int   g_lbl_name_ptr;
static int  *g_lbl_sec;
static int  *g_lbl_val;
static char *g_lbl_defd;
static char *g_lbl_glob;
static char *g_lbl_refd;
static char *g_lbl_abs;
static int *g_lbl_comm_sz;   /* .comm, and not defined here: for the linker */
static int *g_lbl_comm_al;
/* Indexed by LABEL index, so it grows with the label tables below.  It
 * was a fixed 32,768 back when MAX_LBL capped labels at that same
 * number; once labels became unbounded, that pairing silently turned
 * into a buffer overflow waiting for a big enough input. */
static int  *g_lbl_to_sym;
static int   g_lbl_cap;

static void grow_lbl(int need) {
    int c;
    if (need <= g_lbl_cap) return;
    c = g_lbl_cap; g_lbl_name_off = (int *)sv_grow((char *)g_lbl_name_off, &c, need, 4, "labels");
    c = g_lbl_cap; g_lbl_sec      = (int *)sv_grow((char *)g_lbl_sec,      &c, need, 4, "labels");
    c = g_lbl_cap; g_lbl_val      = (int *)sv_grow((char *)g_lbl_val,      &c, need, 4, "labels");
    c = g_lbl_cap; g_lbl_defd     = sv_grow(g_lbl_defd, &c, need, 1, "labels");
    c = g_lbl_cap; g_lbl_glob     = sv_grow(g_lbl_glob, &c, need, 1, "labels");
    c = g_lbl_cap; g_lbl_refd     = sv_grow(g_lbl_refd, &c, need, 1, "labels");
    c = g_lbl_cap; g_lbl_abs      = sv_grow(g_lbl_abs,  &c, need, 1, "labels");
    c = g_lbl_cap; g_lbl_comm_sz  = (int *)sv_grow((char *)g_lbl_comm_sz, &c, need, 4, "labels");
    c = g_lbl_cap; g_lbl_comm_al  = (int *)sv_grow((char *)g_lbl_comm_al, &c, need, 4, "labels");
    c = g_lbl_cap; g_lbl_to_sym   = (int *)sv_grow((char *)g_lbl_to_sym, &c, need, 4, "labels");
    g_lbl_cap = c;
}
static int g_nlbl;

/* Relocations, grown as the label tables are (the note on mark_refd
 * has their history).  The compiler's own source crossed the old fixed
 * 65,536 on 2026-10-28. */
static int  *g_rel_sec;
static int  *g_rel_off;
static int  *g_rel_typ;
static int  *g_rel_sym;
static int  *g_rel_add;
static int   g_rel_cap;
static int   g_nrel;

static void grow_rel(int need) {
    int c;
    if (need <= g_rel_cap) return;
    c = g_rel_cap; g_rel_sec = (int *)sv_grow((char *)g_rel_sec, &c, need, 4, "relocations");
    c = g_rel_cap; g_rel_off = (int *)sv_grow((char *)g_rel_off, &c, need, 4, "relocations");
    c = g_rel_cap; g_rel_typ = (int *)sv_grow((char *)g_rel_typ, &c, need, 4, "relocations");
    c = g_rel_cap; g_rel_sym = (int *)sv_grow((char *)g_rel_sym, &c, need, 4, "relocations");
    c = g_rel_cap; g_rel_add = (int *)sv_grow((char *)g_rel_add, &c, need, 4, "relocations");
    g_rel_cap = c;
}

static int g_diff_sec[16384];
static int g_diff_off[16384];
static int g_diff_plus[16384];
static int g_diff_minus[16384];
static int g_diff_add[16384];
static int g_diff_wide[16384];
static int g_ndiff;

/* Section images, grown on demand instead of 1 MB of BSS apiece.
 * cc.s32x's .text was already at 52% of the old fixed ceiling, and the
 * three arrays cost 3 MB of BSS that crt0 memset before every run. */
static char *g_text;     static int g_text_cap;
static char *g_rodata;   static int g_rodata_cap;
static char *g_data;     static int g_data_cap;
static char g_init_array[262144];
static int g_tsz;
static int g_rsz;
static int g_dsz;
static int g_isz;
static int g_bsz;
static int g_sec;

static int g_nsym;
static int *g_sym_lbl;
static int *g_sym_name;
static int *g_sym_val;
static int *g_sym_sec;
static int *g_sym_size;
static char *g_sym_bind;
static int g_sym_cap;

static void grow_sym(int need) {
    int c;
    if (need <= g_sym_cap) return;
    c = g_sym_cap; g_sym_lbl  = (int *)sv_grow((char *)g_sym_lbl,  &c, need, 4, "symbols");
    c = g_sym_cap; g_sym_name = (int *)sv_grow((char *)g_sym_name, &c, need, 4, "symbols");
    c = g_sym_cap; g_sym_val  = (int *)sv_grow((char *)g_sym_val,  &c, need, 4, "symbols");
    c = g_sym_cap; g_sym_sec  = (int *)sv_grow((char *)g_sym_sec,  &c, need, 4, "symbols");
    c = g_sym_cap; g_sym_size = (int *)sv_grow((char *)g_sym_size, &c, need, 4, "symbols");
    c = g_sym_cap; g_sym_bind = sv_grow(g_sym_bind, &c, need, 1, "symbols");
    g_sym_cap = c;
}

static char *g_str;
static int g_str_cap;
/* The input line, grown to fit (read_line).  It was a fixed 1KB buffer,
 * and fgets cut a longer line in two without a word: clang writes a
 * 100,000-byte table as one .ascii line, and a long .byte list cut
 * inside a number assembles as two numbers -- wrong data, no error. */
static char *g_line;
static int g_line_cap;
static int g_ssz;
static FILE *g_in;
static FILE *g_out;

static char g_lin_plus[128];
static char g_lin_minus[128];
static int g_lin_has_plus;
static int g_lin_has_minus;

/* Highest .text offset that a .align/.balign stronger than 4 bytes
 * promised to keep aligned; branch relaxation must not insert below it. */
static int g_text_strict_align_max;
static int g_text_has_strict_align;

/* The strongest alignment asked for in each section (.align, .balign,
 * .comm's): the section header's, so the linker places the section where
 * that padding still lands on the boundary.  0 means the default 4. */
static int g_sec_align[5];

void note_sec_align(int sec, int a) {
    if (a > g_sec_align[sec]) g_sec_align[sec] = a;
}

int sec_align(int sec) {
    if (g_sec_align[sec] > 4) return g_sec_align[sec];
    return 4;
}

int find_lbl(char *name);

char *trim(char *s) {
    int n;
    while (*s == ' ' || *s == '\t' || *s == '\r' || *s == '\n') s = s + 1;
    n = strlen(s);
    while (n > 0 && (s[n - 1] == ' ' || s[n - 1] == '\t' || s[n - 1] == '\r' || s[n - 1] == '\n')) {
        s[n - 1] = 0;
        n = n - 1;
    }
    return s;
}

/* A comment starts at a # outside a string: `.asciz "a#b"` was cut to
   "a" without a word. */
void strip_comment(char *s) {
    int q;
    q = 0;
    while (*s) {
        if (q && *s == '\\' && s[1] != 0) s = s + 1;
        else if (*s == '"') q = !q;
        else if (*s == '#' && !q) { *s = 0; return; }
        s = s + 1;
    }
}

/* The colon that ends a label: one before any string, so the colon in
   `.ascii "x:y"` is not taken for one. */
char *label_colon(char *s) {
    while (*s && *s != '"') {
        if (*s == ':') return s;
        s = s + 1;
    }
    return 0;
}

/* A line's tokens, as many as it has.  This was an array of eight and
 * a loop that stopped at eight: `.word` with more than seven values
 * assembled the first seven and said nothing about the rest (stage08 cc
 * writes one value a line, so nothing it produced ever lost any; the
 * literal case in regression/run-as-differential.sh found it). */
static char **g_tok;
static int g_tok_cap;

int split(char *s) {
    int n;
    n = 0;
    while (*s) {
        while (*s == ' ' || *s == '\t' || *s == ',') s = s + 1;
        if (*s == 0) break;
        if (n >= g_tok_cap) {
            if (g_tok_cap == 0) {
                g_tok_cap = MAX_TOK;
                g_tok = (char **)malloc(g_tok_cap * 8);        /* 8: a pointer's size where this is built natively */
            } else {
                g_tok_cap = g_tok_cap * 2;
                g_tok = (char **)realloc((char *)g_tok, g_tok_cap * 8);
            }
            if (!g_tok) {
                fputs("s32-as: out of memory for a line's tokens\n", stderr);
                exit(1);
            }
        }
        g_tok[n] = s;
        n = n + 1;
        while (*s && *s != ' ' && *s != '\t' && *s != ',') s = s + 1;
        if (*s == 0) break;
        *s = 0;
        s = s + 1;
    }
    return n;
}

int parse_reg(char *s) {
    char *e;
    int v;
    if (strcmp(s, "zero") == 0) return 0;
    if (strcmp(s, "sp") == 0) return 29;
    if (strcmp(s, "fp") == 0) return 30;
    if (strcmp(s, "ra") == 0 || strcmp(s, "lr") == 0) return 31;
    if (s[0] != 'r' && s[0] != 'R') return -1;
    /* digits only: strtol took r alone, r+3 and r-0 as registers */
    if (s[1] < '0' || s[1] > '9') return -1;
    v = strtol(s + 1, &e, 10);
    if (*e != 0 || v < 0 || v > 31) return -1;
    return v;
}

/* A literal as the assembler means it: a 32-bit word, written as a
 * signed or an unsigned number -- 4294967295 and -1 are the same word,
 * and so are 0x80000000 and -2147483648.  strtol is not that: it reads
 * a long and clamps at its ends, so 4294967295 is LONG_MAX.  (This
 * called strtol while the library's strtol let a value wrap; when the
 * library's became the standard's -- selfhost ISSUES-75 -- every word
 * above 2^31 assembled as 0x7FFFFFFF.)  A decimal, 0x hexadecimal or
 * 0 octal number with an optional sign; the value is taken modulo
 * 2^32, as the host assembler's (int32_t)strtol on a 64-bit long is. */
/* Set when a number did not fit 32 bits; the data directives refuse it. */
int g_num_wide;

int as_word(char *s, char **end) {
    char *p;
    int neg;
    int base;
    int d;
    int any;
    unsigned int v;
    unsigned int nv;

    p = s;
    neg = 0;
    while (*p == ' ' || *p == '\t') p = p + 1;
    if (*p == '-') { neg = 1; p = p + 1; }
    else if (*p == '+') p = p + 1;
    base = 10;
    if (p[0] == '0' && (p[1] == 'x' || p[1] == 'X')) {
        d = p[2];
        if ((d >= '0' && d <= '9') || (d >= 'a' && d <= 'f') || (d >= 'A' && d <= 'F')) {
            base = 16;
            p = p + 2;
        }
    } else if (p[0] == '0') {
        base = 8;
    }
    v = 0;
    any = 0;
    while (1) {
        if (*p >= '0' && *p <= '9') d = *p - '0';
        else if (*p >= 'a' && *p <= 'f') d = *p - 'a' + 10;
        else if (*p >= 'A' && *p <= 'F') d = *p - 'A' + 10;
        else break;
        if (d >= base) break;
        nv = v * base + d;
        if ((nv - d) / base != v) g_num_wide = 1;
        v = nv;
        any = 1;
        p = p + 1;
    }
    if (end) {
        if (any) *end = p;
        else *end = s;
    }
    if (neg) return (int)(0 - v);
    return (int)v;
}

int parse_num(char *s, int *ok) {
    char *e;
    int v;
    v = as_word(s, &e);
    if (*s == 0 || *e != 0) { *ok = 0; return 0; }
    *ok = 1;
    return v;
}

/* A data value of `bytes` bytes: -2^(8n-1) to 2^(8n)-1, as signed or
   unsigned.  It used to be cut to its low bytes without a word. */
int data_fits(int v, int bytes) {
    if (g_num_wide) return 0;
    if (bytes == 1) return v >= -128 && v <= 255;
    if (bytes == 2) return v >= -32768 && v <= 65535;
    return 1;
}

int data_range_error(char *dir) {
    fputs("s32-as: a value does not fit ", stderr);
    fputs(dir, stderr);
    fputc('\n', stderr);
    return -1;
}

/* A plain number for .quad, all 64 bits of it: sign, then hex, octal or
   decimal.  The low word is kept as two 16-bit halves so that no product
   overflows.  Returns 1 and the two words, or 0 if s is not a number
   (an expression is then the 32-bit path's) or does not fit. */
int quad_num(char *s, int *lo, int *hi, int *wide) {
    char *p;
    int neg;
    int base;
    int d;
    int a;
    int b;
    int t1;
    int t2;
    unsigned int h;
    unsigned int nh;

    p = s;
    neg = 0;
    *wide = 0;
    if (*p == '-') { neg = 1; p = p + 1; }
    else if (*p == '+') p = p + 1;
    base = 10;
    if (p[0] == '0' && (p[1] == 'x' || p[1] == 'X')) { base = 16; p = p + 2; }
    else if (p[0] == '0') base = 8;
    if (*p == 0) return 0;
    a = 0;
    b = 0;
    h = 0;
    while (*p) {
        if (*p >= '0' && *p <= '9') d = *p - '0';
        else if (*p >= 'a' && *p <= 'f') d = *p - 'a' + 10;
        else if (*p >= 'A' && *p <= 'F') d = *p - 'A' + 10;
        else return 0;
        if (d >= base) return 0;
        t1 = b * base + d;
        t2 = a * base + (t1 >> 16);
        b = t1 & 0xFFFF;
        a = t2 & 0xFFFF;
        nh = h * base + (t2 >> 16);
        if ((nh - (t2 >> 16)) / base != h) *wide = 1;
        h = nh;
        p = p + 1;
    }
    if (neg) {
        /* two's complement of (h, a, b) */
        b = (0 - b) & 0xFFFF;
        a = (0xFFFF - a + (b == 0 ? 1 : 0)) & 0xFFFF;
        if (b == 0 && a == 0) h = 0 - h;
        else h = 0 - h - 1;
    }
    *lo = (a << 16) | b;
    *hi = (int)h;
    return 1;
}

/* One escape in a string, *pc at the character after the backslash, as
   slow32asm takes them: \a \b \f \n \r \t \v \\ \", one to three
   octal digits, \x and one or two hex digits; any other character is
   itself.  Returns the byte, or -1 for \x with no digit. */
int hexval(int c) {
    if (c >= '0' && c <= '9') return c - '0';
    if (c >= 'a' && c <= 'f') return c - 'a' + 10;
    if (c >= 'A' && c <= 'F') return c - 'A' + 10;
    return -1;
}

int str_escape(char **pc) {
    char *c;
    int v;
    int k;
    c = *pc;
    if (*c >= '0' && *c <= '7') {
        v = 0;
        k = 0;
        while (k < 3 && *c >= '0' && *c <= '7') { v = v * 8 + (*c - '0'); c = c + 1; k = k + 1; }
        *pc = c;
        return v & 255;
    }
    if (*c == 'x') {
        c = c + 1;
        if (hexval(*c) < 0) return -1;
        v = hexval(*c);
        c = c + 1;
        if (hexval(*c) >= 0) { v = v * 16 + hexval(*c); c = c + 1; }
        *pc = c;
        return v;
    }
    *pc = c + 1;
    if (*c == 'a') return 7;
    if (*c == 'b') return 8;
    if (*c == 'f') return 12;
    if (*c == 'n') return 10;
    if (*c == 'r') return 13;
    if (*c == 't') return 9;
    if (*c == 'v') return 11;
    return *c & 255;
}

static void ex_skip(char *s, int *p) {
    while (s[*p] == ' ' || s[*p] == '\t') *p = *p + 1;
}

static int ex_is_id0(int c) {
    if (c >= 'A' && c <= 'Z') return 1;
    if (c >= 'a' && c <= 'z') return 1;
    if (c == '_' || c == '.' || c == '$') return 1;
    return 0;
}

static int ex_is_idn(int c) {
    if (ex_is_id0(c)) return 1;
    if (c >= '0' && c <= '9') return 1;
    return 0;
}

static int ex_expr_abs(char *s, int *p, int *ok);

static int ex_factor_abs(char *s, int *p, int *ok) {
    int sign;
    int v;
    int q;
    int li;
    int i;
    char name[128];
    char *e;

    ex_skip(s, p);
    sign = 1;
    while (s[*p] == '+' || s[*p] == '-') {
        if (s[*p] == '-') sign = 0 - sign;
        *p = *p + 1;
        ex_skip(s, p);
    }

    if (s[*p] == '(') {
        *p = *p + 1;
        v = ex_expr_abs(s, p, ok);
        if (!*ok) return 0;
        ex_skip(s, p);
        if (s[*p] != ')') { *ok = 0; return 0; }
        *p = *p + 1;
        return sign * v;
    }

    if ((s[*p] >= '0' && s[*p] <= '9')) {
        v = as_word(s + *p, &e);
        if (e == s + *p) { *ok = 0; return 0; }
        *p = *p + (e - (s + *p));
        return sign * v;
    }

    if (ex_is_id0(s[*p])) {
        i = 0;
        while (ex_is_idn(s[*p])) {
            if (i + 1 >= 128) { *ok = 0; return 0; }
            name[i] = s[*p];
            i = i + 1;
            *p = *p + 1;
        }
        name[i] = 0;
        li = find_lbl(name);
        if (li < 0 || !g_lbl_defd[li] || !g_lbl_abs[li]) { *ok = 0; return 0; }
        return sign * g_lbl_val[li];
    }

    *ok = 0;
    return 0;
}

static int ex_term_abs(char *s, int *p, int *ok) {
    int v;
    int r;
    char op;

    v = ex_factor_abs(s, p, ok);
    if (!*ok) return 0;

    while (1) {
        ex_skip(s, p);
        op = s[*p];
        if (op != '*' && op != '/') break;
        *p = *p + 1;
        r = ex_factor_abs(s, p, ok);
        if (!*ok) return 0;
        if (op == '*') v = v * r;
        else {
            if (r == 0) { *ok = 0; return 0; }
            v = v / r;
        }
    }
    return v;
}

static int ex_expr_abs(char *s, int *p, int *ok) {
    int v;
    int r;
    char op;

    v = ex_term_abs(s, p, ok);
    if (!*ok) return 0;

    while (1) {
        ex_skip(s, p);
        op = s[*p];
        if (op != '+' && op != '-') break;
        *p = *p + 1;
        r = ex_term_abs(s, p, ok);
        if (!*ok) return 0;
        if (op == '+') v = v + r;
        else v = v - r;
    }
    return v;
}

int parse_num_or_abs(char *s, int *ok) {
    int p;
    int v;
    p = 0;
    *ok = 1;
    g_num_wide = 0;
    v = ex_expr_abs(s, &p, ok);
    if (!*ok) return 0;
    ex_skip(s, &p);
    if (s[p] != 0) { *ok = 0; return 0; }
    return v;
}

int parse_linear_expr(char *s, int *add, int *ok) {
    int i;
    int j;
    int beg;
    int end;
    int depth;
    int sgn;
    int v;
    int li;
    int a;
    char part[128];

    g_lin_has_plus = 0;
    g_lin_has_minus = 0;
    g_lin_plus[0] = 0;
    g_lin_minus[0] = 0;
    a = 0;
    i = 0;
    sgn = 1;

    while (s[i] == ' ' || s[i] == '\t') i = i + 1;
    while (s[i] == '+' || s[i] == '-') {
        if (s[i] == '-') sgn = 0 - sgn;
        i = i + 1;
        while (s[i] == ' ' || s[i] == '\t') i = i + 1;
    }

    while (s[i]) {
        beg = i;
        depth = 0;
        while (s[i]) {
            if (s[i] == '(') depth = depth + 1;
            else if (s[i] == ')') { if (depth > 0) depth = depth - 1; }
            else if (depth == 0 && (s[i] == '+' || s[i] == '-')) break;
            i = i + 1;
        }
        end = i;
        while (beg < end && (s[beg] == ' ' || s[beg] == '\t')) beg = beg + 1;
        while (end > beg && (s[end - 1] == ' ' || s[end - 1] == '\t')) end = end - 1;
        if (end <= beg || end - beg >= 127) { *ok = 0; return 0; }
        memcpy(part, s + beg, end - beg);
        part[end - beg] = 0;

        v = parse_num_or_abs(part, &li);
        if (li) {
            a = a + sgn * v;
        } else {
            if (!ex_is_id0(part[0])) { *ok = 0; return 0; }
            j = 1;
            while (part[j] && ex_is_idn(part[j])) j = j + 1;
            if (part[j] != 0) { *ok = 0; return 0; }
            if (sgn > 0) {
                if (g_lin_has_plus) { *ok = 0; return 0; }
                memcpy(g_lin_plus, part, j + 1);
                g_lin_has_plus = 1;
            } else {
                if (g_lin_has_minus) { *ok = 0; return 0; }
                memcpy(g_lin_minus, part, j + 1);
                g_lin_has_minus = 1;
            }
        }

        while (s[i] == ' ' || s[i] == '\t') i = i + 1;
        if (!s[i]) break;
        if (s[i] == '+') sgn = 1;
        else if (s[i] == '-') sgn = -1;
        else { *ok = 0; return 0; }
        i = i + 1;
        while (s[i] == ' ' || s[i] == '\t') i = i + 1;
    }

    *add = a;
    *ok = 1;
    return 0;
}

int parse_sym_add(char *s, char *sym, int sym_sz, int *add, int *ok) {
    int n;
    if (parse_linear_expr(s, add, ok) != 0) return 0;
    if (!*ok || !g_lin_has_plus || g_lin_has_minus) { *ok = 0; return 0; }
    n = strlen(g_lin_plus) + 1;
    if (n > sym_sz) { *ok = 0; return 0; }
    memcpy(sym, g_lin_plus, n);
    return 0;
}

int parse_reloc_expr(char *s, char *prefix, char *out, int out_sz) {
    int i;
    int pfx_len;
    i = 0;
    pfx_len = strlen(prefix);
    if (strncmp(s, prefix, pfx_len) != 0) return 0;
    s = s + pfx_len;
    while (*s && *s != ')') {
        if (i + 1 >= out_sz) return 0;
        out[i] = *s;
        i = i + 1;
        s = s + 1;
    }
    if (*s != ')' || s[1] != 0) return 0;
    out[i] = 0;
    return i > 0;
}

/* --- Label lookup ---------------------------------------------------
 *
 * find_lbl used to be a linear scan, which is quadratic in the label
 * count: s12cc.c's own assembly carries 15,681 labels, so assembling it
 * spent ~123 MILLION strcmp calls just deciding whether each label was
 * new.  That was most of the 10 s (emulated) / 1.9 s (native) it took
 * to assemble one file, and it is a capacity limit in TIME rather than
 * size.  The host assembler has always hashed; this brings the
 * self-hosted one in line.
 *
 * Open addressing, linear probing, buckets holding INDEX+1 so that 0
 * means empty.  Buckets store indices rather than pointers on purpose:
 * the name pool is grow-on-demand and moves under realloc, so every
 * comparison re-reads `g_lbl_name_pool + g_lbl_name_off[idx]` and
 * nothing caches a name pointer.  Label indices keep their append
 * order, so the emitted object is unchanged -- byte-identical output is
 * the acceptance test.
 *
 * Insertion happens in get_lbl AFTER all the growth for this label, in
 * its own function, per the mark_refd discipline: never touch a
 * growable global across a call that can move it. */
static int *g_lbl_ht;      /* bucket -> label index + 1; 0 = empty */
static int  g_lbl_ht_cap;  /* power of two; 0 = not yet allocated */

static int lbl_hash(char *s) {
    int h;
    h = 0;
    while (*s) {
        h = h * 31 + *s;   /* wraps; that is fine for a hash */
        s = s + 1;
    }
    if (h < 0) h = 0 - h;
    if (h < 0) h = 0;      /* the one value that stays negative */
    return h;
}

static void ht_put(int idx) {
    int b;
    b = lbl_hash(g_lbl_name_pool + g_lbl_name_off[idx]) & (g_lbl_ht_cap - 1);
    while (g_lbl_ht[b] != 0) {
        b = b + 1;
        if (b == g_lbl_ht_cap) b = 0;
    }
    g_lbl_ht[b] = idx + 1;
}

/* Reallocate to newcap (a power of two), clear, and reinsert every
 * existing label. */
static void ht_rebuild(int newcap) {
    int i;
    if (g_lbl_ht == 0) g_lbl_ht = (int *)malloc(newcap * 4);
    else g_lbl_ht = (int *)realloc((char *)g_lbl_ht, newcap * 4);
    if (g_lbl_ht == 0) {
        fputs("s32-as: out of memory (label hash)\n", stderr);
        exit(1);
    }
    g_lbl_ht_cap = newcap;
    i = 0;
    while (i < newcap) { g_lbl_ht[i] = 0; i = i + 1; }
    i = 0;
    while (i < g_nlbl) { ht_put(i); i = i + 1; }
}

int find_lbl(char *name) {
    int b;
    int idx;
    if (g_lbl_ht_cap == 0) return -1;
    b = lbl_hash(name) & (g_lbl_ht_cap - 1);
    while (g_lbl_ht[b] != 0) {
        idx = g_lbl_ht[b] - 1;
        if (strcmp(g_lbl_name_pool + g_lbl_name_off[idx], name) == 0) return idx;
        b = b + 1;
        if (b == g_lbl_ht_cap) b = 0;
    }
    return -1;
}

int get_lbl(char *name) {
    int i;
    int n;
    i = find_lbl(name);
    if (i >= 0) return i;
    grow_lbl(g_nlbl + 1);
    n = strlen(name) + 1;
    g_lbl_name_pool = sv_grow(g_lbl_name_pool, &g_lbl_pool_cap,
                              g_lbl_name_ptr + n, 1, "label names");
    g_lbl_name_off[g_nlbl] = g_lbl_name_ptr;
    memcpy(g_lbl_name_pool + g_lbl_name_ptr, name, n);
    g_lbl_name_ptr = g_lbl_name_ptr + n;
    g_lbl_sec[g_nlbl] = 0;
    g_lbl_val[g_nlbl] = 0;
    g_lbl_defd[g_nlbl] = 0;
    g_lbl_glob[g_nlbl] = 0;
    g_lbl_refd[g_nlbl] = 0;
    g_lbl_abs[g_nlbl] = 0;
    i = g_nlbl;
    g_nlbl = g_nlbl + 1;
    /* Keep the load factor under 1/2.  A rebuild reinserts everything,
     * including the label just appended. */
    if (g_nlbl * 2 > g_lbl_ht_cap) {
        if (g_lbl_ht_cap == 0) ht_rebuild(1024);
        else ht_rebuild(g_lbl_ht_cap * 2);
    } else {
        ht_put(i);
    }
    return i;
}

int cur_off() {
    if (g_sec == SEC_TEXT) return g_tsz;
    if (g_sec == SEC_RODATA) return g_rsz;
    if (g_sec == SEC_DATA) return g_dsz;
    if (g_sec == SEC_INIT_ARRAY) return g_isz;
    return g_bsz;
}

int emit8(int b) {
    if (g_sec == SEC_TEXT) {
        g_text = sv_grow(g_text, &g_text_cap, g_tsz + 1, 1, "text");
        g_text[g_tsz] = b;
        g_tsz = g_tsz + 1;
    } else if (g_sec == SEC_RODATA) {
        g_rodata = sv_grow(g_rodata, &g_rodata_cap, g_rsz + 1, 1, "rodata");
        g_rodata[g_rsz] = b;
        g_rsz = g_rsz + 1;
    } else if (g_sec == SEC_DATA) {
        g_data = sv_grow(g_data, &g_data_cap, g_dsz + 1, 1, "data");
        g_data[g_dsz] = b;
        g_dsz = g_dsz + 1;
    } else if (g_sec == SEC_INIT_ARRAY) {
        if (g_isz >= MAX_INIT_ARRAY) return -1;
        g_init_array[g_isz] = b;
        g_isz = g_isz + 1;
    } else {
        if (g_bsz >= MAX_BSS) return -1;
        g_bsz = g_bsz + 1;
    }
    return 0;
}

int emit32(int w) {
    if (emit8(w & 255) != 0) return -1;
    if (emit8((w >> 8) & 255) != 0) return -1;
    if (emit8((w >> 16) & 255) != 0) return -1;
    if (emit8((w >> 24) & 255) != 0) return -1;
    return 0;
}

int emit_byte_list(char *p) {
    char *e;
    int v;
    while (1) {
        while (*p == ' ' || *p == '\t' || *p == ',') p = p + 1;
        if (*p == 0) return 0;
        g_num_wide = 0;
        v = as_word(p, &e);
        if (e == p || (*e != 0 && *e != ',' && *e != ' ' && *e != '\t')) return -1;
        if (!data_fits(v, 1)) return data_range_error(".byte");
        if (emit8(v & 255) != 0) return -1;
        p = e;
    }
}

int emit_word_list(char *p) {
    char *e;
    int v;
    while (1) {
        while (*p == ' ' || *p == '\t' || *p == ',') p = p + 1;
        if (*p == 0) return 0;
        g_num_wide = 0;
        v = as_word(p, &e);
        if (e == p || (*e != 0 && *e != ',' && *e != ' ' && *e != '\t')) return -1;
        if (!data_fits(v, 4)) return data_range_error(".word");
        if (emit32(v) != 0) return -1;
        p = e;
    }
}

/* Discipline for growable tables: write through the global in its own
 * function, so the base is necessarily read AFTER any call that could
 * have moved it.  Cheap, and it removes a whole class of stale-base
 * hazard from the conversions that follow.
 *
 * The RELOCATION tables were the last fixed arrays here, converted
 * 2026-10-28.  Converting them once made the assembler emit one spurious symbol --
 * in stage07-compiled builds only, and only once a table actually grew
 * -- and for a month (2026-09) that was bisected as far as "stage07
 * miscompiles handle()" and no further.  It was a tail call: stage07
 * compiled `return add_reloc_ex(typ, off, sym, add)` as a jump, popping
 * handle()'s frame first, with `sym` a local array in that frame.  The
 * name survived the shallow call chain under add_reloc_ex and was
 * overwritten by the deep one a table's growth takes.  stage07 no
 * longer makes a tail call from a function whose locals' addresses
 * escape (selfhost ISSUES-76), so the conversion could be made.
 */
static void mark_refd(int li) {
    g_lbl_refd[li] = 1;
}

int add_reloc_ex(int typ, int off, char *name, int add) {
    int li;
    li = get_lbl(name);
    if (li < 0) return -1;
    mark_refd(li);
    grow_rel(g_nrel + 1);   /* after get_lbl, which may grow its own tables */
    g_rel_sec[g_nrel] = g_sec;
    g_rel_off[g_nrel] = off;
    g_rel_typ[g_nrel] = typ;
    g_rel_sym[g_nrel] = li;
    g_rel_add[g_nrel] = add;
    g_nrel = g_nrel + 1;
    return 0;
}

int add_reloc(int typ, int off, char *name) {
    return add_reloc_ex(typ, off, name, 0);
}

int add_diff_fixup(int sec, int off, char *plus, char *minus, int add, int wide) {
    int li_plus;
    int li_minus;
    if (g_ndiff >= MAX_DIFF) return -1;
    li_plus = get_lbl(plus);
    li_minus = get_lbl(minus);
    if (li_plus < 0 || li_minus < 0) return -1;
    g_diff_sec[g_ndiff] = sec;
    g_diff_off[g_ndiff] = off;
    g_diff_plus[g_ndiff] = li_plus;
    g_diff_minus[g_ndiff] = li_minus;
    g_diff_add[g_ndiff] = add;
    g_diff_wide[g_ndiff] = wide;
    g_ndiff = g_ndiff + 1;
    return 0;
}

int enc_r(int op, int rd, int rs1, int rs2) {
    return op | (rd << 7) | (rs1 << 15) | (rs2 << 20);
}

int enc_i(int op, int rd, int rs1, int imm) {
    return op | (rd << 7) | (rs1 << 15) | ((imm & 4095) << 20);
}

int enc_s(int op, int rs1, int rs2, int imm) {
    int u;
    u = imm;
    return op | ((u & 31) << 7) | (rs1 << 15) | (rs2 << 20) | (((u >> 5) & 127) << 25);
}

int enc_b(int op, int rs1, int rs2, int imm) {
    int u;
    int w;
    int b11;
    int b4_1;
    int b10_5;
    int b12;
    u = imm;
    w = op;
    b11 = (u >> 11) & 1;
    b4_1 = (u >> 1) & 15;
    b10_5 = (u >> 5) & 63;
    b12 = (u >> 12) & 1;
    w = w | (b11 << 7);
    w = w | (b4_1 << 8);
    w = w | (rs1 << 15);
    w = w | (rs2 << 20);
    w = w | (b10_5 << 25);
    w = w | (b12 << 31);
    return w;
}

int enc_u(int op, int rd, int imm20) {
    return op | (rd << 7) | ((imm20 & 0xFFFFF) << 12);
}

/* An immediate written that its field cannot hold: 1, and said.  It was
 * cut to the field without a word (addi 2048 became addi -2048), as the
 * host assembler's was too.  The I-format immediates are 12 bits,
 * signed but for ori, andi, xori and sltiu; a shift is 0 to 31; a store's
 * offset is 12 bits signed (op 0x38-0x3A); lui's value is 20 bits. */
/* Which operands of a floating-point instruction are register pairs
   (a double, or a 64-bit integer): 1 rd, 2 rs1, 4 rs2.  SPEC 2: a pair
   is (rN, rN+1) with N even and below 31, and a double is not written
   to (r0, r1). */
int pair_operands(int op) {
    if (op >= 0x61 && op <= 0x64) return 7;
    if (op == 0x65 || op == 0x6F || op == 0x70 || (op >= 0x75 && op <= 0x78)) return 3;
    if (op >= 0x66 && op <= 0x68) return 6;
    if (op == 0x69 || op == 0x6A || op == 0x6E || op == 0x73 || op == 0x74) return 2;
    if ((op >= 0x6B && op <= 0x6D) || op == 0x71 || op == 0x72) return 1;
    return 0;
}

int pair_reg_bad(int r) {
    if ((r & 1) != 0 || r > 30) {
        fputs("s32-as: a register pair must be even, r0 to r30\n", stderr);
        return 1;
    }
    return 0;
}

int pair_bad(int op, int rd, int rs1, int rs2) {
    int m;
    m = pair_operands(op);
    if ((m & 1) != 0) {
        if (pair_reg_bad(rd)) return 1;
        if (rd == 0) {
            fputs("s32-as: the destination pair cannot be r0, r1\n", stderr);
            return 1;
        }
    }
    if ((m & 2) != 0 && pair_reg_bad(rs1)) return 1;
    if ((m & 4) != 0 && pair_reg_bad(rs2)) return 1;
    return 0;
}

int imm_bad(int op, int imm) {
    int lo;
    int hi;
    lo = -2048;
    hi = 2047;
    if (op == 0x11 || op == 0x12 || op == 0x1E || op == 0x17) { lo = 0; hi = 4095; }
    if (op == 0x13 || op == 0x14 || op == 0x15) { lo = 0; hi = 31; }
    if (op == 0x20) { lo = -524288; hi = 1048575; }
    if (imm >= lo && imm <= hi) return 0;
    fputs("s32-as: immediate ", stderr);
    fprintf(stderr, "%d", imm);
    fputs(" does not fit its field (", stderr);
    fprintf(stderr, "%d", lo);
    fputs(" to ", stderr);
    fprintf(stderr, "%d", hi);
    fputs(")\n", stderr);
    return 1;
}

int enc_j(int op, int rd, int imm) {
    int u;
    int w;
    int b19_12;
    int b11;
    int b10_1;
    int b20;
    u = imm;
    w = op;
    b19_12 = (u >> 12) & 255;
    b11 = (u >> 11) & 1;
    b10_1 = (u >> 1) & 1023;
    b20 = (u >> 20) & 1;
    w = w | (rd << 7);
    w = w | (b19_12 << 12);
    w = w | (b11 << 20);
    w = w | (b10_1 << 21);
    w = w | (b20 << 31);
    return w;
}

int rd32(char *p) {
    int v;
    v = p[0] & 255;
    v = v | ((p[1] & 255) << 8);
    v = v | ((p[2] & 255) << 16);
    v = v | ((p[3] & 255) << 24);
    return v;
}

void wr32(char *p, int v) {
    p[0] = v & 255;
    p[1] = (v >> 8) & 255;
    p[2] = (v >> 16) & 255;
    p[3] = (v >> 24) & 255;
}

int do_align(int p) {
    int a;
    int n;
    a = 1 << p;
    note_sec_align(g_sec, a);
    n = cur_off();
    while ((n & (a - 1)) != 0) {
        if (emit8(0) != 0) return -1;
        n = n + 1;
    }
    if (g_sec == SEC_TEXT && a > 4) {
        if (!g_text_has_strict_align || n > g_text_strict_align_max)
            g_text_strict_align_max = n;
        g_text_has_strict_align = 1;
    }
    return 0;
}

int do_balign(int bytes, int fill) {
    int n;
    if (bytes <= 0) return -1;
    note_sec_align(g_sec, bytes);
    n = cur_off();
    while ((n % bytes) != 0) {
        if (emit8(fill & 255) != 0) return -1;
        n = n + 1;
    }
    if (g_sec == SEC_TEXT && bytes > 4) {
        if (!g_text_has_strict_align || n > g_text_strict_align_max)
            g_text_strict_align_max = n;
        g_text_has_strict_align = 1;
    }
    return 0;
}

int emit_uleb128(int v) {
    unsigned int u;
    int b;
    u = (unsigned int)v;
    while (1) {
        b = u & 0x7F;
        u = u >> 7;
        if (u != 0) b = b | 0x80;
        if (emit8(b) != 0) return -1;
        if (u == 0) break;
    }
    return 0;
}

int emit_sleb128(int v) {
    int b;
    int more;
    more = 1;
    while (more) {
        b = v & 0x7F;
        v = v >> 7;
        if ((v == 0 && (b & 0x40) == 0) || (v == -1 && (b & 0x40) != 0)) {
            more = 0;
        } else {
            b = b | 0x80;
        }
        if (emit8(b) != 0) return -1;
    }
    return 0;
}

int sec_flag_has(char *s, int ch) {
    int i;
    if (!s) return 0;
    i = 0;
    while (s[i]) {
        if (s[i] == ch) return 1;
        i = i + 1;
    }
    return 0;
}

int parse_section_kind(char *name, char *flags, char *stype, int cur_sec) {
    if (!name) return cur_sec;
    if (strncmp(name, ".text", 5) == 0) return SEC_TEXT;
    if (strncmp(name, ".rodata", 7) == 0) return SEC_RODATA;
    if (strncmp(name, ".data", 5) == 0) return SEC_DATA;
    if (strncmp(name, ".bss", 4) == 0) return SEC_BSS;
    if (strncmp(name, ".init_array", 11) == 0) return SEC_INIT_ARRAY;
    if (strncmp(name, ".fpc", 4) == 0) return SEC_RODATA;
    if (strncmp(name, ".debug", 6) == 0) return SEC_RODATA;

    if (stype) {
        if (strcmp(stype, "@nobits") == 0 || strcmp(stype, "%nobits") == 0) return SEC_BSS;
    }

    if (flags) {
        if (sec_flag_has(flags, 'x')) return SEC_TEXT;
        if (sec_flag_has(flags, 'w')) return SEC_DATA;
        if (sec_flag_has(flags, 'a')) return SEC_RODATA;
    }

    return cur_sec;
}

int handle(char *line) {
    char **tok;
    int n;
    char *c;
    int ok;
    int li;
    int i;
    int v;
    int cnt;
    int rd;
    int rs1;
    int rs2;
    int imm;
    int op;
    int off;
    int off2;
    char sym[128];
    char sym2[128];
    char rexpr[128];
    int has_lo;
    int has_hi;
    int has_pcrel_lo;
    int has_pcrel_hi;
    int rel_add;
    int rel_has_plus;
    int rel_has_minus;
    int fill;
    int lo;
    int hi;
    int align;
    int new_sec;
    char *sec_flags;
    char *sec_type;

    strip_comment(line);
    line = trim(line);
    if (*line == 0) return 0;

    c = label_colon(line);
    if (c) {
        *c = 0;
        li = get_lbl(trim(line));
        if (li < 0) return -1;
        if (g_lbl_defd[li]) {
            fputs("s32-as: label defined twice: ", stderr);
            fputs(trim(line), stderr);
            fputc('\n', stderr);
            return -1;
        }
        g_lbl_defd[li] = 1;
        g_lbl_sec[li] = g_sec;
        g_lbl_val[li] = cur_off();
        g_lbl_abs[li] = 0;
        line = trim(c + 1);
        if (*line == 0) return 0;
    }

    if (strncmp(line, ".byte", 5) == 0 &&
        (line[5] == 0 || line[5] == ' ' || line[5] == '\t' || line[5] == ',')) {
        return emit_byte_list(line + 5);
    }
    /* .word/.long handled in tokenized path for symbol relocation support */
    if (strncmp(line, ".asciz", 6) == 0 || strncmp(line, ".string", 7) == 0 || strncmp(line, ".ascii", 6) == 0) {
        int nul;
        int more;
        nul = (strncmp(line, ".ascii", 6) == 0 && line[6] != 'z') ? 0 : 1;
        c = strchr(line, '"');
        if (!c) return -1;
        /* one string or more, each its own: `.asciz "a", "b"` dropped the "b" */
        more = 1;
        while (more) {
            c = c + 1;
            while (*c && *c != '"') {
                if (*c == '\\' && c[1] != 0) {
                    c = c + 1;
                    v = str_escape(&c);
                    if (v < 0) {
                        fputs("s32-as: \\x with no hex digit\n", stderr);
                        return -1;
                    }
                    if (emit8(v) != 0) return -1;
                } else {
                    if (emit8(*c & 255) != 0) return -1;
                    c = c + 1;
                }
            }
            if (*c != '"') return -1;
            if (nul) { if (emit8(0) != 0) return -1; }
            c = c + 1;
            while (*c == ' ' || *c == '\t') c = c + 1;
            more = 0;
            if (*c == ',') {
                c = c + 1;
                while (*c == ' ' || *c == '\t') c = c + 1;
                if (*c != '"') return -1;
                more = 1;
            } else if (*c != 0) return -1;
        }
        return 0;
    }

    n = split(line);
    tok = g_tok;
    if (n == 0) return 0;

    if (tok[0][0] == '.') {
        if (strcmp(tok[0], ".text") == 0) { g_sec = SEC_TEXT; return 0; }
        if (strcmp(tok[0], ".data") == 0) { g_sec = SEC_DATA; return 0; }
        if (strcmp(tok[0], ".bss") == 0) { g_sec = SEC_BSS; return 0; }
        if (strcmp(tok[0], ".rodata") == 0) { g_sec = SEC_RODATA; return 0; }
        if (strcmp(tok[0], ".global") == 0 || strcmp(tok[0], ".globl") == 0) { if (n < 2) return -1; ok = get_lbl(tok[1]); if (ok < 0) return -1; g_lbl_glob[ok] = 1; return 0; }
        if (strcmp(tok[0], ".align") == 0 || strcmp(tok[0], ".p2align") == 0) { if (n < 2) return -1; ok = parse_num_or_abs(tok[1], &n); if (!n) return -1; return do_align(ok); }
        if (strcmp(tok[0], ".balign") == 0) {
            if (n < 2) return -1;
            v = parse_num_or_abs(tok[1], &ok);
            if (!ok || v <= 0) return -1;
            fill = 0;
            if (n >= 3) {
                fill = parse_num_or_abs(tok[2], &ok);
                if (!ok) return -1;
            }
            return do_balign(v, fill);
        }
        if (strcmp(tok[0], ".section") == 0) {
            if (n < 2) return -1;
            sec_flags = 0;
            sec_type = 0;
            if (n >= 3) sec_flags = tok[2];
            if (n >= 4) sec_type = tok[3];
            new_sec = parse_section_kind(tok[1], sec_flags, sec_type, g_sec);
            g_sec = new_sec;
            return 0;
        }
        if (strcmp(tok[0], ".type") == 0 || strcmp(tok[0], ".size") == 0 || strcmp(tok[0], ".file") == 0 || strcmp(tok[0], ".ident") == 0) return 0;
        if (strcmp(tok[0], ".byte") == 0) {
            for (i = 1; i < n; i = i + 1) {
                v = parse_num_or_abs(tok[i], &ok);
                if (!ok) return -1;
                if (!data_fits(v, 1)) return data_range_error(".byte");
                if (emit8(v & 255) != 0) return -1;
            }
            return 0;
        }
        if (strcmp(tok[0], ".word") == 0 || strcmp(tok[0], ".long") == 0) {
            for (i = 1; i < n; i = i + 1) {
                v = parse_num_or_abs(tok[i], &ok);
                if (ok && !data_fits(v, 4)) return data_range_error(".word");
                if (ok) { if (emit32(v) != 0) return -1; }
                else {
                    rel_has_plus = 0;
                    rel_has_minus = 0;
                    if (parse_linear_expr(tok[i], &rel_add, &ok) != 0) return -1;
                    if (!ok) return -1;
                    rel_has_plus = g_lin_has_plus;
                    rel_has_minus = g_lin_has_minus;
                    if (rel_has_plus) memcpy(sym, g_lin_plus, strlen(g_lin_plus) + 1);
                    if (rel_has_minus) memcpy(sym2, g_lin_minus, strlen(g_lin_minus) + 1);
                    if (rel_has_plus && !rel_has_minus) {
                        if (add_reloc_ex(S32O_REL_32, cur_off(), sym, rel_add) != 0) return -1;
                    } else if (rel_has_plus && rel_has_minus) {
                        if (add_diff_fixup(g_sec, cur_off(), sym, sym2, rel_add, 0) != 0) return -1;
                    } else return -1;
                    if (emit32(0) != 0) return -1;
                }
            }
            return 0;
        }
        if (strcmp(tok[0], ".quad") == 0) {
            for (i = 1; i < n; i = i + 1) {
                if (quad_num(tok[i], &lo, &hi, &ok)) {
                    if (ok) return data_range_error(".quad");
                    if (emit32(lo) != 0) return -1;
                    if (emit32(hi) != 0) return -1;
                    continue;
                }
                v = parse_num_or_abs(tok[i], &ok);
                if (ok) {
                    lo = v;
                    if (v < 0) hi = -1;
                    else hi = 0;
                    if (emit32(lo) != 0) return -1;
                    if (emit32(hi) != 0) return -1;
                } else {
                    rel_has_plus = 0;
                    rel_has_minus = 0;
                    if (parse_linear_expr(tok[i], &rel_add, &ok) != 0) return -1;
                    if (!ok) return -1;
                    rel_has_plus = g_lin_has_plus;
                    rel_has_minus = g_lin_has_minus;
                    if (rel_has_plus) memcpy(sym, g_lin_plus, strlen(g_lin_plus) + 1);
                    if (rel_has_minus) memcpy(sym2, g_lin_minus, strlen(g_lin_minus) + 1);
                    if (rel_has_plus && !rel_has_minus) {
                        if (add_reloc_ex(S32O_REL_32, cur_off(), sym, rel_add) != 0) return -1;
                    } else if (rel_has_plus && rel_has_minus) {
                        if (add_diff_fixup(g_sec, cur_off(), sym, sym2, rel_add, 1) != 0) return -1;
                    } else return -1;
                    if (emit32(0) != 0) return -1;
                    if (emit32(0) != 0) return -1;
                }
            }
            return 0;
        }
        if (strcmp(tok[0], ".equ") == 0 || strcmp(tok[0], ".set") == 0) {
            if (n != 3) return -1;
            v = parse_num_or_abs(tok[2], &ok);
            if (!ok) return -1;
            li = get_lbl(tok[1]);
            if (li < 0) return -1;
            g_lbl_defd[li] = 1;
            g_lbl_sec[li] = g_sec;
            g_lbl_val[li] = v;
            g_lbl_abs[li] = 1;
            return 0;
        }
        if (strcmp(tok[0], ".comm") == 0) {
            if (n < 3) return -1;
            cnt = parse_num_or_abs(tok[2], &ok);
            if (!ok || cnt < 0) return -1;
            align = 1;
            if (n >= 4) {
                align = parse_num_or_abs(tok[3], &ok);
                if (!ok || align <= 0) return -1;
            }
            li = get_lbl(tok[1]);
            if (li < 0) return -1;
            /* For the linker to place, one block for all the objects naming
             * it; a definition in this file, before or after, stands. */
            g_lbl_glob[li] = 1;
            if (cnt > g_lbl_comm_sz[li]) g_lbl_comm_sz[li] = cnt;
            if (align > g_lbl_comm_al[li]) g_lbl_comm_al[li] = align;
            return 0;
        }
        if (strcmp(tok[0], ".space") == 0 || strcmp(tok[0], ".zero") == 0) {
            /* .space N[, FILL]: N bytes of FILL (LLVM writes a run of
             * 0xFF as `.zero 8,255`) */
            if (n != 2 && n != 3) return -1;
            cnt = parse_num_or_abs(tok[1], &ok);
            if (!ok || cnt < 0) return -1;
            v = 0;
            if (n == 3) {
                v = parse_num_or_abs(tok[2], &ok);
                if (!ok) return -1;
                v = v & 255;
            }
            if (g_sec == SEC_BSS) {
                if (v != 0) return -1;      /* bss holds zeros only */
                /* Counted, not stored.  A byte at a time, the 129MB of
                 * tables in stage08's own cc took the assembler eleven
                 * minutes under stage00's emulator: the build's longest
                 * step by far.  Subtract, don't add: g_bsz + cnt is
                 * signed int and can wrap past MAX_BSS (GitHub issue 58). */
                if (cnt > MAX_BSS - g_bsz) return -1;
                g_bsz = g_bsz + cnt;
                return 0;
            }
            for (i = 0; i < cnt; i = i + 1) {
                if (emit8(v) != 0) return -1;
            }
            return 0;
        }
        if (strcmp(tok[0], ".half") == 0 || strcmp(tok[0], ".short") == 0) {
            for (i = 1; i < n; i = i + 1) {
                v = parse_num_or_abs(tok[i], &ok);
                if (!ok) return -1;
                if (!data_fits(v, 2)) return data_range_error(".half");
                if (emit8(v & 255) != 0) return -1;
                if (emit8((v >> 8) & 255) != 0) return -1;
            }
            return 0;
        }
        if (strcmp(tok[0], ".uleb128") == 0) {
            if (n != 2) return -1;
            v = parse_num_or_abs(tok[1], &ok);
            if (!ok) return -1;
            return emit_uleb128(v);
        }
        if (strcmp(tok[0], ".sleb128") == 0) {
            if (n != 2) return -1;
            v = parse_num_or_abs(tok[1], &ok);
            if (!ok) return -1;
            return emit_sleb128(v);
        }
        /* The directives taken and ignored, as slow32asm ignores them;
           any other used to be ignored too, without a word. */
        if (strncmp(tok[0], ".cfi_", 5) == 0) return 0;
        if (strcmp(tok[0], ".weak") == 0 || strcmp(tok[0], ".hidden") == 0 ||
            strcmp(tok[0], ".local") == 0 || strcmp(tok[0], ".internal") == 0 ||
            strcmp(tok[0], ".protected") == 0 || strcmp(tok[0], ".loc") == 0 ||
            strcmp(tok[0], ".addrsig") == 0 || strcmp(tok[0], ".addrsig_sym") == 0 ||
            strcmp(tok[0], ".attribute") == 0 || strcmp(tok[0], ".option") == 0 ||
            strcmp(tok[0], ".code") == 0 || strcmp(tok[0], ".reference") == 0 ||
            strcmp(tok[0], ".stabs") == 0 || strcmp(tok[0], ".stabn") == 0 ||
            strcmp(tok[0], ".stabd") == 0) return 0;
        fputs("s32-as: unknown directive ", stderr);
        fputs(tok[0], stderr);
        fputc('\n', stderr);
        return -1;
    }

    if (strcmp(tok[0], "add") == 0 || strcmp(tok[0], "sub") == 0 || strcmp(tok[0], "and") == 0 || strcmp(tok[0], "or") == 0 || strcmp(tok[0], "xor") == 0 || strcmp(tok[0], "mul") == 0 || strcmp(tok[0], "mulh") == 0 || strcmp(tok[0], "mulhu") == 0 || strcmp(tok[0], "div") == 0 || strcmp(tok[0], "rem") == 0 || strcmp(tok[0], "slt") == 0 || strcmp(tok[0], "sltu") == 0 || strcmp(tok[0], "sge") == 0 || strcmp(tok[0], "sgeu") == 0 || strcmp(tok[0], "sle") == 0 || strcmp(tok[0], "sleu") == 0 || strcmp(tok[0], "seq") == 0 || strcmp(tok[0], "sne") == 0 || strcmp(tok[0], "sgt") == 0 || strcmp(tok[0], "sgtu") == 0 || strcmp(tok[0], "sll") == 0 || strcmp(tok[0], "srl") == 0 || strcmp(tok[0], "sra") == 0) {
        op = 0;
        if (n != 4) return -1;
        rd = parse_reg(tok[1]); rs1 = parse_reg(tok[2]); rs2 = parse_reg(tok[3]);
        if (rd < 0 || rs1 < 0 || rs2 < 0) return -1;
        if (strcmp(tok[0], "add") == 0) op = 0x00;
        else if (strcmp(tok[0], "sub") == 0) op = 0x01;
        else if (strcmp(tok[0], "xor") == 0) op = 0x02;
        else if (strcmp(tok[0], "or") == 0) op = 0x03;
        else if (strcmp(tok[0], "and") == 0) op = 0x04;
        else if (strcmp(tok[0], "slt") == 0) op = 0x08;
        else if (strcmp(tok[0], "sltu") == 0) op = 0x09;
        else if (strcmp(tok[0], "mul") == 0) op = 0x0A;
        else if (strcmp(tok[0], "mulh") == 0) op = 0x0B;
        else if (strcmp(tok[0], "mulhu") == 0) op = 0x1F;
        else if (strcmp(tok[0], "div") == 0) op = 0x0C;
        else if (strcmp(tok[0], "rem") == 0) op = 0x0D;
        else if (strcmp(tok[0], "seq") == 0) op = 0x0E;
        else if (strcmp(tok[0], "sne") == 0) op = 0x0F;
        else if (strcmp(tok[0], "sgt") == 0) op = 0x18;
        else if (strcmp(tok[0], "sgtu") == 0) op = 0x19;
        else if (strcmp(tok[0], "sle") == 0) op = 0x1A;
        else if (strcmp(tok[0], "sleu") == 0) op = 0x1B;
        else if (strcmp(tok[0], "sgeu") == 0) op = 0x1D;
        else if (strcmp(tok[0], "sll") == 0) op = 0x05;
        else if (strcmp(tok[0], "srl") == 0) op = 0x06;
        else if (strcmp(tok[0], "sra") == 0) op = 0x07;
        else op = 0x1C;
        return emit32(enc_r(op, rd, rs1, rs2));
    }

    if (strcmp(tok[0], "addi") == 0 || strcmp(tok[0], "ori") == 0 || strcmp(tok[0], "andi") == 0 || strcmp(tok[0], "xori") == 0 || strcmp(tok[0], "slli") == 0 || strcmp(tok[0], "srli") == 0 || strcmp(tok[0], "srai") == 0 || strcmp(tok[0], "slti") == 0 || strcmp(tok[0], "sltiu") == 0 || strcmp(tok[0], "ldw") == 0 || strcmp(tok[0], "ldb") == 0 || strcmp(tok[0], "ldbu") == 0 || strcmp(tok[0], "lbu") == 0 || strcmp(tok[0], "ldh") == 0 || strcmp(tok[0], "ldhu") == 0 || strcmp(tok[0], "lhu") == 0 || strcmp(tok[0], "jalr") == 0) {
        op = 0;
        has_lo = 0;
        has_hi = 0;
        has_pcrel_lo = 0;
        has_pcrel_hi = 0;
        rel_add = 0;
        if (n != 4) return -1;
        rd = parse_reg(tok[1]); rs1 = parse_reg(tok[2]); imm = parse_num_or_abs(tok[3], &ok);
        if (!ok) {
            if (parse_reloc_expr(tok[3], "%lo(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_lo = 1;
            } else if (parse_reloc_expr(tok[3], "%hi(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_hi = 1;
            } else if (parse_reloc_expr(tok[3], "%pcrel_lo(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_pcrel_lo = 1;
            } else if (parse_reloc_expr(tok[3], "%pcrel_hi(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_pcrel_hi = 1;
            }
            else return -1;
            imm = 0;
            ok = 1;
        }
        if (rd < 0 || rs1 < 0 || !ok) return -1;
        if (strcmp(tok[0], "addi") == 0) op = 0x10;
        else if (strcmp(tok[0], "ori") == 0) op = 0x11;
        else if (strcmp(tok[0], "andi") == 0) op = 0x12;
        else if (strcmp(tok[0], "slli") == 0) op = 0x13;
        else if (strcmp(tok[0], "srli") == 0) op = 0x14;
        else if (strcmp(tok[0], "srai") == 0) op = 0x15;
        else if (strcmp(tok[0], "slti") == 0) op = 0x16;
        else if (strcmp(tok[0], "sltiu") == 0) op = 0x17;
        else if (strcmp(tok[0], "xori") == 0) op = 0x1E;
        else if (strcmp(tok[0], "ldb") == 0) op = 0x30;
        else if (strcmp(tok[0], "ldh") == 0) op = 0x31;
        else if (strcmp(tok[0], "ldw") == 0) op = 0x32;
        else if (strcmp(tok[0], "ldbu") == 0 || strcmp(tok[0], "lbu") == 0) op = 0x33;
        else if (strcmp(tok[0], "ldhu") == 0 || strcmp(tok[0], "lhu") == 0) op = 0x34;
        else op = 0x41;
        if (imm_bad(op, imm)) return -1;
        if (emit32(enc_i(op, rd, rs1, imm)) != 0) return -1;
        off = cur_off() - 4;
        if (has_lo) return add_reloc_ex(S32O_REL_LO12, off, sym, rel_add);
        if (has_hi) return add_reloc_ex(S32O_REL_HI20, off, sym, rel_add);
        if (has_pcrel_lo) return add_reloc_ex(S32O_REL_PCREL_LO12, off, sym, rel_add);
        if (has_pcrel_hi) return add_reloc_ex(S32O_REL_PCREL_HI20, off, sym, rel_add);
        return 0;
    }

    if (strcmp(tok[0], "stw") == 0 || strcmp(tok[0], "sth") == 0 || strcmp(tok[0], "stb") == 0) {
        has_lo = 0;
        has_hi = 0;
        has_pcrel_lo = 0;
        has_pcrel_hi = 0;
        rel_add = 0;
        if (n != 4) return -1;
        rs1 = parse_reg(tok[1]); rs2 = parse_reg(tok[2]); imm = parse_num_or_abs(tok[3], &ok);
        if (!ok) {
            if (parse_reloc_expr(tok[3], "%lo(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_lo = 1;
            } else if (parse_reloc_expr(tok[3], "%hi(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_hi = 1;
            } else if (parse_reloc_expr(tok[3], "%pcrel_lo(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_pcrel_lo = 1;
            } else if (parse_reloc_expr(tok[3], "%pcrel_hi(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_pcrel_hi = 1;
            }
            else return -1;
            imm = 0;
            ok = 1;
        }
        if (rs1 < 0 || rs2 < 0 || !ok) return -1;
        if (strcmp(tok[0], "stw") == 0) op = 0x3A;
        else if (strcmp(tok[0], "sth") == 0) op = 0x39;
        else op = 0x38;
        if (imm_bad(0x3A, imm)) return -1;
        if (emit32(enc_s(op, rs1, rs2, imm)) != 0) return -1;
        off = cur_off() - 4;
        if (has_lo) return add_reloc_ex(S32O_REL_LO12, off, sym, rel_add);
        if (has_hi) return add_reloc_ex(S32O_REL_HI20, off, sym, rel_add);
        if (has_pcrel_lo) return add_reloc_ex(S32O_REL_PCREL_LO12, off, sym, rel_add);
        if (has_pcrel_hi) return add_reloc_ex(S32O_REL_PCREL_HI20, off, sym, rel_add);
        return 0;
    }

    if (strcmp(tok[0], "beq") == 0 || strcmp(tok[0], "bne") == 0 ||
        strcmp(tok[0], "blt") == 0 || strcmp(tok[0], "bge") == 0 ||
        strcmp(tok[0], "bltu") == 0 || strcmp(tok[0], "bgeu") == 0 ||
        strcmp(tok[0], "bgt") == 0 || strcmp(tok[0], "ble") == 0 ||
        strcmp(tok[0], "bgtu") == 0 || strcmp(tok[0], "bleu") == 0) {
        if (n != 4) return -1;
        rs1 = parse_reg(tok[1]); rs2 = parse_reg(tok[2]);
        if (rs1 < 0 || rs2 < 0) return -1;
        /* Pseudos: bgt/ble/bgtu/bleu swap operands */
        if (strcmp(tok[0], "bgt") == 0 || strcmp(tok[0], "ble") == 0 ||
            strcmp(tok[0], "bgtu") == 0 || strcmp(tok[0], "bleu") == 0) {
            imm = rs1; rs1 = rs2; rs2 = imm;
        }
        if (strcmp(tok[0], "beq") == 0) op = 0x48;
        else if (strcmp(tok[0], "bne") == 0) op = 0x49;
        else if (strcmp(tok[0], "blt") == 0 || strcmp(tok[0], "bgt") == 0) op = 0x4A;
        else if (strcmp(tok[0], "bge") == 0 || strcmp(tok[0], "ble") == 0) op = 0x4B;
        else if (strcmp(tok[0], "bltu") == 0 || strcmp(tok[0], "bgtu") == 0) op = 0x4C;
        else op = 0x4D;
        off = cur_off();
        if (emit32(enc_b(0, rs1, rs2, 0)) != 0) return -1;
        if (off >= g_tsz) return -1;
        g_text[off] = ((g_text[off] & 255) & -128) | (op & 0x7F);
        return add_reloc(S32O_REL_BRANCH, off, tok[3]);
    }

    if (strcmp(tok[0], "lui") == 0) {
        has_hi = 0;
        has_pcrel_hi = 0;
        rel_add = 0;
        if (n != 3) return -1;
        rd = parse_reg(tok[1]); imm = parse_num_or_abs(tok[2], &ok);
        if (!ok) {
            if (parse_reloc_expr(tok[2], "%hi(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_hi = 1;
                imm = 0;
                ok = 1;
            } else if (parse_reloc_expr(tok[2], "%pcrel_hi(", rexpr, 128)) {
                parse_sym_add(rexpr, sym, 128, &rel_add, &ok);
                if (!ok) return -1;
                has_pcrel_hi = 1;
                imm = 0;
                ok = 1;
            } else return -1;
        }
        if (rd < 0 || !ok) return -1;
        if (imm_bad(0x20, imm)) return -1;
        if (emit32(enc_u(0x20, rd, imm)) != 0) return -1;
        if (!has_hi && !has_pcrel_hi) return 0;
        off = cur_off() - 4;
        if (has_hi) return add_reloc_ex(S32O_REL_HI20, off, sym, rel_add);
        return add_reloc_ex(S32O_REL_PCREL_HI20, off, sym, rel_add);
    }

    if (strcmp(tok[0], "jal") == 0) {
        if (n == 2) { rd = 31; tok[2] = tok[1]; }
        else if (n != 3) return -1;
        else { rd = parse_reg(tok[1]); }
        if (rd < 0) return -1;
        off = cur_off();
        if (emit32(enc_j(0, rd, 0)) != 0) return -1;
        if (off >= g_tsz) return -1;
        g_text[off] = ((g_text[off] & 255) & -128) | 0x40;
        rel_add = 0;
        parse_sym_add(tok[2], sym, 128, &rel_add, &ok);
        if (!ok) return -1;
        return add_reloc_ex(S32O_REL_JAL, off, sym, rel_add);
    }

    if (strcmp(tok[0], "la") == 0) {
        if (n != 3) return -1;
        rd = parse_reg(tok[1]);
        if (rd < 0) return -1;
        if (emit32(enc_u(0x20, rd, 0)) != 0) return -1;
        if (emit32(enc_i(0x10, rd, rd, 0)) != 0) return -1;
        off2 = cur_off();
        off = off2 - 8;
        off2 = off2 - 4;
        rel_add = 0;
        parse_sym_add(tok[2], sym, 128, &rel_add, &ok);
        if (!ok) return -1;
        if (add_reloc_ex(S32O_REL_HI20, off, sym, rel_add) != 0) return -1;
        return add_reloc_ex(S32O_REL_LO12, off2, sym, rel_add);
    }

    if (strcmp(tok[0], "call") == 0) {
        if (n != 2) return -1;
        if (emit32(enc_u(0x20, 2, 0)) != 0) return -1;
        if (emit32(enc_i(0x41, 31, 2, 0)) != 0) return -1;
        off2 = cur_off();
        off = off2 - 8;
        off2 = off2 - 4;
        rel_add = 0;
        parse_sym_add(tok[1], sym, 128, &rel_add, &ok);
        if (!ok) return -1;
        if (add_reloc_ex(S32O_REL_HI20, off, sym, rel_add) != 0) return -1;
        return add_reloc_ex(S32O_REL_LO12, off2, sym, rel_add);
    }

    if (strcmp(tok[0], "tail") == 0) {
        if (n != 2) return -1;
        if (emit32(enc_j(0x40, 0, 0)) != 0) return -1;
        rel_add = 0;
        parse_sym_add(tok[1], sym, 128, &rel_add, &ok);
        if (!ok) return -1;
        return add_reloc_ex(S32O_REL_JAL, cur_off() - 4, sym, rel_add);
    }

    if (strcmp(tok[0], "nop") == 0) { return emit32(enc_r(0x00, 0, 0, 0)); }
    if (strcmp(tok[0], "halt") == 0) { return emit32(enc_r(0x7F, 0, 0, 0)); }
    if (strcmp(tok[0], "yield") == 0) { return emit32(enc_r(0x51, 0, 0, 0)); }

    if (strcmp(tok[0], "debug") == 0) {
        if (n != 2) return -1;
        rs1 = parse_reg(tok[1]);
        if (rs1 < 0) return -1;
        return emit32(enc_r(0x52, 0, rs1, 0));
    }

    if (strcmp(tok[0], "not") == 0) {
        if (n != 3) return -1;
        rd = parse_reg(tok[1]); rs1 = parse_reg(tok[2]);
        if (rd < 0 || rs1 < 0) return -1;
        return emit32(enc_i(0x1E, rd, rs1, -1));
    }

    if (strcmp(tok[0], "neg") == 0) {
        if (n != 3) return -1;
        rd = parse_reg(tok[1]); rs1 = parse_reg(tok[2]);
        if (rd < 0 || rs1 < 0) return -1;
        return emit32(enc_r(0x01, rd, 0, rs1));
    }

    if (strcmp(tok[0], "seqz") == 0) {
        if (n != 3) return -1;
        rd = parse_reg(tok[1]); rs1 = parse_reg(tok[2]);
        if (rd < 0 || rs1 < 0) return -1;
        return emit32(enc_r(0x0E, rd, rs1, 0));
    }

    if (strcmp(tok[0], "snez") == 0) {
        if (n != 3) return -1;
        rd = parse_reg(tok[1]); rs1 = parse_reg(tok[2]);
        if (rd < 0 || rs1 < 0) return -1;
        return emit32(enc_r(0x0F, rd, rs1, 0));
    }

    if (strcmp(tok[0], "mv") == 0) {
        if (n != 3) return -1;
        rd = parse_reg(tok[1]); rs1 = parse_reg(tok[2]);
        if (rd < 0 || rs1 < 0) return -1;
        return emit32(enc_r(0x00, rd, rs1, 0));
    }

    if (strcmp(tok[0], "li") == 0) {
        if (n != 3) return -1;
        rd = parse_reg(tok[1]); imm = parse_num_or_abs(tok[2], &ok);
        if (rd < 0 || !ok) return -1;
        if (imm >= -2048 && imm < 2048) return emit32(enc_i(0x10, rd, 0, imm));
        if (emit32(enc_u(0x20, rd, ((imm + 0x800) >> 12) & 0xFFFFF)) != 0) return -1;
        return emit32(enc_i(0x10, rd, rd, imm & 0xFFF));
    }

    if (strcmp(tok[0], "j") == 0) {
        if (n != 2) return -1;
        off = cur_off();
        if (emit32(enc_j(0, 0, 0)) != 0) return -1;
        if (off >= g_tsz) return -1;
        g_text[off] = ((g_text[off] & 255) & -128) | 0x40;
        rel_add = 0;
        parse_sym_add(tok[1], sym, 128, &rel_add, &ok);
        if (!ok) return -1;
        return add_reloc_ex(S32O_REL_JAL, off, sym, rel_add);
    }

    if (strcmp(tok[0], "jr") == 0) {
        if (n != 2) return -1;
        rs1 = parse_reg(tok[1]);
        if (rs1 < 0) return -1;
        return emit32(enc_i(0x41, 0, rs1, 0));
    }

    if (strcmp(tok[0], "ret") == 0) { return emit32(enc_i(0x41, 0, 31, 0)); }
    if (strcmp(tok[0], "assert_eq") == 0) {
        if (n != 3) return -1;
        rs1 = parse_reg(tok[1]); rs2 = parse_reg(tok[2]);
        if (rs1 < 0 || rs2 < 0) return -1;
        return emit32(enc_r(0x3F, 0, rs1, rs2));
    }

    if (strcmp(tok[0], "fadd.s") == 0 || strcmp(tok[0], "fsub.s") == 0 ||
        strcmp(tok[0], "fmul.s") == 0 || strcmp(tok[0], "fdiv.s") == 0 ||
        strcmp(tok[0], "fsqrt.s") == 0 || strcmp(tok[0], "feq.s") == 0 ||
        strcmp(tok[0], "flt.s") == 0 || strcmp(tok[0], "fle.s") == 0 ||
        strcmp(tok[0], "fcvt.w.s") == 0 || strcmp(tok[0], "fcvt.wu.s") == 0 ||
        strcmp(tok[0], "fcvt.s.w") == 0 || strcmp(tok[0], "fcvt.s.wu") == 0 ||
        strcmp(tok[0], "fneg.s") == 0 || strcmp(tok[0], "fabs.s") == 0 ||
        strcmp(tok[0], "fadd.d") == 0 || strcmp(tok[0], "fsub.d") == 0 ||
        strcmp(tok[0], "fmul.d") == 0 || strcmp(tok[0], "fdiv.d") == 0 ||
        strcmp(tok[0], "fsqrt.d") == 0 || strcmp(tok[0], "feq.d") == 0 ||
        strcmp(tok[0], "flt.d") == 0 || strcmp(tok[0], "fle.d") == 0 ||
        strcmp(tok[0], "fcvt.w.d") == 0 || strcmp(tok[0], "fcvt.wu.d") == 0 ||
        strcmp(tok[0], "fcvt.d.w") == 0 || strcmp(tok[0], "fcvt.d.wu") == 0 ||
        strcmp(tok[0], "fcvt.d.s") == 0 || strcmp(tok[0], "fcvt.s.d") == 0 ||
        strcmp(tok[0], "fneg.d") == 0 || strcmp(tok[0], "fabs.d") == 0 ||
        strcmp(tok[0], "fcvt.l.s") == 0 || strcmp(tok[0], "fcvt.lu.s") == 0 ||
        strcmp(tok[0], "fcvt.s.l") == 0 || strcmp(tok[0], "fcvt.s.lu") == 0 ||
        strcmp(tok[0], "fcvt.l.d") == 0 || strcmp(tok[0], "fcvt.lu.d") == 0 ||
        strcmp(tok[0], "fcvt.d.l") == 0 || strcmp(tok[0], "fcvt.d.lu") == 0) {
        rs2 = 0;
        if (n != 3 && n != 4) return -1;
        rd = parse_reg(tok[1]); rs1 = parse_reg(tok[2]);
        if (rd < 0 || rs1 < 0) return -1;
        if (n == 4) {
            rs2 = parse_reg(tok[3]);
            if (rs2 < 0) return -1;
        }
        if (strcmp(tok[0], "fadd.s") == 0) op = 0x53;
        else if (strcmp(tok[0], "fsub.s") == 0) op = 0x54;
        else if (strcmp(tok[0], "fmul.s") == 0) op = 0x55;
        else if (strcmp(tok[0], "fdiv.s") == 0) op = 0x56;
        else if (strcmp(tok[0], "fsqrt.s") == 0) op = 0x57;
        else if (strcmp(tok[0], "feq.s") == 0) op = 0x58;
        else if (strcmp(tok[0], "flt.s") == 0) op = 0x59;
        else if (strcmp(tok[0], "fle.s") == 0) op = 0x5A;
        else if (strcmp(tok[0], "fcvt.w.s") == 0) op = 0x5B;
        else if (strcmp(tok[0], "fcvt.wu.s") == 0) op = 0x5C;
        else if (strcmp(tok[0], "fcvt.s.w") == 0) op = 0x5D;
        else if (strcmp(tok[0], "fcvt.s.wu") == 0) op = 0x5E;
        else if (strcmp(tok[0], "fneg.s") == 0) op = 0x5F;
        else if (strcmp(tok[0], "fabs.s") == 0) op = 0x60;
        else if (strcmp(tok[0], "fadd.d") == 0) op = 0x61;
        else if (strcmp(tok[0], "fsub.d") == 0) op = 0x62;
        else if (strcmp(tok[0], "fmul.d") == 0) op = 0x63;
        else if (strcmp(tok[0], "fdiv.d") == 0) op = 0x64;
        else if (strcmp(tok[0], "fsqrt.d") == 0) op = 0x65;
        else if (strcmp(tok[0], "feq.d") == 0) op = 0x66;
        else if (strcmp(tok[0], "flt.d") == 0) op = 0x67;
        else if (strcmp(tok[0], "fle.d") == 0) op = 0x68;
        else if (strcmp(tok[0], "fcvt.w.d") == 0) op = 0x69;
        else if (strcmp(tok[0], "fcvt.wu.d") == 0) op = 0x6A;
        else if (strcmp(tok[0], "fcvt.d.w") == 0) op = 0x6B;
        else if (strcmp(tok[0], "fcvt.d.wu") == 0) op = 0x6C;
        else if (strcmp(tok[0], "fcvt.d.s") == 0) op = 0x6D;
        else if (strcmp(tok[0], "fcvt.s.d") == 0) op = 0x6E;
        else if (strcmp(tok[0], "fneg.d") == 0) op = 0x6F;
        else if (strcmp(tok[0], "fabs.d") == 0) op = 0x70;
        else if (strcmp(tok[0], "fcvt.l.s") == 0) op = 0x71;
        else if (strcmp(tok[0], "fcvt.lu.s") == 0) op = 0x72;
        else if (strcmp(tok[0], "fcvt.s.l") == 0) op = 0x73;
        else if (strcmp(tok[0], "fcvt.s.lu") == 0) op = 0x74;
        else if (strcmp(tok[0], "fcvt.l.d") == 0) op = 0x75;
        else if (strcmp(tok[0], "fcvt.lu.d") == 0) op = 0x76;
        else if (strcmp(tok[0], "fcvt.d.l") == 0) op = 0x77;
        else op = 0x78;
        /* an operation of two sources needs both: fadd.s r2, r3 is not fadd.s r2, r3, r0 */
        if (n != 4 && ((op >= 0x53 && op <= 0x56) || (op >= 0x58 && op <= 0x5A) ||
                       (op >= 0x61 && op <= 0x64) || (op >= 0x66 && op <= 0x68))) {
            fputs("s32-as: a floating-point operation of two sources takes 3 operands\n", stderr);
            return -1;
        }
        if (pair_bad(op, rd, rs1, rs2)) return -1;
        return emit32(enc_r(op, rd, rs1, rs2));
    }

    return -1;
}

int s_add(char *s) {
    int off;
    int n;
    off = g_ssz;
    n = strlen(s) + 1;
    g_str = sv_grow(g_str, &g_str_cap, g_ssz + n, 1, "the string table");
    memcpy(g_str + g_ssz, s, n);
    g_ssz = g_ssz + n;
    return off;
}

void w16(int v) {
    fputc(v & 255, g_out);
    fputc((v >> 8) & 255, g_out);
}

void w32(int v) {
    fputc(v & 255, g_out);
    fputc((v >> 8) & 255, g_out);
    fputc((v >> 16) & 255, g_out);
    fputc((v >> 24) & 255, g_out);
}

/* Append label i to the symbol table; -1 when its name will not fit. */
static int add_sym(int i, int sec, int bind) {
    grow_sym(g_nsym + 1);
    g_sym_lbl[g_nsym] = i;
    g_sym_name[g_nsym] = s_add(g_lbl_name_pool + g_lbl_name_off[i]);
    if (g_sym_name[g_nsym] < 0) return -1;
    if (g_lbl_defd[i]) g_sym_val[g_nsym] = g_lbl_val[i];
    else g_sym_val[g_nsym] = 0;
    if (bind == S32O_BIND_COMMON) {
        g_sym_val[g_nsym] = g_lbl_comm_al[i];
        g_sym_size[g_nsym] = g_lbl_comm_sz[i];
    }
    g_sym_sec[g_nsym] = sec;
    g_sym_bind[g_nsym] = bind;
    g_lbl_to_sym[i] = g_nsym;
    g_nsym = g_nsym + 1;
    return 0;
}

int sec_has_label(int sec)
{
    int i;
    for (i = 0; i < g_nlbl; i = i + 1)
        if (g_lbl_defd[i] && !g_lbl_abs[i] && g_lbl_sec[i] == sec) return 1;
    return 0;
}

int build_syms(int text_idx, int rodata_idx, int data_idx, int init_array_idx, int bss_idx) {
    int i;
    char *name;
    int sec;
    int bind;
    g_nsym = 0;
    for (i = 0; i < g_nlbl; i = i + 1) g_lbl_to_sym[i] = -1;
    for (i = 0; i < g_nlbl; i = i + 1) {
        name = g_lbl_name_pool + g_lbl_name_off[i];
        sec = 0;
        if (g_lbl_defd[i]) {
            if (g_lbl_sec[i] == SEC_TEXT) sec = text_idx;
            else if (g_lbl_sec[i] == SEC_RODATA) sec = rodata_idx;
            else if (g_lbl_sec[i] == SEC_DATA) sec = data_idx;
            else if (g_lbl_sec[i] == SEC_INIT_ARRAY) sec = init_array_idx;
            else sec = bss_idx;
        }
        if (!(g_lbl_glob[i] || g_lbl_refd[i])) continue;
        if (g_lbl_glob[i]) bind = S32O_BIND_GLOBAL;
        else bind = S32O_BIND_LOCAL;
        if (!g_lbl_defd[i]) {
            bind = S32O_BIND_GLOBAL;
            if (g_lbl_comm_al[i] > 0) bind = S32O_BIND_COMMON;
        }
        if (add_sym(i, sec, bind) < 0) return -1;
    }
    /* Every other name this file defines, LOCAL, so that a map or a
     * profile can name a static function or table.  The list the host
     * assembler keeps too: not .L* or numeric labels, not a .set value,
     * not a label in a section that is not written. */
    for (i = 0; i < g_nlbl; i = i + 1) {
        if (g_lbl_to_sym[i] >= 0 || !g_lbl_defd[i] || g_lbl_abs[i]) continue;
        name = g_lbl_name_pool + g_lbl_name_off[i];
        if (name[0] == '.' || (name[0] >= '0' && name[0] <= '9')) continue;
        if (g_lbl_sec[i] == SEC_TEXT) sec = text_idx;
        else if (g_lbl_sec[i] == SEC_RODATA) sec = rodata_idx;
        else if (g_lbl_sec[i] == SEC_DATA) sec = data_idx;
        else if (g_lbl_sec[i] == SEC_INIT_ARRAY) sec = init_array_idx;
        else sec = bss_idx;
        if (sec == 0) continue;
        if (add_sym(i, sec, S32O_BIND_LOCAL) < 0) return -1;
    }
    return 0;
}

/* Branch relaxation: a bcond reaches only +/-4096 bytes. When a local
 * text-to-text branch is further away than that, invert the condition
 * (the opcode pairs 0x48/0x49, 0x4A/0x4B, 0x4C/0x4D differ in bit 0)
 * and hop over an inserted `jal r0, target` (+/-1MB reach):
 *
 *     beq  rs1, rs2, far    ->    bne  rs1, rs2, .+8
 *                                 jal  r0, far
 *
 * This is the one pass that rewrites code instead of encoding it
 * verbatim. The inserted word shifts every later text offset, which can
 * push other branches out of range, so iterate to a fixed point (each
 * branch relaxes at most once, so it terminates). Branches to undefined
 * symbols keep their reloc and are range-checked by the linker. */
int relax_text_branches() {
    int changed;
    int i;
    int j;
    int li;
    int off;
    int ins;
    int disp;
    int inst;
    int rs1;
    int rs2;
    int op;

    changed = 1;
    while (changed) {
        changed = 0;
        for (i = 0; i < g_nrel; i = i + 1) {
            if (g_rel_sec[i] != SEC_TEXT) continue;
            if (g_rel_typ[i] != S32O_REL_BRANCH) continue;
            li = g_rel_sym[i];
            if (li >= g_nlbl) continue;
            if (!g_lbl_defd[li]) continue;
            if (g_lbl_abs[li]) continue;
            if (g_lbl_sec[li] != SEC_TEXT) continue;
            off = g_rel_off[i];
            disp = g_lbl_val[li] + g_rel_add[i] - off - 4;
            if (disp >= -4096 && disp <= 4094) continue;

            /* Alignment padding stronger than one word is already
             * materialized; a 4-byte insertion below it would break it. */
            if (g_text_has_strict_align && off + 4 <= g_text_strict_align_max) {
                fputs("s32-as: cannot relax branch below .align > 4 in .text: ", stderr);
                fputs(g_lbl_name_pool + g_lbl_name_off[li], stderr);
                fputc(10, stderr);
                return -1;
            }
            g_text = sv_grow(g_text, &g_text_cap, g_tsz + 4, 1, "text");

            /* open a 4-byte slot right after the branch */
            ins = off + 4;
            j = g_tsz;
            while (j > ins) {
                j = j - 1;
                g_text[j + 4] = g_text[j];
            }
            g_tsz = g_tsz + 4;

            /* invert the condition; hop over the new jal (target PC+8,
             * encoded relative to PC+4) */
            inst = rd32(g_text + off);
            rs1 = (inst >> 15) & 31;
            rs2 = (inst >> 20) & 31;
            op = (inst & 127) ^ 1;
            wr32(g_text + off, enc_b(0, rs1, rs2, 4) | op);
            wr32(g_text + ins, enc_j(0x40, 0, 0));

            /* the branch's reloc now describes the jal */
            g_rel_typ[i] = S32O_REL_JAL;
            g_rel_off[i] = ins;

            /* shift text labels and fixups at or past the slot
             * (.equ/.set constants are not addresses) */
            for (j = 0; j < g_nlbl; j = j + 1) {
                if (g_lbl_defd[j] && !g_lbl_abs[j] &&
                    g_lbl_sec[j] == SEC_TEXT && g_lbl_val[j] >= ins)
                    g_lbl_val[j] = g_lbl_val[j] + 4;
            }
            for (j = 0; j < g_nrel; j = j + 1) {
                if (j != i && g_rel_sec[j] == SEC_TEXT && g_rel_off[j] >= ins)
                    g_rel_off[j] = g_rel_off[j] + 4;
            }
            for (j = 0; j < g_ndiff; j = j + 1) {
                if (g_diff_sec[j] == SEC_TEXT && g_diff_off[j] >= ins)
                    g_diff_off[j] = g_diff_off[j] + 4;
            }
            changed = 1;
        }
    }
    return 0;
}

int resolve_local_text_relocs() {
    int i;
    int out;
    int li;
    int typ;
    int off;
    int keep;
    int target;
    int disp;
    int inst;
    int patched;
    int rs1;
    int rs2;
    int rd;

    out = 0;
    for (i = 0; i < g_nrel; i = i + 1) {
        li = g_rel_sym[i];
        typ = g_rel_typ[i];
        off = g_rel_off[i];
        keep = 1;

        if (g_rel_sec[i] == SEC_TEXT &&
            (typ == S32O_REL_BRANCH || typ == S32O_REL_JAL) &&
            li < g_nlbl &&
            g_lbl_defd[li] &&
            g_lbl_sec[li] == SEC_TEXT) {
            target = g_lbl_val[li] + g_rel_add[i];
            disp = target - off;

            if (off + 4 > g_tsz) return -1;
            if ((off & 3) != 0) return -1;

            if (typ == S32O_REL_BRANCH) {
                inst = rd32(g_text + off);
                rs1 = (inst >> 15) & 31;
                rs2 = (inst >> 20) & 31;
                disp = disp - 4;
                /* Conditional branches reach only +/-4096 bytes.  A
                 * silent overflow here assembled WILD branches (the
                 * host slow32asm has always range-checked; this
                 * assembler let a 60KB function jump garbage). */
                if (disp < -4096 || disp > 4094) {
                    fputs("s32-as: branch offset out of range (+/-4096): ", stderr);
                    fputs(g_lbl_name_pool + g_lbl_name_off[li], stderr);
                    fputc(10, stderr);
                    return -1;
                }
                patched = enc_b(0, rs1, rs2, disp);
                patched = patched | (inst & 0x7F);
                wr32(g_text + off, patched);
            } else {
                inst = rd32(g_text + off);
                rd = (inst >> 7) & 31;
                if (disp < -1048576 || disp > 1048574) {
                    fputs("s32-as: jal offset out of range (+/-1MB): ", stderr);
                    fputs(g_lbl_name_pool + g_lbl_name_off[li], stderr);
                    fputc(10, stderr);
                    return -1;
                }
                patched = enc_j(0, rd, disp);
                patched = patched | (inst & 0xFFF);
                wr32(g_text + off, patched);
            }
            keep = 0;
        }

        if (keep) {
            if (out != i) {
                g_rel_sec[out] = g_rel_sec[i];
                g_rel_off[out] = g_rel_off[i];
                g_rel_typ[out] = g_rel_typ[i];
                g_rel_sym[out] = g_rel_sym[i];
                g_rel_add[out] = g_rel_add[i];
            }
            out = out + 1;
        }
    }
    g_nrel = out;

    for (i = 0; i < g_nlbl; i = i + 1) g_lbl_refd[i] = 0;
    for (i = 0; i < g_nrel; i = i + 1) {
        li = g_rel_sym[i];
        if (li < g_nlbl) g_lbl_refd[li] = 1;
    }
    return 0;
}

int resolve_diff_fixups() {
    int i;
    int li_plus;
    int li_minus;
    int sec;
    int off;
    int val;
    int hi;

    for (i = 0; i < g_ndiff; i = i + 1) {
        li_plus = g_diff_plus[i];
        li_minus = g_diff_minus[i];
        if (li_plus >= g_nlbl || li_minus >= g_nlbl) return -1;
        if (!g_lbl_defd[li_plus] || !g_lbl_defd[li_minus]) return -1;
        if (g_lbl_sec[li_plus] != g_lbl_sec[li_minus]) return -1;

        sec = g_diff_sec[i];
        off = g_diff_off[i];
        val = (g_lbl_val[li_plus] - g_lbl_val[li_minus]) + g_diff_add[i];

        if (sec == SEC_TEXT) {
            if (off < 0 || off + 4 > g_tsz) return -1;
            wr32(g_text + off, val);
            if (g_diff_wide[i]) {
                if (off + 8 > g_tsz) return -1;
                if (val < 0) hi = -1;
                else hi = 0;
                wr32(g_text + off + 4, hi);
            }
        } else if (sec == SEC_RODATA) {
            if (off < 0 || off + 4 > g_rsz) return -1;
            wr32(g_rodata + off, val);
            if (g_diff_wide[i]) {
                if (off + 8 > g_rsz) return -1;
                if (val < 0) hi = -1;
                else hi = 0;
                wr32(g_rodata + off + 4, hi);
            }
        } else if (sec == SEC_DATA) {
            if (off < 0 || off + 4 > g_dsz) return -1;
            wr32(g_data + off, val);
            if (g_diff_wide[i]) {
                if (off + 8 > g_dsz) return -1;
                if (val < 0) hi = -1;
                else hi = 0;
                wr32(g_data + off + 4, hi);
            }
        } else if (sec == SEC_INIT_ARRAY) {
            if (off < 0 || off + 4 > g_isz) return -1;
            wr32(g_init_array + off, val);
            if (g_diff_wide[i]) {
                if (off + 8 > g_isz) return -1;
                if (val < 0) hi = -1;
                else hi = 0;
                wr32(g_init_array + off + 4, hi);
            }
        } else {
            return -1;
        }
    }
    return 0;
}

int write_obj(char *out) {
    int nsec;
    int text_idx;
    int rodata_idx;
    int data_idx;
    int init_array_idx;
    int bss_idx;
    int text_rel;
    int rodata_rel;
    int data_rel;
    int init_array_rel;
    int bss_rel;
    int i;
    int off;
    int text_name;
    int rodata_name;
    int data_name;
    int init_array_name;
    int bss_name;
    int sec_off;
    int sym_off;
    int rel_off;
    int str_off;
    int text_rel_off;
    int rodata_rel_off;
    int data_rel_off;
    int init_array_rel_off;
    int bss_rel_off;
    int text_data_off;
    int rodata_data_off;
    int data_data_off;
    int init_array_data_off;
    int v;

    nsec = 0;
    text_idx = 0;
    rodata_idx = 0;
    data_idx = 0;
    init_array_idx = 0;
    bss_idx = 0;
    text_rel = 0;
    rodata_rel = 0;
    data_rel = 0;
    init_array_rel = 0;
    bss_rel = 0;
    text_name = 0;
    rodata_name = 0;
    data_name = 0;
    init_array_name = 0;
    bss_name = 0;
    text_rel_off = 0;
    rodata_rel_off = 0;
    data_rel_off = 0;
    init_array_rel_off = 0;
    bss_rel_off = 0;
    text_data_off = 0;
    rodata_data_off = 0;
    data_data_off = 0;
    init_array_data_off = 0;

    /* A section exists if it has bytes, or a label in it: a zero-sized object has
     * an address, and with no section its symbol would come out undefined. */
    if (g_tsz || sec_has_label(SEC_TEXT)) { nsec = nsec + 1; text_idx = nsec; }
    if (g_rsz || sec_has_label(SEC_RODATA)) { nsec = nsec + 1; rodata_idx = nsec; }
    if (g_dsz || sec_has_label(SEC_DATA)) { nsec = nsec + 1; data_idx = nsec; }
    if (g_isz || sec_has_label(SEC_INIT_ARRAY)) { nsec = nsec + 1; init_array_idx = nsec; }
    if (g_bsz || sec_has_label(SEC_BSS)) { nsec = nsec + 1; bss_idx = nsec; }

    for (i = 0; i < g_nrel; i = i + 1) {
        if (g_rel_sec[i] == SEC_TEXT) text_rel = text_rel + 1;
        else if (g_rel_sec[i] == SEC_RODATA) rodata_rel = rodata_rel + 1;
        else if (g_rel_sec[i] == SEC_DATA) data_rel = data_rel + 1;
        else if (g_rel_sec[i] == SEC_INIT_ARRAY) init_array_rel = init_array_rel + 1;
        else bss_rel = bss_rel + 1;
    }

    g_ssz = 0;
    g_str = sv_grow(g_str, &g_str_cap, 1, 1, "the string table");
    g_str[g_ssz] = 0;
    g_ssz = g_ssz + 1;
    if (text_idx) text_name = s_add(".text");
    if (rodata_idx) rodata_name = s_add(".rodata");
    if (data_idx) data_name = s_add(".data");
    if (init_array_idx) init_array_name = s_add(".init_array");
    if (bss_idx) bss_name = s_add(".bss");
    if ((text_idx && text_name < 0) ||
        (rodata_idx && rodata_name < 0) ||
        (data_idx && data_name < 0) ||
        (init_array_idx && init_array_name < 0) ||
        (bss_idx && bss_name < 0)) {
        return -1;
    }

    if (build_syms(text_idx, rodata_idx, data_idx, init_array_idx, bss_idx) != 0) return -1;

    sec_off = SIZEOF_S32O_HEADER;
    sym_off = sec_off + nsec * SIZEOF_S32O_SECTION;
    rel_off = sym_off + g_nsym * SIZEOF_S32O_SYMBOL;
    off = rel_off;
    if (text_rel) { text_rel_off = off; off = off + text_rel * SIZEOF_S32O_RELOC; }
    if (rodata_rel) { rodata_rel_off = off; off = off + rodata_rel * SIZEOF_S32O_RELOC; }
    if (data_rel) { data_rel_off = off; off = off + data_rel * SIZEOF_S32O_RELOC; }
    if (init_array_rel) { init_array_rel_off = off; off = off + init_array_rel * SIZEOF_S32O_RELOC; }
    if (bss_rel) { bss_rel_off = off; off = off + bss_rel * SIZEOF_S32O_RELOC; }
    str_off = off;
    off = off + g_ssz;
    off = (off + 3) & -4;
    if (g_tsz) { text_data_off = off; off = off + g_tsz; }
    if (g_rsz) { rodata_data_off = off; off = off + g_rsz; }
    if (g_dsz) { data_data_off = off; off = off + g_dsz; }
    if (g_isz) { init_array_data_off = off; off = off + g_isz; }

    g_out = fopen(out, "wb");
    if (!g_out) return -1;

    v = S32O_MAGIC; w32(v);
    w16(1);
    fputc(S32_ENDIAN_LITTLE, g_out);
    fputc(S32_MACHINE_SLOW32, g_out);
    v = 0; w32(v);
    v = nsec; w32(v);
    v = sec_off; w32(v);
    v = g_nsym; w32(v);
    v = sym_off; w32(v);
    v = str_off; w32(v);
    v = g_ssz; w32(v);
    v = 0; w32(v);

    if (text_idx) {
        v = text_name; w32(v);
        v = S32_SEC_CODE; w32(v);
        v = S32_SEC_FLAG_EXEC | S32_SEC_FLAG_READ | S32_SEC_FLAG_ALLOC; w32(v);
        v = g_tsz; w32(v);
        v = text_data_off; w32(v);
        v = sec_align(SEC_TEXT); w32(v);
        v = text_rel; w32(v);
        v = text_rel_off; w32(v);
    }
    if (rodata_idx) {
        v = rodata_name; w32(v);
        v = S32_SEC_RODATA; w32(v);
        v = S32_SEC_FLAG_READ | S32_SEC_FLAG_ALLOC; w32(v);
        v = g_rsz; w32(v);
        v = rodata_data_off; w32(v);
        v = sec_align(SEC_RODATA); w32(v);
        v = rodata_rel; w32(v);
        v = rodata_rel_off; w32(v);
    }
    if (data_idx) {
        v = data_name; w32(v);
        v = S32_SEC_DATA; w32(v);
        v = S32_SEC_FLAG_WRITE | S32_SEC_FLAG_READ | S32_SEC_FLAG_ALLOC; w32(v);
        v = g_dsz; w32(v);
        v = data_data_off; w32(v);
        v = sec_align(SEC_DATA); w32(v);
        v = data_rel; w32(v);
        v = data_rel_off; w32(v);
    }
    if (init_array_idx) {
        v = init_array_name; w32(v);
        v = S32_SEC_DATA; w32(v);
        v = S32_SEC_FLAG_WRITE | S32_SEC_FLAG_READ | S32_SEC_FLAG_ALLOC; w32(v);
        v = g_isz; w32(v);
        v = init_array_data_off; w32(v);
        v = sec_align(SEC_INIT_ARRAY); w32(v);
        v = init_array_rel; w32(v);
        v = init_array_rel_off; w32(v);
    }
    if (bss_idx) {
        v = bss_name; w32(v);
        v = S32_SEC_BSS; w32(v);
        v = S32_SEC_FLAG_WRITE | S32_SEC_FLAG_READ | S32_SEC_FLAG_ALLOC; w32(v);
        v = g_bsz; w32(v);
        v = 0; w32(v);
        v = sec_align(SEC_BSS); w32(v);
        v = bss_rel; w32(v);
        v = bss_rel_off; w32(v);
    }

    for (i = 0; i < g_nsym; i = i + 1) {
        v = g_sym_name[i]; w32(v);
        v = g_sym_val[i]; w32(v);
        w16(g_sym_sec[i]);
        fputc(S32O_SYM_NOTYPE, g_out);
        fputc(g_sym_bind[i], g_out);
        v = g_sym_size[i]; w32(v);
    }

    for (i = 0; i < g_nrel; i = i + 1) {
        if (g_rel_sec[i] == SEC_TEXT) {
            v = g_rel_off[i]; w32(v);
            v = g_lbl_to_sym[g_rel_sym[i]]; w32(v);
            v = g_rel_typ[i]; w32(v);
            v = g_rel_add[i]; w32(v);
        }
    }
    for (i = 0; i < g_nrel; i = i + 1) {
        if (g_rel_sec[i] == SEC_RODATA) {
            v = g_rel_off[i]; w32(v);
            v = g_lbl_to_sym[g_rel_sym[i]]; w32(v);
            v = g_rel_typ[i]; w32(v);
            v = g_rel_add[i]; w32(v);
        }
    }
    for (i = 0; i < g_nrel; i = i + 1) {
        if (g_rel_sec[i] == SEC_DATA) {
            v = g_rel_off[i]; w32(v);
            v = g_lbl_to_sym[g_rel_sym[i]]; w32(v);
            v = g_rel_typ[i]; w32(v);
            v = g_rel_add[i]; w32(v);
        }
    }
    for (i = 0; i < g_nrel; i = i + 1) {
        if (g_rel_sec[i] == SEC_INIT_ARRAY) {
            v = g_rel_off[i]; w32(v);
            v = g_lbl_to_sym[g_rel_sym[i]]; w32(v);
            v = g_rel_typ[i]; w32(v);
            v = g_rel_add[i]; w32(v);
        }
    }
    for (i = 0; i < g_nrel; i = i + 1) {
        if (g_rel_sec[i] == SEC_BSS) {
            v = g_rel_off[i]; w32(v);
            v = g_lbl_to_sym[g_rel_sym[i]]; w32(v);
            v = g_rel_typ[i]; w32(v);
            v = g_rel_add[i]; w32(v);
        }
    }

    fwrite(g_str, 1, g_ssz, g_out);
    while ((ftell(g_out) & 3) != 0) fputc(0, g_out);
    if (g_tsz) fwrite(g_text, 1, g_tsz, g_out);
    if (g_rsz) fwrite(g_rodata, 1, g_rsz, g_out);
    if (g_dsz) fwrite(g_data, 1, g_dsz, g_out);
    if (g_isz) fwrite(g_init_array, 1, g_isz, g_out);

    fclose(g_out);
    g_out = 0;
    return 0;
}

/* One whole line of g_in into g_line, however long: 1 if there was one. */
static int read_line(void) {
    int len;
    len = 0;
    if (g_line == 0) {
        g_line_cap = 1024;
        g_line = malloc(g_line_cap);
        if (g_line == 0) { fputs("out of memory\n", stderr); exit(1); }
    }
    while (1) {
        if (fgets(g_line + len, g_line_cap - len, g_in) == 0) return len > 0;
        len = len + strlen(g_line + len);
        if (len > 0 && g_line[len - 1] == '\n') return 1;
        if (len < g_line_cap - 1) return 1;     /* the last line, no newline */
        g_line_cap = g_line_cap * 2;
        g_line = realloc(g_line, g_line_cap);
        if (g_line == 0) { fputs("out of memory\n", stderr); exit(1); }
    }
}

int main(int argc, char **argv) {
    int lno;
    lno = 0;

    if (argc != 3) {
        fputs("Usage: s32-as <input.s> <output.s32o>\n", stderr);
        return 1;
    }

    g_in = fopen(argv[1], "rb");
    if (!g_in) {
        fputs("cannot open input\n", stderr);
        return 1;
    }

    while (read_line()) {
        lno = lno + 1;
        if (handle(g_line) != 0) {
            fputs("assemble error at line ", stderr);
            fprintf(stderr, "%u", lno);
            fputc('\n', stderr);
            fclose(g_in);
            g_in = 0;
            return 1;
        }
    }
    fclose(g_in);
    g_in = 0;

    if (relax_text_branches() != 0) {
        fputs("branch relaxation failed\n", stderr);
        return 1;
    }

    if (resolve_diff_fixups() != 0) {
        fputs("resolve label-diff fixups failed\n", stderr);
        return 1;
    }

    if (resolve_local_text_relocs() != 0) {
        fputs("resolve local text relocations failed\n", stderr);
        return 1;
    }

    if (write_obj(argv[2]) != 0) {
        fputs("write object failed\n", stderr);
        return 1;
    }
    return 0;
}
