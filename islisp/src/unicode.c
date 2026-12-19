/*
 * Characters are Unicode's: a character is a code point, 0 to #x10FFFF
 * less the surrogates, and a string holds its characters as UTF-8.  A
 * string's length and indexes count characters; its bytes are what C
 * sees (names, files, printing).  An ASCII string -- as many characters
 * as bytes -- is indexed directly; another is walked from a cursor kept
 * in the string, so a loop over its characters walks it once.
 *
 * Case and classes come from runtime/utf/wctype_tables.h, the tables
 * runtime/utf/gen-wctype.py draws from the Unicode data libutf is built
 * from (Unicode 16): the same on the host, under clang and under stage08,
 * whatever the C library at hand has.
 */
#include "isl.h"
#include <string.h>
#include <stdlib.h>
#include "../../runtime/utf/wctype_tables.h"

/* ---------- UTF-8 ---------- */

int char_valid(long c) { return c >= 0 && c <= 0x10FFFF && !(c >= 0xD800 && c <= 0xDFFF); }

int utf8_put(char *b, int c) {
    if (c < 0x80) { b[0] = (char)c; return 1; }
    if (c < 0x800) { b[0] = (char)(0xC0 | (c >> 6)); b[1] = (char)(0x80 | (c & 0x3F)); return 2; }
    if (c < 0x10000) {
        b[0] = (char)(0xE0 | (c >> 12)); b[1] = (char)(0x80 | ((c >> 6) & 0x3F));
        b[2] = (char)(0x80 | (c & 0x3F)); return 3;
    }
    b[0] = (char)(0xF0 | (c >> 18)); b[1] = (char)(0x80 | ((c >> 12) & 0x3F));
    b[2] = (char)(0x80 | ((c >> 6) & 0x3F)); b[3] = (char)(0x80 | (c & 0x3F)); return 4;
}

/* The bytes a character takes, from its first byte; 0 if no character
 * starts with it. */
int utf8_lead(int b) {
    if (b < 0x80) return 1;
    if (b < 0xC2) return 0;
    if (b < 0xE0) return 2;
    if (b < 0xF0) return 3;
    if (b < 0xF5) return 4;
    return 0;
}

/* One character from p[0..n): its length in bytes, the character in *c;
 * 0 if the bytes are not one well-formed character. */
int utf8_get(const char *p, long n, int *c) {
    const unsigned char *u = (const unsigned char *)p;
    int k, i, v;
    if (n <= 0) return 0;
    k = utf8_lead(u[0]);
    if (k == 0 || k > n) return 0;
    if (k == 1) { *c = u[0]; return 1; }
    v = u[0] & (0x7F >> k);
    for (i = 1; i < k; i++) {
        if ((u[i] & 0xC0) != 0x80) return 0;
        v = (v << 6) | (u[i] & 0x3F);
    }
    /* the shortest form only, and no surrogates */
    if ((k == 3 && v < 0x800) || (k == 4 && (v < 0x10000 || v > 0x10FFFF)) || (v >= 0xD800 && v <= 0xDFFF)) return 0;
    *c = v;
    return k;
}

/* Bytes from outside -- a source file, a line read, an argument -- made
 * a string.  A byte that begins no well-formed character is read as the
 * character with its code, as Latin-1 has it, so the string holds UTF-8
 * whatever came in. */
val mk_string_utf8(const char *s, long n) {
    long i = 0, out = 0;
    int c, k;
    val v;
    char *d;
    for (i = 0; i < n; i += k) {
        k = utf8_get(s + i, n - i, &c);
        if (k == 0) { k = 1; out += 2; } else out += k;
    }
    if (out == n) return mk_string(s, n);
    v = mk_string_uninit(out);
    d = STR(v)->data;
    for (i = 0; i < n; i += k) {
        k = utf8_get(s + i, n - i, &c);
        if (k == 0) { k = 1; d += utf8_put(d, (unsigned char)s[i]); }
        else { memcpy(d, s + i, (size_t)k); d += k; }
    }
    return v;
}

/* ---------- case and classes ---------- */

static unsigned uni_classes(int c) {
    unsigned lo = 0, hi = sizeof __s32_wc_runs / sizeof __s32_wc_runs[0];
    if (c < 0 || c >= 0x110000) return 0;
    while (hi - lo > 1) {
        unsigned mid = (lo + hi) / 2;
        if ((__s32_wc_runs[mid] >> 11) <= (unsigned)c) lo = mid;
        else hi = mid;
    }
    return __s32_wc_runs[lo] & 0x7FF;
}

static int uni_map(int c, const struct __s32_wcmap *m, unsigned n) {
    unsigned lo = 0, hi = n;
    if (c < 0 || c >= 0x110000) return c;
    while (lo < hi) {
        unsigned mid = (lo + hi) / 2;
        if (m[mid].hi < (unsigned)c) lo = mid + 1;
        else hi = mid;
    }
    if (lo < n && m[lo].lo <= (unsigned)c && ((unsigned)c - m[lo].lo) % (unsigned)m[lo].stride == 0)
        return c + m[lo].delta;
    return c;
}

int uni_upcase(int c) {
    if (c < 0x80) return c >= 'a' && c <= 'z' ? c - 32 : c;
    return uni_map(c, __s32_wc_toupper, sizeof __s32_wc_toupper / sizeof __s32_wc_toupper[0]);
}
int uni_downcase(int c) {
    if (c < 0x80) return c >= 'A' && c <= 'Z' ? c + 32 : c;
    return uni_map(c, __s32_wc_tolower, sizeof __s32_wc_tolower / sizeof __s32_wc_tolower[0]);
}
/* A character that shows: neither a control, a space, nor unassigned */
int uni_graphic(int c) { return (uni_classes(c) & __S32_WC_GRAPH) != 0; }

/* The character the reader makes of c in a symbol's name written
 * without bars: c in the neutral case (§18.1.2). */
int uni_fold(int c) { return sym_upper_neutral ? uni_upcase(c) : uni_downcase(c); }

/* ---------- strings by character ---------- */

long str_nchars(val s) {
    string_t *t = STR(s);
    if (t->nch < 0) {
        long i, n = 0;
        for (i = 0; i < t->len; i++) if (((unsigned char)t->data[i] & 0xC0) != 0x80) n++;
        t->nch = n;
    }
    return t->nch;
}

/* The byte at which character i (0 <= i <= length) starts */
long str_offset(val s, long i) {
    string_t *t = STR(s);
    long c, b;
    if (str_nchars(s) == t->len) return i;
    if (i >= t->nch) return t->len;
    if (t->cc <= i) { c = t->cc; b = t->cb; } else { c = 0; b = 0; }
    while (c < i) {
        b++;
        while (b < t->len && ((unsigned char)t->data[b] & 0xC0) == 0x80) b++;
        c++;
    }
    t->cc = c; t->cb = b;
    return b;
}

int str_ref(val s, long i) {
    string_t *t = STR(s);
    long b = str_offset(s, i);
    int c;
    if (utf8_get(t->data + b, t->len - b, &c) == 0) c = (unsigned char)t->data[b];
    return c;
}

/* Character i made c; the string's bytes move when the two differ in
 * length. */
void str_set(val s, long i, int c) {
    string_t *t = STR(s);
    long b = str_offset(s, i);
    int old, k, nk;
    char enc[4];
    k = utf8_get(t->data + b, t->len - b, &old);
    if (k == 0) k = 1;
    nk = utf8_put(enc, c);
    if (nk != k) {
        long nlen = t->len - k + nk;
        char *d = malloc((size_t)nlen + 1);
        if (!d) isl_error("<storage-exhausted>", NULL);
        memcpy(d, t->data, (size_t)b);
        memcpy(d + b + nk, t->data + b + k, (size_t)(t->len - b - k));
        d[nlen] = 0;
        if (t->data != t->inl) free(t->data);
        t->data = d;
        t->len = nlen;
    }
    memcpy(t->data + b, enc, (size_t)nk);
}

/* A string of n characters c */
val mk_string_fill(long n, int c) {
    char enc[4];
    int k = utf8_put(enc, c);
    long i;
    val s = mk_string_uninit(n * k);
    if (k == 1) memset(STR(s)->data, c, (size_t)n);
    else for (i = 0; i < n; i++) memcpy(STR(s)->data + i * k, enc, (size_t)k);
    STR(s)->nch = n;
    return s;
}

/* Characters [from, to) as a new string */
val str_sub(val s, long from, long to) {
    long b1, b2;
    val r;
    long sp = gc_sp;
    gc_push(s);
    b1 = str_offset(s, from);
    b2 = str_offset(s, to);
    r = mk_string(STR(s)->data + b1, b2 - b1);
    gc_sp = sp;
    return r;
}

/* The character index of byte offset b */
long str_char_at(val s, long b) {
    long i, n = 0;
    if (str_nchars(s) == STR(s)->len) return b;
    for (i = 0; i < b; i++) if (((unsigned char)STR(s)->data[i] & 0xC0) != 0x80) n++;
    return n;
}
