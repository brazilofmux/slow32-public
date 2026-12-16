/* PRINT USING: a format's text and fields, and a value in a field.
 *
 * The rules are QBasic 1.1's, taken from what it prints for some 50
 * formats against 30 values (tests/using.bas holds a sample):
 *
 * - a value's field is the next one, the text before it written first,
 *   the format from its start again when it is used up; the text after
 *   it, up to the next field, is written at once;
 * - a number is its 16 significant digits (a SINGLE's value as a
 *   DOUBLE), rounded half up to the field's places;
 * - a sign stands just before the number or its $, and takes a place of
 *   the field; a 0 before the point is written if there is room for it;
 * - a number too wide is written whole after a %, or, with more than
 *   four characters too many, in the exponent form after a %.
 *
 * Where QBasic's own answer is garbled it is not copied: the exponent of
 * a number so written (it has 100000 in "#" as %1E+00).
 */
#include "eval.h"
#include "error.h"
#include "value.h"
#include <string.h>

#define FIELD_MAX 24        /* a number's field, its exponent aside */
#define DIGITS 16

typedef struct {
    int plus, star, dollar, commas;
    int total;              /* characters before the point */
    int dot, dec;
    int exp;                /* 0, or the exponent's digits: 2 or 3 */
    char trail;             /* 0, '+' or '-' after the number */
} field_t;

/* a numeric field at p: its length, 0 if there is none */
static int num_field(const char *p, field_t *f) {
    const char *start = p;
    memset(f, 0, sizeof *f);
    if (*p == '+') { f->plus = 1; f->total++; p++; }
    if (p[0] == '*' && p[1] == '*') {
        f->star = 1; f->total += 2; p += 2;
        if (*p == '$') { f->dollar = 1; f->total++; p++; }
    } else if (p[0] == '$' && p[1] == '$') {
        f->dollar = 1; f->total += 2; p += 2;
    } else if (!(p[0] == '#' || (p[0] == '.' && p[1] == '#')))
        return 0;
    for (; *p == '#' || *p == ','; p++) {
        if (*p == ',') f->commas = 1;
        f->total++;
    }
    if (*p == '.') {
        f->dot = 1;
        for (p++; *p == '#'; p++) f->dec++;
    }
    if (strncmp(p, "^^^^", 4) == 0) {
        f->exp = 2; p += 4;
        if (*p == '^') { f->exp = 3; p++; }
    }
    if (!f->plus && (*p == '+' || *p == '-')) f->trail = *p++;
    return (int)(p - start);
}

/* a string field at p: its length (0: none), its width (-1 the whole
 * string) */
static int str_field(const char *p, int *width) {
    if (*p == '!') { *width = 1; return 1; }
    if (*p == '&') { *width = -1; return 1; }
    if (*p == '\\') {
        int n = 1;
        while (p[n] == ' ') n++;
        if (p[n] == '\\') { *width = n + 1; return n + 1; }
    }
    return 0;
}

/* a number's digits and the place of its point: 0.d1d2d3... * 10^pt */
typedef struct { char d[DIGITS + 2]; int pt; } dec_t;

static void to_digits(double v, dec_t *x) {
    x->pt = 0;
    if (v != 0.0) x->pt = val_digits(v, DIGITS, x->d);
    else memset(x->d, '0', DIGITS), x->d[DIGITS] = '\0';
}

/* only the first n digits (n may be negative), rounded half up */
static void round_digits(dec_t *x, int n) {
    int up, i;
    if (n >= DIGITS) return;
    up = n >= 0 && x->d[n] >= '5';
    for (i = n < 0 ? 0 : n; i < DIGITS; i++) x->d[i] = '0';
    if (!up) return;
    for (i = n - 1; i >= 0; i--) {
        if (x->d[i] != '9') { x->d[i]++; return; }
        x->d[i] = '0';
    }
    x->d[0] = '1';          /* 9.99 to 10.0 */
    x->pt++;
}

static char digit(const dec_t *x, int i) { return i >= 0 && i < DIGITS ? x->d[i] : '0'; }

/* |v|, its sign in neg, letter its exponent's, in the field */
static void put_number(const field_t *f, double v, int neg, char letter) {
    char out[400], *o = out;
    char body[360], *b = body;
    dec_t x;
    int sign = !f->plus && !f->trail && neg;        /* a - that takes a digit's place */
    int w = f->total - f->plus - f->dollar;         /* places for digits */
    int expo = f->exp, whole, len;
    to_digits(v, &x);
    if (!expo) {
        dec_t y = x;
        int n;
        round_digits(&y, y.pt + f->dec);
        n = y.pt > 0 ? y.pt : 0;
        if (f->commas && n > 0) n += (n - 1) / 3;
        if (sign + n > w + 4) { expo = 2; *o++ = '%'; }
        else x = y;
    }
    if (expo) {
        int k = w - (f->plus || f->trail ? 0 : 1);
        if (k < 0) k = 0;
        if (k == 0 && !f->dec) k = 1;
        round_digits(&x, k + f->dec);
        whole = v == 0.0 ? 0 : k;
    } else
        whole = x.pt > 0 ? x.pt : 0;
    if (!f->trail) {
        if (neg) *b++ = '-';
        else if (f->plus) *b++ = '+';
    }
    if (f->dollar) *b++ = '$';
    if (whole == 0) {
        if (b - body < f->total) *b++ = '0';
    } else
        for (int i = 0; i < whole; i++) {
            *b++ = digit(&x, i);
            if (!expo && f->commas && i + 1 < whole && (whole - i - 1) % 3 == 0) *b++ = ',';
        }
    *b = '\0';
    len = (int)(b - body);
    if (len > f->total) *o++ = '%';
    for (int i = len; i < f->total; i++) *o++ = f->star ? '*' : ' ';
    memcpy(o, body, (size_t)len);
    o += len;
    if (f->dot) *o++ = '.';
    for (int i = 0; i < f->dec; i++) {
        int at = expo ? whole + i : x.pt + i;
        *o++ = digit(&x, at);
    }
    if (expo) {
        int e = v == 0.0 ? 0 : x.pt - whole, a = e < 0 ? -e : e;
        *o++ = letter;
        *o++ = e < 0 ? '-' : '+';
        if (expo == 3) { *o++ = (char)('0' + a / 100); a %= 100; *o++ = (char)('0' + a / 10); }
        else *o++ = a > 99 ? '%' : (char)('0' + a / 10);        /* (QBasic's 1D+%3 for 1D+123) */
        *o++ = (char)('0' + a % 10);
    }
    if (f->trail) *o++ = neg ? '-' : f->trail == '+' ? '+' : ' ';
    *o = '\0';
    print_text(out);
}

/* the format's text from here to its next field, or its end */
static void put_text(using_t *u) {
    const char *s = u->fmt->data;
    field_t f;
    int w;
    while (s[u->pos] && !num_field(s + u->pos, &f) && !str_field(s + u->pos, &w)) {
        if (s[u->pos] == '_' && s[u->pos + 1]) u->pos++;
        print_bytes(s + u->pos++, 1);
    }
}

error_t using_begin(using_t *u, const value_t *fmt) {
    if (fmt->type != VAL_STRING || !fmt->sval) return ERR_TYPE_MISMATCH;
    u->fmt = fmt->sval;
    string_ref(u->fmt);
    u->pos = u->fields = 0;
    return ERR_NONE;
}

void using_end(using_t *u) {
    string_unref(u->fmt);
    u->fmt = NULL;
}

/* (v NULL: no items at all, which QBasic has as a value of neither type) */
error_t using_put(using_t *u, const value_t *v) {
    const char *s = u->fmt->data;
    field_t f;
    int n, w;
    put_text(u);
    if (!s[u->pos]) {                       /* the format again */
        if (!u->fields) return ERR_ILLEGAL_FUNCTION_CALL;
        u->pos = 0;
        put_text(u);
    }
    if ((n = num_field(s + u->pos, &f)) != 0) {
        double d;
        if (!v || v->type == VAL_STRING || v->type == VAL_RECORD) return ERR_TYPE_MISMATCH;
        if (f.total + f.dot + f.dec > FIELD_MAX) return ERR_ILLEGAL_FUNCTION_CALL;
        EVAL_CHECK(val_check_range(v));
        EVAL_CHECK(val_to_double(v, &d));
        if (v->type == VAL_SINGLE) d = (float)d;
        put_number(&f, d < 0.0 ? -d : d, d < 0.0, v->type == VAL_DOUBLE ? 'D' : 'E');
    } else {
        n = str_field(s + u->pos, &w);
        if (!v || v->type != VAL_STRING) return ERR_TYPE_MISMATCH;
        if (w < 0) print_bytes(v->sval->data, v->sval->len);
        else {
            int len = v->sval->len < w ? v->sval->len : w;
            print_bytes(v->sval->data, len);
            for (; len < w; len++) print_text(" ");
        }
    }
    u->fields++;
    u->pos += n;
    put_text(u);
    return ERR_NONE;
}
