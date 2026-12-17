#include "value.h"
#include "ast.h"
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <math.h>

/* --- String refcounting --- */

int string_oom;

void memory_gone(void) {
    error_print(ERR_OUT_OF_MEMORY, 0);
    fflush(stdout);
    exit(1);
}

error_t string_check(void) {
    if (!string_oom) return ERR_NONE;
    string_oom = 0;
    return ERR_OUT_OF_MEMORY;
}

/* (made as a program starts, not static: that would be cleared each time) */
static sb_string_t *scratch;

void string_reserve(void) {
    if (!scratch) scratch = malloc(sizeof(sb_string_t) + MAX_STRING_LEN);
}

static sb_string_t *scratch_string(int len) {
    if (!scratch || len > MAX_STRING_LEN) memory_gone();
    string_oom = 1;
    scratch->refcount = SCRATCH_REFS;
    return scratch;
}

sb_string_t *string_alloc(const char *s, int len) {
    sb_string_t *str = malloc(sizeof(sb_string_t) + len);
    if (!str) str = scratch_string(len);
    else str->refcount = 1;
    str->len = len;
    if (s)
        memcpy(str->data, s, len);
    str->data[len] = '\0';
    return str;
}

sb_string_t *string_alloc_cstr(const char *s) {
    return string_alloc(s, s ? (int)strlen(s) : 0);
}

sb_string_t *string_keep(const char *s, int len) {
    sb_string_t *str = string_alloc(s, len);
    if (string_oom) memory_gone();
    return str;
}

void string_ref(sb_string_t *s) {
    if (s) s->refcount++;
}

sb_string_t *string_taken(sb_string_t *s) {
    if (!string_is_field(s)) return s;
    s->refcount--;
    return string_alloc(s->data, s->len);
}

void string_unref(sb_string_t *s) {
    if (s) {
        s->refcount--;
        if (s->refcount <= 0)
            free(s);
    }
}

static sb_string_t *char_strings[256], *empty_string;

sb_string_t *string_char(int c) {
    sb_string_t **p = &char_strings[c & 255];
    if (!*p) {
        char ch = (char)c;
        sb_string_t *s = string_alloc(&ch, 1);
        if (s->refcount != 1) return s;         /* (no memory) */
        *p = s;
    }
    (*p)->refcount++;
    return *p;
}

sb_string_t *string_empty(void) {
    if (!empty_string) {
        sb_string_t *s = string_alloc("", 0);
        if (s->refcount != 1) return s;
        empty_string = s;
    }
    empty_string->refcount++;
    return empty_string;
}

sb_string_t *string_sub(sb_string_t *s, int start, int n) {
    if (n == 0) return string_empty();
    if (n == 1) return string_char((unsigned char)s->data[start]);
    if (start == 0 && n == s->len) { s->refcount++; return string_taken(s); }
    return string_alloc(s->data + start, n);
}

/* --- Record refcounting --- */

sb_record_t *record_alloc(int type_idx, int nfields) {
    sb_record_t *r = malloc(sizeof *r + (size_t)nfields * sizeof(value_t));
    if (!r) {                           /* (the scratch record: of no fields) */
        static sb_record_t scratch;
        r = &scratch;
        string_oom = 1;
        r->refcount = SCRATCH_REFS;
        nfields = 0;
    } else
        r->refcount = 1;
    r->type_idx = type_idx;
    r->nfields = nfields;
    for (int i = 0; i < nfields; i++) {
        r->fields[i].type = VAL_INTEGER;
        r->fields[i].ival = 0;
    }
    return r;
}

void record_ref(sb_record_t *r) {
    if (r) r->refcount++;
}

void record_unref(sb_record_t *r) {
    if (r) {
        r->refcount--;
        if (r->refcount <= 0) {
            for (int i = 0; i < r->nfields; i++)
                val_clear(&r->fields[i]);
            free(r);
        }
    }
}

/* --- Value constructors --- */

value_t val_integer(int v) {
    value_t r;
    r.type = INT16_OK(v) ? VAL_INTEGER : VAL_LONG;
    r.ival = v;
    return r;
}

value_t val_long(int v) {
    value_t r;
    r.type = VAL_LONG;
    r.ival = v;
    return r;
}

value_t val_double(double v) {
    value_t r;
    r.type = VAL_DOUBLE;
    r.dval = v;
    return r;
}

value_t val_single(double v) {
    value_t r;
    r.type = VAL_SINGLE;
    r.dval = v;
    return r;
}

double single_round(double v) {
    return (double)(float)v;
}

/* QBasic adds in the 8087's 80 bits and looks at that sum, not at what the
 * counter keeps of it: FOR X = 0 TO 1 STEP .2 ends at .8, the steps' excess
 * (.2 is a little more than a fifth) having taken the last sum past the
 * limit that its SINGLE is.  Two SINGLEs' sum is exact here too; two
 * DOUBLEs' is not, and where it comes to the limit itself (v = x + step),
 * what rounding lost of it (e, by the two-sum) says which side it was, if
 * 80 bits would have kept that much.  Whether the loop goes on */
int for_step_at(double x, double step, double v) {
    double b = v - x, e = (x - (v - b)) + (step - b);
    if (fabs(e) <= fabs(v) * 2.7105054312137611e-20) return 1;      /* 2^-65 */
    return step >= 0 ? e < 0 : e > 0;
}

value_t val_string(const char *s, int len) {
    value_t r;
    r.type = VAL_STRING;
    r.sval = string_alloc(s, len);
    return r;
}

value_t val_string_cstr(const char *s) {
    value_t r;
    r.type = VAL_STRING;
    r.sval = string_alloc_cstr(s ? s : "");
    return r;
}

value_t val_default(val_type_t type) {
    switch (type) {
        case VAL_INTEGER: return val_integer(0);
        case VAL_DOUBLE:  return val_double(0.0);
        case VAL_SINGLE:  return val_single(0.0);
        case VAL_LONG:    return val_long(0);
        case VAL_STRING:  return val_string_cstr("");
        case VAL_RECORD:  return val_integer(0); /* records created via record_alloc */
    }
    return val_integer(0);
}

/* --- Value lifecycle --- */

void val_clear(value_t *v) {
    if (v->type == VAL_STRING)
        string_unref(v->sval);
    else if (v->type == VAL_RECORD)
        record_unref(v->rval);
    v->type = VAL_INTEGER;
    v->ival = 0;
}

void val_assign(value_t *dst, const value_t *src) {
    if (src->type == VAL_STRING)
        string_ref(src->sval);
    else if (src->type == VAL_RECORD)
        record_ref(src->rval);
    if (dst->type == VAL_STRING)
        string_unref(dst->sval);
    else if (dst->type == VAL_RECORD)
        record_unref(dst->rval);
    *dst = *src;
}

/* --- Type coercion --- */

static double val_as_double(const value_t *v) {
    switch (v->type) {
        case VAL_INTEGER:
        case VAL_LONG:    return (double)v->ival;
        case VAL_DOUBLE:
        case VAL_SINGLE:  return v->dval;
        case VAL_STRING:  return atof(v->sval->data);
        case VAL_RECORD:  return 0.0;
    }
    return 0.0;
}

/* QuickBASIC's conversion to an integer: rounded, a half to even */
static int round_even(double d) {
    int i = (int)d;             /* in range: val_to_integer checked */
    if ((double)i == d) return i;       /* whole already: no rint */
    return (int)val_rint(d);
}

static int val_as_int(const value_t *v) {
    switch (v->type) {
        case VAL_INTEGER:
        case VAL_LONG:    return v->ival;
        case VAL_DOUBLE:
        case VAL_SINGLE:  return round_even(v->dval);
        case VAL_STRING:  return atoi(v->sval->data);
        case VAL_RECORD:  return 0;
    }
    return 0;
}

error_t val_to_integer(const value_t *v, int *out) {
    if (v->type == VAL_STRING || v->type == VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    if (VAL_IS_FLOAT(v->type)) {
        double d = v->dval;
        if (!(d < 2147483647.5 && d >= -2147483648.5))
            return ERR_OVERFLOW;
    }
    *out = val_as_int(v);
    return ERR_NONE;
}

error_t val_to_double(const value_t *v, double *out) {
    if (v->type == VAL_STRING || v->type == VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    *out = val_as_double(v);
    return ERR_NONE;
}

error_t val_to_count(const value_t *v, int *out) {
    EVAL_CHECK(val_to_integer(v, out));
    return INT16_OK(*out) ? ERR_NONE : ERR_OVERFLOW;
}

error_t val_coerce(value_t *v, val_type_t t) {
    if (v->type == t && t != VAL_SINGLE && t != VAL_DOUBLE) return ERR_NONE;
    if (t == VAL_STRING || v->type == VAL_STRING)
        return (t == VAL_STRING && v->type == VAL_STRING) ? ERR_NONE : ERR_TYPE_MISMATCH;
    if (t == VAL_RECORD || v->type == VAL_RECORD)
        return t == v->type ? ERR_NONE : ERR_TYPE_MISMATCH;
    if (t == VAL_INTEGER || t == VAL_LONG) {
        int i;
        error_t err = val_to_integer(v, &i);
        if (err != ERR_NONE) return err;
        if (t == VAL_INTEGER && !INT16_OK(i)) return ERR_OVERFLOW;
        v->type = t;
        v->ival = i;
        return ERR_NONE;
    }
    double d = val_as_double(v);
    if (t == VAL_SINGLE) {
        if (!(fabs(d) <= 3.4028234663852886e38))
            return ERR_OVERFLOW;
        *v = val_single(single_round(d));
    } else {
        if (!(fabs(d) <= 1.7976931348623157e308))
            return ERR_OVERFLOW;
        *v = val_double(d);
    }
    return ERR_NONE;
}

error_t val_check_range(const value_t *v) {
    if (v->type == VAL_SINGLE && !(fabs(v->dval) <= 3.4028234663852886e38))
        return ERR_OVERFLOW;
    if (v->type == VAL_DOUBLE && !(fabs(v->dval) <= 1.7976931348623157e308))
        return ERR_OVERFLOW;
    return ERR_NONE;
}

/* d's first prec (16, or fewer) significant digits and its power of ten:
 * d = 0.DIGITS * 10^e, d > 0.  Fewer, as for a SINGLE's seven, are the 16
 * rounded with a half up, as QBasic's are; its sixteenth digit of a
 * DOUBLE exactly between two goes either way, and here to the even. */
int val_digits(double d, int prec, char *digits) {
    char tmp[40];
    int i, n, e;
    snprintf(tmp, sizeof tmp, "%.15e", d);
    for (i = n = 0; tmp[i] != 'e'; i++)
        if (tmp[i] >= '0' && tmp[i] <= '9' && n <= prec) digits[n++] = tmp[i];
    e = atoi(tmp + i + 1) + 1;
    if (n > prec && digits[n = prec] >= '5') {
        while (n > 0 && digits[n - 1] == '9') digits[--n] = '0';
        if (n > 0) digits[n - 1]++;
        else { digits[0] = '1'; e++; }
    }
    digits[prec] = '\0';
    return e;
}

/* n's decimal digits, a '-' first when negative (snprintf "%d") */
static void format_int(long long n, char *buf, int bufsize) {
    char tmp[24];
    int i = 0, o = 0;
    unsigned long long u = n < 0 ? 0ull - (unsigned long long)n : (unsigned long long)n;
    while (u >> 32) { tmp[i++] = (char)('0' + u % 10); u /= 10; }
    {                                   /* (in 32 bits, the rest: a word's division, no call) */
        unsigned w = (unsigned)u;
        do { tmp[i++] = (char)('0' + w % 10); w /= 10; } while (w);
    }
    if (n < 0 && o < bufsize - 1) buf[o++] = '-';
    while (i && o < bufsize - 1) buf[o++] = tmp[--i];
    buf[o] = '\0';
}

void val_format_number(const value_t *v, char *buf, int bufsize) {
    char digits[40], out[64];
    int prec, n, e, i, o = 0;
    double d;
    if (VAL_IS_INT(v->type)) {
        format_int(v->ival, buf, bufsize);
        return;
    }
    d = v->type == VAL_SINGLE ? single_round(v->dval) : v->dval;    /* (a SINGLE expression is one now) */
    prec = v->type == VAL_DOUBLE ? 16 : 7;
    if (d == 0.0 || d != d) {           /* zero (never -0) */
        format_int(0, buf, bufsize);
        return;
    }
    /* a whole number of prec digits at most is its digits exactly: the
     * rounding below leaves it, and it is written fixed (most of what a
     * program prints) */
    if (d > -(v->type == VAL_DOUBLE ? 1e16 : 1e7) && d < (v->type == VAL_DOUBLE ? 1e16 : 1e7) &&
        d == (double)(long long)d) {
        format_int((long long)d, buf, bufsize);
        return;
    }
    if (d < 0) { out[o++] = '-'; d = -d; }
    /* the significant digits, rounded to prec: d = 0.DIGITS x 10^e */
    {
        e = val_digits(d, prec, digits);
        n = prec;
        while (n > 1 && digits[n - 1] == '0') n--;
        digits[n] = '\0';
    }
    if (e <= prec && n - e <= prec) {
        /* fixed: no leading 0 before the point */
        if (e <= 0) {
            out[o++] = '.';
            for (i = 0; i < -e; i++) out[o++] = '0';
            for (i = 0; i < n; i++) out[o++] = digits[i];
        } else {
            for (i = 0; i < e; i++) out[o++] = i < n ? digits[i] : '0';
            if (n > e) {
                out[o++] = '.';
                for (i = e; i < n; i++) out[o++] = digits[i];
            }
        }
        out[o] = '\0';
    } else {
        out[o++] = digits[0];
        if (n > 1) {
            out[o++] = '.';
            for (i = 1; i < n; i++) out[o++] = digits[i];
        }
        snprintf(out + o, sizeof(out) - o, "%c%c%02d",
                 v->type == VAL_DOUBLE ? 'D' : 'E', e - 1 < 0 ? '-' : '+',
                 e - 1 < 0 ? 1 - e : e - 1);
    }
    for (i = 0; out[i] && i < bufsize - 1; i++) buf[i] = out[i];
    buf[i] = '\0';
}

const char *val_cstr(const value_t *v) {
    if (v->type == VAL_STRING && v->sval)
        return v->sval->data;
    return "";
}

/* --- Arithmetic --- */

#define INT_RANGE(x) ((x) >= -2147483648LL && (x) <= 2147483647LL)

/* Promote two numeric values to a common type for arithmetic: 1 if
 * either is a single or a double, 0 if both are integers */
static int promote(const value_t *a, const value_t *b) {
    return VAL_IS_FLOAT(a->type) || VAL_IS_FLOAT(b->type);
}

/* an integer result, typed as the wider of the operands (a LONG if
 * either is one), Overflow past that type's range -- QuickBASIC's
 * 32767 + 1 is an Overflow, 32767& + 1 is 32768 */
static error_t int_result(const value_t *a, const value_t *b, long long r, value_t *out) {
    int lng = a->type == VAL_LONG || (b && b->type == VAL_LONG);
    if (lng ? !INT_RANGE(r) : !INT16_OK(r))
        return ERR_OVERFLOW;
    out->type = lng ? VAL_LONG : VAL_INTEGER;
    out->ival = (int)r;
    return ERR_NONE;
}

/* a floating result: a double if a double or a LONG is among the
 * operands, else a single (INTEGER / INTEGER is one) */
static value_t val_float(const value_t *a, const value_t *b, double d) {
    if (VAL_IS_WIDE(a->type) || (b && VAL_IS_WIDE(b->type)))
        return val_double(d);
    return val_single(d);
}

error_t val_add(const value_t *a, const value_t *b, value_t *result) {
    if (a->type == VAL_RECORD || b->type == VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    /* String concatenation */
    if (a->type == VAL_STRING && b->type == VAL_STRING) {
        int len = a->sval->len + b->sval->len;
        if (len > MAX_STRING_LEN) return ERR_ILLEGAL_FUNCTION_CALL;     /* (QBasic's) */
        sb_string_t *s = string_alloc(NULL, len);
        if (string_oom) return string_check();
        memcpy(s->data, a->sval->data, a->sval->len);
        memcpy(s->data + a->sval->len, b->sval->data, b->sval->len);
        s->data[len] = '\0';
        result->type = VAL_STRING;
        result->sval = s;
        return ERR_NONE;
    }
    if (a->type == VAL_STRING || b->type == VAL_STRING)
        return ERR_TYPE_MISMATCH;
    if (promote(a, b)) {
        *result = val_float(a, b, val_as_double(a) + val_as_double(b));
    } else {
        long long r = (long long)a->ival + (long long)b->ival;
        return int_result(a, b, r, result);
    }
    return ERR_NONE;
}

error_t val_sub(const value_t *a, const value_t *b, value_t *result) {
    if (a->type == VAL_STRING || b->type == VAL_STRING ||
        a->type == VAL_RECORD || b->type == VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    if (promote(a, b)) {
        *result = val_float(a, b, val_as_double(a) - val_as_double(b));
    } else {
        long long r = (long long)a->ival - (long long)b->ival;
        return int_result(a, b, r, result);
    }
    return ERR_NONE;
}

error_t val_mul(const value_t *a, const value_t *b, value_t *result) {
    if (a->type == VAL_STRING || b->type == VAL_STRING ||
        a->type == VAL_RECORD || b->type == VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    if (promote(a, b)) {
        *result = val_float(a, b, val_as_double(a) * val_as_double(b));
    } else {
        long long r = (long long)a->ival * (long long)b->ival;
        return int_result(a, b, r, result);
    }
    return ERR_NONE;
}

error_t val_div(const value_t *a, const value_t *b, value_t *result) {
    if (a->type == VAL_STRING || b->type == VAL_STRING ||
        a->type == VAL_RECORD || b->type == VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    double db = val_as_double(b);
    /* (0 / 0 is an Overflow, QBasic's way) */
    if (db == 0.0) return val_as_double(a) == 0.0 ? ERR_OVERFLOW : ERR_DIVISION_BY_ZERO;
    *result = val_float(a, b, val_as_double(a) / db);
    return ERR_NONE;
}

/* the operands of \ MOD AND OR XOR EQV IMP: numbers, as integers rounded
 * half to even (3.1 AND -1.5 is 3 AND -2).  The result is an INTEGER if
 * both are, else a LONG: a float is taken as a LONG whatever its value
 * (QBasic: 7.7 \ 1 * 20000 is 160000) */
static error_t int_operands(const value_t *a, const value_t *b, int *ia, int *ib, val_type_t *type) {
    error_t err = val_to_integer(a, ia);
    if (err == ERR_NONE) err = val_to_integer(b, ib);
    *type = a->type == VAL_INTEGER && b->type == VAL_INTEGER ? VAL_INTEGER : VAL_LONG;
    return err;
}

/* \ and MOD.  The quotient that does not fit is QBasic's processor's:
 * -32768 \ -1 traps as a division by zero does (and its MOD), and the
 * LONG one wraps to itself */
static error_t int_divide(const value_t *a, const value_t *b, int mod, value_t *result) {
    int ia, ib;
    val_type_t type;
    error_t err = int_operands(a, b, &ia, &ib, &type);
    if (err != ERR_NONE) return err;
    if (ib == 0 || (ib == -1 && type == VAL_INTEGER && ia == -32768)) return ERR_DIVISION_BY_ZERO;
    result->type = type;
    if (ib == -1) result->ival = mod ? 0 : (int)(0u - (unsigned)ia);
    else result->ival = mod ? ia % ib : ia / ib;
    return ERR_NONE;
}

error_t val_idiv(const value_t *a, const value_t *b, value_t *result) {
    return int_divide(a, b, 0, result);
}

error_t val_mod(const value_t *a, const value_t *b, value_t *result) {
    return int_divide(a, b, 1, result);
}

error_t val_logic(int op, const value_t *a, const value_t *b, value_t *result) {
    int x, y;
    val_type_t type;
    error_t err = int_operands(a, b, &x, &y, &type);
    if (err != ERR_NONE) return err;
    result->type = type;
    result->ival = op == OP_AND ? (x & y) : op == OP_OR ? (x | y) : op == OP_XOR ? (x ^ y) :
                   op == OP_IMP ? (~x | y) : ~(x ^ y);
    return ERR_NONE;
}

error_t val_not(const value_t *a, value_t *result) {
    int x;
    error_t err = val_to_integer(a, &x);
    if (err != ERR_NONE) return err;
    result->type = a->type == VAL_INTEGER ? VAL_INTEGER : VAL_LONG;
    result->ival = ~x;
    return ERR_NONE;
}

/* x ^ y, QBasic's way.  0 to a negative power, and a negative number to
 * one that is no integer or past 2^63, are Illegal function calls.  A
 * power that rounds to 2^32768 or more is an Overflow at once (the scaling by a
 * 16-bit exponent it ends with); one between that and a DOUBLE's range,
 * only where its value is kept */
error_t num_pow(double x, double y, double *r) {
    if ((x == 0.0 && y < 0.0) || (x < 0.0 && (y != floor(y) || fabs(y) >= 9223372036854775808.0)))
        return ERR_ILLEGAL_FUNCTION_CALL;
    *r = pow(x, y);
    if (fabs(*r) > 1.7976931348623157e308 && y * log2(fabs(x)) >= 32767.5)
        return ERR_OVERFLOW;
    return ERR_NONE;
}

error_t val_pow(const value_t *a, const value_t *b, value_t *result) {
    double r;
    error_t err;
    if (a->type == VAL_STRING || b->type == VAL_STRING ||
        a->type == VAL_RECORD || b->type == VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    if ((err = num_pow(val_as_double(a), val_as_double(b), &r)) != ERR_NONE) return err;
    /* ^ is always a float (QBasic: 2 ^ 15 is 32768, no Overflow) */
    *result = val_float(a, b, r);
    return ERR_NONE;
}

error_t val_neg(const value_t *a, value_t *result) {
    if (a->type == VAL_STRING || a->type == VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    if (VAL_IS_INT(a->type)) {
        return int_result(a, NULL, -(long long)a->ival, result);
    } else
        *result = val_float(a, NULL, -a->dval);
    return ERR_NONE;
}

/* --- Comparison --- */

/* two strings' order, -1, 0 or 1: byte by byte, then the shorter first
 * (CHR$(0) a byte like any other, as QBasic compares them) */
int string_cmp(const sb_string_t *a, const sb_string_t *b) {
    int n = a->len < b->len ? a->len : b->len;
    int c = memcmp(a->data, b->data, (size_t)n);
    if (c) return c < 0 ? -1 : 1;
    return a->len < b->len ? -1 : a->len > b->len;
}

error_t val_compare(const value_t *a, const value_t *b, int *out) {
    if (a->type == VAL_RECORD || b->type == VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    if (a->type == VAL_STRING && b->type == VAL_STRING) {
        *out = string_cmp(a->sval, b->sval);
        return ERR_NONE;
    }
    if (a->type == VAL_STRING || b->type == VAL_STRING)
        return ERR_TYPE_MISMATCH;
    double da = val_as_double(a);
    double db = val_as_double(b);
    if (da < db) *out = -1;
    else if (da > db) *out = 1;
    else *out = 0;
    return ERR_NONE;
}

int val_is_true(const value_t *v) {
    switch (v->type) {
        case VAL_INTEGER: return v->ival != 0;
        case VAL_DOUBLE:
        case VAL_SINGLE:  return v->dval != 0.0;
        case VAL_LONG:    return v->ival != 0;
        case VAL_STRING:  return v->sval && v->sval->len > 0;
        case VAL_RECORD:  return v->rval != NULL;
    }
    return 0;
}

val_type_t type_from_suffix(char suffix) {
    switch (suffix) {
        case '%': return VAL_INTEGER;
        case '&': return VAL_LONG;
        case '#': return VAL_DOUBLE;
        case '$': return VAL_STRING;
        default:  return VAL_SINGLE;
    }
}
