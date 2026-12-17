#ifndef SBASIC_VALUE_H
#define SBASIC_VALUE_H

#include "error.h"
#include <stdlib.h>

/* x to an integer, a half to even, as rint in the default rounding:
 * adding 2^52 leaves no fraction, the add rounding it as the hardware
 * rounds, half to even; past 2^52 every double is whole already, and a
 * NaN comes back as it went in.  Several times cheaper than libm's
 * rint (a call, its classification, ...) in the conversion every
 * subscript and integer store of a float makes.  The sign of a zero
 * result is not rint's: callers make an integer of it. */
static inline double val_rint(double x) {
    if (x >= 0 && x < 4503599627370496.0)
        return (x + 4503599627370496.0) - 4503599627370496.0;
    if (x < 0 && x > -4503599627370496.0)
        return (x - 4503599627370496.0) + 4503599627370496.0;
    return x;
}

/* Maximum string length (QuickBASIC's) */
#define MAX_STRING_LEN 32767

/* Value types */
typedef enum {
    VAL_INTEGER,
    VAL_DOUBLE,
    VAL_STRING,
    VAL_RECORD,
    VAL_SINGLE,     /* in dval: QuickBASIC computes in the 8087's wider
                       format and rounds to single only when it stores,
                       so a SINGLE value mid-expression is not rounded;
                       the type decides storage and how it prints */
    VAL_LONG        /* in ival, 32 bits; VAL_INTEGER is 16 (QB's % and &) */
} val_type_t;

#define VAL_IS_FLOAT(t) ((t) == VAL_SINGLE || (t) == VAL_DOUBLE)
/* an operand that makes a floating result a DOUBLE: a LONG's 32 bits do
 * not fit a SINGLE (QuickBASIC: 100000 / 3 is 33333.33333333334) */
#define VAL_IS_WIDE(t)  ((t) == VAL_DOUBLE || (t) == VAL_LONG)
#define VAL_IS_INT(t)   ((t) == VAL_INTEGER || (t) == VAL_LONG)
#define INT16_OK(x)     ((x) >= -32768 && (x) <= 32767)

/* Reference-counted string */
typedef struct sb_string {
    int refcount;
    int len;
    char data[1]; /* flexible array */
} sb_string_t;

/* A FIELD's string is the bytes of a file's record buffer, and changes
 * with them: the file holds FIELD_REFS references, the variable one.  It is
 * never shared -- what reads the variable gets a copy (string_taken). */
#define FIELD_REFS (1 << 28)
#define SCRATCH_REFS (1 << 30)          /* (value.c's scratch string) */
#define string_is_field(s) ((s)->refcount >= FIELD_REFS && (s)->refcount < SCRATCH_REFS)

/* Forward-declare sb_record_t (defined after value_t) */
typedef struct sb_record sb_record_t;

/* Value union */
typedef struct value {
    val_type_t type;
    union {
        int ival;
        double dval;
        sb_string_t *sval;
        sb_record_t *rval;
    };
} value_t;

/* Reference-counted record (TYPE instance) */
struct sb_record {
    int refcount;
    int type_idx;    /* index into type_defs[] */
    int nfields;
    value_t fields[];
};

/* String allocation / refcounting.  string_alloc never returns NULL: with no
 * memory left the string is one scratch string of any contents, and
 * string_oom is set until STRING_CHECK() makes ERR_OUT_OF_MEMORY of it --
 * what makes a string for the program returns that, and every statement ends
 * with it, so no scratch string is kept.  record_alloc does the same. */
sb_string_t *string_alloc(const char *s, int len);
void string_reserve(void);     /* the scratch string, before a program runs */
extern int string_oom;
error_t string_check(void);
#define STRING_CHECK() (string_oom ? string_check() : ERR_NONE)
/* a string kept for good (a literal's): no memory for it ends the program */
sb_string_t *string_keep(const char *s, int len);
void memory_gone(void);         /* "Out of memory", and the program ends */
sb_string_t *string_alloc_cstr(const char *s);
void string_ref(sb_string_t *s);
/* a reference just taken to s, which may be a FIELD's: then a copy's */
sb_string_t *string_taken(sb_string_t *s);
void string_unref(sb_string_t *s);
/* The one-character strings and the empty string are shared, made once
 * and never freed (a string is never changed in place); each returns a
 * new reference */
sb_string_t *string_char(int c);
sb_string_t *string_empty(void);
/* s's characters [start, start+n), in range: shared when it can be --
 * s itself when that is all of it */
sb_string_t *string_sub(sb_string_t *s, int start, int n);
int string_cmp(const sb_string_t *a, const sb_string_t *b);

/* Record allocation / refcounting */
sb_record_t *record_alloc(int type_idx, int nfields);
void record_ref(sb_record_t *r);
void record_unref(sb_record_t *r);

/* Value constructors */
value_t val_integer(int v);             /* an INTEGER, or a LONG past 16 bits */
value_t val_long(int v);
value_t val_double(double v);
value_t val_single(double v);           /* not rounded: an intermediate */
int val_digits(double d, int prec, char *digits);     /* (digits: prec + 2 at least) */
double single_round(double v);          /* to the nearest single */
/* what NEXT makes of a SINGLE (or DOUBLE) counter x: x + step, and in
 * *again whether the loop goes on */
int for_step_at(double x, double step, double v);
static inline double for_step(double x, double step, double limit, int single, int *again) {
    double v = x + step;
    *again = step >= 0 ? v <= limit : v >= limit;
    if (single) return (double)(float)v;
    if (v == limit) *again = for_step_at(x, step, v);
    return v;
}
value_t val_string(const char *s, int len);
value_t val_string_cstr(const char *s);
value_t val_default(val_type_t type);

/* Value destruction (unrefs strings) */
void val_clear(value_t *v);
/* the same, the call made only for what holds a reference */
#define VAL_CLEAR(v) do { if ((v)->type == VAL_STRING) { sb_string_t *s_ = (v)->sval; \
                              if (s_ && --s_->refcount <= 0) free(s_); (v)->type = VAL_INTEGER; } \
                          else if ((v)->type == VAL_RECORD) val_clear(v); \
                          else (v)->type = VAL_INTEGER; } while (0)

/* Copy a value (refs strings); inline, being everywhere a variable is
 * read */
static inline value_t val_copy(const value_t *v) {
    value_t r = *v;
    if (r.type == VAL_STRING) {         /* (a FIELD's buffer's is rare) */
        if (r.sval && __builtin_expect(++r.sval->refcount >= FIELD_REFS, 0)) r.sval = string_taken(r.sval);
    } else if (__builtin_expect(r.type == VAL_RECORD, 0)) record_ref(r.rval);
    return r;
}

/* Assign src to dst, clearing old dst */
void val_assign(value_t *dst, const value_t *src);

/* v made the type of a variable of type t, for storing in it: to an
 * integer by rounding half to even (Overflow out of range), to a single
 * by rounding to one; a string to or from a number is a Type mismatch */
error_t val_coerce(value_t *v, val_type_t t);

/* Overflow when a single or double is out of its range (or not a
 * number): QBasic checks when a value becomes one, to print or store */
error_t val_check_range(const value_t *v);

/* A number as QuickBASIC writes it, with no space around it: -.5,
 * .3333333, 1E+07, 1.234567890123457D+16 -- 7 significant digits for an
 * integer or single, 16 for a double, fixed point when that fits */
void val_format_number(const value_t *v, char *buf, int bufsize);

/* Type coercion */
error_t val_to_integer(const value_t *v, int *out);
/* val_to_integer of a float */
static inline error_t val_int_of(double d, int *out) {
    if (!(d < 2147483647.5 && d >= -2147483648.5)) return ERR_OVERFLOW;
    int i = (int)d;
    *out = (double)i == d ? i : (int)val_rint(d);
    return ERR_NONE;
}
error_t val_to_double(const value_t *v, double *out);
error_t val_to_count(const value_t *v, int *out);    /* an INTEGER: past 16 bits, Overflow */

/* Get the C string pointer from a string value (or "" for non-string) */
const char *val_cstr(const value_t *v);

/* Arithmetic on values */
error_t val_add(const value_t *a, const value_t *b, value_t *result);
error_t val_sub(const value_t *a, const value_t *b, value_t *result);
error_t val_mul(const value_t *a, const value_t *b, value_t *result);
error_t val_div(const value_t *a, const value_t *b, value_t *result);
error_t val_idiv(const value_t *a, const value_t *b, value_t *result);
error_t val_mod(const value_t *a, const value_t *b, value_t *result);
error_t val_pow(const value_t *a, const value_t *b, value_t *result);
error_t val_neg(const value_t *a, value_t *result);
error_t val_not(const value_t *a, value_t *result);
/* AND OR XOR IMP EQV (op a binop_t) */
error_t val_logic(int op, const value_t *a, const value_t *b, value_t *result);
error_t num_pow(double x, double y, double *r);

/* Comparison: sets *out to -1, 0, or 1 */
error_t val_compare(const value_t *a, const value_t *b, int *out);

/* Truthiness: 0 and "" are false, everything else true */
int val_is_true(const value_t *v);

/* Determine the type suffix implies */
val_type_t type_from_suffix(char suffix);

#endif
