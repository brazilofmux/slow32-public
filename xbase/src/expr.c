#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <math.h>
#include <errno.h>
#include "expr.h"
#include "gc.h"
#include "memvar.h"
#include "set.h"
#include "date.h"
#include "report.h"
#include "command.h"
#include "ast.h"
#include "util.h"
#include "lex.h"
#include "field.h"

/* Forward declarations for func.c */
int func_call(expr_ctx_t *ctx, const char *name, value_t *args, int nargs, value_t *result);

/* Forward declarations for recursive descent */
static int parse_or(expr_ctx_t *ctx, lexer_t *l, value_t *result);
static int parse_and(expr_ctx_t *ctx, lexer_t *l, value_t *result);
static int parse_not(expr_ctx_t *ctx, lexer_t *l, value_t *result);
static int parse_compare(expr_ctx_t *ctx, lexer_t *l, value_t *result);
static int parse_add(expr_ctx_t *ctx, lexer_t *l, value_t *result);
static int parse_mul(expr_ctx_t *ctx, lexer_t *l, value_t *result);
static int parse_power(expr_ctx_t *ctx, lexer_t *l, value_t *result);
static int parse_unary(expr_ctx_t *ctx, lexer_t *l, value_t *result);
static int parse_primary(expr_ctx_t *ctx, lexer_t *l, value_t *result);

/* ---- Value constructors ---- */

int val_set_decimals = 2;
int val_set_fixed;

/* A computed number: an integer when it is whole, else SET DECIMALS
 * places, as Clipper gives a function's result */
value_t val_num(double n) {
    value_t v;
    v.type = VAL_NUM;
    v.num = n;
    v.ndec = (n == floor(n) && fabs(n) < 1e15) ? 0 : (short)val_set_decimals;
    v.nwidth = 0;
    return v;
}

value_t val_num_dec(double n, int ndec, int nwidth) {
    value_t v;
    v.type = VAL_NUM;
    v.num = n;
    v.ndec = (short)(ndec < 0 ? 0 : ndec > 18 ? 18 : ndec);
    v.nwidth = (short)(nwidth < 0 ? 0 : nwidth);
    if (v.nwidth > 0) {
        /* dBASE III shows no number wider than 40, decimals and point
         * counted (ten products of variables were 110 here, and past 255
         * the value was not shown at all) */
        int dw = v.ndec > 0 ? v.ndec + 1 : 0;
        if (v.nwidth + dw > 40 && val_dbase_widths())
            v.nwidth = (short)(40 - dw > 1 ? 40 - dw : 1);
    }
    return v;
}

/* XBASE_WIDTHS=clipper shows the interpreter's numbers, listings and TALK
 * as a compiled program shows them (the xbc oracle holds the two to the
 * same output; dBASE's own display is held to dBASE III PLUS apart) */
int val_dbase_widths(void) {
    static int clipper_env = -1;
    if (clipper_env < 0) {
        const char *e = getenv("XBASE_WIDTHS");
        clipper_env = e && strcmp(e, "clipper") == 0;
    }
    return !report_clipper_layout() && !clipper_env;
}

/* A number shown as zero has no sign, as dBASE III shows it (-1/300 is
 * 0.00, STR(-0.4) is 0); in place, in a formatted number.  Compiled
 * programs too: FoxPro 2.6 shows 0.00 for a sum a hair below zero, and
 * nothing shows Clipper keeping the sign (xbase ISSUES, "-0.00"). */
void val_unsign_zero(char *buf) {
    char *minus = strchr(buf, '-'), *q;
    if (!minus) return;
    for (q = buf; *q; q++)
        if (*q >= '1' && *q <= '9') return;
    *minus = ' ';
}
int val_int_width(const value_t *v) { return v->nwidth > 0 ? v->nwidth : 10; }

value_t val_num_literal(double n, const char *text) {
    const char *dot = text ? strchr(text, '.') : NULL;
    const char *e = text ? strpbrk(text, "eE") : NULL;
    int dec = 0;
    if (dot) {
        while (dot[1 + dec] >= '0' && dot[1 + dec] <= '9') dec++;
    }
    if (e) {   /* 1E+2, 3e-1: the decimals the value needs, as wide as its digits */
        int w = 1;
        double a = fabs(n);
        dec -= atoi(e + 1);
        if (dec < 0) dec = 0;
        while (a >= 10.0 && w < 40) { a /= 10.0; w++; }
        return val_num_dec(n, dec, val_dbase_widths() ? w : 0);
    }
    if (val_dbase_widths() && text) {   /* as wide as it is written: 5 one, 1. two, .5 one */
        int w = (int)strlen(text) - (dec > 0 ? dec + 1 : 0);
        return val_num_dec(n, dec, w > 0 ? w : 1);
    }
    return val_num_dec(n, dec, 0);
}

void val_to_display(const value_t *v, char *buf, int size) {
    if (v->type == VAL_ARRAY || v->type == VAL_BLOCK || v->type == VAL_OBJECT) {
        buf[0] = '\0';   /* ? shows nothing for these (Clipper) */
        return;
    }
    if (v->type == VAL_NUM) {
        int dec = val_set_fixed ? val_set_decimals : v->ndec;
        int width = v->nwidth;
        if (width <= 0) {
            /* ten columns, or the integer digits and one more */
            double a = fabs(v->num);
            int digits = 1;
            while (a >= 10.0 && digits < 40) { a /= 10.0; digits++; }
            width = digits + 1 > 10 ? digits + 1 : 10;
        }
        if (!isfinite(v->num)) {   /* dBASE's overflow (1/0): asterisks across the field */
            int w = width + (dec > 0 ? dec + 1 : 0);
            if (w > size - 1) w = size - 1;
            memset(buf, '*', (size_t)w);
            buf[w] = '\0';
            return;
        }
        {
            int total = width + (dec > 0 ? dec + 1 : 0);
            if (val_dbase_widths()) {
                /* dBASE III shows 16 decimals at most and 19 columns of
                 * number in its field, the rest of the field blank; a
                 * number past those, or past its own width (2 ^ 3's ten
                 * columns), fits as val_fit_number fits it */
                char tmp[64];
                int lim = total < 19 ? total : 19;
                val_fit_number(v->num, lim, dec < 16 ? dec : 16, 0, tmp, sizeof tmp);
                snprintf(buf, size, "%*s", total, tmp);
            } else {
                snprintf(buf, size, "%*.*f", total, dec, v->num);
                val_unsign_zero(buf);
            }
        }
        return;
    }
    val_to_string(v, buf, size);
}

/* x with dec decimals in w columns (more when it does not fit), rounded
 * half up as STR() rounds (str_round) or as printf does */
static int fmt_fixed(double x, int w, int dec, int str_round, char *buf, int size) {
    if (str_round) {
        /* as ROUND() rounds -- a half up in dBASE III, STR(-2.5, 3) -2,
         * away from zero in Clipper -- then shown: printf alone took an
         * exact half to the even digit, STR(0.125, 5, 2) 0.12 */
        double p = 1.0, r;
        int i;
        for (i = 0; i < dec && i < 20; i++) p *= 10.0;
        r = x * p;
        r = (val_dbase_widths() || r >= 0.0) ? floor(r + 0.5) : -floor(0.5 - r);
        if (isfinite(r)) x = r / p;
    }
    return snprintf(buf, size, "%*.*f", w, dec, x);
}

/* x in w columns with dec decimals.  One too long for them has a decimal
 * at a time dropped until it fits (STR(123.456, 5, 2) is 123.5, in dBASE
 * III and by the Clipper guide; asterisks here before); then, in dBASE
 * III, .1524157E+17 in the columns, the digits cut, not rounded, when
 * they have room for a digit and the exponent has two; else asterisks,
 * as Clipper has them -- measured against dBASE III. */
void val_fit_number(double x, int w, int dec, int str_round, char *buf, int size) {
    if (val_fit_fixed(x, w, dec, str_round, buf, size) == 0) return;
    if (w > size - 1) w = size - 1;
    if (isfinite(x) && val_dbase_widths() && w >= 7 && val_e_notation(x, w, buf, size)) return;
}

/* The first step of that, as a numeric field is written too: 0, or -1
 * with asterisks in the columns */
int val_fit_fixed(double x, int w, int dec, int str_round, char *buf, int size) {
    int n = 0;
    if (w > size - 1) w = size - 1;
    if (w < 1) w = 1;
    if (isfinite(x)) {
        for (;;) {
            n = fmt_fixed(x, w, dec, str_round, buf, size);
            if (n <= w || dec <= 0) break;
            dec--;
            /* dBASE III rounds the shorter form as printf does, a half to
             * the even digit: STR(1234.5, 5, 1) is 1234, STR(3703.5, 5, 1)
             * 3704, where STR(1234.5, 4) is 1235 */
            if (val_dbase_widths()) str_round = 0;
        }
        if (n <= w) {
            val_unsign_zero(buf);
            return 0;
        }
    }
    memset(buf, '*', (size_t)w);
    buf[w] = '\0';
    return -1;
}

/* .ddddE+XX in width columns, a column for the sign first; 0 if the
 * exponent has more than two digits */
int val_e_notation(double x, int width, char *buf, int size) {
    char digits[40];
    int nd = width - 6, exp10, i;   /* the sign's column, the point, E, its sign, two digits */
    const char *e;
    if (nd < 1) nd = 1;
    if (nd > 17) nd = 17;
    snprintf(digits, sizeof digits, "%.17e", fabs(x));   /* d.ddd...e+XX */
    e = strchr(digits, 'e');
    exp10 = e ? atoi(e + 1) + 1 : 0;                       /* .ddd: one place more */
    if (exp10 > 99 || exp10 < -99) return 0;
    {
        char m[24];
        int k = 0;
        m[k++] = digits[0];
        for (i = 2; k < nd && digits[i] && digits[i] != 'e'; i++) m[k++] = digits[i];
        m[k] = '\0';
        snprintf(buf, size, "%c.%sE%c%02d", x < 0 ? '-' : ' ', m, exp10 < 0 ? '-' : '+',
                 exp10 < 0 ? -exp10 : exp10);
    }
    return 1;
}

/* The empty string and the 256 one-byte strings, made often (SUBSTR(s,
 * i, 1) a character at a time), are shared from here: no allocation,
 * and the collector, not knowing them, leaves them be */
static char one_byte[256][2];

value_t val_strn(const char *s, int n) {
    value_t v;
    v.type = VAL_CHAR;
    v.ndec = v.nwidth = 0;
    if (n <= 0) {
        v.ext = one_byte[0] + 1;   /* "" */
        v.len = 0;
        return v;
    }
    if (n == 1) {
        unsigned char c = (unsigned char)s[0];
        one_byte[c][0] = (char)c;   /* the table fills as it is used: constant bytes */
        v.ext = one_byte[c];
        v.len = 1;
        return v;
    }
    v.ext = malloc((size_t)n + 1);
    if (!v.ext) { v.ext = one_byte[0] + 1; v.len = 0; return v; }
    gc_register(v.ext, GC_TEXT, (size_t)n + 1);
    memcpy(v.ext, s, (size_t)n);
    v.ext[n] = '\0';
    v.len = n;
    return v;
}

value_t val_str(const char *s) {
    return val_strn(s, (int)strlen(s));
}

value_t val_logic(int b) {
    value_t v;
    v.type = VAL_LOGIC;
    v.logic = b ? 1 : 0;
    return v;
}

value_t val_date(int32_t jdn) {
    value_t v;
    v.type = VAL_DATE;
    v.date = jdn;
    return v;
}

value_t val_nil(void) {
    value_t v;
    v.type = VAL_NIL;
    v.num = 0;
    return v;
}

value_t val_object(object_t *o) {
    value_t v;
    v.type = VAL_OBJECT;
    v.ndec = 0;
    v.nwidth = 0;
    v.obj = o;
    return v;
}

object_t *object_new(const char *cls) {
    object_t *o = calloc(1, sizeof(*o));
    gc_register(o, GC_OBJECT, sizeof(*o));
    if (o) snprintf(o->cls, sizeof(o->cls), "%s", cls);
    return o;
}

value_t *object_ivar(object_t *o, const char *name, int create) {
    int i;
    for (i = 0; i < o->n; i++) {
        if (str_icmp(o->names[i], name) == 0) return &o->vals[i];
    }
    if (!create || o->n >= OBJECT_MAX_IVARS) return NULL;
    snprintf(o->names[o->n], sizeof(o->names[0]), "%s", name);
    o->vals[o->n] = val_nil();
    return &o->vals[o->n++];
}

/* ---- Display formatting ---- */

void val_to_string(const value_t *v, char *buf, int size) {
    switch (v->type) {
    case VAL_ARRAY:
        snprintf(buf, size, "{...}");   /* as Clipper shows an array */
        return;
    case VAL_BLOCK:
        snprintf(buf, size, "{||...}");
        return;
    case VAL_OBJECT:
        snprintf(buf, size, "%s", v->obj ? v->obj->cls : "NIL");
        return;
    case VAL_NUM: {
        /* Print integer if no fractional part, else strip trailing zeros */
        double n = v->num;
        if (!isfinite(n)) {   /* an overflow (1/0): asterisks, which a field takes as one */
            str_copy(buf, "**********", size);
            return;
        }
        /* Check if it's an integer value */
        if (n >= -2147483647.0 && n <= 2147483647.0) {
            int i = (int)n;
            if ((double)i == n) {
                snprintf(buf, size, "%d", i);
                return;
            }
        }
        snprintf(buf, size, "%.10f", n);
        /* Strip trailing zeros */
        {
            int len = strlen(buf);
            int has_dot = 0;
            int k;
            for (k = 0; k < len; k++)
                if (buf[k] == '.') { has_dot = 1; break; }
            if (has_dot) {
                while (len > 1 && buf[len-1] == '0') len--;
                if (len > 0 && buf[len-1] == '.') len--;
                buf[len] = '\0';
            }
        }
        break;
    }
    case VAL_CHAR:
        str_copy(buf, val_text(v), size);   /* as far as buf reaches */
        break;
    case VAL_DATE: {
        char mdy[16];
        date_to_display(v->date, mdy, cmd_get_date_format(), cmd_get_century(), cmd_get_mark());
        str_copy(buf, mdy, size);
        break;
    }
    case VAL_LOGIC:
        str_copy(buf, v->logic ? ".T." : ".F.", size);
        break;
    default:
        str_copy(buf, "NIL", size);
        break;
    }
}

/* ---- Parser ---- */

/* expr → or_expr */
static int parse_expr(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    return parse_or(ctx, l, result);
}

/* or_expr → and_expr [ .OR. and_expr ]* */
static int parse_or(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    if (parse_and(ctx, l, result) != 0) return -1;

    while (lex_peek(l) == TOK_OR) {
        value_t right;
        lex_next(l);
        if (parse_and(ctx, l, &right) != 0) return -1;
        if (result->type != VAL_LOGIC || right.type != VAL_LOGIC) {
            ctx->error = "Type mismatch in .OR.";
            return -1;
        }
        result->logic = result->logic || right.logic;
    }
    return 0;
}

/* and_expr → not_expr [ .AND. not_expr ]* */
static int parse_and(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    if (parse_not(ctx, l, result) != 0) return -1;

    while (lex_peek(l) == TOK_AND) {
        value_t right;
        lex_next(l);
        if (parse_not(ctx, l, &right) != 0) return -1;
        if (result->type != VAL_LOGIC || right.type != VAL_LOGIC) {
            ctx->error = "Type mismatch in .AND.";
            return -1;
        }
        result->logic = result->logic && right.logic;
    }
    return 0;
}

/* not_expr → [.NOT.] compare */
static int parse_not(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    if (lex_peek(l) == TOK_NOT) {
        lex_next(l);
        if (parse_compare(ctx, l, result) != 0) return -1;
        if (result->type != VAL_LOGIC) {
            ctx->error = "Type mismatch in .NOT.";
            return -1;
        }
        result->logic = !result->logic;
        return 0;
    }
    return parse_compare(ctx, l, result);
}

/* compare → add_expr [ (= | <> | # | < | > | <= | >= | $) add_expr ] */
static int parse_compare(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    token_type_t op;
    value_t right;

    if (parse_add(ctx, l, result) != 0) return -1;

    op = lex_peek(l);
    if (op == TOK_EQ || op == TOK_EXACT_EQ || op == TOK_NE || op == TOK_LT || op == TOK_GT ||
        op == TOK_LE || op == TOK_GE || op == TOK_SUBSTR) {
        
        lex_next(l);
        if (parse_add(ctx, l, &right) != 0) return -1;

        /* $ = substring test */
        if (op == TOK_SUBSTR) {
            if (result->type != VAL_CHAR || right.type != VAL_CHAR) {
                ctx->error = "$ requires strings";
                return -1;
            }
            *result = val_logic(strstr(val_text(&right), val_text(result)) != NULL);
            return 0;
        }

        /* Comparison by type */
        {
            int cmp = 0;
            if (result->type == VAL_NUM && right.type == VAL_NUM) {
                double d = result->num - right.num;
                cmp = (d < 0) ? -1 : (d > 0) ? 1 : 0;
            } else if (result->type == VAL_CHAR && right.type == VAL_CHAR) {
                int mode = op == TOK_EXACT_EQ ? STR_CMP_EXACT   /* always exact */
                         : ctx->opts && !((set_options_t *)ctx->opts)->exact ? STR_CMP_PREFIX
                         : STR_CMP_SET_EXACT;
                cmp = str_compare(val_text(result), val_len(result), val_text(&right), val_len(&right), mode);
            } else if (result->type == VAL_DATE && right.type == VAL_DATE) {
                int32_t d = result->date - right.date;
                cmp = (d < 0) ? -1 : (d > 0) ? 1 : 0;
            } else if (result->type == VAL_LOGIC && right.type == VAL_LOGIC) {
                cmp = result->logic - right.logic;
            } else {
                ctx->error = "Type mismatch in comparison";
                return -1;
            }

            if (op == TOK_EQ || op == TOK_EXACT_EQ) *result = val_logic(cmp == 0);
            else if (op == TOK_NE) *result = val_logic(cmp != 0);
            else if (op == TOK_LE) *result = val_logic(cmp <= 0);
            else if (op == TOK_GE) *result = val_logic(cmp >= 0);
            else if (op == TOK_LT) *result = val_logic(cmp < 0);
            else if (op == TOK_GT) *result = val_logic(cmp > 0);
        }
        return 0;
    }

    return 0;
}

/* add_expr → mul_expr [ (+ | -) mul_expr ]* */
/* The arithmetic is ast.c's (ast_eval_binop), so the two evaluators agree,
 * numeric decimals and widths included. */
static int apply_binop(expr_ctx_t *ctx, ast_op_t op, value_t *result, const value_t *right) {
    value_t r;
    if (ast_eval_binop(ctx, op, result, right, &r) != 0) return -1;
    *result = r;
    return 0;
}

static int parse_add(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    if (parse_mul(ctx, l, result) != 0) return -1;

    for (;;) {
        token_type_t op = lex_peek(l);
        value_t right;
        if (op != TOK_PLUS && op != TOK_MINUS) break;
        lex_next(l);
        if (parse_mul(ctx, l, &right) != 0) return -1;
        if (apply_binop(ctx, op == TOK_PLUS ? OP_ADD : OP_SUB, result, &right) != 0) return -1;
    }
    return 0;
}

/* mul_expr → power_expr [ (* | /) power_expr ]* */
static int parse_mul(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    if (parse_power(ctx, l, result) != 0) return -1;

    for (;;) {
        token_type_t op = lex_peek(l);
        value_t right;
        if (op != TOK_MUL && op != TOK_DIV && op != TOK_MOD) break;
        lex_next(l);
        if (parse_power(ctx, l, &right) != 0) return -1;
        if (apply_binop(ctx, op == TOK_MUL ? OP_MUL : op == TOK_DIV ? OP_DIV : OP_MOD,
                        result, &right) != 0) return -1;
    }
    return 0;
}

/* power_expr → unary [ (** | ^) unary ] */
static int parse_power(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    if (parse_unary(ctx, l, result) != 0) return -1;

    if (lex_peek(l) == TOK_POWER) {
        value_t right;
        lex_next(l);
        if (parse_unary(ctx, l, &right) != 0) return -1;
        return apply_binop(ctx, OP_POWER, result, &right);
    }
    return 0;
}

/* unary → [-] primary */
static int parse_unary(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    token_type_t op = lex_peek(l);

    if (op == TOK_MINUS) {
        lex_next(l);
        if (parse_primary(ctx, l, result) != 0) return -1;
        if (result->type != VAL_NUM) {
            ctx->error = "Unary minus requires number";
            return -1;
        }
        result->num = -result->num;   /* decimals and width kept */
        return 0;
    }

    if (op == TOK_PLUS) {
        lex_next(l);
    }

    return parse_primary(ctx, l, result);
}

/* primary → number | string | .T./.F. | {date} | (expr) | func(args) | field_ref */
static int parse_primary(expr_ctx_t *ctx, lexer_t *l, value_t *result) {
    token_t t = l->current;

    switch (t.type) {
    case TOK_NUMBER:
        *result = val_num_literal(t.num_val, t.text);
        lex_next(l);
        return 0;

    case TOK_STRING:
        *result = lex_string_value(&t);
        lex_next(l);
        return 0;

    case TOK_LOGIC:
        *result = val_logic(t.logic_val);
        lex_next(l);
        return 0;

    case TOK_DATE:
        *result = val_date(t.date_val);
        lex_next(l);
        return 0;

    case TOK_MACRO:
        ctx->error = "Expected identifier after &";
        return -1;

    case TOK_LPAREN:
        lex_next(l);
        if (parse_expr(ctx, l, result) != 0) return -1;
        if (lex_peek(l) != TOK_RPAREN) {
            ctx->error = "Missing closing parenthesis";
            return -1;
        }
        lex_next(l);
        return 0;

    case TOK_IDENT: {
        char name[64];
        str_copy(name, t.text, sizeof(name));
        lex_next(l);

        /* Check for array indexed access: name[i] or name(i) or name[i,j] */
        int is_array = 0;
        if (ctx->vars) {
            value_t mv;
            if (memvar_find(ctx->vars, name, &mv) == 0 && mv.type == VAL_ARRAY)
                is_array = 1;
        }

        if ((is_array && (l->current.type == TOK_LPAREN || l->current.type == TOK_LBRACKET)) ||
            (l->current.type == TOK_LBRACKET)) {
            token_type_t end_type = (l->current.type == TOK_LPAREN) ? TOK_RPAREN : TOK_RBRACKET;
            const char *next_p = l->token_start + 1; /* skip [ or ( */
            value_t row_v, col_v;
            int row = 0, col = -1;   /* col -1: no second index */

            if (expr_eval(ctx, &next_p, &row_v) != 0) return -1;
            if (row_v.type != VAL_NUM) { ctx->error = "Array index must be numeric"; return -1; }
            row = (int)row_v.num;
            lexer_init_ext(l, next_p, ctx->vars);

            if (l->current.type == TOK_COMMA) {
                next_p = l->token_start + 1; /* skip , */
                if (expr_eval(ctx, &next_p, &col_v) != 0) return -1;
                if (col_v.type != VAL_NUM) { ctx->error = "Array index must be numeric"; return -1; }
                col = (int)col_v.num;
                lexer_init_ext(l, next_p, ctx->vars);
            }

            if (l->current.type == end_type) {
                lex_next(l);
            }

            int res = memvar_get_elem(ctx->vars, name, row, col, result);
            if (res == 0) return 0;
            if (res == -2) { ctx->error = "Array index out of bounds"; return -1; }
            ctx->error = "Variable is not an array";
            return -1;
        }

        /* Check for alias->field reference */
        if (lex_peek(l) == TOK_ARROW) {
            lex_next(l);
            if (lex_peek(l) != TOK_IDENT) {
                ctx->error = "Expected field name after ->";
                return -1;
            }
            char field_name[64];
            str_copy(field_name, l->current.text, sizeof(field_name));
            lex_next(l);

            if (ctx->area_lookup && field_name[0]) {
                dbf_t *adb = ctx->area_lookup(name);
                if (adb && dbf_is_open(adb) && adb->current_record != 0) {
                    int idx = dbf_find_field(adb, field_name);
                    if (idx >= 0 && !dbf_field_shown(adb, idx)) {   /* SET FIELDS hides it */
                        snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Variable not found: %s", field_name);
                        ctx->error = ctx->err_msg;
                        return -1;
                    }
                    if (idx >= 0) {
                        char raw[256];
                        dbf_get_field_raw(adb, idx, raw, sizeof(raw));
                        switch (adb->fields[idx].type) {
                        case 'C': *result = field_char_value(adb, idx, raw); return 0;
                        case 'F':
                        case 'N': *result = val_num(field_number(raw)); return 0;
                        case 'D': *result = val_date(date_from_dbf(raw)); return 0;
                        case 'L': *result = val_logic(FIELD_LOGIC_TRUE(raw[0])); return 0;
                        case 'M': *result = field_memo_value(adb, raw); return 0;
                        }
                    }
                }
            }
            {
                snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Cannot resolve %s->%s", name, field_name);
                ctx->error = ctx->err_msg;
            }
            return -1;
        }

        /* Function call: name( */
        if (lex_peek(l) == TOK_LPAREN) {
            value_t *args = NULL;
            int nargs = 0;
            int rc;

            args = (value_t *)malloc(MAX_FUNC_ARGS * sizeof(value_t));
            if (!args) {
                ctx->error = "Out of memory";
                return -1;
            }
            memset(args, 0, MAX_FUNC_ARGS * sizeof(value_t));
            gc_push_roots(args, MAX_FUNC_ARGS);   /* popped with every free(args) below */
            lex_next(l); /* skip ( */

            if (lex_peek(l) != TOK_RPAREN) {
                for (;;) {
                    if (nargs >= MAX_FUNC_ARGS) {
                        gc_pop_roots(); free(args);
                        ctx->error = "Too many function arguments";
                        return -1;
                    }
                    if (parse_expr(ctx, l, &args[nargs]) != 0) {
                        gc_pop_roots(); free(args);
                        return -1;
                    }
                    nargs++;
                    if (lex_peek(l) == TOK_COMMA) {
                        lex_next(l);
                        continue;
                    }
                    break;
                }
            }

            if (lex_peek(l) != TOK_RPAREN) {
                gc_pop_roots(); free(args);
                ctx->error = "Missing ) in function call";
                return -1;
            }
            lex_next(l);

            rc = func_call(ctx, name, args, nargs, result);
            gc_pop_roots(); free(args);
            return rc;
        }

        /* Field reference */
        if (ctx->db && dbf_is_open(ctx->db)) {
            int idx = dbf_find_field(ctx->db, name);
            if (idx >= 0 && dbf_field_shown(ctx->db, idx)) {   /* not one SET FIELDS hides */
                char raw[256];
                if (ctx->db->current_record != 0 &&
                    dbf_get_field_raw(ctx->db, idx, raw, sizeof(raw)) == 0) {
                    switch (ctx->db->fields[idx].type) {
                    case 'C': *result = field_char_value(ctx->db, idx, raw); return 0;
                    case 'F':
                    case 'N': *result = val_num(field_number(raw)); return 0;
                    case 'D': *result = val_date(date_from_dbf(raw)); return 0;
                    case 'L': *result = val_logic(FIELD_LOGIC_TRUE(raw[0])); return 0;
                    case 'M': *result = field_memo_value(ctx->db, raw); return 0;
                    }
                } else {
                    /* No current record — return type-appropriate default.
                       This allows parse_clauses trial eval to find expression extent. */
                    switch (ctx->db->fields[idx].type) {
                    case 'C': case 'M': *result = val_str(""); return 0;
                    case 'F': case 'N': *result = val_num(0); return 0;
                    case 'D': *result = val_date(0); return 0;
                    case 'L': *result = val_logic(0); return 0;
                    }
                }
            }
        }

        /* Try memory variable lookup */
        if (ctx->vars) {
            value_t mv;
            if (memvar_find(ctx->vars, name, &mv) == 0) {
                *result = mv;
                return 0;
            }
        }

        /* Unknown identifier */
        {
            snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Variable not found: %s", name);
            ctx->error = ctx->err_msg;
        }
        return -1;
    }

    default:
        ctx->error = "Unexpected token in expression";
        return -1;
    }
}

/* ---- Public API ---- */

int expr_eval(expr_ctx_t *ctx, const char **pp, value_t *result) {
    lexer_t l;
    lexer_init_ext(&l, *pp, ctx->vars);
    ctx->error = NULL;
    *result = val_nil();
    int res = parse_expr(ctx, &l, result);
    *pp = l.token_start;
    return res;
}

int expr_eval_str(expr_ctx_t *ctx, const char *str, value_t *result) {
    lexer_t l;
    lexer_init_ext(&l, str, ctx->vars);
    ctx->error = NULL;
    *result = val_nil();
    return parse_expr(ctx, &l, result);
}
