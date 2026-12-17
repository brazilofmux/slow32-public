/* bc_rt.c -- the runtime of the programs s32-bc compiles.
 *
 * Compiled for SLOW-32 and linked with the interpreter's own objects
 * (all but its main): every operator, conversion, builtin and PRINT item
 * goes through the interpreter's code (eval_binary, eval_store,
 * builtin_call, print_value...), so a compiled program computes and
 * prints what the interpreter does, to the byte, by construction.
 *
 * A value crosses from compiled code as three words: lo, hi and its
 * val_type_t.  A number's lo and hi are the words of its double (an
 * INTEGER or LONG is exact in one; a SINGLE intermediate is an
 * unrounded double, as the interpreter keeps it); a string's lo is its
 * sb_string_t.  The type travels at run time because some results'
 * types depend on their values (5.5 \ 2 is an INTEGER, 100000.5 \ 2 a
 * LONG).  A result comes back as a 64-bit pair (lo in r1, hi in r2 --
 * a double's convention), its type from bcrt_type().
 *
 * Strings: every string value compiled code holds is a reference of its
 * own, and every function here releases the strings it is given -- a
 * variable's load takes a reference (bcrt_ref), a store releases the
 * string the variable held.
 */
#include <stdio.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <stddef.h>
#include <setjmp.h>
#include "value.h"
#include "error.h"
#include "ast.h"
#include "eval.h"
#include "builtin.h"
#include "fileio.h"
#include "terminal.h"
#include "machine.h"

extern int console_width;

typedef long long pair_t;       /* lo in the low word, hi in the high */

static int bcrt_last;           /* the type of the last result */

/* PRINT #'s output, the file's, until its end puts back what was (a
 * stack: an item's evaluation may PRINT # too); PRINT's width is then 0
 * (print_items: no wrapping in a file) */
static print_redirect_t bcrt_redirect[16];
static int bcrt_nredirect;

static int bcrt_width_now(void) { return bcrt_nredirect ? bcrt_redirect[bcrt_nredirect - 1].width : console_width; }

/* --- ON ERROR GOTO: the handler, entered from wherever the error is ---
 *
 * As act_transfer traps them: only while a handler is set and none is
 * running, only an error that may be trapped (eval_trappable).  The
 * program's statements are a function of their own (bcm_body), run by
 * bcrt_run; an error longjmps back there, out of whatever runtime code
 * or procedure it was in, and the body is entered again at the
 * handler's op.  Ops are numbered as lower.c numbers the main program's;
 * the body stores the one it is at (bcrt_op) and its line (bcrt_line,
 * the ERL) as each begins.  RESUME goes to an op through bcrt_target. */
int bcrt_op, bcrt_line, bcrt_target;
static jmp_buf bcrt_jb;
static int bcrt_running;        /* inside bcrt_run's body */
static int trap_handler = -1, trap_active, trap_op, trap_code, trap_line;
static int bcrt_nactive;        /* procedures entered (bcrt_enter) and not left */
static int bcrt_ngosub;         /* GOSUBs pending (bcrt_gosubs, below) */
/* each procedure activation's GOSUBs above its caller's: its RETURN
 * pops only its own, and its return drops what it left (the
 * interpreter's gosub_base) */
static int *bcrt_gbase, bcrt_ngbase, bcrt_capgbase;

/* A procedure of a program that traps errors runs as bcrt_proc_run
 * runs it: its body (area, at), its variables in area, area[0] the op
 * it is at.  An error in it runs the handler -- the main program's
 * statements, bcm_body at the handler's op -- with the procedure still
 * there under it, as QuickBASIC does; RESUME and RESUME NEXT come back
 * into it (a longjmp to its bcrt_proc_run, its body entered again at
 * bcrt_ptarget's op), RESUME label goes out to the main program. */
typedef struct pframe { jmp_buf jb; int *area; struct pframe *prev; } pframe_t;
static pframe_t *bcrt_ptop;     /* the innermost procedure running */
static pframe_t *trap_frame;    /* the procedure the handler is for, while it runs */
static void (*bcrt_body)(int);
void bcrt_end(void);
static int trap_saved_op, trap_saved_line;
int bcrt_ptarget;

void bcrt_proc_run(void (*body)(int *, int), int *area) {
    pframe_t f;
    f.area = area;
    f.prev = bcrt_ptop;
    bcrt_ptop = &f;
    body(area, setjmp(f.jb) ? 1 : 0);
    bcrt_ptop = f.prev;
}

static int bcrt_start_op = -1;  /* RUN line's: the op the next run starts at */
static int event_returned, event_running = -1;  /* (event_run's) */
static int bcrt_nusing;
static void bcrt_trap_proc(int code);
static int read_op = -1;        /* the op that read DATA last */
static int cur_op(void) { return bcrt_ptop ? bcrt_ptop->area[0] : bcrt_op; }

static void bcrt_trap(int code) {
    if (read_op >= 0 && read_op == cur_op()) eval_read_back();  /* (READ's error: the value is still the next) */
    read_op = -1;
    if (bcrt_ptop) bcrt_trap_proc(code);
    while (bcrt_nredirect > 0) eval_print_file_back(&bcrt_redirect[--bcrt_nredirect]);
    bcrt_nusing = 0;
    trap_code = code;
    trap_line = bcrt_line;
    trap_active = 1;
    trap_op = bcrt_op;
    bcrt_target = trap_handler;
    longjmp(bcrt_jb, 1);
}

static void bcrt_fail(error_t e) {
    /* (out of stack in a procedure: QBasic does not trap it, and stops) */
    if (e == ERR_STACK_OVERFLOW && bcrt_ptop) trap_handler = -1;
    if (bcrt_running && trap_handler >= 0 && !trap_active && eval_trappable(e))
        bcrt_trap(error_qb_code(e));
    error_print(e, error_at);
    fflush(stdout);
    exit(program_failed);
}

/* the program's statements, body(0) from the start and body(1) at
 * bcrt_target, again after each error trapped */
void bcrt_run(void (*body)(int)) {
    int at = 0;
    bcrt_body = body;
    if (bcrt_start_op >= 0) {
        bcrt_target = bcrt_start_op;
        bcrt_start_op = -1;
        at = 1;
    }
    for (;;) {
        if (setjmp(bcrt_jb) == 0) {
            bcrt_running = 1;
            body(at);
            bcrt_running = 0;
            return;
        }
        /* (the procedures it was in are left, and their array scopes) */
        while (bcrt_nactive > 0) {
            array_scope_pop();
            bcrt_nactive--;
        }
        if (bcrt_ngbase) {              /* (and their GOSUBs) */
            bcrt_ngosub = bcrt_gbase[0];
            bcrt_ngbase = 0;
        }
        bcrt_ptop = NULL;
        trap_frame = NULL;
        at = 1;
    }
}

/* ON ERROR GOTO label (op: the label's), or ON ERROR GOTO 0 (op -1) */
/* (in the handler, as QBasic: GOTO 0 stops the program with the error
 * being handled; another label is the handler from now, and this one
 * still RESUMEs) */
void bcrt_on_error(int op) {
    trap_handler = op;
    if (op < 0 && trap_active) {
        error_raised_code = trap_code;
        bcrt_fail(ERR_ON_ERROR_GOTO);
    }
}

/* RESUME (next 0) or RESUME NEXT (1): to the op the error was in, or the
 * one after it, through bcrt_target */
void bcrt_resume(int next) {
    if (!trap_active) bcrt_fail(ERR_RESUME_WITHOUT_ERROR);
    trap_active = 0;
    trap_code = 0;                      /* (ERR is 0 after a RESUME, QBasic) */
    if (trap_frame) {                   /* (back into the procedure) */
        pframe_t *f = trap_frame;
        trap_frame = NULL;
        bcrt_ptop = f;
        bcrt_op = trap_saved_op;
        bcrt_line = trap_saved_line;
        bcrt_ptarget = trap_op + (next ? 1 : 0);
        longjmp(f->jb, 1);
    }
    bcrt_target = trap_op + (next ? 1 : 0);
}

/* RESUME label (op: the label's): the jump is compiled code's -- but
 * from a procedure's error, out to the main program at the label */
void bcrt_resume_label(int op) {
    if (!trap_active) bcrt_fail(ERR_RESUME_WITHOUT_ERROR);
    trap_active = 0;
    trap_code = 0;
    if (trap_frame) {
        bcrt_target = op;
        longjmp(bcrt_jb, 1);
    }
}

/* an error in a procedure, the handler set: the handler runs here; a
 * RESUME leaves it (above), and if it reaches the program's end instead,
 * the program ends */
static void bcrt_trap_proc(int code) {
    while (bcrt_nredirect > 0) eval_print_file_back(&bcrt_redirect[--bcrt_nredirect]);
    bcrt_nusing = 0;
    trap_code = code;
    trap_line = bcrt_line;
    trap_active = 1;
    trap_frame = bcrt_ptop;
    trap_op = bcrt_ptop->area[0];
    trap_saved_op = bcrt_op;
    trap_saved_line = bcrt_line;
    bcrt_target = trap_handler;
    bcrt_body(1);
    bcrt_end();
}

/* ERROR n: n is ERR, the handler's if there is one (else "ON ERROR GOTO",
 * as the interpreter reports it) */
void bcrt_error_raise(int n) {
    if (!INT16_OK(n)) bcrt_fail(ERR_OVERFLOW);
    if (n < 1 || n > 255) bcrt_fail(ERR_ILLEGAL_FUNCTION_CALL);
    if (bcrt_running && trap_handler >= 0 && !trap_active)
        bcrt_trap(n);
    trap_code = n;
    error_raised_code = n;
    trap_line = bcrt_line;
    bcrt_fail(ERR_ON_ERROR_GOTO);
}

/* ERR (which 0) and ERL (1) */


/* a value from its three words, the string's reference passing to it */
static value_t take(int lo, int hi, int t) {
    value_t v;
    union { double d; int w[2]; } u;
    v.type = (val_type_t)t;
    if (t == VAL_STRING) {
        v.sval = (sb_string_t *)(intptr_t)lo;
        return v;
    }
    u.w[0] = lo;
    u.w[1] = hi;
    if (t == VAL_INTEGER || t == VAL_LONG) v.ival = (int)u.d;
    else v.dval = u.d;
    return v;
}

/* a value as its words, its string's reference passing to the caller */
static pair_t give(const value_t *v) {
    union { double d; int w[2]; } u;
    bcrt_last = v->type;
    if (v->type == VAL_STRING)
        return (pair_t)(unsigned)(intptr_t)v->sval;
    u.d = (v->type == VAL_INTEGER || v->type == VAL_LONG) ? (double)v->ival : v->dval;
    return (pair_t)(unsigned)u.w[0] | ((pair_t)(unsigned)u.w[1] << 32);
}

/* The arrays compiled code reaches itself: a cell for each array name
 * of the program, what an element's address takes, good while
 * array_dim_generation is the cell's (an array made, erased or
 * re-dimensioned bumps it) and, for a name of a procedure's, in the
 * activation that filled it.  bc.c knows the cell's layout and
 * value_t's: an element is 12 bytes, its number or string 4 in. */
typedef struct { unsigned gen; value_t *data; int lbound[3], dims[3]; unsigned scope; } bcrt_acell_t;
_Static_assert(sizeof(bcrt_acell_t) == 36, "bc.c: the cell's layout");
_Static_assert(sizeof(value_t) == 12 && offsetof(value_t, ival) == 4 &&
               offsetof(value_t, dval) == 4 && offsetof(value_t, sval) == 4, "bc.c: value_t's layout");
#define BCRT_ACELLS 256
bcrt_acell_t bcrt_acache[BCRT_ACELLS];

/* as eval_program_with starts a program */
/* the program: bcm_main, s32-bc's -- run again from its start by RUN,
 * which comes back here (QuickBASIC's RUN: the variables cleared, the
 * files closed, the DATA read from the first again) */
static jmp_buf bcrt_restart;
int bcm_main(void);

int main(void) {
    setjmp(bcrt_restart);
    return bcm_main();
}

void bcrt_rerun(int op) {
    fflush(stdout);
    eval_event_reset();
    eval_restart_run();
    bcrt_start_op = op;
    fileio_close_all();
    while (bcrt_nactive > 0) {          /* (the procedures it was in) */
        array_scope_pop();
        bcrt_nactive--;
    }
    bcrt_ngosub = 0;
    bcrt_ngbase = 0;
    bcrt_running = 0;
    bcrt_ptop = NULL;                   /* (a RUN from a procedure leaves no frame behind, */
    trap_frame = NULL;                  /* and the error handler goes with the program) */
    trap_handler = -1;
    trap_active = 0;
    trap_code = 0;
    event_running = -1;
    longjmp(bcrt_restart, 1);           /* (bcm_main's start zeroes every variable, bcrt_start the rest) */
}

void bcrt_start(void) {
    for (int i = 0; i < BCRT_ACELLS; i++) bcrt_acache[i].gen = ~0u;
    eval_reset();
}

void bcrt_end(void) {
    fflush(stdout);
    exit(program_failed);
}

/* the type of the last result, for a type that depends on the value */
int bcrt_type(void) { return bcrt_last; }

/* a string variable's value, as a reference of the caller's own */
int bcrt_ref(int p) {
    sb_string_t *s = (sb_string_t *)(intptr_t)p;
    if (s && ++s->refcount >= FIELD_REFS) s = string_taken(s);
    return (int)(intptr_t)s;
}

void bcrt_unref(int p) {
    if (p) string_unref((sb_string_t *)(intptr_t)p);
}

/* the same for a value of a run-time type: only a string's counts */
int bcrt_vref(int lo, int t) { return t == VAL_STRING ? bcrt_ref(lo) : lo; }
void bcrt_vunref(int lo, int t) { if (t == VAL_STRING) bcrt_unref(lo); }

/* a string variable's first value */
int bcrt_str_empty(void) {
    value_t v = val_default(VAL_STRING);
    if (string_oom) bcrt_fail(string_check());
    return (int)(intptr_t)v.sval;
}

/* a string literal's value */
int bcrt_str_lit(const char *s, int len) {
    value_t v = val_string(s, len);
    if (string_oom) bcrt_fail(string_check());
    return (int)(intptr_t)v.sval;
}

pair_t bcrt_bin(int op, int alo, int ahi, int at, int blo, int bhi, int bt) {
    value_t x = take(alo, ahi, at), y = take(blo, bhi, bt), r;
    error_t e = eval_binary((binop_t)op, &x, &y, &r);
    val_clear(&x);
    val_clear(&y);
    if (e != ERR_NONE) bcrt_fail(e);
    return give(&r);
}

pair_t bcrt_un(int op, int alo, int ahi, int at) {
    value_t x = take(alo, ahi, at), r;
    error_t e = eval_unary((unaryop_t)op, &x, &r);
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
    return give(&r);
}

/* a value, as a variable of type to holds it (rounding, Overflow, Type
 * mismatch) */
pair_t bcrt_conv(int lo, int hi, int t, int to) {
    value_t slot = val_default((val_type_t)to), x = take(lo, hi, t);
    error_t e = eval_store(&slot, &x);
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
    return give(&slot);
}

/* the same, as an INTEGER or LONG variable holds it: its int */
int bcrt_convi(int lo, int hi, int t, int to) {
    value_t slot = val_default((val_type_t)to), x = take(lo, hi, t);
    error_t e = eval_store(&slot, &x);
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
    return slot.ival;
}

/* a NEXT of a DOUBLE: the sum, then whether the loop goes on */
static int for_again;
pair_t bcrt_for_step(int xlo, int xhi, int slo, int shi, int llo, int lhi) {
    value_t x = take(xlo, xhi, VAL_DOUBLE), s = take(slo, shi, VAL_DOUBLE), l = take(llo, lhi, VAL_DOUBLE);
    x.dval = for_step(x.dval, s.dval, l.dval, 0, &for_again);
    return give(&x);
}

int bcrt_for_runs(void) { return for_again; }

/* a CASE's value, for a test of type test */
pair_t bcrt_case(int lo, int hi, int t, int test) {
    value_t v = take(lo, hi, t);
    error_t e = eval_case_value((val_type_t)test, &v);
    if (e != ERR_NONE) bcrt_fail(e);
    return give(&v);
}

/* --- strings, their types known: pointers in, nothing taken (compiled
 * code lets go of what it owns), a new reference out --------------- */

int bcrt_scmp(int a, int b) {
    return string_cmp((sb_string_t *)(intptr_t)a, (sb_string_t *)(intptr_t)b);
}

int bcrt_cat(int a, int b) {
    value_t x, y, r;
    error_t e;
    x.type = y.type = VAL_STRING;
    x.sval = (sb_string_t *)(intptr_t)a;
    y.sval = (sb_string_t *)(intptr_t)b;
    e = val_add(&x, &y, &r);
    if (e != ERR_NONE) bcrt_fail(e);
    return (int)(intptr_t)r.sval;
}

static int str_result(error_t e, const value_t *r) {
    if (e == ERR_NONE) e = STRING_CHECK();
    if (e != ERR_NONE) bcrt_fail(e);
    return (int)(intptr_t)r->sval;
}

int bcrt_mid(int s, int start, int count, int has) {
    value_t r;
    error_t e = sb_mid((sb_string_t *)(intptr_t)s, start, count, has, &r);
    return str_result(e, &r);
}

int bcrt_left(int s, int n) {
    value_t r;
    error_t e = sb_left((sb_string_t *)(intptr_t)s, n, &r);
    return str_result(e, &r);
}

int bcrt_right(int s, int n) {
    value_t r;
    error_t e = sb_right((sb_string_t *)(intptr_t)s, n, &r);
    return str_result(e, &r);
}

int bcrt_chr(int code) {
    value_t r;
    error_t e = sb_chr(code, &r);
    return str_result(e, &r);
}

int bcrt_asc(int s) {
    sb_string_t *p = (sb_string_t *)(intptr_t)s;
    if (p->len == 0) bcrt_fail(ERR_ILLEGAL_FUNCTION_CALL);
    return (unsigned char)p->data[0];
}

/* a string literal, made once: the table's own reference stays, for good
 * (the program's literals, by the compiler's number for each) */
static sb_string_t **bcrt_lits;
static int bcrt_nlits;

int bcrt_lit(int id, const char *s, int len) {
    if (id >= bcrt_nlits) {
        int n = bcrt_nlits ? bcrt_nlits : 64;
        sb_string_t **t;
        while (n <= id) n *= 2;
        t = realloc(bcrt_lits, (size_t)n * sizeof *t);
        if (!t) bcrt_fail(ERR_OUT_OF_MEMORY);
        memset(t + bcrt_nlits, 0, (size_t)(n - bcrt_nlits) * sizeof *t);
        bcrt_lits = t;
        bcrt_nlits = n;
    }
    if (!bcrt_lits[id]) {
        value_t v = val_string(s, len);
        if (string_oom) bcrt_fail(string_check());
        bcrt_lits[id] = v.sval;
    }
    return (int)(intptr_t)bcrt_lits[id];
}

/* the same, as a reference of the caller's own */
int bcrt_lit_ref(int id, const char *s, int len) {
    int p = bcrt_lit(id, s, len);
    string_ref((sb_string_t *)(intptr_t)p);
    return p;
}

/* a comparison's truth, 0 or 1, where compiled code does not make it
 * itself (a string among them) */
int bcrt_cmpi(int op, int alo, int ahi, int at, int blo, int bhi, int bt) {
    value_t x = take(alo, ahi, at), y = take(blo, bhi, bt), r;
    error_t e = eval_compare((cmpop_t)op, &x, &y, &r);
    val_clear(&x);
    val_clear(&y);
    if (e != ERR_NONE) bcrt_fail(e);
    return r.ival != 0;
}

/* a SUB's or FUNCTION's activation, counted as the interpreter counts
 * them (eval_enter: Out of stack space past its depth) */
static const char *akey(const char *name, int mode, char *kb);

/* an array argument: its key where it is (array_ref_key), a copy the
 * callee's bcrt_alias takes */
int bcrt_array_ref(const char *name, int mode) {
    char kb[ARRAY_KEY_MAX], rb[ARRAY_KEY_MAX + 2];
    char *k = strdup(array_ref_key(akey(name, mode, kb), rb, sizeof rb));
    if (!k) bcrt_fail(ERR_OUT_OF_MEMORY);
    return (int)(intptr_t)k;
}

/* an array parameter, name(): the caller's array (key, from
 * bcrt_array_ref, let go here) */
void bcrt_alias(const char *name, int key) {
    error_t e = array_scope_alias(name, (const char *)(intptr_t)key);
    free((void *)(intptr_t)key);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_enter(int proc) {
    error_t e;
    if (bcrt_ngbase == bcrt_capgbase) {
        bcrt_capgbase = bcrt_capgbase ? bcrt_capgbase * 2 : 64;
        bcrt_gbase = realloc(bcrt_gbase, (size_t)bcrt_capgbase * sizeof(int));
        if (!bcrt_gbase) bcrt_fail(ERR_STACK_OVERFLOW);     /* (calls within calls past memory) */
    }
    bcrt_gbase[bcrt_ngbase++] = bcrt_ngosub;
    e = eval_enter();
    if (e != ERR_NONE) bcrt_fail(e);
    e = array_scope_push(proc, NULL, NULL);
    if (e != ERR_NONE) bcrt_fail(e);
    bcrt_nactive++;
}

void bcrt_leave(void) {
    if (bcrt_ngbase) bcrt_ngosub = bcrt_gbase[--bcrt_ngbase];
    array_scope_pop();          /* (its own arrays erased) */
    bcrt_nactive--;
}

pair_t bcrt_errvar(int which) {
    value_t v = val_integer(which ? trap_line : trap_code);
    return give(&v);
}

/* an array's name as compiled code gives it, with how it is scoped
 * there (ARRAY_MODULE, ARRAY_LOCAL, ARRAY_STATIC: bc.c decides from the
 * procedure's SHARED and STATIC and DIM SHARED), made its key */
static const char *akey(const char *name, int mode, char *kb) {
    return array_key_mode(name, mode, kb, ARRAY_KEY_MAX);
}

/* an array element passed by reference, its value back after the call
 * where the array still has it (call_proc_values) */
void bcrt_elem_back(const char *name, int n, int i0, int i1, int i2, int lo, int hi, int t, int mode) {
    value_t x = take(lo, hi, t), *slot;
    int ix[3] = { i0, i1, i2 };
    char kb[ARRAY_KEY_MAX];
    sb_array_t *arr = array_find(name = akey(name, mode, kb));
    error_t e = ERR_NONE;
    if (arr && arr->ndims == n && array_get(name, ix, n, &slot) == ERR_NONE)
        e = eval_store_fixed(slot, &x, arr->fixlen);
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* a record's field, or a STRING * n variable's string, passed by
 * reference and copied in: its value back (n: its length, 0 for a number) */
void bcrt_field_back(int ea, int lo, int hi, int t, int n) {
    value_t x = take(lo, hi, t);
    error_t e = eval_store_fixed((value_t *)(intptr_t)ea, &x, n);
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
}
int bcrt_record_ref(int p) {
    record_ref((sb_record_t *)(intptr_t)p);
    return p;
}

/* (an element of more than three dimensions: its subscripts in ix) */
void bcrt_elem_back_n(const char *name, int n, int *ix, int lo, int hi, int t, int mode) {
    value_t x = take(lo, hi, t), *slot;
    char kb[ARRAY_KEY_MAX];
    sb_array_t *arr = array_find(name = akey(name, mode, kb));
    error_t e = ERR_NONE;
    if (arr && arr->ndims == n && array_get(name, ix, n, &slot) == ERR_NONE)
        e = eval_store_fixed(slot, &x, arr->fixlen);
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* LBOUND or UBOUND (upper) of array name's dimension dim */
pair_t bcrt_bound(const char *name, int dim, int upper, int mode) {
    value_t r;
    char kb[ARRAY_KEY_MAX];
    error_t e = eval_bound(akey(name, mode, kb), dim, upper, &r);
    if (e != ERR_NONE) bcrt_fail(e);
    return give(&r);
}

/* --- console statements: the interpreter's actions (eval.c) ---------- */

void bcrt_cls(void) { eval_cls(); }

/* DRAW s$ (eval_draw), the string taken */
void bcrt_draw(int lo, int hi, int t) {
    value_t v = take(lo, hi, t);
    error_t e = eval_draw(&v);
    val_clear(&v);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* CLS mode (eval_cls_mode) */
void bcrt_cls_mode(int m) {
    error_t e = eval_cls_mode(m);
    if (e != ERR_NONE) bcrt_fail(e);
}

int bcrt_cursor_row(void) { return eval_cursor_row(); }
int bcrt_cursor_col(void) { return eval_cursor_col(); }

void bcrt_locate(int row, int col) {
    error_t e = eval_locate(row, col);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_color_begin(void) {
    error_t e = eval_color_begin();
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_color_fg(int c) {
    error_t e = eval_color_fg(c);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_color_bg(int c) {
    error_t e = eval_color_bg(c);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_color(int fg, int bg, int has_fg, int has_bg) { eval_color(fg, bg, has_fg, has_bg); }

/* LINE INPUT's line, a string of the caller's */
int bcrt_line_input(const char *prompt, int same_line) {
    value_t v;
    error_t e = eval_line_input(prompt, same_line, &v);
    if (e != ERR_NONE) bcrt_fail(e);
    return (int)(intptr_t)v.sval;
}

void bcrt_write_comma(void) { print_text(","); }
void bcrt_write_end(void) { print_text("\n"); }

void bcrt_write_val(int lo, int hi, int t) {
    value_t x = take(lo, hi, t);
    eval_write_value(&x);
    val_clear(&x);
}

/* SLEEP v (has 0: SLEEP alone) */
void bcrt_sleep(int lo, int hi, int t, int has) {
    value_t x = take(lo, hi, t);
    error_t e = eval_sleep(has ? &x : NULL);
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_width(int has_w, int w, int has_rows, int rows) {
    error_t e = eval_width(has_w, w, has_rows, rows);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_view_print(int has, int top, int bottom) {
    error_t e = eval_view_print(has, top, bottom);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* CLEAR's arrays (compiled code clears its own variables) */
void bcrt_clear(void) {
    eval_clear();
    trap_handler = -1;
    trap_active = 0;
    bcrt_ngosub = bcrt_ngbase ? bcrt_gbase[bcrt_ngbase - 1] : 0;
}

/* PRINT USING (sbasic's using.c): the format, each item's value, the
 * end (n: how many items there were).  A stack: an item's evaluation may
 * PRINT USING too (a FUNCTION). */
static using_t bcrt_using[16];

void bcrt_using_begin(int lo, int hi, int t) {
    value_t f = take(lo, hi, t);
    error_t e;
    if (bcrt_nusing == 16) bcrt_fail(ERR_STACK_OVERFLOW);
    e = using_begin(&bcrt_using[bcrt_nusing], &f);
    val_clear(&f);
    if (e != ERR_NONE) bcrt_fail(e);
    bcrt_nusing++;
}

void bcrt_using_end(int n) {
    error_t e = n == 0 ? using_put(&bcrt_using[bcrt_nusing - 1], NULL) : ERR_NONE;
    using_end(&bcrt_using[--bcrt_nusing]);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_using_put(int lo, int hi, int t) {
    value_t x = take(lo, hi, t);
    error_t e = using_put(&bcrt_using[bcrt_nusing - 1], &x);
    val_clear(&x);
    if (e != ERR_NONE) {
        bcrt_using_end(1);
        bcrt_fail(e);
    }
}

/* MID$(v$, start[, n]) = r$ (exec_mid_assign): whether start is in v$
 * (else nothing is evaluated, nothing changes); n's check; the new
 * string of v$'s length -- old, the variable's own, not taken */
/* a MID$'s place or length: an INTEGER */
void bcrt_mid_int(int n) { if (!INT16_OK(n)) bcrt_fail(ERR_OVERFLOW); }

static int kept(int old, sb_string_t *now);

/* (has: a length given) */
int bcrt_mid_set(int old, int start, int n, int has, int lo, int hi, int t) {
    sb_string_t *o = (sb_string_t *)(intptr_t)old;
    value_t r = take(lo, hi, t), res;
    int maxlen = o->len - (start - 1);
    error_t e;
    if (start < 1 || start > o->len || (has && n < 0)) e = ERR_ILLEGAL_FUNCTION_CALL;
    else {
        if (has && n < maxlen) maxlen = n;
        e = eval_mid_set(o, start - 1, o->len, maxlen, &r, &res);
    }
    val_clear(&r);
    if (e != ERR_NONE) bcrt_fail(e);
    return kept(old, res.sval);
}

/* --- files: the interpreter's (fileio.c, eval.c) ----------------------- */

/* OPEN name FOR mode AS #handle [LEN = n]: the name a string (held until
 * the handle is evaluated), then the open, then a RANDOM file's length */
static value_t bcrt_open_held;

void bcrt_open_name(int lo, int hi, int t) {
    value_t f = take(lo, hi, t);
    if (f.type != VAL_STRING) { val_clear(&f); bcrt_fail(ERR_TYPE_MISMATCH); }
    val_clear(&bcrt_open_held);
    bcrt_open_held = f;
}

/* OPEN's mode, when it is a string: for the bcrt_open after */
static int bcrt_open_how;
void bcrt_open_mode(int lo, int hi, int t) {
    value_t m = take(lo, hi, t);
    error_t e = fileio_mode(&m, &bcrt_open_how);
    val_clear(&m);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* (mode -1: bcrt_open_mode's) */
void bcrt_open(int handle, int mode, int reclen) {
    error_t e = fileio_open(bcrt_open_held.sval, mode < 0 ? bcrt_open_how : mode, handle, reclen);
    val_clear(&bcrt_open_held);
    bcrt_open_held = val_default(VAL_INTEGER);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_close(int handle) {
    error_t e = fileio_close(handle);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_pfile_begin(int handle) {
    error_t e;
    if (bcrt_nredirect == 16) bcrt_fail(ERR_STACK_OVERFLOW);
    e = eval_print_file_begin(handle, &bcrt_redirect[bcrt_nredirect]);
    if (e != ERR_NONE) bcrt_fail(e);
    bcrt_nredirect++;
}

/* LPRINT's output: the printer's (eval_lprint_begin), ended as PRINT #'s */
void bcrt_lprint_begin(void) {
    if (bcrt_nredirect == 16) bcrt_fail(ERR_STACK_OVERFLOW);
    eval_lprint_begin(&bcrt_redirect[bcrt_nredirect++]);
}

/* the end of PRINT #, or (write) of WRITE # */
void bcrt_pfile_end(int write) {
    print_redirect_t *r = &bcrt_redirect[--bcrt_nredirect];
    error_t e = write ? eval_write_file_end(r) : eval_print_file_end(r);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* INPUT #'s next field, for a target of type t */
pair_t bcrt_input_field(int handle, int t) {
    value_t v;
    error_t e = eval_input_field(handle, (val_type_t)t, &v);
    if (e != ERR_NONE) bcrt_fail(e);
    return give(&v);
}

int bcrt_line_input_file(int handle) {
    value_t v;
    error_t e = eval_line_input_file(handle, &v);
    if (e != ERR_NONE) bcrt_fail(e);
    return (int)(intptr_t)v.sval;
}

/* SEEK #'s file, or (getput) GET's or PUT's: open, and for that */
void bcrt_file_check(int handle, int getput) {
    file_handle_t *f;
    error_t e = getput ? fileio_getput(handle, &f) : fileio_get(handle, &f);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_file_seek(int handle, int pos) {
    error_t e = fileio_seek(handle, pos);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* GET's value of type t (a string's as long as cur, the variable's own
 * string, not taken, or a STRING * n's n) */
pair_t bcrt_get_val(int handle, int t, int cur, int fixlen) {
    value_t v;
    sb_string_t *c = (sb_string_t *)(intptr_t)cur;
    error_t e = eval_get_value(handle, (val_type_t)t, c ? c->len : 0, fixlen, &v);
    if (e != ERR_NONE) bcrt_fail(e);
    return give(&v);
}

void bcrt_put_val(int handle, int lo, int hi, int t, int fixlen) {
    value_t x = take(lo, hi, t);
    error_t e = eval_put_value(handle, &x, fixlen);
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* GET # and PUT # of a record (eval_get_record, eval_put_record), and of a
 * RANDOM file's record buffer */
void bcrt_get_record(int handle, int rec) {
    error_t e = eval_get_record(handle, (sb_record_t *)(intptr_t)rec);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_put_record(int handle, int rec) {
    error_t e = eval_put_record(handle, (sb_record_t *)(intptr_t)rec);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_getput_buffer(int handle, int put) {
    error_t e = put ? fileio_put_buffer(handle) : fileio_get_buffer(handle);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* FIELD's next width AS a variable, old its string (not taken): the string
 * it has now (its own again, once the statement has failed) */
int bcrt_field(int width, int old) {
    sb_string_t *s;
    error_t e = fileio_field_item(width, &s);
    if (e != ERR_NONE) bcrt_fail(e);
    if (!s) { s = (sb_string_t *)(intptr_t)old; string_ref(s); }
    return (int)(intptr_t)s;
}

/* a string changed by LSET, RSET or MID$ =: old's place taken by now -- or
 * old itself, its bytes changed, when it is a FIELD's */
static int kept(int old, sb_string_t *now) {
    sb_string_t *o = (sb_string_t *)(intptr_t)old;
    if (!o || !eval_field_keep(o, now)) return (int)(intptr_t)now;
    string_unref(now);
    string_ref(o);
    return old;
}

/* LSET (left) / RSET: the variable's string's length (cur, not taken),
 * and the new string */
int bcrt_strlen(int cur) { return cur ? ((sb_string_t *)(intptr_t)cur)->len : 0; }

int bcrt_lrset(int cur, int lo, int hi, int t, int left) {
    value_t nv = take(lo, hi, t), r;
    error_t e = eval_lrset(bcrt_strlen(cur), &nv, left, &r);
    val_clear(&nv);
    if (e != ERR_NONE) bcrt_fail(e);
    return kept(cur, r.sval);
}

void bcrt_kill(int lo, int hi, int t) {
    value_t f = take(lo, hi, t);
    error_t e = f.type == VAL_STRING ? fileio_kill(f.sval) : ERR_TYPE_MISMATCH;
    val_clear(&f);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_name(int alo, int ahi, int at, int blo, int bhi, int bt) {
    value_t a = take(alo, ahi, at), b = take(blo, bhi, bt);
    error_t e = a.type == VAL_STRING && b.type == VAL_STRING
                ? fileio_rename(a.sval, b.sval) : ERR_TYPE_MISMATCH;
    val_clear(&a);
    val_clear(&b);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* CHDIR, MKDIR, RMDIR (kind: the statement's number) */
void bcrt_dir(int kind, int lo, int hi, int t) {
    value_t p = take(lo, hi, t);
    error_t e = eval_dir(kind, &p);
    val_clear(&p);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_shell(int has, int lo, int hi, int t) {
    value_t c = take(lo, hi, t);
    error_t e = eval_shell(has ? &c : NULL);
    val_clear(&c);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_clear_stack(int n) {
    error_t e = eval_clear_stack(n);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_poke(int offset, int v) {
    error_t e = eval_poke(offset, v);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* VARPTR (which 0), VARSEG (1), SADD (2): the variable by its slot, of
 * BASIC type ty (f: where a field of the record begins, else -1) */
static int addr_result(int which, int seg, int off) {
    return which == 1 ? seg : (short)off;
}

int bcrt_addr_var(int which, int ty, void *slot, int fixlen, int f) {
    int seg, off, byte = 0;
    error_t e;
    int kind = ty == VAL_INTEGER ? PC_INT : ty == VAL_LONG ? PC_LONG : ty == VAL_SINGLE ? PC_FLOAT :
               ty == VAL_DOUBLE ? PC_DOUBLE : ty == VAL_STRING ? PC_STRING : PC_RECORD;
    if (kind == PC_RECORD) {
        sb_record_t *r = *(sb_record_t **)slot;
        if (!r) bcrt_fail(ERR_UNDEFINED_VAR);
        if (f >= 0) byte = f;
    }
    e = which == 2 ? pc_addr_chars(kind, slot, &seg, &off) : pc_addr_var(kind, slot, fixlen, byte, &seg, &off);
    if (e != ERR_NONE) bcrt_fail(e);
    return addr_result(which, seg, off);
}

/* ... the element at ea of array name */
int bcrt_addr_elem(int which, const char *name, int mode, value_t *ea, int f) {
    char kb[ARRAY_KEY_MAX];
    sb_array_t *arr = array_find(akey(name, mode, kb));
    int seg, off, byte = 0;
    error_t e;
    if (!arr) bcrt_fail(ERR_SUBSCRIPT_OUT_OF_RANGE);
    if (f >= 0) {
        if (ea->type != VAL_RECORD) bcrt_fail(ERR_TYPE_MISMATCH);
        byte = f;
    }
    e = which == 2 ? pc_addr_chars(PC_VALUE, ea, &seg, &off)
                   : pc_addr_elem(arr, (int)(ea - arr->data), byte, &seg, &off);
    if (e != ERR_NONE) bcrt_fail(e);
    return addr_result(which, seg, off);
}

/* a setting's arguments, then the setting (eval_setting) */
static value_t bcrt_set_v[5];
static int bcrt_set_n;
void bcrt_setting_arg(int lo, int hi, int t) { bcrt_set_v[bcrt_set_n++] = take(lo, hi, t); }

void bcrt_setting(const char *what) {
    error_t e = eval_setting(what, bcrt_set_v, bcrt_set_n);
    while (bcrt_set_n > 0) val_clear(&bcrt_set_v[--bcrt_set_n]);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_bsave(int flo, int fhi, int ft, int olo, int ohi, int ot, int llo, int lhi, int lt) {
    value_t f = take(flo, fhi, ft), o = take(olo, ohi, ot), l = take(llo, lhi, lt);
    error_t e = eval_bsave(&f, &o, &l);
    val_clear(&f);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_bload(int flo, int fhi, int ft, int olo, int ohi, int ot, int has_offset) {
    value_t f = take(flo, fhi, ft), o = take(olo, ohi, ot);
    error_t e = eval_bload(&f, has_offset ? &o : NULL);
    val_clear(&f);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* OUT and WAIT: the ports the machine model knows (machine.c) */
void bcrt_out(int port, int v) {
    error_t e = pc_out(port, v);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_wait(int port, int a, int b) {
    error_t e = pc_wait(port, a, b);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_def_seg(int seg) {
    error_t e = pc_def_seg(seg);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* --- graphics: the interpreter's (eval_gfx, eval_screen) --------------- */

void bcrt_screen(int mode) {
    error_t e = eval_screen(mode);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* a double from its two words */
static double dwords_of(int lo, int hi) {
    union { double d; int w[2]; } u;
    u.w[0] = lo;
    u.w[1] = hi;
    return u.d;
}

/* GET (x1, y1)-(x2, y2), a or PUT (x, y), a, action (eval_gfx_getput):
 * steps bit 0 the first point's STEP, bit 1 the second's; a, array
 * name's element of n subscripts (none: its first) */
void bcrt_gfx_getput(int put, int steps, int action, int x1l, int x1h, int y1l, int y1h,
                     int x2l, int x2h, int y2l, int y2h,
                     const char *name, int mode, int n, int i0, int i1, int i2) {
    int ix[3] = { i0, i1, i2 };
    char kb[ARRAY_KEY_MAX];
    gfx_op_t g = { put ? STMT_GFX_PUT : STMT_GFX_GET, dwords_of(x1l, x1h), dwords_of(y1l, y1h),
                   dwords_of(x2l, x2h), dwords_of(y2l, y2h), -1, -1, 1, 0, 0,
                   steps & 1, (steps >> 1) & 1, 1, action, 0 };
    error_t e = eval_gfx_getput(&g, akey(name, mode, kb), n, ix);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* flags: has_x1, has_color, has_aux, step1, step2, has_from, preset, from bit 0 */
/* CIRCLE (exec_gfx's): flags bit 0 a color given, 1 STEP, 2 a start, 3
 * an end, 4 an aspect; each number a double's two words */
void bcrt_circle(int flags, int color, int xl, int xh, int yl, int yh, int rl, int rh,
                 int sl, int sh, int el, int eh, int al, int ah) {
    gfx_op_t g = { STMT_CIRCLE, dwords_of(xl, xh), dwords_of(yl, yh), dwords_of(rl, rh), 0,
                   color, -1, 1, flags & 1, 0, (flags >> 1) & 1, 0, 0, 0, 0,
                   dwords_of(sl, sh), dwords_of(el, eh), dwords_of(al, ah),
                   (flags >> 2) & 1, (flags >> 3) & 1, (flags >> 4) & 1 };
    error_t e = eval_gfx(&g);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* the points' coordinates as evaluated, each a double's two words (eval_gfx
 * rounds them, or maps them through a WINDOW) */
void bcrt_gfx(int type, int flags, int box, int color, int aux, int x1l, int x1h, int y1l, int y1h,
              int x2l, int x2h, int y2l, int y2h) {
    gfx_op_t g = { type, dwords_of(x1l, x1h), dwords_of(y1l, y1h), dwords_of(x2l, x2h),
                   dwords_of(y2l, y2h), color, aux, flags & 1, (flags >> 1) & 1, (flags >> 2) & 1,
                   (flags >> 3) & 1, (flags >> 4) & 1, (flags >> 5) & 1, box, (flags >> 6) & 1 };
    error_t e = eval_gfx(&g);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_play(int lo, int hi, int t) {
    value_t v = take(lo, hi, t);
    error_t e = eval_play(&v);
    val_clear(&v);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_sound(int fl, int fh, int ft, int dl, int dh, int dt) {
    value_t f = take(fl, fh, ft), d = take(dl, dh, dt);
    error_t e = eval_sound(&f, &d);
    val_clear(&f);
    val_clear(&d);
    if (e != ERR_NONE) bcrt_fail(e);
}

int bcrt_varptr_str(int ty, int off) {
    value_t v = eval_varptr_str((val_type_t)ty, off);
    return (int)(intptr_t)v.sval;
}

void bcrt_line_style(int lo, int hi, int t) {
    value_t m = take(lo, hi, t);
    error_t e = eval_line_style(&m);
    val_clear(&m);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* PAINT (flags: 1 a paint, 2 a border, 4 a background, 8 STEP) */
void bcrt_paint(int flags, int xl, int xh, int yl, int yh, int plo, int phi, int pt, int border,
                int blo, int bhi, int bt) {
    value_t paint = take(plo, phi, pt), bg = take(blo, bhi, bt);
    int color = -1;
    error_t e = flags & 1 && paint.type != VAL_STRING ? val_to_integer(&paint, &color) : ERR_NONE;
    if (e == ERR_NONE) {
        gfx_op_t g = { STMT_PAINT, dwords_of(xl, xh), dwords_of(yl, yh), 0, 0, color, border, 1, flags & 1,
                       (flags >> 1) & 1, (flags >> 3) & 1, 0, 0, 0, 0 };
        e = eval_paint(&g, flags & 1 ? &paint : NULL, flags & 4 ? &bg : NULL);
    }
    val_clear(&paint);
    val_clear(&bg);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* --- records (TYPE): the interpreter's sb_record_t ----------------------- */

_Static_assert(offsetof(sb_record_t, fields) == 12, "bc.c: a record's fields 12 in");

/* the TYPEs that have run, as bc.c numbers them */
static rec_shape_t **shapes;
static int nshapes;

static const rec_shape_t *shape_of(int t) {
    if (t < 0 || t >= nshapes || !shapes[t]) bcrt_fail(ERR_UNDEFINED_TYPE);
    return shapes[t];
}

/* TYPE t has run: DIM AS t may make one.  Its n fields are bc.c's
 * type_sig: a letter each ('A' + val_type_t), then a STRING * n's n, or
 * a record's TYPE, one that has run */
void bcrt_type_ran(int t, const char *sig, int n) {
    rec_shape_t *sh;
    if (t < nshapes && shapes[t]) return;
    if (t >= nshapes) {
        rec_shape_t **g = realloc(shapes, (size_t)(t + 1) * sizeof *g);
        if (!g) bcrt_fail(ERR_OUT_OF_MEMORY);
        shapes = g;
        while (nshapes <= t) shapes[nshapes++] = NULL;
    }
    sh = malloc(sizeof *sh + (size_t)n * sizeof *sh->fields);
    if (!sh) bcrt_fail(ERR_OUT_OF_MEMORY);
    sh->type_idx = t;
    sh->n = n;
    for (int i = 0; i < n; i++) {
        rec_field_t *f = &sh->fields[i];
        f->type = (val_type_t)(*sig++ - 'A');
        f->len = 0;
        while (*sig >= '0' && *sig <= '9') f->len = f->len * 10 + (*sig++ - '0');
        f->shape = f->type == VAL_RECORD ? shape_of(f->len) : NULL;
    }
    shapes[t] = sh;
}

/* DIM v AS t: a record, its fields 0 or empty, a STRING * n n CHR$(0)s
 * (exec_dim_as_type) */
int bcrt_record_new(int t) {
    sb_record_t *r = eval_record_make(shape_of(t));
    error_t e = STRING_CHECK();
    if (e != ERR_NONE) bcrt_fail(e);
    return (int)(intptr_t)r;
}

/* DIM a(...) AS t: its elements records (eval_array_records) */
void bcrt_dim_records(const char *name, int mode, int t) {
    char kb[ARRAY_KEY_MAX];
    error_t e = eval_array_records(akey(name, mode, kb), shape_of(t));
    if (e != ERR_NONE) bcrt_fail(e);
}

/* LSET dst = src, two records (eval_record_lset) */
void bcrt_record_lset(int dst, int src) {
    error_t e;
    if (!dst || !src) bcrt_fail(ERR_TYPE_MISMATCH);
    e = eval_record_lset((sb_record_t *)(intptr_t)dst, (const sb_record_t *)(intptr_t)src);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* a main program's DIM of constant bounds: QuickBASIC's static array */
void bcrt_array_static(const char *name) { array_mark_fixed(name); }

/* DIM a(...) AS STRING * n (eval_array_fixed) */
void bcrt_dim_fixed(const char *name, int mode, int n) {
    char kb[ARRAY_KEY_MAX];
    error_t e = eval_array_fixed(akey(name, mode, kb), n);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* b = a, two records: a's fields into b's (record_store) */
void bcrt_record_copy(int dst, int src) {
    value_t d, r;
    error_t e;
    if (!dst || !src) bcrt_fail(ERR_TYPE_MISMATCH);
    d.type = r.type = VAL_RECORD;
    d.rval = (sb_record_t *)(intptr_t)dst;
    r.rval = (sb_record_t *)(intptr_t)src;
    e = eval_record_copy(&d, &r);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* string p (its reference taken) made a STRING * n's: cut, or padded
 * with spaces */
int bcrt_fix(int p, int n) {
    value_t v;
    error_t e;
    v.type = VAL_STRING;
    v.sval = (sb_string_t *)(intptr_t)p;
    e = eval_fix_string(&v, n);
    if (e != ERR_NONE) bcrt_fail(e);
    return (int)(intptr_t)v.sval;
}

/* DIM x AS STRING * n: x n CHR$(0)s, unless it is n characters already
 * (a DIM met again: a declaration) */
int bcrt_fixinit(int p, int n) {
    value_t v;
    if (p && ((sb_string_t *)(intptr_t)p)->len == n) return p;
    bcrt_unref(p);
    v = eval_fixed_value(n);
    return (int)(intptr_t)v.sval;
}

void bcrt_record_unref(int p) {
    if (p) record_unref((sb_record_t *)(intptr_t)p);
}

/* a letter's DEFtype, set as the program starts (after bcrt_start) */
void bcrt_deftype(int letter, int t) { eval_deftype((char)letter, (val_type_t)t); }

void bcrt_randomize(int has_seed, double seed) {
    error_t e = eval_randomize(has_seed, seed);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* RND(n) (has_n) or RND: the interpreter's generator (fn_rnd) */
double bcrt_rnd(double n, int has_n) { return sb_rnd_of(n, has_n); }

/* INT and FIX of a float (fn_int, fn_fix) */
double bcrt_floor(double d) { return floor(d); }
double bcrt_trunc(double d) { return trunc(d); }

/* a float not a whole number in range (or not a number) made an int,
 * as val_to_integer makes it: Overflow, or rounded half to even */
int bcrt_d2i(double d) {
    if (!(d < 2147483647.5 && d >= -2147483648.5)) bcrt_fail(ERR_OVERFLOW);
    return (int)val_rint(d);
}

/* an error compiled code finds itself (Overflow, Division by zero) */
void bcrt_err(int e) {
    bcrt_fail((error_t)e);
}

/* an error compiled code found itself: its number, and its line above it */
void bcrt_err_at(int at) {
    error_at = at >> 8;
    bcrt_fail((error_t)(at & 255));
}

int bcrt_true(int lo, int hi, int t) {
    value_t x = take(lo, hi, t);
    int r = val_is_true(&x);
    val_clear(&x);
    return r;
}

void bcrt_print_val(int lo, int hi, int t) {
    value_t x = take(lo, hi, t);
    error_t e = print_value(&x, 0, bcrt_width_now());
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* (items whose type the program's text settles) */
void bcrt_print_int(int n) { print_int(n, bcrt_width_now()); }

void bcrt_print_str(int s) { print_string((sb_string_t *)(intptr_t)s, bcrt_width_now()); }

void bcrt_print_comma(void) { print_comma(bcrt_width_now()); }

void bcrt_print_nl(void) { print_text("\n"); }

/* TAB(n) or SPC(n) as a PRINT item: the builtin's value, printed as one
 * (print_value's tab_spc) */
void bcrt_print_tab(const char *name, int lo, int hi, int t) {
    value_t arg = take(lo, hi, t);
    int n;
    error_t e = val_to_integer(&arg, &n);
    val_clear(&arg);
    if (e == ERR_NONE) e = print_tab_spc(name[0] == 'S', n);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* a builtin function, as the interpreter's EXPR_CALL reaches it
 * (builtin_call): n of three arguments */
pair_t bcrt_fn(const char *name, int n, int alo, int ahi, int at, int blo, int bhi, int bt,
               int clo, int chi, int ct) {
    value_t args[3], out;
    error_t e;
    args[0] = take(alo, ahi, at);
    args[1] = take(blo, bhi, bt);
    args[2] = take(clo, chi, ct);
    e = builtin_call(name, args, n, &out);
    for (int i = 0; i < 3; i++) val_clear(&args[i]);
    if (e != ERR_NONE) bcrt_fail(e);
    return give(&out);
}

/* GOSUB and RETURN: the return points are the compiled program's own,
 * numbered; the stack is the interpreter's depth (MAX_GOSUB_DEPTH) and
 * errors */
#define BCRT_GOSUB_DEPTH 16384
static int *bcrt_gosubs;                /* (grows to BCRT_GOSUB_DEPTH) */
static int bcrt_gosub_room;
/* the return point of a trap's handler: none, so the body returns */
#define BCRT_EVENT_RETURN (-1)


void bcrt_gosub(int k) {
    if (bcrt_ngosub == bcrt_gosub_room) {
        int room = bcrt_gosub_room ? 2 * bcrt_gosub_room : 64;
        int *p = bcrt_gosub_room < BCRT_GOSUB_DEPTH ? realloc(bcrt_gosubs, (size_t)room * sizeof *p) : NULL;
        if (!p) {
            trap_handler = -1;          /* (QBasic traps no GOSUB that is out of stack) */
            bcrt_fail(ERR_STACK_OVERFLOW);
        }
        bcrt_gosubs = p;
        bcrt_gosub_room = room;
    }
    bcrt_gosubs[bcrt_ngosub++] = k;
}

int bcrt_return(void) {
    int k;
    if (bcrt_ngosub <= (bcrt_ngbase ? bcrt_gbase[bcrt_ngbase - 1] : 0)) bcrt_fail(ERR_RETURN_WITHOUT_GOSUB);
    k = bcrt_gosubs[--bcrt_ngosub];
    if (k == BCRT_EVENT_RETURN) event_returned = 1;     /* (no return point: the body returns, to event_run) */
    return k;
}

/* RETURN label: from a trap's handler it goes on from the label with the
 * trap released, and event_run is never returned to: QBasic abandons what
 * was going */
void bcrt_return_label(void) {
    int k;
    if (bcrt_ngosub <= (bcrt_ngbase ? bcrt_gbase[bcrt_ngbase - 1] : 0)) bcrt_fail(ERR_RETURN_WITHOUT_GOSUB);
    k = bcrt_gosubs[--bcrt_ngosub];
    if (k == BCRT_EVENT_RETURN && event_running >= 0) {
        eval_event_done(event_running);
        event_running = -1;
    }
}

/* --- CHAIN: the rules are eval.c's; the next program is BASIC's text, so it
 * runs in the interpreter this program carries (chain.c's eval_chain_go,
 * whose object brings the parser in only with a program that chains). --- */
void bcrt_chain_check(int lo, int hi, int t) {
    value_t f = take(lo, hi, t);
    error_t e = eval_chain_check(&f);
    val_clear(&f);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_carry_var(int ty, void *slot, int fixlen) {
    value_t v;
    memset(&v, 0, sizeof v);
    v.type = (val_type_t)ty;
    switch (ty) {
    case VAL_INTEGER: case VAL_LONG: v.ival = *(int *)slot; break;
    case VAL_SINGLE: v.dval = *(float *)slot; break;
    case VAL_DOUBLE: memcpy(&v.dval, slot, 8); break;
    case VAL_STRING: {
        sb_string_t *s = *(sb_string_t **)slot;
        v.sval = s ? s : string_empty();
        break;
    }
    default: v.rval = *(sb_record_t **)slot; break;
    }
    if (ty == VAL_RECORD && !v.rval) return;
    eval_carry_value(&v, fixlen);
}

void bcrt_carry_array(const char *name, int ty) { eval_carry_array(name, (val_type_t)ty); }

/* --- event traps: the rules are eval.c's ------------------------------ */

/* trap's handler, the main program's statements from op, with whatever
 * procedure was going still under it; an error in them is trapped in here,
 * so it does not leave what is underneath */
static void event_run(int trap, int op) {
    jmp_buf jb;
    pframe_t *ptop = bcrt_ptop, *frame = trap_frame;
    int saved_op = bcrt_op, saved_line = bcrt_line, target = bcrt_target;
    int nactive = bcrt_nactive, ngbase = bcrt_ngbase, outer = event_running;
    memcpy(&jb, &bcrt_jb, sizeof jb);
    event_running = trap;
    bcrt_ptop = NULL;
    trap_frame = NULL;
    if (array_scope_push(0, NULL, NULL) != ERR_NONE) bcrt_fail(ERR_OUT_OF_MEMORY);
    bcrt_gosub(BCRT_EVENT_RETURN);
    bcrt_target = op;
    if (setjmp(bcrt_jb) != 0) {         /* (an error trapped: the procedures since left) */
        while (bcrt_nactive > nactive) {
            array_scope_pop();
            bcrt_nactive--;
        }
        if (bcrt_ngbase > ngbase) {
            bcrt_ngosub = bcrt_gbase[ngbase];
            bcrt_ngbase = ngbase;
        }
        bcrt_ptop = NULL;
        trap_frame = NULL;
    }
    event_returned = 0;
    bcrt_body(1);
    if (!event_returned) bcrt_end();    /* (off the program's end: it ends) */
    event_returned = 0;
    memcpy(&bcrt_jb, &jb, sizeof jb);
    array_scope_pop();
    if (event_running >= 0) eval_event_done(event_running);
    event_running = outer;
    bcrt_ptop = ptop;
    trap_frame = frame;
    bcrt_op = saved_op;
    bcrt_line = saved_line;
    bcrt_target = target;
}

void bcrt_event_poll(void) {
    int target, trap;
    if (!eval_events_armed || !bcrt_running) return;
    if (trap_active) { eval_event_look(); return; }
    trap = eval_event_next(&target);
    if (trap >= 0) event_run(trap, target);
}

void bcrt_event_on(int kind, int lo, int hi, int t, int op) {
    value_t n = take(lo, hi, t);
    int v = 0;
    error_t e = val_to_integer(&n, &v);
    if (e == ERR_NONE) e = eval_event_on(kind, v, op);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_event_set(int kind, int lo, int hi, int t, int action) {
    value_t n = take(lo, hi, t);
    int v = 0;
    error_t e = val_to_integer(&n, &v);
    if (e == ERR_NONE) e = eval_event_set(kind, v, action);
    if (e != ERR_NONE) bcrt_fail(e);
}

void bcrt_key_define(int lo, int hi, int t, int slo, int shi, int st) {
    value_t n = take(lo, hi, t), s = take(slo, shi, st);
    int v = 0;
    error_t e = val_to_integer(&n, &v);
    if (e == ERR_NONE) e = eval_key_define(v, &s);
    val_clear(&s);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* --- arrays: the interpreter's own (array.c), by name ----------------- */

#include "array.h"

/* DIM / REDIM name(lo TO up, ...) AS type, its bounds integers checked
 * (bcrt_dim_range).  in_place: a static DIM met when it runs, a
 * declaration unless ERASE took the array away (exec_dim). */
void bcrt_dim(const char *name, int type, int n, int in_place, int redim, int preserve,
              int l0, int l1, int l2, int u0, int u1, int u2, int mode) {
    int lo[3] = { l0, l1, l2 }, up[3] = { u0, u1, u2 };
    char kb[ARRAY_KEY_MAX];
    error_t e;
    if (!array_is_param(name)) name = akey(name, mode, kb);     /* (a REDIM's: by its name, array_redim) */
    if (in_place && array_standing(name)) return;
    e = eval_dim(name, (val_type_t)type, n, lo, up, redim, preserve);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* DIM / REDIM of more than three dimensions: the bounds in b, n lower
 * then n upper */
void bcrt_dim_n(const char *name, int type, int n, int in_place, int redim, int preserve,
                const int *b, int mode) {
    char kb[ARRAY_KEY_MAX];
    error_t e;
    if (!array_is_param(name)) name = akey(name, mode, kb);     /* (a REDIM's: by its name, array_redim) */
    if (in_place && array_standing(name)) return;
    e = eval_dim(name, (val_type_t)type, n, b, b + n, redim, preserve);
    if (e != ERR_NONE) bcrt_fail(e);
}

/* name(subscripts in sx, n of them, more than three): its element's
 * address, as array_get finds it (eval_array_for: an implicit one made;
 * each subscript in its dimension, else Subscript out of range) */
int bcrt_elem_n(const char *name, int n, int ty, int mode, const int *sx) {
    sb_array_t *arr;
    char kb[ARRAY_KEY_MAX];
    int flat = 0;
    error_t e = eval_array_for(name = akey(name, mode, kb), n, &arr);
    if (e != ERR_NONE) bcrt_fail(e);
    if ((int)arr->elem_type != ty) {
        fprintf(stderr, "s32-bc: internal: %s has elements of type %d, not %d\n", name, arr->elem_type, ty);
        exit(1);
    }
    for (int i = 0; i < n; i++) {
        unsigned x = (unsigned)(sx[i] - arr->lbound[i]);
        if (x >= (unsigned)arr->dims[i]) bcrt_fail(ERR_SUBSCRIPT_OUT_OF_RANGE);
        flat = flat * arr->dims[i] + (int)x;
    }
    return (int)(intptr_t)&arr->data[flat];
}

void bcrt_dim_range(int lower, int upper) {
    error_t e = eval_dim_range(lower, upper);
    if (e != ERR_NONE) bcrt_fail(e);
}

int bcrt_option_base_now(void) { return eval_option_base(); }

/* cell id's array, name(n subscripts) (eval_array_for: an implicit one
 * made), of elements of type ty */
void bcrt_alook(const char *name, int n, int id, int ty, int mode) {
    sb_array_t *arr;
    bcrt_acell_t *c = &bcrt_acache[id];
    char kb[ARRAY_KEY_MAX];
    error_t e = eval_array_for(name = akey(name, mode, kb), n, &arr);
    if (e != ERR_NONE) bcrt_fail(e);
    if ((int)arr->elem_type != ty) {
        fprintf(stderr, "s32-bc: internal: %s has elements of type %d, not %d\n", name, arr->elem_type, ty);
        exit(1);
    }
    c->gen = array_dim_generation;
    c->scope = array_scope_now;
    c->data = arr->data;
    for (int i = 0; i < n && i < 3; i++) {
        c->lbound[i] = arr->lbound[i];
        c->dims[i] = arr->dims[i];
    }
}

void bcrt_option_base(int base) { eval_set_option_base(base); }

void bcrt_erase(const char *name, int mode) {
    char kb[ARRAY_KEY_MAX];
    array_erase(akey(name, mode, kb));
}

/* --- INPUT, DATA, READ, RESTORE: the interpreter's cores ------------- */

static value_t bcrt_in[64];

/* INPUT's line (eval_input_line): types[i] is 'A' + the i-th field's
 * type; the values are taken one by one (bcrt_input_take) */
void bcrt_input(const char *prompt, int no_question, int same_line, int n, const char *types) {
    eval_event_look();          /* (it may wait; a trap only runs after it) */
    val_type_t t[64];
    error_t e;
    for (int i = 0; i < n; i++) t[i] = (val_type_t)(types[i] - 'A');
    e = eval_input_line(prompt, no_question, same_line, n, t, bcrt_in);
    if (e != ERR_NONE) bcrt_fail(e);
}

pair_t bcrt_input_take(int i) {
    pair_t r = give(&bcrt_in[i]);       /* (its string's reference goes with it) */
    bcrt_in[i].type = VAL_INTEGER;
    return r;
}

void bcrt_data(int lo, int hi, int t, int quoted) {
    value_t v = take(lo, hi, t);
    error_t e = eval_data_add(&v, quoted);
    val_clear(&v);
    if (e != ERR_NONE) bcrt_fail(e);
}

pair_t bcrt_read(int t) {
    value_t v;
    read_op = cur_op();
    error_t e = eval_read_value((val_type_t)t, &v);
    if (e != ERR_NONE) bcrt_fail(e);
    return give(&v);
}

void bcrt_restore(int offset) { eval_restore(offset); }

/* a value as an integer, as ON ... GOTO makes its index (val_to_integer:
 * rounding, Overflow, Type mismatch) */
int bcrt_int(int lo, int hi, int t) {
    value_t x = take(lo, hi, t);
    int i;
    error_t e = val_to_integer(&x, &i);
    val_clear(&x);
    if (e != ERR_NONE) bcrt_fail(e);
    return i;
}

/* ON n GOTO's n: 0 to 255 */
int bcrt_on(int lo, int hi, int t) {
    int n = bcrt_int(lo, hi, t);
    if (n < 0 || n > 255) bcrt_fail(ERR_ILLEGAL_FUNCTION_CALL);
    return n;
}
