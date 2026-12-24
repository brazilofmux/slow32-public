/* bc.c -- s32-bc, SLOW BASIC compiled the QuickBASIC way: the program's
 * shape fixed before it runs, lowered to HIR, and stage08's backend (a
 * copy, hir/) making SLOW-32 assembly.  docs/plans/basic-compiler.md, "A
 * compiler that decides up front".
 *
 *     s32-bc prog.bas prog.s
 *
 * The front end is sbasic's: its loader, lexer and parser (linked in
 * from sbasic/src), and its checker (strict.c) -- a program the
 * compiler takes is one QuickBASIC loads.  Where the program fixes a
 * value's type, the compiler computes it itself, natively, as value.c
 * does (an INTEGER's + with its Overflow inline, a SINGLE's * on the
 * hardware's doubles), and reaches an array's elements through a cell
 * of their address; elsewhere values are computed the interpreter's
 * way by its own code, through bc_rt.c, a value crossing as a double
 * and a run-time type.  Variables, labels and loops are the compiler's
 * own.  What it does not do yet it says, and stops ("not yet: ...").
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <fcntl.h>
#include "value.h"
#include "error.h"
#include "ast.h"
#include "parser.h"
#include "program.h"
#include "strict.h"
#include "builtin.h"
#include "array.h"
#include "fileio.h"

/* --- what the backend reads of a C-like front end ------------------ */

typedef struct Node {
    char        *name;
    int          locals_size;
    int          nparams;
    int          is_varargs;
    int          is_static;
    int          bit_width;     /* C's _Alignas on a function's locals: 0 */
    struct Node *next;
    struct Node *body;
} Node;

#include "bc_contract.h"
#include "hir/hir.h"
#include "hir/hir_alias.h"
#include "hir/hir_ssa.h"
#include "hir/hir_opt.h"
#include "hir/hir_licm.h"
#include "hir/hir_burg.h"
#include "hir/hir_regalloc.h"

/* --- diagnostics -------------------------------------------------- */

static int bc_nerr;

static void bc_error(int line, const char *what) {
    fprintf(stderr, "s32-bc: line %d: %s\n", line, what);
    bc_nerr++;
}

static void bc_not_yet(int line, const char *what) {
    char m[160];
    snprintf(m, sizeof m, "not yet: %s", what);
    bc_error(line, m);
}

/* --- HIR helpers --------------------------------------------------- */

static int bc_frame;            /* bytes of the frame so far */
static int bc_live;             /* the current block can be reached */

static int iconst(int v) { return hi_emit(HI_ICONST, TY_INT, -1, -1, v, NULL); }

static int dconst(double d, int *hi) {
    int w[2];
    memcpy(w, &d, 8);
    *hi = hi_emit(HI_ICONST, TY_INT, -1, -1, w[1], NULL);
    return hi_emit(HI_ICONST, TY_INT, -1, -1, w[0], NULL);
}

static void carg(int v, int tag) {
    hir_carg_room(1);
    h_carg[h_ncarg] = v;
    h_carg_tag[h_ncarg] = tag;
    h_ncarg = h_ncarg + 1;
}

/* The line of the statement being lowered, for an error's message, and
 * the one the current block has stored in error_at (the interpreter's),
 * 0 unknown: stored before a call that may fail, once a line and block. */
static int bc_at, bc_at_set;

/* the run time's calls that cannot fail and leave error_at alone */
static int cannot_fail(const char *name) {
    static const char *const names[] = {
        "bcrt_ref", "bcrt_unref", "bcrt_vref", "bcrt_vunref", "bcrt_record_unref", "bcrt_record_ref", "bcrt_type",
        "bcrt_true", "bcrt_strlen", "bcrt_scmp", "bcrt_print_int", "bcrt_print_str",
        "bcrt_print_comma", "bcrt_print_nl", "bcrt_cursor_row", "bcrt_cursor_col", "bcrt_leave",
        "bcrt_start", "bcrt_end", "bcrt_err_at",
    };
    for (size_t i = 0; i < sizeof names / sizeof *names; i++)
        if (strcmp(names[i], name) == 0) return 1;
    return 0;
}

static void store_at(void) {
    if (bc_at == bc_at_set) return;
    hi_emit(HI_STORE, TY_INT, hi_emit(HI_GADDR, TY_INT, -1, -1, 0, "error_at"),
            hi_emit(HI_ICONST, TY_INT, -1, -1, bc_at, NULL), 0, NULL);
    bc_at_set = bc_at;
}

/* a call; its result's hi word in *hi when it is a double (hi != NULL) */
static int call_end(int cb, int nwords, const char *name, int *hi) {
    int r, proc = strncmp(name, "bcp_", 4) == 0;
    if (proc || (strncmp(name, "bcrt_", 5) == 0 && !cannot_fail(name))) store_at();
    if (proc || strcmp(name, "bcrt_event_poll") == 0) bc_at_set = 0;    /* (it has its own) */
    r = hi_emit(HI_CALL, TY_INT, -1, -1, nwords, (char *)name);
    h_cbase[r] = cb;
    if (hi) *hi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
    return r;
}

static int new_blk(void) { return hir_new_block(); }

static void begin_blk(int b) {
    hl_switch_block(b);
    bc_at_set = 0;
    bc_live = 1;
}

static void goto_blk(int b) {
    if (bc_live) hi_emit(HI_BR, TY_VOID, -1, -1, b, NULL);
    bc_live = 0;
}

/* statements after a jump: a block nothing reaches but its label */
static void dead_blk(void) {
    begin_blk(new_blk());
}

/* a procedure's body is being lowered (bcb_NAME): its variables are
 * words of area, its first parameter, from bc_area on (area[0] the op it
 * is at, then the arguments' pointers) */
static int bc_pbody, bc_area_param, bc_area;

static int alloca_of(int ty, int size) {
    int a;
    if (bc_pbody) {
        a = hi_emit(HI_ADDI, TY_INT, bc_area_param, -1, bc_area, NULL);
        bc_area += (size + 3) & ~3;
        return a;
    }
    bc_frame = bc_frame + size;
    a = hi_emit(HI_ALLOCA, ty, -1, -1, 0 - bc_frame, NULL);
    hl_alloca_room(1);
    hl_ainst[hl_nalloca] = a;
    hl_aoff[hl_nalloca] = 0 - bc_frame;
    hl_aslot[hl_nalloca] = 0;
    hl_nalloca = hl_nalloca + 1;
    return a;
}

/* --- SUB and FUNCTION: the procedures, and the globals they reach ---- */

/* a name made a symbol's: letters, digits and _ kept, the rest spelled */
static void mangle(char *out, size_t cap, const char *pre, const char *name) {
    size_t o = strlen(pre);
    memcpy(out, pre, o + 1);
    for (; *name && o + 3 < cap; name++) {
        char c = *name;
        const char *sp = c == '$' ? "_s" : c == '%' ? "_i" : c == '&' ? "_l" :
                         c == '#' ? "_d" : c == '!' ? "_f" : c == '.' ? "_o" : NULL;
        if (sp) { out[o++] = sp[0]; out[o++] = sp[1]; }
        else out[o++] = c;
    }
    out[o] = '\0';
}

/* the program's procedures, each a function of its own: bcp_NAME(result
 * if a FUNCTION, then a pointer per parameter) */
/* (in a program that traps errors, bcp_NAME passes its arguments to
 * bcb_NAME(area, at) through bcrt_proc_run: the body, its variables in
 * area, entered again at an op after the handler RESUMEs into it) */
typedef struct { stmt_t *def; Node node; char sym[96]; Node bnode; char bsym[100]; int area; } proc_t;
static proc_t *bc_procs;
static int bc_nprocs;
static proc_t *bc_proc;         /* the one being lowered; NULL for the main program */
static int bc_proc_exit;        /* its block that returns */

static proc_t *proc_find(const char *name) {
    char bare[64];
    for (int i = 0; i < bc_nprocs; i++)
        if (strcmp(bc_procs[i].def->proc_def.name, name) == 0) return &bc_procs[i];
    for (int i = 0; i < bc_nprocs; i++)     /* (FUNCTION f% named f: QuickBASIC's, find_proc's) */
        if (ast_name_bare(bc_procs[i].def->proc_def.name, bare) && strcmp(bare, name) == 0)
            return &bc_procs[i];
    return NULL;
}

/* name, alone, calls a FUNCTION of no parameters (eval_is_function0):
 * anywhere but in that FUNCTION, where it is its own variable */
static int calls_function0(const char *name) {
    proc_t *p = proc_find(name);
    return p && p->def->type == STMT_FUNC_DEF && p->def->proc_def.nparams == 0 &&
           !(bc_proc && bc_proc == p);
}

static int is_function(const char *name) {
    proc_t *p = proc_find(name);
    return p && p->def->type == STMT_FUNC_DEF;
}

/* globals: a main-program variable a SUB SHAREs, a procedure's STATIC */
typedef struct { char name[64]; char *sym; int type; int zeroed; } global_t;   /* (sym its own
                                * allocation: the backend's table and variables keep pointers to it
                                * while this one grows) */
static global_t *bc_globals;
static int bc_nglobals, bc_capglobals;

static const char *global_add(const char *name, const char *sym, int type) {
    global_t *g;
    for (int i = 0; i < bc_nglobals; i++)
        if (strcmp(bc_globals[i].sym, sym) == 0) return bc_globals[i].sym;
    if (bc_nglobals == bc_capglobals) {
        bc_capglobals = bc_capglobals ? bc_capglobals * 2 : 16;
        bc_globals = realloc(bc_globals, (size_t)bc_capglobals * sizeof(global_t));
        if (!bc_globals) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    g = &bc_globals[bc_nglobals++];
    strncpy(g->name, name, 63);
    g->name[63] = '\0';
    g->sym = strdup(sym);
    if (!g->sym) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    g->type = type;
    g->zeroed = 0;
    {                           /* (a .bss object gen_data writes) */
        int i = ps_nglobals;
        if (i >= P_MAX_GLOBALS) { fprintf(stderr, "s32-bc: too many globals\n"); exit(1); }
        ps_gname[i] = g->sym;
        ps_gtype[i] = TY_INT;
        ps_gsize[i] = type == VAL_DOUBLE ? 8 : 4;
        ps_ginit[i] = 0;
        ps_ginit_hi[i] = 0;
        ps_gstr[i] = -1;
        ps_glocal[i] = 1;
        ps_gextern[i] = 0;
        ps_ginit_start[i] = -1;
        ps_ginit_count[i] = 0;
        ps_girel_start[i] = 0;
        ps_girel_count[i] = 0;
        ps_nglobals = i + 1;
    }
    return g->sym;
}

/* a SHARED name's global (the main program's variable), or procedure
 * p's STATIC's */
static void global_sym(char *sym, size_t cap, const proc_t *p, const char *name) {
    char pre[112];
    if (!p) { mangle(sym, cap, "bcg_", name); return; }
    snprintf(pre, sizeof pre, "bcs%s_", p->sym + 3);
    mangle(sym, cap, pre, name);
}

/* a SHARED or STATIC list's entry for an array: NAME() */
static int is_array_entry(const char *e) {
    size_t n = strlen(e);
    return n > 2 && e[n - 2] == '(' && e[n - 1] == ')';
}

/* the main program's DIM SHAREDs: arrays, and variables with their types */
static stmt_t **bc_dimshared;
static int bc_ndimshared;

static int dimshared_array(const char *name) {
    char a[68];
    snprintf(a, sizeof a, "%s()", name);
    for (int i = 0; i < bc_ndimshared; i++) {
        const stmt_t *d = bc_dimshared[i];
        if (d->type == STMT_DIM && strcmp(d->dim_stmt.name, name) == 0)
            return 1;
        if (d->type == STMT_SHARED)     /* (COMMON SHARED a(): the module's SHARED) */
            for (int j = 0; j < d->shared.nvars; j++)
                if (strcmp(d->shared.varnames[j], a) == 0) return 1;
    }
    return 0;
}

/* how the function being lowered scopes array name (array.c): the main
 * program's (in it; SHARED name() or DIM SHARED in a procedure), the
 * procedure's STATIC, or its activation's own */
static int arr_mode(const char *name) {
    char a[68];
    if (!bc_proc) return ARRAY_MODULE;
    snprintf(a, sizeof a, "%s()", name);
    for (stmt_t *s = bc_proc->def->proc_def.body; s; s = s->next)
        if (s->type == STMT_SHARED || s->type == STMT_STATIC)
            for (int i = 0; i < s->shared.nvars; i++)
                if (strcmp(s->shared.varnames[i], a) == 0)
                    return s->type == STMT_STATIC ? ARRAY_STATIC : ARRAY_MODULE;
    return dimshared_array(name) ? ARRAY_MODULE : ARRAY_LOCAL;
}

/* the program traps errors (ON ERROR, RESUME, ERROR, ERR, ERL): its
 * statements are a function of their own, bcm_body, entered again at the
 * handler; what they keep between statements lives in memory -- every
 * main-program variable a global, each FOR's words too */
static int bc_trap;
static int bc_body;             /* bcm_body is being lowered */

/* a main-program variable's global, where some SUB SHAREs it (any, when
 * the program traps errors) */
static const char *global_of(const char *name, int type) {
    char sym[96];
    if (bc_proc) return NULL;
    mangle(sym, sizeof sym, "bcg_", name);
    if (bc_trap) {
        const char *g = global_add(name, sym, type);
        for (int i = 0; i < bc_nglobals; i++)
            if (bc_globals[i].sym == g) bc_globals[i].zeroed = 1;
        return g;
    }
    for (int i = 0; i < bc_nglobals; i++)
        if (strcmp(bc_globals[i].sym, sym) == 0) {
            bc_globals[i].zeroed = 1;   /* (main's own var_zero does it) */
            return bc_globals[i].sym;
        }
    return NULL;
}

/* --- values: a double (lo, hi) and its run-time type --------------- */

/* A value: three HIR words, lo, hi and its run-time val_type_t (bc_rt.c).
 * A number's lo and hi are its double's words; a string's lo is its
 * sb_string_t, a reference this value owns -- whatever takes the value
 * (a bcrt_ function, a variable) takes the reference. */
/*
 * Where the program fixes a value's type, it has a static one (st), and
 * the value lives natively: an INTEGER or LONG is its int in lo, a
 * SINGLE or DOUBLE its double's words in lo and hi (a SINGLE unrounded,
 * as the interpreter keeps one between operators), a STRING its
 * sb_string_t in lo.  Its type is then a constant, and t is not made
 * until a runtime function wants the three words (dynv).  Where the
 * type is the run time's (st == ST_DYN), the three words are the value.
 * A constant (k) has its number in kv as well, so its conversions fold.
 */
#define ST_DYN (-1)
typedef struct { int lo, hi, t; int st, k; double kv; } bv_t;
static bv_t addr_of(expr_t *e);
static int record_len(expr_t *e, int line);

static int st_int(int st) { return st == VAL_INTEGER || st == VAL_LONG; }
static int st_flt(int st) { return st == VAL_SINGLE || st == VAL_DOUBLE; }
static int st_num(int st) { return st_int(st) || st_flt(st); }

static bv_t mk(int lo, int hi, int t, int st) {
    bv_t r;
    r.lo = lo; r.hi = hi; r.t = t; r.st = st; r.k = 0; r.kv = 0;
    return r;
}

static bv_t kint(long long v, int st) {
    bv_t r = mk(iconst((int)v), -1, -1, st);
    r.k = 1; r.kv = (double)v;
    return r;
}

static bv_t kdbl(double d, int st) {
    bv_t r;
    r = mk(0, 0, -1, st);
    r.lo = dconst(d, &r.hi);
    r.k = 1; r.kv = d;
    return r;
}

/* a call to a two-word (double) result helper of two words */
static int call_d1(const char *name, int a, int b, int *hi) {
    int cb = h_ncarg;
    carg(a, 0); carg(b, 0);
    return call_end(cb, 2, name, hi);
}

static int call_d2(const char *name, int alo, int ahi, int blo, int bhi, int *hi) {
    int cb = h_ncarg;
    carg(alo, 0); carg(ahi, 0); carg(blo, 0); carg(bhi, 0);
    return call_end(cb, 4, name, hi);
}

/* a number's double words (an integer's converted, a constant's folded) */
static void dwords(bv_t x, int *lo, int *hi) {
    if (st_int(x.st)) {
        if (x.k) { *lo = dconst(x.kv, hi); return; }
        int cb = h_ncarg;
        carg(x.lo, 0);
        *lo = call_end(cb, 1, "__fp64_cvt_itoD", hi);
        return;
    }
    *lo = x.lo;
    *hi = x.hi;
}

/* the three words a runtime function takes */
static bv_t dynv(bv_t x) {
    if (x.st == ST_DYN) return x;
    if (st_int(x.st)) dwords(x, &x.lo, &x.hi);
    else if (x.st == VAL_STRING) x.hi = iconst(0);
    x.t = iconst(x.st);
    x.st = ST_DYN;
    x.k = 0;
    return x;
}

/* (every argument made dynv before the call's first carg: a conversion
 * is a call, and a call's arguments are contiguous) */
static void carg_bv(bv_t x) {
    if (x.st != ST_DYN) { fprintf(stderr, "s32-bc: internal: a typed value passed\n"); exit(1); }
    carg(x.lo, 0); carg(x.hi, 0); carg(x.t, 0);
}

/* a call returning a value: its words in r1:r2, its type bcrt_type()'s */
static bv_t bv_call(const char *name, int cb, int nwords) {
    bv_t r = mk(0, 0, 0, ST_DYN);
    r.lo = call_end(cb, nwords, name, &r.hi);
    r.t = call_end(h_ncarg, 0, "bcrt_type", NULL);
    return r;
}

/* a run-time function's result whose type the program fixes: st's */
static bv_t typed(bv_t r, int st) {
    if (st_int(st)) r.lo = call_d1("__fp64_cvt_DtoI", r.lo, r.hi, NULL);
    r.st = st;
    return r;
}

/* --- run-time errors: one block each, the program's end -------------- */

/* (one of each error and line: the number, its line above it, is the
 * call's argument, so a check that passes costs nothing for the line) */
static int *bc_fail_err, *bc_fail_blk, bc_nfail, bc_capfail;

static int fail_blk(int err) {
    err |= bc_at << 8;
    for (int i = bc_nfail - 1; i >= 0 && i >= bc_nfail - 32; i--)
        if (bc_fail_err[i] == err) return bc_fail_blk[i];
    if (bc_nfail == bc_capfail) {
        bc_capfail = bc_capfail ? bc_capfail * 2 : 64;
        bc_fail_err = realloc(bc_fail_err, (size_t)bc_capfail * sizeof(int));
        bc_fail_blk = realloc(bc_fail_blk, (size_t)bc_capfail * sizeof(int));
        if (!bc_fail_err || !bc_fail_blk) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    bc_fail_err[bc_nfail] = err;
    bc_fail_blk[bc_nfail] = new_blk();
    return bc_fail_blk[bc_nfail++];
}

/* go on where ok is not 0; else the error */
static void guard(int ok, int err) {
    int cont = new_blk();
    hi_emit(HI_BRC, TY_VOID, ok, cont, fail_blk(err), NULL);
    bc_live = 0;
    begin_blk(cont);
}

static void fail_blocks(void) {
    int out = bc_nfail ? new_blk() : 0;
    for (int i = 0; i < bc_nfail; i++) {
        int cb;
        begin_blk(bc_fail_blk[i]);
        cb = h_ncarg;
        carg(iconst(bc_fail_err[i]), 0);
        call_end(cb, 1, "bcrt_err_at", NULL);
        goto_blk(out);
    }
    if (!bc_nfail) return;
    begin_blk(out);             /* (not reached: the call does not return) */
    hi_emit(HI_RET, TY_INT, iconst(0), -1, 0, NULL);
    bc_live = 0;
}

static int bin(int op, int a, int b) { return hi_emit(op, TY_INT, a, b, 0, NULL); }

/* an INTEGER's range, -32768..32767, else Overflow */
static void check16(int r) {
    guard(bin(HI_SLTU, bin(HI_ADD, r, iconst(32768)), iconst(65536)), ERR_OVERFLOW);
}

/* --- variables ---------------------------------------------------- */

typedef struct {
    char name[64];
    int type;                   /* VAL_INTEGER, VAL_LONG, VAL_SINGLE, VAL_DOUBLE, VAL_STRING */
    int a;                      /* its slot (a DOUBLE's 8 bytes), or a pointer parameter's
                                 * value; -1 for a global */
    const char *g;              /* a global's symbol (SHARED, STATIC), else NULL */
    int local;                  /* the frame's own, released as a procedure returns */
    int rtype;                  /* a record's TYPE (VAL_RECORD: its slot the record), else -1 */
    int fixlen;                 /* AS STRING * n: n (each store cut or padded to it), else 0 */
} var_t;

/* names the program uses as arrays (DIM, A(...) = , a call to no
 * builtin) or assigns: a builtin of that name is not called */
static char (*bc_shadow)[64];
static int bc_nshadow, bc_capshadow;

static void shadow_add(const char *name) {
    for (int i = 0; i < bc_nshadow; i++)
        if (strcmp(bc_shadow[i], name) == 0) return;
    if (bc_nshadow == bc_capshadow) {
        bc_capshadow = bc_capshadow ? bc_capshadow * 2 : 32;
        bc_shadow = realloc(bc_shadow, (size_t)bc_capshadow * sizeof(*bc_shadow));
        if (!bc_shadow) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    strncpy(bc_shadow[bc_nshadow], name, 63);
    bc_shadow[bc_nshadow][63] = '\0';
    bc_nshadow++;
}

static int shadowed(const char *name) {
    for (int i = 0; i < bc_nshadow; i++)
        if (strcmp(bc_shadow[i], name) == 0) return 1;
    return 0;
}

/* ERR and ERL: the interpreter's, never variables */
static int is_errvar(const char *name) { return strcmp(name, "ERR") == 0 || strcmp(name, "ERL") == 0; }

/* a builtin the interpreter would call for this name */
static int is_addr_fn(const char *name) {
    return strcmp(name, "VARPTR") == 0 || strcmp(name, "VARSEG") == 0 || strcmp(name, "SADD") == 0 ||
           strcmp(name, "VARPTR$") == 0;
}

static int is_builtin_call(const char *name) {
    return (builtin_exists(name) || is_addr_fn(name)) && !shadowed(name) &&
           strcmp(name, "LBOUND") != 0 && strcmp(name, "UBOUND") != 0 && strcmp(name, "JOIN$") != 0;
}

/* a name alone that calls a builtin: one that takes no arguments (RND,
 * TIMER); MIN alone is a variable (eval_variable_impl: the call fails,
 * the variable is read) */
static int bare_builtin(const char *name) {
    int mn, mx;
    return is_builtin_call(name) && builtin_arity(name, &mn, &mx) && mn == 0;
}

static var_t **bc_vars;         /* (each its own allocation: a pointer to one stays good) */
static int bc_nvars, bc_capvars;
static var_t *bc_proc_result;   /* the FUNCTION being lowered's own variable */

/* a DEF FN's parameters, while its body is lowered: they shadow the
 * program's variables of their names (call_def_fn's scope of its own) */
static var_t *bc_scope[64];
static int bc_nscope, bc_scope0;        /* (from bc_scope0: the DEF FN's own, not those of one that calls it) */

static var_t *var_find(const char *name) {
    for (int i = bc_nscope - 1; i >= bc_scope0; i--)
        if (strcmp(bc_scope[i]->name, name) == 0) return bc_scope[i];
    for (int i = 0; i < bc_nvars; i++)
        if (strcmp(bc_vars[i]->name, name) == 0) return bc_vars[i];
    return NULL;
}

static int name_type(const char *name);
static const char *global_of(const char *name, int type);

/* a variable's storage: a global's symbol, else a slot in the frame (a
 * DOUBLE's two words together, so it can be passed by reference) */
static int main_fixlen(const char *name);

static void var_init(var_t *v, const char *name, int type, const char *g) {
    strncpy(v->name, name, 63);
    v->name[63] = '\0';
    v->type = type;
    v->g = g;
    v->local = g == NULL;
    v->rtype = -1;
    /* (the main program's variable, SHARED or DIM SHARED: its length) */
    v->fixlen = g && strncmp(g, "bcg_", 4) == 0 ? main_fixlen(name) : 0;
    v->a = g ? -1 : alloca_of(type == VAL_SINGLE ? TY_FLOAT : TY_INT, type == VAL_DOUBLE ? 8 : 4);
}

/* its first word's address, and a DOUBLE's second's */
static int VA(const var_t *v) {
    return v->g ? hi_emit(HI_GADDR, TY_INT, -1, -1, 0, (char *)v->g) : v->a;
}

static int VH(const var_t *v) {
    return hi_emit(HI_ADDI, TY_INT, VA(v), -1, 4, NULL);
}

/* statements are being lowered: every variable was made before (prescan) */
static int bc_lowering;

/* a new variable of the function being lowered */
static var_t *var_push(void) {
    var_t *v = malloc(sizeof(var_t));
    if (bc_nvars == bc_capvars) {
        bc_capvars = bc_capvars ? bc_capvars * 2 : 32;
        bc_vars = realloc(bc_vars, (size_t)bc_capvars * sizeof(var_t *));
    }
    if (!v || !bc_vars) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    bc_vars[bc_nvars++] = v;
    return v;
}

/* made in the entry block, 0 (a string, empty) there, as every BASIC
 * variable starts */
static var_t *var_get(const char *name, int type, int line) {
    var_t *v = var_find(name);
    if (v) return v;
    type = name_type(name);     /* (the parser's is the suffix's only) */
    if (type != VAL_INTEGER && type != VAL_LONG && type != VAL_SINGLE &&
        type != VAL_DOUBLE && type != VAL_STRING) {
        bc_not_yet(line, "a variable of this type");
        type = VAL_SINGLE;
    }
    if (bc_lowering)            /* (prescan made every variable, all zeroed as the function starts) */
        bc_error(line, "internal: a variable prescan did not see");
    v = var_push();
    var_init(v, name, type, global_of(name, type));
    return v;
}

/* DEFINT and its kind, each letter's type for a name without a suffix;
 * set before anything is lowered (deftypes) */
static int bc_deftype[26];

/* the type a name has, by its suffix or its letter (resolve_var_type) */
static int name_type(const char *name) {
    size_t n = strlen(name);
    int c = name[0] & ~0x20;
    switch (n ? name[n - 1] : 0) {
    case '$': return VAL_STRING;
    case '%': return VAL_INTEGER;
    case '&': return VAL_LONG;
    case '#': return VAL_DOUBLE;
    default: return c >= 'A' && c <= 'Z' ? bc_deftype[c - 'A'] : VAL_SINGLE;
    }
}

/* each array's element type, where a DIM gives it (AS, or the DIM's
 * DEFtype); else its name's */
typedef struct { char name[64]; int type, rtype, fixlen; } atype_t;   /* (rtype: an array of records' TYPE, else -1) */
static atype_t *bc_atypes;
static int bc_natypes, bc_capatypes;

/* --- TYPE: records ----------------------------------------------------- */

/* the program's TYPEs, in the order of the text */
static stmt_t **bc_types;
static int bc_ntypes;

static int type_find(const char *name) {
    for (int i = 0; i < bc_ntypes; i++)
        if (strcmp(bc_types[i]->type_def.name, name) == 0) return i;
    return -1;
}

/* field name's index in TYPE t, or -1 */
static int field_find(int t, const char *name) {
    for (int i = 0; i < bc_types[t]->type_def.nfields; i++)
        if (strcmp(bc_types[t]->type_def.fields[i].name, name) == 0) return i;
    return -1;
}

static int field_type(int t, int f) { return bc_types[t]->type_def.fields[f].type; }

/* a field that is itself a record: its TYPE, else -1 */
static int field_rtype(int t, int f) {
    return field_type(t, f) == VAL_RECORD ? type_find(bc_types[t]->type_def.fields[f].rec) : -1;
}

/* the bytes of TYPE t's first n fields */
static int type_bytes(int t, int n) {
    int bytes = 0;
    for (int i = 0; i < n; i++) {
        int ft = field_type(t, i);
        if (ft == VAL_RECORD) bytes += type_bytes(field_rtype(t, i), bc_types[field_rtype(t, i)]->type_def.nfields);
        else bytes += ft == VAL_STRING ? bc_types[t]->type_def.fields[i].fixlen :
                      ft == VAL_INTEGER ? 2 : ft == VAL_DOUBLE ? 8 : 4;
    }
    return bytes;
}

/* --- CONST ------------------------------------------------------------- */

/* the CONSTs met so far in the text, with their types (const_type) */
typedef struct { char name[64]; int type; int module; } konst_t;
static konst_t *bc_consts;
static int bc_nconsts, bc_capconsts;

static int const_find(const char *name) {
    for (int i = bc_nconsts - 1; i >= 0; i--)
        if (strcmp(bc_consts[i].name, name) == 0) return i;
    return -1;
}

/* the type a constant expression's value has, as value.c types it, where
 * the text fixes it (literals, CONSTs, + - * / NOT, comparisons); else
 * ST_DYN.  A SINGLE only from a literal: the interpreter's CONST keeps
 * its value as it is, a SINGLE's unrounded */
/* \ MOD AND OR XOR EQV IMP: integers out, whatever goes in */
static int int_op(int op) {
    return op == OP_IDIV || op == OP_MOD || op == OP_AND || op == OP_OR || op == OP_XOR ||
           op == OP_IMP || op == OP_EQV;
}

static int expr_const_type(const expr_t *e) {
    int a, b, k;
    switch (e->type) {
    case EXPR_LITERAL:
        return e->literal.type;
    case EXPR_VARIABLE:
        k = const_find(e->var.name);
        return k >= 0 ? bc_consts[k].type : ST_DYN;
    case EXPR_UNARY:
        a = expr_const_type(e->unary.operand);
        if (e->unary.op == OP_NEG) return st_num(a) ? a : ST_DYN;
        return st_int(a) ? a : st_num(a) ? VAL_LONG : ST_DYN;
    case EXPR_COMPARE:
        a = expr_const_type(e->compare.left);
        b = expr_const_type(e->compare.right);
        return a != ST_DYN && b != ST_DYN ? VAL_INTEGER : ST_DYN;
    case EXPR_BINARY:
        a = expr_const_type(e->binary.left);
        b = expr_const_type(e->binary.right);
        if (a == ST_DYN || b == ST_DYN) return ST_DYN;
        if (a == VAL_STRING || b == VAL_STRING)
            return a == b && (e->binary.op == OP_ADD || e->binary.op == OP_STRCAT) ? VAL_STRING : ST_DYN;
        if (st_int(a) && st_int(b) && e->binary.op != OP_DIV && e->binary.op != OP_POW)
            return a == VAL_LONG || b == VAL_LONG ? VAL_LONG : VAL_INTEGER;
        if (st_num(a) && st_num(b) && int_op(e->binary.op)) return VAL_LONG;
        if (e->binary.op != OP_ADD && e->binary.op != OP_SUB && e->binary.op != OP_MUL &&
            e->binary.op != OP_DIV) return ST_DYN;
        /* (a DOUBLE; a SINGLE's value would be unrounded) */
        return VAL_IS_WIDE(a) || VAL_IS_WIDE(b) ? VAL_DOUBLE : ST_DYN;
    default:
        return ST_DYN;
    }
}

/* CONST name = e: its type, a suffix's, else its value's (exec_const) */
static int const_type(const stmt_t *s) {
    const char *nm = s->const_stmt.name;
    size_t n = strlen(nm);
    if (n && strchr("%&!#$", nm[n - 1])) return name_type(nm);
    return expr_const_type(s->const_stmt.value);
}

static int bc_nmodconsts;       /* (the first so many are the main program's) */

static void const_add(const char *name, int type, int module) {
    if (bc_nconsts == bc_capconsts) {
        bc_capconsts = bc_capconsts ? bc_capconsts * 2 : 16;
        bc_consts = realloc(bc_consts, (size_t)bc_capconsts * sizeof(konst_t));
        if (!bc_consts) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    strncpy(bc_consts[bc_nconsts].name, name, 63);
    bc_consts[bc_nconsts].name[63] = '\0';
    bc_consts[bc_nconsts].type = type;
    bc_consts[bc_nconsts++].module = module;
}

/* DIM x AS type's type, or (DIM SHARED x) its name's */
static int decl_type(const stmt_t *s) {
    return s->dim_scalar.typed ? (int)s->dim_scalar.scalar_type : name_type(s->dim_scalar.name);
}

/* a main-program variable's type: a DIM AS's at the program's top, else
 * its name's */
static stmt_t *bc_program;
static int main_type(const char *name) {
    for (stmt_t *s = bc_program; s; s = s->next) {
        if (s->type == STMT_DIM_SCALAR && strcmp(s->dim_scalar.name, name) == 0) return decl_type(s);
        if (s->type == STMT_DIM_AS_TYPE && strcmp(s->dim_as_type.name, name) == 0) return VAL_RECORD;
    }
    return name_type(name);
}

/* a main-program record's TYPE (its DIM AS at the program's top), or -1 */
static int main_rtype(const char *name) {
    for (stmt_t *s = bc_program; s; s = s->next)
        if (s->type == STMT_DIM_AS_TYPE && strcmp(s->dim_as_type.name, name) == 0)
            return type_find(s->dim_as_type.type_name);
    return -1;
}

static int param_type(const stmt_t *def, int i);

static int arr_type(const char *name) {
    if (bc_proc) {                      /* an array parameter, name(): its type there */
        const stmt_t *d = bc_proc->def;
        for (int i = 0; i < d->proc_def.nparams && i < 16; i++)
            if ((d->proc_def.param_arrays >> i & 1) && strcmp(d->proc_def.params[i], name) == 0)
                return param_type(d, i);
    }
    for (int i = 0; i < bc_natypes; i++)
        if (strcmp(bc_atypes[i].name, name) == 0) return bc_atypes[i].type;
    return name_type(name);
}

static const atype_t *arr_decl(const char *name) {
    for (int i = 0; i < bc_natypes; i++)
        if (strcmp(bc_atypes[i].name, name) == 0) return &bc_atypes[i];
    return NULL;
}

/* an array of records' TYPE, or -1; a STRING * n array's n, or 0 */
static int arr_rtype(const char *name) {
    const atype_t *a;
    if (bc_proc) {                      /* an array parameter, name() AS a TYPE: that TYPE */
        const stmt_t *d = bc_proc->def;
        for (int i = 0; i < d->proc_def.nparams && i < 16; i++)
            if ((d->proc_def.param_arrays >> i & 1) && strcmp(d->proc_def.params[i], name) == 0)
                return d->proc_def.param_recs && d->proc_def.param_recs[i][0]
                       ? type_find(d->proc_def.param_recs[i]) : -1;
    }
    a = arr_decl(name);
    return a ? a->rtype : -1;
}
static int arr_fixlen(const char *name) { const atype_t *a = arr_decl(name); return a ? a->fixlen : 0; }

/* a main-program variable's DIM x AS STRING * n: n, else 0 */
static int main_fixlen(const char *name) {
    for (stmt_t *s = bc_program; s; s = s->next)
        if (s->type == STMT_DIM_SCALAR && strcmp(s->dim_scalar.name, name) == 0)
            return s->dim_scalar.fixlen;
    return 0;
}

/* a main program's variable a DIM makes a record */
static int main_record(const char *name) {
    for (stmt_t *s = bc_program; s; s = s->next)
        if (s->type == STMT_DIM_AS_TYPE && strcmp(s->dim_as_type.name, name) == 0) return 1;
    return 0;
}

/* TYPE t's fields for the run time: a letter each ('A' + its type), and a
 * number after a STRING * n's (n) and a record's (its TYPE) */
static char *type_sig(int t) {
    char *buf = malloc((size_t)bc_types[t]->type_def.nfields * 12 + 1), *q = buf;
    if (!buf) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    for (int i = 0; i < bc_types[t]->type_def.nfields; i++) {
        int n = field_type(t, i) == VAL_RECORD ? field_rtype(t, i) : bc_types[t]->type_def.fields[i].fixlen;
        *q++ = (char)('A' + field_type(t, i));
        if (n || field_type(t, i) == VAL_RECORD) q += sprintf(q, "%d", n);
    }
    *q = '\0';
    return buf;
}

/* a variable of a DEF FN's own: slots, outside the program's list */
static var_t *var_param(const char *name, int type) {
    var_t *v = malloc(sizeof(var_t));
    if (!v) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    var_init(v, name, type, NULL);
    return v;
}

static bv_t var_load(var_t *v) {
    int x;
    if (v->type == VAL_DOUBLE)
        return mk(hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL),
                  hi_emit(HI_LOAD, TY_INT, VH(v), -1, 0, NULL), -1, VAL_DOUBLE);
    if (v->type == VAL_STRING) {        /* a reference of the value's own */
        int cb;
        x = hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL);
        cb = h_ncarg;
        carg(x, 0);
        return mk(call_end(cb, 1, "bcrt_ref", NULL), -1, -1, VAL_STRING);
    }
    if (v->type == VAL_SINGLE) {
        bv_t r = mk(0, 0, -1, VAL_SINGLE);
        int cb;
        x = hi_emit(HI_LOAD, TY_FLOAT, VA(v), -1, 0, NULL);
        cb = h_ncarg;
        carg(x, 0);
        r.lo = call_end(cb, 1, "__fp64_cvt_ftoD", &r.hi);
        return r;
    }
    return mk(hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL), -1, -1, v->type);
}

/* whether a double's words are a finite number of at most m (hi:lo the
 * largest's), as store_into's fabs(d) <= m */
static int in_range(int lo, int hi, unsigned mhi, unsigned mlo) {
    int a = bin(HI_AND, hi, iconst(0x7FFFFFFF));
    int lt = bin(HI_SLTU, a, iconst((int)mhi));
    if (mlo == 0xFFFFFFFFu) return lt;
    return bin(HI_OR, lt, bin(HI_AND, bin(HI_SEQ, a, iconst((int)mhi)),
                               bin(HI_SLEU, lo, iconst((int)mlo))));
}
#define FLT_MAX_HI 0x47EFFFFFu  /* 3.4028234663852886e38 */
#define DBL_MAX_HI 0x7FEFFFFFu  /* 1.7976931348623157e308 */
#define DBL_MAX_LO 0xFFFFFFFFu
#define FLT_MAX_LO 0xE0000000u
#define DBL_INF_HI 0x7FF00000u  /* below it: finite */

/* a float made an integer of type ty, as val_to_integer makes it: in
 * range or Overflow, a whole number as it is, else rounded half to even
 * -- and an INTEGER's 16 bits.  The truncation converted back is the
 * value only when the value is a whole number in range (fcvt.w.d's
 * result out of range is Unspecified, SPEC 4, but no int converts back
 * to a number out of range, nor to a NaN); anything else is bcrt_d2i's,
 * the range and val_rint. */
static bv_t flt_to_int(bv_t x, int ty) {
    int clo, chi, i, whole, frac, join, slot, cb;
    if (x.k && x.kv == (double)(int)x.kv && (ty == VAL_LONG || INT16_OK(x.kv)))
        return kint((int)x.kv, ty);
    i = call_d1("__fp64_cvt_DtoI", x.lo, x.hi, NULL);
    cb = h_ncarg;
    carg(i, 0);
    clo = call_end(cb, 1, "__fp64_cvt_itoD", &chi);
    whole = call_d2("__fp64_eq", clo, chi, x.lo, x.hi, NULL);
    slot = alloca_of(TY_INT, 4);
    hi_emit(HI_STORE, TY_INT, slot, i, 0, NULL);
    frac = new_blk();
    join = new_blk();
    hi_emit(HI_BRC, TY_VOID, whole, join, frac, NULL);
    bc_live = 0;
    begin_blk(frac);
    hi_emit(HI_STORE, TY_INT, slot, call_d1("bcrt_d2i", x.lo, x.hi, NULL), 0, NULL);
    goto_blk(join);
    begin_blk(join);
    i = hi_emit(HI_LOAD, TY_INT, slot, -1, 0, NULL);
    if (ty == VAL_INTEGER) check16(i);
    return mk(i, -1, -1, ty);
}

/* x as a variable of type ty holds it (store_into: rounding, Overflow,
 * Type mismatch), a value of static type ty.  A SINGLE's value is its
 * float as a double. */
static int to_float(bv_t x);
static bv_t coerce(bv_t x, int ty);

/* x as a store of type ty takes it: a value is only held to the range of
 * what it is stored in (an expression carries infinity on, QBasic), so a
 * SINGLE past a SINGLE's range goes into a DOUBLE whole, and only what is
 * past a DOUBLE's is an Overflow there */
static bv_t store_coerce(bv_t x, int ty) {
    if (ty == VAL_DOUBLE && st_flt(x.st) && !x.k)
        guard(in_range(x.lo, x.hi, DBL_MAX_HI, DBL_MAX_LO), ERR_OVERFLOW);
    return coerce(x, ty);
}

static bv_t coerce(bv_t x, int ty) {
    int cb, lo, hi;
    if (st_int(ty) && st_int(x.st)) {
        if (ty == VAL_INTEGER && x.st == VAL_LONG && !(x.k && INT16_OK(x.kv))) check16(x.lo);
        x.st = ty;
        return x;
    }
    if (st_int(ty) && st_flt(x.st)) return flt_to_int(x, ty);
    if (ty == VAL_DOUBLE && st_num(x.st)) {
        if (st_int(x.st)) {
            int k = x.k;
            double kv = x.kv;
            dwords(x, &lo, &hi);
            x = mk(lo, hi, -1, VAL_DOUBLE);
            x.k = k; x.kv = kv;
            return x;
        }
        if (x.st == VAL_DOUBLE && !x.k) guard(in_range(x.lo, x.hi, DBL_INF_HI, 0xFFFFFFFFu), ERR_OVERFLOW);
        x.st = VAL_DOUBLE;
        return x;
    }
    if (ty == VAL_SINGLE && st_num(x.st)) {
        bv_t r;
        if (x.k && x.kv <= 3.4028234663852886e38 && x.kv >= -3.4028234663852886e38)
            return kdbl((double)(float)x.kv, VAL_SINGLE);
        r = mk(0, 0, -1, VAL_SINGLE);
        lo = to_float(x);       /* (a call of its own: before this one's cb) */
        cb = h_ncarg;
        carg(lo, 0);
        r.lo = call_end(cb, 1, "__fp64_cvt_ftoD", &r.hi);
        return r;
    }
    if (ty == VAL_STRING && x.st == VAL_STRING) return x;
    x = dynv(x);                /* (a Type mismatch among them: bcrt_conv's) */
    cb = h_ncarg;
    carg_bv(x);
    carg(iconst(ty), 0);
    if (st_int(ty)) return mk(call_end(cb, 4, "bcrt_convi", NULL), -1, -1, ty);
    lo = call_end(cb, 4, "bcrt_conv", &hi);
    return mk(lo, hi, -1, ty);
}

/* x as a SINGLE variable's float */
static int to_float(bv_t x) {
    int w;
    if (st_int(x.st)) {
        if (x.k) {
            float f = (float)x.kv;
            int bits;
            memcpy(&bits, &f, 4);
            return hi_emit(HI_ICONST, TY_FLOAT, -1, -1, bits, NULL);
        }
        return hi_emit(HI_FCVT_ItoF, TY_FLOAT, x.lo, -1, 0, NULL);
    }
    if (st_flt(x.st)) {
        if (x.k && x.kv <= 3.4028234663852886e38 && x.kv >= -3.4028234663852886e38) {
            float f = (float)x.kv;
            int bits;
            memcpy(&bits, &f, 4);
            return hi_emit(HI_ICONST, TY_FLOAT, -1, -1, bits, NULL);
        }
        guard(in_range(x.lo, x.hi, FLT_MAX_HI, FLT_MAX_LO), ERR_OVERFLOW);
    } else
        x = coerce(x, VAL_SINGLE);      /* (bcrt_conv: the run time's checks) */
    w = call_d1("__fp64_cvt_DtoF", x.lo, x.hi, NULL);
    h_ty[w] = TY_FLOAT;
    return w;
}

/* string s (its reference taken) made a STRING * n's, cut or padded with
 * spaces: n 0, s itself */
static int fix_str(int s, int n) {
    int cb;
    if (!n) return s;
    cb = h_ncarg;
    carg(s, 0);
    carg(iconst(n), 0);
    return call_end(cb, 2, "bcrt_fix", NULL);
}

/* x, of any type, stored as v holds it; a string variable lets its old
 * string go */
static void var_store(var_t *v, bv_t x) {
    if (v->type == VAL_SINGLE) {
        hi_emit(HI_STORE, TY_FLOAT, VA(v), to_float(x), 0, NULL);
        return;
    }
    x = store_coerce(x, v->type);
    if (v->type == VAL_DOUBLE) {
        hi_emit(HI_STORE, TY_INT, VA(v), x.lo, 0, NULL);
        hi_emit(HI_STORE, TY_INT, VH(v), x.hi, 0, NULL);
        return;
    }
    if (v->type == VAL_STRING) {
        int old, cb;
        x.lo = fix_str(x.lo, v->fixlen);
        old = hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL);
        hi_emit(HI_STORE, TY_INT, VA(v), x.lo, 0, NULL);
        cb = h_ncarg;
        carg(old, 0);
        call_end(cb, 1, "bcrt_unref", NULL);
        return;
    }
    hi_emit(HI_STORE, TY_INT, VA(v), x.lo, 0, NULL);
}

static void var_zero(var_t *v) {
    if (v->type == VAL_DOUBLE) {
        hi_emit(HI_STORE, TY_INT, VA(v), iconst(0), 0, NULL);
        hi_emit(HI_STORE, TY_INT, VH(v), iconst(0), 0, NULL);
    } else if (v->type == VAL_SINGLE) {
        int z = hi_emit(HI_ICONST, TY_FLOAT, -1, -1, 0, NULL);
        hi_emit(HI_STORE, TY_FLOAT, VA(v), z, 0, NULL);
    } else if (v->type == VAL_STRING) {
        int e = call_end(h_ncarg, 0, "bcrt_str_empty", NULL);
        hi_emit(HI_STORE, TY_INT, VA(v), e, 0, NULL);
    } else
        hi_emit(HI_STORE, TY_INT, VA(v), iconst(0), 0, NULL);
}

/* ... and as it is again at a CLEAR, what it held released */
static void var_clear(var_t *v) {
    if (v->type == VAL_STRING || v->type == VAL_RECORD) {
        int cb = h_ncarg;
        carg(hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL), 0);
        call_end(cb, 1, v->type == VAL_STRING ? "bcrt_unref" : "bcrt_record_unref", NULL);
    }
    var_zero(v);
}

/* a DIM is a declaration: its record or its CHR$(0)s there before it is
 * reached, or if it never is (QBasic).  The main program's at its start
 * and at a CLEAR; in a procedure, those in its blocks as it starts */
static void declare_vars(stmt_t *s, int in_proc, int depth);

/* --- expressions -------------------------------------------------- */

static void proc_call(int line, proc_t *p, int nargs, expr_t **args, bv_t *res);

static bv_t expr(expr_t *e);

static int saddr(const char *s, int len) {
    return hi_emit(HI_SADDR, TY_INT, -1, -1, bc_intern_str((char *)s, len), NULL);
}

/* the numeric zero, standing for an argument not given */
static bv_t zero(void) { return kint(0, VAL_INTEGER); }

static int is(const char *a, const char *b) { return strcmp(a, b) == 0; }

/* the type of a builtin's result where builtin.c fixes it (a $ name's
 * a string; INT, FIX and ABS their argument's; val_integer of a value
 * that cannot pass 16 bits an INTEGER; a double a SINGLE unless a DOUBLE
 * or a LONG went in, as builtin_call makes it...); ST_DYN where it does not */
static int builtin_type(const char *name, int n, const bv_t *a) {
    size_t l = strlen(name);
    if (l && name[l - 1] == '$') return VAL_STRING;
    if (is(name, "INT") || is(name, "FIX") || is(name, "ABS"))
        return n == 1 && st_num(a[0].st) ? a[0].st : ST_DYN;
    if (is(name, "SGN") || is(name, "LEN") || is(name, "ASC") || is(name, "INSTR") ||
        is(name, "INSTRREV") || is(name, "CINT")) return VAL_INTEGER;
    if (is(name, "CLNG")) return VAL_LONG;
    if (is(name, "RND") || is(name, "CSNG")) return VAL_SINGLE;
    if (is(name, "CDBL")) return VAL_DOUBLE;
    if (is(name, "SQR") || is(name, "SIN") || is(name, "COS") || is(name, "TAN") ||
        is(name, "ATN") || is(name, "EXP") || is(name, "LOG"))
        /* (builtin_call: a double result a SINGLE unless a DOUBLE or a LONG went in) */
        return n == 1 && st_num(a[0].st) ? (VAL_IS_WIDE(a[0].st) ? VAL_DOUBLE : VAL_SINGLE) : ST_DYN;
    return ST_DYN;
}

/* a double of a double (floor, trunc: the interpreter's own) */
static bv_t dbl_fn(const char *fn, bv_t x, int st) {
    bv_t r = mk(0, 0, -1, st);
    r.lo = call_d1(fn, x.lo, x.hi, &r.hi);
    return r;
}

/* the builtins compiled code computes itself, as builtin.c does; the
 * argument a number of a fixed type (else NULL: the runtime's) */
static int builtin_native(const char *name, int n, bv_t *a, bv_t *r) {
    bv_t x = a[0];
    int lo, hi;
    if (is(name, "RND")) {      /* sb_rnd_of, the interpreter's generator */
        int cb;
        if (n == 1 && !st_num(x.st)) return 0;
        if (n == 1) dwords(x, &lo, &hi);
        else lo = dconst(0, &hi);
        cb = h_ncarg;
        carg(lo, 1); carg(hi, 2);
        carg(iconst(n), 0);
        *r = mk(0, 0, -1, VAL_SINGLE);
        r->lo = call_end(cb, 3, "bcrt_rnd", &r->hi);
        return 1;
    }
    if (n != 1 || !st_num(x.st)) return 0;
    if (is(name, "INT") || is(name, "FIX")) {
        *r = st_int(x.st) ? x : dbl_fn(is(name, "INT") ? "bcrt_floor" : "bcrt_trunc", x, x.st);
        return 1;
    }
    if (is(name, "ABS")) {
        if (st_flt(x.st)) {
            *r = mk(x.lo, bin(HI_AND, x.hi, iconst(0x7FFFFFFF)), -1, x.st);
            return 1;
        }
        *r = mk(bin(HI_SUB, bin(HI_XOR, x.lo, bin(HI_SRA, x.lo, iconst(31))),
                    bin(HI_SRA, x.lo, iconst(31))), -1, -1, x.st);
        if (x.st == VAL_INTEGER) check16(r->lo);      /* ABS(-32768): Overflow */
        else guard(bin(HI_SGE, r->lo, iconst(0)), ERR_OVERFLOW);
        return 1;
    }
    if (is(name, "SGN")) {
        int pos, neg;
        if (st_int(x.st)) {
            pos = bin(HI_SGT, x.lo, iconst(0));
            neg = bin(HI_SLT, x.lo, iconst(0));
        } else {
            int zlo, zhi;
            zlo = dconst(0, &zhi);
            pos = call_d2("__fp64_lt", zlo, zhi, x.lo, x.hi, NULL);
            neg = call_d2("__fp64_lt", x.lo, x.hi, zlo, zhi, NULL);
        }
        *r = mk(bin(HI_SUB, pos, neg), -1, -1, VAL_INTEGER);
        return 1;
    }
    if (is(name, "CINT") || is(name, "CLNG")) {     /* val_rint, then the range */
        int ty = is(name, "CINT") ? VAL_INTEGER : VAL_LONG;
        *r = st_int(x.st) ? coerce(x, ty) : flt_to_int(x, ty);
        return 1;
    }
    if (is(name, "CDBL")) {
        dwords(x, &lo, &hi);
        *r = mk(lo, hi, -1, VAL_DOUBLE);
        return 1;
    }
    if (is(name, "CSNG")) {     /* single_round: no range of its own */
        int w, cb;
        if (st_int(x.st)) w = hi_emit(HI_FCVT_ItoF, TY_FLOAT, x.lo, -1, 0, NULL);
        else {
            w = call_d1("__fp64_cvt_DtoF", x.lo, x.hi, NULL);
            h_ty[w] = TY_FLOAT;
        }
        cb = h_ncarg;
        carg(w, 0);
        *r = mk(0, 0, -1, VAL_SINGLE);
        r->lo = call_end(cb, 1, "__fp64_cvt_ftoD", &r->hi);
        return 1;
    }
    return 0;
}

/* --- strings whose type the program's text settles ------------------ */

static int is_builtin_call(const char *name);
static int is_plain_var(const expr_t *e);
static int arr_type(const char *name);
static int ld(int addr, int off);

/* e is a string, whatever runs: a literal, a string variable, element or
 * FUNCTION, a $ builtin, + of two such (0: not known here, the general
 * way) */
static int static_str(const expr_t *e) {
    switch (e->type) {
    case EXPR_LITERAL:
        return e->literal.type == VAL_STRING;
    case EXPR_VARIABLE:
        if (is_function(e->var.name)) return name_type(proc_find(e->var.name)->def->proc_def.name) == VAL_STRING;
        return is_plain_var(e) && name_type(e->var.name) == VAL_STRING && const_find(e->var.name) < 0;
    case EXPR_BINARY:
        return e->binary.op == OP_ADD && static_str(e->binary.left) && static_str(e->binary.right);
    case EXPR_CALL: {
        size_t l = strlen(e->call.name);
        if (is_function(e->call.name)) return name_type(proc_find(e->call.name)->def->proc_def.name) == VAL_STRING;
        if (is_builtin_call(e->call.name)) return l && e->call.name[l - 1] == '$';
        if (strncmp(e->call.name, "FN", 2) == 0) return 0;
        return e->call.nargs > 0 && arr_type(e->call.name) == VAL_STRING;
    }
    default:
        return 0;
    }
}

/* evaluating e runs none of the program's code, so it changes no variable
 * (an error leaves the statement altogether) */
static int pure_expr(const expr_t *e) {
    switch (e->type) {
    case EXPR_LITERAL:
        return 1;
    case EXPR_VARIABLE:
        return is_plain_var(e);
    case EXPR_UNARY:
        return pure_expr(e->unary.operand);
    case EXPR_BINARY:
        return pure_expr(e->binary.left) && pure_expr(e->binary.right);
    case EXPR_COMPARE:
        return pure_expr(e->compare.left) && pure_expr(e->compare.right);
    case EXPR_CALL:
        if (is_function(e->call.name) || strncmp(e->call.name, "FN", 2) == 0) return 0;
        for (int i = 0; i < e->call.nargs; i++)
            if (!pure_expr(e->call.args[i])) return 0;
        return 1;
    default:
        return 0;
    }
}

/* a string operand's pointer: a literal's or (nothing evaluated after it
 * that could change it: later_pure) a variable's is only borrowed (*own
 * 0); anything else is a reference to let go of (*own 1) */
static int str_operand(expr_t *e, int later_pure, int *own) {
    if (e->type == EXPR_LITERAL) {
        int cb = h_ncarg, id = bc_intern_str(e->literal.sval->data, e->literal.sval->len);
        carg(iconst(id), 0);
        carg(saddr(e->literal.sval->data, e->literal.sval->len), 0);
        carg(iconst(e->literal.sval->len), 0);
        *own = 0;
        return call_end(cb, 3, "bcrt_lit", NULL);
    }
    if (later_pure && is_plain_var(e)) {
        var_t *v = var_get(e->var.name, e->var.var_type, e->line);
        if (v->type == VAL_STRING) {
            *own = 0;
            return hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL);
        }
    }
    *own = 1;
    return expr(e).lo;
}

static void str_release(int p, int own) {
    if (own) {
        int cb = h_ncarg;
        carg(p, 0);
        call_end(cb, 1, "bcrt_unref", NULL);
    }
}

/* LEN, ASC, LEFT$, RIGHT$, MID$ of a known string, CHR$: their typed
 * entries, not builtin_call by name; every argument evaluated, then made
 * integers in order (as fn_mid and the others do), as *r */
static int builtin_str(const char *name, int n, expr_t **args, bv_t *r) {
    bv_t a[2];
    int cb, p, own, x[2], later = 1, res;
    if (is(name, "CHR$") && n == 1) {
        a[0] = expr(args[0]);
        x[0] = coerce(a[0], VAL_LONG).lo;
        cb = h_ncarg;
        carg(x[0], 0);
        *r = mk(call_end(cb, 1, "bcrt_chr", NULL), -1, -1, VAL_STRING);
        return 1;
    }
    if (!(n >= 1 && static_str(args[0]) &&
          (((is(name, "LEN") || is(name, "ASC")) && n == 1) ||
           ((is(name, "LEFT$") || is(name, "RIGHT$")) && n == 2) ||
           (is(name, "MID$") && (n == 2 || n == 3)))))
        return 0;
    for (int i = 1; i < n; i++) later = later && pure_expr(args[i]);
    p = str_operand(args[0], later, &own);
    for (int i = 1; i < n; i++) a[i - 1] = expr(args[i]);
    for (int i = 1; i < n; i++) x[i - 1] = coerce(a[i - 1], VAL_LONG).lo;
    if (is(name, "LEN")) {
        res = ld(p, 4);                 /* (sb_string_t: its len) */
        str_release(p, own);
        *r = mk(res, -1, -1, VAL_INTEGER);
        return 1;
    }
    cb = h_ncarg;
    carg(p, 0);
    if (is(name, "ASC")) {
        res = call_end(cb, 1, "bcrt_asc", NULL);
        str_release(p, own);
        *r = mk(res, -1, -1, VAL_INTEGER);
        return 1;
    }
    if (is(name, "MID$")) {
        carg(x[0], 0);
        carg(n == 3 ? x[1] : iconst(0), 0);
        carg(iconst(n == 3), 0);
        res = call_end(cb, 4, "bcrt_mid", NULL);
    } else {
        carg(x[0], 0);
        res = call_end(cb, 2, is(name, "LEFT$") ? "bcrt_left" : "bcrt_right", NULL);
    }
    str_release(p, own);
    *r = mk(res, -1, -1, VAL_STRING);
    return 1;
}

/* a builtin of n values, 3 at most */
static bv_t builtin_of(const char *name, int n, bv_t *a) {
    bv_t r;
    int cb, ty;
    if (builtin_native(name, n, a, &r)) return r;
    ty = builtin_type(name, n, a);
    for (int i = 0; i < 3; i++) a[i] = dynv(a[i]);
    cb = h_ncarg;
    carg(saddr(name, (int)strlen(name)), 0);
    carg(iconst(n), 0);
    for (int i = 0; i < 3; i++) carg_bv(a[i]);
    r = bv_call("bcrt_fn", cb, 11);
    return ty == ST_DYN ? r : typed(r, ty);
}

static bv_t builtin_fn(expr_t *e, const char *name, int n, expr_t **args) {
    bv_t a[3], r;
    if (builtin_str(name, n, args, &r)) return r;
    if (n > 3 && (strcmp(name, "MIN") == 0 || strcmp(name, "MAX") == 0)) {  /* (two at a time) */
        r = expr(args[0]);
        for (int i = 1; i < n; i++) {
            a[0] = r;
            a[1] = expr(args[i]);
            a[2] = zero();
            r = builtin_of(name, 2, a);
        }
        return r;
    }
    if (n > 3 || strcmp(name, "TAB") == 0 || strcmp(name, "SPC") == 0) {   /* (TAB, SPC in a PRINT list: bc_print) */
        bc_not_yet(e->line, n > 3 ? "a builtin of more than three arguments" : "TAB and SPC outside PRINT");
        n = 0;
    }
    for (int i = 0; i < 3; i++) a[i] = i < n ? expr(args[i]) : zero();
    return builtin_of(name, n, a);
}

static bv_t bin_call(const char *name, int op, bv_t a, bv_t b) {
    int cb;
    a = dynv(a);
    b = dynv(b);
    cb = h_ncarg;
    carg(iconst(op), 0);
    carg_bv(a);
    carg_bv(b);
    return bv_call(name, cb, 7);
}

/* name(i[, j...]): the subscripts (8 at most, as the parser takes them),
 * evaluated left to right */
static void sub_args(int line, int n, expr_t **ix, bv_t *a) {
    (void)line;
    /* (each made an integer as it comes: an overflow in the first stops
     * the second being evaluated at all -- QBasic) */
    for (int i = 0; i < 8; i++) a[i] = i < n ? coerce(expr(ix[i]), VAL_LONG) : zero();
}

/* --- arrays: the interpreter's, their elements reached directly ----- */

/* each array name's cell in bcrt_acache (bc_rt.c) */
#define BC_ACELLS 256
#define BC_ACELL 36             /* gen, data, lower bounds[3], sizes[3], activation */
#define BC_ELEM 12              /* a value_t: its type, then its number or string */
static char bc_anames[BC_ACELLS][64];
static int bc_nanames;

static int array_id(const char *name, int line) {
    for (int i = 0; i < bc_nanames; i++)
        if (strcmp(bc_anames[i], name) == 0) return i;
    if (bc_nanames == BC_ACELLS) { bc_not_yet(line, "more than 256 arrays"); return 0; }
    strncpy(bc_anames[bc_nanames], name, 63);
    bc_anames[bc_nanames][63] = '\0';
    return bc_nanames++;
}

static int ld(int addr, int off) {
    if (off) addr = hi_emit(HI_ADDI, TY_INT, addr, -1, off, NULL);
    return hi_emit(HI_LOAD, TY_INT, addr, -1, 0, NULL);
}

static void st(int addr, int off, int v) {
    if (off) addr = hi_emit(HI_ADDI, TY_INT, addr, -1, off, NULL);
    hi_emit(HI_STORE, TY_INT, addr, v, 0, NULL);
}

/* the address of name(sub...)'s element, as array_get finds it: the
 * subscripts made integers (val_to_integer), the array (or an implicit
 * one, eval_array_for) through its cell, each subscript in its
 * dimension (Subscript out of range) */
static int array_elem_ix(int line, const char *name, int n, bv_t *sub, int *ix);

static int array_elem(int line, const char *name, int n, bv_t *sub) {
    int ix[8];
    return array_elem_ix(line, name, n, sub, ix);
}

/* (and the subscripts made integers, in ix) */
/* A loop whose body cannot change an array (region_for, below) holds
 * that array's data and bounds in values made before it, not the cell:
 * the array's mirror, for as long as the loop's text lasts */
typedef struct { char name[64]; int n, data, lb[3], dim[3]; } mirror_t;
#define BC_MIRRORS 16
static mirror_t bc_mirrors[BC_MIRRORS];
static int bc_nmirrors;
static int bc_events;           /* the program sets an event trap (ON TIMER, ON KEY ...) */

/* name's cell, good now: looked up (or made) if the generation has moved */
static int array_cell(int line, const char *name, int n) {
    /* (a cell is good until an array is made or moved; a name of a
     * procedure's means another array each activation, so its cell is its
     * procedure's and holds for the activation that filled it) */
    int module = arr_mode(name) == ARRAY_MODULE;
    char key[72];
    int id, cell, fast, slow, cb, good;
    if (module) snprintf(key, sizeof key, "%s", name);
    else snprintf(key, sizeof key, "~%p~%s", (void *)bc_proc, name);
    id = array_id(key, line);
    cell = hi_emit(HI_ADDI, TY_INT, hi_emit(HI_GADDR, TY_INT, -1, -1, 0, "bcrt_acache"), -1,
                   id * BC_ACELL, NULL);
    fast = new_blk();
    slow = new_blk();
    good = bin(HI_SEQ, ld(hi_emit(HI_GADDR, TY_INT, -1, -1, 0, "array_dim_generation"), 0), ld(cell, 0));
    if (!module)
        good = bin(HI_AND, good, bin(HI_SEQ, ld(hi_emit(HI_GADDR, TY_INT, -1, -1, 0, "array_scope_now"), 0), ld(cell, 32)));
    hi_emit(HI_BRC, TY_VOID, good, fast, slow, NULL);
    bc_live = 0;
    begin_blk(slow);
    cb = h_ncarg;
    carg(saddr(name, (int)strlen(name)), 0);
    carg(iconst(n), 0);
    carg(iconst(id), 0);
    carg(iconst(arr_type(name)), 0);
    carg(iconst(arr_mode(name)), 0);
    call_end(cb, 5, "bcrt_alook", NULL);
    goto_blk(fast);
    begin_blk(fast);
    return cell;
}

static int array_elem_ix(int line, const char *name, int n, bv_t *sub, int *ix) {
    int cell, flat = 0, cb;
    for (int i = 0; i < n; i++) ix[i] = coerce(sub[i], VAL_LONG).lo;
    for (int k = bc_nmirrors - 1; k >= 0; k--) {
        mirror_t *m = &bc_mirrors[k];
        if (m->n != n || strcmp(m->name, name) != 0) continue;
        for (int i = 0; i < n; i++) {
            int x = bin(HI_SUB, ix[i], m->lb[i]);
            guard(bin(HI_SLTU, x, m->dim[i]), ERR_SUBSCRIPT_OUT_OF_RANGE);
            flat = i == 0 ? x : bin(HI_ADD, bin(HI_MUL, flat, m->dim[i]), x);
        }
        return bin(HI_ADD, m->data, bin(HI_MUL, flat, iconst(BC_ELEM)));
    }
    if (n > 3) {                /* (more dimensions than a cell keeps: the run time's) */
        int blk = alloca_of(TY_INT, 4 * n);
        for (int i = 0; i < n; i++) st(blk, 4 * i, ix[i]);
        cb = h_ncarg;
        carg(saddr(name, (int)strlen(name)), 0);
        carg(iconst(n), 0);
        carg(iconst(arr_type(name)), 0);
        carg(iconst(arr_mode(name)), 0);
        carg(blk, 0);
        return call_end(cb, 5, "bcrt_elem_n", NULL);
    }
    cell = array_cell(line, name, n);
    {
        for (int i = 0; i < n; i++) {
            int dim = ld(cell, 20 + 4 * i), x = bin(HI_SUB, ix[i], ld(cell, 8 + 4 * i));
            guard(bin(HI_SLTU, x, dim), ERR_SUBSCRIPT_OUT_OF_RANGE);
            flat = i == 0 ? x : bin(HI_ADD, bin(HI_MUL, flat, dim), x);
        }
    }
    if (n == 0) flat = iconst(0);
    return bin(HI_ADD, ld(cell, 4), bin(HI_MUL, flat, iconst(BC_ELEM)));
}

/* name(sub...) = x: the element found, then x made its type (store_into) */
static void array_store(int line, const char *name, int n, bv_t *sub, bv_t x) {
    int ty = arr_type(name), ea = array_elem(line, name, n, sub);
    x = store_coerce(x, ty);
    if (ty == VAL_STRING) {
        int old, cb;
        x.lo = fix_str(x.lo, arr_fixlen(name));
        old = ld(ea, 4);
        st(ea, 4, x.lo);
        cb = h_ncarg;
        carg(old, 0);
        call_end(cb, 1, "bcrt_unref", NULL);
        return;
    }
    st(ea, 4, x.lo);
    if (st_flt(ty)) st(ea, 8, x.hi);
}

/* --- operators on values of fixed types: native, held to value.c ---- */

/* + - * of two integers (val_add...: int_result), Overflow past the
 * wider one's range */
static bv_t int_arith(int op, bv_t a, bv_t b) {
    int st = (a.st == VAL_LONG || b.st == VAL_LONG) ? VAL_LONG : VAL_INTEGER, r;
    if (a.k && b.k) {
        long long x = (long long)a.kv, y = (long long)b.kv;
        long long z = op == OP_ADD ? x + y : op == OP_SUB ? x - y : x * y;
        if (st == VAL_LONG ? (z >= -2147483648LL && z <= 2147483647LL) : INT16_OK(z))
            return kint(z, st);
    }
    r = bin(op == OP_ADD ? HI_ADD : op == OP_SUB ? HI_SUB : HI_MUL, a.lo, b.lo);
    if (st == VAL_INTEGER)              /* (16-bit operands: exact in 32) */
        check16(r);
    else if (op == OP_MUL)
        guard(bin(HI_SEQ, bin(HI_MULH, a.lo, b.lo), bin(HI_SRA, r, iconst(31))), ERR_OVERFLOW);
    else {
        int x = op == OP_ADD ? bin(HI_AND, bin(HI_XOR, a.lo, r), bin(HI_XOR, b.lo, r))
                             : bin(HI_AND, bin(HI_XOR, a.lo, b.lo), bin(HI_XOR, a.lo, r));
        guard(bin(HI_SGE, x, iconst(0)), ERR_OVERFLOW);
    }
    return mk(r, -1, -1, st);
}

/* + - * / where a float is among them (or /): the double the
 * interpreter computes (val_float: a DOUBLE if one is or a LONG, else a SINGLE,
 * unrounded) */
static bv_t flt_arith(int op, bv_t a, bv_t b) {
    int st = VAL_IS_WIDE(a.st) || VAL_IS_WIDE(b.st) ? VAL_DOUBLE : VAL_SINGLE;
    int alo, ahi, blo, bhi;
    bv_t r;
    if (a.k && b.k && !(op == OP_DIV && b.kv == 0))
        return kdbl(op == OP_ADD ? a.kv + b.kv : op == OP_SUB ? a.kv - b.kv :
                    op == OP_MUL ? a.kv * b.kv : a.kv / b.kv, st);
    dwords(a, &alo, &ahi);
    dwords(b, &blo, &bhi);
    if (op == OP_DIV && !(b.k && b.kv != 0)) {
        /* (0 / 0 is an Overflow) */
        int nz = bin(HI_OR, blo, bin(HI_SLL, bhi, iconst(1)));
        int cont = new_blk(), zero = new_blk();
        hi_emit(HI_BRC, TY_VOID, bin(HI_SNE, nz, iconst(0)), cont, zero, NULL);
        bc_live = 0;
        begin_blk(zero);
        hi_emit(HI_BRC, TY_VOID, bin(HI_SNE, bin(HI_OR, alo, bin(HI_SLL, ahi, iconst(1))), iconst(0)),
                fail_blk(ERR_DIVISION_BY_ZERO), fail_blk(ERR_OVERFLOW), NULL);
        bc_live = 0;
        begin_blk(cont);
    }
    r = mk(0, 0, -1, st);
    r.lo = call_d2(op == OP_ADD ? "__fp64_add" : op == OP_SUB ? "__fp64_sub" :
                   op == OP_MUL ? "__fp64_mul" : "__fp64_div", alo, ahi, blo, bhi, &r.hi);
    return r;
}

static bv_t binary(int op, bv_t a, bv_t b) {
    if (st_int(a.st) && st_int(b.st)) {
        int st = (a.st == VAL_LONG || b.st == VAL_LONG) ? VAL_LONG : VAL_INTEGER;
        switch (op) {
        case OP_ADD: case OP_SUB: case OP_MUL:
            return int_arith(op, a, b);
        case OP_AND: return mk(bin(HI_AND, a.lo, b.lo), -1, -1, st);
        case OP_OR:  return mk(bin(HI_OR, a.lo, b.lo), -1, -1, st);
        case OP_XOR: return mk(bin(HI_XOR, a.lo, b.lo), -1, -1, st);
        case OP_IMP:
            return mk(bin(HI_OR, hi_emit(HI_BNOT, TY_INT, a.lo, -1, 0, NULL), b.lo), -1, -1, st);
        case OP_EQV:
            return mk(hi_emit(HI_BNOT, TY_INT, bin(HI_XOR, a.lo, b.lo), -1, 0, NULL), -1, -1, st);
        case OP_IDIV: case OP_MOD:      /* by a constant of neither 0 nor -1: in range */
            if (b.k && b.kv != 0 && b.kv != -1)
                return mk(bin(op == OP_IDIV ? HI_DIV : HI_REM, a.lo, b.lo), -1, -1, st);
            return typed(bin_call("bcrt_bin", op, a, b), st);
        default: break;
        }
    }
    if (st_num(a.st) && st_num(b.st)) {
        int fst = VAL_IS_WIDE(a.st) || VAL_IS_WIDE(b.st) ? VAL_DOUBLE : VAL_SINGLE;
        if (op == OP_ADD || op == OP_SUB || op == OP_MUL || op == OP_DIV)
            return flt_arith(op, a, b);
        if (op == OP_POW) return typed(bin_call("bcrt_bin", op, a, b), fst);
        if (int_op(op)) return typed(bin_call("bcrt_bin", op, a, b), VAL_LONG);
    }
    if (op == OP_STRCAT || (op == OP_ADD && a.st == VAL_STRING && b.st == VAL_STRING))
        return typed(bin_call("bcrt_bin", op, a, b), VAL_STRING);
    return bin_call("bcrt_bin", op, a, b);
}

/* a comparison's truth, 0 or 1 (val_compare) */
static int compare01(int op, bv_t a, bv_t b) {
    int alo, ahi, blo, bhi, cb;
    if (st_int(a.st) && st_int(b.st)) {
        switch (op) {
        case CMP_EQ: return bin(HI_SEQ, a.lo, b.lo);
        case CMP_NE: return bin(HI_SNE, a.lo, b.lo);
        case CMP_LT: return bin(HI_SLT, a.lo, b.lo);
        case CMP_GT: return bin(HI_SGT, a.lo, b.lo);
        case CMP_LE: return bin(HI_SLE, a.lo, b.lo);
        default:     return bin(HI_SGE, a.lo, b.lo);
        }
    }
    if (st_num(a.st) && st_num(b.st)) {
        dwords(a, &alo, &ahi);
        dwords(b, &blo, &bhi);
        switch (op) {
        case CMP_EQ: return call_d2("__fp64_eq", alo, ahi, blo, bhi, NULL);
        case CMP_NE: return bin(HI_XOR, call_d2("__fp64_eq", alo, ahi, blo, bhi, NULL), iconst(1));
        case CMP_LT: return call_d2("__fp64_lt", alo, ahi, blo, bhi, NULL);
        case CMP_GT: return call_d2("__fp64_lt", blo, bhi, alo, ahi, NULL);
        case CMP_LE: return call_d2("__fp64_le", alo, ahi, blo, bhi, NULL);
        default:     return call_d2("__fp64_le", blo, bhi, alo, ahi, NULL);
        }
    }
    a = dynv(a);
    b = dynv(b);
    cb = h_ncarg;
    carg(iconst(op), 0);
    carg_bv(a);
    carg_bv(b);
    return call_end(cb, 7, "bcrt_cmpi", NULL);
}

static bv_t unary(int op, bv_t a) {
    if (op == OP_NEG && st_int(a.st)) {
        if (a.k && (a.st == VAL_LONG ? a.kv != -2147483648.0 : a.kv != -32768)) return kint(-(long long)a.kv, a.st);
        if (a.st == VAL_INTEGER) {
            int r = hi_emit(HI_NEG, TY_INT, a.lo, -1, 0, NULL);
            check16(r);
            return mk(r, -1, -1, a.st);
        }
        guard(bin(HI_SNE, a.lo, iconst((int)0x80000000u)), ERR_OVERFLOW);
        return mk(hi_emit(HI_NEG, TY_INT, a.lo, -1, 0, NULL), -1, -1, a.st);
    }
    if (op == OP_NEG && st_flt(a.st)) {
        if (a.k) return kdbl(-a.kv, a.st);
        return mk(a.lo, bin(HI_XOR, a.hi, iconst((int)0x80000000u)), -1, a.st);
    }
    if (op == OP_NOT && st_int(a.st))
        return mk(hi_emit(HI_BNOT, TY_INT, a.lo, -1, 0, NULL), -1, -1, a.st);
    {
        int cb, flt = st_flt(a.st);
        bv_t r;
        a = dynv(a);
        cb = h_ncarg;
        carg(iconst(op), 0);
        carg_bv(a);
        r = bv_call("bcrt_un", cb, 4);
        return flt ? typed(r, VAL_LONG) : r;    /* (NOT: - of a float is above) */
    }
}

/* --- DEF FN, inlined where it is called --------------------------- */

static stmt_t **bc_fns;
static int bc_nfns, bc_capfns;
static const char *bc_fn_open[16];     /* the DEF FNs being inlined, outermost first */
static int bc_nfn_open;
static int bc_nfn_copies;              /* bodies lowered for the outermost call so far */
#define BC_FN_COPIES 1024              /* the most one call may come to: with FNB calling FNA
                                        * twice, FNC FNB twice ..., they double at each DEF */

static stmt_t *def_fn_find(const char *name) {
    for (int i = 0; i < bc_nfns; i++)
        if (strcmp(bc_fns[i]->def_fn.name, name) == 0) return bc_fns[i];
    return NULL;
}

/* FNname(args), as call_def_fn: each argument evaluated in the caller's
 * scope and stored into its parameter (typed by its name or its AS), the body
 * evaluated with the parameters in a scope of their own, the result made
 * the type of the function's name.  The body is lowered here, at the
 * call: every DEF FN is defined before the program runs (a use before
 * the DEF is fine -- the user's ruling, QB refusing it). */
static bv_t def_fn_call(expr_t *e, const char *name, int nargs, expr_t **args) {
    stmt_t *d = def_fn_find(name);
    var_t *params[16];
    bv_t r;
    int saved, saved0;
    if (!d) { bc_not_yet(e->line, "a DEF FN that is not defined"); return zero(); }
    for (int i = 0; i < bc_nfn_open; i++)
        if (strcmp(bc_fn_open[i], name) == 0) {
            bc_not_yet(e->line, "a DEF FN that calls itself");
            return zero();
        }
    if (nargs != d->def_fn.nparams || bc_nfn_open >= 16 || bc_nscope + nargs > 64) {
        bc_not_yet(e->line, "this DEF FN call");
        return zero();
    }
    if (bc_nfn_open == 0) bc_nfn_copies = 0;
    if (bc_nfn_copies >= BC_FN_COPIES) {
        bc_not_yet(e->line, "a DEF FN call of more than 1024 in one another");
        return zero();
    }
    for (int i = 0; i < nargs; i++) {
        params[i] = var_param(d->def_fn.params[i], d->def_fn.param_types[i]);
        var_store(params[i], expr(args[i]));
    }
    saved = bc_nscope;
    saved0 = bc_scope0;
    bc_scope0 = bc_nscope;
    for (int i = 0; i < nargs; i++) bc_scope[bc_nscope++] = params[i];
    bc_fn_open[bc_nfn_open++] = name;
    bc_nfn_copies++;
    r = expr(d->def_fn.body);
    bc_nfn_open--;
    bc_nscope = saved;
    bc_scope0 = saved0;
    return coerce(r, name_type(name + 2));   /* (FNname: name's letter, as call_def_fn) */
}

/* var.field's value_t (exec_field_assign, eval_expr): var a record (one
 * whose DIM has run: Undefined variable otherwise, as the interpreter
 * says it), field one of its TYPE's (Undefined field); *ty its type */
#define BC_RECORD_FIELDS 12     /* refcount, type_idx, nfields: then the fields */
static int record_of(int line, const char *var, expr_t *elem, int *t);

static int field_at(int line, const char *var, const char *field, expr_t *elem,
                    int *ty, int *flen, int *recp) {
    int f, rec, t, cb;
    *ty = VAL_INTEGER;
    if (flen) *flen = 0;
    rec = record_of(line, var, elem, &t);
    if (recp) *recp = rec;
    if (t < 0) return iconst(0);
    f = field_find(t, field);
    if (f < 0) {
        cb = h_ncarg;
        carg(iconst(ERR_UNDEFINED_FIELD), 0);
        call_end(cb, 1, "bcrt_err", NULL);
        return rec;
    }
    *ty = field_type(t, f);
    if (flen) *flen = bc_types[t]->type_def.fields[f].fixlen;
    return hi_emit(HI_ADDI, TY_INT, rec, -1, BC_RECORD_FIELDS + f * BC_ELEM, NULL);
}

static int field_addr(int line, const char *var, const char *field, expr_t *elem,
                      int *ty, int *flen) {
    return field_at(line, var, field, elem, ty, flen, NULL);
}

/* the TYPE of the record e names -- a variable, an element, a field --
 * or -1 (nothing emitted) */
static int rec_type(const expr_t *e);
static int owner_type(const char *var, const expr_t *elem) {     /* (what a field is of) */
    var_t *v;
    if (elem) return rec_type(elem);
    v = var_find(var);
    return v && v->type == VAL_RECORD ? v->rtype : -1;
}
static int rec_type(const expr_t *e) {
    if (e->type == EXPR_VARIABLE) return owner_type(e->var.name, NULL);
    if (e->type == EXPR_CALL && !e->paren) return arr_rtype(e->call.name);
    if (e->type == EXPR_FIELD_ACCESS) {
        int t = owner_type(e->field.var_name, e->field.elem);
        int f = t >= 0 ? field_find(t, e->field.field_name) : -1;
        return f >= 0 ? field_rtype(t, f) : -1;
    }
    return -1;
}

/* the record var names, or that elem is: an element var(subscripts) of an
 * array of records, or a field that is a record -- Undefined variable for
 * a record whose DIM has not run, Type mismatch for an element not yet
 * one (the interpreter's field_slot); *t its TYPE (-1: refused) */
static int record_of(int line, const char *var, expr_t *elem, int *t) {
    int rec;
    if (elem) {
        bv_t a[8];
        int ea, ty;
        *t = rec_type(elem);
        if (*t < 0) {
            bc_not_yet(line, elem->type == EXPR_CALL ? "a field of no array of records" : "a field of what is no record");
            return iconst(0);
        }
        if (elem->type == EXPR_FIELD_ACCESS)
            return ld(field_addr(line, var, elem->field.field_name, elem->field.elem, &ty, NULL), 4);
        sub_args(line, elem->call.nargs, elem->call.args, a);
        ea = array_elem(line, var, elem->call.nargs, a);
        guard(bin(HI_SEQ, ld(ea, 0), iconst(VAL_RECORD)), ERR_TYPE_MISMATCH);
        return ld(ea, 4);
    }
    var_t *v = var_find(var);
    if (!v || v->type != VAL_RECORD) {
        bc_not_yet(line, "a field of no record DIMmed before it");
        *t = -1;
        return iconst(0);
    }
    *t = v->rtype;
    rec = hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL);
    guard(bin(HI_SNE, rec, iconst(0)), ERR_UNDEFINED_VAR);
    return rec;
}

/* the record e names (rec_type(e) >= 0) */
static int record_at(expr_t *e, int line) {
    int t;
    return e->type == EXPR_VARIABLE ? record_of(line, e->var.name, NULL, &t) :
           record_of(line, e->type == EXPR_CALL ? e->call.name : e->field.var_name, e, &t);
}

/* the bytes of the record e names (its element's subscripts looked at),
 * or -1: e is no record */
static int record_len(expr_t *e, int line) {
    int t = rec_type(e);
    if (t < 0) return -1;
    record_at(e, line);
    return type_bytes(t, bc_types[t]->type_def.nfields);
}

/* a record as a whole value (b = a, b = c(i), b = a.f): the record it
 * names, or -1 (refused) */
static int record_value(expr_t *e, int line) {
    if (rec_type(e) >= 0) return record_at(e, line);
    bc_not_yet(line, "a record from this");
    return -1;
}

/* record dst made src's copy, field by field (record_store) */
static void record_copy(int dst, int src) {
    int cb = h_ncarg;
    carg(dst, 0);
    carg(src, 0);
    call_end(cb, 2, "bcrt_record_copy", NULL);
}

static bv_t field_read(expr_t *e) {
    int ty, ea = field_addr(e->line, e->field.var_name, e->field.field_name, e->field.elem, &ty, NULL);
    if (ty == VAL_RECORD) { bc_not_yet(e->line, "a record as a value"); return zero(); }
    if (ty == VAL_STRING) {
        int cb = h_ncarg;
        carg(ld(ea, 4), 0);
        return mk(call_end(cb, 1, "bcrt_ref", NULL), -1, -1, VAL_STRING);
    }
    return mk(ld(ea, 4), st_flt(ty) ? ld(ea, 8) : -1, -1, ty);
}

/* x stored in the field at ea, of type ty (a STRING * flen's cut or
 * padded), made the field's type as val_coerce makes it (a DOUBLE kept
 * as it is) */
static void field_store(int ea, int ty, int flen, bv_t x) {
    if (!(ty == VAL_DOUBLE && x.st == VAL_DOUBLE)) x = coerce(x, ty);
    if (ty == VAL_STRING) {
        int old, cb;
        x.lo = fix_str(x.lo, flen);
        old = ld(ea, 4);
        st(ea, 4, x.lo);
        cb = h_ncarg;
        carg(old, 0);
        call_end(cb, 1, "bcrt_unref", NULL);
        return;
    }
    st(ea, 4, x.lo);
    if (st_flt(ty)) st(ea, 8, x.hi);
}

/* var.field = e, var(subscripts).field = e: e first, then the record and
 * the field (QBasic's order: exec_field_assign) */
static void field_assign(stmt_t *s) {
    int ty, ea, flen;
    bv_t x;
    int t = owner_type(s->field_assign.var_name, s->field_assign.elem);
    int f = t >= 0 ? field_find(t, s->field_assign.field_name) : -1;
    if (f >= 0 && field_type(t, f) == VAL_RECORD) {     /* a record's copy */
        int src = record_value(s->field_assign.value, s->line);
        if (src < 0) return;
        ea = field_addr(s->line, s->field_assign.var_name, s->field_assign.field_name,
                        s->field_assign.elem, &ty, &flen);
        record_copy(ld(ea, 4), src);
        return;
    }
    x = expr(s->field_assign.value);
    ea = field_addr(s->line, s->field_assign.var_name, s->field_assign.field_name,
                    s->field_assign.elem, &ty, &flen);
    field_store(ea, ty, flen, x);
}

static bv_t array_read(expr_t *e) {
    bv_t a[8];
    int ty = arr_type(e->call.name), ea;
    sub_args(e->line, e->call.nargs, e->call.args, a);
    ea = array_elem(e->line, e->call.name, e->call.nargs, a);
    if (ty == VAL_STRING) {
        int cb = h_ncarg;
        carg(ld(ea, 4), 0);
        return mk(call_end(cb, 1, "bcrt_ref", NULL), -1, -1, VAL_STRING);
    }
    return mk(ld(ea, 4), st_flt(ty) ? ld(ea, 8) : -1, -1, ty);
}

/* LBOUND(a[, dim]) and UBOUND: the array named, its bound (eval_bound) */
static bv_t bound(expr_t *e) {
    const char *name = NULL;
    expr_t *a = e->call.nargs >= 1 ? e->call.args[0] : NULL;
    int dim, cb;
    if (a && a->type == EXPR_VARIABLE) name = a->var.name;
    else if (a && a->type == EXPR_CALL && a->call.nargs == 0) name = a->call.name;
    if (!name) {                /* (Illegal function call, as eval_expr says it) */
        cb = h_ncarg;
        carg(iconst(ERR_ILLEGAL_FUNCTION_CALL), 0);
        call_end(cb, 1, "bcrt_err", NULL);
        return zero();
    }
    dim = e->call.nargs >= 2 ? coerce(expr(e->call.args[1]), VAL_LONG).lo : iconst(1);
    cb = h_ncarg;
    carg(saddr(name, (int)strlen(name)), 0);
    carg(dim, 0);
    carg(iconst(e->call.name[0] == 'U'), 0);
    carg(iconst(arr_mode(name)), 0);
    return bv_call("bcrt_bound", cb, 4);
}

static int compare_expr(expr_t *e) {
    bv_t a, b;
    if (static_str(e->compare.left) && static_str(e->compare.right)) {
        int oa, ob, pa, pb, cb, r;
        pa = str_operand(e->compare.left, pure_expr(e->compare.right), &oa);
        pb = str_operand(e->compare.right, 1, &ob);
        cb = h_ncarg;
        carg(pa, 0); carg(pb, 0);
        r = call_end(cb, 2, "bcrt_scmp", NULL);
        str_release(pa, oa);
        str_release(pb, ob);
        switch (e->compare.op) {
        case CMP_EQ: return bin(HI_SEQ, r, iconst(0));
        case CMP_NE: return bin(HI_SNE, r, iconst(0));
        case CMP_LT: return bin(HI_SLT, r, iconst(0));
        case CMP_GT: return bin(HI_SGT, r, iconst(0));
        case CMP_LE: return bin(HI_SLE, r, iconst(0));
        default:     return bin(HI_SGE, r, iconst(0));
        }
    }
    a = expr(e->compare.left);
    b = expr(e->compare.right);
    return compare01(e->compare.op, a, b);
}


/* s$ + e, s$ a string variable of the variable-length kind and e more
 * than a constant or a variable: QBasic reads s$ as it concatenates,
 * after e (a FUNCTION in e that changes s$ is seen) -- as the
 * interpreter's EXPR_BINARY; reading s$ does nothing else */
static int lazy_concat(const expr_t *e) {
    const expr_t *l = e->binary.left, *r = e->binary.right;
    var_t *v;
    if (e->binary.op != OP_ADD || l->type != EXPR_VARIABLE || calls_function0(l->var.name) || r->type == EXPR_LITERAL) return 0;
    if (r->type == EXPR_VARIABLE && !is_function(r->var.name)) return 0;
    if (name_type(l->var.name) != VAL_STRING) return 0;
    v = var_find(l->var.name);
    return !v || !v->fixlen;
}

static bv_t expr(expr_t *e) {
    switch (e->type) {
    case EXPR_LITERAL:
        if (e->literal.type == VAL_STRING) {
            int cb = h_ncarg, id = bc_intern_str(e->literal.sval->data, e->literal.sval->len);
            carg(iconst(id), 0);
            carg(saddr(e->literal.sval->data, e->literal.sval->len), 0);
            carg(iconst(e->literal.sval->len), 0);
            return mk(call_end(cb, 3, "bcrt_lit_ref", NULL), -1, -1, VAL_STRING);
        }
        if (st_int(e->literal.type)) return kint(e->literal.ival, e->literal.type);
        return kdbl(e->literal.dval, e->literal.type);
    case EXPR_VARIABLE:
        if (bare_builtin(e->var.name))       /* RND, TIMER... with no ( ) */
            return builtin_fn(e, e->var.name, 0, NULL);
        if (strncmp(e->var.name, "FN", 2) == 0 && def_fn_find(e->var.name))
            return def_fn_call(e, e->var.name, 0, NULL);  /* DEF FNM = 123: FNM calls it */
        if (strcmp(e->var.name, "ERR") == 0 || strcmp(e->var.name, "ERL") == 0) {
            int cb = h_ncarg;
            carg(iconst(e->var.name[2] == 'L'), 0);
            return bv_call("bcrt_errvar", cb, 1);
        }
        if (calls_function0(e->var.name)) {
            bv_t r;
            if (var_find(e->var.name)) {        /* (a variable too, here: which, when, is the run's) */
                bc_not_yet(e->line, "a FUNCTION's name assigned outside it");
                return zero();
            }
            proc_call(e->line, proc_find(e->var.name), 0, NULL, &r);
            return r;
        }
        {
            var_t *v = var_get(e->var.name, e->var.var_type, e->line);
            if (v->type == VAL_RECORD) { bc_not_yet(e->line, "a record as a value"); return zero(); }
            return var_load(v);
        }
    case EXPR_BINARY: {
        bv_t a, b;
        if (e->binary.op == OP_ADD && static_str(e->binary.left) && static_str(e->binary.right)) {
            int oa, ob, pa, pb, cb, r;
            if (lazy_concat(e)) {       /* (s$ read after e, as QBasic reads it) */
                pb = str_operand(e->binary.right, 1, &ob);
                pa = str_operand(e->binary.left, 1, &oa);
            } else {
                pa = str_operand(e->binary.left, pure_expr(e->binary.right), &oa);
                pb = str_operand(e->binary.right, 1, &ob);
            }
            cb = h_ncarg;
            carg(pa, 0); carg(pb, 0);
            r = call_end(cb, 2, "bcrt_cat", NULL);
            str_release(pa, oa);
            str_release(pb, ob);
            return mk(r, -1, -1, VAL_STRING);
        }
        if (lazy_concat(e)) {           /* (s$ read after e, as QBasic reads it) */
            b = expr(e->binary.right);
            a = expr(e->binary.left);
        } else {
            a = expr(e->binary.left);
            b = expr(e->binary.right);
        }
        return binary(e->binary.op, a, b);
    }
    case EXPR_COMPARE:          /* -1 or 0, an INTEGER */
        return mk(hi_emit(HI_NEG, TY_INT, compare_expr(e), -1, 0, NULL), -1, -1, VAL_INTEGER);
    case EXPR_UNARY:
        return unary(e->unary.op, expr(e->unary.operand));
    case EXPR_FIELD_ACCESS:
        return field_read(e);
    case EXPR_CALL:
        if (is_function(e->call.name)) {        /* (before an array or a builtin: as eval_expr) */
            bv_t r;
            proc_call(e->line, proc_find(e->call.name), e->call.nargs, e->call.args, &r);
            return r;
        }
        if (e->call.nargs == 1 && is_addr_fn(e->call.name) && is_builtin_call(e->call.name)) return addr_of(e);
        if (e->call.nargs == 1 && strcmp(e->call.name, "LEN") == 0 && is_builtin_call("LEN")) {
            int size = record_len(e->call.args[0], e->line);    /* LEN of a record: its TYPE's bytes */
            if (size >= 0) return kint(size, VAL_INTEGER);
        }
        if (is_builtin_call(e->call.name))
            return builtin_fn(e, e->call.name, e->call.nargs, e->call.args);
        if (strncmp(e->call.name, "FN", 2) == 0) return def_fn_call(e, e->call.name, e->call.nargs, e->call.args);
        if (strcmp(e->call.name, "LBOUND") == 0 || strcmp(e->call.name, "UBOUND") == 0)
            return bound(e);
        return array_read(e);
    default:
        bc_not_yet(e->line, "this expression");
        break;
    }
    return zero();
}

/* the condition's truth, an int (val_is_true) */
static int cond(expr_t *e) {
    bv_t c;
    int cb;
    if (e->type == EXPR_COMPARE) return compare_expr(e);
    c = expr(e);
    if (st_int(c.st)) return c.lo;
    if (st_flt(c.st))           /* (0 and -0 false) */
        return bin(HI_SNE, bin(HI_OR, c.lo, bin(HI_SLL, c.hi, iconst(1))), iconst(0));
    c = dynv(c);
    cb = h_ncarg;
    carg_bv(c);
    return call_end(cb, 3, "bcrt_true", NULL);
}

/* --- labels ------------------------------------------------------- */

typedef struct { char name[64]; int blk; } label_t;
static label_t *bc_labels;
static int bc_nlabels, bc_caplabels;

static int label_blk(const char *name) {
    for (int i = 0; i < bc_nlabels; i++)
        if (strcmp(bc_labels[i].name, name) == 0) return bc_labels[i].blk;
    if (bc_nlabels == bc_caplabels) {
        bc_caplabels = bc_caplabels ? bc_caplabels * 2 : 64;
        bc_labels = realloc(bc_labels, (size_t)bc_caplabels * sizeof(label_t));
        if (!bc_labels) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    strncpy(bc_labels[bc_nlabels].name, name, 63);
    bc_labels[bc_nlabels].name[63] = '\0';
    bc_labels[bc_nlabels].blk = new_blk();
    return bc_labels[bc_nlabels++].blk;
}

/* --- statements --------------------------------------------------- */

/* a FOR open in its block: its variable, its limit's and step's slots,
 * its body, and the block after its NEXT */
typedef struct { int st, k; double kv; int a, ahi; } slot_t;
typedef struct {
    var_t *v;
    slot_t lim, stp;
    int body, exit;
    int mbase;                  /* the mirrors below this FOR's own */
    int no_overflow;            /* NEXT cannot pass the variable's range */
} for_t;

static void bc_stmts(stmt_t *s);
static int array_settled(const char *name, int n);

/* GOSUB's return points, and the block every RETURN goes to: it pops
 * one (bcrt_return) and jumps through a table of them, made last, when
 * all are known */
static int *bc_rets;
static int bc_nrets, bc_caprets;
static int bc_ret_blk = -1;

/* a return point: its number; *back its block */
static int ret_point(int *back) {
    if (bc_nrets == bc_caprets) {
        bc_caprets = bc_caprets ? bc_caprets * 2 : 32;
        bc_rets = realloc(bc_rets, (size_t)bc_caprets * sizeof(int));
        if (!bc_rets) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    *back = new_blk();
    bc_rets[bc_nrets] = *back;
    return bc_nrets++;
}

/* push return point k, and go to blk */
static void gosub_jump(int k, int blk) {
    int cb = h_ncarg;
    carg(iconst(k), 0);
    call_end(cb, 1, "bcrt_gosub", NULL);
    goto_blk(blk);
}

static void gosub_to(int blk) {
    int back, k = ret_point(&back);
    gosub_jump(k, blk);
    begin_blk(back);
}

/* ON i GOTO / GOSUB l1, l2, ...: i made an integer as the interpreter
 * makes it; 1..n jumps (a GOSUB to the statement after), anything else
 * goes on */
static void on_branch(stmt_t *s, int is_gosub) {
    bv_t x = dynv(expr(s->on_branch.index));
    int n = s->on_branch.nlabels, cb, i, k, ok, cont = new_blk(), tab = new_blk(), back = -1, rk = -1;
    int *targets = malloc((size_t)(n ? n : 1) * sizeof(int));
    if (!targets) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    cb = h_ncarg;
    carg_bv(x);
    i = call_end(cb, 3, "bcrt_on", NULL);
    k = hi_emit(HI_ADDI, TY_INT, i, -1, -1, NULL);
    ok = hi_emit(HI_SLTU, TY_INT, k, iconst(n), 0, NULL);
    hi_emit(HI_BRC, TY_VOID, ok, tab, cont, NULL);
    bc_live = 0;
    if (is_gosub) rk = ret_point(&back);
    for (int j = 0; j < n; j++) {
        int lb = label_blk(s->on_branch.labels[j]);
        if (!is_gosub) { targets[j] = lb; continue; }
        targets[j] = new_blk();
        begin_blk(targets[j]);
        gosub_jump(rk, lb);
    }
    begin_blk(tab);
    if (n > 0) hi_emit_jmptab(k, cont, targets, n);
    else hi_emit(HI_BR, TY_VOID, -1, -1, cont, NULL);
    bc_live = 0;
    free(targets);
    if (is_gosub) {             /* the return comes back to where going on goes */
        begin_blk(back);
        goto_blk(cont);
    }
    begin_blk(cont);
}

static void ret_dispatch(void) {
    int k, ok, bt, bd;
    if (bc_ret_blk < 0) return;
    bc_at = 0;                  /* (each RETURN stored its line) */
    begin_blk(bc_ret_blk);
    k = call_end(h_ncarg, 0, "bcrt_return", NULL);
    bt = new_blk();
    bd = new_blk();
    ok = hi_emit(HI_SLTU, TY_INT, k, iconst(bc_nrets), 0, NULL);
    hi_emit(HI_BRC, TY_VOID, ok, bt, bd, NULL);
    bc_live = 0;
    begin_blk(bt);
    if (bc_nrets > 0) hi_emit_jmptab(k, bd, bc_rets, bc_nrets);
    else hi_emit(HI_BR, TY_VOID, -1, -1, bd, NULL);
    bc_live = 0;
    begin_blk(bd);              /* (only a number not pushed reaches here) */
    hi_emit(HI_RET, TY_INT, iconst(0), -1, 0, NULL);
    bc_live = 0;
}

/* what a statement s32-bc does not do yet is called, for the message */
static const char *stmt_word(int t) {
    switch (t) {
    case STMT_INPUT: return "INPUT";
    case STMT_GOSUB: return "GOSUB";
    case STMT_RETURN: return "RETURN";
    case STMT_DIM: return "DIM";
    case STMT_ARRAY_ASSIGN: return "arrays";
    case STMT_DATA: return "DATA";
    case STMT_READ: return "READ";
    case STMT_RESTORE: return "RESTORE";
    case STMT_ON_GOTO: return "ON GOTO";
    case STMT_ON_GOSUB: return "ON GOSUB";
    case STMT_SELECT: return "SELECT CASE";
    case STMT_CALL: return "CALL";
    case STMT_SUB_DEF: return "SUB";
    case STMT_FUNC_DEF: return "FUNCTION";
    case STMT_DEF_FN: return "DEF FN";
    case STMT_RANDOMIZE: return "RANDOMIZE";
    case STMT_CLS: return "CLS";
    case STMT_LOCATE: return "LOCATE";
    case STMT_COLOR: return "COLOR";
    case STMT_EXIT: return "EXIT";
    case STMT_SWAP: return "SWAP";
    case STMT_DEFTYPE: return "DEFINT and its kind";
    case STMT_CONST: return "CONST";
    case STMT_DIM_SCALAR: return "DIM AS";
    case STMT_OPEN: case STMT_CLOSE: case STMT_PRINT_FILE: case STMT_INPUT_FILE:
    case STMT_LINE_INPUT: case STMT_WRITE_FILE: return "files";
    case STMT_ON_ERROR: return "ON ERROR";
    case STMT_RESUME: return "RESUME";
    case STMT_ERROR_RAISE: return "ERROR";
    case STMT_LINE_INPUT_CONSOLE: return "LINE INPUT";
    case STMT_WRITE_CONSOLE: return "WRITE";
    case STMT_MID_ASSIGN: return "MID$ =";
    case STMT_SLEEP: return "SLEEP";
    case STMT_WIDTH: return "WIDTH";
    case STMT_CLEAR: return "CLEAR";
    case STMT_OPTION_BASE: return "OPTION BASE";
    case STMT_ERASE: return "ERASE";
    case STMT_TYPE_DEF: case STMT_DIM_AS_TYPE: case STMT_FIELD_ASSIGN: return "TYPE";
    case STMT_RUN: return "RUN";
    case STMT_VIEW_PRINT: return "VIEW PRINT";
    default: {
        static char w[32];      /* (the parser's number for it: ast.h's stmt_type_t) */
        snprintf(w, sizeof w, "statement %d", t);
        return w;
    }
    }
}

static void call_void(const char *name) {
    call_end(h_ncarg, 0, name, NULL);
}

/* a PRINT's (or PRINT #'s) items, its USING format if any and the first
 * item after that */
typedef struct { print_item_t *items; int n; expr_t *using_expr; int using_at; } prints_t;

/* a TAB() or SPC() item, if e is one */
static int bc_tab_spc(expr_t *e) {
    bv_t a;
    int cb;
    if (e->type != EXPR_CALL || e->call.nargs != 1 || !is_builtin_call(e->call.name) ||
        (strcmp(e->call.name, "TAB") != 0 && strcmp(e->call.name, "SPC") != 0))
        return 0;
    a = dynv(expr(e->call.args[0]));
    cb = h_ncarg;
    carg(saddr(e->call.name, 3), 0);
    carg_bv(a);
    call_end(cb, 4, "bcrt_print_tab", NULL);
    return 1;
}

/* PRINT USING, as exec_print_using_items does it: the format, then the
 * items, each put in its field as it is evaluated */
static void bc_print_using(const prints_t *s) {
    bv_t f = dynv(expr(s->using_expr));
    int cb = h_ncarg;
    carg_bv(f);
    call_end(cb, 3, "bcrt_using_begin", NULL);
    for (int i = s->using_at; i < s->n; i++) {
        bv_t v;
        if (bc_tab_spc(s->items[i].expr)) continue;
        v = dynv(expr(s->items[i].expr));
        cb = h_ncarg;
        carg_bv(v);
        call_end(cb, 3, "bcrt_using_put", NULL);
    }
    cb = h_ncarg;
    carg(iconst(s->n - s->using_at), 0);
    call_end(cb, 1, "bcrt_using_end", NULL);
    if (s->n > s->using_at && !s->items[s->n - 1].sep) call_void("bcrt_print_nl");
}

static void bc_print_items(const prints_t *s) {
    int nl = 1, n = s->using_expr ? s->using_at : s->n;
    for (int i = 0; i < n; i++) {
        print_item_t *it = &s->items[i];
        if (it->expr) {
            expr_t *e = it->expr;
            int cb;
            if (bc_tab_spc(e)) {
                /* (written) */
            } else if (static_str(e)) {
                int own, p = str_operand(e, 1, &own);
                cb = h_ncarg;
                carg(p, 0);
                call_end(cb, 1, "bcrt_print_str", NULL);
                str_release(p, own);
            } else {
                bv_t v = expr(e);
                if (st_int(v.st)) {
                    int x = v.k ? iconst((int)v.kv) : v.lo;
                    cb = h_ncarg;
                    carg(x, 0);
                    call_end(cb, 1, "bcrt_print_int", NULL);
                } else {
                    v = dynv(v);
                    cb = h_ncarg;
                    carg_bv(v);
                    call_end(cb, 3, "bcrt_print_val", NULL);
                }
            }
        }
        if (it->sep == ';') nl = 0;
        else if (it->sep == ',') { call_void("bcrt_print_comma"); nl = 0; }
        else nl = 1;
    }
    if (s->using_expr) {
        /* (a format and nothing for it, after items, is nothing) */
        if (s->n > s->using_at || s->using_at == 0) bc_print_using(s);
    } else if (nl) call_void("bcrt_print_nl");
}

static void bc_print(stmt_t *s) {
    prints_t p = { s->print.items, s->print.nitems, s->print.using_expr, s->print.using_at };
    bc_print_items(&p);
}

static void store_target(int line, const char *name, int type, expr_t *target, bv_t x);

/* --- files --------------------------------------------------------------- */

static int handle_of(expr_t *e) { return coerce(expr(e), VAL_LONG).lo; }

/* OPEN, as exec_open: the name (a string), the handle, the open, then a
 * RANDOM file's record length (128 unless LEN says) */
static void bc_open(stmt_t *s) {
    int h, n, cb;
    bv_t f;
    if (s->open_stmt.mode_expr) {
        f = dynv(expr(s->open_stmt.mode_expr));
        cb = h_ncarg;
        carg_bv(f);
        call_end(cb, 3, "bcrt_open_mode", NULL);
    }
    f = dynv(expr(s->open_stmt.filename));
    cb = h_ncarg;
    carg_bv(f);
    call_end(cb, 3, "bcrt_open_name", NULL);
    h = handle_of(s->open_stmt.handle_num);
    n = s->open_stmt.reclen ? handle_of(s->open_stmt.reclen) : iconst(128);
    cb = h_ncarg;
    carg(h, 0); carg(iconst(s->open_stmt.mode_expr ? -1 : s->open_stmt.mode), 0); carg(n, 0);
    call_end(cb, 3, "bcrt_open", NULL);
}

static void pfile_end(int write) {
    int cb = h_ncarg;
    carg(iconst(write), 0);
    call_end(cb, 1, "bcrt_pfile_end", NULL);
}

/* PRINT #h, items: the items as PRINT's, to the file (exec_print_file) */
static void bc_print_file(stmt_t *s) {
    prints_t p = { s->print_file.items, s->print_file.nitems,
                   s->print_file.using_expr, s->print_file.using_at };
    int h = handle_of(s->print_file.handle_num), cb = h_ncarg;
    carg(h, 0);
    call_end(cb, 1, "bcrt_pfile_begin", NULL);
    bc_print_items(&p);
    pfile_end(0);
}

static void bc_write_file(stmt_t *s) {
    int h = handle_of(s->print_file.handle_num), cb = h_ncarg;
    carg(h, 0);
    call_end(cb, 1, "bcrt_pfile_begin", NULL);
    for (int i = 0; i < s->print_file.nitems; i++) {
        if (i > 0) call_void("bcrt_write_comma");
        if (s->print_file.items[i].expr) {
            bv_t v = dynv(expr(s->print_file.items[i].expr));
            cb = h_ncarg;
            carg_bv(v);
            call_end(cb, 3, "bcrt_write_val", NULL);
        }
    }
    pfile_end(1);
}

/* the type an INPUT or READ target (an element, or a field) reads, as
 * the interpreter's target_type: its array's, its TYPE's for the field */
static int target_type(const char *name, const expr_t *t) {
    if (t && t->type == EXPR_FIELD_ACCESS) {
        int r = owner_type(t->field.var_name, t->field.elem);
        int f = r >= 0 ? field_find(r, t->field.field_name) : -1;
        return f >= 0 ? field_type(r, f) : VAL_STRING;
    }
    return arr_type(name);
}

/* INPUT #h, v...: each field read for its variable's type, stored as an
 * assignment stores it */
static void bc_input_file(stmt_t *s) {
    int h = handle_of(s->input_file.handle_num);
    for (int i = 0; i < s->input_file.nvars; i++) {
        expr_t *t = s->input_file.targets[i];
        const char *name = s->input_file.varnames[i];
        int cb = h_ncarg;
        carg(h, 0);
        carg(iconst(t ? target_type(name, t) : var_get(name, 0, s->line)->type), 0);
        store_target(s->line, name, 0, t, bv_call("bcrt_input_field", cb, 2));
    }
}

/* GET #h[, pos], v and PUT #h[, pos], v (exec_get, exec_put): the file,
 * the position, then the value -- GET's of the type the parser gave v,
 * stored as it is (compiled where that is v's type) */
/* (SWAP's, GET #'s and PUT #'s) */
typedef struct { var_t *v; int ea, ty, flen; } lval_t;   /* (flen: a STRING * n's n) */
static int lval_of(expr_t *e, int line, lval_t *lv);
static bv_t lval_load(const lval_t *lv);
static void field_store(int ea, int ty, int flen, bv_t x);

static void bc_get_put(stmt_t *s) {
    expr_t *t = s->get_put_stmt.target;
    const char *name = s->get_put_stmt.varname;
    int h, cb, rec = -1, rt;
    lval_t lv;
    h = handle_of(s->get_put_stmt.handle_num);
    cb = h_ncarg;
    carg(h, 0); carg(iconst(1), 0);
    call_end(cb, 2, "bcrt_file_check", NULL);
    if (s->get_put_stmt.position) {
        int pos = handle_of(s->get_put_stmt.position);
        cb = h_ncarg;
        carg(h, 0); carg(pos, 0);
        call_end(cb, 2, "bcrt_file_seek", NULL);
    }
    if (!t && !name[0]) {
        cb = h_ncarg;
        carg(h, 0); carg(iconst(s->type == STMT_PUT), 0);
        call_end(cb, 2, "bcrt_getput_buffer", NULL);
        return;
    }
    /* then what is read or written: a variable as it is typed, an element,
     * a field, or a record field by field (exec_get, exec_put) */
    if (!t) {
        var_t *v = var_get(name, 0, s->line);
        if (v->type == VAL_RECORD) rec = record_of(s->line, name, NULL, &rt);
        else { lv.v = v; lv.ea = -1; lv.ty = v->type; lv.flen = v->fixlen; }
    } else if (rec_type(t) >= 0) {
        rec = record_at(t, s->line);
    } else if (!lval_of(t, s->line, &lv)) {
        bc_not_yet(s->line, "this GET # or PUT #");
        return;
    }
    if (rec >= 0) {
        cb = h_ncarg;
        carg(h, 0); carg(rec, 0);
        call_end(cb, 2, s->type == STMT_GET ? "bcrt_get_record" : "bcrt_put_record", NULL);
        return;
    }
    if (s->type == STMT_GET) {
        int cur = lv.ty != VAL_STRING ? iconst(0) :
                  lv.ea >= 0 ? ld(lv.ea, 4) : hi_emit(HI_LOAD, TY_INT, VA(lv.v), -1, 0, NULL);
        bv_t x;
        cb = h_ncarg;
        carg(h, 0);
        carg(iconst(lv.ty), 0);
        carg(cur, 0);
        carg(iconst(lv.flen), 0);
        x = typed(bv_call("bcrt_get_val", cb, 4), lv.ty);
        if (lv.ea >= 0) field_store(lv.ea, lv.ty, lv.flen, x);
        else var_store(lv.v, x);
    } else {
        bv_t x;
        if (lv.ea < 0) x = var_load(lv.v);
        else if (lv.ty == VAL_STRING) {
            cb = h_ncarg;
            carg(ld(lv.ea, 4), 0);
            x = mk(call_end(cb, 1, "bcrt_ref", NULL), -1, -1, VAL_STRING);
        } else
            x = mk(ld(lv.ea, 4), st_flt(lv.ty) ? ld(lv.ea, 8) : -1, -1, lv.ty);
        x = dynv(x);
        cb = h_ncarg;
        carg(h, 0);
        carg_bv(x);
        carg(iconst(lv.flen), 0);
        call_end(cb, 5, "bcrt_put_val", NULL);
    }
}

/* SEEK #h, pos (exec_seek): the file open, then the position */
static void bc_seek(stmt_t *s) {
    int h = handle_of(s->seek_stmt.seek_handle), pos, cb = h_ncarg;
    carg(h, 0); carg(iconst(0), 0);
    call_end(cb, 2, "bcrt_file_check", NULL);
    pos = handle_of(s->seek_stmt.seek_position);
    cb = h_ncarg;
    carg(h, 0); carg(pos, 0);
    call_end(cb, 2, "bcrt_file_seek", NULL);
}

/* FIELD's width AS v$: the width, then v$'s string from here the buffer's
 * (exec_field) */
static void bc_field(stmt_t *s) {
    int width = handle_of(s->lrset.value), old, nw, cb;
    lval_t lv;
    if (!s->lrset.target) {
        lv.v = var_get(s->lrset.varname, 0, s->line);
        lv.ea = -1;
        lv.ty = lv.v->type;
    } else if (!lval_of(s->lrset.target, s->line, &lv)) {
        bc_not_yet(s->line, "this FIELD");
        return;
    }
    if (lv.ty != VAL_STRING) {
        cb = h_ncarg;
        carg(iconst(ERR_TYPE_MISMATCH), 0);
        call_end(cb, 1, "bcrt_err", NULL);
        return;
    }
    old = lval_load(&lv).lo;
    cb = h_ncarg;
    carg(width, 0); carg(old, 0);
    nw = call_end(cb, 2, "bcrt_field", NULL);
    if (lv.ea >= 0) st(lv.ea, 4, nw);
    else hi_emit(HI_STORE, TY_INT, VA(lv.v), nw, 0, NULL);
    cb = h_ncarg;
    carg(old, 0);
    call_end(cb, 1, "bcrt_unref", NULL);
}

/* LSET v$ = e and RSET: v$ a string -- a variable, an element, a field --
 * else Type mismatch; an empty one stays (e not evaluated); else e padded
 * or cut to its length.  LSET r = q, records: q's bytes */
static void bc_lrset(stmt_t *s) {
    expr_t *t = s->lrset.target, var = { 0 };
    int body, done, cb, old, nw;
    lval_t lv;
    bv_t x;
    if (!t) {
        var.type = EXPR_VARIABLE;
        var.line = s->line;
        snprintf(var.var.name, sizeof var.var.name, "%s", s->lrset.varname);
        t = &var;
    }
    if (rec_type(t) >= 0 && s->type == STMT_LSET) {
        int src = record_value(s->lrset.value, s->line), dst;
        if (src < 0) return;
        dst = record_at(t, s->line);
        cb = h_ncarg;
        carg(dst, 0); carg(src, 0);
        call_end(cb, 2, "bcrt_record_lset", NULL);
        return;
    }
    if (!lval_of(t, s->line, &lv)) { bc_not_yet(s->line, "this LSET or RSET"); return; }
    if (lv.ty != VAL_STRING) {
        cb = h_ncarg;
        carg(iconst(ERR_TYPE_MISMATCH), 0);
        call_end(cb, 1, "bcrt_err", NULL);
        return;
    }
    body = new_blk();
    done = new_blk();
    cb = h_ncarg;
    carg(lval_load(&lv).lo, 0);
    hi_emit(HI_BRC, TY_VOID, call_end(cb, 1, "bcrt_strlen", NULL), body, done, NULL);
    bc_live = 0;
    begin_blk(body);
    x = dynv(expr(s->lrset.value));
    if (s->lrset.target && !pure_expr(s->lrset.value)) lval_of(t, s->line, &lv);     /* (it may have moved) */
    old = lval_load(&lv).lo;
    cb = h_ncarg;
    carg(old, 0);
    carg_bv(x);
    carg(iconst(s->type == STMT_LSET), 0);
    nw = call_end(cb, 5, "bcrt_lrset", NULL);
    if (lv.ea >= 0) st(lv.ea, 4, nw);
    else hi_emit(HI_STORE, TY_INT, VA(lv.v), nw, 0, NULL);
    cb = h_ncarg;
    carg(old, 0);
    call_end(cb, 1, "bcrt_unref", NULL);
    goto_blk(done);
    begin_blk(done);
}

static void bc_line_input_file(stmt_t *s) {
    expr_t *t = s->input_file.nvars > 0 ? s->input_file.targets[0] : NULL;
    var_t *v = s->input_file.nvars > 0 && !t ? var_get(s->input_file.varnames[0], 0, s->line) : NULL;
    int h, p, cb;
    if (v && v->type != VAL_STRING) { bc_not_yet(s->line, "a LINE INPUT # into this"); return; }
    h = handle_of(s->input_file.handle_num);
    cb = h_ncarg;
    carg(h, 0);
    p = call_end(cb, 1, "bcrt_line_input_file", NULL);
    if (t) store_target(s->line, s->input_file.varnames[0], 0, t, mk(p, -1, -1, VAL_STRING));
    else if (v) var_store(v, mk(p, -1, -1, VAL_STRING));
    else { cb = h_ncarg; carg(p, 0); call_end(cb, 1, "bcrt_unref", NULL); }
}

/* the open FORs of the block being lowered, innermost last */
static for_t *bc_fors;
static int bc_nfors, bc_capfors;

/* Each FOR's limit and step have two words of their own, 0 from the
 * start: a NEXT whose FOR has not run (a GOTO into its body) finds both
 * 0, as QBasic's does, but the step 1 of an INTEGER loop that writes
 * none, compiled into the NEXT (eval.c for_next_unset, NBS P055) */
typedef struct { stmt_t *s; int w[4]; } forslots_t;
static forslots_t *bc_forslots;
static int bc_nforslots, bc_capforslots;

static void forslots_add(stmt_t *s) {
    forslots_t *f;
    if (bc_nforslots == bc_capforslots) {
        bc_capforslots = bc_capforslots ? bc_capforslots * 2 : 16;
        bc_forslots = realloc(bc_forslots, (size_t)bc_capforslots * sizeof(forslots_t));
        if (!bc_forslots) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    f = &bc_forslots[bc_nforslots++];
    f->s = s;
    for (int i = 0; i < 4; i++) {
        if (bc_trap && !bc_proc) {      /* (the same words for main and bcm_body) */
            char sym[32];
            snprintf(sym, sizeof sym, "bcf_%d_%d", bc_nforslots - 1, i);
            f->w[i] = hi_emit(HI_GADDR, TY_INT, -1, -1, 0,
                              (char *)global_add("(for)", sym, VAL_INTEGER));
        } else
            f->w[i] = alloca_of(TY_INT, 4);
    }
}

static void forslots_zero(void) {
    for (int i = 0; i < bc_nforslots; i++)
        for (int j = 0; j < 4; j++)
            hi_emit(HI_STORE, TY_INT, bc_forslots[i].w[j], iconst(0), 0, NULL);
}

static int *forslots_of(stmt_t *s) {
    for (int i = 0; i < bc_nforslots; i++)
        if (bc_forslots[i].s == s) return bc_forslots[i].w;
    fprintf(stderr, "s32-bc: internal: a FOR not prescanned\n");
    exit(1);
}

/* --- bcm_body's ops, numbered as lower.c numbers the main program's ---
 *
 * Each op lower.c would emit has a block where it begins, so bcrt_target
 * reaches it (the handler, RESUME, RESUME NEXT: the op after); the op and
 * its line (ERL) are stored as it begins.  A jump lower.c makes an op of
 * (past an ELSE, a loop's way back, the end of a CASE) is a block too. */
static int *bc_op_blk;
static int bc_nops, bc_capops;
static int bc_basic_line;       /* the line number before here (lower.c's basic_line) */
static int bc_dispatch;         /* bcm_body's block to bcrt_target's op */
typedef struct { char name[64]; int op; } oplabel_t;
static oplabel_t *bc_oplabels;
static int bc_noplabels, bc_capoplabels;
typedef struct { int inst; char label[64]; } opfix_t;   /* ON ERROR GOTO's label, its op later */
static opfix_t *bc_opfix;
static int bc_nopfix, bc_capopfix;

static void op_add(int b) {
    if (bc_nops == bc_capops) {
        bc_capops = bc_capops ? bc_capops * 2 : 64;
        bc_op_blk = realloc(bc_op_blk, (size_t)bc_capops * sizeof(int));
        if (!bc_op_blk) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    bc_op_blk[bc_nops++] = b;
}

/* an op begins: a block of its own (in bcm_body) */
static int op_block(void) {
    int b = new_blk();
    goto_blk(b);
    begin_blk(b);
    if (bc_body || bc_pbody) {
        op_add(b);
        st(bc_body ? hi_emit(HI_GADDR, TY_INT, -1, -1, 0, "bcrt_op") : bc_area_param, 0, iconst(bc_nops - 1));
        st(hi_emit(HI_GADDR, TY_INT, -1, -1, 0, "bcrt_line"), 0, iconst(bc_basic_line));
        if (bc_events) call_end(h_ncarg, 0, "bcrt_event_poll", NULL);     /* (a trap's chance, between statements) */
    }
    return b;
}

/* at and next, blocks, as two ops that run in no order of the text's: the
 * statement going is the first from here on, so that RESUME goes to at and
 * RESUME NEXT to next */
static void op_pair(int at, int next) {
    if (!bc_body && !bc_pbody) return;
    op_add(at);
    op_add(next);
    st(bc_body ? hi_emit(HI_GADDR, TY_INT, -1, -1, 0, "bcrt_op") : bc_area_param, 0, iconst(bc_nops - 2));
}

static void op_here(void) { if (bc_body || bc_pbody) op_block(); }

/* an op that is a jump, to blk */
static void op_jump(int blk) {
    if (bc_body || bc_pbody) {
        int b = new_blk();
        goto_blk(b);
        begin_blk(b);
        op_add(b);
    }
    goto_blk(blk);
}

static void oplabel_add(const char *name) {
    if (bc_noplabels == bc_capoplabels) {
        bc_capoplabels = bc_capoplabels ? bc_capoplabels * 2 : 32;
        bc_oplabels = realloc(bc_oplabels, (size_t)bc_capoplabels * sizeof(oplabel_t));
        if (!bc_oplabels) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    strncpy(bc_oplabels[bc_noplabels].name, name, 63);
    bc_oplabels[bc_noplabels].name[63] = '\0';
    bc_oplabels[bc_noplabels++].op = bc_nops;
}

/* a main-program label's op, a constant: in bcm_body patched when its
 * ops are all known (ON ERROR GOTO's, RESUME's); in a procedure's body,
 * lowered after bcm_body, known (-1: no such label) */
static int label_op(const char *label) {
    int k = iconst(-1);
    if (!bc_body) {
        for (int j = 0; j < bc_noplabels; j++)
            if (strcmp(bc_oplabels[j].name, label) == 0) h_val[k] = bc_oplabels[j].op;
        return k;
    }
    if (bc_nopfix == bc_capopfix) {
        bc_capopfix = bc_capopfix ? bc_capopfix * 2 : 8;
        bc_opfix = realloc(bc_opfix, (size_t)bc_capopfix * sizeof(opfix_t));
        if (!bc_opfix) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    bc_opfix[bc_nopfix].inst = k;
    strncpy(bc_opfix[bc_nopfix].label, label, 63);
    bc_opfix[bc_nopfix++].label[63] = '\0';
    return k;
}

/* a FOR's limit or step, kept as the interpreter keeps them (a double,
 * val_to_double: a string a Type mismatch) -- here in its own type,
 * which is the same number -- in its words; a literal step kept a
 * constant (lit) */
static slot_t slot_of(bv_t x, const int *w, int lit) {
    slot_t s;
    if (!st_num(x.st)) x = coerce(x, VAL_DOUBLE);
    s.st = x.st; s.k = lit && x.k; s.kv = x.kv; s.a = w[0]; s.ahi = -1;
    if (s.k) return s;
    if (x.k && st_int(x.st)) x.lo = iconst((int)x.kv);
    hi_emit(HI_STORE, TY_INT, s.a, x.lo, 0, NULL);
    if (st_flt(x.st)) {
        s.ahi = w[1];
        hi_emit(HI_STORE, TY_INT, s.ahi, x.hi, 0, NULL);
    }
    return s;
}

static bv_t slot_load(const slot_t *s) {
    if (s->k) return st_int(s->st) ? kint((long long)s->kv, s->st) : kdbl(s->kv, s->st);
    return mk(hi_emit(HI_LOAD, TY_INT, s->a, -1, 0, NULL),
              s->ahi < 0 ? -1 : hi_emit(HI_LOAD, TY_INT, s->ahi, -1, 0, NULL), -1, s->st);
}

/* whether the loop runs with its variable x (for_in_range) */
static int for_runs(for_t *f, bv_t x) {
    bv_t lim = slot_load(&f->lim), stp;
    int up, le, ge;
    if (f->stp.k) return compare01(f->stp.kv >= 0 ? CMP_LE : CMP_GE, x, lim);
    stp = slot_load(&f->stp);
    up = compare01(CMP_GE, stp, kint(0, VAL_INTEGER));
    le = compare01(CMP_LE, x, lim);
    ge = compare01(CMP_GE, x, lim);
    return bin(HI_OR, bin(HI_AND, up, le), bin(HI_AND, bin(HI_XOR, up, iconst(1)), ge));
}

/* FOR v = start TO limit [STEP step], as the interpreter's for_start:
 * the three evaluated once, in that order; limit and step kept in the
 * FOR's own slots; the variable set as an assignment sets it; the loop
 * skipped when it starts out of range */
/* --- what a loop's body can do ---------------------------------------
 *
 * A body of these statements alone -- none of the program's code runs
 * from it, nothing jumps into it (no label), no array is made over -- 
 * leaves every array where it is, and its counter to itself unless a
 * statement here names it. */
typedef struct {
    int ok;
    const char *var;            /* the counter */
    int var_set;
    char names[BC_MIRRORS][64];
    int n[BC_MIRRORS];
    int nnames;
} region_t;

static void region_expr(expr_t *e, void *ctx) {
    region_t *r = ctx;
    if (e->type == EXPR_VARIABLE) {
        if (is_function(e->var.name) || strncmp(e->var.name, "FN", 2) == 0) r->ok = 0;
    } else if (e->type == EXPR_CALL) {
        const char *name = e->call.name;
        if (is_function(name) || strncmp(name, "FN", 2) == 0) r->ok = 0;
        else if (!is_builtin_call(name) && strcmp(name, "LBOUND") != 0 && strcmp(name, "UBOUND") != 0 &&
                 e->call.nargs >= 1 && e->call.nargs <= 3) {
            for (int i = 0; i < r->nnames; i++)
                if (strcmp(r->names[i], name) == 0) return;
            if (r->nnames < BC_MIRRORS) {
                strncpy(r->names[r->nnames], name, 63);
                r->names[r->nnames][63] = '\0';
                r->n[r->nnames++] = e->call.nargs;
            }
        }
    }
}

static void region_top(expr_t *e, void *ctx) { expr_walk(e, region_expr, ctx); }

static void region_set(region_t *r, const char *name) {
    if (r->var && strcmp(r->var, name) == 0) r->var_set = 1;
}

static void region_stmt(stmt_t *s, region_t *r);

static void region_list(stmt_t *s, region_t *r) {
    for (; s && r->ok; s = s->next) region_stmt(s, r);
}

static void region_stmt(stmt_t *s, region_t *r) {
    stmt_exprs(s, region_top, r);
    switch (s->type) {
    case STMT_ASSIGN: region_set(r, s->assign.name); break;
    case STMT_ARRAY_ASSIGN: {
        expr_t e;
        memset(&e, 0, sizeof e);
        e.type = EXPR_CALL;
        strncpy(e.call.name, s->array_assign.name, 63);
        e.call.nargs = s->array_assign.nindices;
        region_expr(&e, r);
        break;
    }
    case STMT_FOR: region_set(r, s->for_stmt.var_name); break;
    case STMT_NEXT: case STMT_REM: case STMT_NOOP: case STMT_EXIT: case STMT_GOTO:
    case STMT_PRINT: case STMT_FIELD_ASSIGN: case STMT_LOCATE: case STMT_COLOR: case STMT_CLS:
    case STMT_POKE: case STMT_PSET: case STMT_LINE_G: case STMT_RANDOMIZE:
        break;
    case STMT_IF:
        region_list(s->if_stmt.then_body, r);
        region_list(s->if_stmt.else_body, r);
        break;
    case STMT_WHILE: region_list(s->while_stmt.body, r); break;
    case STMT_DO_LOOP: region_list(s->do_loop.body, r); break;
    case STMT_SELECT:
        for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) region_list(c->body, r);
        break;
    default:
        r->ok = 0;              /* (anything else: not known to leave things alone) */
    }
}

static void region_init(region_t *r, const char *var) {
    r->ok = 1;
    r->var = var;
    r->var_set = 0;
    r->nnames = 0;
}

/* FOR s's body: the statements after it, to its NEXT (the checker has it
 * in FOR's own block) */
static void region_for(stmt_t *s, region_t *r) {
    int depth = 1;
    stmt_t *q;
    region_init(r, s->for_stmt.var_name);
    for (q = s->next; q && r->ok; q = q->next) {
        if (q->type == STMT_FOR) depth++;
        if (q->type == STMT_NEXT) {
            depth -= q->next_stmt.nvars ? q->next_stmt.nvars : 1;
            if (depth <= 0) return;
        }
        region_stmt(q, r);
    }
    r->ok = 0;                  /* (no NEXT here) */
}

/* the arrays r's body names that can be mirrored: their values, now */
static void mirrors_make(region_t *r, int line) {
    for (int i = 0; i < r->nnames; i++) {
        const char *name = r->names[i];
        int n = r->n[i], cell, have = 0;
        mirror_t *m;
        for (int k = 0; k < bc_nmirrors; k++)
            if (strcmp(bc_mirrors[k].name, name) == 0) have = 1;
        if (have || bc_nmirrors == BC_MIRRORS || !array_settled(name, n)) continue;
        cell = array_cell(line, name, n);
        m = &bc_mirrors[bc_nmirrors++];
        strncpy(m->name, name, 63);
        m->name[63] = '\0';
        m->n = n;
        m->data = ld(cell, 4);
        for (int k = 0; k < n; k++) {
            m->lb[k] = ld(cell, 8 + 4 * k);
            m->dim[k] = ld(cell, 20 + 4 * k);
        }
    }
}

/* a WHILE or DO loop s: its mirrors made; the count to go back to after it */
static int loop_mirrors(stmt_t *s) {
    int base = bc_nmirrors;
    if (!bc_trap) {
        region_t r;
        region_init(&r, NULL);
        region_stmt(s, &r);
        if (r.ok) mirrors_make(&r, s->line);
    }
    return base;
}

/* x as a FOR's variable of type ty holds it, a constant still one */
static bv_t for_number(bv_t x, int ty) {
    if (x.k && st_num(x.st) && st_int(ty)) {
        double r = val_rint(x.kv);
        if (ty == VAL_INTEGER ? r >= -32768 && r <= 32767 : r >= -2147483648.0 && r <= 2147483647.0)
            return kint((long long)r, ty);
    }
    return store_coerce(x, ty);
}

static int has_label(const stmt_t *s) {
    for (; s; s = s->next)
        switch (s->type) {
        case STMT_LABEL: return 1;
        case STMT_IF: if (has_label(s->if_stmt.then_body) || has_label(s->if_stmt.else_body)) return 1; break;
        case STMT_WHILE: if (has_label(s->while_stmt.body)) return 1; break;
        case STMT_DO_LOOP: if (has_label(s->do_loop.body)) return 1; break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next)
                if (has_label(c->body)) return 1;
            break;
        default: break;
        }
    return 0;
}

/* FOR s's NEXT may run with the FOR not run: a label after it to go to, or
 * a handler to come back from the FOR's own error */
static int for_entered(stmt_t *s) {
    return bc_trap || has_label(s->next);
}

static void bc_for(stmt_t *s) {
    for_t *f;
    region_t r;
    bv_t start, lim, stp;
    int runs;
    op_here();
    var_t *v = var_get(s->for_stmt.var_name, s->for_stmt.var_type, s->line);
    if (s->for_stmt.body) { bc_not_yet(s->line, "a FOR with a body"); return; }
    if (bc_nfors == bc_capfors) {
        bc_capfors = bc_capfors ? bc_capfors * 2 : 16;
        bc_fors = realloc(bc_fors, (size_t)bc_capfors * sizeof(for_t));
        if (!bc_fors) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    start = expr(s->for_stmt.start);
    lim = expr(s->for_stmt.end);
    stp = s->for_stmt.step ? expr(s->for_stmt.step) : kint(1, VAL_INTEGER);
    /* (all three made the variable's type, then the variable set and the
     * limit and step kept: one that overflows leaves them as they were --
     * QBasic's NEXT, resumed past it, has the limit 0) */
    start = for_number(start, v->type);
    lim = for_number(lim, v->type);
    stp = for_number(stp, v->type);
    var_store(v, start);
    f = &bc_fors[bc_nfors++];
    f->v = v;
    /* (a constant limit or step needs no slot where its FOR is the only way
     * in -- a jump into the body, or a FOR that failed under a handler, finds
     * the slots as they were: QBasic's NEXT has the limit 0 then) */
    region_init(&r, s->for_stmt.var_name);
    r.ok = 0;
    if (!bc_trap) region_for(s, &r);
    f->lim = slot_of(lim, forslots_of(s), r.ok && lim.k);
    f->stp = slot_of(stp, forslots_of(s) + 2,
                     stp.k && (r.ok || (!s->for_stmt.step && (v->type == VAL_INTEGER || !for_entered(s)))));
    f->mbase = bc_nmirrors;
    f->no_overflow = 0;
    {
        if (r.ok) {
            mirrors_make(&r, s->line);
            if (!r.var_set && st_int(v->type) && f->stp.k && f->lim.k && st_int(f->stp.st)) {
                /* (the counter only NEXT moves, the limit and step known:
                 * limit + step in range, every NEXT is) */
                double top = f->lim.kv + f->stp.kv;
                double hi = v->type == VAL_INTEGER ? 32767.0 : 2147483647.0;
                double lo = v->type == VAL_INTEGER ? -32768.0 : -2147483648.0;
                f->no_overflow = top <= hi && top >= lo;
            }
        }
    }
    runs = for_runs(f, var_load(f->v));
    f->body = new_blk();
    f->exit = new_blk();
    hi_emit(HI_BRC, TY_VOID, runs, f->body, f->exit, NULL);
    bc_live = 0;
    begin_blk(f->body);
}

/* NEXT [v, ...]: each closes the innermost open FOR (the checker made
 * sure it is the one named), steps its variable where it lives
 * (for_next: an integer's sum stored if it is one in range, else
 * stored as an assignment stores it; a float's as for_step has it), and
 * loops while it is in range */
static void bc_next(stmt_t *s) {
    int k = s->next_stmt.nvars ? s->next_stmt.nvars : 1;
    for (int i = 0; i < k; i++) {
        for_t *f;
        bv_t cur, stp, nv;
        int runs = -1;
        if (bc_nfors == 0) { bc_error(s->line, "NEXT without FOR"); return; }
        op_here();
        f = &bc_fors[--bc_nfors];
        cur = var_load(f->v);
        stp = slot_load(&f->stp);
        if (st_int(f->v->type)) {
            if (f->no_overflow) {
                nv = mk(bin(HI_ADD, cur.lo, stp.k ? iconst((int)stp.kv) : stp.lo), -1, -1, f->v->type);
            } else if (st_int(stp.st)) {
                /* (the sum in 32 bits, then the variable's range: of two
                 * INTEGERs, the range alone) */
                if (!(f->v->type == VAL_INTEGER && stp.st == VAL_INTEGER)) stp.st = VAL_LONG;
                nv = int_arith(OP_ADD, cur, stp);
            } else
                nv = flt_arith(OP_ADD, cur, stp);
            var_store(f->v, nv);
        } else if (f->v->type == VAL_DOUBLE) {
            bv_t lim = slot_load(&f->lim);
            int xlo, xhi, slo, shi, llo, lhi, cb;
            dwords(cur, &xlo, &xhi);
            dwords(stp, &slo, &shi);
            dwords(lim, &llo, &lhi);
            cb = h_ncarg;
            carg(xlo, 0); carg(xhi, 0); carg(slo, 0); carg(shi, 0); carg(llo, 0); carg(lhi, 0);
            nv = mk(0, 0, -1, VAL_DOUBLE);
            nv.lo = call_end(cb, 6, "bcrt_for_step", &nv.hi);
            runs = call_end(h_ncarg, 0, "bcrt_for_runs", NULL);
            hi_emit(HI_STORE, TY_INT, VA(f->v), nv.lo, 0, NULL);
            hi_emit(HI_STORE, TY_INT, VH(f->v), nv.hi, 0, NULL);
        } else {
            int w;                          /* (the sum looked at, not its SINGLE: for_step) */
            nv = flt_arith(OP_ADD, cur, stp);
            runs = for_runs(f, nv);
            w = call_d1("__fp64_cvt_DtoF", nv.lo, nv.hi, NULL);
            h_ty[w] = TY_FLOAT;
            hi_emit(HI_STORE, TY_FLOAT, VA(f->v), w, 0, NULL);
        }
        if (runs < 0) runs = for_runs(f, var_load(f->v));
        hi_emit(HI_BRC, TY_VOID, runs, f->body, f->exit, NULL);
        bc_live = 0;
        begin_blk(f->exit);
        bc_nmirrors = f->mbase;
    }
}

/* DIM's with constant bounds are made before the program runs, in the
 * order of the text, with the OPTION BASE of their place in it -- as
 * QuickBASIC compiles them and the interpreter's scan makes them
 * (scan_static_dim) */
static stmt_t **bc_statics;
static int bc_nstatics, bc_capstatics;

static int is_static_dim(stmt_t *s) {
    for (int i = 0; i < bc_nstatics; i++)
        if (bc_statics[i] == s) return 1;
    return 0;
}

/* the arrays the program ERASEs or REDIMs, and whether it has a CLEAR
 * (found once): every other array DIMmed with constant bounds is there
 * from before the run to the end, where it first was */
static char (*bc_moved)[64];
static int bc_nmoved, bc_capmoved, bc_clears, bc_moved_found;

static void moved_add(const char *name) {
    if (bc_nmoved == bc_capmoved) {
        bc_capmoved = bc_capmoved ? bc_capmoved * 2 : 16;
        bc_moved = realloc(bc_moved, (size_t)bc_capmoved * sizeof *bc_moved);
        if (!bc_moved) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    strncpy(bc_moved[bc_nmoved], name, 63);
    bc_moved[bc_nmoved++][63] = '\0';
}

static void moved_find(stmt_t *s) {
    for (; s; s = s->next) {
        switch (s->type) {
        case STMT_ERASE:
            for (int i = 0; i < s->erase_stmt.nnames; i++) moved_add(s->erase_stmt.names[i]);
            break;
        case STMT_DIM: if (s->dim_stmt.is_redim) moved_add(s->dim_stmt.name); break;
        case STMT_CLEAR: case STMT_RUN: bc_clears = 1; break;
        case STMT_IF: moved_find(s->if_stmt.then_body); moved_find(s->if_stmt.else_body); break;
        case STMT_FOR: moved_find(s->for_stmt.body); break;
        case STMT_WHILE: moved_find(s->while_stmt.body); break;
        case STMT_DO_LOOP: moved_find(s->do_loop.body); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) moved_find(c->body);
            break;
        case STMT_SUB_DEF: case STMT_FUNC_DEF: moved_find(s->proc_def.body); break;
        default: break;
        }
    }
}

/* statement s, or the list from s, holds a jump (nothing can go past what
 * follows it unseen until then) */
static int list_jumps(stmt_t *s);

static int stmt_jumps(stmt_t *s) {
    switch (s->type) {
    case STMT_GOTO: case STMT_GOSUB: case STMT_ON_GOTO: case STMT_ON_GOSUB: return 1;
    case STMT_IF: return list_jumps(s->if_stmt.then_body) || list_jumps(s->if_stmt.else_body);
    case STMT_WHILE: return list_jumps(s->while_stmt.body);
    case STMT_DO_LOOP: return list_jumps(s->do_loop.body);
    case STMT_SELECT:
        for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next)
            if (list_jumps(c->body)) return 1;
        return 0;
    default: return 0;
    }
}

static int list_jumps(stmt_t *s) {
    for (; s; s = s->next)
        if (stmt_jumps(s)) return 1;
    return 0;
}

/* name is the main program's array, n subscripts, there when this loop
 * starts and never moved: DIMmed with constant bounds (made before the
 * run), or -- for a loop of the main program -- by a DIM in its top level
 * with no jump before it, which has run by the time anything after it
 * does (a use before its DIM the checker refuses) */
static int array_settled(const char *name, int n) {
    if (!bc_moved_found) {
        moved_find(bc_program);
        bc_moved_found = 1;
    }
    if (bc_clears || arr_mode(name) != ARRAY_MODULE) return 0;
    for (int i = 0; i < bc_nmoved; i++)
        if (strcmp(bc_moved[i], name) == 0) return 0;
    for (int i = 0; i < bc_nstatics; i++)
        if (strcmp(bc_statics[i]->dim_stmt.name, name) == 0)
            return bc_statics[i]->dim_stmt.ndims == n;
    if (bc_proc) return 0;
    for (stmt_t *d = bc_program; d; d = d->next) {
        if (d->type == STMT_DIM && strcmp(d->dim_stmt.name, name) == 0)
            return d->dim_stmt.ndims == n;
        if (stmt_jumps(d)) return 0;
    }
    return 0;
}

/* the array s DIMs: its elements records, or STRING * n's, if they are */
static void dim_elems(stmt_t *s) {
    int cb;
    if (s->dim_stmt.rec_type[0]) {      /* its elements records (eval_array_records) */
        int t = type_find(s->dim_stmt.rec_type);
        if (t < 0) return;              /* (refused: deftypes) */
        cb = h_ncarg;
        carg(saddr(s->dim_stmt.name, (int)strlen(s->dim_stmt.name)), 0);
        carg(iconst(arr_mode(s->dim_stmt.name)), 0);
        carg(iconst(t), 0);
        call_end(cb, 3, "bcrt_dim_records", NULL);
    } else if (s->dim_stmt.fixlen) {    /* its elements STRING * n's */
        cb = h_ncarg;
        carg(saddr(s->dim_stmt.name, (int)strlen(s->dim_stmt.name)), 0);
        carg(iconst(arr_mode(s->dim_stmt.name)), 0);
        carg(iconst(s->dim_stmt.fixlen), 0);
        call_end(cb, 3, "bcrt_dim_fixed", NULL);
    }
}

/* DIM / REDIM, as exec_dim: each dimension's lower bound (lo TO, else the
 * OPTION BASE: base's, made before the run, or the one in force) then
 * its upper, made integers, its range checked before the next is
 * evaluated; then the array */
static void bc_dim(stmt_t *s, int is_static, int base) {
    int lo[8], up[8], n = s->dim_stmt.ndims, cb;
    for (int i = 0; i < (n > 3 ? n : 3); i++) {
        if (i >= n) { lo[i] = up[i] = iconst(0); continue; }
        if (s->dim_stmt.lower[i]) lo[i] = handle_of(s->dim_stmt.lower[i]);
        else lo[i] = base >= 0 ? iconst(base) : call_end(h_ncarg, 0, "bcrt_option_base_now", NULL);
        up[i] = handle_of(s->dim_stmt.dims[i]);
        cb = h_ncarg;
        carg(lo[i], 0); carg(up[i], 0);
        call_end(cb, 2, "bcrt_dim_range", NULL);
    }
    if (n > 3) {                /* (its bounds in a block: lower ones, then upper) */
        int blk = alloca_of(TY_INT, 8 * n);
        for (int i = 0; i < n; i++) { st(blk, 4 * i, lo[i]); st(blk, 4 * (n + i), up[i]); }
        cb = h_ncarg;
        carg(saddr(s->dim_stmt.name, (int)strlen(s->dim_stmt.name)), 0);
        carg(iconst(arr_type(s->dim_stmt.name)), 0);
        carg(iconst(n), 0);
        carg(iconst(is_static && base < 0), 0);
        carg(iconst(s->dim_stmt.is_redim), 0);
        carg(iconst(s->dim_stmt.preserve), 0);
        carg(blk, 0);
        carg(iconst(arr_mode(s->dim_stmt.name)), 0);
        call_end(cb, 8, "bcrt_dim_n", NULL);
    } else {
        cb = h_ncarg;
        carg(saddr(s->dim_stmt.name, (int)strlen(s->dim_stmt.name)), 0);
        carg(iconst(arr_type(s->dim_stmt.name)), 0);
        carg(iconst(n), 0);
        carg(iconst(is_static && base < 0), 0);
        carg(iconst(s->dim_stmt.is_redim), 0);
        carg(iconst(s->dim_stmt.preserve), 0);
        for (int i = 0; i < 3; i++) carg(lo[i], 0);
        for (int i = 0; i < 3; i++) carg(up[i], 0);
        carg(iconst(arr_mode(s->dim_stmt.name)), 0);
        call_end(cb, 13, "bcrt_dim", NULL);
    }
    if (s->dim_stmt.const_bounds && !bc_proc) {
        cb = h_ncarg;
        carg(saddr(s->dim_stmt.name, (int)strlen(s->dim_stmt.name)), 0);
        call_end(cb, 1, "bcrt_array_static", NULL);
    }
    if (base < 0) dim_elems(s);
}

static int bc_base;             /* the OPTION BASE of the text, as it is read */

static int static_names_has(const char *name) {
    for (int i = 0; i < bc_nstatics; i++)
        if (strcmp(bc_statics[i]->dim_stmt.name, name) == 0) return 1;
    return 0;
}

static void bc_declare(stmt_t *s) {
    if (s->type == STMT_DIM_AS_TYPE) {    /* a new record, its fields 0 or empty, if it has none */
        var_t *v = var_find(s->dim_as_type.name);
        int t = type_find(s->dim_as_type.type_name), cb, rec, old;
        if (!v || t < 0) return;        /* (prescan refused it) */
        {                       /* (a declaration: the record made once, exec_dim_as_type) */
            int make = new_blk(), done = new_blk();
            old = hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL);
            hi_emit(HI_BRC, TY_VOID, old, done, make, NULL);
            bc_live = 0;
            begin_blk(make);
            cb = h_ncarg;
            carg(iconst(t), 0);
            rec = call_end(cb, 1, "bcrt_record_new", NULL);
            hi_emit(HI_STORE, TY_INT, VA(v), rec, 0, NULL);
            goto_blk(done);
            begin_blk(done);
        }
    } else {                    /* (prescan typed the variable) a STRING * n made n CHR$(0)s,
                                 * if it is not n characters yet */
        var_t *v = var_find(s->dim_scalar.name);
        if (v && s->dim_scalar.fixlen && v->type == VAL_STRING) {
            int cb = h_ncarg;
            carg(hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL), 0);
            carg(iconst(s->dim_scalar.fixlen), 0);
            hi_emit(HI_STORE, TY_INT, VA(v), call_end(cb, 2, "bcrt_fixinit", NULL), 0, NULL);
        }
    }
}

static void declare_vars(stmt_t *s, int in_proc, int depth) {
    for (; s; s = s->next) {
        bc_at = s->line;
        if (!in_proc && s->type == STMT_DIM && (s->dim_stmt.rec_type[0] || s->dim_stmt.fixlen)) {
            for (int i = 0; i < bc_nstatics; i++)
                if (bc_statics[i] == s) dim_elems(s);
        } else if ((!in_proc || depth) && (s->type == STMT_DIM_AS_TYPE ||
                                           (s->type == STMT_DIM_SCALAR && s->dim_scalar.fixlen)))
            bc_declare(s);
        switch (s->type) {
        case STMT_FOR: declare_vars(s->for_stmt.body, in_proc, 1); break;
        case STMT_IF:
            declare_vars(s->if_stmt.then_body, in_proc, 1);
            declare_vars(s->if_stmt.else_body, in_proc, 1);
            break;
        case STMT_WHILE: declare_vars(s->while_stmt.body, in_proc, 1); break;
        case STMT_DO_LOOP: declare_vars(s->do_loop.body, in_proc, 1); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) declare_vars(c->body, in_proc, 1);
            break;
        default: break;
        }
    }
    bc_at = 0;
}

static void hoist_dims(stmt_t *s) {
    for (; s; s = s->next) {
        if (s->type == STMT_OPTION_BASE) bc_base = s->option_base.base;
        if (s->type == STMT_DIM && !s->dim_stmt.is_redim && s->dim_stmt.const_bounds && s->dim_stmt.ndims <= 3 &&
            !static_names_has(s->dim_stmt.name)) {
            int ok = 1;
            for (int i = 0; i < s->dim_stmt.ndims && ok; i++) {     /* (as scan_static_dim) */
                expr_t *d = s->dim_stmt.dims[i], *l = s->dim_stmt.lower[i];
                int upper, lower = bc_base;
                if (l && (l->type != EXPR_LITERAL || l->literal.type == VAL_STRING ||
                          val_to_integer(&l->literal, &lower) != ERR_NONE))
                    ok = 0;
                else if (!d || d->type != EXPR_LITERAL || d->literal.type == VAL_STRING ||
                         val_to_integer(&d->literal, &upper) != ERR_NONE || upper - lower + 1 <= 0)
                    ok = 0;
            }
            if (ok) {
                if (bc_nstatics == bc_capstatics) {
                    bc_capstatics = bc_capstatics ? bc_capstatics * 2 : 16;
                    bc_statics = realloc(bc_statics, (size_t)bc_capstatics * sizeof(stmt_t *));
                    if (!bc_statics) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
                }
                bc_statics[bc_nstatics++] = s;
                bc_at = s->line;
                bc_dim(s, 1, bc_base);
                bc_at = 0;
            }
        }
        switch (s->type) {
        case STMT_FOR: hoist_dims(s->for_stmt.body); break;
        case STMT_IF: hoist_dims(s->if_stmt.then_body); hoist_dims(s->if_stmt.else_body); break;
        case STMT_WHILE: hoist_dims(s->while_stmt.body); break;
        case STMT_DO_LOOP: hoist_dims(s->do_loop.body); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) hoist_dims(c->body);
            break;
        default: break;
        }
    }
}

/* a value taken back from the runtime (INPUT, READ), stored in a
 * variable or an array element, the target as an assignment's */
static void store_target(int line, const char *name, int type, expr_t *target, bv_t x) {
    if (target && target->type == EXPR_CALL) {
        bv_t a[8];
        sub_args(line, target->call.nargs, target->call.args, a);
        array_store(line, target->call.name, target->call.nargs, a, x);
        return;
    }
    if (target && target->type == EXPR_FIELD_ACCESS) {
        int ty, flen, ea = field_addr(line, target->field.var_name, target->field.field_name,
                                      target->field.elem, &ty, &flen);
        field_store(ea, ty, flen, x);
        return;
    }
    if (target) { bc_not_yet(line, "this INPUT or READ target"); return; }
    var_store(var_get(name, type, line), x);
}

/* --- DATA: the program's items, in the order the interpreter's scan
 * pools them (every block of the main program's text), registered as
 * it starts; a label's offset is the items before it, for RESTORE ---- */

typedef struct { char name[64]; int off; } dlabel_t;
static dlabel_t *bc_dlabels;
static int bc_ndlabels, bc_capdlabels, bc_ndata;

static bv_t literal(const value_t *v) {
    bv_t r = mk(0, 0, 0, ST_DYN);
    if (v->type == VAL_STRING) {
        int cb = h_ncarg;
        carg(saddr(v->sval->data, v->sval->len), 0);
        carg(iconst(v->sval->len), 0);
        r.lo = call_end(cb, 2, "bcrt_str_lit", NULL);
        r.hi = iconst(0);
        r.t = iconst(VAL_STRING);
    } else {
        double d = 0;
        val_to_double(v, &d);
        r.lo = dconst(d, &r.hi);
        r.t = iconst(v->type);
    }
    return r;
}

static void pool_data(stmt_t *s) {
    for (; s; s = s->next) {
        if (s->type == STMT_LABEL) {
            if (bc_ndlabels == bc_capdlabels) {
                bc_capdlabels = bc_capdlabels ? bc_capdlabels * 2 : 64;
                bc_dlabels = realloc(bc_dlabels, (size_t)bc_capdlabels * sizeof(dlabel_t));
                if (!bc_dlabels) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
            }
            strncpy(bc_dlabels[bc_ndlabels].name, s->label.name, 63);
            bc_dlabels[bc_ndlabels].name[63] = '\0';
            bc_dlabels[bc_ndlabels++].off = bc_ndata;
        }
        if (s->type == STMT_DATA)
            for (int j = 0; j < s->data_stmt.nvalues; j++) {
                int cb;
                bv_t x = literal(&s->data_stmt.values[j]);
                cb = h_ncarg;
                carg_bv(x);
                carg(iconst(s->data_stmt.quoted[j]), 0);
                call_end(cb, 4, "bcrt_data", NULL);
                bc_ndata++;
            }
        switch (s->type) {
        case STMT_FOR: pool_data(s->for_stmt.body); break;
        case STMT_IF: pool_data(s->if_stmt.then_body); pool_data(s->if_stmt.else_body); break;
        case STMT_WHILE: pool_data(s->while_stmt.body); break;
        case STMT_DO_LOOP: pool_data(s->do_loop.body); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) pool_data(c->body);
            break;
        default: break;
        }
    }
}

static int data_offset(const char *label) {
    for (int i = 0; i < bc_ndlabels; i++)
        if (strcmp(bc_dlabels[i].name, label) == 0) return bc_dlabels[i].off;
    return 0;               /* (the checker refused an undefined label) */
}

static void bc_input(stmt_t *s) {
    char types[65];
    int n = s->input.nvars, cb;
    if (n > 64) { bc_not_yet(s->line, "an INPUT of more than 64"); return; }
    for (int i = 0; i < n; i++) {
        int t = target_type(s->input.varnames[i], s->input.targets[i]);
        if (!s->input.targets[i])       /* a variable: a string's, or a number (exec_input) */
            t = var_get(s->input.varnames[i], s->input.vartypes[i], s->line)->type == VAL_STRING
                ? VAL_STRING : var_get(s->input.varnames[i], s->input.vartypes[i], s->line)->type;
        types[i] = (char)('A' + t);
    }
    types[n] = '\0';
    cb = h_ncarg;
    carg(s->input.prompt ? saddr(s->input.prompt, (int)strlen(s->input.prompt)) : iconst(0), 0);
    carg(iconst(s->input.no_question), 0);
    carg(iconst(s->input.same_line), 0);
    carg(iconst(n), 0);
    carg(saddr(types, n), 0);
    call_end(cb, 5, "bcrt_input", NULL);
    for (int i = 0; i < n; i++) {
        bv_t x;
        cb = h_ncarg;
        carg(iconst(i), 0);
        x = bv_call("bcrt_input_take", cb, 1);
        store_target(s->line, s->input.varnames[i], s->input.vartypes[i], s->input.targets[i], x);
    }
}

static void bc_read(stmt_t *s) {
    for (int i = 0; i < s->read_stmt.nvars; i++) {
        bv_t x;
        int cb = h_ncarg;
        carg(iconst(s->read_stmt.targets[i] ? target_type(s->read_stmt.varnames[i], s->read_stmt.targets[i])
                                            : name_type(s->read_stmt.varnames[i])), 0);
        x = bv_call("bcrt_read", cb, 1);
        store_target(s->line, s->read_stmt.varnames[i], s->read_stmt.vartypes[i],
                     s->read_stmt.targets[i], x);
    }
}

/* --- calling a SUB or FUNCTION ------------------------------------------ */

/* parameter i's type: its AS, or its name's under DEFtype (param_type) */
static int param_type(const stmt_t *def, int i) {
    const char *name = def->proc_def.params[i];
    size_t n = strlen(name);
    int t = def->proc_def.param_types[i];
    int suffixed = n && strchr("%&!#$", name[n - 1]);
    if (i < 16 && def->proc_def.param_recs && def->proc_def.param_recs[i][0])
        return VAL_RECORD;              /* (x AS a TYPE: a record, by reference) */
    if (!suffixed && t == VAL_SINGLE) return name_type(name);
    return t;
}

/* a slot of the caller's frame, of type ty, for an argument passed by
 * value, an element passed by reference, or a FUNCTION's result */
static var_t *temp_var(int ty) {
    var_t *v = malloc(sizeof(var_t));
    if (!v) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    var_init(v, "(temp)", ty, NULL);
    return v;
}

static int is_plain_var(const expr_t *e) {
    return e->type == EXPR_VARIABLE && !bare_builtin(e->var.name) && !is_errvar(e->var.name) &&
           strncmp(e->var.name, "FN", 2) != 0 && !calls_function0(e->var.name);
}

static int is_array_ref(const expr_t *e) {
    return e->type == EXPR_CALL && !is_function(e->call.name) && !is_builtin_call(e->call.name) &&
           strncmp(e->call.name, "FN", 2) != 0;
}

/* name(args), as call_proc: each argument in order, a variable (not in
 * parentheses) by reference -- of the parameter's very type, else
 * Parameter type mismatch as it is reached -- an array element by
 * reference too, copied in and, after the call, back (where the array
 * still has it); anything else evaluated, then all of those made their
 * parameters' types.  A FUNCTION's value comes back in a slot of the
 * caller's; *res gets it (a string's reference passing). */
static void ref_into(var_t *v, int p) {     /* v a new temp: string p's value, a reference more */
    int cb = h_ncarg;
    carg(p, 0);
    hi_emit(HI_STORE, TY_INT, VA(v), call_end(cb, 1, "bcrt_ref", NULL), 0, NULL);
}

/* v a new temp: the value, of type ty, of the element or field at ea */
static void elem_into(var_t *v, int ea, int ty) {
    if (ty == VAL_STRING)
        ref_into(v, ld(ea, 4));
    else if (ty == VAL_SINGLE) {                /* (its double is a float exactly) */
        int lo = ld(ea, 4), hi = ld(ea, 8), w = call_d1("__fp64_cvt_DtoF", lo, hi, NULL);
        h_ty[w] = TY_FLOAT;
        hi_emit(HI_STORE, TY_FLOAT, VA(v), w, 0, NULL);
    } else {
        hi_emit(HI_STORE, TY_INT, VA(v), ld(ea, 4), 0, NULL);
        if (ty == VAL_DOUBLE) hi_emit(HI_STORE, TY_INT, VH(v), ld(ea, 8), 0, NULL);
    }
}

static void proc_call(int line, proc_t *p, int nargs, expr_t **args, bv_t *res) {
    stmt_t *def = p->def;
    int ptr[16], kind[16], ix[16][8], nix[16], back[16], rec[16], flen[16], cb, fn = def->type == STMT_FUNC_DEF;
    var_t *tmp[16], *rv = NULL;
    bv_t val[16];
    if (nargs != def->proc_def.nparams || nargs > 16) {
        bc_not_yet(line, "this call");
        if (res) *res = zero();
        return;
    }
    for (int i = 0; i < nargs; i++) {
        expr_t *e = args[i];
        int pt = param_type(def, i);
        tmp[i] = NULL;
        kind[i] = 0;
        if (i < 16 && (def->proc_def.param_arrays >> i & 1)) {     /* name(): an array, its key */
            int c2;
            if (e->type != EXPR_CALL || e->call.nargs != 0 || e->paren || arr_type(e->call.name) != pt) {
                c2 = h_ncarg;
                carg(iconst(ERR_PARAM_MISMATCH), 0);
                call_end(c2, 1, "bcrt_err", NULL);
                ptr[i] = iconst(0);
            } else {
                c2 = h_ncarg;
                carg(saddr(e->call.name, (int)strlen(e->call.name)), 0);
                carg(iconst(arr_mode(e->call.name)), 0);
                ptr[i] = call_end(c2, 2, "bcrt_array_ref", NULL);
            }
            kind[i] = 3;
            continue;
        }
        if (!e->paren && is_plain_var(e)) {     /* (a CONST: in parentheses, from the parser) */
            var_t *v = var_get(e->var.name, e->var.var_type, line);
            if (v->type != pt) {
                int c2 = h_ncarg;
                carg(iconst(ERR_PARAM_MISMATCH), 0);
                call_end(c2, 1, "bcrt_err", NULL);
            }
            ptr[i] = VA(v);
            kind[i] = 1;
            if (v->fixlen && v->type == VAL_STRING) {       /* STRING * n: copied in, and back */
                tmp[i] = temp_var(VAL_STRING);
                ref_into(tmp[i], hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL));
                ptr[i] = VA(tmp[i]);
                kind[i] = 6;
            }
        } else if (!e->paren && e->type == EXPR_FIELD_ACCESS) {
            int ty;
            back[i] = field_at(line, e->field.var_name, e->field.field_name, e->field.elem, &ty, &flen[i], &rec[i]);
            if (ty != pt) {
                int c2 = h_ncarg;
                carg(iconst(ERR_PARAM_MISMATCH), 0);
                call_end(c2, 1, "bcrt_err", NULL);
                ty = pt;        /* (not run) */
            }
            if (ty == VAL_RECORD || (!expr_field_root(e) && ty != VAL_STRING && ty != VAL_SINGLE)) {   /* the field itself */
                ptr[i] = hi_emit(HI_ADDI, TY_INT, back[i], -1, 4, NULL);
                kind[i] = 4;
            } else {            /* copied in, and back: an element's; a SINGLE, a double in the record */
                int c2 = h_ncarg;
                carg(rec[i], 0);
                rec[i] = call_end(c2, 1, "bcrt_record_ref", NULL);
                tmp[i] = temp_var(ty);
                elem_into(tmp[i], back[i], ty);
                ptr[i] = VA(tmp[i]);
                kind[i] = 5;
            }
        } else if (!e->paren && is_array_ref(e) && e->call.nargs > 0) {
            bv_t a[8];
            int ea, ty = arr_type(e->call.name);
            sub_args(line, e->call.nargs, e->call.args, a);
            ea = array_elem_ix(line, e->call.name, e->call.nargs, a, ix[i]);
            nix[i] = e->call.nargs;
            if (ty != pt) {
                int c2 = h_ncarg;
                carg(iconst(ERR_PARAM_MISMATCH), 0);
                call_end(c2, 1, "bcrt_err", NULL);
            }
            tmp[i] = temp_var(ty);
            elem_into(tmp[i], ea, ty);
            ptr[i] = VA(tmp[i]);
            /* (a record: the element's own, which the callee changes in
             * place -- nothing to put back) */
            kind[i] = ty == VAL_RECORD ? 4 : 2;
        } else {
            if (!e->paren && e->type == EXPR_CALL && is_array_ref(e)) {
                bc_not_yet(line, "a whole array as an argument");
                val[i] = zero();
            } else
                val[i] = expr(e);
        }
    }
    for (int i = 0; i < nargs; i++) {       /* by value: the parameter's type */
        if (kind[i]) continue;
        tmp[i] = temp_var(param_type(def, i));
        var_zero(tmp[i]);
        var_store(tmp[i], val[i]);
        ptr[i] = VA(tmp[i]);
    }
    if (fn) {
        rv = temp_var(name_type(def->proc_def.name));   /* (the callee writes it) */
    }
    cb = h_ncarg;
    if (fn) carg(VA(rv), 0);
    for (int i = 0; i < nargs; i++) carg(ptr[i], 0);
    call_end(cb, nargs + fn, p->sym, NULL);
    if (fn) {                   /* (its reference the caller's now) */
        if (rv->type == VAL_STRING) *res = mk(hi_emit(HI_LOAD, TY_INT, VA(rv), -1, 0, NULL), -1, -1, VAL_STRING);
        else *res = var_load(rv);
    }
    for (int i = nargs - 1; i >= 0; i--) {  /* what was copied in back, the last first */
        bv_t x;
        int c2;
        if (kind[i] != 2 && kind[i] != 5 && kind[i] != 6) continue;
        if (kind[i] == 6) {     /* a STRING * n variable: cut or padded */
            var_t *v = var_get(args[i]->var.name, args[i]->var.var_type, line);
            int old = hi_emit(HI_LOAD, TY_INT, VA(v), -1, 0, NULL);
            c2 = h_ncarg;
            carg(hi_emit(HI_LOAD, TY_INT, VA(tmp[i]), -1, 0, NULL), 0);
            carg(iconst(v->fixlen), 0);
            hi_emit(HI_STORE, TY_INT, VA(v), call_end(c2, 2, "bcrt_fix", NULL), 0, NULL);
            c2 = h_ncarg;
            carg(old, 0);
            call_end(c2, 1, "bcrt_unref", NULL);
            continue;
        }
        x = tmp[i]->type == VAL_STRING
            ? mk(hi_emit(HI_LOAD, TY_INT, VA(tmp[i]), -1, 0, NULL), -1, -1, VAL_STRING)
            : var_load(tmp[i]);
        x = dynv(x);
        if (kind[i] == 5) {     /* a field */
            c2 = h_ncarg;
            carg(back[i], 0);
            carg_bv(x);
            carg(iconst(flen[i]), 0);
            call_end(c2, 5, "bcrt_field_back", NULL);
            c2 = h_ncarg;
            carg(rec[i], 0);
            call_end(c2, 1, "bcrt_record_unref", NULL);
            continue;
        }
        if (nix[i] > 3) {           /* (its subscripts in a block) */
            int blk = alloca_of(TY_INT, 4 * nix[i]);
            for (int j = 0; j < nix[i]; j++) st(blk, 4 * j, ix[i][j]);
            c2 = h_ncarg;
            carg(saddr(args[i]->call.name, (int)strlen(args[i]->call.name)), 0);
            carg(iconst(nix[i]), 0);
            carg(blk, 0);
            carg_bv(x);
            carg(iconst(arr_mode(args[i]->call.name)), 0);
            call_end(c2, 7, "bcrt_elem_back_n", NULL);
            continue;
        }
        c2 = h_ncarg;
        carg(saddr(args[i]->call.name, (int)strlen(args[i]->call.name)), 0);
        carg(iconst(nix[i]), 0);
        for (int j = 0; j < 3; j++) carg(j < nix[i] ? ix[i][j] : iconst(0), 0);
        carg_bv(x);
        carg(iconst(arr_mode(args[i]->call.name)), 0);
        call_end(c2, 9, "bcrt_elem_back", NULL);
    }
    for (int i = 0; i < nargs; i++)         /* the values passed: let go */
        if (kind[i] == 0 && tmp[i]->type == VAL_STRING) {
            int c2 = h_ncarg;
            carg(hi_emit(HI_LOAD, TY_INT, VA(tmp[i]), -1, 0, NULL), 0);
            call_end(c2, 1, "bcrt_unref", NULL);
        }
}

static void bc_call(stmt_t *s) {
    proc_t *p = proc_find(s->call_stmt.name);
    bv_t r;
    if (!p) {
        if (ast_setting(s->call_stmt.name)) {
            bv_t v[5];
            int cb, n = s->call_stmt.nargs;
            for (int i = 0; i < n && i < 5; i++) v[i] = dynv(expr(s->call_stmt.args[i]));
            for (int i = 0; i < n && i < 5; i++) {
                cb = h_ncarg;
                carg_bv(v[i]);
                call_end(cb, 3, "bcrt_setting_arg", NULL);
            }
            cb = h_ncarg;
            carg(saddr(s->call_stmt.name, (int)strlen(s->call_stmt.name)), 0);
            call_end(cb, 1, "bcrt_setting", NULL);
            return;
        }
        int save = strcmp(s->call_stmt.name, "BSAVE") == 0, n = s->call_stmt.nargs;
        if (save || strcmp(s->call_stmt.name, "BLOAD") == 0) {  /* as exec_call_stmt */
            bv_t a[3];
            int cb;
            if (n > 3 || n != (save ? 3 : n) || (!save && n > 2) || n < 1) {
                bc_not_yet(s->line, "this BSAVE or BLOAD");
                return;
            }
            for (int i = 0; i < n; i++) a[i] = dynv(expr(s->call_stmt.args[i]));
            if (n == 1) a[1] = dynv(kint(0, VAL_INTEGER));
            cb = h_ncarg;
            carg_bv(a[0]);
            carg_bv(a[1]);
            if (save) {
                carg_bv(a[2]);
                call_end(cb, 9, "bcrt_bsave", NULL);
            } else {
                carg(iconst(n == 2), 0);
                call_end(cb, 7, "bcrt_bload", NULL);
            }
            return;
        }
        if (ast_machine_sub(s->call_stmt.name)) {       /* CALL ABSOLUTE: machine code, which is not run */
            int cb = h_ncarg;
            carg(iconst(ERR_ADVANCED), 0);
            call_end(cb, 1, "bcrt_err", NULL);
            return;
        }
        bc_not_yet(s->line, "a CALL of no SUB of the program");
        return;
    }
    proc_call(s->line, p, s->call_stmt.nargs, s->call_stmt.args, p->def->type == STMT_FUNC_DEF ? &r : NULL);
    if (p->def->type == STMT_FUNC_DEF && r.st == VAL_STRING) {
        int cb = h_ncarg;
        carg(r.lo, 0);
        call_end(cb, 1, "bcrt_unref", NULL);
    }
}

/* MID$(v$, start[, n]) = r$, as exec_mid_assign: v$ a string, else Type
 * mismatch; start made an integer; outside v$, nothing more is evaluated
 * and nothing changes; else n (not negative), then r$ (a string) over
 * v$ from start, v$'s length kept */
static void bc_mid_assign(stmt_t *s) {
    lval_t lv;
    int start, n = iconst(0), cb, old, nw;
    bv_t r;
    /* the string: a variable's, or an element's or a field's (exec_mid_assign) */
    if (!s->mid_assign.target) {
        lv.v = var_get(s->mid_assign.var_name, 0, s->line);
        lv.ea = -1;
        lv.ty = lv.v->type;
    } else if (!lval_of(s->mid_assign.target, s->line, &lv)) {
        bc_not_yet(s->line, "this MID$ =");
        return;
    }
    if (lv.ty != VAL_STRING) {
        cb = h_ncarg;
        carg(iconst(ERR_TYPE_MISMATCH), 0);
        call_end(cb, 1, "bcrt_err", NULL);
        return;
    }
    start = coerce(expr(s->mid_assign.start), VAL_LONG).lo;
    cb = h_ncarg;
    carg(start, 0);
    call_end(cb, 1, "bcrt_mid_int", NULL);
    if (s->mid_assign.length) {
        n = coerce(expr(s->mid_assign.length), VAL_LONG).lo;
        cb = h_ncarg;
        carg(n, 0);
        call_end(cb, 1, "bcrt_mid_int", NULL);
    }
    r = dynv(expr(s->mid_assign.value));
    old = lv.ea >= 0 ? ld(lv.ea, 4) : hi_emit(HI_LOAD, TY_INT, VA(lv.v), -1, 0, NULL);
    cb = h_ncarg;
    carg(old, 0); carg(start, 0); carg(n, 0);
    carg(iconst(s->mid_assign.length != NULL), 0);
    carg_bv(r);
    nw = call_end(cb, 7, "bcrt_mid_set", NULL);
    if (lv.ea >= 0) st(lv.ea, 4, nw);
    else hi_emit(HI_STORE, TY_INT, VA(lv.v), nw, 0, NULL);
    cb = h_ncarg;
    carg(old, 0);
    call_end(cb, 1, "bcrt_unref", NULL);
}

/* --- EXIT, SELECT CASE, SWAP ----------------------------------------- */

/* the WHILEs and DOs being lowered, innermost last: their kind and the
 * block after them */
static struct loop { int kind, exit; } *bc_loops;
static int bc_nloops, bc_caploops;

static void loop_push(int kind, int blk) {
    if (bc_nloops == bc_caploops) {
        bc_caploops = bc_caploops ? bc_caploops * 2 : 16;
        bc_loops = realloc(bc_loops, (size_t)bc_caploops * sizeof *bc_loops);
        if (!bc_loops) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    }
    bc_loops[bc_nloops].kind = kind;
    bc_loops[bc_nloops++].exit = blk;
}

/* EXIT FOR: past the innermost open FOR's NEXT; EXIT WHILE or DO: past
 * the innermost loop of its kind (lower_exit) */
static void bc_exit(stmt_t *s) {
    int k = s->exit_stmt.what;
    if (k == EXIT_FOR && bc_nfors > 0) {
        goto_blk(bc_fors[bc_nfors - 1].exit);
        return;
    }
    if (k == EXIT_WHILE || k == EXIT_DO)
        for (int d = bc_nloops - 1; d >= 0; d--)
            if (bc_loops[d].kind == k) {
                goto_blk(bc_loops[d].exit);
                return;
            }
    if (bc_proc && ((k == EXIT_SUB && bc_proc->def->type == STMT_SUB_DEF) ||
                    (k == EXIT_FUNCTION && bc_proc->def->type == STMT_FUNC_DEF))) {
        goto_blk(bc_proc_exit);
        return;
    }
    bc_not_yet(s->line, "an EXIT outside what it leaves");
}

/* a value kept across blocks (SELECT CASE's test): its words in slots;
 * each read of it a value of its own (a string's reference taken),
 * released once at the end */
typedef struct { int st, a[3]; } held_t;

static held_t hold(bv_t x) {
    held_t h;
    int n = x.st == ST_DYN ? 3 : st_flt(x.st) ? 2 : 1;
    h.st = x.st;
    h.a[0] = h.a[1] = h.a[2] = -1;
    for (int i = 0; i < n; i++) {
        h.a[i] = alloca_of(TY_INT, 4);
        hi_emit(HI_STORE, TY_INT, h.a[i], i == 0 ? x.lo : i == 1 ? x.hi : x.t, 0, NULL);
    }
    return h;
}

static bv_t held(const held_t *h) {
    int w[3] = { -1, -1, -1 }, cb;
    for (int i = 0; i < 3; i++)
        if (h->a[i] >= 0) w[i] = hi_emit(HI_LOAD, TY_INT, h->a[i], -1, 0, NULL);
    if (h->st == VAL_STRING || h->st == ST_DYN) {
        cb = h_ncarg;
        carg(w[0], 0);
        if (h->st == ST_DYN) carg(w[2], 0);
        w[0] = call_end(cb, h->st == ST_DYN ? 2 : 1, h->st == ST_DYN ? "bcrt_vref" : "bcrt_ref", NULL);
    }
    return mk(w[0], w[1], w[2], h->st);
}

static void unhold(const held_t *h) {
    int cb;
    if (h->st != VAL_STRING && h->st != ST_DYN) return;
    cb = h_ncarg;
    carg(hi_emit(HI_LOAD, TY_INT, h->a[0], -1, 0, NULL), 0);
    if (h->st == ST_DYN) carg(hi_emit(HI_LOAD, TY_INT, h->a[2], -1, 0, NULL), 0);
    call_end(cb, h->st == ST_DYN ? 2 : 1, h->st == ST_DYN ? "bcrt_vunref" : "bcrt_unref", NULL);
}

/* a CASE's value as the test is compared with it (eval_case_value) */
static bv_t case_value(const held_t *t, bv_t v) {
    int cb, w;
    if (st_int(t->st)) return v.k && st_num(v.st) ? for_number(v, t->st) : coerce(v, t->st);
    if (t->st != ST_DYN) return v;
    v = dynv(v);
    cb = h_ncarg;
    carg_bv(v);
    w = hi_emit(HI_LOAD, TY_INT, t->a[2], -1, 0, NULL);
    carg(w, 0);
    return bv_call("bcrt_case", cb, 4);
}

/* SELECT CASE, as select_match: the test evaluated once; the clauses in
 * order, each's matches in order until one holds (a range's bounds
 * both evaluated, then both compared); a CASE ELSE ends the search */
/* a CASE's value whose comparison cannot fail: an INTEGER or a string,
 * the test's type known (CASE 40000 of an INTEGER is an Overflow) */
static int case_safe(const expr_t *e) {
    return e->type == EXPR_LITERAL && (e->literal.type == VAL_INTEGER || e->literal.type == VAL_STRING);
}
static int matches_safe(const held_t *t, const case_clause_t *c) {
    if (t->st == ST_DYN) return 0;
    for (int i = 0; i < c->nmatches; i++)
        if (!case_safe(c->matches[i].expr1) ||
            (c->matches[i].match_type == 1 && !case_safe(c->matches[i].expr2))) return 0;
    return 1;
}

static void bc_select(stmt_t *s) {
    held_t t;
    int n = 0, k, else_k = -1, end, none, *hit, *body, at = -1;
    end = new_blk();
    if (bc_body || bc_pbody) {
        at = op_block();
        op_add(end);                    /* (RESUME NEXT from the value's error: past END SELECT) */
    }
    t = hold(expr(s->select_stmt.test_expr));
    none = new_blk();
    case_clause_t *c;
    for (c = s->select_stmt.clauses; c; c = c->next) n++;
    hit = malloc((size_t)(n ? n : 1) * sizeof(int));
    body = malloc((size_t)(n ? n : 1) * sizeof(int));
    if (!hit || !body) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    for (k = 0, c = s->select_stmt.clauses; c; c = c->next, k++) {
        hit[k] = new_blk();
        body[k] = new_blk();
        if (else_k >= 0) continue;      /* (none is looked at after a CASE ELSE) */
        if (c->is_else) { else_k = k; continue; }
        if (!matches_safe(&t, c)) op_pair(at, body[k]);    /* (RESUME NEXT from its test's: its body) */
        for (int i = 0; i < c->nmatches; i++) {
            case_match_t *m = &c->matches[i];
            int yes, next = new_blk();
            if (m->match_type == 1) {
                bv_t lo = expr(m->expr1), hi = expr(m->expr2);
                int a = compare01(CMP_GE, held(&t), case_value(&t, lo));
                yes = bin(HI_AND, a, compare01(CMP_LE, held(&t), case_value(&t, hi)));
            } else {
                bv_t v = case_value(&t, expr(m->expr1));
                yes = compare01(m->match_type == 2 ? (int)m->is_op : CMP_EQ, held(&t), v);
            }
            hi_emit(HI_BRC, TY_VOID, yes, hit[k], next, NULL);
            bc_live = 0;
            begin_blk(next);
        }
    }
    goto_blk(else_k >= 0 ? hit[else_k] : none);
    for (k = 0, c = s->select_stmt.clauses; c; c = c->next, k++) {
        begin_blk(hit[k]);
        unhold(&t);
        goto_blk(body[k]);
        begin_blk(body[k]);
        bc_stmts(c->body);
        op_jump(end);
    }
    begin_blk(none);
    unhold(&t);
    goto_blk(end);
    begin_blk(end);
    free(hit);
    free(body);
}

/* SWAP a, b: two variables or elements of one type, their values
 * exchanged as they are (no conversion, no reference counted) */

static int lval_of(expr_t *e, int line, lval_t *lv) {
    lv->v = NULL;
    lv->ea = -1;
    lv->flen = 0;
    if (e->type == EXPR_VARIABLE && !bare_builtin(e->var.name) && strncmp(e->var.name, "FN", 2) != 0) {
        lv->v = var_get(e->var.name, e->var.var_type, line);
        lv->ty = lv->v->type;
        lv->flen = lv->v->fixlen;
        return 1;
    }
    if (e->type == EXPR_FIELD_ACCESS) {
        lv->ea = field_addr(line, e->field.var_name, e->field.field_name, e->field.elem,
                            &lv->ty, &lv->flen);
        return 1;
    }
    if (e->type == EXPR_CALL && !is_builtin_call(e->call.name) && strncmp(e->call.name, "FN", 2) != 0) {
        bv_t a[8];
        sub_args(line, e->call.nargs, e->call.args, a);
        lv->ea = array_elem(line, e->call.name, e->call.nargs, a);
        lv->ty = arr_type(e->call.name);
        lv->flen = arr_fixlen(e->call.name);
        return 1;
    }
    return 0;
}

/* VARPTR(x), VARSEG(x), SADD(x$): x named, not read (machine.c).  A
 * variable that is asked for stays in memory, as one passed by reference
 * does: its address has gone to a call. */
static bv_t addr_of(expr_t *e) {
    expr_t *a = e->call.args[0];
    int str = strcmp(e->call.name, "VARPTR$") == 0;
    int which = str ? 0 : e->call.name[0] == 'S' ? 2 : e->call.name[3] == 'S' ? 1 : 0;
    int cb, r, ea, f = -1, ty = VAL_SINGLE;
    const char *arr = NULL;
    var_t *v = NULL;
    if (a->type == EXPR_FIELD_ACCESS && which != 2) {
        expr_t *el = expr_field_root(a);
        if (el) {
            bv_t ix[8];
            arr = el->call.name;
            if (rec_type(el) < 0) { bc_not_yet(e->line, "a field of no array of records"); return zero(); }
            sub_args(e->line, el->call.nargs, el->call.args, ix);
            ea = array_elem(e->line, arr, el->call.nargs, ix);
        } else {
            v = var_find(a->field.var_name);
            if (!v || v->type != VAL_RECORD) { bc_not_yet(e->line, "a field of no record DIMmed before it"); return zero(); }
        }
        f = 0;                  /* (where it begins in the record) */
        for (expr_t *x = a; x && x->type == EXPR_FIELD_ACCESS; x = x->field.elem) {
            int t = owner_type(x->field.var_name, x->field.elem), i = t >= 0 ? field_find(t, x->field.field_name) : -1;
            if (i < 0) {
                cb = h_ncarg;
                carg(iconst(ERR_UNDEFINED_FIELD), 0);
                call_end(cb, 1, "bcrt_err", NULL);
                return zero();
            }
            if (x == a) ty = field_type(t, i);
            f += type_bytes(t, i);
        }
    } else if (a->type == EXPR_VARIABLE) {
        v = var_get(a->var.name, a->var.var_type, e->line);
        ty = v->type;
    } else if (a->type == EXPR_CALL && !is_builtin_call(a->call.name) && !is_function(a->call.name)) {
        bv_t ix[8];
        arr = a->call.name;
        ty = arr_type(arr);
        sub_args(e->line, a->call.nargs, a->call.args, ix);
        ea = array_elem(e->line, arr, a->call.nargs, ix);
    } else {
        bc_not_yet(e->line, "this VARPTR, VARSEG or SADD");
        return zero();
    }
    cb = h_ncarg;
    carg(iconst(which), 0);
    if (arr) {
        carg(saddr(arr, (int)strlen(arr)), 0);
        carg(iconst(arr_mode(arr)), 0);
        carg(ea, 0);
        carg(iconst(f), 0);
        r = call_end(cb, 5, "bcrt_addr_elem", NULL);
    } else {
        carg(iconst(v->type), 0);
        carg(VA(v), 0);
        carg(iconst(v->fixlen), 0);
        carg(iconst(f), 0);
        r = call_end(cb, 5, "bcrt_addr_var", NULL);
    }
    if (str) {                  /* VARPTR$: its type code and that offset, a string */
        cb = h_ncarg;
        carg(iconst(ty), 0);
        carg(r, 0);
        return mk(call_end(cb, 2, "bcrt_varptr_str", NULL), -1, -1, VAL_STRING);
    }
    return mk(r, -1, -1, VAL_INTEGER);
}

/* its value's words, a SINGLE's as a double (a variable's float exact) */
static bv_t lval_load(const lval_t *lv) {
    if (lv->ea >= 0)
        return mk(ld(lv->ea, 4), st_flt(lv->ty) ? ld(lv->ea, 8) : -1, -1, lv->ty);
    if (lv->ty == VAL_STRING) return mk(hi_emit(HI_LOAD, TY_INT, VA(lv->v), -1, 0, NULL), -1, -1, VAL_STRING);
    return var_load(lv->v);
}

static void lval_store(const lval_t *lv, bv_t x) {
    if (lv->ty == VAL_STRING) x.lo = fix_str(x.lo, lv->flen);   /* (SWAP: the reference moves) */
    if (lv->ea >= 0) {
        st(lv->ea, 4, x.lo);
        if (st_flt(lv->ty)) st(lv->ea, 8, x.hi);
        return;
    }
    if (lv->ty == VAL_SINGLE) {         /* (a single's value: its float exactly) */
        int w = call_d1("__fp64_cvt_DtoF", x.lo, x.hi, NULL);
        h_ty[w] = TY_FLOAT;
        hi_emit(HI_STORE, TY_FLOAT, VA(lv->v), w, 0, NULL);
        return;
    }
    hi_emit(HI_STORE, TY_INT, VA(lv->v), x.lo, 0, NULL);
    if (lv->ty == VAL_DOUBLE) hi_emit(HI_STORE, TY_INT, VH(lv->v), x.hi, 0, NULL);
}

static void bc_swap(stmt_t *s) {
    lval_t a, b;
    bv_t x, y;
    if (!lval_of(s->swap_stmt.lhs, s->line, &a) || !lval_of(s->swap_stmt.rhs, s->line, &b)) {
        bc_not_yet(s->line, "this SWAP");
        return;
    }
    if (a.ty != b.ty || rec_type(s->swap_stmt.lhs) != rec_type(s->swap_stmt.rhs)) {
        bc_not_yet(s->line, "a SWAP of two types");
        return;
    }
    x = lval_load(&a);
    y = lval_load(&b);
    lval_store(&a, y);
    lval_store(&b, x);
}

static void bc_stmt(stmt_t *s) {
    if (!bc_live && s->type != STMT_LABEL) dead_blk();
    bc_at = s->line;
    switch (s->type) {          /* (lower.c's OP_STMT: every other statement is one op) */
    case STMT_LABEL: case STMT_REM: case STMT_SUB_DEF: case STMT_FUNC_DEF: case STMT_IF:
    case STMT_FOR: case STMT_NEXT: case STMT_WHILE: case STMT_DO_LOOP: case STMT_SELECT:
        break;
    default:
        op_here();
    }
    switch (s->type) {
    case STMT_REM:
    case STMT_NOOP:
    case STMT_DEFTYPE:          /* (deftypes: before anything is lowered) */
        break;
    case STMT_LABEL: {
        int b = label_blk(s->label.name);
        int num = label_line(s->label.name);
        goto_blk(b);
        begin_blk(b);
        if (bc_body) oplabel_add(s->label.name);
        if (num >= 0) bc_basic_line = num;      /* (a line number: ERL's, as lower.c's) */
        break;
    }
    case STMT_PLAY: {
        bv_t x = dynv(expr(s->shell_stmt.command));
        int cb = h_ncarg;
        carg_bv(x);
        call_end(cb, 3, "bcrt_play", NULL);
        break;
    }
    case STMT_SOUND: {
        bv_t f = dynv(expr(s->event.n)), d = dynv(expr(s->event.value));
        int cb = h_ncarg;
        carg_bv(f);
        carg_bv(d);
        call_end(cb, 6, "bcrt_sound", NULL);
        break;
    }
    case STMT_COMMON:           /* (CHAIN reads it; an array of it no DIM has made is none yet) */
        for (int i = 0; i < s->common.n; i++) {
            int cb = h_ncarg;
            if (!s->common.is_array[i]) continue;
            carg(saddr(s->common.names[i], (int)strlen(s->common.names[i])), 0);
            call_end(cb, 1, "array_none_yet", NULL);
        }
        break;
    case STMT_SHELL: {
        bv_t c = dynv(s->shell_stmt.command ? expr(s->shell_stmt.command) : kint(0, VAL_INTEGER));
        int cb = h_ncarg;
        carg(iconst(s->shell_stmt.command != NULL), 0);
        carg_bv(c);
        call_end(cb, 4, "bcrt_shell", NULL);
        break;
    }
    case STMT_CHAIN: {          /* the file checked, COMMON's values carried, then the rest is the interpreter's */
        bv_t f = dynv(expr(s->shell_stmt.command));
        int cb = h_ncarg;
        carg_bv(f);
        call_end(cb, 3, "bcrt_chain_check", NULL);
        for (stmt_t *d = bc_program; d; d = d->next) {
            if (d->type != STMT_COMMON || d->common.named) continue;
            for (int i = 0; i < d->common.n; i++) {
                const char *name = d->common.names[i];
                cb = h_ncarg;
                if (d->common.is_array[i]) {
                    carg(saddr(name, (int)strlen(name)), 0);
                    carg(iconst(arr_type(name)), 0);
                    call_end(cb, 2, "bcrt_carry_array", NULL);
                } else {
                    int ty = name_type(name);
                    char sym[96];
                    if (main_record(name)) ty = VAL_RECORD;
                    mangle(sym, sizeof sym, "bcg_", name);      /* (the main program's: bc_trap has them all global) */
                    carg(iconst(ty), 0);
                    carg(hi_emit(HI_GADDR, TY_INT, -1, -1, 0, (char *)global_add(name, sym, ty)), 0);
                    carg(iconst(main_fixlen(name)), 0);
                    call_end(cb, 3, "bcrt_carry_var", NULL);
                }
            }
        }
        call_end(h_ncarg, 0, "eval_chain_go", NULL);
        break;
    }
    case STMT_EVENT_ON: {       /* the handler: its label's op, the main program's */
        bv_t n = dynv(s->event.n ? expr(s->event.n) : kint(0, VAL_INTEGER));
        int cb, k = s->event.label[0] ? label_op(s->event.label) : iconst(-1);
        cb = h_ncarg;
        carg(iconst(s->event.kind), 0);
        carg_bv(n);
        carg(k, 0);
        call_end(cb, 5, "bcrt_event_on", NULL);
        break;
    }
    case STMT_EVENT_SET: {
        bv_t n = dynv(s->event.n ? expr(s->event.n) : kint(0, VAL_INTEGER));
        int cb = h_ncarg;
        carg(iconst(s->event.kind), 0);
        carg_bv(n);
        carg(iconst(s->event.action), 0);
        call_end(cb, 5, "bcrt_event_set", NULL);
        break;
    }
    case STMT_KEY_SET: {
        bv_t n = dynv(expr(s->event.n)), x = dynv(expr(s->event.value));
        int cb = h_ncarg;
        carg_bv(n);
        carg_bv(x);
        call_end(cb, 6, "bcrt_key_define", NULL);
        break;
    }
    case STMT_KEY_LIST:
        call_end(h_ncarg, 0, "eval_key_list", NULL);
        break;
    case STMT_ON_ERROR: {       /* the handler: its label's op */
        int cb, k = s->on_error.label[0] ? label_op(s->on_error.label) : iconst(-1);
        cb = h_ncarg;
        carg(k, 0);
        call_end(cb, 1, "bcrt_on_error", NULL);
        break;
    }
    case STMT_RESUME:
        if (s->resume_stmt.resume_next == 2) {
            int cb = h_ncarg;
            carg(label_op(s->resume_stmt.label), 0);
            call_end(cb, 1, "bcrt_resume_label", NULL);
            goto_blk(label_blk(s->resume_stmt.label));
        } else {
            int cb = h_ncarg;
            carg(iconst(s->resume_stmt.resume_next), 0);
            call_end(cb, 1, "bcrt_resume", NULL);
            goto_blk(bc_dispatch);
        }
        break;
    case STMT_ERROR_RAISE: {    /* ERROR n: n an integer (val_to_integer) */
        int n = coerce(expr(s->error_raise.errnum), VAL_LONG).lo, cb = h_ncarg;
        carg(n, 0);
        call_end(cb, 1, "bcrt_error_raise", NULL);
        bc_live = 0;
        break;
    }
    case STMT_PRINT:
        bc_print(s);
        break;
    case STMT_ASSIGN: {
        var_t *v = var_get(s->assign.name, s->assign.var_type, s->line);
        if (v->type == VAL_RECORD) {    /* b = a: a's fields copied (record_store) */
            int src = record_value(s->assign.value, s->line), t;
            if (src >= 0) record_copy(record_of(s->line, s->assign.name, NULL, &t), src);
            break;
        }
        var_store(v, expr(s->assign.value));
        break;
    }
    case STMT_GOTO:
        goto_blk(label_blk(s->goto_stmt.label));
        break;
    case STMT_GOSUB:
        gosub_to(label_blk(s->goto_stmt.label));
        break;
    case STMT_DEF_FN:
        break;                  /* (inlined where it is called) */
    case STMT_ON_GOTO:
        on_branch(s, 0);
        break;
    case STMT_ON_GOSUB:
        on_branch(s, 1);
        break;
    case STMT_RETURN:
        if (s->goto_stmt.label[0]) {    /* RETURN label: the GOSUB's return dropped, then the label */
            call_end(h_ncarg, 0, "bcrt_return_label", NULL);
            goto_blk(label_blk(s->goto_stmt.label));
            break;
        }
        if (bc_ret_blk < 0) bc_ret_blk = new_blk();
        store_at();
        goto_blk(bc_ret_blk);
        break;
    case STMT_DRAW: {           /* DRAW s$ (eval_draw) */
        bv_t x = dynv(expr(s->shell_stmt.command));
        int cb = h_ncarg;
        carg_bv(x);
        call_end(cb, 3, "bcrt_draw", NULL);
        break;
    }
    case STMT_RUN:              /* the program again, all of it cleared (bcrt_rerun) */
        if (s->run_stmt.file) { /* another: the interpreter's, as CHAIN's */
            bv_t f = dynv(expr(s->run_stmt.file));
            int cb = h_ncarg;
            carg_bv(f);
            call_end(cb, 3, "bcrt_chain_check", NULL);
            call_end(h_ncarg, 0, "eval_run_file_go", NULL);
            break;
        }
        {
            int k = s->run_stmt.label[0] ? label_op(s->run_stmt.label) : iconst(-1), cb = h_ncarg;
            carg(k, 0);
            call_end(cb, 1, "bcrt_rerun", NULL);
        }
        goto_blk(new_blk());    /* (never taken: bcrt_rerun does not return) */
        break;
    case STMT_END:
        call_void("bcrt_end");
        goto_blk(new_blk());    /* (never taken: bcrt_end does not return) */
        break;
    case STMT_IF: {
        int c, bt, be, bj, past = -1;
        stmt_t *then = s->if_stmt.then_body;
        op_here();
        if (s->if_stmt.then_line && (bc_body || bc_pbody)) {
            past = new_blk();           /* (RESUME NEXT passes over THEN 100's jump, the IF's own) */
            op_add(past);
        }
        c = cond(s->if_stmt.condition);
        bt = new_blk(), be = new_blk(), bj = new_blk();
        hi_emit(HI_BRC, TY_VOID, c, bt, be, NULL);
        bc_live = 0;
        begin_blk(bt);
        if (past >= 0) {
            stmt_t *rest = then->next;
            then->next = NULL;
            bc_stmts(then);
            then->next = rest;
            goto_blk(past);
            begin_blk(past);
            then = rest;
        }
        bc_stmts(then);
        if (s->if_stmt.else_body) op_jump(bj);
        else goto_blk(bj);
        begin_blk(be);
        bc_stmts(s->if_stmt.else_body);
        goto_blk(bj);
        begin_blk(bj);
        break;
    }
    case STMT_WHILE: {
        int bh, bb = new_blk(), bx = new_blk(), c, mb = loop_mirrors(s);
        bh = op_block();
        c = cond(s->while_stmt.condition);
        hi_emit(HI_BRC, TY_VOID, c, bb, bx, NULL);
        bc_live = 0;
        begin_blk(bb);
        loop_push(EXIT_WHILE, bx);
        bc_stmts(s->while_stmt.body);
        bc_nloops--;
        op_jump(bh);
        begin_blk(bx);
        bc_nmirrors = mb;
        break;
    }
    case STMT_FOR:
        bc_for(s);
        break;
    case STMT_DIM:
        bc_dim(s, is_static_dim(s), -1);
        break;
    case STMT_ARRAY_ASSIGN: {   /* the value, then the subscripts (QBasic's order, exec_array_assign) */
        bv_t a[8], x;
        if (arr_rtype(s->array_assign.name) >= 0) {     /* c(i) = a: a's fields copied */
            int src = record_value(s->array_assign.value, s->line), t;
            expr_t el = { 0 };
            if (src < 0) break;
            el.type = EXPR_CALL;
            el.line = s->line;
            snprintf(el.call.name, sizeof el.call.name, "%s", s->array_assign.name);
            el.call.nargs = s->array_assign.nindices > 8 ? 8 : s->array_assign.nindices;
            for (int i = 0; i < el.call.nargs; i++) el.call.args[i] = s->array_assign.indices[i];
            record_copy(record_of(s->line, s->array_assign.name, &el, &t), src);
            break;
        }
        x = expr(s->array_assign.value);
        sub_args(s->line, s->array_assign.nindices, s->array_assign.indices, a);
        array_store(s->line, s->array_assign.name, s->array_assign.nindices, a, x);
        break;
    }
    case STMT_OPTION_BASE: {
        int cb = h_ncarg;
        carg(iconst(s->option_base.base), 0);
        call_end(cb, 1, "bcrt_option_base", NULL);
        break;
    }
    case STMT_RANDOMIZE: {      /* the seed a double (val_to_double), or asked for */
        int lo, hi, cb;
        if (s->randomize.seed) {
            bv_t x = expr(s->randomize.seed);
            if (!st_num(x.st)) x = coerce(x, VAL_DOUBLE);
            dwords(x, &lo, &hi);
        } else
            lo = dconst(0, &hi);
        cb = h_ncarg;
        carg(iconst(s->randomize.seed != NULL), 0);
        carg(lo, 1); carg(hi, 2);
        call_end(cb, 3, "bcrt_randomize", NULL);
        break;
    }
    case STMT_INPUT:
        bc_input(s);
        break;
    case STMT_READ:
        bc_read(s);
        break;
    case STMT_DATA:
        break;                  /* (pooled as the program starts) */
    case STMT_RESTORE: {
        int cb = h_ncarg;
        carg(iconst(s->restore_stmt.label[0] ? data_offset(s->restore_stmt.label) : 0), 0);
        call_end(cb, 1, "bcrt_restore", NULL);
        break;
    }
    case STMT_ERASE:
        for (int i = 0; i < s->erase_stmt.nnames; i++) {
            int cb = h_ncarg;
            carg(saddr(s->erase_stmt.names[i], (int)strlen(s->erase_stmt.names[i])), 0);
            carg(iconst(arr_mode(s->erase_stmt.names[i])), 0);
            call_end(cb, 2, "bcrt_erase", NULL);
        }
        break;
    case STMT_NEXT:
        bc_next(s);
        break;
    case STMT_DO_LOOP: {
        /* DO [WHILE|UNTIL c] ... LOOP [WHILE|UNTIL c] */
        int bh, bb = new_blk(), bx = new_blk(), c, mb = loop_mirrors(s);
        if (s->do_loop.pre_cond) bh = op_block();
        else {
            bh = new_blk();
            goto_blk(bh);
            begin_blk(bh);
        }
        if (s->do_loop.pre_cond) {
            c = cond(s->do_loop.pre_cond);
            if (s->do_loop.pre_until) hi_emit(HI_BRC, TY_VOID, c, bx, bb, NULL);
            else hi_emit(HI_BRC, TY_VOID, c, bb, bx, NULL);
            bc_live = 0;
        }
        goto_blk(bb);
        begin_blk(bb);
        loop_push(EXIT_DO, bx);
        bc_stmts(s->do_loop.body);
        bc_nloops--;
        bc_at = s->do_loop.loop_line;
        if (s->do_loop.post_cond) {
            op_block();
            c = cond(s->do_loop.post_cond);
            if (s->do_loop.post_until) hi_emit(HI_BRC, TY_VOID, c, bx, bh, NULL);
            else hi_emit(HI_BRC, TY_VOID, c, bh, bx, NULL);
            bc_live = 0;
        } else
            op_jump(bh);
        begin_blk(bx);
        bc_nmirrors = mb;
        break;
    }
    case STMT_EXIT:
        bc_exit(s);
        break;
    case STMT_CALL:
        bc_call(s);
        break;
    case STMT_CLS:
        if (s->cls_stmt.mode) {
            int m = handle_of(s->cls_stmt.mode), cb = h_ncarg;
            carg(m, 0);
            call_end(cb, 1, "bcrt_cls_mode", NULL);
        } else
            call_void("bcrt_cls");
        break;
    case STMT_OPEN:
        bc_open(s);
        break;
    case STMT_LPRINT: {         /* PRINT's lowering, to the printer */
        prints_t p = { s->print.items, s->print.nitems, s->print.using_expr, s->print.using_at };
        call_void("bcrt_lprint_begin");
        bc_print_items(&p);
        pfile_end(0);
        break;
    }
    case STMT_CHDIR: case STMT_MKDIR: case STMT_RMDIR: {
        bv_t p = dynv(expr(s->shell_stmt.command));
        int cb = h_ncarg;
        carg(iconst(s->type), 0);
        carg_bv(p);
        call_end(cb, 4, "bcrt_dir", NULL);
        break;
    }
    case STMT_POKE: {           /* both evaluated, then made integers */
        bv_t a = expr(s->poke_stmt.addr), v = expr(s->poke_stmt.value);
        int ai = coerce(a, VAL_LONG).lo, vi = coerce(v, VAL_LONG).lo, cb = h_ncarg;
        carg(ai, 0); carg(vi, 0);
        call_end(cb, 2, "bcrt_poke", NULL);
        break;
    }
    case STMT_OUT: case STMT_WAIT: {    /* the port, then the value(s), each made an integer */
        int port = coerce(expr(s->port_stmt.port), VAL_LONG).lo, a, b, cb;
        a = coerce(expr(s->port_stmt.a), VAL_LONG).lo;
        b = s->port_stmt.b ? coerce(expr(s->port_stmt.b), VAL_LONG).lo : iconst(0);
        cb = h_ncarg;
        carg(port, 0); carg(a, 0);
        if (s->type == STMT_WAIT) carg(b, 0);
        call_end(cb, s->type == STMT_WAIT ? 3 : 2, s->type == STMT_WAIT ? "bcrt_wait" : "bcrt_out", NULL);
        break;
    }
    case STMT_DEF_SEG: {
        int seg, cb;
        if (!s->shell_stmt.command) {
            call_end(h_ncarg, 0, "pc_def_seg_home", NULL);
            break;
        }
        seg = handle_of(s->shell_stmt.command);
        cb = h_ncarg;
        carg(seg, 0);
        call_end(cb, 1, "bcrt_def_seg", NULL);
        break;
    }
    case STMT_SCREEN: {
        int m, cb;
        if (!s->shell_stmt.command) break;          /* (pages only: the mode kept) */
        m = handle_of(s->shell_stmt.command);
        cb = h_ncarg;
        carg(m, 0);
        call_end(cb, 1, "bcrt_screen", NULL);
        break;
    }
    case STMT_CIRCLE: {
        /* the center, the radius, the color, then start, end and aspect,
         * each as it comes (exec_gfx): the numbers doubles' words */
        expr_t *op[6] = { s->gfx.x1, s->gfx.y1, s->gfx.x2, s->gfx.start, s->gfx.end, s->gfx.aspect };
        int lo[6], hi[6], col, cb, flags;
        for (int i = 0; i < 3; i++) dwords(coerce(expr(op[i]), VAL_DOUBLE), &lo[i], &hi[i]);
        col = s->gfx.color ? handle_of(s->gfx.color) : iconst(-1);
        for (int i = 3; i < 6; i++) {
            if (op[i]) dwords(coerce(expr(op[i]), VAL_DOUBLE), &lo[i], &hi[i]);
            else lo[i] = dconst(0, &hi[i]);
        }
        flags = (s->gfx.color != NULL) | s->gfx.step1 << 1 | (s->gfx.start != NULL) << 2 |
                (s->gfx.end != NULL) << 3 | (s->gfx.aspect != NULL) << 4;
        cb = h_ncarg;
        carg(iconst(flags), 0); carg(col, 0);
        for (int i = 0; i < 6; i++) { carg(lo[i], 0); carg(hi[i], 0); }
        call_end(cb, 14, "bcrt_circle", NULL);
        break;
    }
    case STMT_PAINT: {          /* (x, y), paint, border, background: a string paint a tile (eval_paint) */
        int xl, xh, yl, yh, b, cb;
        bv_t paint, bg;
        dwords(coerce(expr(s->gfx.x1), VAL_DOUBLE), &xl, &xh);
        dwords(coerce(expr(s->gfx.y1), VAL_DOUBLE), &yl, &yh);
        paint = dynv(s->gfx.color ? expr(s->gfx.color) : kint(0, VAL_INTEGER));
        b = s->gfx.aux ? handle_of(s->gfx.aux) : iconst(-1);
        bg = dynv(s->gfx.start ? expr(s->gfx.start) : kint(0, VAL_INTEGER));
        cb = h_ncarg;
        carg(iconst((s->gfx.color != NULL) | (s->gfx.aux != NULL) << 1 | (s->gfx.start != NULL) << 2 | s->gfx.step1 << 3), 0);
        carg(xl, 0); carg(xh, 0); carg(yl, 0); carg(yh, 0);
        carg_bv(paint);
        carg(b, 0);
        carg_bv(bg);
        call_end(cb, 12, "bcrt_paint", NULL);
        break;
    }
    case STMT_PSET: case STMT_LINE_G: case STMT_PALETTE:
    case STMT_VIEW: case STMT_WINDOW: {
        /* each point's coordinate as it is, a double (eval_gfx rounds it or
         * maps it), a color an integer, as each comes; an absent one 0, an
         * absent color -1 (exec_gfx) */
        expr_t *op[6] = { s->gfx.x1, s->gfx.y1, s->gfx.x2, s->gfx.y2, s->gfx.color, s->gfx.aux };
        int lo[4], hi[4], v[2], cb, flags;
        for (int i = 0; i < 4; i++) {
            if (op[i]) dwords(coerce(expr(op[i]), VAL_DOUBLE), &lo[i], &hi[i]);
            else lo[i] = dconst(0, &hi[i]);
        }
        for (int i = 0; i < 2; i++) v[i] = op[4 + i] ? handle_of(op[4 + i]) : iconst(-1);
        if (s->type == STMT_LINE_G && s->gfx.start) {   /* its style, for the LINE about to be */
            bv_t m = dynv(expr(s->gfx.start));
            cb = h_ncarg;
            carg_bv(m);
            call_end(cb, 3, "bcrt_line_style", NULL);
        }
        flags = (s->gfx.x1 != NULL) | (s->gfx.color != NULL) << 1 | (s->gfx.aux != NULL) << 2 |
                s->gfx.step1 << 3 | s->gfx.step2 << 4 | s->gfx.has_from << 5 | s->gfx.preset << 6;
        cb = h_ncarg;
        carg(iconst(s->type), 0); carg(iconst(flags), 0); carg(iconst(s->gfx.box), 0);
        carg(v[0], 0); carg(v[1], 0);
        for (int i = 0; i < 4; i++) { carg(lo[i], 0); carg(hi[i], 0); }
        call_end(cb, 13, "bcrt_gfx", NULL);
        break;
    }
    case STMT_GFX_GET: case STMT_GFX_PUT: {
        /* GET (x1, y1)-(x2, y2), a / PUT (x, y), a, action: the points, then
         * the element's subscripts, made integers in turn (exec_gfx_getput) */
        expr_t *op[4] = { s->gfx.x1, s->gfx.y1, s->gfx.x2, s->gfx.y2 }, *t = s->gfx.target;
        int lo[4], hi[4], ix[3], cb;
        if (t->call.nargs > 3) { bc_not_yet(s->line, "arrays of more than three dimensions"); break; }
        for (int i = 0; i < 4; i++) {
            if (op[i]) dwords(coerce(expr(op[i]), VAL_DOUBLE), &lo[i], &hi[i]);
            else lo[i] = dconst(0, &hi[i]);
        }
        for (int i = 0; i < 3; i++) ix[i] = i < t->call.nargs ? handle_of(t->call.args[i]) : iconst(0);
        cb = h_ncarg;
        carg(iconst(s->type == STMT_GFX_PUT), 0);
        carg(iconst(s->gfx.step1 | s->gfx.step2 << 1), 0);
        carg(iconst(s->gfx.box), 0);
        for (int i = 0; i < 4; i++) { carg(lo[i], 0); carg(hi[i], 0); }
        carg(saddr(t->call.name, (int)strlen(t->call.name)), 0);
        carg(iconst(arr_mode(t->call.name)), 0);
        carg(iconst(t->call.nargs), 0);
        for (int i = 0; i < 3; i++) carg(ix[i], 0);
        call_end(cb, 17, "bcrt_gfx_getput", NULL);
        break;
    }
    case STMT_CLOSE: {
        int h = s->close_stmt.handle_num ? handle_of(s->close_stmt.handle_num) : iconst(FILE_ALL), cb = h_ncarg;
        carg(h, 0);
        call_end(cb, 1, "bcrt_close", NULL);
        break;
    }
    case STMT_PRINT_FILE:
        bc_print_file(s);
        break;
    case STMT_GET: case STMT_PUT:
        bc_get_put(s);
        break;
    case STMT_SEEK:
        bc_seek(s);
        break;
    case STMT_LSET: case STMT_RSET:
        bc_lrset(s);
        break;
    case STMT_FIELD:
        bc_field(s);
        break;
    case STMT_WRITE_FILE:
        bc_write_file(s);
        break;
    case STMT_INPUT_FILE:
        bc_input_file(s);
        break;
    case STMT_LINE_INPUT:
        bc_line_input_file(s);
        break;
    case STMT_KILL: {
        bv_t f = dynv(expr(s->kill_stmt.filename));
        int cb = h_ncarg;
        carg_bv(f);
        call_end(cb, 3, "bcrt_kill", NULL);
        break;
    }
    case STMT_NAME: {
        bv_t a = expr(s->name_stmt.oldname), b = expr(s->name_stmt.newname);
        int cb;
        a = dynv(a);
        b = dynv(b);
        cb = h_ncarg;
        carg_bv(a);
        carg_bv(b);
        call_end(cb, 6, "bcrt_name", NULL);
        break;
    }
    case STMT_LOCATE: {         /* row and column (left out: the cursor's), then made
                                 * integers (exec_locate) */
        bv_t r = s->locate_stmt.row ? expr(s->locate_stmt.row)
                                    : mk(call_end(h_ncarg, 0, "bcrt_cursor_row", NULL), -1, -1, VAL_LONG);
        bv_t c = s->locate_stmt.col ? expr(s->locate_stmt.col)
                                    : mk(call_end(h_ncarg, 0, "bcrt_cursor_col", NULL), -1, -1, VAL_LONG);
        int ri = coerce(r, VAL_LONG).lo, ci = coerce(c, VAL_LONG).lo, cb;
        cb = h_ncarg;
        carg(ri, 0); carg(ci, 0);
        call_end(cb, 2, "bcrt_locate", NULL);
        break;
    }
    case STMT_COLOR: {          /* each made an integer and checked as it comes */
        int fg = iconst(7), bg = iconst(0), cb;
        call_end(h_ncarg, 0, "bcrt_color_begin", NULL);
        if (s->color_stmt.has_fg) {
            fg = coerce(expr(s->color_stmt.fg), VAL_LONG).lo;
            cb = h_ncarg; carg(fg, 0); call_end(cb, 1, "bcrt_color_fg", NULL);
        }
        if (s->color_stmt.has_bg) {
            bg = coerce(expr(s->color_stmt.bg), VAL_LONG).lo;
            cb = h_ncarg; carg(bg, 0); call_end(cb, 1, "bcrt_color_bg", NULL);
        }
        cb = h_ncarg;
        carg(fg, 0); carg(bg, 0);
        carg(iconst(s->color_stmt.has_fg), 0); carg(iconst(s->color_stmt.has_bg), 0);
        call_end(cb, 4, "bcrt_color", NULL);
        break;
    }
    case STMT_LINE_INPUT_CONSOLE: {     /* a line, into a string variable or element */
        expr_t *t = s->input.nvars > 0 ? s->input.targets[0] : NULL;
        var_t *v = s->input.nvars > 0 && !t ? var_get(s->input.varnames[0], 0, s->line) : NULL;
        int cb, p;
        if (v && v->type != VAL_STRING) {
            bc_not_yet(s->line, "a LINE INPUT into this");
            break;
        }
        cb = h_ncarg;
        carg(s->input.prompt ? saddr(s->input.prompt, (int)strlen(s->input.prompt)) : iconst(0), 0);
        carg(iconst(s->input.same_line), 0);
        p = call_end(cb, 2, "bcrt_line_input", NULL);
        if (t) store_target(s->line, s->input.varnames[0], 0, t, mk(p, -1, -1, VAL_STRING));
        else if (v) var_store(v, mk(p, -1, -1, VAL_STRING));
        else { cb = h_ncarg; carg(p, 0); call_end(cb, 1, "bcrt_unref", NULL); }
        break;
    }
    case STMT_WRITE_CONSOLE:    /* each item after its comma (exec_write_console) */
        for (int i = 0; i < s->print.nitems; i++) {
            if (i > 0) call_void("bcrt_write_comma");
            if (s->print.items[i].expr) {
                bv_t v = dynv(expr(s->print.items[i].expr));
                int cb = h_ncarg;
                carg_bv(v);
                call_end(cb, 3, "bcrt_write_val", NULL);
            }
        }
        call_void("bcrt_write_end");
        break;
    case STMT_SLEEP: {
        bv_t v = s->sleep_stmt.duration ? dynv(expr(s->sleep_stmt.duration)) : dynv(zero());
        int cb = h_ncarg;
        carg_bv(v);
        carg(iconst(s->sleep_stmt.duration != NULL), 0);
        call_end(cb, 4, "bcrt_sleep", NULL);
        break;
    }
    case STMT_WIDTH: {
        /* (WIDTH , rows: the columns left out, and kept) */
        int w = s->width_stmt.columns ? coerce(expr(s->width_stmt.columns), VAL_LONG).lo : iconst(0);
        int r = s->width_stmt.rows ? handle_of(s->width_stmt.rows) : iconst(0), cb = h_ncarg;
        carg(iconst(s->width_stmt.columns != NULL), 0);
        carg(w, 0);
        carg(iconst(s->width_stmt.rows != NULL), 0);
        carg(r, 0);
        call_end(cb, 4, "bcrt_width", NULL);
        break;
    }
    case STMT_VIEW_PRINT: {     /* VIEW PRINT [top TO bottom] (eval_view_print) */
        int t = s->width_stmt.columns ? handle_of(s->width_stmt.columns) : iconst(0);
        int b = s->width_stmt.columns ? handle_of(s->width_stmt.rows) : iconst(0), cb = h_ncarg;
        carg(iconst(s->width_stmt.columns != NULL), 0);
        carg(t, 0);
        carg(b, 0);
        call_end(cb, 3, "bcrt_view_print", NULL);
        break;
    }
    case STMT_BEEP:
        call_void("music_beep");
        break;
    case STMT_CLEAR: {          /* every variable but a CONST as it started, every array gone */
        int cb;
        if (s->port_stmt.port) coerce(expr(s->port_stmt.port), VAL_LONG);
        if (s->port_stmt.a) coerce(expr(s->port_stmt.a), VAL_LONG);
        if (s->port_stmt.b) {
            int n = coerce(expr(s->port_stmt.b), VAL_LONG).lo;
            cb = h_ncarg;
            carg(n, 0);
            call_end(cb, 1, "bcrt_clear_stack", NULL);
        }
        cb = h_ncarg;
        if (bc_proc) {
            carg(iconst(ERR_ILLEGAL_FUNCTION_CALL), 0);
            call_end(cb, 1, "bcrt_err", NULL);
            break;
        }
        for (int i = 0; i < bc_nvars; i++)
            if (const_find(bc_vars[i]->name) < 0) var_clear(bc_vars[i]);
        for (int i = 0; i < bc_nglobals; i++)   /* (procedures': STATICs, SHARED ones main has not) */
            if (!bc_globals[i].zeroed) {
                var_t g;
                var_init(&g, bc_globals[i].name, bc_globals[i].type, bc_globals[i].sym);
                var_clear(&g);
            }
        call_void("bcrt_clear");
        declare_vars(bc_program, 0, 0);
        break;
    }
    case STMT_MID_ASSIGN:
        bc_mid_assign(s);
        break;
    case STMT_CONST: {          /* its value, its type (exec_const) */
        var_t *v = var_find(s->const_stmt.name);
        bv_t x = expr(s->const_stmt.value);
        if (v) var_store(v, x);
        break;
    }
    case STMT_TYPE_DEF:         /* (known from the start: types_start) */
        break;
    case STMT_DIM_AS_TYPE:      /* (the main program's made as it starts: declare_vars) */
    case STMT_DIM_SCALAR:
        if (bc_proc) bc_declare(s);
        break;
    case STMT_FIELD_ASSIGN:
        field_assign(s);
        break;
    case STMT_SUB_DEF:          /* (each a function of its own: hl_func) */
    case STMT_FUNC_DEF:
    case STMT_SHARED:           /* (proc_begin) */
    case STMT_STATIC:
    case STMT_DECLARE:
        break;
    case STMT_SELECT:
        bc_select(s);
        break;
    case STMT_SWAP:
        bc_swap(s);
        break;
    default:
        bc_not_yet(s->line, stmt_word(s->type));
        break;
    }
}

static void bc_stmts(stmt_t *s) {
    for (; s; s = s->next) bc_stmt(s);
}

/* --- variables first ---------------------------------------------- */

/* Every variable the program names gets its slot and its 0 in the entry
 * block, before anything runs -- wherever its first mention falls. */
static void prescan_expr(expr_t *e, void *ctx) {
    (void)ctx;
    if (e->type == EXPR_VARIABLE && !bare_builtin(e->var.name) &&
        !(strncmp(e->var.name, "FN", 2) == 0 && def_fn_find(e->var.name)) &&
        !calls_function0(e->var.name) && !is_errvar(e->var.name))
        var_get(e->var.name, e->var.var_type, e->line);
    if (e->type == EXPR_CALL && !builtin_exists(e->call.name) && !is_addr_fn(e->call.name)) shadow_add(e->call.name);
}

/* names used as arrays or assigned, before anything is lowered */
static void preshadow(stmt_t *s) {
    for (; s; s = s->next) {
        switch (s->type) {
        case STMT_ASSIGN: if (builtin_exists(s->assign.name)) shadow_add(s->assign.name); break;
        case STMT_DIM: shadow_add(s->dim_stmt.name); break;
        case STMT_ARRAY_ASSIGN: shadow_add(s->array_assign.name); break;
        case STMT_FOR: preshadow(s->for_stmt.body); break;
        case STMT_SUB_DEF: case STMT_FUNC_DEF: preshadow(s->proc_def.body); break;
        case STMT_IF: preshadow(s->if_stmt.then_body); preshadow(s->if_stmt.else_body); break;
        case STMT_WHILE: preshadow(s->while_stmt.body); break;
        case STMT_DO_LOOP: preshadow(s->do_loop.body); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) preshadow(c->body);
            break;
        default: break;
        }
    }
}
static void prescan_top(expr_t *e, void *ctx) { expr_walk(e, prescan_expr, ctx); }

/* DEFINT and its kind, in the text's order, before anything else.  The
 * interpreter types a variable when it is first made, with the DEFtypes
 * run by then; QuickBASIC by the DEFtypes before it in the text.  They
 * agree when each DEFtype is in no block and comes before every name of
 * its letters -- what is compiled; the rest is "not yet". */
static unsigned char bc_letter_used[26];

static void dt_use(const char *name) {
    size_t n = strlen(name);
    int c = name[0] & ~0x20;
    if (!n || strchr("$%&#", name[n - 1]) || builtin_bare(name)) return;
    if (c >= 'A' && c <= 'Z') bc_letter_used[c - 'A'] = 1;
}

static void dt_expr(expr_t *e, void *ctx) {
    (void)ctx;
    if (e->type == EXPR_VARIABLE) dt_use(e->var.name);
    if (e->type == EXPR_CALL) dt_use(e->call.name);
}

static void dt_top(expr_t *e, void *ctx) { expr_walk(e, dt_expr, ctx); }

static void deftypes(stmt_t *s, int depth) {
    for (; s; s = s->next) {
        if (s->type == STMT_DEFTYPE)    /* (the parser's: it wrote the DEFtype into each name) */
            continue;
        stmt_exprs(s, dt_top, NULL);
        switch (s->type) {
        case STMT_ASSIGN: dt_use(s->assign.name); break;
        case STMT_ARRAY_ASSIGN: dt_use(s->array_assign.name); break;
        case STMT_INPUT:
            for (int i = 0; i < s->input.nvars; i++) dt_use(s->input.varnames[i]);
            break;
        case STMT_READ:
            for (int i = 0; i < s->read_stmt.nvars; i++) dt_use(s->read_stmt.varnames[i]);
            break;
        case STMT_DEF_FN:
            dt_use(s->def_fn.name + 2);
            for (int i = 0; i < s->def_fn.nparams; i++) dt_use(s->def_fn.params[i]);
            break;
        case STMT_DIM: {
            int t = s->dim_stmt.typed ? (int)s->dim_stmt.elem_type : name_type(s->dim_stmt.name);
            int k;
            dt_use(s->dim_stmt.name);
            for (k = 0; k < bc_natypes; k++)
                if (strcmp(bc_atypes[k].name, s->dim_stmt.name) == 0) break;
            if (k < bc_natypes) {
                if (bc_atypes[k].type != t || bc_atypes[k].fixlen != s->dim_stmt.fixlen ||
                    (s->dim_stmt.rec_type[0] && bc_atypes[k].rtype != type_find(s->dim_stmt.rec_type)))
                    bc_not_yet(s->line, "an array DIMmed with two types");
                break;
            }
            if (bc_natypes == bc_capatypes) {
                bc_capatypes = bc_capatypes ? bc_capatypes * 2 : 16;
                bc_atypes = realloc(bc_atypes, (size_t)bc_capatypes * sizeof(atype_t));
                if (!bc_atypes) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
            }
            strncpy(bc_atypes[bc_natypes].name, s->dim_stmt.name, 63);
            bc_atypes[bc_natypes].name[63] = '\0';
            bc_atypes[bc_natypes].rtype = s->dim_stmt.rec_type[0] ? type_find(s->dim_stmt.rec_type) : -1;
            bc_atypes[bc_natypes].fixlen = s->dim_stmt.fixlen;
            bc_atypes[bc_natypes++].type = t;
            if (s->dim_stmt.rec_type[0] && type_find(s->dim_stmt.rec_type) < 0)
                bc_not_yet(s->line, "a DIM AS of no TYPE of the program");
            break;
        }
        case STMT_FOR: dt_use(s->for_stmt.var_name); deftypes(s->for_stmt.body, depth + 1); break;
        case STMT_SUB_DEF: case STMT_FUNC_DEF:
            dt_use(s->proc_def.name);
            for (int i = 0; i < s->proc_def.nparams; i++) dt_use(s->proc_def.params[i]);
            deftypes(s->proc_def.body, depth + 1);
            break;
        case STMT_CALL: break;
        case STMT_SHARED: case STMT_STATIC:
            for (int i = 0; i < s->shared.nvars; i++) dt_use(s->shared.varnames[i]);
            break;
        case STMT_IF:
            deftypes(s->if_stmt.then_body, depth + 1);
            deftypes(s->if_stmt.else_body, depth + 1);
            break;
        case STMT_WHILE: deftypes(s->while_stmt.body, depth + 1); break;
        case STMT_DO_LOOP: deftypes(s->do_loop.body, depth + 1); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) deftypes(c->body, depth + 1);
            break;
        default: break;
        }
    }
}

/* the DEF FNs, before anything else: a name that is one is no variable
 * (DEF FNM = 123: FNM calls it), wherever its DEF is */
static void find_fns(stmt_t *s) {
    for (; s; s = s->next) {
        if (s->type == STMT_DEF_FN && !def_fn_find(s->def_fn.name)) {
            if (bc_nfns == bc_capfns) {
                bc_capfns = bc_capfns ? bc_capfns * 2 : 16;
                bc_fns = realloc(bc_fns, (size_t)bc_capfns * sizeof(stmt_t *));
                if (!bc_fns) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
            }
            bc_fns[bc_nfns++] = s;
        }
        switch (s->type) {
        case STMT_FOR: find_fns(s->for_stmt.body); break;
        case STMT_IF: find_fns(s->if_stmt.then_body); find_fns(s->if_stmt.else_body); break;
        case STMT_WHILE: find_fns(s->while_stmt.body); break;
        case STMT_DO_LOOP: find_fns(s->do_loop.body); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) find_fns(c->body);
            break;
        default: break;
        }
    }
}

/* how deep in blocks prescan is */
static int bc_prescan_depth;

/* name is the procedure's STATIC list's: typed by its DIM as it was made */
static int static_name(const char *name) {
    if (!bc_proc) return 0;
    for (stmt_t *s = bc_proc->def->proc_def.body; s; s = s->next)
        if (s->type == STMT_STATIC)
            for (int i = 0; i < s->shared.nvars; i++)
                if (strcmp(s->shared.varnames[i], name) == 0) return 1;
    return 0;
}

static void prescan(stmt_t *s) {
    bc_prescan_depth++;
    for (; s; s = s->next) {
        if (s->type == STMT_DEF_FN) continue;   /* (its parameters are no program variables) */
        stmt_exprs(s, prescan_top, NULL);
        switch (s->type) {
        case STMT_DIM_AS_TYPE: {
            /* a record from the start: the name's first use its DIM AS
             * (the interpreter's variable is a record once that runs) */
            int t = type_find(s->dim_as_type.type_name);
            var_t *v = var_find(s->dim_as_type.name);
            if (t < 0) { bc_not_yet(s->line, "a DIM AS of no TYPE of the program"); break; }
            if (v) {
                if (v->type != VAL_RECORD || v->rtype != t)
                    bc_not_yet(s->line, "a DIM AS after its variable's use");
                break;
            }
            v = var_push();
            var_init(v, s->dim_as_type.name, VAL_RECORD, global_of(s->dim_as_type.name, VAL_RECORD));
            v->rtype = t;
            break;
        }
        case STMT_CONST: {
            /* a CONST, a variable of its value's type from the start: in
             * no block, before any use (as exec_const makes it when it
             * runs) */
            var_t *v;
            int t = const_type(s), ck;
            if (bc_prescan_depth > 1) { bc_not_yet(s->line, "a CONST inside a block"); break; }
            if (t == ST_DYN) { bc_not_yet(s->line, "this CONST's value"); break; }
            if (bc_proc && ((ck = const_find(s->const_stmt.name)) < 0 || bc_consts[ck].module)) const_add(s->const_stmt.name, t, 0);
            if (var_find(s->const_stmt.name)) { bc_not_yet(s->line, "a CONST after its name's use"); break; }
            v = var_push();
            var_init(v, s->const_stmt.name, t, global_of(s->const_stmt.name, t));
            break;
        }
        case STMT_DIM_SCALAR: {
            /* DIM x AS type types x from the first, as the interpreter's
             * does when it runs first: in no block, before any use */
            var_t *v;
            if (static_name(s->dim_scalar.name) && (v = var_find(s->dim_scalar.name)) && v->type == decl_type(s)) {
                v->fixlen = s->dim_scalar.fixlen;
                break;
            }
            if (var_find(s->dim_scalar.name)) { bc_not_yet(s->line, "a DIM AS after its variable's use"); break; }
            v = var_push();
            var_init(v, s->dim_scalar.name, decl_type(s), global_of(s->dim_scalar.name, decl_type(s)));
            v->fixlen = s->dim_scalar.fixlen;
            break;
        }
        case STMT_ASSIGN: var_get(s->assign.name, s->assign.var_type, s->line); break;
        case STMT_INPUT: case STMT_LINE_INPUT_CONSOLE:   /* (a variable target is a name, no expression) */
            for (int i = 0; i < s->input.nvars; i++)
                if (!s->input.targets[i]) var_get(s->input.varnames[i], 0, s->line);
            break;
        case STMT_READ:
            for (int i = 0; i < s->read_stmt.nvars; i++)
                if (!s->read_stmt.targets[i]) var_get(s->read_stmt.varnames[i], 0, s->line);
            break;
        case STMT_MID_ASSIGN: var_get(s->mid_assign.var_name, 0, s->line); break;
        case STMT_GET: case STMT_PUT: if (s->get_put_stmt.varname[0]) var_get(s->get_put_stmt.varname, 0, s->line); break;
        case STMT_LSET: case STMT_RSET: case STMT_FIELD: if (!s->lrset.target) var_get(s->lrset.varname, 0, s->line); break;
        case STMT_INPUT_FILE: case STMT_LINE_INPUT:
            for (int i = 0; i < s->input_file.nvars; i++)
                if (!s->input_file.targets[i]) var_get(s->input_file.varnames[i], 0, s->line);
            break;
        case STMT_FOR:
            var_get(s->for_stmt.var_name, s->for_stmt.var_type, s->line);
            forslots_add(s);
            prescan(s->for_stmt.body);
            break;
        case STMT_IF: prescan(s->if_stmt.then_body); prescan(s->if_stmt.else_body); break;
        case STMT_WHILE: prescan(s->while_stmt.body); break;
        case STMT_DO_LOOP: prescan(s->do_loop.body); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) prescan(c->body);
            break;
        default: break;
        }
    }
    bc_prescan_depth--;
}

/* --- the program -------------------------------------------------- */

static Node bc_main;
static Node bc_root;

/* the state a function's lowering starts from */
static void func_begin(void) {
    hir_reset();
    hl_nalloca = 0;
    hl_temp_stack = 0;
    hl_nparams = 0;
    hl_param_nflat = 0;
    bc_frame = 8;               /* the saved r31 and r30, as the C front end keeps them */
    bc_nvars = 0;
    bc_nlabels = 0;
    bc_nfors = 0;
    bc_nrets = 0;
    bc_ret_blk = -1;
    bc_nfail = 0;
    bc_at = 0;
    bc_nloops = 0;
    bc_nforslots = 0;
    bc_nscope = bc_scope0 = 0;
    bc_nfn_open = 0;
    bc_proc = NULL;
    bc_proc_result = NULL;
    bc_pbody = 0;
    bc_nmirrors = 0;
    begin_blk(new_blk());
}

/* SUB or FUNCTION p, a function of its own (call_proc_values): its
 * parameters pointers to what the caller passes, a FUNCTION's result a
 * pointer first; SHARED names the main program's variables (globals),
 * STATIC its own globals; every other name a variable of the frame,
 * made 0 or empty as it starts and let go as it returns */
/* the parameters' slots, n of them (the ABI's) */
static void func_params(int n) {
    int ord = 0;
    hl_param_room(n);
    hl_param_nflat = n;
    hl_nparams = n;
    hi_abi_assign(hl_param_tags, hl_param_nflat, hl_param_map);
    for (int i = 0; i < n; i++) {
        if (hl_param_map[i] < 0) { hl_param_stkord[i] = ord; ord += 4; }
        else hl_param_stkord[i] = -1;
    }
}

/* the type of name in STATIC list s of procedure def, its i'th: its AS,
 * its DIM's, else its name's; *rt a record's TYPE */
typedef struct { const char *name; stmt_t *dim; } dim_of_t;
static void dim_of(stmt_t *s, void *ctx) {
    dim_of_t *d = ctx;
    if (!d->dim && ((s->type == STMT_DIM_SCALAR && strcmp(s->dim_scalar.name, d->name) == 0) ||
                    (s->type == STMT_DIM_AS_TYPE && strcmp(s->dim_as_type.name, d->name) == 0))) d->dim = s;
}
static int static_type(const stmt_t *def, const stmt_t *s, int i, int *rt) {
    dim_of_t d = { s->shared.varnames[i], NULL };
    stmts_walk(def->proc_def.body, dim_of, &d);
    *rt = -1;
    if (d.dim && d.dim->type == STMT_DIM_AS_TYPE) {
        *rt = type_find(d.dim->dim_as_type.type_name);
        return VAL_RECORD;
    }
    if (d.dim) return decl_type(d.dim);
    return s->shared.astype[i] ? s->shared.astype[i] - 1 : name_type(d.name);
}

/* name is a CONST of procedure def's own: not the main program's of that name */
static int own_const(const stmt_t *def, const char *name) {
    for (const stmt_t *s = def->proc_def.body; s; s = s->next)
        if (s->type == STMT_CONST && strcmp(s->const_stmt.name, name) == 0) return 1;
    return 0;
}

/* body: in a program that traps errors, the procedure's body bcb_NAME
 * (area, at) -- its arguments' pointers from area, from the start (at 0)
 * or at bcrt_ptarget's op (at 1, the handler RESUMEd into it) */
static void proc_func(proc_t *p, Node *fn, int body) {
    stmt_t *def = p->def;
    int fnc = def->type == STMT_FUNC_DEF, n = def->proc_def.nparams + fnc, pin[17];
    int at = -1, start = -1, disp = -1;
    func_begin();
    bc_proc = p;
    if (body) {
        func_params(2);
        bc_area_param = hi_emit(HI_PARAM, TY_INT, -1, -1, 0, NULL);
        at = hi_emit(HI_PARAM, TY_INT, -1, -1, 1, NULL);
        for (int i = 0; i < n; i++)
            pin[i] = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_ADDI, TY_INT, bc_area_param, -1, 4 + 4 * i, NULL),
                             -1, 0, NULL);
        bc_area = 4 + 4 * n;
        bc_pbody = 1;
        bc_nops = 0;
        bc_basic_line = 0;
    } else {
        func_params(n);
        for (int i = 0; i < n; i++) pin[i] = hi_emit(HI_PARAM, TY_INT, -1, -1, i, NULL);
    }
    for (int i = 0; i < def->proc_def.nparams; i++) {
        var_t *v = var_push();
        char an[68];
        int arr = i < 16 && (def->proc_def.param_arrays >> i & 1);
        snprintf(an, sizeof an, "%s()", def->proc_def.params[i]);
        /* (an array parameter: the key of the caller's array, bcrt_alias's;
         * named so no variable is) */
        var_init(v, arr ? an : def->proc_def.params[i], arr ? VAL_LONG : param_type(def, i), NULL);
        v->a = pin[i + fnc];
        v->local = 0;
        if (!arr && v->type == VAL_RECORD)  /* (its TYPE) */
            v->rtype = type_find(def->proc_def.param_recs[i]);
    }
    if (fnc) {
        char bare[64];
        bc_proc_result = var_get(def->proc_def.name, 0, def->line);
        if (ast_name_bare(def->proc_def.name, bare) && !var_find(bare)) {
            var_t *v = var_push();          /* f, f%'s value too (call_proc_values) */
            *v = *bc_proc_result;
            strncpy(v->name, bare, 63);
            v->local = 0;                   /* (released as f%) */
        }
    }
    for (stmt_t *s = def->proc_def.body; s; s = s->next)
        if (s->type == STMT_SHARED || s->type == STMT_STATIC)
            for (int i = 0; i < s->shared.nvars; i++) {
                const char *name = s->shared.varnames[i];
                char sym[96];
                var_t *v;
                int t, rt = -1;
                if (is_array_entry(name) || var_find(name)) continue;
                global_sym(sym, sizeof sym, s->type == STMT_STATIC ? p : NULL, name);
                t = s->type == STMT_STATIC ? static_type(def, s, i, &rt) : main_type(name);
                v = var_push();
                var_init(v, name, t, global_add(name, sym, t));
                v->rtype = s->type == STMT_STATIC ? rt : main_rtype(name);
            }
    bc_nconsts = bc_nmodconsts;
    for (int i = 0; i < bc_nmodconsts; i++)   /* the main program's CONSTs: everywhere */
        if (!var_find(bc_consts[i].name) && !own_const(def, bc_consts[i].name)) {
            char sym[96];
            var_t *v = var_push();
            global_sym(sym, sizeof sym, NULL, bc_consts[i].name);
            var_init(v, bc_consts[i].name, bc_consts[i].type,
                     global_add(bc_consts[i].name, sym, bc_consts[i].type));
        }
    for (int i = 0; i < bc_ndimshared; i++) {  /* DIM SHARED's variables and records: everywhere */
        stmt_t *d = bc_dimshared[i];
        const char *name = d->type == STMT_DIM_SCALAR ? d->dim_scalar.name :
                           d->type == STMT_DIM_AS_TYPE ? d->dim_as_type.name : NULL;
        if (name && !var_find(name) && !own_const(def, name)) {
            char sym[96];
            var_t *v = var_push();
            global_sym(sym, sizeof sym, NULL, name);
            var_init(v, name, main_type(name), global_add(name, sym, main_type(name)));
            v->rtype = main_rtype(name);
        }
    }
    prescan(def->proc_def.body);
    if (body) {                 /* (entered again: on at its op, its variables as they are) */
        start = new_blk();
        disp = new_blk();
        hi_emit(HI_BRC, TY_VOID, at, disp, start, NULL);
        bc_live = 0;
        begin_blk(start);
    }
    for (int i = 0; i < bc_nvars; i++)
        if (bc_vars[i]->local) var_zero(bc_vars[i]);
    forslots_zero();
    {
        int cb = h_ncarg;
        carg(iconst((int)(p - bc_procs)), 0);
        call_end(cb, 1, "bcrt_enter", NULL);
        for (int i = 0; i < def->proc_def.nparams && i < 16; i++)  /* array parameters: the callers' */
            if (def->proc_def.param_arrays >> i & 1) {
                char an[68];
                snprintf(an, sizeof an, "%s()", def->proc_def.params[i]);
                cb = h_ncarg;
                carg(saddr(def->proc_def.params[i], (int)strlen(def->proc_def.params[i])), 0);
                carg(VA(var_find(an)), 0);
                call_end(cb, 2, "bcrt_alias", NULL);
            }
    }
    declare_vars(def->proc_def.body, 1, 0);
    bc_proc_exit = new_blk();
    bc_lowering = 1;
    bc_stmts(def->proc_def.body);
    if (bc_events && bc_live) call_end(h_ncarg, 0, "bcrt_event_poll", NULL);    /* (END SUB is a statement too) */
    bc_lowering = 0;
    goto_blk(bc_proc_exit);
    begin_blk(bc_proc_exit);
    if (body) op_add(bc_proc_exit);     /* (the op past the last: its return) */
    if (fnc) {                  /* its value into the caller's slot, a string's reference with it */
        var_t *r = bc_proc_result;
        if (r->type == VAL_SINGLE)
            hi_emit(HI_STORE, TY_FLOAT, pin[0], hi_emit(HI_LOAD, TY_FLOAT, VA(r), -1, 0, NULL), 0, NULL);
        else {
            hi_emit(HI_STORE, TY_INT, pin[0], hi_emit(HI_LOAD, TY_INT, VA(r), -1, 0, NULL), 0, NULL);
            if (r->type == VAL_DOUBLE)
                st(pin[0], 4, hi_emit(HI_LOAD, TY_INT, VH(r), -1, 0, NULL));
        }
    }
    for (int i = 0; i < bc_nvars; i++)
        if (bc_vars[i]->local && (bc_vars[i]->type == VAL_STRING || bc_vars[i]->type == VAL_RECORD) &&
            bc_vars[i] != bc_proc_result) {
            int cb = h_ncarg;
            carg(hi_emit(HI_LOAD, TY_INT, VA(bc_vars[i]), -1, 0, NULL), 0);
            call_end(cb, 1, bc_vars[i]->type == VAL_STRING ? "bcrt_unref" : "bcrt_record_unref", NULL);
        }
    call_void("bcrt_leave");
    hi_emit(HI_RET, TY_INT, iconst(0), -1, 0, NULL);
    bc_live = 0;
    if (body) {
        int k, ok, tab;
        begin_blk(disp);
        k = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_GADDR, TY_INT, -1, -1, 0, "bcrt_ptarget"), -1, 0, NULL);
        tab = new_blk();
        ok = hi_emit(HI_SLTU, TY_INT, k, iconst(bc_nops), 0, NULL);
        hi_emit(HI_BRC, TY_VOID, ok, tab, bc_proc_exit, NULL);
        bc_live = 0;
        begin_blk(tab);
        hi_emit_jmptab(k, bc_proc_exit, bc_op_blk, bc_nops);
        bc_live = 0;
        p->area = (bc_area + 7) & ~7;
        bc_pbody = 0;
    }
    ret_dispatch();             /* (GOSUB in it: its own return points) */
    fail_blocks();
    fn->locals_size = bc_frame;
    bc_proc = NULL;
}

/* bcp_NAME in a program that traps errors: its arguments' pointers into
 * an area of its frame, which bcrt_proc_run gives its body, bcb_NAME */
static void proc_wrapper(proc_t *p, Node *fn) {
    stmt_t *def = p->def;
    int n = def->proc_def.nparams + (def->type == STMT_FUNC_DEF), area, cb, pin[17];
    func_begin();
    func_params(n);
    /* (all of them before anything else: one passed on the stack is loaded
     * as the function starts, into a register another may be in till then) */
    for (int i = 0; i < n; i++) pin[i] = hi_emit(HI_PARAM, TY_INT, -1, -1, i, NULL);
    area = alloca_of(TY_INT, p->area);
    for (int i = 0; i < n; i++) st(area, 4 + 4 * i, pin[i]);
    cb = h_ncarg;
    carg(hi_emit(HI_FADDR, TY_INT, -1, -1, 0, p->bsym), 0);
    carg(area, 0);
    call_end(cb, 2, "bcrt_proc_run", NULL);
    hi_emit(HI_RET, TY_INT, iconst(0), -1, 0, NULL);
    bc_live = 0;
    fn->locals_size = bc_frame;
}

/* what the whole program decides before any function is lowered: DEFtypes
 * and array types, the procedures, the globals SHARED and STATIC make */
/* whether the program traps errors: ON ERROR, RESUME, ERROR, ERR, ERL */
static void trap_expr(expr_t *e, void *ctx) {
    (void)ctx;
    if (e->type == EXPR_VARIABLE && is_errvar(e->var.name)) bc_trap = 1;
}

static void trap_top(expr_t *e, void *ctx) { expr_walk(e, trap_expr, ctx); }

static void find_trap(stmt_t *s) {
    for (; s; s = s->next) {
        if (s->type == STMT_ON_ERROR || s->type == STMT_RESUME || s->type == STMT_ERROR_RAISE)
            bc_trap = 1;
        /* (a trap's handler is the main program's code, entered again with
         * a procedure maybe under it, as an error's is) */
        if (s->type == STMT_EVENT_ON) bc_trap = bc_events = 1;
        if (s->type == STMT_RUN && s->run_stmt.label[0]) bc_trap = 1;   /* (the body entered at a line's op) */
        if (s->type == STMT_CHAIN) bc_trap = 1;         /* (COMMON's variables in memory, from anywhere) */
        stmt_exprs(s, trap_top, NULL);
        switch (s->type) {
        case STMT_FOR: find_trap(s->for_stmt.body); break;
        case STMT_IF: find_trap(s->if_stmt.then_body); find_trap(s->if_stmt.else_body); break;
        case STMT_WHILE: find_trap(s->while_stmt.body); break;
        case STMT_DO_LOOP: find_trap(s->do_loop.body); break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) find_trap(c->body);
            break;
        case STMT_SUB_DEF: case STMT_FUNC_DEF: find_trap(s->proc_def.body); break;
        default: break;
        }
    }
}

/* the TYPEs told to the run time, before anything runs */
static void types_start(void) {
    for (int t = 0; t < bc_ntypes; t++) {
        char *sig = type_sig(t);
        int cb = h_ncarg;
        bc_at = bc_types[t]->line;
        carg(iconst(t), 0);
        carg(saddr(sig, (int)strlen(sig) ? (int)strlen(sig) : 1), 0);
        carg(iconst(bc_types[t]->type_def.nfields), 0);
        call_end(cb, 3, "bcrt_type_ran", NULL);
        free(sig);
    }
}

static void program_prepare(void) {
    for (int i = 0; i < 26; i++) bc_deftype[i] = VAL_SINGLE;
    memset(bc_letter_used, 0, sizeof bc_letter_used);
    bc_ntypes = 0;              /* (the TYPEs first: deftypes knows an array of records by its) */
    for (stmt_t *s = bc_program; s; s = s->next)
        if (s->type == STMT_TYPE_DEF && type_find(s->type_def.name) < 0) {
            bc_types = realloc(bc_types, (size_t)(bc_ntypes + 1) * sizeof(stmt_t *));
            if (!bc_types) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
            bc_types[bc_ntypes++] = s;
        }
    bc_natypes = 0;
    deftypes(bc_program, 0);
    bc_trap = 0;
    find_trap(bc_program);
    bc_nprocs = 0;
    for (stmt_t *s = bc_program; s; s = s->next)
        if (s->type == STMT_SUB_DEF || s->type == STMT_FUNC_DEF) bc_nprocs++;
    bc_procs = calloc((size_t)(bc_nprocs ? bc_nprocs : 1), sizeof(proc_t));
    if (!bc_procs) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
    bc_nprocs = 0;
    for (stmt_t *s = bc_program; s; s = s->next)
        if (s->type == STMT_SUB_DEF || s->type == STMT_FUNC_DEF) {
            proc_t *p = &bc_procs[bc_nprocs++];
            p->def = s;
            mangle(p->sym, sizeof p->sym, "bcp_", s->proc_def.name);
            p->node.name = p->sym;
            p->node.is_static = 0;  /* (global: the backend's dead-function pass reopens its
                                     * output with selfhost libc's open() flags, wrong on a host) */
            p->node.nparams = s->proc_def.nparams + (s->type == STMT_FUNC_DEF);
            mangle(p->bsym, sizeof p->bsym, "bcb_", s->proc_def.name);
            p->bnode.name = p->bsym;
            p->bnode.is_static = 0;
            p->bnode.nparams = 2;
        }
    for (int k = 0; k < bc_nprocs; k++)       /* (main zeroes them all, first) */
        for (stmt_t *s = bc_procs[k].def->proc_def.body; s; s = s->next)
            if (s->type == STMT_SHARED || s->type == STMT_STATIC)
                for (int i = 0; i < s->shared.nvars; i++) {
                    const char *name = s->shared.varnames[i];
                    char sym[96];
                    int rt;
                    if (is_array_entry(name)) continue;     /* (array.c's) */
                    global_sym(sym, sizeof sym, s->type == STMT_STATIC ? &bc_procs[k] : NULL, name);
                    global_add(name, sym, s->type == STMT_STATIC ? static_type(bc_procs[k].def, s, i, &rt)
                                                                 : main_type(name));
                }
    bc_nconsts = 0;             /* the main program's CONSTs: globals every procedure sees */
    for (stmt_t *s = bc_program; s; s = s->next)
        if (s->type == STMT_CONST) {
            int t = const_type(s);
            if (t == ST_DYN || const_find(s->const_stmt.name) >= 0) continue;   /* (prescan says so) */
            const_add(s->const_stmt.name, t, 1);
            {
                char sym[96];
                global_sym(sym, sizeof sym, NULL, s->const_stmt.name);
                global_add(s->const_stmt.name, sym, t);
            }
        }
    bc_nmodconsts = bc_nconsts;
    bc_ndimshared = 0;
    for (stmt_t *s = bc_program; s; s = s->next)
        if ((s->type == STMT_DIM && s->dim_stmt.shared) || s->type == STMT_SHARED ||
            (s->type == STMT_DIM_SCALAR && s->dim_scalar.shared) ||
            (s->type == STMT_DIM_AS_TYPE && s->dim_as_type.shared)) {
            bc_dimshared = realloc(bc_dimshared, (size_t)(bc_ndimshared + 1) * sizeof(stmt_t *));
            if (!bc_dimshared) { fprintf(stderr, "s32-bc: out of memory\n"); exit(1); }
            bc_dimshared[bc_ndimshared++] = s;
            if (s->type == STMT_DIM_SCALAR || s->type == STMT_DIM_AS_TYPE) {
                const char *name = s->type == STMT_DIM_SCALAR ? s->dim_scalar.name : s->dim_as_type.name;
                char sym[96];
                global_sym(sym, sizeof sym, NULL, name);
                global_add(name, sym, main_type(name));
            }
        }
}

/* the program's statements, when it traps errors: bcm_body(at), from the
 * start (at 0) or at bcrt_target's op (bcrt_run, again after an error) */
static Node bc_bodynode;

static void body_func(Node *fn) {
    int pin, start, end, k, ok, tab;
    func_begin();
    bc_body = 1;
    bc_nops = 0;
    bc_basic_line = 0;
    bc_noplabels = 0;
    bc_nopfix = 0;
    hl_param_room(1);
    hl_param_nflat = 1;
    hl_nparams = 1;
    hi_abi_assign(hl_param_tags, hl_param_nflat, hl_param_map);
    hl_param_stkord[0] = hl_param_map[0] < 0 ? 0 : -1;
    pin = hi_emit(HI_PARAM, TY_INT, -1, -1, 0, NULL);
    prescan(bc_program);        /* (main's variables: the same globals) */
    start = new_blk();
    bc_dispatch = new_blk();
    hi_emit(HI_BRC, TY_VOID, pin, bc_dispatch, start, NULL);
    bc_live = 0;
    begin_blk(start);
    bc_lowering = 1;
    bc_stmts(bc_program);
    bc_lowering = 0;
    end = new_blk();            /* (the op past the last: the program's end) */
    goto_blk(end);
    begin_blk(end);
    op_add(end);
    hi_emit(HI_RET, TY_INT, iconst(0), -1, 0, NULL);
    bc_live = 0;
    begin_blk(bc_dispatch);
    k = hi_emit(HI_LOAD, TY_INT, hi_emit(HI_GADDR, TY_INT, -1, -1, 0, "bcrt_target"), -1, 0, NULL);
    tab = new_blk();
    ok = hi_emit(HI_SLTU, TY_INT, k, iconst(bc_nops), 0, NULL);
    hi_emit(HI_BRC, TY_VOID, ok, tab, end, NULL);
    bc_live = 0;
    begin_blk(tab);
    hi_emit_jmptab(k, end, bc_op_blk, bc_nops);
    bc_live = 0;
    for (int i = 0; i < bc_nopfix; i++) {      /* ON ERROR GOTO's labels, their ops */
        int op = -1;
        for (int j = 0; j < bc_noplabels; j++)
            if (strcmp(bc_oplabels[j].name, bc_opfix[i].label) == 0) op = bc_oplabels[j].op;
        h_val[bc_opfix[i].inst] = op;
    }
    ret_dispatch();
    fail_blocks();
    fn->locals_size = bc_frame;
    bc_body = 0;
}

static void hl_func(Node *fn) {
    if (fn == &bc_bodynode) { body_func(fn); return; }
    for (int k = 0; k < bc_nprocs; k++)
        if (fn == &bc_procs[k].bnode) { proc_func(&bc_procs[k], fn, 1); return; }
        else if (fn == &bc_procs[k].node) {
            if (bc_trap) proc_wrapper(&bc_procs[k], fn);
            else proc_func(&bc_procs[k], fn, 0);
            return;
        }
    func_begin();
    bc_nanames = 0;
    bc_nshadow = 0;
    bc_nfns = 0;
    preshadow(bc_program);
    find_fns(bc_program);
    prescan(bc_program);
    for (int i = 0; i < bc_nvars; i++) var_zero(bc_vars[i]);
    for (int i = 0; i < bc_nglobals; i++)       /* (SHARED ones main has not, STATICs) */
        if (!bc_globals[i].zeroed) {
            var_t g;
            var_init(&g, bc_globals[i].name, bc_globals[i].type, bc_globals[i].sym);
            var_zero(&g);
        }
    forslots_zero();
    call_void("bcrt_start");
    for (int i = 0; builtin_owned_name(i); i++) {   /* (MAX the program's array: the run time makes it) */
        int cb = h_ncarg;
        carg(saddr(builtin_owned_name(i), (int)strlen(builtin_owned_name(i))), 0);
        call_end(cb, 1, "builtin_own", NULL);
    }
    for (int i = 0; i < 26; i++)        /* (implicit arrays are made with them) */
        if (bc_deftype[i] != VAL_SINGLE) {
            int cb = h_ncarg;
            carg(iconst('A' + i), 0);
            carg(iconst(bc_deftype[i]), 0);
            call_end(cb, 2, "bcrt_deftype", NULL);
        }
    types_start();
    /* the static arrays, then the OPTION BASE the text ends with in
     * force until an OPTION BASE runs (the interpreter's scan leaves it) */
    bc_nstatics = 0;
    bc_base = 0;
    hoist_dims(bc_program);
    declare_vars(bc_program, 0, 0);
    bc_ndlabels = 0;
    bc_ndata = 0;
    pool_data(bc_program);
    {
        int cb = h_ncarg;
        carg(iconst(bc_base), 0);
        call_end(cb, 1, "bcrt_option_base", NULL);
    }
    if (bc_trap) {              /* (the statements: bcm_body, run by bcrt_run) */
        int cb = h_ncarg;
        carg(hi_emit(HI_FADDR, TY_INT, -1, -1, 0, "bcm_body"), 0);
        call_end(cb, 1, "bcrt_run", NULL);
    } else {
        bc_lowering = 1;
        bc_stmts(bc_program);
        bc_lowering = 0;
    }
    if (bc_live) call_void("bcrt_end");
    if (bc_live) hi_emit(HI_RET, TY_INT, iconst(0), -1, 0, NULL);
    bc_live = 0;
    ret_dispatch();
    fail_blocks();
    fn->locals_size = bc_frame;
}

#include "hir/hir_codegen.h"

static void strict_report(void *ctx, int line, const char *code, const char *detail) {
    (void)ctx;
    fprintf(stderr, "s32-bc: line %d: %s: %s\n", line, code, detail);
}

int main(int argc, char **argv) {
    parser_t p;
    char *text;
    int fd;
    if (argc != 3) {
        fprintf(stderr, "usage: s32-bc prog.bas prog.s\n");
        return 2;
    }
    if (program_load_file(argv[1]) < 0) {
        if (program_error[0]) fprintf(stderr, "s32-bc: %s\n", program_error);
        else fprintf(stderr, "s32-bc: cannot read %s\n", argv[1]);
        return 1;
    }
    text = program_get_text();
    parser_init(&p, text, 1);
    bc_program = parser_parse(&p);
    if (parser_had_error(&p)) {
        fprintf(stderr, "s32-bc: line %d: %s%s%s\n", p.error_line, error_message(p.error),
                p.error_detail[0] ? ": " : "", p.error_detail);
        return 1;
    }
    if (strict_check(bc_program, strict_report, NULL, NULL) > 0) return 1;
    fd = open(argv[2], O_WRONLY | O_CREAT | O_TRUNC, 0644);
    if (fd < 0) {
        fprintf(stderr, "s32-bc: cannot write %s\n", argv[2]);
        return 1;
    }
    program_prepare();
    bc_main.name = "bcm_main";          /* (bc_rt's main runs it, and again at RUN) */
    bc_main.next = bc_nprocs ? &bc_procs[0].node : NULL;
    if (bc_trap) {
        bc_bodynode.name = "bcm_body";
        bc_bodynode.nparams = 1;
        bc_bodynode.next = bc_main.next;
        bc_main.next = &bc_bodynode;
    }
    for (int k = 0; k < bc_nprocs; k++)
        bc_procs[k].node.next = k + 1 < bc_nprocs ? &bc_procs[k + 1].node : NULL;
    if (bc_trap)                /* (each body before its wrapper: the wrapper takes its area's size) */
        for (int k = 0; k < bc_nprocs; k++) {
            Node *pk = k ? &bc_procs[k - 1].node : NULL;
            bc_procs[k].bnode.next = &bc_procs[k].node;
            if (pk) pk->next = &bc_procs[k].bnode;
            else bc_bodynode.next = &bc_procs[0].bnode;
        }
    bc_root.body = &bc_main;
    cg_fd = fd;
    cg_outpath = argv[2];
    gen_program(&bc_root);
    cg_flush();
    close(fd);
    if (bc_nerr > 0) {
        unlink(argv[2]);
        return 1;
    }
    return 0;
}
