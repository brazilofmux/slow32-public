#include "eval.h"
#include <time.h>
#include "builtin.h"
#include "array.h"
#include "fileio.h"
#include "terminal.h"
#include "graphics.h"
#include "machine.h"
#include "music.h"
#include "lower.h"
#include <stdio.h>
#include <math.h>
#include <ctype.h>
#include <string.h>
#include <stdlib.h>
#include <stdarg.h>
#include <unistd.h>
#include <sys/stat.h>

/* --- Procedure and label tables --- */

#define PROC_CHUNK 64
#define MAX_GOSUB_DEPTH 16384   /* (bc_rt.c's BCRT_GOSUB_DEPTH too) */

typedef struct compiled_proc compiled_proc_t;

typedef struct {
    char name[64];
    int index;          /* PROC(index) is this one */
    stmt_t *def;
    env_t *static_env;  /* persistent env for STATIC variables */
    code_t *code;       /* its body, lowered on the first call */
    /* what every call needs, found on the first: the SHARED and STATIC
     * names of its body, and its C if the program is compiled */
    int prepared;
    const char **shared_names, **static_names;
    int nshared, nstatic;
    int block_dims;     /* a DIM in one of its blocks: its variables made as a call starts */
    const compiled_proc_t *compiled;
} proc_entry_t;

typedef struct {
    char name[64];
    int data_offset;    /* data pool offset for RESTORE */
} label_entry_t;

/* the procedures, in chunks that stay where they are (a call's place in the
 * program keeps a pointer to its procedure) */
static proc_entry_t **proc_chunks = NULL;
static int proc_room = 0;
#define PROC(i) (&proc_chunks[(i) / PROC_CHUNK][(i) % PROC_CHUNK])
static int proc_count = 0;

static label_entry_t *label_table = NULL;
static int label_count = 0, label_cap = 0;

static int *gosub_stack = NULL;         /* (grows to MAX_GOSUB_DEPTH) */
static int gosub_top = 0, gosub_room = 0;

static __attribute__((noinline)) int gosub_grow(void) {
    int room = gosub_room ? 2 * gosub_room : 64;
    int *p = gosub_room < MAX_GOSUB_DEPTH ? realloc(gosub_stack, (size_t)room * sizeof *p) : NULL;
    if (!p) return 0;
    gosub_stack = p;
    gosub_room = room;
    return 1;
}

static inline error_t gosub_push(int pc) {
    if (gosub_top == gosub_room && !gosub_grow()) return ERR_STACK_OVERFLOW;
    gosub_stack[gosub_top++] = pc;
    return ERR_NONE;
}

static int goto_target = -1;

/* the unit running (GOTO's labels are its own) and the main program
 * (ON ERROR's handler is there) */
static code_t *cur_code = NULL;
static code_t *main_code = NULL;

/* Pointer to global env for SHARED variable access */
static env_t *program_global_env = NULL;

/* OPTION BASE setting */
static int option_base = 0;

/* DATA pool */
static value_t *data_pool = NULL;
static unsigned char *data_quoted = NULL;   /* each item: was it quoted */
static int data_pool_cap = 0;
static int data_pool_count = 0;
static int data_read_ptr = 0;

/* TYPE record definitions */
typedef struct {
    stmt_t *def;                /* its names */
    rec_shape_t *shape;         /* what a record of it holds */
} type_def_t;

static type_def_t *type_defs;
static int type_def_count = 0, type_def_cap = 0;

/* ON ERROR state */
static act_t *main_act;               /* the main program's activation, while it runs */
static int on_error_label_idx = -1;  /* -1 = no handler */
static int on_error_active = 0;      /* currently handling an error? */
static int on_error_err_code = 0;    /* ERR value */
static int on_error_err_line = 0;    /* ERL value */
int cur_basic_line = 0;              /* the running op's line number, for ERROR n */
static int on_error_resume_pc = 0;   /* PC to RESUME to */
static int on_error_resume_next_pc = 0; /* PC for RESUME NEXT */
static int resume_is_next = 0;       /* set by RESUME stmt for eval_program: 0=retry, 1=next, 2=label */
static char resume_label[64] = "";   /* target label for RESUME label */
static char return_label[64] = "";   /* target label for RETURN label */

/* How deep calls and expressions nest is the stack's to say: deeper than
 * STACK_LIMIT bytes below where the program started is Out of stack space,
 * before the stack's real end (16 MB: build.sh, compile-bas.sh) */
#define STACK_LIMIT (15 * 1024 * 1024)
static char *stack_base;

static int stack_exhausted(void) {
    char here;
    return stack_base && stack_base - &here > STACK_LIMIT;
}

/* TRACE mode: print line numbers as they execute */
int trace_enabled = 0;

/* PEEK/POKE simulated memory (64KB) */


/* Is this a real error (trappable by ON ERROR) or a flow-control signal? */
static int is_trappable_error(error_t err) {
    switch (err) {
    case ERR_NONE:
    case ERR_EXIT:
    case ERR_RUN:
    case ERR_CHAIN:
    case ERR_RESUME_LABEL:
    case ERR_BREAK:
    case ERR_EXIT_FOR:
    case ERR_EXIT_WHILE:
    case ERR_EXIT_DO:
    case ERR_EXIT_SUB:
    case ERR_EXIT_FUNCTION:
    case ERR_GOTO:
    case ERR_GOSUB:
    case ERR_RETURN:
    case ERR_ON_ERROR_GOTO:
        return 0;
    default:
        return 1;
    }
}

/* an error ON ERROR GOTO's handler takes (compiled code's too) */
int eval_trappable(error_t err) { return is_trappable_error(err); }

/* DEFTYPE letter-to-type map: 26 letters A-Z, default VAL_SINGLE */
static val_type_t deftype_map[26];

static val_type_t deftype_lookup(char first_letter) {
    if (first_letter >= 'A' && first_letter <= 'Z')
        return deftype_map[first_letter - 'A'];
    if (first_letter >= 'a' && first_letter <= 'z')
        return deftype_map[first_letter - 'a'];
    return VAL_SINGLE;
}

static void deftype_init(void) {
    for (int i = 0; i < 26; i++)
        deftype_map[i] = VAL_SINGLE;
    env_deftype_hook = deftype_lookup;
}

static val_type_t resolve_var_type(const char *name);

/* letter's type for names without a suffix: compiled code (s32-bc) sets
 * the program's as it starts */
/* DEFtype is the text's (QuickBASIC's): the parser wrote each name with
 * the suffix of the DEFtype in force where it stands, so a name with none
 * is a SINGLE wherever it runs, and DEFtype does nothing as it runs */
void eval_deftype(char letter, val_type_t t) {
    (void)letter; (void)t;
}

static void exec_deftype(const stmt_t *s) {
    (void)s;
}

/* A DIM's elements: its suffix's or AS type, else DEFtype's as it runs
 * (QuickBASIC: DEFINT A-Z: DIM A(10) is an INTEGER array) */
static val_type_t dim_type(const stmt_t *s) {
    return s->dim_stmt.typed ? s->dim_stmt.elem_type : resolve_var_type(s->dim_stmt.name);
}

/* the type READ or INPUT reads for its target: an array element its
 * array's (made yet or not), a variable its own -- with DEFtype, as the
 * statement runs (DEFSTR S: READ S reads a string, as QuickBASIC does);
 * a field its TYPE's for it (found with no subscript evaluated: they are
 * when it is stored) */
static int field_owner(env_t *env, const expr_t *e);
static int find_field_index(const type_def_t *td, const char *name);
static val_type_t target_type(env_t *env, const char *name, const expr_t *target) {
    if (target && target->type == EXPR_FIELD_ACCESS) {
        int ti = field_owner(env, target);
        int fi = ti >= 0 ? find_field_index(&type_defs[ti], target->field.field_name) : -1;
        if (fi >= 0) return type_defs[ti].shape->fields[fi].type;
        return VAL_STRING;              /* (the store says what is wrong) */
    }
    sb_array_t *arr = target ? array_find(name) : NULL;
    return arr ? arr->elem_type : resolve_var_type(name);
}

/* Resolve the effective type for a variable name.
   Explicit suffixes ($, %, #) take priority; bare names use deftype_map. */
static val_type_t resolve_var_type(const char *name) {
    int len = (int)strlen(name);
    if (len > 0) {
        char last = name[len - 1];
        if (last == '$') return VAL_STRING;
        if (last == '%') return VAL_INTEGER;
        if (last == '&') return VAL_LONG;
        if (last == '#') return VAL_DOUBLE;
    }
    return deftype_lookup(name[0]);
}

/* Find a TYPE definition by name */
static int find_type_def(const char *name) {
    for (int i = 0; i < type_def_count; i++) {
        if (strcmp(type_defs[i].def->type_def.name, name) == 0)
            return i;
    }
    return -1;
}

/* Find field index in a type def */
static int find_field_index(const type_def_t *td, const char *field) {
    for (int i = 0; i < td->shape->n; i++)
        if (strcmp(td->def->type_def.fields[i].name, field) == 0)
            return i;
    return -1;
}

/* the TYPE of the record that field e is of (no subscript evaluated), or -1 */
static int field_owner(env_t *env, const expr_t *e) {
    const expr_t *of = e->field.elem;
    const value_t *r = NULL;
    if (of && of->type == EXPR_FIELD_ACCESS) {
        int ti = field_owner(env, of);
        int fi = ti >= 0 ? find_field_index(&type_defs[ti], of->field.field_name) : -1;
        return fi >= 0 && type_defs[ti].shape->fields[fi].shape ? type_defs[ti].shape->fields[fi].shape->type_idx : -1;
    }
    if (of) {
        sb_array_t *arr = array_find(e->field.var_name);
        if (arr && arr->total > 0) r = &arr->data[0];
    } else
        r = env_lookup(env, e->field.var_name);
    return r && r->type == VAL_RECORD ? r->rval->type_idx : -1;
}

/* --- Lookup helpers --- */

/* The procedures by name: an open hash of their indices (+1; 0 is empty),
 * kept at most half full; and by a SUB's or FUNCTION's name without its
 * suffix (FUNCTION f% named f, as QuickBASIC lets it be), the same way */
static int *proc_hash = NULL, *proc_alias_hash = NULL;
static unsigned proc_hash_size = 0;     /* (a power of 2) */
static int proc_naliases;

static unsigned proc_bucket(const char *s) {
    unsigned h = 5381;
    while (*s) h = h * 33 + (unsigned char)*s++;
    return h & (proc_hash_size - 1);
}

static void proc_hash_add(int *hash, const char *name, int index) {
    unsigned b = proc_bucket(name);
    while (hash[b]) b = (b + 1) & (proc_hash_size - 1);
    hash[b] = index + 1;
}

static proc_entry_t *find_proc(const char *name) {
    if (!proc_count) return NULL;
    for (unsigned b = proc_bucket(name); proc_hash[b]; b = (b + 1) & (proc_hash_size - 1)) {
        proc_entry_t *p = PROC(proc_hash[b] - 1);
        if (strcmp(p->name, name) == 0) return p;
    }
    if (proc_naliases)
        for (unsigned b = proc_bucket(name); proc_alias_hash[b]; b = (b + 1) & (proc_hash_size - 1)) {
            char bare[64];
            proc_entry_t *p = PROC(proc_alias_hash[b] - 1);
            if (ast_name_bare(p->name, bare) && strcmp(bare, name) == 0) return p;
        }
    return NULL;
}

/* p's name without its suffix, where another has not that name */
static void proc_add_alias(proc_entry_t *p) {
    char bare[64];
    if ((p->def->type == STMT_FUNC_DEF || p->def->type == STMT_SUB_DEF) &&
        ast_name_bare(p->name, bare) && !find_proc(bare)) {
        proc_hash_add(proc_alias_hash, bare, p->index);
        proc_naliases++;
    }
}

static void proc_hash_clear(void) {
    proc_count = proc_naliases = 0;
    if (!proc_hash_size) return;
    memset(proc_hash, 0, proc_hash_size * sizeof *proc_hash);
    memset(proc_alias_hash, 0, proc_hash_size * sizeof *proc_alias_hash);
}

/* twice the buckets, and every procedure in them again */
static int proc_hash_grow(void) {
    unsigned size = proc_hash_size ? 2 * proc_hash_size : 2 * PROC_CHUNK;
    int *h = calloc(size, sizeof *h), *a = calloc(size, sizeof *a);
    int n = proc_count;
    if (!h || !a) { free(h); free(a); return 0; }
    free(proc_hash);
    free(proc_alias_hash);
    proc_hash = h;
    proc_alias_hash = a;
    proc_hash_size = size;
    proc_naliases = 0;
    for (proc_count = 0; proc_count < n; ) {
        proc_entry_t *p = PROC(proc_count);
        proc_hash_add(proc_hash, p->name, p->index);
        proc_count++;
        proc_add_alias(p);
    }
    return 1;
}

/* A SUB, FUNCTION or DEF FN into the table (the first of a name is the
 * one found) */
static error_t proc_register(const char *name, stmt_t *def) {
    if (proc_count == proc_room) {
        int k = proc_room / PROC_CHUNK;
        proc_entry_t **c = realloc(proc_chunks, (size_t)(k + 1) * sizeof *c);
        if (!c) return ERR_OUT_OF_MEMORY;
        proc_chunks = c;
        if (!(c[k] = calloc(PROC_CHUNK, sizeof **c))) return ERR_OUT_OF_MEMORY;
        proc_room += PROC_CHUNK;
    }
    if ((unsigned)proc_count >= proc_hash_size / 2 && !proc_hash_grow()) return ERR_OUT_OF_MEMORY;
    proc_entry_t *p = PROC(proc_count);
    memset(p, 0, sizeof *p);
    strncpy(p->name, name, 63);
    p->index = proc_count;
    p->def = def;
    proc_hash_add(proc_hash, p->name, p->index);
    proc_count++;
    proc_add_alias(p);
    return ERR_NONE;
}

static int find_label(const char *name) {
    return cur_code ? code_find_label(cur_code, name) : -1;
}

static error_t run_code(env_t *env, code_t *c, int is_main);
static error_t resolve_lvalue(env_t *env, expr_t *e, value_t **out);
static int data_number(const char *t, double *out);
static char run_label[64];
static int chain_is_run;
int eval_is_addr(const char *name);
static error_t eval_addr(env_t *env, expr_t *e, value_t *out);

/* A store: v made the type of the variable or element it goes into.
 * Every variable is created with its type (its suffix, DEFtype, DIM ...
 * AS), and so is every array element, so the slot's type is the rule. */
/* a fixed-length string (STRING * n): what it holds before anything is
 * stored, n CHR$(0)s, as QuickBASIC has it */
static value_t fixed_value(int n) {
    value_t v;
    v.type = VAL_STRING;
    v.sval = string_alloc(NULL, n > 0 ? n : 0);
    memset(v.sval->data, 0, n > 0 ? n : 0);
    return v;
}

/* v, a string, made what a STRING * n keeps of it: cut to n characters,
 * or padded to them with spaces */
static error_t fix_string(value_t *v, int n) {
    if (n <= 0 || v->type != VAL_STRING || v->sval->len == n) return ERR_NONE;
    sb_string_t *s = string_alloc(NULL, n);
    if (string_oom) return string_check();
    int keep = v->sval->len < n ? v->sval->len : n;
    memcpy(s->data, v->sval->data, keep);
    memset(s->data + keep, ' ', n - keep);
    string_unref(v->sval);
    v->sval = s;
    return ERR_NONE;
}

/* store v into a slot of fixed length n (0: an ordinary one) */
static error_t store_into(value_t *slot, const value_t *v);
static error_t store_fixed(value_t *slot, const value_t *v, int n) {
    value_t c;
    error_t err;
    if (n <= 0 || v->type != VAL_STRING) return store_into(slot, v);
    c = val_copy(v);
    err = fix_string(&c, n);
    if (err == ERR_NONE) err = store_into(slot, &c);
    val_clear(&c);
    return err;
}

/* a new record of the shape given, each field 0 or empty -- a record in
 * it made too */
sb_record_t *eval_record_make(const rec_shape_t *sh) {
    sb_record_t *rec = record_alloc(sh->type_idx, sh->n);
    for (int i = 0; i < rec->nfields; i++) {
        const rec_field_t *f = &sh->fields[i];
        if (f->type == VAL_RECORD) {
            sb_record_t *in = eval_record_make(f->shape);
            rec->fields[i].type = VAL_RECORD;
            rec->fields[i].rval = in;
        } else
            rec->fields[i] = f->type == VAL_STRING && f->len ? fixed_value(f->len) : val_default(f->type);
    }
    return rec;
}

/* a record stored is copied, field by field, into the record the slot
 * holds (QuickBASIC: b = a copies; b keeps its own storage, so a SUB
 * given b by reference sees the new fields) -- of the same TYPE only */
static error_t record_store(value_t *slot, const value_t *v) {
    sb_record_t *d, *r;
    if (slot->type != VAL_RECORD || v->type != VAL_RECORD)
        return ERR_TYPE_MISMATCH;
    d = slot->rval;
    r = v->rval;
    if (d == r) return ERR_NONE;
    if (d->type_idx != r->type_idx || d->nfields != r->nfields)
        return ERR_TYPE_MISMATCH;
    for (int i = 0; i < r->nfields; i++)
        if (r->fields[i].type == VAL_RECORD) EVAL_CHECK(record_store(&d->fields[i], &r->fields[i]));
        else val_assign(&d->fields[i], &r->fields[i]);
    return ERR_NONE;
}

/* the elements of array name not yet records made records of shape sh
 * (a DIM AS a TYPE: each time it runs, so a static array, made before
 * the run, gets its records when its DIM is met, and REDIM PRESERVE's
 * new elements theirs) -- for compiled code too, whose TYPEs are its own */
error_t eval_array_records(const char *name, const rec_shape_t *sh) {
    sb_array_t *arr = array_find(name);
    if (!arr) return ERR_INTERNAL;
    arr->elem_type = VAL_RECORD;
    for (int i = 0; i < arr->total; i++) {
        if (arr->data[i].type == VAL_RECORD) continue;
        sb_record_t *rec = eval_record_make(sh);
        val_clear(&arr->data[i]);
        arr->data[i].type = VAL_RECORD;
        arr->data[i].rval = rec;
    }
    if (string_oom) array_remove(name);
    return STRING_CHECK();
}

static error_t field_slot(env_t *env, const char *var, const char *field,
                          expr_t *elem, value_t **out, val_type_t *ftype, int *flen, value_t **recp);

/* array name a STRING * n's: each element not yet n characters (one new
 * to the DIM, or REDIM PRESERVE) made n CHR$(0)s -- for compiled code too */
error_t eval_array_fixed(const char *name, int n) {
    sb_array_t *arr = array_find(name);
    if (!arr) return ERR_INTERNAL;
    arr->fixlen = n;
    for (int i = 0; i < arr->total; i++) {
        if (arr->data[i].type == VAL_STRING && arr->data[i].sval->len == n) continue;
        val_clear(&arr->data[i]);
        arr->data[i] = fixed_value(n);
    }
    if (string_oom) array_remove(name);
    return STRING_CHECK();
}

/* for compiled code (s32-bc): the same records and fixed-length strings */
error_t eval_record_copy(value_t *dst, const value_t *src) { return record_store(dst, src); }
error_t eval_fix_string(value_t *v, int n) { return fix_string(v, n); }
value_t eval_fixed_value(int n) { return fixed_value(n); }
error_t eval_store_fixed(value_t *slot, const value_t *v, int n) { return store_fixed(slot, v, n); }

static error_t store_into(value_t *slot, const value_t *v) {
    value_t c;
    error_t err;
    if (!slot) return ERR_OUT_OF_MEMORY;
    if (slot->type == VAL_RECORD || v->type == VAL_RECORD)
        return record_store(slot, v);
    /* the common cases, a number into its own kind of slot */
    if (slot->type == v->type) {
        if (VAL_IS_INT(v->type) || v->type == VAL_DOUBLE) {
            if (v->type == VAL_DOUBLE && !(fabs(v->dval) <= 1.7976931348623157e308))
                return ERR_OVERFLOW;
            *slot = *v;
            return ERR_NONE;
        }
        if (v->type == VAL_SINGLE && fabs(v->dval) <= 3.4028234663852886e38) {
            slot->dval = single_round(v->dval);
            return ERR_NONE;
        }
    }
    c = val_copy(v);
    err = val_coerce(&c, slot->type);
    if (err != ERR_NONE) { val_clear(&c); return err; }
    val_clear(slot);
    *slot = c;
    return ERR_NONE;
}

/* READ's and INPUT's store: to the variable, or to the array element the
 * target expression names */
static int lvalue_fixlen(env_t *env, expr_t *e);
static error_t store_target(env_t *env, expr_t *target, const char *name, value_t *v) {
    value_t *slot;
    if (!target)
        return store_fixed(env_get(env, name), v, env_fixlen(env, name));
    EVAL_CHECK(resolve_lvalue(env, target, &slot));
    return store_fixed(slot, v, lvalue_fixlen(env, target));
}

static int find_label_data_offset(const char *name) {
    for (int i = 0; i < label_count; i++) {
        if (strcmp(label_table[i].name, name) == 0)
            return label_table[i].data_offset;
    }
    return -1;
}

/* An array used before any DIM: GW-BASIC, QuickBASIC and ECMA-55 give
 * it subscripts up to 10 in each of its dimensions.  A name that is a
 * function (built in, or FN...) is never one. */
static sb_array_t *array_implicit(const char *name, int ndims) {
    int sizes[MAX_ARRAY_DIMS];
    if (ndims < 1 || ndims > MAX_ARRAY_DIMS) return NULL;
    if (strncmp(name, "FN", 2) == 0 || builtin_exists(name) ||
        strcmp(name, "LBOUND") == 0 || strcmp(name, "UBOUND") == 0 ||
        strcmp(name, "JOIN$") == 0 ||
        strcmp(name, "ERR") == 0 || strcmp(name, "ERL") == 0)
        return NULL;
    int lb[MAX_ARRAY_DIMS];
    for (int i = 0; i < ndims; i++) {
        sizes[i] = 11 - option_base;
        lb[i] = option_base;
    }
    if (array_dim(name, resolve_var_type(name), sizes, ndims, lb) != ERR_NONE)
        return NULL;
    sb_array_t *arr = array_find(name);
    if (arr) arr->fixed = 1;            /* (QuickBASIC: a static array, ERASE or CLEAR only zeroes it) */
    return arr;
}

/* the value of arr(subscripts), e being the call expression (arr NULL:
 * one ERASE took away -- out of range, its subscripts evaluated first) */
static error_t array_elem_read(env_t *env, expr_t *e, sb_array_t *arr, value_t *out) {
    int indices[MAX_ARRAY_DIMS];
    if (arr ? e->call.nargs != arr->ndims : e->call.nargs > MAX_ARRAY_DIMS)
        return ERR_WRONG_DIMS;
    for (int i = 0; i < e->call.nargs; i++) {
        value_t iv;
        error_t err = eval_expr(env, e->call.args[i], &iv);
        if (err != ERR_NONE) return err;
        err = val_to_integer(&iv, &indices[i]);
        val_clear(&iv);
        if (err != ERR_NONE) return err;
    }
    if (!arr) return ERR_SUBSCRIPT_OUT_OF_RANGE;
    value_t *elem;
    EVAL_CHECK(array_get(e->call.name, indices, e->call.nargs, &elem));
    *out = val_copy(elem);
    return ERR_NONE;
}

/* DEF FN: its body evaluated with its parameters bound in a scope of
 * their own (typed by their names), the result made the type of the
 * function's name.  Its other names are the main program's -- not the
 * parameters of a DEF FN whose expression this call is in (one that a
 * procedure uses is a FUNCTION by now: the parser's def_fn_spread) */
static error_t call_def_fn(env_t *env, stmt_t *def, expr_t **args, int nargs, value_t *out) {
    error_t err = ERR_NONE;
    if (nargs != def->def_fn.nparams)
        return ERR_ARG_COUNT;
    env_t *fn_env = env_create_sized(env_root(env), 8);
    if (!fn_env) return ERR_OUT_OF_MEMORY;
    for (int i = 0; i < nargs && err == ERR_NONE; i++) {
        value_t av, d = val_default(def->def_fn.param_types[i]);
        err = eval_expr(env, args[i], &av);
        if (err != ERR_NONE) break;
        env_set(fn_env, def->def_fn.params[i], &d);
        val_clear(&d);
        err = store_into(env_get(fn_env, def->def_fn.params[i]), &av);
        val_clear(&av);
    }
    if (err == ERR_NONE)
        err = eval_expr(fn_env, def->def_fn.body, out);
    env_destroy(fn_env);
    if (err == ERR_NONE) {
        /* (FNname's type is name's: DEFSTR S makes FNS a string, as in
         * QuickBASIC, and DEFINT F leaves it be) */
        err = val_coerce(out, resolve_var_type(def->def_fn.name + 2));
        if (err != ERR_NONE) val_clear(out);
    }
    return err;
}

/* name is a DEF FN its DEF has defined (s32-sbc inlines the body; the
 * answer holds until array_generation moves) */
int eval_def_fn_defined(const char *name) {
    proc_entry_t *p = find_proc(name);
    return p && p->def->type == STMT_DEF_FN;
}

/* SUBs and FUNCTIONs a compiled program has as C (s32-sbc), by name */
struct compiled_proc {
    const char *name;
    main_fn_t fn;
    int nops;
};

static compiled_proc_t *compiled_procs;
static int ncompiled_procs;

void eval_compiled_proc(const char *name, main_fn_t fn, int nops) {
    compiled_proc_t *t = realloc(compiled_procs, (ncompiled_procs + 1) * sizeof(*t));
    if (!t) return;                     /* it is then interpreted */
    compiled_procs = t;
    t[ncompiled_procs].name = name;
    t[ncompiled_procs].fn = fn;
    t[ncompiled_procs].nops = nops;
    ncompiled_procs++;
}

static const compiled_proc_t *find_compiled(const char *name) {
    for (int i = 0; i < ncompiled_procs; i++)
        if (strcmp(compiled_procs[i].name, name) == 0)
            return &compiled_procs[i];
    return NULL;
}

/* --- User-defined procedure call --- */

/* the main program's DIM SHARED names, an array's as NAME() (scan) --
 * and its CONSTs, which every procedure sees too */
static char (*dim_shared)[68];
static int ndim_shared, cap_dim_shared;

static void dim_shared_add(const char *name, int is_array) {
    if (ndim_shared == cap_dim_shared) {
        int cap = cap_dim_shared ? cap_dim_shared * 2 : 16;
        void *t = realloc(dim_shared, (size_t)cap * sizeof(*dim_shared));
        if (!t) return;
        dim_shared = t;
        cap_dim_shared = cap;
    }
    snprintf(dim_shared[ndim_shared++], sizeof dim_shared[0], "%s%s", name, is_array ? "()" : "");
}

/* a SHARED or STATIC list's entry for an array: NAME() (the parser's) */
static int is_array_entry(const char *e) {
    size_t n = strlen(e);
    return n > 2 && e[n - 2] == '(' && e[n - 1] == ')';
}

static int names_array(const char *e, const char *name) {
    size_t n = strlen(name);
    return is_array_entry(e) && strlen(e) == n + 2 && strncmp(e, name, n) == 0;
}

/* how proc's activation scopes array name (array.c): its STATIC, the main
 * program's (SHARED, DIM SHARED), else the activation's own */
static int proc_array_mode(const char *name, void *ctx) {
    proc_entry_t *p = ctx;
    for (int i = 0; i < p->nstatic; i++)
        if (names_array(p->static_names[i], name)) return ARRAY_STATIC;
    for (int i = 0; i < p->nshared; i++)
        if (names_array(p->shared_names[i], name)) return ARRAY_MODULE;
    for (int i = 0; i < ndim_shared; i++)
        if (names_array(dim_shared[i], name)) return ARRAY_MODULE;
    return ARRAY_LOCAL;
}

/* STATIC name AS type in procedure def's body: the type, else -1 */
static int static_astype(const stmt_t *def, const char *name) {
    for (const stmt_t *s = def->proc_def.body; s; s = s->next)
        if (s->type == STMT_STATIC)
            for (int i = 0; i < s->shared.nvars; i++)
                if (s->shared.astype[i] && strcmp(s->shared.varnames[i], name) == 0)
                    return s->shared.astype[i] - 1;
    return -1;
}

/* a DIM is a declaration: its variable is there, its type, record or
 * length its own, before the DIM is reached (QBasic), or if it never is */
typedef struct { env_t *env; error_t err; int in_proc; } declare_t;

static void declare_stmt(stmt_t *s, void *ctx) {
    declare_t *d = ctx;
    if (d->err != ERR_NONE) return;
    if (s->type == STMT_DIM_AS_TYPE || (s->type == STMT_DIM_SCALAR && s->dim_scalar.typed) ||
        (s->type == STMT_DIM && !d->in_proc && s->dim_stmt.is_static &&
         (s->dim_stmt.rec_type[0] || s->dim_stmt.fixlen)))
        if ((d->err = eval_stmt(d->env, s)) != ERR_NONE && !error_at) error_at = s->line;
}

static error_t declare_vars(env_t *env, stmt_t *list, int in_proc) {
    declare_t d = { env, ERR_NONE, in_proc };
    stmts_walk(list, declare_stmt, &d);
    return d.err;
}

static void block_dim(stmt_t *s, void *ctx) {
    if (s->type == STMT_DIM_AS_TYPE || s->type == STMT_DIM_SCALAR) ++*(int *)ctx;
}

/* the first call's work for every call: lower the body, collect its
 * SHARED and STATIC names, find its C */
static error_t proc_prepare(proc_entry_t *proc) {
    stmt_t *def = proc->def;
    error_t err = ERR_NONE;
    if (proc->prepared) return ERR_NONE;
    if (!proc->code)
        proc->code = lower_stmts(def->proc_def.body, &err);
    if (err != ERR_NONE) return err;
    for (int pass = 0; pass < 2; pass++) {
        stmt_type_t kind = pass ? STMT_STATIC : STMT_SHARED;
        int n = 0;
        for (stmt_t *s = def->proc_def.body; s; s = s->next)
            if (s->type == kind) n += s->shared.nvars;
        const char **names = n ? malloc(n * sizeof(char *)) : NULL;
        if (n && !names) return ERR_OUT_OF_MEMORY;
        n = 0;
        for (stmt_t *s = def->proc_def.body; s; s = s->next)
            if (s->type == kind)
                for (int i = 0; i < s->shared.nvars; i++)
                    names[n++] = s->shared.varnames[i];
        if (pass) { proc->static_names = names; proc->nstatic = n; }
        else { proc->shared_names = names; proc->nshared = n; }
    }
    {
        int n = 0;
        stmts_walk(def->proc_def.body, block_dim, &n);
        for (stmt_t *s = def->proc_def.body; s; s = s->next)
            if (s->type == STMT_DIM_AS_TYPE || s->type == STMT_DIM_SCALAR) n--;
        proc->block_dims = n;
    }
    proc->compiled = find_compiled(def->proc_def.name);
    if (proc->compiled && proc->compiled->nops != proc->code->nops)
        return ERR_INTERNAL;            /* not the ops its C was written from */
    proc->prepared = 1;
    return ERR_NONE;
}

/* An argument passed by reference, as QBasic passes it: a variable's
 * value, or a record variable's numeric field, is linked to the
 * parameter; an array's element, an element's field and a STRING * n are
 * copied in, and back when the call returns, the last argument first (an
 * array may be REDIMmed meanwhile: copied back only where it still is) */
typedef struct {
    value_t *ref;               /* a variable's value, or a field's */
    value_t *back;              /* where a field's or a STRING * n's value goes back */
    value_t hold;               /* a field's record, held for the call */
    const char *arr;            /* an element's array, by name ... */
    int nidx, idx[MAX_ARRAY_DIMS];
    int fixlen;                 /* back's n, a STRING * n */
    int is_array;               /* a whole array, name(), for an array parameter: */
    char akey[ARRAY_KEY_MAX];   /* its key (array_ref_key) */
} arg_ref_t;

/* A parameter's type: its AS, or its name's -- under DEF*, as the
 * variable will be made (the parser knew suffixes, not DEF*) */
static val_type_t param_type(const stmt_t *def, int i) {
    const char *name = def->proc_def.params[i];
    size_t n = strlen(name);
    val_type_t t = def->proc_def.param_types[i];
    int suffixed = n && strchr("%&!#$", name[n - 1]);
    if (i < 16 && def->proc_def.param_recs && def->proc_def.param_recs[i][0])
        return VAL_RECORD;                  /* (x AS a TYPE: a record, by reference) */
    if (!suffixed && t == VAL_SINGLE)       /* no AS (or AS SINGLE) */
        return resolve_var_type(name);
    return t;
}

static void refs_clear(arg_ref_t *refs, int n) {
    for (int i = 0; refs && i < n; i++) val_clear(&refs[i].hold);
}

/* STATIC name's DIM, or its AS: the statement, NULL if it has none */
typedef struct { const char *name; stmt_t *dim; } static_dim_t;

static void static_dim_is(stmt_t *s, void *ctx) {
    static_dim_t *d = ctx;
    if (s->type == STMT_DIM_SCALAR && !d->dim && strcmp(s->dim_scalar.name, d->name) == 0) d->dim = s;
}

/* A call, its arguments evaluated (and taken: they are cleared); refs,
 * if not NULL, says which are passed by reference (a by-value one is
 * converted to its parameter's type) */
static error_t call_proc_values(proc_entry_t *proc, value_t *arg_vals, arg_ref_t *refs,
                                int nargs, value_t *out) {
    stmt_t *def = proc->def;
    int is_function = (def->type == STMT_FUNC_DEF);
    error_t err = proc_prepare(proc);
    if (err != ERR_NONE) {
        for (int i = 0; i < nargs; i++) val_clear(&arg_vals[i]);
        refs_clear(refs, nargs);
        return err;
    }

    env_t *local = env_create_sized(NULL, 16);
    if (!local) {
        for (int i = 0; i < nargs; i++) val_clear(&arg_vals[i]);
        refs_clear(refs, nargs);
        return ERR_OUT_OF_MEMORY;
    }

    for (int i = 0; i < nargs; i++) {
        const char *pname = def->proc_def.params[i];
        if (refs && refs[i].is_array) continue;     /* (an array: aliased below) */
        if (refs && refs[i].ref) {
            env_link(local, pname, refs[i].ref, 0);
            continue;
        }
        if (!(refs && (refs[i].arr || refs[i].back))) {
            /* by value: the parameter's type */
            err = val_coerce(&arg_vals[i], param_type(def, i));
            if (err != ERR_NONE) {
                for (int j = i; j < nargs; j++) val_clear(&arg_vals[j]);
                refs_clear(refs, nargs);
                env_destroy(local);
                return err;
            }
        }
        /* a parameter named twice is the parser's to refuse; the first
         * is bound as env_set did */
        int dup = 0;
        for (int j = 0; j < i; j++)
            if (strcmp(def->proc_def.params[j], pname) == 0) dup = 1;
        if (dup) env_set(local, pname, &arg_vals[i]);
        else env_bind(local, pname, &arg_vals[i]);
        val_clear(&arg_vals[i]);
    }

    /* FUNCTION f%'s value is f's too (QuickBASIC: f = 1 in it sets it) */
    if (is_function) {
        char bare[64];
        if (ast_name_bare(def->proc_def.name, bare) && !env_has_local(local, bare)) {
            value_t *rv = env_get(local, def->proc_def.name);
            if (rv) env_link(local, bare, rv, 0);
        }
    }

    /* SHARED variables: the global ones, linked */
    for (int i = 0; i < proc->nshared; i++) {
        if (is_array_entry(proc->shared_names[i])) continue;    /* (A(): array.c's) */
        var_entry_t *ge = env_entry(program_global_env, proc->shared_names[i]);
        if (ge) env_link(local, proc->shared_names[i], ge->link ? ge->link : &ge->value, ge->fixlen);
    }
    /* DIM SHARED's variables: the main program's, everywhere -- but a
     * parameter of the name is the parameter */
    for (int i = 0; i < ndim_shared; i++) {
        if (is_array_entry(dim_shared[i]) || env_lookup(local, dim_shared[i])) continue;
        var_entry_t *ge = env_entry(program_global_env, dim_shared[i]);
        if (ge) env_link(local, dim_shared[i], ge->link ? ge->link : &ge->value, ge->fixlen);
    }

    /* STATIC variables: linked to the procedure's persistent env */
    if (proc->nstatic > 0) {
        if (!proc->static_env)
            proc->static_env = env_create(NULL);
        for (int i = 0; i < proc->nstatic; i++) {
            /* env_get auto-creates with default on first access */
            if (is_array_entry(proc->static_names[i])) continue;
            int fresh = !env_lookup(proc->static_env, proc->static_names[i]);
            var_entry_t *se = env_entry(proc->static_env, proc->static_names[i]);
            if (se && fresh) {          /* STATIC x AS type: made that type */
                int t = static_astype(def, proc->static_names[i]);
                static_dim_t sd = { proc->static_names[i], NULL };
                stmts_walk(def->proc_def.body, static_dim_is, &sd);
                if (sd.dim && sd.dim->dim_scalar.typed) t = sd.dim->dim_scalar.scalar_type;
                if (t >= 0) { val_clear(&se->value); se->value = val_default((val_type_t)t); }
                if (sd.dim && sd.dim->dim_scalar.fixlen) {
                    val_clear(&se->value);
                    se->value = fixed_value(sd.dim->dim_scalar.fixlen);
                    se->fixlen = sd.dim->dim_scalar.fixlen;
                }
            }
            if (se) env_link(local, proc->static_names[i], se->link ? se->link : &se->value, se->fixlen);
        }
    }

    /* its arrays its own, but those it SHAREs or STATICs, or DIM SHARED */
    err = array_scope_push(proc->index, proc_array_mode, proc);
    if (err != ERR_NONE) { refs_clear(refs, nargs); env_destroy(local); return err; }
    for (int i = 0; refs && i < nargs && err == ERR_NONE; i++)   /* array parameters: the callers' */
        if (refs[i].is_array) err = array_scope_alias(def->proc_def.params[i], refs[i].akey);
    if (err != ERR_NONE) { refs_clear(refs, nargs); array_scope_pop(); env_destroy(local); return err; }
    if (proc->block_dims) err = declare_vars(local, def->proc_def.body, 1);
    if (err != ERR_NONE) ;
    else if (proc->compiled)
        err = proc->compiled->fn(local, proc->code);
    else
        err = run_code(local, proc->code, 0);
    array_scope_pop();

    if (err == ERR_EXIT_SUB && !is_function) err = ERR_NONE;
    if (err == ERR_EXIT_FUNCTION && is_function) err = ERR_NONE;

    if (is_function && out) {
        if (err == ERR_NONE) {
            value_t *retval = env_get(local, def->proc_def.name);
            if (retval)
                *out = val_copy(retval);
            else
                *out = val_default(def->proc_def.return_type);
        }
    }

    /* what was copied in: the values back, the last argument's first (and
     * a fixed-length string's cut or padded to its length) */
    for (int i = nargs; refs && --i >= 0; ) {
        if (refs[i].back) {
            value_t *bv = env_lookup(local, def->proc_def.params[i]);
            error_t e2 = bv ? store_fixed(refs[i].back, bv, refs[i].fixlen) : ERR_NONE;
            if (err == ERR_NONE) err = e2;
        }
        if (!refs[i].arr) continue;
        value_t *pv = env_lookup(local, def->proc_def.params[i]), *slot;
        sb_array_t *arr = array_find(refs[i].arr);
        if (pv && arr && arr->ndims == refs[i].nidx &&
            array_get(refs[i].arr, (int *)refs[i].idx, refs[i].nidx, &slot) == ERR_NONE) {
            error_t e2 = store_fixed(slot, pv, arr->fixlen);
            if (err == ERR_NONE) err = e2;
        }
    }

    refs_clear(refs, nargs);
    env_destroy(local);
    return err;
}

/* How argument e is passed to a parameter of type pt: by reference (a
 * variable, an array element, a record's field, not in parentheses -- *r filled, an
 * element's value in *v) or by value (*r empty, nothing evaluated) */
static error_t arg_by_ref(env_t *env, expr_t *e, val_type_t pt, arg_ref_t *r, value_t *v) {
    memset(r, 0, sizeof(*r));
    if (e->paren) return ERR_NONE;
    if (e->type == EXPR_VARIABLE) {
        const char *name = e->var.name;
        value_t *slot;
        if (env_is_const(env, name)) return ERR_NONE;   /* (a value: nothing may change a CONST) */
        slot = eval_var_slot(env, name);
        if (!slot) {
            /* not a variable yet: a builtin's name, an FN or ERR/ERL is
             * a value; anything else becomes the variable */
            if (strcmp(name, "ERR") == 0 || strcmp(name, "ERL") == 0 ||
                strncmp(name, "FN", 2) == 0 || builtin_bare(name) || eval_is_function0(name))
                return ERR_NONE;
            slot = env_get(env, name);
            if (!slot) return ERR_OUT_OF_MEMORY;
        }
        if (slot->type != pt) return ERR_PARAM_MISMATCH;
        if (pt == VAL_STRING && (r->fixlen = env_fixlen(env, name))) {
            r->back = slot;
            *v = val_copy(slot);
        } else
            r->ref = slot;
        return ERR_NONE;
    }
    if (e->type == EXPR_FIELD_ACCESS) {
        value_t *f, *rec;
        val_type_t ft;
        EVAL_CHECK(field_slot(env, e->field.var_name, e->field.field_name, e->field.elem, &f, &ft, &r->fixlen, &rec));
        if (ft != pt) return ERR_PARAM_MISMATCH;
        r->hold = val_copy(rec);
        if (!expr_field_root(e) && !r->fixlen) { r->ref = f; return ERR_NONE; }
        r->back = f;
        *v = val_copy(f);
        return ERR_NONE;
    }
    if (e->type == EXPR_CALL) {
        sb_array_t *arr = eval_call_array(e->call.name);
        value_t *elem;
        if (!arr) return ERR_NONE;
        if (e->call.nargs != arr->ndims) return ERR_WRONG_DIMS;
        for (int i = 0; i < e->call.nargs; i++) {
            value_t iv;
            EVAL_CHECK(eval_expr(env, e->call.args[i], &iv));
            error_t err = val_to_integer(&iv, &r->idx[i]);
            val_clear(&iv);
            if (err != ERR_NONE) return err;
        }
        EVAL_CHECK(array_get(e->call.name, r->idx, e->call.nargs, &elem));
        if (elem->type != pt) return ERR_PARAM_MISMATCH;
        r->arr = e->call.name;
        r->nidx = e->call.nargs;
        *v = val_copy(elem);
        return ERR_NONE;
    }
    return ERR_NONE;
}

/* name is a FUNCTION of no parameters: named alone, it is called */
int eval_is_function0(const char *name) {
    proc_entry_t *fp = find_proc(name);
    return fp && fp->def->type == STMT_FUNC_DEF && fp->def->proc_def.nparams == 0;
}

/* an array parameter's argument: an array named with no subscripts,
 * name() (QuickBASIC: "Parameter type mismatch" else), of the
 * parameter's type; its key, for the callee's scope */
static error_t eval_array_arg(expr_t *e, val_type_t pt, arg_ref_t *r) {
    sb_array_t *arr;
    memset(r, 0, sizeof(*r));
    if (e->type != EXPR_CALL || e->call.nargs != 0 || e->paren) return ERR_PARAM_MISMATCH;
    arr = array_find(e->call.name);
    if (arr && arr->elem_type != pt) return ERR_PARAM_MISMATCH;
    r->is_array = 1;
    array_ref_key(e->call.name, r->akey, sizeof r->akey);
    return ERR_NONE;
}

static error_t call_proc(env_t *caller_env, proc_entry_t *proc,
                          expr_t **arg_exprs, int nargs, value_t *out) {
    stmt_t *def = proc->def;

    if (nargs != def->proc_def.nparams)
        return ERR_ARG_COUNT;

    /* sized to the call: a recursion's frames are these (the depth limit
     * must come before the stack's end) */
    if (nargs > 16) return ERR_ARG_COUNT;
    value_t arg_vals[nargs ? nargs : 1];
    arg_ref_t refs[nargs ? nargs : 1];
    for (int i = 0; i < nargs; i++) {
        error_t err;
        arg_vals[i] = val_integer(0);
        if (i < 16 && (def->proc_def.param_arrays >> i & 1)) {     /* name(): an array */
            err = eval_array_arg(arg_exprs[i], param_type(def, i), &refs[i]);
            if (err != ERR_NONE) {
                for (int j = 0; j <= i; j++) val_clear(&arg_vals[j]);
                refs_clear(refs, i + 1);
                return err;
            }
            continue;
        }
        err = arg_by_ref(caller_env, arg_exprs[i], param_type(def, i), &refs[i], &arg_vals[i]);
        if (err == ERR_NONE && !refs[i].ref && !refs[i].arr && !refs[i].back)
            err = eval_expr(caller_env, arg_exprs[i], &arg_vals[i]);
        if (err != ERR_NONE) {
            for (int j = 0; j <= i; j++) val_clear(&arg_vals[j]);
            refs_clear(refs, i + 1);
            return err;
        }
    }
    return call_proc_values(proc, arg_vals, refs, nargs, out);
}

/* A variable argument of compiled code: its value if it is passed by
 * reference (as arg_by_ref decides), NULL if by value */
value_t *eval_arg_ref(env_t *env, const char *name) {
    value_t *slot;
    if (env_is_const(env, name)) return NULL;   /* (as arg_by_ref) */
    slot = eval_var_slot(env, name);
    if (slot) return slot;
    if (strcmp(name, "ERR") == 0 || strcmp(name, "ERL") == 0 ||
        strncmp(name, "FN", 2) == 0 || builtin_bare(name) || eval_is_function0(name))
        return NULL;
    return env_get(env, name);
}

/* Compiled code's check of argument i passed by reference, made when
 * the interpreter makes it: as the argument is reached, before the next
 * one is evaluated */
error_t eval_arg_check(const char *name, void **cache, int i, const value_t *ref) {
    proc_entry_t *proc = *cache;
    if (!proc) {
        proc = find_proc(name);
        if (!proc || (proc->def->type != STMT_FUNC_DEF && proc->def->type != STMT_SUB_DEF))
            return proc ? ERR_INTERNAL : ERR_UNDEFINED_PROC;
        *cache = proc;
    }
    if (i < proc->def->proc_def.nparams &&
        ((i < 16 && (proc->def->proc_def.param_arrays >> i & 1)) || ref->type != param_type(proc->def, i)))
        return ERR_PARAM_MISMATCH;
    return ERR_NONE;
}

/* A FUNCTION's call (or a SUB's, out NULL) from compiled code, its
 * arguments evaluated by it; *cache keeps the procedure found */
error_t eval_call_proc(const char *name, void **cache, value_t *args, value_t **vrefs,
                       int nargs, value_t *out) {
    proc_entry_t *proc = *cache;
    if (!proc) {
        proc = find_proc(name);
        if (!proc || (proc->def->type != STMT_FUNC_DEF && proc->def->type != STMT_SUB_DEF)) {
            for (int i = 0; i < nargs; i++) val_clear(&args[i]);
            return proc ? ERR_INTERNAL : ERR_UNDEFINED_PROC;
        }
        *cache = proc;
    }
    if (nargs != proc->def->proc_def.nparams) {
        for (int i = 0; i < nargs; i++) val_clear(&args[i]);
        return ERR_ARG_COUNT;
    }
    if (out && proc->def->type == STMT_SUB_DEF) {
        for (int i = 0; i < nargs; i++) val_clear(&args[i]);
        return ERR_INTERNAL;
    }
    if (nargs > 16) return ERR_ARG_COUNT;
    arg_ref_t refs[nargs ? nargs : 1];
    for (int i = 0; i < nargs; i++) {
        memset(&refs[i], 0, sizeof(refs[i]));
        if (proc->def->proc_def.param_arrays >> i & 1) {    /* (name() is the interpreter's: this is none) */
            for (int j = 0; j < nargs; j++) val_clear(&args[j]);
            return ERR_PARAM_MISMATCH;
        }
        if (vrefs && vrefs[i]) {
            if (vrefs[i]->type != param_type(proc->def, i)) {
                for (int j = 0; j < nargs; j++) val_clear(&args[j]);
                return ERR_PARAM_MISMATCH;
            }
            refs[i].ref = vrefs[i];
        }
    }
    if (!out && proc->def->type == STMT_FUNC_DEF) {
        /* CALL of a FUNCTION: its value dropped */
        value_t r;
        error_t err = call_proc_values(proc, args, refs, nargs, &r);
        if (err == ERR_NONE) val_clear(&r);
        return err;
    }
    return call_proc_values(proc, args, refs, nargs, out);
}

/* --- Expression evaluation --- */

static error_t eval_expr_impl(env_t *env, expr_t *e, value_t *out);

error_t eval_expr(env_t *env, expr_t *e, value_t *out) {
    if (stack_exhausted()) return ERR_STACK_OVERFLOW;
    return eval_expr_impl(env, e, out);
}

static inline __attribute__((always_inline)) error_t eval_variable_impl(env_t *env, const char *name, value_t *out) {
    /* ERR and ERL pseudo-variables */
    if (strcmp(name, "ERR") == 0) {
        *out = val_integer(on_error_err_code);
        return ERR_NONE;
    }
    if (strcmp(name, "ERL") == 0) {
        *out = val_integer(on_error_err_line);
        return ERR_NONE;
    }
    /* Bare niladic builtins, the GW way (k$ = INKEY$, t = TIMER):
       only when no variable of that name exists; any builtin
       error falls through to the plain-variable path */
    value_t *found = env_lookup(env, name);
    if (found) {
        *out = val_copy(found);
        return ERR_NONE;
    }
    /* a FUNCTION of no parameters, named alone, is called (QuickBASIC) */
    {
        proc_entry_t *fp = find_proc(name);
        if (fp && fp->def->type == STMT_FUNC_DEF && fp->def->proc_def.nparams == 0)
            return call_proc(env, fp, NULL, 0, out);
    }
    if (builtin_exists(name)) {
        if (builtin_call(name, NULL, 0, out) == ERR_NONE)
            return ERR_NONE;
    }
    /* DEF FNM = 123: FNM, no parentheses, calls it */
    if (strncmp(name, "FN", 2) == 0) {
        proc_entry_t *fp = find_proc(name);
        if (fp && fp->def->type == STMT_DEF_FN)
            return call_def_fn(env, fp->def, NULL, 0, out);
        if (!fp) return ERR_FUNC_NOT_DEFINED;
    }
    value_t *v = env_get(env, name);
    if (!v) return ERR_OUT_OF_MEMORY;
    *out = val_copy(v);
    return ERR_NONE;
}

error_t eval_variable(env_t *env, const char *name, value_t *out) {
    return eval_variable_impl(env, name, out);
}

/* The value eval_variable reads when it reads the variable itself (it
 * exists; not ERR or ERL), else NULL */
value_t *eval_var_slot(env_t *env, const char *name) {
    if (strcmp(name, "ERR") == 0 || strcmp(name, "ERL") == 0)
        return NULL;
    return env_lookup(env, name);
}

/* The value X = e stores into, after eval_assign_check passed: NULL
 * when it is not one to keep (a CONST), or not one to store into as it
 * is (a STRING * n: eval_assign_store cuts or pads) */
value_t *eval_assign_slot(env_t *env, const char *name) {
    if (env_is_const(env, name) || env_fixlen(env, name))
        return NULL;
    return env_get(env, name);
}

error_t eval_store(value_t *slot, const value_t *v) {
    return store_into(slot, v);
}

static inline __attribute__((always_inline)) error_t eval_unary_in(unaryop_t op, value_t *operand, value_t *out) {
    error_t err;
    if (op == OP_NEG) {
        err = val_neg(operand, out);
    } else {
        err = val_not(operand, out);
    }
    return err;
}

/* a string variable QBasic concatenates by reference: one of the
 * variable-length kind that exists (not a fixed-length string, an array's
 * element, or anything not a variable) */
static int lazy_string_var(env_t *env, const char *name) {
    const value_t *x = env_lookup(env, name);
    if (!x) {                           /* (none yet, and none made: its name says what it will be) */
        size_t n = strlen(name);
        return n && name[n - 1] == '$' && !eval_is_function0(name);
    }
    return x->type == VAL_STRING && !env_fixlen(env, name);
}

static inline __attribute__((always_inline)) error_t eval_binary_in(binop_t op, value_t *left, value_t *right, value_t *out) {
    error_t err = ERR_NONE;
    switch (op) {
        case OP_ADD:  err = val_add(left, right, out); break;
        case OP_STRCAT: {
            /* & operator: coerce both to strings and concatenate */
            char lbuf[64], rbuf[64];
            const char *ls, *rs;
            int llen, rlen;
            if (left->type == VAL_STRING) {
                ls = left->sval ? left->sval->data : "";
                llen = left->sval ? left->sval->len : 0;
            } else {
                val_format_number(left, lbuf, sizeof(lbuf));
                ls = lbuf; llen = (int)strlen(lbuf);
            }
            if (right->type == VAL_STRING) {
                rs = right->sval ? right->sval->data : "";
                rlen = right->sval ? right->sval->len : 0;
            } else {
                val_format_number(right, rbuf, sizeof(rbuf));
                rs = rbuf; rlen = (int)strlen(rbuf);
            }
            int total = llen + rlen;
            char *buf = malloc(total + 1);
            if (!buf) { err = ERR_OUT_OF_MEMORY; break; }
            memcpy(buf, ls, llen);
            memcpy(buf + llen, rs, rlen);
            buf[total] = '\0';
            *out = val_string(buf, total);
            free(buf);
            break;
        }
        case OP_SUB:  err = val_sub(left, right, out); break;
        case OP_MUL:  err = val_mul(left, right, out); break;
        case OP_DIV:  err = val_div(left, right, out); break;
        case OP_IDIV: err = val_idiv(left, right, out); break;
        case OP_MOD:  err = val_mod(left, right, out); break;
        case OP_POW:  err = val_pow(left, right, out); break;
        case OP_AND: case OP_OR: case OP_XOR: case OP_IMP: case OP_EQV:
            err = val_logic(op, left, right, out);
            break;
        default:      err = ERR_INTERNAL; break;
    }
    return err;
}

static inline __attribute__((always_inline)) error_t eval_compare_in(cmpop_t op, value_t *left, value_t *right, value_t *out) {
    int cmp, result;
    EVAL_CHECK(val_compare(left, right, &cmp));
    switch (op) {
        case CMP_EQ: result = (cmp == 0); break;
        case CMP_NE: result = (cmp != 0); break;
        case CMP_LT: result = (cmp < 0); break;
        case CMP_GT: result = (cmp > 0); break;
        case CMP_LE: result = (cmp <= 0); break;
        case CMP_GE: result = (cmp >= 0); break;
        default:     result = 0; break;
    }
    *out = val_integer(result ? -1 : 0);
    return ERR_NONE;
}

static error_t eval_expr_impl(env_t *env, expr_t *e, value_t *out) {
    if (!e) return ERR_INTERNAL;

    switch (e->type) {
        case EXPR_LITERAL:
            *out = val_copy(&e->literal);
            return ERR_NONE;

        case EXPR_VARIABLE:
            return eval_variable_impl(env, e->var.name, out);

        case EXPR_UNARY: {
            value_t operand;
            EVAL_CHECK(eval_expr(env, e->unary.operand, &operand));
            error_t err = eval_unary_in(e->unary.op, &operand, out);
            val_clear(&operand);
            return err;
        }

        case EXPR_BINARY: {
            value_t left, right;
            error_t err;
            if (e->binary.op == OP_ADD && e->binary.left->type == EXPR_VARIABLE &&
                e->binary.right->type != EXPR_LITERAL &&
                (e->binary.right->type != EXPR_VARIABLE || find_proc(e->binary.right->var.name)) &&
                lazy_string_var(env, e->binary.left->var.name)) {
                /* s$ + e: QBasic reads s$ as it concatenates, after e --
                 * a FUNCTION in e that changes s$ is seen (s$ = s$ + f$
                 * appends to s$ as f$ leaves it); reading s$ does nothing
                 * else, so e first is the same */
                EVAL_CHECK(eval_expr(env, e->binary.right, &right));
                err = eval_expr(env, e->binary.left, &left);
                if (err != ERR_NONE) {
                    val_clear(&right);
                    return err;
                }
                err = eval_binary_in(e->binary.op, &left, &right, out);
                val_clear(&left);
                val_clear(&right);
                return err;
            }
            EVAL_CHECK(eval_expr(env, e->binary.left, &left));
            err = eval_expr(env, e->binary.right, &right);
            if (err != ERR_NONE) {
                val_clear(&left);
                return err;
            }
            err = eval_binary_in(e->binary.op, &left, &right, out);
            val_clear(&left);
            val_clear(&right);
            return err;
        }

        case EXPR_COMPARE: {
            value_t left, right;
            EVAL_CHECK(eval_expr(env, e->compare.left, &left));
            error_t err = eval_expr(env, e->compare.right, &right);
            if (err != ERR_NONE) {
                val_clear(&left);
                return err;
            }
            err = eval_compare_in(e->compare.op, &left, &right, out);
            val_clear(&left);
            val_clear(&right);
            return err;
        }

        case EXPR_CALL: {
            /* 1. Check for user-defined function */
            proc_entry_t *proc = find_proc(e->call.name);
            if (proc && proc->def->type == STMT_FUNC_DEF)
                return call_proc(env, proc, e->call.args, e->call.nargs, out);
            if (proc && proc->def->type == STMT_DEF_FN)
                return call_def_fn(env, proc->def, e->call.args, e->call.nargs, out);

            /* 2. Check for array element access */
            sb_array_t *arr = array_find(e->call.name);
            if (arr)
                return array_elem_read(env, e, arr, out);

            /* 3. LBOUND / UBOUND special handling */
            if (strcmp(e->call.name, "LBOUND") == 0 ||
                strcmp(e->call.name, "UBOUND") == 0) {
                if (e->call.nargs < 1) return ERR_ILLEGAL_FUNCTION_CALL;
                const char *arrname;
                if (e->call.args[0]->type == EXPR_VARIABLE)
                    arrname = e->call.args[0]->var.name;
                else if (e->call.args[0]->type == EXPR_CALL && e->call.args[0]->call.nargs == 0)
                    arrname = e->call.args[0]->call.name;  /* arr() syntax */
                else
                    return ERR_ILLEGAL_FUNCTION_CALL;
                int dim = 1;
                if (e->call.nargs >= 2) {
                    value_t dv;
                    EVAL_CHECK(eval_expr(env, e->call.args[1], &dv));
                    error_t err = val_to_integer(&dv, &dim);
                    val_clear(&dv);
                    if (err != ERR_NONE) return err;
                }
                return eval_bound(arrname, dim, e->call.name[0] == 'U', out);
            }

            /* 3b. JOIN$ special handling: JOIN$(array$(), delim$) */
            if (strcmp(e->call.name, "JOIN$") == 0) {
                if (e->call.nargs < 1 || e->call.nargs > 2)
                    return ERR_ILLEGAL_FUNCTION_CALL;
                const char *arrname;
                if (e->call.args[0]->type == EXPR_VARIABLE)
                    arrname = e->call.args[0]->var.name;
                else if (e->call.args[0]->type == EXPR_CALL && e->call.args[0]->call.nargs == 0)
                    arrname = e->call.args[0]->call.name;  /* arr$() syntax */
                else
                    return ERR_ILLEGAL_FUNCTION_CALL;
                /* Default delimiter is empty string */
                value_t dv = val_string_cstr("");
                if (e->call.nargs == 2) {
                    val_clear(&dv);
                    EVAL_CHECK(eval_expr(env, e->call.args[1], &dv));
                    if (dv.type != VAL_STRING) { val_clear(&dv); return ERR_TYPE_MISMATCH; }
                }
                const char *delim = dv.sval->data;
                sb_array_t *a = array_find(arrname);
                if (!a || a->elem_type != VAL_STRING) {
                    val_clear(&dv);
                    return a ? ERR_TYPE_MISMATCH : ERR_SUBSCRIPT_OUT_OF_RANGE;
                }
                int dlen = dv.sval->len;
                /* Calculate total length */
                int total_len = 0;
                for (int i = 0; i < a->total; i++) {
                    if (i > 0) total_len += dlen;
                    if (a->data[i].type == VAL_STRING && a->data[i].sval)
                        total_len += a->data[i].sval->len;
                }
                if (total_len > MAX_STRING_LEN) { val_clear(&dv); return ERR_ILLEGAL_FUNCTION_CALL; }
                char *buf = malloc(total_len + 1);
                if (!buf) { val_clear(&dv); return ERR_OUT_OF_MEMORY; }
                int pos = 0;
                for (int i = 0; i < a->total; i++) {
                    if (i > 0 && dlen > 0 && pos + dlen <= total_len) {
                        memcpy(buf + pos, delim, dlen);
                        pos += dlen;
                    }
                    if (a->data[i].type == VAL_STRING && a->data[i].sval) {
                        int slen = a->data[i].sval->len;
                        if (pos + slen > total_len) slen = total_len - pos;
                        memcpy(buf + pos, a->data[i].sval->data, slen);
                        pos += slen;
                    }
                }
                buf[pos] = '\0';
                *out = val_string(buf, pos);
                free(buf);
                val_clear(&dv);
                return ERR_NONE;
            }

            /* an FN name is a DEF FN's or nothing: no array, no builtin */
            if (!proc && strncmp(e->call.name, "FN", 2) == 0)
                return ERR_FUNC_NOT_DEFINED;

            if (!proc && e->call.nargs == 1 && (e->call.name[0] == 'V' || e->call.name[0] == 'S') &&
                eval_is_addr(e->call.name))
                return eval_addr(env, e, out);

            /* 4. An array not DIMmed yet (or one ERASE took away) */
            if (!proc && array_gone(e->call.name)) return array_elem_read(env, e, NULL, out);
            if (!proc && (arr = array_implicit(e->call.name, e->call.nargs)) != NULL)
                return array_elem_read(env, e, arr, out);

            /* 5. Built-in functions */
            value_t args[16];           /* (the parser's most) */
            int nargs = e->call.nargs;
            for (int i = 0; i < nargs; i++) {
                error_t err = eval_expr(env, e->call.args[i], &args[i]);
                if (err != ERR_NONE) {
                    for (int j = 0; j < i; j++) val_clear(&args[j]);
                    return err;
                }
            }
            /* Check for ERR and ERL pseudo-functions */
            if (strcmp(e->call.name, "ERR") == 0 && nargs == 0) {
                *out = val_integer(on_error_err_code);
                return ERR_NONE;
            }
            if (strcmp(e->call.name, "ERL") == 0 && nargs == 0) {
                *out = val_integer(on_error_err_line);
                return ERR_NONE;
            }

            error_t err = builtin_call(e->call.name, args, nargs, out);
            for (int i = 0; i < nargs; i++) val_clear(&args[i]);
            return err;
        }

        case EXPR_FIELD_ACCESS: {
            value_t *f;
            EVAL_CHECK(field_slot(env, e->field.var_name, e->field.field_name,
                                  e->field.elem, &f, NULL, NULL, NULL));
            *out = val_copy(f);
            return ERR_NONE;
        }
    }

    return ERR_INTERNAL;
}

/* --- Statement execution --- */

/* PRINT USING format engine:
   Returns number of format chars consumed. Output goes to stdout.
   Uses snprintf with embedded precision (e.g. "%.2f") instead of %*.*f
   which has varargs issues on SLOW-32. */

/* --- Print column tracking --- */

int print_col = 0;
int print_row = 1;
int *active_print_col = &print_col;

/* The text screen, as QBasic keeps it, for SCREEN(row, col): each cell's
 * character and attribute, written as PRINT writes the screen.  Its rows
 * (WIDTH's), and the text viewport (VIEW PRINT's) that scrolls: rows 1
 * to 24 at the start, the last row outside it (QBasic, checked) */
#define SCR_ROWS 60
#define SCR_COLS 256
/* Every program prints, few read the screen back, so printing must pay
 * almost nothing for it: a row on the screen is a row of cells through
 * scr_map (a scroll moves numbers, not cells), and a cleared row is
 * only a length of 0 and the attribute its blanks have -- cells past
 * scr_len are written when one beyond them is. */
static unsigned char scr_ch[SCR_ROWS][SCR_COLS], scr_at[SCR_ROWS][SCR_COLS];
static unsigned char scr_map[SCR_ROWS] = {
     0,  1,  2,  3,  4,  5,  6,  7,  8,  9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19,
    20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 36, 37, 38, 39,
    40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50, 51, 52, 53, 54, 55, 56, 57, 58, 59,
};
static short scr_len[SCR_ROWS];
static unsigned char scr_blank[SCR_ROWS];
static int scr_rows = 25, view_top = 1, view_bottom = 24;

static void scr_clear_rows(int top, int bottom) {
    unsigned char a = (unsigned char)sb_term_attr();
    for (int r = top; r <= bottom && r <= SCR_ROWS; r++) {
        int p = scr_map[r - 1];
        scr_len[p] = 0;
        scr_blank[p] = a;
    }
}

/* row and col from 0: the cell, as written or as a blank */
static int scr_read_ch(int row, int col) {
    int p = scr_map[row];
    return col < scr_len[p] ? scr_ch[p][col] : ' ';
}

static int scr_read_at(int row, int col) {
    int p = scr_map[row];
    return col < scr_len[p] ? scr_at[p][col] : scr_blank[p];
}

/* the cell, made real, the row's blanks up to it with it */
static void scr_extend(int p, int col) {
    int len = scr_len[p];
    if (col < len) return;
    memset(scr_ch[p] + len, ' ', (size_t)(col + 1 - len));
    memset(scr_at[p] + len, scr_blank[p], (size_t)(col + 1 - len));
    scr_len[p] = (short)(col + 1);
}

static void scr_put_at(unsigned char c, unsigned char attr) {
    if (print_row >= 1 && print_row <= scr_rows && print_col >= 0 && print_col < SCR_COLS) {
        int p = scr_map[print_row - 1];
        if (print_col == scr_len[p]) scr_len[p]++;      /* (the common way: on the end) */
        else scr_extend(p, print_col);
        scr_ch[p][print_col] = c;
        scr_at[p][print_col] = attr;
    }
}

/* a new line: the next row, or the viewport scrolled at its bottom (and
 * from below it: the last row is outside) */
static void scr_newline(void) {
    if (print_row >= view_top && print_row < view_bottom) {
        print_row++;
        return;
    }
    if (print_row < view_top) { print_row++; return; }  /* (above it: another page's cursor) */
    if (view_top >= 1 && view_bottom <= SCR_ROWS && view_top < view_bottom) {
        unsigned char first = scr_map[view_top - 1];
        for (int r = view_top; r < view_bottom; r++) scr_map[r - 1] = scr_map[r];
        scr_map[view_bottom - 1] = first;
    }
    if (sb_gfx_on) sb_gfx_text_scroll(view_top - 1, view_bottom - 1, scr_rows);
    scr_clear_rows(view_bottom, view_bottom);
    print_row = view_bottom;
}

/* Update a column counter by scanning a string (same logic as col_puts) */
static int col_byte;            /* a file's column is a byte: 255, then 0 (QBasic) */

static void update_col(int *col, const char *s) {
    while (*s) {
        if (*s == '\n' || *s == '\r')
            *col = 0;
        else if ((unsigned char)*s >= ' ')      /* (a control character takes none: QBasic) */
            (*col)++;
        s++;
    }
    if (col_byte) *col &= 255;
}

/* Where PRINT's output goes: the screen (stdout, print_col), the
 * printer (stderr, lprint_col) or a file (its own column).  col_puts
 * writes to col_output_fp and keeps *active_print_col, which TAB reads. */
static FILE *col_output_fp = NULL;
static file_handle_t *col_output_file;  /* (col_byte with it) */
int active_print_wrap;
int lprint_col = 0;
int lprint_width = 80;          /* WIDTH LPRINT */

/* The screen, as QBasic's behaves (checked): a character past the last
 * column goes to the next line first (the 80th leaves the wrap pending,
 * so a newline there makes no blank line); CR and LF are new lines; TAB
 * goes to the next stop of 8; BEL beeps, so it reaches a terminal and
 * nothing else; other control characters take no column. */
static int screen_tty = -1;
static int scr_hidden;          /* the page printed to is not the one shown: the model only */
static int key_line_on;         /* KEY ON: the last row has the keys' texts */
static void screen_wrap(void);
static void screen_move(int c);

/* the colors made plain, white on black, and put back as they were */
static void color_back(int a) {
    if (a != 7) sb_term_color((a & 15) | (a >> 3 & 16), a >> 4 & 7, 1, 1);
}

static void color_plain(void) { if (sb_term_attr() != 7) sb_term_color(7, 0, 1, 1); }

#define SCR_OUT(c) do { if (!scr_hidden) putchar(c); } while (0)

static void scr_locate_term(int row, int col) { if (!scr_hidden) sb_term_locate(row, col); }

static __attribute__((noinline)) void screen_putc(char c) {
    extern int console_width;
    if (c == '\n' || c == '\r') {
        SCR_OUT('\n');
        print_col = 0;
        scr_newline();
    } else if (c == '\a') {
        if (screen_tty < 0) screen_tty = isatty(1);
        if (screen_tty) SCR_OUT(c);
    } else if (c == '\t') {
        do screen_putc(' '); while (print_col % 8);
    } else if (c == 11 || c == 12 || (c >= 28 && c <= 31)) {
        screen_move(c);
    } else {
        if (console_width > 0 && print_col >= console_width) screen_wrap();
        if (screen_tty < 0) screen_tty = isatty(1);
        /* (a terminal would obey it, not show it; ESC goes through) */
        SCR_OUT((unsigned char)c < 32 && c != 27 && screen_tty ? ' ' : c);
        if (sb_gfx_on) sb_gfx_text(print_row - 1, print_col, &c, 1, scr_rows);
        scr_put_at((unsigned char)c, (unsigned char)sb_term_attr());
        print_col++;
    }
}

static int on_screen(void) {
    return active_print_col == &print_col && !col_output_file && (!col_output_fp || col_output_fp == stdout);
}

/* a line filled: the next one (out of the way of what prints) */
static __attribute__((noinline)) void screen_wrap(void) {
    SCR_OUT('\n');
    print_col = 0;
    scr_newline();
}

/* CHR$(11) and (12): home, and CLS; (28) to (31): the cursor right, left,
 * up, down, in the viewport -- past a line's end the next or the last one,
 * and no further than the viewport's corners (QBasic, probed) */
static void screen_move(int c) {
    int cols = eval_text_cols(), in;
    if (c == 12) { eval_cls_mode(sb_gfx_on ? 2 : -1); return; }     /* (in graphics the text's rows) */
    if (print_col >= cols) screen_wrap();
    in = print_row >= view_top && print_row <= view_bottom;
    switch (c) {
    case 11: print_row = view_top; print_col = 0; break;
    case 28:
        if (print_col + 1 < cols) print_col++;
        else if (in && print_row < view_bottom) { print_row++; print_col = 0; }
        break;
    case 29:
        if (print_col > 0) print_col--;
        else if (in && print_row > view_top) { print_row--; print_col = cols - 1; }
        break;
    case 30: if (in && print_row > view_top) print_row--; break;
    default: if (in && print_row < view_bottom) print_row++; break;
    }
    scr_locate_term(print_row, print_col + 1);
}

/* n characters at the cursor, kept: the row found once, not per cell */
static void scr_put_run(const char *s, int n) {
    int col = print_col;
    print_col += n;
    if (print_row < 1 || print_row > scr_rows || col < 0 || col >= SCR_COLS) return;
    if (n > SCR_COLS - col) n = SCR_COLS - col;
    {
        int p = scr_map[print_row - 1];
        if (col > scr_len[p]) scr_extend(p, col - 1);
        memcpy(scr_ch[p] + col, s, (size_t)n);
        memset(scr_at[p] + col, sb_term_attr(), (size_t)n);
        if (col + n > scr_len[p]) scr_len[p] = (short)(col + n);
    }
}

/* s on the screen, as screen_putc writes it a character at a time: a
 * run of printing characters goes out in pieces that fit the line, each
 * one fwrite, not a putchar a character */
static void screen_puts(const char *s) {
    extern int console_width;
    while (*s) {
        if ((unsigned char)*s < 32) { screen_putc(*s++); continue; }
        const char *e = s;
        while ((unsigned char)*e >= 32) e++;
        while (s < e) {
            if (console_width > 0 && print_col >= console_width) screen_wrap();
            int n = (int)(e - s);
            if (console_width > 0 && n > console_width - print_col) n = console_width - print_col;
            if (!scr_hidden) fwrite(s, 1, (size_t)n, stdout);
            if (sb_gfx_on) sb_gfx_text(print_row - 1, print_col, s, n, scr_rows);
            scr_put_run(s, n);
            s += n;
        }
    }
}

static void out_bytes(const char *s, int len) {
    if (col_output_file) fileio_write(col_output_file, s, len);
    else fwrite(s, 1, (size_t)len, col_output_fp ? col_output_fp : stdout);
}

static void col_puts(const char *s) {
    if (on_screen()) {
        screen_puts(s);
        return;
    }
    out_bytes(s, (int)strlen(s));
    update_col(active_print_col, s);
}

/* a string's len bytes, CHR$(0) among them as QBasic writes it: on the
 * screen a blank (a space, as SCREEN() reads it back), to a file the
 * byte itself */
static void col_putn(const char *s, int len) {
    if (!memchr(s, 0, (size_t)len)) { col_puts(s); return; }
    if (on_screen()) {
        char buf[257];
        while (len > 0) {
            int n = len > 256 ? 256 : len;
            for (int i = 0; i < n; i++) buf[i] = s[i] ? s[i] : ' ';
            buf[n] = '\0';
            screen_puts(buf);
            s += n;
            len -= n;
        }
        return;
    }
    out_bytes(s, len);
    for (int i = 0; i < len; i++) {
        char one[2] = { s[i], '\0' };
        update_col(active_print_col, one);          /* (CHR$(0) takes no column) */
    }
}

/* Printf wrapper that tracks print_col */
static void col_printf(const char *fmt, ...) {
    char buf[1024];
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(buf, sizeof(buf), fmt, ap);
    va_end(ap);
    col_puts(buf);
}

/* PRINT's comma (GW-BASIC, QuickBASIC): on to the next 14-column zone.
 * On the screen or the printer the zone has to fit in the line, so past
 * the last one (column 56 of 80) it is a new line; a file has no width
 * (QBasic 1.1, checked). */
#define PRINT_ZONE 14
void print_comma(int width) {
    char buf[PRINT_ZONE + 1];
    int col = *active_print_col;
    int next = (col / PRINT_ZONE + 1) * PRINT_ZONE;
    if (width > 0 && next + PRINT_ZONE > width) {
        col_puts("\n");
        return;
    }
    memset(buf, ' ', next - col);
    buf[next - col] = 0;
    col_puts(buf);
}

/* PRINT's TAB(n) and SPC(n) */
static int is_tab_spc(const expr_t *e) {
    return e && e->type == EXPR_CALL &&
           (strcmp(e->call.name, "TAB") == 0 || strcmp(e->call.name, "SPC") == 0);
}

/* An item that does not fit in what is left of the line starts the next
 * one (unless the line is empty): QBasic, numbers and strings alike */
static void print_fit(int len, int width) {
    if (width > 0 && *active_print_col > 0 && *active_print_col + len > width)
        col_puts("\n");
}

/* The items of PRINT, LPRINT or PRINT #, to col_output_fp; width is the
 * line's, 0 for a file */
/* One PRINT item's value; tab_spc when it was TAB() or SPC(), which
 * place rather than fit */
/* an INTEGER or LONG item, the sign's place before and a space after */
void print_int(int n, int width) {
    char item[16], *p = item + sizeof item - 1;
    unsigned w = n < 0 ? 0u - (unsigned)n : (unsigned)n;
    *p = '\0';
    *--p = ' ';
    do { *--p = (char)('0' + w % 10); w /= 10; } while (w);
    *--p = n < 0 ? '-' : ' ';
    print_fit((int)(item + sizeof item - 1 - p), width);
    col_puts(p);
}

/* a string item */
void print_string(const sb_string_t *s, int width) {
    print_fit(s->len, width);
    col_putn(s->data, s->len);
}

error_t print_value(const value_t *v, int tab_spc, int width) {
    switch (v->type) {
        case VAL_INTEGER:
        case VAL_LONG:
            print_int(v->ival, width);
            break;
        case VAL_DOUBLE:
        case VAL_SINGLE: {
            /* a space or the minus sign before, a space after */
            char item[72];
            int len;
            EVAL_CHECK(val_check_range(v));
            /* the number after the sign's place (a space, unless the
             * '-' is there), then a space */
            val_format_number(v, item + 1, (int)sizeof(item) - 2);
            if (item[1] == '-') {
                len = (int)strlen(item + 1);
                memmove(item, item + 1, (size_t)len);
            } else {
                item[0] = ' ';
                len = (int)strlen(item);
            }
            item[len] = ' ';
            item[len + 1] = '\0';
            print_fit(len + 1, width);
            col_puts(item);
            break;
        }
        case VAL_STRING:
            if (!tab_spc)
                print_fit(v->sval->len, width);
            col_putn(v->sval->data, v->sval->len);
            break;
        case VAL_RECORD:
            break;
    }
    return ERR_NONE;
}

/* A PRINT item TAB(n) or SPC(n), its argument converted: the spaces
 * written as print_value writes the string fn_tab or fn_spc makes */
error_t print_tab_spc(int is_spc, int n) {
    char buf[MAX_STRING_LEN + 2];
    int nl = 0, spaces;
    if (!INT16_OK(n)) return ERR_OVERFLOW;
    spaces = is_spc ? sb_spc_spaces(n) : sb_tab_spaces(n, &nl);
    if (nl) buf[0] = '\n';
    memset(buf + nl, ' ', spaces);
    buf[spaces + nl] = '\0';
    col_puts(buf);
    return ERR_NONE;
}

void print_text(const char *s) {
    col_puts(s);
}

/* len bytes of s (which need not end there), CHR$(0) among them */
void print_bytes(const char *s, int len) {
    char buf[257];
    while (len > 0) {
        int n = len > 256 ? 256 : len;
        memcpy(buf, s, (size_t)n);
        buf[n] = '\0';
        col_putn(buf, n);
        s += n;
        len -= n;
    }
}

/* PRINT USING's items (using.c), each evaluated as it is reached */
static error_t exec_print_using_items(env_t *env, print_item_t *items, int nitems, expr_t *fmt) {
    using_t u;
    value_t v;
    error_t err;
    EVAL_CHECK(eval_expr(env, fmt, &v));
    err = using_begin(&u, &v);
    val_clear(&v);
    EVAL_CHECK(err);
    if (nitems == 0) err = using_put(&u, NULL);
    for (int i = 0; i < nitems && err == ERR_NONE; i++) {
        expr_t *e = items[i].expr;
        if (is_tab_spc(e) && e->call.nargs == 1) {
            int n;
            err = eval_expr(env, e->call.args[0], &v);
            if (err != ERR_NONE) break;
            err = val_to_integer(&v, &n);
            if (err == ERR_NONE) err = print_tab_spc(e->call.name[0] == 'S', n);
        } else {
            err = eval_expr(env, e, &v);
            if (err != ERR_NONE) break;
            err = using_put(&u, &v);
        }
        val_clear(&v);
    }
    using_end(&u);
    if (err == ERR_NONE && !items[nitems - 1].sep) col_puts("\n");
    return err;
}

/* a PRINT's items; from the using_at'th on by its USING format, if any */
static error_t print_items(env_t *env, print_item_t *items, int nitems,
                           expr_t *using_expr, int using_at, int width) {
    int needs_newline = 1, n = using_expr ? using_at : nitems;
    for (int i = 0; i < n; i++) {
        print_item_t *item = &items[i];
        if (item->expr) {
            value_t v;
            EVAL_CHECK(eval_expr(env, item->expr, &v));
            error_t perr = print_value(&v, is_tab_spc(item->expr), width);
            val_clear(&v);
            if (perr != ERR_NONE) return perr;
        }
        if (item->sep == ';') {
            needs_newline = 0;
        } else if (item->sep == ',') {
            print_comma(width);
            needs_newline = 0;
        } else {
            needs_newline = 1;
        }
    }
    if (using_expr && n > 0 && n == nitems)     /* (a format and nothing for it, after items) */
        return ERR_NONE;
    if (using_expr)
        return exec_print_using_items(env, items + n, nitems - n, using_expr);
    if (needs_newline)
        col_puts("\n");
    return ERR_NONE;
}

static error_t exec_print(env_t *env, stmt_t *s) {
    extern int console_width;
    return print_items(env, s->print.items, s->print.nitems,
                       s->print.using_expr, s->print.using_at, console_width);
}

static void redirect_save(print_redirect_t *saved) {
    saved->col = active_print_col;
    saved->fp = col_output_fp;
    saved->file = col_output_file;
    saved->wrap = active_print_wrap;
}

/* LPRINT — like PRINT but output to stderr */
/* LPRINT's output: the printer -- stderr, its own column (80 wide) --
 * until eval_print_file_end puts back what was; for compiled code too */
void eval_lprint_begin(print_redirect_t *saved) {
    redirect_save(saved);
    col_output_fp = stderr;
    col_output_file = NULL;
    col_byte = 0;
    active_print_col = &lprint_col;
    active_print_wrap = 0;
    saved->width = lprint_width;
}

static error_t exec_lprint(env_t *env, stmt_t *s) {
    /* the printer: stderr, its own column, 80 wide */
    print_redirect_t saved;
    error_t err;
    eval_lprint_begin(&saved);
    err = print_items(env, s->print.items, s->print.nitems,
                      s->print.using_expr, s->print.using_at, lprint_width);
    eval_print_file_back(&saved);
    return err;
}

/* A line from the keyboard.  When stdin is not a terminal the line is
 * echoed, so that a run's output reads as QBasic's screen does with the
 * same keys typed; a terminal echoes it itself, and the screen kept here is
 * told.  Then the Enter, unless the cursor stays (INPUT ;).  -1 at the end
 * of input with nothing read. */
static int read_input_line(char *line, int size, int same_line) {
    int pos = 0, ch, tty = isatty(0), hid = scr_hidden;
    sb_term_lines();
    fflush(stdout);
    while ((ch = getchar()) != EOF && ch != '\n') {
        if (ch == '\r') continue;
        if (pos < size - 1)
            line[pos++] = (char)ch;
    }
    line[pos] = '\0';
    if (ch == EOF && pos == 0)
        return -1;
    if (tty) scr_hidden = 1;
    col_puts(line);
    if (!same_line) col_puts("\n");
    scr_hidden = hid;
    if (tty && same_line && !hid) sb_term_stay(eval_cursor_col());
    return pos;
}

/* A number typed for INPUT, by QBasic's rules (probed): blanks nowhere
 * count; a sign, digits, a point, an E or D and its digits, any of them
 * left out (and no digits, in the number or after the E, is 0), then
 * perhaps the type's character; or & and H or O (or neither, for base 8)
 * and digits.  0 when it is none, 2 when it is past what t holds, 3 when its
 * own % or & is of a type that does not hold it. */
static int input_number(const char *s, int len, val_type_t t, double *out) {
    char b[256] = "", *q = b, *e;
    int n = 0, neg = 0, digits = 0, whole = 1;
    double v = 0.0;
    for (int i = 0; i < len; i++)
        if ((s[i] != ' ' && s[i] != '\t') || b[0] == '&') {     /* (after the &, they do) */
            if (n == (int)sizeof b - 1) return 0;
            b[n++] = s[i];
        }
    b[n] = '\0';
    if (*q == '&') {
        int shift = 3, d;
        unsigned u = 0;
        q++;
        if (*q == 'H' || *q == 'h') { shift = 4; q++; }
        else if (*q == 'O' || *q == 'o') q++;
        for (;; q++) {
            if (*q >= '0' && *q <= '9') d = *q - '0';
            else if (isxdigit((unsigned char)*q)) d = (*q | 32) - 'a' + 10;
            else break;
            if (d >> shift) return 0;
            if (u >> (32 - shift)) return 2;
            u = u << shift | (unsigned)d;
        }
        if (*q == '%' && u > 0xFFFF) return 3;
        v = u <= 0xFFFF && *q != '&' ? (double)(short)u : (double)(int)u;
        if (*q == '&' && u >> 31) return 3;
        if (*q && strchr("%&!#", *q)) q++;
        while (*q == ' ') q++;
    } else {
        if (*q == '+' || *q == '-') neg = *q++ == '-';
        e = q;
        while (isdigit((unsigned char)*q)) { q++; digits = 1; }
        if (*q == '.') for (whole = 0, q++; isdigit((unsigned char)*q); q++) digits = 1;
        if (*q == 'E' || *q == 'e' || *q == 'D' || *q == 'd') {
            int ed = 0, any = 0;
            *q++ = 'E';
            whole = 0;
            if (*q == '+' || *q == '-') q++;
            while (isdigit((unsigned char)*q)) { if (ed || *q != '0') ed++; q++; any = 1; }
            if (!any) digits = 0;
            if (ed > 4 && digits) return *q == '%' || *q == '&' ? 3 : 2;
        }
        if (digits) {
            char keep = *q;
            *q = '\0';
            v = strtod(e, NULL);
            *q = keep;
            if (v - v != 0.0) return *q == '%' || *q == '&' ? 3 : 2;
            if (neg) v = -v;
        }
        switch (*q) {
        case '%': if (!whole || v < -32768 || v > 32767) return 3; q++; break;
        case '&': if (!whole || v < -2147483648.0 || v > 2147483647.0) return 3; q++; break;
        case '!': case '#': q++; break;
        case '.': if (!digits && !whole) q++; break;      /* (".." is 0) */
        default: break;
        }
    }
    {   /* past its variable's range before anything after it is looked at */
        value_t x = val_double(v);
        int i;
        float f = (float)v;
        if (t == VAL_SINGLE && f - f != 0.0f) return 2;
        if ((t == VAL_INTEGER || t == VAL_LONG) &&
            (val_to_integer(&x, &i) != ERR_NONE || (t == VAL_INTEGER && !INT16_OK(i)))) return 2;
    }
    if (*q) return 0;
    *out = v;
    return 1;
}

/* One field of an INPUT line for a variable of type t: a quoted string or
 * text to the next comma for a string, a number (or nothing, 0) for a
 * number.  0 when the field does not fit -- "Redo from start" -- and 2
 * or 3 when it is a number too large, for t or for its own suffix, which is
 * said first (Overflow, Type mismatch). */
static int input_field(const char **pp, val_type_t t, value_t *out) {
    const char *p = *pp, *start;
    int len;
    while (*p == ' ') p++;
    if (t == VAL_STRING && *p == '"') {
        start = ++p;
        while (*p && *p != '"') p++;
        len = (int)(p - start);
        if (*p == '"') p++;
        while (*p == ' ') p++;
        if (*p && *p != ',') return 0;
        *out = val_string(start, len);
    } else {
        start = p;
        while (*p && *p != ',') p++;
        len = (int)(p - start);
        while (len > 0 && start[len - 1] == ' ') len--;
        if (t == VAL_STRING) {
            *out = val_string(start, len);
        } else {
            double d;
            int ok = input_number(start, len, t, &d);
            if (ok != 1) return ok;
            *out = val_double(d);
        }
    }
    *pp = p;
    return 1;
}

/* INPUT [;] ["prompt" {;|,}] v, ...: QuickBASIC's.  The whole line is
 * taken before anything is stored; a field that is not of its variable's
 * type, or too few or too many of them, is "Redo from start" and the
 * prompt again. */
/* a line of input as it is read, before it is a string (nothing runs
 * between its reading and its use): made when first used, not static, or
 * every program would clear it as it starts */
static char *line_room(void) {
    static char *room;
    if (!room && !(room = malloc(MAX_STRING_LEN + 1))) memory_gone();
    return room;
}

/* INPUT's line: the prompt (NULL: none), "? " unless no_question, a
 * line read, its n fields parsed as types[] says (VAL_STRING, or a
 * number), and "Redo from start" until they fit -- the values into
 * vals[], the caller's to store.  The interpreter's INPUT, and compiled
 * code's (s32-bc). */
error_t eval_input_line(const char *prompt, int no_question, int same_line,
                        int n, const val_type_t *types, value_t *vals) {
    char *line = line_room();
    while (1) {
        const char *p;
        int i, ok = 1, got = 1;
        if (prompt) col_puts(prompt);
        if (!prompt || !no_question) col_puts("? ");
        if (read_input_line(line, MAX_STRING_LEN + 1, same_line) < 0) {
            col_puts("\n");
            return ERR_INPUT_PAST_END;
        }
        p = line;
        for (i = 0; i < n && ok; i++) {
            if (i > 0) {
                if (*p != ',') { ok = 0; break; }
                p++;
            }
            if ((got = input_field(&p, types[i], &vals[i])) != 1) { ok = 0; break; }
        }
        while (ok && *p == ' ') p++;
        if (ok && *p) ok = 0;            /* more fields than variables */
        if (!ok) {
            for (int j = 0; j < i; j++) val_clear(&vals[j]);
            col_puts(got == 2 ? "\nOverflow\n" : got == 3 ? "\nType mismatch\n" : "\n");
            col_puts("Redo from start\n");
            continue;
        }
        return ERR_NONE;
    }
}

static error_t exec_input(env_t *env, stmt_t *s) {
    eval_event_look();          /* (it may wait; a trap only runs after it) */
    value_t vals[64];
    val_type_t types[64];
    int n = s->input.nvars;
    if (n > 64) return ERR_SYNTAX;
    for (int i = 0; i < n; i++)
        if (env_is_const(env, s->input.varnames[i]))
            return ERR_CONST_REASSIGN;
    for (int i = 0; i < n; i++) {
        types[i] = target_type(env, s->input.varnames[i], s->input.targets[i]);
        if (s->input.targets[i] == NULL) {
            value_t *cur = env_get(env, s->input.varnames[i]);
            if (cur) types[i] = cur->type;
        }
    }
    EVAL_CHECK(eval_input_line(s->input.prompt, s->input.no_question, s->input.same_line,
                               n, types, vals));
    for (int i = 0; i < n; i++) {
        error_t err = store_target(env, s->input.targets[i], s->input.varnames[i], &vals[i]);
        val_clear(&vals[i]);
        if (err != ERR_NONE) {
            for (int j = i + 1; j < n; j++) val_clear(&vals[j]);
            return err;
        }
    }
    return ERR_NONE;
}

static error_t gfx_eval_int(env_t *env, expr_t *e, int *out);

static error_t exec_cls(env_t *env, stmt_t *s) {
    int m = -1;
    if (s->cls_stmt.mode) EVAL_CHECK(gfx_eval_int(env, s->cls_stmt.mode, &m));
    return eval_cls_mode(m);
}

static void key_line_draw(void);

/* rows of the text screen cleared, here and on the terminal */
static void scr_erase(int top, int bottom) {
    scr_clear_rows(top, bottom);
    if (!scr_hidden) sb_term_clear_rows(top, bottom);
}

/* CLS [mode] -- for compiled code too.  In graphics 1 (and none, -1)
 * clears VIEW's viewport, 0 the screen, 2 the text's viewport.  In text (QBasic, probed): none
 * clears the text viewport and the last row, 0 the whole screen, 2 the
 * viewport only, and 1, the graphics viewport's, nothing; the cursor goes to
 * the viewport's start. */
error_t eval_cls_mode(int m) {
    if (m < -1 || m > 2) return ERR_ILLEGAL_FUNCTION_CALL;
    if (sb_gfx_active()) {
        /* (a VIEW's viewport alone, the cursor left; else all of it, and 2
         * the text's rows) */
        if (m == 2) {
            sb_gfx_text_clear(view_top - 1, view_bottom - 1, scr_rows);
            scr_clear_rows(view_top, view_bottom);
        } else {
            int whole = m == 0 || !sb_gfx_viewed();
            sb_gfx_cls(whole);
            if (!whole) return ERR_NONE;
            scr_clear_rows(1, scr_rows);
            key_line_draw();
        }
        print_col = 0;
        print_row = view_top;
        return ERR_NONE;
    }
    if (m == 1) return ERR_NONE;
    if (m == 2 || (m < 0 && (view_top > 1 || view_bottom < scr_rows - 1))) {
        scr_erase(view_top, view_bottom);
        if (m < 0 && view_bottom < scr_rows) scr_erase(scr_rows, scr_rows);
    } else {
        if (!scr_hidden) sb_term_cls();
        scr_clear_rows(1, scr_rows);
    }
    print_col = 0;
    print_row = view_top;
    if (m != 2) key_line_draw();
    if (print_row > 1 || m == 2) scr_locate_term(print_row, 1);
    return ERR_NONE;
}

/* CLS -- for compiled code too */
void eval_cls(void) { eval_cls_mode(-1); }

/* --- the text screen's pages (SCREEN , , apage, vpage; PCOPY) ---------
 * One is printed to, and is the arrays above; one is shown.  The others are
 * copies, made as they are first left. */
#define SCR_PAGES 8
typedef struct {
    unsigned char ch[SCR_ROWS][SCR_COLS], at[SCR_ROWS][SCR_COLS], map[SCR_ROWS], blank[SCR_ROWS];
    short len[SCR_ROWS];
    int row, col;
} scr_page_t;
static scr_page_t *scr_page[SCR_PAGES];
static int scr_apage, scr_vpage;
static int scr_burst = 1;       /* SCREEN's color burst: no picture here, but a change of mode */

static void scr_keep(scr_page_t *p) {
    memcpy(p->ch, scr_ch, sizeof scr_ch);
    memcpy(p->at, scr_at, sizeof scr_at);
    memcpy(p->map, scr_map, sizeof scr_map);
    memcpy(p->blank, scr_blank, sizeof scr_blank);
    memcpy(p->len, scr_len, sizeof scr_len);
    p->row = print_row;
    p->col = print_col;
}

static void scr_take(const scr_page_t *p) {
    memcpy(scr_ch, p->ch, sizeof scr_ch);
    memcpy(scr_at, p->at, sizeof scr_at);
    memcpy(scr_map, p->map, sizeof scr_map);
    memcpy(scr_blank, p->blank, sizeof scr_blank);
    memcpy(scr_len, p->len, sizeof scr_len);
}

static scr_page_t *scr_page_at(int n) {
    if (!scr_page[n]) {
        scr_page_t *p = scr_page[n] = calloc(1, sizeof *p);
        if (!p) return NULL;
        for (int r = 0; r < SCR_ROWS; r++) { p->map[r] = (unsigned char)r; p->blank[r] = 7; }
        p->row = 1;
    }
    return scr_page[n];
}

/* the terminal, made to show the arrays' page */
static void scr_show(void) {
    sb_term_cls();
    for (int r = 0; r < scr_rows; r++) {
        int p = scr_map[r], n = scr_len[p];
        while (n > 0 && scr_ch[p][n - 1] == ' ' && !(scr_at[p][n - 1] & 0x70)) n--;
        if (n > 0) sb_term_row(r + 1, scr_ch[p], scr_at[p], n);
    }
    sb_term_locate(eval_cursor_row(), eval_cursor_col());
}

static void scr_pages_off(void) {
    for (int i = 0; i < SCR_PAGES; i++) { free(scr_page[i]); scr_page[i] = NULL; }
    scr_apage = scr_vpage = scr_hidden = 0;
}

static error_t scr_set_pages(int a, int v) {
    int shown = scr_vpage;
    scr_page_t *p;
    if (a < 0 || a >= SCR_PAGES || v < 0 || v >= SCR_PAGES) return ERR_ILLEGAL_FUNCTION_CALL;
    if (a != scr_apage || v != shown) color_plain();
    if (a != scr_apage) {
        if (!(p = scr_page_at(scr_apage)) || !scr_page_at(a)) return ERR_OUT_OF_MEMORY;
        scr_keep(p);
        p = scr_page[a];
        scr_take(p);
        print_row = p->row;
        print_col = p->col;
        scr_apage = a;
    }
    scr_vpage = v;
    if (v != shown) {
        if (v != a) {                   /* (shown from its copy) */
            scr_page_t *now = scr_page_at(a);
            if (!now || !(p = scr_page_at(v))) return ERR_OUT_OF_MEMORY;
            scr_keep(now);
            scr_take(p);
            scr_show();
            scr_take(now);
        } else
            scr_show();
    } else if (v == a && scr_hidden)
        sb_term_locate(eval_cursor_row(), eval_cursor_col());
    scr_hidden = a != v;
    return ERR_NONE;
}

/* a graphics mode's pages: the pictures, and each page's characters and
 * cursor with them (what is printed still goes to the terminal) */
static error_t gfx_set_pages(int a, int v) {
    scr_page_t *p;
    if (a == scr_apage && v == scr_vpage) return ERR_NONE;
    if (a != scr_apage && (!scr_page_at(scr_apage) || !scr_page_at(a))) return ERR_OUT_OF_MEMORY;
    if (sb_gfx_set_pages(a, v) < 0) return ERR_OUT_OF_MEMORY;
    color_plain();
    if (a != scr_apage) {
        scr_keep(scr_page[scr_apage]);
        p = scr_page[a];
        scr_take(p);
        print_row = p->row;
        print_col = p->col;
        scr_apage = a;
    }
    scr_vpage = v;
    return ERR_NONE;
}

/* PCOPY from, to: the characters, each page's cursor its own */
static error_t scr_pcopy(int from, int to) {
    scr_page_t *f, *t;
    int row, col, gfx = sb_gfx_mode(), n = gfx ? sb_gfx_pages(gfx) : SCR_PAGES;
    if (from < 0 || from >= n || to < 0 || to >= n) return ERR_ILLEGAL_FUNCTION_CALL;
    if (from == to) return ERR_NONE;
    if (gfx && sb_gfx_pcopy(from, to) < 0) return ERR_OUT_OF_MEMORY;
    if (!(f = scr_page_at(from)) || !(t = scr_page_at(to))) return ERR_OUT_OF_MEMORY;
    if (from == scr_apage) scr_keep(f);
    if (to == scr_apage) {
        scr_take(f);
        if (!scr_hidden && !gfx) scr_show();
        return ERR_NONE;
    }
    row = t->row;
    col = t->col;
    *t = *f;
    t->row = row;
    t->col = col;
    if (to == scr_vpage && !gfx) {      /* (and shown again, the one printed to kept) */
        scr_page_t *now = scr_page_at(scr_apage);
        if (!now) return ERR_OUT_OF_MEMORY;
        scr_keep(now);
        scr_take(t);
        scr_show();
        scr_take(now);
    }
    return ERR_NONE;
}

/* --- Graphics statements --- */

static error_t gfx_eval_int(env_t *env, expr_t *e, int *out) {
    value_t v;
    EVAL_CHECK(eval_expr(env, e, &v));
    error_t err = val_to_integer(&v, out);
    val_clear(&v);
    return err;
}

/* Evaluate an optional color expression; -1 = "use foreground". */
static error_t gfx_eval_color(env_t *env, expr_t *e, int *out) {
    if (!e) { *out = -1; return ERR_NONE; }
    return gfx_eval_int(env, e, out);
}

/* a coordinate's value as it is (eval_gfx rounds it, or maps it) */
static error_t gfx_eval_num(env_t *env, expr_t *e, double *out) {
    value_t v;
    EVAL_CHECK(eval_expr(env, e, &v));
    error_t err = val_to_double(&v, out);
    val_clear(&v);
    return err;
}

/* LINE's style: a 16-bit mask, an INTEGER or its bits unsigned, else Overflow */
error_t eval_line_style(const value_t *v) {
    int m;
    EVAL_CHECK(val_to_integer(v, &m));
    if (m < -32768 || m > 65535) return ERR_OVERFLOW;
    sb_gfx_line_style(m);
    return ERR_NONE;
}

static error_t gfx_point(double x, double y, int step, double *lx, double *ly, int *ax, int *ay);

/* PAINT: a number is the solid fill eval_gfx does; a string a tile of 1 to 255
 * bytes.  The background is only a tile's, a string of at least a byte, its
 * first row what counts; a tile with three rows of that in a row, round and
 * round, could not end: Illegal function call (probed) */
error_t eval_paint(const gfx_op_t *g, const value_t *paint, const value_t *bg) {
    const unsigned char *t, *b = NULL;
    int len, bl = 0, row, rows, ax, ay;
    double lx, ly;
    if (!paint || paint->type != VAL_STRING) {
        if (bg) return bg->type == VAL_STRING ? ERR_ILLEGAL_FUNCTION_CALL : ERR_TYPE_MISMATCH;
        return eval_gfx(g);
    }
    if (bg && bg->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    if (!sb_gfx_active())
        return sb_gfx_degraded() ? ERR_NONE : ERR_ILLEGAL_FUNCTION_CALL;
    len = paint->sval->len;
    t = (const unsigned char *)paint->sval->data;
    if (len < 1 || len > 255) return ERR_ILLEGAL_FUNCTION_CALL;
    row = sb_gfx_tile_row();
    rows = (len + row - 1) / row;
    if (bg) {
        unsigned char r0[8] = { 0 }, rn[8];
        int run = 0;            /* (the rows the background's, one after another, round the tile) */
        bl = bg->sval->len;
        b = (const unsigned char *)bg->sval->data;
        if (bl < 1) return ERR_ILLEGAL_FUNCTION_CALL;
        if (bl > row) bl = row;
        memcpy(r0, b, (size_t)bl);
        for (int i = 0; i < rows * 2 + 3; i++) {
            int k = i % rows;
            memset(rn, 0, sizeof rn);
            for (int p = 0; p < row && k * row + p < len; p++) rn[p] = t[k * row + p];
            run = memcmp(rn, r0, (size_t)row) == 0 ? run + 1 : 0;
            if (run >= 3) return ERR_ILLEGAL_FUNCTION_CALL;
        }
    }
    EVAL_CHECK(gfx_point(g->x1, g->y1, g->step1, &lx, &ly, &ax, &ay));
    if (g->has_aux && !INT16_OK(g->aux)) return ERR_OVERFLOW;
    sb_gfx_paint_tile(ax, ay, t, len, g->has_aux && g->aux != -1 ? g->aux & 255 : -1, b, bl);
    sb_gfx_set_last(lx, ly);
    return ERR_NONE;
}

static error_t exec_paint(env_t *env, stmt_t *s) {
    double x1 = 0, y1 = 0;
    int aux = -1;
    value_t paint, bg;
    int has_paint = 0, has_bg = 0, color = -1;
    error_t err;
    EVAL_CHECK(gfx_eval_num(env, s->gfx.x1, &x1));
    EVAL_CHECK(gfx_eval_num(env, s->gfx.y1, &y1));
    if (s->gfx.color) { EVAL_CHECK(eval_expr(env, s->gfx.color, &paint)); has_paint = 1; }
    err = has_paint && paint.type != VAL_STRING ? val_to_integer(&paint, &color) : ERR_NONE;
    if (err == ERR_NONE) err = gfx_eval_color(env, s->gfx.aux, &aux);
    if (err == ERR_NONE && s->gfx.start) {
        err = eval_expr(env, s->gfx.start, &bg);
        has_bg = err == ERR_NONE;
    }
    if (err == ERR_NONE) {
        gfx_op_t g = { STMT_PAINT, x1, y1, 0, 0, color, aux, 1, s->gfx.color != NULL,
                       s->gfx.aux != NULL, s->gfx.step1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 };
        err = eval_paint(&g, has_paint ? &paint : NULL, has_bg ? &bg : NULL);
    }
    if (has_paint) val_clear(&paint);
    if (has_bg) val_clear(&bg);
    return err;
}

static error_t exec_gfx(env_t *env, stmt_t *s) {
    double x1 = 0, y1 = 0, x2 = 0, y2 = 0;
    int color, aux;

    if (s->type == STMT_PAINT) return exec_paint(env, s);

    /* Evaluate operands even when degraded, so side effects and type
     * errors behave the same with or without a tube. */
    if (s->gfx.x1) EVAL_CHECK(gfx_eval_num(env, s->gfx.x1, &x1));
    if (s->gfx.y1) EVAL_CHECK(gfx_eval_num(env, s->gfx.y1, &y1));
    if (s->gfx.x2) EVAL_CHECK(gfx_eval_num(env, s->gfx.x2, &x2));
    if (s->gfx.y2) EVAL_CHECK(gfx_eval_num(env, s->gfx.y2, &y2));
    EVAL_CHECK(gfx_eval_color(env, s->gfx.color, &color));
    EVAL_CHECK(gfx_eval_color(env, s->gfx.aux, &aux));
    gfx_op_t g = { s->type, x1, y1, x2, y2, color, aux, s->gfx.x1 != NULL, s->gfx.color != NULL,
                   s->gfx.aux != NULL, s->gfx.step1, s->gfx.step2, s->gfx.has_from, s->gfx.box,
                   s->gfx.preset, 0, 0, 0, 0, 0, 0 };
    if (s->type == STMT_LINE_G) {
        if (s->gfx.start) {
            value_t m;
            error_t err;
            EVAL_CHECK(eval_expr(env, s->gfx.start, &m));
            err = eval_line_style(&m);
            val_clear(&m);
            if (err != ERR_NONE) return err;
        }
        return eval_gfx(&g);
    }
    if (s->gfx.start) { EVAL_CHECK(gfx_eval_num(env, s->gfx.start, &g.start)); g.has_start = 1; }
    if (s->gfx.end) { EVAL_CHECK(gfx_eval_num(env, s->gfx.end, &g.end)); g.has_end = 1; }
    if (s->gfx.aspect) { EVAL_CHECK(gfx_eval_num(env, s->gfx.aspect, &g.aspect)); g.has_aspect = 1; }
    return eval_gfx(&g);
}

/* an element's bytes, as QuickBASIC keeps a number: an INTEGER 2, a
 * LONG and a SINGLE 4, a DOUBLE 8, little-endian -- a SINGLE's bits
 * moved by hand, so a NaN's (a sprite's bytes may make one) are not
 * quieted on the way */
int elem_bytes(val_type_t t) {
    return t == VAL_INTEGER ? 2 : t == VAL_LONG || t == VAL_SINGLE ? 4 : t == VAL_DOUBLE ? 8 : 0;
}

static uint32_t single_bits(double d) {
    uint64_t b;
    uint32_t sign;
    memcpy(&b, &d, 8);
    sign = (uint32_t)(b >> 32) & 0x80000000u;
    if (((b >> 52) & 0x7FF) == 0x7FF && (b & 0xFFFFFFFFFFFFFull))   /* a NaN: its payload */
        return sign | 0x7F800000u | (uint32_t)((b >> 29) & 0x7FFFFF);
    float f = (float)d;
    uint32_t r;
    memcpy(&r, &f, 4);
    return r;
}

static double single_of_bits(uint32_t r) {
    if ((r & 0x7F800000u) == 0x7F800000u && (r & 0x7FFFFF)) {
        uint64_t b = ((uint64_t)(r & 0x80000000u) << 32) | 0x7FF0000000000000ull |
                     ((uint64_t)(r & 0x7FFFFF) << 29);
        double d;
        memcpy(&d, &b, 8);
        return d;
    }
    float f;
    memcpy(&f, &r, 4);
    return f;
}

void elem_to_bytes(const value_t *v, val_type_t t, unsigned char *b) {
    uint32_t w = 0;
    if (t == VAL_DOUBLE) {
        double d = v->type == VAL_DOUBLE || v->type == VAL_SINGLE ? v->dval : v->ival;
        memcpy(b, &d, 8);               /* (SLOW-32 and its hosts: little-endian) */
        return;
    }
    if (t == VAL_SINGLE) w = single_bits(v->type == VAL_SINGLE || v->type == VAL_DOUBLE ? v->dval : v->ival);
    else w = (uint32_t)v->ival;
    for (int i = 0; i < elem_bytes(t); i++) b[i] = (unsigned char)(w >> (8 * i));
}

void elem_from_bytes(value_t *v, val_type_t t, const unsigned char *b) {
    uint32_t w = 0;
    if (t == VAL_DOUBLE) {
        double d;
        memcpy(&d, b, 8);
        *v = val_double(d);
        return;
    }
    for (int i = 0; i < elem_bytes(t); i++) w |= (uint32_t)b[i] << (8 * i);
    if (t == VAL_INTEGER) *v = val_integer((short)w);
    else if (t == VAL_LONG) *v = val_long((int)w);
    else { v->type = VAL_SINGLE; v->dval = single_of_bits(w); }
}

static error_t gfx_coord(double v, double *out);
static error_t gfx_point(double x, double y, int step, double *lx, double *ly, int *ax, int *ay);

/* PALETTE USING a(start): an INTEGER or a LONG for each of the mode's
 * colors (text's 16), all checked before any is used; at VGA LONGs only */
static error_t palette_using(sb_array_t *arr, int start) {
    int gfx = sb_gfx_mode(), n = gfx ? sb_gfx_colors() : 16, v[256];
    if (arr->elem_type != VAL_INTEGER && arr->elem_type != VAL_LONG) return ERR_TYPE_MISMATCH;
    if (!gfx && sb_gfx_degraded()) return ERR_NONE;
    if (gfx > 9 && arr->elem_type == VAL_INTEGER) return ERR_ILLEGAL_FUNCTION_CALL;
    if (arr->total - start < n) return ERR_ILLEGAL_FUNCTION_CALL;
    for (int i = 0; i < n; i++) {
        v[i] = arr->data[array_row_index(arr, start + i)].ival;
        if (!gfx && (v[i] < -1 || v[i] > 63)) return ERR_ILLEGAL_FUNCTION_CALL;
    }
    return sb_gfx_palette_using(v) < 0 ? ERR_ILLEGAL_FUNCTION_CALL : ERR_NONE;
}

error_t eval_gfx_getput(const gfx_op_t *g, const char *name, int nidx, const int *idx) {
    int x1, y1, x2, y2, start = 0, avail, sz, n;
    double lx, ly, mx = 0, my = 0;
    sb_array_t *arr;
    unsigned char *buf;
    error_t err = ERR_NONE;
    if (!sb_gfx_active() && g->box != GFX_PALETTE)
        return sb_gfx_degraded() ? ERR_NONE : ERR_ILLEGAL_FUNCTION_CALL;
    if (nidx) {
        value_t *e;
        EVAL_CHECK(eval_array_for(name, nidx, &arr));
        EVAL_CHECK(array_get(name, (int *)idx, nidx, &e));
        start = array_mem_index(arr, (int)(e - arr->data));
    } else if (!(arr = array_find(name)))
        return ERR_ILLEGAL_FUNCTION_CALL;
    if (!(sz = elem_bytes(arr->elem_type))) return ERR_TYPE_MISMATCH;
    if (g->box == GFX_PALETTE) return palette_using(arr, start);
    avail = (arr->total - start) * sz;
    EVAL_CHECK(gfx_point(g->x1, g->y1, g->step1, &lx, &ly, &x1, &y1));
    if (g->type == STMT_GFX_GET) {
        EVAL_CHECK(gfx_coord(g->x2, &mx));
        EVAL_CHECK(gfx_coord(g->y2, &my));
        if (g->step2) { mx += lx; my += ly; }  /* (relative to the first, as LINE's) */
        if (sb_gfx_map(mx, my, &x2, &y2) < 0) return ERR_OVERFLOW;
        sb_gfx_set_last(mx, my);
        int left = x1 < x2 ? x1 : x2, right = x1 < x2 ? x2 : x1;
        int top = y1 < y2 ? y1 : y2, bottom = y1 < y2 ? y2 : y1;
        n = sb_gfx_image_size(right - left + 1, bottom - top + 1);
        if (n > avail || left < 0 || top < 0)
            return ERR_ILLEGAL_FUNCTION_CALL;
        int ne = (n + sz - 1) / sz;
        if (!(buf = calloc((size_t)ne, (size_t)sz))) return ERR_OUT_OF_MEMORY;
        /* (the last element's bytes past the image kept as they are) */
        elem_to_bytes(&arr->data[array_row_index(arr, start + ne - 1)], arr->elem_type, buf + (ne - 1) * sz);
        sb_gfx_get(left, top, right, bottom, buf);
        for (int i = 0; i < ne; i++) {
            value_t nv, *slot = &arr->data[array_row_index(arr, start + i)];
            elem_from_bytes(&nv, arr->elem_type, buf + i * sz);
            val_clear(slot);
            *slot = nv;
        }
        free(buf);
        return ERR_NONE;
    }
    sb_gfx_set_last(lx, ly);
    if (!(buf = malloc((size_t)avail + 1))) return ERR_OUT_OF_MEMORY;
    for (int i = 0; start + i < arr->total; i++)
        elem_to_bytes(&arr->data[array_row_index(arr, start + i)], arr->elem_type, buf + i * sz);
    if (sb_gfx_put(x1, y1, buf, avail, g->box) < 0) err = ERR_ILLEGAL_FUNCTION_CALL;
    free(buf);
    return err;
}

static error_t exec_gfx_getput(env_t *env, stmt_t *s) {
    double x1 = 0, y1 = 0, x2 = 0, y2 = 0;
    int idx[MAX_ARRAY_DIMS];
    expr_t *t = s->gfx.target;
    if (t->call.nargs > MAX_ARRAY_DIMS) return ERR_WRONG_DIMS;
    if (s->gfx.x1) EVAL_CHECK(gfx_eval_num(env, s->gfx.x1, &x1));
    if (s->gfx.y1) EVAL_CHECK(gfx_eval_num(env, s->gfx.y1, &y1));
    if (s->gfx.x2) EVAL_CHECK(gfx_eval_num(env, s->gfx.x2, &x2));
    if (s->gfx.y2) EVAL_CHECK(gfx_eval_num(env, s->gfx.y2, &y2));
    for (int i = 0; i < t->call.nargs; i++) EVAL_CHECK(gfx_eval_int(env, t->call.args[i], &idx[i]));
    gfx_op_t g = { s->type, x1, y1, x2, y2, -1, -1, 1, 0, 0, s->gfx.step1, s->gfx.step2, 1,
                   s->gfx.box, 0 };
    return eval_gfx_getput(&g, t->call.name, t->call.nargs, idx);
}

/* DRAW s$ -- for compiled code too: a string, else Type mismatch; a
 * command it has not, Illegal function call; no screen, as the other
 * graphics statements */
error_t eval_draw(const value_t *v) {
    if (v->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    if (!sb_gfx_active())
        return sb_gfx_degraded() ? ERR_NONE : ERR_ILLEGAL_FUNCTION_CALL;
    return sb_gfx_draw(v->sval->data, v->sval->len) < 0 ? ERR_ILLEGAL_FUNCTION_CALL : ERR_NONE;
}

/* SCREEN mode -- for compiled code too */
/* a mode's text, as QBasic sets it on a VGA (probed): 40 columns in the
 * 320-pixel modes, 80 in the rest; 30 rows at 480 lines, 25 elsewhere.
 * SCREEN 0 from a graphics mode takes that mode's columns and 25 rows,
 * from text keeps the text's.  Every SCREEN clears it, cursor home. */
static int mode_cols(int mode) { return mode == 1 || mode == 7 || mode == 13 ? 40 : 80; }

static void screen_text(int mode, int prev) {
    extern int console_width;
    color_plain();              /* (every SCREEN that changes something, QBasic) */
    if (mode || prev) {
        console_width = mode_cols(mode ? mode : prev);
        scr_rows = mode == 11 || mode == 12 ? 30 : 25;
    }
    view_top = 1;
    view_bottom = scr_rows - 1;
    scr_pages_off();
    if (!mode) sb_term_cls();
    scr_clear_rows(1, scr_rows);
    print_col = 0;
    print_row = 1;
    key_line_draw();
}

error_t eval_screen(int mode) {
    int prev = sb_gfx_mode(), r;
    if (!INT16_OK(mode)) return ERR_OVERFLOW;
    if (mode == prev) return ERR_NONE;  /* (the mode it is in: nothing is cleared, QBasic) */
    r = sb_gfx_screen(mode);
    if (r == -2)
        return ERR_ILLEGAL_FUNCTION_CALL;
    if (r == 0) screen_text(mode, prev);
    return ERR_NONE;    /* denied tube already printed its message */
}

/* PSET, PRESET, LINE, CIRCLE, PAINT, PALETTE, their operands evaluated
 * (an absent color -1) -- for compiled code too */
/* a coordinate as a statement takes it: under a WINDOW the world's, as
 * it is; else a pixel's, rounded as CINT rounds (each one, before STEP
 * adds it) */
static error_t gfx_coord(double v, double *out) {
    int i;
    if (sb_gfx_windowed()) { *out = v; return ERR_NONE; }
    if (!sb_gfx_cint(v, &i)) return ERR_OVERFLOW;
    *out = i;
    return ERR_NONE;
}

/* [STEP](x, y): the world's point (STEP's from the last), and its pixel */
static error_t gfx_point(double x, double y, int step, double *lx, double *ly, int *ax, int *ay) {
    EVAL_CHECK(gfx_coord(x, lx));
    EVAL_CHECK(gfx_coord(y, ly));
    if (step) {
        double px, py;
        sb_gfx_last(&px, &py);
        *lx += px;
        *ly += py;
    }
    if (sb_gfx_map(*lx, *ly, ax, ay) == 0) return ERR_NONE;
    sb_gfx_set_last(*lx, *ly);          /* (set though there is no such pixel) */
    return ERR_OVERFLOW;
}

/* a color given: an INTEGER's low byte (none is -1) */
static error_t gfx_color(int has, int *c) {
    if (!has) return ERR_NONE;
    if (!INT16_OK(*c)) return ERR_OVERFLOW;
    *c &= 255;
    return ERR_NONE;
}

error_t eval_gfx(const gfx_op_t *g) {
    int color = g->color, aux = g->aux, ax, ay, bx, by;
    double lx, ly, mx, my;
    if (!sb_gfx_active()) {
        if (g->type == STMT_PALETTE) {  /* (text mode: checked as QBasic does, kept no further) */
            int a = 0;
            if (g->has_x1) {
                value_t t = val_double(g->x1);
                EVAL_CHECK(val_to_integer(&t, &a));
                EVAL_CHECK(gfx_color(1, &a));
            }
            return a < 0 || a > 15 || color < -1 || color > 63 ? ERR_ILLEGAL_FUNCTION_CALL : ERR_NONE;
        }
        if (sb_gfx_degraded())
            return ERR_NONE;            /* no tube: statements no-op */
        return ERR_ILLEGAL_FUNCTION_CALL;  /* no SCREEN yet */
    }

    if (g->type != STMT_PALETTE) {      /* (-1 is as none, but to PSET and PRESET) */
        EVAL_CHECK(gfx_color(g->has_color && (color != -1 || g->type == STMT_PSET), &color));
        EVAL_CHECK(gfx_color(g->has_aux && aux != -1, &aux));
    }
    switch (g->type) {
        case STMT_VIEW: {
            int v[4] = { 0, 0, 0, 0 };
            double c[4] = { g->x1, g->y1, g->x2, g->y2 };
            if (g->has_from)
                for (int i = 0; i < 4; i++) {
                    value_t t = val_double(c[i]);
                    EVAL_CHECK(val_to_integer(&t, &v[i]));
                }
            if (sb_gfx_view(g->has_from, g->box, v[0], v[1], v[2], v[3],
                            color, aux) < 0)
                return ERR_ILLEGAL_FUNCTION_CALL;
            break;
        }
        case STMT_WINDOW:
            if (sb_gfx_window(g->has_from, g->box, g->x1, g->y1, g->x2, g->y2) < 0)
                return ERR_ILLEGAL_FUNCTION_CALL;
            break;
        case STMT_PSET:
            EVAL_CHECK(gfx_point(g->x1, g->y1, g->step1, &lx, &ly, &ax, &ay));
            /* PRESET without a color erases (background); with one it
             * draws that color, same as PSET */
            sb_gfx_pset(ax, ay, (g->preset && !g->has_color) ? 0 : color);
            sb_gfx_set_last(lx, ly);
            break;
        case STMT_LINE_G:
            if (g->has_from)
                EVAL_CHECK(gfx_point(g->x1, g->y1, g->step1, &lx, &ly, &ax, &ay));
            else {
                sb_gfx_last(&lx, &ly);
                if (sb_gfx_map(lx, ly, &ax, &ay) < 0) return ERR_OVERFLOW;
            }
            /* STEP on the second point is relative to the first */
            EVAL_CHECK(gfx_coord(g->x2, &mx));
            EVAL_CHECK(gfx_coord(g->y2, &my));
            if (g->step2) { mx += lx; my += ly; }
            if (sb_gfx_map(mx, my, &bx, &by) < 0) return ERR_OVERFLOW;
            sb_gfx_line(ax, ay, bx, by, color, g->box);
            sb_gfx_set_last(mx, my);
            break;
        case STMT_CIRCLE: {
            int r, arc = g->has_start || g->has_end;
            double s = g->has_start ? g->start : 0, e = g->has_end ? g->end : 0;
            value_t t;
            EVAL_CHECK(gfx_point(g->x1, g->y1, g->step1, &lx, &ly, &ax, &ay));
            sb_gfx_set_last(lx, ly);
            t = val_double(g->x2 * sb_gfx_xscale());   /* (the world's radius: across) */
            EVAL_CHECK(val_to_integer(&t, &r));
            if (!INT16_OK(r)) return ERR_OVERFLOW;
            if (r < 0 || (g->has_color && g->color < -1)) return ERR_ILLEGAL_FUNCTION_CALL;
            /* the arc's angles -2pi..2pi (a negative one's end joined to the
             * center); no end: all the way round */
            if (s < -2 * 3.1415926535897932 - 1e-6 || s > 2 * 3.1415926535897932 + 1e-6 ||
                e < -2 * 3.1415926535897932 - 1e-6 || e > 2 * 3.1415926535897932 + 1e-6)
                return ERR_ILLEGAL_FUNCTION_CALL;
            if (arc && !g->has_end) e = 2 * 3.1415926535897932;
            sb_gfx_circle(ax, ay, r, color, g->has_aspect ? g->aspect : sb_gfx_aspect(),
                          arc, fabs(s), fabs(e), s < 0, e < 0);
            break;
        }
        case STMT_PAINT:
            EVAL_CHECK(gfx_point(g->x1, g->y1, g->step1, &lx, &ly, &ax, &ay));
            sb_gfx_paint(ax, ay, color, g->has_aux ? aux : -1);
            sb_gfx_set_last(lx, ly);
            break;
        case STMT_PALETTE:
            if (g->has_x1) {
                int attr;
                value_t t = val_double(g->x1);
                EVAL_CHECK(val_to_integer(&t, &attr));
                EVAL_CHECK(gfx_color(1, &attr));
                if (sb_gfx_palette(attr, color) < 0) return ERR_ILLEGAL_FUNCTION_CALL;
            } else
                sb_gfx_palette(-1, 0);
            break;
        default:
            return ERR_INTERNAL;
    }
    return ERR_NONE;
}

static error_t eval_int_of(env_t *env, expr_t *e, int *out);

static error_t exec_locate(env_t *env, stmt_t *s) {
    value_t rv = val_integer(eval_cursor_row()), cv = val_integer(eval_cursor_col());
    if (s->locate_stmt.row) EVAL_CHECK(eval_expr(env, s->locate_stmt.row, &rv));
    if (s->locate_stmt.col) {
        error_t err = eval_expr(env, s->locate_stmt.col, &cv);
        if (err != ERR_NONE) {
            val_clear(&rv);
            return err;
        }
    }
    int row, col;
    error_t err = val_to_integer(&rv, &row);
    if (err == ERR_NONE) err = val_to_integer(&cv, &col);
    val_clear(&rv);
    val_clear(&cv);
    if (err != ERR_NONE) return err;
    return eval_locate(row, col);
}

/* the cursor: a LOCATE's row or column left out keeps it */
/* (a line filled to its last column: the next line's start, as QBasic
 * reports it -- the bottom of the viewport still its bottom, and from
 * the last row, below the viewport, the viewport's bottom) */
int eval_cursor_row(void) {
    extern int console_width;
    if (console_width > 0 && print_col >= console_width) {
        if (print_row < view_bottom) return print_row + 1;
        if (print_row > view_bottom) return view_bottom;
    }
    return print_row;
}
int eval_cursor_col(void) {
    extern int console_width;
    return console_width > 0 && print_col >= console_width ? 1 : print_col + 1;
}

/* SCREEN(row, col[, attribute]): the character there, or (attribute not
 * 0) its attribute -- for compiled code too */
error_t eval_screen_at(int row, int col, int attr, value_t *out) {
    extern int console_width;
    int cols = console_width > 0 ? console_width : 80;
    if (row < 1 || row > scr_rows || col < 1 || col > cols || col > SCR_COLS)
        return ERR_ILLEGAL_FUNCTION_CALL;
    if (sb_gfx_on)                      /* (what the picture shows there; no attribute) */
        *out = val_integer(attr ? 0 : sb_gfx_text_at(row - 1, col - 1, scr_rows));
    else *out = val_integer(attr ? scr_read_at(row - 1, col - 1) : scr_read_ch(row - 1, col - 1));
    return ERR_NONE;
}

/* the text screen at B800 (machine.c): byte k of its cells, a character
 * then an attribute each, a row of the width's cells after another --
 * read (v < 0), or written and shown */
int eval_text_byte(int k, int v) {
    extern int console_width;
    int cols = console_width > 0 && console_width <= SCR_COLS ? console_width : 80;
    int size = (2 * cols * scr_rows | 0xFF) + 1;        /* (a page's: 4096, 2048 of 40 columns) */
    int page = k / size, cell = k % size / 2, row = cell / cols, col = cell % cols;
    if (row >= scr_rows || page >= SCR_PAGES) return 0;
    if (page != scr_apage) {            /* (a page not printed to: its copy) */
        scr_page_t *pg = v < 0 ? scr_page[page] : scr_page_at(page);
        int p;
        if (!pg) return v >= 0 ? 0 : k & 1 ? 7 : ' ';
        p = pg->map[row];
        if (v < 0) return col < pg->len[p] ? (k & 1 ? pg->at : pg->ch)[p][col] : k & 1 ? pg->blank[p] : ' ';
        while (pg->len[p] <= col) {
            pg->ch[p][pg->len[p]] = ' ';
            pg->at[p][pg->len[p]++] = pg->blank[p];
        }
        (k & 1 ? pg->at : pg->ch)[p][col] = (unsigned char)v;
        if (page == scr_vpage && !sb_gfx_on)
            sb_term_putat(row + 1, col + 1, pg->ch[p][col], pg->at[p][col], print_row, print_col + 1);
        return v;
    }
    if (v < 0) return k & 1 ? scr_read_at(row, col) : scr_read_ch(row, col);
    {
        int p = scr_map[row];
        scr_extend(p, col);
        if (k & 1) scr_at[p][col] = (unsigned char)v;
        else scr_ch[p][col] = (unsigned char)v;
        if (!scr_hidden)
            sb_term_putat(row + 1, col + 1, scr_ch[p][col], scr_at[p][col], print_row, print_col + 1);
    }
    return v;
}

int eval_text_cols(void) {
    extern int console_width;
    return console_width > 0 ? console_width : 80;
}

int eval_text_rows(void) { return scr_rows; }

/* the rows a terminal scrolls: the viewport's, where that is not all of it */
static void scr_region(int partial) {
    if (screen_tty < 0) screen_tty = isatty(1);
    if (!screen_tty || scr_hidden || sb_gfx_mode()) return;
    sb_term_scroll(partial || key_line_on ? view_top : 0, view_bottom, eval_cursor_row(), eval_cursor_col());
}

/* VIEW PRINT [top TO bottom] (none: all the rows) -- for compiled code too */
error_t eval_view_print(int has, int top, int bottom) {
    if (!has) { top = 1; bottom = scr_rows; }
    if (!INT16_OK(top) || !INT16_OK(bottom)) return ERR_OVERFLOW;
    if (top < 1 || bottom > scr_rows || top > bottom) return ERR_ILLEGAL_FUNCTION_CALL;
    view_top = top;
    view_bottom = bottom;
    print_row = top;
    print_col = 0;
    scr_region(has);
    return ERR_NONE;
}

/* WIDTH's rows: what a VGA's text has -- 25, 43
 * or 50, and at 480 lines (SCREEN 11, 12) 30 or 60 too (QBasic, probed).
 * Another number than it had: the screen cleared, page 0, the viewport all of it
 * but the last row */
static error_t width_rows(int rows) {
    int m = sb_gfx_mode();
    if (rows != 25 && rows != 43 && rows != 50 &&
        !((rows == 30 || rows == 60) && (m == 11 || m == 12)))
        return ERR_ILLEGAL_FUNCTION_CALL;
    if (rows == scr_rows) return ERR_NONE;
    if (!m) scr_pages_off();            /* (page 0 again, written and shown) */
    scr_rows = rows;
    view_top = 1;
    view_bottom = rows > 1 ? rows - 1 : 1;
    int a = sb_term_attr();
    color_plain();
    eval_cls();
    color_back(a);
    return ERR_NONE;
}

/* LOCATE row, col, made integers -- for compiled code too: a row in the
 * text viewport, or the last (QBasic) */
error_t eval_locate(int row, int col) {
    if (!INT16_OK(row) || !INT16_OK(col)) return ERR_OVERFLOW;
    if (row < 1 || col < 1 || col > eval_text_cols()) return ERR_ILLEGAL_FUNCTION_CALL;
    if ((row < view_top || row > view_bottom) && (row != scr_rows || key_line_on))
        return ERR_ILLEGAL_FUNCTION_CALL;
    scr_locate_term(row, col);
    print_col = col - 1;
    print_row = row;
    return ERR_NONE;
}

static error_t exec_color(env_t *env, stmt_t *s) {
    int fg = 7;
    int bg = 0;
    EVAL_CHECK(eval_color_begin());
    if (s->color_stmt.has_fg) {
        value_t fv;
        EVAL_CHECK(eval_expr(env, s->color_stmt.fg, &fv));
        error_t err = val_to_integer(&fv, &fg);
        val_clear(&fv);
        if (err != ERR_NONE) return err;
        EVAL_CHECK(eval_color_fg(fg));
    }
    if (s->color_stmt.has_bg) {
        value_t bv;
        EVAL_CHECK(eval_expr(env, s->color_stmt.bg, &bv));
        error_t err = val_to_integer(&bv, &bg);
        val_clear(&bv);
        if (err != ERR_NONE) return err;
        EVAL_CHECK(eval_color_bg(bg));
    }
    eval_color(fg, bg, s->color_stmt.has_fg, s->color_stmt.has_bg);
    return ERR_NONE;
}

/* COLOR's colors, each 0 to 15, then COLOR -- for compiled code too.  In
 * graphics (probed): SCREEN 2 and 11 have no COLOR at all; 7, 8, 9, 12 and
 * 13 take a foreground, what a drawing with no color of its own draws in (to
 * 255 in 13); 7, 8 and 9 a background, what attribute 0 shows (9's one
 * of 64); 12 and 13 no background, the foreground already in force by then; SCREEN 1's are its background and palette, drawing left in 3. */
error_t eval_color_begin(void) {
    int m = sb_gfx_mode();
    return m == 2 || m == 11 ? ERR_ILLEGAL_FUNCTION_CALL : ERR_NONE;
}

error_t eval_color_fg(int c) {
    int m = sb_gfx_mode();
    if (!INT16_OK(c)) return ERR_OVERFLOW;
    if (c < 0 || c > (m == 13 || m == 1 ? 255 : m ? 15 : 31)) return ERR_ILLEGAL_FUNCTION_CALL;
    if (m == 1) sb_gfx_cga_colors(c, -1);
    else if (m) sb_gfx_set_fg(c);
    return ERR_NONE;
}

error_t eval_color_bg(int c) {
    int m = sb_gfx_mode();
    if (!INT16_OK(c)) return ERR_OVERFLOW;
    if (m == 12 || m == 13 || c < 0 || c > (m == 1 ? 255 : m == 9 ? 63 : 15)) return ERR_ILLEGAL_FUNCTION_CALL;
    if (m == 1) sb_gfx_cga_colors(-1, c);
    else if (m) sb_gfx_palette(0, c);
    return ERR_NONE;
}

void eval_color(int fg, int bg, int has_fg, int has_bg) {
    int m = sb_gfx_mode();
    if (m != 1) sb_term_color(fg, bg, has_fg, has_bg && !m);
}

/* Resolve an lvalue expression to a pointer to its storage.
   Supports: simple variable, array element, record field. */
static error_t resolve_lvalue(env_t *env, expr_t *e, value_t **out) {
    switch (e->type) {
    case EXPR_VARIABLE: {
        value_t *v = env_get(env, e->var.name);
        if (!v) {
            /* Auto-create with default type */
            value_t def = {.type = e->var.var_type};
            env_set(env, e->var.name, &def);
            v = env_get(env, e->var.name);
        }
        *out = v;
        return ERR_NONE;
    }
    case EXPR_CALL: {
        /* Array element access */
        int indices[MAX_ARRAY_DIMS];
        if (e->call.nargs > MAX_ARRAY_DIMS) return ERR_WRONG_DIMS;
        for (int i = 0; i < e->call.nargs; i++) {
            value_t iv;
            error_t err = eval_expr(env, e->call.args[i], &iv);
            if (err != ERR_NONE) return err;
            err = val_to_integer(&iv, &indices[i]);
            val_clear(&iv);
            if (err != ERR_NONE) return err;
        }
        if (!array_find(e->call.name)) {
            if (array_gone(e->call.name)) return ERR_SUBSCRIPT_OUT_OF_RANGE;
            array_implicit(e->call.name, e->call.nargs);
        }
        return array_get(e->call.name, indices, e->call.nargs, out);
    }
    case EXPR_FIELD_ACCESS:
        return field_slot(env, e->field.var_name, e->field.field_name,
                          e->field.elem, out, NULL, NULL, NULL);
    default:
        return ERR_TYPE_MISMATCH;
    }
}

/* VARPTR(x), VARSEG(x), SADD(x$): where x is (machine.c).  An offset is
 * an INTEGER, as QBasic gives it: past 32767, negative. */
int eval_is_addr(const char *name) {
    return strcmp(name, "VARPTR") == 0 || strcmp(name, "VARSEG") == 0 || strcmp(name, "SADD") == 0 ||
           strcmp(name, "VARPTR$") == 0;
}

/* VARPTR$: the variable's type code, then its offset */
value_t eval_varptr_str(val_type_t t, int off) {
    char b[3];
    b[0] = (char)(t == VAL_INTEGER ? 2 : t == VAL_LONG ? 20 : t == VAL_SINGLE ? 4 : t == VAL_DOUBLE ? 8 : 3);
    b[1] = (char)off;
    b[2] = (char)(off >> 8);
    return val_string(b, 3);
}

error_t eval_play(const value_t *s) {
    if (s->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    return music_play(s->sval->data, s->sval->len);
}

/* SOUND f, d (probed): a frequency 37 to 32767, or 0 for none, and an INTEGER's Overflow past
 * that, a duration of 0 to 65535 clock ticks; no speaker, and it does not
 * wait, for itself or for music */
error_t eval_sound(const value_t *freq, const value_t *dur) {
    int f;
    double d;
    if (freq->type == VAL_STRING || dur->type == VAL_STRING) return ERR_TYPE_MISMATCH;
    EVAL_CHECK(val_to_integer(freq, &f));
    if (f > 32767) return ERR_OVERFLOW;
    if (f < 37 && f != 0) return ERR_ILLEGAL_FUNCTION_CALL;
    EVAL_CHECK(val_to_double(dur, &d));
    if (d < 0 || d > 65535) return ERR_ILLEGAL_FUNCTION_CALL;
    music_sound(d / 18.2);
    return ERR_NONE;
}

error_t eval_addr_result(const char *fn, int seg, int off, value_t *out) {
    *out = val_integer(fn[3] == 'S' ? seg : (short)off);      /* (VAR"S"EG) */
    return ERR_NONE;
}

/* field e (a.b.c), root the value of what it starts from (a): the
 * field's value, and where it begins in the bytes of the root */
static error_t field_in(const expr_t *e, value_t *root, value_t **out, int *byte) {
    const expr_t *of = e->field.elem;
    value_t *v = root;
    int fi;
    *byte = 0;
    if (of && of->type == EXPR_FIELD_ACCESS) EVAL_CHECK(field_in(of, root, &v, byte));
    if (!v || v->type != VAL_RECORD) return of ? ERR_TYPE_MISMATCH : ERR_UNDEFINED_VAR;
    fi = find_field_index(&type_defs[v->rval->type_idx], e->field.field_name);
    if (fi < 0) return ERR_UNDEFINED_FIELD;
    *byte += pc_field_at(v->rval, fi);
    *out = &v->rval->fields[fi];
    return ERR_NONE;
}

static error_t eval_addr(env_t *env, expr_t *e, value_t *out) {
    expr_t *a = e->call.args[0];
    const char *fn = e->call.name;
    int sadd = fn[0] == 'S', seg, off, byte = 0;
    value_t *v;
    const char *arr_name = NULL;
    if (a->type == EXPR_FIELD_ACCESS && !sadd) {
        expr_t *el = expr_field_root(a);
        value_t *f;
        if (el) { EVAL_CHECK(resolve_lvalue(env, el, &v)); arr_name = el->call.name; }
        else v = env_get(env, a->field.var_name);
        EVAL_CHECK(field_in(a, v, &f, &byte));
    } else if (a->type == EXPR_VARIABLE || (a->type == EXPR_CALL && !find_proc(a->call.name))) {
        EVAL_CHECK(resolve_lvalue(env, a, &v));
        if (a->type == EXPR_CALL) arr_name = a->call.name;
    } else
        return ERR_ILLEGAL_FUNCTION_CALL;
    if (sadd) {
        if (v->type != VAL_STRING) return ERR_TYPE_MISMATCH;
        EVAL_CHECK(pc_addr_chars(PC_VALUE, v, &seg, &off));
    } else if (arr_name) {
        sb_array_t *arr = array_find(arr_name);
        if (!arr) return ERR_SUBSCRIPT_OUT_OF_RANGE;
        EVAL_CHECK(pc_addr_elem(arr, (int)(v - arr->data), byte, &seg, &off));
    } else
        EVAL_CHECK(pc_addr_var(PC_VALUE, v, env_fixlen(env, a->type == EXPR_VARIABLE ? a->var.name : a->field.var_name),
                               byte, &seg, &off));
    if (strcmp(fn, "VARPTR$") == 0) {
        *out = eval_varptr_str(v->type, off);
        return ERR_NONE;
    }
    return eval_addr_result(fn, seg, off, out);
}

/* var.field, or the field of elem (an element, or a field that is a
 * record): the field's storage, and its type */
static error_t field_slot(env_t *env, const char *var, const char *field,
                          expr_t *elem, value_t **out, val_type_t *ftype, int *flen, value_t **recp) {
    value_t *v;
    if (elem) EVAL_CHECK(resolve_lvalue(env, elem, &v));
    else v = env_get(env, var);
    if (!v || v->type != VAL_RECORD) return elem ? ERR_TYPE_MISMATCH : ERR_UNDEFINED_VAR;
    const type_def_t *td = &type_defs[v->rval->type_idx];
    int fi = find_field_index(td, field);
    if (fi < 0) return ERR_UNDEFINED_FIELD;
    *out = &v->rval->fields[fi];
    if (recp) *recp = v;
    if (ftype) *ftype = td->shape->fields[fi].type;
    if (flen) *flen = td->shape->fields[fi].type == VAL_STRING ? td->shape->fields[fi].len : 0;
    return ERR_NONE;
}

/* the fixed length of the storage lvalue e names (a STRING * n variable,
 * element or field), else 0 */
static int lvalue_fixlen(env_t *env, expr_t *e) {
    if (e->type == EXPR_VARIABLE)
        return env_fixlen(env, e->var.name);
    if (e->type == EXPR_CALL) {
        sb_array_t *arr = array_find(e->call.name);
        return arr ? arr->fixlen : 0;
    }
    if (e->type == EXPR_FIELD_ACCESS) {
        value_t *f;
        int n = 0;
        if (field_slot(env, e->field.var_name, e->field.field_name, e->field.elem,
                       &f, NULL, &n, NULL) != ERR_NONE)
            return 0;
        return n;
    }
    return 0;
}

/* Check if an lvalue expression refers to a CONST variable */
static int lvalue_is_const(env_t *env, expr_t *e) {
    if (e->type == EXPR_VARIABLE)
        return env_is_const(env, e->var.name);
    if (e->type == EXPR_FIELD_ACCESS && !expr_field_root(e))
        return env_is_const(env, e->field.var_name);
    return 0;
}

/* X = e, before e is evaluated: X is no CONST */
error_t eval_assign_check(env_t *env, const char *name) {
    if (env_is_const(env, name))
        return ERR_CONST_REASSIGN;
    return ERR_NONE;
}

error_t eval_assign_store(env_t *env, const char *name, const value_t *v) {
    var_entry_t *e = env_entry(env, name);
    if (!e) return ERR_OUT_OF_MEMORY;
    return store_fixed(e->link ? e->link : &e->value, v, e->fixlen);
}

static error_t exec_assign(env_t *env, stmt_t *s) {
    EVAL_CHECK(eval_assign_check(env, s->assign.name));
    value_t v;
    EVAL_CHECK(eval_expr(env, s->assign.value, &v));
    error_t err = eval_assign_store(env, s->assign.name, &v);
    val_clear(&v);
    return err;
}

/* FOR, as QuickBASIC runs it: the start, the limit and the step are
 * evaluated once, in that order, and each made the control variable's
 * type (FOR I% = 1 TO 3.5 goes to 4) before the variable is set; the
 * variable is the counter, so the body may change it, and NEXT adds the
 * step to whatever it holds.
 *
 * A NEXT that is the only one of its FOR, in FOR's own block, is that
 * FOR's however it is reached: each FOR has one frame in its activation,
 * made when it runs and kept (a RETURN or GOTO out of the loop leaves
 * nothing behind that another NEXT could find).  QBasic loads only such
 * programs.  The others (code_t's loose) are line-numbered BASIC's, and
 * match as GW-BASIC does: the frames are a stack, and NEXT steps the
 * topmost of its variable (the top one if it names none), dropping those
 * above it, so two FORs may share a NEXT (checkers).  A FOR there
 * replaces only a frame of its own, with those above it: an inner FOR of
 * the same variable leaves the outer loop running (NBS P054). */
/* for_slot_t: eval.h */

static int for_in_range(double v, const for_slot_t *f) {
    return f->step >= 0 ? v <= f->limit : v >= f->limit;
}

static error_t for_set(env_t *env, stmt_t *s, double v) {
    value_t nv = val_double(v);
    return store_into(env_get(env, s->for_stmt.var_name), &nv);
}

/* v as a counter of that type holds it */
static error_t for_number(const value_t *v, val_type_t type, double *out) {
    value_t x = val_default(type);
    EVAL_CHECK(store_into(&x, v));
    *out = VAL_IS_INT(type) ? (double)x.ival : x.dval;
    return ERR_NONE;
}

static error_t for_start(env_t *env, stmt_t *s, for_slot_t *f, int *runs) {
    if (env_is_const(env, s->for_stmt.var_name))
        return ERR_CONST_REASSIGN;
    value_t start_val, end_val, step_val;
    EVAL_CHECK(eval_expr(env, s->for_stmt.start, &start_val));
    error_t err = eval_expr(env, s->for_stmt.end, &end_val);
    if (err != ERR_NONE) { val_clear(&start_val); return err; }
    if (s->for_stmt.step) {
        err = eval_expr(env, s->for_stmt.step, &step_val);
        if (err != ERR_NONE) {
            val_clear(&start_val);
            val_clear(&end_val);
            return err;
        }
    } else {
        step_val = val_integer(1);
    }
    double counter;
    value_t *cv = env_get(env, s->for_stmt.var_name);
    val_type_t type = cv ? cv->type : s->for_stmt.var_type;
    error_t cerr = for_number(&start_val, type, &counter);
    if (cerr == ERR_NONE) cerr = for_number(&end_val, type, &f->limit);
    if (cerr == ERR_NONE) cerr = for_number(&step_val, type, &f->step);
    val_clear(&start_val);
    val_clear(&end_val);
    val_clear(&step_val);
    if (cerr != ERR_NONE) return cerr;
    EVAL_CHECK(for_set(env, s, counter));
    *runs = for_in_range(counter, f);
    return ERR_NONE;
}

static error_t for_next(env_t *env, stmt_t *s, for_slot_t *f, int *again) {
    value_t *cv;
    if (f->var && f->gen == env_generation) {
        cv = f->var;
    } else {
        /* (a NEXT with no loop running reaches a CONST the failed FOR
         * did not count: it must not step it either) */
        if (env_is_const(env, s->for_stmt.var_name))
            return ERR_CONST_REASSIGN;
        cv = f->var = env_get(env, s->for_stmt.var_name);
        f->gen = env_generation;
    }
    double v = 0.0;
    /* the variable as FOR made it: stepped where it lives */
    if (cv && VAL_IS_INT(cv->type)) {
        v = (double)cv->ival + f->step;
        if (!(v <= 2147483647.0 && v >= -2147483648.0) || v != (double)(int)v ||
            (cv->type == VAL_INTEGER && !INT16_OK(v))) {
            EVAL_CHECK(for_set(env, s, v));       /* rounds, or overflows */
            cv = env_get(env, s->for_stmt.var_name);
            if (cv) EVAL_CHECK(val_to_double(cv, &v));
        } else {
            cv->ival = (int)v;
        }
    } else if (cv && VAL_IS_FLOAT(cv->type)) {
        cv->dval = for_step(cv->dval, f->step, f->limit, cv->type == VAL_SINGLE, again);
        return ERR_NONE;
    } else {
        if (cv) EVAL_CHECK(val_to_double(cv, &v));
        v += f->step;
        EVAL_CHECK(for_set(env, s, v));
        cv = env_get(env, s->for_stmt.var_name);
        if (cv) EVAL_CHECK(val_to_double(cv, &v));
    }
    *again = for_in_range(v, f);
    return ERR_NONE;
}

/* v, a CASE's value, compared with the SELECT's test.  An INTEGER or LONG
 * test has the value made its type first, rounded or an Overflow: with I%
 * 3, CASE 3.4 matches and CASE 40000 cannot be (QBasic).  v is cleared */
static error_t case_compare(const value_t *test, value_t *v, int *cmp) {
    error_t err = eval_case_value(test->type, v);
    if (err == ERR_NONE) err = val_compare(test, v, cmp);
    val_clear(v);
    return err;
}

error_t eval_case_value(val_type_t test, value_t *v) {
    value_t x;
    if (!VAL_IS_INT(test) || v->type == test) return ERR_NONE;
    x = val_default(test);
    EVAL_CHECK(store_into(&x, v));
    *v = x;
    return ERR_NONE;
}

static error_t case_match(env_t *env, const case_match_t *m, const value_t *test, int *found) {
    value_t v, hi;
    int cmp;
    error_t err;
    EVAL_CHECK(eval_expr(env, m->expr1, &v));
    if (m->match_type == 1) {               /* a TO b: both worked out, then compared */
        int cmp_hi;
        if ((err = eval_expr(env, m->expr2, &hi)) != ERR_NONE) { val_clear(&v); return err; }
        if ((err = case_compare(test, &v, &cmp)) != ERR_NONE) { val_clear(&hi); return err; }
        EVAL_CHECK(case_compare(test, &hi, &cmp_hi));
        *found = cmp >= 0 && cmp_hi <= 0;
        return ERR_NONE;
    }
    EVAL_CHECK(case_compare(test, &v, &cmp));
    switch (m->match_type == 2 ? m->is_op : CMP_EQ) {
        case CMP_EQ: *found = cmp == 0; break;
        case CMP_NE: *found = cmp != 0; break;
        case CMP_LT: *found = cmp < 0; break;
        case CMP_GT: *found = cmp > 0; break;
        case CMP_LE: *found = cmp <= 0; break;
        case CMP_GE: *found = cmp >= 0; break;
    }
    return ERR_NONE;
}

/* SELECT CASE: *which is the index of the first clause that matches --
 * a CASE ELSE does, wherever it stands -- or the number of clauses */
static int select_next;         /* where RESUME NEXT goes from an error in it: clause n's
                                 * body from n's test, past the last from the value's (QBasic) */
static error_t select_match(env_t *env, stmt_t *s, int *which) {
    value_t test;
    error_t err = ERR_NONE;
    int k = 0, found = 0;
    select_next = -1;
    EVAL_CHECK(eval_expr(env, s->select_stmt.test_expr, &test));
    for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next, k++) {
        found = c->is_else;
        select_next = k;
        for (int i = 0; i < c->nmatches && !found && err == ERR_NONE; i++)
            err = case_match(env, &c->matches[i], &test, &found);
        if (found || err != ERR_NONE) break;
    }
    val_clear(&test);
    *which = k;
    return err;
}

static error_t exec_const(env_t *env, stmt_t *s) {
    value_t v;
    EVAL_CHECK(eval_expr(env, s->const_stmt.value, &v));

    /* CONST takes its value's type, unless its name has a suffix */
    {
        const char *nm = s->const_stmt.name;
        int len = (int)strlen(nm);
        if (len > 0 && strchr("%&!#$", nm[len - 1])) {
            error_t err = val_coerce(&v, s->const_stmt.var_type);
            if (err != ERR_NONE) { val_clear(&v); return err; }
        }
    }

    env_set_const(env, s->const_stmt.name, &v);
    val_clear(&v);
    return ERR_NONE;
}

static error_t exec_call_stmt(env_t *env, stmt_t *s) {
    proc_entry_t *proc = find_proc(s->call_stmt.name);
    if (!proc) {
        if (ast_setting(s->call_stmt.name)) {
            value_t v[5];
            int n = 0;
            error_t err = ERR_NONE;
            while (n < s->call_stmt.nargs && n < 5 &&
                   (err = eval_expr(env, s->call_stmt.args[n], &v[n])) == ERR_NONE) n++;
            if (err == ERR_NONE) err = eval_setting(s->call_stmt.name, v, n);
            while (n > 0) val_clear(&v[--n]);
            return err;
        }
        int save = strcmp(s->call_stmt.name, "BSAVE") == 0;
        if (save || strcmp(s->call_stmt.name, "BLOAD") == 0) {
            value_t a[3];
            int n = 0;
            error_t err = ERR_NONE;
            if (s->call_stmt.nargs > 3) return ERR_ILLEGAL_FUNCTION_CALL;
            for (; n < s->call_stmt.nargs && err == ERR_NONE; n++) {
                err = eval_expr(env, s->call_stmt.args[n], &a[n]);
                if (err != ERR_NONE) break;
            }
            if (err == ERR_NONE) {
                if (save) err = n == 3 ? eval_bsave(&a[0], &a[1], &a[2]) : ERR_ILLEGAL_FUNCTION_CALL;
                else err = n == 1 || n == 2 ? eval_bload(&a[0], n == 2 ? &a[1] : NULL) : ERR_ILLEGAL_FUNCTION_CALL;
            }
            while (n > 0) val_clear(&a[--n]);
            return err;
        }
        return ast_machine_sub(s->call_stmt.name) ? ERR_ADVANCED : ERR_UNDEFINED_PROC;
    }

    if (proc->def->type == STMT_FUNC_DEF) {
        value_t result;
        error_t err = call_proc(env, proc, s->call_stmt.args,
                                s->call_stmt.nargs, &result);
        if (err == ERR_NONE) val_clear(&result);
        return err;
    }

    return call_proc(env, proc, s->call_stmt.args,
                     s->call_stmt.nargs, NULL);
}

/* --- Stage 3 statement handlers --- */

/* DIM or REDIM name(lowers TO uppers...): the interpreter's DIM, and
 * compiled code's (s32-bc) */
error_t eval_dim(const char *name, val_type_t type, int ndims, const int *lowers,
                 const int *uppers, int is_redim, int preserve) {
    int sizes[MAX_ARRAY_DIMS];
    for (int i = 0; i < ndims; i++) {
        sizes[i] = uppers[i] - lowers[i] + 1;
        if (sizes[i] <= 0) return ERR_SUBSCRIPT_OUT_OF_RANGE;
    }
    if (is_redim)
        return array_redim(name, type, sizes, ndims, lowers, preserve);
    {   /* a static array, or a procedure's STATIC one, DIMmed again with
         * the same bounds: a declaration (QuickBASIC makes one of constant
         * bounds at load); of other bounds after an ERASE: made anew */
        sb_array_t *a = array_find(name);
        if (a && (a->fixed || array_is_static(name)) && a->ndims == ndims) {
            int same = 1;
            for (int i = 0; i < ndims; i++)
                if (a->dims[i] != sizes[i] || a->lbound[i] != lowers[i]) same = 0;
            if (same) return ERR_NONE;
        }
        if (a && a->wiped) array_remove(name);
    }
    return array_dim(name, type, sizes, ndims, lowers);
}

/* a DIM's bounds of one dimension, made integers: a range with nothing
 * in it is Subscript out of range (QBasic, DIM A(-1) and A(5 TO 1) both)
 * -- checked before the next dimension's are evaluated */
error_t eval_dim_range(int lower, int upper) {
    return upper - lower + 1 <= 0 ? ERR_SUBSCRIPT_OUT_OF_RANGE : ERR_NONE;
}

int eval_option_base(void) { return option_base; }
void eval_set_option_base(int base) { option_base = base; }

static error_t eval_int_of(env_t *env, expr_t *e, int *out) {
    value_t dv;
    EVAL_CHECK(eval_expr(env, e, &dv));
    error_t err = val_to_integer(&dv, out);
    val_clear(&dv);
    return err;
}

static error_t exec_dim(env_t *env, stmt_t *s) {
    int lowers[MAX_ARRAY_DIMS], uppers[MAX_ARRAY_DIMS];
    /* a static array was made before the run; DIM is then a declaration
     * (unless ERASE and this DIM's bounds say otherwise: eval_dim) */
    if (!(s->dim_stmt.is_static && array_standing(s->dim_stmt.name))) {
        for (int i = 0; i < s->dim_stmt.ndims; i++) {
            lowers[i] = option_base;
            if (s->dim_stmt.lower[i]) EVAL_CHECK(eval_int_of(env, s->dim_stmt.lower[i], &lowers[i]));
            EVAL_CHECK(eval_int_of(env, s->dim_stmt.dims[i], &uppers[i]));
            EVAL_CHECK(eval_dim_range(lowers[i], uppers[i]));
        }
        EVAL_CHECK(eval_dim(s->dim_stmt.name, dim_type(s), s->dim_stmt.ndims, lowers, uppers,
                            s->dim_stmt.is_redim, s->dim_stmt.preserve));
    }
    if (s->dim_stmt.const_bounds) array_mark_fixed(s->dim_stmt.name);
    if (s->dim_stmt.rec_type[0]) {
        int ti = find_type_def(s->dim_stmt.rec_type);
        if (ti < 0) return ERR_UNDEFINED_TYPE;
        return eval_array_records(s->dim_stmt.name, type_defs[ti].shape);
    }
    if (s->dim_stmt.fixlen)
        return eval_array_fixed(s->dim_stmt.name, s->dim_stmt.fixlen);
    return ERR_NONE;
}

/* name(indices) read as an expression reads an array: the array, or an
 * implicit one made (subscripts to 10), then the element -- for
 * compiled code (s32-bc) */
error_t eval_array_get(const char *name, int nidx, int *indices, value_t *out) {
    sb_array_t *arr;
    value_t *elem;
    EVAL_CHECK(eval_array_for(name, nidx, &arr));
    EVAL_CHECK(array_get(name, indices, nidx, &elem));
    *out = val_copy(elem);
    return ERR_NONE;
}

/* RANDOMIZE seed, or RANDOMIZE (no seed given: QuickBASIC asks for
 * one) -- for compiled code too */
error_t eval_randomize(int has_seed, double seed) {
    if (!has_seed) {
        char line[128];
        col_puts("Random-number seed (-32768 to 32767)? ");
        if (read_input_line(line, sizeof(line), 0) < 0) {
            col_puts("\n");
            return ERR_INPUT_PAST_END;
        }
        seed = atof(line);
    }
    builtin_randomize(seed);
    return ERR_NONE;
}

/* LBOUND(name, dim) or UBOUND (upper) -- for compiled code too */
error_t eval_bound(const char *name, int dim, int upper, value_t *out) {
    sb_array_t *a = array_find(name);
    if (!a) return ERR_SUBSCRIPT_OUT_OF_RANGE;      /* (none yet, or ERASEd) */
    if (dim < 1 || dim > a->ndims)
        return ERR_SUBSCRIPT_OUT_OF_RANGE;
    *out = val_integer(upper ? a->lbound[dim - 1] + a->dims[dim - 1] - 1 : a->lbound[dim - 1]);
    return ERR_NONE;
}

/* the array name(i, ...) reaches with nidx subscripts, read or
 * assigned: one DIMmed, or an implicit one made (subscripts to 10) */
error_t eval_array_for(const char *name, int nidx, sb_array_t **out) {
    sb_array_t *arr = array_find(name);
    if (!arr && array_gone(name)) return ERR_SUBSCRIPT_OUT_OF_RANGE;
    if (!arr) arr = array_implicit(name, nidx);
    if (!arr) return ERR_UNDEFINED_VAR;
    if (nidx != arr->ndims) return ERR_WRONG_DIMS;
    *out = arr;
    return ERR_NONE;
}

/* A(i, ...) = v, the subscripts and the value evaluated (an array not
 * DIMmed yet is made) */
error_t eval_array_store(const char *name, int nidx, int *indices, const value_t *v) {
    sb_array_t *arr;
    value_t *slot;
    EVAL_CHECK(eval_array_for(name, nidx, &arr));
    EVAL_CHECK(array_get(name, indices, nidx, &slot));
    return store_fixed(slot, v, arr->fixlen);
}

/* The array an expression name(args) reads, when that is what it does
 * (no FUNCTION or DEF FN of the name, and the array exists); NULL
 * otherwise -- the interpreter's own route then decides */
sb_array_t *eval_call_array(const char *name) {
    proc_entry_t *proc = find_proc(name);
    if (proc && (proc->def->type == STMT_FUNC_DEF || proc->def->type == STMT_DEF_FN))
        return NULL;
    return array_find(name);
}

/* arr(indices), an array eval_call_array gave */
error_t eval_array_read(sb_array_t *arr, int nidx, int *indices, value_t *out) {
    value_t *elem;
    if (nidx != arr->ndims)
        return ERR_WRONG_DIMS;
    EVAL_CHECK(array_elem_of(arr, indices, nidx, &elem));
    *out = val_copy(elem);
    return ERR_NONE;
}

/* A(i, ...) = e: e first, then the subscripts (QBasic's order: a(f) = g
 * calls g, then f) */
static error_t exec_array_assign(env_t *env, stmt_t *s) {
    int indices[MAX_ARRAY_DIMS];
    value_t v;
    error_t err;
    EVAL_CHECK(eval_expr(env, s->array_assign.value, &v));
    for (int i = 0; i < s->array_assign.nindices; i++) {
        value_t iv;
        err = eval_expr(env, s->array_assign.indices[i], &iv);
        if (err == ERR_NONE) {
            err = val_to_integer(&iv, &indices[i]);
            val_clear(&iv);
        }
        if (err != ERR_NONE) { val_clear(&v); return err; }
    }
    err = eval_array_store(s->array_assign.name, s->array_assign.nindices, indices, &v);
    val_clear(&v);
    return err;
}

static error_t exec_erase(env_t *env, stmt_t *s) {
    for (int i = 0; i < s->erase_stmt.nnames; i++)
        array_erase(s->erase_stmt.names[i]);
    return ERR_NONE;
}

/* A DATA item as a number: [+|-] digits [. digits] [E|D [+|-] digits],
 * the whole item, or nothing at all (which is 0) */
static int data_number(const char *t, double *out) {
    const char *q = t;
    char buf[256];
    int n = 0, digits = 0;
    if (*q == '+' || *q == '-') buf[n++] = *q++;
    while (isdigit((unsigned char)*q) && n < 250) { buf[n++] = *q++; digits++; }
    if (*q == '.') {
        buf[n++] = *q++;
        while (isdigit((unsigned char)*q) && n < 250) { buf[n++] = *q++; digits++; }
    }
    if (!digits) {
        *out = 0.0;
        return *t == '\0';
    }
    if (*q == 'E' || *q == 'e' || *q == 'D' || *q == 'd') {
        buf[n++] = 'E';
        q++;
        if (*q == '+' || *q == '-') buf[n++] = *q++;
        if (!isdigit((unsigned char)*q)) return 0;
        while (isdigit((unsigned char)*q) && n < 254) buf[n++] = *q++;
    }
    buf[n] = '\0';
    if (*q) return 0;
    *out = strtod(buf, NULL);
    return 1;
}

/* the next DATA item, read into a variable of type t: a DATA item is
 * text, and read into a number it has to be one, and not a quoted string.
 * The interpreter's READ, and compiled code's (s32-bc). */
static int data_read_from;      /* where the last value was read from */

/* The value read was no use -- not a number, too large, no such element:
 * it is still the next one (QBasic) */
void eval_read_back(void) { data_read_ptr = data_read_from; }

error_t eval_read_value(val_type_t t, value_t *out) {
    data_read_from = data_read_ptr;
    if (data_read_ptr >= data_pool_count)
        return ERR_OUT_OF_DATA;
    int quoted = data_quoted[data_read_ptr];
    value_t v = val_copy(&data_pool[data_read_ptr++]);
    if (t != VAL_STRING && v.type == VAL_STRING) {
        double d;
        int ok = !quoted && data_number(v.sval->data, &d);
        val_clear(&v);
        if (!ok) return ERR_SYNTAX;
        v = val_double(d);
    }
    *out = v;
    return ERR_NONE;
}

/* RESTORE: the next item read is the offset-th of the program's */
void eval_restore(int offset) { data_read_ptr = offset; }

static error_t exec_read(env_t *env, stmt_t *s) {
    for (int i = 0; i < s->read_stmt.nvars; i++) {
        if (env_is_const(env, s->read_stmt.varnames[i]))
            return ERR_CONST_REASSIGN;
        value_t v;
        error_t err = eval_read_value(target_type(env, s->read_stmt.varnames[i],
                                                  s->read_stmt.targets[i]), &v);
        if (err == ERR_NONE) {
            err = store_target(env, s->read_stmt.targets[i], s->read_stmt.varnames[i], &v);
            val_clear(&v);
        }
        if (err != ERR_NONE) { eval_read_back(); return err; }
    }
    return ERR_NONE;
}

static error_t exec_restore(stmt_t *s) {
    if (s->restore_stmt.label[0] == '\0') {
        data_read_ptr = 0;
    } else {
        int offset = find_label_data_offset(s->restore_stmt.label);
        if (offset < 0) return ERR_UNDEFINED_LABEL;
        data_read_ptr = offset;
    }
    return ERR_NONE;
}

/* --- Stage 5: File I/O handlers --- */

static error_t exec_open(env_t *env, stmt_t *s) {
    value_t fname;
    int handle, reclen = 128, mode = s->open_stmt.mode;
    error_t err;
    if (s->open_stmt.mode_expr) {           /* OPEN "I", #1, "name" */
        EVAL_CHECK(eval_expr(env, s->open_stmt.mode_expr, &fname));
        err = fileio_mode(&fname, &mode);
        val_clear(&fname);
        if (err != ERR_NONE) return err;
    }
    EVAL_CHECK(eval_expr(env, s->open_stmt.filename, &fname));
    err = fname.type == VAL_STRING ? eval_int_of(env, s->open_stmt.handle_num, &handle) : ERR_TYPE_MISMATCH;
    if (err == ERR_NONE && s->open_stmt.reclen) err = eval_int_of(env, s->open_stmt.reclen, &reclen);
    if (err == ERR_NONE) err = fileio_open(fname.sval, mode, handle, reclen);
    val_clear(&fname);
    return err;
}

static error_t exec_close(env_t *env, stmt_t *s) {
    int handle = FILE_ALL;
    if (s->close_stmt.handle_num) EVAL_CHECK(eval_int_of(env, s->close_stmt.handle_num, &handle));
    return fileio_close(handle);
}

/* PRINT #handle's output: to the file, with its own column (or the screen,
 * or the printer, when that is what is open), until eval_print_file_back
 * puts back what was -- for compiled code too */
error_t eval_print_file_begin(int handle, print_redirect_t *saved) {
    extern int console_width;
    file_handle_t *f;
    int dev, w;
    EVAL_CHECK(fileio_writer(handle, &f));
    dev = fileio_device(f);
    w = fileio_width(f);
    if (dev == FDEV_PRINTER) {
        eval_lprint_begin(saved);
        if (w) saved->width = w;
        return ERR_NONE;
    }
    redirect_save(saved);
    col_output_fp = NULL;
    col_output_file = dev == FDEV_SCREEN ? NULL : f;
    active_print_col = dev == FDEV_SCREEN ? &print_col : fileio_col(f);
    col_byte = col_output_file != NULL;
    active_print_wrap = w ? w : dev == FDEV_SCREEN ? 0 : 255;
    saved->width = dev == FDEV_SCREEN && !w ? console_width : w;
    return ERR_NONE;
}

void eval_print_file_back(const print_redirect_t *saved) {
    col_output_fp = saved->fp;
    col_output_file = saved->file;
    col_byte = saved->file != NULL;
    active_print_col = saved->col;
    active_print_wrap = saved->wrap;
}

/* the end of a PRINT #, and what went wrong writing it */
error_t eval_print_file_end(const print_redirect_t *saved) {
    eval_print_file_back(saved);
    return fileio_error();
}

/* the end of a WRITE #: its line's, then as PRINT #'s */
error_t eval_write_file_end(const print_redirect_t *saved) {
    if (col_output_file) fileio_write_end(col_output_file);
    else col_puts("\n");
    return eval_print_file_end(saved);
}

static error_t exec_print_file(env_t *env, stmt_t *s) {
    print_redirect_t saved;
    int handle;
    error_t err, end;
    EVAL_CHECK(eval_int_of(env, s->print_file.handle_num, &handle));
    EVAL_CHECK(eval_print_file_begin(handle, &saved));
    err = print_items(env, s->print_file.items, s->print_file.nitems,
                      s->print_file.using_expr, s->print_file.using_at, saved.width);
    end = eval_print_file_end(&saved);
    return err != ERR_NONE ? err : end;
}

static error_t exec_write_file(env_t *env, stmt_t *s) {
    print_redirect_t saved;
    int handle;
    EVAL_CHECK(eval_int_of(env, s->print_file.handle_num, &handle));
    EVAL_CHECK(eval_print_file_begin(handle, &saved));
    for (int i = 0; i < s->print_file.nitems; i++) {
        print_item_t *item = &s->print_file.items[i];
        value_t v;
        error_t err;
        if (i > 0) col_puts(",");
        if (!item->expr) continue;
        err = eval_expr(env, item->expr, &v);
        if (err != ERR_NONE) { eval_print_file_end(&saved); return err; }
        eval_write_value(&v);
        val_clear(&v);
    }
    return eval_write_file_end(&saved);
}

static error_t exec_input_file(env_t *env, stmt_t *s) {
    int handle;
    error_t err;
    EVAL_CHECK(eval_int_of(env, s->input_file.handle_num, &handle));

    for (int i = 0; i < s->input_file.nvars; i++) {
        if (env_is_const(env, s->input_file.varnames[i]))
            return ERR_CONST_REASSIGN;
        value_t val;
        EVAL_CHECK(eval_input_field(handle, target_type(env, s->input_file.varnames[i], s->input_file.targets[i]),
                                    &val));
        err = store_target(env, s->input_file.targets[i], s->input_file.varnames[i], &val);
        val_clear(&val);
        if (err != ERR_NONE) return err;
    }
    return ERR_NONE;
}

/* a file's next character, CHR$(0)s passed over: INPUT # and LINE
 * INPUT # do not keep them (QBasic) */
static int getc_nonul(file_handle_t *f) {
    int c;
    do c = fileio_getc(f); while (c == 0);
    return c;
}

/* the end of a field: the blanks at c and after, then the comma or the
 * line's end there, if one is */
static void input_field_end(file_handle_t *f, int c) {
    while (c == ' ') c = getc_nonul(f);
    if (c == '\r') {
        c = fileio_getc(f);
        if (c != '\n' && c != -1) fileio_ungetc(c, f);
    } else if (c != ',' && c != '\n' && c != -1) fileio_ungetc(c, f);
}

/* INPUT #'s next field, a string or (otherwise) a number, for a target
 * of type t -- for compiled code too.  As QBasic reads one: blanks, then
 * a number to the next blank, comma or line's end, as VAL has it; or a
 * string, in quotes to the next quote (over lines too), else to the
 * comma or the line's end, less the blanks before that.  An empty line
 * is an empty field */
error_t eval_input_field(int handle, val_type_t t, value_t *out) {
    char *buf = line_room();
    int pos = 0, ch;
    file_handle_t *f;
    EVAL_CHECK(fileio_reader(handle, &f));
    while ((ch = getc_nonul(f)) == ' ') ;
    if (ch == -1) return fileio_end(f);
    if (t == VAL_STRING && ch == '"') {
        while ((ch = getc_nonul(f)) != -1 && ch != '"' && pos < MAX_STRING_LEN)
            buf[pos++] = (char)ch;
        if (ch == -1 && fileio_reclen(f)) return fileio_end(f);      /* (a record's end ends nothing) */
        if (ch == '"') input_field_end(f, getc_nonul(f));
        *out = val_string(buf, pos);
        return STRING_CHECK();
    }
    for (; ch != -1 && ch != ',' && ch != '\n' && ch != '\r' && (t == VAL_STRING || ch != ' ') &&
           pos < MAX_STRING_LEN; ch = getc_nonul(f))
        buf[pos++] = (char)ch;
    if (ch == -1 && fileio_reclen(f)) return fileio_end(f);
    input_field_end(f, ch);
    if (t == VAL_STRING) {
        while (pos > 0 && buf[pos - 1] == ' ') pos--;
        *out = val_string(buf, pos);
        return STRING_CHECK();
    }
    buf[pos] = '\0';
    {
        value_t s = val_string_cstr(buf);
        error_t err = STRING_CHECK();
        if (err == ERR_NONE) err = builtin_call("VAL", &s, 1, out);
        val_clear(&s);
        return err;
    }
}

static error_t exec_line_input(env_t *env, stmt_t *s) {
    int handle;
    error_t err;
    value_t val;
    EVAL_CHECK(eval_int_of(env, s->input_file.handle_num, &handle));
    EVAL_CHECK(eval_line_input_file(handle, &val));
    if (s->input_file.nvars > 0) {
        if (env_is_const(env, s->input_file.varnames[0])) {
            val_clear(&val);
            return ERR_CONST_REASSIGN;
        }
        if (s->input_file.targets[0]) {     /* an array element */
            err = store_target(env, s->input_file.targets[0], s->input_file.varnames[0], &val);
            val_clear(&val);
            return err;
        }
        env_set(env, s->input_file.varnames[0], &val);
    }
    val_clear(&val);
    return ERR_NONE;
}

/* LINE INPUT #'s line: to a LF, a CR or the two (the host's lines, and
 * DOS's) -- for compiled code too */
error_t eval_line_input_file(int handle, value_t *out) {
    char *buf = line_room();
    int pos = 0, ch;
    file_handle_t *f;
    EVAL_CHECK(fileio_reader(handle, &f));
    while ((ch = getc_nonul(f)) != -1 && ch != '\n' && ch != '\r' && pos < MAX_STRING_LEN)
        buf[pos++] = (char)ch;
    if (ch == -1 && (pos == 0 || fileio_reclen(f))) return fileio_end(f);
    if (ch == '\r') {
        ch = fileio_getc(f);
        if (ch != '\n' && ch != -1) fileio_ungetc(ch, f);
    } else if (ch != -1 && ch != '\n') fileio_ungetc(ch, f);       /* (a line too long for one string) */
    *out = val_string(buf, pos);
    return STRING_CHECK();
}

/* LINE INPUT (console) — read full line without comma/quote parsing */
static error_t exec_line_input_console(env_t *env, stmt_t *s) {
    value_t val;
    EVAL_CHECK(eval_line_input(s->input.prompt, s->input.same_line, &val));
    if (s->input.nvars > 0) {
        if (env_is_const(env, s->input.varnames[0])) {
            val_clear(&val);
            return ERR_CONST_REASSIGN;
        }
        if (s->input.targets[0]) {          /* an array element */
            error_t err = store_target(env, s->input.targets[0], s->input.varnames[0], &val);
            val_clear(&val);
            return err;
        }
        env_set(env, s->input.varnames[0], &val);
    }
    val_clear(&val);
    return ERR_NONE;
}

/* LINE INPUT's line (its prompt first, if any) -- for compiled code too */
error_t eval_line_input(const char *prompt, int same_line, value_t *out) {
    char *line = line_room();
    if (prompt) col_puts(prompt);
    if (read_input_line(line, MAX_STRING_LEN + 1, same_line) < 0) return ERR_INPUT_PAST_END;
    *out = val_string_cstr(line);
    return STRING_CHECK();
}

/* WRITE (console) — comma-delimited, quoted string output */
static error_t exec_write_console(env_t *env, stmt_t *s) {
    for (int i = 0; i < s->print.nitems; i++) {
        if (i > 0) col_puts(",");
        print_item_t *item = &s->print.items[i];
        if (item->expr) {
            value_t v;
            EVAL_CHECK(eval_expr(env, item->expr, &v));
            eval_write_value(&v);
            val_clear(&v);
        }
    }
    col_puts("\n");
    return ERR_NONE;
}

/* a WRITE item's value, as WRITE writes it -- for compiled code too */
void eval_write_value(const value_t *v) {
    switch (v->type) {
        case VAL_INTEGER:
        case VAL_LONG: {
            char buf[32];
            snprintf(buf, sizeof(buf), "%d", v->ival);
            col_puts(buf);
            break;
        }
        case VAL_DOUBLE:
        case VAL_SINGLE: {
            char buf[64];
            val_format_number(v, buf, sizeof(buf));
            col_puts(buf);
            break;
        }
        case VAL_STRING:
            col_puts("\"");
            if (v->sval) col_putn(v->sval->data, v->sval->len);
            col_puts("\"");
            break;
        case VAL_RECORD: break;
    }
}

/* CHDIR, MKDIR or RMDIR (kind: the statement's) path -- for compiled code too */
error_t eval_dir(int kind, const value_t *path) {
    if (path->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    return kind == STMT_CHDIR ? fileio_chdir(path->sval) :
           kind == STMT_MKDIR ? fileio_mkdir(path->sval) : fileio_rmdir(path->sval);
}

/* CLEAR's stack, 16 bits of it: compiled code's too */
error_t eval_clear_stack(int n) { return n >= -65536 && n <= 65535 ? ERR_NONE : ERR_OVERFLOW; }

/* SHELL [command]: there is no other system to ask, and it says so -- for
 * compiled code too */
error_t eval_shell(const value_t *cmd) {
    if (cmd && cmd->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    col_puts("SHELL not supported");
    if (cmd && cmd->sval->len) {
        col_puts(": ");
        col_puts(cmd->sval->data);
    }
    col_puts("\n");
    return ERR_NONE;
}

error_t eval_bsave(const value_t *file, const value_t *offset, const value_t *length) {
    int off, len;
    if (file->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    EVAL_CHECK(val_to_integer(offset, &off));
    EVAL_CHECK(val_to_integer(length, &len));
    return pc_bsave(file->sval->data, off, len);
}

error_t eval_bload(const value_t *file, const value_t *offset) {
    int off = 0;
    if (file->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    if (offset) EVAL_CHECK(val_to_integer(offset, &off));
    return pc_bload(file->sval->data, offset != NULL, off);
}

/* POKE offset, v (in DEF SEG's segment: machine.c) -- for compiled code too */
error_t eval_poke(int offset, int val) {
    return pc_poke(offset, val);
}

/* --- event traps ------------------------------------------------------
 * As QBasic has them (probed; key traps from its documentation, since the
 * oracle's keys reach only the BIOS's buffer):  a trap is OFF (nothing is
 * kept), ON, or STOP (one event is kept for when it is ON).  Between
 * statements a trap ON with an event runs its handler, the main program's
 * code from the label; it is held as in STOP until the handler RETURNs, and
 * runs with whatever procedure was going still under it.  No trap runs
 * while an ON ERROR handler is active.  TIMER's count starts when it is
 * turned on or bound to a handler; ON TIMER(n) rounds n.  CLEAR and RUN turn
 * all of them off.  PLAY comes as the notes left fall under its n.  STRIG and
 * PEN keep their states and never come: no stick or pen is attached. */
#define EV_TRAPS 39
#define EV_PLAY_TRAP 1
#define EV_PEN_TRAP 2
#define EV_STRIG_TRAP(n) (3 + (n) / 2)
#define EV_KEY_TRAP(n) (7 + (n))
static struct { int state, target, pending, busy; } ev_traps[EV_TRAPS];   /* (target: the op + 1, 0 no handler) */
int eval_events_armed;
static int ev_keys_armed, ev_ready, ev_tick, ev_used;
static double ev_period, ev_due;
static int ev_play_under, ev_play_was;  /* ON PLAY(n): it comes as the count falls under n */
static unsigned char ev_key_code[32][2];        /* KEY n, s$ (15 to 25): shift flags, scan code */
static char ev_key_text[32][16];                /* KEY n, s$ (1 to 10, 30, 31) */
static struct { char b[2]; int n; } ev_unread[16];
static int ev_nunread;

static double ev_now(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (double)ts.tv_sec + ts.tv_nsec / 1e9;
}

static void ev_recount(void) {
    eval_events_armed = 0;
    ev_keys_armed = 0;
    for (int i = 0; i < EV_TRAPS; i++)
        if (ev_traps[i].state != EV_OFF) {
            eval_events_armed = 1;
            if (i > EV_KEY_TRAP(0)) ev_keys_armed = 1;
        }
    ev_ready = 1;
}

/* CLEAR, but for the variables, the handler and the GOSUBs, which are
 * compiled code's own (s32-bc): the arrays, the files, DATA, the traps */
void eval_clear(void) {
    array_clear();
    fileio_close_all();
    data_read_ptr = 0;
    eval_event_reset();
}

void eval_event_reset(void) {
    if (!ev_used) return;
    for (int i = 0; i < EV_TRAPS; i++) {
        ev_traps[i].state = EV_OFF;
        ev_traps[i].target = 0;
        ev_traps[i].pending = ev_traps[i].busy = 0;
    }
    ev_recount();
}

/* the keys of KEY(n): 1 to 25, F11 and F12 at 30 and 31 */
static int ev_key_ok(int n) { return (n >= 1 && n <= 25) || n == 30 || n == 31; }

error_t eval_event_on(int kind, int n, int target) {
    int t;
    ev_used = 1;
    switch (kind) {
    case EV_TIMER:
        if (n < 1 || n > 86400) return ERR_ILLEGAL_FUNCTION_CALL;
        ev_period = n;
        ev_due = ev_now() + n;
        t = 0;
        break;
    case EV_KEY:
        if (!ev_key_ok(n)) return ERR_ILLEGAL_FUNCTION_CALL;
        t = EV_KEY_TRAP(n);
        break;
    case EV_PLAY:
        if (n < 1 || n > 32) return ERR_ILLEGAL_FUNCTION_CALL;
        ev_play_under = n;
        t = EV_PLAY_TRAP;
        break;
    case EV_STRIG:
        if (n < 0 || n > 6 || (n & 1)) return ERR_ILLEGAL_FUNCTION_CALL;
        t = EV_STRIG_TRAP(n);
        break;
    default:
        t = EV_PEN_TRAP;
        break;
    }
    ev_traps[t].target = target + 1;
    return ERR_NONE;
}

static void ev_set_one(int t, int action) {
    if (t == 0 && ev_traps[0].state == EV_OFF && action != EV_OFF && ev_period > 0)
        ev_due = ev_now() + ev_period;
    ev_traps[t].state = action;
    if (action == EV_OFF) ev_traps[t].pending = 0;
}

error_t eval_event_set(int kind, int n, int action) {
    ev_used = 1;
    switch (kind) {
    case EV_TIMER: ev_set_one(0, action); break;
    case EV_KEY:
        if (n == 0) {
            for (int k = 1; k < 32; k++) if (ev_key_ok(k)) ev_set_one(EV_KEY_TRAP(k), action);
        } else {
            if (!ev_key_ok(n)) return ERR_ILLEGAL_FUNCTION_CALL;
            ev_set_one(EV_KEY_TRAP(n), action);
        }
        break;
    case EV_PLAY: ev_set_one(EV_PLAY_TRAP, action); break;
    case EV_STRIG:
        if (n < 0 || n > 6 || (n & 1)) return ERR_ILLEGAL_FUNCTION_CALL;
        ev_set_one(EV_STRIG_TRAP(n), action);
        break;
    default: ev_set_one(EV_PEN_TRAP, action); break;
    }
    ev_recount();
    return ERR_NONE;
}

/* KEY n, s$: text for a function key (15 characters kept), or for 15 to 25
 * the key a trap is on, shift flags then scan code; 11 to 14 are the arrows' */
error_t eval_key_define(int n, const value_t *s) {
    if (s->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    if (n >= 15 && n <= 26) {           /* (26 is none's, but QBasic takes it) */
        if (s->sval->len != 2) return ERR_ILLEGAL_FUNCTION_CALL;
        ev_key_code[n][0] = (unsigned char)s->sval->data[0];
        ev_key_code[n][1] = (unsigned char)s->sval->data[1];
        return ERR_NONE;
    }
    if (!((n >= 1 && n <= 10) || n == 30 || n == 31)) return ERR_ILLEGAL_FUNCTION_CALL;
    {
        int len = s->sval->len < 15 ? s->sval->len : 15;
        memcpy(ev_key_text[n], s->sval->data, (size_t)len);
        ev_key_text[n][len] = '\0';
    }
    if (n <= 10) key_line_draw();
    return ERR_NONE;
}



/* the last row with the keys' texts, six characters each (KEY ON) */
static void key_line_draw(void) {
    int cols = eval_text_cols(), n = cols / 8 < 10 ? cols / 8 : 10, col = 0, p;
    unsigned char at[80], ch[80], a = (unsigned char)sb_term_attr();
    if (!key_line_on) return;
    memset(ch, ' ', sizeof ch);
    memset(at, a, sizeof at);
    for (int k = 1; k <= n; k++) {
        const char *s = ev_key_text[k];
        col = (k - 1) * 8;
        if (k == 10) ch[col++] = '1';
        ch[col++] = (unsigned char)('0' + k % 10);
        if (s[0]) memset(at + col, a & 0x70 ? 7 : 0x70, 6);     /* (a text set off from its number) */
        for (int i = 0; i < 6 && s[i]; i++) ch[col++] = s[i] == '\r' ? 27 : (unsigned char)s[i];
    }
    col = n * 8;
    p = scr_map[scr_rows - 1];
    scr_clear_rows(scr_rows, scr_rows);
    memcpy(scr_ch[p], ch, (size_t)col);
    memcpy(scr_at[p], at, (size_t)col);
    scr_len[p] = (short)col;
    if (sb_gfx_on) {                    /* (in the picture, plain) */
        sb_gfx_text_clear(scr_rows - 1, scr_rows - 1, scr_rows);
        sb_gfx_text(scr_rows - 1, 0, (const char *)ch, col, scr_rows);
    } else if (!scr_hidden) {
        sb_term_row(scr_rows, ch, at, col);
        sb_term_locate(eval_cursor_row(), eval_cursor_col());
    }
}

static void key_line_set(int on) {
    if (key_line_on && !on) {
        if (sb_gfx_on) {
            sb_gfx_text_clear(scr_rows - 1, scr_rows - 1, scr_rows);
            scr_clear_rows(scr_rows, scr_rows);
        } else scr_erase(scr_rows, scr_rows);
        scr_locate_term(eval_cursor_row(), eval_cursor_col());
    }
    if (key_line_on == on) return;
    key_line_on = on;
    scr_region(view_top > 1 || view_bottom < scr_rows - 1);
    key_line_draw();
}

/* KEY LIST: F1 to F12 and what each says */
void eval_key_list(void) {
    char line[24];
    for (int f = 1; f <= 12; f++) {
        int n = snprintf(line, sizeof line, "F%-2d %s", f, ev_key_text[f <= 10 ? f : f + 19]);
        for (int i = 0; i < n; i++) if ((unsigned char)line[i] < 32) line[i] = ' ';
        col_puts(line);
        col_puts("\n");
    }
}

/* a key's scan code on the PC's keyboard, and whether it was shifted */
static int ev_scan_of(int c, int *shift) {
    static const char row[] = "1234567890-=\0\0qwertyuiop[]\0\0asdfghjkl;'`\0\\zxcvbnm,./";
    *shift = c >= 'A' && c <= 'Z';
    if (*shift) c += 32;
    if (c == ' ') return 57;
    if (c == '\r' || c == '\n') return 28;
    if (c == 27) return 1;
    for (int i = 0; i < (int)sizeof row - 1; i++)
        if (row[i] && row[i] == c) return i + 2;
    return 0;
}

/* the key trap for this key, or 0 */
static int ev_key_trap_of(const char *ch, int n) {
    int shift = 0, scan = n == 2 && ch[0] == 0 ? (unsigned char)ch[1] : ev_scan_of((unsigned char)ch[0], &shift);
    if (n == 2) {
        static const unsigned char arrows[4] = { 72, 75, 77, 80 };
        if (scan >= 59 && scan <= 68) return scan - 58;         /* F1 to F10 */
        for (int k = 0; k < 4; k++) if (scan == arrows[k]) return 11 + k;
        if (scan == 133) return 30;
        if (scan == 134) return 31;
    }
    for (int k = 15; k <= 25; k++)
        if (scan && ev_key_code[k][1] == scan &&
            ((ev_key_code[k][0] & 3) != 0) == shift)
            return k;
    return 0;
}

/* one key, as INKEY$ has it in graphics: a terminal's escape sequence for
 * an arrow or a function key made CHR$(0) and its scan code; what it does
 * not know stays bytes */
int eval_read_key(char *ch) {
    static const unsigned char tens[] = { 59, 60, 61, 62, 63, 0, 64, 65, 66, 67, 0, 68, 133, 134 };
    char c[3];
    int v = 0;
    if (sb_gfx_active()) return sb_gfx_inkey(ch);
    if (!sb_term_inkey(ch)) return 0;
    if (ch[0] == '\n') ch[0] = '\r';      /* (a PC's Enter, and its Backspace) */
    else if (ch[0] == 127) ch[0] = '\b';
    if (ch[0] != 27 || !sb_term_inkey(c)) return 1;
    if (c[0] != '[' && c[0] != 'O') {
        ev_unread[ev_nunread].b[0] = c[0];
        ev_unread[ev_nunread++].n = 1;
        return 1;
    }
    if (!sb_term_inkey(c)) return 1;
    ch[0] = 0;
    switch (c[0]) {
    case 'A': ch[1] = 72; return 2;
    case 'D': ch[1] = 75; return 2;
    case 'C': ch[1] = 77; return 2;
    case 'B': ch[1] = 80; return 2;
    case 'P': ch[1] = 59; return 2;
    case 'Q': ch[1] = 60; return 2;
    case 'R': ch[1] = 61; return 2;
    case 'S': ch[1] = 62; return 2;
    default: break;
    }
    /* ESC [ 1 5 ~ and so on: F5 is 15, F6 to F10 are 17 to 21, F11 and F12 23 and 24 */
    while (c[0] >= '0' && c[0] <= '9') {
        v = v * 10 + (c[0] - '0');
        if (!sb_term_inkey(c)) break;
    }
    if (c[0] == '~' && v >= 11 && v <= 24 && tens[v - 11]) {
        ch[1] = (char)tens[v - 11];
        return 2;
    }
    ch[0] = 27;
    return 1;
}

/* a look at the keyboard: a key some trap watches is that trap's event, any
 * other is kept for INKEY$ */
static void ev_keyboard(void) {
    char ch[3];
    int n = ev_nunread < 15 ? eval_read_key(ch) : 0;
    while (n > 0 && ev_nunread < 15) {
        int k = ev_key_trap_of(ch, n);
        if (k && ev_traps[EV_KEY_TRAP(k)].state != EV_OFF) {
            ev_traps[EV_KEY_TRAP(k)].pending = 1;
            ev_ready = 1;
        } else {
            memcpy(ev_unread[ev_nunread].b, ch, 2);
            ev_unread[ev_nunread++].n = n;
        }
        n = ev_nunread < 15 ? eval_read_key(ch) : 0;
    }
}

int eval_key_unread(char *ch, int *n) {
    if (!ev_nunread) return 0;
    memcpy(ch, ev_unread[0].b, 2);
    *n = ev_unread[0].n;
    ev_nunread--;
    memmove(&ev_unread[0], &ev_unread[1], (size_t)ev_nunread * sizeof ev_unread[0]);
    return 1;
}

static void ev_sample(void) {
    if (ev_traps[0].state != EV_OFF && ev_period > 0) {
        double now = ev_now();
        if (now >= ev_due) {
            ev_traps[0].pending = 1;
            ev_ready = 1;
            while (ev_due <= now) ev_due += ev_period;
        }
    }
    if (ev_keys_armed) ev_keyboard();
    if (ev_traps[EV_PLAY_TRAP].state != EV_OFF) {
        int now = music_count();
        if (now < ev_play_under && ev_play_was >= ev_play_under) {
            ev_traps[EV_PLAY_TRAP].pending = 1;
            ev_ready = 1;
        }
        ev_play_was = now;
    }
}

/* a trap would run now */
static int ev_runnable(int i) {
    return ev_traps[i].pending && ev_traps[i].state == EV_ON && !ev_traps[i].busy;
}

static int event_due(void) {
    ev_sample();
    for (int i = 0; i < EV_TRAPS; i++)
        if (ev_runnable(i) && ev_traps[i].target) return 1;
    return 0;
}

int eval_event_next(int *target) {
    if (--ev_tick <= 0) {       /* (the clock and the keyboard are not free to look at) */
        ev_tick = 64;
        ev_sample();
    }
    if (!ev_ready) return -1;
    for (int i = 0; i < EV_TRAPS; i++)
        if (ev_runnable(i)) {
            ev_traps[i].pending = 0;
            if (!ev_traps[i].target) continue;  /* (GOSUB 0) */
            ev_traps[i].busy = 1;
            *target = ev_traps[i].target - 1;
            return i;
        }
    ev_ready = 0;
    return -1;
}

/* The RETURN of a trap's handler: the trap is on again, as it was, also if
 * the handler stopped it; only OFF is kept (QBasic) */
void eval_event_done(int trap) {
    if (ev_traps[trap].state == EV_STOP) ev_traps[trap].state = EV_ON;
    ev_traps[trap].busy = 0;
    ev_ready = 1;
    ev_tick = 0;
}

/* look at the clock at the next chance: traps were held back, or a statement
 * took its time */
void eval_event_look(void) { ev_tick = 0; }

/* SLEEP seconds (v NULL: SLEEP alone) -- for compiled code too */
error_t eval_sleep(const value_t *v) {
    double secs = 0.0;
    if (v) {
        if (v->type == VAL_STRING) return ERR_TYPE_MISMATCH;
        if (val_to_double(v, &secs) != ERR_NONE) secs = 0.0;
        if (secs < 0) return ERR_ILLEGAL_FUNCTION_CALL;
    }
    /* a trap armed: SLEEP ends as one comes due (SLEEP alone waits for it) */
    if (eval_events_armed) {
        double left = v && secs > 0 ? secs : 86400.0;
        while (left > 0 && !event_due()) {
            usleep(20000);
            left -= 0.02;
        }
        return ERR_NONE;
    }
    /* Fractional seconds sleep (SLEEP 0.03 paces animation) */
    if (secs > 0) {
        unsigned int whole = (unsigned int)secs;
        unsigned int usecs = (unsigned int)((secs - whole) * 1e6);
        if (whole > 0) sleep(whole);
        if (usecs > 0) usleep(usecs);
    }
    return ERR_NONE;
}

/* WIDTH w, made an integer -- for compiled code too: 40 or 80 (QBasic).
 * In a graphics mode QBasic changes to the mode of that width (probed): 80
 * makes SCREEN 1 into 2, 7 into 8, and 13 into text (SCREEN 0, 80 columns);
 * 40 makes 2 into 1, and 8 or 9 into 7; 40 in SCREEN 11 or 12 is refused; a
 * mode already that wide is left alone */
static error_t width_cols(int w) {
    extern int console_width;
    int m = sb_gfx_mode(), to = -1;
    if (!INT16_OK(w)) return ERR_OVERFLOW;
    if (w != 40 && w != 80) return ERR_ILLEGAL_FUNCTION_CALL;
    if (w == 80) to = m == 1 ? 2 : m == 7 ? 8 : m == 13 ? 0 : -1;
    if (w == 40) {
        if (m == 11 || m == 12) return ERR_ILLEGAL_FUNCTION_CALL;
        to = m == 2 ? 1 : m == 8 || m == 9 ? 7 : -1;
    }
    if (to >= 0) {
        EVAL_CHECK(eval_screen(to));
        if (!to) console_width = 80;
        return ERR_NONE;
    }
    if (!m && w != console_width) {     /* (another text mode: cleared, the viewport gone) */
        int a = sb_term_attr();
        console_width = w;
        screen_text(0, 0);              /* (in the plain colors; then the program's again) */
        color_back(a);
    }
    return ERR_NONE;
}

/* WIDTH w, rows, either left out (its has 0) -- for compiled code too.  In
 * graphics a text's number of rows that the mode has not -- 43 or 50, but
 * 9's 43, or at 480 lines 25 -- is a return to text (QBasic, probed) */
error_t eval_width(int has_w, int w, int has_rows, int rows) {
    extern int console_width;
    int m = sb_gfx_mode();
    if (m && has_rows && (rows == 43 || rows == 50 || (rows == 25 && m > 9 && m < 13)) &&
        !(m == 9 && rows == 43 && !(has_w && w == 40)) && (!has_w || w == 40 || w == 80)) {
        EVAL_CHECK(eval_screen(0));
        if (has_w) console_width = w;
        return width_rows(rows);
    }
    if (has_w) EVAL_CHECK(width_cols(w));
    return has_rows ? width_rows(rows) : ERR_NONE;
}

/* The statements kept as calls of what they set (ast_setting), an argument
 * left out an empty string -- for compiled code too */
static error_t set_int(const value_t *v, int none, int *out) {
    *out = none;
    if (v->type == VAL_STRING && v->sval->len == 0) return ERR_NONE;
    return val_to_count(v, out);
}

error_t eval_setting(const char *what, value_t *v, int nv) {
    int n[5] = { 0, 0, 0, 0, 0 }, dev = strcmp(what, "WIDTH DEVICE") == 0;
    if (ast_setting(what) == 1 && (strchr(what, '$') || strcmp(what, "ENVIRON") == 0))
        return builtin_set(what, &v[0]);
    if (strcmp(what, "FILES") == 0) return v[0].type == VAL_STRING ? eval_files(v[0].sval->data) : ERR_TYPE_MISMATCH;
    if (strcmp(what, "LOCK") == 0) {            /* a file, and records, LONGs */
        int given = v[1].type != VAL_STRING || v[2].type != VAL_STRING;
        EVAL_CHECK(set_int(&v[0], -1, &n[0]));
        n[1] = 1;
        if (v[1].type != VAL_STRING) EVAL_CHECK(val_to_integer(&v[1], &n[1]));
        n[2] = n[1];
        if (v[2].type != VAL_STRING) EVAL_CHECK(val_to_integer(&v[2], &n[2]));
        return fileio_lock(n[0], given, n[1], n[2]);
    }
    if (dev && v[0].type != VAL_STRING) return ERR_TYPE_MISMATCH;
    for (int i = dev; i < nv && i < 5; i++) EVAL_CHECK(set_int(&v[i], -1, &n[i]));
    if (strcmp(what, "SCREEN PAGES") == 0)
        for (int i = 1; i < 4; i++)
            if (v[i].type != VAL_STRING && (n[i] < 0 || n[i] > 255)) return ERR_ILLEGAL_FUNCTION_CALL;
    if (strcmp(what, "KEY LINE") == 0) {
        key_line_set(n[0] != 0);
        return ERR_NONE;
    }
    if (strcmp(what, "WIDTH FILE") == 0) return fileio_set_width(n[0], n[1]);
    if (strcmp(what, "FIELD FILE") == 0) return fileio_field_begin(n[0]);
    if (strcmp(what, "PCOPY") == 0) return scr_pcopy(n[0], n[1]);
    if (strcmp(what, "LOCATE CURSOR") == 0) {   /* row, column, shown, first line, last line */
        if ((v[2].type != VAL_STRING && (n[2] < 0 || n[2] > 1)) ||
            (v[3].type != VAL_STRING && (n[3] < 0 || n[3] > 31)) ||
            (v[4].type != VAL_STRING && (n[4] < 0 || n[4] > 31 || v[3].type == VAL_STRING)))
            return ERR_ILLEGAL_FUNCTION_CALL;
        if (v[0].type == VAL_STRING && v[1].type == VAL_STRING) return ERR_NONE;
        return eval_locate(v[0].type == VAL_STRING ? eval_cursor_row() : n[0],
                           v[1].type == VAL_STRING ? eval_cursor_col() : n[1]);
    }
    if (strcmp(what, "COLOR BORDER") == 0) {
        int fg = v[0].type != VAL_STRING, bg = v[1].type != VAL_STRING;
        int m = sb_gfx_mode();
        EVAL_CHECK(eval_color_begin());
        if (!fg && !bg && v[2].type == VAL_STRING) return m ? ERR_NONE : ERR_ILLEGAL_FUNCTION_CALL;
        if (fg) EVAL_CHECK(eval_color_fg(n[0]));
        if (bg) EVAL_CHECK(eval_color_bg(n[1]));
        if (v[2].type != VAL_STRING && (m > 1 || n[2] < 0 || n[2] > 15)) return ERR_ILLEGAL_FUNCTION_CALL;
        if (fg || bg) eval_color(n[0], n[1], fg, bg);
        return ERR_NONE;
    }
    if (strcmp(what, "SCREEN PAGES") == 0) {    /* mode, burst, the page printed to, the one shown */
        int to = v[0].type != VAL_STRING ? n[0] : sb_gfx_mode(), np = sb_gfx_pages(to);
        if (np && (n[2] >= np || n[3] >= np)) return ERR_ILLEGAL_FUNCTION_CALL;
        if (v[0].type != VAL_STRING) {
            if (!sb_gfx_mode() && !n[0] && (n[2] > 7 || n[3] > 7)) return ERR_ILLEGAL_FUNCTION_CALL;
            EVAL_CHECK(eval_screen(n[0]));
        }
        if (v[1].type != VAL_STRING && !sb_gfx_mode() && (n[1] != 0) != scr_burst) {
            scr_burst = !scr_burst;             /* (the other text mode of BIOS's two: cleared) */
            screen_text(0, 0);
        }
        if ((np && !sb_gfx_mode()) || (v[2].type == VAL_STRING && v[3].type == VAL_STRING)) return ERR_NONE;
        if (v[2].type == VAL_STRING) n[2] = scr_apage;
        if (v[3].type == VAL_STRING) n[3] = n[2];
        if (np) return gfx_set_pages(n[2], n[3]);
        return scr_set_pages(n[2], n[3]);
    }
    if (dev) {
        static const char *const devs[] = { "SCRN:", "LPT1:", "LPT2:", "LPT3:", "COM1:", "COM2:" };
        int d = 0;
        while (d < 6 && strcasecmp(v[0].sval->data, devs[d]) != 0) d++;
        if (d == 6) return ERR_ILLEGAL_FUNCTION_CALL;
        if (n[1] < 1 || n[1] > 255) return ERR_ILLEGAL_FUNCTION_CALL;
        if (d == 0) return n[1] == 40 || n[1] == 80 ? eval_width(1, n[1], 0, 0) : ERR_NONE;
        if (d > 3) return ERR_NONE;
        n[0] = n[1];
    }
    if (n[0] < 1 || n[0] > 255) return ERR_ILLEGAL_FUNCTION_CALL;
    lprint_width = n[0];
    return ERR_NONE;
}

static error_t exec_kill(env_t *env, stmt_t *s) {
    value_t fname;
    EVAL_CHECK(eval_expr(env, s->kill_stmt.filename, &fname));
    if (fname.type != VAL_STRING) { val_clear(&fname); return ERR_TYPE_MISMATCH; }
    error_t err = fileio_kill(fname.sval);
    val_clear(&fname);
    return err;
}

static error_t exec_name(env_t *env, stmt_t *s) {
    value_t old_v, new_v;
    EVAL_CHECK(eval_expr(env, s->name_stmt.oldname, &old_v));
    error_t err = eval_expr(env, s->name_stmt.newname, &new_v);
    if (err != ERR_NONE) { val_clear(&old_v); return err; }
    if (old_v.type != VAL_STRING || new_v.type != VAL_STRING) {
        val_clear(&old_v); val_clear(&new_v); return ERR_TYPE_MISMATCH;
    }
    err = fileio_rename(old_v.sval, new_v.sval);
    val_clear(&old_v); val_clear(&new_v);
    return err;
}

/* --- Binary I/O: GET, PUT, SEEK --- */

/* GET's or PUT's file and place, then the variable, element or field it
 * names (*slot, with fixlen a STRING * n's n) -- NULL when it names none */
static error_t getput_begin(env_t *env, stmt_t *s, int *handle, value_t **slot, int *fixlen) {
    file_handle_t *f;
    int pos;
    EVAL_CHECK(eval_int_of(env, s->get_put_stmt.handle_num, handle));
    EVAL_CHECK(fileio_getput(*handle, &f));
    if (s->get_put_stmt.position) {
        EVAL_CHECK(eval_int_of(env, s->get_put_stmt.position, &pos));
        EVAL_CHECK(fileio_seek(*handle, pos));
    }
    *slot = NULL;
    *fixlen = 0;
    if (s->get_put_stmt.target) {
        EVAL_CHECK(resolve_lvalue(env, s->get_put_stmt.target, slot));
        *fixlen = lvalue_fixlen(env, s->get_put_stmt.target);
    } else if (s->get_put_stmt.varname[0]) {
        *slot = env_get(env, s->get_put_stmt.varname);
        *fixlen = env_fixlen(env, s->get_put_stmt.varname);
        if (!*slot) return ERR_OUT_OF_MEMORY;
    }
    return ERR_NONE;
}

static error_t exec_get(env_t *env, stmt_t *s) {
    value_t *sv, result;
    int handle, fl;
    error_t err;
    EVAL_CHECK(getput_begin(env, s, &handle, &sv, &fl));
    if (!sv) return fileio_get_buffer(handle);
    if (sv->type == VAL_RECORD) return eval_get_record(handle, sv->rval);
    EVAL_CHECK(eval_get_value(handle, sv->type, sv->type == VAL_STRING ? sv->sval->len : 0, fl, &result));
    err = store_fixed(sv, &result, fl);
    val_clear(&result);
    return err;
}

static error_t exec_put(env_t *env, stmt_t *s) {
    value_t *v;
    int handle, fl;
    EVAL_CHECK(getput_begin(env, s, &handle, &v, &fl));
    if (!v) return fileio_put_buffer(handle);
    return v->type == VAL_RECORD ? eval_put_record(handle, v->rval) : eval_put_value(handle, v, fl);
}

/* FIELD's one item: width AS a variable or an element, its string from here
 * the file's buffer (the file: STMT_CALL's FIELD FILE, before) */
static error_t exec_field(env_t *env, stmt_t *s) {
    value_t *slot;
    sb_string_t *f;
    int width;
    EVAL_CHECK(eval_int_of(env, s->lrset.value, &width));
    if (s->lrset.target) EVAL_CHECK(resolve_lvalue(env, s->lrset.target, &slot));
    else slot = env_get(env, s->lrset.varname);
    if (!slot || slot->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    if (s->lrset.target ? lvalue_fixlen(env, s->lrset.target) : env_fixlen(env, s->lrset.varname)) return ERR_TYPE_MISMATCH;
    EVAL_CHECK(fileio_field_item(width, &f));
    if (!f) return ERR_NONE;
    string_unref(slot->sval);
    slot->sval = f;
    return ERR_NONE;
}

int eval_field_keep(sb_string_t *s, const sb_string_t *now) {
    if (!string_is_field(s)) return 0;
    fileio_field_set(s, now->data);
    return 1;
}

/* a value's bytes as GET # and PUT # have them: an INTEGER's 2, a LONG's or
 * a SINGLE's 4, a DOUBLE's 8, a string's own, a record's fields' in order
 * (a field's string a STRING * n: QuickBASIC's TYPEs have no other) */
static int bytes_of(const value_t *v) {
    int n = 0;
    switch (v->type) {
    case VAL_INTEGER: return 2;
    case VAL_DOUBLE: return 8;
    case VAL_STRING: return v->sval->len;
    case VAL_RECORD:
        for (int i = 0; i < v->rval->nfields; i++) n += bytes_of(&v->rval->fields[i]);
        return n;
    default: return 4;
    }
}

static unsigned char *bytes_from(const value_t *v, unsigned char *p) {
    short i2;
    float f4;
    const void *from = &v->ival;
    if (v->type == VAL_RECORD) {
        for (int i = 0; i < v->rval->nfields; i++) p = bytes_from(&v->rval->fields[i], p);
        return p;
    }
    if (v->type == VAL_INTEGER) { i2 = (short)v->ival; from = &i2; }
    else if (v->type == VAL_SINGLE) { f4 = (float)v->dval; from = &f4; }
    else if (v->type == VAL_DOUBLE) from = &v->dval;
    else if (v->type == VAL_STRING) from = v->sval->data;
    memcpy(p, from, (size_t)bytes_of(v));
    return p + bytes_of(v);
}

/* the bytes at p made a value of type t, n of them a string's */
static value_t bytes_value(val_type_t t, int n, const unsigned char *p) {
    short i2;
    int i4;
    float f4;
    double f8;
    switch (t) {
    case VAL_INTEGER: memcpy(&i2, p, 2); return val_integer(i2);
    case VAL_LONG: memcpy(&i4, p, 4); return val_long(i4);
    case VAL_SINGLE: memcpy(&f4, p, 4); return val_single(f4);
    case VAL_DOUBLE: memcpy(&f8, p, 8); return val_double(f8);
    default: return val_string((const char *)p, n);
    }
}

static const unsigned char *bytes_into(value_t *v, const unsigned char *p) {
    if (v->type == VAL_RECORD) {
        for (int i = 0; i < v->rval->nfields; i++) p = bytes_into(&v->rval->fields[i], p);
    } else {
        int n = bytes_of(v);
        value_t now = bytes_value(v->type, n, p);
        val_clear(v);
        *v = now;
        p += n;
    }
    return p;
}

/* GET's value: a string with no length of its own is as long as the
 * variable's is now, or in a RANDOM file as the 2 bytes before it say */
error_t eval_get_value(int handle, val_type_t t, int len, int fixlen, value_t *out) {
    file_handle_t *f;
    unsigned char small[8], *b = small;
    value_t v;
    int n, got, two = 0;
    error_t err;
    EVAL_CHECK(fileio_getput(handle, &f));
    if (t == VAL_STRING) {
        n = fixlen ? fixlen : len;
        if (!fixlen && fileio_reclen(f)) { two = 2; n = fileio_reclen(f); if (n < 2) return ERR_BAD_RECORD_LENGTH; }
    } else {
        v.type = t;
        n = bytes_of(&v);
    }
    if (n > 8 && !(b = malloc((size_t)n))) return ERR_OUT_OF_MEMORY;
    err = fileio_get_bytes(f, b, n, &got);
    if (two && err == ERR_NONE) {
        int room = n - 2;
        n = b[0] | b[1] << 8;
        fileio_set_eof(f, got < n + 2);
        if (n > room) err = ERR_BAD_RECORD_LENGTH;
    }
    if (err == ERR_NONE) *out = bytes_value(t, n, b + two);
    if (b != small) free(b);
    return err != ERR_NONE ? err : STRING_CHECK();
}

static error_t put_bytes(int handle, const value_t *v, int two) {
    file_handle_t *f;
    unsigned char small[8], *b = small;
    int n = bytes_of(v) + two;
    error_t err;
    EVAL_CHECK(fileio_getput(handle, &f));
    if (n > 8 && !(b = malloc((size_t)n))) return ERR_OUT_OF_MEMORY;
    if (two) { b[0] = (unsigned char)(n - 2); b[1] = (unsigned char)((n - 2) >> 8); }
    bytes_from(v, b + two);
    err = fileio_put_bytes(f, b, n);
    if (b != small) free(b);
    return err;
}

error_t eval_put_value(int handle, const value_t *v, int fixlen) {
    file_handle_t *f;
    EVAL_CHECK(fileio_getput(handle, &f));
    return put_bytes(handle, v, v->type == VAL_STRING && !fixlen && fileio_reclen(f) ? 2 : 0);
}

error_t eval_get_record(int handle, sb_record_t *r) {
    file_handle_t *f;
    value_t v;
    unsigned char *b;
    int n;
    error_t err;
    v.type = VAL_RECORD;
    v.rval = r;
    n = bytes_of(&v);
    EVAL_CHECK(fileio_getput(handle, &f));
    if (!(b = malloc((size_t)n + 1))) return ERR_OUT_OF_MEMORY;
    err = fileio_get_bytes(f, b, n, NULL);
    if (err == ERR_NONE) bytes_into(&v, b);
    free(b);
    return err != ERR_NONE ? err : STRING_CHECK();
}

error_t eval_put_record(int handle, const sb_record_t *r) {
    value_t v;
    v.type = VAL_RECORD;
    v.rval = (sb_record_t *)r;
    return put_bytes(handle, &v, 0);
}

static error_t exec_seek(env_t *env, stmt_t *s) {
    file_handle_t *f;
    int handle, pos;
    EVAL_CHECK(eval_int_of(env, s->seek_stmt.seek_handle, &handle));
    EVAL_CHECK(fileio_get(handle, &f));
    EVAL_CHECK(eval_int_of(env, s->seek_stmt.seek_position, &pos));
    return fileio_seek(handle, pos);
}

/* FILES spec: the directory's path, then the names, four to a line of 80:
 * one DOS could have as NAME.EXT in its columns, a directory marked */
error_t eval_files(const char *spec) {
    extern int console_width;
    char here[512], item[300], **names;
    int col = 0, per = console_width >= 18 ? console_width / 18 : 1;
    col_puts(getcwd(here, sizeof here) ? here : ".");
    col_puts("\n");
    EVAL_CHECK(fileio_names(spec, &names));
    for (char **p = names; *p; p++) {
        size_t len = strlen(*p), base, ext;
        int dir = (*p)[len - 1] == '/';
        const char *dot;
        if (dir) (*p)[--len] = '\0';
        dot = strrchr(*p, '.');
        base = dot ? (size_t)(dot - *p) : len;
        ext = dot ? len - base - 1 : 0;
        if (base <= 8 && ext <= 3 && base > 0)
            snprintf(item, sizeof item, "%-8.*s%c%-3s", (int)base, *p, dot ? '.' : ' ', dot ? dot + 1 : "");
        else snprintf(item, sizeof item, "%-12s", *p);
        if (dir) strcat(item, "<DIR>");
        len = strlen(item);
        if (col && col + (int)(len + 17) / 18 > per) { col_puts("\n"); col = 0; }
        col_puts(item);
        col += (int)(len + 18) / 18;
        if (p[1] && col < per)
            for (; len % 18 || !len; len++) col_puts(" ");
    }
    col_puts("\n");
    fileio_names_free(names);
    return ERR_NONE;
}

/* LSET (left) or RSET: nv, padded or cut to curlen -- for compiled code too */
error_t eval_lrset(int curlen, const value_t *nv, int left, value_t *out) {
    if (nv->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    const char *src = nv->sval ? nv->sval->data : "";
    int srclen = nv->sval ? nv->sval->len : 0;
    char *buf = malloc(curlen + 1);
    if (!buf) return ERR_OUT_OF_MEMORY;
    memset(buf, ' ', curlen);
    buf[curlen] = '\0';
    int copylen = srclen < curlen ? srclen : curlen;
    if (left) memcpy(buf, src, copylen);
    else memcpy(buf + curlen - copylen, src, copylen);
    *out = val_string(buf, curlen);
    free(buf);
    return STRING_CHECK();
}

/* LSET d = r, two records: r's bytes, as many as d has, into d */
error_t eval_record_lset(sb_record_t *d, const sb_record_t *r) {
    value_t dv, rv;
    int nd = pc_field_at(d, d->nfields), nr = pc_field_at(r, r->nfields);
    unsigned char *b;
    if (d == r) return ERR_NONE;
    dv.type = rv.type = VAL_RECORD;
    dv.rval = d;
    rv.rval = (sb_record_t *)r;
    if (nr < nd) nd = nr;
    b = malloc((size_t)(nd ? nd : 1));
    if (!b) return ERR_OUT_OF_MEMORY;
    for (int i = 0; i < nd; i++) b[i] = (unsigned char)pc_record_peek(&rv, i);
    for (int i = 0; i < nd; i++) pc_record_poke(&dv, i, b[i]);
    free(b);
    return STRING_CHECK();
}

/* --- Stage 6 statement handlers --- */

static void type_defs_clear(void) {
    for (int i = 0; i < type_def_count; i++) free(type_defs[i].shape);
    type_def_count = 0;
}

static error_t exec_type_def(stmt_t *s) {
    int n = s->type_def.nfields;
    rec_shape_t *sh;
    if (type_def_count == type_def_cap) {
        int cap = type_def_cap ? type_def_cap * 2 : 16;
        type_def_t *d = realloc(type_defs, (size_t)cap * sizeof *d);
        if (!d) return ERR_OUT_OF_MEMORY;
        type_defs = d;
        type_def_cap = cap;
    }
    sh = malloc(sizeof *sh + (size_t)n * sizeof *sh->fields);
    if (!sh) return ERR_OUT_OF_MEMORY;
    sh->type_idx = type_def_count;
    sh->n = n;
    for (int i = 0; i < n; i++) {
        const struct type_field *d = &s->type_def.fields[i];
        sh->fields[i].type = d->type;
        sh->fields[i].len = d->fixlen;
        sh->fields[i].shape = NULL;
        if (d->type == VAL_RECORD) {
            int ti = find_type_def(d->rec);     /* (a TYPE before this one) */
            if (ti < 0) { free(sh); return ERR_UNDEFINED_TYPE; }
            sh->fields[i].shape = type_defs[ti].shape;
        }
    }
    type_defs[type_def_count].def = s;
    type_defs[type_def_count++].shape = sh;
    return ERR_NONE;
}

static error_t exec_dim_as_type(env_t *env, stmt_t *s) {
    int ti = find_type_def(s->dim_as_type.type_name);
    if (ti < 0) return ERR_UNDEFINED_TYPE;
    /* a declaration: the record made once (QuickBASIC: a DIM in a loop
     * keeps its fields) */
    value_t *have = env_lookup(env, s->dim_as_type.name);
    if (have && have->type == VAL_RECORD) return ERR_NONE;
    sb_record_t *rec = eval_record_make(type_defs[ti].shape);
    EVAL_CHECK(STRING_CHECK());
    value_t val;
    val.type = VAL_RECORD;
    val.rval = rec;
    env_set(env, s->dim_as_type.name, &val);
    val_clear(&val);
    return ERR_NONE;
}

static error_t exec_field_assign(env_t *env, stmt_t *s) {
    if (!s->field_assign.elem && env_is_const(env, s->field_assign.var_name))
        return ERR_CONST_REASSIGN;
    value_t *f;
    val_type_t ft;
    int fl;
    /* the value first, then the target's subscripts (QBasic's order) */
    value_t v;
    EVAL_CHECK(eval_expr(env, s->field_assign.value, &v));
    error_t err = field_slot(env, s->field_assign.var_name, s->field_assign.field_name,
                             s->field_assign.elem, &f, &ft, &fl, NULL);
    if (err == ERR_NONE && ft == VAL_RECORD) {
        err = record_store(f, &v);
        val_clear(&v);
        return err;
    }
    if (err == ERR_NONE) err = val_coerce(&v, ft);
    if (err == ERR_NONE) err = fix_string(&v, fl);
    if (err == ERR_NONE) val_assign(f, &v);
    val_clear(&v);
    return err;
}

/* --- MID$ l-value assignment --- */

static error_t exec_mid_assign(env_t *env, stmt_t *s) {
    value_t *sv;
    unsigned gen;
    if (s->mid_assign.target)           /* an element's string, or a field's */
        EVAL_CHECK(resolve_lvalue(env, s->mid_assign.target, &sv));
    else {
        if (env_is_const(env, s->mid_assign.var_name))
            return ERR_CONST_REASSIGN;
        sv = env_get(env, s->mid_assign.var_name);
    }
    gen = array_generation;
    if (!sv) return ERR_UNDEFINED_VAR;
    if (sv->type != VAL_STRING) return ERR_TYPE_MISMATCH;

    /* Evaluate start position (1-based) */
    value_t start_v;
    EVAL_CHECK(eval_expr(env, s->mid_assign.start, &start_v));
    int start;
    error_t err = val_to_integer(&start_v, &start);
    val_clear(&start_v);
    if (err != ERR_NONE) return err;

    int slen = sv->sval->len;
    if (!INT16_OK(start)) return ERR_OVERFLOW;
    start--; /* convert to 0-based */

    /* Evaluate optional length */
    int maxlen = slen - start;
    if (s->mid_assign.length) {
        value_t len_v;
        EVAL_CHECK(eval_expr(env, s->mid_assign.length, &len_v));
        int length;
        err = val_to_integer(&len_v, &length);
        val_clear(&len_v);
        if (err != ERR_NONE) return err;
        if (!INT16_OK(length)) return ERR_OVERFLOW;
        if (length < maxlen) maxlen = length;
    }

    /* Evaluate replacement string */
    value_t rep_v, result;
    EVAL_CHECK(eval_expr(env, s->mid_assign.value, &rep_v));
    /* (the value first, then the place: QBasic's order) */
    if (start < 0 || start >= slen || maxlen < 0) err = ERR_ILLEGAL_FUNCTION_CALL;
    else err = eval_mid_set(sv->sval, start, slen, maxlen, &rep_v, &result);
    val_clear(&rep_v);
    if (err != ERR_NONE) return err;
    if (s->mid_assign.target) {
        /* (the element found again only if an array moved meanwhile: a
         * REDIM in a FUNCTION the value called) */
        if (array_generation != gen) err = resolve_lvalue(env, s->mid_assign.target, &sv);
        if (err == ERR_NONE && !eval_field_keep(sv->sval, result.sval)) val_assign(sv, &result);
    } else if (!eval_field_keep(sv->sval, result.sval))
        env_set(env, s->mid_assign.var_name, &result);
    val_clear(&result);
    return err;
}

/* MID$ = rep's new string: slen bytes of old, rep's over them from start
 * (0-based), maxlen at most -- for compiled code too */
error_t eval_mid_set(const sb_string_t *old, int start, int slen, int maxlen,
                     const value_t *rep, value_t *out) {
    if (rep->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    int rep_len = rep->sval->len;
    int replace_count = (rep_len < maxlen) ? rep_len : maxlen;

    /* Build result: same length as original */
    char *buf = malloc(slen + 1);
    if (!buf) return ERR_OUT_OF_MEMORY;
    memcpy(buf, old->data, slen);
    memcpy(buf + start, rep->sval->data, replace_count);
    buf[slen] = '\0';
    *out = val_string(buf, slen);
    free(buf);
    return STRING_CHECK();
}

/* --- Statement dispatch --- */

/* TRACE ON's [line] before a statement */
void eval_trace(const stmt_t *s) {
    if (trace_enabled && s->type != STMT_REM && s->type != STMT_LABEL
        && s->type != STMT_DATA && s->type != STMT_TRACE && s->type != STMT_CONST)
        col_printf("[%d] ", s->line);
}

/* d (n bytes; none is found nowhere) from p on, or NULL */
static const char *bytes_find(const char *p, const char *end, const char *d, int n) {
    for (; n > 0 && end - p >= n; p++)
        if (memcmp(p, d, (size_t)n) == 0) return p;
    return NULL;
}

error_t eval_stmt(env_t *env, stmt_t *s) {
    if (trace_enabled)
        eval_trace(s);
    switch (s->type) {
        case STMT_PRINT:        return exec_print(env, s);
        case STMT_LPRINT:       return exec_lprint(env, s);
        case STMT_INPUT:        return exec_input(env, s);
        case STMT_CLS:          return exec_cls(env, s);
        case STMT_LOCATE:       return exec_locate(env, s);
        case STMT_COLOR:        return exec_color(env, s);
        case STMT_ASSIGN:       return exec_assign(env, s);
        case STMT_NEXT:
            /* a NEXT outside a lowered unit has no FOR to find */
            return ERR_NEXT_WITHOUT_FOR;
        case STMT_IF:
        case STMT_FOR:
        case STMT_WHILE:
        case STMT_DO_LOOP:
        case STMT_SELECT: {
            /* a block statement on its own (immediate mode): lowered
             * and run as a unit */
            error_t err;
            code_t *c = lower_one(s, &err);
            if (!c) return err;
            err = run_code(env, c, 0);
            code_free(c);
            return err;
        }
        case STMT_CALL:         return exec_call_stmt(env, s);
        case STMT_CONST:        return exec_const(env, s);
        case STMT_DIM:          return exec_dim(env, s);
        case STMT_ARRAY_ASSIGN: return exec_array_assign(env, s);
        case STMT_ERASE:        return exec_erase(env, s);
        case STMT_READ:         return exec_read(env, s);
        case STMT_RESTORE:      return exec_restore(s);
        case STMT_END:          return ERR_EXIT;
        case STMT_RUN: {
            value_t f;
            error_t err;
            if (s->run_stmt.label[0]) {
                ast_name_copy(run_label, s->run_stmt.label);
                return ERR_RUN;
            }
            if (!s->run_stmt.file) return ERR_RUN;
            EVAL_CHECK(eval_expr(env, s->run_stmt.file, &f));
            err = eval_chain_check(&f);     /* (the same look for it as CHAIN's) */
            val_clear(&f);
            if (err != ERR_NONE) return err;
            chain_is_run = 1;
            return ERR_CHAIN;
        }
        case STMT_COMMON:               /* (an array of it no DIM has made is none yet) */
            for (int i = 0; i < s->common.n; i++)
                if (s->common.is_array[i]) array_none_yet(s->common.names[i]);
            return ERR_NONE;
        case STMT_PLAY: {
            value_t v;
            error_t err;
            EVAL_CHECK(eval_expr(env, s->shell_stmt.command, &v));
            err = eval_play(&v);
            val_clear(&v);
            return err;
        }
        case STMT_SOUND: {
            value_t f, d;
            error_t err;
            EVAL_CHECK(eval_expr(env, s->event.n, &f));
            err = eval_expr(env, s->event.value, &d);
            if (err != ERR_NONE) { val_clear(&f); return err; }
            err = eval_sound(&f, &d);
            val_clear(&f);
            val_clear(&d);
            return err;
        }
        case STMT_CHAIN: {
            value_t f;
            error_t err;
            EVAL_CHECK(eval_expr(env, s->shell_stmt.command, &f));
            err = eval_chain_check(&f);
            val_clear(&f);
            return err != ERR_NONE ? err : ERR_CHAIN;
        }
        case STMT_REM:          return ERR_NONE;
        case STMT_LABEL:        return ERR_NONE;
        case STMT_DECLARE:      return ERR_NONE;
        case STMT_SHARED:       return ERR_NONE;
        case STMT_STATIC:       return ERR_NONE;
        case STMT_DATA:         return ERR_NONE;

        case STMT_OPTION_BASE:
            option_base = s->option_base.base;
            return ERR_NONE;

        case STMT_SUB_DEF:
        case STMT_FUNC_DEF:
            return ERR_NONE;

        case STMT_EXIT:
            switch (s->exit_stmt.what) {
                case EXIT_FOR: case EXIT_WHILE: case EXIT_DO:
                    return ERR_SYNTAX;      /* (in no such loop: the rest are jumps) */
                case EXIT_SUB:      return ERR_EXIT_SUB;
                case EXIT_FUNCTION: return ERR_EXIT_FUNCTION;
            }
            return ERR_INTERNAL;

        case STMT_GOTO: {
            int idx = find_label(s->goto_stmt.label);
            if (idx < 0) return ERR_UNDEFINED_LABEL;
            goto_target = idx;
            return ERR_GOTO;
        }

        case STMT_GOSUB: {
            int idx = find_label(s->goto_stmt.label);
            if (idx < 0) return ERR_UNDEFINED_LABEL;
            goto_target = idx;
            return ERR_GOSUB;
        }

        case STMT_RETURN:
            if (s->goto_stmt.label[0]) ast_name_copy(return_label, s->goto_stmt.label);
            else return_label[0] = '\0';
            return ERR_RETURN;

        case STMT_SWAP: {
            if (lvalue_is_const(env, s->swap_stmt.lhs))
                return ERR_CONST_REASSIGN;
            if (lvalue_is_const(env, s->swap_stmt.rhs))
                return ERR_CONST_REASSIGN;
            value_t *v1, *v2;
            error_t e1 = resolve_lvalue(env, s->swap_stmt.lhs, &v1);
            if (e1 != ERR_NONE) return e1;
            error_t e2 = resolve_lvalue(env, s->swap_stmt.rhs, &v2);
            if (e2 != ERR_NONE) return e2;
            if ((v1->type == VAL_RECORD || v2->type == VAL_RECORD) &&
                (v1->type != v2->type || v1->rval->type_idx != v2->rval->type_idx))
                return ERR_TYPE_MISMATCH;
            value_t tmp = *v1;
            *v1 = *v2;
            *v2 = tmp;
            /* (a fixed-length string gets the other's value cut or padded) */
            EVAL_CHECK(fix_string(v1, lvalue_fixlen(env, s->swap_stmt.lhs)));
            return fix_string(v2, lvalue_fixlen(env, s->swap_stmt.rhs));
        }

        case STMT_RANDOMIZE: {
            double seed = 0.0;
            if (s->randomize.seed) {
                value_t v;
                EVAL_CHECK(eval_expr(env, s->randomize.seed, &v));
                error_t cerr = val_to_double(&v, &seed);
                val_clear(&v);
                if (cerr != ERR_NONE) return cerr;
            }
            return eval_randomize(s->randomize.seed != NULL, seed);
        }

        case STMT_SLEEP: {
            if (s->sleep_stmt.duration) {
                value_t v;
                EVAL_CHECK(eval_expr(env, s->sleep_stmt.duration, &v));
                error_t err = eval_sleep(&v);
                val_clear(&v);
                return err;
            }
            return eval_sleep(NULL);
        }

        case STMT_OPEN:         return exec_open(env, s);
        case STMT_CLOSE:        return exec_close(env, s);
        case STMT_PRINT_FILE:   return exec_print_file(env, s);
        case STMT_WRITE_FILE:   return exec_write_file(env, s);
        case STMT_INPUT_FILE:   return exec_input_file(env, s);
        case STMT_LINE_INPUT:   return exec_line_input(env, s);
        case STMT_LINE_INPUT_CONSOLE: return exec_line_input_console(env, s);
        case STMT_WRITE_CONSOLE: return exec_write_console(env, s);
        case STMT_DEF_FN: {
            /* The scan registered it (a DEF FN is defined before the
             * program runs: a use before the DEF is fine, as s32-bc has it
             * -- the user's ruling, QuickBASIC refusing it).  Met again,
             * nothing: it used to register once more each time it ran, a
             * DEF in a loop filling the table. */
            proc_entry_t *p = find_proc(s->def_fn.name);
            if (p && p->def == s) return ERR_NONE;
            /* Register DEF FN in proc table (whether name(args) is an
             * array depends on it: a cached array is stale) */
            array_generation++; array_dim_generation++;
            return proc_register(s->def_fn.name, s);
        }

        case STMT_SHELL: {
            value_t cmd;
            error_t err;
            if (!s->shell_stmt.command) return eval_shell(NULL);
            EVAL_CHECK(eval_expr(env, s->shell_stmt.command, &cmd));
            err = eval_shell(&cmd);
            val_clear(&cmd);
            return err;
        }

        case STMT_CHDIR:
        case STMT_MKDIR:
        case STMT_RMDIR: {
            value_t path;
            EVAL_CHECK(eval_expr(env, s->shell_stmt.command, &path));
            error_t err = eval_dir(s->type, &path);
            val_clear(&path);
            return err;
        }

        case STMT_POKE: {
            value_t av, vv;
            EVAL_CHECK(eval_expr(env, s->poke_stmt.addr, &av));
            error_t err = eval_expr(env, s->poke_stmt.value, &vv);
            if (err != ERR_NONE) { val_clear(&av); return err; }
            int offset, val;
            err = val_to_integer(&av, &offset);
            if (err == ERR_NONE) err = val_to_integer(&vv, &val);
            val_clear(&av); val_clear(&vv);
            if (err != ERR_NONE) return err;
            return eval_poke(offset, val);
        }

        case STMT_DEF_SEG: {
            int seg;
            if (!s->shell_stmt.command) { pc_def_seg_home(); return ERR_NONE; }
            EVAL_CHECK(eval_int_of(env, s->shell_stmt.command, &seg));
            return pc_def_seg(seg);
        }

        case STMT_OUT:
        case STMT_WAIT: {               /* the port, then the value(s), made integers */
            int port, a, b = 0;
            EVAL_CHECK(eval_int_of(env, s->port_stmt.port, &port));
            EVAL_CHECK(eval_int_of(env, s->port_stmt.a, &a));
            if (s->port_stmt.b) EVAL_CHECK(eval_int_of(env, s->port_stmt.b, &b));
            return s->type == STMT_OUT ? pc_out(port, a) : pc_wait(port, a, b);
        }

        case STMT_VIEW_PRINT: {         /* VIEW PRINT [top TO bottom] */
            int top = 0, bottom = 0;
            if (s->width_stmt.columns) {
                EVAL_CHECK(eval_int_of(env, s->width_stmt.columns, &top));
                EVAL_CHECK(eval_int_of(env, s->width_stmt.rows, &bottom));
            }
            return eval_view_print(s->width_stmt.columns != NULL, top, bottom);
        }

        case STMT_DRAW: {
            value_t v;
            EVAL_CHECK(eval_expr(env, s->shell_stmt.command, &v));
            error_t err = eval_draw(&v);
            val_clear(&v);
            return err;
        }

        case STMT_SCREEN: {
            int mode;
            if (!s->shell_stmt.command) return ERR_NONE;    /* (SCREEN , , 3, 2: pages only) */
            EVAL_CHECK(gfx_eval_int(env, s->shell_stmt.command, &mode));
            return eval_screen(mode);
        }

        case STMT_LSET:
        case STMT_RSET: {
            /* LSET/RSET a string: cut or padded to its length; LSET of a
             * record by another, of any TYPE: its bytes */
            value_t *cur, nv, result;
            error_t err;
            if (s->lrset.target) EVAL_CHECK(resolve_lvalue(env, s->lrset.target, &cur));
            else cur = env_get(env, s->lrset.varname);
            if (cur && cur->type == VAL_RECORD && s->type == STMT_LSET) {
                EVAL_CHECK(eval_expr(env, s->lrset.value, &nv));
                err = nv.type == VAL_RECORD ? eval_record_lset(cur->rval, nv.rval) : ERR_TYPE_MISMATCH;
                val_clear(&nv);
                return err;
            }
            if (!cur || cur->type != VAL_STRING) return ERR_TYPE_MISMATCH;
            int curlen = cur->sval ? cur->sval->len : 0;
            if (curlen == 0) return ERR_NONE; /* zero-length: nothing to do */
            EVAL_CHECK(eval_expr(env, s->lrset.value, &nv));
            err = eval_lrset(curlen, &nv, s->type == STMT_LSET, &result);
            val_clear(&nv);
            if (err != ERR_NONE) return err;
            if (s->lrset.target) err = resolve_lvalue(env, s->lrset.target, &cur);  /* (a FUNCTION may have moved it) */
            else cur = env_get(env, s->lrset.varname);
            if (err == ERR_NONE && !eval_field_keep(cur->sval, result.sval)) val_assign(cur, &result);
            val_clear(&result);
            return err;
        }

        case STMT_FIELD: return exec_field(env, s);

        case STMT_WIDTH: {
            int w = 0, rows = 0;
            if (s->width_stmt.columns) EVAL_CHECK(eval_int_of(env, s->width_stmt.columns, &w));
            if (s->width_stmt.rows) EVAL_CHECK(eval_int_of(env, s->width_stmt.rows, &rows));
            return eval_width(s->width_stmt.columns != NULL, w, s->width_stmt.rows != NULL, rows);
        }

        case STMT_NOOP:
            return ERR_NONE;

        case STMT_PSET:
        case STMT_LINE_G:
        case STMT_CIRCLE:
        case STMT_PAINT:
        case STMT_PALETTE:
        case STMT_VIEW:
        case STMT_WINDOW:
            return exec_gfx(env, s);

        case STMT_GFX_GET:
        case STMT_GFX_PUT:
            return exec_gfx_getput(env, s);

        case STMT_CLEAR: {
            int n;                      /* (sizes for DOS's memory: only looked at) */
            if (s->port_stmt.port) EVAL_CHECK(eval_int_of(env, s->port_stmt.port, &n));
            if (s->port_stmt.a) EVAL_CHECK(eval_int_of(env, s->port_stmt.a, &n));
            if (s->port_stmt.b) {
                EVAL_CHECK(eval_int_of(env, s->port_stmt.b, &n));
                EVAL_CHECK(eval_clear_stack(n));
            }
            if (env != program_global_env) return ERR_ILLEGAL_FUNCTION_CALL;    /* (in a procedure) */
            env_zero(env);
            for (int i = 0; i < proc_count; i++) env_zero(PROC(i)->static_env);
            eval_clear();
            gosub_top = main_act ? main_act->gosub_base : 0;
            on_error_label_idx = -1;
            on_error_active = 0;
            return ERR_NONE;
        }

        case STMT_KILL:         return exec_kill(env, s);
        case STMT_NAME:         return exec_name(env, s);
        case STMT_GET:          return exec_get(env, s);
        case STMT_PUT:          return exec_put(env, s);
        case STMT_SEEK:         return exec_seek(env, s);

        case STMT_TYPE_DEF:     return ERR_NONE;        /* (known from the start: scan_one_stmt) */
        case STMT_DIM_AS_TYPE:  return exec_dim_as_type(env, s);
        case STMT_FIELD_ASSIGN: return exec_field_assign(env, s);
        case STMT_MID_ASSIGN:   return exec_mid_assign(env, s);

        case STMT_EVENT_ON: {
            int n = 0, target = -1;
            if (s->event.n) EVAL_CHECK(eval_int_of(env, s->event.n, &n));
            if (s->event.label[0]) {
                target = main_code ? code_find_label(main_code, s->event.label) : -1;
                if (target < 0) return ERR_UNDEFINED_LABEL;
            }
            return eval_event_on(s->event.kind, n, target);
        }

        case STMT_EVENT_SET: {
            int n = 0;
            if (s->event.n) EVAL_CHECK(eval_int_of(env, s->event.n, &n));
            return eval_event_set(s->event.kind, n, s->event.action);
        }

        case STMT_KEY_SET: {
            int n;
            value_t v;
            error_t err;
            EVAL_CHECK(eval_int_of(env, s->event.n, &n));
            EVAL_CHECK(eval_expr(env, s->event.value, &v));
            err = eval_key_define(n, &v);
            val_clear(&v);
            return err;
        }

        case STMT_KEY_LIST:
            eval_key_list();
            return ERR_NONE;

        case STMT_ON_ERROR: {
            /* (in the handler, QBasic: GOTO 0 stops the program with the
             * error being handled; another label is the handler from now,
             * this one still RESUMEs) */
            if (s->on_error.label[0] == '\0') {
                /* ON ERROR GOTO 0: disable error trapping */
                on_error_label_idx = -1;
                if (on_error_active) { error_raised_code = on_error_err_code; return ERR_ON_ERROR_GOTO; }
            } else {
                int idx = main_code ? code_find_label(main_code, s->on_error.label) : -1;
                if (idx < 0) return ERR_UNDEFINED_LABEL;
                on_error_label_idx = idx;
            }
            return ERR_NONE;
        }

        case STMT_RESUME:
            resume_is_next = s->resume_stmt.resume_next;
            if (resume_is_next == 2) {
                strncpy(resume_label, s->resume_stmt.label, 63);
                resume_label[63] = '\0';
            }
            return ERR_RESUME_WITHOUT_ERROR; /* handled in eval_program loop */

        case STMT_ERROR_RAISE: {
            value_t v;
            EVAL_CHECK(eval_expr(env, s->error_raise.errnum, &v));
            int code;
            error_t cerr = val_to_integer(&v, &code);
            val_clear(&v);
            if (cerr != ERR_NONE) return cerr;
            if (!INT16_OK(code)) return ERR_OVERFLOW;
            if (code < 1 || code > 255) return ERR_ILLEGAL_FUNCTION_CALL;
            on_error_err_code = code;
            error_raised_code = code;
            on_error_err_line = cur_basic_line;
            return ERR_ON_ERROR_GOTO;
        }

        case STMT_DEFTYPE:
            exec_deftype(s);
            return ERR_NONE;

        case STMT_ON_GOTO: {
            value_t v;
            EVAL_CHECK(eval_expr(env, s->on_branch.index, &v));
            int idx;
            error_t cerr = val_to_integer(&v, &idx);
            val_clear(&v);
            if (cerr != ERR_NONE) return cerr;
            if (idx < 0 || idx > 255) return ERR_ILLEGAL_FUNCTION_CALL;
            if (idx < 1 || idx > s->on_branch.nlabels)
                return ERR_NONE; /* out of range: just continue */
            int target = find_label(s->on_branch.labels[idx - 1]);
            if (target < 0) return ERR_UNDEFINED_LABEL;
            goto_target = target;
            return ERR_GOTO;
        }

        case STMT_ON_GOSUB: {
            value_t v;
            EVAL_CHECK(eval_expr(env, s->on_branch.index, &v));
            int idx;
            error_t cerr = val_to_integer(&v, &idx);
            val_clear(&v);
            if (cerr != ERR_NONE) return cerr;
            if (idx < 0 || idx > 255) return ERR_ILLEGAL_FUNCTION_CALL;
            if (idx < 1 || idx > s->on_branch.nlabels)
                return ERR_NONE; /* out of range: just continue */
            int target = find_label(s->on_branch.labels[idx - 1]);
            if (target < 0) return ERR_UNDEFINED_LABEL;
            goto_target = target;
            return ERR_GOSUB;
        }

        case STMT_BEEP:
            music_beep();
            return ERR_NONE;

        case STMT_OPTION_EXPLICIT:
            return ERR_NONE;

        case STMT_DIM_SCALAR: {
            /* Declare scalar variable with default value -- once: DIM is
             * a declaration (QuickBASIC: one in a loop does not reset it) */
            if (env_lookup(env, s->dim_scalar.name)) return ERR_NONE;
            value_t def = s->dim_scalar.fixlen ? fixed_value(s->dim_scalar.fixlen)
                        : val_default(s->dim_scalar.typed ? s->dim_scalar.scalar_type
                                                          : resolve_var_type(s->dim_scalar.name));
            env_set(env, s->dim_scalar.name, &def);
            val_clear(&def);
            if (s->dim_scalar.fixlen) {
                var_entry_t *e = env_entry(env, s->dim_scalar.name);
                if (e) e->fixlen = s->dim_scalar.fixlen;
            }
            return ERR_NONE;
        }

        case STMT_TRACE:
            trace_enabled = s->trace.enabled;
            return ERR_NONE;

        case STMT_SPLIT: {
            /* SPLIT str$, delim$, array$() */
            value_t sv, dv;
            EVAL_CHECK(eval_expr(env, s->split.str_expr, &sv));
            error_t err2 = eval_expr(env, s->split.delim_expr, &dv);
            if (err2 != ERR_NONE) { val_clear(&sv); return err2; }
            if (sv.type != VAL_STRING || dv.type != VAL_STRING) {
                val_clear(&sv);
                val_clear(&dv);
                return ERR_TYPE_MISMATCH;
            }
            const char *p = sv.sval->data, *end = p + sv.sval->len;
            const char *delim = dv.sval->data;
            int dlen = dv.sval->len;

            /* Count pieces */
            int count = 1;
            for (const char *q = p; (q = bytes_find(q, end, delim, dlen)) != NULL; q += dlen) count++;

            /* REDIM the target array */
            int sizes[1] = { count }, lb[1] = { option_base };
            array_remove(s->split.array_name);
            error_t aerr = array_dim(s->split.array_name, VAL_STRING,
                                      sizes, 1, lb);
            if (aerr != ERR_NONE) { val_clear(&sv); val_clear(&dv); return aerr; }

            /* Split and store */
            for (int i = 0; i < count; i++) {
                const char *next = bytes_find(p, end, delim, dlen);
                value_t piece = val_string(p, (int)((next ? next : end) - p));
                int idx[1] = { i + option_base };
                array_set(s->split.array_name, idx, 1, &piece);
                val_clear(&piece);
                if (next) p = next + dlen;
            }
            val_clear(&sv);
            val_clear(&dv);
            return ERR_NONE;
        }
    }

    return ERR_INTERNAL;
}

error_t eval_stmts(env_t *env, stmt_t *stmts) {
    error_t err;
    code_t *c = lower_stmts(stmts, &err);
    if (!c) return err;
    err = run_code(env, c, 0);
    code_free(c);
    return err;
}

/* --- Program execution with GOTO/GOSUB/SUB/FUNCTION support --- */

/* a DATA item, the next of the program's: the interpreter's scan, and
 * compiled code's (s32-bc) as it starts */
error_t eval_data_add(const value_t *v, int quoted) {
    if (data_pool_count == data_pool_cap) {
        int cap = data_pool_cap ? data_pool_cap * 2 : 1024;
        value_t *t = realloc(data_pool, cap * sizeof(*t));
        if (!t) return ERR_OUT_OF_MEMORY;
        data_pool = t;
        unsigned char *q = realloc(data_quoted, cap);
        if (!q) return ERR_OUT_OF_MEMORY;
        data_quoted = q;
        data_pool_cap = cap;
    }
    data_quoted[data_pool_count] = (unsigned char)quoted;
    data_pool[data_pool_count++] = val_copy(v);
    return ERR_NONE;
}

static void data_pool_clear(void) {
    for (int i = 0; i < data_pool_count; i++)
        val_clear(&data_pool[i]);
    data_pool_count = 0;
    data_read_ptr = 0;
}

/* Recursively scan a statement list for labels (RESTORE's DATA offsets),
 * DATA, and SUB/FUNCTION defs. */
static error_t scan_stmt_list(stmt_t *s);

/* DIM with constant bounds in the main program: QuickBASIC makes such an
 * array when it compiles, so it exists from the start and a reference
 * may come before the DIM.  OPTION BASE counts in source order. */
/* a bound written as a number (a static DIM's): its value */
static int literal_int(const expr_t *d, int *out) {
    return d && d->type == EXPR_LITERAL && d->literal.type != VAL_STRING &&
           val_to_integer(&d->literal, out) == ERR_NONE;
}

static void scan_static_dim(stmt_t *s) {
    int sizes[MAX_ARRAY_DIMS], lowers[MAX_ARRAY_DIMS];
    s->dim_stmt.is_static = 0;
    if (s->dim_stmt.is_redim || !s->dim_stmt.const_bounds) return;      /* (also: under '$DYNAMIC) */
    for (int i = 0; i < s->dim_stmt.ndims; i++) {
        int upper;
        lowers[i] = option_base;
        if (s->dim_stmt.lower[i] && !literal_int(s->dim_stmt.lower[i], &lowers[i])) return;
        if (!literal_int(s->dim_stmt.dims[i], &upper)) return;
        sizes[i] = upper - lowers[i] + 1;
        if (sizes[i] <= 0) return;
    }
    if (array_find(s->dim_stmt.name)) return;
    if (array_dim(s->dim_stmt.name, dim_type(s), sizes,
                  s->dim_stmt.ndims, lowers) == ERR_NONE) {
        s->dim_stmt.is_static = 1;
        array_mark_fixed(s->dim_stmt.name);
    }
}

static error_t scan_one_stmt(stmt_t *s) {
    if (s->type == STMT_OPTION_BASE)
        option_base = s->option_base.base;
    if (s->type == STMT_DEFTYPE)        /* (in the text's order, as QuickBASIC reads them, for static DIMs) */
        exec_deftype(s);
    if (s->type == STMT_TYPE_DEF) {     /* (a declaration, known before the program runs) */
        error_t err = exec_type_def(s);
        if (err != ERR_NONE) { error_at = s->line; return err; }
    }
    if (s->type == STMT_DIM) {
        if (s->dim_stmt.shared) dim_shared_add(s->dim_stmt.name, 1);
        scan_static_dim(s);
    }
    if (s->type == STMT_DIM_SCALAR && s->dim_scalar.shared)
        dim_shared_add(s->dim_scalar.name, 0);
    if (s->type == STMT_DIM_AS_TYPE && s->dim_as_type.shared)
        dim_shared_add(s->dim_as_type.name, 0);
    if (s->type == STMT_SHARED)         /* (the module's own: COMMON SHARED a()) */
        for (int i = 0; i < s->shared.nvars; i++) {
            char nm[68];
            size_t n = strlen(s->shared.varnames[i]);
            snprintf(nm, sizeof nm, "%s", s->shared.varnames[i]);
            if (n > 2 && strcmp(nm + n - 2, "()") == 0) nm[n - 2] = '\0';
            dim_shared_add(nm, n > 2 && strcmp(s->shared.varnames[i] + n - 2, "()") == 0);
        }
    if (s->type == STMT_CONST)          /* (a module CONST: every procedure's; the scan is the main program's) */
        dim_shared_add(s->const_stmt.name, 0);
    if (s->type == STMT_LABEL) {
        if (label_count == label_cap) {
            int cap = label_cap ? label_cap * 2 : 256;
            label_entry_t *t = realloc(label_table, cap * sizeof(*t));
            if (!t) return ERR_OUT_OF_MEMORY;
            label_table = t;
            label_cap = cap;
        }
        ast_name_copy(label_table[label_count].name, s->label.name);
        label_table[label_count].data_offset = data_pool_count;
        label_count++;
    }
    if (s->type == STMT_DEF_FN && !find_proc(s->def_fn.name)) {
        error_t perr = proc_register(s->def_fn.name, s);
        if (perr != ERR_NONE) return perr;
    }
    if (s->type == STMT_DATA)
        for (int j = 0; j < s->data_stmt.nvalues; j++)
            EVAL_CHECK(eval_data_add(&s->data_stmt.values[j], s->data_stmt.quoted[j]));
    if (s->type == STMT_SUB_DEF || s->type == STMT_FUNC_DEF) {
        error_t perr = proc_register(s->proc_def.name, s);
        if (perr != ERR_NONE) return perr;
    }
    /* Recurse into block bodies */
    error_t err;
    switch (s->type) {
        case STMT_IF:
            err = scan_stmt_list(s->if_stmt.then_body);
            if (err != ERR_NONE) return err;
            if (s->if_stmt.else_body) {
                err = scan_stmt_list(s->if_stmt.else_body);
                if (err != ERR_NONE) return err;
            }
            break;
        case STMT_FOR:
            err = scan_stmt_list(s->for_stmt.body);
            if (err != ERR_NONE) return err;
            break;
        case STMT_WHILE:
            err = scan_stmt_list(s->while_stmt.body);
            if (err != ERR_NONE) return err;
            break;
        case STMT_DO_LOOP:
            err = scan_stmt_list(s->do_loop.body);
            if (err != ERR_NONE) return err;
            break;
        case STMT_SELECT:
            for (case_clause_t *c = s->select_stmt.clauses; c; c = c->next) {
                err = scan_stmt_list(c->body);
                if (err != ERR_NONE) return err;
            }
            break;
        default:
            break;
    }
    return ERR_NONE;
}

static error_t scan_stmt_list(stmt_t *s) {
    for (; s; s = s->next) {
        error_t err = scan_one_stmt(s);
        if (err != ERR_NONE) return err;
    }
    return ERR_NONE;
}

error_t act_begin(act_t *a, env_t *env, code_t *c, int is_main) {
    if (stack_exhausted()) return ERR_STACK_OVERFLOW;
    a->env = env;
    a->c = c;
    a->is_main = is_main;
    a->saved_code = cur_code;
    a->fors = NULL;
    a->nfors = a->cap_fors = 0;
    a->gosub_base = gosub_top;
    cur_code = c;
    if (is_main) main_act = a;
    return ERR_NONE;
}

/* a compiled procedure's activation: the stack's room, as act_begin asks */
error_t eval_enter(void) { return stack_exhausted() ? ERR_STACK_OVERFLOW : ERR_NONE; }

/* none of these names is read as anything but its variable: not a
 * builtin's, not ERR or ERL (a native procedure keeps its variables in
 * C, where a builtin's name would be a variable) */
int eval_names_plain(const char *const *names, int n) {
    for (int i = 0; i < n; i++)
        if (builtin_exists(names[i]) || strcmp(names[i], "ERR") == 0 ||
            strcmp(names[i], "ERL") == 0 || strncmp(names[i], "FN", 2) == 0)
            return 0;
    return 1;
}

void act_end(act_t *a) {
    if (a == main_act) main_act = NULL;
    if (gosub_top > a->gosub_base) gosub_top = a->gosub_base;
    free(a->fors);
    cur_code = a->saved_code;
}

/* one op; inlined into the executor's loop, called by compiled code */
/* A plain RETURN (no label), when a GOSUB of this activation is open:
 * 1, *pc the op after it, as act_transfer returns; 0 when it is not
 * (RETURN without GOSUB is the executor's to report) */
int act_return(act_t *a, int *pc) {
    if (gosub_top <= a->gosub_base) return 0;
    *pc = gosub_stack[--gosub_top];
    return 1;
}

/* The FOR at op k reached, its counter set (var: its value, or NULL):
 * its frame made -- in loose code, when the loop runs, on top of the
 * stack, its own running loop and every one above that dropped */
error_t act_for_enter(act_t *a, int k, int runs, double limit, double step, value_t *var) {
    stmt_t *s = a->c->ops[k].s;
    for_slot_t *f;
    if (a->c->loose) {
        for (int i = a->nfors - 1; i >= 0; i--)
            if (a->fors[i].s == s) { a->nfors = i; break; }
        if (!runs) return ERR_NONE;
        if (a->nfors == a->cap_fors) {
            int cap = a->cap_fors ? a->cap_fors * 2 : 8;
            for_slot_t *t = realloc(a->fors, cap * sizeof(*t));
            if (!t) return ERR_OUT_OF_MEMORY;
            a->fors = t;
            a->cap_fors = cap;
        }
        f = &a->fors[a->nfors++];
    } else {
        if (!a->fors && !(a->fors = calloc((size_t)a->c->nfor, sizeof(*f))))
            return ERR_OUT_OF_MEMORY;
        f = &a->fors[a->c->ops[k].slot];
    }
    f->s = s;
    f->limit = limit;
    f->step = step;
    f->body_pc = k + 1;
    f->var = var;               /* the counter's value, as of now */
    f->gen = env_generation;
    return ERR_NONE;
}

/* a NEXT whose FOR has not run (a GOTO into its body, a FOR that failed
 * and was resumed past): QBasic's has the limit as never set, 0, and the
 * step too, a literal as well, but for an INTEGER loop that writes none,
 * whose step is the 1 in its NEXT (tests/native/intoloop.bas) */
static error_t for_next_unset(env_t *env, const op_t *op, int *yes) {
    const value_t *v = env_get(env, op->s->for_stmt.var_name);
    for_slot_t z = { op->s, 0.0, !op->s->for_stmt.step && v && v->type == VAL_INTEGER, op->slot + 1, NULL, 0 };
    return for_next(env, op->s, &z, yes);
}

static error_t event_poll(void);

static inline __attribute__((always_inline)) error_t act_step_in(act_t *a, int *ppc, int poll) {
    env_t *env = a->env;
    int pc = *ppc;
    if (poll && eval_events_armed) {
        error_t ev = event_poll();
        if (ev != ERR_NONE) return ev;
    }
    op_t *op = &a->c->ops[pc];
    error_t err;
    int yes;
    switch (op->kind) {
        case OP_JUMP:
            *ppc = op->target;
            return ERR_NONE;
        case OP_JFALSE: {
            value_t cond;
            EVAL_CHECK(eval_expr(env, op->cond, &cond));
            yes = val_is_true(&cond);
            val_clear(&cond);
            *ppc = (yes != op->invert) ? pc + 1 : op->target;
            return ERR_NONE;
        }
        case OP_FOR: {
            for_slot_t f;
            if (trace_enabled) eval_trace(op->s);
            EVAL_CHECK(for_start(env, op->s, &f, &yes));
            EVAL_CHECK(act_for_enter(a, pc, yes, f.limit, f.step, NULL));
            if (!yes) {
                if (op->target < 0) return ERR_FOR_WITHOUT_NEXT;
                *ppc = op->target;
                return ERR_NONE;
            }
            *ppc = pc + 1;
            return ERR_NONE;
        }
        case OP_NEXT: {
            int k = a->nfors - 1;
            if (!a->c->loose) {
                for_slot_t *f = a->fors ? &a->fors[a->c->ops[op->slot].slot] : NULL;
                EVAL_CHECK(f && f->s ? for_next(env, op->s, f, &yes) : for_next_unset(env, op, &yes));
                *ppc = yes ? op->slot + 1 : pc + 1;
                return ERR_NONE;
            }
            if (!op->invert)
                while (k >= 0 && a->fors[k].s != op->s &&
                       strcmp(a->fors[k].s->for_stmt.var_name,
                              op->s->for_stmt.var_name) != 0)
                    k--;
            if (k < 0) {
                EVAL_CHECK(for_next_unset(env, op, &yes));
                *ppc = yes ? op->slot + 1 : pc + 1;
                return ERR_NONE;
            }
            a->nfors = k + 1;
            err = for_next(env, a->fors[k].s, &a->fors[k], &yes);
            if (err != ERR_NONE) {
                /* the loop is over (RESUME NEXT goes past its NEXT): its
                 * frame must not be found by a later NEXT of the name */
                a->nfors = k;
                return err;
            }
            if (yes) {
                *ppc = a->fors[k].body_pc;
            } else {
                a->nfors = k;
                *ppc = pc + 1;
            }
            return ERR_NONE;
        }
        case OP_EXITFOR:
            /* (loose) its own loop's frame, if that is the one on top (a FOR
             * that failed has none, and an enclosing loop's stays) */
            if (a->nfors > 0 && a->fors[a->nfors - 1].s == a->c->ops[op->slot].s)
                a->nfors--;
            *ppc = op->target;
            return ERR_NONE;
        case OP_SELECT:
            EVAL_CHECK(select_match(env, op->s, &yes));
            *ppc = op->targets[yes];
            return ERR_NONE;
        default:
            cur_basic_line = op->basic_line;
            err = eval_stmt(env, op->s);
            if (string_oom) { string_oom = 0; if (err == ERR_NONE) err = ERR_OUT_OF_MEMORY; }
            if (err == ERR_NONE) *ppc = pc + 1;
            return err;
    }
}

error_t act_step(act_t *a, int *ppc) {
    return act_step_in(a, ppc, 0);      /* (a compiled program has looked for traps) */
}

static __attribute__((noinline)) error_t gosub_first(int return_pc) {
    error_t err = gosub_push(return_pc);
    if (err != ERR_NONE) on_error_label_idx = -1;   /* (QBasic traps no GOSUB that is out of stack) */
    return err;
}

error_t act_gosub(act_t *a, int return_pc) {
    (void)a;
    if (gosub_top == gosub_room) return gosub_first(return_pc);
    gosub_stack[gosub_top++] = return_pc;
    return ERR_NONE;
}

/* The handler, for an error in a procedure: the main program's code
 * from the handler's label, run here -- the procedure's activation still
 * under it -- until a RESUME (*how: 0 the statement again, 1 NEXT, 2 a
 * label), as QuickBASIC does it: RESUME and RESUME NEXT return into the
 * procedure.  Whatever else stops it (END, an error in the handler) is
 * returned. */
static error_t run_handler(int *how) {
    act_t *m = main_act;
    int pc = on_error_label_idx;
    error_t result = ERR_NONE;
    while (pc < m->c->nops) {
        error_t err = act_step_in(m, &pc, 1);
        if (err == ERR_NONE) continue;
        if (err == ERR_RESUME_WITHOUT_ERROR && on_error_active) {
            on_error_active = 0;
            on_error_err_code = 0;      /* (ERR is 0 after a RESUME, QBasic) */
            *how = resume_is_next;
            return ERR_NONE;
        }
        if (!act_transfer(m, err, &pc, &result)) return result;
    }
    return ERR_EXIT;                    /* (off the end of the program: it ends) */
}

/* A trap's handler: the main program's code from its label, run here, the
 * procedure going (if any) still under it, its array names the main
 * program's, until the RETURN of this GOSUB.  RETURN label goes on from the
 * label with the trap released, and never comes back: QBasic abandons what
 * was going.  Whatever else stops it is returned. */
static error_t run_event(int trap, int target) {
    act_t *m = main_act;
    int pc = target, base = m->gosub_base, released = 0;
    code_t *code = cur_code;
    error_t result = ERR_NONE;
    if ((result = array_scope_push(0, NULL, NULL)) != ERR_NONE) return result;
    cur_code = m->c;
    m->gosub_base = gosub_top;
    for (;;) {
        error_t err;
        if (pc >= m->c->nops) { result = ERR_EXIT; break; }
        err = act_step_in(m, &pc, 1);
        if (err == ERR_NONE) continue;
        if (err == ERR_RETURN && gosub_top <= m->gosub_base) {
            if (!return_label[0]) break;
            pc = find_label(return_label);
            return_label[0] = '\0';
            if (pc < 0) { result = ERR_UNDEFINED_LABEL; break; }
            if (!released) eval_event_done(trap);
            released = 1;
            continue;
        }
        if (!act_transfer(m, err, &pc, &result)) break;
    }
    m->gosub_base = base;
    cur_code = code;
    array_scope_pop();
    if (!released) eval_event_done(trap);
    return result;
}

static error_t event_poll(void) {
    int target, trap;
    if (!main_act) return ERR_NONE;
    if (on_error_active) { eval_event_look(); return ERR_NONE; }
    trap = eval_event_next(&target);
    return trap < 0 ? ERR_NONE : run_event(trap, target);
}

error_t act_event_poll(void) { return event_poll(); }

/* where RESUME NEXT goes from an error in op pc: the next statement.  The
 * jump of IF c THEN 100 is the IF's own, and is passed over; SELECT CASE's
 * is select_next's. */
static int resume_next_of(const code_t *c, int pc) {
    const op_t *op = &c->ops[pc];
    if (op->kind == OP_JFALSE && op->s && op->s->type == STMT_IF && op->s->if_stmt.then_line) return pc + 2;
    if (op->kind == OP_SELECT) {
        int n = 0;
        for (const case_clause_t *cl = op->s->select_stmt.clauses; cl; cl = cl->next) n++;
        return op->targets[select_next < 0 ? n : select_next];
    }
    return pc + 1;
}

static int transfer(act_t *a, error_t err, int *ppc, error_t *result) {
    int pc = *ppc;
    op_t *op = &a->c->ops[pc];
    if (err == ERR_GOTO) {
        *ppc = goto_target;
        return 1;
    }
    if (err == ERR_GOSUB) {
        if ((*result = gosub_push(pc + 1)) != ERR_NONE) return 0;
        *ppc = goto_target;
        return 1;
    }
    if (err == ERR_RETURN) {
        if (gosub_top <= a->gosub_base) {
            err = ERR_RETURN_WITHOUT_GOSUB;     /* (an error like any other: trapped, QBasic) */
        } else {
            gosub_top--;
            if (return_label[0]) {
                /* RETURN label -- to the label instead of the caller */
                int idx = find_label(return_label);
                return_label[0] = '\0';
                if (idx < 0) { *result = ERR_UNDEFINED_LABEL; return 0; }
                *ppc = idx;
            } else {
                *ppc = gosub_stack[gosub_top];
            }
            return 1;
        }
    }
    /* (out of stack in a procedure: QBasic does not trap it -- the
     * handler would need the stack -- and stops) */
    if (!a->is_main && err == ERR_STACK_OVERFLOW) on_error_label_idx = -1;
    /* an error in a procedure, a handler set: the handler runs now */
    if (!a->is_main && main_act && on_error_label_idx >= 0 && !on_error_active &&
        (err == ERR_ON_ERROR_GOTO || is_trappable_error(err))) {
        int how = 0;
        int next = resume_next_of(a->c, pc);
        error_t r;
        if (err != ERR_ON_ERROR_GOTO) {
            on_error_err_code = error_qb_code(err);
            on_error_err_line = op->basic_line;
        }
        on_error_active = 1;
        r = run_handler(&how);
        if (r != ERR_NONE) { *result = r; return 0; }
        if (how == 2) { *result = ERR_RESUME_LABEL; return 0; }   /* (out to the main program) */
        *ppc = how ? next : pc;
        return 1;
    }
    if (err == ERR_RESUME_LABEL && a->is_main) {    /* RESUME label, from a procedure */
        int idx = find_label(resume_label);
        if (idx < 0) { *result = ERR_UNDEFINED_LABEL; return 0; }
        *ppc = idx;
        return 1;
    }
    if (!a->is_main || err == ERR_EXIT) {
        *result = err;
        return 0;
    }

    /* RESUME / RESUME NEXT / RESUME label (from error handler) */
    if (err == ERR_RESUME_WITHOUT_ERROR && on_error_active) {
        on_error_active = 0;
        on_error_err_code = 0;          /* (ERR is 0 after a RESUME, QBasic) */
        if (resume_is_next == 1)
            *ppc = on_error_resume_next_pc;
        else if (resume_is_next == 2) {
            int idx = find_label(resume_label);
            if (idx < 0) { *result = ERR_UNDEFINED_LABEL; return 0; }
            *ppc = idx;
        } else
            *ppc = on_error_resume_pc;
        return 1;
    }

    /* ON ERROR GOTO triggered by ERROR n statement */
    if (err == ERR_ON_ERROR_GOTO && on_error_label_idx >= 0 &&
        !on_error_active) {
        on_error_active = 1;
        on_error_resume_pc = pc;
        on_error_resume_next_pc = resume_next_of(a->c, pc);
        *ppc = on_error_label_idx;
        return 1;
    }

    /* Error trapping: if ON ERROR GOTO is active and this is a
       trappable error, jump to the handler */
    if (on_error_label_idx >= 0 && !on_error_active &&
        is_trappable_error(err)) {
        on_error_err_code = error_qb_code(err);
        on_error_err_line = op->basic_line;
        on_error_active = 1;
        on_error_resume_pc = pc;
        on_error_resume_next_pc = resume_next_of(a->c, pc);
        *ppc = on_error_label_idx;
        return 1;
    }

    *result = err;
    return 0;
}

int act_transfer(act_t *a, error_t err, int *ppc, error_t *result) {
    int line = a->c->ops[*ppc].line, go = transfer(a, err, ppc, result);
    if (go) error_at = 0;               /* (trapped, if it was one) */
    else if (!error_at && error_is_real(*result)) error_at = line;
    return go;
}

/* Run a unit's code: each op by act_step, the transfers of control --
 * GOTO, GOSUB, RETURN, ON ... GOTO/GOSUB -- and errors by act_transfer.
 * Only the main program traps errors (ON ERROR's handler is there); an
 * error in a procedure comes out of its CALL, and RESUME returns to
 * that.  A compiled program (s32-sbc) calls the same two for what it
 * does not do itself. */
static int run_start;           /* the op RUN line starts the next run at */

static error_t run_code(env_t *env, code_t *c, int is_main) {
    act_t a;
    error_t result = act_begin(&a, env, c, is_main);
    int pc = is_main ? run_start : 0;
    if (is_main) run_start = 0;
    if (result != ERR_NONE) return result;
    while (pc < c->nops) {
        error_t err = act_step_in(&a, &pc, 1);
        if (err != ERR_NONE && !act_transfer(&a, err, &pc, &result))
            break;
    }
    act_end(&a);
    return result;
}

error_t eval_program(env_t *env, stmt_t *program) {
    return eval_program_with(env, program, NULL);
}

/* --- CHAIN ------------------------------------------------------------
 * As QBasic has it (probed): the other program replaces this one, the
 * default extension .BAS, a file that is not there File not found and this
 * program going on.  Open files, memory, the screen and RND's sequence stay;
 * everything else goes but what COMMON passes on, by position: names may
 * differ, the types may not (Type mismatch), either list may be the longer.
 * A record's type is its size alone: its bytes go over, whatever the fields.
 * A named block, COMMON /name/, is for programs linked together: not passed.
 * An array goes with its bounds; a DIM of constant bounds of it in the next
 * program is only a declaration if it was made so here too. */
/* RUN, alone or with a file or a line, is a restart too (probed): the screen
 * and memory stay; files close; the variables, DEF SEG, WIDTH, traps and
 * RND's sequence start again, and COMMON passes nothing. */
typedef struct { int is_array, present; val_type_t type; int fixlen; value_t v; sb_array_t a; } carried_t;
static carried_t *carried;
static int ncarried, capcarried;
enum { START_FRESH, START_RUN, START_CHAIN };
static int restart_kind;
static char chain_path[300];
stmt_t *(*eval_chain_parser)(const char *path);

const char *eval_chain_path(void) { return chain_path; }

static int file_there(const char *p) {
    FILE *f = fopen(p, "rb");
    if (!f) return 0;
    fclose(f);
    return 1;
}

error_t eval_chain_check(const value_t *file) {
    size_t n;
    char *path, *last;
    int found = 0;
    if (file->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    n = (size_t)file->sval->len;
    if (n == 0 || n > sizeof chain_path - 5) return ERR_FILE_NOT_FOUND;
    path = fileio_path(file->sval->data, (int)n);
    if (!path) return ERR_OUT_OF_MEMORY;
    /* as it is written, its extension in either case; then DOS's names,
     * any case: the file's lower, or all of the path */
    for (int how = 0; how < 4 && !found; how++) {
        strcpy(chain_path, path);
        last = strrchr(chain_path, '/');
        last = last ? last + 1 : chain_path;
        if (!strchr(last, '.')) strcat(last, how == 1 ? ".bas" : ".BAS");
        if (how >= 2)
            for (char *c = how == 2 ? last : chain_path; *c; c++) if (*c >= 'A' && *c <= 'Z') *c = (char)(*c + 32);
        found = file_there(chain_path);
    }
    free(path);
    ncarried = 0;
    return found ? ERR_NONE : ERR_FILE_NOT_FOUND;
}

static carried_t *carry_slot(void) {
    if (ncarried == capcarried) {
        capcarried = capcarried ? capcarried * 2 : 16;
        carried = realloc(carried, (size_t)capcarried * sizeof *carried);
    }
    memset(&carried[ncarried], 0, sizeof carried[0]);
    return &carried[ncarried++];
}

void eval_carry_value(const value_t *v, int fixlen) {
    carried_t *c = carry_slot();
    c->fixlen = fixlen;
    c->type = v->type;
    c->present = 1;
    c->v = val_copy(v);
}

void eval_carry_array(const char *name, val_type_t type) {
    carried_t *c = carry_slot();
    c->is_array = 1;
    c->type = type;
    c->present = array_steal(name, &c->a);
    if (c->present) c->type = c->a.elem_type;
}

/* the COMMONs of this program at its top, in the text's order, carried */
static void carry_take(env_t *env, stmt_t *program) {
    for (stmt_t *s = program; s; s = s->next) {
        if (s->type != STMT_COMMON || s->common.named) continue;
        for (int i = 0; i < s->common.n; i++) {
            const char *name = s->common.names[i];
            if (s->common.is_array[i])
                eval_carry_array(name, VAL_SINGLE);
            else {
                value_t *v = env_get(env, name);
                if (v) eval_carry_value(v, env_fixlen(env, name));
            }
        }
    }
}

static int record_size(const value_t *v) { return pc_field_at(v->rval, v->rval->nfields); }

/* a carried record's bytes into the record at to, as long (a TYPE's size
 * is what QBasic compares) */
static error_t carry_record(value_t *to, value_t *from) {
    if (to->type != VAL_RECORD || record_size(to) != record_size(from)) return ERR_TYPE_MISMATCH;
    return eval_record_lset(to->rval, from->rval);
}

/* the array c the next program's name(): of the type its COMMON or DIM
 * gives it, its records made this program's TYPE */
static error_t carry_array(const char *name, const common_as_t *as, carried_t *c) {
    sb_array_t *here = array_find(name);
    val_type_t t = here ? here->elem_type : as->type >= 0 ? (val_type_t)as->type : resolve_var_type(name);
    int fixlen = here ? here->fixlen : as->fixlen, ti = -1;
    if (t != c->a.elem_type || fixlen != c->a.fixlen) return ERR_TYPE_MISMATCH;
    if (t == VAL_RECORD) {
        if (here) ti = here->total ? here->data[0].rval->type_idx : -1;
        else ti = find_type_def(as->rec);
        if (ti < 0) return ERR_UNDEFINED_TYPE;
    }
    if (here && !c->a.fixed) return ERR_DUPLICATE_DIM;
    if (ti >= 0) {
        for (int i = 0; i < c->a.total; i++) {
            value_t v;
            error_t err;
            v.type = VAL_RECORD;
            v.rval = eval_record_make(type_defs[ti].shape);
            err = STRING_CHECK();
            if (err == ERR_NONE) err = carry_record(&v, &c->a.data[i]);
            if (err != ERR_NONE) { val_clear(&v); return err; }
            val_clear(&c->a.data[i]);
            c->a.data[i] = v;
        }
    }
    return array_give(name, &c->a);
}

/* and the next program's COMMONs given them, before it runs */
static error_t carry_give(env_t *env, stmt_t *program) {
    int k = 0;
    error_t err = ERR_NONE;
    for (stmt_t *s = program; s && err == ERR_NONE; s = s->next) {
        if (s->type != STMT_COMMON || s->common.named) continue;
        for (int i = 0; i < s->common.n && k < ncarried && err == ERR_NONE; i++, k++) {
            carried_t *c = &carried[k];
            const char *name = s->common.names[i];
            if (c->is_array != s->common.is_array[i]) { err = ERR_TYPE_MISMATCH; break; }
            if (c->is_array) {
                if (c->present) err = carry_array(name, &s->common.as[i], c);
            } else {
                value_t *v = env_get(env, name);
                if (!v) { err = ERR_OUT_OF_MEMORY; break; }
                if (v->type != c->type || env_fixlen(env, name) != c->fixlen) { err = ERR_TYPE_MISMATCH; break; }
                if (v->type == VAL_RECORD) { err = carry_record(v, &c->v); continue; }
                val_clear(v);
                *v = c->v;
                c->present = 0;
            }
        }
    }
    for (int i = 0; i < ncarried; i++) {
        carried_t *c = &carried[i];
        if (c->is_array && c->a.data) {
            for (int j = 0; j < c->a.total; j++) val_clear(&c->a.data[j]);
            free(c->a.data);
        } else if (!c->is_array && c->present) val_clear(&c->v);
    }
    ncarried = 0;
    return err;
}

void eval_restart_run(void) { restart_kind = START_RUN; }

/* (compiled code's RUN file$: as CHAIN's, nothing carried and the files shut) */
void eval_chain_run_file(void) {
    chain_is_run = 1;
    fileio_close_all();
}

/* compiled code's CHAIN, its COMMONs carried: the next program, in this
 * interpreter it carries inside, and it never comes back */
error_t eval_chain_run(void) {
    stmt_t *next = eval_chain_parser ? eval_chain_parser(chain_path) : NULL;
    env_t *env = env_create(NULL);
    error_t err;
    if (!next) return ERR_EXIT;
    restart_kind = chain_is_run ? START_RUN : START_CHAIN;
    chain_is_run = 0;
    err = eval_program_with(env, next, NULL);
    stmt_free(next);
    return err;
}

/* A program's state as it starts: the interpreter's, and compiled
 * code's (s32-bc's runtime calls it) */
void eval_reset(void) {
    char base;
    stack_base = &base;
    error_at = 0;
    string_reserve();
    option_base = 0;
    if (restart_kind != START_CHAIN) {
        builtin_rnd_reset();
        music_reset();
    }
    array_clear_all();
    data_pool_clear();
    if (restart_kind != START_CHAIN) fileio_close_all();
    if (restart_kind == START_RUN) {
        extern int console_width;
        pc_def_seg_home();
        console_width = 80;
        lprint_width = 80;
        view_top = 1;                   /* (VIEW PRINT's rows; the cursor stays where it is) */
        view_bottom = scr_rows - 1;
        scr_region(0);
    }
    if (restart_kind == START_FRESH) sb_term_init();
    deftype_init();
    type_defs_clear();
    if (restart_kind == START_FRESH) {
        print_col = 0;
        print_row = 1;
        scr_rows = 25;                  /* (the text screen: 25 rows, 1 to 24 scroll) */
        view_top = 1;
        view_bottom = 24;
        scr_clear_rows(1, SCR_ROWS);
        pc_reset();
    }
    eval_event_reset();
    on_error_label_idx = -1;
    on_error_active = 0;
    on_error_err_code = 0;
    on_error_err_line = 0;
    resume_is_next = 0;
    resume_label[0] = '\0';
    return_label[0] = '\0';
    trace_enabled = 0;
}

error_t eval_program_with(env_t *env, stmt_t *program, main_fn_t main_fn) {
    int i;
    char base;
    stmt_t *owned = NULL;               /* (a chained program's: the first is the caller's) */
    stack_base = &base;
    if (!program) return ERR_NONE;
again:                                  /* (RUN: all of it again, the variables cleared) */

    /* Initialize program state */
    program_global_env = env;
    eval_reset();

    error_t result = ERR_NONE;

    /* First pass: collect labels, proc definitions, and DATA values */
    proc_hash_clear();
    label_count = 0;

    ndim_shared = 0;
    result = scan_stmt_list(program);
    deftype_init();             /* (the scan's DEFtypes were for its static DIMs: the run makes its own) */
    if (result != ERR_NONE)
        goto cleanup;
    result = declare_vars(env, program, 0);
    if (result == ERR_NONE && restart_kind == START_CHAIN) result = carry_give(env, program);
    restart_kind = START_FRESH;
    if (result != ERR_NONE) goto cleanup;

    main_code = lower_stmts(program, &result);
    if (main_code) {
        gosub_top = 0;
        if (run_label[0]) {             /* (RUN line) */
            run_start = code_find_label(main_code, run_label);
            run_label[0] = '\0';
            if (run_start < 0) { result = ERR_UNDEFINED_LABEL; run_start = 0; goto cleanup; }
        }
        result = main_fn ? main_fn(env, main_code) : run_code(env, main_code, 1);
        if (result == ERR_EXIT) result = ERR_NONE;
    }

cleanup:
    /* Clean up */
    if (result == ERR_CHAIN && !chain_is_run) carry_take(env, program); /* (arrays taken before they are cleared) */
    else fileio_close_all();
    data_pool_clear();
    array_clear_all();
    code_free(main_code);
    main_code = NULL;
    for (i = 0; i < proc_count; i++) {
        code_free(PROC(i)->code);
        PROC(i)->code = NULL;
        free(PROC(i)->shared_names);
        free(PROC(i)->static_names);
        PROC(i)->shared_names = PROC(i)->static_names = NULL;
        PROC(i)->prepared = 0;
        if (PROC(i)->static_env) {
            env_destroy(PROC(i)->static_env);
            PROC(i)->static_env = NULL;
        }
    }
    if (result == ERR_RUN) {
        env_clear(env);
        restart_kind = START_RUN;
        if (run_label[0]) main_fn = NULL;       /* (from a line: compiled C starts only at its top) */
        goto again;
    }
    if (result == ERR_CHAIN) {
        stmt_t *next = eval_chain_parser ? eval_chain_parser(chain_path) : NULL;
        env_clear(env);
        if (owned) stmt_free(program);
        program = owned = next;
        main_fn = NULL;                 /* (compiled code's was the first program's) */
        if (next) {
            restart_kind = chain_is_run ? START_RUN : START_CHAIN;
            chain_is_run = 0;
            goto again;
        }
        result = ERR_NONE;              /* (its error said) */
    }
    if (owned) stmt_free(owned);
    sb_term_shutdown();
    return result;
}

error_t eval_unary(unaryop_t op, value_t *operand, value_t *out) {
    return eval_unary_in(op, operand, out);
}

error_t eval_binary(binop_t op, value_t *left, value_t *right, value_t *out) {
    return eval_binary_in(op, left, right, out);
}

error_t eval_compare(cmpop_t op, value_t *left, value_t *right, value_t *out) {
    return eval_compare_in(op, left, right, out);
}
