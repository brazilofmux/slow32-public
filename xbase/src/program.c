#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdarg.h>
#include "program.h"
#include "gc.h"
#include "command.h"
#include "func.h"
#include "util.h"
#include "codepage.h"
#include "lex.h"
#include "area.h"
#include "set.h"
#include "ast.h"
#include "screen.h"
#include "report.h"
#include <ctype.h>
#include <strings.h>

static int quit_asked;   /* a program said QUIT */


static int prog_srcline(const program_t *prog, int pc);

static prog_state_t state;

/* SET PROCEDURE TO file — resident procedure library */
static program_t *procedure_file;

/* ---- Error state ---- */
static struct {
    int code;               /* last error number (0 = none) */
    char message[256];      /* last error message text */
    int lineno;             /* line where error occurred (1-based, 0=interactive) */
    char program[64];       /* program filename, ""=interactive */
    char on_error_proc[64]; /* ON ERROR handler procedure name, ""=none */
    char on_error_cmd[256]; /* ...or the command ON ERROR runs (on_error_proc "\1") */
    int in_handler;         /* 1 = currently inside error handler */
    int block_ran;          /* the handler ran at the point of failure: not again at statement level */
    int retry;              /* set by RETRY command inside handler */
    int ignored;            /* Ignore was answered (cond_failed) */
} error_state;

/* Clipper's error system: the block ERRORBLOCK() posted, and the value a
 * BREAK carries to RECOVER USING -- the error's object when the error
 * itself reaches the RECOVER */
static value_t error_block;    /* VAL_NIL: none posted */
static value_t break_value;
static int break_pending;      /* a BREAK is on its way to RECOVER */
static int cancel_pending;     /* Cancel, answered to an error: every level of
                                * the program stops at its next statement, and
                                * the program is cancelled when they have */

value_t prog_get_errorblock(void) {
    return error_block;
}

/* The default handler is posted (prog_post_default_errorblock) */
static int error_block_default;

void prog_set_errorblock(const value_t *block) {
    error_block = block && block->type == VAL_BLOCK ? *block : val_nil();
    error_block_default = 0;
}

void prog_post_default_errorblock(const value_t *block) {
    prog_set_errorblock(block);
    error_block_default = error_block.type == VAL_BLOCK;
}

/* The failing operation's operands, name and subcode, for the next error
 * object (prog_error_args) */
#define ERR_MAX_ARGS 8
static struct {
    int n;
    value_t a[ERR_MAX_ARGS];
    char op[32];
    int sub;
    char msg[128];      /* the error they belong to */
} err_args;

/* The C-level function an error is raised in (prog_error_cfunc): pending,
 * then the object it went to */
static struct { char name[32], msg[128]; } cfunc_pending;
static struct { const object_t *obj; char name[32]; } cfunc_made;

void prog_error_cfunc(const char *name, const char *msg) {
    str_copy(cfunc_pending.name, name ? name : "", sizeof(cfunc_pending.name));
    str_copy(cfunc_pending.msg, msg ? msg : "", sizeof(cfunc_pending.msg));
}

const char *prog_error_cfunc_of(const object_t *o) {
    return o && o == cfunc_made.obj && cfunc_made.name[0] ? cfunc_made.name : NULL;
}

void prog_error_args(const value_t *a, int n, const char *operation, int subcode, const char *msg) {
    int i;
    if (n > ERR_MAX_ARGS) n = ERR_MAX_ARGS;
    err_args.n = a ? n : 0;
    for (i = 0; i < err_args.n; i++) err_args.a[i] = a[i];
    str_copy(err_args.op, operation ? operation : "", sizeof(err_args.op));
    err_args.sub = subcode;
    str_copy(err_args.msg, msg ? msg : "", sizeof(err_args.msg));
}

void prog_set_break_value(const value_t *v) {
    break_value = v ? *v : val_nil();
    break_pending = 1;
}

value_t prog_break_value(void) {
    return break_value;
}

void prog_break_landed(void) {
    break_pending = 0;
    error_state.in_handler = 0;
}

/* The Error class as the guide lists it: args, canDefault, canRetry,
 * canSubstitute, cargo, description, filename, genCode, operation,
 * osCode, severity, subCode, subSystem, tries */
/* Clipper's view of one of our errors: the generic code (error.ch's EG_*)
 * and description, the operation the message names, and the BASE
 * subcode where it is known; a message this does not know keeps its own
 * text as the description */
static void clipper_error_class(int code, const char *msg, int *gen, const char **desc,
                                char *op, int opsz, int *sub) {
    static const struct { const char *op; int sub; } arith[] = {
        { "+", 1081 }, { "-", 1082 }, { "*", 1083 }, { "/", 1084 }, { "%", 1085 }, { "**", 1088 },
        { "^", 1088 }, { "==", 1070 }, { "=", 1071 }, { "<>", 1072 }, { "<", 1073 }, { "<=", 1074 },
        { ">", 1075 }, { ">=", 1076 }, { "$", 1109 }, { ".NOT.", 1077 }, { ".AND.", 1078 }, { ".OR.", 1079 },
        { NULL, 0 } };
    int i;
    *gen = 0;
    *desc = msg;
    op[0] = '\0';
    *sub = 0;
    if (strncmp(msg, "Type mismatch in ", 17) == 0) {
        const char *what = msg + 17;
        *gen = 1;
        *desc = "Argument error";
        if (strcmp(what, "comparison") == 0) what = "=";
        else if (strcmp(what, "* or /") == 0) what = "*";
        str_copy(op, what, opsz);
        for (i = 0; arith[i].op; i++) if (strcmp(arith[i].op, what) == 0) *sub = arith[i].sub;
        return;
    }
    if (strstr(msg, "ivision by zero")) { *gen = 5; *desc = "Zero divisor"; str_copy(op, "/", opsz); *sub = 1340; return; }
    if (code == ERR_NOT_LOGICAL) { *gen = 1; *desc = "Argument error"; str_copy(op, "conditional", opsz); *sub = 1066; return; }
    {   /* "UPPER requires (string)": a function's argument complaint is
         * Clipper's argument error, the function its operation */
        const char *r = strstr(msg, " requires ");
        if (r && r > msg && r - msg < opsz - 1) {
            const char *w;
            for (w = msg; w < r; w++) if (!isalnum((unsigned char)*w) && *w != '_') break;
            if (w == r) {
                memcpy(op, msg, (size_t)(r - msg));
                op[r - msg] = '\0';
                str_upper(op);
                *gen = 1;
                *desc = "Argument error";
                *sub = 1074;
                return;
            }
        }
    }
    if (strncmp(msg, "Variable not found: ", 20) == 0 || strncmp(msg, "Field not found: ", 17) == 0) {
        *gen = 14;
        *desc = "Variable does not exist";
        str_copy(op, msg[0] == 'V' ? msg + 20 : msg + 17, opsz);
        str_upper(op);   /* the symbol, as Clipper names it */
        *sub = 1003;
        return;
    }
    if (strncmp(msg, "Unknown function: ", 18) == 0) {
        *gen = 12;
        *desc = "Undefined function";
        str_copy(op, msg + 18, opsz);
        str_upper(op);
        *sub = 1001;
        return;
    }
    if (strncmp(msg, "No exported method: ", 20) == 0) { *gen = 13; *desc = "No exported method"; str_copy(op, msg + 20, opsz); *sub = 1004; return; }
    if (strncmp(msg, "No exported variable: ", 22) == 0) { *gen = 16; *desc = "No exported variable"; str_copy(op, msg + 22, opsz); *sub = 1005; return; }
    if (strcmp(msg, "Bound error: array dimension") == 0) { *gen = 2; *desc = "Bound error"; str_copy(op, "array dimension", opsz); *sub = 1131; return; }
    if (strstr(msg, "out of bounds") || strstr(msg, "out of range")) { *gen = 2; *desc = "Bound error"; str_copy(op, "array access", opsz); *sub = 1132; return; }
    switch (code) {
    case ERR_FILE_NOT_FOUND: case ERR_CANNOT_OPEN: *gen = 21; *desc = "Open error"; *sub = 1001; break;
    case ERR_CANNOT_CREATE: *gen = 20; *desc = "Create error"; *sub = 1004; break;
    case ERR_FILE_IO: *gen = 23; *desc = "Read error"; break;
    case ERR_OUT_OF_MEMORY: case ERR_TOO_MANY_VARS: case ERR_INSUFFICIENT_MEMORY: *gen = 11; *desc = "Memory low"; break;
    case ERR_NO_DATABASE: *gen = 35; *desc = "Work area not in use"; *sub = 2001; break;   /* DBCMD's */
    case ERR_ALIAS_NOT_FOUND: *gen = 15; *desc = "Alias does not exist"; *sub = 1002; break;
    case ERR_STACK_OVERFLOW: *gen = 8; *desc = "Complexity error"; break;
    case ERR_INDEX_TOO_BIG: *gen = 31; *desc = "Limit exceeded"; break;
    case ERR_SYNTAX: case ERR_UNRECOGNIZED: *gen = 7; break;   /* our text says which */
    default: break;
    }
}

/* TYPE()'s evaluation: an error there is its answer, not the handler's */
static int error_hushed;

void prog_error_hush(int on) {
    error_hushed += on ? 1 : -1;
}

/* ERRORBLOCK()'s handler run at the point of failure, the error object's
 * `can` (canSubstitute, canRetry) set: 1 and *r its answer when it ran
 * and did not BREAK; 0 when there is no handler to run */
static int handler_at_failure(expr_ctx_t *ctx, int code, const char *description,
                              const char *can, value_t *r) {
    object_t *o;
    value_t arg;
    if (error_block.type != VAL_BLOCK || error_state.in_handler || error_hushed) return 0;
    /* a program's own ON ERROR is its handler, as a block it posted
     * would be: the default one does not answer over it */
    if (error_block_default && error_state.on_error_proc[0]) return 0;
    o = prog_new_error_object(code, description);
    if (!o) return 0;
    *object_ivar(o, can, 1) = val_logic(1);
    arg = val_object(o);
    error_state.in_handler = 1;
    *r = val_nil();
    memvar_reserve_open++;   /* its parameter has a slot when the program has filled the rest */
    (void)ast_eval_block(ctx, &error_block, &arg, 1, r);
    memvar_reserve_open--;
    error_state.in_handler = 0;
    return !break_pending;
}

/* An error the operation can take a substitute for (a zero divisor:
 * Clipper's DefError answers 0 and the division is 0).  1 and *out
 * when the handler returned a value, which the operation uses; 0 when it
 * returned a logical or there is no handler, and the error goes on as
 * before (the handler not run a second time). */
int prog_error_substitute(expr_ctx_t *ctx, int code, const char *description, value_t *out) {
    value_t r;
    if (!handler_at_failure(ctx, code, description, "canSubstitute", &r)) return 0;
    if (r.type != VAL_NIL && r.type != VAL_LOGIC) { *out = r; return 1; }
    error_state.block_ran = 1;
    return 0;
}

/* An error the operation can try again (a variable that does not exist:
 * the handler may make it): 1 when the handler returned .T., and the
 * operation is tried again; else 0, as for a substitute */
int prog_error_retry_here(expr_ctx_t *ctx, int code, const char *description) {
    value_t r;
    if (!handler_at_failure(ctx, code, description, "canRetry", &r)) return 0;
    if (r.type == VAL_LOGIC && r.logic) return 1;
    error_state.block_ran = 1;
    return 0;
}

/* A command's own account of the error it is about to raise (USE's open
 * error: DBFNTX/1001 on the file, DOS error 2, Retry and Default on
 * offer), taken by the next error object; and the handler's answer */
static struct {
    int set, gen, sub, oscode, can_retry, can_default;
    char subsystem[16], desc[64], filename[260];
} err_detail;
static int err_retry;

void prog_error_detail(const char *subsystem, int gen, int sub, const char *desc,
                       const char *filename, int oscode, int can_retry, int can_default) {
    err_detail.set = 1;
    str_copy(err_detail.subsystem, subsystem, sizeof(err_detail.subsystem));
    err_detail.gen = gen;
    err_detail.sub = sub;
    str_copy(err_detail.desc, desc, sizeof(err_detail.desc));
    str_copy(err_detail.filename, filename ? filename : "", sizeof(err_detail.filename));
    err_detail.oscode = oscode;
    err_detail.can_retry = can_retry;
    err_detail.can_default = can_default;
}

int prog_error_retry(void) {
    int r = err_retry;
    err_retry = 0;
    return r;
}

object_t *prog_new_error_object(int code, const char *description) {
    object_t *o = object_new("ERROR");
    int gen, sub;
    const char *desc;
    char op[128];
    if (!o) return NULL;
    clipper_error_class(code, description, &gen, &desc, op, (int)sizeof(op), &sub);
    *object_ivar(o, "args", 1) = val_nil();
    *object_ivar(o, "canDefault", 1) = val_logic(0);
    *object_ivar(o, "canRetry", 1) = val_logic(0);
    *object_ivar(o, "canSubstitute", 1) = val_logic(0);
    *object_ivar(o, "cargo", 1) = val_nil();
    *object_ivar(o, "description", 1) = val_str(desc);
    *object_ivar(o, "filename", 1) = val_str("");
    *object_ivar(o, "genCode", 1) = val_num_dec((double)gen, 0, 0);
    *object_ivar(o, "operation", 1) = val_str(op);
    *object_ivar(o, "osCode", 1) = val_num_dec(0, 0, 0);
    *object_ivar(o, "severity", 1) = val_num_dec(2, 0, 0);
    *object_ivar(o, "subCode", 1) = val_num_dec((double)sub, 0, 0);
    *object_ivar(o, "subSystem", 1) = val_str(code == ERR_NO_DATABASE ? "DBCMD" : "BASE");
    *object_ivar(o, "tries", 1) = val_num_dec(0, 0, 0);
    if (cfunc_pending.name[0]) {
        if (strcmp(cfunc_pending.msg, description ? description : "") == 0) {
            cfunc_made.obj = o;
            str_copy(cfunc_made.name, cfunc_pending.name, sizeof(cfunc_made.name));
        }
        cfunc_pending.name[0] = '\0';
    }
    if ((err_args.op[0] || err_args.n > 0) && strcmp(err_args.msg, description ? description : "") != 0) {
        err_args.n = 0;         /* another error's: an expression TYPE() tried, say */
        err_args.op[0] = '\0';
        err_args.sub = 0;
    }
    if (err_args.op[0] || err_args.n > 0) {
        /* the operation's own account (ast_eval_binop, func_call): its
         * operands as args, its name, its subcode */
        if (err_args.n > 0) {
            array_t *arr = array_new(err_args.n);
            int i;
            if (arr) {
                for (i = 0; i < err_args.n; i++) arr->el[i] = err_args.a[i];
                *object_ivar(o, "args", 1) = val_array(arr);
            }
        }
        if (err_args.op[0]) *object_ivar(o, "operation", 1) = val_str(err_args.op);
        if (err_args.sub) *object_ivar(o, "subCode", 1) = val_num_dec((double)err_args.sub, 0, 0);
        err_args.n = 0;
        err_args.op[0] = '\0';
        err_args.sub = 0;
    }
    if (err_detail.set) {
        *object_ivar(o, "subSystem", 1) = val_str(err_detail.subsystem);
        *object_ivar(o, "genCode", 1) = val_num_dec((double)err_detail.gen, 0, 0);
        *object_ivar(o, "subCode", 1) = val_num_dec((double)err_detail.sub, 0, 0);
        *object_ivar(o, "description", 1) = val_str(err_detail.desc);
        *object_ivar(o, "filename", 1) = val_str(err_detail.filename);
        *object_ivar(o, "operation", 1) = val_str("");
        *object_ivar(o, "osCode", 1) = val_num_dec((double)err_detail.oscode, 0, 0);
        *object_ivar(o, "canRetry", 1) = val_logic(err_detail.can_retry);
        *object_ivar(o, "canDefault", 1) = val_logic(err_detail.can_default);
        err_detail.set = 0;
    }
    return o;
}

/* User-defined FUNCTION support */
static int udf_active;          /* >0 when executing a UDF call */
static value_t udf_return_val;  /* return value from FUNCTION */
static int udf_failed;          /* its RETURN's expression failed, the error reported */
static int udf_depth;           /* call_depth at UDF entry */
static int builtin_depth;       /* built-ins running (func_call) in this routine */

void prog_builtin_enter(void) { builtin_depth++; }

/* The built-in done: 1 when a BREAK waits on it (prog_error), which its
 * call then fails with */
int prog_builtin_leave(void) {
    builtin_depth--;
    return break_pending;
}
static int prog_udf_call(const char *name, value_t *args, int nargs, value_t *result);

/* Room on the C stack for one more call.  A function, a DO or a code block
 * goes 3 to 14K further down it a level, and a command it runs then may
 * need 64K more (LABEL FORM), so a program that recurses without end stops
 * with an error, as Clipper's does, while that margin is left, not past the
 * stack's end; how deep it gets is the linker's --stack-size.  (A fixed
 * depth stood here: eight functions, which a recursive function passes.) */
#define STACK_MARGIN (160 * 1024)
static int call_refused(void);
int prog_stack_full(void) {
#ifdef __slow32__
    extern char __stack_end[];
    char here;
    /* the error's handler runs in the margin: an ERRORBLOCK() block, the
     * default handler's Alert(), an ON ERROR routine (they were refused,
     * and the error reported without them) */
    size_t margin = error_state.in_handler ? STACK_MARGIN / 4 : STACK_MARGIN;
    if ((uintptr_t)&here - (uintptr_t)__stack_end >= margin) return 0;
    prog_error(ERR_STACK_OVERFLOW, "Call stack overflow");
    return call_refused();
#else
    return 0;
#endif
}

/* A function's call refused, its error reported: the statement stopped
 * (-2), as by an error of its own -- an ERRORBLOCK() that BREAKs has the
 * BREAK on its way, an ON ERROR routine has run, and the statement
 * raising it again (-1) found nothing running, or ran the routine twice;
 * but a BREAK waiting in a built-in (AEVAL()'s block) is the
 * statement's to raise (-1) */
static int call_refused(void) {
    return break_pending && builtin_depth > 0 ? -1 : -2;
}

/* IF/ELSE/ENDIF nesting for skip mode */
static int if_skip;             /* >0 = skipping lines */
static int if_depth;            /* current IF nesting depth */
static int if_done[MAX_IF_DEPTH]; /* branch already taken at this depth */

/* DO CASE state */
static int case_active;         /* inside DO CASE block */
static int case_done;           /* a CASE branch has been taken */
static int case_skip;           /* skipping until matching CASE/OTHERWISE/ENDCASE */
static int case_depth;          /* DO CASEs open, nested */

/* DO CASE's state, at depth d: an inner DO CASE runs only in a branch the
 * outer one took, so when it ends the outer is again active, done (no
 * other CASE of it runs) and not skipping.  (There was one level: the
 * inner ENDCASE closed both, and the outer's next CASE said "CASE without
 * DO CASE." and did not move on, forever.) */
static void case_unwind(int d) {
    case_depth = d;
    case_active = d > 0;
    case_done = d > 0;
    case_skip = 0;
}

static void case_reset(void) {
    case_unwind(0);
}

/* ENDCASE */
static void case_end(void) {
    case_unwind(case_depth > 0 ? case_depth - 1 : 0);
}

static void case_try(const char *cond);
enum { COND_ON, COND_SKIP, COND_MOVED };   /* cond_failed's answers */
static int cond_failed(const value_t *v);

/* ---- Suspended state for SUSPEND/RESUME ---- */
static struct {
    int if_skip, if_depth;
    int if_done[MAX_IF_DEPTH];
    int case_active, case_done, case_skip, case_depth;
    int valid;  /* 1 = suspended state exists */
} suspended;

/* ---- BEGIN SEQUENCE / RECOVER / END SEQUENCE ---- */
typedef struct {
    int pc;
    int call_depth;
    int loop_depth;
    int if_depth, case_depth;   /* IFs and DO CASEs a BREAK leaves */
    program_t *prog;
} sequence_frame_t;

static sequence_frame_t *seq_stack;   /* grows: BEGIN SEQUENCE nests through calls */
static int seq_depth, seq_cap;

/* STACK_ROOM(fn, type, stack): fn(n) makes room for element n (0-based)
 * of stack, an array of pointers to type that grows by doubling.  Each
 * element is its own allocation and stays where it is, and is reused: a
 * pointer to one outlives the growth (SCAN holds its loop entry while FOR
 * runs functions that start loops of their own).  0 when out of memory
 * (told).  The loop stack, the call stack and the per-depth buffers below
 * are such stacks; each was a fixed array (16 loops, 32 calls). */
#define STACK_ROOM(fn, type, stack)                                         \
static int fn##_cap;                                                        \
static int fn(int n) {                                                      \
    int cap = fn##_cap;                                                     \
    if (n < cap) return 1;                                                  \
    {                                                                       \
        int ncap = cap ? cap * 2 : 16, i;                                   \
        type **p;                                                           \
        while (ncap <= n) ncap *= 2;                                        \
        p = realloc(stack, (size_t)ncap * sizeof *p);                       \
        if (!p) {                                                           \
            prog_error(ERR_OUT_OF_MEMORY, "Insufficient memory");           \
            return 0;                                                       \
        }                                                                   \
        stack = p;                                                          \
        for (i = cap; i < ncap; i++) {                                      \
            p[i] = calloc(1, sizeof **p);                                   \
            if (!p[i]) {                                                    \
                fn##_cap = i;                                               \
                prog_error(ERR_OUT_OF_MEMORY, "Insufficient memory");       \
                return n < i;                                               \
            }                                                               \
        }                                                                   \
        fn##_cap = ncap;                                                    \
    }                                                                       \
    return 1;                                                               \
}
STACK_ROOM(loop_room, loop_entry_t, state.loop_stack)
STACK_ROOM(frame_room, call_frame_t, state.call_stack)
static int seq_unwind(void);
static int break_to_caller(void);
static void pop_frame(void);
static void prog_run_end(void);

/* ---- Synchronous procedure call support ---- */
/* When prog_call_sync is active, pop_frame stops execution when
   call_depth returns to the target level. */
static int sync_call_active;
static int sync_call_depth;

typedef struct {
    program_t *saved_prog;
    int saved_pc;
    int saved_call_depth;
    int saved_loop_depth;
    int saved_running;
    int saved_if_skip;
    int saved_if_depth;
    int saved_case_active;
    int saved_case_done;
    int saved_case_skip;
    int saved_case_depth;
    int saved_udf_active;
    int saved_udf_depth;
    value_t saved_udf_return;
} udf_saved_state_t;

/* What a prog_run, and a function call that starts one, keep at a call
 * depth: a function's caller's state, and the lines being run */
typedef struct {
    udf_saved_state_t sv;
    char line[MAX_LINE_LEN], prev[MAX_LINE_LEN], line2[MAX_LINE_LEN];
} depth_slot_t;
static depth_slot_t **depth_slots;
STACK_ROOM(depth_room, depth_slot_t, depth_slots)

static void udf_restore_state(const udf_saved_state_t *sv) {
    state.current_prog = sv->saved_prog;
    state.pc = sv->saved_pc;
    state.call_depth = sv->saved_call_depth;
    state.loop_depth = sv->saved_loop_depth;
    state.running = sv->saved_running;
    if_skip = sv->saved_if_skip;
    if_depth = sv->saved_if_depth;
    case_active = sv->saved_case_active;
    case_done = sv->saved_case_done;
    case_skip = sv->saved_case_skip;
    case_depth = sv->saved_case_depth;
    udf_active = sv->saved_udf_active;
    udf_depth = sv->saved_udf_depth;
    udf_return_val = sv->saved_udf_return;
}

/* ---- The hidden stack (program.h) ---- */
static hidden_var_t *hidden;
static int nhidden, hidden_cap;

int prog_hide(const char *uname) {
    if (nhidden == hidden_cap) {
        int ncap = hidden_cap ? hidden_cap * 2 : 64;
        hidden_var_t *p = realloc(hidden, (size_t)ncap * sizeof *p);
        if (!p) {
            prog_error(ERR_OUT_OF_MEMORY, "Insufficient memory");
            return -1;
        }
        hidden = p;
        hidden_cap = ncap;
    }
    memset(&hidden[nhidden], 0, sizeof hidden[nhidden]);
    str_copy(hidden[nhidden].name, uname, MEMVAR_NAMELEN);
    return nhidden++;
}

hidden_var_t *prog_hidden(int i) { return &hidden[i]; }
int prog_hidden_top(void) { return nhidden; }
void prog_hidden_cut(int base) { if (base >= 0 && base < nhidden) nhidden = base; }

/* The values the stacks above hold -- WITH arguments, what PRIVATEs hide,
 * a function's return value -- for the collector, which sees static memory
 * and the C stack, not these (when they were static arrays, it saw them) */
/* STATIC storage: one per program, line and name, initialized once */
typedef struct {
    program_t *prog;
    int line;
    char name[MEMVAR_NAMELEN];
    int init;
    value_t val;
} static_entry_t;
static static_entry_t *statics;   /* grown as STATICs come; prog_gc_scan sees their values */
static int nstatics, statics_cap;

static void prog_gc_scan(void) {
    int d;
    if (hidden) gc_scan(hidden, (size_t)nhidden * sizeof *hidden);
    if (statics) gc_scan(statics, (size_t)nstatics * sizeof *statics);
    for (d = 0; d < state.call_depth && d < frame_room_cap; d++)
        gc_scan(state.call_stack[d], sizeof **state.call_stack);
    for (d = 0; d <= state.call_depth && d < depth_room_cap; d++)
        gc_scan(depth_slots[d], sizeof **depth_slots);
    for (d = 0; d < state.loop_depth && d < loop_room_cap; d++)
        gc_scan(state.loop_stack[d], sizeof **state.loop_stack);
}

void prog_init(void) {
    loop_entry_t **loops = state.loop_stack;   /* loop_room's, kept */
    call_frame_t **frames = state.call_stack;  /* frame_room's */
    memset(&state, 0, sizeof(state));
    state.loop_stack = loops;
    state.call_stack = frames;
    memset(&error_state, 0, sizeof(error_state));
    memset(&suspended, 0, sizeof(suspended));
    if_skip = 0;
    if_depth = 0;
    case_reset();
    sync_call_active = 0;
    sync_call_depth = 0;
    nhidden = 0;
    gc_add_scanner(prog_gc_scan);
    func_set_udf_callback(prog_udf_call);
}

/* Forward declarations needed by error handling */
static void prog_run(void);
static int scan_sequence_end(program_t *prog, int from, int kind);
static int line_is_kw(const char *line, const char *kw);
static int save_private(call_frame_t *frame, const char *name);
static void restore_privates(call_frame_t *frame);

/* Helper: map expression error string to error code */
int expr_error_code(const char *msg) {
    if (!msg) return ERR_SYNTAX;
    if (strstr(msg, "ivision by zero")) return ERR_DIV_ZERO;
    if (strstr(msg, "ype mismatch")) return ERR_TYPE_MISMATCH;
    if (strcmp(msg, "Not a Logical expression") == 0) return ERR_NOT_LOGICAL;
    if (strncmp(msg, "Index is too big", 16) == 0) return ERR_INDEX_TOO_BIG;
    {   /* dBASE III's own messages for its functions' arguments */
        static const struct { const char *msg; int code; } fn_errors[] = {
            { "CHR() : Out of range.", 57 },
            { "LOG() : Zero or negative.", 58 },
            { "SPACE() : Too large.", 59 },
            { "SPACE() : Negative.", 60 },
            { "SQRT() : Negative.", 61 },
            { "SUBSTR() : Start point out of range.", 62 },
            { "STR() : Out of range.", 63 },
        };
        int i;
        for (i = 0; i < (int)(sizeof fn_errors / sizeof fn_errors[0]); i++)
            if (strcmp(msg, fn_errors[i].msg) == 0) return fn_errors[i].code;
    }
    if (strstr(msg, " requires ")) return ERR_BAD_ARGUMENT;   /* "Invalid function argument." */
    return ERR_SYNTAX;
}

/* ---- Error handling ---- */

/* An error as dBASE III PLUS 1.1 reports it, for the interpreter's
 * dialect: ERROR() is the message's number in DBASE.MSG, MESSAGE() its
 * words, each held to dBASE's own ON ERROR (xbase ISSUES, chapter 15).
 * The error object a handler block is given stays Clipper's.  0 for an
 * error dBASE III has no words for (an array's, say): ours stand, ended
 * by a period as dBASE's are. */
static const struct { int num; const char *text; } dbase_messages[] = {
    { 1, "File does not exist." }, { 3, "File is already open." },
    { 4, "End of file encountered." }, { 5, "Record is out of range." },
    { 7, "File already exists." }, { 8, "Unbalanced parenthesis." },
    { 9, "Data type mismatch." }, { 10, "Syntax error." },
    { 11, "Invalid function argument." }, { 12, "Variable not found." },
    { 13, "ALIAS not found." }, { 15, "Not a dBASE database." },
    { 16, "*** Unrecognized command verb." }, { 17, "Cannot select requested database." },
    { 20, "Record is not in index." }, { 22, "Out of memory variable slots." },
    { 23, "Index is too big (100 char maximum)." }, { 26, "Database is not indexed." },
    { 28, "Too many indices." },
    { 31, "Invalid function name." }, { 35, "Unterminated string." },
    { 36, "Unrecognized phrase/keyword in command." }, { 37, "Not a Logical expression." },
    { 38, "Beginning of file encountered." }, { 39, "Numeric overflow (data was lost)." },
    { 42, "CONTINUE without LOCATE." }, { 43, "Insufficient memory." },
    { 45, "Not a Character expression." }, { 46, "Illegal value." },
    { 52, "No database is in USE." },
    { 57, "CHR() : Out of range." }, { 58, "LOG() : Zero or negative." },
    { 59, "SPACE() : Too large." }, { 60, "SPACE() : Negative." },
    { 61, "SQRT() : Negative." }, { 62, "SUBSTR() : Start point out of range." },
    { 63, "STR() : Out of range." }, { 88, "REPLICATE(): String too large." },
    { 96, "Mismatched DO WHILE and ENDDO." }, { 104, "Unknown function key." },
    { 106, "Invalid index number." },
    { 107, "Invalid operator." },
};

const char *dbase_error_text(int num) {
    int i;
    for (i = 0; i < (int)(sizeof dbase_messages / sizeof dbase_messages[0]); i++)
        if (dbase_messages[i].num == num) return dbase_messages[i].text;
    return NULL;
}

static int starts(const char *s, const char *prefix) { return strncmp(s, prefix, strlen(prefix)) == 0; }

/* dBASE III's types that have each binary operator: + and - numbers,
 * strings and dates; *, /, ^ and ** numbers; the comparisons all but
 * logicals; $ strings; .AND. and .OR. logicals */
static int dbase_left_operand_ok(const char *op, val_type_t t) {
    if (!strcmp(op, "+") || !strcmp(op, "-") || !strcmp(op, "=") || !strcmp(op, "==") ||
        !strcmp(op, "<>") || !strcmp(op, "<") || !strcmp(op, "<=") || !strcmp(op, ">") || !strcmp(op, ">="))
        return t == VAL_NUM || t == VAL_CHAR || t == VAL_DATE;
    if (!strcmp(op, "*") || !strcmp(op, "/") || !strcmp(op, "**") || !strcmp(op, "^") || !strcmp(op, "%"))
        return t == VAL_NUM;
    if (!strcmp(op, "$")) return t == VAL_CHAR;
    if (!strcmp(op, ".AND.") || !strcmp(op, ".OR.")) return t == VAL_LOGIC;
    return 1;
}

static int dbase_error_number(int code, const char *msg) {
    int i;
    for (i = 0; i < (int)(sizeof dbase_messages / sizeof dbase_messages[0]); i++)
        if (strncmp(msg, dbase_messages[i].text, strlen(dbase_messages[i].text) - 1) == 0 &&
            (msg[strlen(dbase_messages[i].text) - 1] == '\0' || msg[strlen(dbase_messages[i].text) - 1] == '.'))
            return dbase_messages[i].num;   /* our words are dBASE's already */
    if ((starts(msg, "Type mismatch in ") || starts(msg, "$ requires")) && err_args.n == 2 && strcmp(err_args.msg, msg) == 0 &&
        !dbase_left_operand_ok(err_args.op, err_args.a[0].type))
        return 107;   /* the left operand's type has no such operator: "Invalid operator." */
    if (starts(msg, "Cannot resolve ")) return 13;   /* x->y, x no alias */
    if (starts(msg, "Expected identifier after &")) return 10;
    if (strstr(msg, "ype mismatch") || starts(msg, "Data type") || starts(msg, "$ requires") ||
        starts(msg, "Unary minus requires") || starts(msg, "FOR requires numeric")) return 9;
    if (starts(msg, "Variable not found: ") || starts(msg, "Field not found: ")) return 12;
    if (starts(msg, "Unknown function: ")) return 31;
    if (starts(msg, "Missing closing parenthesis")) return 8;
    if (starts(msg, "Unterminated string")) return 35;
    if (starts(msg, "Alias not found")) return 13;
    if (starts(msg, "Cannot select requested database") || starts(msg, "No free work area")) return 17;
    if (strstr(msg, " requires ")) return 11;
    if (starts(msg, "Record out of range")) return 5;
    switch (code) {
    case ERR_FILE_NOT_FOUND: return 1;
    case ERR_CANNOT_OPEN: return starts(msg, "Not a structure-extended") ? 0 : 1;
    case ERR_FILE_EXISTS: return 7;
    case ERR_EOF_HIT: return 4;
    case ERR_BOF_HIT: return 38;
    case ERR_NOT_LOGICAL: return 37;
    case ERR_NUM_OVERFLOW: return 39;
    case ERR_MISMATCHED_DO: return 96;
    case ERR_NOT_IN_INDEX: return 20;
    case ERR_INDEX_TOO_BIG: return 23;
    case ERR_NOT_INDEXED: return 26;
    case ERR_BAD_ORDER: return 106;
    case ERR_UNRECOGNIZED: return 16;
    case ERR_TOO_MANY_VARS: return 22;
    case ERR_OUT_OF_MEMORY: return 43;
    case ERR_NO_DATABASE: return starts(msg, "No database") ? 52 : 0;
    case ERR_ALIAS_NOT_FOUND: return 13;
    case ERR_SYNTAX:
        if (starts(msg, "Syntax error") || starts(msg, "Unexpected token") || starts(msg, "Missing ) in") ||
            starts(msg, "Expected expression") || starts(msg, "A name was expected") ||
            starts(msg, "Field name expected") || starts(msg, "Missing TO in FOR") ||
            starts(msg, "Invalid scope") || starts(msg, "SAVE: TO") || starts(msg, "RESTORE: FROM"))
            return 10;
        return 0;
    default: return 0;
    }
}

/* The interpreter's ERROR() and MESSAGE() for an error raised as (code,
 * msg): dBASE III's, or ours with a period */
static void dbase_error_of(int code, const char *msg, int *num, char *text, int size) {
    int n = dbase_error_number(code, msg);
    const char *t = n ? dbase_error_text(n) : NULL;
    if (t) { *num = n; str_copy(text, t, size); return; }
    *num = code;
    str_copy(text, msg, size);
    if (text[0] && text[strlen(text) - 1] != '.' && (int)strlen(text) + 1 < size) strcat(text, ".");
}


static const char *compiled_file;
static int compiled_line;
static prog_do_hook_t do_hook;

void prog_set_do_hook(prog_do_hook_t hook) {
    do_hook = hook;
}

static int (*compiled_recover)(void);
static int (*pcount_hook)(void);
static const char *(*procname_hook)(int level, int *line);
static int find_procedure(program_t *prog, const char *name);

void prog_set_procname_hook(const char *(*hook)(int level, int *line)) {
    procname_hook = hook;
}

/* The name of the procedure holding line (0-based) of prog, upper case */
static const char *proc_at(program_t *prog, int line) {
    static char name[64];
    int i, best = -1;
    const char *b, *dot;
    int n;
    find_procedure(prog, "");   /* builds the table of definitions */
    for (i = 0; prog->procs && i < prog->nprocs; i++)
        if (prog->procs[i].line <= line && (best < 0 || prog->procs[i].line > prog->procs[best].line))
            best = i;
    if (best >= 0) {
        str_copy(name, prog->procs[best].name, sizeof(name));
    } else {
        b = strrchr(prog->filename, '/');
        b = b ? b + 1 : prog->filename;
        dot = strrchr(b, '.');
        n = dot ? (int)(dot - b) : (int)strlen(b);
        if (n > (int)sizeof(name) - 1) n = (int)sizeof(name) - 1;
        memcpy(name, b, n);
        name[n] = '\0';
    }
    str_upper(name);
    return name;
}

const char *prog_procname(int level, int *line) {
    program_t *prog;
    int pc, d;
    *line = 0;
    if (!state.running || !state.current_prog)
        return procname_hook ? procname_hook(level, line) : "";
    prog = state.current_prog;
    pc = state.pc;
    for (d = state.call_depth; level > 0; level--, d--) {
        if (d <= 0 || !state.call_stack[d - 1]->caller_prog)
            return "";
        prog = state.call_stack[d - 1]->caller_prog;
        pc = state.call_stack[d - 1]->caller_line;
    }
    *line = prog_srcline(prog, pc);
    return proc_at(prog, pc);
}

void prog_set_pcount_hook(int (*hook)(void)) {
    pcount_hook = hook;
}

int prog_pcount(void) {
    if (state.running && state.call_depth > 0)
        return state.call_stack[state.call_depth - 1]->with_argc;
    return pcount_hook ? pcount_hook() : 0;
}

void prog_set_compiled_recover(int (*recover)(void)) {
    compiled_recover = recover;
}

void prog_set_compiled_loc(const char *file, int line) {
    compiled_file = file;
    compiled_line = line;
}

void prog_get_compiled_loc(const char **file, int *line) {
    *file = compiled_file;
    *line = compiled_line;
}

/* ---- Clipper's spellings at load time (program.h) ---- */

/* A line of program text, cut at a 0x1A: the file ends there (the rest is
 * the padding a DOS editor or COPY left), so the next read finds the end. */
char *prog_fgets(char *buf, int size, FILE *fp) {
    char *z;
    if (!fgets(buf, size, fp)) return NULL;
    z = memchr(buf, 0x1A, strlen(buf));
    if (z) {
        *z = '\0';
        fseek(fp, 0, SEEK_END);
        if (z == buf) return NULL;
    }
    return buf;
}

/* Clipper's comments taken out of a program's line: // to the end of the
 * line, and a block from slash-star to star-slash, which may run over
 * lines (*in_block says one is open).  Not in a string; not on a * or NOTE line, dBASE's comment, which
 * may say anything.  They were "Unrecognized command" here, compiled
 * programs taking them. */
static int kw_here(const char *p, const char *kw, const char **after);
static void prog_strip_comments(char *line, int *in_block) {
    char *p = line, *q;
    char quote = 0;
    if (*in_block) {
        q = strstr(line, "*/");
        if (!q) { line[0] = '\0'; return; }
        *in_block = 0;
        memmove(line, q + 2, strlen(q + 2) + 1);
    }
    q = skip_ws(line);
    if ((q[0] == '*' && q[1] != '/') || kw_here(q, "NOTE", NULL) || (q[0] == '&' && q[1] == '&')) return;
    for (p = line; *p; p++) {
        if (quote) { if (*p == quote) quote = 0; continue; }
        if (*p == '"' || *p == '\'') { quote = *p; continue; }
        if (p[0] == '&' && p[1] == '&') return;   /* dBASE's comment: the rest is its text */
        if (p[0] == '/' && p[1] == '/') { *p = '\0'; break; }
        if (p[0] == '/' && p[1] == '*') {
            q = strstr(p + 2, "*/");
            if (!q) { *p = '\0'; *in_block = 1; break; }
            *p = ' ';   /* the comment is a blank: a, a comment, b stay two words */
            memmove(p + 1, q + 2, strlen(q + 2) + 1);
        }
    }
    trim_right(line);
}

int prog_cut_continuation(char *line) {
    char *p, *end;
    char quote = 0;
    /* the line's text, without a trailing && or // comment */
    for (p = line; *p; p++) {
        if (quote) { if (*p == quote) quote = 0; continue; }
        if (*p == '"' || *p == '\'') { quote = *p; continue; }
        if ((p[0] == '&' && p[1] == '&') || (p[0] == '/' && p[1] == '/')) break;
    }
    end = p;
    while (end > line && isspace((unsigned char)end[-1])) end--;
    if (end == line || end[-1] != ';') return 0;
    end[-1] = '\0';
    return 1;
}


static int kw_here(const char *p, const char *kw, const char **after) {
    size_t n = strlen(kw);
    if (strncasecmp(p, kw, n) != 0) return 0;
    if (isalnum((unsigned char)p[n]) || p[n] == '_') return 0;
    if (after) *after = skip_ws(p + n);
    return 1;
}

/* The line ends here, or a comment does */
static int line_ends(const char *p) {
    p = skip_ws(p);
    return *p == '\0' || (p[0] == '&' && p[1] == '&') || (p[0] == '/' && p[1] == '/');
}

static void block_push(prog_block_stack_t *st, char k) {
    if (st->depth < (int)sizeof(st->kind)) st->kind[st->depth] = k;
    st->depth++;
}

static void block_pop(prog_block_stack_t *st) {
    if (st->depth > 0) st->depth--;
}

/* INIT and EXIT PROCEDUREs, by name, as the loaders meet them: the
 * normalized header is a plain PROCEDURE, and this says which it was */
static struct init_exit_s { char kind; char name[MEMVAR_NAMELEN]; } *init_exit;   /* grown as they come */
static int n_init_exit, init_exit_cap;

static void note_init_exit(char kind, const char *p) {
    char name[MEMVAR_NAMELEN];
    int i = 0;
    while ((isalnum((unsigned char)*p) || *p == '_') && i < MEMVAR_NAMELEN - 1)
        name[i++] = (char)toupper((unsigned char)*p++);
    name[i] = '\0';
    if (!name[0] || prog_routine_kind(name)) return;
    if (n_init_exit == init_exit_cap) {
        int ncap = init_exit_cap ? init_exit_cap * 2 : 16;
        struct init_exit_s *t = realloc(init_exit, (size_t)ncap * sizeof *t);
        if (!t) return;   /* no memory at load: the program does not start either */
        init_exit = t;
        init_exit_cap = ncap;
    }
    init_exit[n_init_exit].kind = kind;
    str_copy(init_exit[n_init_exit].name, name, MEMVAR_NAMELEN);
    n_init_exit++;
}

char prog_routine_kind(const char *name) {
    int i;
    for (i = 0; i < n_init_exit; i++)
        if (strcasecmp(init_exit[i].name, name) == 0) return init_exit[i].kind;
    return 0;
}

/* A line that declares and runs nothing: what Clipper allows before the
 * first procedure of a file (the entry point is that procedure then) */
int prog_is_declaration(const char *text) {
    static const char *const words[] = { "STATIC", "LOCAL", "PRIVATE", "PUBLIC", "MEMVAR", "FIELD",
                                         "PARAMETERS", "DECLARE", "ANNOUNCE", "REQUEST", "EXTERNAL", NULL };
    const char *p = skip_ws(text);
    int i;
    if (*p == '\0' || *p == '*' || kw_here(p, "NOTE", NULL) || (p[0] == '&' && p[1] == '&') ||
        (p[0] == '/' && p[1] == '/'))
        return 1;
    for (i = 0; words[i]; i++)
        if (kw_here(p, words[i], NULL)) return 1;
    return 0;
}

/* A block's word abbreviated to four letters or more, as dBASE III and
 * Clipper take it (ENDI, ENDD, OTHE, DO WHIL): the whole word, so that
 * every scan for the block's structure sees it.  The compiler found ENDI
 * no close for its IF, and DO WHIL ran a program named WHIL.  A word
 * followed by = or := is a variable's assignment. */
static const char *expand_block_word(const char *line, char *buf, int bufsz) {
    static const char *const words[] = { "ENDIF", "ENDDO", "ENDCASE", "ENDSCAN", "ENDTEXT",
                                         "OTHERWISE", NULL };
    const char *p = skip_ws(line), *w = p, *rest;
    size_t lead = (size_t)(p - line), n;
    int i, is_do = 0;
    if (kw_here(p, "DO", &rest)) { is_do = 1; w = rest; }
    for (n = 0; isalpha((unsigned char)w[n]); n++) ;
    if (n < 4 || isalnum((unsigned char)w[n]) || w[n] == '_') return line;
    rest = skip_ws(w + n);
    if (rest[0] == '=' || (rest[0] == ':' && rest[1] == '=')) return line;
    if (is_do) {
        if (n < 5 && strncasecmp(w, "WHILE", n) == 0) {
            snprintf(buf, (size_t)bufsz, "%.*sDO WHILE%s", (int)lead, line, w + n);
            return buf;
        }
        return line;
    }
    for (i = 0; words[i]; i++) {
        if (n < strlen(words[i]) && strncasecmp(w, words[i], n) == 0) {
            snprintf(buf, (size_t)bufsz, "%.*s%s%s", (int)lead, line, words[i], w + n);
            return buf;
        }
    }
    return line;
}

static const char *normalize_line(const char *line, prog_block_stack_t *st, char *out, int outsz);

const char *prog_normalize_line(const char *line, prog_block_stack_t *st, char *out, int outsz) {
    char buf[MAX_LINE_LEN];
    const char *x = expand_block_word(line, buf, (int)sizeof buf);
    const char *r = normalize_line(x, st, out, outsz);
    if (r == buf) {   /* the expanded line, as it stood: the caller's buffer */
        snprintf(out, (size_t)outsz, "%s", buf);
        return out;
    }
    return r;
}

static const char *normalize_line(const char *line, prog_block_stack_t *st, char *out, int outsz) {
    const char *p = skip_ws(line), *q;
    size_t lead = (size_t)(p - line);

    /* INIT PROCEDURE name / EXIT PROCEDURE name: a procedure, noted (EXIT
     * alone leaves a loop) */
    if (kw_here(p, "INIT", &q) || kw_here(p, "EXIT", &q)) {
        const char *r;
        if (kw_here(q, "PROCEDURE", &r) || kw_here(q, "PROC", &r)) {
            note_init_exit((char)toupper((unsigned char)*p), r);
            snprintf(out, (size_t)outsz, "%.*sPROCEDURE %s", (int)lead, line, r);
            st->depth = 0;
            return out;
        }
    }

    /* STATIC FUNCTION name / STATIC PROCEDURE name: file-local in Clipper;
     * one file here.  FUNC and PROC are the headers' four-letter forms. */
    {
        const char *h = p;
        int is_static = kw_here(p, "STATIC", &q);
        if (is_static) h = q;
        if (kw_here(h, "FUNCTION", &q) || kw_here(h, "FUNC", &q)) {
            snprintf(out, (size_t)outsz, "%.*sFUNCTION %s", (int)lead, line, q);
            st->depth = 0;
            return out;
        }
        if (kw_here(h, "PROCEDURE", &q) || kw_here(h, "PROC", &q)) {
            snprintf(out, (size_t)outsz, "%.*sPROCEDURE %s", (int)lead, line, q);
            st->depth = 0;
            return out;
        }
    }
    /* WHILE cond, without DO (WHILE = x assigns a variable named WHILE) */
    if (kw_here(p, "WHILE", &q) && *q && *q != '=' && !(q[0] == ':' && q[1] == '=')) {
        snprintf(out, (size_t)outsz, "%.*sDO %s", (int)lead, line, p);
        block_push(st, 'W');
        return out;
    }
    if (kw_here(p, "DO", &q)) {
        if (kw_here(q, "WHILE", NULL)) block_push(st, 'W');
        else if (kw_here(q, "CASE", NULL)) block_push(st, 'C');
        return line;
    }
    if (kw_here(p, "IF", &q) && *q) { block_push(st, 'I'); return line; }
    /* FOR i = ... opens a loop; FOR = .T. assigns a variable named FOR */
    if (kw_here(p, "FOR", &q) && (isalpha((unsigned char)*q) || *q == '_') && !kw_here(q, "EACH", NULL)) {
        block_push(st, 'F');
        return line;
    }
    if (kw_here(p, "BEGIN", &q) && kw_here(q, "SEQUENCE", NULL)) { block_push(st, 'Q'); return line; }
    if (kw_here(p, "ENDIF", NULL) || kw_here(p, "ENDDO", NULL) || kw_here(p, "ENDCASE", NULL) ||
        (kw_here(p, "NEXT", &q) && *q != '=' && !(q[0] == ':' && q[1] == '='))) {   /* NEXT = x: a variable */
        block_pop(st);
        return line;
    }
    if (kw_here(p, "END", &q)) {
        if (kw_here(q, "SEQUENCE", NULL)) { block_pop(st); return line; }
        if (line_ends(q)) {   /* bare END: the innermost block's own closer */
            const char *closer = "END SEQUENCE";
            char k = st->depth > 0 && st->depth <= (int)sizeof(st->kind) ? st->kind[st->depth - 1] : 'Q';
            switch (k) {
            case 'I': closer = "ENDIF"; break;
            case 'W': closer = "ENDDO"; break;
            case 'C': closer = "ENDCASE"; break;
            case 'F': closer = "NEXT"; break;
            default: break;
            }
            block_pop(st);
            snprintf(out, (size_t)outsz, "%.*s%s%s", (int)lead, line, closer, q);
            return out;
        }
    }
    return line;
}

/* Where dBASE III marks the error under its line: two past an unknown
 * name where the line has it (y = nosuch + 1: under the +), else the
 * second column, as for an unknown verb.  dBASE's own column is wherever
 * its parser stood, which this follows only so far. */
static int error_mark_column(const char *message, const char *line) {
    const char *name = NULL, *at;
    size_t n;
    if (strncmp(message, "Variable not found: ", 20) == 0) name = message + 20;
    else if (strncmp(message, "Field not found: ", 17) == 0) name = message + 17;
    if (name && (n = strlen(name)) > 0)
        for (at = line; *at; at++)
            if (strncasecmp(at, name, n) == 0 &&
                (at == line || !is_ident_char(at[-1])) && !is_ident_char(at[n]))
                return (int)(at - line + n + 1);
    /* an unknown verb: the second column; any other error found at the
     * end of the line (SET ORDER TO 5, IF "x", ? 1 + "a"): one past it,
     * where dBASE's parser stands.  Mid-line, dBASE marks the token after
     * the failing expression, which this does not follow. */
    if (strcmp(message, "Unrecognized command") == 0) return 1;
    return (int)strlen(line) + 1;
}

/* The line under the marker, as dBASE III shows it: from its first word,
 * without the && comment or the blanks at its end */
static void error_line_shown(const char *raw, char *out, int size) {
    const char *p = skip_ws(raw);
    int i, n = 0;
    char q = 0;
    for (i = 0; p[i] && n < size - 1; i++) {
        if (q) { if (p[i] == q) q = 0; }
        else if (p[i] == '"' || p[i] == '\'' || p[i] == '[') q = p[i] == '[' ? ']' : p[i];
        else if (p[i] == '&' && p[i + 1] == '&') break;
        out[n++] = p[i];
    }
    while (n > 0 && (out[n - 1] == ' ' || out[n - 1] == '\t')) n--;
    out[n] = '\0';
}

/* "Called from - SUB.prg": the program's file, its .PRG as dBASE shows
 * the extension it supplies (the drive dBASE puts before it, we have not) */
static void print_called_from(const program_t *prog) {
    char name[sizeof prog->filename];
    size_t n;
    str_copy(name, prog->filename, (int)sizeof name);
    n = strlen(name);
    if (n > 4 && strcasecmp(name + n - 4, ".PRG") == 0) memcpy(name + n - 4, ".prg", 4);
    printf("Called from - %s\n", name);
}

/* An error no handler took, in a program, as dBASE III reports it: the
 * message, a mark under the line, the line, each program it was called
 * from (the innermost first), and a question answered by one key --
 * C, I or S, in either case; Enter, or no more input, is Cancel; any
 * other key is not an answer.  Cancel ends the program (once every level
 * of it has stopped), Ignore goes on with the next statement, Suspend
 * stops at the prompt for RESUME. */
static int error_bare;   /* prog_error_bare: the question was the report */
static char prompt_line[512];   /* prog_set_prompt_line */

static void prog_ask(void);

static void prog_error_ask(const char *message, const char *raised) {
    program_t *prog = state.current_prog;
    char line[512];

    error_line_shown(state.pc < prog->nlines ? prog->lines[state.pc] : "", line, (int)sizeof line);
    if (!error_bare)
        printf("%s\n%*s?\n%s\n", message, error_mark_column(raised, line), "", line);
    else
        printf("\n");
    prog_ask();
}

/* Esc in a program (SET ESCAPE ON): "*** INTERRUPTED ***", then an
 * error's calls and question -- Ignore goes on with the statement it
 * came before (dBASE III) */
void prog_interrupt(void) {
    printf("*** INTERRUPTED ***\n");
    prog_ask();
    error_state.ignored = 0;   /* no error was ignored */
    printf("\n");
}

/* The programs the statement was called from and the question */
static void prog_ask(void) {
    program_t *prog = state.current_prog;
    int d, c;
    print_called_from(prog);
    for (d = state.call_depth; d > 0; d--)
        if (state.call_stack[d - 1]->caller_prog)
            print_called_from(state.call_stack[d - 1]->caller_prog);
    printf("Cancel, Ignore, or Suspend? (C, I, or S) ");
    fflush(stdout);
    for (;;) {
        c = screen_answer_key();
        if (c < 0 || c == 13 || c == 'C' || c == 'c') {
            printf("Cancel");
            cancel_pending = 1;
            state.running = 0;
            return;
        }
        /* the word on the question's line; what follows starts the next */
        if (c == 'I' || c == 'i') { printf("Ignore"); error_state.ignored = 1; return; }
        if (c == 'S' || c == 's') { printf("Suspend"); prog_suspend(); return; }
    }
}

/* After a run, or at the prompt (an error in a function the prompt's
 * command called): the Cancel an error was answered with */
void prog_cancel_pending(void) {
    if (cancel_pending) {
        cancel_pending = 0;
        prog_cancel();
    }
}

void prog_error(int code, const char *message) {
    const char *raised = message;   /* ours: the error object's, and the marker's */
    /* A command that needs a table, with none open: dBASE III asks for
     * one (ON ERROR or not).  An empty answer passes over the command; a
     * name is USEd and the command run again. */
    if (!report_clipper_layout() && code == ERR_NO_DATABASE && strcmp(message, "No database in use") == 0 &&
        !break_pending) {
        static int asking;
        char name[256], use[300];
        if (asking) return;
        if (cmd_ask_line("No database is in USE. Enter file name: ", name, (int)sizeof name) < 0) return;
        trim_right(name);
        if (!skip_ws(name)[0]) return;
        snprintf(use, sizeof use, "USE %s", skip_ws(name));
        asking = 1;
        cmd_execute(NULL, use);
        asking = 0;
        if (!cmd_table_open()) return;
        if (state.running) {
            if (state.pc > 0) state.pc--;   /* the line again, as RETRY runs it */
        } else {
            char again[512];
            str_copy(again, prompt_line, sizeof again);
            prog_preprocess(again, cmd_get_memvar_store());
            cmd_execute(NULL, again);
        }
        return;
    }
    /* ERROR() and MESSAGE(), dBASE III's functions, give its number and
     * words in either dialect (Clipper has neither: its error object is
     * built from ours); the interpreter reports them too */
    dbase_error_of(code, message, &error_state.code, error_state.message, (int)sizeof error_state.message);
    if (!report_clipper_layout()) message = error_state.message;


    /* Capture line number and program name */
    if (state.running && state.current_prog) {
        error_state.lineno = prog_srcline(state.current_prog, state.pc);
        str_copy(error_state.program, state.current_prog->filename,
                 sizeof(error_state.program));
    } else if (compiled_line > 0 && compiled_file) {
        error_state.lineno = compiled_line;
        str_copy(error_state.program, compiled_file, sizeof(error_state.program));
    } else {
        error_state.lineno = 0;
        error_state.program[0] = '\0';
    }

    /* A BREAK(value) on its way out: no handler, no message */
    if (break_pending) goto recover;

    /* The error's object: what ERRORBLOCK()'s handler is given and what a
     * RECOVER USING receives when the error itself reaches it */
    {
        object_t *o = prog_new_error_object(code, raised);
        break_value = o ? val_object(o) : val_nil();
    }

    /* ERRORBLOCK()'s handler: it BREAKs to a RECOVER, or it returns and
     * the statement that failed is abandoned (unless it already ran for
     * this error at the point of failure, prog_error_substitute) */
    if (error_state.block_ran) {
        error_state.block_ran = 0;
    } else if (error_block.type == VAL_BLOCK && !error_state.in_handler &&
               !(error_block_default && error_state.on_error_proc[0])) {
        value_t arg = break_value, r;
        expr_ctx_t *ctx;
        cmd_ctx_setup();
        ctx = cmd_get_expr_ctx();
        error_state.in_handler = 1;
        r = val_nil();
        memvar_reserve_open++;   /* its parameter has a slot when the program has filled the rest */
        (void)ast_eval_block(ctx, &error_block, &arg, 1, &r);
        memvar_reserve_open--;
        error_state.in_handler = 0;
        if (break_pending) goto recover;
        /* .T. from the handler asks for the operation again, where the
         * error allowed it (canRetry) */
        if (r.type == VAL_LOGIC && r.logic && arg.type == VAL_OBJECT) {
            value_t *cr = object_ivar(arg.obj, "canRetry", 0);
            if (cr && cr->type == VAL_LOGIC && cr->logic) err_retry = 1;
        }
        return;
    }

    /* If ON ERROR handler is set and we're not already in it, invoke it.
       Use prog_call_sync so the handler runs to completion before we
       check RETRY — prog_do alone only pushes a frame and relies on
       the caller's prog_run loop, which doesn't work when prog_error
       is called from deep inside a command handler (e.g. REPLACE). */
    if (error_state.on_error_proc[0] && !error_state.in_handler) {
        error_state.in_handler = 1;
        error_state.retry = 0;
        if (error_state.on_error_proc[0] == '\1') {   /* ON ERROR ? MESSAGE(): any command, dBASE III's */
            char line[256];
            str_copy(line, error_state.on_error_cmd, sizeof line);
            cmd_execute(NULL, line);
        } else
            prog_call_sync(error_state.on_error_proc);
        if (error_state.retry && state.running) {
            /* Decrement PC so the failed line re-executes */
            if (state.pc > 0) state.pc--;
        }
        error_state.in_handler = 0;
        error_state.retry = 0;
        return;
    }

recover:
    /* BEGIN SEQUENCE recovery — to the RECOVER or END SEQUENCE line.
       Note: prog_execute_line does state.pc++ after cmd_execute returns,
       so we set pc to the target line; the increment lands on target+1. */
    if (seq_depth > 0 && state.running) {
        /* raised inside a built-in (a USE that DBUSEAREA runs): the BREAK
         * waits, the call fails with it (func_call), and the statement
         * takes it here, where unwinding leaves nothing half done */
        if (builtin_depth > 0 || break_to_caller()) return;
        state.pc = seq_unwind();
        return;
    }

    /* Compiled code's BEGIN SEQUENCE: recovered, as above, without a word */
    if (!state.running && compiled_recover && compiled_recover())
        return;

    if (break_pending) {   /* a BREAK with no sequence to take */
        prog_break_landed();
        message = "BREAK without BEGIN SEQUENCE";
    }

    /* No handler.  In a program, dBASE III's way: Cancel, Ignore, or
     * Suspend.  At the prompt, the message. */
    if (state.running && state.current_prog && !report_clipper_layout()) {
        prog_error_ask(message, raised);
        return;
    }
    /* At the prompt, dBASE III's report without the question: the message,
     * the mark, the command as typed */
    if (!report_clipper_layout() && !state.running) {
        char line[512];
        if (error_bare) return;
        error_line_shown(prompt_line, line, (int)sizeof line);
        printf("%s\n%*s?\n%s\n", message, error_mark_column(raised, line), "", line);
        return;
    }
    if (error_state.lineno > 0 && error_state.program[0]) {
        printf("*** %s in %s line %d\n", message,
               error_state.program, error_state.lineno);
    } else {
        printf("*** %s\n", message);
    }
}

static char exec_error_pending[128];

void prog_exec_error(const char *msg) {
    if (error_state.on_error_proc[0] && !error_state.in_handler) {
        if (!exec_error_pending[0]) str_copy(exec_error_pending, msg, sizeof exec_error_pending);
        return;
    }
    error_state.code = dbase_error_number(0, msg);
    str_copy(error_state.message, msg, sizeof error_state.message);
    cmd_output("\n***Execution error on ");   /* a new line first, as ? starts one */
    cmd_output(msg);
    cmd_output("\n");
}

/* After a statement: the ON ERROR handler for an execution error in it */
void prog_exec_error_flush(void) {
    char msg[128];
    if (!exec_error_pending[0]) return;
    str_copy(msg, exec_error_pending, sizeof msg);
    exec_error_pending[0] = '\0';
    prog_error(ERR_BAD_ARGUMENT, msg);
}

void prog_set_prompt_line(const char *line) {
    str_copy(prompt_line, line, sizeof prompt_line);
}

/* An error whose report is a question already on the screen (SET
 * SAFETY's "... overwrite it? (Y/N) No"): in a program, dBASE III goes
 * straight to the calls and Cancel, Ignore, or Suspend */
void prog_error_bare(int code, const char *message) {
    error_bare = 1;
    prog_error(code, message);
    error_bare = 0;
}

void prog_error_fmt(int code, const char *fmt, ...) {
    char buf[256];
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(buf, sizeof(buf), fmt, ap);
    va_end(ap);
    prog_error(code, buf);
}

int prog_get_error_code(void) {
    return error_state.code;
}

const char *prog_get_error_message(void) {
    return error_state.message;
}

int prog_get_lineno(void) {
    return error_state.lineno;
}

const char *prog_get_program_name(void) {
    return error_state.program;
}

const char *prog_current_file(void) {
    return state.running && state.current_prog ? state.current_prog->filename : NULL;
}

void prog_each_hidden(void (*fn)(const char *name, const value_t *val,
                                 const memvar_meta_t *meta, void *arg), void *arg) {
    int d, i;
    for (d = 0; d < state.call_depth; d++) {
        call_frame_t *f = state.call_stack[d];
        for (i = 0; i < f->private_count; i++) {
            hidden_var_t *h = prog_hidden(f->hidden_base + i);
            if (h->valid && h->meta.born) fn(h->name, &h->val, &h->meta, arg);
        }
    }
}


/* ON ERROR <command>: DO <procedure> a procedure called, any other
 * command run as it stands (it turned ON ERROR off) */
void prog_on_error_command(const char *cmd) {
    const char *p = skip_ws(cmd ? cmd : "");
    if (str_imatch(p, "DO")) {
        char procname[64];
        const char *q = skip_ws(p + 2);
        int i = 0;
        while (is_ident_char(*q) && i < 63) procname[i++] = *q++;
        procname[i] = '\0';
        if (i && !*skip_ws(q)) { prog_on_error(procname); return; }
    }
    if (!*p) { prog_on_error(NULL); return; }
    str_copy(error_state.on_error_cmd, p, sizeof error_state.on_error_cmd);
    error_state.on_error_proc[0] = '\1';
    error_state.on_error_proc[1] = '\0';
}

/* ON KEY and ON ESCAPE (dBASE III PLUS): the command each runs between
 * statements -- ON KEY's when a key is waiting, the key left for INKEY();
 * ON ESCAPE's for Esc, taken, in place of the interruption (SET ESCAPE
 * ON).  "DO name" is called and runs to its end, as ON ERROR's. */
static char on_key_cmd[256], on_escape_cmd[256];
static int on_running;   /* one of them running: not again inside it */

void prog_on_key(const char *cmd) { str_copy(on_key_cmd, skip_ws(cmd ? cmd : ""), sizeof on_key_cmd); }
void prog_on_escape(const char *cmd) { str_copy(on_escape_cmd, skip_ws(cmd ? cmd : ""), sizeof on_escape_cmd); }

static void prog_run_on(const char *cmd) {
    const char *p = skip_ws(cmd);
    char line[256];
    on_running = 1;
    if (str_imatch(p, "DO")) {
        char procname[64];
        const char *q = skip_ws(p + 2);
        int i = 0;
        while (is_ident_char(*q) && i < 63) procname[i++] = *q++;
        procname[i] = '\0';
        if (i && !*skip_ws(q)) { prog_call_sync(procname); on_running = 0; return; }
    }
    str_copy(line, cmd, sizeof line);
    cmd_execute(NULL, line);
    on_running = 0;
}

/* Between statements: ON ESCAPE, ON KEY, the interruption.  0: the
 * program goes on. */
static int prog_check_keys(void) {
    if ((on_key_cmd[0] || on_escape_cmd[0]) && !on_running) {
        int k = screen_peek_key();
        if (k == 27 && cmd_get_escape()) {
            screen_getkey();
            if (on_escape_cmd[0]) { prog_run_on(on_escape_cmd); return 0; }
            prog_interrupt();
            return !state.running;
        }
        if (k && on_key_cmd[0]) prog_run_on(on_key_cmd);
        return 0;
    }
    if (cmd_get_escape() && screen_check_escape()) {
        prog_interrupt();
        return !state.running;
    }
    return 0;
}

void prog_on_error(const char *procname) {
    if (procname && procname[0]) {
        str_copy(error_state.on_error_proc, procname,
                 sizeof(error_state.on_error_proc));
    } else {
        error_state.on_error_proc[0] = '\0';
    }
}

void prog_retry(void) {
    if (!error_state.in_handler) {
        printf("*** RETRY not in error handler\n");
        return;
    }
    error_state.retry = 1;
}

/* ---- SUSPEND / RESUME ---- */

void prog_suspend(void) {
    if (!state.running) {
        printf("*** Not in program\n");
        return;
    }
    /* Save skip state */
    suspended.if_skip = if_skip;
    suspended.if_depth = if_depth;
    memcpy(suspended.if_done, if_done, sizeof(if_done));
    suspended.case_active = case_active;
    suspended.case_done = case_done;
    suspended.case_skip = case_skip;
    suspended.case_depth = case_depth;
    suspended.valid = 1;

    /* Pause execution — prog_run() exits when running == 0 */
    state.running = 0;
    printf("Do suspended\n");   /* dBASE III's words */
}

void prog_resume(void) {
    if (!suspended.valid) {
        printf("*** Nothing suspended\n");
        return;
    }
    /* Restore skip state */
    if_skip = suspended.if_skip;
    if_depth = suspended.if_depth;
    memcpy(if_done, suspended.if_done, sizeof(if_done));
    case_active = suspended.case_active;
    case_done = suspended.case_done;
    case_skip = suspended.case_skip;
    case_depth = suspended.case_depth;
    suspended.valid = 0;

    /* Continue execution */
    state.running = 1;
    prog_run();
    prog_run_end();
}

int prog_is_running(void) {
    return state.running;
}

/* Inside a program, interpreted or compiled: commands with a dialogue at
 * the dot prompt (CREATE) take Clipper's form here */
int prog_in_program(void) {
    return state.running || compiled_file != NULL;
}

memvar_store_t *prog_get_memvar_store(void) {
    return cmd_get_memvar_store();
}

/* ---- Preprocessing: comments, && ---- */
void prog_preprocess(char *line, memvar_store_t *store) {
    char *p;
    (void)store;

    /* Strip && inline comments */
    p = line;
    while (*p) {
        if (*p == '&' && *(p + 1) == '&') {
            *p = '\0';
            trim_right(line);
            break;
        }
        /* Skip string literals */
        if (*p == '"' || *p == '\'') {
            char q = *p++;
            while (*p && *p != q) p++;
            if (*p) p++;
            continue;
        }
        p++;
    }
}

/* ---- Load program file ---- */
static void prog_free(program_t *prog);

/* The programs in memory, for SET CODEPAGE: their text is held in the
 * program's codepage (codepage.h), so a switch converts it.  A line it
 * replaces may be the statement doing the switching, so the old lines
 * are freed at the next switch, not at this one. */
static program_t **loaded_progs;
static int n_loaded_progs, cap_loaded_progs;
static char **retired_lines;
static int n_retired_lines;

static void prog_register(program_t *prog) {
    if (n_loaded_progs == cap_loaded_progs) {
        int cap = cap_loaded_progs ? cap_loaded_progs * 2 : 16;
        program_t **grown = realloc(loaded_progs, (size_t)cap * sizeof *grown);
        if (!grown) return;
        loaded_progs = grown;
        cap_loaded_progs = cap;
    }
    loaded_progs[n_loaded_progs++] = prog;
}

static void prog_unregister(program_t *prog) {
    int i;
    for (i = 0; i < n_loaded_progs; i++)
        if (loaded_progs[i] == prog) { loaded_progs[i] = loaded_progs[--n_loaded_progs]; return; }
}

void prog_codepage_changed(int from, int to) {
    int i, j, n = 0;
    char **retire = NULL;
    for (i = 0; i < n_retired_lines; i++) free(retired_lines[i]);
    free(retired_lines);
    retired_lines = NULL;
    n_retired_lines = 0;
    for (i = 0; i < n_loaded_progs; i++) n += loaded_progs[i]->nlines;
    if (n) retire = malloc((size_t)n * sizeof *retire);
    for (i = 0; i < n_loaded_progs; i++) {
        program_t *prog = loaded_progs[i];
        if (!prog->orig) continue;   /* all ASCII: the same in both */
        for (j = 0; j < prog->nlines; j++) {
            char *t;
            if (!prog->orig[j]) continue;
            t = cp_transcode(prog->orig[j], prog->src_cp, to);   /* from the file's text */
            if (!t) t = strdup(prog->orig[j]);
            if (!t) continue;
            if (retire) retire[n_retired_lines++] = prog->lines[j];
            else free(prog->lines[j]);
            prog->lines[j] = t;
        }
    }
    retired_lines = retire;
}

static program_t *prog_load(const char *filename) {
    FILE *fp;
    char path[128];
    char line[MAX_LINE_LEN];
    program_t *prog;
    int capacity = 128;

    str_copy(path, filename, sizeof(path));
    /* Add .PRG extension if not present */
    if (strlen(path) < 4 || str_icmp(path + strlen(path) - 4, ".PRG") != 0) {
        if (strlen(path) + 4 < sizeof(path))
            strcat(path, ".PRG");
    }

    /* Try original case first, then uppercase, then all lowercase */
    fp = xb_fopen(path, "r");
    if (!fp) {
        str_upper(path);
        fp = xb_fopen(path, "r");
    }
    if (!fp) {
        /* Try all lowercase (common on Linux) */
        int pi;
        for (pi = 0; path[pi]; pi++)
            if (path[pi] >= 'A' && path[pi] <= 'Z') path[pi] += 32;
        fp = xb_fopen(path, "r");
    }
    if (!fp) {
        {
            char buf[128];
            snprintf(buf, sizeof(buf), "File not found: %s", path);
            prog_error(ERR_FILE_NOT_FOUND, buf);
        }
        return NULL;
    }

    prog = (program_t *)malloc(sizeof(program_t));
    if (!prog) {
        fclose(fp);
        return NULL;
    }
    memset(prog, 0, sizeof(program_t));
    str_copy(prog->filename, path, sizeof(prog->filename));
    prog->lines = (char **)malloc(capacity * sizeof(char *));
    prog->srcline = (int *)malloc(capacity * sizeof(int));
    if (!prog->lines || !prog->srcline) {
        free(prog->lines);
        free(prog->srcline);
        free(prog);
        fclose(fp);
        return NULL;
    }

    prog_block_stack_t blocks = { { 0 }, 0 };   /* for bare END (prog_normalize_line) */
    int fileline = 0;
    int src_utf8 = cp_file_is_utf8(fp);   /* the program's codepage from the file's (codepage.h) */
    int in_comment = 0;   /* inside a block comment */
    while (prog_fgets(line, sizeof(line), fp)) {
        trim_right(line);
        fileline++;
        prog_strip_comments(line, &in_comment);

        /* Line continuation: ; at end */
        while (prog_cut_continuation(line)) {   /* a ; before a trailing comment continues too */
            char next[MAX_LINE_LEN]; /* remove ; */
            if (!prog_fgets(next, sizeof(next), fp)) break;
            fileline++;
            trim_right(next);
            prog_strip_comments(next, &in_comment);
            /* The continuation's indentation is one blank: it separates the
             * tokens ("22" then ".AND." on the next line; joined tight they
             * lexed as the number 22. and a word) */
            {
                char *np = skip_ws(next);
                size_t n = strlen(line);
                if (n + 1 + strlen(np) < MAX_LINE_LEN - 1) {
                    if (n > 0 && line[n - 1] != ' ' && line[n - 1] != '\t') strcat(line, " ");
                    strcat(line, np);
                }
            }
        }

        /* as long as memory lasts: dBASE sets no length (a 2,000-line
         * ceiling refused a generated test program) */
        if (prog->nlines >= capacity) {
            char **nl = (char **)realloc(prog->lines, (size_t)capacity * 2 * sizeof(char *));
            int *ns = nl ? (int *)realloc(prog->srcline, (size_t)capacity * 2 * sizeof(int)) : NULL;
            char **no = ns && prog->orig ? (char **)realloc(prog->orig, (size_t)capacity * 2 * sizeof(char *)) : NULL;
            if (nl) prog->lines = nl;
            if (no) { prog->orig = no; memset(no + capacity, 0, (size_t)capacity * sizeof(char *)); }
            if (!nl || !ns || (prog->orig && !no)) {   /* refused whole, not run in part */
                prog_error(ERR_OUT_OF_MEMORY, "Out of memory reading the program");
                fclose(fp);
                prog_free(prog);
                return NULL;
            }
            prog->srcline = ns;
            capacity *= 2;
        }

        {
            /* normalized in the file's own codepage (it touches only ASCII),
             * then held in the program's (codepage.h); a line past ASCII
             * keeps the file's text too, so a SET CODEPAGE converts from it
             * and loses nothing */
            char norm[MAX_LINE_LEN];
            const char *text = prog_normalize_line(line, &blocks, norm, (int)sizeof(norm));
            char *held = cp_transcode(text, src_utf8 ? CP_UTF8 : CP_437, cp_current());
            const unsigned char *hp;
            for (hp = (const unsigned char *)text; *hp && *hp < 0x80; hp++) ;
            if (*hp && !prog->orig) prog->orig = (char **)calloc((size_t)capacity, sizeof(char *));
            if (*hp && prog->orig) prog->orig[prog->nlines] = strdup(text);
            prog->lines[prog->nlines] = held ? held : strdup(text);
            prog->srcline[prog->nlines] = fileline;
        }
        prog->nlines++;
    }

    fclose(fp);
    prog->src_cp = src_utf8 ? CP_UTF8 : CP_437;
    /* its routines known now, before the first call: one named as a
     * built-in is the program's from the start (func_register_override),
     * not only after some other routine's call has built the table */
    find_procedure(prog, "");
    prog_register(prog);
    return prog;
}

static void prog_free(program_t *prog) {
    if (prog) { free(prog->procs); prog->procs = NULL; }
    if (prog) { free(prog->kind); prog->kind = NULL; }
    int i;
    if (!prog) return;
    prog_unregister(prog);
    if (prog->lines) {
        for (i = 0; i < prog->nlines; i++)
            free(prog->lines[i]);
        free(prog->lines);
    }
    if (prog->orig) {
        for (i = 0; i < prog->nlines; i++)
            free(prog->orig[i]);
        free(prog->orig);
    }
    free(prog->srcline);
    free(prog);
}

/* Statement pc's line in its file, 1-based */
static int prog_srcline(const program_t *prog, int pc) {
    if (prog && prog->srcline && pc >= 0 && pc < prog->nlines) return prog->srcline[pc];
    return pc + 1;
}

const char *prog_get_procedure_name(void) {
    if (procedure_file && procedure_file->filename[0])
        return procedure_file->filename;
    return NULL;
}

void prog_set_procedure(const char *filename) {
    if (procedure_file) {
        prog_free(procedure_file);
        procedure_file = NULL;
    }
    if (filename && filename[0]) {
        procedure_file = prog_load(filename);
        if (procedure_file && cmd_get_talk())
            printf("Procedure file: %s\n", procedure_file->filename);
    } else {
        if (cmd_get_talk())
            printf("Procedure file released.\n");
    }
}

/* Forward declarations for UDF support */
static int push_frame(program_t *new_prog, int start_line);
static void pop_frame(void);
static void prog_run(void);
static int find_procedure(program_t *prog, const char *name);

/* ---- User-defined function callback (called from expr evaluator) ---- */
static int prog_udf_call(const char *name, value_t *args, int nargs, value_t *result) {
    program_t *target_prog = NULL;
    int func_line = -1;
    int slot = state.call_depth;
    int saved_builtin_depth;
    udf_saved_state_t *sv;

    if (slot < 0) slot = 0;
    if (!depth_room(slot)) {
        if (result) *result = val_nil();
        return -2;   /* told */
    }
    sv = &depth_slots[slot]->sv;

    /* Save lightweight state (avoid copying 700KB call stack) */
    sv->saved_prog = state.current_prog;
    sv->saved_pc = state.pc;
    sv->saved_call_depth = state.call_depth;
    sv->saved_loop_depth = state.loop_depth;
    sv->saved_running = state.running;
    sv->saved_if_skip = if_skip;
    sv->saved_if_depth = if_depth;
    sv->saved_case_active = case_active;
    sv->saved_case_done = case_done;
    sv->saved_case_skip = case_skip;
    sv->saved_case_depth = case_depth;
    sv->saved_udf_active = udf_active;
    sv->saved_udf_depth = udf_depth;
    sv->saved_udf_return = udf_return_val;

    /* Search current program, then procedure file */
    if (state.running && state.current_prog) {
        func_line = find_procedure(state.current_prog, name);
        if (func_line >= 0)
            target_prog = state.current_prog;
    }
    if (func_line < 0 && procedure_file) {
        func_line = find_procedure(procedure_file, name);
        if (func_line >= 0)
            target_prog = procedure_file;
    }
    if (func_line < 0)
        return 1;  /* not a UDF, let caller report unknown function */

    {
        int full = prog_stack_full();
        if (full) {
            if (result) *result = val_nil();
            return full;   /* reported: the callers' expressions stop there */
        }
    }

    /* Push frame for the function (uses existing call stack in-place).
     * Refused, nothing has changed to restore: the error was the caller's,
     * and an ERRORBLOCK() BREAK has unwound it (restoring the state saved
     * above undid that, and the dead caller ran on without its LOCALs). */
    if (push_frame(target_prog, func_line + 1) < 0) {
        if (result) *result = val_nil();
        return call_refused();
    }

    /* Set up UDF execution */
    udf_return_val = val_nil();
    udf_active = 1;
    if_skip = 0;
    if_depth = 0;
    case_reset();
    udf_depth = state.call_depth;

    /* Store args for PARAMETERS */
    {
        call_frame_t *frame = state.call_stack[state.call_depth - 1];
        int i;
        const char *const *refs = func_take_refs();
        frame->with_argc = nargs;
        for (i = 0; i < nargs && i < MAX_FUNC_ARGS; i++) {
            frame->with_args[i] = args[i];
            if (refs && refs[i] && refs[i][0]) {   /* f(@x): written back on RETURN */
                str_copy(frame->with_ref_names[i], refs[i], MEMVAR_NAMELEN);
                str_upper(frame->with_ref_names[i]);
            }
        }
    }

    /* Execute the function body — prog_run will stop when RETURN sets running=0 */
    saved_builtin_depth = builtin_depth;
    builtin_depth = 0;   /* its statements are statements: a BREAK unwinds there */
    prog_run();
    builtin_depth = saved_builtin_depth;

    /* Capture return value: a number as a variable would hold it, under
     * dBASE widths (dBASE III has no functions; a recursive one's result
     * grew a column a level) */
    *result = udf_return_val;
    *result = val_as_variable(result);

    /* Restore lightweight state — pop_frame already restored call stack properly */
    udf_restore_state(sv);

    if (udf_failed) {   /* its RETURN failed, the error reported */
        udf_failed = 0;
        return -2;
    }
    if (cancel_pending) return -2;   /* Cancelled under it: the statement
                                      * calling it does no more (? printed) */
    return break_pending ? -1 : 0;   /* a BREAK to a caller's sequence */
}

/* ---- Find PROCEDURE or FUNCTION <name> in program ---- */
static int line_is_kw(const char *line, const char *kw);

static int find_procedure(program_t *prog, const char *name) {
    int i;
    if (prog->procs == NULL) {
        /* First lookup in this program: scan the text once and remember every
         * definition.  Before this, every UDF call rescanned (copied and
         * macro-expanded) every line of the program and the procedure file;
         * majesty's import made 166k such calls over ~400 lines each. */
        int cap = 16;
        prog->procs = malloc(cap * sizeof(prog->procs[0]));
        prog->nprocs = 0;
        for (i = 0; prog->procs && i < prog->nlines; i++) {
            char line[MAX_LINE_LEN];
            char *p, *rest;
            int j, is_func;
            {   /* a header begins PROCEDURE or FUNCTION as loaded (prog_normalize_line),
                 * unless a macro makes it: the rest are not read further */
                const char *raw = skip_ws(prog->lines[i]);
                if (toupper((unsigned char)*raw) != 'P' && toupper((unsigned char)*raw) != 'F' && *raw != '&')
                    continue;
            }
            str_copy(line, prog->lines[i], MAX_LINE_LEN);
            prog_preprocess(line, cmd_get_memvar_store());
            p = skip_ws(line);
            if (line_is_kw(p, "PROCEDURE")) is_func = 0;
            else if (line_is_kw(p, "FUNCTION")) is_func = 1;
            else continue;
            if (prog->nprocs == cap) {
                void *n = realloc(prog->procs, cap * 2 * sizeof(prog->procs[0]));
                if (!n) break;
                prog->procs = n; cap *= 2;
            }
            rest = skip_ws(p + (is_func ? 8 : 9));
            j = 0;
            while (is_ident_char(*rest) && j < 63) prog->procs[prog->nprocs].name[j++] = *rest++;
            prog->procs[prog->nprocs].name[j] = '\0';
            prog->procs[prog->nprocs].line = i;
            func_register_override(prog->procs[prog->nprocs].name);
            prog->nprocs++;
        }
    }
    if (prog->procs) {
        for (i = 0; i < prog->nprocs; i++)
            if (str_icmp(prog->procs[i].name, name) == 0) return prog->procs[i].line;
        return -1;
    }
    /* table allocation failed: fall back to the scan */
    for (i = 0; i < prog->nlines; i++) {
        char line[MAX_LINE_LEN];
        char *p;
        char *rest;
        char pname[64];
        int j;
        int is_func = 0;

        str_copy(line, prog->lines[i], MAX_LINE_LEN);
        prog_preprocess(line, cmd_get_memvar_store());
        p = skip_ws(line);

        if (line_is_kw(p, "PROCEDURE"))
            is_func = 0;
        else if (line_is_kw(p, "FUNCTION"))
            is_func = 1;
        else
            continue;

        rest = skip_ws(p + (is_func ? 8 : 9));
        j = 0;
        while (is_ident_char(*rest) && j < 63)
            pname[j++] = *rest++;
        pname[j] = '\0';
        if (str_icmp(pname, name) == 0)
            return i;
    }
    return -1;
}

/* PROCEDURE name / FUNCTION name: the name, upper case, in out */
static const char *header_name(const char *line, char *out) {
    const char *p = skip_ws(line);
    int i = 0;
    while (is_ident_char(*p)) p++;   /* PROCEDURE */
    p = skip_ws(p);
    while (is_ident_char(*p) && i < MEMVAR_NAMELEN - 1) out[i++] = (char)toupper((unsigned char)*p++);
    out[i] = '\0';
    return out;
}

static int line_is_kw(const char *line, const char *kw) {
    char tok[32];
    int i = 0;
    const char *p = skip_ws(line);
    if (!is_ident_start(*p)) return 0;
    while (is_ident_char(*p) && i < (int)sizeof(tok) - 1)
        tok[i++] = *p++;
    tok[i] = '\0';
    if (str_imatch(tok, kw) == 0) return 0;

    /* If keyword is PROCEDURE or FUNCTION, it must be followed by an identifier (name)
       to be considered a definition line. This avoids confusion with assignments like
       PROCEDURE = "something" */
    if (str_imatch(tok, "PROCEDURE") || str_imatch(tok, "FUNCTION")) {
        p = skip_ws(p);
        if (!is_ident_start(*p)) return 0;
    }

    return 1;
}

static int line_is_do_kw(const char *line, const char *kw) {
    char tok[32];
    int i = 0;
    const char *p = skip_ws(line);
    if (!is_ident_start(*p)) return 0;
    while (is_ident_char(*p) && i < (int)sizeof(tok) - 1)
        tok[i++] = *p++;
    tok[i] = '\0';
    if (!str_imatch(tok, "DO")) return 0;
    p = skip_ws(p);
    if (!is_ident_start(*p)) return 0;
    i = 0;
    while (is_ident_char(*p) && i < (int)sizeof(tok) - 1)
        tok[i++] = *p++;
    tok[i] = '\0';
    return str_imatch(tok, kw) != 0;
}

/* ---- Scan forward for matching control structure ---- */
/* Scan from line `from` for matching ELSE/ENDIF at the same nesting level */
static int scan_if(program_t *prog, int from, int want_else) {
    int depth = 1;
    int i;
    for (i = from + 1; i < prog->nlines; i++) {
        char line[MAX_LINE_LEN];
        char *p;
        str_copy(line, prog->lines[i], MAX_LINE_LEN);
        prog_preprocess(line, cmd_get_memvar_store());
        p = skip_ws(line);
        if (line_is_kw(p, "IF")) {
            depth++;
        } else if (line_is_kw(p, "ENDIF")) {
            depth--;
            if (depth == 0) return i;
        } else if (depth == 1 && want_else && line_is_kw(p, "ELSE")) {
            return i;
        }
    }
    return -1;
}

/* Scan from line `from` for matching ENDDO */
static int scan_enddo(program_t *prog, int from) {
    int depth = 1;
    int i;
    for (i = from + 1; i < prog->nlines; i++) {
        char line[MAX_LINE_LEN];
        char *p;
        str_copy(line, prog->lines[i], MAX_LINE_LEN);
        prog_preprocess(line, cmd_get_memvar_store());
        p = skip_ws(line);
        if (line_is_do_kw(p, "WHILE")) {
            depth++;
        } else if (line_is_kw(p, "ENDDO")) {
            depth--;
            if (depth == 0) return i;
        }
    }
    return -1;
}

/* Scan from line `from` for matching NEXT */
static int scan_next(program_t *prog, int from) {
    int depth = 1;
    int i;
    for (i = from + 1; i < prog->nlines; i++) {
        char line[MAX_LINE_LEN];
        char *p;
        str_copy(line, prog->lines[i], MAX_LINE_LEN);
        prog_preprocess(line, cmd_get_memvar_store());
        p = skip_ws(line);
        if (line_is_kw(p, "FOR") && (isalpha((unsigned char)*skip_ws(p + 3)) || *skip_ws(p + 3) == '_'))
            depth++;
        else if (line_is_kw(p, "NEXT") && (*skip_ws(p + 4) != '=' && !(skip_ws(p + 4)[0] == ':' && skip_ws(p + 4)[1] == '='))) {
            depth--;
            if (depth == 0) return i;
        }
    }
    return -1;
}

/* Scan for ENDCASE from current position */
static int scan_endcase(program_t *prog, int from) {
    int depth = 1;
    int i;
    for (i = from + 1; i < prog->nlines; i++) {
        char line[MAX_LINE_LEN];
        char *p;
        str_copy(line, prog->lines[i], MAX_LINE_LEN);
        prog_preprocess(line, cmd_get_memvar_store());
        p = skip_ws(line);
        if (line_is_do_kw(p, "CASE"))
            depth++;
        else if (line_is_kw(p, "ENDCASE")) {
            depth--;
            if (depth == 0) return i;
        }
    }
    return -1;
}

static int eval_logical(expr_ctx_t *ctx, const char *expr, int *result) {
    value_t res;
    if (ast_eval_dynamic(expr, ctx, &res) != 0) {
        if (ctx->error) prog_error(expr_error_code(ctx->error), ctx->error);
        return -1;
    }
    *result = (res.type == VAL_LOGIC && res.logic);
    return 0;
}

static int eval_ast_logical(expr_ctx_t *ctx, ast_node_t *ast, int *result) {
    value_t res;
    if (ast_eval(ast, ctx, &res) != 0) {
        if (ctx->error) prog_error(expr_error_code(ctx->error), ctx->error);
        return -1;
    }
    *result = (res.type == VAL_LOGIC && res.logic);
    return 0;
}

static int eval_dynamic_logical(expr_ctx_t *ctx, const char *expr, int *result) {
    value_t res;
    if (ast_eval_dynamic(expr, ctx, &res) != 0) {
        if (ctx->error) prog_error(expr_error_code(ctx->error), ctx->error);
        return -1;
    }
    *result = (res.type == VAL_LOGIC && res.logic);
    return 0;
}

static int scan_clause_matches(clause_t *c, dbf_t *db, int *stop_scan);

static int scan_record_matches(loop_entry_t *loop, dbf_t *db, int *stop_scan) {
    return scan_clause_matches(&loop->scan_clause, db, stop_scan);
}

/* The record in db passes SET DELETED, SET FILTER and c's FOR (1), or not (0);
 * c's WHILE failing ends the scan (*stop_scan); an error is -1. */
static int scan_clause_matches(clause_t *c, dbf_t *db, int *stop_scan) {
    expr_ctx_t *ctx = cmd_get_expr_ctx();
    int ok;

    *stop_scan = 0;

    if (db->record_buf[0] == '*' && ctx->opts->deleted) return 0;

    if (area_get_current()->filter_block) {
        value_t b, res;
        b = val_nil();
        b.type = VAL_BLOCK;
        b.block = area_get_current()->filter_block;
        if (ast_eval_block(ctx, &b, NULL, 0, &res) != 0) {
            if (ctx->error) prog_error(expr_error_code(ctx->error), ctx->error);
            return -1;
        }
        if (!(res.type == VAL_LOGIC && res.logic)) return 0;
    } else if (area_get_current()->filter_cond[0]) {
        if (area_get_current()->filter_ast) {
            if (eval_ast_logical(ctx, area_get_current()->filter_ast, &ok) < 0) return -1;
        } else {
            if (eval_dynamic_logical(ctx, area_get_current()->filter_cond, &ok) < 0) return -1;
        }
        if (!ok) return 0;
    }

    if (c->while_ast) {
        if (eval_ast_logical(ctx, c->while_ast, &ok) < 0) return -1;
        if (!ok) { *stop_scan = 1; return 0; }
    } else if (c->while_cond[0]) {
        if (eval_dynamic_logical(ctx, c->while_cond, &ok) < 0) return -1;
        if (!ok) { *stop_scan = 1; return 0; }
    }

    if (c->for_ast) {
        if (eval_ast_logical(ctx, c->for_ast, &ok) < 0) return -1;
        if (!ok) return 0;
    } else if (c->for_cond[0]) {
        if (eval_dynamic_logical(ctx, c->for_cond, &ok) < 0) return -1;
        if (!ok) return 0;
    }

    return 1;
}

/* Scan for ENDSCAN from current position */
static int scan_endscan(program_t *prog, int from) {
    int depth = 1;
    int i;
    for (i = from + 1; i < prog->nlines; i++) {
        char line[MAX_LINE_LEN];
        char *p;
        str_copy(line, prog->lines[i], MAX_LINE_LEN);
        prog_preprocess(line, cmd_get_memvar_store());
        p = skip_ws(line);
        if (line_is_kw(p, "SCAN"))
            depth++;
        else if (line_is_kw(p, "ENDSCAN")) {
            depth--;
            if (depth == 0) return i;
        }
    }
    return -1;
}

/* ---- Scan forward for RECOVER or END SEQUENCE ----
   kind: 0=find either RECOVER or END SEQUENCE, 1=find only END SEQUENCE */
static int scan_sequence_end(program_t *prog, int from, int kind) {
    int depth = 1;
    int i;
    for (i = from + 1; i < prog->nlines; i++) {
        char line[MAX_LINE_LEN];
        char *p;
        str_copy(line, prog->lines[i], MAX_LINE_LEN);
        prog_preprocess(line, cmd_get_memvar_store());
        p = skip_ws(line);
        if (line_is_kw(p, "BEGIN") && str_imatch(skip_ws(p + 5), "SEQUENCE"))
            depth++;
        else if (line_is_kw(p, "END") && (*skip_ws(p + 3) == '\0' || str_imatch(skip_ws(p + 3), "SEQUENCE"))) {
            depth--;
            if (depth == 0) return i;
        } else if (kind == 0 && depth == 1 && line_is_kw(p, "RECOVER")) {
            return i;
        }
    }
    return -1;
}

void prog_begin_sequence(void) {
    if (seq_depth >= seq_cap) {   /* it grows (8 were allowed; the ninth's
                                     * error went to the eighth as a BREAK) */
        int ncap = seq_cap ? seq_cap * 2 : 8;
        sequence_frame_t *p = realloc(seq_stack, (size_t)ncap * sizeof *p);
        if (!p) {
            prog_error(ERR_OUT_OF_MEMORY, "Insufficient memory");
            return;
        }
        seq_stack = p;
        seq_cap = ncap;
    }
    seq_stack[seq_depth].pc = state.pc;
    seq_stack[seq_depth].call_depth = state.call_depth;
    seq_stack[seq_depth].loop_depth = state.loop_depth;
    seq_stack[seq_depth].if_depth = if_depth;
    seq_stack[seq_depth].case_depth = case_depth;
    seq_stack[seq_depth].prog = state.current_prog;
    seq_depth++;
    state.pc++;
}

void prog_end_sequence(void) {
    if (seq_depth > 0)
        seq_depth--;
    state.pc++;
}

void prog_recover(void) {
    /* During normal flow (no error), skip to END SEQUENCE */
    if (!state.current_prog) { state.pc++; return; }
    int target = scan_sequence_end(state.current_prog, state.pc, 1);
    if (target >= 0)
        state.pc = target + 1;
    else
        state.pc++;
    if (seq_depth > 0)
        seq_depth--;
}

/* The innermost sequence left: calls and loops unwound to where it began,
 * RECOVER USING's variable given the BREAK value; returns the line of its
 * RECOVER or END SEQUENCE (the BEGIN SEQUENCE line when neither is found) */
static int seq_unwind(void) {
    sequence_frame_t *f = &seq_stack[--seq_depth];
    int target;

    while (state.call_depth > f->call_depth)
        state.call_depth--;
    state.loop_depth = f->loop_depth;
    /* and the IFs and DO CASEs it began in (a BREAK from inside an IF
     * left one counted each time) */
    if_depth = f->if_depth;
    if_skip = 0;
    case_unwind(f->case_depth);
    state.current_prog = f->prog;
    cmd_get_memvar_store()->current_depth = state.call_depth;
    cmd_get_memvar_store()->live_max = state.call_depth;

    target = scan_sequence_end(f->prog, f->pc, 0);
    if (target >= 0) {
        char line[MAX_LINE_LEN];
        const char *p;
        str_copy(line, f->prog->lines[target], MAX_LINE_LEN);
        prog_preprocess(line, cmd_get_memvar_store());
        p = skip_ws(line);
        if (line_is_kw(p, "RECOVER") && line_is_kw(skip_ws(p + 7), "USING")) {
            char name[MEMVAR_NAMELEN];
            int i = 0;
            p = skip_ws(skip_ws(p + 7) + 5);
            while ((isalnum((unsigned char)*p) || *p == '_') && i < MEMVAR_NAMELEN - 1)
                name[i++] = *p++;
            name[i] = '\0';
            memvar_set(cmd_get_memvar_store(), name, &break_value);
        }
    }
    prog_break_landed();
    return target >= 0 ? target : f->pc;
}

/* A BREAK whose sequence is a caller's, past a function an expression
 * called: the function ends here, and its call fails with the BREAK
 * (prog_udf_call), for the caller's statement to take.  1 when so. */
static int break_to_caller(void) {
    if (!udf_active || seq_stack[seq_depth - 1].call_depth >= udf_depth) return 0;
    while (state.call_depth >= udf_depth) pop_frame();
    state.running = 0;
    return 1;
}

void prog_break(void) {
    if (seq_depth <= 0) {
        prog_break_landed();
        prog_error(ERR_SYNTAX, "BREAK without BEGIN SEQUENCE");
        return;
    }
    if (break_to_caller()) return;
    state.pc = seq_unwind() + 1;   /* the line after RECOVER or END SEQUENCE */
}

/* ---- Save PRIVATE variables ---- */
/* 0, or -1 with the error told when the frame holds no more: the
 * variable is then left as it is, not lost (it was released unsaved) */
static int save_private(call_frame_t *frame, const char *name) {
    memvar_store_t *store = cmd_get_memvar_store();
    value_t val;
    int i;

    char uname[MEMVAR_NAMELEN];
    hidden_var_t *h;

    /* Check if already saved */
    for (i = 0; i < frame->private_count; i++) {
        if (str_icmp(prog_hidden(frame->hidden_base + i)->name, name) == 0)
            return 0;
    }
    str_copy(uname, name, MEMVAR_NAMELEN);
    str_upper(uname);
    if ((i = prog_hide(uname)) < 0) return -1;
    h = prog_hidden(i);
    if (memvar_find(store, name, &val) == 0) {
        h->val = val;
        h->valid = 1;
        if (memvar_get_meta(store, name, &h->meta) != 0) h->meta.born = 0;
    }
    frame->private_count++;
    return 0;
}

/* ---- Restore PRIVATE variables on RETURN ---- */
static void restore_privates(call_frame_t *frame) {
    memvar_store_t *store = cmd_get_memvar_store();
    int i;

    for (i = 0; i < frame->private_count; i++) {
        hidden_var_t *h = prog_hidden(frame->hidden_base + i);
        if (h->valid) {
            memvar_set(store, h->name, &h->val);
            if (h->meta.born) memvar_put_meta(store, h->name, &h->meta);
        } else {
            memvar_release(store, h->name);
        }
    }
    prog_hidden_cut(frame->hidden_base);
    frame->private_count = 0;
}

/* ---- Push call frame ---- */
static int push_frame(program_t *new_prog, int start_line) {
    call_frame_t *frame;

    /* an ON ERROR routine, and what it calls, have a few frames past
     * the limit, so the error that reached it can be handled */
    if (state.call_depth >= MAX_CALL_DEPTH + (error_state.in_handler ? 8 : 0)) {
        prog_error(ERR_STACK_OVERFLOW, "Call stack overflow");
        return -1;
    }
    if (!frame_room(state.call_depth)) return -1;

    frame = state.call_stack[state.call_depth];
    /* The frame is 9KB (with_args, the names); zeroing it on every call
     * was a third of the memset time on majesty's import. Readers walk the
     * value arrays up to private_count / with_argc and test the first byte
     * of the name arrays, so those are what a fresh frame needs. */
    frame->hidden_base = prog_hidden_top();
    frame->private_count = 0;
    frame->with_argc = 0;
    frame->nstatics = 0;
    memset(frame->with_ref_names, 0, sizeof(frame->with_ref_names));
    memset(frame->param_names, 0, sizeof(frame->param_names));
    frame->caller_prog = state.current_prog;
    frame->caller_line = state.pc;
    frame->prog = new_prog;
    frame->return_line = start_line;
    frame->decl_line = -1;
    if (new_prog && start_line > 0 && start_line <= new_prog->nlines) {
        const char *h = skip_ws(new_prog->lines[start_line - 1]);
        if (line_is_kw(h, "FUNCTION") || line_is_kw(h, "PROCEDURE"))
            frame->decl_line = start_line - 1;
    }

    frame->if_skip = if_skip;
    frame->if_depth = if_depth;
    free(frame->if_done);   /* one a BREAK left behind */
    frame->if_done = NULL;
    if (if_depth > 0 && (frame->if_done = malloc((size_t)if_depth * sizeof(int))) != NULL)
        memcpy(frame->if_done, if_done, (size_t)if_depth * sizeof(int));
    frame->case_active = case_active;
    frame->case_done = case_done;
    frame->case_skip = case_skip;
    frame->case_depth = case_depth;
    frame->loop_depth = state.loop_depth;

    if_skip = 0;
    if_depth = 0;
    memset(if_done, 0, sizeof(if_done));
    case_reset();
    /* Do not reset loop_depth — callee loops push on top of the caller's slots */

    state.call_depth++;
    state.current_prog = new_prog;
    state.pc = start_line;

    /* Update memvar scope depth so new variables are tagged to this frame */
    cmd_get_memvar_store()->current_depth = state.call_depth;
    if (cmd_get_memvar_store()->live_max < state.call_depth) cmd_get_memvar_store()->live_max = state.call_depth;

    return 0;
}

/* ---- Pop call frame ---- */

static int static_entry(program_t *prog, int line, const char *name) {
    int i;
    for (i = 0; i < nstatics; i++)
        if (statics[i].prog == prog && statics[i].line == line && strcmp(statics[i].name, name) == 0)
            return i;
    if (nstatics == statics_cap) {
        int ncap = statics_cap ? statics_cap * 2 : 64;
        static_entry_t *t = realloc(statics, (size_t)ncap * sizeof *t);
        if (!t) return -1;
        statics = t;
        statics_cap = ncap;
    }
    statics[nstatics].prog = prog;
    statics[nstatics].line = line;
    str_copy(statics[nstatics].name, name, MEMVAR_NAMELEN);
    statics[nstatics].init = 0;
    statics[nstatics].val = val_nil();
    return nstatics++;
}

static void pop_frame(void) {
    call_frame_t *frame;
    memvar_store_t *store = cmd_get_memvar_store();

    if (state.call_depth <= 0) return;

    state.call_depth--;
    frame = state.call_stack[state.call_depth];

    /* Snapshot by-reference parameter values before restore clobbers them */
    value_t ref_vals[MAX_FUNC_ARGS];
    int i;
    for (i = 0; i < frame->with_argc; i++) {
        if (frame->with_ref_names[i][0] && frame->param_names[i][0]) {
            memvar_find(store, frame->param_names[i], &ref_vals[i]);
        }
    }

    /* STATICs keep what this call made of them */
    for (i = 0; i < frame->nstatics; i++)
        memvar_find(store, statics[frame->statics[i]].name, &statics[frame->statics[i]].val);

    /* The frame's LOCALs go first, so a PRIVATE restore below lands on
     * the variable it shadowed, not on the LOCAL */
    memvar_release_locals(store, store->current_depth);

    /* What the frame made without declaring it goes, as dBASE and
     * Clipper release it (a PRIVATE's earlier value comes back below) */
    memvar_release_made(store, store->current_depth, 0);

    /* Restore memvar scope depth to caller's level, then the PRIVATEs'
     * values there: a variable the restore makes again is the caller's */
    store->current_depth = state.call_depth;
    store->live_max = state.call_depth;
    restore_privates(frame);

    /* Write back by-reference parameters to caller's variables */
    for (i = 0; i < frame->with_argc; i++) {
        if (frame->with_ref_names[i][0] && frame->param_names[i][0]) {
            memvar_set(store, frame->with_ref_names[i], &ref_vals[i]);
        }
    }

    if_skip = frame->if_skip;
    if_depth = frame->if_depth;
    if (frame->if_done) {
        memcpy(if_done, frame->if_done, (size_t)if_depth * sizeof(int));
        free(frame->if_done);
        frame->if_done = NULL;
    }
    case_active = frame->case_active;
    case_done = frame->case_done;
    case_skip = frame->case_skip;
    case_depth = frame->case_depth;
    state.loop_depth = frame->loop_depth;

    if (frame->caller_prog) {
        state.current_prog = frame->caller_prog;
        state.pc = frame->caller_line + 1;
    } else {
        /* Return to interactive mode */
        state.current_prog = NULL;
        state.running = 0;
    }

    /* If the program we returned from was the top-level DO and no caller,
       free it (but not the shared procedure library) */
    if (state.call_depth == 0 && !frame->caller_prog) {
        if (frame->prog != procedure_file)
            prog_free(frame->prog);
    }

    /* Synchronous call: stop prog_run when we return to the target depth */
    if (sync_call_active && state.call_depth <= sync_call_depth) {
        state.running = 0;
    }
}

/* ---- Execute program lines ---- */
/* ---- Line kinds: the control-flow tests prog_run makes on every line ---- */
enum { LK_UNKNOWN = 0, LK_OTHER, LK_COMMENT, LK_EMPTY, LK_PROC, LK_IF, LK_ENDIF, LK_ELSE,
       LK_TEXT, LK_DOCASE, LK_CASE, LK_OTHERWISE, LK_ENDCASE, LK_ELSEIF };

/* Classify the preprocessed text of a line with the very tests prog_run used
 * to run on each execution. */
static int line_kind_of(const char *p) {
    if (*p == '*' || str_imatch(p, "NOTE")) return LK_COMMENT;
    if (*p == '\0') return LK_EMPTY;
    if (line_is_kw(p, "PROCEDURE") || line_is_kw(p, "FUNCTION")) return LK_PROC;
    if (line_is_kw(p, "IF")) return LK_IF;
    if (line_is_kw(p, "ENDIF")) return LK_ENDIF;
    if (line_is_kw(p, "ELSE")) return LK_ELSE;
    if (line_is_kw(p, "ELSEIF")) return LK_ELSEIF;
    if (str_imatch(p, "TEXT")) return LK_TEXT;
    if (line_is_do_kw(p, "CASE")) return LK_DOCASE;
    if (line_is_kw(p, "CASE")) return LK_CASE;
    if (line_is_kw(p, "OTHERWISE")) return LK_OTHERWISE;
    if (line_is_kw(p, "ENDCASE")) return LK_ENDCASE;
    return LK_OTHER;
}

/* The kind of line `pc` of `prog`, whose preprocessed text starts at `p`.
 * Cached per line unless the raw line holds a macro character. */
static int prog_line_kind(program_t *prog, int pc, const char *p) {
    if (strchr(prog->lines[pc], '&')) return line_kind_of(p);
    if (!prog->kind) {
        prog->kind = calloc((size_t)prog->nlines + 1, 1);
        if (!prog->kind) return line_kind_of(p);
    }
    if (prog->kind[pc] == LK_UNKNOWN) prog->kind[pc] = (unsigned char)line_kind_of(p);
    return prog->kind[pc];
}

static void prog_run(void) {
    int run_slot = state.call_depth;
    char *line;
    char *prev;
    char name_buf[MEMVAR_NAMELEN];
    char *line2;

    if (run_slot < 0) run_slot = 0;
    if (!depth_room(run_slot)) return;   /* told */
    line = depth_slots[run_slot]->line;
    prev = depth_slots[run_slot]->prev;
    line2 = depth_slots[run_slot]->line2;

    state.running = 1;

    for (;;) {
    while (state.running && !cancel_pending && state.current_prog && state.pc < state.current_prog->nlines) {
        char *p;
        int quit;

        str_copy(line, state.current_prog->lines[state.pc], MAX_LINE_LEN);

        /* Preprocess: comments and macro substitution */
        /* both things preprocessing does start with '&': a macro-free line is its own executable text */
        if (strchr(line, '&'))
            prog_preprocess(line, cmd_get_memvar_store());

        p = skip_ws(line);
        {
            int lk = prog_line_kind(state.current_prog, state.pc, p);

        /* SET ESCAPE: check for Esc keypress */
        if (prog_check_keys()) break;

        /* SET ECHO: show command line during program execution */
        if (cmd_get_echo() && *p != '\0' && *p != '*')
            printf("[%s:%d] %s\n", state.current_prog->filename, prog_srcline(state.current_prog, state.pc), p);

        /* Full-line comment: * or NOTE */
        if (lk == LK_COMMENT) {
            state.pc++;
            continue;
        }

        /* Empty line after preprocessing */
        if (lk == LK_EMPTY) {
            state.pc++;
            continue;
        }

        /* Skip PROCEDURE/FUNCTION definitions during normal execution.
           Exception: if this is the first executable line in the file
           (Clipper convention — first PROCEDURE is the entry point),
           just skip the declaration line and execute the body. */
        if (lk == LK_PROC) {
            /* an INIT or EXIT PROCEDURE is never the entry point */
            if (state.call_depth == 0 && !prog_routine_kind(header_name(p, name_buf))) {
                /* Check if all prior lines only declare (an INIT or EXIT
                 * PROCEDURE's body among them is not the program's) */
                int all_comments = 1, in_init_exit = 0;
                int j;
                for (j = 0; j < state.pc; j++) {
                    char *pp;
                    str_copy(prev, state.current_prog->lines[j], MAX_LINE_LEN);
                    pp = skip_ws(prev);
                    if (line_is_kw(pp, "PROCEDURE") || line_is_kw(pp, "FUNCTION")) {
                        in_init_exit = prog_routine_kind(header_name(pp, name_buf)) != 0;
                        if (!in_init_exit) { all_comments = 0; break; }
                        continue;
                    }
                    if (!in_init_exit && !prog_is_declaration(pp)) {
                        all_comments = 0;
                        break;
                    }
                }
                if (all_comments) {
                    /* Entry point — skip PROCEDURE line, execute body */
                    state.pc++;
                    continue;
                }
            }
            /* Skip to next PROCEDURE/FUNCTION or end of file */
            int i;
            for (i = state.pc + 1; i < state.current_prog->nlines; i++) {
                char *lp;
                str_copy(line2, state.current_prog->lines[i], MAX_LINE_LEN);
                prog_preprocess(line2, cmd_get_memvar_store());
                lp = skip_ws(line2);
                if (line_is_kw(lp, "PROCEDURE") || line_is_kw(lp, "FUNCTION"))
                    break;
            }
            /* If we hit another PROCEDURE, stop there.
               If we hit end of file, we're done. */
            if (i >= state.current_prog->nlines) {
                /* End of program */
                if (state.call_depth > 0)
                    pop_frame();
                else {
                    state.running = 0;
                }
                continue;
            }
            state.pc = i;
            continue;
        }

        /* Handle IF/ELSE/ENDIF/DO CASE/CASE/OTHERWISE/ENDCASE skip mode */
        if (if_skip > 0) {
            /* Counting nesting while skipping */
            if (lk == LK_IF) {
                if_skip++;
            } else if (lk == LK_ENDIF) {
                if_skip--;
                if (if_skip == 0) {
                    /* We've found matching ENDIF */
                    if (if_depth > 0) if_depth--;
                }
            } else if (if_skip == 1 && lk == LK_ELSEIF) {
                /* Clipper's ELSEIF at our level: tried when no branch has
                 * run (the interpreter did not know it) */
                if (if_depth > 0 && !if_done[if_depth - 1]) {
                    value_t val;
                    int failed = ast_eval_dynamic(skip_ws(p + 6), cmd_get_expr_ctx(), &val) != 0;
                    if (failed || val.type != VAL_LOGIC) {
                        int how = cond_failed(failed ? NULL : &val);
                        if (how == COND_MOVED) { state.pc++; continue; }
                        val = val_logic(how == COND_ON);   /* on Ignore, the rest of the IF passed over */
                        if (how == COND_SKIP) if_done[if_depth - 1] = 1;
                    }
                    if (val.logic) {
                        if_skip = 0;
                        if_done[if_depth - 1] = 1;
                    }
                }
            } else if (if_skip == 1 && lk == LK_ELSE) {
                /* At our nesting level, found ELSE */
                if (if_depth > 0 && !if_done[if_depth - 1]) {
                    if_skip = 0; /* start executing ELSE branch */
                    if_done[if_depth - 1] = 1;
                }
            } else if (lk == LK_TEXT) {
                /* Skip TEXT...ENDTEXT block */
                state.pc++;
                while (state.pc < state.current_prog->nlines) {
                    char *tp = skip_ws(state.current_prog->lines[state.pc]);
                    if (str_imatch(tp, "ENDTEXT")) break;
                    state.pc++;
                }
            }
            state.pc++;
            continue;
        }

        if (case_skip) {
            /* Inside DO CASE, skipping to next CASE/OTHERWISE/ENDCASE */
            if (lk == LK_DOCASE) {
                /* nested DO CASE - skip the whole thing */
                int target = scan_endcase(state.current_prog, state.pc);
                if (target >= 0) {
                    state.pc = target + 1;
                    continue;
                }
            } else if (lk == LK_TEXT) {
                /* Skip TEXT...ENDTEXT block */
                state.pc++;
                while (state.pc < state.current_prog->nlines) {
                    char *tp = skip_ws(state.current_prog->lines[state.pc]);
                    if (str_imatch(tp, "ENDTEXT")) break;
                    state.pc++;
                }
                state.pc++;
                continue;
            } else if (lk == LK_CASE) {
                if (!case_done)
                    case_try(skip_ws(p + 4));   /* an error in it was passed over as .F. */
                else
                    state.pc++;
                continue;
            } else if (lk == LK_OTHERWISE) {
                if (!case_done) {
                    case_skip = 0;
                    case_done = 1;
                }
                state.pc++;
                continue;
            } else if (lk == LK_ENDCASE) {
                case_end();
                state.pc++;
                continue;
            }
            state.pc++;
            continue;
        }

        /* Normal execution */
        }
        quit = prog_execute_line(line);
        if (quit) {   /* QUIT: dBASE III leaves, from a program as from the prompt */
            state.running = 0;
            quit_asked = 1;
            return;
        }

        /* If prog_execute_line didn't change PC (control flow commands set it),
           advance to next line. For normal commands, we need to advance. */
        /* Control flow commands will set state.pc themselves, but normal
           commands return and we need to advance. We handle this by noting
           that control flow commands set state.pc, and we only advance here
           if the line was a normal command. Actually, let's just always
           let the control flow code manage PC and advance for non-control. */
    }

    /* End of program - pop frame if needed */
    if (state.running && state.current_prog &&
        state.pc >= state.current_prog->nlines) {
        if (state.call_depth > 0) {
            pop_frame();
            if (state.running && state.current_prog)
                continue; /* continue with caller (was recursive tail call) */
        } else {
            state.running = 0;
            if (state.current_prog) {
                /* Don't free the procedure library — it's shared */
                if (state.current_prog != procedure_file)
                    prog_free(state.current_prog);
                state.current_prog = NULL;
            }
        }
    }
    break;
    } /* for (;;) */
}

/* ---- DO command: DO <file> or DO WHILE <cond> ---- */
/* A program run from the prompt: its top level's LOCALs (the entry
 * procedure's, a main program's) go when it ends, as a frame's do */
static unsigned top_run_mark;   /* born_serial when the prompt's DO began */

/* A run from the prompt has ended, or stopped: a Cancel answered to an
 * error is carried out, and unless it is suspended (RESUME goes on with
 * them) the variables the program made go, as dBASE releases them --
 * PUBLICs, and what the prompt made before, stay */
static void prog_run_end(void) {
    memvar_store_t *store = cmd_get_memvar_store();
    prog_cancel_pending();
    if (suspended.valid) return;
    memvar_release_made(store, 0, top_run_mark);
    memvar_release_locals(store, 0);
}

static void prog_run_top(void) {
    top_run_mark = cmd_get_memvar_store()->born_serial;
    prog_run();
    prog_run_end();
}

/* A DO that failed, its error reported (no such file; the call stack
 * full): the program goes on past it.  It stayed on the line, and on
 * Ignore raised the error again, without end. */
static void do_failed(void) {
    if (state.running) state.pc++;
}

int prog_quit_asked(void) {
    return quit_asked;
}

void prog_do(const char *arg) {
    const char *p = skip_ws(arg);

    if (str_imatch(p, "WHILE")) {
        /* DO WHILE <condition> */
        char *cond = skip_ws(p + 5);
        value_t val;
        expr_ctx_t *ctx = cmd_get_expr_ctx();
        const char *ast_err;
        ast_node_t *cond_ast;
        int failed;

        if (!state.running) {
            printf("DO WHILE not allowed in interactive mode.\n");
            return;
        }

        if (!cmd_expr_whole(cond)) {   /* DO WHILE x > 5 6 */
            prog_error(ERR_SYNTAX, "Syntax error");
            state.pc++;
            return;
        }

        /* Compile condition to AST (skip caching for macro expressions) */
        cond_ast = NULL;
        if (!strchr(cond, '&'))
            cond_ast = ast_compile(cond, cmd_get_memvar_store(), &ast_err);

        /* Evaluate condition (use AST if available) */
        failed = (cond_ast ? ast_eval(cond_ast, ctx, &val) : ast_eval_dynamic(cond, ctx, &val)) != 0;
        if (failed || val.type != VAL_LOGIC) {
            /* dBASE III: the DO WHILE has done nothing, its lines run
             * once, and its ENDDO is error 96 (a loop of type 3 says so) */
            int how = cond_failed(failed ? NULL : &val);
            ast_free(cond_ast);
            if (how == COND_MOVED) {
                state.pc++;
                return;
            }
            if (!loop_room(state.loop_depth)) return;
            (*state.loop_stack[state.loop_depth]).start_line = state.pc;
            (*state.loop_stack[state.loop_depth]).type = 3;
            (*state.loop_stack[state.loop_depth]).condition[0] = '\0';
            (*state.loop_stack[state.loop_depth]).condition_ast = NULL;
            (*state.loop_stack[state.loop_depth]).if_depth_at_entry = if_depth;
            (*state.loop_stack[state.loop_depth]).case_depth_at_entry = case_depth;
            state.loop_depth++;
            state.pc++;
            return;
        }

        if (val.type == VAL_LOGIC && val.logic) {
            /* Push loop entry */
            if (!loop_room(state.loop_depth)) {
                ast_free(cond_ast);
                return;
            }
            (*state.loop_stack[state.loop_depth]).start_line = state.pc;
            (*state.loop_stack[state.loop_depth]).type = 0; /* DO WHILE */
            str_copy((*state.loop_stack[state.loop_depth]).condition, cond,
                     sizeof((*state.loop_stack[state.loop_depth]).condition));
            (*state.loop_stack[state.loop_depth]).condition_ast = cond_ast;
            (*state.loop_stack[state.loop_depth]).if_depth_at_entry = if_depth;
            (*state.loop_stack[state.loop_depth]).case_depth_at_entry = case_depth;
            state.loop_depth++;
            state.pc++;
        } else {
            /* Skip to matching ENDDO */
            int target = scan_enddo(state.current_prog, state.pc);
            ast_free(cond_ast);
            if (target < 0) {
                printf("ENDDO not found.\n");
                state.pc++;
                return;
            }
            state.pc = target + 1;
        }
        return;
    }

    if (str_imatch(p, "CASE")) {
        /* DO CASE */
        prog_do_case();
        return;
    }

    /* DO <file> or DO <procedure> [IN <file>] [WITH arg1, arg2, ...] */
    {
        char name[64];
        char in_file[64];
        int i = 0;
        program_t *prog;
        int proc_line;
        value_t with_args[MAX_FUNC_ARGS];
        int with_argc = 0;

        while (*p && *p != ' ' && *p != '\t' && i < 63)
            name[i++] = *p++;
        name[i] = '\0';

        /* Parse optional IN clause */
        p = skip_ws(p);
        in_file[0] = '\0';
        if (str_imatch(p, "IN")) {
            int j = 0;
            p = skip_ws(p + 2);
            while (*p && *p != ' ' && *p != '\t' && j < 63)
                in_file[j++] = *p++;
            in_file[j] = '\0';
            p = skip_ws(p);
        }

        /* Parse optional WITH clause */
        char ref_names[MAX_FUNC_ARGS][MEMVAR_NAMELEN];
        memset(ref_names, 0, sizeof(ref_names));
        if (str_imatch(p, "WITH")) {
            expr_ctx_t *ctx = cmd_get_expr_ctx();
            p = skip_ws(p + 4);
            while (*p && with_argc < MAX_FUNC_ARGS) {
                value_t val;
                /* Detect simple variable names for pass-by-reference.
                   In dBase III, DO proc WITH varname passes by reference,
                   while DO proc WITH (expr) or literals pass by value. */
                const char *ap = p;
                if ((*ap >= 'A' && *ap <= 'Z') || (*ap >= 'a' && *ap <= 'z') || *ap == '_') {
                    const char *q = ap;
                    while ((*q >= 'A' && *q <= 'Z') || (*q >= 'a' && *q <= 'z') ||
                           (*q >= '0' && *q <= '9') || *q == '_') q++;
                    const char *after = skip_ws(q);
                    if (*after == ',' || *after == '\0') {
                        /* Simple identifier — pass by reference */
                        int len = (int)(q - ap);
                        if (len >= MEMVAR_NAMELEN) len = MEMVAR_NAMELEN - 1;
                        memcpy(ref_names[with_argc], ap, len);
                        ref_names[with_argc][len] = '\0';
                        str_upper(ref_names[with_argc]);
                    }
                }
                if (ast_eval_adv(ctx, &p, &val) != 0) {
                    if (ctx->error) prog_error(expr_error_code(ctx->error), ctx->error);
                    break;
                }
                with_args[with_argc++] = val;
                p = skip_ws(p);
                if (*p == ',') { p++; p = skip_ws(p); }
                else break;
            }
            if (*p && with_argc == MAX_FUNC_ARGS) {   /* more than a call can pass: not cut short */
                prog_error(ERR_SYNTAX, "Too many arguments");
                return;
            }
        }

        /* If IN <file> specified, load that file and search for procedure there first */
        if (in_file[0]) {
            program_t *in_prog = prog_load(in_file);
            if (in_prog) {
                proc_line = find_procedure(in_prog, name);
                if (proc_line >= 0) {
                    if (state.running) {
                        if (push_frame(in_prog, proc_line + 1) < 0) {
                            prog_free(in_prog);
                            do_failed();
                            return;
                        }
                        if (with_argc > 0 && state.call_depth > 0) {
                            call_frame_t *frame = state.call_stack[state.call_depth - 1];
                            frame->with_argc = with_argc;
                            memcpy(frame->with_args, with_args, with_argc * sizeof(value_t));
                            memcpy(frame->with_ref_names, ref_names, sizeof(ref_names));
                        }
                        return;
                    }
                    /* Interactive DO — start execution at the procedure */
                    state.current_prog = in_prog;
                    state.pc = proc_line + 1;
                    state.call_depth = 0;
                    state.loop_depth = 0;
                    if_skip = 0;
                    if_depth = 0;
                    case_reset();
                    if (with_argc > 0) {
                        if (push_frame(in_prog, proc_line + 1) == 0) {
                            call_frame_t *frame = state.call_stack[state.call_depth - 1];
                            frame->with_argc = with_argc;
                            memcpy(frame->with_args, with_args, with_argc * sizeof(value_t));
                            memcpy(frame->with_ref_names, ref_names, sizeof(ref_names));
                            frame->caller_prog = NULL;
                        }
                    }
                    prog_run_top();
                    return;
                }
                prog_free(in_prog);
            }
        }

        /* First check if it's a procedure in the current program */
        if (state.running && state.current_prog) {
            proc_line = find_procedure(state.current_prog, name);
            if (proc_line >= 0) {
                /* Call procedure within same program */
                if (push_frame(state.current_prog, proc_line + 1) < 0) {
                    do_failed();
                    return;
                }
                /* Store WITH args in the new frame */
                if (with_argc > 0 && state.call_depth > 0) {
                    call_frame_t *frame = state.call_stack[state.call_depth - 1];
                    frame->with_argc = with_argc;
                    memcpy(frame->with_args, with_args, with_argc * sizeof(value_t));
                    memcpy(frame->with_ref_names, ref_names, sizeof(ref_names));
                }
                return;
            }
        }

        /* A procedure compiled into this program (xbc/) */
        if (!in_file[0] && do_hook && do_hook(name, with_args, with_argc, ref_names))
            return;

        /* Check SET PROCEDURE TO file */
        if (procedure_file) {
            proc_line = find_procedure(procedure_file, name);
            if (proc_line >= 0) {
                if (state.running) {
                    /* Nested call from within a running program */
                    if (push_frame(procedure_file, proc_line + 1) < 0) {
                        do_failed();
                        return;
                    }
                    if (with_argc > 0 && state.call_depth > 0) {
                        call_frame_t *frame = state.call_stack[state.call_depth - 1];
                        frame->with_argc = with_argc;
                        memcpy(frame->with_args, with_args, with_argc * sizeof(value_t));
                        memcpy(frame->with_ref_names, ref_names, sizeof(ref_names));
                    }
                    return;
                }
                /* Interactive DO — start execution at the procedure */
                state.current_prog = procedure_file;
                state.pc = proc_line + 1;
                state.call_depth = 0;
                state.loop_depth = 0;
                if_skip = 0;
                if_depth = 0;
                case_reset();
                if (with_argc > 0) {
                    if (push_frame(procedure_file, proc_line + 1) == 0) {
                        call_frame_t *frame = state.call_stack[state.call_depth - 1];
                        frame->with_argc = with_argc;
                        memcpy(frame->with_args, with_args, with_argc * sizeof(value_t));
                        memcpy(frame->with_ref_names, ref_names, sizeof(ref_names));
                        frame->caller_prog = NULL;
                    }
                }
                prog_run_top();
                return;
            }
        }

        /* Load external PRG file */
        prog = prog_load(name);
        if (!prog) {
            do_failed();
            return;
        }

        if (state.running) {
            /* Nested DO from within a program */
            if (push_frame(prog, 0) < 0) {
                prog_free(prog);
                do_failed();
                return;
            }
            /* Store WITH args in the new frame */
            if (with_argc > 0 && state.call_depth > 0) {
                call_frame_t *frame = state.call_stack[state.call_depth - 1];
                frame->with_argc = with_argc;
                memcpy(frame->with_args, with_args, with_argc * sizeof(value_t));
                memcpy(frame->with_ref_names, ref_names, sizeof(ref_names));
            }
        } else {
            /* Interactive DO - push a frame so PARAMETERS can find WITH args */
            state.current_prog = prog;
            state.pc = 0;
            state.call_depth = 0;
            state.loop_depth = 0;
            if_skip = 0;
            if_depth = 0;
            case_reset();
            if (with_argc > 0) {
                /* Push a frame at depth 0 for the interactive DO */
                if (push_frame(prog, 0) == 0) {
                    call_frame_t *frame = state.call_stack[state.call_depth - 1];
                    frame->with_argc = with_argc;
                    memcpy(frame->with_args, with_args, with_argc * sizeof(value_t));
                    memcpy(frame->with_ref_names, ref_names, sizeof(ref_names));
                    frame->caller_prog = NULL;
                }
            }
            prog_run_top();
        }
    }
}

/* ---- Synchronous procedure call (safe from command handlers) ---- */
void prog_call_sync(const char *procname) {
    int saved_call_depth = state.call_depth;
    int saved_pc = state.pc;
    program_t *saved_prog = state.current_prog;
    int saved_running = state.running;
    int saved_sync_active = sync_call_active;
    int saved_sync_depth = sync_call_depth;

    sync_call_active = 1;
    sync_call_depth = saved_call_depth;

    prog_do(procname);

    /* If prog_do pushed a frame, run the procedure to completion */
    if (state.call_depth > saved_call_depth && state.running) {
        prog_run();
    }

    /* Restore caller's execution state */
    state.pc = saved_pc;
    state.current_prog = saved_prog;
    state.running = saved_running;
    sync_call_active = saved_sync_active;
    sync_call_depth = saved_sync_depth;
}

/* ---- IF ---- */
/* A condition that failed in IF, CASE or DO WHILE -- a value that is not
 * logical (dBASE III's error 37, Clipper's BASE/1066; it was taken as .F.
 * without a word), or its expression's error -- told, and then as dBASE
 * III goes on: COND_ON when the program goes on past it (an ON ERROR
 * routine took it: the line has done nothing, and the lines after it
 * run), COND_SKIP when Ignore was answered (IF and DO CASE are left
 * whole), COND_MOVED when the error moved the program (Cancel, RETRY,
 * a sequence's RECOVER): the caller steps on, as after any error. */
static int cond_failed(const value_t *v) {
    expr_ctx_t *ctx = cmd_get_expr_ctx();
    int pc0 = state.pc;
    error_state.ignored = 0;
    if (v) prog_error(ERR_NOT_LOGICAL, "Not a Logical expression");
    else if (ctx->error) prog_error(expr_error_code(ctx->error), ctx->error);
    if (!state.running || state.pc != pc0 || break_pending) return COND_MOVED;
    return error_state.ignored ? COND_SKIP : COND_ON;
}

/* A CASE line's condition, the DO CASE not yet decided: true takes its
 * lines, false goes on looking; one that fails (cond_failed) takes them
 * when the program goes on past it, and leaves the DO CASE on Ignore */
static void case_try(const char *cond) {
    value_t val;
    int failed = ast_eval_dynamic(cond, cmd_get_expr_ctx(), &val) != 0;
    if (failed || val.type != VAL_LOGIC) {
        int how = cond_failed(failed ? NULL : &val);
        if (how == COND_SKIP) {   /* to the ENDCASE, which closes it */
            int target = scan_endcase(state.current_prog, state.pc);
            case_skip = 1;
            state.pc = target >= 0 ? target : state.pc + 1;
            return;
        }
        if (how == COND_MOVED) {
            state.pc++;
            return;
        }
        val = val_logic(1);
    }
    if (val.logic) {
        case_done = 1;
        case_skip = 0;
    } else {
        case_skip = 1;
    }
    state.pc++;
}

void prog_if(const char *arg) {
    value_t val;
    expr_ctx_t *ctx = cmd_get_expr_ctx();
    int failed;

    if (!state.running) {
        printf("IF not allowed in interactive mode.\n");
        return;
    }

    failed = ast_eval_dynamic(arg, ctx, &val) != 0;
    if (failed || val.type != VAL_LOGIC) {
        int how = cond_failed(failed ? NULL : &val);
        if (how == COND_SKIP) {   /* the whole IF */
            int target = scan_if(state.current_prog, state.pc, 0);
            state.pc = target >= 0 ? target + 1 : state.pc + 1;
            return;
        }
        if (how == COND_MOVED) {
            state.pc++;
            return;
        }
        val = val_logic(1);   /* COND_ON: on into the IF's lines */
    }

    if_depth++;
    if (if_depth > MAX_IF_DEPTH) {   /* dBASE III's IFs nest as deep as its memory goes */
        int target = scan_if(state.current_prog, state.pc, 0);
        if_depth--;
        prog_error(ERR_INSUFFICIENT_MEMORY, "Insufficient memory");
        state.pc = target >= 0 ? target + 1 : state.pc + 1;   /* ignored: the IF passed over */
        return;
    }

    if (val.type == VAL_LOGIC && val.logic) {
        /* Condition true, execute IF block */
        if_done[if_depth - 1] = 1;
        state.pc++;
    } else {
        /* Condition false, skip to ELSE or ENDIF */
        if_done[if_depth - 1] = 0;
        if_skip = 1;
        state.pc++;
    }
}

/* ---- ELSE ---- */
void prog_else(void) {
    if (!state.running) {
        printf("ELSE without IF.\n");
        return;
    }

    /* We were executing the IF-true block, now skip to ENDIF */
    if_skip = 1;
    /* Mark as done so ELSE branch won't also execute */
    if (if_depth > 0)
        if_done[if_depth - 1] = 1;
    state.pc++;
}

/* ---- ENDIF ---- */
void prog_endif(void) {
    if (!state.running) {
        printf("ENDIF without IF.\n");
        return;
    }

    if (if_depth > 0)
        if_depth--;
    state.pc++;
}

/* ---- DO CASE ---- */
void prog_do_case(void) {
    if (!state.running) {
        printf("DO CASE not allowed in interactive mode.\n");
        return;
    }

    case_depth++;
    case_active = 1;
    case_done = 0;
    case_skip = 1; /* skip until first CASE */
    state.pc++;
}

/* ---- CASE ---- */
void prog_case(const char *arg) {
    if (!state.running) {
        printf("CASE without DO CASE.\n");
        return;
    }
    if (!case_active) {   /* it stayed on the line, forever */
        prog_error(ERR_SYNTAX, "CASE without DO CASE");
        state.pc++;
        return;
    }

    if (case_done) {
        /* A previous CASE was taken, skip to ENDCASE */
        case_skip = 1;
        state.pc++;
        return;
    }

    case_try(arg);
}

/* ---- OTHERWISE ---- */
void prog_otherwise(void) {
    if (!state.running || !case_active) {
        printf("OTHERWISE without DO CASE.\n");
        return;
    }

    if (case_done) {
        case_skip = 1;
    } else {
        case_done = 1;
        case_skip = 0;
    }
    state.pc++;
}

/* ---- ENDCASE ---- */
void prog_endcase(void) {
    if (!state.running) {
        printf("ENDCASE without DO CASE.\n");
        return;
    }

    case_end();
    state.pc++;
}

/* ---- ENDDO ---- */
void prog_enddo(void) {
    expr_ctx_t *ctx;
    value_t val;

    if (!state.running) {
        printf("ENDDO without DO WHILE.\n");
        return;
    }

    /* no DO WHILE to end: dBASE III's error 96 (it was a message the
     * program could not catch, and ENDDO ended a FOR or a SCAN) */
    if (state.loop_depth <= 0 || (*state.loop_stack[state.loop_depth - 1]).type != 0) {
        if (state.loop_depth > 0 && (*state.loop_stack[state.loop_depth - 1]).type == 3)
            state.loop_depth--;   /* the DO WHILE whose condition failed */
        prog_error(ERR_MISMATCHED_DO, "Mismatched DO WHILE and ENDDO");
        state.pc++;
        return;
    }

    /* Re-evaluate condition (use AST if available) */
    ctx = cmd_get_expr_ctx();
    {
        loop_entry_t *loop = &(*state.loop_stack[state.loop_depth - 1]);
        int eval_ok;
        if (loop->condition_ast)
            eval_ok = (ast_eval(loop->condition_ast, ctx, &val) == 0);
        else
            eval_ok = (ast_eval_dynamic(loop->condition, ctx, &val) == 0);

        if (!eval_ok || val.type != VAL_LOGIC) {   /* told, and the loop ends */
            if (cond_failed(eval_ok ? &val : NULL) != COND_MOVED) {
                loop = &(*state.loop_stack[state.loop_depth - 1]);
                ast_free(loop->condition_ast);
                loop->condition_ast = NULL;
                state.loop_depth--;
            }
            state.pc++;
            return;
        }
    }

    if (val.type == VAL_LOGIC && val.logic) {
        /* Loop back to start (line after DO WHILE) */
        state.pc = (*state.loop_stack[state.loop_depth - 1]).start_line + 1;
    } else {
        /* Exit loop — free AST */
        loop_entry_t *loop = &(*state.loop_stack[state.loop_depth - 1]);
        ast_free(loop->condition_ast);
        loop->condition_ast = NULL;
        clause_free_ast(&loop->scan_clause);
        state.loop_depth--;
        state.pc++;
    }
}

/* ---- LOOP ---- */
void prog_loop(void) {
    loop_entry_t *loop;

    if (!state.running || state.loop_depth <= 0) {
        printf("LOOP without DO WHILE/FOR.\n");
        return;
    }

    loop = &(*state.loop_stack[state.loop_depth - 1]);

    /* Unwind IF and DO CASE nesting back to loop entry level */
    if_depth = loop->if_depth_at_entry;
    if_skip = 0;
    case_unwind(loop->case_depth_at_entry);

    if (loop->type == 1) {
        /* FOR loop: jump to the NEXT line so it handles increment/check */
        int target = scan_next(state.current_prog, loop->start_line);
        if (target >= 0) {
            state.pc = target;
        } else {
            printf("NEXT not found.\n");
            state.pc++;
        }
    } else if (loop->type == 2) {
        /* SCAN loop: jump to ENDSCAN */
        int target = scan_endscan(state.current_prog, loop->start_line);
        if (target >= 0) {
            state.pc = target;
        } else {
            printf("ENDSCAN not found.\n");
            state.pc++;
        }
    } else if (loop->type == 3) {
        /* a DO WHILE whose condition failed: to its ENDDO, error 96 */
        int target = scan_enddo(state.current_prog, loop->start_line);
        state.pc = target >= 0 ? target : state.pc + 1;
    } else {
        /* DO WHILE loop: pop and re-evaluate at DO WHILE line */
        state.loop_depth--;
        state.pc = (*state.loop_stack[state.loop_depth]).start_line;
    }
}

/* ---- EXIT (from loop) ---- */
void prog_exit_loop(void) {
    loop_entry_t *loop;
    int target;

    if (!state.running || state.loop_depth <= 0) {
        printf("EXIT without DO WHILE/FOR.\n");
        return;
    }

    loop = &(*state.loop_stack[state.loop_depth - 1]);

    /* Unwind IF and DO CASE nesting back to loop entry level */
    if_depth = loop->if_depth_at_entry;
    if_skip = 0;
    case_unwind(loop->case_depth_at_entry);

    if (loop->type == 1) {
        target = scan_next(state.current_prog, loop->start_line);
    } else if (loop->type == 2) {
        target = scan_endscan(state.current_prog, loop->start_line);
    } else {
        target = scan_enddo(state.current_prog, loop->start_line);
    }

    /* Free ASTs when exiting loop */
    ast_free(loop->condition_ast);
    loop->condition_ast = NULL;
    clause_free_ast(&loop->scan_clause);

    state.loop_depth--;

    if (target >= 0) {
        state.pc = target + 1;
    } else {
        const char *name = "ENDDO";
        if (loop->type == 1) name = "NEXT";
        else if (loop->type == 2) name = "ENDSCAN";
        printf("%s not found.\n", name);
        state.pc++;
    }
}

/* ---- FOR ---- */
/* One of FOR's numbers: the text's value, 0 with the error told if it
 * is not a number */
static int for_number(const char *text, value_t *v) {
    const char *p = text;
    if (ast_eval_adv(cmd_get_expr_ctx(), &p, v) != 0) {
        prog_error(ERR_SYNTAX, cmd_get_expr_ctx()->error ? cmd_get_expr_ctx()->error : "Syntax error");
        return 0;
    }
    if (v->type != VAL_NUM) {
        prog_error(ERR_TYPE_MISMATCH, "FOR requires numeric expressions");
        return 0;
    }
    return 1;
}

/* Whether the counter has passed the end, stepping by step */
static int for_past(double at, double end, double step) {
    return step > 0 ? at > end : step < 0 ? at < end : 0;   /* STEP 0: forever */
}

/* The text of one expression from *pp, which moves past it; 0 if none */
static int for_text(const char **pp, char *out, int size) {
    const char *from = *pp;
    value_t v;
    int n;
    if (ast_eval_adv(cmd_get_expr_ctx(), pp, &v) != 0) return 0;
    n = (int)(*pp - from);
    if (n >= size) n = size - 1;
    memcpy(out, from, (size_t)n);
    out[n] = '\0';
    return 1;
}

int for_begin(for_state_t *f, const char *arg) {
    const char *p = skip_ws(arg);
    value_t start, end, step;
    int i = 0;

    while (is_ident_char(*p) && i < MEMVAR_NAMELEN - 1) f->var[i++] = *p++;
    f->var[i] = '\0';
    p = skip_ws(p);
    if (p[0] == ':' && p[1] == '=') p++;   /* Clipper's FOR i := ... */
    if (!i || *p != '=') {
        prog_error(ERR_SYNTAX, "Syntax error in FOR");
        return -1;
    }
    p = skip_ws(p + 1);
    if (ast_eval_adv(cmd_get_expr_ctx(), &p, &start) != 0) {
        prog_error(ERR_SYNTAX, cmd_get_expr_ctx()->error ? cmd_get_expr_ctx()->error : "Syntax error");
        return -1;
    }
    if (start.type != VAL_NUM) {
        prog_error(ERR_TYPE_MISMATCH, "FOR requires numeric expressions");
        return -1;
    }
    p = skip_ws(p);
    if (!str_imatch(p, "TO")) {
        prog_error(ERR_SYNTAX, "Missing TO in FOR");
        return -1;
    }
    p = skip_ws(p + 2);
    if (!for_text(&p, f->end_text, sizeof f->end_text)) {
        prog_error(ERR_SYNTAX, "Syntax error in FOR");
        return -1;
    }
    f->step_text[0] = '\0';
    p = skip_ws(p);
    if (str_imatch(p, "STEP")) {
        p = skip_ws(p + 4);
        if (!for_text(&p, f->step_text, sizeof f->step_text)) {
            prog_error(ERR_SYNTAX, "Syntax error in FOR");
            return -1;
        }
    }
    /* the counter is a variable given a value, as an assignment gives one */
    start = val_as_variable(&start);
    memvar_set(cmd_get_memvar_store(), f->var, &start);
    if (!for_number(f->end_text, &end)) return -1;
    step = val_num(1.0);
    if (f->step_text[0] && !for_number(f->step_text, &step)) return -1;
    return !for_past(start.num, end.num, step.num);
}

int for_step(for_state_t *f) {
    memvar_store_t *store = cmd_get_memvar_store();
    value_t val, end, step = val_num(1.0);
    if (memvar_find(store, f->var, &val) != 0 || val.type != VAL_NUM) return 0;
    if (f->step_text[0] && !for_number(f->step_text, &step)) return 0;
    /* the step added as + adds it: the counter keeps the more decimals of
     * the two (0 STEP 0.25 is 0.25, not 0) */
    val.num += step.num;
    if (step.ndec > val.ndec) val.ndec = step.ndec;
    val = val_as_variable(&val);
    memvar_set(store, f->var, &val);
    if (!for_number(f->end_text, &end)) return 0;
    return !for_past(val.num, end.num, step.num);
}

void prog_for(const char *arg) {
    for_state_t fs;
    int run;

    if (!state.running) {
        printf("FOR not allowed in interactive mode.\n");
        return;
    }
    /* into a copy: a function the expressions call may run loops of its
     * own in the entry this loop will have */
    run = for_begin(&fs, arg);
    if (run < 0) return;
    if (!run) {
        int target = scan_next(state.current_prog, state.pc);
        if (target < 0) {
            prog_error(ERR_SYNTAX, "NEXT not found");
            return;
        }
        state.pc = target + 1;
        return;
    }
    if (!loop_room(state.loop_depth)) return;
    (*state.loop_stack[state.loop_depth]).forst = fs;
    (*state.loop_stack[state.loop_depth]).start_line = state.pc;
    (*state.loop_stack[state.loop_depth]).type = 1; /* FOR */
    (*state.loop_stack[state.loop_depth]).condition[0] = '\0';
    (*state.loop_stack[state.loop_depth]).if_depth_at_entry = if_depth;
    (*state.loop_stack[state.loop_depth]).case_depth_at_entry = case_depth;
    state.loop_depth++;
    state.pc++;
}

/* ---- NEXT ---- */
void prog_next(void) {
    loop_entry_t *loop;

    if (!state.running || state.loop_depth <= 0) {
        printf("NEXT without FOR.\n");
        if (state.running) state.pc++;
        return;
    }

    loop = &(*state.loop_stack[state.loop_depth - 1]);
    if (loop->type != 1) {
        printf("NEXT without FOR.\n");
        state.pc++;
        return;
    }
    if (for_step(&loop->forst)) {
        state.pc = loop->start_line + 1;
    } else {
        state.loop_depth--;
        state.pc++;
    }
}

/* A SCAN that cannot start goes on after its ENDSCAN.  (It used to leave
 * pc on the SCAN line, which then failed again, forever.) */
static void scan_skip(int pc0) {
    int target;
    if (!state.running || state.pc != pc0)
        return;  /* the error moved on already (BEGIN SEQUENCE) */
    target = scan_endscan(state.current_prog, state.pc);
    state.pc = target >= 0 ? target + 1 : state.pc + 1;
}

/* ---- SCAN [scope] [FOR cond] [WHILE cond] ---- */
void prog_scan(const char *arg) {
    int pc0 = state.pc;
    clause_t c;
    lexer_t l;
    uint32_t start, end;
    dbf_t *db = area_get_current() ? &area_get_current()->db : NULL;

    if (!db || !dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        scan_skip(pc0);
        return;
    }

    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT; /* SCAN default is ALL */
    lexer_init_ext(&l, arg, cmd_get_memvar_store());
    if (parse_clauses(&l, &c) < 0) {
        scan_skip(pc0);
        return;
    }

    /* Compile clause ASTs for scan loop */
    clause_compile(&c, cmd_get_memvar_store());

    clause_default_scope(&c);

    if (scope_bounds(db, &c.scope, &start, &end) < 0) {
        clause_free_ast(&c);
        prog_error(ERR_SYNTAX, "Invalid scope");
        scan_skip(pc0);
        return;
    }

    if (!loop_room(state.loop_depth)) {
        clause_free_ast(&c);
        scan_skip(pc0);
        return;
    }

    {
    loop_entry_t *loop = &(*state.loop_stack[state.loop_depth++]);
    loop->start_line = state.pc;
    loop->type = 2; /* SCAN */
    loop->if_depth_at_entry = if_depth;
    loop->case_depth_at_entry = case_depth;
    loop->scan_clause = c;

    /* Position to start of scan */
    loop->scan_current = rec_cursor_first(&loop->scan_rc, db, &loop->scan_clause.scope);
    if (!loop->scan_current) {
        rec_cursor_done(&loop->scan_rc, db);
        clause_free_ast(&loop->scan_clause);
        state.loop_depth--; /* Exit SCAN */
        {
        int target = scan_endscan(state.current_prog, state.pc);
        if (target >= 0) state.pc = target + 1;
        else state.pc++;
        }
        return;
    }
    dbf_read_record(db, loop->scan_current);

    /* Advance to first matching record */
    while (loop->scan_current) {
        int stop_scan = 0;
        int matched = scan_record_matches(loop, db, &stop_scan);
        if (matched < 0) {
            clause_free_ast(&loop->scan_clause);
            state.loop_depth--;
            {
                int target = scan_endscan(state.current_prog, state.pc);
                if (target >= 0) state.pc = target + 1;
                else state.pc++;
            }
            return;
        }
        if (stop_scan) {
            clause_free_ast(&loop->scan_clause);
            state.loop_depth--; /* Exit SCAN */
            {
            int target = scan_endscan(state.current_prog, state.pc);
            if (target >= 0) state.pc = target + 1;
            else state.pc++;
            }
            return;
        }
        if (matched) break;

        loop->scan_current = rec_cursor_next(&loop->scan_rc, db);
        if (loop->scan_current) dbf_read_record(db, loop->scan_current);
    }

    if (!loop->scan_current) {
        rec_cursor_done(&loop->scan_rc, db);
        clause_free_ast(&loop->scan_clause);
        state.loop_depth--; /* Exit SCAN */
        {
        int target = scan_endscan(state.current_prog, state.pc);
        if (target >= 0) state.pc = target + 1;
        else state.pc++;
        }
    } else {
        state.pc++;
    }
    }
}

/* ---- SCAN for compiled code (xbc/): the same walk, the state the caller's ---- */

/* From s->cur, the first record that matches: 1 there, 0 none (or WHILE
 * failed, or an error), with the clause freed. */
static int prog_scan_seek(prog_scan_t *s) {
    dbf_t *db = &area_get_current()->db;
    while (s->cur) {
        int stop_scan = 0;
        int matched = scan_clause_matches(&s->c, db, &stop_scan);
        if (matched < 0 || stop_scan) break;
        if (matched) return 1;
        s->cur = rec_cursor_next(&s->rc, db);
        if (s->cur) dbf_read_record(db, s->cur);
    }
    if (!s->cur) rec_cursor_done(&s->rc, db);
    prog_scan_close(s);
    return 0;
}

int prog_scan_open(prog_scan_t *s, const char *arg) {
    lexer_t l;
    uint32_t start;
    dbf_t *db = area_get_current() ? &area_get_current()->db : NULL;

    s->open = 0;
    if (!db || !dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return 0;
    }
    clause_init(&s->c);
    s->c.scope.type = SCOPE_ALL_DEFAULT; /* SCAN default is ALL */
    lexer_init_ext(&l, arg, cmd_get_memvar_store());
    if (parse_clauses(&l, &s->c) < 0) return 0;
    clause_compile(&s->c, cmd_get_memvar_store());
    s->open = 1;
    clause_default_scope(&s->c);
    {
        uint32_t end;
        if (scope_bounds(db, &s->c.scope, &start, &end) < 0) {
            prog_scan_close(s);
            prog_error(ERR_SYNTAX, "Invalid scope");
            return 0;
        }
    }
    s->cur = rec_cursor_first(&s->rc, db, &s->c.scope);
    if (!s->cur) {
        rec_cursor_done(&s->rc, db);
        prog_scan_close(s);
        return 0;
    }
    dbf_read_record(db, s->cur);
    return prog_scan_seek(s);
}

int prog_scan_next(prog_scan_t *s) {
    dbf_t *db = area_get_current() ? &area_get_current()->db : NULL;
    if (!s->open) return 0;
    if (!db || !dbf_is_open(db)) {
        prog_scan_close(s);
        return 0;
    }
    s->cur = rec_cursor_next(&s->rc, db);
    if (s->cur) dbf_read_record(db, s->cur);
    return prog_scan_seek(s);
}

void prog_scan_close(prog_scan_t *s) {
    if (s->open) {
        clause_free_ast(&s->c);
        s->open = 0;
    }
}

void prog_endscan(void) {
    if (state.loop_depth == 0 || (*state.loop_stack[state.loop_depth - 1]).type != 2) {
        /* ENDSCAN without SCAN - just advance */
        state.pc++;
        return;
    }

    {
        loop_entry_t *loop = &(*state.loop_stack[state.loop_depth - 1]);
        dbf_t *db = area_get_current() ? &area_get_current()->db : NULL;

        if (!db || !dbf_is_open(db)) {
            clause_free_ast(&loop->scan_clause);
            state.loop_depth--;
            state.pc++;
            return;
        }

        /* Advance to next record: from where the body left the pointer */
        loop->scan_current = rec_cursor_next(&loop->scan_rc, db);
        if (loop->scan_current) dbf_read_record(db, loop->scan_current);

        /* Search for next matching record */
        while (loop->scan_current) {
            int stop_scan = 0;
            int matched = scan_record_matches(loop, db, &stop_scan);
            if (matched < 0) {
                clause_free_ast(&loop->scan_clause);
                state.loop_depth--;
                state.pc++;
                return;
            }
            if (stop_scan) {
                clause_free_ast(&loop->scan_clause);
                state.loop_depth--;
                state.pc++;
                return;
            }
            if (matched) break;

            loop->scan_current = rec_cursor_next(&loop->scan_rc, db);
            if (loop->scan_current) dbf_read_record(db, loop->scan_current);
        }

        if (!loop->scan_current) {
            rec_cursor_done(&loop->scan_rc, db);
            clause_free_ast(&loop->scan_clause);
            state.loop_depth--; /* Exit SCAN */
            state.pc++;
        } else {
            state.pc = loop->start_line + 1; /* Back to first line of body */
        }
    }
}

/* ---- RETURN ---- */
void prog_return(const char *arg) {
    if (!state.running) {
        printf("RETURN not in program.\n");
        return;
    }

    /* RETURN TO MASTER (dBASE III): back to the program DOne from the
     * prompt, past every procedure between ("Variable not found: TO",
     * and on Ignore the procedure went on).  A function's call, which
     * dBASE III has not, is left as RETURN leaves it. */
    if (arg && str_imatch(arg, "TO") && str_imatch(skip_ws(arg + 2), "MASTER") &&
        !*skip_ws(skip_ws(arg + 2) + 6)) {
        int floor = udf_active ? udf_depth : 1;
        while (state.call_depth > floor) pop_frame();
        arg = NULL;   /* and the RETURN below leaves that one */
    }

    /* RETURN <expr> for FUNCTION — evaluate the return value */
    if (arg && *arg) {
        expr_ctx_t *ctx = cmd_get_expr_ctx();
        value_t val;
        if (ast_eval_dynamic(arg, ctx, &val) == 0) {
            udf_return_val = val;
        } else {   /* reported, as any statement's (it was dropped: the value NIL, not a word) */
            udf_return_val = val_nil();
            if (ctx->error) {
                prog_error(expr_error_code(ctx->error), ctx->error);
                ctx->error = NULL;
            }
            if (break_pending) return;   /* a handler's BREAK: the sequence takes it */
            /* the function's call fails with it, said once: the caller's
             * expression goes no further (NIL + 1 a second error, and a
             * third, up a recursion) */
            if (udf_active && state.call_depth <= udf_depth) udf_failed = 1;
        }
    }

    if (state.call_depth > 0) {
        /* If this is a UDF call returning to the UDF entry depth, stop */
        if (udf_active && state.call_depth <= udf_depth) {
            pop_frame();
            state.running = 0;
            return;
        }
        pop_frame();
    } else {
        /* Top-level RETURN = end program */
        state.running = 0;
        if (state.current_prog) {
            if (state.current_prog != procedure_file)
                prog_free(state.current_prog);
            state.current_prog = NULL;
        }
    }
}

/* ---- PROCEDURE ---- */
void prog_procedure(lexer_t *l) {
    (void)l;
    /* During normal execution, skip past procedure body to next PROCEDURE or EOF */
    if (!state.running) {
        printf("PROCEDURE not allowed in interactive mode.\n");
        return;
    }
    /* This is handled in prog_run's main loop */
    state.pc++;
}

/* FUNCTION f(a, b) / PROCEDURE p(a, b): the declared parameters, LOCALs
 * of the call (Clipper), given the arguments in order and NIL past them.
 * -1 when one could not be made (the error told): the line it was bound
 * for is not run, Cancelled or not (it ran, at the dot prompt). */
static int bind_declared_params(call_frame_t *frame) {
    memvar_store_t *store = cmd_get_memvar_store();
    const char *p = skip_ws(frame->prog->lines[frame->decl_line]);
    int i = 0;
    frame->decl_line = -1;
    while (is_ident_char(*p)) p++;                 /* FUNCTION */
    p = skip_ws(p);
    while (is_ident_char(*p)) p++;                 /* its name */
    p = skip_ws(p);
    if (*p != '(') return 0;
    p = skip_ws(p + 1);
    while (is_ident_start(*p)) {   /* those past what a call can pass are NIL */
        char name[MEMVAR_NAMELEN];
        value_t v = i < frame->with_argc && i < MAX_FUNC_ARGS ? val_as_variable(&frame->with_args[i]) : val_nil();
        int j = 0;
        while (is_ident_char(*p) && j < MEMVAR_NAMELEN - 1) name[j++] = *p++;
        name[j] = '\0';
        str_upper(name);
        if (i < MAX_FUNC_ARGS) str_copy(frame->param_names[i], name, MEMVAR_NAMELEN);   /* f(@x) written back */
        if (memvar_set_local(store, name, &v) != 0) return -1;
        i++;
        p = skip_ws(p);
        if (*p != ',') break;
        p = skip_ws(p + 1);
    }
    return 0;
}

/* ---- PARAMETERS ---- */
void prog_parameters(lexer_t *l) {
    memvar_store_t *store = cmd_get_memvar_store();
    call_frame_t *frame = (state.call_depth > 0) ?
        state.call_stack[state.call_depth - 1] : NULL;
    char name[MEMVAR_NAMELEN];
    int param_idx = 0;

    if (!state.running) {
        printf("PARAMETERS not allowed in interactive mode.\n");
        return;
    }

    while (l->current.type == TOK_IDENT) {
        str_copy(name, l->current.text, sizeof(name));
        str_upper(name);

        if (lex_is_reserved(name)) {
            char err[128];
            snprintf(err, sizeof(err), "%s is a reserved keyword", name);
            prog_error(ERR_SYNTAX, err);
            return;
        }
        /* Record param name for by-reference writeback */
        if (frame && param_idx < MAX_FUNC_ARGS)
            str_copy(frame->param_names[param_idx], name, MEMVAR_NAMELEN);
        /* Save current value as PRIVATE */
        if (frame && save_private(frame, name) != 0) return;
        /* Bind from WITH argument if available, otherwise NIL */
        if (frame && param_idx < frame->with_argc) {
            value_t v = val_as_variable(&frame->with_args[param_idx]);
            memvar_set(store, name, &v);
        } else {
            value_t nil = val_nil();
            memvar_set(store, name, &nil);
        }
        param_idx++;

        lex_next(l);
        if (l->current.type == TOK_COMMA) {
            lex_next(l);
        } else {
            break;
        }
    }

    state.pc++;
}

/* ---- PRIVATE ---- */
/* PRIVATE / PUBLIC / LOCAL name [:= value] [, ...]: each name declared as
 * its kind does, then given its value when one follows (Clipper).  kind
 * 'P' PRIVATE, 'U' PUBLIC, 'L' LOCAL.  At the top level (or typed at the
 * prompt) PRIVATE and LOCAL declare nothing, as before; an initializer
 * still assigns. */
static void prog_declare(lexer_t *l, int kind) {
    memvar_store_t *store = cmd_get_memvar_store();
    char name[MEMVAR_NAMELEN];
    int framed = state.running && state.call_depth > 0;
    /* a LOCAL of a running program is one at its top level too (the entry
     * procedure, a main program), released as the run ends */
    int local_ok = state.running;

    while (l->current.type == TOK_IDENT) {
        str_copy(name, l->current.text, sizeof(name));
        str_upper(name);

        if (lex_is_reserved(name)) {
            char err[128];
            snprintf(err, sizeof(err), "%s is a reserved keyword", name);
            prog_error(ERR_SYNTAX, err);
            return;
        }
        if (kind == 'P' && framed) {
            if (save_private(state.call_stack[state.call_depth - 1], name) != 0) return;
            /* Release the current value - create fresh */
            memvar_release(store, name);
        } else if (kind == 'U') {
            value_t existing;
            /* Create variable if it doesn't exist */
            if (memvar_find(store, name, &existing) != 0) {
                /* .F., and PUBLIC clipper .T. in a compiled program -- "to
                 * include CA-Clipper extensions in a program and still allow
                 * the program to run under dBASE III PLUS" (Clipper 5.2) */
                value_t v = val_logic(!val_dbase_widths() && str_icmp(name, "CLIPPER") == 0);
                if (memvar_set(store, name, &v) == 0)
                    memvar_mark_public(store, name);
            }
        } else if (kind == 'L' && local_ok) {
            /* A fresh LOCAL at this depth.  It shadows a PRIVATE or PUBLIC of
             * the name without touching it, and pop_frame releases it; it
             * used to release the outer variable, so a callee saw nothing and
             * the caller's value was gone on return (GitHub issue 113). */
            value_t nil_val = val_nil();
            memvar_set_local(store, name, &nil_val);
        }

        lex_next(l);
        if (kind == 'S') {
            /* STATIC name [:= value]: its storage, initialized the first time
             * only, bound as a LOCAL of this call */
            int si = static_entry(state.current_prog, state.pc, name);
            if (si < 0) {
                prog_error(ERR_INSUFFICIENT_MEMORY, "Insufficient memory");
                return;
            }
            if (l->current.type == TOK_ASSIGN) {
                const char *pp = l->token_start + 2;
                const char *err = NULL;
                ast_node_t *n = ast_compile_adv(&pp, store, &err);
                if (!n) {
                    prog_error(ERR_SYNTAX, err ? err : "Syntax error");
                    return;
                }
                if (!statics[si].init && ast_eval(n, cmd_get_expr_ctx(), &statics[si].val) != 0) {
                    ast_free(n);
                    if (cmd_get_expr_ctx()->error)
                        prog_error(expr_error_code(cmd_get_expr_ctx()->error), cmd_get_expr_ctx()->error);
                    return;
                }
                if (!statics[si].init) statics[si].val = val_as_variable(&statics[si].val);
                ast_free(n);
                lexer_init_ext(l, pp, store);
            }
            statics[si].init = 1;
            if (framed) {
                call_frame_t *f = state.call_stack[state.call_depth - 1];
                memvar_set_local(store, name, &statics[si].val);
                if (f->nstatics == f->statics_cap) {   /* the frame's list grows; frames are kept */
                    int ncap = f->statics_cap ? f->statics_cap * 2 : 16;
                    int *t = realloc(f->statics, (size_t)ncap * sizeof *t);
                    if (!t) {
                        prog_error(ERR_INSUFFICIENT_MEMORY, "Insufficient memory");
                        return;
                    }
                    f->statics = t;
                    f->statics_cap = ncap;
                }
                f->statics[f->nstatics++] = si;
            } else {
                memvar_set(store, name, &statics[si].val);
            }
            if (l->current.type == TOK_COMMA) { lex_next(l); continue; }
            break;
        }
        if (l->current.type == TOK_LBRACKET) {   /* name[d1, d2]: an ARRAY(d1, d2) */
            const char *open = l->token_start, *q = open + 1;
            const char *err = NULL;
            char expr[MAX_LINE_LEN];
            int depth = 1;
            ast_node_t *n;
            value_t v;
            while (*q && depth > 0) {
                if (*q == '[') depth++;
                else if (*q == ']') depth--;
                if (depth > 0) q++;
            }
            if (*q != ']') {
                prog_error(ERR_SYNTAX, "Missing ]");
                return;
            }
            snprintf(expr, sizeof(expr), "ARRAY(%.*s)", (int)(q - open - 1), open + 1);
            n = ast_compile(expr, store, &err);
            if (!n || ast_eval(n, cmd_get_expr_ctx(), &v) != 0) {
                ast_free(n);
                prog_error(ERR_SYNTAX, cmd_get_expr_ctx()->error ? cmd_get_expr_ctx()->error : "Invalid array dimensions");
                return;
            }
            ast_free(n);
            if (kind == 'L' && local_ok) memvar_set_local(store, name, &v);
            else memvar_set(store, name, &v);
            lexer_init_ext(l, q + 1, store);
        }
        if (l->current.type == TOK_ASSIGN) {
            const char *pp = l->token_start + 2;   /* past := */
            const char *err = NULL;
            ast_node_t *n = ast_compile_adv(&pp, store, &err);
            value_t v;
            if (!n) {
                prog_error(ERR_SYNTAX, err ? err : "Syntax error");
                return;
            }
            if (ast_eval(n, cmd_get_expr_ctx(), &v) != 0) {
                ast_free(n);
                if (cmd_get_expr_ctx()->error)
                    prog_error(expr_error_code(cmd_get_expr_ctx()->error), cmd_get_expr_ctx()->error);
                return;
            }
            ast_free(n);
            v = val_as_variable(&v);            /* (as an assignment stores it) */
            if (kind == 'L' && local_ok) memvar_set_local(store, name, &v);
            else memvar_set(store, name, &v);
            lexer_init_ext(l, pp, store);
        }
        if (l->current.type == TOK_COMMA) {
            lex_next(l);
        } else {
            break;
        }
    }
}

void prog_private(lexer_t *l) {
    char pat[MEMVAR_NAMELEN];
    int how = l->current.type == TOK_IDENT && l->token_start ? memvar_parse_all(l->token_start, pat, sizeof pat) : -1;
    if (how >= 0) {
        /* PRIVATE ALL [LIKE | EXCEPT skeleton]: each variable it takes in
         * hidden now, as one named is (dBASE III); at the top level, nothing */
        if (state.running && state.call_depth > 0) {
            memvar_store_t *store = cmd_get_memvar_store();
            static char names[MEMVAR_SLOTS][MEMVAR_NAMELEN];
            int i, n = memvar_names_matching(store, how, pat, names, MEMVAR_SLOTS);
            for (i = 0; i < n; i++) {
                if (save_private(state.call_stack[state.call_depth - 1], names[i]) != 0) break;
                memvar_release(store, names[i]);
            }
        }
        if (state.running) state.pc++;
        return;
    }
    prog_declare(l, 'P');
    if (state.running) state.pc++;
}

/* ---- PUBLIC ---- */
void prog_public(lexer_t *l) {
    prog_declare(l, 'U');
    if (state.running) state.pc++;
}

/* ---- STATIC ---- */
void prog_static(lexer_t *l) {
    prog_declare(l, 'S');
    if (state.running) state.pc++;
}

/* ---- LOCAL ---- */
void prog_local(lexer_t *l) {
    prog_declare(l, 'L');
    if (state.running) state.pc++;
}

/* ---- CANCEL ---- */
void prog_cancel(void) {
    /* Abort all program execution */
    memvar_store_t *store = cmd_get_memvar_store();
    while (state.call_depth > 0) {
        memvar_release_locals(store, state.call_depth);
        memvar_release_made(store, state.call_depth, 0);
        store->current_depth = state.call_depth - 1;
        restore_privates(state.call_stack[state.call_depth - 1]);
        state.call_depth--;
    }
    store->current_depth = 0;
    store->live_max = 0;
    state.running = 0;
    state.loop_depth = 0;
    if_skip = 0;
    if_depth = 0;
    case_reset();
    if (state.current_prog) {
        prog_free(state.current_prog);
        state.current_prog = NULL;
    }
    printf("Do cancelled\n");   /* dBASE III's words */
}

/* ---- Execute one line in program context ---- */
int prog_execute_line(char *line) {
    char *p = skip_ws(line);
    int result;

    gc_safepoint();   /* a statement boundary: collect when due */

    if (state.call_depth > 0 && state.call_stack[state.call_depth - 1]->decl_line >= 0 &&
        bind_declared_params(state.call_stack[state.call_depth - 1]) != 0)
        return 0;

    /* Check for program-specific commands first */
    if (str_imatch(p, "DO")) {
        prog_do(p + 2);
        return 0;
    }

    if (str_imatch(p, "IF")) {
        prog_if(skip_ws(p + 2));
        return 0;
    }

    if (str_imatch(p, "ELSE") || str_imatch(p, "ELSEIF")) {
        prog_else();   /* the end of the branch that ran: on to ENDIF */
        return 0;
    }

    if (str_imatch(p, "ENDIF")) {
        prog_endif();
        return 0;
    }

    if (str_imatch(p, "ENDDO")) {
        prog_enddo();
        return 0;
    }

    if (str_imatch(p, "FOR") && (isalpha((unsigned char)*skip_ws(p + 3)) || *skip_ws(p + 3) == '_')) {   /* FOR = x: a variable named FOR */
        prog_for(skip_ws(p + 3));
        return 0;
    }

    if (str_imatch(p, "SCAN")) {
        prog_scan(skip_ws(p + 4));
        return 0;
    }

    if (str_imatch(p, "ENDSCAN")) {
        prog_endscan();
        return 0;
    }

    if (str_imatch(p, "NEXT") && (*skip_ws(p + 4) != '=' && !(skip_ws(p + 4)[0] == ':' && skip_ws(p + 4)[1] == '='))) {   /* NEXT = x: a variable named NEXT */
        prog_next();
        return 0;
    }

    if (str_imatch(p, "LOOP")) {
        prog_loop();
        return 0;
    }

    /* EXIT in loop context */
    if (str_imatch(p, "EXIT")) {
        if (state.loop_depth > 0) {
            prog_exit_loop();
            return 0;
        }
        /* Otherwise fall through to cmd_execute (QUIT/EXIT) */
    }

    if (str_imatch(p, "RETURN")) {
        prog_return(skip_ws(p + 6));
        return 0;
    }

    if (line_is_kw(p, "FUNCTION")) {
        /* FUNCTION treated same as PROCEDURE during execution — skip body */
        lexer_t l;
        lexer_init_ext(&l, skip_ws(p + 8), cmd_get_memvar_store());
        prog_procedure(&l);
        return 0;
    }

    if (line_is_kw(p, "PROCEDURE")) {
        lexer_t l;
        lexer_init_ext(&l, skip_ws(p + 9), cmd_get_memvar_store());
        prog_procedure(&l);
        return 0;
    }

    {   /* PARAMETERS, or as dBASE takes it, any abbreviation to four
         * letters (PARAMETER, PARA): prog_parameters steps past the line
         * itself, so the general command dispatch would step twice and
         * skip the line after it */
        int n = 0;
        while (n < 10 && p[n] && toupper((unsigned char)p[n]) == "PARAMETERS"[n]) n++;
        if (n >= 4 && !is_ident_char(p[n]) && is_ident_start(*skip_ws(p + n))) {   /* a name follows: "para = 5" assigns */
            lexer_t l;
            lexer_init_ext(&l, skip_ws(p + n), cmd_get_memvar_store());
            prog_parameters(&l);
            return 0;
        }
    }

    if (str_imatch(p, "PRIVATE")) {
        lexer_t l;
        lexer_init_ext(&l, skip_ws(p + 7), cmd_get_memvar_store());
        prog_private(&l);
        return 0;
    }

    if (str_imatch(p, "PUBLIC")) {
        lexer_t l;
        lexer_init_ext(&l, skip_ws(p + 6), cmd_get_memvar_store());
        prog_public(&l);
        return 0;
    }

    if (str_imatch(p, "LOCAL")) {
        lexer_t l;
        lexer_init_ext(&l, skip_ws(p + 5), cmd_get_memvar_store());
        prog_local(&l);
        return 0;
    }

    if (str_imatch(p, "STATIC")) {
        lexer_t l;
        lexer_init_ext(&l, skip_ws(p + 6), cmd_get_memvar_store());
        prog_static(&l);
        return 0;
    }

    if (str_imatch(p, "BEGIN") && str_imatch(skip_ws(p + 5), "SEQUENCE")) {
        prog_begin_sequence();
        return 0;
    }

    if (str_imatch(p, "RECOVER")) {
        prog_recover();
        return 0;
    }

    if (line_is_kw(p, "END") && (*skip_ws(p + 3) == '\0' || str_imatch(skip_ws(p + 3), "SEQUENCE"))) {
        prog_end_sequence();   /* END alone closes a sequence too (Clipper) */
        return 0;
    }

    if (str_imatch(p, "BREAK")) {   /* BREAK [value]: the value to RECOVER USING */
        const char *a = skip_ws(p + 5);
        value_t v = val_nil();
        if (*a) {
            expr_ctx_t *ctx;
            cmd_ctx_setup();
            ctx = cmd_get_expr_ctx();
            if (ast_eval_dynamic(a, ctx, &v) != 0) {
                if (ctx->error) prog_error(expr_error_code(ctx->error), ctx->error);
                return 0;
            }
        }
        prog_set_break_value(&v);
        prog_break();
        return 0;
    }

    if (str_imatch(p, "CANCEL")) {
        prog_cancel();
        return 0;
    }

    /* TEXT...ENDTEXT — output lines verbatim until ENDTEXT */
    if (str_imatch(p, "TEXT")) {
        state.pc++;
        while (state.running && state.current_prog &&
               state.pc < state.current_prog->nlines) {
            char *raw = state.current_prog->lines[state.pc];
            char *tp = skip_ws(raw);
            if (str_imatch(tp, "ENDTEXT")) {
                state.pc++;
                break;
            }
            /* each line as ? writes it, new line first, and where ? writes
             * it: the alternate file and the printer too (it went to the
             * screen alone) */
            cmd_output("\n");
            cmd_output(raw);
            state.pc++;
        }
        return 0;
    }

    /* ON ERROR DO <proc> / ON ERROR */
    if (str_imatch(p, "ON") && str_imatch(skip_ws(p + 2), "ERROR")) {
        prog_on_error_command(skip_ws(skip_ws(p + 2) + 5));
        state.pc++;
        return 0;
    }

    if (str_imatch(p, "RETRY")) {
        prog_retry();
        state.pc++;
        return 0;
    }

    if (str_imatch(p, "SUSPEND")) {
        state.pc++;  /* advance past SUSPEND before pausing */
        prog_suspend();
        return 0;
    }

    if (str_imatch(p, "CASE")) {
        prog_case(skip_ws(p + 4));
        return 0;
    }

    if (str_imatch(p, "OTHERWISE")) {
        prog_otherwise();
        return 0;
    }

    if (str_imatch(p, "ENDCASE")) {
        prog_endcase();
        return 0;
    }

    /* NOTE comment */
    if (str_imatch(p, "NOTE")) {
        state.pc++;
        return 0;
    }

    /* Full-line comment */
    if (*p == '*') {
        state.pc++;
        return 0;
    }

    /* Regular command - delegate to cmd_execute */
    result = cmd_execute(NULL, line);
    state.pc++;
    prog_exec_error_flush();
    return result;
}
