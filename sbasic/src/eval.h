#ifndef SBASIC_EVAL_H
#define SBASIC_EVAL_H

#include <stdio.h>
#include "ast.h"
#include "fileio.h"
#include "env.h"
#include "error.h"
#include "lower.h"

/* Evaluate an expression, storing result in *out */
error_t eval_expr(env_t *env, expr_t *e, value_t *out);

/* Execute a single statement */
error_t eval_stmt(env_t *env, stmt_t *s);

/* Execute a statement chain (linked list traversal) */
error_t eval_stmts(env_t *env, stmt_t *stmts);

/* Run a program: its labels, DATA and procedures collected, its units
 * lowered (lower.h) and run. */
error_t eval_program(env_t *env, stmt_t *program);

/* The same, with the main unit run by main_fn instead of the executor:
 * a compiled program's (s32-sbc), given the lowered ops it was written
 * from */
typedef error_t (*main_fn_t)(env_t *env, code_t *main_code);
error_t eval_program_with(env_t *env, stmt_t *program, main_fn_t main_fn);

/* a SUB's or FUNCTION's body as C, run in place of the executor when it
 * is called (its lowered body must have nops ops) */
void eval_compiled_proc(const char *name, main_fn_t fn, int nops);

/* --- The executor, op by op, for compiled programs --- */

/* a loop that has run: its FOR, limit, step, and the op its body starts at */
typedef struct {
    stmt_t *s;
    double limit, step;
    int body_pc;
    value_t *var;       /* the variable's value, while gen is env_generation */
    unsigned gen;
} for_slot_t;

/* an activation of a unit: its loops -- a frame for each FOR, or in loose
 * code (lower.h) a stack of nfors -- and GOSUB base */
typedef struct {
    env_t *env;
    code_t *c;
    int is_main;
    code_t *saved_code;
    for_slot_t *fors;
    int nfors, cap_fors;
    int gosub_base;
} act_t;

error_t act_begin(act_t *a, env_t *env, code_t *c, int is_main);
void act_end(act_t *a);
error_t eval_enter(void);
void eval_leave(void);
int eval_names_plain(const char *const *names, int n);
/* name is a DEF FN whose DEF has run (s32-sbc's inlined calls) */
int eval_def_fn_defined(const char *name);
/* run op *pc: ERR_NONE with *pc the next op, or the op's error (*pc
 * unchanged) */
error_t act_step(act_t *a, int *pc);
/* an op's error: a transfer (GOTO, GOSUB, RETURN, RESUME, an error ON
 * ERROR traps) sets *pc and is 1; anything else ends the unit with
 * *result, 0 */
int act_transfer(act_t *a, error_t err, int *pc, error_t *result);
/* the FOR at op k reached, its counter set (var: its value, or NULL):
 * its frame made */
error_t act_for_enter(act_t *a, int k, int runs, double limit, double step, value_t *var);
/* v, a CASE's value, made what a test of that type is compared with */
error_t eval_case_value(val_type_t test, value_t *v);
/* a RETURN without a label: 1 and *pc its target, or 0 (no GOSUB open:
 * the executor's) */
int act_return(act_t *a, int *pc);
/* GOSUB, its return op pushed (the jump is the caller's) */
error_t act_gosub(act_t *a, int return_pc);

/* --- The interpreter's operations, for compiled expressions and
 * statements: each does what the executor does at that point --- */

#include "array.h"
extern int trace_enabled;
extern int cur_basic_line;      /* the running statement's line number */
void eval_trace(const stmt_t *s);
error_t eval_variable(env_t *env, const char *name, value_t *out);
value_t *eval_var_slot(env_t *env, const char *name);
value_t *eval_assign_slot(env_t *env, const char *name);
error_t eval_store(value_t *slot, const value_t *v);
error_t eval_unary(unaryop_t op, value_t *operand, value_t *out);
error_t eval_binary(binop_t op, value_t *left, value_t *right, value_t *out);
error_t eval_compare(cmpop_t op, value_t *left, value_t *right, value_t *out);
error_t eval_assign_check(env_t *env, const char *name);
error_t eval_assign_store(env_t *env, const char *name, const value_t *v);
error_t eval_array_store(const char *name, int nidx, int *indices, const value_t *v);
/* a number's bytes as QuickBASIC keeps it (0: type t is not a number) */
int elem_bytes(val_type_t t);
void elem_to_bytes(const value_t *v, val_type_t t, unsigned char *b);
void elem_from_bytes(value_t *v, val_type_t t, const unsigned char *b);
/* CHAIN.  file$ checked and kept (it must be there: File not found, for the
 * handler if there is one); then what COMMON passes on, in order, each its
 * value or array; then the next program runs as this one's successor
 * (eval_program_with goes on to it, or for compiled code eval_chain_run). */
error_t eval_chain_check(const value_t *file);
void eval_carry_value(const value_t *v, int fixlen);
void eval_carry_array(const char *name, val_type_t type);
/* the parser, kept out of programs that never CHAIN: what the chained
 * program's text comes through (chain.c) */
extern stmt_t *(*eval_chain_parser)(const char *path);
error_t eval_chain_run(void);
/* RUN: what starts next is a restart, not a program's first start: the
 * screen and memory stay (compiled code's bcrt_rerun, before eval_reset) */
void eval_restart_run(void);
void eval_chain_run_file(void);
const char *eval_chain_path(void);
/* Event traps: ON TIMER(n) GOSUB and the rest (the interpreter's run_event;
 * compiled code's bcrt_event_poll).  Armed while any is not OFF; a program
 * with none costs nothing but that test.  next: the trap to run now, its
 * handler's op in *target (-1: none), held in STOP until done. */
extern int eval_events_armed;
error_t act_event_poll(void);
error_t eval_event_on(int kind, int n, int target);
error_t eval_event_set(int kind, int n, int action);
error_t eval_key_define(int n, const value_t *s);
void eval_key_list(void);
int eval_event_next(int *target);
void eval_event_done(int trap);
void eval_clear(void);
void eval_event_reset(void);
void eval_event_look(void);
/* the keys a key trap's look at the keyboard took and passed over, for
 * INKEY$: 1 and the key's bytes in ch, *n of them */
int eval_key_unread(char *ch, int *n);
/* VARPTR, VARSEG or SADD by that name; its value, from where the thing is */
int eval_is_addr(const char *name);
error_t eval_addr_result(const char *fn, int seg, int off, value_t *out);
/* BSAVE file$, offset, length and BLOAD file$[, offset]'s values made
 * what they are; args as written (a string, then numbers) -- compiled
 * code's too */
error_t eval_shell(const value_t *cmd);
error_t eval_clear_stack(int n);
error_t eval_bsave(const value_t *file, const value_t *offset, const value_t *length);
error_t eval_bload(const value_t *file, const value_t *offset);
/* for compiled code (s32-bc): DIM/REDIM, an array read as an expression
 * reads it (implicit arrays made), OPTION BASE */
error_t eval_dim(const char *name, val_type_t type, int ndims, const int *lowers,
                 const int *uppers, int is_redim, int preserve);
/* what a record of a TYPE holds: each field's type, a STRING * n's n
 * (len), and a record's own shape */
typedef struct { val_type_t type; int len; const struct rec_shape *shape; } rec_field_t;
typedef struct rec_shape { int type_idx, n; rec_field_t fields[]; } rec_shape_t;
/* array name's elements made records of shape sh */
/* after a call given variable name by reference: a STRING * n cut or padded again */
error_t eval_array_records(const char *name, const rec_shape_t *sh);
/* array name's elements made STRING * n's */
error_t eval_array_fixed(const char *name, int n);
/* a new record of shape sh, its fields 0 or empty */
sb_record_t *eval_record_make(const rec_shape_t *sh);
/* record dst (a VAL_RECORD) given src's fields: of the same TYPE, else Type mismatch */
error_t eval_record_copy(value_t *dst, const value_t *src);
/* string v made a STRING * n's: cut, or padded with spaces */
error_t eval_fix_string(value_t *v, int n);
/* a STRING * n before anything is stored: n CHR$(0)s */
value_t eval_fixed_value(int n);
/* v stored in a slot of fixed length n (0: as eval_store) */
error_t eval_store_fixed(value_t *slot, const value_t *v, int n);
error_t eval_dim_range(int lower, int upper);
error_t eval_array_get(const char *name, int nidx, int *indices, value_t *out);
error_t eval_array_for(const char *name, int nidx, sb_array_t **out);
error_t eval_randomize(int has_seed, double seed);
void eval_deftype(char letter, val_type_t t);
error_t eval_bound(const char *name, int dim, int upper, value_t *out);
int eval_is_function0(const char *name);
int eval_trappable(error_t err);
/* statements' actions, their operands evaluated -- for compiled code too */
void eval_cls(void);
error_t eval_locate(int row, int col);
int eval_cursor_row(void);
int eval_cursor_col(void);
void eval_color(int fg, int bg, int has_fg, int has_bg);
error_t eval_line_input(const char *prompt, int same_line, value_t *out);
void eval_write_value(const value_t *v);
error_t eval_sleep(const value_t *v);
error_t eval_width(int has_w, int w, int has_rows, int rows);
error_t eval_mid_set(const sb_string_t *old, int start, int slen, int maxlen,
                     const value_t *rep, value_t *out);
/* PRINT USING (using.c): begin with the format, put each value, end.
 * The line's end is the caller's, and so are TAB() and SPC() items. */
typedef struct { sb_string_t *fmt; int pos, fields; } using_t;
error_t using_begin(using_t *u, const value_t *fmt);
error_t using_put(using_t *u, const value_t *v);
void using_end(using_t *u);
typedef struct { int *col; FILE *fp; file_handle_t *file; int wrap, width; } print_redirect_t;
error_t eval_print_file_begin(int handle, print_redirect_t *saved);    /* (saved->width: the width it has now) */
void eval_print_file_back(const print_redirect_t *saved);
error_t eval_print_file_end(const print_redirect_t *saved);
error_t eval_write_file_end(const print_redirect_t *saved);
extern int active_print_wrap;       /* TAB and SPC count past it: a file's WIDTH #, or 0 */
error_t eval_input_field(int handle, val_type_t t, value_t *out);
error_t eval_line_input_file(int handle, value_t *out);
/* GET and PUT, the place set (fileio_seek) and the file checked: a value (a
 * string as long as fixlen, else GET's as len, the variable's own) or a
 * record, as one item or RANDOM record */
error_t eval_get_value(int handle, val_type_t t, int len, int fixlen, value_t *out);
error_t eval_put_value(int handle, const value_t *v, int fixlen);
error_t eval_get_record(int handle, sb_record_t *r);
error_t eval_put_record(int handle, const sb_record_t *r);
error_t eval_files(const char *spec);
/* LSET, RSET and MID$ = into a FIELD's string: its bytes changed where they
 * are; 0 when s is no FIELD's */
int eval_field_keep(sb_string_t *s, const sb_string_t *now);
error_t eval_lrset(int curlen, const value_t *nv, int left, value_t *out);
error_t eval_record_lset(sb_record_t *d, const sb_record_t *r);
typedef struct {
    int type;
    double x1, y1, x2, y2;      /* as evaluated: the world's under a WINDOW */
    int color, aux;
    int has_x1, has_color, has_aux, step1, step2, has_from, box, preset;
    double start, end, aspect;  /* CIRCLE's, each when has_ says so */
    int has_start, has_end, has_aspect;
} gfx_op_t;
/* PLAY s$ and SOUND f, d as they came */
error_t eval_play(const value_t *s);
error_t eval_sound(const value_t *freq, const value_t *dur);
/* VARPTR$'s string, from a variable's BASIC type and offset */
value_t eval_varptr_str(val_type_t t, int off);
/* COLOR, as the mode has it: begin before its operands, then each as it
 * comes; a foreground is in force at once */
error_t eval_color_begin(void);
error_t eval_color_fg(int c);
error_t eval_color_bg(int c);
error_t eval_gfx(const gfx_op_t *g);
/* PAINT with its paint and background as they came: a string is a tile */
error_t eval_paint(const gfx_op_t *g, const value_t *paint, const value_t *bg);
/* LINE's style, as it came */
error_t eval_line_style(const value_t *v);
error_t eval_cls_mode(int mode);
error_t eval_screen_at(int row, int col, int attr, value_t *out);
error_t eval_view_print(int has, int top, int bottom);
int eval_text_byte(int k, int v);
int eval_text_cols(void);
int eval_text_rows(void);
error_t eval_draw(const value_t *v);
/* GET (x1, y1)-(x2, y2), a and PUT (x, y), a, action (g->type
 * STMT_GFX_GET or _PUT, g->box the action): a, array name's elements
 * from the one nidx subscripts (idx) name, or its first (nidx 0) */
error_t eval_gfx_getput(const gfx_op_t *g, const char *name, int nidx, const int *idx);
error_t eval_screen(int mode);
void eval_lprint_begin(print_redirect_t *saved);
error_t eval_dir(int kind, const value_t *path);
error_t eval_poke(int offset, int val);
int eval_option_base(void);
void eval_reset(void);   /* a program's state as it starts */
error_t eval_input_line(const char *prompt, int no_question, int same_line,
                        int n, const val_type_t *types, value_t *vals);
error_t eval_data_add(const value_t *v, int quoted);
void eval_read_back(void);
error_t eval_read_value(val_type_t t, value_t *out);
void eval_restore(int offset);
void eval_set_option_base(int base);
sb_array_t *eval_call_array(const char *name);
/* a FUNCTION's call (out its value) or a SUB's (out NULL) with its
 * arguments evaluated, which it takes -- refs[i], when not NULL, the
 * variable passed by reference instead; *cache keeps the procedure */
error_t eval_call_proc(const char *name, void **cache, value_t *args, value_t **refs,
                       int nargs, value_t *out);
/* a variable argument's value when it is passed by reference, else NULL */
value_t *eval_arg_ref(env_t *env, const char *name);
/* the check of argument i's type, passed by reference, as it is reached */
error_t eval_arg_check(const char *name, void **cache, int i, const value_t *ref);
error_t eval_array_read(sb_array_t *arr, int nidx, int *indices, value_t *out);
error_t print_value(const value_t *v, int tab_spc, int width);
void print_int(int n, int width);
void print_string(const sb_string_t *s, int width);
void print_comma(int width);
error_t print_tab_spc(int is_spc, int n);
void print_text(const char *s);
void print_bytes(const char *s, int len);
extern int console_width;

/* Current print position (column 0-based, row 1-based) */
extern int print_col;
extern int print_row;

/* Points to the active column counter (stdout or file) for TAB() */
extern int *active_print_col;

/* WIDTH LPRINT, PCOPY, KEY ON and the rest of ast_setting's */
error_t eval_setting(const char *what, value_t *v, int n);
extern int lprint_width;

/* a key waiting, as INKEY$ has it: its bytes, or 0 */
int eval_read_key(char *ch);

#endif
