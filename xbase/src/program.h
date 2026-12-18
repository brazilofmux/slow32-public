#ifndef PROGRAM_H
#define PROGRAM_H

#include "expr.h"
#include "memvar.h"
#include "clause.h"
#include "command.h"

struct lexer;

#define MAX_LINE_LEN      256
/* DOs and functions nested at once: the call stack grows (program.c) to
 * this many frames, and a function's recursion stops sooner if the C stack
 * runs short (prog_stack_full).  dBASE III PLUS stops at 20 DOs. */
#define MAX_CALL_DEPTH     512
#define MAX_IF_DEPTH       1024

/* A loaded program */
typedef struct {
    char **lines;           /* malloc'd array of strdup'd lines */
    int *srcline;           /* each one's line in the file: a continued
                             * statement's last, as Clipper numbers it */
    int nlines;
    char filename[64];
    /* PROCEDURE/FUNCTION definitions, found once on the first lookup (the
     * text never changes after load); NULL = not built yet */
    struct { char name[64]; int line; } *procs;
    int nprocs;
    /* What each line begins with, decided once (0 = not yet); lines holding a
     * macro character are never cached, their text can change per execution */
    unsigned char *kind;
    /* The file's own text of each line past ASCII (NULL for the others, or
     * the whole array when none is), and the file's codepage: SET CODEPAGE
     * converts from these (codepage.h) */
    char **orig;
    int src_cp;
} program_t;

/* What a PRIVATE or a parameter hides, given back when its routine
 * returns: the variable's value and the rest of it, or none (!valid).
 * The interpreter's frames and a compiled program's scopes keep theirs on
 * one stack, which grows: they nest, and only the innermost makes more
 * (64 a procedure, 32 compiled, were the most; past 32 compiled, the
 * caller's variables were lost without a word). */
typedef struct {
    char name[MEMVAR_NAMELEN];
    value_t val;
    int valid;
    memvar_meta_t meta;   /* scope, PUBLIC, order and maker */
} hidden_var_t;
int prog_hide(const char *uname);     /* index of a new entry on top, -1 (told) */
hidden_var_t *prog_hidden(int i);     /* entry i: valid until the next prog_hide */
int prog_hidden_top(void);
void prog_hidden_cut(int base);       /* the entries from base on, dropped */

/* Call stack frame */
typedef struct {
    program_t *prog;
    int return_line;
    int caller_line;
    program_t *caller_prog;
    /* PRIVATE variable scoping: its entries on the hidden stack */
    int hidden_base;
    int private_count;
    /* DO ... WITH arguments */
    value_t with_args[MAX_FUNC_ARGS];
    int with_argc;
    /* Pass-by-reference tracking for DO...WITH */
    char with_ref_names[MAX_FUNC_ARGS][MEMVAR_NAMELEN]; /* caller var name (empty=by-value) */
    char param_names[MAX_FUNC_ARGS][MEMVAR_NAMELEN];    /* procedure param name */
    /* Caller IF/CASE/loop — nested DO must not smash these (UDFs already save) */
    int if_skip;
    int if_depth;
    int *if_done;   /* the caller's first if_depth entries, malloc'd (NULL for none) */
    int case_active;
    int case_done;
    int case_skip;
    int case_depth;
    int loop_depth;
    /* STATICs bound in this call: written back to their storage on return */
    int nstatics, statics_cap;
    int *statics;   /* their entries (program.c), grown and kept with the frame */
    /* The routine's header, FUNCTION f(a, b), whose parameters are bound
     * as LOCALs at its first statement, once the arguments are in; -1 none */
    int decl_line;
} call_frame_t;

/* FOR var = start TO end [STEP step] ... NEXT, the interpreter's and a
 * compiled program's alike.  TO and STEP are evaluated again on every
 * pass -- "all expressions in the FOR statement are reevaluated for each
 * iteration of the loop" (Clipper 5.2) -- so their text is kept. */
typedef struct {
    char var[MEMVAR_NAMELEN];
    char end_text[256];
    char step_text[256];   /* "" for STEP 1 */
} for_state_t;
/* The counter set to start: 1 to run the body, 0 to skip the loop, -1
 * on an error (told) */
int for_begin(for_state_t *f, const char *arg);
/* The counter stepped: 1 to run the body again, 0 when done */
int for_step(for_state_t *f);

/* Loop stack entry (DO WHILE / ENDDO / FOR / NEXT / SCAN / ENDSCAN) */
typedef struct {
    int start_line;
    int type;               /* 0 = DO WHILE, 1 = FOR, 2 = SCAN */
    char condition[256];    /* DO WHILE condition string */
    struct ast_node *condition_ast;
    for_state_t forst;      /* FOR */
    /* SCAN loop fields */
    clause_t scan_clause;
    uint32_t scan_current;    /* the record the walk is on; 0 past its end */
    rec_cursor_t scan_rc;     /* the walk: the controlling index's order */
    /* IF and DO CASE nesting at loop entry (for LOOP/EXIT unwinding) */
    int if_depth_at_entry;
    int case_depth_at_entry;
} loop_entry_t;

/* Program execution state */
typedef struct {
    program_t *current_prog;
    int pc;
    call_frame_t **call_stack;   /* grows (frame_room, program.c) */
    int call_depth;
    loop_entry_t **loop_stack;   /* grows (loop_room, program.c) */
    int loop_depth;
    int running;
} prog_state_t;

/* Initialize program subsystem */
void prog_init(void);

/* Execute a DO command (file or WHILE) */
void prog_do(const char *arg);
int prog_quit_asked(void);   /* QUIT in a program: the interpreter ends */

/* Call a procedure synchronously (safe from command handlers like menus).
   The procedure runs to completion before this function returns. */
void prog_call_sync(const char *procname);

/* Program-aware command execution - returns 1 if QUIT */
int prog_execute_line(char *line);

/* Control flow handlers (called from command dispatch) */
void prog_if(const char *arg);
void prog_else(void);
void prog_endif(void);
void prog_do_case(void);
void prog_case(const char *arg);
void prog_otherwise(void);
void prog_endcase(void);
void prog_enddo(void);
void prog_loop(void);
void prog_exit_loop(void);
void prog_scan(const char *arg);
void prog_endscan(void);
void prog_return(const char *arg);
void prog_procedure(struct lexer *l);
void prog_parameters(struct lexer *l);
void prog_private(struct lexer *l);
void prog_public(struct lexer *l);
void prog_for(const char *arg);
void prog_next(void);
void prog_cancel(void);
void prog_interrupt(void);
void prog_on_key(const char *cmd);      /* ON KEY [command] */
void prog_on_escape(const char *cmd);   /* ON ESCAPE [command] */   /* Esc in a program: "*** INTERRUPTED ***" and the question */
void prog_cancel_pending(void);   /* the Cancel an error was answered with, once unwound */
void prog_local(struct lexer *l);
void prog_static(struct lexer *l);

/* BEGIN SEQUENCE error recovery */
void prog_begin_sequence(void);
void prog_end_sequence(void);
void prog_recover(void);
void prog_break(void);
/* The error system: ERRORBLOCK()'s handler (VAL_NIL: none), the value BREAK
 * carries to RECOVER USING (set with it pending; read where it lands), and
 * an Error object made for an error */
value_t prog_get_errorblock(void);
void prog_set_errorblock(const value_t *block);
void prog_set_break_value(const value_t *v);
value_t prog_break_value(void);
void prog_break_landed(void);
struct object_s *prog_new_error_object(int code, const char *description);
int prog_error_substitute(expr_ctx_t *ctx, int code, const char *description, value_t *out);   /* the handler at the point of failure */
int prog_error_retry_here(expr_ctx_t *ctx, int code, const char *description);
void prog_error_hush(int on);
void prog_builtin_enter(void);   /* func_call around a built-in */
int  prog_builtin_leave(void);   /* TYPE(): errors are the answer, no handler */
/* The failing operation's operands or arguments, its name and its BASE
 * subcode (0: by the message), for the error object made for the error
 * whose message is msg (args, operation, subCode); another error's
 * object ignores them */
void prog_error_args(const value_t *a, int n, const char *operation, int subcode, const char *msg);
/* Clipper's default handler, posted at a compiled program's start when it
 * has no ErrorSys() of its own: ERRORBLOCK() answers it, a zero divisor
 * gets 0 from it, and an error it does not answer is reported as with
 * no handler at all */
void prog_post_default_errorblock(const value_t *block);
/* The function the error is raised in, as Clipper's call stack shows a
 * function written in C ("Called from DBUSEAREA(0)"): name pending for
 * the error object made for the error whose message is msg, and asked of
 * that object afterwards (NULL: none) */
void prog_error_cfunc(const char *name, const char *msg);
const char *prog_error_cfunc_of(const struct object_s *o);

/* Check if program is running */
int prog_is_running(void);
/* The command typed at the prompt, which an error's report shows */
void prog_set_prompt_line(const char *line);
/* dBASE III's execution error, a function's argument out of its range
 * (SQRT(-1)): reported and passed over, the function's value given; under
 * ON ERROR the handler runs once the statement is done */
void prog_exec_error(const char *msg);
void prog_exec_error_flush(void);
int prog_in_program(void);
/* before prog_error: the error object's subsystem, codes, file, DOS error
 * and what the handler may answer; prog_error_retry() after it: whether the
 * handler asked for the operation again (and clears that) */
void prog_error_detail(const char *subsystem, int gen, int sub, const char *desc,
                       const char *filename, int oscode, int can_retry, int can_default);
int prog_error_retry(void);   /* running a program, interpreted or compiled */

/* Error handling */
#define ERR_FILE_NOT_FOUND  1
#define ERR_FILE_IO         3
#define ERR_FILE_EXISTS     7
#define ERR_EOF_HIT         4   /* dBASE III's SKIP at the end */
#define ERR_RECORD_RANGE    5
#define ERR_BAD_ARGUMENT   11   /* a function's argument of the wrong type */
#define ERR_VAR_NOT_FOUND  12
#define ERR_SYNTAX         14
#define ERR_TYPE_MISMATCH  15
#define ERR_NOT_DBASE      15   /* dBASE III's 15; its type mismatch is 9 (chapter 15) */
#define ERR_UNRECOGNIZED   17
#define ERR_TOO_MANY_VARS  18
#define ERR_DIV_ZERO       21
#define ERR_NOT_LOGICAL    37   /* Clipper's BASE/1066, "conditional" */
#define ERR_BOF_HIT        38   /* and SKIP -1 at the beginning */
#define ERR_NUM_OVERFLOW   39   /* a field's; Clipper's DBFNTX/1021 */
#define ERR_MISMATCHED_DO  96
#define ERR_OUT_OF_MEMORY  22
#define ERR_INSUFFICIENT_MEMORY 43
#define ERR_STACK_OVERFLOW 24
#define ERR_INDEX_TOO_BIG  23   /* a key past 100 characters */
#define ERR_NOT_IN_INDEX   20   /* dBASE III's GO to a record UNIQUE left out */
#define ERR_TOO_MANY_INDEXES 28 /* past 7, dBASE III's; past 15, Clipper's DBFNTX/1027 */
#define ERR_NOT_INDEXED    26   /* SEEK with no index; Clipper's DBFNTX/1020 */
#define ERR_NO_DATABASE    36
#define ERR_BAD_ORDER     106   /* SET ORDER TO past the indexes */
#define ERR_CANNOT_CREATE 110
#define ERR_CANNOT_OPEN   111
#define ERR_ALIAS_NOT_FOUND 128
#define ERR_UNIQUE        143

void prog_error(int code, const char *message);
int prog_stack_full(void);   /* 0, or the error raised: the C stack nearly out */
/* Compiled code (xbc/) has no program running here; it says where it is,
 * so errors name the file and line as they do for an interpreted program.
 * file must outlive the call (a string literal); line 0 clears it. */
void prog_set_compiled_loc(const char *file, int line);
/* DO <name> [WITH ...] asks compiled code (xbc/) first, after the running
 * program's own procedures: the hook returns 1 when name is compiled in and
 * it ran it.  ref_names[i] is the variable argument i was passed by reference
 * from ("" for a value); the hook writes the callee's final value back. */
typedef int (*prog_do_hook_t)(const char *name, value_t *args, int nargs,
                              char ref_names[][MEMVAR_NAMELEN]);
void prog_set_do_hook(prog_do_hook_t hook);
/* An error while compiled code runs a BEGIN SEQUENCE: the hook recovers it
 * (it does not return) or returns 0 when no sequence is active. */
void prog_set_compiled_recover(int (*recover)(void));
/* PCOUNT(): the arguments the running procedure was given; compiled code
 * answers through the hook when no interpreted program runs */
int  prog_pcount(void);
/* PROCNAME(level) / PROCLINE(level): the procedure running `level` calls
 * up and its line (the main program is named for its file); "" and 0
 * past the outermost.  Compiled code answers through the hook. */
const char *prog_procname(int level, int *line);
void prog_set_procname_hook(const char *(*hook)(int level, int *line));
void prog_set_pcount_hook(int (*hook)(void));

/* SCAN ... ENDSCAN for compiled code: open positions on the first record
 * that matches (1) or finds none (0); next moves to the next (1) or ends
 * (0); close after leaving early (EXIT).  The interpreter's own walk. */
typedef struct {
    clause_t c;
    uint32_t cur;             /* the record the walk is on; 0 past its end */
    rec_cursor_t rc;          /* the walk: the controlling index's order */
    int open;
} prog_scan_t;
int prog_scan_open(prog_scan_t *s, const char *arg);
int prog_scan_next(prog_scan_t *s);
void prog_scan_close(prog_scan_t *s);
void prog_get_compiled_loc(const char **file, int *line);
void prog_error_fmt(int code, const char *fmt, ...);
void prog_error_bare(int code, const char *message);   /* reported by a question already shown */
int expr_error_code(const char *msg);
int prog_get_error_code(void);
const char *prog_get_error_message(void);
int prog_get_lineno(void);
const char *prog_get_program_name(void);
/* The file of the program running (NULL: none, or a compiled program) */
const char *prog_current_file(void);
/* Each variable a PRIVATE or PARAMETERS of a running call hides */
void prog_each_hidden(void (*fn)(const char *name, const value_t *val,
                                 const memvar_meta_t *meta, void *arg), void *arg);

/* ON ERROR DO / RETRY */
void prog_on_error(const char *procname);
void prog_on_error_command(const char *cmd);   /* ON ERROR <command> */
void prog_retry(void);

/* SUSPEND / RESUME */
void prog_suspend(void);
void prog_resume(void);

/* SET PROCEDURE TO file */
void prog_set_procedure(const char *filename);

/* Get name of loaded procedure file (NULL if none) */
const char *prog_get_procedure_name(void);
/* SET CODEPAGE: the loaded programs' text converted (codepage.h) */
void prog_codepage_changed(int from, int to);

/* Get memvar store (for program.c to access command.c's store) */
memvar_store_t *prog_get_memvar_store(void);

/* Pre-process line: handle comments and macro substitution */
void prog_preprocess(char *line, memvar_store_t *store);

/* Clipper's spellings, resolved as a file is loaded (both loaders call
 * this on each logical line): STATIC FUNCTION / PROCEDURE lose the
 * STATIC, WHILE alone is DO WHILE, and a bare END closes the innermost
 * IF / DO WHILE / DO CASE / BEGIN SEQUENCE / FOR, which a stack of open
 * blocks remembers (a FUNCTION or PROCEDURE header empties it).
 * Returns out, or line itself when nothing changed. */
typedef struct {
    char kind[64];
    int depth;
} prog_block_stack_t;
const char *prog_normalize_line(const char *line, prog_block_stack_t *st, char *out, int outsz);
/* 'I' for an INIT PROCEDURE, 'E' an EXIT PROCEDURE (as prog_normalize_line
 * met them), 0 any other routine */
char prog_routine_kind(const char *name);
/* The line declares and runs nothing (comments, STATIC, LOCAL, MEMVAR,
 * ANNOUNCE, REQUEST, EXTERNAL ...) */
int prog_is_declaration(const char *text);
/* 1 when the line ends in a continuation ; (a trailing && or // comment
 * after it allowed, as Clipper allows): the ; and the comment are cut */
int prog_cut_continuation(char *line);
/* fgets for program text: a 0x1A (DOS end of file) ends the file, as dBASE
 * reads it -- editors of the day padded sources out with them */
char *prog_fgets(char *buf, int size, FILE *fp);

#endif
