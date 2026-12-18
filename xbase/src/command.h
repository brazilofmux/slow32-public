#ifndef COMMAND_H
#define COMMAND_H

#include "dbf.h"
#include "memvar.h"
#include "expr.h"
#include "clause.h"
#include "index.h"

/* A scope's records in walk order: the controlling index's, else record
 * numbers (command.c) */
typedef struct {
    index_t *idx;
    uint32_t cur, end, remaining;
    int limited;
    int to_eof;    /* the scope runs to the end of the file (ALL, REST) */
} rec_cursor_t;
uint32_t rec_cursor_first(rec_cursor_t *rc, dbf_t *db, const scope_t *s);
uint32_t rec_cursor_next(rec_cursor_t *rc, dbf_t *db);
/* The walk has run out of records: to the end of the file if its scope
 * goes there, as FoxPro's SCAN leaves the pointer (EOF() true) */
void rec_cursor_done(rec_cursor_t *rc, dbf_t *db);
#include "set.h"
#include "index.h"

/* Execute a command line. Returns 1 if QUIT, 0 otherwise. */
int cmd_execute(dbf_t *db, char *line);
void cmd_set_format(const char *arg);   /* SET FORMAT TO [<file>] */
int cmd_format_pages(const char *text);           /* a format's pages (READ lines part them) */
void cmd_format_page(const char *text, int page); /* one, on a cleared screen, its GETs made */

/* Close all open work areas */
void cmd_close_all(void);
void cmd_start(void);   /* the interpreter begins: the screen ready */

/* Clause and scope utilities */
struct lexer;
void clause_init(clause_t *c);
int  parse_clauses(struct lexer *l, clause_t *c);
int  scope_bounds(dbf_t *db, const scope_t *s, uint32_t *start, uint32_t *end);
void clause_compile(clause_t *c, memvar_store_t *store);
void clause_default_scope(clause_t *c);   /* REST with WHILE, ALL with FOR, else the command's */
void clause_free_ast(clause_t *c);

/* Access to shared state (for program.c, screen.c) */
memvar_store_t *cmd_get_memvar_store(void);
expr_ctx_t *cmd_get_expr_ctx(void);
int cmd_get_device(void);     /* 0=SCREEN, 1=PRINT */
int cmd_get_console(void);    /* SET CONSOLE ON/OFF */
int cmd_get_talk(void);       /* SET TALK ON/OFF */
int cmd_get_confirm(void);    /* SET CONFIRM ON/OFF */
int cmd_get_century(void);    /* SET CENTURY ON/OFF */
int cmd_get_escape(void);     /* SET ESCAPE ON/OFF */
int cmd_get_echo(void);       /* SET ECHO ON/OFF */
int cmd_get_margin(void);     /* SET MARGIN TO n */
int cmd_get_message_row(void); /* SET MESSAGE TO row (-1=disabled) */
int cmd_get_wrap(void);       /* SET WRAP ON/OFF */
date_format_t cmd_get_date_format(void);  /* SET DATE format */
int  cmd_get_memowidth(void);   /* SET MEMOWIDTH TO n */
int  cmd_get_epoch(void);       /* SET EPOCH TO year */
char cmd_get_mark(void);        /* SET MARK TO char */

/* Public wrappers for browse.c */
index_t *cmd_controlling_index(void);
int cmd_skip_deleted(const char *buf);
int cmd_check_filter(dbf_t *db);
void cmd_follow_relations(void);
int cmd_field_display_width(dbf_t *db, int f);
void cmd_indexes_capture_keys(dbf_t *db, char keys[][MAX_INDEX_KEY+1]);
int cmd_indexes_update_current(dbf_t *db, char keys[][MAX_INDEX_KEY+1]);
void cmd_indexes_insert_current(dbf_t *db);
void cmd_append_take_back(dbf_t *db);                /* APPEND's new last record taken back, keys and all */
uint32_t cmd_insert_blank(dbf_t *db, int before);    /* INSERT BLANK [BEFORE]: the new record's number, 0 if none */
void cmd_insert_take_back(dbf_t *db, uint32_t at);   /* INSERT's record taken back, the ones after it down again */
void cmd_ctx_setup(void);

/* Commands for compiled code (xbc/), without dispatch or re-parsing */
void cmd_api_select(const char *arg);
/* COMMIT and DBCOMMIT(): the area's record and header to the disk, or
 * every area's; UNLOCK and DBUNLOCK(): the area's locks, or every area's */
void cmd_api_commit(int all);
void cmd_api_unlock(int all);
void cmd_api_skip(const char *arg);
void cmd_sync_index(dbf_t *db);   /* the controlling index onto the current record */
void cmd_api_go(const char *arg);
void cmd_api_append_blank(void);
int  cmd_create_table(const char *filename, dbf_field_t *fields, int nfields);   /* with Clipper's create error */
struct block_s;
void cmd_api_set_filter(struct block_s *blk, const char *text);
void cmd_api_set_relation(int target, struct block_s *blk, const char *text);
/* SEEK's miss: SOFTSEEK's next record, or the record past the end */
void cmd_seek_missed(dbf_t *db, index_t *idx);
int  cmd_api_seek_ready(void);
void cmd_api_seek_value(const value_t *val);
void cmd_api_seek_value_soft(const value_t *val, int soft);
int cmd_seek_key(dbf_t *db, index_t *idx, const char *key, int match_len, int soft);
typedef struct cmd_replace_state cmd_replace_state_t;
cmd_replace_state_t *cmd_api_replace_begin(const char *const *fields, int nfields);
void cmd_api_replace_set(cmd_replace_state_t *st, int i, const value_t *val);
void cmd_api_replace_end(cmd_replace_state_t *st);
void cmd_api_replace_abort(cmd_replace_state_t *st);
int  cmd_is_command_word(const char *ident);
int  cmd_api_field_assign(const char *alias, const char *field, const value_t *val);
int  cmd_api_field_assign_changed(const char *alias, const char *field, const value_t *val);   /* writes only a change */
int cmd_get_deleted(void);
int cmd_get_softseek(void);
int cmd_get_unique(void);

/* SET ALTERNATE output wrappers */
FILE *cmd_get_alternate_fp(void);
FILE *cmd_get_printer_fp(void);   /* NULL: the console is the printer */
int   cmd_get_alternate_on(void);
void  cmd_output(const char *s);
void  cmd_output_eject(void);
void  cmd_output_newline_flush(void);
int   cmd_ask_line(const char *prompt, char *buf, int size);
int   cmd_table_open(void);
int   cmd_known_statement(const char *text);
void  cmd_qout(const value_t *vals, int n, int newline, int after);
int   cmd_expr_whole(const char *text);   /* one expression, nothing after it */
int   cmd_output_at_line_start(void);
void  cmd_output_set_line_start(int bol);
void  cmd_output_fmt(const char *fmt, ...);

/* SET options access */
const set_options_t *cmd_get_set_opts(void);
set_options_t *cmd_get_set_opts_rw(void);
const char *cmd_get_path(void);

/* File search using SET PATH */
int cmd_resolve_file(const char *name, char *resolved, int size);

#endif
