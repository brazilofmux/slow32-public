#include <errno.h>
#include <stdio.h>
#include <string.h>
#include <ctype.h>
#include <stdlib.h>
#include <stdarg.h>
#include <time.h>
#include <dirent.h>
#include <sys/stat.h>
#include "command.h"
#include "dbf.h"
#include "field.h"
#include "clipfn.h"
#include "expr.h"
#include "func.h"
#include "date.h"
#include "util.h"
#include "memvar.h"
#include "set.h"
#include "program.h"
#include "screen.h"
#include "getsys.h"
#include "index.h"
#include "report.h"
#include "label.h"
#include "lex.h"
#include "area.h"
#include "ast.h"
#include "browse.h"
#include "menu.h"
#include "keys.h"
#include "codepage.h"
#include "csv_import.h"

/* Persistent expression context */
static expr_ctx_t expr_ctx;

/* Stage 3 state */
static memvar_store_t memvar_store;
static set_options_t set_opts;
static int stage3_initialized;

/* Forward declarations */
/* area_lookup_dbf from area.h is used as callback */
static int field_display_width(dbf_t *db, int f);

/* A value's width in a LIST line (Clipper's): the field's own, not the
 * name's as dBASE III's headed listing had it */
static int list_value_width(dbf_t *db, int f) {
    switch (db->fields[f].type) {
    case 'C': case 'N': return db->fields[f].length;
    case 'L': return 3;
    default: return field_display_width(db, f);   /* dates by SET CENTURY, memos */
    }
}

static void common_list_display(dbf_t *db, lexer_t *l, int is_display);
static int create_table_asked(const char *filename, dbf_field_t *fields, int nfields);
static int safety_yes(const char *question);

/* SET TALK as dBASE III talks (the interpreter): a line through the
 * console stream -- the screen, the alternate file, the printer -- a
 * newline first, as ? writes it.  The words and widths are dBASE III
 * PLUS's own.  With Clipper's display (a compiled program) nothing talks:
 * Clipper has no SET TALK (its guide's answer is a directive that makes
 * the command nothing), and the messages it had here were our own. */
static int talk_dbase(void) { return set_opts.talk && val_dbase_widths(); }
static void talk_line(const char *fmt, ...) {
    char buf[512];
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(buf, sizeof buf, fmt, ap);
    va_end(ap);
    cmd_output("\n");
    cmd_output(buf);
}
static void talk_records(long n, const char *verb) {   /* "      2 records copied", "No records copied" */
    if (n == 0) talk_line("No records %s", verb);
    else talk_line("%7ld record%s %s", n, n == 1 ? "" : "s", verb);
}
/* the value a variable was given, as ? shows it (x = A + 1, STORE) */
static void talk_value(const value_t *v) {
    char buf[300];
    if (!talk_dbase()) return;
    switch (v->type) {
    case VAL_NUM:   val_to_display(v, buf, sizeof buf); break;
    case VAL_LOGIC: str_copy(buf, v->logic ? ".T." : ".F.", sizeof buf); break;
    case VAL_CHAR:  str_copy(buf, val_text(v), sizeof buf); break;
    default:        val_to_string(v, buf, sizeof buf); break;
    }
    talk_line("%s", buf);
}
static void talk_progress(long n, const char *what, const char *done) {   /* INDEX, SORT */
    talk_line("   00%% %s  100%% %s%12ld Records %s", what, what, n, done);
}
static void cmd_list(dbf_t *db, lexer_t *l);
static void cmd_display(dbf_t *db, lexer_t *l);
static void cmd_display_structure(dbf_t *db);
static void cmd_display_status(void);
static void cmd_replace(dbf_t *db, lexer_t *l);
static int wa_writes_eager(dbf_t *db);
static void cmd_report_form(dbf_t *db, lexer_t *l);
static void cmd_count(dbf_t *db, lexer_t *l);
static void cmd_sum(dbf_t *db, lexer_t *l);
static void cmd_average(dbf_t *db, lexer_t *l);
static void cmd_delete(dbf_t *db, lexer_t *l);
static void cmd_recall(dbf_t *db, lexer_t *l);
static void cmd_locate(dbf_t *db, lexer_t *l);
static void cmd_continue(dbf_t *db);
static void cmd_store(dbf_t *db, lexer_t *l);
static void cmd_syntax(const char *usage);

static void report_expr_error(void);
static int cmd_name_arg(const char **pp, char *out, int size);
static void cmd_use(dbf_t *db, const char *arg);
static void file_not_found(const char *filename);
static int skip_deleted(const char *rec_buf);
static int check_filter(dbf_t *db);

static work_area_t *cur_wa(void) { return area_get_current(); }
static dbf_t *cur_db(void) { return &area_get_current()->db; }

/* ---- Helper: initialize expr_ctx ---- */
static int screen_initialized;
/* EOF(), BOF() and FOUND() are the current area's: kept in the area while
 * another is current */
static void area_switched(work_area_t *from, work_area_t *to) {
    from->eof_flag = expr_ctx.eof_flag;
    from->bof_flag = expr_ctx.bof_flag;
    from->found = expr_ctx.found;
    expr_ctx.eof_flag = to->eof_flag;
    expr_ctx.bof_flag = to->bof_flag;
    expr_ctx.found = to->found;
    expr_ctx.db = &to->db;
}

static void ctx_setup(void) {
    if (!stage3_initialized) {
        area_init_all();
        area_set_switch_hook(area_switched);
        memvar_init(&memvar_store);
        set_init(&set_opts);
        stage3_initialized = 1;
    }
    if (!screen_initialized) {
        screen_init();
        menu_init();
        screen_initialized = 1;
    }
    expr_ctx.db = &area_get_current()->db;
    expr_ctx.vars = &memvar_store;
    expr_ctx.opts = (struct set_options *)&set_opts;
    expr_ctx.area_lookup = area_lookup_dbf;
}

/* The interpreter's start: with a terminal, the screen cleared before the
 * banner, as dBASE III starts on a clear screen -- the cursor is then
 * where the cells say it is */
void cmd_start(void) {
    ctx_setup();
    if (screen_term_available()) screen_tclear(0);
}

/* ---- Command lex helpers ---- */
static int cmd_kw(const lexer_t *l, const char *kw) {
    return l->current.type == TOK_IDENT && is_keyword(l->current.text, kw);
}

static int cmd_peek_kw(const lexer_t *l, const char *kw) {
    lexer_t tmp = *l;
    lex_next(&tmp);
    return cmd_kw(&tmp, kw);
}

static const char *cmd_after(const lexer_t *l) {
    return skip_ws(l->p);
}

static int cmd_kw_at(const char *text, const char *kw, const char **after) {
    lexer_t t;
    lexer_init_ext(&t, text, expr_ctx.vars);
    if (cmd_kw(&t, kw)) {
        if (after) *after = cmd_after(&t);
        return 1;
    }
    return 0;
}

/* ---- Index helpers ---- */
static index_t *controlling_index(void) {
    work_area_t *wa = cur_wa();
    if (wa->order > 0 && wa->order <= wa->num_indexes)
        return &wa->indexes[wa->order - 1];
    return NULL;
}

static void close_all_indexes(work_area_t *wa) {
    int i;
    for (i = 0; i < wa->num_indexes; i++) {
        if (wa->indexes[i].active)
            index_close(&wa->indexes[i]);
    }
    wa->num_indexes = 0;
    wa->order = 0;
}

/* ---- Index maintenance helpers ---- */

/* Evaluate key expression for current record, store in keybuf (space-padded to key_len) */
static int eval_index_key(index_t *idx, char *keybuf) {
    value_t val;
    char tmp[MAX_INDEX_KEY + 1];
    int saved = dbf_view_all, rc;

    dbf_view_all = 1;   /* a key sees every field, SET FIELDS or not */
    rc = idx->key_ast ? ast_eval(idx->key_ast, &expr_ctx, &val)
                      : ast_eval_dynamic(idx->key_expr, &expr_ctx, &val);
    dbf_view_all = saved;
    if (rc != 0) return -1;
    index_format_key_value(idx->key_type, &val, tmp, sizeof(tmp));
    /* Pad to key_len with spaces */
    {
        int len = strlen(tmp);
        if (len > idx->key_len) len = idx->key_len;
        memcpy(keybuf, tmp, len);
        if (len < idx->key_len)
            memset(keybuf + len, ' ', idx->key_len - len);
        keybuf[idx->key_len] = '\0';
    }
    return 0;
}

/* The index's cursor onto the current record, where GO n, a LOCATE's or a
 * relation's move left it elsewhere: what SKIP and CONTINUE step from.  The
 * record's key found, then the entries with that key walked to its own.
 * 0: the record is not in the index (UNIQUE left it out, or a FOR), and
 * the cursor is at the first key not below its own, where a walk from it
 * goes on. */
static int index_sync(index_t *idx, dbf_t *db) {
    char key[MAX_INDEX_KEY + 1];
    uint32_t want = db->current_record;
    uint32_t n;
    if (!idx || want == 0 || want > db->record_count) return 1;
    if (index_current_recno(idx) == want) return 1;
    if (eval_index_key(idx, key) != 0) { expr_ctx.error = NULL; return 1; }
    index_seek(idx, key, 0);
    for (n = 0; index_current_recno(idx) != want && n < db->record_count; n++) {
        /* keys are stored ascending; a descending index walks them backwards */
        if ((idx->descending ? index_prev(idx) : index_next(idx)) < 0) break;
    }
    if (index_current_recno(idx) == want) return 1;
    index_seek(idx, key, 0);
    return 0;
}

/* The controlling index's cursor onto the current record (BROWSE's, which
 * reads the records it shows and goes back) */
void cmd_sync_index(dbf_t *db) {
    index_t *idx = controlling_index();
    if (idx) index_sync(idx, db);
}

/* The current record's key for idx, or "" when it is not in idx: its
 * FOR condition is false, or the key did not evaluate.  A record added
 * or changed went into a FOR index whatever its condition said; the
 * condition is compiled the first time, an opened index has only its
 * text. */
static void index_entry_key(index_t *idx, char *keybuf) {
    keybuf[0] = '\0';
    if (idx->for_expr[0]) {
        value_t c;
        int rc;
        if (!idx->for_ast && !strchr(idx->for_expr, '&')) {
            const char *err = NULL;
            idx->for_ast = ast_compile(idx->for_expr, &memvar_store, &err);
        }
        {
            int saved = dbf_view_all;
            dbf_view_all = 1;   /* the table's own, as the key */
            rc = idx->for_ast ? ast_eval(idx->for_ast, &expr_ctx, &c)
                              : ast_eval_dynamic(idx->for_expr, &expr_ctx, &c);
            dbf_view_all = saved;
        }
        if (rc != 0) { expr_ctx.error = NULL; return; }
        if ((c.type == VAL_LOGIC && !c.logic) || (c.type == VAL_NUM && c.num == 0.0)) return;
    }
    if (eval_index_key(idx, keybuf) != 0) keybuf[0] = '\0';
}

/* Insert current record into all active indexes for current work area */
static void indexes_insert_current(dbf_t *db) {
    work_area_t *wa = cur_wa();
    int i;
    ctx_setup();
    for (i = 0; i < wa->num_indexes; i++) {
        index_t *idx = &wa->indexes[i];
        if (idx->active) {
            char keybuf[MAX_INDEX_KEY + 1];
            index_entry_key(idx, keybuf);
            if (keybuf[0] && !(idx->unique && index_key_exists(idx, keybuf, db->current_record)))
                index_insert(idx, keybuf, db->current_record);
        }
    }
}

static void indexes_flush_all(void) {
    work_area_t *wa = cur_wa();
    int i;
    for (i = 0; i < wa->num_indexes; i++) {
        index_t *idx = &wa->indexes[i];
        if (idx->active)
            index_flush(idx);
    }
}

/* Capture current keys for all active indexes (before REPLACE modifies fields) */
static void indexes_capture_keys(dbf_t *db, char keys[][MAX_INDEX_KEY + 1]) {
    work_area_t *wa = cur_wa();
    int i;
    (void)db;
    ctx_setup();
    for (i = 0; i < wa->num_indexes; i++) {
        index_t *idx = &wa->indexes[i];
        keys[i][0] = '\0';
        if (idx->active) index_entry_key(idx, keys[i]);
    }
}

/* Update all active indexes after REPLACE (remove old key, insert new
   key).  A key a UNIQUE index already has from another record leaves this
   one out of it, as dBASE III and Clipper do, with no error (here it was
   "Uniqueness violation").  Returns 0. */
static int indexes_update_current(dbf_t *db, char old_keys[][MAX_INDEX_KEY + 1]) {
    work_area_t *wa = cur_wa();
    char new_keys[MAX_INDEXES][MAX_INDEX_KEY + 1];
    int changed[MAX_INDEXES];
    int i;
    ctx_setup();

    /* Phase 1: evaluate new keys and check UNIQUE constraints ("" is a
     * record out of the index, before or after: see index_entry_key) */
    for (i = 0; i < wa->num_indexes; i++) {
        changed[i] = 0;
        index_t *idx = &wa->indexes[i];
        if (!idx->active) continue;
        index_entry_key(idx, new_keys[i]);
        if (!old_keys[i][0] != !new_keys[i][0] ||
            (new_keys[i][0] && memcmp(old_keys[i], new_keys[i], idx->key_len) != 0)) {
            changed[i] = 1;
            if (new_keys[i][0] && idx->unique &&
                index_key_exists(idx, new_keys[i], db->current_record))
                new_keys[i][0] = '\0';
        }
    }

    /* Phase 2: the changes */
    for (i = 0; i < wa->num_indexes; i++) {
        if (changed[i]) {
            index_t *idx = &wa->indexes[i];
            if (old_keys[i][0]) index_remove(idx, old_keys[i], db->current_record);
            if (new_keys[i][0]) index_insert(idx, new_keys[i], db->current_record);
            index_flush(idx);
        }
    }
    return 0;
}

/* Rebuild all active indexes (after PACK changes record numbers) */
static void indexes_rebuild_all(dbf_t *db) {
    work_area_t *wa = cur_wa();
    int i;
    ctx_setup();
    for (i = 0; i < wa->num_indexes; i++) {
        index_t *idx = &wa->indexes[i];
        if (idx->active) {
            char key_expr[256], filename[64];
            str_copy(key_expr, idx->key_expr, sizeof(key_expr));
            str_copy(filename, idx->filename, sizeof(filename));
            index_build(idx, db, &expr_ctx, key_expr, filename,
                        idx->for_expr, idx->descending);
            index_write(idx);
        }
    }
}

/* Clear all active indexes (after ZAP) */
static void indexes_clear_all(void) {
    work_area_t *wa = cur_wa();
    int i;
    for (i = 0; i < wa->num_indexes; i++) {
        index_t *idx = &wa->indexes[i];
        if (idx->active) {
            index_clear(idx);
            index_write(idx);
        }
    }
}

/* A block held in a work area (DBSETFILTER, DBSETRELAT), as a value */
static value_t block_value(struct block_s *blk) {
    value_t v = val_nil();
    v.type = VAL_BLOCK;
    v.block = blk;
    return v;
}

/* ---- SET RELATION: follow child area ---- */
/* Each child of the current area to its record, and its own children to
 * theirs, down the chain (dBASE III's ga -> gb -> gc moves all three);
 * depth stops a cycle the guide says not to make */
static void follow_relations_from(int depth);
static void follow_relations(void) {
    follow_relations_from(0);
}

static void follow_relations_from(int depth) {
    work_area_t *wa = cur_wa();
    int r;
    if (depth > 255) return;
    for (r = 0; r < wa->nrel; r++) {
        area_relation_t *rel = &wa->rel[r];
        int saved_area = area_get_current_idx();
        value_t key, b;
        int rc;
        int saved = dbf_view_all;
        if (rel->target < 0 || (!rel->block && !rel->expr[0])) continue;
        /* Evaluate relation expression in parent context: every field
         * seen, SET FIELDS or not */
        ctx_setup();
        dbf_view_all = 1;
        if (rel->block) {
            b = block_value(rel->block);
            rc = ast_eval_block(&expr_ctx, &b, NULL, 0, &key);
        } else {
            rc = ast_eval_dynamic(rel->expr, &expr_ctx, &key);
        }
        dbf_view_all = saved;
        if (rc == 0) {
            char buf[256];
            val_to_string(&key, buf, sizeof(buf));
            /* Switch to child, seek */
            area_set_current_idx(rel->target);
            {
                work_area_t *child = cur_wa();
                index_t *idx = NULL;
                uint32_t rec;
                if (child->order > 0 && child->order <= child->num_indexes)
                    idx = &child->indexes[child->order - 1];
                if (idx && idx->active) {
                    index_format_key_value(idx->key_type, &key, buf, sizeof(buf));
                    /* a key the child lacks leaves it at EOF */
                    rec = index_seek(idx, buf, 0) ? index_current_recno(idx) : 0;
                } else {
                    /* No index: record number search */
                    rec = (uint32_t)atoi(buf);
                    if (rec > child->db.record_count) rec = 0;
                }
                if (rec > 0)
                    dbf_read_record(&child->db, rec);
                else
                    dbf_move_eof(&child->db);
                expr_ctx.eof_flag = rec == 0;
                expr_ctx.bof_flag = 0;
                expr_ctx.found = rec > 0;
                if (child->nrel > 0) follow_relations_from(depth + 1);   /* its children after it */
            }
        }
        area_set_current_idx(saved_area);
    }
}

/* ---- Helper: check FOR clause ---- */
static const char *find_for_clause(const char *p) {
    const char *s = p;
    while (*s) {
        s = skip_ws(s);
        if (str_imatch(s, "FOR")) {
            return skip_ws(s + 3);
        }
        s++;
    }
    return NULL;
}

/* ---- Helper: parse field list before FOR clause ---- */
/* The fields SET FIELDS leaves seen, in the table's order: how many, 0
 * when it is off (every field) */
static int view_fields(dbf_t *db, int *indices) {
    int f, n = 0;
    if (!dbf_view_on) return 0;
    for (f = 0; f < db->field_count; f++)
        if (dbf_field_shown(db, f)) indices[n++] = f;
    return n;
}

static int parse_field_list(dbf_t *db, const char *arg, int *indices, int max_fields, const char **rest) {
    const char *p = skip_ws(arg);
    int count = 0;
    char name[DBF_MAX_FIELD_NAME];

    *rest = p;

    while (*p && count < max_fields) {
        int i, idx;

        if (str_imatch(p, "FOR") || str_imatch(p, "WHILE")) break;
        /* Also stop at scope keywords that might appear in COPY TO context */
        if (str_imatch(p, "ALL") || str_imatch(p, "REST") ||
            str_imatch(p, "NEXT") || str_imatch(p, "RECORD")) break;
        if (str_imatch(p, "DELIMITED") || str_imatch(p, "SDF")) break;
        if (str_imatch(p, "OFF") || str_imatch(p, "TO")) break;

        i = 0;
        while (*p && *p != ',' && *p != ' ' && *p != '\t' && i < DBF_MAX_FIELD_NAME - 1)
            name[i++] = *p++;
        name[i] = '\0';

        if (name[0] == '\0') break;

        idx = dbf_find_field(db, name);
        if (idx < 0 || !dbf_field_shown(db, idx)) {   /* SET FIELDS hides it: none */
            prog_error_fmt(ERR_SYNTAX, "Field not found: %s", name);
            return -1;
        }
        indices[count++] = idx;

        p = skip_ws(p);
        if (*p != ',') break;   /* the list ends where the commas do: LIST CODE, QTY OFF */
        p = skip_ws(p + 1);
    }

    *rest = p;
    return count;
}

/* ---- Helper: display one field value ---- */
#define PRINT_TO(f, ...) do { if (f) fprintf(f, __VA_ARGS__); else printf(__VA_ARGS__); } while(0)

/* A deleted record's row has * in the column before its first value, after
 * the record number or, with OFF, first: dBASE III's LIST and DISPLAY,
 * and Clipper's ("LIST and DISPLAY identify deleted records with an
 * asterisk").  row starts with its newline. */
/* Room in a growing LIST row for more bytes: 0 when there is no memory */
static int list_row_room(char **row, size_t *cap, size_t more) {
    size_t need = strlen(*row) + more + 1;
    if (need > *cap) {
        size_t ncap = *cap;
        char *r;
        while (ncap < need) ncap *= 2;
        if ((r = realloc(*row, ncap)) == NULL) return 0;
        *row = r;
        *cap = ncap;
    }
    return 1;
}

static void list_mark_deleted(const dbf_t *db, char *row, int off) {
    size_t at = off ? 1 : 9;
    if (db->record_buf[0] == '*' && strlen(row) > at && row[at] == ' ')
        row[at] = '*';
}

/* One LIST cell appended to row: a blank, then the value in its width
 * (characters and dates left, numbers right, logicals one column) */
static void list_cell(dbf_t *db, int f, char *raw, char *display, int width, char *row, int size) {
    size_t have = strlen(row);
    char *out = row + have;
    int room = size - (int)have;
    if (room <= 1) return;
    dbf_get_field_raw(db, f, raw, 256);
    switch (db->fields[f].type) {
    case 'C': {
        char *wide = db->fields[f].length > 255 ? dbf_get_field_alloc(db, f) : NULL;   /* whole */
        snprintf(out, (size_t)room, " %-*s", width, wide ? wide : raw);
        free(wide);
        break;
    }
    case 'F': case 'N':
        if (!*skip_ws(raw))   /* a blank number is 0, as the field reads */
            snprintf(display, 256, "%.*f", db->fields[f].decimals, 0.0);
        else
            field_display_numeric(display, raw, db->fields[f].length);
        snprintf(out, (size_t)room, " %*s", width, display);
        break;
    case 'D':
        field_display_date(display, raw);
        snprintf(out, (size_t)room, " %-*s", width, display);
        break;
    case 'L':
        field_display_logical(display, raw);
        snprintf(out, (size_t)room, " %s", display);   /* .T. or .F., as the expression shows (it was "T.") */
        break;
    default:
        snprintf(out, (size_t)room, " %-*s", width, raw[0] && raw[0] != ' ' ? "memo" : "");
        break;
    }
}

static void print_field_value(dbf_t *db, int f, char *raw, char *display, FILE *to_file, int for_list, int width) {
    dbf_get_field_raw(db, f, raw, 256);
    switch (db->fields[f].type) {
    case 'C':
        if (db->fields[f].length > 255) {   /* Clipper's wide field, whole */
            char *wide = dbf_get_field_alloc(db, f);
            if (wide) {
                trim_right(wide);
                if (for_list) PRINT_TO(to_file, " %-*s", width, wide);
                else PRINT_TO(to_file, "%10s: %s\n", db->fields[f].name, wide);
                free(wide);
                break;
            }
        }
        field_display_char(display, raw, db->fields[f].length);
        if (for_list) {
            trim_right(display);
            PRINT_TO(to_file, " %-*s", width, display);
        } else {
            trim_right(display);
            PRINT_TO(to_file, "%10s: %s\n", db->fields[f].name, display);
        }
        break;
    case 'F':
    case 'N':
        field_display_numeric(display, raw, db->fields[f].length);
        if (for_list)
            PRINT_TO(to_file, " %*s", width, display);
        else
            PRINT_TO(to_file, "%10s: %s\n", db->fields[f].name, display);
        break;
    case 'D':
        field_display_date(display, raw);
        if (for_list)
            PRINT_TO(to_file, " %-8s", display);
        else
            PRINT_TO(to_file, "%10s: %s\n", db->fields[f].name, display);
        break;
    case 'L':
        field_display_logical(display, raw);
        if (for_list)
            PRINT_TO(to_file, " %-3s", display);
        else
            PRINT_TO(to_file, "%10s: %s\n", db->fields[f].name, display);
        break;
    case 'M': {
        int blk = atoi(raw);
        if (for_list) {
            PRINT_TO(to_file, " %-*s", width, blk > 0 ? "memo" : "");
        } else {
            if (blk > 0) {
                char *memo = dbf_memo_read_all(db, blk);
                PRINT_TO(to_file, "%10s: %s\n", db->fields[f].name, memo ? memo : "");
                free(memo);
            } else {
                PRINT_TO(to_file, "%10s:\n", db->fields[f].name);
            }
        }
        break;
    }
    default:
        field_display_char(display, raw, db->fields[f].length);
        if (for_list) {
            trim_right(display);
            PRINT_TO(to_file, " %-*s", width, display);
        } else {
            trim_right(display);
            PRINT_TO(to_file, "%10s: %s\n", db->fields[f].name, display);
        }
        break;
    }
}

static int field_display_width(dbf_t *db, int f) {
    int w = db->fields[f].length;
    int nlen = strlen(db->fields[f].name);
    if (w < nlen) w = nlen;
    if (db->fields[f].type == 'D') w = 8;
    if (db->fields[f].type == 'L') w = 3;
    if (db->fields[f].type == 'M') { w = 4; if (nlen > w) w = nlen; }
    return w;
}

/* ---- Helper: extract filename stem (without .DBF extension) ---- */
static void filename_stem(const char *filename, char *stem, int size) {
    const char *base;
    int len, slen;
    /* Use just the basename (strip directory) */
    base = strrchr(filename, '/');
    base = base ? base + 1 : filename;
    len = strlen(base);
    /* Strip .DBF extension before copying to potentially short buffer */
    if (len >= 4 && str_icmp(base + len - 4, ".DBF") == 0)
        len -= 4;
    slen = (len < size - 1) ? len : size - 1;
    memcpy(stem, base, slen);
    stem[slen] = '\0';
}

/* Uppercase only the filename portion (after last slash), not directory components */
static void upper_basename(char *path) {
    char *base = strrchr(path, '/');
    str_upper(base ? base + 1 : path);
}

/* The file a command names, as typed or else as this interpreter writes
 * data files, the base name upper-cased.  DOS never told the two apart:
 * a program that does CREATE strux.ext and later ERASE strux.ext made a
 * file that is STRUX.EXT on a case-sensitive file system (the Mac's
 * default one hid this). */
static void existing_case(char *path) {
    char up[260];
    FILE *fp = xb_fopen(path, "rb");
    if (fp) { fclose(fp); return; }
    str_copy(up, path, sizeof(up));
    upper_basename(up);
    fp = xb_fopen(up, "rb");
    if (fp) { fclose(fp); str_copy(path, up, (int)strlen(path) + 1); }
}

/* ---- Helper: ensure filename has .DBF extension ---- */
/* A base name with an extension of its own keeps it (DBU's ddbbuuuu.ext
 * became DDBBUUUU.EXT.DBF) */
static int has_extension(const char *filename);

static void ensure_dbf_ext(char *filename, int size) {
    upper_basename(filename);
    trim_right(filename);
    if (!has_extension(filename) && (int)strlen(filename) + 4 < size)
        strcat(filename, ".DBF");
}

/* ---- Helper: ensure filename has .NDX extension ---- */
static void ensure_ndx_ext(char *filename, int size) {
    upper_basename(filename);
    trim_right(filename);
    if (!has_extension(filename) && (int)strlen(filename) + 4 < size)
        strcat(filename, ".NDX");
}

/* ---- Helper: parse filename from arg ---- */
static const char *parse_filename(const char *arg, char *filename, int size) {
    const char *p = skip_ws(arg);
    int i = 0;
    while (*p && *p != ' ' && *p != '\t' && i < size - 1)
        filename[i++] = *p++;
    filename[i] = '\0';
    path_normalize(filename);
    ensure_dbf_ext(filename, size);
    return p;
}

/* ---- CREATE ---- */
static void cmd_create(dbf_t *db, const char *arg) {
    char filename[64];
    dbf_field_t fields[DBF_MAX_FIELDS];
    int nfields = 0;
    char line[256];
    char type_line[16];
    char width_line[16];
    char dec_line[16];

    (void)db;
    arg = skip_ws(arg);
    if (*arg == '\0') {
        cmd_syntax("CREATE <filename>");
        return;
    }

    str_copy(filename, arg, sizeof(filename));
    path_normalize(filename);
    path_normalize(filename);
    ensure_dbf_ext(filename, sizeof(filename));

    printf("Enter field definitions (blank name to finish):\n");

    while (nfields < DBF_MAX_FIELDS) {
        printf("Field name: ");
        if (read_line(line, sizeof(line)) < 0) break;
        trim_right(line);
        if (line[0] == '\0') break;

        str_upper(line);
        str_copy(fields[nfields].name, line, DBF_MAX_FIELD_NAME);

        printf("Type (C/N/D/L/M): ");
        if (read_line(type_line, sizeof(type_line)) < 0) break;
        trim_right(type_line);
        str_upper(type_line);

        fields[nfields].type = type_line[0];
        fields[nfields].decimals = 0;

        if (type_line[0] == 'M') {
            fields[nfields].length = 10;
        } else if (type_line[0] == 'D') {
            fields[nfields].length = 8;
        } else if (type_line[0] == 'L') {
            fields[nfields].length = 1;
        } else {
            int maxw = (type_line[0] == 'N') ? 19 : 254;
            printf("Width (1-%d): ", maxw);
            if (read_line(width_line, sizeof(width_line)) < 0) break;
            fields[nfields].length = atoi(width_line);
            if (fields[nfields].length < 1) fields[nfields].length = 1;
            if (fields[nfields].length > maxw) fields[nfields].length = maxw;

            if (type_line[0] == 'N') {
                printf("Decimals: ");
                if (read_line(dec_line, sizeof(dec_line)) < 0) break;
                fields[nfields].decimals = atoi(dec_line);
                if (fields[nfields].decimals >= fields[nfields].length)
                    fields[nfields].decimals = fields[nfields].length - 2;
                if (fields[nfields].decimals < 0) fields[nfields].decimals = 0;
            }
        }

        fields[nfields].offset = 0;
        nfields++;
    }

    if (nfields == 0) {
        printf("No fields defined.\n");
        return;
    }

    if (create_table_asked(filename, fields, nfields) < 0) {
        return;
    }

    /* Create .DBT memo file if any memo fields */
    {
        int mi;
        for (mi = 0; mi < nfields; mi++) {
            if (fields[mi].type == 'M') {
                dbf_memo_create(filename);
                break;
            }
        }
    }

    printf("Database %s created with %d field(s).\n", filename, nfields);
}

/* Clipper's CREATE, in a program (the dot prompt keeps dBASE III's
 * dialogue): CREATE <file> [NEW] [ALIAS a] makes a structure-extended
 * file (FIELD_NAME, FIELD_TYPE, FIELD_LEN, FIELD_DEC) and USEs it;
 * CREATE <file> FROM <ext> [NEW] [ALIAS a] builds the file the extended
 * one describes and USEs that.  Names may be (expr) or &macro (expanded
 * before this).  1 when handled. */
static int cmd_create_clipper(dbf_t *db, const char *arg) {
    char name[320], typed[320], from[320], alias[DBF_MAX_FIELD_NAME], use_line[720];
    const char *p = arg;
    int is_new = 0;
    (void)db;
    from[0] = alias[0] = '\0';
    if (cmd_name_arg(&p, name, sizeof(name)) != 0 || name[0] == '\0') return 1;
    str_copy(typed, name, sizeof typed);   /* USE'd by it: DBF() shows it so */
    for (;;) {
        p = skip_ws(p);
        if (*p == '\0') break;
        if (str_imatch(p, "FROM")) {
            p = skip_ws(p + 4);
            if (cmd_name_arg(&p, from, sizeof(from)) != 0) return 1;
        } else if (str_imatch(p, "ALIAS")) {
            p = skip_ws(p + 5);
            if (cmd_name_arg(&p, alias, sizeof(alias)) != 0) return 1;
        } else if (str_imatch(p, "NEW")) {
            p += 3;
            is_new = 1;
        } else if (str_imatch(p, "VIA")) {
            char driver[64];
            p = skip_ws(p + 3);
            if (cmd_name_arg(&p, driver, sizeof(driver)) != 0) return 1;
        } else break;
    }
    if (from[0] == '\0' && !prog_in_program()) return 0;   /* the dialogue */

    ensure_dbf_ext(name, sizeof(name));
    if (from[0]) {
        dbf_t ext;
        dbf_field_t fields[DBF_MAX_FIELDS];
        int n = 0, fi_name, fi_type, fi_len, fi_dec;
        uint32_t r;
        ensure_dbf_ext(from, sizeof(from));
        dbf_init(&ext);
        if (dbf_open(&ext, from) < 0) { file_not_found(from); return 1; }
        fi_name = dbf_find_field(&ext, "FIELD_NAME");
        fi_type = dbf_find_field(&ext, "FIELD_TYPE");
        fi_len = dbf_find_field(&ext, "FIELD_LEN");
        fi_dec = dbf_find_field(&ext, "FIELD_DEC");
        if (fi_name < 0 || fi_type < 0 || fi_len < 0) {
            dbf_close(&ext);
            prog_error_fmt(ERR_CANNOT_OPEN, "Not a structure-extended file: %s", from);
            return 1;
        }
        for (r = 1; r <= ext.record_count; r++) {
            char raw[256];
            if (dbf_read_record(&ext, r) < 0) break;
            if (ext.record_buf[0] == '*') continue;
            dbf_get_field_raw(&ext, fi_name, raw, sizeof(raw));
            trim_right(raw);
            if (raw[0] == '\0') continue;
            if (n == DBF_MAX_FIELDS) {   /* the fields past 128 were dropped, the table made */
                dbf_close(&ext);
                prog_error(ERR_CANNOT_CREATE, "Too many fields (128 at most)");
                return 1;
            }
            str_upper(raw);
            str_copy(fields[n].name, raw, DBF_MAX_FIELD_NAME);
            dbf_get_field_raw(&ext, fi_type, raw, sizeof(raw));
            fields[n].type = (char)toupper((unsigned char)raw[0]);
            dbf_get_field_raw(&ext, fi_len, raw, sizeof(raw));
            fields[n].length = atoi(raw);
            fields[n].decimals = 0;
            if (fi_dec >= 0) { dbf_get_field_raw(&ext, fi_dec, raw, sizeof(raw)); fields[n].decimals = atoi(raw); }
            if (fields[n].type == 'D') fields[n].length = 8;
            if (fields[n].type == 'L') fields[n].length = 1;
            if (fields[n].type == 'M') fields[n].length = 10;
            if (fields[n].length < 1) fields[n].length = 1;
            fields[n].offset = 0;
            n++;
        }
        dbf_close(&ext);
        if (n == 0) { prog_error(ERR_CANNOT_CREATE, "No fields defined"); return 1; }
        if (create_table_asked(name, fields, n) < 0) return 1;
        {
            int mi;
            for (mi = 0; mi < n; mi++) if (fields[mi].type == 'M') { dbf_memo_create(name); break; }
        }
    } else {
        dbf_field_t ext_fields[4];
        memset(ext_fields, 0, sizeof(ext_fields));
        str_copy(ext_fields[0].name, "FIELD_NAME", DBF_MAX_FIELD_NAME); ext_fields[0].type = 'C'; ext_fields[0].length = 10;
        str_copy(ext_fields[1].name, "FIELD_TYPE", DBF_MAX_FIELD_NAME); ext_fields[1].type = 'C'; ext_fields[1].length = 1;
        str_copy(ext_fields[2].name, "FIELD_LEN", DBF_MAX_FIELD_NAME);  ext_fields[2].type = 'N'; ext_fields[2].length = 3;
        str_copy(ext_fields[3].name, "FIELD_DEC", DBF_MAX_FIELD_NAME);  ext_fields[3].type = 'N'; ext_fields[3].length = 3;
        if (create_table_asked(name, ext_fields, 4) < 0) return 1;
    }
    snprintf(use_line, sizeof(use_line), "%s%s%s%s", typed, is_new ? " NEW" : "", alias[0] ? " ALIAS " : "", alias);
    cmd_use(cur_db(), use_line);
    return 1;
}

/* A command not as it should be written: dBASE III's "Syntax error."
 * (ERROR() 10), which ON ERROR takes and which stops a program with its
 * question; at the prompt our form of the command follows it, where
 * dBASE offers its help */
static void cmd_syntax(const char *usage) {
    prog_error(ERR_SYNTAX, "Syntax error");
    if (!prog_is_running() && usage) printf("Syntax: %s\n", usage);
}

/* ---- SELECT ---- */
static void cmd_select(const char *arg) {
    const char *p = skip_ws(arg);
    int idx;

    if (*p == '\0') {
        printf("Current work area: %d\n", area_get_current_idx() + 1);
        return;
    }

    /* SELECT (expr): a number or an alias name computed at run time */
    char computed[64];
    if (*p == '(') {
        value_t v;
        if (ast_eval_dynamic(p, &expr_ctx, &v) != 0) { report_expr_error(); return; }
        if (v.type == VAL_NUM) snprintf(computed, sizeof(computed), "%d", (int)v.num);
        else if (v.type == VAL_CHAR) str_copy(computed, val_text(&v), sizeof(computed));
        else { prog_error(ERR_ALIAS_NOT_FOUND, "Invalid work area"); return; }
        p = computed;
    }

    if (p[0] == '0' && (p[1] == '\0' || p[1] == ' ')) {   /* SELECT 0: the lowest unused area (Clipper) */
        for (idx = 0; idx < area_limit(); idx++) {
            if (area_get(idx) && !dbf_is_open(&area_get(idx)->db)) {
                area_set_current_idx(idx);
                return;
            }
        }
        prog_error(ERR_ALIAS_NOT_FOUND, "No free work area");
        return;
    }

    idx = area_resolve_alias(p);
    if (idx >= 0) {
        area_set_current_idx(idx);
        return;
    }

    /* an area past the last, or an alias not open (dBASE III's 17, 13) */
    prog_error(ERR_ALIAS_NOT_FOUND, isdigit((unsigned char)p[0]) ? "Cannot select requested database" : "Alias not found");
}

/* ---- Helper: report file-not-found error ---- */
static void file_not_found(const char *filename) {
    char buf[128];
    snprintf(buf, sizeof(buf), "File not found: %s", filename);
    prog_error(ERR_FILE_NOT_FOUND, buf);
}

/* Clipper's create error on a file (DBFNTX/1004 a table, 1006 an index;
 * TERM/2013 SET ALTERNATE's), the DOS error from errno, Retry and Default
 * on offer: 1 when the handler's .T. asks to try again */
static int create_error(const char *subsystem, int subcode, const char *filename) {
    int os = errno == EACCES ? 5 : errno == ENOENT ? 2 : errno == ENOTDIR ? 3 : 29;
    prog_error_detail(subsystem, 20, subcode, "Create error", filename, os, 1, 1);
    prog_error_fmt(ERR_CANNOT_CREATE, "Cannot create %s", filename);
    return prog_error_retry();
}

/* SET SAFETY as dBASE III asks (the interpreter; a compiled program and
 * XBASE_WIDTHS=clipper never ask): "TC.ndx already exists, overwrite it?
 * (Y/N)" before a command writes over a file -- the name with its
 * default extension as dBASE shows one it supplied.  Y goes on; N, in a
 * program, is an error reported by the question (Cancel, Ignore, or
 * Suspend), at the prompt the command undone.  1 to write, 0 not to. */
static int safety_yes(const char *question) {
    int c;
    cmd_output("\n");
    cmd_output(question);
    cmd_output(" (Y/N) ");
    fflush(stdout);
    for (;;) {
        c = screen_answer_key();
        if (c == 'Y' || c == 'y') { cmd_output("Yes"); return 1; }
        if (c < 0 || c == 'N' || c == 'n') { cmd_output("No"); return 0; }
    }
}

static int safety_ok_as(const char *filename, int as_typed) {
    char shown[300], q[340];
    size_t n;
    FILE *fp;
    if (!set_opts.safety || !val_dbase_widths()) return 1;
    if (!(fp = xb_fopen(filename, "rb"))) return 1;
    fclose(fp);
    str_copy(shown, filename, sizeof shown);
    n = strlen(shown);
    if (!as_typed && n > 4 && (strcasecmp(shown + n - 4, ".DBF") == 0 || strcasecmp(shown + n - 4, ".NDX") == 0 ||
                  strcasecmp(shown + n - 4, ".MEM") == 0 || strcasecmp(shown + n - 4, ".TXT") == 0))
        for (char *e = shown + n - 3; *e; e++) *e = (char)tolower((unsigned char)*e);
    snprintf(q, sizeof q, "%s already exists, overwrite it?", shown);
    if (safety_yes(q)) return 1;
    if (prog_is_running()) {
        snprintf(q, sizeof q, "%s already exists", shown);
        prog_error_bare(ERR_CANNOT_CREATE, q);
    }
    return 0;
}
static int safety_ok(const char *filename) { return safety_ok_as(filename, 0); }

/* A table a command makes (CREATE, COPY TO, SORT, TOTAL ...): SET SAFETY
 * asked first; DBCREATE() does not ask */
static int create_table_asked(const char *filename, dbf_field_t *fields, int nfields) {
    if (!safety_ok(filename)) return -1;
    return cmd_create_table(filename, fields, nfields);
}

/* dbf_create, a failure Clipper's create error: -1 when the table was not
 * made (the error raised, or the handler's default taken) */
int cmd_create_table(const char *filename, dbf_field_t *fields, int nfields) {
    while (dbf_create(filename, fields, nfields) < 0)
        if (!create_error("DBFNTX", 1004, filename)) return -1;
    return 0;
}

/* ---- Helper: report expression error via prog_error ---- */
static void report_expr_error(void) {
    if (expr_ctx.error) {
        prog_error(expr_error_code(expr_ctx.error), expr_ctx.error);
    }
}

/* ---- Helper: check if record should be skipped (SET DELETED) ---- */
static int skip_deleted(const char *rec_buf) {
    return (rec_buf[0] == '*' && set_opts.deleted);
}

/* No filter in the area: neither SET FILTER's text nor DBSETFILTER's block */
static void clear_filter(work_area_t *wa) {
    wa->filter_cond[0] = '\0';
    if (wa->filter_ast) { ast_free(wa->filter_ast); wa->filter_ast = NULL; }
    wa->filter_block = NULL;
}

/* ---- Helper: check if current record passes SET FILTER ---- */
/* Returns 1 if record passes (or no filter set), 0 if filtered out */
static int check_filter_all(dbf_t *db);

/* A filter sees every field, SET FIELDS or not (dBASE III PLUS) */
static int check_filter(dbf_t *db) {
    int saved = dbf_view_all, rc;
    dbf_view_all = 1;
    rc = check_filter_all(db);
    dbf_view_all = saved;
    return rc;
}

static int check_filter_all(dbf_t *db) {
    value_t cond;
    (void)db;
    if (cur_wa()->filter_block) {
        value_t b = block_value(cur_wa()->filter_block);
        if (ast_eval_block(&expr_ctx, &b, NULL, 0, &cond) != 0)
            return 1;  /* on error, pass through */
        return (cond.type == VAL_LOGIC && cond.logic);
    }
    if (cur_wa()->filter_cond[0] == '\0')
        return 1;
    if (cur_wa()->filter_ast) {
        if (ast_eval(cur_wa()->filter_ast, &expr_ctx, &cond) != 0)
            return 1;  /* on error, pass through */
    } else {
        if (ast_eval_dynamic(cur_wa()->filter_cond, &expr_ctx, &cond) != 0)
            return 1;  /* on error, pass through */
    }
    return (cond.type == VAL_LOGIC && cond.logic);
}

/* ---- USE ---- */
static void cmd_go(dbf_t *db, const char *arg);

/* A file or alias name in a command: a bare word, or (expr) evaluated at
 * run time, as Clipper allows wherever a name goes.  -1 after an error
 * (reported); the name is trimmed, a padded field being a usual source. */
static int cmd_name_arg(const char **pp, char *out, int size) {
    const char *p = skip_ws(*pp);
    out[0] = '\0';
    if (*p == '(') {
        value_t v;
        int n;
        if (ast_eval_adv(&expr_ctx, &p, &v) != 0 || v.type != VAL_CHAR) {
            if (expr_ctx.error) report_expr_error();
            else prog_error(ERR_SYNTAX, "A name was expected");
            *pp = p;
            return -1;
        }
        str_copy(out, skip_ws(val_text(&v)), size);
        n = (int)strlen(out);
        while (n > 0 && (out[n - 1] == ' ' || out[n - 1] == '\t')) out[--n] = '\0';
    } else {
        int i = 0;
        while (*p && *p != ' ' && *p != '\t' && *p != ',' && i < size - 1) out[i++] = *p++;
        out[i] = '\0';
    }
    *pp = p;
    return 0;
}

/* The indexes one area may have open: dBASE III's 7, Clipper's 15.  One
 * more is dBASE's error 28 and Clipper's DBFNTX/1027; those before it
 * stay open.  1 when there is room for another. */
static int index_room(work_area_t *wa, const char *filename) {
    if (wa->num_indexes < (val_dbase_widths() ? 7 : MAX_INDEXES)) return 1;
    if (!val_dbase_widths())
        prog_error_detail("DBFNTX", 31, 1027, "Limit exceeded", filename, 0, 0, 0);
    prog_error(ERR_TOO_MANY_INDEXES, val_dbase_widths() ? "Too many indices" : "Limit exceeded");
    return 0;
}


static void cmd_use(dbf_t *db, const char *arg) {
    char filename[320];   /* a resolved path, not a bare name (it was 64: a long directory truncated it) */
    char typed[320];
    const char *p;
    int i;
    work_area_t *wa = cur_wa();

    arg = skip_ws(arg);

    if (*arg == '\0') {
        if (dbf_is_open(db)) {
            dbf_close(db);
            close_all_indexes(wa);
            area_unlock(wa);
            area_close_format(wa);
            wa->alias[0] = '\0';
            wa->locate_cond[0] = '\0';
            wa->locate_while[0] = '\0';
            wa->locate_last_rec = 0;
            clear_filter(wa);
        }
        return;
    }

    /* The name, then Clipper's clauses in any order: NEW (the lowest free
     * area), SHARED / EXCLUSIVE / READONLY (one user here), VIA driver (one
     * driver here), INDEX list, ALIAS name.  Any name may be (expr),
     * computed at run time: DBU's USE (cDatabase) ALIAS (cAlias) EXCLUSIVE. */
    p = arg;
    if (cmd_name_arg(&p, filename, sizeof(filename)) != 0) return;
    str_copy(typed, filename, sizeof(typed));   /* the name as written, for an open error */
    if (filename[0] == '\0') {
        cmd_syntax("USE [filename] [INDEX idx] [ALIAS alias]");
        return;
    }

    ensure_dbf_ext(filename, sizeof(filename));

    {
        char resolved[320];
        if (cmd_resolve_file(filename, resolved, sizeof(resolved)) == 0)
            str_copy(filename, resolved, sizeof(filename));
    }

    {
        char alias_name[DBF_MAX_FIELD_NAME];
        char index_names[MAX_INDEXES + 1][64];
        int nindex = 0, k;
        alias_name[0] = '\0';
        for (;;) {
            p = skip_ws(p);
            if (*p == '\0') break;
            if (str_imatch(p, "NEW")) {
                p += 3;
                for (k = 0; k < area_limit(); k++) {
                    if (area_get(k) && !dbf_is_open(&area_get(k)->db)) { area_set_current_idx(k); break; }
                }
                wa = cur_wa();
                db = &wa->db;
            } else if (str_imatch(p, "SHARED")) p += 6;
            else if (str_imatch(p, "EXCLUSIVE")) p += 9;
            else if (str_imatch(p, "READONLY")) p += 8;
            else if (str_imatch(p, "VIA")) {
                char driver[64];
                p = skip_ws(p + 3);
                if (cmd_name_arg(&p, driver, sizeof(driver)) != 0) return;
            } else if (str_imatch(p, "INDEX")) {
                p = skip_ws(p + 5);
                for (;;) {
                    char nm[64];
                    if (cmd_name_arg(&p, nm, sizeof(nm)) != 0) return;
                    if (nm[0] && nindex <= MAX_INDEXES) str_copy(index_names[nindex++], nm, sizeof(index_names[0]));
                    p = skip_ws(p);
                    if (*p == ',') { p++; continue; }
                    break;
                }
            } else if (str_imatch(p, "ALIAS")) {
                p = skip_ws(p + 5);
                if (cmd_name_arg(&p, alias_name, sizeof(alias_name)) != 0) return;
            } else break;
        }

        if (val_dbase_widths()) {   /* open in another area: dBASE III's error 3 (Clipper opens it again) */
            for (k = 0; k < area_limit(); k++) {
                work_area_t *o = area_get(k);
                if (o && o != wa && dbf_is_open(&o->db) && strcasecmp(o->db.filename, filename) == 0) {
                    prog_error(ERR_FILE_IO, "File is already open");
                    return;
                }
            }
        }
        if (dbf_is_open(db)) {   /* the area the file goes into, now that NEW has had its say */
            dbf_close(db);
            close_all_indexes(wa);
            area_unlock(wa);
            area_close_format(wa);
            wa->alias[0] = '\0';
        }

        while (dbf_open(db, filename) < 0) {
            int dos = ll_dos_error(errno);   /* 4 when every file is open, not 2 */
            FILE *t = xb_fopen(filename, "rb");
            if (t) {   /* there, but no table: dBASE III's error 15, Clipper's DBFNTX/1012 */
                fclose(t);
                if (!val_dbase_widths())
                    prog_error_detail("DBFNTX", 32, 1012, "Corruption detected", filename, 0, 0, 0);
                prog_error(ERR_NOT_DBASE, val_dbase_widths() ? "Not a dBASE database" : "Corruption detected");
                return;
            }
            /* Clipper's open error: DBFNTX/1001 on the file, the DOS error,
             * Retry and Default on offer; the handler's .T. tries again */
            /* the file as the program named it, .dbf added when it has no
             * extension (Harbour's account, and Clipper's), raised in
             * DBUSEAREA(), the function Clipper's USE becomes */
            char named[340];
            snprintf(named, sizeof(named), "%s%s", typed, has_extension(typed) ? "" : ".dbf");
            prog_error_detail("DBFNTX", 21, 1001, "Open error", named, dos ? dos : 2, 1, 1);
            {
                char msg[128];
                snprintf(msg, sizeof(msg), "File not found: %s", filename);
                prog_error_cfunc("DBUSEAREA", msg);
            }
            file_not_found(filename);
            if (!prog_error_retry()) return;
        }

        dbf_view_on = 0;   /* a table opened turns SET FIELDS off (dBASE III PLUS) */
        /* Set alias to filename stem */
        filename_stem(filename, wa->alias, sizeof(wa->alias));
        snprintf(wa->named, sizeof(wa->named), "%s%s", typed, has_extension(typed) ? "" : ".dbf");

        for (k = 0; k < nindex; k++) {
            char ndxfile[64];
            int slot = wa->num_indexes;
            str_copy(ndxfile, index_names[k], sizeof(ndxfile));
            ensure_ndx_ext(ndxfile, sizeof(ndxfile));
            if (!index_room(wa, ndxfile)) break;
            if (index_read(&wa->indexes[slot], ndxfile) == 0) {
                wa->indexes[slot].codepage = wa->db.codepage;   /* its keys are the table's bytes */
                index_compile_key_ast(&wa->indexes[slot], &memvar_store);
                wa->num_indexes++;
            } else {
                prog_error_fmt(ERR_CANNOT_OPEN, "Cannot open index: %s", ndxfile);
            }
        }
        if (wa->num_indexes > 0)
            wa->order = 1;

        if (alias_name[0]) {
            str_copy(wa->alias, alias_name, sizeof(wa->alias));
            str_upper(wa->alias);
        }
    }

    /* Reset navigation state */
    expr_ctx.eof_flag = 0;
    expr_ctx.bof_flag = 0;
    expr_ctx.found = 0;
    wa->locate_cond[0] = '\0';
    wa->locate_while[0] = '\0';
    wa->locate_last_rec = 0;

    /* USE positions at the first record (in index order), as dBASE does;
     * it used to leave no current record, and a field read before any
     * movement failed as an unknown variable.  An empty table opens on the
     * record past the end, EOF() and BOF() both true */
    cmd_go(db, "TOP");

}

/* ---- APPEND BLANK ---- */
static void cmd_append_blank(dbf_t *db) {
    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (dbf_append_blank_ex(db, wa_writes_eager(db)) < 0) {
        prog_error(ERR_FILE_IO, "Error appending record");
        return;
    }

    indexes_insert_current(db);
    indexes_flush_all();

    expr_ctx.eof_flag = 0;
    expr_ctx.bof_flag = 0;
}

/* ---- GO / GOTO ---- */
static void cmd_go(dbf_t *db, const char *arg) {
    const char *p;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    p = skip_ws(arg);

    if (str_imatch(p, "TOP")) {
        if (db->record_count == 0) {   /* no error: the record past the end, EOF() and BOF() */
            dbf_move_eof(db);
            expr_ctx.eof_flag = 1;
            expr_ctx.bof_flag = 1;
            return;
        }
        {
            index_t *idx = controlling_index();
            if (idx) {
                uint32_t rec;
                index_top(idx);
                rec = index_current_recno(idx);
                if (rec > 0) dbf_read_record(db, rec);
                /* Advance past filtered records */
                while (rec > 0 && (!check_filter(db) || skip_deleted(db->record_buf))) {
                    if (index_next(idx) < 0) {
                        expr_ctx.eof_flag = 1;
                        dbf_move_eof(db);
                        return;
                    }
                    rec = index_current_recno(idx);
                    if (rec > 0) dbf_read_record(db, rec);
                }
            } else {
                uint32_t r;
                dbf_read_record(db, 1);
                /* Advance past filtered records */
                for (r = 1; r <= db->record_count; r++) {
                    dbf_read_record(db, r);
                    if (!skip_deleted(db->record_buf) && check_filter(db))
                        break;
                }
                if (r > db->record_count) {
                    expr_ctx.eof_flag = 1;
                    dbf_move_eof(db);
                    return;
                }
            }
        }
        expr_ctx.eof_flag = 0;
        expr_ctx.bof_flag = 0;
        return;
    }

    if (str_imatch(p, "BOTTOM")) {
        if (db->record_count == 0) {   /* no error: the record past the end, EOF() and BOF() */
            dbf_move_eof(db);
            expr_ctx.eof_flag = 1;
            expr_ctx.bof_flag = 1;
            return;
        }
        {
            index_t *idx = controlling_index();
            if (idx) {
                uint32_t rec;
                index_bottom(idx);
                rec = index_current_recno(idx);
                if (rec > 0) dbf_read_record(db, rec);
                /* Back up past filtered records */
                while (rec > 0 && (!check_filter(db) || skip_deleted(db->record_buf))) {
                    if (index_prev(idx) < 0) {
                        expr_ctx.bof_flag = 1;
                        return;
                    }
                    rec = index_current_recno(idx);
                    if (rec > 0) dbf_read_record(db, rec);
                }
            } else {
                uint32_t r;
                /* Scan backward for last matching record */
                for (r = db->record_count; r >= 1; r--) {
                    dbf_read_record(db, r);
                    if (!skip_deleted(db->record_buf) && check_filter(db))
                        break;
                }
                if (r < 1) {
                    expr_ctx.bof_flag = 1;
                    return;
                }
            }
        }
        expr_ctx.eof_flag = 0;
        expr_ctx.bof_flag = 0;
        return;
    }

    /* GO [RECORD] n -- n an expression (DBU's goto nWhich) */
    {
        int n;
        value_t v;
        if (str_imatch(p, "RECORD")) p = skip_ws(p + 6);
        if (ast_eval_dynamic(p, &expr_ctx, &v) == 0 && v.type == VAL_NUM) n = (int)v.num;
        else { expr_ctx.error = NULL; n = atoi(p); }
        if (n < 1 || (uint32_t)n > db->record_count) {
            /* Clipper (the guide's DBGOTO()): no error, the record past the
             * end, EOF() and BOF() both true.  dBASE III: the error, after
             * which it is at the end, or for a number below 1 on the first
             * record with BOF() true (it stayed where it was, and a fresh
             * Clipper program stopped with a bound error) */
            if (!val_dbase_widths() || n > (int)db->record_count || db->record_count == 0) {
                dbf_move_eof(db);
                expr_ctx.eof_flag = 1;
                expr_ctx.bof_flag = !val_dbase_widths() || db->record_count == 0;
            } else {
                dbf_read_record(db, 1);
                expr_ctx.eof_flag = 0;
                expr_ctx.bof_flag = 1;
            }
            if (val_dbase_widths()) prog_error(ERR_RECORD_RANGE, "Record out of range");
            return;
        }
        dbf_read_record(db, (uint32_t)n);
        expr_ctx.eof_flag = 0;
        expr_ctx.bof_flag = 0;
        if (val_dbase_widths() && controlling_index() && !index_sync(controlling_index(), db)) {
            /* dBASE III's: a record UNIQUE left out of the index is not
             * gone to, and it is at the end; Clipper goes there */
            dbf_move_eof(db);
            expr_ctx.eof_flag = 1;
            prog_error(ERR_NOT_IN_INDEX, "Record is not in index");
        }
    }
}

/* ---- SKIP ---- */
static void cmd_skip_move(dbf_t *db, const char *arg);

/* SKIP, and with TALK dBASE III's "Record No." -- the record past the end
 * when it went there */
static void cmd_skip(dbf_t *db, const char *arg) {
    cmd_skip_move(db, arg);
    if (talk_dbase() && dbf_is_open(db))
        talk_line("Record No.%7d", expr_ctx.eof_flag ? (int)db->record_count + 1 : (int)db->current_record);
}

static void cmd_skip_move(dbf_t *db, const char *arg) {
    const char *p;
    int n;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    p = skip_ws(arg);
    if (*p == '\0') {
        n = 1;
    } else {
        value_t v;   /* an expression: SKIP -nStep */
        if (ast_eval_dynamic(p, &expr_ctx, &v) == 0 && v.type == VAL_NUM) n = (int)v.num;
        else { expr_ctx.error = NULL; n = atoi(p); }
    }
    /* dBASE III: past the end, or before the beginning, already -- an
     * error, the pointer where it was (Clipper, and DBSKIP(): none) */
    if (val_dbase_widths() && n > 0 && expr_ctx.eof_flag) {
        prog_error(ERR_EOF_HIT, "End of file encountered");
        return;
    }
    if (val_dbase_widths() && n < 0 && expr_ctx.bof_flag) {
        prog_error(ERR_BOF_HIT, "Beginning of file encountered");
        return;
    }

    /* Index-ordered skip */
    {
        index_t *idx = controlling_index();
    if (idx) {
        int i, found;
        uint32_t rec;

        if (!expr_ctx.eof_flag) index_sync(idx, db);

        if (n > 0) {
            for (i = 0; i < n; i++) {
                found = 0;
                while (!found) {
                    if (index_next(idx) < 0) {
                        expr_ctx.eof_flag = 1;
                        expr_ctx.bof_flag = 0;
                        dbf_move_eof(db);
                        return;
                    }
                    rec = index_current_recno(idx);
                    if (rec > 0) dbf_read_record(db, rec);
                    if (!skip_deleted(db->record_buf) && check_filter(db))
                        found = 1;
                }
            }
        } else if (n < 0) {
            for (i = 0; i < -n; i++) {
                found = 0;
                while (!found) {
                    if (index_prev(idx) < 0) {
                        index_top(idx);
                        rec = index_current_recno(idx);
                        if (rec > 0) dbf_read_record(db, rec);
                        expr_ctx.bof_flag = 1;
                        expr_ctx.eof_flag = 0;
                        return;
                    }
                    rec = index_current_recno(idx);
                    if (rec > 0) dbf_read_record(db, rec);
                    if (!skip_deleted(db->record_buf) && check_filter(db))
                        found = 1;
                }
            }
        }

        rec = index_current_recno(idx);
        if (rec > 0) {
            dbf_read_record(db, rec);
            expr_ctx.eof_flag = 0;
            expr_ctx.bof_flag = 0;
        }
        return;
    }
    }

    /* Physical order skip */
    {
        int32_t target;
        int dir = (n > 0) ? 1 : -1;
        int remaining = (n > 0) ? n : -n;

        if (db->current_record == 0) {
            if (db->record_count == 0) {
                expr_ctx.eof_flag = 1;
                return;
            }
            dbf_read_record(db, 1);
            expr_ctx.eof_flag = 0;
            expr_ctx.bof_flag = 0;
            if (n > 0 && !skip_deleted(db->record_buf) && check_filter(db)) {
                remaining--;
            }
            if (remaining == 0) return;
        }

        target = (int32_t)db->current_record;
        while (remaining > 0) {
            target += dir;
            if (target < 1) {
                dbf_read_record(db, 1);
                expr_ctx.bof_flag = 1;
                expr_ctx.eof_flag = 0;
                return;
            }
            if ((uint32_t)target > db->record_count) {
                expr_ctx.eof_flag = 1;
                expr_ctx.bof_flag = 0;
                dbf_move_eof(db);
                return;
            }
            dbf_read_record(db, (uint32_t)target);
            if (!skip_deleted(db->record_buf) && check_filter(db))
                remaining--;
        }
        expr_ctx.eof_flag = 0;
        expr_ctx.bof_flag = 0;
    }
}

/* ---- Scope infrastructure ---- */

void clause_init(clause_t *c) {
    memset(c, 0, sizeof(*c));
    c->scope.type = SCOPE_DEFAULT;
    c->has_scope = 0;
}

/* The scope a command has when none is given: REST with a WHILE (from
 * the record the pointer is on -- it was ALL, so COUNT WHILE counted, and
 * REPLACE WHILE replaced, the records before it), ALL with a FOR, else
 * the command's own (ALL, or the record the pointer is on).  dBASE III,
 * and FoxPro's SCAN, alike. */
void clause_default_scope(clause_t *c) {
    if (c->has_scope) return;
    if (c->while_cond[0]) c->scope.type = SCOPE_REST;
    else if (c->for_cond[0]) c->scope.type = SCOPE_ALL;
    else if (c->scope.type == SCOPE_ALL_DEFAULT) c->scope.type = SCOPE_ALL;
    else if (c->scope.type == SCOPE_DEFAULT) {
        c->scope.type = SCOPE_NEXT;
        c->scope.count = 1;
    }
}

void clause_compile(clause_t *c, memvar_store_t *store) {
    const char *error;
    if (c->for_cond[0] && !c->for_ast && !strchr(c->for_cond, '&')) {
        c->for_ast = ast_compile(c->for_cond, store, &error);
    }
    if (c->while_cond[0] && !c->while_ast && !strchr(c->while_cond, '&')) {
        c->while_ast = ast_compile(c->while_cond, store, &error);
    }
}

void clause_free_ast(clause_t *c) {
    if (c->for_ast) { ast_free(c->for_ast); c->for_ast = NULL; }
    if (c->while_ast) { ast_free(c->while_ast); c->while_ast = NULL; }
}

static int consume_filename(lexer_t *l, char *out, int size) {
    const char *p = l->token_start;
    const char *start;
    int len = 0;
    char quote;

    p = skip_ws(p);
    if (*p == '\0') return -1;

    if (*p == '"' || *p == '\'') {
        quote = *p++;
        start = p;
        while (*p && *p != quote) p++;
        len = (int)(p - start);
        if (*p == quote) p++;
    } else {
        start = p;
        while (*p && *p != ' ' && *p != '\t') p++;
        len = (int)(p - start);
    }

    if (len >= size) len = size - 1;
    memcpy(out, start, len);
    out[len] = '\0';

    lexer_init_ext(l, p, l->store);
    return 0;
}

/* Parse common dBase clauses (FOR, WHILE, TO PRINT, TO FILE, OFF, etc.)
   Returns 0 on success. Consumes tokens until end of line or unknown keyword. */
int parse_clauses(lexer_t *l, clause_t *c) {
    while (l->current.type != TOK_EOF) {
        if (cmd_kw(l, "FOR")) {
            lex_next(l);
            const char *cond = lex_src(l), *start = cond;   /* the line's text: FOR &c TO n lost its TO from the expansion */
            value_t dummy;
            ast_eval_adv(&expr_ctx, &start, &dummy);
            int len = (int)(start - cond);
            if (len > (int)sizeof(c->for_cond) - 1) len = sizeof(c->for_cond) - 1;
            memcpy(c->for_cond, cond, len);
            c->for_cond[len] = '\0';
            lexer_init_ext(l, start, l->store);
        } else if (cmd_kw(l, "WHILE")) {
            lex_next(l);
            const char *cond = lex_src(l), *start = cond;   /* the line's text: FOR &c TO n lost its TO from the expansion */
            value_t dummy;
            ast_eval_adv(&expr_ctx, &start, &dummy);
            int len = (int)(start - cond);
            if (len > (int)sizeof(c->while_cond) - 1) len = sizeof(c->while_cond) - 1;
            memcpy(c->while_cond, cond, len);
            c->while_cond[len] = '\0';
            lexer_init_ext(l, start, l->store);
        } else if (cmd_kw(l, "TO")) {
            lex_next(l);
            if (cmd_kw(l, "PRINT")) {
                c->to_print = 1;
                lex_next(l);
            } else if (cmd_kw(l, "FILE")) {
                lex_next(l);
                if (consume_filename(l, c->to_file, sizeof(c->to_file)) < 0)
                    return -1;
            } else if (l->current.type == TOK_IDENT) {
                /* TO <variable> for COUNT/SUM/AVERAGE */
                str_copy(c->to_var, l->current.text, sizeof(c->to_var));
                lex_next(l);
            } else {
                return -1; /* Unknown TO clause */
            }
        } else if (cmd_kw(l, "OFF")) {
            c->off = 1;
            lex_next(l);
        } else if (cmd_kw(l, "PLAIN")) {
            c->plain = 1;
            lex_next(l);
        } else if (cmd_kw(l, "SUMMARY")) {
            c->summary = 1;
            lex_next(l);
        } else if (cmd_kw(l, "NOEJECT")) {
            c->noeject = 1;
            lex_next(l);
        } else if (cmd_kw(l, "NOCONSOLE")) {
            c->noconsole = 1;
            lex_next(l);
        } else if (cmd_kw(l, "SAMPLE")) {
            c->sample = 1;
            lex_next(l);
        } else if (cmd_kw(l, "HEADING")) {
            /* HEADING <expC>: a string, or an expression for one (only a
             * literal was taken; a variable's name was a syntax error) */
            const char *at;
            value_t v;
            lex_next(l);
            at = lex_src(l);
            if (ast_eval_adv(&expr_ctx, &at, &v) != 0) {
                report_expr_error();
                return -1;
            }
            if (v.type != VAL_CHAR) {
                prog_error(ERR_TYPE_MISMATCH, "Data type mismatch");
                return -1;
            }
            str_copy(c->heading, val_text(&v), sizeof(c->heading));
            lexer_init_ext(l, at, l->store);
        } else if (cmd_kw(l, "ALL")) {
            c->scope.type = SCOPE_ALL;
            c->has_scope = 1;
            lex_next(l);
        } else if (cmd_kw(l, "NEXT") || cmd_kw(l, "RECORD")) {
            /* NEXT <expN>, RECORD <expN>: a number or an expression (only a
             * number was: LIST NEXT k listed k beside every record) */
            int is_next = cmd_kw(l, "NEXT");
            const char *at;
            value_t v;
            lex_next(l);
            at = lex_src(l);
            if (ast_eval_adv(&expr_ctx, &at, &v) != 0) {
                report_expr_error();
                return -1;
            }
            if (v.type != VAL_NUM) {
                prog_error(ERR_TYPE_MISMATCH, "Data type mismatch");
                return -1;
            }
            c->scope.type = is_next ? SCOPE_NEXT : SCOPE_RECORD;
            c->scope.count = v.num < 0 ? 0 : (uint32_t)v.num;
            c->has_scope = 1;
            lexer_init_ext(l, at, l->store);
        } else if (cmd_kw(l, "REST")) {
            c->scope.type = SCOPE_REST;
            c->has_scope = 1;
            lex_next(l);
        } else {
            /* Unknown token - might be field list or syntax error */
            return 0;
        }
    }
    return 0;
}

typedef int (*record_callback_t)(dbf_t *db, uint32_t recno, void *userdata);

typedef enum {
    REC_CONTINUE = 0,
    REC_STOP = 1,
    REC_ERROR = -1
} record_result_t;

#define PROC_USE_FILTER        0x01
#define PROC_SKIP_DELETED_SET  0x02
#define PROC_SKIP_DELETED_ANY  0x04
#define PROC_REQUIRE_DELETED   0x08
#define PROC_LEAVE_ON_MATCH    0x10

/* Generic record processor for commands with scope/FOR/WHILE.
   Handles index traversal if active. Returns number of records processed. */
/* Why process_records' last walk ended: SORT, which dBASE III leaves a
 * record further on after NEXT n */
static enum { WALK_END, WALK_LIMIT, WALK_WHILE, WALK_STOP } walk_end;

/* Whether a walk passes over the record it is on, as SKIP passes it (SET
 * DELETED, the filter), so that NEXT does not count it -- all but the
 * record NEXT, REST and RECORD begin at, which is taken as it stands: GO
 * puts the pointer on a record the filter hides, and dBASE III's LIST NEXT
 * 2 lists it (Clipper's scope, a DBSKIP() walk, starts there too).
 * *at_start: that record still to come (cleared here). */
static int walk_passes_over(dbf_t *db, int flags, int *at_start) {
    if (*at_start) { *at_start = 0; return 0; }
    if ((flags & (PROC_SKIP_DELETED_SET | PROC_SKIP_DELETED_ANY)) && skip_deleted(db->record_buf))
        return 1;
    return (flags & PROC_USE_FILTER) && !check_filter(db);
}

static int scope_starts_here(const clause_t *c) {
    return c->scope.type == SCOPE_NEXT || c->scope.type == SCOPE_REST || c->scope.type == SCOPE_RECORD;
}

static int process_records(dbf_t *db, clause_t *c, int flags, record_callback_t cb, void *userdata) {
    index_t *idx = controlling_index();
    uint32_t remaining = 0xFFFFFFFF;
    int has_limit = 0;
    int count = 0, visited = 0;
    uint32_t last_matched = 0;
    /* where it stood: an expression that fails at the first record leaves
     * the table there, as dBASE III, which finds its names before it moves */
    uint32_t start_rec = db->current_record;
    int start_eof = expr_ctx.eof_flag, start_bof = expr_ctx.bof_flag;

    /* Compile clause ASTs (parse once, evaluate many) */
    clause_compile(c, &memvar_store);

    /* Default scope logic:
       If no explicit scope was parsed, but a FOR was present, dBase defaults to ALL.
       Otherwise, use the command-provided default (usually provided in c->scope before parse_clauses).
    */
    clause_default_scope(c);

    /* Initial positioning */
    if (c->scope.type == SCOPE_ALL) {
        if (idx) index_top(idx);
        else dbf_read_record(db, 1);
        expr_ctx.eof_flag = 0;
        expr_ctx.bof_flag = 0;
    } else if (c->scope.type == SCOPE_RECORD) {
        dbf_read_record(db, c->scope.count);
        remaining = 1;
        has_limit = 1;
        expr_ctx.eof_flag = 0;
    } else if (c->scope.type == SCOPE_NEXT) {
        remaining = c->scope.count;
        has_limit = 1;
    }
    /* REST and NEXT begin at the current record; one the index does not
     * hold (UNIQUE left it out) first, then the keys after its own */
    int off_index = idx && c->scope.type != SCOPE_ALL && !expr_ctx.eof_flag &&
                    !index_sync(idx, db);
    walk_end = WALK_END;
    int at_start = scope_starts_here(c);

    while (!expr_ctx.eof_flag && (!has_limit || remaining > 0)) {
        uint32_t current_rec = off_index ? db->current_record
                             : idx ? index_current_recno(idx) : db->current_record;
        if (current_rec == 0 || current_rec > db->record_count) break;

        dbf_read_record(db, current_rec);
        follow_relations();   /* the related tables with it, as SKIP moves them */

        /* A record SET DELETED or the filter hides is passed over, as SKIP
         * passes it, and not counted by NEXT; WHILE is asked of every
         * other, whether FOR takes it or not (it was asked only of those
         * FOR took: COUNT FOR n < 4 WHILE n < 6 went on past the record
         * WHILE stops at) */
        int hidden = walk_passes_over(db, flags, &at_start);
        int matched = !hidden;
        if (matched && c->while_ast) {
            value_t cond;
            if (ast_eval(c->while_ast, &expr_ctx, &cond) != 0) { report_expr_error(); count = -1; goto cleanup; }
            if (cond.type != VAL_LOGIC || !cond.logic) { walk_end = WALK_WHILE; break; }
        } else if (matched && c->while_cond[0]) {
            value_t cond;
            if (ast_eval_dynamic(c->while_cond, &expr_ctx, &cond) != 0) { report_expr_error(); count = -1; goto cleanup; }
            if (cond.type != VAL_LOGIC || !cond.logic) { walk_end = WALK_WHILE; break; }
        }
        if (matched && (flags & PROC_SKIP_DELETED_ANY)) {
            if (db->record_buf[0] == '*') matched = 0;
        }
        if (matched && (flags & PROC_REQUIRE_DELETED)) {
            if (db->record_buf[0] != '*') matched = 0;
        }

        if (matched && c->for_ast) {
            value_t cond;
            if (ast_eval(c->for_ast, &expr_ctx, &cond) != 0) { report_expr_error(); count = -1; goto cleanup; }
            if (cond.type != VAL_LOGIC || !cond.logic) matched = 0;
        } else if (matched && c->for_cond[0]) {
            value_t cond;
            if (ast_eval_dynamic(c->for_cond, &expr_ctx, &cond) != 0) { report_expr_error(); count = -1; goto cleanup; }
            if (cond.type != VAL_LOGIC || !cond.logic) matched = 0;
        }

        if (matched) {
            int cb_result;
            last_matched = current_rec;
            cb_result = cb(db, current_rec, userdata);
            if (cb_result == REC_ERROR) { count = -1; goto cleanup; }
            count++;
            if (cb_result == REC_STOP) { walk_end = WALK_STOP; break; }
        }

        /* NEXT n counts the records it comes to, FOR or not -- not those
         * passed over (SET DELETED ON: LIST NEXT 3 listed two of them) --
         * and leaves the pointer on the last (it counted those FOR took,
         * and went on one: COUNT NEXT 2 FOR .F. walked the file to its end) */
        if (has_limit && !hidden && --remaining == 0) { walk_end = WALK_LIMIT; break; }

        /* Advance: past the last, the record past the end */
        if (off_index) {   /* the cursor is on the next key already */
            off_index = 0;
            if (index_current_recno(idx) == 0) { expr_ctx.eof_flag = 1; dbf_move_eof(db); }
        } else if (idx) {
            if (index_next(idx) < 0) { expr_ctx.eof_flag = 1; dbf_move_eof(db); }
        } else {
            if (current_rec >= db->record_count) { expr_ctx.eof_flag = 1; dbf_move_eof(db); }
            else dbf_read_record(db, current_rec + 1);
        }
        if (c->scope.type == SCOPE_RECORD) break;
        visited++;
    }

    /* LOCATE and CONTINUE: on the record found */
    if ((flags & PROC_LEAVE_ON_MATCH) && last_matched > 0) {
        dbf_read_record(db, last_matched);
        expr_ctx.eof_flag = 0;
    }
    follow_relations();   /* where the walk left the table */

cleanup:
    if (count < 0 && visited == 0 && val_dbase_widths()) {
        if (start_rec >= 1 && start_rec <= db->record_count) dbf_read_record(db, start_rec);
        else dbf_move_eof(db);
        expr_ctx.eof_flag = start_eof;
        expr_ctx.bof_flag = start_bof;
        follow_relations();
    }
    clause_free_ast(c);
    return count;
}

int scope_bounds(dbf_t *db, const scope_t *s, uint32_t *start, uint32_t *end) {
    switch (s->type) {
    case SCOPE_DEFAULT:
        *start = (db->current_record > 0) ? db->current_record : 1;
        *end = *start;
        break;
    case SCOPE_ALL_DEFAULT:
        *start = 1;
        *end = db->record_count;
        break;
    case SCOPE_ALL:
        *start = 1;
        *end = db->record_count;
        break;
    case SCOPE_REST:
        *start = (db->current_record > 0) ? db->current_record : 1;
        *end = db->record_count;
        break;
    case SCOPE_RECORD:
        if (s->count < 1 || s->count > db->record_count) return -1;
        *start = s->count;
        *end = s->count;
        break;
    case SCOPE_NEXT:
        *start = (db->current_record > 0) ? db->current_record : 1;
        *end = *start + s->count - 1;
        if (*end > db->record_count) *end = db->record_count;
        break;
    }
    return 0;
}

/* A scope's records in the order dBASE walks them: the controlling
 * index's, stepped live as SKIP steps it (a key changed on the way moves
 * the walk, as it does there), else record numbers.  COPY TO and SCAN
 * walked record numbers under an index (Teacher's Pet's grade report,
 * held to its Quicksilver build, printed its grades out of order).
 * rec_cursor_first gives the first record, 0 when there is none. */
uint32_t rec_cursor_first(rec_cursor_t *rc, dbf_t *db, const scope_t *s) {
    uint32_t start, end, r;
    memset(rc, 0, sizeof(*rc));
    rc->to_eof = s->type == SCOPE_ALL || s->type == SCOPE_ALL_DEFAULT || s->type == SCOPE_REST;
    rc->idx = s->type == SCOPE_RECORD ? NULL : controlling_index();
    if (!rc->idx) {
        if (scope_bounds(db, s, &start, &end) < 0 || start < 1 || start > end || start > db->record_count) return 0;
        rc->cur = start;
        rc->end = end;
        if (s->type == SCOPE_NEXT) {   /* counted in records in view, not numbers */
            rc->end = db->record_count;
            rc->limited = 1;
            rc->remaining = s->count - 1;
        }
        return start;
    }
    switch (s->type) {
    case SCOPE_ALL: case SCOPE_ALL_DEFAULT:
        index_top(rc->idx);
        break;
    case SCOPE_NEXT: case SCOPE_DEFAULT:
        rc->limited = 1;
        rc->remaining = s->type == SCOPE_NEXT ? s->count : 1;
        /* fall through: from the current record */
    default:
        if (db->current_record == 0 || db->current_record > db->record_count) return 0;
        if (!index_sync(rc->idx, db)) {   /* not in the index: it, then the keys after its own */
            if (rc->limited) rc->remaining--;
            return db->current_record;
        }
        break;
    }
    r = index_current_recno(rc->idx);
    if (r == 0 || r > db->record_count || (rc->limited && rc->remaining == 0)) return 0;
    if (rc->limited) rc->remaining--;
    return r;
}

/* The next record from the current one -- where the walk's body left the
 * pointer, as SCAN's SKIP steps from it */
uint32_t rec_cursor_next(rec_cursor_t *rc, dbf_t *db) {
    uint32_t r;
    if (db->current_record == 0 || db->current_record > db->record_count) return 0;
    if (rc->limited && rc->remaining == 0) return 0;
    if (!rc->idx) {
        /* past the records SKIP passes over (SET DELETED, the filter): NEXT
         * counts those in view (SCAN NEXT 3 over a deleted record took two) */
        rc->cur = db->current_record;
        do {
            if (rc->cur >= rc->end || rc->cur >= db->record_count) return 0;
            dbf_read_record(db, ++rc->cur);
        } while (skip_deleted(db->record_buf) || !check_filter(db));
        if (rc->limited) rc->remaining--;
        return rc->cur;
    }
    {
        /* from a record the index does not hold, the cursor is on the next
         * key already */
        int step = index_sync(rc->idx, db);
        for (;;) {
            if (step && index_next(rc->idx) < 0) return 0;
            step = 1;
            r = index_current_recno(rc->idx);
            if (r == 0 || r > db->record_count) return 0;
            dbf_read_record(db, r);
            if (!skip_deleted(db->record_buf) && check_filter(db)) break;
        }
    }
    if (rc->limited) rc->remaining--;
    return r;
}

void rec_cursor_done(rec_cursor_t *rc, dbf_t *db) {
    if (!rc->to_eof) return;
    dbf_move_eof(db);
    expr_ctx.eof_flag = 1;
}

static int locate_cb(dbf_t *db, uint32_t recno, void *userdata) {
    (void)db;
    cur_wa()->locate_last_rec = recno;
    expr_ctx.found = 1;
    if (talk_dbase()) talk_line("Record =%8d", (int)recno);
    return REC_STOP; /* Stop after first match */
}

/* ---- LOCATE [scope] FOR ---- */
static void cmd_locate(dbf_t *db, lexer_t *l) {
    clause_t c;
    int count;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;
    if (parse_clauses(l, &c) < 0) return;

    if (c.for_cond[0] == '\0') {
        cmd_syntax("LOCATE [scope] FOR <condition>");
        return;
    }

    /* Save for CONTINUE */
    str_copy(cur_wa()->locate_cond, c.for_cond, sizeof(cur_wa()->locate_cond));
    str_copy(cur_wa()->locate_while, c.while_cond, sizeof(cur_wa()->locate_while));
    expr_ctx.found = 0;

    count = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET | PROC_LEAVE_ON_MATCH, locate_cb, NULL);
    if (count < 0) return;
    if (count == 0) {
        /* where the scope ended: the end of the file, the last of NEXT n,
         * the record WHILE stopped at (it went to the end of the file) */
        expr_ctx.found = 0;
        cur_wa()->locate_last_rec = 0;
        if (talk_dbase()) talk_line("End of LOCATE scope");
    }
}

/* ---- CONTINUE ---- */
static void cmd_continue(dbf_t *db) {
    clause_t c;
    int count;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (cur_wa()->locate_cond[0] == '\0') {   /* dBASE III's error 42; Clipper's CONTINUE does nothing */
        if (val_dbase_widths()) prog_error(ERR_SYNTAX, "CONTINUE without LOCATE");
        return;
    }

    clause_init(&c);
    c.scope.type = SCOPE_REST;
    c.has_scope = 1;
    str_copy(c.for_cond, cur_wa()->locate_cond, sizeof(c.for_cond));
    /* LOCATE's WHILE still holds in dBASE III; in Clipper only its FOR does
     * ("Both the <scope> and the WHILE condition apply only to the initial
     * LOCATE") */
    if (val_dbase_widths())
        str_copy(c.while_cond, cur_wa()->locate_while, sizeof(c.while_cond));

    /* CONTINUE starts from the NEXT record, in the index's order when one
     * controls; a miss leaves the pointer at EOF */
    {
        index_t *idx = controlling_index();
        int at_end = db->current_record == 0 || db->current_record > db->record_count;
        if (idx && !at_end) {
            index_sync(idx, db);
            at_end = index_next(idx) < 0;
            if (!at_end) dbf_read_record(db, index_current_recno(idx));
        } else if (!idx && !at_end) {
            at_end = db->current_record >= db->record_count;
            if (!at_end) dbf_read_record(db, db->current_record + 1);
        }
        if (!at_end) {
            expr_ctx.eof_flag = 0;
            expr_ctx.found = 0;
            count = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET | PROC_LEAVE_ON_MATCH, locate_cb, NULL);
            if (count < 0) return;
            if (count > 0) return;
            if (!expr_ctx.eof_flag) {   /* WHILE stopped it: there it stays */
                if (talk_dbase()) talk_line("End of LOCATE scope");
                return;
            }
        }
    }
    dbf_move_eof(db);
    expr_ctx.found = 0;
    expr_ctx.eof_flag = 1;
    if (talk_dbase()) talk_line("End of LOCATE scope");
}

/* ---- COUNT [scope] [FOR cond] ---- */
static int count_cb(dbf_t *db, uint32_t recno, void *userdata) {
    (void)db; (void)recno; (void)userdata;
    return REC_CONTINUE; /* Just counting matches */
}

static void cmd_count(dbf_t *db, lexer_t *l) {
    clause_t c;
    int count;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;
    if (parse_clauses(l, &c) < 0) return;

    count = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET, count_cb, NULL);
    if (count < 0) return;
    if (talk_dbase()) talk_records(count, "");
    if (c.to_var[0]) {
        value_t v = val_num((double)count);
        memvar_set(&memvar_store, c.to_var, &v);
    }
}

/* SUM and AVERAGE, dBASE III's: a list of numeric expressions (every
 * numeric field when none is given), the clauses, and TO a list of
 * variables.  A total keeps its expression's decimals (a field N(7,3)
 * sums to three); an average does too in the interpreter, as dBASE's
 * (AVERAGE of an N(5) field holding 20 and 31 shows 26, and is 25.5),
 * and has SET DECIMALS in a compiled program, as Clipper's. */
#define MAX_AGG_EXPRS DBF_MAX_FIELDS   /* SUM with no list: each numeric field */
typedef struct {
    int n;
    char expr[MAX_AGG_EXPRS][256];
    double total[MAX_AGG_EXPRS];
    int ndec[MAX_AGG_EXPRS];
    int width[MAX_AGG_EXPRS];   /* the expression's whole display width (dBASE's TALK) */
    int seen;            /* a record evaluated: ndec is its expressions' */
    const char *verb;
} agg_ctx_t;

static int agg_cb(dbf_t *db, uint32_t recno, void *userdata) {
    agg_ctx_t *ctx = (agg_ctx_t *)userdata;
    int i;
    (void)db; (void)recno;
    for (i = 0; i < ctx->n; i++) {
        value_t val;
        if (ast_eval_dynamic(ctx->expr[i], &expr_ctx, &val) != 0) {
            report_expr_error();
            return REC_ERROR;
        }
        if (val.type != VAL_NUM) {
            printf("%s requires numeric expression.\n", ctx->verb);
            return REC_ERROR;
        }
        if (!ctx->seen) {
            ctx->ndec[i] = val.ndec;
            ctx->width[i] = val_int_width(&val) + (val.ndec > 0 ? val.ndec + 1 : 0);
        }
        ctx->total[i] += val.num;
    }
    ctx->seen = 1;
    return REC_CONTINUE;
}

static int agg_clause_kw(lexer_t *l) {
    return cmd_kw(l, "FOR") || cmd_kw(l, "WHILE") || cmd_kw(l, "TO") ||
           cmd_kw(l, "ALL") || cmd_kw(l, "NEXT") || cmd_kw(l, "RECORD") || cmd_kw(l, "REST");
}

static void cmd_aggregate(dbf_t *db, lexer_t *l, int average) {
    clause_t c;
    agg_ctx_t actx;
    char vars[MAX_AGG_EXPRS][MEMVAR_NAMELEN];
    char rest[512];
    int nvars = 0, count, i;
    int textw[MAX_AGG_EXPRS];   /* each expression as typed, the blanks before a clause counted */
    size_t rl = 0;
    lexer_t rl_lex;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    memset(&actx, 0, sizeof actx);
    actx.verb = average ? "AVERAGE" : "SUM";
    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;

    /* a scope may come first */
    if (cmd_kw(l, "ALL") || cmd_kw(l, "NEXT") || cmd_kw(l, "RECORD") || cmd_kw(l, "REST")) {
        if (parse_clauses(l, &c) < 0) return;
    }

    /* the expressions, each to a comma at its own level (the line's text:
     * a macro is evaluated with the record, as in REPLACE) */
    while (l->current.type != TOK_EOF && !agg_clause_kw(l)) {
        const char *start = lex_src(l);
        int depth = 0, len;
        if (actx.n >= MAX_AGG_EXPRS) { prog_error(ERR_SYNTAX, "Too many expressions"); return; }
        while (l->current.type != TOK_EOF &&
               !(depth == 0 && (l->current.type == TOK_COMMA || agg_clause_kw(l)))) {
            if (l->current.type == TOK_LPAREN || l->current.type == TOK_LBRACKET) depth++;
            else if ((l->current.type == TOK_RPAREN || l->current.type == TOK_RBRACKET) && depth > 0) depth--;
            lex_next(l);
        }
        len = (int)(lex_src(l) - start);
        if (len >= (int)sizeof actx.expr[0]) len = (int)sizeof actx.expr[0] - 1;
        memcpy(actx.expr[actx.n], start, (size_t)len);
        actx.expr[actx.n][len] = '\0';
        textw[actx.n] = len;
        trim_right(actx.expr[actx.n]);
        if (actx.expr[actx.n][0]) actx.n++;
        if (l->current.type == TOK_COMMA) lex_next(l);
    }
    if (actx.n == 0) {   /* every numeric field */
        for (i = 0; i < db->field_count && actx.n < MAX_AGG_EXPRS; i++)
            if (db->fields[i].type == 'N' || db->fields[i].type == 'F') {
                str_copy(actx.expr[actx.n], db->fields[i].name, sizeof actx.expr[0]);
                textw[actx.n] = (int)strlen(actx.expr[actx.n]);
                actx.n++;
            }
    }

    /* the clauses, TO's list of variables taken out of them */
    rest[0] = '\0';
    while (l->current.type != TOK_EOF) {
        if (cmd_kw(l, "TO")) {
            lex_next(l);
            while (l->current.type == TOK_IDENT && !agg_clause_kw(l)) {
                if (nvars < MAX_AGG_EXPRS) str_copy(vars[nvars++], l->current.text, MEMVAR_NAMELEN);
                lex_next(l);
                if (l->current.type != TOK_COMMA) break;
                lex_next(l);
            }
            continue;
        }
        {
            const char *start = lex_src(l);
            size_t n;
            lex_next(l);
            while (l->current.type != TOK_EOF && !cmd_kw(l, "TO")) lex_next(l);
            n = (size_t)(lex_src(l) - start);
            if (rl + n + 2 < sizeof rest) {
                memcpy(rest + rl, start, n);
                rl += n;
                rest[rl++] = ' ';
                rest[rl] = '\0';
            }
        }
    }
    lexer_init_ext(&rl_lex, rest, l->store);
    if (parse_clauses(&rl_lex, &c) < 0) return;

    count = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET, agg_cb, &actx);
    if (count < 0) return;
    if (talk_dbase()) talk_records(count, average ? "averaged" : "summed");
    if (talk_dbase() && !actx.seen) {
        /* none: the expressions' widths and decimals from the record where
         * it stands (blank at the end: a field's own), as dBASE III shows
         * its 0.00 */
        for (i = 0; i < actx.n; i++) {
            value_t val;
            if (ast_eval_dynamic(actx.expr[i], &expr_ctx, &val) == 0 && val.type == VAL_NUM) {
                actx.ndec[i] = val.ndec;
                actx.width[i] = val_int_width(&val) + (val.ndec > 0 ? val.ndec + 1 : 0);
            } else {
                expr_ctx.error = NULL;
            }
        }
    }
    if (talk_dbase()) {
        /* the table dBASE III shows: each column as wide as the expression's
         * value or its text as typed (the blank before a clause counted),
         * a total three wider; a blank between columns */
        char head[1024] = "", vals[1024] = "";
        for (i = 0; i < actx.n; i++) {
            value_t v = val_num_dec(count == 0 ? 0 : average ? actx.total[i] / count : actx.total[i],
                                    actx.ndec[i], 0);
            int w = actx.width[i] > textw[i] ? actx.width[i] : textw[i];
            char num[64];
            w += average ? 0 : 3;
            v.nwidth = (short)(w - (actx.ndec[i] > 0 ? actx.ndec[i] + 1 : 0));
            val_to_display(&v, num, sizeof num);
            snprintf(head + strlen(head), sizeof head - strlen(head), "%s%*s", i ? " " : "", w, actx.expr[i]);
            snprintf(vals + strlen(vals), sizeof vals - strlen(vals), "%s%*s", i ? " " : "", w, num);
        }
        talk_line("%s", head);
        talk_line("%s", vals);
    }
    for (i = 0; i < actx.n; i++) {
        value_t v;
        if (!average)
            v = val_num_dec(actx.total[i], actx.ndec[i], 0);
        else if (count == 0)   /* none: 0, no error (Clipper's AVERAGE, Harbour's) */
            v = val_num_dec(0, 0, 0);
        else
            v = val_num_dec(actx.total[i] / count,
                            val_dbase_widths() ? actx.ndec[i] : set_opts.decimals, 0);
        if (i < nvars) memvar_set(&memvar_store, vars[i], &v);
    }
}

static void cmd_sum(dbf_t *db, lexer_t *l) { cmd_aggregate(db, l, 0); }
static void cmd_average(dbf_t *db, lexer_t *l) { cmd_aggregate(db, l, 1); }

/* ---- CALCULATE ---- */
enum { AGG_SUM, AGG_AVG, AGG_MIN, AGG_MAX, AGG_CNT };
#define MAX_CALC_AGGS 16

typedef struct {
    int naggs;
    struct {
        int type;
        char expr[256];
        double total;
        double minval, maxval;
        int has_value;
    } aggs[MAX_CALC_AGGS];
    char to_vars[MAX_CALC_AGGS][MEMVAR_NAMELEN];
    int nto;
} calc_ctx_t;

static int calculate_cb(dbf_t *db, uint32_t recno, void *userdata) {
    calc_ctx_t *ctx = (calc_ctx_t *)userdata;
    int i;
    (void)db; (void)recno;

    for (i = 0; i < ctx->naggs; i++) {
        value_t val;
        double v;
        if (ctx->aggs[i].type == AGG_CNT)
            continue;
        if (ast_eval_dynamic(ctx->aggs[i].expr, &expr_ctx, &val) != 0) {
            report_expr_error();
            return REC_ERROR;
        }
        if (val.type != VAL_NUM) {
            printf("CALCULATE requires numeric expression.\n");
            return REC_ERROR;
        }
        v = val.num;
        switch (ctx->aggs[i].type) {
        case AGG_SUM: case AGG_AVG:
            ctx->aggs[i].total += v;
            break;
        case AGG_MIN:
            if (!ctx->aggs[i].has_value || v < ctx->aggs[i].minval)
                ctx->aggs[i].minval = v;
            ctx->aggs[i].has_value = 1;
            break;
        case AGG_MAX:
            if (!ctx->aggs[i].has_value || v > ctx->aggs[i].maxval)
                ctx->aggs[i].maxval = v;
            ctx->aggs[i].has_value = 1;
            break;
        }
    }
    return REC_CONTINUE;
}

static void cmd_calculate(dbf_t *db, lexer_t *l) {
    clause_t c;
    calc_ctx_t ctx;
    int count, i;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (l->current.type == TOK_EOF) {
        cmd_syntax("CALCULATE <agg>(expr), ... TO <var>, ...");
        return;
    }

    memset(&ctx, 0, sizeof(ctx));

    /* Parse aggregate list: SUM(expr), AVG(expr), MIN(expr), MAX(expr), CNT() */
    for (;;) {
        int agg_type;
        if (l->current.type != TOK_IDENT) {
            printf("Expected aggregate function name.\n");
            return;
        }
        if (is_keyword(l->current.text, "SUM"))       agg_type = AGG_SUM;
        else if (is_keyword(l->current.text, "AVG") ||
                 is_keyword(l->current.text, "AVERAGE")) agg_type = AGG_AVG;
        else if (is_keyword(l->current.text, "MIN"))   agg_type = AGG_MIN;
        else if (is_keyword(l->current.text, "MAX"))   agg_type = AGG_MAX;
        else if (is_keyword(l->current.text, "CNT") ||
                 is_keyword(l->current.text, "COUNT"))  agg_type = AGG_CNT;
        else {
            printf("Unknown aggregate function: %s\n", l->current.text);
            return;
        }

        if (ctx.naggs >= MAX_CALC_AGGS) {
            printf("Too many aggregate expressions (max %d).\n", MAX_CALC_AGGS);
            return;
        }

        lex_next(l); /* consume function name */
        if (l->current.type != TOK_LPAREN) {
            printf("Expected '(' after aggregate function.\n");
            return;
        }

        /* Extract inner expression text from original input, then advance
           lexer past the matching ')'.
           We scan the raw string (not the lexer) because the multi-char
           operator lookahead in lex_next can trigger macro expansion as
           a side effect, making l->p unreliable for text capture. */
        {
            /* token_start points to '(' in the original input.
               Scan the raw string (not the lexer) to find the matching ')'.
               This avoids desync if macro expansion injects parentheses. */
            const char *raw = l->token_start + 1;
            int rdepth = 1;
            while (*raw && rdepth > 0) {
                if (*raw == '(') rdepth++;
                else if (*raw == ')') { rdepth--; if (rdepth == 0) break; }
                else if (*raw == '"' || *raw == '\'') {
                    char q = *raw++;
                    while (*raw) {
                        if (*raw == q) {
                            if (*(raw + 1) == q) { raw += 2; continue; }
                            break; /* closing quote */
                        }
                        raw++;
                    }
                }
                else if (*raw == '[') {
                    raw++;
                    while (*raw && *raw != ']') raw++;
                }
                if (*raw) raw++;
            }
            /* raw now points to matching ')' or '\0' */
            if (!*raw) {
                printf("Mismatched parentheses.\n");
                return;
            }
            {
                int len = (int)(raw - (l->token_start + 1));
                if (len >= (int)sizeof(ctx.aggs[0].expr))
                    len = (int)sizeof(ctx.aggs[0].expr) - 1;
                memcpy(ctx.aggs[ctx.naggs].expr, l->token_start + 1, len);
                ctx.aggs[ctx.naggs].expr[len] = '\0';
                trim_right(ctx.aggs[ctx.naggs].expr);
            }

            /* Reposition lexer past ')' in original input.
               This bypasses macro expansion entirely, avoiding
               desync if macros inject or remove parentheses. */
            l->p = raw + 1;
            l->macro_depth = 0;
        }

        if (agg_type != AGG_CNT && ctx.aggs[ctx.naggs].expr[0] == '\0') {
            printf("%s requires an expression.\n",
                   agg_type == AGG_SUM ? "SUM" :
                   agg_type == AGG_AVG ? "AVG" :
                   agg_type == AGG_MIN ? "MIN" : "MAX");
            return;
        }

        ctx.aggs[ctx.naggs].type = agg_type;
        ctx.naggs++;

        lex_next(l); /* consume ')' */

        if (l->current.type == TOK_COMMA) {
            lex_next(l); /* consume ',' */
        } else {
            break;
        }
    }

    /* Expect TO keyword */
    if (!cmd_kw(l, "TO")) {
        printf("Expected TO after aggregate list.\n");
        return;
    }
    lex_next(l); /* consume TO */

    /* Parse comma-separated variable names */
    ctx.nto = 0;
    for (;;) {
        if (l->current.type != TOK_IDENT || cmd_kw(l, "FOR") || cmd_kw(l, "WHILE") ||
            cmd_kw(l, "ALL") || cmd_kw(l, "NEXT") || cmd_kw(l, "RECORD") || cmd_kw(l, "REST")) {
            break;
        }
        if (ctx.nto >= MAX_CALC_AGGS) {
            printf("Too many TO variables.\n");
            return;
        }
        str_copy(ctx.to_vars[ctx.nto], l->current.text, MEMVAR_NAMELEN);
        ctx.nto++;
        lex_next(l);
        if (l->current.type == TOK_COMMA) {
            lex_next(l);
        } else {
            break;
        }
    }

    if (ctx.nto != ctx.naggs) {
        printf("Number of TO variables (%d) must match number of aggregates (%d).\n",
               ctx.nto, ctx.naggs);
        return;
    }

    /* Parse remaining clauses (FOR/WHILE/scope) */
    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;
    if (parse_clauses(l, &c) < 0) return;

    count = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET, calculate_cb, &ctx);
    if (count < 0) return;

    /* Store results in memory variables */
    for (i = 0; i < ctx.naggs; i++) {
        value_t v;
        switch (ctx.aggs[i].type) {
        case AGG_SUM:
            v = val_num(ctx.aggs[i].total);
            break;
        case AGG_AVG:
            v = val_num(count > 0 ? ctx.aggs[i].total / count : 0.0);
            break;
        case AGG_MIN:
            v = val_num(ctx.aggs[i].has_value ? ctx.aggs[i].minval : 0.0);
            break;
        case AGG_MAX:
            v = val_num(ctx.aggs[i].has_value ? ctx.aggs[i].maxval : 0.0);
            break;
        case AGG_CNT:
            v = val_num((double)count);
            break;
        default:
            v = val_num(0.0);
            break;
        }
        memvar_set(&memvar_store, ctx.to_vars[i], &v);
    }
    printf("%d record(s)\n", count);
}

/* ---- REPLACE (enhanced with expr_eval) ---- */

#define MAX_REPLACE_PAIRS DBF_MAX_FIELDS   /* a field each, at most */
typedef struct {
    int field_idx;
    dbf_t *target;       /* another work area's file when the field is alias->name; NULL for this one */
    char expr[256];      /* captured expression string */
    ast_node_t *ast;     /* pre-compiled AST, NULL if contains &macro */
} replace_pair_t;

typedef struct {
    replace_pair_t *pairs;
    int npairs;
} replace_ctx_t;

static int replace_capture_expr(lexer_t *l, char *out, int out_size) {
    const char *expr_start;
    int paren_depth = 0;
    int bracket_depth = 0;
    int expr_len;

    if (l->current.type == TOK_EOF) {
        prog_error(ERR_SYNTAX, "Expected expression after WITH");
        return -1;
    }

    expr_start = lex_src(l);   /* the line's text, &macros and all */

    while (l->current.type != TOK_EOF) {
        if (paren_depth == 0 && bracket_depth == 0) {
            if (l->current.type == TOK_COMMA)
                break;
            if (l->current.type == TOK_IDENT &&
                (is_keyword(l->current.text, "FOR") ||
                 is_keyword(l->current.text, "WHILE") ||
                 is_keyword(l->current.text, "ALL") ||
                 is_keyword(l->current.text, "NEXT") ||
                 is_keyword(l->current.text, "RECORD") ||
                 is_keyword(l->current.text, "REST"))) {
                break;
            }
        }

        if (l->current.type == TOK_LPAREN) paren_depth++;
        else if (l->current.type == TOK_RPAREN && paren_depth > 0) paren_depth--;
        else if (l->current.type == TOK_LBRACKET) bracket_depth++;
        else if (l->current.type == TOK_RBRACKET && bracket_depth > 0) bracket_depth--;
        lex_next(l);
    }

    expr_len = (int)(lex_src(l) - expr_start);
    while (expr_len > 0 &&
           (expr_start[expr_len - 1] == ' ' || expr_start[expr_len - 1] == '\t'))
        expr_len--;

    if (expr_len <= 0) {
        prog_error(ERR_SYNTAX, "Expected expression after WITH");
        return -1;
    }

    if (expr_len >= out_size)
        expr_len = out_size - 1;
    memcpy(out, expr_start, expr_len);
    out[expr_len] = '\0';
    return 0;
}

/* Writes must reach the disk at once when an index is open (the UNIQUE
 * rollback re-reads the disk copy) or the same file is open in another work
 * area (which reads the disk; the flush invalidates its cache). */
static int wa_writes_eager(dbf_t *db) {
    return cur_wa()->num_indexes > 0 || area_open_count(db->filename) > 1;
}

/* A number too large for its field, asterisks written in its place:
 * dBASE III's error 39, and Clipper's DBFNTX/1021, whose default is the
 * asterisks (the field read back as 0).  It was neither: the asterisks
 * alone, read back as 0 under the interpreter too. */
static void numeric_overflow(dbf_t *db) {
    if (val_dbase_widths()) {
        prog_error(ERR_NUM_OVERFLOW, "Numeric overflow (data was lost)");
        return;
    }
    prog_error_detail("DBFNTX", 34, 1021, "Data width error", db->filename, 0, 0, 1);
    prog_error(ERR_NUM_OVERFLOW, "Data width error");
}

/* A value of the field's type, or the error, and 0: dBASE III's "Data
 * type mismatch", Clipper's DBFNTX/1020 "Data type error" (REPLACE name
 * WITH 5 stored "5"; a memo takes a string, Clipper's way, ours both) */
static int replace_type_ok(dbf_t *db, int idx, const value_t *val) {
    int ok;
    switch (db->fields[idx].type) {
    case 'C': case 'M': ok = val->type == VAL_CHAR; break;
    case 'N': case 'F': ok = val->type == VAL_NUM; break;
    case 'D': ok = val->type == VAL_DATE; break;
    case 'L': ok = val->type == VAL_LOGIC; break;
    default: ok = 1;
    }
    if (ok) return 1;
    if (val_dbase_widths()) {
        prog_error(ERR_TYPE_MISMATCH, "Data type mismatch");
        return 0;
    }
    prog_error_detail("DBFNTX", 33, 1020, "Data type error", db->filename, 0, 0, 0);
    prog_error(ERR_TYPE_MISMATCH, "Data type error");
    return 0;
}

/* One REPLACE on the current record, in three steps the interpreter and
 * compiled code (xbc/) share: begin (the keys the indexes hold now), a
 * value stored into each field in turn (a later expression sees an earlier
 * field's new value), finish (indexes updated, or the record restored when
 * UNIQUE refuses it). */
typedef struct cmd_replace_state {
    int has_indexes;
    char old_keys[MAX_INDEXES][MAX_INDEX_KEY + 1];
    memo_snapshot_t memo_snap;
    int nfields;
    int field_idx[MAX_REPLACE_PAIRS];
} replace_state_t;

static void replace_begin(dbf_t *db, replace_state_t *st) {
    st->has_indexes = (cur_wa()->num_indexes > 0);
    if (st->has_indexes)
        indexes_capture_keys(db, st->old_keys);
    st->memo_snap.valid = 0;
}

static void replace_set(dbf_t *db, replace_state_t *st, int idx, const value_t *val) {
    char formatted[256];
    char valbuf[256];
    int overflow = 0;

    val_to_string(val, valbuf, sizeof(valbuf));
    switch (db->fields[idx].type) {
    case 'C':
        field_set_char(db, idx, val->type == VAL_CHAR ? val_text(val) : valbuf);
        return;
    case 'F':
    case 'N':
        if (val->type == VAL_NUM)
            overflow = field_format_number(formatted, db->fields[idx].length,
                                           db->fields[idx].decimals, val->num) != 0;
        else
            overflow = field_format_numeric(formatted, db->fields[idx].length,
                                            db->fields[idx].decimals, valbuf) != 0;
        break;
    case 'D':
        if (val->type == VAL_DATE) date_to_dbf(val->date, formatted);
        else field_format_date(formatted, valbuf);
        break;
    case 'L':
        if (val->type == VAL_LOGIC) {
            formatted[0] = val->logic ? 'T' : 'F';
            formatted[1] = '\0';
        } else field_format_logical(formatted, valbuf);
        break;
    case 'M': {
        const char *memo_text = (val->type == VAL_CHAR) ? val_text(val) : valbuf;
        if (!st->memo_snap.valid)
            dbf_memo_snapshot(db, &st->memo_snap);
        int nb = dbf_memo_write(db, memo_text, strlen(memo_text));
        if (nb > 0)
            snprintf(formatted, sizeof(formatted), "%10d", nb);
        else
            memset(formatted, ' ', 10);
        formatted[10] = '\0';
        break;
    }
    default:
        field_format_char(formatted, db->fields[idx].length, valbuf);
        break;
    }

    dbf_set_field_raw(db, idx, formatted);
    if (overflow)   /* the asterisks written, as both have them */
        numeric_overflow(db);
}

static void replace_finish(dbf_t *db, replace_state_t *st) {
    /* Update indexes before flush — if UNIQUE violated, discard changes */
    if (st->has_indexes) {
        if (indexes_update_current(db, st->old_keys) != 0) {
            if (st->memo_snap.valid)
                dbf_memo_restore(db, &st->memo_snap);
            db->record_dirty = 0;
            dbf_cache_invalidate(db);  /* cache has new values; force re-read from disk */
            dbf_read_record(db, db->current_record);
            return;  /* skip, not fatal */
        }
    }

    /* The record may stay dirty: every movement (read, GOTO, APPEND, the EOF
     * move) and CLOSE flushes it first, so eleven REPLACEs on one record cost
     * one write instead of eleven.  Two cases keep the write eager: indexes
     * open (the UNIQUE rollback above re-reads the disk copy), and the same
     * file open in another work area (which reads the disk, not this buffer;
     * the flush invalidates its cache). */
    if (wa_writes_eager(db))
        dbf_flush_record(db);
}

static int replace_cb(dbf_t *db, uint32_t recno, void *userdata) {
    replace_ctx_t *rctx = userdata;
    replace_state_t st;
    char *before;   /* the record as it was: a pair of the wrong type stores none (dBASE III) */
    int was_dirty = db->record_dirty;
    (void)recno;

    before = malloc((size_t)db->record_size + 1);
    if (!before) return REC_ERROR;
    memcpy(before, db->record_buf, (size_t)db->record_size + 1);
    replace_begin(db, &st);
    for (int p = 0; p < rctx->npairs; p++) {
        value_t val;

        if (rctx->pairs[p].ast ? ast_eval(rctx->pairs[p].ast, &expr_ctx, &val) != 0
                               : ast_eval_dynamic(rctx->pairs[p].expr, &expr_ctx, &val) != 0) {
            report_expr_error();
            free(before);
            return REC_ERROR;
        }
        if (rctx->pairs[p].target) {
            /* the other area's current record, written at once (its indexes
             * are not maintained here: cmd_replace's state is this area's) */
            dbf_t *t = rctx->pairs[p].target;
            replace_state_t ts;
            if (t->current_record < 1 || t->current_record > t->record_count) continue;
            ts.has_indexes = 0;
            ts.memo_snap.valid = 0;
            ts.nfields = 0;
            if (!replace_type_ok(t, rctx->pairs[p].field_idx, &val)) {
                memcpy(db->record_buf, before, (size_t)db->record_size + 1);
                db->record_dirty = was_dirty;
                if (st.memo_snap.valid) dbf_memo_restore(db, &st.memo_snap);
                free(before);
                return REC_ERROR;
            }
            replace_set(t, &ts, rctx->pairs[p].field_idx, &val);
            dbf_flush_record(t);
            continue;
        }
        if (!replace_type_ok(db, rctx->pairs[p].field_idx, &val)) {
            /* none of its fields stored: the record put back, and the
             * memos written for it */
            memcpy(db->record_buf, before, (size_t)db->record_size + 1);
            db->record_dirty = was_dirty;
            if (st.memo_snap.valid) dbf_memo_restore(db, &st.memo_snap);
            free(before);
            return REC_ERROR;
        }
        replace_set(db, &st, rctx->pairs[p].field_idx, &val);
    }
    free(before);
    replace_finish(db, &st);
    return REC_CONTINUE;
}

/* Parse REPLACE's "<field> WITH <expr> [, <field> WITH <expr> ...]" from
 * body, stopping at a clause keyword (FOR, WHILE, a scope) or at extra_stop
 * when given.  Each expression is captured and, without macros, compiled
 * once.  On return *npairs counts the pairs parsed, for the caller to free
 * even on error (-1). */
static int parse_replace_pairs(dbf_t *db, const char *body, const char *extra_stop,
                               replace_pair_t *pairs, int *npairs) {
    lexer_t parse_l;
    lexer_init_ext(&parse_l, body, expr_ctx.vars);
    *npairs = 0;

    while (parse_l.current.type == TOK_IDENT &&
           !is_keyword(parse_l.current.text, "FOR") &&
           !is_keyword(parse_l.current.text, "WHILE") &&
           !is_keyword(parse_l.current.text, "ALL") &&
           !is_keyword(parse_l.current.text, "NEXT") &&
           !is_keyword(parse_l.current.text, "RECORD") &&
           !is_keyword(parse_l.current.text, "REST") &&
           !(extra_stop && is_keyword(parse_l.current.text, extra_stop))) {
        replace_pair_t *rp = &pairs[*npairs];
        char field_name[DBF_MAX_FIELD_NAME];

        if (*npairs >= MAX_REPLACE_PAIRS) {
            prog_error(ERR_SYNTAX, "Too many REPLACE fields");
            return -1;
        }

        /* Field name lookup (once); alias->name writes another work
         * area's current record (RL's REPLACE form_dbf->contents WITH ...) */
        str_copy(field_name, parse_l.current.text, sizeof(field_name));
        str_upper(field_name);
        lex_next(&parse_l);
        rp->target = NULL;
        if (parse_l.current.type == TOK_ARROW) {
            dbf_t *other = area_lookup_dbf(field_name);
            lex_next(&parse_l);
            if (!other || !dbf_is_open(other)) {
                prog_error_fmt(ERR_ALIAS_NOT_FOUND, "Alias not found: %s", field_name);
                return -1;
            }
            if (parse_l.current.type != TOK_IDENT) {
                prog_error(ERR_SYNTAX, "Field name expected after ->");
                return -1;
            }
            str_copy(field_name, parse_l.current.text, sizeof(field_name));
            str_upper(field_name);
            lex_next(&parse_l);
            if (other != db) rp->target = other;
        }

        rp->field_idx = dbf_find_field(rp->target ? rp->target : db, field_name);
        if (rp->field_idx < 0 || !dbf_field_shown(rp->target ? rp->target : db, rp->field_idx)) {   /* or SET FIELDS hides it */
            prog_error_fmt(ERR_SYNTAX, "Field not found: %s", field_name);
            return -1;
        }

        if (cmd_kw(&parse_l, "WITH")) lex_next(&parse_l);

        /* Capture expression boundaries without evaluating side effects. */
        if (replace_capture_expr(&parse_l, rp->expr, sizeof(rp->expr)) != 0)
            return -1;

        /* Pre-compile AST if no macros */
        rp->ast = NULL;
        if (!strchr(rp->expr, '&')) {
            const char *error;
            rp->ast = ast_compile(rp->expr, expr_ctx.vars, &error);
        }
        (*npairs)++;

        lexer_init_ext(&parse_l, lex_src(&parse_l), expr_ctx.vars);
        if (parse_l.current.type == TOK_COMMA) lex_next(&parse_l);
    }
    return 0;
}

static void cmd_replace(dbf_t *db, lexer_t *l) {
    clause_t c;
    replace_pair_t pairs[MAX_REPLACE_PAIRS];
    int npairs = 0;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    clause_init(&c);
    /* dBase default for REPLACE is current record only (NEXT 1) if no clauses */
    c.scope.type = SCOPE_NEXT;
    c.scope.count = 1;

    /* A scope may come first, REPLACE ALL f WITH e (Clipper's clauses go
     * in any order) -- unless the word is a field's name, f WITH e */
    if ((cmd_kw(l, "ALL") || cmd_kw(l, "REST") || cmd_kw(l, "NEXT") || cmd_kw(l, "RECORD")) &&
        !cmd_peek_kw(l, "WITH")) {
        if (parse_clauses(l, &c) < 0) return;
    }

    /* The field list/expression, then the clauses -- from the line
     * itself: REPLACE &fld WITH ... read from the macro's expansion
     * had the field and nothing after it */
    const char *body_start = lex_src(l);

    /* To find the end of the field list, we need to scan ahead for FOR/WHILE/ALL/NEXT etc. */
    lexer_t temp_l = *l;
    while (temp_l.current.type != TOK_EOF) {
        if (cmd_kw(&temp_l, "FOR") || cmd_kw(&temp_l, "WHILE") ||
            cmd_kw(&temp_l, "ALL") || cmd_kw(&temp_l, "NEXT") ||
            cmd_kw(&temp_l, "RECORD") || cmd_kw(&temp_l, "REST")) {
            break;
        }
        lex_next(&temp_l);
    }

    if (parse_clauses(&temp_l, &c) < 0) return;

    /* --- Pre-parse field/expression pairs (parse once) --- */
    if (parse_replace_pairs(db, body_start, NULL, pairs, &npairs) != 0)
        goto cleanup;

    replace_ctx_t rctx = { pairs, npairs };

    {
        int replaced = 0;
        if (c.has_scope || c.for_cond[0] || c.while_cond[0]) {
            /* Explicit scope or conditions: use process_records for index traversal */
            replaced = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET,
                                       replace_cb, &rctx);
        } else {
            /* Default NEXT 1: replace current physical record directly */
            if (db->current_record > 0 && db->current_record <= db->record_count) {
                dbf_read_record(db, db->current_record);
                if (!skip_deleted(db->record_buf) && check_filter(db)) {
                    replace_cb(db, db->current_record, &rctx);
                    replaced = 1;
                }
            }
        }
        if (talk_dbase() && replaced >= 0) talk_records(replaced, "replaced");
    }

    for (int p = 0; p < npairs; p++) {
        if (pairs[p].ast) ast_free(pairs[p].ast);
    }
    return;

cleanup:
    for (int p = 0; p < npairs; p++) {
        if (pairs[p].ast) ast_free(pairs[p].ast);
    }
}

/* ---- SCATTER / GATHER ---- */

/* Parse optional FIELDS field1,field2,... list into indices array.
 * Returns number of fields, or -1 on error.  If no FIELDS clause,
 * returns all fields. */
static int scatter_parse_fields(dbf_t *db, lexer_t *l,
                                int *indices, int max_fields) {
    int n = 0;
    if (cmd_kw(l, "FIELDS")) {
        lex_next(l);
        while (l->current.type == TOK_IDENT && n < max_fields) {
            char name[DBF_MAX_FIELD_NAME];
            str_copy(name, l->current.text, sizeof(name));
            str_upper(name);
            int idx = dbf_find_field(db, name);
            if (idx < 0) {
                prog_error_fmt(ERR_SYNTAX, "Field not found: %s", name);
                return -1;
            }
            indices[n++] = idx;
            lex_next(l);
            if (l->current.type == TOK_COMMA)
                lex_next(l);
        }
    } else {
        /* All fields */
        for (int i = 0; i < db->field_count && n < max_fields; i++)
            indices[n++] = i;
    }
    return n;
}

static void cmd_scatter(dbf_t *db, lexer_t *l) {
    int field_indices[DBF_MAX_FIELDS];
    int nfields;
    char raw[256];

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    if (db->current_record == 0) {
        prog_error(ERR_NO_DATABASE, "No current record");
        return;
    }

    /* Optional MEMVAR keyword (ignored — always scatters to memvars) */
    if (cmd_kw(l, "MEMVAR"))
        lex_next(l);

    nfields = scatter_parse_fields(db, l, field_indices, DBF_MAX_FIELDS);
    if (nfields < 0) return;

    for (int i = 0; i < nfields; i++) {
        int fi = field_indices[i];
        dbf_get_field_raw(db, fi, raw, sizeof(raw));
        value_t val;
        switch (db->fields[fi].type) {
        case 'C':
            trim_right(raw);
            val = val_str(raw);
            break;
        case 'F':
        case 'N':
            val = val_num(field_number(raw));
            break;
        case 'D':
            val = val_date(date_from_dbf(raw));
            break;
        case 'L':
            val = val_logic(FIELD_LOGIC_TRUE(raw[0]));
            break;
        case 'M': {
            val = field_memo_value(db, raw);
            break;
        }
        default:
            trim_right(raw);
            val = val_str(raw);
            break;
        }
        memvar_set(expr_ctx.vars, db->fields[fi].name, &val);
    }
}

static void cmd_gather(dbf_t *db, lexer_t *l) {
    int field_indices[DBF_MAX_FIELDS];
    int nfields;
    char formatted[256];
    char old_keys[MAX_INDEXES][MAX_INDEX_KEY + 1];
    int has_indexes;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    if (db->current_record == 0) {
        prog_error(ERR_NO_DATABASE, "No current record");
        return;
    }

    /* Optional FROM MEMVAR (ignored — always gathers from memvars) */
    if (cmd_kw(l, "FROM"))
        lex_next(l);
    if (cmd_kw(l, "MEMVAR"))
        lex_next(l);

    nfields = scatter_parse_fields(db, l, field_indices, DBF_MAX_FIELDS);
    if (nfields < 0) return;

    /* Capture keys before modification */
    has_indexes = (cur_wa()->num_indexes > 0);
    if (has_indexes)
        indexes_capture_keys(db, old_keys);

    memo_snapshot_t memo_snap;
    memo_snap.valid = 0;

    for (int i = 0; i < nfields; i++) {
        int fi = field_indices[i];
        value_t val;
        if (memvar_find(expr_ctx.vars, db->fields[fi].name, &val) != 0)
            continue;  /* No matching memvar — skip field */

        char valbuf[256];
        val_to_string(&val, valbuf, sizeof(valbuf));

        switch (db->fields[fi].type) {
        case 'C':
            field_set_char(db, fi, val.type == VAL_CHAR ? val_text(&val) : valbuf);
            continue;
        case 'F':
        case 'N':
            field_format_numeric(formatted, db->fields[fi].length,
                                 db->fields[fi].decimals, valbuf);
            break;
        case 'D':
            if (val.type == VAL_DATE) date_to_dbf(val.date, formatted);
            else field_format_date(formatted, valbuf);
            break;
        case 'L':
            if (val.type == VAL_LOGIC) {
                formatted[0] = val.logic ? 'T' : 'F';
                formatted[1] = '\0';
            } else field_format_logical(formatted, valbuf);
            break;
        case 'M': {
            const char *memo_text = (val.type == VAL_CHAR) ? val_text(&val) : valbuf;
            if (!memo_snap.valid)
                dbf_memo_snapshot(db, &memo_snap);
            int nb = dbf_memo_write(db, memo_text, strlen(memo_text));
            if (nb > 0)
                snprintf(formatted, sizeof(formatted), "%10d", nb);
            else
                memset(formatted, ' ', 10);
            formatted[10] = '\0';
            break;
        }
        default:
            field_format_char(formatted, db->fields[fi].length, valbuf);
            break;
        }

        dbf_set_field_raw(db, fi, formatted);
    }

    /* Update indexes */
    if (has_indexes) {
        if (indexes_update_current(db, old_keys) != 0) {
            if (memo_snap.valid)
                dbf_memo_restore(db, &memo_snap);
            db->record_dirty = 0;
            dbf_read_record(db, db->current_record);
            return;
        }
    }

    dbf_flush_record(db);
}

/* ---- DISPLAY (enhanced with field list) ---- */
/* A LIST column's value as dBASE III shows it: a number at its width, a
 * logical .T./.F., a date as DTOC, text as it is; a memo field listed
 * with all the others is "Memo".  1 for a number (right in its column),
 * 0 otherwise, -1 when it could not be evaluated */
static int list_dbase_value(dbf_t *db, const char *expr, int field, int all, char *out, int size) {
    value_t v;
    if (all && field >= 0 && db->fields[field].type == 'M') { str_copy(out, "Memo", size); return 0; }
    if (all && field >= 0 && db->fields[field].type == 'N') {   /* its bytes, as stored: blanks when it was never given a value */
        dbf_get_field_raw(db, field, out, size);
        return 1;
    }
    if (ast_eval_dynamic(expr, &expr_ctx, &v) != 0) { report_expr_error(); return -1; }
    switch (v.type) {
    case VAL_NUM:   val_to_display(&v, out, size); return 1;
    case VAL_LOGIC: str_copy(out, v.logic ? ".T." : ".F.", size); return 0;
    case VAL_CHAR:  str_copy(out, val_text(&v), size); return 0;
    default:        val_to_string(&v, out, size); return 0;
    }
}

/* A column's heading: the expression, or with every field the field's
 * name (a related area's without its alias, as dBASE III PLUS heads it) */
static const char *list_heading(const char *expr, int all) {
    const char *p = all ? strstr(expr, "->") : NULL;
    return p ? p + 2 : expr;
}

/* A memo field named in dBASE III's LIST or DISPLAY: shown in a column
 * SET MEMOWIDTH wide, wrapped, its lines under it (it was one line, its
 * first 255 characters); with all the fields, "Memo" */
static int list_memo_column(dbf_t *db, int field, int all) {
    return !all && field >= 0 && db->fields[field].type == 'M';
}

/* Line n of a memo in that column: 0 past the last */
static int list_memo_segment(const char *text, int n, char *out, int size) {
    const char *st;
    int len;
    if (!memo_line(text, set_opts.memowidth, n, &st, &len, 1)) { out[0] = '\0'; return 0; }
    if (len > size - 1) len = size - 1;
    memcpy(out, st, (size_t)len);
    out[len] = '\0';
    return 1;
}

/* One column appended to row: a blank, then the text in the column's
 * width, a number on the right; the last column is not padded (its
 * heading ends with its text, its value with its own width) */
static void list_dbase_cell(char *row, int size, const char *text, int width, int number,
                            int last, int heading) {
    size_t have = strlen(row);
    int room = size - (int)have;
    if (room <= 1) return;
    if (number)
        snprintf(row + have, (size_t)room, " %*s", width, text);
    else if (last)
        snprintf(row + have, (size_t)room, " %s", text);
    else
        snprintf(row + have, (size_t)room, " %-*s", width, text);
    if (last && heading) trim_right(row);
}

static void common_list_display(dbf_t *db, lexer_t *l, int is_display) {
    int f;
    char raw[256], display[256];
    int field_indices[DBF_MAX_FIELDS];
    int nfields = 0;
    int use_all_fields;
    /* the list: each expression's text and, for a bare field, its field
     * (Clipper's cells stay the field's own); dBASE III's columns, each as
     * wide as its value or its heading */
    static char exprs[DBF_MAX_FIELDS][256];
    int colw[DBF_MAX_FIELDS], colnum[DBF_MAX_FIELDS];
    dbf_t *coldb[DBF_MAX_FIELDS];   /* each field's table: under SET FIELDS a related one's too */
    /* each expression's text as typed, the blanks before a clause after it
     * counted: dBASE III's column is that wide (LIST age NEXT 2: 4) */
    int textw[DBF_MAX_FIELDS];
    int dbase = val_dbase_widths();
    FILE *to_file = NULL;
    clause_t c;
    int row_count = 0;
    index_t *idx = controlling_index();
    uint32_t remaining = 0xFFFFFFFF;
    int has_limit = 0;
    int past_end;   /* DISPLAY at the end of the file: the record past it, blank */
    /* Clipper's LIST and DISPLAY are a list of expressions, and an empty
     * one shows the record numbers alone; dBASE's show every field */
    /* Clipper's LIST and DISPLAY show what their list names, the record
     * numbers alone without one -- compiled, and under the interpreter in
     * Clipper's widths (the oracle's), which had a "Record# n" layout of
     * its own that neither dialect has */
    int numbers_only = report_clipper_layout() || !dbase;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (db->record_count == 0) {   /* no error ("No records" was one): dBASE III
                                    * shows an empty line, no heading, and
                                    * Clipper nothing */
        if (dbase) printf("\n");
        return;
    }

    clause_init(&c);

    /* A scope, OFF, TO may come before the list, in any order (LIST OFF
     * NEXT 1 name listed every field of every record) */
    if (cmd_kw(l, "ALL") || cmd_kw(l, "NEXT") || cmd_kw(l, "RECORD") || cmd_kw(l, "REST") ||
        cmd_kw(l, "OFF") || cmd_kw(l, "TO")) {
        if (parse_clauses(l, &c) < 0) return;   /* it stops at the list */
    }

    /* Check if there's a field list before remaining clauses */
    if (l->current.type == TOK_IDENT &&
        !is_keyword(l->current.text, "FOR") &&
        !is_keyword(l->current.text, "WHILE") &&
        !is_keyword(l->current.text, "TO") &&
        !is_keyword(l->current.text, "OFF")) {

        /* expressions, each to a comma at its own level, until a clause */
        while (l->current.type != TOK_EOF && nfields < DBF_MAX_FIELDS &&
               !cmd_kw(l, "FOR") && !cmd_kw(l, "WHILE") && !cmd_kw(l, "TO") &&
               !cmd_kw(l, "OFF") && !cmd_kw(l, "ALL") && !cmd_kw(l, "NEXT") &&
               !cmd_kw(l, "RECORD") && !cmd_kw(l, "REST")) {
            const char *start = lex_src(l);
            int depth = 0, len;
            while (l->current.type != TOK_EOF &&
                   !(depth == 0 && (l->current.type == TOK_COMMA || cmd_kw(l, "FOR") ||
                                    cmd_kw(l, "WHILE") || cmd_kw(l, "TO") || cmd_kw(l, "OFF") ||
                                    /* a scope after the list (LIST n NEXT 2 was
                                     * the expression "n NEXT 2", every record) */
                                    cmd_kw(l, "ALL") || cmd_kw(l, "NEXT") ||
                                    cmd_kw(l, "RECORD") || cmd_kw(l, "REST")))) {
                if (l->current.type == TOK_LPAREN || l->current.type == TOK_LBRACKET) depth++;
                else if ((l->current.type == TOK_RPAREN || l->current.type == TOK_RBRACKET) && depth > 0) depth--;
                lex_next(l);
            }
            len = (int)(lex_src(l) - start);
            if (len >= (int)sizeof exprs[0]) len = (int)sizeof exprs[0] - 1;
            memcpy(exprs[nfields], start, (size_t)len);
            exprs[nfields][len] = '\0';
            textw[nfields] = len;
            trim_right(exprs[nfields]);
            field_indices[nfields] = dbf_find_field(db, exprs[nfields]);
            nfields++;
            if (l->current.type == TOK_COMMA) lex_next(l);
        }
    }

    if (parse_clauses(l, &c) < 0) return;

    if (!c.has_scope) {   /* DISPLAY the record, LIST them all; then clause_default_scope's rule */
        c.scope.type = is_display ? SCOPE_DEFAULT : SCOPE_ALL_DEFAULT;
        clause_default_scope(&c);
    }

    /* DISPLAY without ALL/RECORD scope requires a current record */
    if (is_display && c.scope.type != SCOPE_ALL && c.scope.type != SCOPE_RECORD) {
        if (db->current_record == 0) {
            prog_error(ERR_RECORD_RANGE, "No current record");
            return;
        }
    }
    past_end = is_display && !c.has_scope && db->current_record > db->record_count;

    if (c.to_file[0]) {   /* .txt when the name has no extension */
        if (!strchr(c.to_file, '.')) strncat(c.to_file, ".txt", sizeof(c.to_file) - strlen(c.to_file) - 1);
        to_file = xb_fopen(c.to_file, "w");
    }

    use_all_fields = (nfields == 0);

    /* Positioning based on scope */
    if (c.scope.type == SCOPE_ALL) {
        if (idx) index_top(idx);
        else dbf_read_record(db, 1);
    } else if (c.scope.type == SCOPE_RECORD) {
        if (idx) {
            /* This is inefficient but correctly follows index if RECORD N is used?
               Actually dBase RECORD N always uses physical record. */
            dbf_read_record(db, c.scope.count);
        } else {
            dbf_read_record(db, c.scope.count);
        }
        remaining = 1;
        has_limit = 1;
    } else if (c.scope.type == SCOPE_NEXT) {
        remaining = c.scope.count;
        has_limit = 1;
    }

    for (f = 0; f < DBF_MAX_FIELDS; f++) coldb[f] = db;
    if (use_all_fields && dbase) {   /* every field, by its name -- SET FIELDS's
                                      * alone, then those of the areas the
                                      * relations reach, as dBASE III PLUS */
        int i, a, seen = 0;
        for (i = 0; i < db->field_count && nfields < DBF_MAX_FIELDS; i++) {
            if (!dbf_field_shown(db, i)) continue;
            str_copy(exprs[nfields], db->fields[i].name, sizeof exprs[0]);
            field_indices[nfields++] = i;
        }
        for (a = cur_wa()->nrel ? cur_wa()->rel[0].target : -1; dbf_view_on && a >= 0 && a < area_count() && !(seen & (1 << (a & 31))); ) {
            work_area_t *rw = area_get(a);
            seen |= 1 << (a & 31);
            if (!rw || !dbf_is_open(&rw->db) || &rw->db == db) break;
            for (i = 0; i < rw->db.field_count && nfields < DBF_MAX_FIELDS; i++) {
                if (!rw->db.fields[i].listed) continue;
                snprintf(exprs[nfields], sizeof exprs[0], "%s->%s", rw->alias, rw->db.fields[i].name);
                coldb[nfields] = &rw->db;
                field_indices[nfields++] = i;
            }
            a = rw->nrel ? rw->rel[0].target : -1;
        }
    }
    if (dbase) {
        /* dBASE III's: each column as wide as the value where the walk
         * begins, or as its heading; a memo field named, SET MEMOWIDTH */
        for (f = 0; f < nfields; f++) {
            char v[256];
            colnum[f] = list_dbase_value(coldb[f], exprs[f], field_indices[f], use_all_fields, v, sizeof v);
            if (colnum[f] < 0) { if (to_file) fclose(to_file); return; }
            if (list_memo_column(db, field_indices[f], use_all_fields))
                snprintf(v, sizeof v, "%*s", set_opts.memowidth < 255 ? set_opts.memowidth : 255, "");
            {
                int tw = use_all_fields ? (int)strlen(list_heading(exprs[f], use_all_fields)) : textw[f];
                colw[f] = (int)strlen(v) > tw ? (int)strlen(v) : tw;
            }
        }
        if (set_heading_on(&set_opts)) {
            char row[2048];
            /* no field to show (SET FIELDS's empty list): "Record#" alone */
            snprintf(row, sizeof row, "\n%s", c.off ? "" : nfields ? "Record# " : "Record#");
            for (f = 0; f < nfields; f++)
                list_dbase_cell(row, sizeof row, list_heading(exprs[f], use_all_fields), colw[f], colnum[f], f == nfields - 1, 1);
            PRINT_TO(to_file, "%s", row);
        }
    } else if (set_heading_on(&set_opts) && !(is_display && use_all_fields)) {
        PRINT_TO(to_file, "\n");
        if (!c.off) PRINT_TO(to_file, "Record#");
        if (use_all_fields) {
            for (f = 0; f < db->field_count; f++) {
                int w = list_value_width(db, f);
                if (!dbf_field_shown(db, f)) continue;
                PRINT_TO(to_file, " %-*s", w, db->fields[f].name);
            }
        } else {
            for (f = 0; f < nfields; f++) {
                int idx_f = field_indices[f];
                if (idx_f < 0) { PRINT_TO(to_file, " %s", exprs[f]); continue; }
                PRINT_TO(to_file, " %-*s", list_value_width(db, idx_f), db->fields[idx_f].name);
            }
        }
    }

    /* NEXT, REST, DISPLAY begin at the current record (LIST NEXT 2 after
     * GO 5 began where the index last stood); one the index does not hold
     * first, then the keys after its own (DISPLAY showed another record) */
    int off_index = idx && c.scope.type != SCOPE_ALL && !past_end && !expr_ctx.eof_flag &&
                    db->current_record >= 1 && db->current_record <= db->record_count &&
                    !index_sync(idx, db);
    /* NEXT and REST at the end of the file show nothing, and it stays
     * there (EOF() was false after, and under an index the walk began at
     * whatever record its cursor was on) */
    if (!past_end && (c.scope.type == SCOPE_ALL || c.scope.type == SCOPE_RECORD ||
                      (db->current_record >= 1 && db->current_record <= db->record_count)))
        expr_ctx.eof_flag = 0;
    int at_start = scope_starts_here(&c);
    while ((past_end || !expr_ctx.eof_flag) && (!has_limit || remaining > 0)) {
        uint32_t current_rec = off_index ? db->current_record
                             : idx && !past_end ? index_current_recno(idx) : db->current_record;
        if (current_rec == 0 || (current_rec > db->record_count && !past_end)) break;

        if (!past_end) {
            dbf_read_record(db, current_rec);
            follow_relations();   /* the related tables with it */
        }

        int hidden = walk_passes_over(db, PROC_SKIP_DELETED_SET | PROC_USE_FILTER, &at_start);
        int matched = !hidden;

        /* WHILE asked of every record in view, FOR or not (process_records) */
        if (matched && c.while_cond[0]) {
            value_t cond;
            if (ast_eval_dynamic(c.while_cond, &expr_ctx, &cond) != 0) { report_expr_error(); break; }
            if (cond.type != VAL_LOGIC || !cond.logic) break;
        }

        if (matched && c.for_cond[0]) {
            value_t cond;
            if (ast_eval_dynamic(c.for_cond, &expr_ctx, &cond) != 0) { report_expr_error(); break; }
            if (cond.type != VAL_LOGIC || !cond.logic) matched = 0;
        }

        if (matched) {
            if (is_display && !to_file && row_count > 0 && (row_count % 20) == 0) {
                printf("Press any key to continue...");
                fflush(stdout);
                getchar();
                printf("\r                           \r");
            }

            if (dbase && past_end) {
                /* dBASE III shows the heading alone past the end */
            } else if (dbase) {
                char row[2048];
                value_t memo[8];   /* the memo columns' text, and where each starts */
                int memo_at[8], nmemo = 0, k;
                snprintf(row, sizeof row, "\n");
                if (!c.off) snprintf(row + 1, sizeof row - 1, nfields ? "%7d " : "%7d  ", (int)current_rec);
                for (f = 0; f < nfields; f++) {
                    char v[256];
                    if (list_memo_column(db, field_indices[f], use_all_fields) && nmemo < 8) {
                        /* its first line here, the rest under it after the row */
                        char mraw[16];
                        dbf_get_field_raw(db, field_indices[f], mraw, sizeof mraw);
                        memo[nmemo] = field_memo_value(db, mraw);
                        memo_at[nmemo] = (int)strlen(row);   /* the "\n" first, the blank before it */
                        list_memo_segment(val_text(&memo[nmemo]), 1, v, sizeof v);
                        nmemo++;
                    } else if (list_dbase_value(coldb[f], exprs[f], field_indices[f], use_all_fields, v, sizeof v) < 0) {
                        if (to_file) fclose(to_file);
                        return;
                    }
                    list_dbase_cell(row, sizeof row, v, colw[f], colnum[f], f == nfields - 1, 0);
                }
                list_mark_deleted(db, row, c.off);
                PRINT_TO(to_file, "%s", row);
                for (k = 2; nmemo > 0; k++) {   /* the memo's further lines, each under its column */
                    char line[2048], seg[256];
                    int m, any = 0;
                    line[0] = '\0';
                    for (m = 0; m < nmemo; m++) {
                        if (!list_memo_segment(val_text(&memo[m]), k, seg, sizeof seg)) continue;
                        any = 1;
                        while ((int)strlen(line) < memo_at[m] && strlen(line) < sizeof line - 1) strcat(line, " ");
                        strncat(line, seg, sizeof line - strlen(line) - 1);
                    }
                    if (!any) break;
                    trim_right(line);
                    PRINT_TO(to_file, "\n%s", line);
                }
            } else {
                /* Clipper's row, written whole and newline first as ? writes:
                 * Str(RecNo(), 7) and a blank unless OFF, each value after a
                 * blank in its width, a blank at the end.  It grows: a memo
                 * or a long expression was cut at 1,024 (and a value at 256) */
                size_t cap = 1024;
                char *row = malloc(cap);
                int nf = use_all_fields && !numbers_only ? db->field_count : nfields;
                if (!row) break;
                if (c.off) snprintf(row, cap, "\n");
                else snprintf(row, cap, "\n%7d ", (int)current_rec);
                for (f = 0; f < nf; f++) {
                    int fi = use_all_fields && !numbers_only ? f : field_indices[f];
                    if (use_all_fields && !numbers_only && !dbf_field_shown(db, fi)) continue;
                    if (fi >= 0 && db->fields[fi].type != 'M') {
                        int w = list_value_width(db, fi);
                        if (!list_row_room(&row, &cap, (size_t)w + 260)) break;
                        list_cell(db, fi, raw, display, w, row, (int)cap);
                    } else {   /* an expression, or a memo field: its value as ? shows it */
                        value_t v;
                        char *shown;
                        size_t need;
                        if (ast_eval_dynamic(fi >= 0 ? db->fields[fi].name : exprs[f], &expr_ctx, &v) != 0) {
                            report_expr_error();
                            break;
                        }
                        need = (v.type == VAL_CHAR ? strlen(val_text(&v)) : 0) + 256;
                        if ((shown = malloc(need)) == NULL) break;
                        val_to_display(&v, shown, (int)need);
                        if (list_row_room(&row, &cap, strlen(shown) + 2)) {
                            strcat(row, " ");
                            strcat(row, shown);
                        }
                        free(shown);
                    }
                }
                list_mark_deleted(db, row, c.off);
                PRINT_TO(to_file, "%s ", row);
                free(row);
            }
            row_count++;
        }
        if (past_end) break;

        /* NEXT N counts records examined, not records matched nor those
         * passed over; the last of them is where the pointer stays */
        if (has_limit && !hidden && --remaining == 0) break;

        /* Advance: past the last, the record past the end */
        if (off_index) {
            off_index = 0;
            if (index_current_recno(idx) == 0) { expr_ctx.eof_flag = 1; dbf_move_eof(db); }
        } else if (idx) {
            if (index_next(idx) < 0) { expr_ctx.eof_flag = 1; dbf_move_eof(db); }
        } else {
            if (db->current_record >= db->record_count) { expr_ctx.eof_flag = 1; dbf_move_eof(db); }
            else dbf_read_record(db, db->current_record + 1);
        }
        if (c.scope.type == SCOPE_RECORD) break;
    }

    follow_relations();   /* where the walk left the table */
    if (dbase) PRINT_TO(to_file, "\n");   /* dBASE III ends a listing with its line */
    if (to_file) fclose(to_file);
    /* the pointer stays where the walk ended: after ALL, the end of the file */
}

static void cmd_list(dbf_t *db, lexer_t *l) {
    common_list_display(db, l, 0);
}

static void cmd_display(dbf_t *db, lexer_t *l) {
    common_list_display(db, l, 1);
}

/* ---- DISPLAY STRUCTURE ---- */
static void cmd_display_structure(dbf_t *db) {
    int i;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (val_dbase_widths()) {   /* dBASE III's layout, a blank line before and after */
        static const char *const names[] = { "Character", "Numeric", "Date", "Logical", "Memo", "Float" };
        char name[128];
        int y, m, d;
        size_t n;
        dbf_last_update(db, &y, &m, &d);
        str_copy(name, db == &cur_wa()->db && cur_wa()->named[0] ? cur_wa()->named : db->filename, sizeof name);
        n = strlen(name);
        if (n > 4 && strcasecmp(name + n - 4, ".DBF") == 0 && db != &cur_wa()->db) memcpy(name + n - 4, ".dbf", 4);
        printf("\nStructure for database: %s\n", name);
        printf("Number of data records:%8d\n", (int)db->record_count);
        printf("Date of last update   : %02d/%02d/%02d\n", m, d, y % 100);
        printf("Field  Field Name  Type       Width    Dec\n");
        for (i = 0; i < db->field_count; i++) {
            const char *t = strchr("CNDLMF", db->fields[i].type)
                          ? names[strchr("CNDLMF", db->fields[i].type) - "CNDLMF"] : "?";
            /* SET FIELDS's list marks its fields (dBASE III PLUS) */
            printf("%5d %c%-10s  %-10s%6d", i + 1, dbf_view_on && db->fields[i].listed ? '>' : ' ', db->fields[i].name, t, db->fields[i].length);
            if (db->fields[i].decimals > 0) printf("%7d", db->fields[i].decimals);
            printf("\n");
        }
        printf("** Total **%24d\n", (int)db->record_size);
        return;
    }
    printf("Structure for database: %s\n", db->filename);
    printf("Number of records: %d\n", (int)db->record_count);
    printf("Header size: %d\n", (int)db->header_size);
    printf("Record size: %d\n", (int)db->record_size);
    printf("Field  Name        Type  Width  Dec\n");
    for (i = 0; i < db->field_count; i++) {
        printf("%5d  %-10s  %c      %2d      %d\n",
               i + 1, db->fields[i].name, db->fields[i].type,
               db->fields[i].length, db->fields[i].decimals);
    }
    printf("** Total **                  %2d\n", (int)db->record_size);
}

/* ---- DISPLAY STATUS ---- */
static void cmd_display_status(void) {
    int i, any_open = 0;

    printf("Currently selected database:\n");
    for (i = 0; i < area_count(); i++) {
        work_area_t *wa = area_get(i);
        if (!dbf_is_open(&wa->db)) continue;
        any_open = 1;

        printf("  Select area: %d, Database in use: %s",
               i + 1, wa->db.filename);
        if (wa->alias[0])
            printf("  Alias: %s", wa->alias);
        printf("\n");

        /* Show indexes */
        if (wa->num_indexes > 0) {
            int j;
            /* Show controlling index first */
            if (wa->order > 0 && wa->order <= wa->num_indexes) {
                index_t *idx = &wa->indexes[wa->order - 1];
                printf("    Master index file: %s  Key: %s\n",
                       idx->filename, idx->key_expr);
            }
            /* Show remaining indexes */
            for (j = 0; j < wa->num_indexes; j++) {
                if (j + 1 == wa->order) continue; /* skip master, already shown */
                printf("    Index file: %s  Key: %s\n",
                       wa->indexes[j].filename, wa->indexes[j].key_expr);
            }
        }

        /* Show filter */
        if (wa->filter_cond[0])
            printf("    Filter: %s\n", wa->filter_cond);

        /* Show relation */
        {
            int r;
            for (r = 0; r < wa->nrel; r++)
                if (wa->rel[r].expr[0])
                    printf("    Relation: %s into area %d\n", wa->rel[r].expr, wa->rel[r].target + 1);
        }
    }

    if (!any_open)
        printf("  No database is in use\n");

    printf("\nFile search path:\n  (none)\n");
    printf("\nDefault disk drive: .\n");

    /* Procedure file */
    {
        const char *proc = prog_get_procedure_name();
        if (proc)
            printf("\nProcedure file: %s\n", proc);
    }

    printf("\n");
    set_display(&set_opts);
}

/* ---- STORE expr TO var ---- */
/* The text is one expression and nothing after it: dBASE III refuses
 * STORE 3 4 TO x, x = 1 2, ? 1 2 and DO WHILE x > 5 6, where the rest of
 * the line was passed over in silence.  A macro's text is judged when it
 * is expanded. */
static int expr_whole(const char *text) {
    const char *pp = text, *err = NULL;
    ast_node_t *n;
    if (strchr(text, '&')) return 1;
    n = ast_compile_adv(&pp, expr_ctx.vars, &err);
    if (!n) return 1;   /* not an expression at all: the evaluator says why */
    ast_free(n);
    return *skip_ws(pp) == '\0';
}

int cmd_expr_whole(const char *text) { return expr_whole(text); }

/* &name = e, &name := e: the variable the macro names given e, which is
 * read as written (a LOCAL in it is the LOCAL), the variable never a LOCAL
 * -- "you cannot refer to local variables within macro variables" (Clipper
 * 5.2): a PRIVATE or PUBLIC of the name, made if there is none.  1 when
 * the statement was this; 0 leaves it to the expansion of the whole line
 * (&el[i] = 1, &cmd). */
static int macro_assign(const char *p) {
    char mname[MEMVAR_NAMELEN], target[MEMVAR_NAMELEN];
    const char *q = p + 1, *rhs;
    value_t tv, val;
    int n = 0, i;
    while ((isalnum((unsigned char)*q) || *q == '_') && n < MEMVAR_NAMELEN - 1) mname[n++] = *q++;
    mname[n] = '\0';
    if (*q == '.') q++;
    q = skip_ws(q);
    if (!n || !((q[0] == '=' && q[1] != '=') || (q[0] == ':' && q[1] == '='))) return 0;
    if (memvar_find(&memvar_store, mname, &tv) != 0 || tv.type != VAL_CHAR) return 0;
    str_copy(target, skip_ws(val_text(&tv)), sizeof target);
    trim_right(target);
    if (!is_ident_start(target[0])) return 0;
    for (i = 1; target[i]; i++)
        if (!isalnum((unsigned char)target[i]) && target[i] != '_') return 0;
    if (lex_is_reserved(target)) {
        prog_error_fmt(ERR_SYNTAX, "%s is a reserved keyword", target);
        return 1;
    }
    rhs = q + (q[0] == '=' ? 1 : 2);
    if (!expr_whole(rhs)) {
        prog_error(ERR_SYNTAX, "Syntax error");
        return 1;
    }
    if (ast_eval_adv(&expr_ctx, &rhs, &val) != 0) {
        report_expr_error();
        return 1;
    }
    talk_value(&val);
    val = val_as_variable(&val);
    memvar_locals_hidden++;
    memvar_set(&memvar_store, target, &val);
    memvar_locals_hidden--;
    return 1;
}

static void cmd_store(dbf_t *db, lexer_t *l) {
    char expr_str[256];
    value_t val;
    char name[MEMVAR_NAMELEN];

    (void)db;

    /* Expression start */
    const char *expr_start = lex_src(l);
    lexer_t tmp = *l;
    while (tmp.current.type != TOK_EOF && !cmd_kw(&tmp, "TO"))
        lex_next(&tmp);
    
    if (!cmd_kw(&tmp, "TO")) {
        cmd_syntax("STORE <expr> TO <variable>");
        return;
    }

    int len = (int)(lex_src(&tmp) - expr_start);
    if (len >= (int)sizeof(expr_str)) len = (int)sizeof(expr_str) - 1;
    memcpy(expr_str, expr_start, len);
    expr_str[len] = '\0';
    trim_right(expr_str);

    if (!expr_whole(expr_str)) {
        prog_error(ERR_SYNTAX, "Unrecognized phrase/keyword in command");
        return;
    }
    if (ast_eval_dynamic(expr_str, &expr_ctx, &val) != 0) {
        report_expr_error();
        return;
    }

    lex_next(&tmp); /* skip TO */
    if (tmp.current.type != TOK_IDENT) {
        cmd_syntax("STORE <expr> TO <variable>");
        return;
    }
    str_copy(name, tmp.current.text, sizeof(name));
    str_upper(name);

    lex_next(&tmp);
    int is_array = 0;
    value_t mv;
    if (memvar_find(&memvar_store, name, &mv) == 0 && mv.type == VAL_ARRAY)
        is_array = 1;

    /* STORE x TO arr replaces the array, as Clipper's assignment does
     * (dBASE IV refused it) */
    if ((is_array && (tmp.current.type == TOK_LPAREN || tmp.current.type == TOK_LBRACKET)) ||
        (tmp.current.type == TOK_LBRACKET)) {
        token_type_t end_type = (tmp.current.type == TOK_LPAREN) ? TOK_RPAREN : TOK_RBRACKET;
        const char *next_p = tmp.token_start + 1; /* skip [ or ( */
        value_t row_v, col_v;
        int row = 0, col = -1;   /* col -1: no second index */
        if (ast_eval_adv(&expr_ctx, &next_p, &row_v) == 0 && row_v.type == VAL_NUM) {
            row = (int)row_v.num;
            lexer_init_ext(&tmp, next_p, expr_ctx.vars);
            if (tmp.current.type == TOK_COMMA) {
                next_p = tmp.token_start + 1; /* skip , */
                if (ast_eval_adv(&expr_ctx, &next_p, &col_v) == 0 && col_v.type == VAL_NUM) {
                    col = (int)col_v.num;
                    lexer_init_ext(&tmp, next_p, expr_ctx.vars);
                }
            }
            if (tmp.current.type == end_type) {
                lex_next(&tmp);
            }
            int res = memvar_set_elem(&memvar_store, name, row, col, &val);
            if (res == -2) {
                prog_error(ERR_RECORD_RANGE, "Array index out of bounds");
            } else if (res == -1) {
                prog_error(ERR_SYNTAX, "Variable is not an array");
            }
            return;
        }
    }

    if (lex_is_reserved(name)) {
        char err[128];
        snprintf(err, sizeof(err), "%s is a reserved keyword", name);
        prog_error(ERR_SYNTAX, err);
        return;
    }

    talk_value(&val);
    val = val_as_variable(&val);
    memvar_set(&memvar_store, name, &val);
    /* STORE x TO a, b, c: the rest of the list */
    while (tmp.current.type == TOK_COMMA) {
        lex_next(&tmp);
        if (tmp.current.type != TOK_IDENT) break;
        str_copy(name, tmp.current.text, sizeof(name));
        str_upper(name);
        memvar_set(&memvar_store, name, &val);
        lex_next(&tmp);
    }
}

/* ---- RELEASE ---- */
static void cmd_release(const char *arg) {
    const char *p = skip_ws(arg);
    char name[MEMVAR_NAMELEN];
    int i;

    if (str_imatch(p, "ALL")) {
        const char *q = skip_ws(p + 3);
        if (str_imatch(q, "LIKE")) {
            q = skip_ws(q + 4);
            char pat[MEMVAR_NAMELEN];
            int pi = 0;
            while (*q && *q != ' ' && *q != '\t' && pi < MEMVAR_NAMELEN - 1)
                pat[pi++] = *q++;
            pat[pi] = '\0';
            str_upper(pat);
            memvar_release_matching(&memvar_store, pat, 1);
        } else if (str_imatch(q, "EXCEPT")) {
            q = skip_ws(q + 6);
            char pat[MEMVAR_NAMELEN];
            int pi = 0;
            while (*q && *q != ' ' && *q != '\t' && pi < MEMVAR_NAMELEN - 1)
                pat[pi++] = *q++;
            pat[pi] = '\0';
            str_upper(pat);
            memvar_release_matching(&memvar_store, pat, 0);
        } else {
            memvar_release_all(&memvar_store);
        }
        return;
    }

    while (*p) {
        i = 0;
        while (is_ident_char(*p) && i < MEMVAR_NAMELEN - 1)
            name[i++] = *p++;
        name[i] = '\0';

        if (name[0] != '\0') {
            if (memvar_release(&memvar_store, name) < 0)
                prog_error_fmt(ERR_VAR_NOT_FOUND, "Variable not found: %s", name);
        }

        p = skip_ws(p);
        if (*p == ',') { p++; p = skip_ws(p); }
        else break;
    }
}

/* ---- DELETE [scope] [FOR cond] ---- */
static int delete_cb(dbf_t *db, uint32_t recno, void *userdata) {
    (void)recno; (void)userdata;
    db->record_buf[0] = '*';
    db->record_dirty = 1;
    dbf_flush_record(db);
    return REC_CONTINUE;
}

static int recall_cb(dbf_t *db, uint32_t recno, void *userdata) {
    (void)recno; (void)userdata;
    db->record_buf[0] = ' ';
    db->record_dirty = 1;
    dbf_flush_record(db);
    return REC_CONTINUE;
}

static void cmd_delete(dbf_t *db, lexer_t *l) {
    clause_t c;
    int count;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (l->current.type == TOK_EOF) {
        if (db->current_record == 0 || expr_ctx.eof_flag) {
            if (val_dbase_widths()) {   /* no error to dBASE: nothing deleted */
                if (talk_dbase()) talk_line("No records deleted");
                return;
            }
            prog_error(ERR_RECORD_RANGE, "No current record");
            return;
        }
        db->record_buf[0] = '*';
        db->record_dirty = 1;
        dbf_flush_record(db);
        if (talk_dbase()) talk_records(1, "deleted");
        return;
    }

    clause_init(&c);
    c.scope.type = SCOPE_DEFAULT;
    if (parse_clauses(l, &c) < 0) return;

    /* the pointer where the walk ends, as REPLACE leaves it: past the end
     * after ALL, REST or FOR (dBASE III; it was left on the last deleted) */
    count = process_records(db, &c, PROC_SKIP_DELETED_ANY, delete_cb, NULL);
    if (count < 0) return;
    if (talk_dbase()) {
        if (count == 0) talk_line("No records deleted");
        else talk_records(count, "deleted");
    }
}

static void cmd_recall(dbf_t *db, lexer_t *l) {
    clause_t c;
    int count;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (l->current.type == TOK_EOF) {
        if (db->current_record == 0 || expr_ctx.eof_flag) {
            if (val_dbase_widths()) {   /* no error to dBASE: nothing recalled */
                if (talk_dbase()) talk_line("No records recalled");
                return;
            }
            prog_error(ERR_RECORD_RANGE, "No current record");
            return;
        }
        {
            int was = db->record_buf[0] == '*';
            if (was) {
                db->record_buf[0] = ' ';
                db->record_dirty = 1;
                dbf_flush_record(db);
            }
            if (talk_dbase()) {
                if (was) talk_records(1, "recalled");
                else talk_line("No records recalled");
            }
        }
        return;
    }

    clause_init(&c);
    c.scope.type = SCOPE_DEFAULT;
    if (parse_clauses(l, &c) < 0) return;

    count = process_records(db, &c, PROC_REQUIRE_DELETED, recall_cb, NULL);   /* as DELETE */
    if (count < 0) return;

    if (talk_dbase()) {
        if (count == 0) talk_line("No records recalled");
        else talk_records(count, "recalled");
    }
}

/* ---- PACK ---- */
static void cmd_pack(dbf_t *db) {
    uint32_t src, dst;
    int rec_size;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    rec_size = db->record_size;
    dst = 0;

    for (src = 1; src <= db->record_count; src++) {
        dbf_read_record(db, src);
        if (db->record_buf[0] == '*') continue;
        dst++;
        if (dst != src) {
            long pos = db->header_size + (long)(dst - 1) * rec_size;
            fseek(db->fp, pos, 0);
            fwrite(db->record_buf, 1, rec_size, db->fp);
        }
    }

    db->record_count = dst;
    dbf_write_header_counts(db);
    dbf_set_end(db);
    area_invalidate_all(db->filename);

    if (dst > 0) {
        dbf_read_record(db, 1);
        expr_ctx.eof_flag = 0;
    } else {
        db->current_record = 0;
        expr_ctx.eof_flag = 1;
    }

    /* Rebuild all indexes with new record numbers */
    if (cur_wa()->num_indexes > 0)
        indexes_rebuild_all(db);

    if (talk_dbase()) talk_records((long)dst, "copied");   /* dBASE's PACK words */
}

/* ---- ZAP ---- */
static void cmd_zap(dbf_t *db) {
    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    if (set_opts.safety && val_dbase_widths()) {   /* "Zap T.dbf? (Y/N)": No leaves it (dBASE) */
        char q[300], shown[256];
        size_t n;
        str_copy(shown, cur_wa()->named[0] ? cur_wa()->named : db->filename, sizeof shown);
        n = strlen(shown);
        if (n > 4 && strcasecmp(shown + n - 4, ".DBF") == 0) memcpy(shown + n - 4, ".dbf", 4);
        snprintf(q, sizeof q, "Zap %s?", shown);
        if (!safety_yes(q)) return;
    }

    db->record_count = 0;
    db->current_record = 0;
    db->record_dirty = 0;
    dbf_write_header_counts(db);
    dbf_set_end(db);
    area_invalidate_all(db->filename);
    dbf_move_eof(db);   /* the record past the end, both ends at once, as
                         * an empty table is (RECNO() 1; it was 0, BOF() .F.) */
    expr_ctx.eof_flag = 1;
    expr_ctx.bof_flag = 1;

    /* Clear all active indexes */
    if (cur_wa()->num_indexes > 0)
        indexes_clear_all();

    /* Reset .DBT memo file header */
    if (db->memo_fp) {
        db->next_memo_block = 1;
    }

}

/* ACCEPT, INPUT and WAIT start a new line and show their prompt there, an
 * expression of any type shown as ? shows it (dBASE III and Clipper
 * alike), or dflt when there is none; *pp is left at TO.  0: the prompt
 * failed, and has been reported. */
static int console_prompt(const char **pp, const char *dflt) {
    const char *p = skip_ws(*pp);
    value_t v;
    if (*p && !(str_imatch(p, "TO") && !is_ident_char(p[2]))) {
        if (ast_eval_adv(&expr_ctx, &p, &v) != 0) {
            report_expr_error();
            return 0;
        }
        cmd_qout(&v, 1, 1, 0);
    } else {
        cmd_output("\n");
        if (dflt) cmd_output(dflt);
    }
    *pp = skip_ws(p);
    return 1;
}

/* A line typed at the terminal for ACCEPT and INPUT, as dBASE III takes
 * it: each character shown where the console stands as it is typed,
 * Backspace taking the last back, Enter ending the line; Esc (SET ESCAPE
 * ON) interrupts, as between statements.  -1: no more input, or the
 * program was cancelled. */
static int console_line(char *buf, int size) {
    int n = 0;
    screen_set_raw(1);
    for (;;) {
        int k = screen_getkey(), c;
        if (k == KEY_NONE) {
            if (n == 0) { screen_set_raw(0); return -1; }
            break;
        }
        if (k == 13 || k == '\n') break;
        if (k == 27) {
            if (!cmd_get_escape()) continue;
            screen_set_raw(0);
            prog_interrupt();
            if (!prog_is_running()) return -1;
            screen_set_raw(1);
            continue;
        }
        if (k == K_BS || k == 127) {
            if (n > 0) {
                int r = screen_get_row(), col = screen_get_col();
                do n--; while (n > 0 && ((unsigned char)buf[n] & 0xC0) == 0x80);   /* a character's bytes */
                if (col > 0) {
                    screen_tgoto(r, col - 1);
                    screen_tputc(' ');
                    screen_tgoto(r, col - 1);
                }
            }
            continue;
        }
        c = cp_key_char(k);
        if (c < 0 || n >= size - 5) continue;
        {
            char ch[5];
            int m = cp_encode((unsigned)c, ch);
            memcpy(buf + n, ch, (size_t)m);
            n += m;
            ch[m] = '\0';
            cmd_output(ch);
        }
    }
    buf[n] = '\0';
    screen_set_raw(0);
    return n;
}

/* A line answered at the console, as ACCEPT reads it (dBASE III's "No
 * database is in USE.  Enter file name:"); -1 at the end of the input */
int cmd_ask_line(const char *prompt, char *buf, int size) {
    if (!out_at_line_start()) cmd_output("\n");
    cmd_output(prompt);   /* to the console stream, as ACCEPT's prompt goes */
    fflush(stdout);
    return (screen_term_available() ? console_line(buf, size) : read_line(buf, size)) < 0 ? -1 : 0;
}

int cmd_table_open(void) { return dbf_is_open(cur_db()); }

/* ---- ACCEPT ---- */
static void cmd_accept(const char *arg) {
    const char *p = skip_ws(arg);
    char line[256];
    char name[MEMVAR_NAMELEN];
    int i;
    value_t val;

    if (!console_prompt(&p, NULL)) return;
    if (!str_imatch(p, "TO")) {
        cmd_syntax("ACCEPT [\"prompt\"] TO <variable>");
        return;
    }
    p = skip_ws(p + 2);

    i = 0;
    while (is_ident_char(*p) && i < MEMVAR_NAMELEN - 1)
        name[i++] = *p++;
    name[i] = '\0';

    if (name[0] == '\0') {
        cmd_syntax("ACCEPT [\"prompt\"] TO <variable>");
        return;
    }
    if (lex_is_reserved(name)) {
        char err[128];
        snprintf(err, sizeof(err), "%s is a reserved keyword", name);
        prog_error(ERR_SYNTAX, err);
        return;
    }

    if ((screen_term_available() ? console_line(line, sizeof(line)) : read_line(line, sizeof(line))) < 0) {
        if (screen_term_available() && !prog_is_running()) return;   /* cancelled by Esc */
        line[0] = '\0';
    }

    val = val_str(line);
    memvar_set(&memvar_store, name, &val);
}

/* ---- INPUT ---- */
static void cmd_input(const char *arg) {
    const char *p = skip_ws(arg), *again = p;
    char line[256];
    char name[MEMVAR_NAMELEN];
    int i;
    value_t val;

    if (!console_prompt(&p, NULL)) return;
    if (!str_imatch(p, "TO")) {
        cmd_syntax("INPUT [\"prompt\"] TO <variable>");
        return;
    }
    p = skip_ws(p + 2);

    i = 0;
    while (is_ident_char(*p) && i < MEMVAR_NAMELEN - 1)
        name[i++] = *p++;
    name[i] = '\0';

    if (name[0] == '\0') {
        cmd_syntax("INPUT [\"prompt\"] TO <variable>");
        return;
    }
    if (lex_is_reserved(name)) {
        char err[128];
        snprintf(err, sizeof(err), "%s is a reserved keyword", name);
        prog_error(ERR_SYNTAX, err);
        return;
    }

    if (screen_term_available()) {
        /* dBASE III: a blank answer asks again on the next line, and one
         * that does not evaluate says why and asks again */
        for (;;) {
            const char *q = again;
            if (console_line(line, sizeof(line)) < 0) {
                if (!prog_is_running()) return;
                line[0] = '\0';
                break;
            }
            if (*skip_ws(line)) {
                ctx_setup();
                if (ast_eval_dynamic(line, &expr_ctx, &val) == 0) goto got;
                cmd_output("\n");
                cmd_output(expr_ctx.error ? expr_ctx.error : "Syntax error");
                expr_ctx.error = NULL;
            }
            if (!console_prompt(&q, NULL)) return;
        }
    } else if (read_line(line, sizeof(line)) < 0)
        line[0] = '\0';

    ctx_setup();
    if (ast_eval_dynamic(line, &expr_ctx, &val) != 0) {
        report_expr_error();
        val = val_num(0);
    }
got:
    val = val_as_variable(&val);        /* (held as an assignment holds it) */
    memvar_set(&memvar_store, name, &val);
}

/* ---- WAIT ---- */
static void cmd_wait(const char *arg) {
    const char *p = skip_ws(arg);
    char name[MEMVAR_NAMELEN];
    int has_to = 0;
    int c;

    if (!console_prompt(&p, "Press any key to continue...")) return;

    fflush(stdout);

    if (str_imatch(p, "TO")) {
        int i;
        p = skip_ws(p + 2);
        i = 0;
        while (is_ident_char(*p) && i < MEMVAR_NAMELEN - 1)
            name[i++] = *p++;
        name[i] = '\0';
        if (name[0] != '\0') {
            if (lex_is_reserved(name)) {
                char err[128];
                snprintf(err, sizeof(err), "%s is a reserved keyword", name);
                prog_error(ERR_SYNTAX, err);
                return;
            }
            has_to = 1;
        }
    }

    if (screen_term_available()) {
        /* a key, at once: a character shown and kept, any other key
         * (Enter, an arrow) the null string; Esc (SET ESCAPE ON)
         * interrupts (dBASE III) */
        int k, ch;
        char text[5];
        screen_set_raw(1);
        k = screen_getkey();
        screen_set_raw(0);
        if (k == KEY_NONE) k = 13;
        if (k == 27 && cmd_get_escape()) {
            prog_interrupt();
            return;
        }
        ch = cp_key_char(k);
        text[0] = '\0';
        if (ch >= 32) {
            text[cp_encode((unsigned)ch, text)] = '\0';
            cmd_output(text);
        }
        screen_set_lastkey(k);
        screen_check_key_handler(k);
        if (has_to) {
            value_t val = val_str(text);
            memvar_set(&memvar_store, name, &val);
        }
        return;
    }

    c = getchar();
    if (c == -1) c = 0;
    if (c != '\n') {
        int next = getchar();
        (void)next;
    }
    screen_set_lastkey((c == '\n') ? 13 : c);
    screen_check_key_handler((c == '\n') ? 13 : c);

    if (has_to) {
        char ch[2];
        value_t val;
        ch[0] = (c == '\n') ? ' ' : (char)c;
        ch[1] = '\0';
        val = val_str(ch);
        memvar_set(&memvar_store, name, &val);
    }
}

/* ---- ? / ?? (print expressions) ---- */

/* The names an expression reads, each looked up as its evaluation would
 * look it up (no side effects): 0, or -1 with the error of the first not
 * there.  Not inside a code block, and not what is assigned to. */
static int names_there(const ast_node_t *n) {
    value_t v;
    int i;
    if (!n) return 0;
    switch (n->type) {
    case AST_MEMVAR:
    case AST_FIELD:
    case AST_ALIAS_FIELD:
        return ast_eval((ast_node_t *)n, &expr_ctx, &v);
    case AST_ARRAY_ACCESS:
        if (ast_eval_name(&expr_ctx, n->array.name, &v) != 0) return -1;
        return names_there(n->array.index1) || names_there(n->array.index2) ? -1 : 0;
    case AST_BINOP:
        return names_there(n->binop.left) || names_there(n->binop.right) ? -1 : 0;
    case AST_UNOP:
        return names_there(n->unop.child);
    case AST_FUNC_CALL:
        for (i = 0; i < n->call.nargs; i++) if (names_there(n->call.args[i])) return -1;
        return 0;
    case AST_ASSIGN:
        return names_there(n->assign.value);
    case AST_ARRAY_LIT:
        for (i = 0; i < n->list.n; i++) if (names_there(n->list.elems[i])) return -1;
        return 0;
    case AST_INDEX:
        return names_there(n->index.base) || names_there(n->index.index) ? -1 : 0;
    case AST_SEND:
        if (names_there(n->send.base)) return -1;
        for (i = 0; i < n->send.nargs; i++) if (names_there(n->send.args[i])) return -1;
        return 0;
    default:
        return 0;
    }
}

/* A dBASE III ? line's text, held until the line is through (see
 * cmd_output_newline_flush) */
static char *line_held;
static size_t line_held_len, line_held_cap;
static int line_holding;      /* print_dbase is writing into line_held */
static int line_hold_on;      /* a ? line is in progress */

/* dBASE III's ?: the line's expressions compiled and their names found
 * first -- a name not there is the error, and nothing printed -- then the
 * new line, then each expression evaluated as it comes and printed: ?
 * COL(), COL() is 0 and 3, and what came before one that fails stays */
static void print_dbase(const char *arg, int newline) {
    ast_node_t *nodes[MAX_FUNC_ARGS];
    const char *p = skip_ws(arg), *err = NULL;
    int n = 0, i, ok = 1;
    while (*p && n < MAX_FUNC_ARGS) {
        if (!(nodes[n] = ast_compile_adv(&p, &memvar_store, &err))) {
            expr_ctx.error = err ? err : "Syntax error";
            report_expr_error();
            ok = 0;
            break;
        }
        n++;
        p = skip_ws(p);
        if (*p != ',') break;
        p = skip_ws(p + 1);
    }
    if (ok && *p) {   /* ? 1 2: dBASE's error, where the 2 was dropped */
        prog_error(ERR_SYNTAX, "Unrecognized phrase/keyword in command");
        ok = 0;
    }
    for (i = 0; ok && i < n; i++)
        if (names_there(nodes[i]) != 0) { report_expr_error(); ok = 0; }
    line_held_len = 0;
    line_hold_on = ok;
    if (ok && newline) { line_holding = 1; cmd_output("\n"); line_holding = 0; }
    for (i = 0; ok && i < n; i++) {
        value_t v;
        if (ast_eval(nodes[i], &expr_ctx, &v) != 0) {
            if (line_hold_on) line_held_len = 0;   /* dBASE found it before the line began */
            line_hold_on = 0;
            report_expr_error();
            break;
        }
        line_holding = line_hold_on;
        cmd_qout(&v, 1, 0, i > 0);
        line_holding = 0;
    }
    line_hold_on = 0;
    cmd_output_newline_flush();
    for (i = 0; i < n; i++) ast_free(nodes[i]);
}

static void cmd_print_expr(const char *arg, int newline) {
    const char *p;
    value_t vals[MAX_FUNC_ARGS];
    int n = 0;

    /* Compiled, ? is Clipper's QOUT(): its arguments are evaluated first,
     * then it starts a new line and prints them; ?? the same without the
     * new line, and an argument that fails prints nothing */
    if (val_dbase_widths()) { print_dbase(arg, newline); return; }
    p = skip_ws(arg);
    while (*p && n < MAX_FUNC_ARGS) {
        if (ast_eval_adv(&expr_ctx, &p, &vals[n]) != 0) {
            report_expr_error();
            return;
        }
        n++;
        p = skip_ws(p);
        if (*p == ',') {
            p = skip_ws(p + 1);
        } else {
            break;
        }
    }
    if (*p) {   /* ? 1 2: dBASE's error, where the 2 was dropped */
        prog_error(ERR_SYNTAX, "Unrecognized phrase/keyword in command");
        return;
    }

    cmd_qout(vals, n, newline, 0);
}

/* QOUT / QQOUT: a new line (QOUT), then the values, a space apart, to the
 * console stream (SET DEVICE is @ ... SAY's alone); after says the first
 * follows another, a space before it too */
void cmd_qout(const value_t *vals, int n, int newline, int after) {
    int i;
    if (newline) cmd_output("\n");
    for (i = 0; i < n; i++) {
        char buf[256];
        const char *text = buf;
        if (vals[i].type == VAL_CHAR) text = val_text(&vals[i]);   /* the whole text, however long */
        else val_to_display(&vals[i], buf, sizeof(buf));
        if (i > 0 || after) cmd_output(" ");
        cmd_output(text);
    }
}

/* ---- Helper: copy memo field from source to dest ---- */
static void copy_memo_field(dbf_t *src, int si, dbf_t *dest, int di) {
    char raw[16], *memo = NULL;
    int blk;
    dbf_get_field_raw(src, si, raw, sizeof(raw));
    blk = atoi(raw);
    if (blk > 0 && (memo = dbf_memo_read_all(src, blk)) != NULL) {
        int nb = dbf_memo_write(dest, memo, strlen(memo));
        if (nb > 0) {
            char bs[16];
            snprintf(bs, sizeof(bs), "%10d", nb);
            dbf_set_field_raw(dest, di, bs);
        }
    }
    free(memo);
}

/* Forward declarations for helpers defined later (used by APPEND FROM) */
static const char *parse_filename_raw(const char *arg, char *filename, int size);
static int has_extension(const char *filename);

/* ---- COPY TO: one walk (process_records: scope, FOR, WHILE, SET
 * DELETED, the filter, the controlling index), three ways to write a
 * record ---- */

typedef struct {
    int *field_indices;
    int nfields;          /* 0: every field */
    dbf_t *dest;          /* a table */
    FILE *fp;             /* SDF or DELIMITED */
    char quote_char;
    int blank_mode;
} copy_ctx_t;

static int copy_field_index(const copy_ctx_t *k, int f) {
    return k->nfields ? k->field_indices[f] : f;
}

static int copy_table_cb(dbf_t *db, uint32_t recno, void *userdata) {
    copy_ctx_t *k = userdata;
    int f, fc = k->nfields ? k->nfields : db->field_count;
    (void)recno;
    dbf_append_blank(k->dest);
    for (f = 0; f < fc; f++) {
        int fi = copy_field_index(k, f);
        if (db->fields[fi].type == 'M')
            copy_memo_field(db, fi, k->dest, f);
        else
            dbf_copy_field(db, fi, k->dest, f);
    }
    /* a deleted record is copied deleted (dBASE III; Clipper: "retain
     * their deleted status") */
    k->dest->record_buf[0] = db->record_buf[0] == '*' ? '*' : ' ';
    k->dest->record_dirty = 1;
    dbf_flush_record(k->dest);
    return REC_CONTINUE;
}

static int copy_sdf_cb(dbf_t *db, uint32_t recno, void *userdata) {
    copy_ctx_t *k = userdata;
    int f, fc = k->nfields ? k->nfields : db->field_count;
    (void)recno;
    for (f = 0; f < fc; f++) {
        int fi = copy_field_index(k, f);
        char type = db->fields[fi].type, raw[256];
        int flen = db->fields[fi].length, j;

        if (type == 'M') {
            /* Memo: write spaces to field width (typically 10) */
            for (j = 0; j < flen; j++) fputc(' ', k->fp);
            continue;
        }
        dbf_get_field_raw(db, fi, raw, sizeof(raw));
        if (type == 'L') strcpy(raw, FIELD_LOGIC_TRUE(raw[0]) ? "T" : "F");   /* y, ? or a blank: T or F */
        if (type == 'D') {
            /* Date: write as YYYYMMDD (8 chars) */
            for (j = 0; j < 8 && raw[j]; j++) fputc(raw[j], k->fp);
            for (; j < 8; j++) fputc(' ', k->fp);
        } else {
            /* C, N, F, L: write raw, padded to field length */
            int len = strlen(raw);
            if (len > flen) len = flen;
            for (j = 0; j < len; j++) fputc(raw[j], k->fp);
            for (; j < flen; j++) fputc(' ', k->fp);
        }
    }
    fputc('\r', k->fp);
    fputc('\n', k->fp);
    return REC_CONTINUE;
}

static int copy_delimited_cb(dbf_t *db, uint32_t recno, void *userdata) {
    copy_ctx_t *k = userdata;
    int f, fc = k->nfields ? k->nfields : db->field_count, first = 1;
    (void)recno;
    for (f = 0; f < fc; f++) {
        int fi = copy_field_index(k, f);
        char type = db->fields[fi].type, raw[256];
        int len;

        if (type == 'M') continue; /* skip memo fields */
        if (!first)
            fputc(k->blank_mode ? ' ' : ',', k->fp);
        first = 0;

        dbf_get_field_raw(db, fi, raw, sizeof(raw));   /* a logical as stored (SDF's is T or F) */
        /* Trim trailing spaces */
        len = strlen(raw);
        while (len > 0 && raw[len - 1] == ' ') len--;
        raw[len] = '\0';
        /* Trim leading spaces for non-character fields */
        if (type != 'C') {
            char *p = raw;
            while (*p == ' ') p++;
            if (p != raw) memmove(raw, p, strlen(p) + 1);
            len = strlen(raw);
        }
        if (type == 'C' && !k->blank_mode) {
            /* Character: quoted, embedded quotes doubled */
            int j;
            fputc(k->quote_char, k->fp);
            for (j = 0; j < len; j++) {
                if (raw[j] == k->quote_char)
                    fputc(k->quote_char, k->fp);
                fputc(raw[j], k->fp);
            }
            fputc(k->quote_char, k->fp);
        } else {
            /* Numeric, Date, Logical, or BLANK mode: unquoted */
            fputs(raw, k->fp);
        }
    }
    fputc('\r', k->fp);
    fputc('\n', k->fp);
    return REC_CONTINUE;
}

/* ---- COPY TO <file> [FIELDS ...] [scope] [FOR ...] [WHILE ...]
 *      [SDF | DELIMITED [WITH <char> | BLANK] | TYPE SDF | TYPE DELIMITED]
 * the clauses in any order.  (FOR was taken only straight after the
 * scope, WHILE never: COPY TO x WHILE n < 4 FOR n > 2 copied every
 * record.) ---- */
static void cmd_copy_to(dbf_t *db, const char *arg) {
    char filename[64];
    const char *p;
    int field_indices[DBF_MAX_FIELDS];
    int nfields = 0;
    enum { COPY_DBF, COPY_SDF, COPY_DELIMITED } kind = COPY_DBF;
    copy_ctx_t k;
    clause_t c;
    lexer_t l;
    dbf_t dest;
    record_callback_t cb;
    int count;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    p = parse_filename_raw(arg, filename, sizeof(filename));
    if (filename[0] == '\0') {
        cmd_syntax("COPY TO <filename> [FIELDS f1,f2,...] [scope] [DELIMITED [WITH <char>|BLANK]] [FOR cond]");
        return;
    }

    memset(&k, 0, sizeof k);
    k.quote_char = '"';
    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;
    for (;;) {
        p = skip_ws(p);
        if (!*p) break;
        if (str_imatch(p, "FIELDS")) {
            nfields = parse_field_list(db, skip_ws(p + 6), field_indices, DBF_MAX_FIELDS, &p);
            if (nfields < 0) return;
        } else if (str_imatch(p, "SDF")) {
            kind = COPY_SDF;
            p += 3;
        } else if (str_imatch(p, "TYPE") && str_imatch(skip_ws(p + 4), "SDF")) {
            kind = COPY_SDF;
            p = skip_ws(p + 4) + 3;
        } else if (str_imatch(p, "TYPE") && str_imatch(skip_ws(p + 4), "DELIMITED")) {
            kind = COPY_DELIMITED;
            p = skip_ws(p + 4) + 9;
        } else if (str_imatch(p, "DELIMITED")) {
            kind = COPY_DELIMITED;
            p = skip_ws(p + 9);
            if (str_imatch(p, "WITH")) {
                p = skip_ws(p + 4);
                if (str_imatch(p, "BLANK")) {
                    k.blank_mode = 1;
                    p += 5;
                } else if (*p) {
                    k.quote_char = *p++;
                }
            }
        } else {
            /* scope, FOR and WHILE, as every command takes them */
            const char *at;
            lexer_init_ext(&l, p, cmd_get_memvar_store());
            if (parse_clauses(&l, &c) < 0) return;
            at = l.current.type == TOK_EOF ? p + strlen(p) : lex_src(&l);
            if (at == p) {
                prog_error(ERR_SYNTAX, "Syntax error");
                return;
            }
            p = at;
        }
    }
    if (nfields == 0) nfields = view_fields(db, field_indices);   /* SET FIELDS's, without a list */
    k.nfields = nfields;
    k.field_indices = field_indices;

    if (kind != COPY_DBF) {
        if (!has_extension(filename))
            strcat(filename, ".TXT");
        if (!safety_ok(filename)) return;
        k.fp = xb_fopen(filename, "wb");
        if (!k.fp) {
            prog_error_fmt(ERR_CANNOT_CREATE, "Error creating %s", filename);
            return;
        }
        cb = kind == COPY_SDF ? copy_sdf_cb : copy_delimited_cb;
    } else {
        dbf_field_t dest_fields[DBF_MAX_FIELDS];
        int dest_nfields = nfields ? nfields : db->field_count, f;
        uint16_t off = 0;

        if (!has_extension(filename))
            strcat(filename, ".DBF");
        for (f = 0; f < dest_nfields; f++) {
            dest_fields[f] = db->fields[nfields ? field_indices[f] : f];
            dest_fields[f].offset = off;
            off += dest_fields[f].length;
        }
        if (create_table_asked(filename, dest_fields, dest_nfields) < 0)
            return;
        for (f = 0; f < dest_nfields; f++) {
            if (dest_fields[f].type == 'M') {   /* a .DBT for its memo fields */
                dbf_memo_create(filename);
                break;
            }
        }
        dbf_init(&dest);
        if (dbf_open(&dest, filename) < 0) {
            prog_error_fmt(ERR_CANNOT_OPEN, "Error opening %s", filename);
            return;
        }
        k.dest = &dest;
        cb = copy_table_cb;
    }

    count = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET, cb, &k);
    if (k.dest) dbf_close(k.dest);
    if (k.fp) fclose(k.fp);
    if (count >= 0 && talk_dbase()) talk_records(count, "copied");
}

/* ---- COPY STRUCTURE TO ---- */
static void cmd_copy_structure(dbf_t *db, const char *arg) {
    char filename[64];
    int field_indices[DBF_MAX_FIELDS], nfields, f;
    const char *p;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    p = parse_filename(arg, filename, sizeof(filename));

    if (filename[0] == '\0' || str_icmp(filename, ".DBF") == 0) {
        cmd_syntax("COPY STRUCTURE TO <filename> [FIELDS list]");
        return;
    }

    /* FIELDS list: those, in its order (dBASE III and Clipper; the list
     * was passed over, every field copied); else every field */
    p = skip_ws(p);
    if (str_imatch(p, "FIELDS")) {
        nfields = parse_field_list(db, skip_ws(p + 6), field_indices, DBF_MAX_FIELDS, &p);
        if (nfields < 0) return;
    } else if ((nfields = view_fields(db, field_indices)) == 0) {   /* SET FIELDS's, or every one */
        for (f = 0; f < db->field_count; f++) field_indices[f] = f;
        nfields = db->field_count;
    }

    /* Recompute offsets for create */
    {
        dbf_field_t fields[DBF_MAX_FIELDS];
        uint16_t off = 0;
        for (f = 0; f < nfields; f++) {
            fields[f] = db->fields[field_indices[f]];
            fields[f].offset = off;
            off += fields[f].length;
        }
        if (create_table_asked(filename, fields, nfields) < 0) {
            return;
        }

        /* Create .DBT if any memo fields */
        for (f = 0; f < nfields; f++) {
            if (fields[f].type == 'M') {
                dbf_memo_create(filename);
                break;
            }
        }
    }

}

/* ---- COPY STRUCTURE EXTENDED TO ---- */
static void cmd_copy_structure_extended(dbf_t *db, const char *arg) {
    char filename[64];
    dbf_field_t ext_fields[4];
    dbf_t dest;
    int i;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    parse_filename(arg, filename, sizeof(filename));
    if (filename[0] == '\0' || str_icmp(filename, ".DBF") == 0) {
        cmd_syntax("COPY STRUCTURE EXTENDED TO <filename>");
        return;
    }

    /* Define the extended structure: 4 fields */
    memset(ext_fields, 0, sizeof(ext_fields));

    strcpy(ext_fields[0].name, "FIELD_NAME");
    ext_fields[0].type = 'C';
    ext_fields[0].length = 10;
    ext_fields[0].offset = 0;

    strcpy(ext_fields[1].name, "FIELD_TYPE");
    ext_fields[1].type = 'C';
    ext_fields[1].length = 1;
    ext_fields[1].offset = 10;

    strcpy(ext_fields[2].name, "FIELD_LEN");
    ext_fields[2].type = 'N';
    ext_fields[2].length = 3;
    ext_fields[2].decimals = 0;
    ext_fields[2].offset = 11;

    strcpy(ext_fields[3].name, "FIELD_DEC");
    ext_fields[3].type = 'N';
    ext_fields[3].length = 3;
    ext_fields[3].decimals = 0;
    ext_fields[3].offset = 14;

    if (create_table_asked(filename, ext_fields, 4) < 0) {
        return;
    }

    dbf_init(&dest);
    if (dbf_open(&dest, filename) < 0) {
        prog_error_fmt(ERR_CANNOT_OPEN, "Error opening %s", filename);
        return;
    }

    for (i = 0; i < db->field_count; i++) {
        char numbuf[8];
        dbf_append_blank(&dest);
        dbf_set_field_raw(&dest, 0, db->fields[i].name);
        numbuf[0] = db->fields[i].type;
        numbuf[1] = '\0';
        dbf_set_field_raw(&dest, 1, numbuf);
        snprintf(numbuf, sizeof(numbuf), "%d", db->fields[i].length);
        dbf_set_field_raw(&dest, 2, numbuf);
        snprintf(numbuf, sizeof(numbuf), "%d", db->fields[i].decimals);
        dbf_set_field_raw(&dest, 3, numbuf);
        dbf_flush_record(&dest);
    }

    dbf_close(&dest);   /* nothing said ("5 field(s) copied", with TALK off) */
}

/* ---- APPEND FROM ---- */

/* APPEND FROM's clauses: the file's kind, FIELDS, the scope, FOR and WHILE */
typedef struct {
    enum { APP_DBF, APP_SDF, APP_DELIMITED } kind;
    char quote_char;          /* DELIMITED WITH <char> */
    int blank_mode;           /* DELIMITED WITH BLANK */
    int nnames;               /* FIELDS: the names, none for all */
    char names[DBF_MAX_FIELDS][DBF_MAX_FIELD_NAME];
    clause_t c;
} append_opts_t;

/* A new record from a text file: the FOR, WHILE and scope asked of it
 * (there is no other record to ask), then kept -- written, and into the
 * indexes -- or taken back.  1 kept, 0 not, -1 an error, 2 WHILE or the
 * scope ended the file */
typedef struct {
    dbf_t *db;
    append_opts_t *o;
    uint32_t seen;            /* the file's records so far */
    int count;
    int error;
} append_text_t;

static void append_take_back(dbf_t *db) {
    db->record_count--;
    db->current_record = 0;
    db->record_dirty = 0;
    dbf_write_header_counts(db);
}

/* A table with an index open: INSERT is APPEND there, as in dBASE III */
static int any_index_active(void) {
    work_area_t *wa = cur_wa();
    int i;
    for (i = 0; i < wa->num_indexes; i++)
        if (wa->indexes[i].active) return 1;
    return 0;
}

/* The last record, a new one, taken back: its keys out of the indexes,
 * then the record (APPEND's full screen, a record it is not to keep) */
void cmd_append_take_back(dbf_t *db) {
    work_area_t *wa = cur_wa();
    char keys[MAX_INDEXES][MAX_INDEX_KEY + 1];
    int i;
    if (db->record_count == 0) return;
    if (db->current_record != db->record_count) dbf_read_record(db, db->record_count);
    indexes_capture_keys(db, keys);
    for (i = 0; i < wa->num_indexes; i++) {
        index_t *idx = &wa->indexes[i];
        if (idx->active && keys[i][0]) {
            index_remove(idx, keys[i], db->current_record);
            index_flush(idx);
        }
    }
    append_take_back(db);
}

/* INSERT BLANK [BEFORE]: a blank record after the current one, or before
 * it, the records after it moved up one, as dBASE III puts it; with an
 * index open, or at the end of the file, APPEND BLANK's.  The new
 * record's number, 0 when there is none */
uint32_t cmd_insert_blank(dbf_t *db, int before) {
    uint32_t at, r;
    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return 0;
    }
    if (db->record_dirty) dbf_flush_record(db);
    at = db->current_record;
    if (!before) at++;
    if (at == 0) at = 1;
    if (any_index_active() || at > db->record_count) {
        uint32_t n = db->record_count;
        cmd_append_blank(db);
        return db->record_count > n ? db->current_record : 0;
    }
    if (dbf_append_blank_ex(db, wa_writes_eager(db)) < 0) {
        prog_error(ERR_FILE_IO, "Error appending record");
        return 0;
    }
    for (r = db->record_count; r > at; r--) {   /* each record up one, from the end */
        dbf_read_record(db, r - 1);
        db->current_record = r;
        db->record_dirty = 1;
        dbf_flush_record(db);
    }
    db->current_record = at;
    memset(db->record_buf, ' ', db->record_size);
    db->record_dirty = 1;
    dbf_flush_record(db);
    expr_ctx.eof_flag = 0;
    expr_ctx.bof_flag = 0;
    return at;
}

/* INSERT's record taken back: the records after it down one again (with
 * an index open it was APPEND's, the last) */
void cmd_insert_take_back(dbf_t *db, uint32_t at) {
    uint32_t r;
    if (any_index_active() || at >= db->record_count) { cmd_append_take_back(db); return; }
    for (r = at; r < db->record_count; r++) {
        dbf_read_record(db, r + 1);
        db->current_record = r;
        db->record_dirty = 1;
        dbf_flush_record(db);
    }
    db->current_record = db->record_count;
    append_take_back(db);
}

static int append_text_finish(append_text_t *t) {
    dbf_t *db = t->db;
    clause_t *c = &t->o->c;
    value_t cond;
    t->seen++;
    if (c->scope.type == SCOPE_NEXT && t->seen > c->scope.count) { append_take_back(db); return 2; }
    if (c->scope.type == SCOPE_RECORD && t->seen != c->scope.count) {
        append_take_back(db);
        return t->seen > c->scope.count ? 2 : 0;
    }
    if (c->while_cond[0]) {
        if (ast_eval_dynamic(c->while_cond, &expr_ctx, &cond) != 0) { report_expr_error(); append_take_back(db); return -1; }
        if (cond.type != VAL_LOGIC || !cond.logic) { append_take_back(db); return 2; }
    }
    if (c->for_cond[0]) {
        if (ast_eval_dynamic(c->for_cond, &expr_ctx, &cond) != 0) { report_expr_error(); append_take_back(db); return -1; }
        if (cond.type != VAL_LOGIC || !cond.logic) { append_take_back(db); return 0; }
    }
    dbf_flush_record(db);
    indexes_insert_current(db);
    t->count++;
    return 1;
}

/* A field of a text file into the new record: a number as VAL() reads
 * it, a date as it is written (YYYYMMDD, as COPY TO writes it) and a
 * logical its first character, as dBASE III and Clipper read them */
static void append_text_field(dbf_t *db, int f, const char *val) {
    char formatted[256];
    switch (db->fields[f].type) {
    case 'M': return;
    case 'F': case 'N':
        field_format_numeric(formatted, db->fields[f].length, db->fields[f].decimals, val);
        break;
    case 'L':
        formatted[0] = *val ? *val : ' ';
        formatted[1] = '\0';
        break;
    default:   /* C, and D: the text as it is */
        field_format_char(formatted, db->fields[f].length, val);
        break;
    }
    dbf_set_field_raw(db, f, formatted);
}

static int append_row_cb(int line, const csv_row_t *row, void *ud) {
    append_text_t *t = (append_text_t *)ud;
    dbf_t *db = t->db;
    int f, nf, r;
    (void)line;
    dbf_append_blank_ex(db, wa_writes_eager(db));
    nf = row->num_fields < db->field_count ? row->num_fields : db->field_count;   /* by position */
    for (f = 0; f < nf; f++) append_text_field(db, f, row->fields[f]);
    r = append_text_finish(t);
    if (r < 0) t->error = 1;
    return r < 0 || r == 2;   /* stop */
}

static void append_from_delimited(dbf_t *db, const char *filename, append_text_t *t) {
    static csv_parser_t parser; /* ~33KB — static to avoid stack overflow */
    append_opts_t *o = t->o;
    FILE *fp;
    char buf[4096];
    int n, rc;

    if (o->blank_mode) rc = csv_import_blank(filename, append_row_cb, t);
    else if (!report_clipper_layout())   /* the interpreter reads it as dBASE III does */
        rc = csv_import_dbase(filename, o->quote_char, append_row_cb, t);
    else {
        fp = xb_fopen(filename, "rb");
        rc = fp ? 0 : -1;
        if (fp) {
            csv_parser_init(&parser, o->quote_char, append_row_cb, t);
            while ((n = (int)fread(buf, 1, sizeof(buf), fp)) > 0) {
                char *z = memchr(buf, 0x1A, (size_t)n);   /* the end of the file */
                if (csv_parser_feed(&parser, buf, z ? (int)(z - buf) : n, 0) < 0 || t->error || z) break;
            }
            if (!t->error && !parser.error) csv_parser_feed(&parser, "", 0, 1);
            fclose(fp);
            if (parser.error == 1) printf("CSV parse error at line %d.\n", parser.line_number);
        }
    }
    if (rc < 0) file_not_found(filename);
}

/* SDF: each line the fields at their widths, one after another */
static void append_from_sdf(dbf_t *db, const char *filename, append_text_t *t) {
    FILE *fp = xb_fopen(filename, "rb");
    char line[4096];
    if (!fp) { file_not_found(filename); return; }
    while (fgets(line, sizeof(line), fp)) {
        int len = (int)strlen(line), offset = 0, f, r;
        char *z = memchr(line, 0x1A, (size_t)len), slice[256];
        if (z) { *z = '\0'; len = (int)(z - line); }
        while (len > 0 && (line[len - 1] == '\r' || line[len - 1] == '\n')) len--;
        line[len] = '\0';
        if (len == 0) { if (z) break; continue; }
        dbf_append_blank_ex(db, wa_writes_eager(db));
        for (f = 0; f < db->field_count; f++) {
            int flen = db->fields[f].length;
            int slen = offset < len ? len - offset : 0;   /* past the line: blank */
            if (flen > (int)sizeof(slice) - 1) flen = (int)sizeof(slice) - 1;
            if (slen > flen) slen = flen;
            if (slen > 0) memcpy(slice, line + offset, (size_t)slen);
            memset(slice + slen, ' ', (size_t)(flen - slen));
            slice[flen] = '\0';
            offset += db->fields[f].length;
            if (db->fields[f].type != 'M') dbf_set_field_raw(db, f, slice);
        }
        r = append_text_finish(t);
        if (r < 0 || r == 2 || z) break;
    }
    fclose(fp);
}

/* A field of the source table into the field of the new record with its
 * name.  The same type is copied (a number at the new width and
 * decimals); between types dBASE III converts as it does: a string to a
 * number is VAL(), a number to a string its digits at the right, a date
 * to a string DTOC(), string and logical their bytes, and the rest left
 * blank.  Clipper's types must match: DBFNTX/1020, and DBFNTX/1021 for a
 * number too wide (dBASE III writes the asterisks and says nothing).
 * -1 an error */
static int append_dbf_field(dbf_t *src, int si, dbf_t *db, int di) {
    char st = src->fields[si].type == 'F' ? 'N' : src->fields[si].type;
    char dt = db->fields[di].type == 'F' ? 'N' : db->fields[di].type;
    int len = db->fields[di].length, dec = db->fields[di].decimals;
    char raw[256], out[256];

    if (st != dt && !val_dbase_widths()) {
        prog_error_detail("DBFNTX", 33, 1020, "Data type error", db->filename, 0, 0, 0);
        prog_error(ERR_TYPE_MISMATCH, "Data type error");
        return -1;
    }
    if (st == 'M' || dt == 'M') {
        if (st == dt) copy_memo_field(src, si, db, di);
        return 0;
    }
    if ((st == dt && st != 'N') || (st == 'C' && dt == 'L') || (st == 'L' && dt == 'C'))
        return dbf_copy_field(src, si, db, di);
    dbf_get_field_raw(src, si, raw, sizeof raw);
    if (dt == 'N' && (st == 'N' || st == 'C')) {
        double v = st == 'N' ? field_number(raw) : atof(skip_ws(raw));
        if (field_format_number(out, len, dec, v) != 0) {
            dbf_set_field_raw(db, di, out);   /* the asterisks */
            if (!val_dbase_widths()) { numeric_overflow(db); return -1; }
            return 0;
        }
    } else if (dt == 'C' && st == 'N') {   /* at the right: blanks before it, or fewer of them, or its end cut */
        const char *p = raw;
        int n = (int)strlen(raw);
        while (n > len && *p == ' ') { p++; n--; }
        if (n > len) n = len;
        snprintf(out, sizeof out, "%*.*s", len < (int)sizeof out - 1 ? len : (int)sizeof out - 1, n, p);
    } else if (dt == 'C' && st == 'D') {
        field_display_date(out, raw);
    } else {
        out[0] = '\0';   /* blank */
    }
    dbf_set_field_raw(db, di, out);
    return 0;
}

static int append_named(const append_opts_t *o, const char *name) {
    int i;
    if (!o->nnames) return 1;
    for (i = 0; i < o->nnames; i++)
        if (strcasecmp(o->names[i], name) == 0) return 1;
    return 0;
}

/* From a table: its records in order, the scope, WHILE and FOR asked of
 * them (Clipper's way) or FOR asked of the new record (dBASE III's: FOR
 * RECNO() < 4 is the new record's number); a deleted one is appended
 * unless SET DELETED is ON, marked still in Clipper, not in dBASE III */
static void append_from_dbf(dbf_t *db, const char *filename, append_opts_t *o) {
    clause_t *c = &o->c;
    int dbase = val_dbase_widths();
    dbf_t source;
    dbf_t *saved_db = expr_ctx.db;
    uint32_t i, first = 1, last;
    int count = 0, f;
    value_t cond;

    dbf_init(&source);
    if (dbf_open(&source, filename) < 0) {
        file_not_found(filename);
        return;
    }
    last = source.record_count;
    if (c->scope.type == SCOPE_RECORD) first = last = c->scope.count;
    else if (c->scope.type == SCOPE_NEXT && c->scope.count < last) last = c->scope.count;

    for (i = first; i >= 1 && i <= last && i <= source.record_count; i++) {
        int deleted, bad = 0;
        dbf_read_record(&source, i);
        deleted = source.record_buf[0] == '*';
        if (deleted && set_opts.deleted) continue;
        if (!dbase && (c->while_cond[0] || c->for_cond[0])) {   /* asked of the source's record */
            expr_ctx.db = &source;
            if (c->while_cond[0]) {
                if (ast_eval_dynamic(c->while_cond, &expr_ctx, &cond) != 0) { report_expr_error(); break; }
                if (cond.type != VAL_LOGIC || !cond.logic) break;
            }
            if (c->for_cond[0]) {
                if (ast_eval_dynamic(c->for_cond, &expr_ctx, &cond) != 0) { report_expr_error(); break; }
                expr_ctx.db = saved_db;
                if (cond.type != VAL_LOGIC || !cond.logic) continue;
            }
            expr_ctx.db = saved_db;
        }

        dbf_append_blank_ex(db, wa_writes_eager(db));
        for (f = 0; f < source.field_count && !bad; f++) {
            int didx = dbf_find_field(db, source.fields[f].name);
            if (didx < 0 || !dbf_field_shown(db, didx) || !append_named(o, source.fields[f].name)) continue;
            dbf_read_record(&source, i);   /* the append may have moved it */
            if (append_dbf_field(&source, f, db, didx) < 0) bad = 1;
        }
        if (!dbase && deleted) db->record_buf[0] = '*';
        if (dbase && c->for_cond[0]) {   /* asked of the new record */
            if (ast_eval_dynamic(c->for_cond, &expr_ctx, &cond) != 0) {
                report_expr_error();
                append_take_back(db);
                break;
            }
            if (cond.type != VAL_LOGIC || !cond.logic) { append_take_back(db); continue; }
        }
        dbf_flush_record(db);
        indexes_insert_current(db);
        count++;
        if (bad) break;
    }
    expr_ctx.db = saved_db;
    indexes_flush_all();
    dbf_close(&source);
    if (talk_dbase()) talk_records(count, "added");
}

/* ---- Parse filename without forcing .DBF extension ---- */
static const char *parse_filename_raw(const char *arg, char *filename, int size) {
    const char *p = skip_ws(arg);
    int i = 0;
    while (*p && *p != ' ' && *p != '\t' && i < size - 1)
        filename[i++] = *p++;
    filename[i] = '\0';
    path_normalize(filename);
    upper_basename(filename);
    trim_right(filename);
    return p;
}

/* ---- Check if filename has a dot extension ---- */
static int has_extension(const char *filename) {
    const char *base = strrchr(filename, '/');
    const char *dot;
    if (!base) base = filename;
    dot = strrchr(base, '.');
    return dot != NULL && dot != base;
}

/* ---- APPEND FROM <file> [SDF | DELIMITED [WITH <char> | BLANK] |
 *      TYPE SDF | TYPE DELIMITED] [FOR <cond>], and Clipper's FIELDS,
 *      scope and WHILE besides, the clauses in any order.  dBASE III
 *      PLUS takes only FOR and the file's kind, and refuses the rest
 *      (they were passed over: APPEND FROM x NEXT 2 appended every
 *      record) ---- */
static void cmd_append_from(dbf_t *db, const char *arg) {
    static append_opts_t o;
    char filename[64];
    const char *p;
    lexer_t l;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    p = parse_filename_raw(arg, filename, sizeof(filename));
    if (filename[0] == '\0') {
        cmd_syntax("APPEND FROM <filename> [SDF | DELIMITED [WITH <char>|BLANK]] [FOR cond]");
        return;
    }

    memset(&o, 0, sizeof o);
    o.kind = APP_DBF;
    o.quote_char = '"';
    clause_init(&o.c);
    o.c.scope.type = SCOPE_ALL_DEFAULT;
    for (;;) {
        p = skip_ws(p);
        if (!*p) break;
        if (str_imatch(p, "TYPE") && (str_imatch(skip_ws(p + 4), "SDF") || str_imatch(skip_ws(p + 4), "DELIMITED")))
            p = skip_ws(p + 4);
        if (str_imatch(p, "SDF")) {
            o.kind = APP_SDF;
            p += 3;
        } else if (str_imatch(p, "DELIMITED")) {
            o.kind = APP_DELIMITED;
            p = skip_ws(p + 9);
            if (str_imatch(p, "WITH")) {
                p = skip_ws(p + 4);
                if (str_imatch(p, "BLANK")) {
                    o.blank_mode = 1;
                    p += 5;
                } else if (*p) {
                    o.quote_char = *p++;
                }
            }
        } else if (str_imatch(p, "FIELDS") && !val_dbase_widths()) {
            p = skip_ws(p + 6);
            while (*p && o.nnames < DBF_MAX_FIELDS) {
                int i = 0;
                while ((isalnum((unsigned char)*p) || *p == '_') && i < DBF_MAX_FIELD_NAME - 1)
                    o.names[o.nnames][i++] = *p++;
                o.names[o.nnames][i] = '\0';
                if (!i) break;
                o.nnames++;
                p = skip_ws(p);
                if (*p != ',') break;
                p = skip_ws(p + 1);
            }
        } else {
            const char *at;
            lexer_init_ext(&l, p, cmd_get_memvar_store());
            if (parse_clauses(&l, &o.c) < 0) return;
            at = l.current.type == TOK_EOF ? p + strlen(p) : lex_src(&l);
            if (at == p || (val_dbase_widths() && (o.c.has_scope || o.c.while_cond[0]))) {
                prog_error(ERR_SYNTAX, "Unrecognized phrase/keyword in command");
                return;
            }
            p = at;
        }
    }
    if (!has_extension(filename) && (int)strlen(filename) + 4 < (int)sizeof(filename))
        strcat(filename, o.kind == APP_DBF ? ".DBF" : ".TXT");

    if (o.kind == APP_DBF) {
        append_from_dbf(db, filename, &o);
    } else {
        append_text_t t;
        memset(&t, 0, sizeof t);
        t.db = db;
        t.o = &o;
        if (o.kind == APP_SDF) append_from_sdf(db, filename, &t);
        else append_from_delimited(db, filename, &t);
        indexes_flush_all();
        dbf_write_header_counts(db);
        db->header_dirty = 0;
        if (talk_dbase()) talk_records(t.count, "added");
    }
}

/* ---- SORT TO file ON field [/A][/D][/C] [scope] [FOR cond] ---- */

/* An entry is its record number and then its key, the keys' segments one
 * after another: sort_ctx_t.esz bytes, as wide as the keys need (a field
 * of any width) */

/* SORT's keys: ON field [/A|/D][/C] [, field ...] -- dBASE III Plus takes
 * a list (it read the first and dropped the rest, a FOR after them too:
 * Teacher's Pet's progress report sorted on period alone and selected every
 * student).  Each key is a fixed-width segment of the entry's key */
#define MAX_SORT_KEYS DBF_MAX_FIELDS
typedef struct {
    int nkeys;
    int field[MAX_SORT_KEYS];
    int off[MAX_SORT_KEYS], len[MAX_SORT_KEYS];
    int ascending[MAX_SORT_KEYS];
    int case_insensitive[MAX_SORT_KEYS];
    int key_type[MAX_SORT_KEYS]; /* 0=char/default, 1=numeric, 2=date */
    int esz;                     /* an entry's bytes: the record number, the key */
    char *raw;                   /* a field's text, as wide as the widest */
} sort_ctx_t;

#define SORT_KEY(e) ((const char *)(e) + sizeof(uint32_t))
static uint32_t sort_recno(const void *e) {
    uint32_t r;
    memcpy(&r, e, sizeof r);
    return r;
}

static int sort_compare_r(const void *a, const void *b, void *arg) {
    sort_ctx_t *ctx = (sort_ctx_t *)arg;
    uint32_t ra, rb;
    int k;
    for (k = 0; k < ctx->nkeys; k++) {
        const char *x = SORT_KEY(a) + ctx->off[k], *y = SORT_KEY(b) + ctx->off[k];
        int cmp = 0, j;
        for (j = 0; j < ctx->len[k] && !cmp; j++) {
            int cx = (unsigned char)x[j], cy = (unsigned char)y[j];
            if (ctx->key_type[k] == 0 && ctx->case_insensitive[k]) { cx = toupper(cx); cy = toupper(cy); }
            cmp = cx - cy;
        }
        if (cmp) return ctx->ascending[k] ? cmp : -cmp;
    }
    /* equal keys keep their order */
    ra = sort_recno(a);
    rb = sort_recno(b);
    return ra < rb ? -1 : ra > rb;
}

/* The entry: the record number, then each field's value in its segment */
static void sort_make_entry(dbf_t *db, const sort_ctx_t *ctx, uint32_t recno, char *entry) {
    char *key = entry + sizeof(uint32_t);
    int k;
    memcpy(entry, &recno, sizeof recno);
    for (k = 0; k < ctx->nkeys; k++) {
        const char *seg = ctx->raw;
        char num[64];
        int n;
        dbf_get_field_raw(db, ctx->field[k], ctx->raw, ctx->len[k] > 64 ? ctx->len[k] + 1 : 65);
        if (ctx->key_type[k] == 1) {
            value_t v = val_num(field_number(ctx->raw));
            index_format_key_value(1, &v, num, sizeof(num));
            seg = num;
        }   /* a date is YYYYMMDD, blank first (it sorted MM/DD/YY text) */
        n = (int)strlen(seg);
        if (n > ctx->len[k]) n = ctx->len[k];
        memcpy(key + ctx->off[k], seg, (size_t)n);
        memset(key + ctx->off[k] + n, ' ', (size_t)(ctx->len[k] - n));
    }
}

/* The entries sorted in memory at once, by bytes; a table larger goes to
 * disk in sorted runs of that size, merged SORT_FAN at a time -- into one
 * run while more remain, so the count of records has no limit but the
 * disk's */
#define SORT_BUDGET (4u << 20)
#define SORT_FAN 16

static int make_sort_chunk_name(char *out, size_t out_size) {
    static unsigned counter;
    unsigned attempt = 0;
    unsigned seed = (unsigned)time(NULL);
    while (attempt < 1000) {
        unsigned id = seed + counter++;
        snprintf(out, out_size, "sort_%08x.tmp", id);
        FILE *tf = xb_fopen(out, "rb");
        if (!tf) return 1;
        fclose(tf);
        attempt++;
    }
    return 0;
}

/* The runs on disk, oldest first */
typedef struct {
    char (*names)[64];
    int n, cap;
} sort_runs_t;

static void sort_runs_free(sort_runs_t *r) {
    int j;
    for (j = 0; j < r->n; j++) xb_remove(r->names[j]);
    free(r->names);
    r->names = NULL;
    r->n = r->cap = 0;
}

/* A new run's name, at the end of the list; NULL (told) when none */
static const char *sort_run_add(sort_runs_t *r) {
    if (r->n == r->cap) {
        int ncap = r->cap ? r->cap * 2 : 16;
        char (*t)[64] = realloc(r->names, (size_t)ncap * sizeof *t);
        if (!t) { prog_error(ERR_OUT_OF_MEMORY, "Insufficient memory"); return NULL; }
        r->names = t;
        r->cap = ncap;
    }
    if (!make_sort_chunk_name(r->names[r->n], sizeof r->names[0])) {
        prog_error(ERR_FILE_IO, "Error creating sort chunk");
        return NULL;
    }
    return r->names[r->n++];
}

/* Runs first..first+n-1 merged, each entry handed to emit in order; the
 * runs removed.  0, or -1 (told). */
static int sort_merge(sort_runs_t *r, int first, int n, sort_ctx_t *ctx,
                      int (*emit)(const char *entry, void *arg), void *arg) {
    FILE **tfs = calloc((size_t)n, sizeof *tfs);
    char *cur = malloc((size_t)n * (size_t)ctx->esz);
    int *active = calloc((size_t)n, sizeof *active);
    int j, left = 0, rc = 0;
    if (!tfs || !cur || !active) {
        free(tfs); free(cur); free(active);
        prog_error(ERR_OUT_OF_MEMORY, "Insufficient memory");
        return -1;
    }
    for (j = 0; j < n; j++) {
        tfs[j] = xb_fopen(r->names[first + j], "rb");
        if (!tfs[j]) { rc = -1; prog_error(ERR_FILE_IO, "Error reading sort chunk"); break; }
        if (fread(cur + (size_t)j * ctx->esz, (size_t)ctx->esz, 1, tfs[j]) == 1) { active[j] = 1; left++; }
    }
    while (rc == 0 && left > 0) {
        int best = -1;
        for (j = 0; j < n; j++) {
            if (active[j] && (best < 0 || sort_compare_r(cur + (size_t)j * ctx->esz, cur + (size_t)best * ctx->esz, ctx) < 0))
                best = j;
        }
        if (emit(cur + (size_t)best * ctx->esz, arg) != 0) { rc = -1; break; }
        if (fread(cur + (size_t)best * ctx->esz, (size_t)ctx->esz, 1, tfs[best]) != 1) {
            active[best] = 0;
            left--;
        }
    }
    for (j = 0; j < n; j++) {
        if (tfs[j]) fclose(tfs[j]);
        xb_remove(r->names[first + j]);
    }
    free(tfs); free(cur); free(active);
    return rc;
}

static int sort_emit_file(const char *entry, void *arg) {
    sort_ctx_t *ctx = ((void **)arg)[0];
    FILE *f = ((void **)arg)[1];
    return fwrite(entry, (size_t)ctx->esz, 1, f) == 1 ? 0 : (prog_error(ERR_FILE_IO, "Error writing sort chunk"), -1);
}

/* The runs past SORT_FAN merged into one, so a final merge opens no more
 * than that many files */
static int sort_runs_fold(sort_runs_t *r, sort_ctx_t *ctx) {
    while (r->n >= SORT_FAN) {
        const char *name = sort_run_add(r);
        FILE *f;
        void *arg[2];
        int rc;
        if (!name || !(f = xb_fopen(name, "wb"))) {
            if (name) prog_error(ERR_FILE_IO, "Error creating sort chunk");
            return -1;
        }
        arg[0] = ctx;
        arg[1] = f;
        rc = sort_merge(r, 0, SORT_FAN, ctx, sort_emit_file, arg);
        fclose(f);
        if (rc != 0) return -1;
        memmove(r->names, r->names + SORT_FAN, (size_t)(r->n - SORT_FAN) * sizeof r->names[0]);
        r->n -= SORT_FAN;
    }
    return 0;
}

/* SORT's first pass: each record the walk takes, its entry; a full buffer
 * sorted and written out as a run */
typedef struct {
    sort_ctx_t *ctx;
    char *entries;
    int nentries, max;
    sort_runs_t runs;
} sort_walk_t;

/* The buffer sorted, and written as a run (to_disk) */
static int sort_spill(sort_walk_t *w, int to_disk) {
    const char *name;
    FILE *tf;
    qsort_r(w->entries, (size_t)w->nentries, (size_t)w->ctx->esz, sort_compare_r, w->ctx);
    if (!to_disk) return 0;
    if (!(name = sort_run_add(&w->runs))) return -1;
    if (!(tf = xb_fopen(name, "wb"))) {
        prog_error(ERR_FILE_IO, "Error creating sort chunk");
        return -1;
    }
    if (fwrite(w->entries, (size_t)w->ctx->esz, (size_t)w->nentries, tf) != (size_t)w->nentries) {
        fclose(tf);
        prog_error(ERR_FILE_IO, "Error writing sort chunk");
        return -1;
    }
    fclose(tf);
    w->nentries = 0;
    return sort_runs_fold(&w->runs, w->ctx);
}

static int sort_collect_cb(dbf_t *db, uint32_t recno, void *userdata) {
    sort_walk_t *w = userdata;
    sort_make_entry(db, w->ctx, recno, w->entries + (size_t)w->nentries * w->ctx->esz);
    if (++w->nentries < w->max) return REC_CONTINUE;
    return sort_spill(w, 1) == 0 ? REC_CONTINUE : REC_ERROR;
}

/* One record of db, recno, appended to dest whole: memos, and the deletion
 * mark (dBASE III's SORT keeps it) */
static void sort_write_record(dbf_t *db, uint32_t recno, dbf_t *dest) {
    char raw[256];
    int f;
    dbf_read_record(db, recno);
    dbf_append_blank(dest);
    for (f = 0; f < db->field_count; f++) {
        if (db->fields[f].type == 'M')
            copy_memo_field(db, f, dest, f);
        else
            dbf_copy_field(db, f, dest, f);
    }
    dest->record_buf[0] = db->record_buf[0] == '*' ? '*' : ' ';
    dest->record_dirty = 1;
    dbf_flush_record(dest);
}

static int sort_emit_record(const char *entry, void *arg) {
    void **a = arg;
    sort_write_record((dbf_t *)a[0], sort_recno(entry), (dbf_t *)a[1]);
    (*(int *)a[2])++;
    return 0;
}

static void cmd_sort(dbf_t *db, const char *arg) {
    char filename[64];
    char field_name[DBF_MAX_FIELD_NAME];
    const char *p;
    int field_idx;
    int i;
    dbf_t dest;
    int count = 0;
    int f, keylen, widest = 0;
    sort_ctx_t ctx;
    int failed;
    sort_walk_t sw;
    clause_t c;
    lexer_t l;
    uint32_t at_rec;
    int at_eof;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    /* Parse: SORT TO <filename> ON <field> [/A][/D][/C] [scope] [FOR cond] */
    p = parse_filename(arg, filename, sizeof(filename));

    if (filename[0] == '\0' || str_icmp(filename, ".DBF") == 0) {
        cmd_syntax("SORT TO <filename> ON <field> [/A][/D][/C]");
        return;
    }

    p = skip_ws(p);
    if (!str_imatch(p, "ON")) {
        cmd_syntax("SORT TO <filename> ON <field> [/A][/D][/C]");
        return;
    }
    p = skip_ws(p + 2);

    /* The keys: field [/A|/D][/C], ... */
    ctx.nkeys = 0;
    for (;;) {
        int fi = 0, k = ctx.nkeys, at;
        if (k >= MAX_SORT_KEYS) { prog_error(ERR_SYNTAX, "Too many SORT keys"); return; }
        while (is_ident_char(*p) && fi < DBF_MAX_FIELD_NAME - 1)
            field_name[fi++] = *p++;
        field_name[fi] = '\0';
        str_upper(field_name);
        field_idx = dbf_find_field(db, field_name);
        if (field_idx < 0) {
            prog_error_fmt(ERR_SYNTAX, "Field not found: %s", field_name);
            return;
        }
        at = k ? ctx.off[k - 1] + ctx.len[k - 1] : 0;
        ctx.field[k] = field_idx;
        ctx.ascending[k] = 1;
        ctx.case_insensitive[k] = 0;
        ctx.key_type[k] = db->fields[field_idx].type == 'N' ? 1 : db->fields[field_idx].type == 'D' ? 2 : 0;
        ctx.off[k] = at;
        ctx.len[k] = ctx.key_type[k] == 1 ? 16 : ctx.key_type[k] == 2 ? 8 : db->fields[field_idx].length;
        if (ctx.len[k] > widest) widest = ctx.len[k];
        ctx.nkeys++;
        p = skip_ws(p);
        while (*p == '/') {   /* /A /D /C, or together: /DC */
            p++;
            while (*p && strchr("ADCadc", *p)) {
                char fc = (char)toupper((unsigned char)*p++);
                if (fc == 'A') ctx.ascending[k] = 1;
                else if (fc == 'D') ctx.ascending[k] = 0;
                else ctx.case_insensitive[k] = 1;
            }
            p = skip_ws(p);
        }
        if (*p != ',') break;
        p = skip_ws(p + 1);
    }

    /* scope, FOR and WHILE, as every command takes them (only a scope
     * and then FOR were taken; WHILE was not, and sorted every record) */
    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;
    lexer_init_ext(&l, p, cmd_get_memvar_store());
    if (parse_clauses(&l, &c) < 0) return;
    if (l.current.type != TOK_EOF) {
        prog_error(ERR_SYNTAX, "Syntax error");
        return;
    }

    keylen = ctx.off[ctx.nkeys - 1] + ctx.len[ctx.nkeys - 1];
    ctx.esz = (int)((sizeof(uint32_t) + (size_t)keylen + 3) & ~(size_t)3);
    memset(&sw, 0, sizeof sw);
    sw.ctx = &ctx;
    sw.max = (int)(SORT_BUDGET / (unsigned)ctx.esz);
    if (sw.max < 2) sw.max = 2;
    ctx.raw = malloc((size_t)(widest > 64 ? widest : 64) + 1);
    sw.entries = malloc((size_t)sw.max * (size_t)ctx.esz);
    if (!ctx.raw || !sw.entries) {
        free(ctx.raw);
        free(sw.entries);
        prog_error(ERR_OUT_OF_MEMORY, "Insufficient memory");
        return;
    }

    /* Phase 1: the entries, sorted, in memory or in runs on disk */
    failed = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET, sort_collect_cb, &sw) < 0;
    /* where the walk left the pointer, it stays: a record further on
     * after NEXT n (dBASE III) */
    if (walk_end == WALK_LIMIT && !expr_ctx.eof_flag) {
        if (db->current_record >= db->record_count) expr_ctx.eof_flag = 1;
        else at_rec = db->current_record + 1;
    } else {
        at_rec = db->current_record;
    }
    at_eof = expr_ctx.eof_flag;
    if (!failed && sw.nentries > 0) failed = sort_spill(&sw, sw.runs.n > 0) != 0;
    if (failed) {
        free(ctx.raw);
        free(sw.entries);
        sort_runs_free(&sw.runs);
        return;
    }

    /* nothing selected: the table is made all the same, empty (dBASE; a
     * program USEs it next -- Teacher's Pet's progress report did) */

    /* Phase 2: Create destination file */
    {
        dbf_field_t fields[DBF_MAX_FIELDS];
        uint16_t off = 0;
        for (f = 0; f < db->field_count; f++) {
            fields[f] = db->fields[f];
            fields[f].offset = off;
            off += fields[f].length;
        }
        if (create_table_asked(filename, fields, db->field_count) < 0) {
            free(ctx.raw);
            free(sw.entries);
            sort_runs_free(&sw.runs);
            return;
        }

        /* Create .DBT if any memo fields */
        for (f = 0; f < db->field_count; f++) {
            if (fields[f].type == 'M') {
                dbf_memo_create(filename);
                break;
            }
        }
    }

    dbf_init(&dest);
    if (dbf_open(&dest, filename) < 0) {
        prog_error_fmt(ERR_CANNOT_OPEN, "Error opening %s", filename);
        free(ctx.raw);
        free(sw.entries);
        sort_runs_free(&sw.runs);
        return;
    }

    if (sw.runs.n == 0) {   /* all of it in memory */
        for (i = 0; i < sw.nentries; i++) {
            sort_write_record(db, sort_recno(sw.entries + (size_t)i * ctx.esz), &dest);
            count++;
        }
    } else {   /* the runs merged into the table */
        void *arg[3];
        arg[0] = db;
        arg[1] = &dest;
        arg[2] = &count;
        (void)sort_merge(&sw.runs, 0, sw.runs.n, &ctx, sort_emit_record, arg);
    }
    sort_runs_free(&sw.runs);

    dbf_close(&dest);
    free(ctx.raw);
    free(sw.entries);
    if (at_eof) {
        dbf_move_eof(db);
        expr_ctx.eof_flag = 1;
    } else if (at_rec) {
        dbf_read_record(db, at_rec);
    }
    if (talk_dbase()) talk_progress(count, "Sorted", "sorted");
}

/* ---- ERASE <file> ---- */
static void cmd_erase(const char *arg) {
    char filename[64];
    const char *p = skip_ws(arg);
    int i = 0;
    while (*p && *p != ' ' && *p != '\t' && i < 63)
        filename[i++] = *p++;
    filename[i] = '\0';
    if (filename[0] == '\0') {
        cmd_syntax("ERASE <filename>");
        return;
    }
    path_normalize(filename);
    existing_case(filename);
    if (xb_remove(filename) == 0 && talk_dbase())   /* a file not there: nothing, in both */
        talk_line("File has been deleted.");
}

/* ---- RENAME <old> TO <new> ---- */
static void cmd_rename(const char *arg) {
    char oldname[64], newname[64];
    const char *p = skip_ws(arg);
    int i = 0;
    while (*p && *p != ' ' && *p != '\t' && i < 63)
        oldname[i++] = *p++;
    oldname[i] = '\0';
    path_normalize(oldname);
    existing_case(oldname);
    p = skip_ws(p);
    if (!str_imatch(p, "TO")) {
        cmd_syntax("RENAME <oldfile> TO <newfile>");
        return;
    }
    p = skip_ws(p + 2);
    i = 0;
    while (*p && *p != ' ' && *p != '\t' && i < 63)
        newname[i++] = *p++;
    newname[i] = '\0';
    path_normalize(newname);
    if (oldname[0] == '\0' || newname[0] == '\0') {
        cmd_syntax("RENAME <oldfile> TO <newfile>");
        return;
    }
    {   /* a name taken: dBASE III's error 7, and nothing in Clipper (it
         * was renamed over, the other file lost) */
        char taken[64];
        FILE *t;
        str_copy(taken, newname, sizeof taken);
        existing_case(taken);
        if ((t = xb_fopen(taken, "rb")) != NULL) {
            fclose(t);
            if (val_dbase_widths()) prog_error(ERR_FILE_EXISTS, "File already exists");
            return;
        }
    }
    /* Try native rename first, fall back to copy+delete */
    if (xb_rename(oldname, newname) != 0) {
        FILE *fin = xb_fopen(oldname, "rb");
        if (!fin) {
            file_not_found(oldname);
            return;
        }
        {
            FILE *fout = xb_fopen(newname, "wb");
            char buf[512];
            int n;
            if (!fout) {
                fclose(fin);
                prog_error_fmt(ERR_CANNOT_CREATE, "Cannot create: %s", newname);
                return;
            }
            while ((n = fread(buf, 1, sizeof(buf), fin)) > 0)
                fwrite(buf, 1, n, fout);
            fclose(fin);
            fclose(fout);
            xb_remove(oldname);
        }
    }
}

/* ---- COPY FILE <src> TO <dest> ---- */
static void cmd_copy_file(const char *arg) {
    char src[64], dst[64];
    const char *p = skip_ws(arg);
    int i = 0;
    FILE *fin, *fout;
    char buf[512];
    int n;

    while (*p && *p != ' ' && *p != '\t' && i < 63)
        src[i++] = *p++;
    src[i] = '\0';
    path_normalize(src);
    p = skip_ws(p);
    if (!str_imatch(p, "TO")) {
        cmd_syntax("COPY FILE <source> TO <destination>");
        return;
    }
    p = skip_ws(p + 2);
    i = 0;
    while (*p && *p != ' ' && *p != '\t' && i < 63)
        dst[i++] = *p++;
    dst[i] = '\0';
    path_normalize(dst);
    if (src[0] == '\0' || dst[0] == '\0') {
        cmd_syntax("COPY FILE <source> TO <destination>");
        return;
    }
    fin = xb_fopen(src, "rb");
    if (!fin) {
        file_not_found(src);
        return;
    }
    if (!safety_ok_as(dst, 1)) { fclose(fin); return; }   /* COPY FILE names it as typed */
    fout = xb_fopen(dst, "wb");
    if (!fout) {
        fclose(fin);
        prog_error_fmt(ERR_CANNOT_CREATE, "Cannot create: %s", dst);
        return;
    }
    {
        long bytes = 0;
        while ((n = fread(buf, 1, sizeof(buf), fin)) > 0) {
            fwrite(buf, 1, n, fout);
            bytes += (long)n;
        }
        fclose(fin);
        fclose(fout);
        if (talk_dbase())   /* dBASE counts the 512-byte blocks it copied */
            talk_line("%7ld bytes copied", (bytes + 511) / 512 * 512);
    }
}

/* ---- INDEX [UNIQUE] ON <expr> TO <file> [UNIQUE] ---- */
static void cmd_index_on(dbf_t *db, lexer_t *l) {
    char key_expr[256];
    char filename[64];
    int is_unique = set_opts.unique;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (cmd_kw(l, "UNIQUE")) {
        is_unique = 1;
        lex_next(l);
    }

    if (!cmd_kw(l, "ON")) {
        cmd_syntax("INDEX [UNIQUE] ON <expr> TO <filename> [UNIQUE]");
        return;
    }
    lex_next(l); /* skip ON */

    /* Find TO keyword or end */
    const char *expr_start = lex_src(l);
    while (l->current.type != TOK_EOF && !cmd_kw(l, "TO"))
        lex_next(l);

    if (l->current.type == TOK_EOF) {
        cmd_syntax("INDEX [UNIQUE] ON <expr> TO <filename> [UNIQUE]");
        return;
    }

    {
        int len = (int)(lex_src(l) - expr_start);
        if (len > (int)sizeof(key_expr) - 1) len = (int)sizeof(key_expr) - 1;
        memcpy(key_expr, expr_start, len);
        key_expr[len] = '\0';
        trim_right(key_expr);
        if (strchr(key_expr, '&')) {   /* the key the macro names, as dBASE keeps it */
            char raw[sizeof key_expr];
            str_copy(raw, key_expr, sizeof raw);
            lex_expand_macros(raw, l->store, key_expr, sizeof key_expr);
        }
    }

    if (!cmd_kw(l, "TO")) {
        cmd_syntax("INDEX [UNIQUE] ON <expr> TO <filename> [UNIQUE]");
        return;
    }
    lex_next(l); /* skip TO */

    if (consume_filename(l, filename, sizeof(filename)) < 0) {
        cmd_syntax("INDEX [UNIQUE] ON <expr> TO <filename> [UNIQUE]");
        return;
    }

    if (cmd_kw(l, "UNIQUE")) {
        is_unique = 1;
        lex_next(l);
    }

    /* Parse optional FOR condition */
    char for_cond[256];
    int is_descending = 0;
    for_cond[0] = '\0';

    if (cmd_kw(l, "FOR")) {
        lex_next(l); /* skip FOR */
        const char *for_start = lex_src(l);
        while (l->current.type != TOK_EOF && !cmd_kw(l, "DESCENDING") && !cmd_kw(l, "ASCENDING"))
            lex_next(l);
        int flen = (int)(lex_src(l) - for_start);
        if (flen > (int)sizeof(for_cond) - 1) flen = (int)sizeof(for_cond) - 1;
        memcpy(for_cond, for_start, flen);
        for_cond[flen] = '\0';
        trim_right(for_cond);
        if (strchr(for_cond, '&')) {
            char raw[sizeof for_cond];
            str_copy(raw, for_cond, sizeof raw);
            lex_expand_macros(raw, l->store, for_cond, sizeof for_cond);
        }
    }

    if (cmd_kw(l, "DESCENDING")) {
        is_descending = 1;
        lex_next(l);
    } else if (cmd_kw(l, "ASCENDING")) {
        is_descending = 0;
        lex_next(l);
    }

    ensure_ndx_ext(filename, sizeof(filename));

    if (filename[0] == '\0' || str_icmp(filename, ".NDX") == 0) {
        cmd_syntax("INDEX [UNIQUE] ON <expr> TO <filename> [UNIQUE]");
        return;
    }

    if (!safety_ok(filename)) return;
    {   /* the file first, as Clipper makes it: a create error before the build */
        FILE *fp;
        while (!(fp = xb_fopen(filename, "wb")))
            if (!create_error("DBFNTX", 1006, filename)) return;
        fclose(fp);
    }

    /* Close all existing indexes and build fresh */
    close_all_indexes(cur_wa());

    /* Build the index in slot 0 */
    cur_wa()->indexes[0].unique = is_unique;
    {
        int rc = index_build(&cur_wa()->indexes[0], db, &expr_ctx, key_expr, filename, for_cond, is_descending);
        if (rc < 0) xb_remove(filename);   /* no file left behind, as dBASE III leaves none */
        if (rc == -2 && expr_ctx.error) {   /* the key or FOR failed on a record */
            prog_error(expr_error_code(expr_ctx.error), expr_ctx.error);
            return;
        }
        if (rc < 0) {
            prog_error(ERR_FILE_IO, "Error building index");
            return;
        }
    }

    /* Write to file */
    if (index_write(&cur_wa()->indexes[0]) < 0) {
        prog_error(ERR_FILE_IO, "Error writing index file");
        return;
    }

    cur_wa()->num_indexes = 1;
    cur_wa()->order = 1;

    /* Position to first indexed record */
    if (cur_wa()->indexes[0].nentries > 0) {
        uint32_t rec;
        index_top(&cur_wa()->indexes[0]);
        rec = index_current_recno(&cur_wa()->indexes[0]);
        if (rec > 0) dbf_read_record(db, rec);
        expr_ctx.eof_flag = 0;
        expr_ctx.bof_flag = 0;
    }

    if (talk_dbase()) talk_progress(cur_wa()->indexes[0].nentries, "indexed", "indexed");
}

/* ---- SET INDEX TO [file1 [, file2 ...]] ---- */
static void cmd_set_index(dbf_t *db, const char *arg) {
    const char *p = skip_ws(arg);

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    /* Close all existing indexes */
    close_all_indexes(cur_wa());

    if (*p == '\0') {
        /* SET INDEX TO with no args = close all */
        return;
    }

    /* Parse comma-separated index files */
    while (*p) {
        char filename[64];
        int i = 0;
        while (*p && *p != ' ' && *p != '\t' && *p != ',' && i < 63)
            filename[i++] = *p++;
        filename[i] = '\0';

        if (filename[0]) {
            int slot = cur_wa()->num_indexes;
            path_normalize(filename);
            ensure_ndx_ext(filename, sizeof(filename));
            if (!index_room(cur_wa(), filename)) break;
            {
                char resolved[320];
                if (cmd_resolve_file(filename, resolved, sizeof(resolved)) == 0)
                    str_copy(filename, resolved, sizeof(filename));
            }
            if (index_read(&cur_wa()->indexes[slot], filename) == 0) {
                cur_wa()->indexes[slot].codepage = cur_wa()->db.codepage;   /* its keys are the table's bytes */
                index_compile_key_ast(&cur_wa()->indexes[slot], &memvar_store);
                cur_wa()->num_indexes++;
            } else {
                prog_error_fmt(ERR_CANNOT_OPEN, "Cannot open index: %s", filename);
            }
        }

        p = skip_ws(p);
        if (*p == ',') { p++; p = skip_ws(p); }
        else break;
    }

    /* Set controlling index to first one */
    if (cur_wa()->num_indexes > 0) {
        index_t *idx;
        uint32_t rec;
        cur_wa()->order = 1;

        /* Position to first indexed record */
        idx = controlling_index();
        if (idx && idx->nentries > 0) {
            index_top(idx);
            rec = index_current_recno(idx);
            if (rec > 0) dbf_read_record(db, rec);
            expr_ctx.eof_flag = 0;
            expr_ctx.bof_flag = 0;
        }
    }
}

/* ---- SEEK <expr> ---- */
/* SEEK in two steps the interpreter and compiled code share: the index to
 * search (NULL, reported, when there is none), then the search for a key
 * value (evaluated between the two, as SEEK always has). */
static index_t *seek_index(dbf_t *db) {
    index_t *idx;
    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return NULL;
    }
    idx = controlling_index();
    if (!idx) {   /* an error, not a line printed */
        if (!val_dbase_widths())
            prog_error_detail("DBFNTX", 36, 1020, "Work area not indexed", db->filename, 0, 0, 0);
        prog_error(ERR_NOT_INDEXED, val_dbase_widths() ? "Database is not indexed" : "Work area not indexed");
    }
    return idx;
}

/* A key not found: under SET SOFTSEEK the record of the next key, when
 * there is one; otherwise the end of the file, the record past the end */
static void seek_missed_soft(dbf_t *db, index_t *idx, int soft) {
    uint32_t rec = soft ? index_current_recno(idx) : 0;
    expr_ctx.found = 0;
    if (rec > 0) {
        dbf_read_record(db, rec);
        expr_ctx.eof_flag = 0;
    } else {
        dbf_move_eof(db);
        expr_ctx.eof_flag = 1;
    }
}

void cmd_seek_missed(dbf_t *db, index_t *idx) {
    seek_missed_soft(db, idx, set_opts.softseek);
}

/* SEEK and FIND: the first key at least `key`, past the records SET
 * DELETED and the filter pass over; found when the record reached has the
 * key (its first match_len characters, SET EXACT OFF), as dBASE III and
 * Clipper have it (SEEK "Ada" under SET FILTER TO dept <> "SALES" found
 * Ada, in SALES).  1 found; soft, SET SOFTSEEK's or DBSEEK()'s. */
int cmd_seek_key(dbf_t *db, index_t *idx, const char *key, int match_len, int soft) {
    uint32_t rec;
    index_seek(idx, key, match_len);
    while ((rec = index_current_recno(idx)) > 0) {
        dbf_read_record(db, rec);
        if (!skip_deleted(db->record_buf) && check_filter(db)) break;
        if (index_next(idx) < 0) { rec = 0; break; }
    }
    if (rec > 0 && index_current_matches(idx, key, match_len)) {
        expr_ctx.found = 1;
        expr_ctx.eof_flag = 0;
        expr_ctx.bof_flag = 0;
        return 1;
    }
    if (rec == 0) idx->iter_page = idx->iter_pos = -1;
    seek_missed_soft(db, idx, soft);
    return 0;
}

static void seek_value(dbf_t *db, index_t *idx, const value_t *val, int soft, int talk) {
    char key[MAX_INDEX_KEY + 1];

    if (val_dbase_widths() &&   /* dBASE III's: SEEK 12 on a character index */
        (idx->key_type == 0) != (val->type == VAL_CHAR)) {
        prog_error(ERR_TYPE_MISMATCH, "Data type mismatch");
        return;
    }

    index_format_key_value(idx->key_type, val, key, sizeof(key));
    if (idx->key_type == 0)
        trim_right(key);

    {
    /* For string keys with SET EXACT OFF, use prefix matching; Clipper's
     * SEEK pays SET EXACT no mind (the guide's SEEK) */
    int match_len = 0;
    if (idx->key_type == 0 && (!set_opts.exact || !val_dbase_widths()))
        match_len = strlen(key);

    if (!cmd_seek_key(db, idx, key, match_len, soft) && talk && talk_dbase())
        talk_line("No find.");
    } /* match_len scope */
}

static void cmd_seek(dbf_t *db, const char *arg) {
    const char *p = skip_ws(arg);
    value_t val;
    index_t *idx = seek_index(db);

    if (!idx)
        return;
    if (ast_eval_dynamic(p, &expr_ctx, &val) != 0) {
        report_expr_error();
        return;
    }
    seek_value(db, idx, &val, set_opts.softseek, 1);
}

/* ---- FIND <literal> ---- */
static void cmd_find(dbf_t *db, const char *arg) {
    const char *p = skip_ws(arg);
    char key[MAX_INDEX_KEY + 1];
    index_t *idx;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (!(idx = seek_index(db))) return;

    /* the literal, its quotes taken off (FIND "Dot" sought the quotes);
     * on a numeric index, the number */
    str_copy(key, p, sizeof(key));
    trim_right(key);
    {
        size_t n = strlen(key);
        if (n >= 2 && ((key[0] == '"' && key[n - 1] == '"') || (key[0] == '\'' && key[n - 1] == '\'') ||
                       (key[0] == '[' && key[n - 1] == ']'))) {
            memmove(key, key + 1, n - 2);
            key[n - 2] = '\0';
        }
    }
    if (idx->key_type == 1) {
        value_t v = val_num(atof(key));
        index_format_key_value(1, &v, key, sizeof(key));
    }

    {
    int match_len = ((!set_opts.exact || !val_dbase_widths()) && idx->key_type == 0) ? (int)strlen(key) : 0;
    if (!cmd_seek_key(db, idx, key, match_len, set_opts.softseek) && talk_dbase())
        talk_line("No find.");
    } /* match_len scope */
}

/* ---- REINDEX ---- */
static void cmd_reindex(dbf_t *db) {
    work_area_t *wa = cur_wa();
    int i, total = 0;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (wa->num_indexes == 0) {
        printf("No index active.\n");
        return;
    }

    for (i = 0; i < wa->num_indexes; i++) {
        index_t *idx = &wa->indexes[i];
        char key_expr[256];
        char filename[64];
        str_copy(key_expr, idx->key_expr, sizeof(key_expr));
        str_copy(filename, idx->filename, sizeof(filename));
        if (talk_dbase()) {   /* "Rebuilding index - TC.ndx", the extension as dBASE shows it */
            char shown[64];
            size_t k;
            str_copy(shown, filename, sizeof shown);
            k = strlen(shown);
            if (k > 4 && strcasecmp(shown + k - 4, ".NDX") == 0) memcpy(shown + k - 4, ".ndx", 4);
            talk_line("Rebuilding index - %s", shown);
        }

        {
            int rc = index_build(idx, db, &expr_ctx, key_expr, filename,
                                 idx->for_expr, idx->descending);
            if (rc == -2 && expr_ctx.error) {
                prog_error(expr_error_code(expr_ctx.error), expr_ctx.error);
                return;
            }
            if (rc < 0) {
                prog_error_fmt(ERR_FILE_IO, "Error rebuilding index %s", filename);
                return;
            }
        }

        if (index_write(idx) < 0) {
            prog_error_fmt(ERR_FILE_IO, "Error writing index file %s", filename);
            return;
        }
        total += idx->nentries;
        if (talk_dbase()) talk_progress(idx->nentries, "indexed", "indexed");
    }

    /* Position to first entry in controlling index */
    {
        index_t *ctrl = controlling_index();
        if (ctrl && ctrl->nentries > 0) {
            uint32_t rec;
            index_top(ctrl);
            rec = index_current_recno(ctrl);
            if (rec > 0) dbf_read_record(db, rec);
            expr_ctx.eof_flag = 0;
            expr_ctx.bof_flag = 0;
        }
    }

}

/* ---- Close all work areas ---- */
void cmd_close_all(void) {
    int i;
    for (i = 0; i < area_count(); i++) {
        work_area_t *wa = area_get(i);
        if (dbf_is_open(&wa->db))
            dbf_close(&wa->db);
        close_all_indexes(wa);
        area_unlock(wa);
        area_close_format(wa);
        wa->alias[0] = '\0';
        wa->locate_cond[0] = '\0';
        wa->locate_while[0] = '\0';
        wa->locate_last_rec = 0;
        clear_filter(wa);
        wa->nrel = 0;
    }
    area_set_current_idx(0);
    /* FOPEN/FCREATE handles stay open: CLOSE DATABASES and CLOSE ALL are
     * about work areas (the guide), and RL closes its databases between
     * the column and parameter writes of the .FRM it holds open */
}

/* ---- Helper: ensure filename has .FRM extension ---- */
static void ensure_frm_ext(char *filename, int size) {
    str_upper(filename);
    trim_right(filename);
    if (strlen(filename) < 5 || str_icmp(filename + strlen(filename) - 4, ".FRM") != 0) {
        if ((int)strlen(filename) + 4 < size)
            strcat(filename, ".FRM");
    }
}

/* ---- Helper: ensure filename has .LBL extension ---- */
static void ensure_lbl_ext(char *filename, int size) {
    str_upper(filename);
    trim_right(filename);
    if (strlen(filename) < 5 || str_icmp(filename + strlen(filename) - 4, ".LBL") != 0) {
        if ((int)strlen(filename) + 4 < size)
            strcat(filename, ".LBL");
    }
}

/* ---- CREATE REPORT ---- */
static void cmd_create_report(const char *arg) {
    char filename[64];
    char line[256];
    frm_def_t def;

    arg = skip_ws(arg);
    if (*arg == '\0') {
        cmd_syntax("CREATE REPORT <filename>");
        return;
    }

    str_copy(filename, arg, sizeof(filename));
    ensure_frm_ext(filename, sizeof(filename));

    frm_init(&def);

    /* Page title */
    printf("Page title? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    str_copy(def.title, line, sizeof(def.title));

    /* Page width */
    printf("Page width (80)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.page_width = atoi(line);

    /* Left margin */
    printf("Left margin (8)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.left_margin = atoi(line);

    /* Right margin */
    printf("Right margin (0)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.right_margin = atoi(line);

    /* Lines per page */
    printf("Lines per page (58)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.lines_per_page = atoi(line);

    /* Double space */
    printf("Double space report? (Y/N) ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    str_upper(line);
    def.double_space = (line[0] == 'Y') ? 1 : 0;

    /* Group on */
    printf("Group on expression? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    str_copy(def.group_expr, line, sizeof(def.group_expr));

    if (def.group_expr[0]) {
        printf("Group heading? ");
        if (read_line(line, sizeof(line)) < 0) return;
        trim_right(line);
        str_copy(def.group_header, line, sizeof(def.group_header));
    }

    /* Sub-group on */
    printf("Sub-group on expression? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    str_copy(def.subgroup_expr, line, sizeof(def.subgroup_expr));

    if (def.subgroup_expr[0]) {
        printf("Sub-group heading? ");
        if (read_line(line, sizeof(line)) < 0) return;
        trim_right(line);
        str_copy(def.subgroup_header, line, sizeof(def.subgroup_header));
    }

    /* Summary only */
    printf("Summary report only? (Y/N) ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    str_upper(line);
    def.summary_only = (line[0] == 'Y') ? 1 : 0;

    /* Eject after */
    printf("Page eject after report? (Y/N) ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    str_upper(line);
    def.eject_after = (line[0] == 'Y') ? 1 : 0;

    /* Columns */
    while (def.num_columns < FRM_MAX_COLUMNS) {
        int col = def.num_columns;

        printf("Col %2d:\n", col + 1);
        printf("  Contents? ");
        if (read_line(line, sizeof(line)) < 0) break;
        trim_right(line);
        if (line[0] == '\0') break;
        str_copy(def.columns[col].content, line, sizeof(def.columns[col].content));

        printf("  Heading? ");
        if (read_line(line, sizeof(line)) < 0) break;
        trim_right(line);
        str_copy(def.columns[col].header, line, sizeof(def.columns[col].header));

        printf("  Width? ");
        if (read_line(line, sizeof(line)) < 0) break;
        trim_right(line);
        def.columns[col].width = atoi(line);
        if (def.columns[col].width < 1) def.columns[col].width = 10;

        /* decimals and a total for a number -- the contents evaluated
         * against the open table; both asked when they cannot be */
        {
            value_t v;
            int numeric = 1;
            ctx_setup();
            if (ast_eval_dynamic(def.columns[col].content, &expr_ctx, &v) == 0) numeric = v.type == VAL_NUM;
            expr_ctx.error = NULL;
            if (!numeric) { def.num_columns++; continue; }
        }
        printf("  Decimal places? ");
        if (read_line(line, sizeof(line)) < 0) break;
        trim_right(line);
        def.columns[col].decimals = atoi(line);

        {
            printf("  Totals? (Y/N) ");
            if (read_line(line, sizeof(line)) < 0) break;
            trim_right(line);
            str_upper(line);
            def.columns[col].totals = (line[0] == 'Y') ? 1 : 0;
        }

        def.num_columns++;
    }

    if (def.num_columns == 0) {
        printf("No columns defined.\n");
        return;
    }

    if (frm_write(filename, &def) < 0) {
        prog_error_fmt(ERR_CANNOT_CREATE, "Error creating %s", filename);
        return;
    }
    printf("Report definition %s created.\n", filename);
}

static int report_kw_boundary(const char *p, const char *kw) {
    int n = (int)strlen(kw);
    if (!str_imatch(p, kw)) return 0;
    if (p[n] == '\0' || p[n] == ' ' || p[n] == '\t') return 1;
    return 0;
}

static char *report_find_next_kw(char *p) {
    char *s = p;
    while (*s) {
        if (s == p || s[-1] == ' ' || s[-1] == '\t') {
            if (report_kw_boundary(s, "FOR") ||
                report_kw_boundary(s, "HEADING") ||
                report_kw_boundary(s, "PLAIN") ||
                report_kw_boundary(s, "SUMMARY") ||
                report_kw_boundary(s, "NOEJECT") ||
                report_kw_boundary(s, "TO")) {
                return s;
            }
        }
        s++;
    }
    return NULL;
}

/* ---- REPORT FORM ---- */
static int report_record_cb(dbf_t *db, uint32_t recno, void *userdata) {
    (void)db; (void)recno;
    report_record((report_run_t *)userdata);
    return REC_CONTINUE;
}

static void cmd_report_form(dbf_t *db, lexer_t *l) {
    char filename[64];
    FILE *outfile = NULL, *spool = NULL;
    int own;
    frm_def_t *def;
    clause_t c;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }

    if (l->current.type != TOK_IDENT) {
        cmd_syntax("REPORT FORM <filename> [scope] [FOR <cond>] [WHILE <cond>] [HEADING <expr>] [PLAIN] [SUMMARY] [NOEJECT] [TO PRINT | TO FILE <file>] [NOCONSOLE]");
        return;
    }

    str_copy(filename, l->current.text, sizeof(filename));
    ensure_frm_ext(filename, sizeof(filename));
    lex_next(l);

    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;
    if (parse_clauses(l, &c) < 0) return;

    if (c.to_file[0]) {   /* .txt when the name has no extension */
        if (!has_extension(c.to_file)) strncat(c.to_file, ".txt", sizeof(c.to_file) - strlen(c.to_file) - 1);
        if (!safety_ok(c.to_file)) return;   /* SET SAFETY's question, as dBASE III asks it */
        outfile = xb_fopen(c.to_file, "w");
        if (!outfile) {
            prog_error_fmt(ERR_CANNOT_CREATE, "Cannot create %s", c.to_file);
            return;
        }
    }

    def = malloc(sizeof(frm_def_t));
    if (!def) {
        prog_error(ERR_OUT_OF_MEMORY, "Out of memory");
        if (outfile) fclose(outfile);
        return;
    }

    /* Read the .FRM file */
    if (frm_read(filename, def) < 0) {
        file_not_found(filename);
        free(def);
        if (outfile) fclose(outfile);
        return;
    }

    /* Determine output destination: TO FILE's, TO PRINTER's, or the
     * console.  The printer's copy is spooled and sent through the printer
     * stream, which ends its lines as the printer port is given them (CR
     * LF) and keeps PROW() */
    own = outfile != NULL;
    if (!outfile) {
        if (c.to_print && cmd_get_printer_fp()) {
            spool = tmpfile();
            outfile = spool ? spool : cmd_get_printer_fp();
        } else {
            outfile = stdout;
        }
    }

    ctx_setup();
    {
        /* on the screen too, TO FILE or TO PRINT, but for NOCONSOLE */
        report_run_t *run = report_begin(def, &expr_ctx, c.heading[0] ? c.heading : NULL,
                                         c.plain, c.summary, c.noeject, c.to_print,
                                         outfile == stdout ? NULL : outfile,
                                         outfile == stdout || !c.noconsole);
        if (run) {
            process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET, report_record_cb, run);
            report_end(run);
        }
    }
    free(def);
    if (spool) {
        char chunk[513];
        size_t n;
        rewind(spool);
        while ((n = fread(chunk, 1, sizeof(chunk) - 1, spool)) > 0) {
            chunk[n] = '\0';
            screen_print_stream(chunk, 1);
        }
        fclose(spool);
    }
    if (own)
        fclose(outfile);
}

/* ---- CREATE LABEL ---- */
static void cmd_create_label(const char *arg) {
    char filename[64];
    char line[256];
    lbl_def_t def;
    int i;

    arg = skip_ws(arg);
    if (*arg == '\0') {
        cmd_syntax("CREATE LABEL <filename>");
        return;
    }

    str_copy(filename, arg, sizeof(filename));
    ensure_lbl_ext(filename, sizeof(filename));

    lbl_init(&def);

    /* Remark */
    printf("Label remark? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    str_copy(def.remark, line, sizeof(def.remark));

    /* Height */
    printf("Label height (5)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.height = atoi(line);
    if (def.height < 1) def.height = 1;
    if (def.height > LBL_MAX_LINES) def.height = LBL_MAX_LINES;

    /* Width */
    printf("Label width (35)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.width = atoi(line);
    if (def.width < 1) def.width = 1;

    /* Left margin */
    printf("Left margin (0)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.left_margin = atoi(line);

    /* Lines between */
    printf("Lines between labels (1)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.lines_between = atoi(line);

    /* Spaces between */
    printf("Spaces between labels (0)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.spaces_between = atoi(line);

    /* Labels across */
    printf("Labels across (1)? ");
    if (read_line(line, sizeof(line)) < 0) return;
    trim_right(line);
    if (line[0]) def.across = atoi(line);
    if (def.across < 1) def.across = 1;

    /* Content lines */
    def.num_lines = 0;
    for (i = 0; i < def.height; i++) {
        printf("Line %d contents? ", i + 1);
        if (read_line(line, sizeof(line)) < 0) break;
        trim_right(line);
        if (line[0] == '\0') break;
        str_copy(def.lines[i], line, LBL_EXPR_SIZE + 1);
        def.num_lines++;
    }

    if (def.num_lines == 0) {
        printf("No label lines defined.\n");
        return;
    }

    if (lbl_write(filename, &def) < 0) {
        prog_error_fmt(ERR_CANNOT_CREATE, "Error creating %s", filename);
        return;
    }
    printf("Label definition %s created.\n", filename);
}

/* ---- LABEL FORM ---- */
static int label_record_cb(dbf_t *db, uint32_t recno, void *userdata) {
    (void)db; (void)recno;
    label_record((label_run_t *)userdata);
    return REC_CONTINUE;
}

/* SAMPLE's question after each band of asterisks: dBASE III's takes Y or
 * N and says "Yes" or "No"; Clipper's (LBLRUN) any key, N to stop, and
 * shows it */
static int label_more_samples(int dbase) {
    int c;
    cmd_output("\n");
    cmd_output(dbase ? "Do you want more samples? (Y/N) " : "Do you want more samples? (Y/N)");
    fflush(stdout);
    for (;;) {
        c = screen_answer_key();
        if (!dbase) {
            char k[2] = { (char)(c > 0 && c < 256 ? c : 'N'), 0 };
            cmd_output(k);
            return !(c < 0 || c == 'N' || c == 'n');
        }
        if (c == 'Y' || c == 'y') { cmd_output("Yes"); return 1; }
        if (c < 0 || c == 'N' || c == 'n') { cmd_output("No"); return 0; }
    }
}

/* LABEL FORM <file> [SAMPLE] [<scope>] [WHILE] [FOR] [TO PRINT | TO FILE
 * <file>] [NOCONSOLE]: the records of the walk, as REPORT FORM's (TO
 * PRINT went to the screen, scope and WHILE were not read, and FOR took
 * the rest of the line, a TO FILE after it too) */
static void cmd_label_form(dbf_t *db, lexer_t *l) {
    char filename[64];
    FILE *outfile = NULL, *spool = NULL;
    clause_t c;
    lbl_def_t def;
    label_run_t *run;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    if (consume_filename(l, filename, sizeof(filename)) < 0 || !filename[0]) {
        prog_error(ERR_SYNTAX, "Syntax error");
        return;
    }
    ensure_lbl_ext(filename, sizeof(filename));
    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;
    if (parse_clauses(l, &c) < 0) return;

    if (lbl_read(filename, &def) < 0) {
        file_not_found(filename);
        return;
    }
    if (c.to_file[0]) {   /* .txt when the name has no extension */
        if (!has_extension(c.to_file)) strncat(c.to_file, ".txt", sizeof(c.to_file) - strlen(c.to_file) - 1);
        if (!safety_ok(c.to_file)) return;   /* SET SAFETY's question, as dBASE III asks it */
        outfile = xb_fopen(c.to_file, "w");
        if (!outfile) {
            prog_error_fmt(ERR_CANNOT_CREATE, "Cannot create %s", c.to_file);
            return;
        }
    } else if (c.to_print && cmd_get_printer_fp()) {
        spool = tmpfile();   /* sent through the printer stream after */
        outfile = spool;
    }

    ctx_setup();
    run = label_begin(&def, &expr_ctx, outfile, !outfile || !c.noconsole);
    if (run) {
        if (c.sample) {
            do label_sample(run); while (label_more_samples(label_dbase(run)));
        }
        process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET, label_record_cb, run);
        label_end(run);
    }
    if (spool) {
        char chunk[513];
        size_t n;
        rewind(spool);
        while ((n = fread(chunk, 1, sizeof(chunk) - 1, spool)) > 0) {
            chunk[n] = '\0';
            screen_print_stream(chunk, 1);
        }
        fclose(spool);
    } else if (outfile) {
        fclose(outfile);
    }
}

/* ---- Accessors for program.c / screen.c ---- */
memvar_store_t *cmd_get_memvar_store(void) {
    return &memvar_store;
}

expr_ctx_t *cmd_get_expr_ctx(void) {
    ctx_setup();
    return &expr_ctx;
}

int cmd_get_device(void) {
    return set_opts.device;
}

int cmd_get_console(void) {
    return set_opts.console;
}

int cmd_get_talk(void) {
    return talk_dbase();
}

int cmd_get_confirm(void) {
    return set_opts.confirm;
}

int cmd_get_century(void) {
    return set_opts.century;
}

int cmd_get_escape(void) {
    return set_opts.escape;
}

int cmd_get_echo(void) {
    return set_opts.echo;
}

int cmd_get_margin(void) {
    return set_opts.margin;
}

int cmd_get_message_row(void) {
    return set_opts.message_row;
}

int cmd_get_wrap(void) {
    return set_opts.wrap;
}

date_format_t cmd_get_date_format(void) {
    return set_opts.date_format;
}

int cmd_get_softseek(void) {
    return set_opts.softseek;
}

int cmd_get_unique(void) {
    return set_opts.unique;
}

int cmd_get_memowidth(void) {
    return set_opts.memowidth;
}

int cmd_get_epoch(void) {
    return set_opts.epoch;
}

char cmd_get_mark(void) {
    return set_opts.mark;
}

FILE *cmd_get_alternate_fp(void) {
    return set_opts.alternate_fp;
}

int cmd_get_alternate_on(void) {
    return set_opts.alternate_on;
}

const set_options_t *cmd_get_set_opts(void) {
    return &set_opts;
}

set_options_t *cmd_get_set_opts_rw(void) { return &set_opts; }

const char *cmd_get_path(void) {
    return set_opts.path;
}

int  cmd_output_at_line_start(void)     { return out_at_line_start(); }
void cmd_output_set_line_start(int bol) { out_set_line_start(bol); }

/* The printer: SET PRINTER TO's file, else PRN -- dBASE's printer port --
 * which is a file here: $XBASE_PRN, or PRN.TXT in the current directory,
 * opened (afresh) the first time something is printed.  Printed output
 * never lands on the screen.  NULL only when that file cannot be made. */
static FILE *prn_file;
FILE *cmd_get_printer_fp(void) {
    const char *name;
    if (set_opts.printer_fp) return set_opts.printer_fp;
    if (!prn_file) {
        name = getenv("XBASE_PRN");
        prn_file = xb_fopen(name && *name ? name : "PRN.TXT", "wb");
    }
    return prn_file;
}

/* The console stream (?, ??, QOUT, LIST, DISPLAY): the screen unless SET
 * CONSOLE is off, the printer under SET PRINTER ON or a command's TO
 * PRINTER, the alternate file under SET ALTERNATE ON. */
static int stream_to_printer;

/* dBASE III finds a ? line's errors before it writes any of it: the new
 * line and the values are held until the line is through, and an error
 * drops them.  Anything else written meanwhile -- an execution error's
 * message, a user function's own output -- or the cursor asked for
 * (COL(), ROW(), PCOL(), PROW()) lets out what is held first. */
void cmd_output_newline_flush(void) {
    if (line_held_len && !line_holding) {
        size_t n = line_held_len;
        line_held_len = 0;
        line_hold_on = 0;   /* written through from here on */
        line_held[n] = '\0';
        cmd_output(line_held);
    }
}

void cmd_output(const char *s) {
    if (line_holding) {
        size_t n = strlen(s);
        if (line_held_len + n + 1 > line_held_cap) {
            size_t cap = (line_held_len + n + 1) * 2;
            char *p = realloc(line_held, cap);
            if (!p) { line_holding = line_hold_on = 0; goto direct; }   /* written through */
            line_held = p; line_held_cap = cap;
        }
        memcpy(line_held + line_held_len, s, n);
        line_held_len += n;
        return;
    }
direct:
    cmd_output_newline_flush();
    if (set_opts.console) out_console(s);
    if (set_opts.printer_on || stream_to_printer)
        screen_print_stream(s, 1);
    if (set_opts.alternate_on && set_opts.alternate_fp)
        fputs(s, set_opts.alternate_fp);
}

/* A page eject in that stream (REPORT FORM's, dBASE III): the printer's
 * and the alternate file's; the screen has no pages */
void cmd_output_eject(void) {
    if (set_opts.printer_on || stream_to_printer) screen_eject();
    if (set_opts.alternate_on && set_opts.alternate_fp) fputc('\f', set_opts.alternate_fp);
}

/* A command's own lines through the stream, TO PRINTER read from its
 * clauses (l stands on the command word) */
static void stream_begin(const lexer_t *l) {
    lexer_t t = *l;
    while (t.current.type != TOK_EOF) {
        if (cmd_kw(&t, "TO") && cmd_peek_kw(&t, "PRINTER")) stream_to_printer = 1;
        lex_next(&t);
    }
    out_set_route(cmd_output);
}

static void stream_end(void) {
    out_set_route(NULL);
    stream_to_printer = 0;
}

void cmd_output_fmt(const char *fmt, ...) {
    char small[1024];
    char *buf = small;
    va_list ap;
    int len;
    va_start(ap, fmt);
    len = vsnprintf(small, sizeof(small), fmt, ap);
    va_end(ap);
    if (len < 0) return;
    if (len >= (int)sizeof(small)) {
        if (!(buf = malloc((size_t)len + 1))) return;
        va_start(ap, fmt);
        vsnprintf(buf, (size_t)len + 1, fmt, ap);
        va_end(ap);
    }
    cmd_output(buf);
    if (buf != small) free(buf);
}

int cmd_resolve_file(const char *name, char *resolved, int size) {
    FILE *fp;

    /* Try name as-is */
    fp = xb_fopen(name, "rb");
    if (fp) { fclose(fp); str_copy(resolved, name, size); return 0; }

    /* Try each directory in SET PATH */
    if (set_opts.path[0]) {
        char path_copy[256];
        char *dir, *save;
        str_copy(path_copy, set_opts.path, sizeof(path_copy));
        dir = strtok_r(path_copy, ";,", &save);
        while (dir) {
            char trial[320];
            dir = skip_ws(dir);
            trim_right(dir);
            if (dir[0]) {
                snprintf(trial, sizeof(trial), "%s/%s", dir, name);
                fp = xb_fopen(trial, "rb");
                if (fp) { fclose(fp); str_copy(resolved, trial, size); return 0; }
            }
            dir = strtok_r(NULL, ";,", &save);
        }
    }

    /* Not found - just copy original */
    str_copy(resolved, name, size);
    return -1;
}

/* ---- Dispatch ---- */
/* ---- Command Dispatch Table ---- */

typedef void (*cmd_func_t)(dbf_t *db, lexer_t *l);

typedef struct {
    const char *name;
    cmd_func_t func;
} cmd_entry_t;

/* Wrappers for legacy or complex-parsing commands */
static void h_do(dbf_t *db, lexer_t *l) { (void)db; char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); prog_do(arg); }
static void h_if(dbf_t *db, lexer_t *l) { (void)db; if (prog_is_running()) { char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); prog_if(arg); } else printf("IF not allowed in interactive mode.\n"); }
static void h_else(dbf_t *db, lexer_t *l) { (void)db; (void)l; if (prog_is_running()) prog_else(); else printf("ELSE without IF.\n"); }
static void h_endif(dbf_t *db, lexer_t *l) { (void)db; (void)l; if (prog_is_running()) prog_endif(); else printf("ENDIF without IF.\n"); }
static void h_enddo(dbf_t *db, lexer_t *l) { (void)db; (void)l; if (prog_is_running()) prog_enddo(); else printf("ENDDO without DO WHILE.\n"); }
static void h_loop(dbf_t *db, lexer_t *l) { (void)db; (void)l; if (prog_is_running()) prog_loop(); else printf("LOOP without DO WHILE.\n"); }
static void h_scan(dbf_t *db, lexer_t *l) { (void)db; if (prog_is_running()) { char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); prog_scan(arg); } else printf("SCAN not allowed in interactive mode.\n"); }
static void h_endscan(dbf_t *db, lexer_t *l) { (void)db; (void)l; if (prog_is_running()) prog_endscan(); else printf("ENDSCAN without SCAN.\n"); }
static void h_case(dbf_t *db, lexer_t *l) { (void)db; if (prog_is_running()) { char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); prog_case(arg); } else printf("CASE without DO CASE.\n"); }
static void h_otherwise(dbf_t *db, lexer_t *l) { (void)db; (void)l; if (prog_is_running()) prog_otherwise(); else printf("OTHERWISE without DO CASE.\n"); }
static void h_endcase(dbf_t *db, lexer_t *l) { (void)db; (void)l; if (prog_is_running()) prog_endcase(); else printf("ENDCASE without DO CASE.\n"); }
static void h_declare(dbf_t *db, lexer_t *l) {
    (void)db;
    lex_next(l); /* skip DECLARE */
    while (l->current.type == TOK_IDENT) {
        char name[MEMVAR_NAMELEN];
        int rows = 0, cols = 0;   /* cols 0: one dimension */
        str_copy(name, l->current.text, sizeof(name));
        lex_next(l);
        if (l->current.type == TOK_LPAREN || l->current.type == TOK_LBRACKET) {
            /* the dimensions are expressions (DECLARE a[ADIR("*.DBF") + 20]),
             * and may be zero: an empty array (Clipper) */
            token_type_t end_type = (l->current.type == TOK_LPAREN) ? TOK_RPAREN : TOK_RBRACKET;
            const char *q = l->token_start + 1;
            value_t dv;
            int ok = 1;
            if (ast_eval_adv(&expr_ctx, &q, &dv) != 0 || dv.type != VAL_NUM) ok = 0;
            else rows = (int)dv.num;
            if (ok) {
                q = skip_ws(q);
                if (*q == ',') {
                    q++;
                    if (ast_eval_adv(&expr_ctx, &q, &dv) != 0 || dv.type != VAL_NUM) ok = 0;
                    else cols = (int)dv.num;
                }
            }
            if (!ok) {
                report_expr_error();
                return;
            }
            lexer_init_ext(l, q, expr_ctx.vars);
            if (l->current.type == end_type) {
                lex_next(l);
            }
            {
                int rc = memvar_declare_array(&memvar_store, name, rows, cols);
                if (rc == -1) prog_error(ERR_SYNTAX, "Bound error: array dimension");   /* Clipper's BASE/1131 */
                if (rc != 0) return;
            }
        } else {
            prog_error_fmt(ERR_SYNTAX, "Invalid array dimensions for %s", name);
        }
        if (l->current.type == TOK_COMMA) lex_next(l);
        else break;
    }
}
static void h_return(dbf_t *db, lexer_t *l) { (void)db; if (prog_is_running()) { char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); prog_return(arg); } else printf("RETURN not in program.\n"); }
static void h_procedure(dbf_t *db, lexer_t *l) { (void)db; if (prog_is_running()) { lex_next(l); prog_procedure(l); } else printf("PROCEDURE not allowed in interactive mode.\n"); }
static void h_parameters(dbf_t *db, lexer_t *l) { (void)db; if (prog_is_running()) { lex_next(l); prog_parameters(l); } else printf("PARAMETERS not allowed in interactive mode.\n"); }
static void h_private(dbf_t *db, lexer_t *l) { (void)db; lex_next(l); prog_private(l); }
static void h_public(dbf_t *db, lexer_t *l) { (void)db; lex_next(l); prog_public(l); }
static void h_cancel(dbf_t *db, lexer_t *l) { (void)db; (void)l; if (prog_is_running()) prog_cancel(); }
static void h_retry(dbf_t *db, lexer_t *l) { (void)db; (void)l; prog_retry(); }
static void h_suspend(dbf_t *db, lexer_t *l) { (void)db; (void)l; if (prog_is_running()) prog_suspend(); else printf("Not in program.\n"); }
static void h_resume(dbf_t *db, lexer_t *l) { (void)db; (void)l; prog_resume(); }
static void h_eject(dbf_t *db, lexer_t *l) { (void)db; (void)l; screen_eject(); }
/* RUN <command>: the operating system's command, through its command
 * processor (TPBP.BAT, Teacher's Pet's copy to drive A -- not TPBP.PRG,
 * which DO would run again).  SLOW-32 has none, so system() fails and RUN
 * goes on, as a failed RUN does; what a DOS RUN showed then was
 * COMMAND.COM's message, and there is no COMMAND.COM to say it. */
static void h_run(dbf_t *db, lexer_t *l) {
    char arg[256];
    (void)db;
    lex_next(l);
    lex_get_remaining(l, arg, sizeof(arg));
    fflush(stdout);
    (void)system(arg);
}
static void h_select(dbf_t *db, lexer_t *l) {
    (void)db;
    char arg[256];
    lex_next(l); /* skip SELECT */
    lex_get_remaining(l, arg, sizeof(arg));
    cmd_select(arg);
}
static void h_use(dbf_t *db, lexer_t *l) { char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); cmd_use(db, arg); }
static void h_replace(dbf_t *db, lexer_t *l) { lex_next(l); cmd_replace(db, l); }
static void h_scatter(dbf_t *db, lexer_t *l) { lex_next(l); cmd_scatter(db, l); }
static void h_gather(dbf_t *db, lexer_t *l) { lex_next(l); cmd_gather(db, l); }
static void h_dir(dbf_t *db, lexer_t *l);
/* LIST FILES and DISPLAY FILES [LIKE <skeleton>]: DIR's (LIST FILES read
 * the skeleton as a word, *.txt as none and O9* as O9, and wrote its own
 * list) */
static void files_command(dbf_t *db, lexer_t *l) {
    lex_next(l);                              /* past LIST or DISPLAY: on FILES */
    if (cmd_peek_kw(l, "LIKE")) lex_next(l);  /* on LIKE */
    h_dir(db, l);                             /* past it, the skeleton the rest */
}
static void h_list(dbf_t *db, lexer_t *l) {
    stream_begin(l);
    if (cmd_peek_kw(l, "STRUCTURE")) {
        lex_next(l); /* skip LIST */
        lex_next(l); /* skip STRUCTURE */
        cmd_display_structure(db);
    } else if (cmd_peek_kw(l, "FILES")) {
        files_command(db, l);
    } else {
        lex_next(l);
        cmd_list(db, l);
    }
    stream_end();
}
static void h_display(dbf_t *db, lexer_t *l) {
    stream_begin(l);
    if (cmd_peek_kw(l, "STRUCTURE")) {
        lex_next(l); /* skip DISPLAY */
        lex_next(l); /* skip STRUCTURE */
        cmd_display_structure(db);
    } else if (cmd_peek_kw(l, "MEMORY")) {
        lex_next(l); /* skip DISPLAY */
        lex_next(l); /* skip MEMORY */
        memvar_display(&memvar_store);
    } else if (cmd_peek_kw(l, "STATUS")) {
        lex_next(l); /* skip DISPLAY */
        lex_next(l); /* skip STATUS */
        cmd_display_status();
    } else if (cmd_peek_kw(l, "FILES")) {
        files_command(db, l);
    } else {
        lex_next(l);
        cmd_display(db, l);
    }
    stream_end();
}
static void h_store(dbf_t *db, lexer_t *l) { lex_next(l); cmd_store(db, l); }
static void h_release(dbf_t *db, lexer_t *l) {
    (void)db;
    lex_next(l); /* skip RELEASE */
    if (cmd_kw(l, "POPUPS")) {
        menu_release_all();
        return;
    }
    if (cmd_kw(l, "POPUP")) {
        char name[32];
        lex_next(l); /* skip POPUP */
        if (l->current.type != TOK_IDENT) {
            cmd_syntax("RELEASE POPUP <name>");
            return;
        }
        str_copy(name, l->current.text, sizeof(name));
        menu_release_popup(name);
        return;
    }
    if (cmd_kw(l, "MENUS")) {
        menu_release_all_menus();
        return;
    }
    if (cmd_kw(l, "MENU")) {
        char name[32];
        lex_next(l); /* skip MENU */
        if (l->current.type != TOK_IDENT) {
            cmd_syntax("RELEASE MENU <name>");
            return;
        }
        str_copy(name, l->current.text, sizeof(name));
        menu_release_menu(name);
        return;
    }
    {
        char arg[256];
        lex_get_remaining(l, arg, sizeof(arg));
        cmd_release(arg);
    }
}
static void h_skip(dbf_t *db, lexer_t *l) { char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); cmd_skip(db, arg); follow_relations(); }
/* LOCATE's condition, and SORT's keys, see every field, SET FIELDS or not
 * (dBASE III PLUS): the table's own, as an index key is */
static void h_locate(dbf_t *db, lexer_t *l) {
    int saved = dbf_view_all;
    dbf_view_all = 1;
    lex_next(l);
    cmd_locate(db, l);
    dbf_view_all = saved;
    follow_relations();
}
static void h_continue(dbf_t *db, lexer_t *l) {
    int saved = dbf_view_all;
    (void)l;
    dbf_view_all = 1;
    cmd_continue(db);
    dbf_view_all = saved;
    follow_relations();
}
static void sort_all_fields(dbf_t *db, const char *arg) {
    int saved = dbf_view_all;
    dbf_view_all = 1;
    cmd_sort(db, arg);
    dbf_view_all = saved;
}
static void h_count(dbf_t *db, lexer_t *l) { lex_next(l); cmd_count(db, l); }
static void h_sum(dbf_t *db, lexer_t *l) { lex_next(l); cmd_sum(db, l); }
static void h_average(dbf_t *db, lexer_t *l) { lex_next(l); cmd_average(db, l); }
static void h_calculate(dbf_t *db, lexer_t *l) { lex_next(l); cmd_calculate(db, l); }
static void h_reindex(dbf_t *db, lexer_t *l) { (void)l; cmd_reindex(db); }
static void h_delete(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip DELETE */
    if (cmd_kw(l, "FILE")) {
        char arg[256];
        lex_next(l); /* skip FILE */
        lex_get_remaining(l, arg, sizeof(arg));
        cmd_erase(arg);
        return;
    }
    cmd_delete(db, l);
}
static void h_recall(dbf_t *db, lexer_t *l) { lex_next(l); cmd_recall(db, l); }
static void h_pack(dbf_t *db, lexer_t *l) { (void)l; cmd_pack(db); }
static void h_zap(dbf_t *db, lexer_t *l) { (void)l; cmd_zap(db); }

static void commit_area(work_area_t *wa) {
    if (wa && dbf_is_open(&wa->db)) {
        dbf_flush_record(&wa->db);
        dbf_write_header_counts(&wa->db);
        fflush(wa->db.fp);
    }
}

void cmd_api_commit(int all) {
    int i;
    if (!all) { commit_area(cur_wa()); return; }
    for (i = 0; i < area_count(); i++) commit_area(area_get(i));
}

void cmd_api_unlock(int all) {
    int i;
    if (!all) { area_unlock(cur_wa()); return; }
    for (i = 0; i < area_count(); i++) area_unlock(area_get(i));
}

/* COMMIT: Clipper's, every area written to the disk */
static void h_commit(dbf_t *db, lexer_t *l) { (void)db; (void)l; cmd_api_commit(1); }

/* UNLOCK [ALL]: the current area's locks, or every area's */
static void h_unlock(dbf_t *db, lexer_t *l) {
    (void)db;
    lex_next(l);
    cmd_api_unlock(cmd_peek_kw(l, "ALL"));
}

static int dir_name_cmp(const void *a, const void *b) {
    return strcmp(*(char *const *)a, *(char *const *)b);
}

/* DIR [skeleton]: with none, or a directory, dBASE III's table of the
 * database files there --
 * records, the date of the last update in the header, the size -- else
 * the names matching, five to a line; then the bytes they hold.  The
 * space left on the drive, its last line, is not known here. */
static void h_dir(dbf_t *db, lexer_t *l) {
    char arg[256], spec[256], dir[256], line[128] = "";
    const char *p, *pattern, *slash;
    DIR *d;
    struct dirent *ent;
    char **names = NULL;
    long total = 0;
    int files = 0, tables, nnames = 0, i;
    (void)db;
    lex_next(l);
    lex_get_remaining(l, arg, sizeof(arg));
    p = arg;
    if (cmd_name_arg(&p, spec, sizeof(spec)) != 0) return;
    /* none, or a directory alone (DIR data/, as dBASE III's DIR B:): the tables */
    tables = spec[0] == '\0' || strchr("/\\", spec[strlen(spec) - 1]) != NULL;
    if (tables) snprintf(spec + strlen(spec), sizeof(spec) - strlen(spec), "*.dbf");
    slash = strrchr(spec, '/');
    if (!slash) slash = strrchr(spec, '\\');
    if (slash) {
        snprintf(dir, sizeof(dir), "%.*s", (int)(slash - spec) ? (int)(slash - spec) : 1, spec);
        pattern = slash + 1;
    } else {
        str_copy(dir, ".", sizeof(dir));
        pattern = spec;
    }
    if (tables) printf("Database Files    # Records    Last Update     Size\n");
    /* the names first, sorted: the directory's own order is the file
     * system's, and differs from one to another */
    d = opendir(dir);
    while (d && (ent = readdir(d)) != NULL) {
        char **n;
        if (ent->d_name[0] == '.' || !str_like(ent->d_name, pattern)) continue;
        if (!(n = realloc(names, (size_t)(nnames + 1) * sizeof *n))) break;
        names = n;
        if (!(names[nnames] = strdup(ent->d_name))) break;
        nnames++;
    }
    if (d) closedir(d);
    if (nnames > 1) qsort(names, (size_t)nnames, sizeof *names, dir_name_cmp);
    for (i = 0; i < nnames; i++) {
        const char *name = names[i];
        char path[600];
        struct stat st;
        snprintf(path, sizeof(path), "%s/%s", dir, name);
        if (xb_stat(path, &st) != 0 || S_ISDIR(st.st_mode)) continue;
        if (tables) {
            unsigned char h[8] = { 0 };
            FILE *f = xb_fopen(path, "rb");
            if (f) { (void)fread(h, 1, sizeof(h), f); fclose(f); }
            printf("%-18s%9lu    %02d/%02d/%02d%12ld\n", name,
                   (unsigned long)h[4] | (unsigned long)h[5] << 8 | (unsigned long)h[6] << 16 | (unsigned long)h[7] << 24,
                   h[2], h[3], h[1] % 100, (long)st.st_size);
        } else {   /* five 15-column names to a line, its end trimmed */
            if (files && files % 5 == 0) { trim_right(line); printf("%s\n", line); line[0] = '\0'; }
            snprintf(line + strlen(line), sizeof(line) - strlen(line), "%-15s", name);
        }
        total += (long)st.st_size;
        files++;
    }
    for (i = 0; i < nnames; i++) free(names[i]);
    free(names);
    if (!tables && files) { trim_right(line); printf("%s\n", line); }
    if (files) printf("\n%9ld bytes in %d file%s.\n\n", total, files, files == 1 ? "" : "s");
    else printf("\nNone\n\n");
}
static void h_erase(dbf_t *db, lexer_t *l) { (void)db; char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); cmd_erase(arg); }
static void h_rename(dbf_t *db, lexer_t *l) { (void)db; char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); cmd_rename(arg); }
static void h_accept(dbf_t *db, lexer_t *l) { (void)db; char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); cmd_accept(arg); }
static void h_input(dbf_t *db, lexer_t *l) { (void)db; char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); cmd_input(arg); }
static void h_wait(dbf_t *db, lexer_t *l) { (void)db; char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); cmd_wait(arg); }
/* SET FORMAT TO [<file>]: dBASE III's, the .FMT file's text read into
 * the current work area (CLOSE FORMAT, and closing the table, let it go);
 * Clipper's, a procedure READ calls first (the compiler has compiled
 * the file in as one, as it compiles a DO's) */
void cmd_set_format(const char *arg) {
    char name[256], path[300];
    FILE *fp = NULL;
    long n;
    char *text;
    int k;
    str_copy(name, skip_ws(arg), sizeof(name));
    trim_right(name);
    area_close_format(cur_wa());
    getsys_set_format(NULL);
    if (!name[0]) return;
    if (!val_dbase_widths()) {   /* Clipper: the procedure, by its name */
        char *dot = strrchr(name, '.');
        if (dot && !strchr(dot, '/')) *dot = '\0';
        getsys_set_format(name);
        return;
    }
    snprintf(path, sizeof(path), "%s%s", name, strchr(name, '.') && !strchr(strrchr(name, '.'), '/') ? "" : ".FMT");
    for (k = 0; k < 3 && !fp; k++) {   /* as named, upper case, lower case */
        char *q;
        if (k == 1) for (q = path; *q; q++) *q = (char)toupper((unsigned char)*q);
        if (k == 2) for (q = path; *q; q++) *q = (char)tolower((unsigned char)*q);
        fp = xb_fopen(path, "rb");
    }
    if (!fp) { file_not_found(path); return; }
    fseek(fp, 0, SEEK_END);
    n = ftell(fp);
    fseek(fp, 0, SEEK_SET);
    text = malloc((size_t)n + 1);
    if (!text) { fclose(fp); return; }
    n = (long)fread(text, 1, (size_t)n, fp);
    text[n] = '\0';
    fclose(fp);
    cur_wa()->format = text;
}

/* A line of a format file, the READ that ends a page or not */
static int format_line_is_read(const char *s) {
    s = skip_ws(s);
    return strncasecmp(s, "READ", 4) == 0 && !isalnum((unsigned char)s[4]) && s[4] != '_';
}

/* A format's pages: a READ line ends one, if more follows */
int cmd_format_pages(const char *text) {
    int npages = 1;
    const char *p;
    for (p = text; *p; ) {
        const char *e = strchr(p, '\n');
        const char *next = e ? e + 1 : p + strlen(p);
        if (format_line_is_read(p) && *skip_ws(next)) npages++;
        p = next;
    }
    return npages;
}

/* A format's page on a cleared screen: its commands run, its GETs made */
void cmd_format_page(const char *text, int page) {
    int at = 0;
    const char *p;
    screen_clear_gets();
    screen_tclear(0);
    for (p = text; *p && at <= page; ) {
        const char *e = strchr(p, '\n');
        const char *next = e ? e + 1 : p + strlen(p);
        char line[MAX_LINE_LEN];
        int len = (int)(next - p);
        if (len >= (int)sizeof(line)) len = (int)sizeof(line) - 1;
        memcpy(line, p, (size_t)len);
        line[len] = '\0';
        while (len > 0 && (line[len - 1] == '\n' || line[len - 1] == '\r' || line[len - 1] == 0x1a)) line[--len] = '\0';
        if (format_line_is_read(line)) at++;
        else if (at == page && *skip_ws(line)) cmd_execute(cur_db(), line);
        p = next;
    }
}

/* dBASE III's READ with a format open: the screen cleared, the format's
 * page run -- its commands, up to a READ in it or its end -- and its GETs
 * read; PgDn (or leaving the last GET) goes on to the next page, PgUp
 * back, Esc and Ctrl-End stop */
static void read_format(const char *text) {
    int page = 0, npages = cmd_format_pages(text);
    for (;;) {
        int code;
        cmd_format_page(text, page);
        screen_read();
        code = screen_readkey() & 0xFF;
        if (code == 12 || code == 14) break;
        if (code == 6 || code == 4) { if (page == 0) break; page--; }
        else if (++page >= npages) break;
    }
}

static void h_read(dbf_t *db, lexer_t *l) {
    (void)db; (void)l;
    if (val_dbase_widths() && cur_wa()->format) { read_format(cur_wa()->format); return; }
    if (!getsys_read_through_program()) { getsys_run_format(); screen_read(); getsys_release_getlist(); }
}

/* KEYBOARD <cString>: clear the typeahead buffer, stuff the string */
static void h_keyboard(dbf_t *db, lexer_t *l) {
    char arg[512];
    value_t v;
    (void)db;
    lex_next(l);
    lex_get_remaining(l, arg, sizeof(arg));
    if (ast_eval_dynamic(arg, &expr_ctx, &v) == 0 && v.type == VAL_CHAR)
        screen_keyboard(val_text(&v));
    else
        screen_clear_typeahead();
}

static void h_menu(dbf_t *db, lexer_t *l) {
    char varname[MEMVAR_NAMELEN];
    (void)db;
    lex_next(l);  /* skip MENU */
    if (!cmd_kw(l, "TO")) {
        cmd_syntax("MENU TO <memvar>");
        return;
    }
    lex_next(l);  /* skip TO */
    if (l->current.type != TOK_IDENT) {
        cmd_syntax("MENU TO <memvar>");
        return;
    }
    str_copy(varname, l->current.text, sizeof(varname));
    {
        int result = screen_menu_to();
        value_t v = val_num((double)result);
        memvar_set(cmd_get_memvar_store(), varname, &v);
    }
}

static void h_go(dbf_t *db, lexer_t *l) {
    char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg));
    cmd_go(db, arg); follow_relations();
}

static void h_on(dbf_t *db, lexer_t *l) {
    (void)db;
    lex_next(l); /* skip ON */
    if (cmd_kw(l, "ERROR")) {
        char rest[256];
        lex_next(l);
        lex_get_remaining(l, rest, sizeof rest);   /* after ERROR: the command */
        prog_on_error_command(rest);
    } else if (cmd_kw(l, "KEY")) {
        /* ON KEY [command] (dBASE III PLUS); bare, it clears the SET KEY
         * handlers too */
        char rest[256];
        lex_next(l);
        lex_get_remaining(l, rest, sizeof rest);
        prog_on_key(rest);
        if (!*skip_ws(rest)) screen_clear_key_handlers();
    } else if (cmd_kw(l, "ESCAPE")) {
        char rest[256];
        lex_next(l);
        lex_get_remaining(l, rest, sizeof rest);
        prog_on_escape(rest);
    } else if (cmd_kw(l, "PAD")) {
        /* ON PAD <padname> OF <menu> ACTIVATE POPUP <popup> */
        char pad_name[32], menu_name[32], popup_name[32];
        lex_next(l); /* skip PAD */
        if (l->current.type != TOK_IDENT) {
            cmd_syntax("ON PAD <pad> OF <menu> ACTIVATE POPUP <popup>");
            return;
        }
        str_copy(pad_name, l->current.text, sizeof(pad_name));
        lex_next(l); /* skip pad name */
        if (!cmd_kw(l, "OF")) {
            printf("Expected OF after pad name.\n");
            return;
        }
        lex_next(l); /* skip OF */
        if (l->current.type != TOK_IDENT) {
            printf("Expected menu name after OF.\n");
            return;
        }
        str_copy(menu_name, l->current.text, sizeof(menu_name));
        lex_next(l); /* skip menu name */
        if (!cmd_kw(l, "ACTIVATE")) {
            printf("Expected ACTIVATE POPUP after menu name.\n");
            return;
        }
        lex_next(l); /* skip ACTIVATE */
        if (!cmd_kw(l, "POPUP")) {
            printf("Expected POPUP after ACTIVATE.\n");
            return;
        }
        lex_next(l); /* skip POPUP */
        if (l->current.type != TOK_IDENT) {
            printf("Expected popup name.\n");
            return;
        }
        str_copy(popup_name, l->current.text, sizeof(popup_name));
        menu_set_pad_popup(menu_name, pad_name, popup_name);
    } else if (cmd_kw(l, "SELECTION")) {
        lex_next(l); /* skip SELECTION */
        if (cmd_kw(l, "POPUP")) {
            char popup_name[32], procname[64];
            lex_next(l); /* skip POPUP */
            if (l->current.type != TOK_IDENT) {
                printf("Expected popup name.\n");
                return;
            }
            str_copy(popup_name, l->current.text, sizeof(popup_name));
            lex_next(l); /* skip popup name */
            if (!cmd_kw(l, "DO")) {
                printf("Expected DO.\n");
                return;
            }
            lex_next(l); /* skip DO */
            if (l->current.type != TOK_IDENT) {
                printf("Expected procedure name.\n");
                return;
            }
            str_copy(procname, l->current.text, sizeof(procname));
            menu_set_on_selection_popup(popup_name, procname);
        } else if (cmd_kw(l, "PAD")) {
            char pad_name[32], menu_name[32], procname[64];
            lex_next(l); /* skip PAD */
            if (l->current.type != TOK_IDENT) {
                printf("Expected pad name.\n");
                return;
            }
            str_copy(pad_name, l->current.text, sizeof(pad_name));
            lex_next(l); /* skip pad name */
            if (!cmd_kw(l, "OF")) {
                printf("Expected OF after pad name.\n");
                return;
            }
            lex_next(l); /* skip OF */
            if (l->current.type != TOK_IDENT) {
                printf("Expected menu name after OF.\n");
                return;
            }
            str_copy(menu_name, l->current.text, sizeof(menu_name));
            lex_next(l); /* skip menu name */
            if (!cmd_kw(l, "DO")) {
                printf("Expected DO.\n");
                return;
            }
            lex_next(l); /* skip DO */
            if (l->current.type != TOK_IDENT) {
                printf("Expected procedure name.\n");
                return;
            }
            str_copy(procname, l->current.text, sizeof(procname));
            menu_set_on_selection_pad(menu_name, pad_name, procname);
        } else {
            cmd_syntax("ON SELECTION POPUP <name> DO <proc>");
            printf("    or: ON SELECTION PAD <pad> OF <menu> DO <proc>\n");
        }
    }
}

static void h_report(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip REPORT */
    if (cmd_kw(l, "FORM")) {
        lex_next(l);
        cmd_report_form(db, l);
    }
}

static void h_label(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip LABEL */
    if (cmd_kw(l, "FORM")) {
        lex_next(l);
        cmd_label_form(db, l);
    }
}

static void h_create(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip CREATE */
    if (cmd_kw(l, "REPORT")) {
        lex_next(l);
        char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
        cmd_create_report(arg);
    } else if (cmd_kw(l, "LABEL")) {
        lex_next(l);
        char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
        cmd_create_label(arg);
    } else {
        char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
        if (!cmd_create_clipper(db, arg)) cmd_create(db, arg);
    }
}

static void h_append(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip APPEND */
    if (l->current.type == TOK_EOF) {
        cmd_append(db);   /* full screen (browse.c) */
    } else if (cmd_kw(l, "BLANK")) {
        cmd_append_blank(db);
        lex_next(l);
    } else if (cmd_kw(l, "FROM")) {
        lex_next(l);
        char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
        cmd_append_from(db, arg);
    } else prog_error(ERR_SYNTAX, "Syntax error");
}

/* INSERT [BLANK] [BEFORE] (dBASE III's) */
static void h_insert(dbf_t *db, lexer_t *l) {
    int blank = 0, before = 0;
    lex_next(l); /* skip INSERT */
    while (l->current.type != TOK_EOF) {
        if (cmd_kw(l, "BLANK")) blank = 1;
        else if (cmd_kw(l, "BEFORE")) before = 1;
        else { prog_error(ERR_SYNTAX, "Syntax error"); return; }
        lex_next(l);
    }
    if (blank) (void)cmd_insert_blank(db, before);
    else cmd_insert(db, before);
}

static void h_copy(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip COPY */
    if (cmd_kw(l, "STRUCTURE")) {
        lex_next(l);
        if (cmd_kw(l, "EXTENDED")) {
            lex_next(l);
            if (cmd_kw(l, "TO")) {
                lex_next(l);
                char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
                cmd_copy_structure_extended(db, arg);
            } else cmd_syntax("COPY STRUCTURE EXTENDED TO <filename>");
        } else if (cmd_kw(l, "TO")) {
            lex_next(l);
            char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
            cmd_copy_structure(db, arg);
        } else cmd_syntax("COPY STRUCTURE TO <filename>");
    } else if (cmd_kw(l, "FILE")) {
        lex_next(l);
        char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
        cmd_copy_file(arg);
    } else if (cmd_kw(l, "TO")) {
        lex_next(l);
        char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
        cmd_copy_to(db, arg);
    }
}

static void h_sort(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip SORT */
    if (cmd_kw(l, "TO")) {
        lex_next(l);
        char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
        sort_all_fields(db, arg);
    } else if (cmd_kw(l, "ON")) {
        /* SORT ON <keys> TO <file> [...]: dBASE III takes the clauses in
         * either order; the TO's file put first, as cmd_sort reads them */
        char rest[256], arg[300], file[128];
        char *to = NULL, *q;
        lex_get_remaining(l, rest, sizeof(rest));   /* from ON */
        for (q = rest; *q; q++)
            if ((q == rest || q[-1] == ' ') && str_nicmp(q, "TO", 2) == 0 && (q[2] == ' ' || q[2] == '\t')) {
                to = q;
                break;
            }
        if (!to) { cmd_syntax("SORT TO <filename> ON <field> [/A][/D][/C]"); return; }
        *to = '\0';
        q = skip_ws(to + 2);
        {
            int n = 0;
            while (*q && *q != ' ' && *q != '\t' && n < (int)sizeof(file) - 1) file[n++] = *q++;
            file[n] = '\0';
        }
        trim_right(rest);
        snprintf(arg, sizeof arg, "%s %s %s", file, rest, q);
        sort_all_fields(db, arg);
    } else cmd_syntax("SORT TO <filename> ON <field> [/A][/D][/C]");
}

static void h_index(dbf_t *db, lexer_t *l) { lex_next(l); cmd_index_on(db, l); }

static void h_seek(dbf_t *db, lexer_t *l) { char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); cmd_seek(db, arg); }
static void h_find(dbf_t *db, lexer_t *l) { char arg[256]; lex_next(l); lex_get_remaining(l, arg, sizeof(arg)); cmd_find(db, arg); }

static void h_close(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip CLOSE */
    if (cmd_kw(l, "DATABASES") || cmd_kw(l, "DATA")) {
        cmd_close_all();
        lex_next(l);
    } else if (cmd_kw(l, "ALL")) {
        /* every file, the procedure file too; the variables stay (CLEAR
         * ALL releases those -- dBASE III's, Clipper's; the lab's
         * correlation program reads a date after its CLOSE ALL) */
        cmd_close_all();
        prog_set_procedure(NULL);
        lex_next(l);
    } else if (cmd_kw(l, "INDEX")) {
        close_all_indexes(cur_wa());
        lex_next(l);
    } else if (cmd_kw(l, "PROCEDURE")) {
        prog_set_procedure(NULL);
        lex_next(l);
    } else if (cmd_kw(l, "ALTERNATE")) {
        if (set_opts.alternate_fp) {
            fclose(set_opts.alternate_fp);
            set_opts.alternate_fp = NULL;
        }
        set_opts.alternate_on = 0;
        lex_next(l);
    } else if (cmd_kw(l, "FORMAT")) {
        cmd_set_format("");
        lex_next(l);
    } else if (dbf_is_open(db)) {
        dbf_close(db);
        close_all_indexes(cur_wa());
        area_unlock(cur_wa());
        area_close_format(cur_wa());
        cur_wa()->alias[0] = '\0';
        clear_filter(cur_wa());
        cur_wa()->order = 0;
        cur_wa()->num_indexes = 0;
    }
}

static void h_clear(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip CLEAR */
    if (cmd_kw(l, "ALL")) {
        cmd_close_all();
        dbf_view_on = 0;
        memvar_clear(&memvar_store);
        prog_set_procedure(NULL);
        lex_next(l);
    } else if (cmd_kw(l, "MEMORY")) {
        memvar_clear(&memvar_store);
        lex_next(l);
    } else if (cmd_kw(l, "GETS")) {
        screen_clear_gets();
        lex_next(l);
    } else if (cmd_kw(l, "FIELDS")) {   /* dBASE III PLUS's; Clipper has none */
        if (report_clipper_layout()) { prog_error(ERR_SYNTAX, "Syntax error"); return; }
        set_fields_clear();
        dbf_view_on = 0;
        lex_next(l);
    } else if (cmd_kw(l, "TYPEAHEAD")) {
        screen_clear_typeahead();
        lex_next(l);
    } else {
        screen_clear();
    }
}

/* CLS: Clipper's CLEAR SCREEN -- the screen cleared, the cursor home; the
 * GETs stay (CA's PE clears with it) */
static void h_cls(dbf_t *db, lexer_t *l) { (void)db; (void)l; screen_clear(); }

/* SET ALTERNATE / PRINTER TO [<file> [ADDITIVE]]: the file opened (the
 * extension given when it has none), or closed when none is named; a
 * file that cannot be made is TERM's create error, Retry on offer */
static void set_file_to(lexer_t *l, FILE **fp, const char *ext, int subcode) {
    char fname[128];
    int additive = 0;
    if (*fp) {
        fclose(*fp);
        *fp = NULL;
    }
    fname[0] = '\0';
    while (l->current.type != TOK_EOF) {
        if (cmd_kw(l, "ADDITIVE")) { additive = 1; lex_next(l); continue; }
        strncat(fname, l->current.text, sizeof(fname) - strlen(fname) - 1);
        lex_next(l);
    }
    trim_right(fname);
    if (!fname[0]) return;
    if (!strchr(fname, '.')) strncat(fname, ext, sizeof(fname) - strlen(fname) - 1);
    while (!(*fp = xb_fopen(fname, additive ? "a" : "w")))
        if (!create_error("TERM", subcode, fname)) break;
}

/* SET RELATION TO key INTO alias [, [TO] key INTO alias ...] [ADDITIVE]
 * (Clipper 5.2: eight children at most, INTO (expression) as well); the
 * interpreter's is dBASE III's, one.  None: every relation of the area
 * released.  Nothing changes when one of the list is in error. */
static void set_relation_to(lexer_t *l) {
    area_relation_t list[MAX_RELATIONS];
    int n = 0, additive = 0, max = val_dbase_widths() ? 1 : MAX_RELATIONS, k;
    work_area_t *wa = cur_wa();
    while (l->current.type != TOK_EOF && !cmd_kw(l, "ADDITIVE")) {
        area_relation_t *rel;
        const char *expr_start = lex_src(l);
        int len;
        if (n >= max) {
            if (val_dbase_widths()) {
                prog_error(ERR_SYNTAX, "Syntax error");   /* dBASE III's 10: one relation */
            } else {
                prog_error_detail("DBFNTX", 31, 1027, "Limit exceeded", "", 0, 0, 0);
                prog_error(ERR_TOO_MANY_INDEXES, "Limit exceeded");
            }
            return;
        }
        rel = &list[n];
        while (l->current.type != TOK_EOF && !cmd_kw(l, "INTO"))
            lex_next(l);
        if (l->current.type == TOK_EOF) {
            cmd_syntax("SET RELATION TO <expr> INTO <alias>");
            return;
        }
        len = (int)(lex_src(l) - expr_start);
        if (len >= (int)sizeof(rel->expr)) len = (int)sizeof(rel->expr) - 1;
        memcpy(rel->expr, expr_start, (size_t)len);
        rel->expr[len] = '\0';
        trim_right(rel->expr);
        rel->block = NULL;
        lex_next(l); /* skip INTO */
        if (l->current.type == TOK_LPAREN && !val_dbase_widths()) {   /* INTO (cAlias) */
            const char *q = l->token_start + 1;
            value_t av;
            if (ast_eval_adv(&expr_ctx, &q, &av) != 0) { report_expr_error(); return; }
            rel->target = av.type == VAL_CHAR ? area_resolve_alias(val_text(&av)) :
                          av.type == VAL_NUM ? (int)av.num - 1 : -1;
            q = skip_ws(q);
            if (*q == ')') q++;
            lexer_init_ext(l, q, expr_ctx.vars);
        } else if (l->current.type != TOK_IDENT && l->current.type != TOK_NUMBER) {
            prog_error(ERR_ALIAS_NOT_FOUND, "Invalid work area");
            return;
        } else {
            rel->target = area_resolve_alias(l->current.text);
            lex_next(l);
        }
        if (rel->target < 0) {
            prog_error(ERR_ALIAS_NOT_FOUND, "Invalid work area");
            return;
        }
        if (val_dbase_widths()) {
            /* into a table with no index the key is a record number:
             * any other is dBASE III's 26, and no relation */
            work_area_t *child = area_get(rel->target);
            value_t key;
            int saved = dbf_view_all, rc;
            ctx_setup();
            dbf_view_all = 1;
            rc = ast_eval_dynamic(rel->expr, &expr_ctx, &key);
            dbf_view_all = saved;
            if (rc == 0 && key.type != VAL_NUM &&
                !(child && child->order > 0 && child->order <= child->num_indexes)) {
                wa->nrel = 0;
                prog_error(ERR_NOT_INDEXED, "Database is not indexed");
                return;
            }
            expr_ctx.error = NULL;
        }
        n++;
        if (l->current.type != TOK_COMMA) break;
        lex_next(l);
        if (cmd_kw(l, "TO")) lex_next(l);
    }
    if (cmd_kw(l, "ADDITIVE") && !val_dbase_widths()) {
        additive = 1;
        lex_next(l);
    }
    if (l->current.type != TOK_EOF) {
        prog_error(ERR_SYNTAX, "Syntax error");   /* dBASE III's 10 (ADDITIVE too) */
        return;
    }
    if (!additive) wa->nrel = 0;
    if (wa->nrel + n > MAX_RELATIONS) {
        prog_error_detail("DBFNTX", 31, 1027, "Limit exceeded", "", 0, 0, 0);
        prog_error(ERR_TOO_MANY_INDEXES, "Limit exceeded");
        return;
    }
    for (k = 0; k < n; k++) wa->rel[wa->nrel++] = list[k];
}

static void h_set(dbf_t *db, lexer_t *l) {
    lex_next(l); /* skip SET */
    if (cmd_kw(l, "COLOR")) {
        lex_next(l);
        if (cmd_kw(l, "TO")) {
            lex_next(l);
            char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
            screen_set_color(arg);
        }
    } else if (cmd_kw(l, "INDEX")) {
        lex_next(l);
        if (cmd_kw(l, "TO")) {
            lex_next(l);
            char arg[256];
            lex_get_remaining(l, arg, sizeof(arg));
            cmd_set_index(db, arg);
        }
    } else if (cmd_kw(l, "PROCEDURE")) {
        lex_next(l);
        if (cmd_kw(l, "TO")) {
            lex_next(l);
            char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
            prog_set_procedure(arg);
        }
    } else if (cmd_kw(l, "FILTER")) {
        lex_next(l);
        if (cmd_kw(l, "TO")) {
            lex_next(l);
            char arg[256]; lex_get_remaining(l, arg, sizeof(arg));
            if (arg[0] == '\0') {
                clear_filter(cur_wa());
            } else {
                const char *ast_err;
                clear_filter(cur_wa());
                str_copy(cur_wa()->filter_cond, arg, sizeof(cur_wa()->filter_cond));
                if (!strchr(cur_wa()->filter_cond, '&'))
                    cur_wa()->filter_ast = ast_compile(cur_wa()->filter_cond, &memvar_store, &ast_err);
                trim_right(arg);
            }
        }
    } else if (cmd_kw(l, "ORDER")) {
        lex_next(l);
        if (cmd_kw(l, "TO")) {
            /* SET ORDER TO <expN>, any numeric expression (a literal was
             * all it read: SET ORDER TO n left the order as it was); TO
             * alone is natural order */
            char rest[256];
            const char *p;
            value_t ov;
            int n = 0;
            lex_next(l);
            lex_get_remaining(l, rest, sizeof(rest));
            p = skip_ws(rest);
            if (*p) {
                if (ast_eval_adv(&expr_ctx, &p, &ov) != 0) { report_expr_error(); return; }
                if (ov.type != VAL_NUM) { prog_error(ERR_TYPE_MISMATCH, "Data type mismatch"); return; }
                n = (int)ov.num;
            }
            if (n >= 0 && n <= cur_wa()->num_indexes) {
                cur_wa()->order = n;
                if (talk_dbase() && n > 0)   /* dBASE's; nothing for 0 */
                    talk_line("Master index: %s", cur_wa()->indexes[n - 1].filename);
            } else if (val_dbase_widths())   /* dBASE III's; Clipper's order stays */
                prog_error(ERR_BAD_ORDER, "Invalid index number");
        }
    } else if (cmd_kw(l, "KEY")) {
        /* SET KEY <nKey> TO [<procedure>]: the key an expression (DBU's
         * SET KEY -(M->i) TO clear_gets; a literal number read before, so
         * every F-key handler landed on key 0 and an F-key inside a READ
         * went nowhere) */
        char rest[256];
        const char *p;
        value_t kv;
        lex_next(l);
        lex_get_remaining(l, rest, sizeof(rest));
        p = rest;
        if (ast_eval_adv(&expr_ctx, &p, &kv) == 0 && kv.type == VAL_NUM) {
            int keycode = (int)kv.num;
            p = skip_ws(p);
            if (str_imatch(p, "TO")) {
                char proc[MEMVAR_NAMELEN];
                int i = 0;
                p = skip_ws(p + 2);
                while (*p && !isspace((unsigned char)*p) && i < MEMVAR_NAMELEN - 1) proc[i++] = *p++;
                proc[i] = '\0';
                screen_set_key_handler(keycode, proc[0] ? proc : NULL);
            }
        } else {
            expr_ctx.error = NULL;
        }
    } else if (cmd_kw(l, "RELATION")) {
        lex_next(l);
        if (cmd_kw(l, "TO")) {
            lex_next(l);
            set_relation_to(l);
        }
    } else if (cmd_kw(l, "ALTERNATE") && cmd_peek_kw(l, "TO")) {
        lex_next(l);
        lex_next(l);
        set_file_to(l, &set_opts.alternate_fp, ".txt", 2013);
        if (!set_opts.alternate_fp) set_opts.alternate_on = 0;
    } else if (cmd_kw(l, "PRINTER") && cmd_peek_kw(l, "TO")) {
        lex_next(l);
        lex_next(l);
        set_file_to(l, &set_opts.printer_fp, ".prn", 2014);
    } else {
        char arg[256];
        lex_get_remaining(l, arg, sizeof(arg));
        set_execute(&set_opts, arg);
    }
}

static void h_modify(dbf_t *db, lexer_t *l) {
    lexer_t t = *l; lex_next(&t);
    if (cmd_kw(&t, "REPORT") || cmd_kw(&t, "LABEL")) printf("MODIFY not implemented.\n");
}

/* SAVE TO <file> [ALL [LIKE | EXCEPT <skeleton>]] and Clipper's other
 * order, SAVE ALL [LIKE | EXCEPT <skeleton>] TO <file> (RL: SAVE ALL LIKE
 * frm_* TO &mem_file).  The file is dBASE III's .MEM: a 32-byte head per
 * variable -- the name, the type letter with its high bit set, the
 * length and decimals -- then the value; 0x1A at the end.  A number's
 * length is its whole width, ten columns, the point and its decimals for
 * 12.345 (14); a date's is 0 (each as dBASE III writes them).  Arrays, blocks and objects
 * are not saved, as Clipper does not save them. */
static int mem_name_matches(const char *name, const char *skel, int like) {
    if (!skel[0]) return 1;
    return like ? memvar_pattern_match(name, skel) : !memvar_pattern_match(name, skel);
}

static void mem_file_name(char *fname, int size, const char *given) {
    str_copy(fname, given, size);
    trim_right(fname);
    if (!has_extension(fname)) { if ((int)strlen(fname) + 4 < size) strcat(fname, ".MEM"); }
    path_normalize(fname);
}

static void h_save(dbf_t *db, lexer_t *l) {
    char fname[320] = "", skel[MEMVAR_NAMELEN] = "";
    int like = 1, all = 0;
    FILE *fp;
    int j;
    (void)db;
    lex_next(l); /* skip SAVE */
    if (cmd_kw(l, "SCREEN")) {   /* SAVE SCREEN [TO v]: v := SAVESCREEN() of the whole screen */
        lex_next(l);
        if (cmd_kw(l, "TO")) {
            char expr[MEMVAR_NAMELEN + 64];
            value_t v;
            lex_next(l);
            snprintf(expr, sizeof(expr), "%s := SAVESCREEN(0, 0, MAXROW(), MAXCOL())", l->current.text);
            if (ast_eval_dynamic(expr, &expr_ctx, &v) != 0) report_expr_error();
        } else {
            screen_save();
        }
        return;
    }
    while (l->current.type != TOK_EOF) {
        if (cmd_kw(l, "TO")) {
            const char *p;
            char rest[320];
            lex_next(l);
            lex_get_remaining(l, rest, sizeof(rest));
            p = rest;
            if (cmd_name_arg(&p, fname, sizeof(fname)) != 0) return;
            lexer_init_ext(l, p, expr_ctx.vars);   /* reads the first token */
        } else if (cmd_kw(l, "ALL")) {
            all = 1;
            lex_next(l);
            if (cmd_kw(l, "LIKE") || cmd_kw(l, "EXCEPT")) {
                like = cmd_kw(l, "LIKE");
                lex_next(l);
                {
                    const char *p = l->token_src ? l->token_src : l->token_start;
                    int i = 0;
                    while (p && *p && *p != ' ' && *p != '\t' && i < MEMVAR_NAMELEN - 1) skel[i++] = *p++;
                    skel[i] = '\0';
                    str_upper(skel);
                    lexer_init_ext(l, p ? p : "", expr_ctx.vars);
                }
            }
        } else {
            prog_error(ERR_SYNTAX, "SAVE: TO <file> expected");
            return;
        }
    }
    (void)all;
    if (!fname[0]) { prog_error(ERR_SYNTAX, "SAVE: TO <file> expected"); return; }
    mem_file_name(fname, sizeof(fname), fname);
    if (!safety_ok(fname)) return;
    fp = xb_fopen(fname, "wb");
    if (!fp) { prog_error_fmt(ERR_CANNOT_CREATE, "Cannot create %s", fname); return; }
    for (j = 0; j < MEMVAR_SLOTS; j++) {
        const memvar_t *mv = &memvar_store.vars[j];
        unsigned char head[32];
        if (!mv->used || !mem_name_matches(mv->name, skel, like)) continue;
        if (mv->val.type != VAL_CHAR && mv->val.type != VAL_NUM && mv->val.type != VAL_DATE && mv->val.type != VAL_LOGIC) continue;
        memset(head, 0, sizeof(head));
        strncpy((char *)head, mv->name, 10);
        switch (mv->val.type) {
        case VAL_CHAR: {
            int32_t n = val_len(&mv->val) + 1;   /* the NUL counts */
            head[11] = 'C' | 0x80;
            head[16] = (unsigned char)(n & 0xFF);
            head[17] = (unsigned char)((n >> 8) & 0xFF);
            fwrite(head, 1, 32, fp);
            fwrite(val_text(&mv->val), 1, (size_t)(n - 1), fp);
            fputc(0, fp);
            break;
        }
        case VAL_NUM: {
            double d = mv->val.num;
            head[11] = 'N' | 0x80;
            int dec = mv->val.ndec > 0 ? mv->val.ndec : 0;
            head[16] = (unsigned char)((mv->val.nwidth > 0 ? mv->val.nwidth : 10) + (dec ? dec + 1 : 0));
            head[17] = (unsigned char)dec;
            fwrite(head, 1, 32, fp);
            fwrite(&d, 1, 8, fp);
            break;
        }
        case VAL_DATE: {
            double d = (double)mv->val.date;
            head[11] = 'D' | 0x80;
            fwrite(head, 1, 32, fp);
            fwrite(&d, 1, 8, fp);
            break;
        }
        case VAL_LOGIC: {
            head[11] = 'L' | 0x80;
            head[16] = 1;
            fwrite(head, 1, 32, fp);
            fputc(mv->val.logic ? 1 : 0, fp);
            break;
        }
        default: break;
        }
    }
    fputc(0x1A, fp);
    fclose(fp);
}

/* RESTORE FROM <file> [ADDITIVE]: the variables of a .MEM, as PRIVATEs of
 * this level; without ADDITIVE every memory variable goes first */
static void h_restore(dbf_t *db, lexer_t *l) {
    char fname[320] = "";
    int additive = 0;
    FILE *fp;
    (void)db;
    lex_next(l); /* skip RESTORE */
    if (cmd_kw(l, "SCREEN")) {   /* RESTORE SCREEN [FROM e]: RESTSCREEN() of the whole screen */
        lex_next(l);
        if (cmd_kw(l, "FROM")) {
            char rest[320], expr[400];
            value_t v;
            lex_next(l);
            lex_get_remaining(l, rest, sizeof(rest));
            snprintf(expr, sizeof(expr), "RESTSCREEN(0, 0, MAXROW(), MAXCOL(), %s)", rest);
            if (ast_eval_dynamic(expr, &expr_ctx, &v) != 0) report_expr_error();
        } else {
            screen_restore();
        }
        return;
    }
    if (cmd_kw(l, "ADDITIVE")) { additive = 1; lex_next(l); }   /* RL: RESTORE ADDITIVE FROM &mem_file */
    if (!cmd_kw(l, "FROM")) { prog_error(ERR_SYNTAX, "RESTORE: FROM <file> expected"); return; }
    {
        const char *p;
        char rest[320];
        lex_next(l);
        lex_get_remaining(l, rest, sizeof(rest));
        p = rest;
        if (cmd_name_arg(&p, fname, sizeof(fname)) != 0) return;
        p = skip_ws(p);
        if (str_imatch(p, "ADDITIVE")) additive = 1;
    }
    mem_file_name(fname, sizeof(fname), fname);
    fp = xb_fopen(fname, "rb");
    if (!fp) { file_not_found(fname); return; }
    if (!additive) memvar_clear(&memvar_store);
    for (;;) {
        unsigned char head[32];
        char name[MEMVAR_NAMELEN];
        value_t v;
        int type;
        if (fread(head, 1, 32, fp) != 32 || head[0] == 0x1A) break;
        memcpy(name, head, 10);
        name[10] = '\0';
        str_upper(name);
        type = head[11] & 0x7F;
        if (type == 'C') {
            int32_t n = head[16] + 256 * head[17];
            char *buf = n > 0 ? malloc((size_t)n) : NULL;
            if (!buf || fread(buf, 1, (size_t)n, fp) != (size_t)n) { free(buf); break; }
            v = val_strn(buf, n > 0 && buf[n - 1] == '\0' ? n - 1 : n);
            free(buf);
        } else if (type == 'N') {
            double d;
            int dec = head[17] < 16 ? head[17] : 0, width = head[16] - (dec ? dec + 1 : 0);
            if (fread(&d, 1, 8, fp) != 8) break;
            v = val_num_dec(d, dec, width > 10 ? width : 0);   /* its decimals kept: 12.345 * 2 is 24.690 */
        } else if (type == 'D') {
            double d;
            if (fread(&d, 1, 8, fp) != 8) break;
            v = val_date((int32_t)d);
        } else if (type == 'L') {
            int c = fgetc(fp);
            if (c == EOF) break;
            v = val_logic(c != 0);
        } else break;
        {
            /* the file holds ten characters of a name, which is all Clipper
             * keeps apart; a variable of ours whose first ten match (RL's
             * frm_pagehdr, frm_colcount) is the one restored */
            int j, found = 0;
            for (j = 0; j < MEMVAR_SLOTS; j++) {
                if (memvar_store.vars[j].used && strncasecmp(memvar_store.vars[j].name, name, 10) == 0 &&
                    (strlen(name) < 10 ? str_icmp(memvar_store.vars[j].name, name) == 0 : 1)) {
                    memvar_set(&memvar_store, memvar_store.vars[j].name, &v);
                    found = 1;
                    break;
                }
            }
            if (!found) memvar_set(&memvar_store, name, &v);
        }
    }
    fclose(fp);
}

/* ---- TYPE <filename> ---- */
/* TYPE <file> [TO PRINT[ER]] [TO FILE <file>]: the file through the
 * console stream (so SET ALTERNATE and SET CONSOLE have it, and TO PRINT
 * sends it to the printer as well), on a line of its own, to its ^Z,
 * without its carriage returns; Clipper's TO FILE copies it there too.
 * A file not there is error 1, as dBASE III has it (it was a line
 * printed, and TO PRINT was taken for part of the name). */
static void cmd_type(const char *arg) {
    char filename[64], outname[64] = "", buf[1024];
    const char *p = skip_ws(arg);
    int i = 0, to_print = 0;
    size_t n;
    FILE *f, *out = NULL;
    while (*p && !isspace((unsigned char)*p) && i < (int)sizeof(filename) - 1) filename[i++] = *p++;
    filename[i] = '\0';
    for (p = skip_ws(p); str_imatch(p, "TO"); p = skip_ws(p)) {
        p = skip_ws(p + 2);
        if (str_imatch(p, "PRINTER")) { to_print = 1; p += 7; }
        else if (str_imatch(p, "PRINT")) { to_print = 1; p += 5; }
        else if (str_imatch(p, "FILE")) {
            p = skip_ws(p + 4);
            for (i = 0; *p && !isspace((unsigned char)*p) && i < (int)sizeof(outname) - 1; ) outname[i++] = *p++;
            outname[i] = '\0';
        } else break;
    }
    if (!filename[0] || *p) {
        prog_error(ERR_SYNTAX, "Syntax error");
        return;
    }
    path_normalize(filename);
    existing_case(filename);
    if (!(f = xb_fopen(filename, "rb"))) {
        file_not_found(filename);
        return;
    }
    if (outname[0]) {
        if (!has_extension(outname)) strncat(outname, ".txt", sizeof(outname) - strlen(outname) - 1);
        path_normalize(outname);
        out = xb_fopen(outname, "wb");
    }
    stream_to_printer = to_print;
    cmd_output("\n");
    while ((n = fread(buf, 1, sizeof(buf) - 1, f)) > 0) {
        char *z = memchr(buf, 0x1A, n), *r, *w;
        if (z) n = (size_t)(z - buf);
        buf[n] = '\0';
        for (r = w = buf; r < buf + n; r++) if (*r != '\r' && *r != '\0') *w++ = *r;
        *w = '\0';
        cmd_output(buf);
        if (out) fputs(buf, out);
        if (z) break;
    }
    stream_to_printer = 0;
    fclose(f);
    if (out) fclose(out);
}

static void h_type(dbf_t *db, lexer_t *l) {
    char arg[256];
    (void)db;
    lex_next(l);
    lex_get_remaining(l, arg, sizeof(arg));
    cmd_type(arg);
}

/* ---- BLANK ---- */
static void cmd_blank(dbf_t *db) {
    int i;
    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    if (db->current_record == 0) {
        printf("No current record.\n");
        return;
    }
    for (i = 0; i < db->field_count; i++) {
        char buf[256];
        int len = db->fields[i].length;
        switch (db->fields[i].type) {
        case 'L':
            dbf_set_field_raw(db, i, "F");
            break;
        default:
            memset(buf, ' ', len);
            buf[len] = '\0';
            dbf_set_field_raw(db, i, buf);
            break;
        }
    }
    dbf_flush_record(db);
}

static void h_blank(dbf_t *db, lexer_t *l) {
    (void)l;
    cmd_blank(db);
}

/* ---- TOTAL, JOIN, UPDATE ---- */

/* Scan text up to the first of the keywords (a word at a token boundary,
 * outside quotes and parentheses); copy it, trimmed, to out and return a
 * pointer to the keyword, or to the end of text. */
static const char *take_until_kw(const char *text, const char *const *kws,
                                 char *out, int size) {
    const char *p = text;
    int depth = 0;
    char q = 0;
    int n;

    while (*p) {
        if (q) { if (*p == q) q = 0; p++; continue; }
        if (*p == '"' || *p == '\'' || *p == '[') { q = (*p == '[') ? ']' : *p; p++; continue; }
        if (*p == '(') depth++;
        else if (*p == ')' && depth > 0) depth--;
        else if (depth == 0 && (p == text || p[-1] == ' ' || p[-1] == '\t')) {
            int k;
            for (k = 0; kws[k]; k++) {
                if (str_imatch(p, kws[k])) goto found;
            }
        }
        p++;
    }
found:
    n = (int)(p - text);
    if (n >= size) n = size - 1;
    memcpy(out, text, n);
    out[n] = '\0';
    trim_right(out);
    {
        const char *s = skip_ws(out);
        if (s != out) memmove(out, s, strlen(s) + 1);
    }
    return p;
}

/* Create filename with these fields (a .DBF extension if none) and open
 * it in dest.  Returns 0, or -1 having reported the error. */
static int create_and_open(dbf_t *dest, char *filename, dbf_field_t *fields, int nfields) {
    uint16_t off = 0;
    int f;

    if (!has_extension(filename))
        strcat(filename, ".DBF");
    for (f = 0; f < nfields; f++) {
        fields[f].offset = off;
        off += fields[f].length;
    }
    if (create_table_asked(filename, fields, nfields) < 0) {
        return -1;
    }
    dbf_init(dest);
    if (dbf_open(dest, filename) < 0) {
        prog_error_fmt(ERR_CANNOT_OPEN, "Error opening %s", filename);
        return -1;
    }
    return 0;
}

/* TOTAL ON <key> TO <file> [FIELDS <numeric fields>] [scope] [FOR] [WHILE]:
 * one record per run of consecutive records with the same key -- the run's
 * first record, its numeric fields (or the FIELDS listed) summed over the
 * run.  The file should be sorted or indexed on the key, as in dBASE: a
 * key that comes back after another starts a new record.  Memo fields are
 * left out of the new file. */
typedef struct {
    ast_node_t *key_ast;
    char key_expr[256];
    char cur_key[256];
    int have_group;
    dbf_t *dest;
    int nfields;                 /* dest fields */
    int src_of[DBF_MAX_FIELDS];  /* dest field -> source field */
    int summed[DBF_MAX_FIELDS];  /* dest field is totalled */
    double sum[DBF_MAX_FIELDS];
    char *first;                 /* the run's first record (a Clipper table's may pass 4,000 bytes) */
    int first_cap;
    int generated;
} total_ctx_t;

static total_ctx_t total_ctx;    /* large: off the guest stack */

static void total_flush(dbf_t *db, total_ctx_t *t) {
    char *raw;
    char num[64];
    int f;

    if (!t->have_group) return;
    raw = malloc((size_t)db->record_size + 1);   /* a field of it, however wide */
    if (!raw) return;
    dbf_append_blank(t->dest);
    for (f = 0; f < t->nfields; f++) {
        const dbf_field_t *sf = &db->fields[t->src_of[f]];
        if (t->summed[f]) {
            snprintf(num, sizeof(num), "%.*f", sf->decimals, t->sum[f]);
            field_format_numeric(raw, sf->length, sf->decimals, num);
        } else {
            memcpy(raw, t->first + 1 + sf->offset, sf->length);
            raw[sf->length] = '\0';
        }
        dbf_set_field_raw(t->dest, f, raw);
    }
    free(raw);
    dbf_flush_record(t->dest);
    t->generated++;
}

static int total_cb(dbf_t *db, uint32_t recno, void *userdata) {
    total_ctx_t *t = userdata;
    value_t kv;
    char key[256];
    char raw[256];
    int f;
    (void)recno;

    if (t->key_ast ? ast_eval(t->key_ast, &expr_ctx, &kv) != 0
                   : ast_eval_dynamic(t->key_expr, &expr_ctx, &kv) != 0) {
        report_expr_error();
        return REC_ERROR;
    }
    val_to_string(&kv, key, sizeof(key));

    if (!t->have_group || strcmp(key, t->cur_key) != 0) {
        total_flush(db, t);
        str_copy(t->cur_key, key, sizeof(t->cur_key));
        if (t->first_cap < (int)db->record_size) {
            char *nb = realloc(t->first, db->record_size);
            if (!nb) return REC_ERROR;
            t->first = nb;
            t->first_cap = (int)db->record_size;
        }
        memcpy(t->first, db->record_buf, db->record_size);
        for (f = 0; f < t->nfields; f++) t->sum[f] = 0.0;
        t->have_group = 1;
    }
    for (f = 0; f < t->nfields; f++) {
        if (!t->summed[f]) continue;
        dbf_get_field_raw(db, t->src_of[f], raw, sizeof(raw));
        t->sum[f] += field_number(raw);
    }
    return REC_CONTINUE;
}

static void cmd_total(dbf_t *db, const char *arg) {
    static const char *const to_kw[] = { "TO", NULL };
    total_ctx_t *t = &total_ctx;
    char filename[64];
    const char *p;
    int listed[DBF_MAX_FIELDS];
    int nlisted = 0;
    dbf_t dest;
    dbf_field_t dest_fields[DBF_MAX_FIELDS];
    clause_t c;
    lexer_t l;
    int count, f, k;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    {   /* the record buffer kept from run to run */
        char *first = t->first;
        int cap = t->first_cap;
        memset(t, 0, sizeof(*t));
        t->first = first;
        t->first_cap = cap;
    }

    p = take_until_kw(arg, to_kw, t->key_expr, sizeof(t->key_expr));
    if (t->key_expr[0] == '\0' || !str_imatch(p, "TO")) {
        cmd_syntax("TOTAL ON <key> TO <filename> [FIELDS <list>] [scope] [FOR <cond>] [WHILE <cond>]");
        return;
    }
    p = parse_filename_raw(skip_ws(p + 2), filename, sizeof(filename));
    if (filename[0] == '\0') {
        cmd_syntax("TOTAL ON <key> TO <filename> [FIELDS <list>] [scope] [FOR <cond>] [WHILE <cond>]");
        return;
    }
    p = skip_ws(p);
    if (str_imatch(p, "FIELDS")) {
        nlisted = parse_field_list(db, skip_ws(p + 6), listed, DBF_MAX_FIELDS, &p);
        if (nlisted < 0) return;
        for (k = 0; k < nlisted; k++) {
            char ty = db->fields[listed[k]].type;
            if (ty != 'N' && ty != 'F') {
                prog_error_fmt(ERR_SYNTAX, "Not a numeric field: %s", db->fields[listed[k]].name);
                return;
            }
        }
    }

    /* The new file: every field but memos; numeric ones (or those listed) totalled */
    for (f = 0; f < db->field_count; f++) {
        char ty = db->fields[f].type;
        int sum = 0;
        if (ty == 'M' || !dbf_field_shown(db, f)) continue;   /* SET FIELDS's alone */
        if (nlisted == 0) sum = (ty == 'N' || ty == 'F');
        else for (k = 0; k < nlisted; k++) if (listed[k] == f) sum = 1;
        dest_fields[t->nfields] = db->fields[f];
        t->src_of[t->nfields] = f;
        t->summed[t->nfields] = sum;
        t->nfields++;
    }

    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;
    lexer_init_ext(&l, p, expr_ctx.vars);
    if (parse_clauses(&l, &c) < 0) return;

    if (!strchr(t->key_expr, '&')) {
        const char *error;
        t->key_ast = ast_compile(t->key_expr, expr_ctx.vars, &error);
    }
    if (create_and_open(&dest, filename, dest_fields, t->nfields) < 0) {
        if (t->key_ast) ast_free(t->key_ast);
        return;
    }
    t->dest = &dest;

    count = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET, total_cb, t);
    if (count >= 0) total_flush(db, t);
    dbf_close(&dest);
    if (t->key_ast) ast_free(t->key_ast);
    if (count >= 0 && talk_dbase()) {
        talk_line("%7d Record(s) totalled", count);   /* dBASE's words, both */
        talk_line("%7d Records generated", t->generated);
    }
}

/* JOIN WITH <alias> TO <file> FOR <cond> [FIELDS <list>]: a record in the
 * new file for every pair -- a record of this work area and one of the
 * other -- for which the condition holds.  Without FIELDS, this area's
 * fields and then the other's whose names are new; a FIELDS entry is a
 * name in this area or <alias>-><name>.  Memo fields are not joined. */
typedef struct {
    dbf_t *other;
    ast_node_t *for_ast;
    char for_expr[256];
    dbf_t *dest;
    int nfields;
    int from_other[DBF_MAX_FIELDS];
    int src_of[DBF_MAX_FIELDS];
    int generated;
} join_ctx_t;

static int join_cb(dbf_t *db, uint32_t recno, void *userdata) {
    join_ctx_t *j = userdata;
    dbf_t *o = j->other;
    char raw[256];
    uint32_t r;
    int f;
    (void)recno;

    for (r = 1; r <= o->record_count; r++) {
        value_t cond;
        dbf_read_record(o, r);
        if (skip_deleted(o->record_buf)) continue;
        if (j->for_ast ? ast_eval(j->for_ast, &expr_ctx, &cond) != 0
                       : ast_eval_dynamic(j->for_expr, &expr_ctx, &cond) != 0) {
            report_expr_error();
            return REC_ERROR;
        }
        if (cond.type != VAL_LOGIC || !cond.logic) continue;
        dbf_append_blank(j->dest);
        for (f = 0; f < j->nfields; f++) {
            dbf_copy_field(j->from_other[f] ? o : db, j->src_of[f], j->dest, f);
        }
        dbf_flush_record(j->dest);
        j->generated++;
    }
    return REC_CONTINUE;
}

/* Add one JOIN field: from this area's db or the other's.  0, or -1 reported. */
static int join_add_field(join_ctx_t *j, dbf_field_t *fields, dbf_t *src, int from_other, int fi) {
    int k;
    if (src->fields[fi].type == 'M') return 0;
    for (k = 0; k < j->nfields; k++) {
        if (str_icmp(fields[k].name, src->fields[fi].name) == 0) {
            prog_error_fmt(ERR_SYNTAX, "Duplicate field name: %s", src->fields[fi].name);
            return -1;
        }
    }
    if (j->nfields >= DBF_MAX_FIELDS) {
        prog_error(ERR_SYNTAX, "Too many fields");
        return -1;
    }
    fields[j->nfields] = src->fields[fi];
    j->from_other[j->nfields] = from_other;
    j->src_of[j->nfields] = fi;
    j->nfields++;
    return 0;
}

static void cmd_join(dbf_t *db, const char *arg) {
    static const char *const kws[] = { "TO", "FOR", "FIELDS", NULL };
    join_ctx_t j;
    char alias[64], filename[64], fields_txt[512];
    const char *p, *rest;
    int oi, f;
    work_area_t *owa;
    dbf_field_t dest_fields[DBF_MAX_FIELDS];
    dbf_t dest;
    uint32_t o_saved;
    clause_t c;
    int count;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    memset(&j, 0, sizeof(j));
    fields_txt[0] = '\0';
    filename[0] = '\0';

    p = take_until_kw(arg, kws, alias, sizeof(alias));
    oi = alias[0] ? area_resolve_alias(alias) : -1;
    if (oi < 0 || oi == area_get_current_idx() || !dbf_is_open(&area_get(oi)->db)) {
        prog_error(ERR_ALIAS_NOT_FOUND, "JOIN WITH: no database open under that alias");
        return;
    }
    owa = area_get(oi);
    j.other = &owa->db;

    while (*p) {
        if (str_imatch(p, "TO")) {
            p = parse_filename_raw(skip_ws(p + 2), filename, sizeof(filename));
            p = skip_ws(p);
        } else if (str_imatch(p, "FOR")) {
            p = take_until_kw(skip_ws(p + 3), kws + 2, j.for_expr, sizeof(j.for_expr));
        } else if (str_imatch(p, "FIELDS")) {
            static const char *const fk[] = { "TO", "FOR", NULL };
            p = take_until_kw(skip_ws(p + 6), fk, fields_txt, sizeof(fields_txt));
        } else {
            break;
        }
    }
    if (filename[0] == '\0' || j.for_expr[0] == '\0' || *skip_ws(p)) {
        cmd_syntax("JOIN WITH <alias> TO <filename> FOR <cond> [FIELDS <list>]");
        return;
    }

    if (fields_txt[0] == '\0') {
        for (f = 0; f < db->field_count; f++)
            if (join_add_field(&j, dest_fields, db, 0, f) < 0) return;
        for (f = 0; f < j.other->field_count; f++) {
            if (j.other->fields[f].type == 'M' || dbf_find_field(db, j.other->fields[f].name) >= 0)
                continue;
            if (j.nfields >= DBF_MAX_FIELDS) break;
            if (join_add_field(&j, dest_fields, j.other, 1, f) < 0) return;
        }
    } else {
        rest = fields_txt;
        while (*(rest = skip_ws(rest))) {
            char item[128];
            const char *arrow;
            dbf_t *src = db;
            int from_other = 0, fi, n = 0;

            while (rest[n] && rest[n] != ',') n++;
            if (n >= (int)sizeof(item)) n = (int)sizeof(item) - 1;
            memcpy(item, rest, n);
            item[n] = '\0';
            trim_right(item);
            rest += n;
            if (*rest == ',') rest++;

            arrow = strstr(item, "->");
            if (arrow) {
                char a[64];
                int an = (int)(arrow - item);
                int ai;
                if (an >= (int)sizeof(a)) an = (int)sizeof(a) - 1;
                memcpy(a, item, an);
                a[an] = '\0';
                trim_right(a);
                ai = area_resolve_alias(a);
                if (ai == oi) { src = j.other; from_other = 1; }
                else if (ai != area_get_current_idx()) {
                    prog_error_fmt(ERR_ALIAS_NOT_FOUND, "JOIN FIELDS: %s is neither file", a);
                    return;
                }
                memmove(item, skip_ws(arrow + 2), strlen(skip_ws(arrow + 2)) + 1);
            }
            fi = dbf_find_field(src, item);
            if (fi < 0) {
                prog_error_fmt(ERR_SYNTAX, "Field not found: %s", item);
                return;
            }
            if (join_add_field(&j, dest_fields, src, from_other, fi) < 0) return;
        }
    }
    if (j.nfields == 0) {
        prog_error(ERR_SYNTAX, "JOIN: no fields to write");
        return;
    }

    if (!strchr(j.for_expr, '&')) {
        const char *error;
        j.for_ast = ast_compile(j.for_expr, expr_ctx.vars, &error);
    }
    if (create_and_open(&dest, filename, dest_fields, j.nfields) < 0) {
        if (j.for_ast) ast_free(j.for_ast);
        return;
    }
    j.dest = &dest;

    o_saved = j.other->current_record;
    clause_init(&c);
    c.scope.type = SCOPE_ALL_DEFAULT;
    count = process_records(db, &c, PROC_USE_FILTER | PROC_SKIP_DELETED_SET, join_cb, &j);
    dbf_close(&dest);
    if (j.for_ast) ast_free(j.for_ast);
    if (o_saved >= 1 && o_saved <= j.other->record_count)
        dbf_read_record(j.other, o_saved);
    if (count >= 0 && talk_dbase()) talk_records(j.generated, "joined");
}

/* The key fields of two records, compared: <0, 0, >0 */
static int update_key_cmp(dbf_t *a, int fa, dbf_t *b, int fb) {
    char ra[256], rb[256];
    dbf_get_field_raw(a, fa, ra, sizeof ra);
    dbf_get_field_raw(b, fb, rb, sizeof rb);
    if (a->fields[fa].type == 'N' || a->fields[fa].type == 'F') {
        double x = field_number(ra), y = field_number(rb);
        return x < y ? -1 : x > y;
    }
    trim_right(ra);
    trim_right(rb);
    return strcmp(ra, rb);
}

/* UPDATE ON <key field> FROM <alias> REPLACE <field> WITH <expr> [, ...]
 * [RANDOM]: each record of the other work area, from its top in its order,
 * gives its REPLACEs to the record here with its key, evaluated with that
 * record of the other area current (so <alias>-><field> reads it); several
 * with one key update one record in turn, so REPLACE QTY WITH QTY + B->QTY
 * adds them up.  Without RANDOM the two are merged, as dBASE III and
 * Clipper do it: both files in the key's order (this one indexed on it, or
 * sorted), this one walked forward to each key, and a key it has passed
 * finds nothing.  With RANDOM the key is sought in this file's index (it
 * was searched for, in record order: a FROM file out of order updated what
 * dBASE III leaves alone).  The other area is left at its end, this one on
 * the last record updated. */
static void cmd_update(dbf_t *db, const char *arg) {
    static const char *const kws[] = { "FROM", "REPLACE", "RANDOM", NULL };
    char key[DBF_MAX_FIELD_NAME + 8], alias[64];
    const char *p;
    int oi, kt, ks;
    dbf_t *src;
    work_area_t *owa;
    replace_pair_t pairs[MAX_REPLACE_PAIRS];
    int npairs = 0;
    uint32_t r, t;
    int updated = 0;
    index_t *sidx;

    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return;
    }
    p = take_until_kw(arg, kws, key, sizeof(key));
    if (!str_imatch(p, "FROM")) goto syntax;
    p = take_until_kw(skip_ws(p + 4), kws, alias, sizeof(alias));
    if (!str_imatch(p, "REPLACE")) goto syntax;
    p = skip_ws(p + 7);

    kt = dbf_find_field(db, key);
    oi = alias[0] ? area_resolve_alias(alias) : -1;
    if (oi < 0 || oi == area_get_current_idx() || !dbf_is_open(&area_get(oi)->db)) {
        prog_error(ERR_ALIAS_NOT_FOUND, "UPDATE FROM: no database open under that alias");
        return;
    }
    owa = area_get(oi);
    src = &owa->db;
    ks = dbf_find_field(src, key);
    if (kt < 0 || ks < 0) {
        prog_error_fmt(ERR_SYNTAX, "UPDATE ON: %s must be a field of both files", key);
        return;
    }

    if (parse_replace_pairs(db, p, "RANDOM", pairs, &npairs) != 0) goto done;
    if (npairs == 0) goto syntax;

    {
        replace_ctx_t rctx = { pairs, npairs };
        index_t *tidx = controlling_index();
        uint32_t last = 0;
        int random = 0;
        {   /* RANDOM, the last word */
            size_t n = strlen(p);
            while (n > 0 && isspace((unsigned char)p[n - 1])) n--;
            random = n > 6 && isspace((unsigned char)p[n - 7]) && strncasecmp(p + n - 6, "RANDOM", 6) == 0;
        }
        if (random && !(tidx = seek_index(db))) goto done;
        sidx = (owa->order > 0 && owa->order <= owa->num_indexes)
               ? &owa->indexes[owa->order - 1] : NULL;
        if (sidx) index_top(sidx);
        t = 0;   /* the merge's record here: 0 before the first */
        if (!random) {
            if (tidx) index_top(tidx);
            t = tidx ? index_current_recno(tidx) : (db->record_count ? 1 : 0);
        }

        for (r = 1; r <= src->record_count; r++) {
            uint32_t srec = r;
            int c = 1;
            if (sidx) {
                if (r > 1 && index_next(sidx) < 0) break;
                srec = index_current_recno(sidx);
                if (srec == 0) break;
            }
            dbf_read_record(src, srec);
            if (skip_deleted(src->record_buf)) continue;

            if (random) {
                value_t kv;
                dbf_t *saved = expr_ctx.db;
                expr_ctx.db = src;
                if (ast_eval_dynamic(key, &expr_ctx, &kv) != 0) { expr_ctx.db = saved; report_expr_error(); goto done; }
                expr_ctx.db = saved;
                seek_value(db, tidx, &kv, 0, 0);
                if (!expr_ctx.found) continue;
                t = db->current_record;
            } else {
                for (; t > 0 && t <= db->record_count; ) {
                    dbf_read_record(db, t);
                    if (!skip_deleted(db->record_buf) && (c = update_key_cmp(db, kt, src, ks)) >= 0) break;
                    if (tidx) t = index_next(tidx) < 0 ? 0 : index_current_recno(tidx);
                    else t = t < db->record_count ? t + 1 : 0;
                }
                if (t == 0 || t > db->record_count) break;   /* this file at its end */
                if (c != 0) continue;
            }
            if (replace_cb(db, t, &rctx) == REC_ERROR) goto done;
            last = t;
            updated++;
        }
        dbf_move_eof(src);   /* the other area at its end */
        if (oi >= 0) area_get(oi)->eof_flag = 1;
        if (last) { dbf_read_record(db, last); expr_ctx.eof_flag = 0; }
        if (talk_dbase()) talk_records(updated, "updated");
    }
    goto done;

syntax:
    cmd_syntax("UPDATE ON <key field> FROM <alias> REPLACE <field> WITH <expr> [, ...] [RANDOM]");
done:
    for (int i = 0; i < npairs; i++)
        if (pairs[i].ast) ast_free(pairs[i].ast);
}

static void h_total(dbf_t *db, lexer_t *l) {
    char arg[512];
    lex_next(l);
    if (!cmd_kw(l, "ON")) { cmd_syntax("TOTAL ON <key> TO <filename> [FIELDS <list>] [scope] [FOR <cond>] [WHILE <cond>]"); return; }
    lex_next(l);
    lex_get_remaining(l, arg, sizeof(arg));
    cmd_total(db, arg);
}
static void h_join(dbf_t *db, lexer_t *l) {
    char arg[512];
    lex_next(l);
    if (!cmd_kw(l, "WITH")) { cmd_syntax("JOIN WITH <alias> TO <filename> FOR <cond> [FIELDS <list>]"); return; }
    lex_next(l);
    lex_get_remaining(l, arg, sizeof(arg));
    cmd_join(db, arg);
}
static void h_update(dbf_t *db, lexer_t *l) {
    char arg[512];
    lex_next(l);
    if (!cmd_kw(l, "ON")) { cmd_syntax("UPDATE ON <key field> FROM <alias> REPLACE <field> WITH <expr> [, ...] [RANDOM]"); return; }
    lex_next(l);
    lex_get_remaining(l, arg, sizeof(arg));
    cmd_update(db, arg);
}
/* MEMVAR / FIELD name, ...: Clipper's compile-time declarations; nothing
 * to do when the program runs */
static void h_declaration(dbf_t *db, lexer_t *l) { (void)db; (void)l; }

/* QUIT and EXIT are handled directly in cmd_execute() because they
   must return 1 to signal the interpreter to exit.  They are NOT in
   the dispatch table. */
static void h_stub(dbf_t *db, lexer_t *l) { (void)db; (void)l; printf("Command not implemented.\n"); }

static void h_browse(dbf_t *db, lexer_t *l) {
    char arg[256];
    lex_next(l);
    lex_get_remaining(l, arg, sizeof(arg));
    cmd_browse(db, arg);
}
static void h_edit(dbf_t *db, lexer_t *l) {
    char arg[256];
    lex_next(l);
    lex_get_remaining(l, arg, sizeof(arg));
    cmd_edit(db, arg);
}

/* ---- Public wrappers for browse.c ---- */
index_t *cmd_controlling_index(void)    { return controlling_index(); }
int cmd_skip_deleted(const char *buf)   { return skip_deleted(buf); }
int cmd_check_filter(dbf_t *db)         { return check_filter(db); }
void cmd_follow_relations(void)         { follow_relations(); }
int cmd_field_display_width(dbf_t *db, int f) { return field_display_width(db, f); }
void cmd_indexes_capture_keys(dbf_t *db, char keys[][MAX_INDEX_KEY+1])  { indexes_capture_keys(db, keys); }
int cmd_indexes_update_current(dbf_t *db, char keys[][MAX_INDEX_KEY+1]) { return indexes_update_current(db, keys); }
void cmd_indexes_insert_current(dbf_t *db) { indexes_insert_current(db); indexes_flush_all(); }
void cmd_ctx_setup(void)                { ctx_setup(); }

/* ---- Commands for compiled code (xbc/): what the handlers do, without
 * the dispatch and the re-parsing of the line ---- */
void cmd_api_select(const char *arg)    { ctx_setup(); cmd_select(arg); }
void cmd_api_skip(const char *arg)      { ctx_setup(); cmd_skip(cur_db(), arg); follow_relations(); }
void cmd_api_go(const char *arg)        { ctx_setup(); cmd_go(cur_db(), arg); follow_relations(); }
void cmd_api_append_blank(void)         { ctx_setup(); cmd_append_blank(cur_db()); }

/* DBSETFILTER(block, [text]): the block is the condition, the text only
 * what DBFILTER() reports */
void cmd_api_set_filter(struct block_s *blk, const char *text) {
    work_area_t *wa = cur_wa();
    clear_filter(wa);
    wa->filter_block = blk;
    str_copy(wa->filter_cond, text ? text : "", sizeof(wa->filter_cond));
}

/* DBSETRELAT(area, block, [text]) into area index `target` */
/* DBSETRELATION(): one more, as SET RELATION ... ADDITIVE */
void cmd_api_set_relation(int target, struct block_s *blk, const char *text) {
    work_area_t *wa = cur_wa();
    area_relation_t *rel;
    if (wa->nrel >= MAX_RELATIONS) {
        prog_error_detail("DBFNTX", 31, 1027, "Limit exceeded", "", 0, 0, 0);
        prog_error(ERR_TOO_MANY_INDEXES, "Limit exceeded");
        return;
    }
    rel = &wa->rel[wa->nrel++];
    rel->block = blk;
    str_copy(rel->expr, text ? text : "", sizeof(rel->expr));
    rel->target = target;
}

int cmd_api_seek_ready(void) {
    ctx_setup();
    return seek_index(cur_db()) != NULL;
}

void cmd_api_seek_value(const value_t *val) {
    cmd_api_seek_value_soft(val, set_opts.softseek);
}

/* DBSEEK(value, lSoftSeek): its own soft seek, SET SOFTSEEK's without
 * one; a function, so TALK's "No find." is not said */
void cmd_api_seek_value_soft(const value_t *val, int soft) {
    index_t *idx = controlling_index();
    if (idx)
        seek_value(cur_db(), idx, val, soft, 0);
}

/* REPLACE f1 WITH e1 [, ...] on the current record (no scope, FOR or
 * WHILE): NULL when there is nothing to do -- no database (reported), a
 * field that is not there (reported), no current record, or a record SET
 * DELETED / SET FILTER hide -- as cmd_replace decides before it evaluates
 * anything.  Then each value in turn, and end (or abort, after a failed
 * expression, which leaves what was stored, as the interpreter does). */
cmd_replace_state_t *cmd_api_replace_begin(const char *const *fields, int nfields) {
    dbf_t *db;
    replace_state_t *st;
    int i;

    ctx_setup();
    db = cur_db();
    if (!dbf_is_open(db)) {
        prog_error(ERR_NO_DATABASE, "No database in use");
        return NULL;
    }
    if (nfields > MAX_REPLACE_PAIRS) {
        prog_error(ERR_SYNTAX, "Too many REPLACE fields");
        return NULL;
    }
    st = malloc(sizeof(*st));
    if (!st)
        return NULL;
    for (i = 0; i < nfields; i++) {
        char field_name[DBF_MAX_FIELD_NAME];
        str_copy(field_name, fields[i], sizeof(field_name));
        str_upper(field_name);
        st->field_idx[i] = dbf_find_field(db, field_name);
        if (st->field_idx[i] < 0) {
            prog_error_fmt(ERR_SYNTAX, "Field not found: %s", field_name);
            free(st);
            return NULL;
        }
    }
    st->nfields = nfields;
    if (db->current_record == 0 || db->current_record > db->record_count) {
        free(st);
        return NULL;
    }
    dbf_read_record(db, db->current_record);
    if (skip_deleted(db->record_buf) || !check_filter(db)) {
        free(st);
        return NULL;
    }
    replace_begin(db, st);
    return st;
}

void cmd_api_replace_set(cmd_replace_state_t *st, int i, const value_t *val) {
    if (!replace_type_ok(cur_db(), st->field_idx[i], val)) return;
    replace_set(cur_db(), st, st->field_idx[i], val);
}

void cmd_api_replace_end(cmd_replace_state_t *st) {
    replace_finish(cur_db(), st);
    free(st);
}

void cmd_api_replace_abort(cmd_replace_state_t *st) {
    free(st);
}

/* alias->field := value (alias NULL: the current work area): the current
 * record's field, through the REPLACE steps so the indexes keep up. */
/* only_changed: nothing is written when the field already holds what the
 * value formats to -- a GET accepted as it stood leaves the record (and
 * its last-update date) alone, as dBASE's READ does */
static int field_assign(const char *alias, const char *field, const value_t *val, int only_changed) {
    int saved, area, fi;
    dbf_t *db;
    replace_state_t st;
    char name[DBF_MAX_FIELD_NAME];

    ctx_setup();
    saved = area_get_current_idx();
    area = alias ? area_resolve_alias(alias) : saved;
    if (area < 0)
        return -1;
    area_set_current_idx(area);
    db = cur_db();
    str_copy(name, field, sizeof(name));
    str_upper(name);
    fi = dbf_is_open(db) ? dbf_find_field(db, name) : -1;
    if (fi < 0 || db->current_record == 0 || db->current_record > db->record_count) {
        area_set_current_idx(saved);
        return -1;
    }
    if (!only_changed && !replace_type_ok(db, fi, val)) {   /* FIELD->name := 5, FIELDPUT(2, "x"): stored converted */
        area_set_current_idx(saved);
        ctx_setup();
        return 0;   /* the error raised; nothing stored */
    }
    dbf_read_record(db, db->current_record);
    if (only_changed && db->fields[fi].type != 'M') {
        char before[256], after[256];
        int was_dirty = db->record_dirty, was_changed = db->data_changed;
        dbf_get_field_raw(db, fi, before, sizeof(before));
        replace_begin(db, &st);
        replace_set(db, &st, fi, val);
        dbf_get_field_raw(db, fi, after, sizeof(after));
        /* a blank number is zero: accepted as it stood it stays blank, as
         * dBASE leaves it (a type's empty weight under Teacher's Pet's
         * Quicksilver build) */
        if ((db->fields[fi].type == 'N' || db->fields[fi].type == 'F') &&
            before[strspn(before, " ")] == '\0' && val->type == VAL_NUM && val->num == 0)
            dbf_set_field_raw(db, fi, before);
        dbf_get_field_raw(db, fi, after, sizeof(after));
        if (strcmp(before, after) == 0) {
            db->record_dirty = was_dirty;
            db->data_changed = was_changed;
            area_set_current_idx(saved);
            ctx_setup();
            return 0;
        }
    } else {
        replace_begin(db, &st);
        replace_set(db, &st, fi, val);
    }
    replace_finish(db, &st);
    area_set_current_idx(saved);
    ctx_setup();
    return 0;
}

int cmd_api_field_assign(const char *alias, const char *field, const value_t *val) {
    return field_assign(alias, field, val, 0);
}

int cmd_api_field_assign_changed(const char *alias, const char *field, const value_t *val) {
    return field_assign(alias, field, val, 1);
}
int cmd_get_deleted(void)               { return set_opts.deleted; }

/* ---- DEFINE POPUP / DEFINE BAR ---- */
static void h_define(dbf_t *db, lexer_t *l) {
    (void)db;
    lex_next(l); /* skip DEFINE */
    if (cmd_kw(l, "POPUP")) {
        char name[32];
        int r1, c1, r2 = 0, c2 = 0;
        lex_next(l); /* skip POPUP */
        if (l->current.type != TOK_IDENT) {
            cmd_syntax("DEFINE POPUP <name> FROM r1,c1 [TO r2,c2]");
            return;
        }
        str_copy(name, l->current.text, sizeof(name));
        lex_next(l); /* skip name */
        if (!cmd_kw(l, "FROM")) {
            cmd_syntax("DEFINE POPUP <name> FROM r1,c1 [TO r2,c2]");
            return;
        }
        lex_next(l); /* skip FROM */
        /* Parse r1 */
        if (l->current.type != TOK_NUMBER) {
            printf("Expected row number after FROM.\n");
            return;
        }
        r1 = (int)l->current.num_val;
        lex_next(l); /* skip r1 */
        /* Expect comma */
        if (l->current.type == TOK_COMMA) lex_next(l);
        /* Parse c1 */
        if (l->current.type != TOK_NUMBER) {
            printf("Expected column number.\n");
            return;
        }
        c1 = (int)l->current.num_val;
        lex_next(l); /* skip c1 */
        /* Optional TO r2,c2 */
        if (cmd_kw(l, "TO")) {
            lex_next(l); /* skip TO */
            if (l->current.type != TOK_NUMBER) {
                printf("Expected row number after TO.\n");
                return;
            }
            r2 = (int)l->current.num_val;
            lex_next(l); /* skip r2 */
            if (l->current.type == TOK_COMMA) lex_next(l);
            if (l->current.type != TOK_NUMBER) {
                printf("Expected column number.\n");
                return;
            }
            c2 = (int)l->current.num_val;
        }
        menu_define_popup(name, r1, c1, r2, c2);
    } else if (cmd_kw(l, "BAR")) {
        int bar_num;
        char popup_name[32];
        char prompt[80] = "";
        char message[160] = "";
        char skip_expr[256] = "";
        lex_next(l); /* skip BAR */
        /* Parse bar number */
        if (l->current.type != TOK_NUMBER) {
            cmd_syntax("DEFINE BAR <n> OF <popup> PROMPT \"text\"");
            return;
        }
        bar_num = (int)l->current.num_val;
        lex_next(l); /* skip number */
        if (!cmd_kw(l, "OF")) {
            printf("Expected OF after bar number.\n");
            return;
        }
        lex_next(l); /* skip OF */
        if (l->current.type != TOK_IDENT) {
            printf("Expected popup name after OF.\n");
            return;
        }
        str_copy(popup_name, l->current.text, sizeof(popup_name));
        lex_next(l); /* skip popup name */
        if (!cmd_kw(l, "PROMPT")) {
            printf("Expected PROMPT keyword.\n");
            return;
        }
        lex_next(l); /* skip PROMPT */
        if (l->current.type == TOK_STRING) {
            str_copy(prompt, l->current.text, sizeof(prompt));
            lex_next(l);
        } else {
            /* Evaluate expression for prompt text */
            value_t pv;
            const char *ep = lex_src(l);
            if (ep && ast_eval_adv(cmd_get_expr_ctx(), &ep, &pv) == 0) {
                val_to_string(&pv, prompt, sizeof(prompt));
                trim_right(prompt);
                lexer_init_ext(l, ep, l->store);
            }
        }
        /* Optional MESSAGE */
        if (cmd_kw(l, "MESSAGE")) {
            lex_next(l); /* skip MESSAGE */
            if (l->current.type == TOK_STRING) {
                str_copy(message, l->current.text, sizeof(message));
                lex_next(l);
            }
        }
        /* Optional SKIP [FOR <expr>] */
        if (cmd_kw(l, "SKIP")) {
            lex_next(l); /* skip SKIP */
            if (cmd_kw(l, "FOR")) {
                lex_next(l); /* skip FOR */
                /* Remainder is the skip expression */
                lex_get_remaining(l, skip_expr, sizeof(skip_expr));
            } else {
                /* bare SKIP = always skip */
                str_copy(skip_expr, ".T.", sizeof(skip_expr));
            }
        }
        menu_define_bar(popup_name, bar_num, prompt, message, skip_expr);
    } else if (cmd_kw(l, "MENU")) {
        char name[32];
        lex_next(l); /* skip MENU */
        if (l->current.type != TOK_IDENT) {
            cmd_syntax("DEFINE MENU <name>");
            return;
        }
        str_copy(name, l->current.text, sizeof(name));
        menu_define_menu(name);
    } else if (cmd_kw(l, "PAD")) {
        char pad_name[32], menu_name[32];
        char prompt[80] = "";
        char message[160] = "";
        int row = -1, col = -1;
        lex_next(l); /* skip PAD */
        if (l->current.type != TOK_IDENT) {
            cmd_syntax("DEFINE PAD <name> OF <menu> PROMPT \"text\"");
            return;
        }
        str_copy(pad_name, l->current.text, sizeof(pad_name));
        lex_next(l); /* skip pad name */
        if (!cmd_kw(l, "OF")) {
            printf("Expected OF after pad name.\n");
            return;
        }
        lex_next(l); /* skip OF */
        if (l->current.type != TOK_IDENT) {
            printf("Expected menu name after OF.\n");
            return;
        }
        str_copy(menu_name, l->current.text, sizeof(menu_name));
        lex_next(l); /* skip menu name */
        if (!cmd_kw(l, "PROMPT")) {
            printf("Expected PROMPT keyword.\n");
            return;
        }
        lex_next(l); /* skip PROMPT */
        if (l->current.type == TOK_STRING) {
            str_copy(prompt, l->current.text, sizeof(prompt));
            lex_next(l);
        } else {
            value_t pv;
            const char *ep = lex_src(l);
            if (ep && ast_eval_adv(cmd_get_expr_ctx(), &ep, &pv) == 0) {
                val_to_string(&pv, prompt, sizeof(prompt));
                trim_right(prompt);
                lexer_init_ext(l, ep, l->store);
            }
        }
        /* Optional AT row,col */
        if (cmd_kw(l, "AT")) {
            lex_next(l); /* skip AT */
            if (l->current.type == TOK_NUMBER) {
                row = (int)l->current.num_val;
                lex_next(l);
                if (l->current.type == TOK_COMMA) lex_next(l);
                if (l->current.type == TOK_NUMBER) {
                    col = (int)l->current.num_val;
                    lex_next(l);
                }
            }
        }
        /* Optional MESSAGE */
        if (cmd_kw(l, "MESSAGE")) {
            lex_next(l); /* skip MESSAGE */
            if (l->current.type == TOK_STRING) {
                str_copy(message, l->current.text, sizeof(message));
                lex_next(l);
            }
        }
        menu_define_pad(menu_name, pad_name, prompt, row, col, message);
    } else {
        cmd_syntax("DEFINE POPUP|BAR|MENU|PAD ...");
    }
}

/* ---- ACTIVATE POPUP / ACTIVATE MENU ---- */
static void h_activate(dbf_t *db, lexer_t *l) {
    (void)db;
    lex_next(l); /* skip ACTIVATE */
    if (cmd_kw(l, "POPUP")) {
        char name[32];
        lex_next(l); /* skip POPUP */
        if (l->current.type != TOK_IDENT) {
            cmd_syntax("ACTIVATE POPUP <name>");
            return;
        }
        str_copy(name, l->current.text, sizeof(name));
        menu_activate_popup(name);
    } else if (cmd_kw(l, "MENU")) {
        char name[32];
        lex_next(l); /* skip MENU */
        if (l->current.type != TOK_IDENT) {
            cmd_syntax("ACTIVATE MENU <name>");
            return;
        }
        str_copy(name, l->current.text, sizeof(name));
        menu_activate_menu(name);
    } else {
        cmd_syntax("ACTIVATE POPUP|MENU <name>");
    }
}

/* ---- DEACTIVATE POPUP / DEACTIVATE MENU ---- */
static void h_deactivate(dbf_t *db, lexer_t *l) {
    (void)db;
    lex_next(l); /* skip DEACTIVATE */
    if (cmd_kw(l, "POPUP")) {
        menu_deactivate_popup();
    } else if (cmd_kw(l, "MENU")) {
        menu_deactivate_menu();
    } else {
        cmd_syntax("DEACTIVATE POPUP|MENU");
    }
}

static cmd_entry_t cmd_table[] = {
    { "ACCEPT", h_accept }, { "ACTIVATE", h_activate },
    { "APPEND", h_append },
    { "AVERAGE", h_average }, { "BLANK", h_blank }, { "BROWSE", h_browse },
    { "CALCULATE", h_calculate },
    { "CANCEL", h_cancel }, { "COMMIT", h_commit }, { "DIR", h_dir }, { "CASE", h_case },
    { "CHANGE", h_edit }, { "CLEAR", h_clear }, { "CLS", h_cls },
    { "CLOSE", h_close }, { "CONTINUE", h_continue },
    { "COPY", h_copy }, { "COUNT", h_count },
    { "CREATE", h_create },
    { "DEACTIVATE", h_deactivate }, { "DECLARE", h_declare },
    { "DEFINE", h_define },
    { "DELETE", h_delete }, { "DIMENSION", h_declare },
    { "DISPLAY", h_display }, { "DO", h_do },
    { "EDIT", h_edit }, { "EJECT", h_eject }, { "ELSE", h_else },
    { "ENDCASE", h_endcase }, { "ENDDO", h_enddo },
    { "ENDIF", h_endif }, { "ENDSCAN", h_endscan },
    { "ERASE", h_erase }, { "FIND", h_find },
    { "GATHER", h_gather }, { "GO", h_go }, { "GOTO", h_go },
    { "IF", h_if }, { "INDEX", h_index },
    { "INPUT", h_input }, { "INSERT", h_insert }, { "JOIN", h_join }, { "KEYBOARD", h_keyboard },
    { "LABEL", h_label }, { "LIST", h_list },
    { "LOCATE", h_locate }, { "LOOP", h_loop },
    { "MENU", h_menu }, { "MODIFY", h_modify }, { "ON", h_on },
    { "OTHERWISE", h_otherwise }, { "PACK", h_pack },
    { "PARAMETERS", h_parameters }, { "PRIVATE", h_private },
    { "PROCEDURE", h_procedure }, { "PUBLIC", h_public },
    { "READ", h_read },
    { "RECALL", h_recall }, { "REINDEX", h_reindex },
    { "RELEASE", h_release }, { "RENAME", h_rename },
    { "REPLACE", h_replace }, { "REPORT", h_report },
    { "RESTORE", h_restore }, { "RESUME", h_resume },
    { "RETRY", h_retry }, { "RETURN", h_return },
    { "RUN", h_run }, { "SAVE", h_save },
    { "SCAN", h_scan }, { "SCATTER", h_scatter }, { "SEEK", h_seek },
    { "SELECT", h_select }, { "SET", h_set },
    { "SKIP", h_skip }, { "SORT", h_sort },
    { "STORE", h_store }, { "SUM", h_sum }, { "MEMVAR", h_declaration }, { "FIELD", h_declaration },
    { "SUSPEND", h_suspend }, { "TOTAL", h_total },
    { "TYPE", h_type }, { "UNLOCK", h_unlock }, { "UPDATE", h_update }, { "USE", h_use },
    { "WAIT", h_wait }, { "ZAP", h_zap },
    { NULL, NULL }
};

/* ---- Command dispatch helpers ---- */
static int cmd_entry_cmp(const void *a, const void *b) {
    return str_icmp(((const cmd_entry_t *)a)->name, ((const cmd_entry_t *)b)->name);
}

/* The searches below are binary: the table is sorted once, on first use,
 * so an entry added out of order (KEYBOARD beside CLEAR, once) cannot
 * make DO or anything after it vanish. */
static int cmd_table_count(void) {
    static int n = -1;
    if (n < 0) {
        n = 0;
        while (cmd_table[n].name) n++;
        qsort(cmd_table, (size_t)n, sizeof(cmd_table[0]), cmd_entry_cmp);
    }
    return n;
}

static int cmd_table_exact(const char *ident) {
    int lo = 0;
    int hi = cmd_table_count();
    while (lo < hi) {
        int mid = lo + (hi - lo) / 2;
        int cmp = str_icmp(cmd_table[mid].name, ident);
        if (cmp == 0) return mid;
        if (cmp < 0) lo = mid + 1;
        else hi = mid;
    }
    return -1;
}

static int cmd_table_abbrev(const char *ident, int *ambiguous) {
    int ident_len = (int)strlen(ident);
    int lo = 0;
    int hi = cmd_table_count();
    int i;
    int match = -1;

    *ambiguous = 0;
    while (lo < hi) {
        int mid = lo + (hi - lo) / 2;
        int cmp = str_icmp(cmd_table[mid].name, ident);
        if (cmp < 0) lo = mid + 1;
        else hi = mid;
    }

    for (i = lo; cmd_table[i].name; i++) {
        int name_len = (int)strlen(cmd_table[i].name);
        int min_len = (name_len < 4) ? name_len : 4;
        if (str_nicmp(cmd_table[i].name, ident, ident_len) != 0) break;
        if (ident_len < min_len || ident_len > name_len) continue;
        if (match >= 0) {
            *ambiguous = 1;
            return -1;
        }
        match = i;
    }
    return match;
}

static int is_assign_tok(token_type_t t) {
    return t == TOK_ASSIGN || t == TOK_ADDEQ || t == TOK_SUBEQ || t == TOK_MULEQ ||
           t == TOK_DIVEQ || t == TOK_MODEQ || t == TOK_POWEQ || t == TOK_INC || t == TOK_DEC;
}

/* A command word, exactly or as an abbreviation (s32-xbc asks, to tell
 * f(x) the statement from a command) */
int cmd_is_command_word(const char *ident) {
    int ambiguous;
    return cmd_table_exact(ident) >= 0 || cmd_table_abbrev(ident, &ambiguous) >= 0;
}

/* 1 when the line was an expression statement (run, errors reported) */
static int try_expression_statement(const lexer_t *l, const char *p) {
    lexer_t t = *l;
    token_type_t first = t.current.type, second;
    int ambiguous;
    const char *pp, *err = NULL;
    ast_node_t *n;
    value_t v;

    if (first == TOK_INC || first == TOK_DEC) {
        /* ++x */
    } else if (first == TOK_IDENT) {
        lex_next(&t);
        second = t.current.type;
        if (second == TOK_LPAREN) {
            /* f(...): a name that is no command -- or a command word
             * written as a function, SET(...), with no blank before the
             * parenthesis (Clipper's SET() beside its SET command) */
            const char *q = p;
            while (isalnum((unsigned char)*q) || *q == '_') q++;
            if ((cmd_table_exact(l->current.text) >= 0 ||
                 cmd_table_abbrev(l->current.text, &ambiguous) >= 0) &&
                !(*q == '(' && func_is_builtin(l->current.text)))
                return 0;
        } else if (!is_assign_tok(second) && second != TOK_ARROW && second != TOK_LBRACKET &&
                   second != TOK_COLON) {   /* o:ivar := e, o:method() */
            return 0;
        }
    } else {
        return 0;
    }
    pp = p;
    n = ast_compile_adv(&pp, expr_ctx.vars, &err);
    if (!n)
        return 0;
    if (*skip_ws(pp) != '\0' ||
        (n->type != AST_ASSIGN && n->type != AST_INCDEC && n->type != AST_FUNC_CALL &&
         !(n->type == AST_SEND && n->send.is_call))) {
        ast_free(n);
        return 0;
    }
    if (ast_eval(n, &expr_ctx, &v) != 0)
        report_expr_error();
    ast_free(n);
    return 1;
}

/* Whether a statement that begins with a word is a command this program
 * knows: s32-xbc refuses one that is not at compile time, as Clipper's
 * compiler does (C2005, "Statement not recognized").  A word followed by
 * anything but another word, a number, a string or the end -- an
 * assignment, a call, an alias -- is an expression, not its question. */
int cmd_known_statement(const char *text) {
    const char *p = skip_ws(text);
    lexer_t l, n;
    int ambiguous;
    if (!is_ident_start(*p)) return 1;
    lexer_init_ext(&l, p, NULL);
    if (l.current.type != TOK_IDENT) return 1;
    if (cmd_table_exact(l.current.text) >= 0) return 1;
    if (cmd_table_abbrev(l.current.text, &ambiguous) >= 0 || ambiguous) return 1;
    if (cmd_kw(&l, "QUIT") || cmd_kw(&l, "EXIT") || cmd_kw(&l, "NOTE") || cmd_kw(&l, "EXTERNAL") ||
        cmd_kw(&l, "REQUEST") || cmd_kw(&l, "ANNOUNCE"))
        return 1;
    n = l;
    lex_next(&n);
    return !(n.current.type == TOK_IDENT || n.current.type == TOK_NUMBER ||
             n.current.type == TOK_STRING || n.current.type == TOK_EOF);
}

int cmd_execute(dbf_t *db, char *line) {
    char *p;
    dbf_t *cdb;
    lexer_t l;
    int idx;
    int ambiguous;

    (void)db;
    ctx_setup();
    cdb = cur_db();

    p = skip_ws(line);
    if (*p == '\0') return 0;
    if (*p == '*') return 0;
    if (p[0] == '&' && p[1] == '&') return 0;
    if (*p == '!') {   /* ! <command>: RUN's other spelling (dBASE III, Clipper's std.ch) */
        fflush(stdout);
        (void)system(skip_ws(p + 1));
        return 0;
    }
    if (*p == '&' && macro_assign(p)) return 0;
    if (isdigit((unsigned char)*p) && val_dbase_widths()) {
        /* a record number alone is GO to it (dBASE III; "Unrecognized
         * command" here) */
        const char *q = p;
        while (isdigit((unsigned char)*q)) q++;
        if (!*skip_ws(q)) {
            cmd_go(cdb, p);
            return 0;
        }
    }
    if (*p == '&') {
        /* A statement that begins with a macro (&el[M->page] = 1, &cmd):
         * the text the macro stands for is the statement */
        char expanded[1024];
        lex_macro_expand(p, expr_ctx.vars, expanded, sizeof(expanded));
        if (expanded[0] == '&' || strcmp(expanded, p) == 0) {
            prog_error(ERR_UNRECOGNIZED, "Unrecognized command");
            return 0;
        }
        return cmd_execute(db, expanded);
    }

    lexer_init_ext(&l, p, expr_ctx.vars);
    if (cmd_kw(&l, "NOTE")) return 0;
    if (cmd_kw(&l, "EXTERNAL") || cmd_kw(&l, "REQUEST") || cmd_kw(&l, "ANNOUNCE")) return 0;   /* for a linker */

    /* Handle specific non-keyword prefix commands */
    if (p[0] == '@') { screen_at_cmd(p); return 0; }
    if (p[0] == '?') {
        if (p[1] == '?') cmd_print_expr(p + 2, 0);
        else cmd_print_expr(p + 1, 1);
        return 0;
    }

    /* Qualified assignment: M->name = expr, FIELD->name := expr, alias->field = expr */
    if (is_ident_start(p[0])) {
        lexer_t al;
        lexer_init_ext(&al, p, expr_ctx.vars);
        if (al.current.type == TOK_IDENT) {
            char alias[MEMVAR_NAMELEN];
            str_copy(alias, al.current.text, sizeof(alias));
            lex_next(&al);
            if (al.current.type == TOK_ARROW) {
                lex_next(&al);
                if (al.current.type == TOK_IDENT) {
                    char field[MEMVAR_NAMELEN];
                    str_copy(field, al.current.text, sizeof(field));
                    lex_next(&al);
                    if (al.current.type == TOK_EQ || al.current.type == TOK_ASSIGN) {
                        value_t val;
                        const char *next_p = al.token_start + (al.current.type == TOK_EQ ? 1 : 2);
                        if (!expr_whole(next_p)) {
                            prog_error(ERR_SYNTAX, "Syntax error");
                            return 0;
                        }
                        if (ast_eval_adv(&expr_ctx, &next_p, &val) != 0 ||
                            ast_store_alias_field(&expr_ctx, alias, field, &val) != 0) {
                            report_expr_error();
                        }
                        return 0;
                    }
                }
            }
        }
    }

    /* Variable assignment: identifier[idx] = expr */
    if (is_ident_start(p[0])) {
        lexer_t al;
        lexer_init_ext(&al, p, expr_ctx.vars);
        if (al.current.type == TOK_IDENT) {
            char name[MEMVAR_NAMELEN];
            str_copy(name, al.current.text, sizeof(name));
            lex_next(&al);
            int is_indexed = 0;
            int row = 0, col = -1;   /* col -1: no second index */

            int is_array = 0;
            value_t mv;
            if (memvar_find(&memvar_store, name, &mv) == 0 && mv.type == VAL_ARRAY)
                is_array = 1;

            if ((is_array && (al.current.type == TOK_LPAREN || al.current.type == TOK_LBRACKET)) ||
                (al.current.type == TOK_LBRACKET)) {
                token_type_t end_type = (al.current.type == TOK_LPAREN) ? TOK_RPAREN : TOK_RBRACKET;
                const char *next_p = al.token_start + 1; /* skip [ or ( */
                value_t row_v, col_v;
                if (ast_eval_adv(&expr_ctx, &next_p, &row_v) == 0 && row_v.type == VAL_NUM) {
                    row = (int)row_v.num;
                    lexer_init_ext(&al, next_p, expr_ctx.vars);
                    if (al.current.type == TOK_COMMA) {
                        next_p = al.token_start + 1; /* skip , */
                        if (ast_eval_adv(&expr_ctx, &next_p, &col_v) == 0 && col_v.type == VAL_NUM) {
                            col = (int)col_v.num;
                            lexer_init_ext(&al, next_p, expr_ctx.vars);
                        }
                    }
                    if (al.current.type == end_type) {
                        lex_next(&al);
                    }
                    is_indexed = 1;
                }
            }
            if (al.current.type == TOK_EQ) {
                if (lex_is_reserved(name)) {
                    char err[128];
                    snprintf(err, sizeof(err), "%s is a reserved keyword", name);
                    prog_error(ERR_SYNTAX, err);
                    return 0;
                }
                value_t val;
                const char *next_p = al.token_start + 1; /* skip = */
                if (!expr_whole(next_p)) {
                    prog_error(ERR_SYNTAX, "Syntax error");
                    return 0;
                }
                if (ast_eval_adv(&expr_ctx, &next_p, &val) != 0) {
                    report_expr_error();
                    return 0;
                }
                talk_value(&val);
                val = val_as_variable(&val);
                if (is_indexed) {
                    if (memvar_set_elem(&memvar_store, name, row, col, &val) == -2) {
                        prog_error(ERR_RECORD_RANGE, "Array index out of bounds");
                    }
                } else {
                    /* arrays are values: the assignment replaces one (Clipper;
                     * dBASE IV refused it without an index) */
                    memvar_set(&memvar_store, name, &val);
                }
                return 0;
            }
        }
    }

    /* Clipper 5: an expression as a statement -- x := e, x += e, x++, ++x,
     * f(args), M->x := e -- when the line is not a command */
    if (try_expression_statement(&l, p))
        return 0;

    /* Standard command dispatch (exact match, then unique abbreviation) */
    if (l.current.type == TOK_IDENT) {
        idx = cmd_table_exact(l.current.text);
        if (idx >= 0) {
            cmd_table[idx].func(cdb, &l);
            return 0;
        }
        idx = cmd_table_abbrev(l.current.text, &ambiguous);
        if (idx >= 0) {
            cmd_table[idx].func(cdb, &l);
            return 0;
        }
        if (ambiguous) {
            prog_error(ERR_SYNTAX, "Ambiguous command");
            return 0;
        }
    }

    /* QUIT/EXIT return 1 to exit the interpreter.
       EXIT inside a program exits the current DO WHILE loop instead. */
    if (cmd_kw(&l, "QUIT")) return 1;
    if (cmd_kw(&l, "EXIT")) {
        if (prog_is_running()) { prog_exit_loop(); return 0; }
        return 1;
    }

    prog_error(ERR_UNRECOGNIZED, "Unrecognized command");
    return 0;
}
