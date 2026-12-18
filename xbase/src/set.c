#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <stddef.h>
#include <ctype.h>
#include "lex.h"
#include "set.h"
#include "date.h"
#include "expr.h"
#include "util.h"
#include "ast.h"
#include "command.h"
#include "screen.h"
#include "codepage.h"
#include "program.h"
#include "area.h"
#include "report.h"

int set_heading_on(const set_options_t *opts) {
    return opts->heading > 0 || (opts->heading < 0 && val_dbase_widths());
}

/* The program's codepage switched: its loaded text converted, the C
 * library's classes and the terminal's charset with it */
void set_codepage(int cp) {
    int old = cp_current();
    if (cp == old) return;
    prog_codepage_changed(old, cp);
    cp_set(cp);
    screen_codepage_changed();
}

void set_init(set_options_t *opts) {
    opts->talk = 1;
    opts->deleted = 0;    /* OFF = show deleted records */
    opts->exact = 0;      /* OFF = prefix matching */
    opts->heading = -1;   /* each dialect's own: dBASE III's LIST is headed, Clipper's is not */
    opts->cursor = 1;
    opts->scoreboard = 1;
    opts->confirm = 0;
    opts->bell = 1;
    opts->safety = 1;
    opts->console = 1;
    opts->decimals = 2;
    opts->fixed = 0;
    val_set_decimals = 2;
    val_set_fixed = 0;
    opts->date_format = DATE_AMERICAN;
    opts->device = 0;  /* SCREEN */
    opts->century = 0;
    opts->date_format_upper = 0;
    {   /* the codepage a run starts in: CP437 unless XBASE_CODEPAGE says */
        const char *e = getenv("XBASE_CODEPAGE");
        int cp = e ? cp_by_name(e) : 0;
        if (cp) cp_set(cp);
    }
    opts->escape = 1;
    opts->echo = 0;
    opts->margin = 0;
    opts->message_row = -1;  /* disabled by default */
    opts->wrap = 0;
    opts->menu = 1;
    opts->softseek = 0;
    opts->unique = 0;
    opts->memowidth = 50;
    opts->epoch = 0;
    opts->mark = '\0';
    opts->alternate_fp = NULL;
    opts->alternate_on = 0;
    opts->printer_fp = NULL;
    opts->printer_on = 0;
    opts->typeahead = 50;
    opts->path[0] = '\0';
}

/* ---- SET's words and values ----
 *
 * A setting's word, and ON, OFF and TO after it, may be cut to four
 * letters or more, as dBASE III takes every keyword (SET DELE ON); a
 * value it cannot take is dBASE III's error, which ON ERROR sees: an
 * unknown setting, or ON or OFF missing, 10 "Syntax error."; a date
 * format it has no name for 36; a number out of range 46 "Illegal
 * value.".  An ON or OFF may be a logical expression in parentheses,
 * Clipper's SET EXACT (lFlag). */

/* The word p begins with, as kw or kw cut to four letters or more; *rest
 * the text after it */
static int set_word(const char *p, const char *kw, const char **rest) {
    char w[32];
    int i = 0;
    while ((isalnum((unsigned char)p[i]) || p[i] == '_') && i < (int)sizeof w - 1) { w[i] = p[i]; i++; }
    w[i] = '\0';
    if (!i || isalnum((unsigned char)p[i]) || p[i] == '_' || !is_keyword(w, kw)) return 0;
    if (rest) *rest = skip_ws(p + i);
    return 1;
}

static void set_expr_error(void) {
    expr_ctx_t *ctx = cmd_get_expr_ctx();
    if (ctx->error) prog_error(expr_error_code(ctx->error), ctx->error);
}

static void set_syntax(void) { prog_error(ERR_SYNTAX, "Syntax error"); }

/* ON, OFF or (a logical expression): 1 or 0; -1, the error raised */
static int on_off(const char *p) {
    p = skip_ws(p);
    if (set_word(p, "ON", NULL)) return 1;
    if (set_word(p, "OFF", NULL)) return 0;
    if (*p == '(') {
        value_t v;
        expr_ctx_t *ctx = cmd_get_expr_ctx();
        if (ast_eval_dynamic(p, ctx, &v) != 0) { set_expr_error(); return -1; }
        if (v.type == VAL_LOGIC) return v.logic ? 1 : 0;
        prog_error(ERR_NOT_LOGICAL, "Not a Logical expression");
        return -1;
    }
    set_syntax();
    return -1;
}

/* SET FIELDS's list emptied, every area's (CLEAR FIELDS turns it off too) */
void set_fields_clear(void) {
    int a, i;
    for (a = 0; a < area_count(); a++) {
        work_area_t *wa = area_get(a);
        if (!wa) continue;
        for (i = 0; i < wa->db.field_count; i++) wa->db.fields[i].listed = 0;
    }
}

/* SET FIELDS TO [field | alias->field | ALL, ...] (dBASE III PLUS): the
 * fields added to the list, ALL the current table's every one, and the
 * list on; with none the list emptied, and on -- no field is seen.  A
 * field no open table has is 12 "Variable not found.", the fields before
 * it added. */
static void set_fields_to(const char *p) {
    dbf_view_on = 1;
    p = skip_ws(p);
    if (!*p) { set_fields_clear(); return; }
    for (;;) {
        char name[64], alias[64];
        const char *arrow;
        dbf_t *db;
        int n = 0, i;
        while (*p && *p != ',' && !isspace((unsigned char)*p) && n < (int)sizeof name - 1) name[n++] = *p++;
        name[n] = '\0';
        p = skip_ws(p);
        alias[0] = '\0';
        if ((arrow = strstr(name, "->")) != NULL) {
            str_copy(alias, name, (size_t)(arrow - name) + 1 < sizeof alias ? (size_t)(arrow - name) + 1 : sizeof alias);
            memmove(name, arrow + 2, strlen(arrow + 2) + 1);
        }
        db = alias[0] ? area_lookup_dbf(alias) : &area_get_current()->db;
        if (!db || !dbf_is_open(db)) { prog_error(ERR_VAR_NOT_FOUND, "Variable not found"); return; }
        if (!alias[0] && is_keyword(name, "ALL") && strlen(name) >= 3) {
            for (i = 0; i < db->field_count; i++) db->fields[i].listed = 1;
        } else if ((i = dbf_find_field(db, name)) >= 0) {
            db->fields[i].listed = 1;
        } else {
            prog_error(ERR_VAR_NOT_FOUND, "Variable not found");
            return;
        }
        if (*p != ',') break;
        p = skip_ws(p + 1);
    }
    if (*p) prog_error(ERR_SYNTAX, "Unrecognized phrase/keyword in command");   /* ALL EXCEPT: dBASE IV's */
}

/* An ON or OFF setting: the value stored, or the error raised */
static void set_flag(int *flag, const char *p) {
    int v = on_off(p);
    if (v >= 0) *flag = v;
}

/* TO and a number, any numeric expression (dBASE III evaluates it: SET
 * DECIMALS TO x is "Variable not found." when there is no x).  TO may be
 * left out before a number.  0 when there is no number after TO (*n is
 * left as it is); -1 an error raised. */
static int set_number(const char *p, int *n) {
    value_t v;
    expr_ctx_t *ctx = cmd_get_expr_ctx();
    const char *q = skip_ws(p);
    if (set_word(q, "TO", &q)) {
        if (!*q) return 0;
    } else if (!*q) {
        set_syntax();
        return -1;
    }
    if (ast_eval_dynamic(q, ctx, &v) != 0) { set_expr_error(); return -1; }
    if (v.type != VAL_NUM) { prog_error(ERR_TYPE_MISMATCH, "Data type mismatch"); return -1; }
    *n = (int)v.num;
    return 1;
}

static void set_illegal(void) { prog_error(ERR_BAD_ARGUMENT, "Illegal value"); }

/* TO and the rest of the line, as it stands (a directory, a file) */
static const char *set_to_text(const char *p) {
    p = skip_ws(p);
    set_word(p, "TO", &p);
    return p;
}

/* SET DATE FORMAT [TO] picture, Clipper 5.2's: runs of d, m and y where
 * the day, the month and the year go, other characters as they stand;
 * the century is on when the year is four y's */
void set_date_picture(set_options_t *opts, const char *pict) {
    const char *y = strpbrk(pict, "yY");
    int n = 0;
    while (y && (y[n] == 'y' || y[n] == 'Y')) n++;
    date_set_picture(pict);
    opts->date_format = DATE_CUSTOM;
    opts->century = n >= 4;
    opts->date_format_upper = 0;
}

static const char *format_name(date_format_t f) {
    switch (f) {
    case DATE_AMERICAN: return "AMERICAN";
    case DATE_ANSI:     return "ANSI";
    case DATE_BRITISH:  return "BRITISH";
    case DATE_FRENCH:   return "FRENCH";
    case DATE_GERMAN:   return "GERMAN";
    case DATE_ITALIAN:  return "ITALIAN";
    case DATE_JAPAN:    return "JAPAN";
    case DATE_USA:      return "USA";
    case DATE_CUSTOM:   return date_picture();
    }
    return "AMERICAN";
}

void set_display(const set_options_t *opts) {
    printf("TALK      = %s\n", opts->talk ? "ON" : "OFF");
    printf("DELETED   = %s\n", opts->deleted ? "ON" : "OFF");
    printf("EXACT     = %s\n", opts->exact ? "ON" : "OFF");
    printf("HEADING   = %s\n", set_heading_on(opts) ? "ON" : "OFF");
    printf("CONFIRM   = %s\n", opts->confirm ? "ON" : "OFF");
    printf("BELL      = %s\n", opts->bell ? "ON" : "OFF");
    printf("SAFETY    = %s\n", opts->safety ? "ON" : "OFF");
    printf("CONSOLE   = %s\n", opts->console ? "ON" : "OFF");
    printf("DECIMALS  = %d\n", opts->decimals);
    printf("FIXED     = %s\n", opts->fixed ? "ON" : "OFF");
    printf("DATE      = %s\n", format_name(opts->date_format));
    printf("DEVICE    = %s\n", opts->device ? "PRINT" : "SCREEN");
    printf("CENTURY   = %s\n", opts->century ? "ON" : "OFF");
    printf("ESCAPE    = %s\n", opts->escape ? "ON" : "OFF");
    printf("ECHO      = %s\n", opts->echo ? "ON" : "OFF");
    printf("MARGIN    = %d\n", opts->margin);
    if (opts->message_text[0])
        printf("MESSAGE   = %s\n", opts->message_text);
    else if (opts->message_row >= 0)
        printf("MESSAGE   = %d\n", opts->message_row);
    else
        printf("MESSAGE   = (off)\n");
    printf("WRAP      = %s\n", opts->wrap ? "ON" : "OFF");
    printf("MEMOWIDTH = %d\n", opts->memowidth);
    printf("EPOCH     = %d\n", opts->epoch);
    if (opts->mark)
        printf("MARK      = %c\n", opts->mark);
    else
        printf("MARK      = (default)\n");
    printf("SOFTSEEK  = %s\n", opts->softseek ? "ON" : "OFF");
    printf("UNIQUE    = %s\n", opts->unique ? "ON" : "OFF");
    printf("CARRY     = %s\n", opts->carry ? "ON" : "OFF");
    printf("FIELDS    = %s\n", dbf_view_on ? "ON" : "OFF");
    printf("MENU      = %s\n", opts->menu ? "ON" : "OFF");
    printf("STATUS    = %s\n", opts->status ? "ON" : "OFF");
    printf("TYPEAHEAD = %d\n", opts->typeahead);
    printf("ALTERNATE = %s\n", opts->alternate_on ? "ON" : "OFF");
    if (opts->path[0])
        printf("PATH      = %s\n", opts->path);
    else
        printf("PATH      = (none)\n");
}

void set_execute(set_options_t *opts, const char *arg) {
    const char *p = skip_ws(arg), *r;
    int val;

    if (*p == '\0') {
        set_display(opts);
        return;
    }

    /* ON | OFF */
    {
        static const struct { const char *kw; size_t off; } flags[] = {
            { "TALK", offsetof(set_options_t, talk) }, { "DELETED", offsetof(set_options_t, deleted) },
            { "EXACT", offsetof(set_options_t, exact) }, { "HEADING", offsetof(set_options_t, heading) },
            { "CONFIRM", offsetof(set_options_t, confirm) }, { "BELL", offsetof(set_options_t, bell) },
            { "SAFETY", offsetof(set_options_t, safety) }, { "CONSOLE", offsetof(set_options_t, console) },
            { "CURSOR", offsetof(set_options_t, cursor) }, { "ECHO", offsetof(set_options_t, echo) },
            { "MENUS", offsetof(set_options_t, menu) }, { "STATUS", offsetof(set_options_t, status) },
            { "SCOREBOARD", offsetof(set_options_t, scoreboard) }, { "ESCAPE", offsetof(set_options_t, escape) },
            { "INTENSITY", offsetof(set_options_t, intensity) }, { "UNIQUE", offsetof(set_options_t, unique) },
            { "SOFTSEEK", offsetof(set_options_t, softseek) }, { "NEAR", offsetof(set_options_t, softseek) },
            { "HELP", offsetof(set_options_t, help) }, { "WRAP", offsetof(set_options_t, wrap) },
            { "EXCLUSIVE", offsetof(set_options_t, exclusive) }, { "CARRY", offsetof(set_options_t, carry) },
            /* dBASE III's debugging and history, which change nothing here */
            { "DEBUG", offsetof(set_options_t, debug) }, { "STEP", offsetof(set_options_t, step) },
            { "DOHISTORY", offsetof(set_options_t, dohistory) }, { "TITLE", offsetof(set_options_t, title) },
            { NULL, 0 } };
        int i;
        for (i = 0; flags[i].kw; i++)
            if (set_word(p, flags[i].kw, &r)) {
                set_flag((int *)((char *)opts + flags[i].off), r);
                return;
            }
    }
    if (set_word(p, "MENU", &r)) { set_flag(&opts->menu, r); return; }   /* Clipper's spelling */
    if (set_word(p, "FIXED", &r)) {
        if ((val = on_off(r)) >= 0) { opts->fixed = val; val_set_fixed = val; }
        return;
    }
    if (set_word(p, "CENTURY", &r)) {
        if ((val = on_off(r)) >= 0 && val != opts->century) {
            opts->century = val;
            opts->date_format_upper = 1;   /* the format rewritten, in capitals */
        }
        return;
    }
    if (set_word(p, "PRINTER", &r) || set_word(p, "PRINT", &r)) { set_flag(&opts->printer_on, r); return; }
    if (set_word(p, "ALTERNATE", &r)) {   /* SET ALTERNATE TO <file> is command.c's */
        set_flag(&opts->alternate_on, r);
        return;
    }
    if (set_word(p, "HISTORY", &r)) {   /* ON | OFF | TO n: the prompt's history, none here */
        if (set_word(r, "TO", NULL)) { int n = 20; set_number(r, &n); }
        else set_flag(&opts->history, r);
        return;
    }

    /* TO a number */
    if (set_word(p, "DECIMALS", &r) || set_word(p, "DECIMAL", &r)) {
        val = opts->decimals;
        if (set_number(r, &val) < 0) return;
        if (val < 0 || val > (val_dbase_widths() ? 15 : 18)) { set_syntax(); return; }   /* dBASE III's 15 */
        opts->decimals = val;
        val_set_decimals = val;
        return;
    }
    if (set_word(p, "MARGIN", &r)) {   /* dBASE III takes any number */
        val = 0;
        if (set_number(r, &val) < 0) return;
        opts->margin = val < 0 ? 0 : val > 254 ? 254 : val;
        return;
    }
    if (set_word(p, "MEMOWIDTH", &r)) {
        val = 50;
        if (set_number(r, &val) < 0) return;
        if (val < 8) { set_illegal(); return; }
        opts->memowidth = val > 65535 ? 65535 : val;
        return;
    }
    if (set_word(p, "TYPEAHEAD", &r)) {   /* kept for SET(); the buffer here has one size */
        val = 50;
        if (set_number(r, &val) < 0) return;
        if (val < 0 || val > 32000) { set_illegal(); return; }
        opts->typeahead = val;
        return;
    }
    if (set_word(p, "EPOCH", &r)) {
        val = 0;
        if (set_number(r, &val) < 0) return;
        if (val != 0 && (val < 1900 || val > 2900)) { set_illegal(); return; }
        opts->epoch = val;
        return;
    }

    if (set_word(p, "DATE", &r)) {
        static const struct { const char *kw; date_format_t f; } names[] = {
            { "AMERICAN", DATE_AMERICAN }, { "ANSI", DATE_ANSI }, { "BRITISH", DATE_BRITISH },
            { "FRENCH", DATE_FRENCH }, { "GERMAN", DATE_GERMAN }, { "ITALIAN", DATE_ITALIAN },
            { "JAPAN", DATE_JAPAN }, { "USA", DATE_USA }, { NULL, DATE_AMERICAN } };
        int i;
        if (set_word(r, "FORMAT", &r)) {   /* Clipper 5.2's picture */
            value_t v;
            expr_ctx_t *ctx = cmd_get_expr_ctx();
            r = set_to_text(r);
            if (!*r) { set_syntax(); return; }
            if (ast_eval_dynamic(r, ctx, &v) != 0) { set_expr_error(); return; }
            if (v.type != VAL_CHAR) { prog_error(ERR_TYPE_MISMATCH, "Data type mismatch"); return; }
            set_date_picture(opts, val_text(&v));
            return;
        }
        set_word(r, "TO", &r);   /* Clipper's; dBASE III has none, and takes it here */
        for (i = 0; names[i].kw; i++)
            if (set_word(r, names[i].kw, NULL)) {
                opts->date_format = names[i].f;
                opts->date_format_upper = 0;
                return;
            }
        prog_error(ERR_SYNTAX, "Unrecognized phrase/keyword in command");
        return;
    }
    if (set_word(p, "DEVICE", &r)) {
        r = set_to_text(r);
        if (set_word(r, "SCREEN", NULL)) opts->device = 0;
        else if (set_word(r, "PRINTER", NULL) || set_word(r, "PRINT", NULL)) opts->device = 1;
        else prog_error(ERR_SYNTAX, "Unrecognized phrase/keyword in command");
        return;
    }
    if (set_word(p, "MESSAGE", &r)) {
        /* dBASE III: TO a string, the status line's message (kept; no
         * status line here); Clipper: TO the row where MENU TO's messages
         * go, or TO alone for none */
        value_t v;
        expr_ctx_t *ctx = cmd_get_expr_ctx();
        r = set_to_text(r);
        if (!*r) { opts->message_row = -1; opts->message_text[0] = '\0'; return; }
        if (ast_eval_dynamic(r, ctx, &v) != 0) { set_expr_error(); return; }
        if (v.type == VAL_CHAR) { str_copy(opts->message_text, val_text(&v), sizeof opts->message_text); return; }
        if (v.type != VAL_NUM) {
            prog_error(ERR_TYPE_MISMATCH, "Not a Character expression");
            return;
        }
        if (v.num < 0 || v.num > screen_maxrow()) { set_illegal(); return; }
        opts->message_row = (int)v.num;
        return;
    }
    if (set_word(p, "FUNCTION", &r)) {   /* SET FUNCTION n | "Fn" TO string: the key types it */
        value_t k, v;
        expr_ctx_t *ctx = cmd_get_expr_ctx();
        const char *q = r;
        int n = 0;
        if (ast_eval_adv(ctx, &q, &k) != 0) { set_expr_error(); return; }
        if (k.type == VAL_NUM) n = (int)k.num;
        else if (k.type == VAL_CHAR) {
            const char *t = skip_ws(val_text(&k));
            if (*t == 'F' || *t == 'f') n = atoi(t + 1);
        }
        if (n < 1 || n > 10) { prog_error(ERR_BAD_ARGUMENT, "Unknown function key"); return; }
        q = skip_ws(q);
        if (!set_word(q, "TO", &q)) { set_syntax(); return; }
        if (!*q) { opts->fkey[n - 1][0] = '\0'; return; }
        if (ast_eval_dynamic(q, ctx, &v) != 0) { set_expr_error(); return; }
        if (v.type != VAL_CHAR) { prog_error(ERR_TYPE_MISMATCH, "Not a Character expression"); return; }
        str_copy(opts->fkey[n - 1], val_text(&v), sizeof opts->fkey[0]);
        return;
    }

    if (set_word(p, "CODEPAGE", &r)) {   /* SET CODEPAGE TO "UTF8" | "CP437" (docs/plans/xbase-utf8.md) */
        char name[16];
        int i = 0, cp;
        r = set_to_text(r);
        if (*r == '"' || *r == '\'') r++;
        while (*r && *r != '"' && *r != '\'' && *r != ' ' && i < 15) name[i++] = *r++;
        name[i] = '\0';
        cp = cp_by_name(name);
        if (!cp) { set_illegal(); return; }
        set_codepage(cp);
        return;
    }
    if (set_word(p, "PATH", &r)) {
        str_copy(opts->path, set_to_text(r), sizeof(opts->path));
        trim_right(opts->path);
        return;
    }
    if (set_word(p, "DEFAULT", &r)) {
        str_copy(opts->default_dir, set_to_text(r), sizeof(opts->default_dir));
        trim_right(opts->default_dir);
        return;
    }
    if (set_word(p, "MARK", &r)) {   /* the date's separator (dBASE IV, FoxPro) */
        r = set_to_text(r);
        if (*r == '"' || *r == '\'') r++;
        opts->mark = *r && *r != '"' && *r != '\'' ? *r : '\0';
        return;
    }
    if (set_word(p, "DELIMITERS", &r)) {
        if (set_word(r, "TO", &r)) {
            if (set_word(r, "DEFAULT", NULL) || *r == '\0') opts->delimiters[0] = '\0';
            else {
                value_t v;
                expr_ctx_t *ctx = cmd_get_expr_ctx();
                if (ast_eval_dynamic(r, ctx, &v) != 0) { set_expr_error(); return; }
                if (v.type != VAL_CHAR) { prog_error(ERR_TYPE_MISMATCH, "Not a Character expression"); return; }
                str_copy(opts->delimiters, val_text(&v), sizeof(opts->delimiters));
            }
            return;
        }
        set_flag(&opts->delimiters_on, r);
        return;
    }
    if (set_word(p, "FIELDS", &r)) {
        if (report_clipper_layout()) { set_syntax(); return; }   /* Clipper has none (its DBU's) */
        if (set_word(r, "TO", &r)) set_fields_to(r);
        else {
            int v = on_off(r);
            if (v >= 0) dbf_view_on = v;
        }
        return;
    }
    if (set_word(p, "FORMAT", &r)) {
        str_copy(opts->format, set_to_text(r), sizeof(opts->format));
        trim_right(opts->format);
        cmd_set_format(opts->format);
        return;
    }

    set_syntax();   /* a setting this program does not have */
}
