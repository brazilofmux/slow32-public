#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <ctype.h>
#include "browse.h"
#include "keys.h"
#include "command.h"
#include "program.h"
#include "screen.h"
#include "codepage.h"
#include "field.h"
#include "util.h"
#include "index.h"
#include "area.h"

#ifdef __slow32__
#include <term.h>
#define HAS_TERM 1
#else
#define HAS_TERM 0
#endif

/* dBase III key codes (must match screen.c definitions) */

/* ------------------------------------------------------------------ */
/*  Shared helpers                                                     */
/* ------------------------------------------------------------------ */

static int total_fields(browse_state_t *bs)
{
    return bs->field_count ? bs->field_count : bs->db->field_count;
}

static int get_field_index(browse_state_t *bs, int i)
{
    return bs->field_count ? bs->field_list[i] : i;
}

/* Navigate to next valid (non-deleted, non-filtered) record.
   Returns 0 on success, -1 if no more records. */
static int nav_next(browse_state_t *bs)
{
    dbf_t *db = bs->db;
    index_t *idx = cmd_controlling_index();
    int i;
    for (i = 0; i < (int)db->record_count + 1; i++) {
        int rc;
        if (idx) {
            rc = index_next(idx);
            if (rc != 0) return -1;
            uint32_t r = index_current_recno(idx);
            if (r == 0) return -1;
            dbf_read_record(db, r);
        } else {
            if (db->current_record >= db->record_count) return -1;
            dbf_read_record(db, db->current_record + 1);
        }
        if (!cmd_skip_deleted(db->record_buf) && cmd_check_filter(db))
            return 0;
    }
    return -1;
}

/* Navigate to previous valid record. */
static int nav_prev(browse_state_t *bs)
{
    dbf_t *db = bs->db;
    index_t *idx = cmd_controlling_index();
    int i;
    for (i = 0; i < (int)db->record_count + 1; i++) {
        int rc;
        if (idx) {
            rc = index_prev(idx);
            if (rc != 0) return -1;
            uint32_t r = index_current_recno(idx);
            if (r == 0) return -1;
            dbf_read_record(db, r);
        } else {
            if (db->current_record <= 1) return -1;
            dbf_read_record(db, db->current_record - 1);
        }
        if (!cmd_skip_deleted(db->record_buf) && cmd_check_filter(db))
            return 0;
    }
    return -1;
}

/* Go to first valid record */
static int nav_top(browse_state_t *bs)
{
    dbf_t *db = bs->db;
    index_t *idx = cmd_controlling_index();
    if (idx) {
        index_top(idx);
        uint32_t r = index_current_recno(idx);
        if (r == 0) return -1;
        dbf_read_record(db, r);
    } else {
        if (db->record_count == 0) return -1;
        dbf_read_record(db, 1);
    }
    if (!cmd_skip_deleted(db->record_buf) && cmd_check_filter(db))
        return 0;
    return nav_next(bs);
}


/* ------------------------------------------------------------------ */
/*  EDIT (single-record vertical view)                                 */
/* ------------------------------------------------------------------ */

#if HAS_TERM
/* dBASE III's EDIT, a READ of the record's fields: "Record No." on row 0
 * ("Del" at column 42 for a deleted record), SET MENU's help box on rows
 * 1 to 6, then a field to a row, its name at column 0 and its GET at
 * column 12 (a memo "memo").  The READ's end says where to go: PgDn, or
 * past the last field, the next record (past the last record EDIT ends,
 * at the end of the file); PgUp, or Up from the first field, the one
 * before (EDIT ends at the first); Ctrl-End or Ctrl-W ends EDIT; Esc ends
 * it with the record as it was, every field.  Ctrl-U deletes the record,
 * or recalls it. */
/* SET MENU's box: CP437, as dBASE III draws it (the arrows are 0x18 to
 * 0x1B); its two border rows drawn by edit_menu_border() */
static const char *const edit_menu[4] = {
    "\xBA" " CURSOR   <-- --> " "\xBA" "         UP   DOWN   " "\xBA" "    DELETE    " "\xBA" " Insert Mode:  Ins  " "\xBA",
    "\xBA" "  Char:     " "\x1B" "  " "\x1A" "  " "\xBA" " Field:   " "\x18" "     " "\x19" "    " "\xBA" " Char:   Del  " "\xBA" " Exit/Save:   ^End  " "\xBA",
    "\xBA" "  Word:  Home End " "\xBA" " Page:  PgUp  PgDn   " "\xBA" " Field:  ^Y   " "\xBA" " Abort:        Esc  " "\xBA",
    "\xBA" "                  " "\xBA" " Help:   F1          " "\xBA" " Record: ^U   " "\xBA" " Memo:        ^Home " "\xBA",
};

/* The box's CP437 text: the arrows are control bytes to the terminal, so
 * their code points in UTF-8, and ^ v > < in CP437 */
static void put_437(const char *s) {
    static const unsigned arrows[4] = { 0x2191, 0x2193, 0x2192, 0x2190 };   /* 0x18 to 0x1B */
    for (; *s; s++) {
        unsigned char b = (unsigned char)*s;
        if (b >= 0x18 && b <= 0x1B)
            screen_tputc(cp_current() == CP_UTF8 ? (int)arrows[b - 0x18] : "^v><"[b - 0x18]);
        else
            screen_tputc(cp_char_437(b));
    }
}

/* A border row: left corner, the four sections' rules, the joins between */
static void edit_menu_border(unsigned char left, unsigned char join, unsigned char right) {
    static const int widths[4] = { 18, 21, 14, 20 };
    int k, i;
    screen_tputc(cp_char_437(left));
    for (k = 0; k < 4; k++) {
        for (i = 0; i < widths[k]; i++) screen_tputc(cp_char_437(0xCD));
        screen_tputc(cp_char_437(k < 3 ? join : right));
    }
}

static dbf_t *edit_db;

static void edit_paint_status(dbf_t *db) {
    char hdr[32];
    snprintf(hdr, sizeof(hdr), "Record No.%7u", (unsigned)db->current_record);
    screen_tgoto(0, 0);
    screen_tputs(hdr);
    screen_tgoto(0, 42);
    screen_tputs(db->record_buf[0] == '*' ? "Del" : "   ");
}

static int edit_key(int key) {
    if (key != K_CTRL_U || !edit_db) return 0;
    edit_db->record_buf[0] = edit_db->record_buf[0] == '*' ? ' ' : '*';
    edit_db->record_dirty = 1;
    {
        int r = screen_get_row(), c = screen_get_col();
        edit_paint_status(edit_db);
        screen_tgoto(r, c);
    }
    return 1;
}

/* Esc: the record as it was, every field (its index keys with it) */
static void edit_restore(dbf_t *db, const unsigned char *orig) {
    char keys[MAX_INDEXES][MAX_INDEX_KEY + 1];
    if (memcmp(orig, db->record_buf, db->record_size) == 0) return;
    cmd_indexes_capture_keys(db, keys);
    memcpy(db->record_buf, orig, db->record_size);
    db->record_dirty = 1;
    cmd_indexes_update_current(db, keys);
    dbf_flush_record(db);
}

static void cmd_edit_impl(dbf_t *db, const char *args)
{
    browse_state_t bs;
    int nf, menu, top, page = 0, npages = 1;
    unsigned char *orig;
    const set_options_t *so = cmd_get_set_opts();
    const char *fmt = val_dbase_widths() ? area_get_current()->format : NULL;

    memset(&bs, 0, sizeof(bs));
    bs.db = db;
    bs.is_edit = 1;
    bs.field_count = 0; /* all fields */
    menu = so ? so->menu : 1;
    top = menu ? 7 : 1;

    /* Parse optional record number */
    if (args && args[0]) {
        const char *p = skip_ws(args);
        if (*p >= '0' && *p <= '9') {
            uint32_t recno = (uint32_t)atoi(p);
            if (recno >= 1 && recno <= db->record_count)
                dbf_read_record(db, recno);
        }
    }

    /* Position at first valid record if needed */
    if (db->current_record == 0 || db->current_record > db->record_count || db->record_count == 0) {
        if (nav_top(&bs) != 0) {
            prog_error(ERR_RECORD_RANGE, "No records");
            return;
        }
    }
    cmd_follow_relations();
    orig = malloc(db->record_size);
    if (!orig) return;
    nf = total_fields(&bs);
    if (fmt) npages = cmd_format_pages(fmt);

    for (;;) {
        int i, code;
        memcpy(orig, db->record_buf, db->record_size);
        if (fmt) {
            /* a format open (dBASE III): its pages and nothing else; past
             * the last page the next record, before the first the one
             * before */
            cmd_format_page(fmt, page);
            edit_db = db;
            screen_set_read_key_hook(edit_key);
            screen_read();
            screen_set_read_key_hook(NULL);
            edit_db = NULL;
            code = screen_readkey() & 0xFF;
            if (code == 12) { edit_restore(db, orig); break; }
            if (db->record_dirty) dbf_flush_record(db);
            if (code == 14) break;
            if (code == 6 || code == 4) {
                if (page > 0) { page--; continue; }
                if (nav_prev(&bs) != 0) break;
            } else {
                if (page + 1 < npages) { page++; continue; }
                page = 0;
                if (nav_next(&bs) != 0) { cmd_api_skip("1"); break; }
            }
            cmd_follow_relations();
            continue;
        }
        screen_clear_gets();
        screen_tclear(0);
        edit_paint_status(db);
        if (menu) {
            screen_tgoto(1, 0);
            edit_menu_border(0xC9, 0xCB, 0xBB);
            for (i = 0; i < 4; i++) { screen_tgoto(2 + i, 0); put_437(edit_menu[i]); }
            screen_tgoto(6, 0);
            edit_menu_border(0xC8, 0xCA, 0xBC);
        }
        for (i = 0; i < nf && top + i < 24; i++) {
            int fi = get_field_index(&bs, i);
            screen_tgoto(top + i, 0);
            screen_tputs(db->fields[fi].name);
            if (db->fields[fi].type == 'M')
                screen_get_text(top + i, 12, "memo");   /* a stop, as dBASE III's EDIT has it */
            else
                screen_get_field(top + i, 12, db->fields[fi].name, NULL);
        }
        edit_db = db;
        screen_set_read_key_hook(edit_key);
        screen_read();
        screen_set_read_key_hook(NULL);
        edit_db = NULL;
        code = screen_readkey() & 0xFF;
        if (code == 12) { edit_restore(db, orig); break; }
        if (db->record_dirty) dbf_flush_record(db);   /* Ctrl-U's mark */
        if (code == 14) break;
        if (code == 6 || code == 4) {
            if (nav_prev(&bs) != 0) break;
        } else if (nav_next(&bs) != 0) {
            cmd_api_skip("1");   /* past the last: the end of the file */
            break;
        }
        cmd_follow_relations();
    }
    free(orig);
    screen_clear_gets();
    /* the screen left as it is, row 0's record number gone and the
     * cursor home, as dBASE III leaves it (with a format, the cursor
     * where the READ left it) */
    if (!fmt) {
        screen_tgoto(0, 0);
        screen_tclear(1);
        screen_tgoto(0, 0);
    }
}
#endif /* HAS_TERM */

void cmd_edit(dbf_t *db, const char *args)
{
    cmd_ctx_setup();
    if (!dbf_is_open(db)) {
        printf("No database in use.\n");
        return;
    }
#if HAS_TERM
    if (!screen_term_available()) {
        printf("EDIT requires terminal mode.\n");
        return;
    }
    cmd_edit_impl(db, args);
#else
    (void)args;
    printf("EDIT requires terminal mode.\n");
#endif
}

/* ------------------------------------------------------------------ */
/*  BROWSE (spreadsheet grid view)                                     */
/* ------------------------------------------------------------------ */

#if HAS_TERM
/* dBASE III's BROWSE: a record to a row under a row of the fields' names
 * (each padded with dashes to its column), SET MENU's help box above them
 * on rows 1 to 6, the status bar on row 22 and "View and edit fields." on
 * row 24.  The rows end at row 18.  The current record's fields are the
 * GETs of a READ; the keys it does not take move about the table: Up and
 * Down a record (the page scrolled a row at its top and bottom), PgUp and
 * PgDn a page less a row, Home and End a field (past the row's first or
 * last, the record before or after, the same field), Enter or Right past
 * the last field the next record, Ctrl-Left and Ctrl-Right pan a field
 * (the last field once in view, no further), Ctrl-U deletes or recalls,
 * Ins on the status bar, F1 the help box on or off, Ctrl-End ends BROWSE
 * and Esc ends it with the record's changes dropped.  Not here: the
 * options menu of Ctrl-Home, and Down past the last record's offer to
 * add new ones. */
static const char *const browse_menu[4] = {
    "\xBA" " CURSOR   <-- --> " "\xBA" "         UP   DOWN   " "\xBA" "    DELETE    " "\xBA" " Insert Mode:  Ins  " "\xBA",
    "\xBA" "  Char:     " "\x1B" "  " "\x1A" "  " "\xBA" " Record:  " "\x18" "     " "\x19" "    " "\xBA" " Char:   Del  " "\xBA" " Exit:        ^End  " "\xBA",
    "\xBA" "  Field: Home End " "\xBA" " Page:  PgUp  PgDn   " "\xBA" " Field:  ^Y   " "\xBA" " Abort:        Esc  " "\xBA",
    "\xBA" "  Pan:     ^" "\x1B" " ^" "\x1A" "  " "\xBA" " Help:   F1          " "\xBA" " Record: ^U   " "\xBA" " Set Options: ^Home " "\xBA",
};

#define BROWSE_LAST_ROW 18

typedef struct {
    browse_state_t bs;          /* the table and the FIELDS list (nav_*) */
    int nf;                     /* fields browsed */
    int lock, freeze, width;    /* LOCK n, FREEZE's field (-1: none), WIDTH n (0: none) */
    int first;                  /* the first field after the locked ones */
    int vis[DBF_MAX_FIELDS], nvis;   /* the fields in view, in order */
    int x[DBF_MAX_FIELDS];      /* a field's column (by field, -1 not in view) */
    int menu, head, nrows;      /* help box, the names' row, the records' rows */
    uint32_t recs[BROWSE_MAX_ROWS];
    int nrecs, row;             /* records shown, the current one's row */
    int cf;                     /* the current field */
    int quit;                   /* a key that ended the READ, by the hook */
} brw_t;

static brw_t *brw;   /* the BROWSE whose READ the hook serves */

/* A field's GET as BROWSE shows it: its picture (WIDTH's window on a
 * string) and its width in columns */
static int brw_field_width(const brw_t *b, int fi, char *pic, int size) {
    dbf_t *db = b->bs.db;
    const set_options_t *so = cmd_get_set_opts();
    int w = db->fields[fi].length;
    if (pic) pic[0] = '\0';
    switch (db->fields[fi].type) {
    case 'C':
        if (b->width > 0 && b->width < w) {
            if (pic) snprintf(pic, (size_t)size, "@S%d", b->width);
            w = b->width;
        }
        break;
    case 'D': w = so && so->century ? 10 : 8; break;
    case 'L': w = 1; break;
    case 'M': w = 4; break;
    }
    return w;
}

static int brw_col_width(const brw_t *b, int fi) {
    int w = brw_field_width(b, fi, NULL, 0), n = (int)strlen(b->bs.db->fields[fi].name);
    return w > n ? w : n;
}

/* The fields in view: the locked ones, then from the first on while a
 * column fits the screen's 80 */
static void brw_layout(brw_t *b) {
    int i, xx = 0;
    for (i = 0; i < b->nf; i++) b->x[i] = -1;
    b->nvis = 0;
    for (i = 0; i < b->nf; i++) {
        int fi, w;
        if (i >= b->lock && i < b->first) continue;
        fi = get_field_index(&b->bs, i);
        w = brw_col_width(b, fi);
        if (xx + w > 80 && b->nvis > 0) break;
        b->x[i] = xx;
        b->vis[b->nvis++] = i;
        xx += w + 1;
    }
    if (b->freeze >= 0) b->cf = b->freeze;
    else if (b->x[b->cf] < 0) b->cf = b->cf < b->first ? b->first : b->vis[b->nvis - 1];
}

static void brw_paint_status(const brw_t *b) {
    dbf_t *db = b->bs.db;
    char rec[32], line[128];
    const char *alias = area_get_current()->alias;
    int r = screen_get_row(), c = screen_get_col();
    if (db->current_record == 0 || db->current_record > db->record_count)
        snprintf(rec, sizeof(rec), "Rec: EOF/%u", (unsigned)db->record_count);
    else
        snprintf(rec, sizeof(rec), "Rec: %u/%u", (unsigned)db->current_record, (unsigned)db->record_count);
    screen_tgoto(22, 0);
    snprintf(line, sizeof(line), "%-16s" "\xBA" "<C:>" "\xBA" "%-23.23s" "\xBA" "%-19.19s" "\xBA" "%-3s%-3s" "\xBA",
             "BROWSE", alias, rec, screen_insert_mode() ? "Ins" : "",
             db->record_buf[0] == '*' ? "Del" : "");
    put_437(line);
    screen_tgoto(r, c);
}

/* A row blank: spaces, not the terminal's clear -- in a buffered update
 * a run of clears becomes a clear of the whole screen */
static void brw_blank(int row) {
    int c;
    screen_tgoto(row, 0);
    for (c = 0; c < 80; c++) screen_tputc(' ');
}

/* The names' row and every record's, the current one's fields left to
 * the READ */
static void brw_paint(brw_t *b) {
    dbf_t *db = b->bs.db;
    uint32_t cur = db->current_record;
    int r, k;
    term_begin_update();
    brw_blank(b->head);
    for (k = 0; k < b->nvis; k++) {
        int fi = get_field_index(&b->bs, b->vis[k]), w = brw_col_width(b, fi), n;
        const char *name = db->fields[fi].name;
        screen_tgoto(b->head, b->x[b->vis[k]]);
        screen_tputs(name);
        for (n = (int)strlen(name); n < w; n++) screen_tputc('-');
    }
    for (r = 0; r < b->nrows; r++) {
        brw_blank(b->head + 1 + r);
        if (r >= b->nrecs) continue;
        dbf_read_record(db, b->recs[r]);
        for (k = 0; k < b->nvis; k++) {
            int fi = get_field_index(&b->bs, b->vis[k]);
            char pic[16];
            brw_field_width(b, fi, pic, sizeof(pic));
            if (db->fields[fi].type == 'M') {
                screen_tgoto(b->head + 1 + r, b->x[b->vis[k]]);
                screen_tputs("memo");
            } else {
                screen_get_field(b->head + 1 + r, b->x[b->vis[k]], db->fields[fi].name, pic[0] ? pic : NULL);
                screen_clear_gets();
            }
        }
    }
    dbf_read_record(db, cur);
    cmd_sync_index(db);
    term_end_update();
}

/* The page from its top record: as many as there are rows */
static void brw_fill(brw_t *b, uint32_t top) {
    dbf_t *db = b->bs.db;
    uint32_t cur = db->current_record;
    int r;
    dbf_read_record(db, top);
    cmd_sync_index(db);
    b->nrecs = 0;
    b->recs[b->nrecs++] = top;
    while (b->nrecs < b->nrows && nav_next(&b->bs) == 0)
        b->recs[b->nrecs++] = db->current_record;
    dbf_read_record(db, cur);
    cmd_sync_index(db);
    b->row = -1;
    for (r = 0; r < b->nrecs; r++)
        if (b->recs[r] == cur) { b->row = r; break; }
    if (b->row < 0) {   /* not on the page (a key that moved it): it heads one */
        if (top != cur) { brw_fill(b, cur); return; }
        b->row = 0;
    }
}

/* n records on (or back), stopping at the last (the first): how many */
static void brw_goto(brw_t *b, uint32_t rec) {
    dbf_read_record(b->bs.db, rec);
    cmd_sync_index(b->bs.db);
}

static int brw_step(brw_t *b, int n) {
    int k, m = n < 0 ? -n : n;
    for (k = 0; k < m; k++) {
        uint32_t at = b->bs.db->current_record;
        if ((n < 0 ? nav_prev(&b->bs) : nav_next(&b->bs)) != 0) {
            brw_goto(b, at);   /* a failed step may have read past a filter's records */
            break;
        }
    }
    return k;
}

/* The keys BROWSE takes from its READ: 1 taken, 2 the READ ends there */
static int brw_key(int key) {
    brw_t *b = brw;
    dbf_t *db;
    int g, pos, width;
    if (!b) return 0;
    db = b->bs.db;
    screen_read_cursor(&g, &pos, &width);
    switch (key) {
    case KEY_NONE:   /* the input has ended: BROWSE ends where it is */
        b->quit = key;
        return 2;
    case K_CTRL_U:
        db->record_buf[0] = db->record_buf[0] == '*' ? ' ' : '*';
        db->record_dirty = 1;
        brw_paint_status(b);
        return 1;
    case K_INS:
        screen_insert_toggle();
        brw_paint_status(b);
        return 1;
    case K_CTRL_HOME:
        return 1;
    case K_UP: case K_DOWN: case K_HOME: case K_END:
    case K_CTRL_LEFT: case K_CTRL_RIGHT: case K_F1:
        b->quit = key;
        return 2;
    }
    return 0;
}

static void cmd_browse_impl(dbf_t *db, const char *args)
{
    brw_t b;
    unsigned char *orig;
    uint32_t orig_rec = 0;
    const set_options_t *so = cmd_get_set_opts();
    int i, pos = -1, done = 0;

    memset(&b, 0, sizeof(b));
    b.bs.db = db;
    b.freeze = -1;

    /* BROWSE [FIELDS list] [LOCK n] [FREEZE field] [WIDTH n]
     * [NOFOLLOW] [NOMENU] [NOAPPEND] */
    if (args) {
        const char *p = skip_ws(args);
        char freeze[DBF_MAX_FIELD_NAME + 1] = "";
        while (*p) {
            char word[32];
            int k = 0;
            while (*p && *p != ' ' && *p != ',' && k < 31) word[k++] = (char)toupper((unsigned char)*p++);
            word[k] = '\0';
            p = skip_ws(p);
            if (strcmp(word, "FIELDS") == 0) {
                for (;;) {
                    char name[DBF_MAX_FIELD_NAME + 1];
                    int fi, n = 0;
                    while (*p && *p != ' ' && *p != ',' && n < DBF_MAX_FIELD_NAME) name[n++] = *p++;
                    name[n] = '\0';
                    p = skip_ws(p);
                    if (!name[0]) break;
                    fi = dbf_find_field(db, name);
                    if (fi < 0) { prog_error_fmt(ERR_VAR_NOT_FOUND, "Variable not found: %s", name); return; }
                    if (b.bs.field_count < DBF_MAX_FIELDS) b.bs.field_list[b.bs.field_count++] = fi;
                    if (*p != ',') break;
                    p = skip_ws(p + 1);
                }
            } else if (strcmp(word, "LOCK") == 0) {
                b.lock = atoi(p);
                while (*p && *p != ' ') p++;
            } else if (strcmp(word, "WIDTH") == 0) {
                b.width = atoi(p);
                while (*p && *p != ' ') p++;
            } else if (strcmp(word, "FREEZE") == 0) {
                int n = 0;
                while (*p && *p != ' ' && n < DBF_MAX_FIELD_NAME) freeze[n++] = *p++;
                freeze[n] = '\0';
            } else if (strcmp(word, "NOFOLLOW") && strcmp(word, "NOMENU") && strcmp(word, "NOAPPEND")) {
                prog_error(ERR_SYNTAX, "Syntax error");
                return;
            }
            p = skip_ws(p);
        }
        b.nf = total_fields(&b.bs);
        if (freeze[0]) {
            int fi = dbf_find_field(db, freeze);
            for (i = 0; i < b.nf; i++)
                if (get_field_index(&b.bs, i) == fi) b.freeze = i;
            if (b.freeze < 0) { prog_error_fmt(ERR_VAR_NOT_FOUND, "Variable not found: %s", freeze); return; }
        }
    }
    b.nf = total_fields(&b.bs);
    if (b.nf == 0) return;
    if (b.lock < 0) b.lock = 0;
    if (b.lock > b.nf) b.lock = b.nf;
    b.first = b.lock < b.nf ? b.lock : b.nf - 1;
    b.cf = b.freeze >= 0 ? b.freeze : 0;

    /* the current record heads the page */
    if (db->current_record == 0 || db->current_record > db->record_count ||
        cmd_skip_deleted(db->record_buf) || !cmd_check_filter(db)) {
        if (nav_top(&b.bs) != 0)
            return;   /* no record to show: dBASE III's BROWSE returns, the screen as it was */
    }
    cmd_sync_index(db);
    cmd_follow_relations();
    orig = malloc(db->record_size);
    if (!orig) return;

    b.menu = so ? so->menu : 1;
    screen_set_raw(1);
    for (;;) {   /* the screen whole: at the start, and after F1 */
        screen_tclear(0);
        if (b.menu) {
            screen_tgoto(1, 0);
            edit_menu_border(0xC9, 0xCB, 0xBB);
            for (i = 0; i < 4; i++) { screen_tgoto(2 + i, 0); put_437(browse_menu[i]); }
            screen_tgoto(6, 0);
            edit_menu_border(0xC8, 0xCA, 0xBC);
        }
        b.head = b.menu ? 7 : 1;
        b.nrows = BROWSE_LAST_ROW - b.head;
        screen_tgoto(24, 29);
        screen_tputs("View and edit fields.");
        brw_layout(&b);
        brw_fill(&b, b.nrecs ? b.recs[0] : db->current_record);

        for (;;) {
            int g, n, key, gi = 0, ngets = 0, past, row = b.head + 1 + b.row;
            uint32_t cur = db->current_record;
            if (orig_rec != cur) { memcpy(orig, db->record_buf, db->record_size); orig_rec = cur; }
            brw_paint(&b);
            brw_paint_status(&b);
            /* the current record's fields, its GETs */
            screen_clear_gets();
            for (i = 0; i < b.nvis; i++) {
                int f = b.vis[i], fi = get_field_index(&b.bs, f);
                char pic[16];
                if (b.freeze >= 0 && f != b.freeze) continue;
                if (f == b.cf) gi = ngets;
                brw_field_width(&b, fi, pic, sizeof(pic));
                if (db->fields[fi].type == 'M') screen_get_text(row, b.x[f], "memo");
                else screen_get_field(row, b.x[f], db->fields[fi].name, pic[0] ? pic : NULL);
                ngets++;
            }
            screen_set_read_start(gi, pos);
            pos = -1;
            b.quit = 0;
            brw = &b;
            screen_set_read_key_hook(brw_key);
            screen_read();
            screen_set_read_key_hook(NULL);
            brw = NULL;
            screen_read_end(&g, &n);
            past = g >= ngets;
            key = b.quit ? b.quit : screen_lastkey();
            screen_clear_gets();
            if (key == KEY_NONE) {   /* no key will come: BROWSE ends, as Ctrl-End */
                if (db->record_dirty) dbf_flush_record(db);
                done = 1;
                break;
            }
            if (key == 27 || key == K_ESC) {   /* the record as it was */
                edit_restore(db, orig);
                done = 1;
                break;
            }
            if (db->record_dirty) dbf_flush_record(db);
            /* the field the READ ended in */
            if (g >= ngets) g = ngets - 1;   /* past the last: the last */
            if (g >= 0) {
                int k = 0;
                for (i = 0; i < b.nvis; i++) {
                    if (b.freeze >= 0 && b.vis[i] != b.freeze) continue;
                    if (k++ == g) { b.cf = b.vis[i]; break; }
                }
            }
            if (key == K_CTRL_W) { done = 1; break; }
            if (key == K_F1) { b.menu = !b.menu; break; }
            if (key == K_CTRL_RIGHT || key == K_CTRL_LEFT) {
                if (key == K_CTRL_LEFT && b.first > b.lock) b.first--;
                if (key == K_CTRL_RIGHT && b.x[b.nf - 1] < 0) b.first++;
                brw_layout(&b);
                brw_fill(&b, b.recs[0]);
                continue;
            }
            if (key == K_HOME || key == K_END) {
                /* a field on; past the row's ends a record, the same field */
                int at = 0, d = key == K_HOME ? -1 : 1;
                for (i = 0; i < b.nvis; i++) if (b.vis[i] == b.cf) at = i;
                if (b.freeze < 0 && at + d >= 0 && at + d < b.nvis) { b.cf = b.vis[at + d]; continue; }
                key = d < 0 ? K_UP : K_DOWN;
            }
            if (key == K_LEFT && g <= 0) key = K_UP;   /* before the row's first field */
            if (key == K_UP) {
                if (brw_step(&b, -1) == 0) { pos = 0; continue; }
                brw_fill(&b, b.row > 0 ? b.recs[0] : db->current_record);
            } else if (key == K_PGUP || key == K_PGDN) {
                int d = key == K_PGUP ? -1 : 1, step = b.nrows - 1;
                uint32_t to;
                brw_step(&b, d * step);
                to = db->current_record;
                brw_goto(&b, b.recs[0]);
                brw_step(&b, d * step);
                {
                    uint32_t top = db->current_record;
                    brw_goto(&b, to);
                    brw_fill(&b, top);
                }
            } else if (key == K_DOWN || past) {
                /* Down, Enter or Right past the last field: the next record */
                if (brw_step(&b, 1) == 0) { pos = 0; continue; }
                brw_fill(&b, b.row < b.nrecs - 1 ? b.recs[0] : b.recs[1 < b.nrecs ? 1 : 0]);
            } else {
                brw_fill(&b, b.recs[0]);   /* a change that moved the record in its index */
            }
            cmd_follow_relations();
        }
        if (done) break;
    }
    free(orig);
    screen_set_raw(0);
    /* the screen cleared, the cursor home, as dBASE III leaves it */
    screen_tclear(0);
    screen_tgoto(0, 0);
}
#endif /* HAS_TERM */

void cmd_browse(dbf_t *db, const char *args)
{
    cmd_ctx_setup();
    if (!dbf_is_open(db)) {
        printf("No database in use.\n");
        return;
    }
#if HAS_TERM
    if (!screen_term_available()) {
        printf("BROWSE requires terminal mode.\n");
        return;
    }
    cmd_browse_impl(db, args);
#else
    (void)args;
    printf("BROWSE requires terminal mode.\n");
#endif
}
