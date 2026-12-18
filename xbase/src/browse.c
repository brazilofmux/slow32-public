#include <stdio.h>
#include <string.h>
#include <stdlib.h>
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

/* Go to last valid record */
static int nav_bottom(browse_state_t *bs)
{
    dbf_t *db = bs->db;
    index_t *idx = cmd_controlling_index();
    if (idx) {
        index_bottom(idx);
        uint32_t r = index_current_recno(idx);
        if (r == 0) return -1;
        dbf_read_record(db, r);
    } else {
        if (db->record_count == 0) return -1;
        dbf_read_record(db, db->record_count);
    }
    if (!cmd_skip_deleted(db->record_buf) && cmd_check_filter(db))
        return 0;
    return nav_prev(bs);
}

/* Get display value for a field into buf (max bufsize) */
static void get_field_display(dbf_t *db, int fi, char *buf, int bufsize)
{
    char raw[256];
    dbf_get_field_raw(db, fi, raw, sizeof(raw));
    switch (db->fields[fi].type) {
    case 'C': snprintf(buf, (size_t)bufsize, "%s", raw); break;
    case 'F':
    case 'N': field_display_numeric(buf, raw, db->fields[fi].length); break;
    case 'D': field_display_date(buf, raw); break;
    case 'L': field_display_logical(buf, raw); break;
    case 'M': str_copy(buf, "memo", bufsize); break;
    default:  str_copy(buf, raw, bufsize); break;
    }
}

/* ------------------------------------------------------------------ */
/*  Cell editing (shared by EDIT and BROWSE)                           */
/* ------------------------------------------------------------------ */

#if HAS_TERM
/* Edit a field value in-place on screen.
   screen_row/screen_col: 1-based position on screen.
   width: display width of field.
   trigger_key: 0=Enter (cursor at start), >0=character that started edit.
   Returns 1 if accepted, 0 if cancelled. */
static int edit_cell(browse_state_t *bs, int field_idx,
                     int screen_row, int screen_col, int width, int trigger_key)
{
    dbf_t *db = bs->db;
    char buf[256];
    char original[256];
    int pos, len;
    char type = db->fields[field_idx].type;
    int flen = db->fields[field_idx].length;

    if (type == 'M') return 0; /* memo not editable */

    /* Get current value */
    get_field_display(db, field_idx, buf, sizeof(buf));
    trim_right(buf);
    str_copy(original, buf, sizeof(original));

    if (width > flen) width = flen;
    if (width > 250) width = 250;

    /* The value edited as characters (codepage.h): a byte each in CP437,
     * a code point in UTF-8; the field holds flen bytes of them */
    {
    unsigned cb[256];
    int n = 0, bi = 0, blen = (int)strlen(buf);
    while (bi < blen && n < 255) bi += cp_decode(buf + bi, blen - bi, &cb[n++]);

    if (trigger_key > 0 && cp_key_char(trigger_key) >= 0 && cp_key_char(trigger_key) != 127) {
        /* Start with the trigger character */
        cb[0] = (unsigned)cp_key_char(trigger_key);
        n = 1;
        pos = 1;
    } else {
        pos = n;
    }

    for (;;) {
        int key, i, cols = 0;
        /* Draw field value in reverse video */
        term_begin_update();
        screen_tgoto(screen_row, screen_col);
        screen_tattr(7);
        for (i = 0; i < width; i++) screen_tputc(i < n ? (int)cb[i] : ' ');
        /* Position cursor: the width of the characters before it */
        for (i = 0; i < pos && i < n; i++) cols += cp_width(cb[i]);
        screen_tgoto(screen_row, screen_col + cols);
        term_end_update();

        key = screen_getkey();
        if (key == KEY_NONE) break;

        if (key == 27) { /* Escape - cancel */
            str_copy(buf, original, sizeof(buf));
            /* Redraw original */
            len = (int)strlen(buf);
            screen_tgoto(screen_row, screen_col);
            screen_tattr(0);
            {
                int k = 0, c = 0;
                unsigned ch;
                for (i = 0; i < width; i++) {
                    if (k < len) { k += cp_decode(buf + k, len - k, &ch); c = (int)ch; }
                    else c = ' ';
                    screen_tputc(c);
                }
            }

            return 0;
        }

        if (key == 13 || key == 10 || key == 9 ||
            key == K_UP || key == K_DOWN) {
            /* Accept — restore normal attribute before returning */
            screen_tattr(0);
            break;
        }

        if (key == 8) { /* Backspace */
            if (pos > 0) {
                memmove(cb + pos - 1, cb + pos, (size_t)(n - pos) * sizeof cb[0]);
                n--;
                pos--;
            }
            continue;
        }

        if (key == K_LEFT) {
            if (pos > 0) pos--;
            continue;
        }
        if (key == K_RIGHT) {
            if (pos < n) pos++;
            continue;
        }
        if (key == K_HOME) { pos = 0; continue; }
        if (key == K_END)  { pos = n; continue; }
        if (key == K_DEL) {
            if (pos < n) {
                memmove(cb + pos, cb + pos + 1, (size_t)(n - pos - 1) * sizeof cb[0]);
                n--;
            }
            continue;
        }

        /* Type-specific input validation */
        if (cp_key_char(key) >= 0) {
            unsigned ch = (unsigned)cp_key_char(key);
            char e[4];
            int bytes = 0;
            if (type == 'L') {
                /* Toggle T/F */
                if (key == 'T' || key == 't' || key == 'Y' || key == 'y')
                    cb[0] = 'T', n = 1;
                else if (key == 'F' || key == 'f' || key == 'N' || key == 'n')
                    cb[0] = 'F', n = 1;
                pos = 1;
                continue;
            }
            if (type == 'N') {
                if (key != '-' && key != '.' && key != ' ' &&
                    (key < '0' || key > '9')) continue;
            }
            for (i = 0; i < n; i++) bytes += cp_encode(cb[i], e);
            /* Insert character if room: the field's bytes */
            if (bytes + cp_encode(ch, e) <= flen && n < 255) {
                memmove(cb + pos + 1, cb + pos, (size_t)(n - pos) * sizeof cb[0]);
                cb[pos] = ch;
                n++;
                pos++;
            } else if (pos < n) {
                /* Overwrite mode at capacity */
                if (bytes - cp_encode(cb[pos], e) + cp_encode(ch, e) <= flen) {
                    cb[pos] = ch;
                    pos++;
                }
            }
        }
    }
    {   /* the characters as the field's text again */
        int i, k = 0;
        for (i = 0; i < n && k < (int)sizeof(buf) - 5; i++) k += cp_encode(cb[i], buf + k);
        buf[k] = '\0';
    }
    }

    /* Accept: format and store */
    {
        char formatted[256];
        int ok = 0;
        char old_keys[MAX_INDEXES][MAX_INDEX_KEY + 1];

        switch (type) {
        case 'C':
            ok = (field_format_char(formatted, flen, buf) == 0);
            break;
        case 'F':
        case 'N':
            ok = (field_format_numeric(formatted, flen,
                    db->fields[field_idx].decimals, buf) == 0);
            break;
        case 'D':
            ok = (field_format_date(formatted, buf) == 0);
            break;
        case 'L':
            ok = (field_format_logical(formatted, buf) == 0);
            break;
        default:
            ok = 0;
            break;
        }

        if (!ok) return 0;

        cmd_indexes_capture_keys(db, old_keys);
        dbf_set_field_raw(db, field_idx, formatted);
        if (cmd_indexes_update_current(db, old_keys) < 0) {
            /* Revert on uniqueness violation */
            char old_fmt[256];
            switch (type) {
            case 'C': field_format_char(old_fmt, flen, original); break;
            case 'F':
            case 'N': field_format_numeric(old_fmt, flen,
                        db->fields[field_idx].decimals, original); break;
            case 'D': field_format_date(old_fmt, original); break;
            case 'L': field_format_logical(old_fmt, original); break;
            default: old_fmt[0] = '\0'; break;
            }
            dbf_set_field_raw(db, field_idx, old_fmt);
            return 0;
        }
        dbf_flush_record(db);
    }
    return 1;
}
#endif /* HAS_TERM */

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
            if (db->fields[fi].type == 'M') {
                screen_tgoto(top + i, 12);
                screen_tputs("memo");
            } else {
                screen_get_field(top + i, 12, db->fields[fi].name);
            }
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
static void compute_columns(browse_state_t *bs)
{
    int x = 1;
    int nf = total_fields(bs);
    bs->num_visible_cols = 0;
    {
        int i;
        for (i = bs->first_field; i < nf; i++) {
            int fi = get_field_index(bs, i);
            int w = cmd_field_display_width(bs->db, fi);
            if (x + w > bs->screen_cols && bs->num_visible_cols > 0) break;
            bs->col_x[bs->num_visible_cols] = x;
            bs->col_w[bs->num_visible_cols] = w;
            bs->num_visible_cols++;
            x += w + 1; /* +1 for column gap */
        }
    }
}

/* Fill visible_recnos from current position going forward.
   Returns number of records filled. */
static int fill_page_forward(browse_state_t *bs, int count)
{
    dbf_t *db = bs->db;
    int filled = 0;

    if (db->current_record == 0) {
        if (nav_top(bs) != 0) return 0;
    }

    /* First record is current */
    if (!cmd_skip_deleted(db->record_buf) && cmd_check_filter(db)) {
        bs->visible_recnos[filled++] = db->current_record;
    }

    while (filled < count) {
        uint32_t save = db->current_record;
        if (nav_next(bs) != 0) {
            dbf_read_record(db, save);
            break;
        }
        bs->visible_recnos[filled++] = db->current_record;
    }

    bs->visible_count = filled;
    return filled;
}

static void browse_paint_headers(browse_state_t *bs)
{
    int c;
    /* Row 1: field names */
    screen_tgoto(1, 1);
    screen_tattr(7);
    {
        int i;
        for (i = 0; i < bs->screen_cols; i++) screen_tputc(' ');
    }
    for (c = 0; c < bs->num_visible_cols; c++) {
        int fi = get_field_index(bs, bs->first_field + c);
        screen_tgoto(1, bs->col_x[c]);
        {
            char tmp[64];
            snprintf(tmp, sizeof(tmp), "%-*.*s", bs->col_w[c], bs->col_w[c], bs->db->fields[fi].name);
            screen_tputs(tmp);
        }
    }
    screen_tattr(0);

    /* Row 2: separator line */
    screen_tgoto(2, 1);
    {
        int i;
        for (i = 0; i < bs->screen_cols; i++) screen_tputc('-');
    }
}

static void browse_paint_row(browse_state_t *bs, int row, int highlight_col)
{
    int c;
    int screen_row = row + 3;

    screen_tgoto(screen_row, 1);
    screen_tclear(1);

    if (row >= bs->visible_count) return;

    dbf_read_record(bs->db, bs->visible_recnos[row]);

    for (c = 0; c < bs->num_visible_cols; c++) {
        int fi = get_field_index(bs, bs->first_field + c);
        char display[256];
        int dlen, j;

        get_field_display(bs->db, fi, display, sizeof(display));
        trim_right(display);
        dlen = strlen(display);

        screen_tgoto(screen_row, bs->col_x[c]);
        if (row == bs->cur_row && c == (bs->cur_field - bs->first_field))
            screen_tattr(7);

        screen_tputs_cols(display, bs->col_w[c]);

        if (row == bs->cur_row && c == (bs->cur_field - bs->first_field))
            screen_tattr(0);
    }
    (void)highlight_col;
}

static void browse_paint_all_rows(browse_state_t *bs)
{
    int r;
    for (r = 0; r < bs->data_rows; r++)
        browse_paint_row(bs, r, -1);
}

static void browse_paint_status(browse_state_t *bs)
{
    dbf_t *db = bs->db;
    int is_del;
    char status[128];
    int len, i;
    int fi;

    /* Restore current record for status display */
    if (bs->visible_count > 0)
        dbf_read_record(db, bs->visible_recnos[bs->cur_row]);

    is_del = (db->record_buf[0] == '*');
    fi = get_field_index(bs, bs->cur_field);

    snprintf(status, sizeof(status), " Record: %u/%u    %-10s%s",
             db->current_record, db->record_count,
             db->fields[fi].name,
             is_del ? "  *Del*" : "");

    screen_tgoto(bs->screen_rows, 1);
    screen_tattr(7);
    len = strlen(status);
    screen_tputs(status);
    for (i = len; i < bs->screen_cols; i++) screen_tputc(' ');
    screen_tattr(0);
}

static void browse_refill_at_top(browse_state_t *bs)
{
    /* Position to first visible record and refill */
    if (bs->visible_count > 0)
        dbf_read_record(bs->db, bs->visible_recnos[0]);
    fill_page_forward(bs, bs->data_rows);
    if (bs->cur_row >= bs->visible_count)
        bs->cur_row = bs->visible_count > 0 ? bs->visible_count - 1 : 0;
}

static void cmd_browse_impl(dbf_t *db, const char *args)
{
    browse_state_t bs;
    int nf;

    memset(&bs, 0, sizeof(bs));
    bs.db = db;
    bs.is_edit = 0;

    term_get_size(&bs.screen_rows, &bs.screen_cols);
    if (bs.screen_rows < 5) bs.screen_rows = 24;
    if (bs.screen_cols < 20) bs.screen_cols = 80;
    bs.data_rows = bs.screen_rows - 3;
    if (bs.data_rows > BROWSE_MAX_ROWS)
        bs.data_rows = BROWSE_MAX_ROWS;

    /* Parse FIELDS clause */
    if (args && args[0]) {
        const char *p = skip_ws(args);
        char upper[256];
        str_copy(upper, p, sizeof(upper));
        str_upper(upper);
        if (strncmp(upper, "FIELDS", 6) == 0 &&
            (upper[6] == ' ' || upper[6] == '\0')) {
            p = skip_ws(p + 6);
            bs.field_count = 0;
            while (*p && bs.field_count < DBF_MAX_FIELDS) {
                char fname[32];
                int fi;
                int k = 0;
                while (*p && *p != ',' && *p != ' ' && k < 30)
                    fname[k++] = *p++;
                fname[k] = '\0';
                str_upper(fname);
                fi = dbf_find_field(db, fname);
                if (fi >= 0)
                    bs.field_list[bs.field_count++] = fi;
                while (*p == ',' || *p == ' ') p++;
            }
            if (bs.field_count == 0) {
                printf("No valid fields specified.\n");
                return;
            }
        }
    }

    nf = total_fields(&bs);
    if (nf == 0) {
        printf("No fields.\n");
        return;
    }

    /* Position at first record */
    if (db->current_record == 0) {
        if (nav_top(&bs) != 0) {
            prog_error(ERR_RECORD_RANGE, "No records");
            return;
        }
    }
    cmd_follow_relations();

    /* Fill initial page */
    fill_page_forward(&bs, bs.data_rows);
    if (bs.visible_count == 0) {
        prog_error(ERR_RECORD_RANGE, "No records");
        return;
    }

    compute_columns(&bs);

    screen_set_raw(1);
    screen_tclear(0);
    term_begin_update();
    browse_paint_headers(&bs);
    browse_paint_all_rows(&bs);
    browse_paint_status(&bs);
    term_end_update();

    for (;;) {
        int key = screen_getkey();
        if (key == KEY_NONE) break;
        if (key == 27 || key == 23) break; /* Esc or Ctrl-W */

        if (key == K_UP) {
            if (bs.cur_row > 0) {
                int old_row = bs.cur_row;
                bs.cur_row--;
                term_begin_update();
                browse_paint_row(&bs, old_row, -1);
                browse_paint_row(&bs, bs.cur_row, -1);
                browse_paint_status(&bs);
                term_end_update();
            } else {
                /* Scroll up: try to get a previous record */
                uint32_t first = bs.visible_recnos[0];
                dbf_read_record(db, first);
                if (nav_prev(&bs) == 0) {
                    /* Shift all records down, insert new one at top */
                    int j;
                    if (bs.visible_count >= bs.data_rows) bs.visible_count = bs.data_rows;
                    for (j = bs.visible_count - 1; j > 0; j--)
                        bs.visible_recnos[j] = bs.visible_recnos[j - 1];
                    bs.visible_recnos[0] = db->current_record;
                    if (bs.visible_count < bs.data_rows) bs.visible_count++;
                    term_begin_update();
                    browse_paint_all_rows(&bs);
                    browse_paint_status(&bs);
                    term_end_update();
                } else {
                    dbf_read_record(db, first);
                }
            }
        } else if (key == K_DOWN) {
            if (bs.cur_row < bs.visible_count - 1) {
                int old_row = bs.cur_row;
                bs.cur_row++;
                term_begin_update();
                browse_paint_row(&bs, old_row, -1);
                browse_paint_row(&bs, bs.cur_row, -1);
                browse_paint_status(&bs);
                term_end_update();
            } else {
                /* Scroll down: try to get next record */
                uint32_t last = bs.visible_recnos[bs.visible_count - 1];
                dbf_read_record(db, last);
                if (nav_next(&bs) == 0) {
                    uint32_t new_rec = db->current_record;
                    /* Shift up and add at bottom */
                    int j;
                    for (j = 0; j < bs.visible_count - 1; j++)
                        bs.visible_recnos[j] = bs.visible_recnos[j + 1];
                    bs.visible_recnos[bs.visible_count - 1] = new_rec;
                    term_begin_update();
                    browse_paint_all_rows(&bs);
                    browse_paint_status(&bs);
                    term_end_update();
                } else {
                    dbf_read_record(db, last);
                }
            }
        } else if (key == K_LEFT || key == K_SH_TAB) {
            if (bs.cur_field > 0) {
                int old_col = bs.cur_field - bs.first_field;
                bs.cur_field--;
                term_begin_update();
                if (bs.cur_field < bs.first_field) {
                    bs.first_field = bs.cur_field;
                    compute_columns(&bs);
                    browse_paint_headers(&bs);
                    browse_paint_all_rows(&bs);
                } else {
                    browse_paint_row(&bs, bs.cur_row, old_col);
                    browse_paint_row(&bs, bs.cur_row, -1);
                }
                browse_paint_status(&bs);
                term_end_update();
            }
        } else if (key == K_RIGHT || key == 9) { /* Right or Tab */
            if (bs.cur_field < nf - 1) {
                int old_col = bs.cur_field - bs.first_field;
                bs.cur_field++;
                term_begin_update();
                if (bs.cur_field >= bs.first_field + bs.num_visible_cols) {
                    bs.first_field++;
                    compute_columns(&bs);
                    browse_paint_headers(&bs);
                    browse_paint_all_rows(&bs);
                } else {
                    browse_paint_row(&bs, bs.cur_row, old_col);
                    browse_paint_row(&bs, bs.cur_row, -1);
                }
                browse_paint_status(&bs);
                term_end_update();
            }
        } else if (key == K_HOME) {
            if (bs.cur_field != 0 || bs.first_field != 0) {
                bs.cur_field = 0;
                bs.first_field = 0;
                compute_columns(&bs);
                term_begin_update();
                browse_paint_headers(&bs);
                browse_paint_all_rows(&bs);
                browse_paint_status(&bs);
                term_end_update();
            }
        } else if (key == K_END) {
            if (bs.cur_field != nf - 1) {
                bs.cur_field = nf - 1;
                /* Adjust first_field so cur_field is visible */
                if (bs.cur_field >= bs.first_field + bs.num_visible_cols) {
                    bs.first_field = bs.cur_field;
                    /* Walk back to fit as many columns as possible */
                    {
                        int total_w = 0;
                        int ff;
                        for (ff = bs.cur_field; ff >= 0; ff--) {
                            int fi = get_field_index(&bs, ff);
                            int w = cmd_field_display_width(db, fi) + 1;
                            if (total_w + w > bs.screen_cols && ff < bs.cur_field) break;
                            total_w += w;
                        }
                        bs.first_field = ff + 1;
                    }
                    compute_columns(&bs);
                    term_begin_update();
                    browse_paint_headers(&bs);
                    browse_paint_all_rows(&bs);
                    browse_paint_status(&bs);
                    term_end_update();
                } else {
                    term_begin_update();
                    browse_paint_status(&bs);
                    term_end_update();
                }
            }
        } else if (key == K_PGDN) {
            /* Page down */
            if (bs.visible_count > 0) {
                uint32_t last = bs.visible_recnos[bs.visible_count - 1];
                dbf_read_record(db, last);
                if (nav_next(&bs) == 0) {
                    fill_page_forward(&bs, bs.data_rows);
                    bs.cur_row = 0;
                    term_begin_update();
                    browse_paint_all_rows(&bs);
                    browse_paint_status(&bs);
                    term_end_update();
                } else {
                    /* Already at end - move cursor to last row */
                    int old_row = bs.cur_row;
                    bs.cur_row = bs.visible_count - 1;
                    if (old_row != bs.cur_row) {
                        term_begin_update();
                        browse_paint_row(&bs, old_row, -1);
                        browse_paint_row(&bs, bs.cur_row, -1);
                        browse_paint_status(&bs);
                        term_end_update();
                    }
                    dbf_read_record(db, last);
                }
            }
        } else if (key == K_PGUP) {
            /* Page up: walk backward from first visible */
            if (bs.visible_count > 0) {
                uint32_t first = bs.visible_recnos[0];
                int count = bs.data_rows;
                int found = 0;
                /* Walk backward to find start of previous page */
                dbf_read_record(db, first);
                {
                    int i;
                    for (i = 0; i < count; i++) {
                        if (nav_prev(&bs) != 0) break;
                        found++;
                    }
                }
                if (found > 0) {
                    fill_page_forward(&bs, bs.data_rows);
                    bs.cur_row = 0;
                    term_begin_update();
                    browse_paint_all_rows(&bs);
                    browse_paint_status(&bs);
                    term_end_update();
                } else {
                    /* Already at top */
                    int old_row = bs.cur_row;
                    bs.cur_row = 0;
                    if (old_row != 0) {
                        term_begin_update();
                        browse_paint_row(&bs, old_row, -1);
                        browse_paint_row(&bs, 0, -1);
                        browse_paint_status(&bs);
                        term_end_update();
                    }
                    dbf_read_record(db, first);
                }
            }
        } else if (key == 21) { /* Ctrl-U: toggle delete */
            if (bs.visible_count > 0) {
                dbf_read_record(db, bs.visible_recnos[bs.cur_row]);
                db->record_buf[0] = (db->record_buf[0] == '*') ? ' ' : '*';
                db->record_dirty = 1;
                dbf_flush_record(db);
                term_begin_update();
                browse_paint_row(&bs, bs.cur_row, -1);
                browse_paint_status(&bs);
                term_end_update();
            }
        } else if (key == 14) { /* Ctrl-N: append blank */
            char old_keys[MAX_INDEXES][MAX_INDEX_KEY + 1];
            dbf_append_blank(db);
            cmd_indexes_insert_current(db);
            /* Refill page to include new record at end */
            fill_page_forward(&bs, bs.data_rows);
            /* Try to show new record: go to bottom */
            nav_bottom(&bs);
            fill_page_forward(&bs, bs.data_rows);
            bs.cur_row = bs.visible_count - 1;
            term_begin_update();
            browse_paint_all_rows(&bs);
            browse_paint_status(&bs);
            term_end_update();
            (void)old_keys;
        } else if (key == 13 || key == 10 || (key >= 32 && key < 127)) {
            /* Edit current cell */
            if (bs.visible_count > 0) {
                int col_in_view = bs.cur_field - bs.first_field;
                int fi = get_field_index(&bs, bs.cur_field);
                if (col_in_view >= 0 && col_in_view < bs.num_visible_cols &&
                    db->fields[fi].type != 'M') {
                    dbf_read_record(db, bs.visible_recnos[bs.cur_row]);
                    edit_cell(&bs, fi,
                              bs.cur_row + 3,
                              bs.col_x[col_in_view],
                              bs.col_w[col_in_view],
                              (key == 13 || key == 10) ? 0 : key);
                    term_begin_update();
                    browse_paint_row(&bs, bs.cur_row, -1);
                    browse_paint_status(&bs);
                    term_end_update();
                }
            }
        }


    }

    /* Restore current record position */
    if (bs.visible_count > 0)
        dbf_read_record(db, bs.visible_recnos[bs.cur_row]);

    screen_tattr(0);
    screen_set_raw(0);
    screen_tclear(0);
    screen_tgoto(1, 1);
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
