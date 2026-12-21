#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include "ast.h"
#include "label.h"
#include "util.h"
#include "report.h"
#include "command.h"

void lbl_init(lbl_def_t *def) {
    memset(def, 0, sizeof(*def));
    def->height = 5;
    def->width = 35;
    def->left_margin = 0;
    def->lines_between = 1;
    def->spaces_between = 0;
    def->across = 1;
}

/* ---- Binary .LBL reader ---- */

static uint16_t read_le16(const unsigned char *p) {
    return p[0] | (p[1] << 8);
}

static void write_le16(unsigned char *p, uint16_t v) {
    p[0] = v & 0xFF;
    p[1] = (v >> 8) & 0xFF;
}

int lbl_read(const char *filename, lbl_def_t *def) {
    unsigned char buf[LBL_FILE_SIZE];
    FILE *fp;
    int i;

    fp = xb_fopen(filename, "rb");
    if (!fp) return -1;

    memset(buf, 0, sizeof(buf));
    if (fread(buf, 1, LBL_FILE_SIZE, fp) < LBL_FILE_SIZE) {
        fclose(fp);
        return -1;
    }
    fclose(fp);

    /* Verify signature */
    if (buf[0] != 0x02) return -1;

    lbl_init(def);

    /* Remark: bytes 1-60 */
    memcpy(def->remark, buf + 1, 60);
    def->remark[60] = '\0';
    trim_right(def->remark);

    /* Parameters */
    def->height        = read_le16(buf + 61);
    def->width         = read_le16(buf + 63);
    def->left_margin   = read_le16(buf + 65);
    def->lines_between = read_le16(buf + 67);
    def->spaces_between= read_le16(buf + 69);
    def->across        = read_le16(buf + 71);

    if (def->height > LBL_MAX_LINES) def->height = LBL_MAX_LINES;

    /* Content lines: 16 x 60 bytes at offset 73 */
    def->num_lines = def->height;
    for (i = 0; i < LBL_MAX_LINES; i++) {
        memcpy(def->lines[i], buf + 73 + i * 60, 60);
        def->lines[i][60] = '\0';
        trim_right(def->lines[i]);
    }

    return 0;
}

int lbl_write(const char *filename, const lbl_def_t *def) {
    unsigned char buf[LBL_FILE_SIZE];
    FILE *fp;
    int i;

    memset(buf, ' ', sizeof(buf));  /* Space-pad by default */

    /* Signature */
    buf[0] = 0x02;

    /* Remark (space-padded) */
    {
        int len = strlen(def->remark);
        if (len > 60) len = 60;
        memcpy(buf + 1, def->remark, len);
    }

    /* Parameters */
    write_le16(buf + 61, def->height);
    write_le16(buf + 63, def->width);
    write_le16(buf + 65, def->left_margin);
    write_le16(buf + 67, def->lines_between);
    write_le16(buf + 69, def->spaces_between);
    write_le16(buf + 71, def->across);

    /* Content lines (space-padded to 60 chars each) */
    for (i = 0; i < LBL_MAX_LINES; i++) {
        int offset = 73 + i * 60;
        /* First clear to spaces (already done by memset) */
        if (i < def->num_lines && def->lines[i][0]) {
            int len = strlen(def->lines[i]);
            if (len > 60) len = 60;
            memcpy(buf + offset, def->lines[i], len);
        }
    }

    /* End marker */
    buf[1033] = 0x02;

    fp = xb_fopen(filename, "wb");
    if (!fp) return -1;
    fwrite(buf, 1, LBL_FILE_SIZE, fp);
    fclose(fp);
    return 0;
}

/* ---- LABEL FORM ----
 * Two layouts, as REPORT FORM has.  dBASE III PLUS 1.1's, the
 * interpreter's, measured against it (LABEL FORM ... TO FILE): a line is
 * a new line and then its text; a label's lines are its expressions'
 * values (as ? shows a number, DTOC a date), cut to the label's width and
 * trimmed; the blank ones -- no expression, or a blank value -- are taken
 * out and the rest centred in the label's height (the odd blank line
 * below); a band of labels across, each but the last padded to the width
 * and the gap; the lines between after every band, the last too.
 * CA-Clipper 5.2's, a compiled program's: CA's LBLRUN -- a line whose
 * expression gives blanks is dropped and the label closes up; band lines
 * are trimmed; a last partial band prints as it stands.  Both walk the
 * records the command's scope, WHILE and FOR give, one at a time. */

struct label_run {
    lbl_def_t *def;
    expr_ctx_t *ectx;
    FILE *fp;                  /* TO FILE's, TO PRINT's spool, or NULL */
    int console;               /* the screen too */
    int dbase;
    int height, width, col;
    char (*band)[LBL_BAND];    /* the band's lines */
    int more;                  /* Clipper: a band begun */
};

static void lb_out(label_run_t *r, const char *s) {
    if (r->fp) fputs(s, r->fp);
    if (r->console) cmd_output(s);
}

/* dBASE's line: a new line, then the text */
static void lb_line(label_run_t *r, const char *text) {
    lb_out(r, "\n");
    lb_out(r, text);
}

static void lb_clear(label_run_t *r) {
    int i;
    for (i = 0; i < r->height; i++) r->band[i][0] = '\0';
    r->col = 0;
}

/* a label into the band, its lines given: each but the band's first
 * label starts past the one before (padded to the width) and the gap */
static void lb_place(label_run_t *r, char cells[][LBL_CELL]) {
    lbl_def_t *def = r->def;
    int i;
    for (i = 0; i < r->height; i++) {
        char *b = r->band[i];
        int len = (int)strlen(b);
        int at = def->left_margin + r->col * (r->width + def->spaces_between);
        if (!cells[i][0]) continue;
        while (len < at && len < LBL_BAND - 1) b[len++] = ' ';
        b[len] = '\0';
        strncat(b, cells[i], (size_t)(LBL_BAND - len - 1));
    }
    r->col++;
}

static void lb_flush(label_run_t *r) {
    int i;
    for (i = 0; i < r->height; i++) lb_line(r, r->band[i]);
    for (i = 0; i < r->def->lines_between; i++) lb_out(r, "\n");
    lb_clear(r);
}

static void lb_value_text(const value_t *v, char *out, int size) {
    switch (v->type) {
    case VAL_NUM: val_to_display(v, out, size); break;
    case VAL_LOGIC: str_copy(out, v->logic ? ".T." : ".F.", size); break;
    case VAL_CHAR: str_copy(out, val_text(v), size); break;
    case VAL_NIL: out[0] = '\0'; break;
    default: val_to_string(v, out, size); break;
    }
}

label_run_t *label_begin(lbl_def_t *def, expr_ctx_t *ectx, FILE *fp, int console) {
    label_run_t *r = calloc(1, sizeof(label_run_t));
    if (!r) return NULL;
    r->band = calloc(LBL_MAX_LINES, LBL_BAND);
    if (!r->band) { free(r); return NULL; }
    r->def = def; r->ectx = ectx; r->fp = fp; r->console = console;
    r->dbase = !report_clipper_layout();
    r->height = def->height < LBL_MAX_LINES ? def->height : LBL_MAX_LINES;
    if (r->height < 1) r->height = 1;
    r->width = def->width > 250 ? 250 : def->width;
    if (r->width < 1) r->width = 1;
    if (!r->dbase) {
        int i;
        for (i = 0; i < r->height; i++) { memset(r->band[i], ' ', (size_t)def->left_margin); r->band[i][def->left_margin] = '\0'; }
        r->col = 1;
    }
    return r;
}

/* SAMPLE: a band of labels of asterisks -- dBASE's laid out as a band
 * of labels is; Clipper's (LBLRUN's SampleLabels) each line the margin,
 * then asterisks and the gap for every label across, untrimmed */
void label_sample(label_run_t *r) {
    char cells[LBL_MAX_LINES][LBL_CELL];
    int i, k, across = r->def->across > 0 ? r->def->across : 1;
    if (!r->dbase) {
        char line[LBL_BAND];
        int n = 0;
        for (i = 0; i < r->def->left_margin && n < LBL_BAND - 1; i++) line[n++] = ' ';
        for (k = 0; k < across; k++) {
            for (i = 0; i < r->width && n < LBL_BAND - 1; i++) line[n++] = '*';
            for (i = 0; i < r->def->spaces_between && n < LBL_BAND - 1; i++) line[n++] = ' ';
        }
        line[n] = '\0';
        for (i = 0; i < r->height; i++) { lb_out(r, line); lb_out(r, "\n"); }
        for (i = 0; i < r->def->lines_between; i++) lb_out(r, "\n");
        return;
    }
    for (i = 0; i < r->height; i++) {
        memset(cells[i], '*', (size_t)r->width);
        cells[i][r->width] = '\0';
    }
    lb_clear(r);
    for (k = 0; k < across; k++) lb_place(r, cells);
    lb_flush(r);
}

int label_dbase(const label_run_t *r) { return r->dbase; }

static void db_label_record(label_run_t *r) {
    lbl_def_t *def = r->def;
    char lines[LBL_MAX_LINES][LBL_CELL], cells[LBL_MAX_LINES][LBL_CELL];
    int i, n = 0, above;
    for (i = 0; i < r->height; i++) {
        char text[LBL_CELL];
        text[0] = '\0';
        if (i < def->num_lines && def->lines[i][0]) {
            value_t v;
            if (ast_eval_dynamic(def->lines[i], r->ectx, &v) == 0) lb_value_text(&v, text, sizeof text);
            else r->ectx->error = NULL;
        }
        text[r->width] = '\0';
        trim_right(text);
        if (text[0]) str_copy(lines[n++], text, LBL_CELL);
    }
    above = (r->height - n) / 2;
    for (i = 0; i < r->height; i++)
        str_copy(cells[i], i >= above && i - above < n ? lines[i - above] : "", LBL_CELL);
    lb_place(r, cells);
    if (r->col >= (def->across > 0 ? def->across : 1)) lb_flush(r);
}

/* Clipper's: the record's lines: an expression's value padded to the
 * width and the gap, dropped when blank; a line with no expression a
 * blank place-holder */
static void cl_label_record(label_run_t *r) {
    lbl_def_t *def = r->def;
    char cells[LBL_MAX_LINES][300];
    int has[LBL_MAX_LINES], n = 0, i, j;
    int height = r->height, width = r->width;
    for (i = 0; i < height; i++) {
        if (i < def->num_lines && def->lines[i][0]) {
            value_t v;
            char text[300];
            int k, blank = 1;
            text[0] = '\0';
            if (ast_eval_dynamic(def->lines[i], r->ectx, &v) == 0) val_to_string(&v, text, sizeof(text));
            else r->ectx->error = NULL;
            text[width] = '\0';
            k = (int)strlen(text);
            while (k < width + def->spaces_between && k < (int)sizeof(text) - 1) text[k++] = ' ';
            text[k] = '\0';
            for (j = 0; text[j]; j++) if (text[j] != ' ') { blank = 0; break; }
            if (!blank) { str_copy(cells[n], text, sizeof(cells[n])); has[n++] = 1; }
        } else {
            cells[n][0] = '\0';
            has[n++] = 0;
        }
    }
    for (; n < height; n++) has[n] = 0;
    for (i = 0; i < height; i++) {
        char *b = r->band[i];
        size_t len = strlen(b);
        if (has[i]) {
            strncat(b, cells[i], LBL_BAND - len - 1);
        } else {
            int k = width + def->spaces_between;
            while (k-- > 0 && len < LBL_BAND - 1) b[len++] = ' ';
            b[len] = '\0';
        }
    }
    if (r->col == def->across || def->across < 1) {
        for (i = 0; i < height; i++) {
            trim_right(r->band[i]);
            lb_out(r, r->band[i]);
            lb_out(r, "\n");
        }
        for (j = 0; j < def->lines_between; j++) lb_out(r, "\n");
        for (i = 0; i < height; i++) { memset(r->band[i], ' ', (size_t)def->left_margin); r->band[i][def->left_margin] = '\0'; }
        r->more = 0;
        r->col = 1;
    } else {
        r->more = 1;
        r->col++;
    }
}

void label_record(label_run_t *r) {
    if (!r) return;
    if (r->dbase) db_label_record(r);
    else cl_label_record(r);
}

void label_end(label_run_t *r) {
    int i;
    if (!r) return;
    if (r->dbase) {
        if (r->col > 0) lb_flush(r);
    } else if (r->more) {
        for (i = 0; i < r->height; i++) { lb_out(r, r->band[i]); lb_out(r, "\n"); }
    }
    free(r->band);
    free(r);
}
