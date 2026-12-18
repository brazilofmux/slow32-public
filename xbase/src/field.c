#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <math.h>
#include "field.h"
#include "util.h"
#include "date.h"
#include "command.h"
#include "codepage.h"
#include "expr.h"

/* A character field's value: field_len characters (codepage.h), cut or
 * padded with blanks -- in CP437 field_len bytes, as ever.  In UTF-8 the
 * bytes are the table's to settle (dbf_set_field_raw converts and cuts on
 * a character); buf holds size bytes, never filled past them nor through
 * a character. */
int field_format_char_n(char *buf, int size, int field_len, const char *value) {
    int n = (int)strlen(value), b, chars, o, max = size - 1;
    b = cp_offset(value, n, field_len);
    if (b > max) {
        b = max;
        while (b > 0 && ((unsigned char)value[b] & 0xC0) == 0x80) b--;
    }
    memcpy(buf, value, (size_t)b);
    o = b;
    chars = cp_chars(value, b);
    while (chars < field_len && o < max) { buf[o++] = ' '; chars++; }
    buf[o] = '\0';
    return 0;
}

/* into 256 bytes: a field of dBASE III's 254 at most */
int field_format_char(char *buf, int field_len, const char *value) {
    return field_format_char_n(buf, 256, field_len, value);
}

/* A character value into field idx of db, the field however wide
 * (Clipper's pass 255: REPLACE and GATHER cut them there) */
void field_set_char(dbf_t *db, int idx, const char *value) {
    int len = db->fields[idx].length, size = len * 4 + 1;   /* UTF-8's 4 bytes a character at most */
    char small[256], *buf = size <= (int)sizeof small ? small : malloc((size_t)size);
    if (!buf) return;
    if (buf == small) size = (int)sizeof small;
    field_format_char_n(buf, size, len, value);
    dbf_set_field_raw(db, idx, buf);
    if (buf != small) free(buf);
}

int field_format_numeric(char *buf, int field_len, int decimals, const char *value) {
    double v = atof(value);
    if (strchr(value, '*')) v = HUGE_VAL;   /* an overflow stays one */
    return field_format_number(buf, field_len, decimals, v);
}

/* v in a numeric field: right-aligned, rounded as printf rounds (an exact
 * half to the even digit, as dBASE III writes a field); under the
 * interpreter a decimal at a time dropped when it does not fit (123456.7
 * in N(8,2), as dBASE III has it: asterisks here before), compiled not
 * (the Clipper guide's DBFNTX/1021: a value the field cannot represent
 * accurately); -1 when it does not fit, asterisks in the field -- dBASE
 * III's "Numeric overflow (data was lost)", Clipper's DBFNTX/1021, which
 * the writer raises */
int field_format_number(char *buf, int field_len, int decimals, double v) {
    char tmp[64];
    int rc, dec = decimals > 0 ? decimals : 0;
    if (field_len > (int)sizeof tmp - 1) field_len = (int)sizeof tmp - 1;
    rc = val_fit_fixed(v, field_len, dec, 0, tmp, sizeof tmp);
    if (rc == 0 && dec > 0 && !val_dbase_widths()) {
        const char *pt = strchr(tmp, '.');
        if (!pt || (int)strlen(pt + 1) != dec) {   /* it fit by losing decimals */
            memset(tmp, '*', (size_t)field_len);
            tmp[field_len] = '\0';
            rc = -1;
        }
    }
    memcpy(buf, tmp, (size_t)field_len);
    buf[field_len] = '\0';
    return rc;
}

/* A numeric field's value from its text: asterisks, an overflow, are
 * dBASE III's overflow under the interpreter -- 1/0's, shown as asterisks
 * across its width, which a variable keeps (dBASE III: *** shown, ****
 * for it plus 1) -- and 0 compiled (the Clipper guide's DBFNTX/1021) */
value_t field_char_value(dbf_t *db, int idx, const char *raw) {
    value_t v;
    char *text;
    if (db->fields[idx].length < 256) return val_str(raw);
    text = dbf_get_field_alloc(db, idx);
    v = val_str(text ? text : raw);
    free(text);
    return v;
}

value_t field_memo_value(dbf_t *db, const char *raw) {
    int blk = atoi(raw);
    char *text;
    value_t v;
    if (blk <= 0) return val_str("");
    text = dbf_memo_read_all(db, blk);
    v = val_str(text ? text : "");
    free(text);
    return v;
}

double field_number(const char *raw) {
    if (strchr(raw, '*')) return val_dbase_widths() ? HUGE_VAL : 0.0;
    return atof(raw);
}

int field_format_date(char *buf, const char *value) {
    /* Input: date string in current SET DATE format, Output: YYYYMMDD (8 bytes) */
    int32_t jdn = date_from_display(value, cmd_get_date_format(), cmd_get_epoch());
    date_to_dbf(jdn, buf);
    return 0;
}

int field_format_logical(char *buf, const char *value) {
    const char *p = value;
    while (*p == ' ' || *p == '.') p++;
    if (*p == 'T' || *p == 't' || *p == 'Y' || *p == 'y')
        buf[0] = 'T';
    else
        buf[0] = 'F';
    buf[1] = '\0';
    return 0;
}

void field_display_char(char *buf, const char *raw, int field_len) {
    (void)field_len;   /* raw is the field's text, already its width: it was copied past its end */
    strcpy(buf, raw);
}

void field_display_numeric(char *buf, const char *raw, int field_len) {
    memcpy(buf, raw, field_len);
    buf[field_len] = '\0';
}

void field_display_date(char *buf, const char *raw) {
    /* Input: YYYYMMDD, Output: format-aware date string */
    int32_t jdn = date_from_dbf(raw);
    date_to_display(jdn, buf, cmd_get_date_format(), cmd_get_century(), cmd_get_mark());
}

void field_display_logical(char *buf, const char *raw) {
    if (raw[0] == 'T' || raw[0] == 't')
        strcpy(buf, ".T.");
    else
        strcpy(buf, ".F.");
}
