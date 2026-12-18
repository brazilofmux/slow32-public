#ifndef FIELD_H
#define FIELD_H

#include <stdint.h>
#include "dbf.h"
#include "expr.h"

/*
 * Format a value for storage in a DBF field.
 * buf must be at least field_len+1 bytes.
 * Returns 0 on success, -1 on error.
 */
int field_format_char(char *buf, int field_len, const char *value);
int field_format_char_n(char *buf, int size, int field_len, const char *value);
void field_set_char(dbf_t *db, int idx, const char *value);
int field_format_numeric(char *buf, int field_len, int decimals, const char *value);
/* A character field's value: raw, or the field read whole when it is
 * wider than raw's 255 */
value_t field_char_value(dbf_t *db, int idx, const char *raw);
int field_format_number(char *buf, int field_len, int decimals, double v);
double field_number(const char *raw);
value_t field_memo_value(dbf_t *db, const char *raw);   /* a memo field's text, all of it */
int field_format_date(char *buf, const char *value);      /* MM/DD/YY -> YYYYMMDD */
int field_format_logical(char *buf, const char *value);    /* .T./.F./T/F -> T/F */
/* A logical field's byte: T, t, Y or y is true (dBASE III's, Clipper's), else false */
#define FIELD_LOGIC_TRUE(c) ((c) == 'T' || (c) == 't' || (c) == 'Y' || (c) == 'y')

/*
 * Format a stored field value for display.
 * buf must be large enough (field_len+8 for safety).
 */
void field_display_char(char *buf, const char *raw, int field_len);
void field_display_numeric(char *buf, const char *raw, int field_len);
void field_display_date(char *buf, const char *raw);       /* YYYYMMDD -> MM/DD/YY */
void field_display_logical(char *buf, const char *raw);    /* T/F -> .T./.F. */

#endif
