#ifndef CLIPFN_H
#define CLIPFN_H

/* The rest of Clipper 5.2's function set (the language guide's list):
 * the DB*() functional forms of the database commands, field and memvar
 * blocks, index and work-area queries, the binary conversions, the
 * memo-line functions, files, environment and the interactive few.  One
 * table, registered by func.c beside its own. */

#include "expr.h"

typedef struct {
    const char *name;
    int (*fn)(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result);
} clipfn_entry_t;

extern const clipfn_entry_t clipfn_table[];   /* ends with a NULL name */

/* Line n (1-based) of s wrapped at width, words kept whole unless !wrap
 * (MEMOLINE()'s, and a memo column of LIST): its start and length, a hard
 * return's CR in it; 0 past the last */
int memo_line(const char *s, int width, int n, const char **start, int *len, int wrap);

/* SET(n [, new]) by set.ch's numbering (func.c's table names it) */
int clipfn_set(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result);

#endif
