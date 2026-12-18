#ifndef AREA_H
#define AREA_H

#include "dbf.h"
#include "index.h"

struct ast_node;

#define MAX_AREAS 250   /* the Clipper guide's; dBASE III has 10 (area_limit) */

/* A relation into a child area: its key, as text and/or as DBSETRELATION's
 * block (the text then only what DBRELATION() reports), and the child */
#define MAX_RELATIONS 8   /* Clipper's children of one area; dBASE III's is 1 */
typedef struct {
    char expr[256];
    struct block_s *block;
    int target;
} area_relation_t;

typedef struct {
    dbf_t db;
    char alias[DBF_MAX_FIELD_NAME];
    char named[64];                 /* the table as USE named it, .dbf added
                                       when it had no extension: dBASE III's
                                       DBF() and DISPLAY STRUCTURE show it */
    char locate_cond[256];
    char locate_while[256];         /* LOCATE's WHILE, which CONTINUE keeps (dBASE III) */
    uint32_t locate_last_rec;
    char filter_cond[256];
    struct ast_node *filter_ast;
    struct block_s *filter_block;   /* DBSETFILTER's block: the condition, and
                                       filter_cond only its text */
    index_t indexes[MAX_INDEXES];
    int num_indexes;
    int order;
    area_relation_t rel[MAX_RELATIONS];   /* SET RELATION's children, in order */
    int nrel;
    int eof_flag, bof_flag, found;  /* EOF(), BOF(), FOUND() while another
                                       area is current (the expression
                                       context holds the current one's) */
    uint32_t *locks;                /* the records locked, in the order locked
                                       (DBRLOCKLIST()); one user, so a lock
                                       is only this list */
    int nlocks, locks_cap;
    int file_locked;                /* FLOCK() */
    char *format;                   /* SET FORMAT TO: the .FMT file's text
                                       (dBASE III, a format to an area), or
                                       NULL */
} work_area_t;

void area_init_all(void);

/* Locks: RLOCK() and FLOCK() release the area's others first, DBRLOCK(n)
 * adds one, UNLOCK and closing the table release them all */
void area_unlock(work_area_t *wa);
void area_close_format(work_area_t *wa);   /* CLOSE FORMAT, and the table closed */
int area_lock_record(work_area_t *wa, uint32_t rec);
void area_unlock_record(work_area_t *wa, uint32_t rec);
int area_limit(void);   /* areas there may be: 10 under the interpreter, 250 compiled */
int area_count(void);   /* areas made so far, the bound of a walk over them */
int area_get_current_idx(void);
void area_set_current_idx(int idx);
work_area_t *area_get(int idx);
work_area_t *area_get_current(void);

/* Called at each change of the current area, with the area left and the
 * area entered (command.c: the expression context's flags are the area's) */
void area_set_switch_hook(void (*hook)(work_area_t *from, work_area_t *to));

/* Resolve alias (including A-J and 1-10) to area index. Returns -1 if not found. */
int area_resolve_alias(const char *alias);

/* Resolve alias to dbf pointer. Returns NULL if not found. */
dbf_t *area_lookup_dbf(const char *alias);

/* Invalidate cache for all work areas using specified filename */
void area_invalidate_all(const char *filename);
void area_sync_file(const char *filename);

/* Same, but leave `except` alone (the file that just wrote and synced its own cache). */
void area_invalidate_others(const char *filename, const dbf_t *except);

/* Number of work areas with this file open. */
int area_open_count(const char *filename);

#endif
