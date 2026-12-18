#ifndef DBF_H
#define DBF_H

#include <stdio.h>
#include <stdint.h>

#define DBF_MAX_FIELDS      128
#define DBF_MAX_FIELD_NAME   11
#define DBF_MAX_RECORD_SIZE 4000

typedef struct {
    char name[DBF_MAX_FIELD_NAME];  /* NUL-terminated, uppercased */
    char type;                       /* 'C', 'N', 'D', 'L' */
    uint16_t length;                 /* a character field may be longer than 255: Clipper keeps the high byte in the decimals slot */
    uint8_t decimals;
    uint16_t offset;                 /* byte offset within record (after deletion flag) */
    uint8_t listed;                  /* in SET FIELDS's list (0 when opened) */
} dbf_field_t;

typedef struct {
    FILE *fp;
    char filename[64];
    uint32_t record_count;
    uint16_t header_size;            /* 32 + nfields*32 + 1 */
    uint16_t record_size;            /* 1 + sum of field lengths */
    int field_count;
    dbf_field_t fields[DBF_MAX_FIELDS];
    uint32_t current_record;         /* 1-based; 0 = no current record */
    char record_buf[DBF_MAX_RECORD_SIZE + 1];   /* and the 0 after it */
    int record_dirty;
    int codepage;   /* its header's mark (codepage.h): CP_437, CP_850, CP_1252, or 0 --
                       none, the program's -- what field text is converted from and to */
    int header_dirty;                /* record_count changed, needs write */
    int end_dirty;                   /* records appended: the 0x1A end byte moves at close */
    int modified;                    /* written to: the header's last-update date is stamped at close */
    int data_changed;                /* the buffer's fields changed (not the deletion flag alone) */
    long file_pos;                   /* tracked file position, -1 = unknown */

    /* Record cache (read-ahead window) */
    char *cache_buf;                 /* raw records buffer */
    uint32_t cache_start;            /* first record number in cache */
    int cache_count;                 /* number of records cached */
    int cache_capacity;              /* max records to cache */
    uint32_t cache_next;       /* record a sequential scan would ask for next; 0 = none */
    int last_op;               /* last stdio op on fp: 0 none/unknown, 1 read, 2 write (seek elision) */
    /* Windows for non-sequential reads (SEEK, SKIP in index order), direct-
     * mapped by record block so a report that visits an account's records
     * twice hits the second time.  nwin is sized to the file (<= 4MB). */
    char *win_buf;             /* nwin x DBF_CACHE_JUMP_RECORDS records, or NULL */
    uint32_t *win_start;       /* first record in each window; 0 = empty */
    int *win_count;
    int nwin;

    /* Memo (.DBT) support */
    FILE *memo_fp;                   /* .DBT file handle (NULL if none) */
    uint32_t next_memo_block;        /* next available block number */
    int has_memo;                    /* 1 if any field is type 'M' */
} dbf_t;

typedef struct {
    long file_size;
    uint32_t next_block;
    int valid;
} memo_snapshot_t;

void dbf_init(dbf_t *db);
int  dbf_create(const char *filename, const dbf_field_t *fields, int nfields);
int  dbf_open(dbf_t *db, const char *filename);
void dbf_close(dbf_t *db);
int  dbf_is_open(const dbf_t *db);

/* SET FIELDS (dBASE III PLUS): with it on, a field not in the list is no
 * field -- to an expression, to LIST, COPY, BROWSE and the rest -- but for
 * what is the table's own (an index key, a filter, a relation, LOCATE's
 * condition, SORT), which dbf_view_all marks while it runs */
extern int dbf_view_on, dbf_view_all;
static inline int dbf_field_shown(const dbf_t *db, int i) {
    return !dbf_view_on || dbf_view_all || db->fields[i].listed;
}
int  dbf_append_blank(dbf_t *db);
int  dbf_append_blank_ex(dbf_t *db, int eager);   /* eager=0: buffer only, header count at close */
int  dbf_read_record(dbf_t *db, uint32_t recno);
int  dbf_flush_record(dbf_t *db);
void dbf_move_eof(dbf_t *db);   /* to the phantom record past the last, flushing first */
int  dbf_find_field(const dbf_t *db, const char *name);
int  dbf_get_field_raw(const dbf_t *db, int idx, char *buf, int bufsize);
/* The field's text in a buffer as long as it needs, a codepage's
 * conversion counted (Clipper's character fields pass 255; a 256-byte
 * buffer cut them there): the caller frees it; NULL when there is none */
char *dbf_get_field_alloc(const dbf_t *db, int idx);
/* One field's text into another table's field (COPY TO, APPEND FROM, SORT, JOIN) */
int  dbf_copy_field(const dbf_t *src, int si, dbf_t *dest, int di);
int  dbf_set_field_raw(dbf_t *db, int idx, const char *value);
int  dbf_write_header_counts(dbf_t *db);
void dbf_last_update(dbf_t *db, int *y, int *m, int *d);   /* today once written to */
int  dbf_set_end(dbf_t *db);
void dbf_cache_invalidate(dbf_t *db);

/* Memo (.DBT) functions */
int  dbf_memo_create(const char *dbf_filename);
int  dbf_memo_open(dbf_t *db);
void dbf_memo_close(dbf_t *db);
int  dbf_memo_read(dbf_t *db, int block, char *buf, int bufsize);
char *dbf_memo_read_all(dbf_t *db, int block);   /* malloc'd, the whole text */
int  dbf_memo_write(dbf_t *db, const char *text, int len);
int  dbf_memo_snapshot(dbf_t *db, memo_snapshot_t *snap);
int  dbf_memo_restore(dbf_t *db, const memo_snapshot_t *snap);

#endif
