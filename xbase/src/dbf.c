#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <unistd.h>
#include <time.h>
#include "dbf.h"
#include "area.h"
#include "util.h"
#include "codepage.h"

#define DBF_CACHE_RECORDS 256
#define DBF_CACHE_JUMP_RECORDS 8   /* window read on a non-sequential miss */
#define DBF_CACHE_WINDOWS_MAX 2048  /* direct-mapped windows, at most (4MB of 252-byte records) */

void dbf_init(dbf_t *db) {
    memset(db, 0, sizeof(*db));
    db->memo_fp = NULL;
    db->next_memo_block = 0;
    db->has_memo = 0;
    db->file_pos = -1; db->last_op = 0;
}

void dbf_cache_invalidate(dbf_t *db) {
    int i;
    db->cache_start = 0;
    db->cache_count = 0;
    for (i = 0; i < db->nwin; i++) db->win_count[i] = 0;
}

static void dbf_cache_free(dbf_t *db) {
    if (db->cache_buf) {
        free(db->cache_buf);
        db->cache_buf = NULL;
    }
    if (db->win_buf) {
        free(db->win_buf);
        free(db->win_start);
        free(db->win_count);
        db->win_buf = NULL;
        db->win_start = NULL;
        db->win_count = NULL;
    }
    db->nwin = 0;
    db->cache_capacity = 0;
    dbf_cache_invalidate(db);
}

static void dbf_cache_init(dbf_t *db) {
    size_t bytes;

    dbf_cache_free(db);

    if (db->record_size == 0)
        return;

    db->cache_capacity = DBF_CACHE_RECORDS;
    bytes = (size_t)db->record_size * (size_t)db->cache_capacity;
    db->cache_buf = (char *)malloc(bytes);
    if (!db->cache_buf) {
        db->cache_capacity = 0;
        return;
    }
    /* windows: one per block of DBF_CACHE_JUMP_RECORDS records, capped */
    db->nwin = (int)(db->record_count / DBF_CACHE_JUMP_RECORDS) + 1;
    if (db->nwin > DBF_CACHE_WINDOWS_MAX) db->nwin = DBF_CACHE_WINDOWS_MAX;
    db->win_buf = (char *)malloc((size_t)db->record_size * DBF_CACHE_JUMP_RECORDS * (size_t)db->nwin);
    db->win_start = (uint32_t *)calloc((size_t)db->nwin, sizeof(uint32_t));
    db->win_count = (int *)calloc((size_t)db->nwin, sizeof(int));
    if (!db->win_buf || !db->win_start || !db->win_count) {
        free(db->win_buf); free(db->win_start); free(db->win_count);
        db->win_buf = NULL; db->win_start = NULL; db->win_count = NULL;
        db->nwin = 0;
    }
    dbf_cache_invalidate(db);
}

static void write_le16(unsigned char *p, uint16_t v) {
    p[0] = v & 0xFF;
    p[1] = (v >> 8) & 0xFF;
}

static void write_le32(unsigned char *p, uint32_t v) {
    p[0] = v & 0xFF;
    p[1] = (v >> 8) & 0xFF;
    p[2] = (v >> 16) & 0xFF;
    p[3] = (v >> 24) & 0xFF;
}

static uint16_t read_le16(const unsigned char *p) {
    return p[0] | ((uint16_t)p[1] << 8);
}

static uint32_t read_le32(const unsigned char *p) {
    return p[0] | ((uint32_t)p[1] << 8) |
           ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

/* Today as the header's last-update date: the year's last two digits,
 * month, day.  dBASE III PLUS writes the year so, and refuses a table whose
 * year is past 100 ("Not a dBASE database"); year - 1900 made every table
 * written since 2001 one it would not open.  dbf_last_update reads a year
 * below 80 as 20xx. */
static void dbf_today(unsigned char *ymd) {
    time_t now = time(NULL);
    struct tm *t = localtime(&now);
    ymd[0] = (unsigned char)(t ? t->tm_year % 100 : 26);
    ymd[1] = (unsigned char)(t ? t->tm_mon + 1 : 1);
    ymd[2] = (unsigned char)(t ? t->tm_mday : 1);
}

/* The table's last update, year (four digits), month, day: today once it
 * has been written to (the header is stamped at close), else the header's */
void dbf_last_update(dbf_t *db, int *y, int *m, int *d) {
    unsigned char ymd[3] = { 0, 1, 1 };
    if (db->modified || !db->fp) {
        dbf_today(ymd);
    } else {
        long pos = ftell(db->fp);
        fseek(db->fp, 1, SEEK_SET);
        if (fread(ymd, 1, 3, db->fp) != 3) { ymd[0] = 0; ymd[1] = ymd[2] = 1; }
        fseek(db->fp, pos, SEEK_SET);
        db->file_pos = -1; db->last_op = 0;
    }
    *y = ymd[0] + 1900;
    if (*y < 1980) *y += 100;   /* a two-digit year below 80 is 20xx */
    *m = ymd[1];
    *d = ymd[2];
}

/* A table written to has the day of the change as its last update, as
 * dBASE III keeps it (LUPDATE()); stamped once, at close */
static void dbf_stamp_date(dbf_t *db) {
    unsigned char ymd[3];
    dbf_today(ymd);
    fseek(db->fp, 1, 0);
    fwrite(ymd, 1, 3, db->fp);
    fflush(db->fp);
    db->file_pos = -1; db->last_op = 0;
    db->modified = 0;
}

int dbf_create(const char *filename, const dbf_field_t *fields, int nfields) {
    FILE *fp;
    unsigned char hdr[32];
    unsigned char fdesc[32];
    unsigned char term;
    int i;
    uint16_t hdr_size, rec_size;
    char norm_path[64];

    str_copy(norm_path, filename, sizeof(norm_path));
    path_normalize(norm_path);

    if (nfields < 1 || nfields > DBF_MAX_FIELDS) return -1;
    hdr_size = 32 + nfields * 32 + 1;
    {   /* dBASE III's 4,000 bytes a record at most: the record buffer's
         * size (a larger table was made, and its first APPEND overran it) */
        long total = 1;   /* deletion flag */
        for (i = 0; i < nfields; i++) total += fields[i].length;
        if (total > DBF_MAX_RECORD_SIZE) return -1;
        rec_size = (uint16_t)total;
    }

    fp = xb_fopen(norm_path, "w+b");
    if (!fp) return -1;


    /* Check for memo fields */
    {
        int has_memo = 0;
        for (i = 0; i < nfields; i++)
            if (fields[i].type == 'M') has_memo = 1;

        /* Write header */
        memset(hdr, 0, 32);
        hdr[0] = has_memo ? 0x83 : 0x03; /* 0x83 = dBase III with memo */
    }
    dbf_today(hdr + 1);
    write_le32(hdr + 4, 0);          /* record count = 0 */
    write_le16(hdr + 8, hdr_size);
    write_le16(hdr + 10, rec_size);
    fwrite(hdr, 1, 32, fp);

    /* Write field descriptors */
    for (i = 0; i < nfields; i++) {
        memset(fdesc, 0, 32);
        str_copy((char *)fdesc, fields[i].name, 11);
        fdesc[11] = fields[i].type;
        fdesc[16] = (uint8_t)(fields[i].length & 0xFF);
        fdesc[17] = fields[i].type == 'C' && fields[i].length > 255 ? (uint8_t)(fields[i].length >> 8) : fields[i].decimals;
        fwrite(fdesc, 1, 32, fp);
    }

    /* Header terminator */
    term = 0x0D;
    fwrite(&term, 1, 1, fp);
    term = 0x1A;                     /* end of file, after no records */
    fwrite(&term, 1, 1, fp);

    fclose(fp);
    return 0;
}

int dbf_open(dbf_t *db, const char *filename) {
    unsigned char hdr[32];
    unsigned char fdesc[32];
    int i, nfields;
    uint16_t offset;
    char norm_path[64];

    str_copy(norm_path, filename, sizeof(norm_path));
    path_normalize(norm_path);

    if (db->fp) dbf_close(db);
    area_sync_file(norm_path);

    db->fp = xb_fopen(norm_path, "r+b");
    if (!db->fp) return -1;

    str_copy(db->filename, norm_path, sizeof(db->filename));

    /* Read header */
    if (fread(hdr, 1, 32, db->fp) != 32) {
        fclose(db->fp);
        db->fp = NULL;
        return -1;
    }

    db->record_count = read_le32(hdr + 4);
    db->header_size = read_le16(hdr + 8);
    db->record_size = read_le16(hdr + 10);
    db->codepage = cp_from_mark(hdr[29]);   /* the language driver id FoxPro and dBASE IV write */

    /* Number of fields = (header_size - 32 - 1) / 32 */
    nfields = (db->header_size - 33) / 32;
    if (nfields < 0 || nfields > DBF_MAX_FIELDS ||
        db->record_size < 1 || db->record_size > DBF_MAX_RECORD_SIZE) {   /* past the record buffer: refused, not overrun */
        fclose(db->fp);
        db->fp = NULL;
        return -1;
    }
    db->field_count = nfields;

    /* Read field descriptors */
    offset = 0;
    for (i = 0; i < nfields; i++) {
        if (fread(fdesc, 1, 32, db->fp) != 32) {
            fclose(db->fp);
            db->fp = NULL;
            return -1;
        }
        str_copy(db->fields[i].name, (char *)fdesc, DBF_MAX_FIELD_NAME);
        db->fields[i].type = fdesc[11];
        db->fields[i].length = fdesc[16];
        db->fields[i].decimals = fdesc[17];
        if (db->fields[i].type == 'C' && fdesc[17]) {
            /* Clipper's character field over 255 wide: the decimals byte is
             * the length's high byte (RL's HEADER C 260) */
            db->fields[i].length = (uint16_t)(fdesc[16] + 256 * fdesc[17]);
            db->fields[i].decimals = 0;
        }
        db->fields[i].offset = offset;
        db->fields[i].listed = 0;
        offset += db->fields[i].length;
    }

    db->current_record = 0;
    db->record_dirty = 0;
    db->header_dirty = 0;
    db->end_dirty = 0;
    db->modified = 0;
    db->data_changed = 0;
    db->file_pos = -1; db->last_op = 0;
    dbf_cache_init(db);

    /* Check for memo fields */
    db->has_memo = 0;
    for (i = 0; i < nfields; i++) {
        if (db->fields[i].type == 'M') {
            db->has_memo = 1;
            break;
        }
    }
    if (db->has_memo)
        dbf_memo_open(db);

    return 0;
}

void dbf_close(dbf_t *db) {
    if (!db->fp) return;
    if (db->record_dirty)
        dbf_flush_record(db);
    if (db->header_dirty) {
        dbf_write_header_counts(db);
        db->header_dirty = 0;
    }
    if (db->end_dirty)
        dbf_set_end(db);
    if (db->modified)
        dbf_stamp_date(db);
    dbf_memo_close(db);
    fclose(db->fp);
    db->fp = NULL;
    db->filename[0] = '\0';
    db->current_record = 0;
    db->record_dirty = 0;
    dbf_cache_free(db);
}

int dbf_view_on, dbf_view_all;

int dbf_is_open(const dbf_t *db) {
    return db->fp != NULL;
}

int dbf_append_blank(dbf_t *db) { return dbf_append_blank_ex(db, 1); }

/* eager=0: the blank record stays in the buffer (dirty) and the header count
 * is written at close.  Callers pass eager=0 only with no index open and the
 * file open in one work area -- the two cases that read the disk copy. */
int dbf_append_blank_ex(dbf_t *db, int eager) {
    if (!db->fp) return -1;

    /* Flush current record if dirty */
    if (db->record_dirty)
        dbf_flush_record(db);

    db->record_count++;
    db->current_record = db->record_count;
    db->end_dirty = 1;
    db->data_changed = 1;

    /* Fill record buffer with spaces, deletion flag = ' ' */
    memset(db->record_buf, ' ', db->record_size);
    db->record_buf[db->record_size] = '\0';

    /* Write blank record to disk immediately — deferred write breaks the
       unique-index rollback path which re-reads from disk */
    db->record_dirty = 1;
    if (!eager) {
        db->header_dirty = 1;
        return 0;
    }
    dbf_flush_record(db);

    /* Update header counts */
    dbf_write_header_counts(db);
    db->header_dirty = 0;

    return 0;
}

/* The window slot for recno's block; a window holds the block starting at a
 * multiple of DBF_CACHE_JUMP_RECORDS (records are 1-based). */
static int dbf_win_slot(const dbf_t *db, uint32_t recno) {
    return (int)(((recno - 1) / DBF_CACHE_JUMP_RECORDS) % (uint32_t)db->nwin);
}
static uint32_t dbf_win_block_start(uint32_t recno) {
    return ((recno - 1) / DBF_CACHE_JUMP_RECORDS) * DBF_CACHE_JUMP_RECORDS + 1;
}
/* Which window holds recno, or -1. */
static int dbf_win_find(const dbf_t *db, uint32_t recno) {
    int w;
    if (!db->win_buf) return -1;
    w = dbf_win_slot(db, recno);
    if (db->win_count[w] > 0 && recno >= db->win_start[w] && recno < db->win_start[w] + (uint32_t)db->win_count[w])
        return w;
    return -1;
}

int dbf_read_record(dbf_t *db, uint32_t recno) {
    long pos;
    uint32_t start;
    uint32_t available;
    int to_read;
    size_t bytes;

    if (!db->fp) return -1;
    if (recno < 1 || recno > db->record_count) return -1;

    /* A dirty buffer holds exactly this record's pending contents: flushing
     * and re-reading would return the same bytes for two seeks and a write. */
    if (recno == db->current_record && db->record_dirty)
        return 0;

    /* Flush current if dirty */
    if (db->record_dirty)
        dbf_flush_record(db);
    db->data_changed = 0;   /* a record read: nothing of it changed yet */

    if (db->cache_buf && db->cache_count > 0 &&
        recno >= db->cache_start &&
        recno < db->cache_start + (uint32_t)db->cache_count) {
        int idx = (int)(recno - db->cache_start);
        memcpy(db->record_buf, db->cache_buf + idx * db->record_size, db->record_size);
        db->record_buf[db->record_size] = '\0';
    } else if (db->cache_buf && db->cache_capacity > 0 && recno != db->cache_next && db->win_buf &&
               dbf_win_find(db, recno) >= 0) {
        /* one of the small windows holds it */
        int w = dbf_win_find(db, recno);
        memcpy(db->record_buf, db->win_buf + ((size_t)w * DBF_CACHE_JUMP_RECORDS + (recno - db->win_start[w])) * db->record_size,
               db->record_size);
        db->record_buf[db->record_size] = '\0';
    } else if (db->cache_buf && db->cache_capacity > 0) {
        char *dest;
        int w = -1;
        start = recno;
        available = db->record_count - start + 1;
        /* A sequential scan (the record after the last block) earns the full
         * block; a jump (SEEK, SKIP in index order) reads a small window into
         * the least recently used slot -- the activity report visits 55k
         * records in index order, and each miss used to pull 256 records
         * (64KB) to use one. */
        if (recno == db->cache_next || !db->win_buf) {
            to_read = db->cache_capacity;
            dest = db->cache_buf;
        } else {
            /* the aligned block holding recno, into its own slot */
            start = dbf_win_block_start(recno);
            available = db->record_count - start + 1;
            to_read = DBF_CACHE_JUMP_RECORDS;
            w = dbf_win_slot(db, recno);
            dest = db->win_buf + (size_t)w * DBF_CACHE_JUMP_RECORDS * db->record_size;
        }
        if (to_read > (int)available) to_read = (int)available;
        bytes = (size_t)db->record_size * (size_t)to_read;

        pos = db->header_size + (long)(start - 1) * db->record_size;
        if (!(db->file_pos == pos && db->last_op == 1))
            fseek(db->fp, pos, 0);
        if (fread(dest, 1, bytes, db->fp) != bytes)
            return -1;
        db->file_pos = pos + (long)bytes;
        db->last_op = 1;
        if (w < 0) {
            db->cache_start = start;
            db->cache_count = to_read;
            db->cache_next = start + (uint32_t)to_read;
        } else {
            db->win_start[w] = start;
            db->win_count[w] = to_read;
        }

        memcpy(db->record_buf, dest + (size_t)(recno - start) * db->record_size, db->record_size);
        db->record_buf[db->record_size] = '\0';
    } else {
        pos = db->header_size + (long)(recno - 1) * db->record_size;
        if (!(db->file_pos == pos && db->last_op == 1))
            fseek(db->fp, pos, 0);
        if (fread(db->record_buf, 1, db->record_size, db->fp) != db->record_size)
            return -1;
        db->file_pos = pos + db->record_size;
        db->last_op = 1;
        db->record_buf[db->record_size] = '\0';
    }

    db->current_record = recno;
    db->record_dirty = 0;
    return 0;
}

/* Move to EOF (the phantom record past the last).  A dirty record is written
 * first: with REPLACE no longer flushing eagerly, a bare assignment here would
 * leave the record to be flushed at the EOF position on close. */
/* The record past the end: RECNO() is LASTREC() + 1 and every field
 * reads blank, as Clipper's (and dBASE's) end of file is */
void dbf_move_eof(dbf_t *db) {
    if (db->record_dirty)
        dbf_flush_record(db);
    db->current_record = db->record_count + 1;
    memset(db->record_buf, ' ', db->record_size);
    db->record_buf[db->record_size] = '\0';
}

int dbf_flush_record(dbf_t *db) {
    long pos;

    if (!db->fp || !db->record_dirty || db->current_record == 0)
        return 0;
    if (db->current_record > db->record_count) {   /* the record past the end: nothing to keep */
        db->record_dirty = 0;
        return 0;
    }

    pos = db->header_size + (long)(db->current_record - 1) * db->record_size;
    /* Sequential writes (the merge join, an import) land where the last one
     * ended: no seek then.  A seek is still required to switch between reading
     * and writing on a stdio stream. */
    if (!(db->file_pos == pos && db->last_op == 2))
        fseek(db->fp, pos, 0);
    fwrite(db->record_buf, 1, db->record_size, db->fp);
    fflush(db->fp);
    db->file_pos = pos + db->record_size;
    db->last_op = 2;
    db->record_dirty = 0;
    /* a record's data dates the table; its deletion flag alone does not
     * (DELETE and RECALL leave LUPDATE() as it was -- Harbour, and
     * Teacher's Pet's Quicksilver build) */
    if (db->data_changed) db->modified = 1;
    db->data_changed = 0;

    /* Sync our own cache so subsequent reads don't restore stale data */
    if (db->cache_buf && db->cache_count > 0 &&
        db->current_record >= db->cache_start &&
        db->current_record < db->cache_start + (uint32_t)db->cache_count) {
        int ci = (int)(db->current_record - db->cache_start);
        memcpy(db->cache_buf + ci * db->record_size,
               db->record_buf, db->record_size);
    }
    if (db->win_buf) {
        int w = dbf_win_find(db, db->current_record);
        if (w >= 0)
            memcpy(db->win_buf + ((size_t)w * DBF_CACHE_JUMP_RECORDS + (db->current_record - db->win_start[w])) * db->record_size,
                   db->record_buf, db->record_size);
    }

    /* Invalidate other work areas that have the same file open.  Not our
     * own cache, synced just above: dropping it made every REPLACE-then-SKIP
     * loop read a full block per record. */
    area_invalidate_others(db->filename, db);

    return 0;
}

/* A name's first ten characters are the field's: dBASE and Clipper keep
 * ten (a field name has no more), so p_URIC_ACID names P_URIC_ACI, as
 * the lab's correlation program counts on */
int dbf_find_field(const dbf_t *db, const char *name) {
    int i;
    char c0 = name[0], tenth[11];
    if (c0 >= 'a' && c0 <= 'z') c0 -= 32;   /* field names are stored upper-case */
    if (strlen(name) > 10) {
        memcpy(tenth, name, 10);
        tenth[10] = '\0';
        name = tenth;
    }
    for (i = 0; i < db->field_count; i++) {
        if (db->fields[i].name[0] == c0 && str_icmp(db->fields[i].name, name) == 0)
            return i;
    }
    return -1;
}

/* The codepage a table's text is in: its mark's, or the program's */
static int table_cp(const dbf_t *db) {
    return db->codepage ? db->codepage : cp_current();
}

/* text in the table's codepage into the program's, in place (buf of size
 * bytes); nothing to do for ASCII or when the two are one */
static void from_table(const dbf_t *db, char *buf, int len, int size) {
    int i;
    char tmp[4096];
    if (table_cp(db) == cp_current()) return;
    for (i = 0; i < len && (unsigned char)buf[i] < 0x80; i++) ;
    if (i == len) return;
    cp_convert(buf, len, table_cp(db), cp_current(), tmp, size < (int)sizeof(tmp) ? size : (int)sizeof(tmp));
    strcpy(buf, tmp);
}

int dbf_get_field_raw(const dbf_t *db, int idx, char *buf, int bufsize) {
    int len;

    if (idx < 0 || idx >= db->field_count) return -1;
    if (db->current_record == 0) return -1;

    len = db->fields[idx].length;
    if (len >= bufsize) len = bufsize - 1;

    /* +1 to skip deletion flag byte */
    memcpy(buf, db->record_buf + 1 + db->fields[idx].offset, len);
    buf[len] = '\0';
    from_table(db, buf, len, bufsize);
    return 0;
}

char *dbf_get_field_alloc(const dbf_t *db, int idx) {
    int size;
    char *buf;
    if (idx < 0 || idx >= db->field_count) return NULL;
    size = db->fields[idx].length * 4 + 1;   /* a character as 4 bytes of UTF-8 at most */
    buf = malloc((size_t)size);
    if (!buf) return NULL;
    if (dbf_get_field_raw(db, idx, buf, size) < 0) { free(buf); return NULL; }
    return buf;
}

int dbf_copy_field(const dbf_t *src, int si, dbf_t *dest, int di) {
    char *text = dbf_get_field_alloc(src, si);
    int rc;
    if (!text) return -1;
    rc = dbf_set_field_raw(dest, di, text);
    free(text);
    return rc;
}

int dbf_set_field_raw(dbf_t *db, int idx, const char *value) {
    int len, vlen;

    if (idx < 0 || idx >= db->field_count) return -1;
    if (db->current_record == 0) return -1;

    len = db->fields[idx].length;
    {   /* into the table's codepage (codepage.h), cut on a character */
        static char conv[4096];
        int i, n = (int)strlen(value);
        for (i = 0; i < n && (unsigned char)value[i] < 0x80; i++) ;
        if (i < n && table_cp(db) != cp_current()) {
            cp_convert(value, n, cp_current(), table_cp(db), conv, (int)sizeof(conv));
            value = conv;
        }
    }
    vlen = strlen(value);
    if (vlen > len) {
        vlen = len;
        if (table_cp(db) == CP_UTF8)   /* not through a character: back to its first byte */
            while (vlen > 0 && ((unsigned char)value[vlen] & 0xC0) == 0x80) vlen--;
    }

    /* Copy value, pad with spaces */
    memcpy(db->record_buf + 1 + db->fields[idx].offset, value, vlen);
    if (vlen < len)
        memset(db->record_buf + 1 + db->fields[idx].offset + vlen, ' ', len - vlen);

    db->record_dirty = 1;
    db->data_changed = 1;
    /* Update cache in place if this record is cached */
    if (db->cache_buf && db->cache_count > 0 &&
        db->current_record >= db->cache_start &&
        db->current_record < db->cache_start + (uint32_t)db->cache_count) {
        int ci = (int)(db->current_record - db->cache_start);
        memcpy(db->cache_buf + ci * db->record_size + 1 + db->fields[idx].offset,
               db->record_buf + 1 + db->fields[idx].offset, len);
    }
    return 0;
}

int dbf_write_header_counts(dbf_t *db) {
    unsigned char buf[8];

    if (!db->fp) return -1;

    fseek(db->fp, 4, 0);
    write_le32(buf, db->record_count);
    fwrite(buf, 1, 4, db->fp);
    db->file_pos = -1; db->last_op = 0;
    db->modified = 1;
    return 0;
}

/* The file ends where dBASE III ends it: the 0x1A byte after the last
 * record, and nothing past it -- PACK and ZAP leave no deleted record's
 * bytes behind, and a table grown by APPEND gets its end byte back. */
int dbf_set_end(dbf_t *db) {
    long end;
    if (!db->fp) return -1;
    if (db->record_dirty)
        dbf_flush_record(db);
    end = (long)db->header_size + (long)db->record_count * db->record_size;
    fseek(db->fp, end, 0);
    fputc(0x1A, db->fp);
    fflush(db->fp);
    db->file_pos = -1; db->last_op = 0;
    db->end_dirty = 0;
    db->modified = 1;
    return ftruncate(fileno(db->fp), end + 1) == 0 ? 0 : -1;
}

/* ---- Memo (.DBT) support ---- */

#define MEMO_BLOCK_SIZE 512

static void derive_dbt_name(const char *dbf_name, char *dbt_name, int size) {
    int len;
    str_copy(dbt_name, dbf_name, size);
    len = strlen(dbt_name);
    if (len >= 4 && (str_icmp(dbt_name + len - 4, ".DBF") == 0)) {
        dbt_name[len - 3] = 'D';
        dbt_name[len - 2] = 'B';
        dbt_name[len - 1] = 'T';
    }
}

int dbf_memo_create(const char *dbf_filename) {
    char dbt_name[64];
    FILE *fp;
    unsigned char header[MEMO_BLOCK_SIZE];

    derive_dbt_name(dbf_filename, dbt_name, sizeof(dbt_name));

    fp = xb_fopen(dbt_name, "w+b");
    if (!fp) return -1;

    memset(header, 0, MEMO_BLOCK_SIZE);
    /* Next available block = 1 (block 0 is the header) */
    write_le32(header, 1);
    fwrite(header, 1, MEMO_BLOCK_SIZE, fp);
    fclose(fp);
    return 0;
}

int dbf_memo_open(dbf_t *db) {
    char dbt_name[64];
    unsigned char hdr[4];

    derive_dbt_name(db->filename, dbt_name, sizeof(dbt_name));

    db->memo_fp = xb_fopen(dbt_name, "r+b");
    if (!db->memo_fp) {
        printf("Warning: memo file %s not found. Memo fields will be empty.\n", dbt_name);
        return -1;
    }

    if (fread(hdr, 1, 4, db->memo_fp) != 4) {
        fclose(db->memo_fp);
        db->memo_fp = NULL;
        return -1;
    }

    db->next_memo_block = read_le32(hdr);
    return 0;
}

void dbf_memo_close(dbf_t *db) {
    if (!db->memo_fp) return;

    /* Write back next_memo_block to header */
    {
        unsigned char hdr[4];
        fseek(db->memo_fp, 0, 0);
        write_le32(hdr, db->next_memo_block);
        fwrite(hdr, 1, 4, db->memo_fp);
        fflush(db->memo_fp);
    }

    fclose(db->memo_fp);
    db->memo_fp = NULL;
}

/* A memo's text as read: soft returns (0x8D) made CR -- on a character's
 * first byte only, so the 8D inside a UTF-8 character (c-caron is C4 8D)
 * stays -- then into the program's codepage (codepage.h) */
static int memo_text_done(const dbf_t *db, char *buf, int n, int bufsize) {
    int i = 0;
    while (i < n) {
        if ((unsigned char)buf[i] == 0x8D) { buf[i++] = 0x0D; continue; }
        if (table_cp(db) == CP_UTF8 && (unsigned char)buf[i] >= 0xC0) {
            i++;
            while (i < n && ((unsigned char)buf[i] & 0xC0) == 0x80) i++;
        } else i++;
    }
    if (table_cp(db) != cp_current()) {
        char *tmp = malloc((size_t)bufsize);
        if (tmp) {
            cp_convert(buf, n, table_cp(db), cp_current(), tmp, bufsize);
            strcpy(buf, tmp);
            free(tmp);
        }
    }
    return 0;
}

int dbf_memo_read(dbf_t *db, int block, char *buf, int bufsize) {
    int pos, n, i;
    unsigned char chunk[MEMO_BLOCK_SIZE];

    if (block <= 0 || !db->memo_fp) {
        buf[0] = '\0';
        return 0;
    }

    n = 0;
    pos = block * MEMO_BLOCK_SIZE;
    fseek(db->memo_fp, pos, 0);

    for (;;) {
        int bytes_read = fread(chunk, 1, MEMO_BLOCK_SIZE, db->memo_fp);
        if (bytes_read <= 0) break;

        for (i = 0; i < bytes_read; i++) {
            /* Check for 0x1A terminator (single or double) */
            if (chunk[i] == 0x1A) {
                buf[n] = '\0';
                return memo_text_done(db, buf, n, bufsize);
            }
            if (n < bufsize - 1) {
                buf[n++] = (char)chunk[i];
            } else {
                /* Buffer full — stop reading */
                buf[n] = '\0';
                return memo_text_done(db, buf, n, bufsize);
            }
        }
    }

    buf[n] = '\0';
    return memo_text_done(db, buf, n, bufsize);
}

/* A memo's whole text, malloc'd (NULL when there is no memory): it was
 * read into 256 bytes wherever it was read, so a field, ?, LIST and COPY
 * TO had its first 255 characters */
char *dbf_memo_read_all(dbf_t *db, int block) {
    int n = 0, cap = MEMO_BLOCK_SIZE, i, done = 0;
    unsigned char chunk[MEMO_BLOCK_SIZE];
    char *buf = malloc((size_t)cap + 1);
    if (!buf) return NULL;
    if (block > 0 && db->memo_fp) {
        fseek(db->memo_fp, (long)block * MEMO_BLOCK_SIZE, 0);
        while (!done) {
            int got = (int)fread(chunk, 1, MEMO_BLOCK_SIZE, db->memo_fp);
            if (got <= 0) break;
            for (i = 0; i < got; i++) if (chunk[i] == 0x1A) { got = i; done = 1; break; }
            if (n + got > cap) {
                char *more;
                while (n + got > cap) cap *= 2;
                more = realloc(buf, (size_t)cap + 1);
                if (!more) { free(buf); return NULL; }
                buf = more;
            }
            memcpy(buf + n, chunk, (size_t)got);
            n += got;
        }
    }
    buf[n] = '\0';
    if (table_cp(db) != cp_current()) {   /* room for what the conversion makes */
        char *more = realloc(buf, (size_t)n * 4 + 1);
        if (!more) { free(buf); return NULL; }
        buf = more;
        memo_text_done(db, buf, n, n * 4 + 1);
    } else memo_text_done(db, buf, n, n + 1);
    return buf;
}

int dbf_memo_write(dbf_t *db, const char *text, int len) {
    int start_block;
    int total, blocks_used;
    unsigned char pad[MEMO_BLOCK_SIZE];
    int remainder;

    if (!db->memo_fp) return -1;

    start_block = db->next_memo_block;

    /* Seek to write position */
    fseek(db->memo_fp, (long)start_block * MEMO_BLOCK_SIZE, 0);

    /* Write text, in the table's codepage (codepage.h) */
    if (table_cp(db) != cp_current()) {
        int cap = len * 4 + 1;
        char *conv = malloc((size_t)cap);
        if (conv) {
            len = cp_convert(text, len, cp_current(), table_cp(db), conv, cap);
            fwrite(conv, 1, len, db->memo_fp);
            free(conv);
        } else fwrite(text, 1, len, db->memo_fp);
    } else
        fwrite(text, 1, len, db->memo_fp);

    /* Write 0x1A 0x1A terminator */
    fwrite("\x1A\x1A", 1, 2, db->memo_fp);

    /* Zero-pad to block boundary */
    total = len + 2;
    remainder = total % MEMO_BLOCK_SIZE;
    if (remainder != 0) {
        int pad_len = MEMO_BLOCK_SIZE - remainder;
        memset(pad, 0, pad_len);
        fwrite(pad, 1, pad_len, db->memo_fp);
    }

    /* Compute blocks used */
    blocks_used = (total + MEMO_BLOCK_SIZE - 1) / MEMO_BLOCK_SIZE;
    db->next_memo_block = start_block + blocks_used;

    /* Flush header with updated next_memo_block */
    {
        unsigned char hdr[4];
        fseek(db->memo_fp, 0, 0);
        write_le32(hdr, db->next_memo_block);
        fwrite(hdr, 1, 4, db->memo_fp);
        fflush(db->memo_fp);
    }

    return start_block;
}

int dbf_memo_snapshot(dbf_t *db, memo_snapshot_t *snap) {
    long size;
    if (!snap) return -1;
    snap->valid = 0;
    if (!db || !db->memo_fp) return -1;
    fflush(db->memo_fp);
    fseek(db->memo_fp, 0, SEEK_END);
    size = ftell(db->memo_fp);
    if (size < 0) return -1;
    snap->file_size = size;
    snap->next_block = db->next_memo_block;
    snap->valid = 1;
    return 0;
}

int dbf_memo_restore(dbf_t *db, const memo_snapshot_t *snap) {
    unsigned char hdr[4];
    if (!db || !db->memo_fp || !snap || !snap->valid) return -1;
    fflush(db->memo_fp);
    {
        int fd = fileno(db->memo_fp);
        if (fd >= 0) {
            if (ftruncate(fd, snap->file_size) != 0) return -1;
        }
    }
    db->next_memo_block = snap->next_block;
    fseek(db->memo_fp, 0, 0);
    write_le32(hdr, db->next_memo_block);
    fwrite(hdr, 1, 4, db->memo_fp);
    fflush(db->memo_fp);
    return 0;
}
