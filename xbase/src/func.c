#include <stdio.h>
#include <string.h>
#include <math.h>
#include <ctype.h>
#include <stdlib.h>
#include <errno.h>
#include <dirent.h>
#include <sys/stat.h>
#include <unistd.h>
#include <time.h>
#include <sys/time.h>
#include <wctype.h>
#include "func.h"
#include "codepage.h"
#include "getsys.h"
#include "clipfn.h"
#include "ast.h"
#include "date.h"
#include "command.h"
#include "screen.h"
#include "program.h"
#include "util.h"
#include "menu.h"
#include "area.h"
#include "index.h"

/* The longest string SPACE(), REPLICATE() and PADR() make: what the heap
 * could hold (a larger request is "Out of memory", not a string cut short) */
#define STRING_ROOM (1 << 28)

extern double floor(double x);
extern double fmod(double x, double y);

/* ---- Low-level File I/O (Clipper/FoxPro) ----
 * A handle is a number from 5, as DOS's are (0 to 4 being its standard
 * files), each with the access FOPEN() gave it; FERROR() is the DOS error
 * of the last of these functions, 0 when it did what it was asked. */
#define MAX_LL_FILES 250
#define LL_FIRST 5
static struct ll_file {
    FILE *fp;
    int can_read, can_write;
    int last;   /* 'r' or 'w': stdio wants a seek between the two */
} ll_files[MAX_LL_FILES];
static int ll_error = 0;

/* The DOS error for the host's errno: 2 file not found, 3 path not
 * found, 4 too many open files, 5 access denied */
int ll_dos_error(int err) {
    switch (err) {
    case 0: return 0;
    case ENOENT: return 2;
    case ENOTDIR: return 3;
    case EMFILE: case ENFILE: return 4;
    case EACCES: case EPERM: case EEXIST: case EISDIR: case EROFS: case ENOTEMPTY: return 5;
    default: return 29;   /* write fault */
    }
}

int ll_set_error(int dos) { ll_error = dos; return dos ? -1 : 0; }   /* FERASE(), FRENAME(): 0 done, -1 not */

/* A file's name as typed, or with its base name upper-cased when only
 * that one is there (DOS never told the two apart) */
static void ll_existing(const char *name, char *out, size_t size) {
    struct stat st;
    char *b;
    snprintf(out, size, "%s", name);
    if (xb_stat(out, &st) == 0) return;
    b = strrchr(out, '/');
    for (b = b ? b + 1 : out; *b; b++) *b = (char)toupper((unsigned char)*b);
    if (xb_stat(out, &st) != 0) snprintf(out, size, "%s", name);
}

/* The open file a handle names, or NULL and FERROR() 6, invalid handle */
static struct ll_file *ll_get(const value_t *h) {
    int i = h->type == VAL_NUM ? (int)h->num - LL_FIRST : -1;
    if (i >= 0 && i < MAX_LL_FILES && ll_files[i].fp) return &ll_files[i];
    ll_error = 6;
    return NULL;
}

/* A free slot opened on name: its handle, or -1 with FERROR() set; the
 * error when the file is not there is 3 when its directory is not either */
static int ll_open(const char *name, const char *mode, int can_read, int can_write) {
    int i;
    for (i = 0; i < MAX_LL_FILES && ll_files[i].fp; i++) ;
    if (i == MAX_LL_FILES) { ll_error = 4; return -1; }
    if (!(ll_files[i].fp = xb_fopen(name, mode))) {
        ll_error = ll_dos_error(errno);
        if (ll_error == 2) {
            char dir[260];
            const char *slash = strrchr(name, '/');
            struct stat st;
            if (slash) {
                snprintf(dir, sizeof dir, "%.*s", (int)(slash - name), name);
                if (dir[0] && xb_stat(dir, &st) != 0) ll_error = 3;
            } else if (mode[0] == 'w') ll_error = 3;
        }
        return -1;
    }
    ll_files[i].can_read = can_read;
    ll_files[i].can_write = can_write;
    ll_files[i].last = 0;
    ll_error = 0;
    return i + LL_FIRST;
}

/* FCREATE(file, [attribute]): made empty (over one there), open to write
 * and read; the attribute is DOS's and not kept */
static int fn_fcreate(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char name[260];
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "FCREATE requires (filename)";
        return -1;
    }
    ll_existing(val_text(&args[0]), name, sizeof name);
    *result = val_num((double)ll_open(name, "wb+", 1, 1));
    return 0;
}

/* FOPEN(file, [mode]): mode's low bits 0 read (the default), 1 write, 2
 * both; the sharing bits above them are a network's.  Opened to write, the
 * file keeps what it holds. */
static int fn_fopen(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char name[260];
    int m = nargs >= 2 && args[1].type == VAL_NUM ? (int)args[1].num & 3 : 0;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "FOPEN requires (filename [, mode])";
        return -1;
    }
    if (m == 3) { ll_error = 12; *result = val_num(-1); return 0; }   /* invalid access */
    ll_existing(val_text(&args[0]), name, sizeof name);
    *result = val_num((double)ll_open(name, m == 0 ? "rb" : "rb+", m != 1, m != 0));
    return 0;
}

static int fn_fclose(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    struct ll_file *f;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "FCLOSE requires (handle)";
        return -1;
    }
    if (!(f = ll_get(&args[0]))) { *result = val_logic(0); return 0; }
    ll_error = fclose(f->fp) == 0 ? 0 : ll_dos_error(errno);
    f->fp = NULL;
    *result = val_logic(ll_error == 0);
    return 0;
}

/* The handle ready to read (r) or write (w): 0, or FERROR() 5 when its
 * access is not that */
static int ll_ready(struct ll_file *f, int op) {
    if (!(op == 'r' ? f->can_read : f->can_write)) { ll_error = 5; return 0; }
    if (f->last && f->last != op) fseek(f->fp, 0, SEEK_CUR);
    f->last = op;
    ll_error = 0;
    return 1;
}

/* FREADSTR(handle, count): up to count characters, stopping at a NUL */
static int fn_freadstr(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    struct ll_file *f;
    int count, i = 0, c;
    char *buf;
    if (nargs < 2 || args[0].type != VAL_NUM || args[1].type != VAL_NUM) {
        ctx->error = "FREADSTR requires (handle, count)";
        return -1;
    }
    count = (int)args[1].num;
    if (count < 0) count = 0;
    buf = malloc((size_t)count + 1);
    if (!buf) { ctx->error = "Out of memory"; return -1; }
    if ((f = ll_get(&args[0])) && ll_ready(f, 'r'))
        while (i < count && (c = fgetc(f->fp)) != EOF && c != 0) buf[i++] = (char)c;
    *result = val_strn(buf, i);
    free(buf);
    return 0;
}

static int fn_fread(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    struct ll_file *f;
    int count;
    char *buf;
    size_t n = 0;
    /* Clipper's FREAD(handle, @buffer, bytes) --> bytes read, the buffer
     * filled; FREAD(handle, count) --> the text, this interpreter's own form */
    int byref = nargs >= 3 && args[0].type == VAL_NUM && args[1].type == VAL_CHAR && args[2].type == VAL_NUM;
    if (!byref && (nargs < 2 || args[0].type != VAL_NUM || args[1].type != VAL_NUM)) {
        ctx->error = "FREAD requires (handle, @buffer, bytes)";
        return -1;
    }
    count = (int)(byref ? args[2].num : args[1].num);
    if (count < 0) count = 0;
    buf = malloc((size_t)count + 1);
    if (!buf) { ctx->error = "Out of memory"; return -1; }
    if ((f = ll_get(&args[0])) && ll_ready(f, 'r') && count > 0) {
        n = fread(buf, 1, (size_t)count, f->fp);
        if (ferror(f->fp)) { ll_error = 30; clearerr(f->fp); }   /* read fault */
    }
    if (byref) {
        const char *const *refs = func_take_refs();
        if (refs && refs[1] && n > 0) {   /* the buffer's first n characters, the rest as they were */
            int len = val_len(&args[1]);
            char *nb = malloc((size_t)(len > (int)n ? len : (int)n) + 1);
            if (nb) {
                memcpy(nb, val_text(&args[1]), (size_t)len);
                memcpy(nb, buf, n);
                value_t v = val_strn(nb, len > (int)n ? len : (int)n);
                ast_store_name(ctx, refs[1], &v);
                free(nb);
            }
        }
        *result = val_num((double)n);
    } else {
        *result = val_strn(buf, (int)n);
    }
    free(buf);
    return 0;
}

static int fn_fwrite(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    struct ll_file *f;
    int count;
    if (nargs < 2 || args[0].type != VAL_NUM || args[1].type != VAL_CHAR) {
        ctx->error = "FWRITE requires (handle, string [, count])";
        return -1;
    }
    count = val_len(&args[1]);
    if (nargs >= 3 && args[2].type == VAL_NUM) {
        int req = (int)args[2].num;
        if (req < count) count = req;
    }
    if (count < 0) count = 0;
    *result = val_num(0);
    if ((f = ll_get(&args[0])) && ll_ready(f, 'w')) {
        size_t n = fwrite(val_text(&args[1]), 1, (size_t)count, f->fp);
        *result = val_num((double)n);
        if (n < (size_t)count) ll_error = 29;   /* write fault: the disk full */
    }
    return 0;
}

/* FSEEK(handle, offset, [origin]): 0 from the start, 1 from here, 2 from
 * the end; the new position.  Before the start stays where it was. */
static int fn_fseek(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    struct ll_file *f;
    int origin = SEEK_SET;
    if (nargs < 2 || args[0].type != VAL_NUM || args[1].type != VAL_NUM) {
        ctx->error = "FSEEK requires (handle, offset [, origin])";
        return -1;
    }
    if (nargs >= 3 && args[2].type == VAL_NUM) {
        int o = (int)args[2].num;
        if (o == 1) origin = SEEK_CUR;
        else if (o == 2) origin = SEEK_END;
    }
    if (!(f = ll_get(&args[0]))) { *result = val_num(-1); return 0; }
    fseek(f->fp, (long)args[1].num, origin);
    f->last = 0;
    *result = val_num((double)ftell(f->fp));
    ll_error = 0;
    return 0;
}

static int fn_ferror(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_num((double)ll_error);
    return 0;
}

void ll_close_all(void) {
    for (int i = 0; i < MAX_LL_FILES; i++) {
        if (ll_files[i].fp) {
            fclose(ll_files[i].fp);
            ll_files[i].fp = NULL;
        }
    }
}

/* The square root: libm's, exact to the last bit.  It was Newton's method
 * from x/2, thirty steps, which halving got nowhere near for a large x:
 * SQRT(1E18) was 1027651114.08 */
static double my_sqrt(double x) {
    return x <= 0.0 ? 0.0 : sqrt(x);
}

static double my_fabs(double x) {
    return x < 0.0 ? -x : x;
}

/* ---- Status functions ---- */

static int fn_eof(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)args; (void)nargs;
    if (!ctx->db || !dbf_is_open(ctx->db))
        *result = val_logic(1);
    else
        *result = val_logic(ctx->eof_flag);
    return 0;
}

static int fn_bof(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)args; (void)nargs;
    *result = val_logic(ctx->bof_flag);
    return 0;
}

static int fn_recno(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)args; (void)nargs;
    if (!ctx->db || !dbf_is_open(ctx->db))
        *result = val_num(0);
    else
        *result = val_num((double)ctx->db->current_record);
    return 0;
}

static int fn_reccount(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)args; (void)nargs;
    if (!ctx->db || !dbf_is_open(ctx->db))
        *result = val_num(0);
    else
        *result = val_num((double)ctx->db->record_count);
    return 0;
}

static int fn_deleted(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)args; (void)nargs;
    if (!ctx->db || !dbf_is_open(ctx->db) || ctx->db->current_record == 0)
        *result = val_logic(0);
    else
        *result = val_logic(ctx->db->record_buf[0] == '*');
    return 0;
}

static int fn_found(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)args; (void)nargs;
    *result = val_logic(ctx->found);
    return 0;
}

/* ---- String functions ---- */

static int fn_substr(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int start, len, slen;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_NUM) {
        ctx->error = "SUBSTR requires (string, start [, length])";
        return -1;
    }
    {   /* in characters: a byte in CP437, a code point in UTF-8 (codepage.h) */
        const char *s = val_text(&args[0]);
        int n = val_len(&args[0]), b, e;
        slen = cp_chars(s, n);
        start = (int)args[1].num - 1; /* 1-based to 0-based */
        if (val_dbase_widths()) {
            /* dBASE III: a start past the end, or before the beginning,
             * is its error 62; 0 is the null string, and a negative
             * length the rest */
            if (start == -1) { *result = val_str(""); return 0; }
            if (start < 0 || start >= slen) {
                prog_exec_error("SUBSTR() : Start point out of range.");
                *result = val_str("");
                return 0;
            }
        }
        if ((int)args[1].num < 0) start = slen + (int)args[1].num;   /* from the end (Clipper) */
        if (start < 0) start = 0;
        if (start >= slen) { *result = val_str(""); return 0; }
        len = slen - start;
        if (nargs >= 3 && args[2].type == VAL_NUM) {
            int req = (int)args[2].num;
            if (req < 0 && val_dbase_widths()) req = len;
            if (req < len) len = req;
        }
        if (len < 0) len = 0;
        b = cp_offset(s, n, start);
        e = b + cp_offset(s + b, n - b, len);
        *result = val_strn(s + b, e - b);
    }
    return 0;
}

static int fn_trim(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int len;
    const char *s;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "TRIM requires (string)";
        return -1;
    }
    s = val_text(&args[0]);
    len = val_len(&args[0]);
    while (len > 0 && s[len - 1] == ' ') len--;
    *result = val_strn(s, len);
    return 0;
}

static int fn_ltrim(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    const char *s;
    int len, i = 0;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "LTRIM requires (string)";
        return -1;
    }
    s = val_text(&args[0]);
    len = val_len(&args[0]);
    while (i < len && s[i] == ' ') i++;
    *result = val_strn(s + i, len - i);
    return 0;
}

static int fn_alltrim(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    const char *s;
    int len, i = 0;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "ALLTRIM requires (string)";
        return -1;
    }
    s = val_text(&args[0]);
    len = val_len(&args[0]);
    while (i < len && s[i] == ' ') i++;
    while (len > i && s[len - 1] == ' ') len--;
    *result = val_strn(s + i, len - i);
    return 0;
}

/* A string's characters mapped one by one (towupper, towlower): in CP437
 * the C locale's, ASCII alone; in UTF-8 Unicode's (codepage.h).  A
 * character's bytes may grow in UTF-8 (U+0250 to U+2C6F), never past
 * double. */
static int str_map_case(expr_ctx_t *ctx, const value_t *v, value_t *result, int upper) {
    const char *s = val_text(v);
    int n = val_len(v), i = 0, o = 0;
    char *buf = malloc((size_t)n * 2 + 4);
    if (!buf) { ctx->error = "Out of memory"; return -1; }
    while (i < n) {
        unsigned c;
        i += cp_decode(s + i, n - i, &c);
        o += cp_encode(upper ? (unsigned)towupper((wint_t)c) : (unsigned)towlower((wint_t)c), buf + o);
    }
    *result = val_strn(buf, o);
    free(buf);
    return 0;
}

static int fn_upper(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "UPPER requires (string)";
        return -1;
    }
    return str_map_case(ctx, &args[0], result, 1);
}

static int fn_lower(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "LOWER requires (string)";
        return -1;
    }
    return str_map_case(ctx, &args[0], result, 0);
}

static int fn_at(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int at;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_CHAR) {
        ctx->error = "AT requires (search, string)";
        return -1;
    }
    at = val_find(&args[1], &args[0], 0);
    *result = val_num(at >= 0 ? (double)(cp_chars(val_text(&args[1]), at) + 1) : 0.0);
    return 0;
}

static int fn_len(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    if (nargs >= 1 && args[0].type == VAL_ARRAY && args[0].array) {   /* Clipper: an array's length */
        *result = val_num((double)args[0].array->len);
        return 0;
    }
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "LEN requires (string)";
        return -1;
    }
    *result = val_num((double)cp_chars(val_text(&args[0]), val_len(&args[0])));
    return 0;
}

static int fn_space(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char *buf;
    int n;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "SPACE requires (number)";
        return -1;
    }
    n = (int)args[0].num;
    if (n < 0 && val_dbase_widths()) { prog_exec_error("SPACE() : Negative."); n = 0; }
    if (n < 0) n = 0;
    if (n > 65535 && val_dbase_widths()) { prog_exec_error("SPACE() : Too large."); n = 254; }
    if (n > STRING_ROOM) { ctx->error = "Out of memory"; return -1; }   /* compiled: as long as memory goes */
    buf = malloc((size_t)n + 1);
    if (!buf) { ctx->error = "Out of memory"; return -1; }
    memset(buf, ' ', (size_t)n);
    *result = val_strn(buf, n);
    free(buf);
    return 0;
}

static int fn_replicate(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char *buf;
    int n, slen, i, total;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_NUM) {
        ctx->error = "REPLICATE requires (string, count)";
        return -1;
    }
    n = args[1].num > STRING_ROOM ? STRING_ROOM + 1 : (int)args[1].num;
    if (n < 0) n = 0;
    slen = val_len(&args[0]);
    total = (double)n * slen > STRING_ROOM ? STRING_ROOM + 1 : n * slen;
    if (total > 65535 && val_dbase_widths()) { prog_exec_error("REPLICATE(): String too large."); n = total = 0; }
    if (total > STRING_ROOM) { ctx->error = "Out of memory"; return -1; }   /* compiled: as long as memory goes */
    buf = malloc((size_t)total + 1);
    if (!buf) { ctx->error = "Out of memory"; return -1; }
    for (i = 0; i < n; i++) memcpy(buf + (size_t)i * slen, val_text(&args[0]), (size_t)slen);
    *result = val_strn(buf, total);
    free(buf);
    return 0;
}

/* PADR / PADL / PADC: the value in width columns, padded with c (a
 * blank) or cut to its first width; the centre's extra column goes to
 * the right.  A number is padded as ? shows it, less its leading
 * blanks, a date as DTOC() gives it (the guide's PAD()). */
static int str_pad(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result, int side, const char *who) {
    int width, slen, n, lpad = 0, rpad = 0, plen = 1, i, o;
    const char *s, *pad = " ";
    char *buf, conv[64];
    if (nargs < 2 || args[1].type != VAL_NUM ||
        (args[0].type != VAL_CHAR && args[0].type != VAL_NUM && args[0].type != VAL_DATE)) {
        ctx->error = who;
        return -1;
    }
    width = args[1].num > STRING_ROOM ? STRING_ROOM + 1 : (int)args[1].num;
    if (width < 0) width = 0;
    if (width > STRING_ROOM) { ctx->error = "Out of memory"; return -1; }
    if (nargs >= 3 && args[2].type == VAL_CHAR && val_len(&args[2]) > 0) {
        unsigned c;
        pad = val_text(&args[2]);
        plen = cp_decode(pad, val_len(&args[2]), &c);   /* its first character */
    }
    if (args[0].type == VAL_NUM) {
        val_to_display(&args[0], conv, sizeof conv);
        for (s = conv; *s == ' '; s++) ;
        n = (int)strlen(s);
    } else if (args[0].type == VAL_DATE) {
        date_to_display(args[0].date, conv, cmd_get_date_format(), cmd_get_century(), cmd_get_mark());
        s = conv;
        n = (int)strlen(s);
    } else {
        s = val_text(&args[0]);
        n = val_len(&args[0]);
    }
    slen = cp_chars(s, n);                 /* in characters (codepage.h) */
    if (slen >= width) {
        *result = val_strn(s, cp_offset(s, n, width));
        return 0;
    }
    if (side < 0) lpad = width - slen;
    else if (side > 0) rpad = width - slen;
    else { lpad = (width - slen) / 2; rpad = width - slen - lpad; }
    buf = malloc((size_t)(lpad + rpad) * (size_t)plen + (size_t)n + 1);
    if (!buf) { ctx->error = "Out of memory"; return -1; }
    o = 0;
    for (i = 0; i < lpad; i++) { memcpy(buf + o, pad, (size_t)plen); o += plen; }
    memcpy(buf + o, s, (size_t)n); o += n;
    for (i = 0; i < rpad; i++) { memcpy(buf + o, pad, (size_t)plen); o += plen; }
    *result = val_strn(buf, o);
    free(buf);
    return 0;
}

static int fn_padr(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    return str_pad(ctx, args, nargs, result, 1, "PADR requires (value, width [, char])");
}

static int fn_padl(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    return str_pad(ctx, args, nargs, result, -1, "PADL requires (value, width [, char])");
}

static int fn_padc(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    return str_pad(ctx, args, nargs, result, 0, "PADC requires (value, width [, char])");
}

static int fn_left(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int n, slen;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_NUM) {
        ctx->error = "LEFT requires (string, count)";
        return -1;
    }
    n = (int)args[1].num;
    slen = val_len(&args[0]);
    if (n < 0) n = 0;
    *result = val_strn(val_text(&args[0]), cp_offset(val_text(&args[0]), slen, n));   /* n characters */
    return 0;
}

static int fn_right(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int n, slen;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_NUM) {
        ctx->error = "RIGHT requires (string, count)";
        return -1;
    }
    n = (int)args[1].num;
    slen = val_len(&args[0]);
    if (n < 0) n = 0;
    {   /* the last n characters */
        const char *s = val_text(&args[0]);
        int chars = cp_chars(s, slen), b;
        if (n > chars) n = chars;
        b = cp_offset(s, slen, chars - n);
        *result = val_strn(s + b, slen - b);
    }
    return 0;
}

/* VALTYPE(value): its type as a letter, the value itself (TYPE() takes text) */
static int fn_valtype(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    const char *t = "U";
    (void)ctx;
    if (nargs >= 1) {
        switch (args[0].type) {
        case VAL_NUM:   t = "N"; break;
        case VAL_CHAR:  t = "C"; break;
        case VAL_DATE:  t = "D"; break;
        case VAL_LOGIC: t = "L"; break;
        case VAL_ARRAY: t = "A"; break;
        case VAL_BLOCK: t = "B"; break;
        case VAL_OBJECT: t = "O"; break;
        default:        t = "U"; break;
        }
    }
    *result = val_str(t);
    return 0;
}

/* QOUT / QQOUT: what ? and ?? are */
static int fn_qout(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    cmd_qout(args, nargs, 1, 0);
    *result = val_nil();
    return 0;
}

static int fn_qqout(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    cmd_qout(args, nargs, 0, 0);
    *result = val_nil();
    return 0;
}

static int fn_procname(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int line;
    (void)ctx;
    *result = val_str(prog_procname(nargs >= 1 && args[0].type == VAL_NUM ? (int)args[0].num : 0, &line));
    return 0;
}

static int fn_procline(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int line;
    (void)ctx;
    prog_procname(nargs >= 1 && args[0].type == VAL_NUM ? (int)args[0].num : 0, &line);
    *result = val_num(line);
    return 0;
}

static int fn_pcount(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int n = ast_block_pcount();   /* inside a block: the block's arguments */
    (void)ctx; (void)args; (void)nargs;
    *result = val_num(n >= 0 ? n : prog_pcount());
    return 0;
}

static int fn_str(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[64];
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "STR requires (number [, width [, decimals]])";
        return -1;
    }
    if ((nargs < 2 || args[1].type != VAL_NUM) && val_dbase_widths()) {
        /* no width: ten columns and no decimals (dBASE III) */
        val_fit_number(args[0].num, 10, 0, 1, buf, sizeof buf);   /* half up, as dBASE's ROUND */
    } else if (nargs < 2 || args[1].type != VAL_NUM) {
        /* no width: the number as ? shows it, its own width and decimals
         * (Clipper) */
        val_to_display(&args[0], buf, sizeof(buf));
    } else {
        int width = (int)args[1].num;
        int dec = 0;
        double n = args[0].num;
        if (nargs >= 3 && args[2].type == VAL_NUM) dec = (int)args[2].num;
        if (val_dbase_widths()) {
            /* dBASE III: decimals past 15 or not less than the width are
             * its error 63; a width of 0 is the null string, a negative
             * one its ten columns.  Its widest is 19, which is not held
             * here (a program asks STR(n, 20, 2) of an amount) */
            if (dec > 15 || (dec > 0 && dec >= width && width > 0)) {
                prog_exec_error("STR() : Out of range.");
                *result = val_str("");
                return 0;
            }
            if (width == 0) { *result = val_str(""); return 0; }
            if (width < 0) width = 10;
        }
        val_fit_number(n, width, dec > 0 ? dec : 0, 1, buf, sizeof buf);
    }
    *result = val_str(buf);
    return 0;
}

static int fn_val(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "VAL requires (string)";
        return -1;
    }
    {
        /* as wide as its string, with the string's own decimals */
        const char *s = val_text(&args[0]);
        const char *dot = strchr(s, '.');
        int len = (int)strlen(s), dec = 0, w;
        if (dot)
            while (dot[1 + dec] >= '0' && dot[1 + dec] <= '9') dec++;
        w = len - (dec > 0 ? dec + 1 : 0);
        if (val_dbase_widths())   /* as wide as the string, SET DECIMALS (dBASE) */
            *result = val_num_dec(atof(s), val_set_decimals, len > 0 ? len : 1);
        else
            *result = val_num_dec(atof(s), dec, w > 0 ? w : 1);
    }
    return 0;
}

static int fn_chr(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "CHR requires (number)";
        return -1;
    }
    if (val_dbase_widths() && (args[0].num < 0 || args[0].num > (cp_current() == CP_UTF8 ? 0x10FFFF : 255)))
        prog_exec_error("CHR() : Out of range.");   /* dBASE III's 57; the code taken modulo 256 */
    {   /* a byte in CP437; in UTF-8 the code point's character (ruling 3) */
        char buf[4];
        int n = cp_encode((unsigned)(int)args[0].num & (cp_current() == CP_UTF8 ? 0x1FFFFFu : 0xFFu), buf);
        *result = val_strn(buf, n);   /* CHR(0) is a one-character string */
    }
    return 0;
}

/* Bytes, whatever the codepage (docs/plans/xbase-utf8.md): for what is
 * not text -- a SAVESCREEN string, a record's raw bytes -- where in UTF-8
 * the character functions would decode it.  BLEN(s), BSUBSTR(s, start
 * [, count]) (1-based, negative from the end, as SUBSTR), BASC(s) the
 * first byte's value, BCHR(n) the byte n. */
static int fn_blen(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    if (nargs < 1 || args[0].type != VAL_CHAR) { ctx->error = "BLEN requires (string)"; return -1; }
    *result = val_num((double)val_len(&args[0]));
    return 0;
}

static int fn_bsubstr(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int start, len, slen;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_NUM) {
        ctx->error = "BSUBSTR requires (string, start [, count])";
        return -1;
    }
    slen = val_len(&args[0]);
    start = (int)args[1].num - 1;
    if ((int)args[1].num < 0) start = slen + (int)args[1].num;
    if (start < 0) start = 0;
    if (start >= slen) { *result = val_str(""); return 0; }
    len = slen - start;
    if (nargs >= 3 && args[2].type == VAL_NUM && (int)args[2].num < len) len = (int)args[2].num;
    if (len < 0) len = 0;
    *result = val_strn(val_text(&args[0]) + start, len);
    return 0;
}

static int fn_basc(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    if (nargs < 1 || args[0].type != VAL_CHAR) { ctx->error = "BASC requires (string)"; return -1; }
    *result = val_num(val_len(&args[0]) > 0 ? (double)(unsigned char)val_text(&args[0])[0] : 0.0);
    return 0;
}

static int fn_bchr(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char c;
    if (nargs < 1 || args[0].type != VAL_NUM) { ctx->error = "BCHR requires (number)"; return -1; }
    c = (char)(int)args[0].num;
    *result = val_strn(&c, 1);
    return 0;
}

/* FoxPro's names for asking (ruling 1): CPCURRENT() the program's
 * codepage, 437 or 65001 (UTF-8, Windows' number for it); CPDBF() the
 * current table's mark -- 437, 850, 1252 -- or 0 for a table without one,
 * which is read in the program's (docs/plans/xbase-utf8.md) */
static int fn_cpcurrent(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_num(cp_current());
    return 0;
}

static int fn_cpdbf(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)args; (void)nargs;
    *result = val_num(ctx->db && dbf_is_open(ctx->db) ? ctx->db->codepage : 0);
    return 0;
}

/* KEYCHAR(nKey): the character a key stands for, "" for a key that is
 * none (an arrow, a function key, Alt-A).  In UTF-8 a character past
 * U+00FF comes from INKEY() as its code point plus 65536, so it can be
 * told from Clipper's own key numbers (docs/plans/xbase-utf8.md). */
static int fn_keychar(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[4];
    int c;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "KEYCHAR requires (key)";
        return -1;
    }
    c = cp_key_char((int)args[0].num);
    *result = c < 0 ? val_str("") : val_strn(buf, cp_encode((unsigned)c, buf));
    return 0;
}

/* A small number dBASE III shows three columns wide (ROW(), INKEY() ...);
 * Clipper's ten */
static value_t val_narrow(int n, int width) {
    return val_dbase_widths() ? val_num_dec((double)n, 0, width) : val_num((double)n);
}

static int fn_asc(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "ASC requires (string)";
        return -1;
    }
    {   /* the first character's number: a byte, or a code point (ruling 3) */
        unsigned c = 0;
        if (val_len(&args[0]) > 0) cp_decode(val_text(&args[0]), val_len(&args[0]), &c);
        *result = val_narrow((int)c, cp_current() == CP_UTF8 ? 10 : 4);   /* four columns in dBASE III */
    }
    return 0;
}

/* TYPE(cExp): the type of what the expression text evaluates to (it was
 * the type of the text itself, "C" for everything -- DBU's "is the filter
 * logical?" could never be true): C N D L A B O M, U for an undefined
 * name (or NIL), UE when the text does not compile (Clipper's; U under
 * dBASE III's display, as dBASE III says). */
/* Text that is a memo field's name, [alias->]name: TYPE() says M (dBASE
 * III and the Clipper guide; it said C) */
static int names_memo_field(expr_ctx_t *ctx, const char *t) {
    char alias[64] = "", name[64];
    const char *arrow;
    dbf_t *db;
    int i, k;
    t = skip_ws(t);
    arrow = strstr(t, "->");
    if (arrow) {
        for (k = 0; t + k < arrow && k < 63 && !isspace((unsigned char)t[k]); k++) alias[k] = t[k];
        alias[k] = '\0';
        t = skip_ws(arrow + 2);
        if (str_icmp(alias, "M") == 0 || str_icmp(alias, "MEMVAR") == 0) return 0;
    }
    for (k = 0; k < 63 && (isalnum((unsigned char)t[k]) || t[k] == '_'); k++) name[k] = t[k];
    name[k] = '\0';
    if (!k || *skip_ws(t + k)) return 0;
    if (alias[0] && str_icmp(alias, "FIELD") != 0 && str_icmp(alias, "_FIELD") != 0)
        db = ctx->area_lookup ? ctx->area_lookup(alias) : NULL;
    else
        db = ctx->db;
    if (!db || !dbf_is_open(db) || (i = dbf_find_field(db, name)) < 0) return 0;
    return db->fields[i].type == 'M';
}

static int fn_type(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    value_t v;
    const char *saved_error;
    int rc;
    if (nargs < 1) {
        *result = val_str("U");
        return 0;
    }
    if (args[0].type != VAL_CHAR) {   /* dBASE III's error 11, Clipper's argument error */
        ctx->error = "TYPE requires (character expression)";
        return -1;
    }
    saved_error = ctx->error;
    ctx->error = NULL;
    prog_error_hush(1);
    memvar_locals_hidden++;   /* the text is a macro's: LOCALs are not there (Clipper's TYPE("x") of a LOCAL is "U") */
    rc = ast_eval_dynamic(val_text(&args[0]), ctx, &v);
    memvar_locals_hidden--;
    prog_error_hush(0);
    if (rc != 0) {
        const char *msg = ctx->error ? ctx->error : "";
        int undefined = strstr(msg, "not found") != NULL || strstr(msg, "Cannot resolve") != NULL;
        ctx->error = saved_error;
        /* dBASE III has no UE: text that does not compile is U there */
        *result = val_str(undefined || val_dbase_widths() ? "U" : "UE");
        return 0;
    }
    ctx->error = saved_error;
    switch (v.type) {
    case VAL_NUM:    *result = val_str("N"); break;
    case VAL_CHAR:   *result = val_str(names_memo_field(ctx, val_text(&args[0])) ? "M" : "C"); break;
    case VAL_DATE:   *result = val_str("D"); break;
    case VAL_LOGIC:  *result = val_str("L"); break;
    case VAL_ARRAY:  *result = val_str("A"); break;
    case VAL_BLOCK:  *result = val_str("B"); break;
    case VAL_OBJECT: *result = val_str("O"); break;
    default:         *result = val_str("U"); break;
    }
    return 0;
}

/* ---- Numeric functions ---- */

static int fn_int(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "INT requires (number)";
        return -1;
    }
    {
        double t = trunc(args[0].num);   /* not through an int: 2**31 wrapped */
        if (val_dbase_widths()) {        /* the argument's whole width, no decimals (dBASE) */
            const value_t *a = &args[0];
            *result = val_num_dec(t, 0, val_int_width(a) + (a->ndec > 0 ? a->ndec + 1 : 0));
        } else {
            *result = val_num(t);
        }
    }
    return 0;
}

static int fn_round(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    double n, p;
    (void)ctx;
    if (nargs < 2 || args[0].type != VAL_NUM || args[1].type != VAL_NUM) {
        ctx->error = "ROUND requires (number, decimals)";
        return -1;
    }
    n = args[0].num;
    {
        /* a half up in dBASE (ROUND(-2.5, 0) is -2), away from zero in
         * Clipper (-3); a negative count rounds to tens, hundreds
         * (ROUND(123, -1) is 120, both) */
        int dec = (int)args[1].num, i, up = val_dbase_widths();
        double r, s;
        p = 1.0;
        for (i = 0; i < (dec < 0 ? -dec : dec); i++) p *= 10.0;
        s = dec >= 0 ? n * p : n / p;
        s = (up || s >= 0) ? floor(s + 0.5) : -floor(-s + 0.5);
        r = dec >= 0 ? s / p : s * p;
        if (val_dbase_widths())   /* one wider, the argument's decimals (dBASE) */
            *result = val_num_dec(r, args[0].ndec, val_int_width(&args[0]) + 1);
        else
            *result = val_num_dec(r, dec > 0 ? dec : 0, 0);
    }
    return 0;
}

static int fn_abs(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "ABS requires (number)";
        return -1;
    }
    *result = val_num_dec(my_fabs(args[0].num), args[0].ndec, args[0].nwidth);
    return 0;
}

static int fn_mod(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 2 || args[0].type != VAL_NUM || args[1].type != VAL_NUM) {
        ctx->error = "MOD requires (number, divisor)";
        return -1;
    }
    if (args[1].num == 0.0) {   /* MOD(x, 0) is x: dBASE III's, and Clipper's MOD.PRG */
        *result = args[0];
        if (val_dbase_widths())   /* one wider, as dBASE shows it (MOD(5, 0) is " 5") */
            *result = val_num_dec(args[0].num, args[0].ndec, val_int_width(&args[0]) + 1);
        return 0;
    }
    {
        /* the remainder on the divisor's side, as dBASE's MOD and CA's
         * MOD.PRG give it: MOD(-123, 7) is 3, not fmod's -4 */
        double a = args[0].num, b = args[1].num, r = fmod(a, b);
        if (r != 0 && ((r < 0) != (b < 0))) r += b;
        if (val_dbase_widths())   /* the dividend's width and one, its decimals (dBASE) */
            *result = val_num_dec(r, args[0].ndec, val_int_width(&args[0]) + 1);
        else {
            *result = val_num(r);
        }
    }
    return 0;
}


static int fn_sqrt(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "SQRT requires (number)";
        return -1;
    }
    if (args[0].num < 0 && val_dbase_widths()) {   /* dBASE III's 61, and no number; Clipper's 0 */
        prog_exec_error("SQRT() : Negative.");
        *result = val_num_dec(NAN, val_set_decimals, val_int_width(&args[0]));
        return 0;
    }
    *result = val_num_dec(my_sqrt(args[0].num), val_set_decimals,
                          val_dbase_widths() ? val_int_width(&args[0]) : 0);   /* the argument's width (dBASE) */
    return 0;
}

static int fn_max(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs >= 2 && args[0].type == VAL_DATE && args[1].type == VAL_DATE && !val_dbase_widths()) {
        *result = args[0].date > args[1].date ? args[0] : args[1];   /* Clipper's: two dates too */
        return 0;
    }
    if (nargs < 2 || args[0].type != VAL_NUM || args[1].type != VAL_NUM) {
        ctx->error = "MAX requires (number, number)";
        return -1;
    }
    *result = args[0].num > args[1].num ? args[0] : args[1];   /* the argument, as it is */
    if (val_dbase_widths()) {   /* the wider of the two, and the more decimals (dBASE) */
        int nl = val_int_width(&args[0]), nr = val_int_width(&args[1]);
        int dl = args[0].ndec, dr = args[1].ndec;
        *result = val_num_dec(result->num, dl > dr ? dl : dr, nl > nr ? nl : nr);
    }
    return 0;
}

static int fn_min(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs >= 2 && args[0].type == VAL_DATE && args[1].type == VAL_DATE && !val_dbase_widths()) {
        *result = args[0].date < args[1].date ? args[0] : args[1];   /* Clipper's: two dates too */
        return 0;
    }
    if (nargs < 2 || args[0].type != VAL_NUM || args[1].type != VAL_NUM) {
        ctx->error = "MIN requires (number, number)";
        return -1;
    }
    *result = args[0].num < args[1].num ? args[0] : args[1];
    if (val_dbase_widths()) {   /* the wider of the two, and the more decimals (dBASE) */
        int nl = val_int_width(&args[0]), nr = val_int_width(&args[1]);
        int dl = args[0].ndec, dr = args[1].ndec;
        *result = val_num_dec(result->num, dl > dr ? dl : dr, nl > nr ? nl : nr);
    }
    return 0;
}

/* ---- Date functions ---- */

static int fn_date(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_date(date_today());
    return 0;
}

static int fn_dtoc(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[16];
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "DTOC requires (date)";
        return -1;
    }
    date_to_display(args[0].date, buf, cmd_get_date_format(), cmd_get_century(), cmd_get_mark());
    *result = val_str(buf);
    return 0;
}

static int fn_ctod(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "CTOD requires (string)";
        return -1;
    }
    *result = val_date(date_from_display_ex(val_text(&args[0]), cmd_get_date_format(), cmd_get_epoch(),
                                            DATE_NEED_ALL | (val_dbase_widths() ? DATE_CARRY : 0)));
    return 0;
}

static int fn_day(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int y, m, d;
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "DAY requires (date)";
        return -1;
    }
    if (args[0].date == 0) { *result = val_num_dec(0, 0, 3); return 0; }
    date_from_jdn(args[0].date, &y, &m, &d);
    *result = val_num_dec((double)d, 0, 3);
    return 0;
}

static int fn_month(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int y, m, d;
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "MONTH requires (date)";
        return -1;
    }
    if (args[0].date == 0) { *result = val_num_dec(0, 0, 3); return 0; }
    date_from_jdn(args[0].date, &y, &m, &d);
    *result = val_num_dec((double)m, 0, 3);
    return 0;
}

static int fn_year(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int y, m, d;
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "YEAR requires (date)";
        return -1;
    }
    if (args[0].date == 0) { *result = val_num_dec(0, 0, 5); return 0; }   /* an empty date has no year */
    date_from_jdn(args[0].date, &y, &m, &d);
    *result = val_num_dec((double)y, 0, 5);
    return 0;
}

static int fn_dow(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "DOW requires (date)";
        return -1;
    }
    *result = val_num_dec(args[0].date == 0 ? 0 : (double)date_dow(args[0].date), 0,
                          val_dbase_widths() ? 2 : 3);   /* dBASE's two wide; Clipper's three, as YEAR()'s family */
    return 0;
}

static int fn_cdow(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "CDOW requires (date)";
        return -1;
    }
    /* the blank date's day: "Unknown" to dBASE III, "" to Clipper */
    *result = val_str(args[0].date == 0 ? (val_dbase_widths() ? "Unknown" : "") : date_dow_name(date_dow(args[0].date)));
    return 0;
}

static int fn_cmonth(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int y, m, d;
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "CMONTH requires (date)";
        return -1;
    }
    if (args[0].date == 0) { *result = val_str(val_dbase_widths() ? "Unknown" : ""); return 0; }
    date_from_jdn(args[0].date, &y, &m, &d);
    *result = val_str(date_month_name(m));
    return 0;
}

static int fn_empty(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1) {
        *result = val_logic(1);
        return 0;
    }
    switch (args[0].type) {
    case VAL_CHAR: {
        const char *p = val_text(&args[0]);
        int n = val_len(&args[0]), i = 0;
        while (i < n && p[i] == ' ') i++;
        *result = val_logic(i == n);
        break;
    }
    case VAL_NUM:
        *result = val_logic(args[0].num == 0.0);
        break;
    case VAL_LOGIC:
        *result = val_logic(args[0].logic == 0);
        break;
    case VAL_DATE:
        *result = val_logic(args[0].date == 0);
        break;
    case VAL_ARRAY: *result = val_logic(!args[0].array || args[0].array->len == 0); return 0;
    case VAL_BLOCK: case VAL_OBJECT: *result = val_logic(0); return 0;
    default:
        *result = val_logic(1);
        break;
    }
    return 0;
}

/* ---- IIF (inline if) ---- */

static int fn_iif(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 3) {
        ctx->error = "IIF requires (cond, true_val, false_val)";
        return -1;
    }
    if (args[0].type != VAL_LOGIC) {   /* dBASE III and Clipper both refuse it */
        ctx->error = "Not a Logical expression";
        return -1;
    }
    *result = args[0].logic ? args[1] : args[2];
    return 0;
}

/* ---- FILE (test file existence) ---- */

static int fn_file(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "FILE requires (filename)";
        return -1;
    }
    {
        FILE *f = xb_fopen(val_text(&args[0]), "r");
        if (!f) {
            char up[256];
            str_copy(up, val_text(&args[0]), sizeof(up));
            str_upper(up);
            f = xb_fopen(up, "r");
        }
        if (f) {
            fclose(f);
            *result = val_logic(1);
        } else {
            *result = val_logic(0);
        }
    }
    return 0;
}

/* ---- DTOS (date to string YYYYMMDD for indexing) ---- */

static int fn_dtos(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int y, m, d;
    char buf[16];
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "DTOS requires (date)";
        return -1;
    }
    if (args[0].date == 0) { *result = val_str("        "); return 0; }   /* eight blanks */
    date_from_jdn(args[0].date, &y, &m, &d);
    buf[0] = '0' + (y / 1000) % 10;
    buf[1] = '0' + (y / 100) % 10;
    buf[2] = '0' + (y / 10) % 10;
    buf[3] = '0' + y % 10;
    buf[4] = '0' + (m / 10);
    buf[5] = '0' + (m % 10);
    buf[6] = '0' + (d / 10);
    buf[7] = '0' + (d % 10);
    buf[8] = '\0';
    *result = val_str(buf);
    return 0;
}

/* ---- Screen position ---- */

static int fn_row(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    cmd_output_newline_flush();   /* a ? that asks: its new line first */
    *result = val_narrow(screen_get_row(), 3);
    return 0;
}

static int fn_col(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    cmd_output_newline_flush();   /* a ? that asks: its new line first */
    *result = val_narrow(screen_get_col(), 3);
    return 0;
}

static int fn_prow(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    cmd_output_newline_flush();   /* a ? that asks: its new line first */
    *result = val_narrow(screen_get_prow(), 4);
    return 0;
}

static int fn_pcol(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    cmd_output_newline_flush();   /* a ? that asks: its new line first */
    *result = val_narrow(screen_get_pcol(), 4);
    return 0;
}

/* ---- BAR() / PROMPT() — popup menu result ---- */
static int fn_bar(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_num((double)menu_last_bar());
    return 0;
}

static int fn_prompt_func(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_str(menu_last_prompt());
    return 0;
}

static int fn_pad(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_str(menu_last_pad());
    return 0;
}

static int fn_popup_func(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_str(menu_last_popup());
    return 0;
}

/* ---- STUFF(str, start, delete, insert) ---- */
static int fn_stuff(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    const char *s, *ins;
    int start, del, slen, ilen, total;
    char *buf;
    if (nargs < 4 || args[0].type != VAL_CHAR || args[3].type != VAL_CHAR) {
        *result = val_str("");
        return 0;
    }
    s = val_text(&args[0]);
    slen = val_len(&args[0]);
    ins = val_text(&args[3]);
    ilen = val_len(&args[3]);
    start = (int)args[1].num;
    del = (int)args[2].num;
    {   /* start and del count characters (codepage.h); bytes from here */
        int chars = cp_chars(s, slen), b;
        if (start < 1) start = 1;
        if (start > chars + 1) start = chars + 1;
        if (del < 0) del = 0;
        if (start - 1 + del > chars) del = chars - (start - 1);
        b = cp_offset(s, slen, start - 1);
        del = cp_offset(s + b, slen - b, del);
        start = b + 1;
    }
    total = slen - del + ilen;
    buf = malloc((size_t)total + 1);
    if (!buf) { ctx->error = "Out of memory"; return -1; }
    memcpy(buf, s, (size_t)(start - 1));
    memcpy(buf + start - 1, ins, (size_t)ilen);
    memcpy(buf + start - 1 + ilen, s + start - 1 + del, (size_t)(slen - (start - 1) - del));
    *result = val_strn(buf, total);
    free(buf);
    return 0;
}

/* ---- TRANSFORM(expr, picture) ---- */
/* TRANSFORM of a number: the picture's functions (@B left, @( negatives
 * in parentheses, @C / @X "CR" / "DB" after, @Z zero as blanks, @E
 * European), then the template -- the digits right-justified into the
 * 9 / # / * / $ positions, '.' the point, ',' kept (blank before the
 * first digit), other characters literal; a number too wide fills the
 * positions with asterisks.  No template: the number's own display.
 *
 * The two dialects part on the functions.  Clipper (the guide, and
 * Harbour's tests, which were Clipper's output): @( puts "(" in the
 * field's first place and ")" after it; with a digit in that place there
 * is no room, and the digits are stars ("( 12)", "(***)").  dBASE III
 * PLUS: the number is cut to the template's decimals, not rounded, and
 * formatted with its sign; @B moves it left, @( and @X take the minus
 * out (a blank in its place, or nothing after @B), @( puts the field
 * between parentheses -- between blanks for a number not negative --
 * and a leading $ or * fills every blank before the first digit. */

/* @( in Clipper: "(" in the field's first place, ")" after it */
static void paren_field(char *f, int size) {
    if (f[0] != ' ') {
        char *c;
        for (c = f; *c; c++)
            if (isdigit((unsigned char)*c)) *c = '*';
    }
    if (f[0]) f[0] = '(';
    strncat(f, ")", (size_t)size - strlen(f) - 1);
}

/* a formatted number with no digit but 0 */
static int shows_zero(const char *s) {
    for (; *s; s++) if (*s >= '1' && *s <= '9') return 0;
    return 1;
}

/* x with ndec decimals as dBASE III PLUS's TRANSFORM has it: rounded to
 * SET DECIMALS, half to even (the 8087's; 1.5 and 2.5 are both 2 under
 * SET DECIMALS TO 0), then cut to ndec -- 1.99 in 99 is 1, 1.996 in 9.99
 * is 2.00.  The minus goes only with a number that rounded to zero:
 * -0.006 in 99.99 is -0.01, and under SET DECIMALS TO 4 -0.00. */
static void dbase_digits(char *buf, int size, double x, int ndec) {
    char t[128], *dot;
    int have;
    snprintf(t, sizeof t, "%.*f", val_set_decimals, x);
    if (shows_zero(t)) snprintf(t, sizeof t, "%.*f", val_set_decimals, 0.0);
    dot = strchr(t, '.');
    if (ndec == 0) {
        if (dot) *dot = '\0';
    } else {
        if (!dot) { dot = t + strlen(t); strcat(t, "."); }
        have = (int)strlen(dot + 1);
        if (have > ndec) dot[ndec + 1] = '\0';
        else while (have < ndec && strlen(t) < sizeof t - 1) { strcat(t, "0"); have++; }
    }
    snprintf(buf, (size_t)size, "%s", t);
}

/* the field's blanks moved to its right */
static void left_justify(char *out) {
    char *first = out;
    while (*first == ' ') first++;
    if (first > out) {
        size_t n = strlen(first);
        memmove(out, first, n);
        memset(out + n, ' ', (size_t)(first - out));
    }
}

static void append(char *out, int size, const char *s) {
    strncat(out, s, (size_t)size - strlen(out) - 1);
}

/* dBASE III's functions on the field, the number formatted with its sign */
static void dbase_functions(char *out, int size, double x, int left, int paren, int cr, int db) {
    char *minus;
    int neg = x < 0;
    if (left) left_justify(out);
    minus = strchr(out, '-');
    if (minus && (paren || db)) {
        if (left && paren) memmove(minus, minus + 1, strlen(minus));   /* @B(: the minus out */
        else *minus = minus > out && (minus[-1] == '$' || minus[-1] == '*') ? minus[-1] : ' ';
    }
    if (paren) {
        int n = (int)strlen(out);
        if (n + 3 <= size) {
            memmove(out + 1, out, (size_t)n + 1);
            out[0] = neg ? '(' : ' ';
            out[n + 1] = neg ? ')' : ' ';
            out[n + 2] = '\0';
        }
    }
    if (db && neg && !paren) append(out, size, " DB");
    else if (cr && x > 0) append(out, size, paren ? "CR" : " CR");   /* after @('s blank */
}

static void transform_number(const value_t *v, const char *picture, char *out, int size) {
    const char *tpl = picture;
    int left = 0, paren = 0, cr = 0, db = 0, zero_blank = 0, euro = 0;
    int ndig = 0, ndec = 0, seen = 0, o = 0, neg = v->num < 0, dbase = val_dbase_widths();
    int unsign;
    char num[128], digits[128];
    const char *q;
    if (*tpl == '@') {
        for (tpl++; *tpl && *tpl != ' '; tpl++) {
            switch (toupper((unsigned char)*tpl)) {
            case 'B': left = 1; break;
            case '(': paren = 1; break;
            case 'C': cr = 1; break;
            case 'X': db = 1; break;
            case 'Z': zero_blank = 1; break;
            case 'E': euro = 1; break;
            default: break;
            }
        }
        tpl = skip_ws(tpl);
    }
    for (q = tpl; *q; q++) {
        if (*q == '.' && !seen) seen = 1;
        else if (*q == '9' || *q == '#' || *q == '*' || *q == '$') { if (seen) ndec++; else ndig++; }
    }
    if (ndig + ndec == 0) {   /* functions only: the number's own display */
        if (dbase) {   /* dBASE III: ten columns and SET DECIMALS */
            value_t a = *v;
            a.nwidth = 10;
            a.ndec = (short)val_set_decimals;
            val_to_display(&a, out, size);
            if (zero_blank && v->num == 0) memset(out, ' ', strlen(out));
            dbase_functions(out, size, v->num, left, paren, cr, db);
            return;
        }
        if (paren && neg) {   /* its magnitude's display, in parentheses */
            value_t a = *v;
            a.num = fabs(v->num);
            val_to_display(&a, out, size);
            paren_field(out, size);
            return;
        }
        {
            value_t a = *v;
            if (db && neg) a.num = fabs(v->num);   /* DB takes the minus's place */
            val_to_display(&a, out, size);
        }
        if (zero_blank && v->num == 0) memset(out, ' ', strlen(out));
        if (left) left_justify(out);
        if (cr && v->num > 0) append(out, size, " CR");
        else if (db && neg) append(out, size, " DB");
        return;
    }
    /* the digits, as many as the template has, the sign taken by the
     * picture (Clipper's @( and @X; dBASE's later, from the field).  A
     * number shown as zero has no minus (val_unsign_zero), but keeps
     * @('s parentheses: dBASE III PLUS shows -0.004 as 0.00, and with
     * @( 99.99 as ( 0.00) */
    unsign = paren || db;
    if (dbase) {
        dbase_digits(num, sizeof(num), v->num, ndec);
    } else {
        snprintf(num, sizeof(num), "%.*f", ndec, fabs(v->num));
        if (!unsign && !shows_zero(num)) snprintf(num, sizeof(num), "%.*f", ndec, v->num);
    }
    {
        char *dot = strchr(num, '.');
        int intlen = dot ? (int)(dot - num) : (int)strlen(num);
        if (intlen > ndig || !isfinite(v->num)) {   /* too wide, or an overflow: asterisks */
            memset(digits, '*', (size_t)(ndig + ndec));
            digits[ndig + ndec] = '\0';
        } else {
            memset(digits, ' ', (size_t)(ndig - intlen));
            memcpy(digits + ndig - intlen, num, (size_t)intlen);
            if (ndec > 0) memcpy(digits + ndig, dot + 1, (size_t)ndec);
            digits[ndig + ndec] = '\0';
        }
    }
    if (zero_blank && v->num == 0) memset(digits, ' ', strlen(digits));
    {
        int di = 0, started = 0;
        char fill = 0;   /* dBASE III: a $ or * fills every blank before the first digit */
        if (dbase)
            for (q = tpl; *q && !fill; q++)
                if (*q == '$' || *q == '*') fill = *q;
        for (q = tpl; *q && o < size - 1; q++) {
            if (*q == '9' || *q == '#' || *q == '*' || *q == '$') {
                char c = digits[di++];
                if (c != ' ') started = 1;
                else if (fill) c = fill;
                else if (*q == '*' || *q == '$') c = *q;
                out[o++] = c;
            } else if (*q == '.' && !started && di <= ndig) {
                out[o++] = euro ? ',' : '.';
                started = 1;
            } else if (*q == '.') {
                out[o++] = euro ? ',' : '.';
            } else if (*q == ',') {
                out[o++] = started ? (euro ? '.' : ',') : (fill ? fill : ' ');
            } else {
                out[o++] = *q;
            }
        }
        out[o] = '\0';
    }
    if (dbase) {
        dbase_functions(out, size, v->num, left, paren, cr, db);
        return;
    }
    if (paren && neg) {   /* the sign as parentheses */
        paren_field(out, size);
        if (left) left_justify(out);
    } else {
        if (left) left_justify(out);   /* the field's digits left, then DB after it */
        if (db && neg) append(out, size, " DB");
    }
    if (cr && v->num > 0) append(out, size, " CR");
}

static int fn_transform(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[256], formatted[256];
    (void)ctx;
    if (nargs < 2) { *result = val_str(""); return 0; }
    if (args[0].type == VAL_NUM) {
        transform_number(&args[0], args[1].type == VAL_CHAR ? val_text(&args[1]) : "", formatted, (int)sizeof(formatted));
        *result = val_str(formatted);
        return 0;
    }
    {
        /* Character, date and logical values: the guide's function string
         * ('@' and letters, a space, then the template) and its template.
         * Character: @! upper-cases, @R inserts the template's literal
         * characters (without it they overwrite), @S<n> keeps n
         * characters; A N X 9 # take a character as it is and ! upper-cases
         * it.  Without @R the result is no longer than the value; with it,
         * as long as the template.  Date: @E is the British order, else
         * DTOC().  Logical: the template's first L or Y is T/F or Y/N, its
         * other characters copied (Harbour's results where the guide is
         * silent) */
        const char *pic = args[1].type == VAL_CHAR ? val_text(&args[1]) : "";
        char funcs[32] = "";
        const char *tmpl = pic;
        int upper = 0, insert = 0, scroll = 0, british = 0;
        if (*pic == '@') {
            int k = 0;
            const char *p = pic + 1;
            while (*p && *p != ' ' && k < (int)sizeof(funcs) - 1) funcs[k++] = *p++;
            funcs[k] = '\0';
            tmpl = *p == ' ' ? p + 1 : p;
            for (p = funcs; *p; p++) {
                char fc = (char)toupper((unsigned char)*p);
                if (fc == '!') upper = 1;
                else if (fc == 'R') insert = 1;
                else if (fc == 'E') british = 1;
                else if (fc == 'S') { scroll = atoi(p + 1); while (p[1] >= '0' && p[1] <= '9') p++; }
            }
        }
        if (args[0].type == VAL_DATE) {
            val_to_string(&args[0], buf, sizeof(buf));
            if (british && strlen(buf) >= 8 && buf[2] == '/' && buf[5] == '/') {
                char t[3] = { buf[0], buf[1], 0 };
                buf[0] = buf[3]; buf[1] = buf[4]; buf[3] = t[0]; buf[4] = t[1];
            }
            *result = val_str(buf);
            return 0;
        }
        if (args[0].type == VAL_LOGIC) {
            int i = 0, done = 0;
            const char *t;
            if (!*tmpl) { *result = val_str(args[0].logic ? "T" : "F"); return 0; }
            for (t = tmpl; *t && i < (int)sizeof(formatted) - 1; t++) {
                char tc = (char)toupper((unsigned char)*t);
                if (tc == 'L' || tc == 'Y') {
                    if (!done) formatted[i++] = tc == 'L' ? (args[0].logic ? 'T' : 'F') : (args[0].logic ? 'Y' : 'N');
                    done = 1;
                } else formatted[i++] = *t;
            }
            formatted[i] = '\0';
            *result = val_str(formatted);
            return 0;
        }
        if (args[0].type != VAL_CHAR) {
            val_to_string(&args[0], buf, sizeof(buf));
            *result = val_str(buf);
            return 0;
        }
        {   /* the template's positions are characters (codepage.h) */
            const char *v = val_text(&args[0]);
            int vbytes = val_len(&args[0]), tlen = (int)strlen(tmpl);
            int vlen = cp_chars(v, vbytes);
            int cap = ((vlen > tlen ? vlen : tlen) + 1) * 4;
            char *out = malloc((size_t)cap + 1);
            int o = 0, vi = 0, vb = 0, t, nch = 0;
            if (!out) { ctx->error = "Out of memory"; return -1; }
            for (t = 0; ; t++) {
                unsigned c;
                if (tlen) {
                    char tc;
                    int symbol;
                    if (t >= tlen) break;
                    tc = tmpl[t];
                    symbol = strchr("ANX9#!anx", tc) != NULL;
                    if (!insert && vi >= vlen) break;
                    if (symbol) {
                        if (vi < vlen) vb += cp_decode(v + vb, vbytes - vb, &c); else c = ' ';
                        vi++;
                        if (tc == '!' || upper) c = (unsigned)towupper((wint_t)c);
                    } else {
                        c = (unsigned char)tc;
                        if (!insert && vi < vlen) { unsigned skip; vb += cp_decode(v + vb, vbytes - vb, &skip); vi++; }
                        else if (!insert) vi++;
                    }
                } else {
                    if (vi >= vlen) break;
                    vb += cp_decode(v + vb, vbytes - vb, &c);
                    vi++;
                    if (upper) c = (unsigned)towupper((wint_t)c);
                }
                if (scroll > 0 && nch >= scroll) break;
                o += cp_encode(c, out + o);
                nch++;
            }
            *result = val_strn(out, o);
            free(out);
        }
        return 0;
    }
}

/* ---- ISALPHA / ISUPPER / ISLOWER ---- */
static int fn_isalpha(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR || val_text(&args[0])[0] == '\0') {
        *result = val_logic(0); return 0;
    }
    {   /* the first character: ASCII in CP437, Unicode's letters in UTF-8 */
        unsigned c;
        cp_decode(val_text(&args[0]), val_len(&args[0]), &c);
        *result = val_logic(c < 0x80 ? ((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')) : iswalpha((wint_t)c) != 0);
    }
    return 0;
}

static int fn_isupper(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR || val_text(&args[0])[0] == '\0') {
        *result = val_logic(0); return 0;
    }
    {   /* the first character (codepage.h) */
        unsigned c;
        cp_decode(val_text(&args[0]), val_len(&args[0]), &c);
        *result = val_logic(c < 0x80 ? (c >= 'A' && c <= 'Z') : iswupper((wint_t)c) != 0);
    }
    return 0;
}

static int fn_islower(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR || val_text(&args[0])[0] == '\0') {
        *result = val_logic(0); return 0;
    }
    {   /* the first character (codepage.h) */
        unsigned c;
        cp_decode(val_text(&args[0]), val_len(&args[0]), &c);
        *result = val_logic(c < 0x80 ? (c >= 'a' && c <= 'z') : iswlower((wint_t)c) != 0);
    }
    return 0;
}

/* ---- VERSION / OS ---- */
static int fn_curdir(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[256];
    (void)ctx; (void)args; (void)nargs;
    if (getcwd(buf, sizeof(buf))) {
        *result = val_str(buf[0] == '/' ? buf + 1 : buf);   /* without its leading separator (the guide's) */
    } else {
        *result = val_str("");
    }
    return 0;
}

/* ADIR([spec], [names], [sizes], [dates], [times], [attributes]) --> the
 * count of matching files, the arrays (as far as they reach) filled with
 * each file's name, size, date, "HH:MM:SS" and attribute ("A", "D" for a
 * directory) -- DIRECTORY() is built on this */
static void adir_put(value_t *arr, int i, value_t v) {
    if (arr->type == VAL_ARRAY && arr->array && i < arr->array->len) arr->array->el[i] = v;
}

static int fn_adir(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int count = 0;
    DIR *dir;
    struct dirent *ent;
    const char *path = ".";
    const char *pattern = NULL;

    (void)ctx;
    if (nargs >= 1 && args[0].type == VAL_CHAR) pattern = val_text(&args[0]);

    dir = opendir(path);
    if (!dir) {
        *result = val_num(0);
        return 0;
    }

    while ((ent = readdir(dir)) != NULL) {
        if (ent->d_name[0] == '.' && (ent->d_name[1] == '\0' ||
            (ent->d_name[1] == '.' && ent->d_name[2] == '\0')))
            continue;  /* skip . and .. */
        if (pattern && !str_like(ent->d_name, pattern)) continue;
        if (nargs >= 2) {
            struct stat st;
            int have = xb_stat(ent->d_name, &st) == 0;
            adir_put(&args[1], count, val_str(ent->d_name));
            if (nargs >= 3) adir_put(&args[2], count, val_num(have ? (double)st.st_size : 0));
            if (nargs >= 4 || nargs >= 5) {
                struct tm *tm = have ? localtime(&st.st_mtime) : NULL;
                if (nargs >= 4)
                    adir_put(&args[3], count, tm ? val_date(date_to_jdn(tm->tm_year + 1900, tm->tm_mon + 1, tm->tm_mday)) : val_date(0));
                if (nargs >= 5) {
                    char hms[16];
                    if (tm) snprintf(hms, sizeof(hms), "%02d:%02d:%02d", tm->tm_hour, tm->tm_min, tm->tm_sec);
                    else str_copy(hms, "00:00:00", sizeof(hms));
                    adir_put(&args[4], count, val_str(hms));
                }
            }
            if (nargs >= 6) adir_put(&args[5], count, val_str(have && S_ISDIR(st.st_mode) ? "D" : "A"));
        }
        count++;
    }
    closedir(dir);

    *result = val_num((double)count);
    return 0;
}

static int fn_version(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_str("SLOW-32 xBase 1.0");
    return 0;
}

static int fn_os(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_str("SLOW-32");
    return 0;
}

/* ---- INKEY / LASTKEY / READKEY ---- */
static int fn_inkey(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    double timeout;
    (void)ctx;
    /* INKEY() = poll, INKEY(0) = wait forever, INKEY(n) = wait n seconds */
    if (nargs >= 1 && args[0].type == VAL_NUM) {
        timeout = args[0].num;
        if (timeout == 0.0) timeout = -1.0;  /* dBase: INKEY(0) = wait forever */
    } else {
        timeout = 0.0;  /* INKEY() with no args = poll */
    }
    *result = val_narrow(screen_inkey(timeout), 3);
    return 0;
}

static int fn_lastkey(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_num((double)screen_lastkey());
    return 0;
}

static int fn_readkey(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_narrow(screen_readkey(), 3);
    return 0;
}

/* ---- ERROR / MESSAGE / LINENO / PROGRAM ---- */
static int fn_error(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_num((double)prog_get_error_code());
    return 0;
}

static int fn_message(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_str(prog_get_error_message());
    return 0;
}

static int fn_lineno(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_num((double)prog_get_lineno());
    return 0;
}

static int fn_program(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_str(prog_get_program_name());
    return 0;
}

/* ---- Database info functions ---- */

/* SELECT([cAlias]): the alias's area, 0 when it is none (the Clipper
 * guide; the alias was passed over, the current area given) */
static int fn_select(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs >= 1 && args[0].type == VAL_CHAR) {
        char a[64];
        str_copy(a, val_text(&args[0]), sizeof a);
        trim_right(a);
        *result = val_num((double)(area_resolve_alias(skip_ws(a)) + 1));
        return 0;
    }
    *result = val_num((double)(area_get_current_idx() + 1));
    return 0;
}

static int fn_alias(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    work_area_t *wa;
    (void)ctx;
    if (nargs >= 1 && args[0].type == VAL_NUM) {
        int idx = (int)args[0].num - 1;
        wa = area_get(idx);
    } else {
        wa = area_get_current();
    }
    if (wa && wa->alias[0])
        *result = val_str(wa->alias);
    else
        *result = val_str("");
    return 0;
}

static int fn_dbf(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    work_area_t *wa;
    (void)ctx;
    if (nargs >= 1 && args[0].type == VAL_CHAR) {
        int idx = area_resolve_alias(val_text(&args[0]));
        if (idx >= 0) wa = area_get(idx);
        else { *result = val_str(""); return 0; }
    } else {
        wa = area_get_current();
    }
    /* dBASE III: the file as USE named it; Clipper's guide: the alias
     * (it was the file found, upper case, in both) */
    if (!dbf_is_open(&wa->db))
        *result = val_str("");
    else
        *result = val_str(val_dbase_widths() ? (wa->named[0] ? wa->named : wa->db.filename) : wa->alias);
    return 0;
}

static int fn_used(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    dbf_t *db;
    (void)ctx;
    if (nargs >= 1 && args[0].type == VAL_CHAR) {
        int idx = area_resolve_alias(val_text(&args[0]));
        if (idx >= 0) db = &area_get(idx)->db;
        else { *result = val_logic(0); return 0; }
    } else {
        db = &area_get_current()->db;
    }
    *result = val_logic(dbf_is_open(db));
    return 0;
}

static int fn_field(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    dbf_t *db;
    int n;
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "FIELD requires (number [, alias])";
        return -1;
    }
    n = (int)args[0].num;
    if (nargs >= 2 && args[1].type == VAL_CHAR) {
        int idx = area_resolve_alias(val_text(&args[1]));
        if (idx >= 0) db = &area_get(idx)->db;
        else { *result = val_str(""); return 0; }
    } else {
        db = &area_get_current()->db;
    }
    if (!dbf_is_open(db) || n < 1 || n > db->field_count) {
        *result = val_str("");
        return 0;
    }
    *result = val_str(db->fields[n - 1].name);
    return 0;
}

static int fn_fcount(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    dbf_t *db;
    (void)ctx;
    if (nargs >= 1 && args[0].type == VAL_CHAR) {
        int idx = area_resolve_alias(val_text(&args[0]));
        if (idx >= 0) db = &area_get(idx)->db;
        else { *result = val_num(0); return 0; }
    } else {
        db = &area_get_current()->db;
    }
    if (!dbf_is_open(db))
        *result = val_num(0);
    else
        *result = val_num((double)db->field_count);
    return 0;
}

static int fn_fsize(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    dbf_t *db;
    int idx;
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "FSIZE requires (field_name)";
        return -1;
    }
    db = &area_get_current()->db;
    if (!dbf_is_open(db)) { *result = val_num(0); return 0; }
    idx = dbf_find_field(db, val_text(&args[0]));
    if (idx < 0) { *result = val_num(0); return 0; }
    *result = val_num((double)db->fields[idx].length);
    return 0;
}

static int fn_fieldnum(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    dbf_t *db;
    int idx;
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "FIELDNUM requires (field_name)";
        return -1;
    }
    db = &area_get_current()->db;
    if (!dbf_is_open(db)) { *result = val_num(0); return 0; }
    idx = dbf_find_field(db, val_text(&args[0]));
    *result = val_num((double)(idx >= 0 ? idx + 1 : 0));
    return 0;
}

static int fn_ndx(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    work_area_t *wa;
    int n;
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "NDX requires (number [, alias])";
        return -1;
    }
    n = (int)args[0].num;
    if (nargs >= 2 && args[1].type == VAL_CHAR) {
        int idx = area_resolve_alias(val_text(&args[1]));
        if (idx >= 0) wa = area_get(idx);
        else { *result = val_str(""); return 0; }
    } else {
        wa = area_get_current();
    }
    if (n >= 1 && n <= wa->num_indexes && wa->indexes[n - 1].active)
        *result = val_str(wa->indexes[n - 1].filename);
    else
        *result = val_str("");
    return 0;
}

static int fn_key(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    work_area_t *wa;
    index_t *idx;
    (void)ctx;
    if (nargs >= 1 && args[0].type == VAL_NUM) {
        int n = (int)args[0].num - 1;
        wa = area_get(n >= 0 && n < 10 ? n : area_get_current_idx());
    } else {
        wa = area_get_current();
    }
    if (wa->order > 0 && wa->order <= wa->num_indexes) {
        idx = &wa->indexes[wa->order - 1];
        *result = val_str(idx->key_expr);
    } else {
        *result = val_str("");
    }
    return 0;
}

static int fn_order(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    work_area_t *wa;
    (void)ctx;
    if (nargs >= 1 && args[0].type == VAL_CHAR) {
        int idx = area_resolve_alias(val_text(&args[0]));
        if (idx >= 0) wa = area_get(idx);
        else { *result = val_str(""); return 0; }
    } else {
        wa = area_get_current();
    }
    /* the controlling index's name, FoxPro's and dBASE IV's: the file's,
     * without its directory or extension, in capitals; "" with none
     * (INDEXORD() is its number) */
    if (wa->order > 0 && wa->order <= wa->num_indexes && wa->indexes[wa->order - 1].active) {
        char name[256], *dot;
        const char *base = strrchr(wa->indexes[wa->order - 1].filename, '/');
        str_copy(name, base ? base + 1 : wa->indexes[wa->order - 1].filename, sizeof name);
        dot = strrchr(name, '.');
        if (dot) *dot = '\0';
        str_upper(name);
        *result = val_str(name);
    } else {
        *result = val_str("");
    }
    return 0;
}

static int fn_lupdate(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    dbf_t *db;
    (void)args; (void)nargs;
    db = ctx->db;
    if (!db || !dbf_is_open(db)) {
        *result = val_date(0);
        return 0;
    }
    {
        int y, m, d;
        dbf_last_update(db, &y, &m, &d);
        *result = val_date(date_to_jdn(y, m, d));
    }
    return 0;
}

static int fn_recsize(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)args; (void)nargs;
    if (!ctx->db || !dbf_is_open(ctx->db))
        *result = val_num(0);
    else
        *result = val_num((double)ctx->db->record_size);
    return 0;
}

/* ---- Additional string functions ---- */

static int fn_occurs(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_CHAR) {
        ctx->error = "OCCURS requires (substring, string)";
        return -1;
    }
    {
        const char *sub = val_text(&args[0]);
        const char *s = val_text(&args[1]);
        int sublen = strlen(sub);
        int count = 0;
        const char *p;
        if (sublen == 0) { *result = val_num(0); return 0; }
        p = s;
        while ((p = strstr(p, sub)) != NULL) {
            count++;
            p += sublen;
        }
        *result = val_num((double)count);
    }
    return 0;
}

static int fn_rat(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    const char *sub, *s;
    int sublen, slen, i;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_CHAR) {
        ctx->error = "RAT requires (substring, string)";
        return -1;
    }
    sub = val_text(&args[0]); sublen = val_len(&args[0]);
    s = val_text(&args[1]); slen = val_len(&args[1]);
    if (sublen == 0 || sublen > slen) { *result = val_num(0); return 0; }
    for (i = slen - sublen; i >= 0; i--) {
        if (memcmp(s + i, sub, (size_t)sublen) == 0) {
            *result = val_num((double)(cp_chars(s, i) + 1));   /* in characters */
            return 0;
        }
    }
    *result = val_num(0);
    return 0;
}

static int fn_proper(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    const char *s;
    char *buf;
    int n, i = 0, o = 0, cap_next = 1;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "PROPER requires (string)";
        return -1;
    }
    s = val_text(&args[0]);
    n = val_len(&args[0]);
    buf = malloc((size_t)n * 2 + 4);   /* as str_map_case */
    if (!buf) { ctx->error = "Out of memory"; return -1; }
    while (i < n) {   /* character by character (codepage.h) */
        unsigned c;
        i += cp_decode(s + i, n - i, &c);
        if (c == ' ' || c == '\t' || c == '-' || c == '\'') {
            cap_next = 1;
        } else {
            c = cap_next ? (unsigned)towupper((wint_t)c) : (unsigned)towlower((wint_t)c);
            cap_next = 0;
        }
        o += cp_encode(c, buf + o);
    }
    *result = val_strn(buf, o);
    free(buf);
    return 0;
}

static int fn_strtran(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    /* STRTRAN(s, from [, to [, first [, count]]]): the occurrences from
     * the first-th, count of them (all when not given); to is "" when
     * not given (the guide's) */
    const char *s, *from, *to = "";
    int slen, fromlen, tolen = 0, i, pos = 0, cap, nth = 0, first = 1, count = -1;
    char *buf;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_CHAR ||
        (nargs >= 3 && args[2].type != VAL_CHAR && args[2].type != VAL_NIL)) {
        ctx->error = "STRTRAN requires (string, from [, to [, first [, count]]])";
        return -1;
    }
    s = val_text(&args[0]); slen = val_len(&args[0]);
    from = val_text(&args[1]); fromlen = val_len(&args[1]);
    if (nargs >= 3 && args[2].type == VAL_CHAR) { to = val_text(&args[2]); tolen = val_len(&args[2]); }
    if (nargs >= 4 && args[3].type == VAL_NUM && args[3].num > 1) first = (int)args[3].num;
    if (nargs >= 5 && args[4].type == VAL_NUM) count = args[4].num < 0 ? 0 : (int)args[4].num;
    if (fromlen == 0 || count == 0) { *result = args[0]; return 0; }
    cap = slen + 16;
    buf = malloc((size_t)cap + 1);
    if (!buf) { ctx->error = "Out of memory"; return -1; }
    for (i = 0; i < slen; ) {
        const char *add = s + i;
        int need = 1, skip = 1;
        if (i + fromlen <= slen && memcmp(s + i, from, (size_t)fromlen) == 0) {
            nth++;
            skip = need = fromlen;   /* kept, unless the occurrence is one to replace */
            if (nth >= first && (count < 0 || nth < first + count)) { add = to; need = tolen; }
        }
        if (pos + need > cap) {
            char *grown;
            cap = (pos + need) * 2;
            grown = realloc(buf, (size_t)cap + 1);
            if (!grown) { free(buf); ctx->error = "Out of memory"; return -1; }
            buf = grown;
        }
        memcpy(buf + pos, add, (size_t)need);
        pos += need;
        i += skip;
    }
    *result = val_strn(buf, pos);
    free(buf);
    return 0;
}

static int val_compare(const value_t *a, const value_t *b);

/* BETWEEN(value, low, high), FoxPro's: of any one type */
static int fn_between(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 3 || args[0].type != args[1].type || args[0].type != args[2].type ||
        (args[0].type != VAL_NUM && args[0].type != VAL_CHAR && args[0].type != VAL_DATE)) {
        ctx->error = "BETWEEN requires (value, low, high)";
        return -1;
    }
    *result = val_logic(val_compare(&args[0], &args[1]) >= 0 && val_compare(&args[0], &args[2]) <= 0);
    return 0;
}

static int fn_soundex(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[5];
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "SOUNDEX requires (string)";
        return -1;
    }
    {
        /* Standard Soundex: letter -> digit mapping */
        static const char map[] = "01230120022455012623010202";
        const char *s = val_text(&args[0]);
        int i, bi = 1;
        char last;
        /* Skip to first letter */
        while (*s && !((*s >= 'A' && *s <= 'Z') || (*s >= 'a' && *s <= 'z'))) s++;
        if (!*s) { *result = val_str("0000"); return 0; }
        buf[0] = (*s >= 'a' && *s <= 'z') ? *s - 32 : *s;
        last = map[buf[0] - 'A'];
        s++;
        while (*s && bi < 4) {
            char c = *s++;
            if (c >= 'a' && c <= 'z') c -= 32;
            if (c >= 'A' && c <= 'Z') {
                char code = map[c - 'A'];
                if (code != '0' && code != last) {
                    buf[bi++] = code;
                    last = code;
                } else if (code == '0') {
                    last = '0';
                }
            }
        }
        while (bi < 4) buf[bi++] = '0';
        buf[4] = '\0';
    }
    *result = val_str(buf);
    return 0;
}

/* ---- Date/Time functions ---- */

static int fn_time(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[12];
    time_t t;
    struct tm *tm;
    (void)ctx; (void)args; (void)nargs;
    t = time(NULL);
    tm = localtime(&t);
    if (tm) {
        snprintf(buf, sizeof(buf), "%02d:%02d:%02d", tm->tm_hour, tm->tm_min, tm->tm_sec);
    } else {
        str_copy(buf, "00:00:00", sizeof(buf));
    }
    *result = val_str(buf);
    return 0;
}

/* SECONDS(): since midnight, to the hundredth (the guide's) */
static int fn_seconds(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    struct timeval tv;
    time_t t;
    struct tm *tm;
    (void)ctx; (void)args; (void)nargs;
    if (gettimeofday(&tv, NULL) != 0) { tv.tv_sec = time(NULL); tv.tv_usec = 0; }
    t = tv.tv_sec;
    tm = localtime(&t);
    if (tm)
        *result = val_num_dec(tm->tm_hour * 3600 + tm->tm_min * 60 + tm->tm_sec +
                              (double)(tv.tv_usec / 10000) / 100.0, 2, 10);
    else
        *result = val_num(0);
    return 0;
}

/* ---- System stubs ---- */

/* RLOCK() and dBASE III's LOCK(): the area's other locks released, the
 * current record locked.  One user, so the lock is always had; it is
 * only kept for DBRLOCKLIST() */
int func_rlock_current(void) {
    work_area_t *wa = area_get_current();
    if (!wa) return 1;
    area_unlock(wa);
    if (dbf_is_open(&wa->db) && wa->db.current_record >= 1 && wa->db.current_record <= wa->db.record_count)
        area_lock_record(wa, wa->db.current_record);
    return 1;
}

static int fn_rlock(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_logic(func_rlock_current());
    return 0;
}

/* FLOCK(): the table locked, its record locks released */
static int fn_flock(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    work_area_t *wa = area_get_current();
    (void)ctx; (void)args; (void)nargs;
    if (wa) {
        area_unlock(wa);
        wa->file_locked = dbf_is_open(&wa->db);
    }
    *result = val_logic(1);
    return 0;
}

static int fn_getenv(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_CHAR) {
        ctx->error = "GETENV requires (name)";
        return -1;
    }
    {
        const char *val = getenv(val_text(&args[0]));
        *result = val_str(val ? val : "");
    }
    return 0;
}

/* ---- SEEK() function form ---- */

static int fn_seek_func(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    value_t f;
    if (nargs < 1) {
        ctx->error = "SEEK requires (expr)";
        return -1;
    }
    if (!cmd_controlling_index()) {   /* FoxPro's SEEK(): SEEK, as a function */
        *result = val_logic(0);
        return 0;
    }
    cmd_api_seek_value(&args[0]);
    func_call(ctx, "FOUND", NULL, 0, &f);
    *result = f;
    return 0;
}

/* ---- Tier 2 compatibility functions ---- */

/* val_compare helper: compare two values, returns -1/0/1 */
static int val_compare(const value_t *a, const value_t *b) {
    if (a->type == VAL_NUM && b->type == VAL_NUM) {
        if (a->num < b->num) return -1;
        if (a->num > b->num) return 1;
        return 0;
    }
    if (a->type == VAL_CHAR && b->type == VAL_CHAR) {
        return strcmp(val_text(a), val_text(b));
    }
    if (a->type == VAL_DATE && b->type == VAL_DATE) {
        if (a->date < b->date) return -1;
        if (a->date > b->date) return 1;
        return 0;
    }
    if (a->type == VAL_LOGIC && b->type == VAL_LOGIC) {
        return a->logic - b->logic;
    }
    /* Different types: compare type enum values */
    return (int)a->type - (int)b->type;
}

/* ---- Array functions (Clipper's arrays: one dimension, nested) ---- */

static array_t *arg_array(expr_ctx_t *ctx, value_t *args, int nargs, int need, const char *err) {
    if (nargs < need || args[0].type != VAL_ARRAY || !args[0].array) {
        ctx->error = err;
        return NULL;
    }
    return args[0].array;
}

static int num_arg(value_t *args, int nargs, int i, int dflt) {
    return (i < nargs && args[i].type == VAL_NUM) ? (int)args[i].num : dflt;
}

/* ALEN(a [, dim]): dBASE IV's -- dim 1 the rows, 2 the columns of a
 * DECLAREd table, none the elements of both */
static int fn_alen(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 1, "ALEN requires (array[,dim])");
    int dim, cols;
    if (!a) return -1;
    dim = num_arg(args, nargs, 1, 0);
    cols = (a->len > 0 && a->el[0].type == VAL_ARRAY && a->el[0].array) ? a->el[0].array->len : 0;
    if (dim == 1) *result = val_num((double)a->len);
    else if (dim == 2) *result = val_num((double)cols);
    else *result = val_num((double)(a->len * (cols > 0 ? cols : 1)));
    return 0;
}

/* ASCAN(a, value [, start [, count]]): the first matching element's index */
static int fn_ascan(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 2, "ASCAN requires (array, value)");
    int i, start, count;
    if (!a) return -1;
    start = num_arg(args, nargs, 2, 1);
    count = num_arg(args, nargs, 3, a->len - start + 1);
    for (i = start - 1; i >= 0 && i < a->len && i < start - 1 + count; i++) {
        if (args[1].type == VAL_BLOCK) {   /* ASCAN(a, {|e| ...}): the first .T. */
            value_t r;
            if (ast_eval_block(ctx, &args[1], &a->el[i], 1, &r) != 0) return -1;
            if (r.type == VAL_LOGIC && r.logic) {
                *result = val_num((double)(i + 1));
                return 0;
            }
            continue;
        }
        if (a->el[i].type == VAL_CHAR && args[1].type == VAL_CHAR) {
            /* as = compares them: SET EXACT OFF, the element need only
             * begin with the value (the guide's ASCAN) */
            int mode = ctx->opts && !((set_options_t *)ctx->opts)->exact ? STR_CMP_PREFIX : STR_CMP_SET_EXACT;
            if (str_compare(val_text(&a->el[i]), val_len(&a->el[i]),
                            val_text(&args[1]), val_len(&args[1]), mode) == 0) {
                *result = val_num((double)(i + 1));
                return 0;
            }
        } else if (val_compare(&a->el[i], &args[1]) == 0) {
            *result = val_num((double)(i + 1));
            return 0;
        }
    }
    *result = val_num(0);
    return 0;
}

/* ASORT(a [, start [, count]]): in place, ascending; returns the array */
static int fn_asort(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 1, "ASORT requires (array)");
    int i, j, start, end;
    if (!a) return -1;
    start = num_arg(args, nargs, 1, 1) - 1;
    end = start + num_arg(args, nargs, 2, a->len - start);
    if (start < 0) start = 0;
    if (end > a->len) end = a->len;
    for (i = start + 1; i < end; i++) {   /* insertion sort: stable */
        value_t tmp = a->el[i];
        j = i - 1;
        while (j >= start) {
            int before;   /* tmp goes before a->el[j] */
            if (nargs >= 4 && args[3].type == VAL_BLOCK) {
                /* ASORT(a, start, count, {|x, y| ...}): .T. when x comes
                 * before y (the guide's) */
                value_t pair[2], r;
                pair[0] = tmp;
                pair[1] = a->el[j];
                if (ast_eval_block(ctx, &args[3], pair, 2, &r) != 0) return -1;
                before = r.type == VAL_LOGIC && r.logic;
            } else {
                before = val_compare(&a->el[j], &tmp) > 0;
            }
            if (!before) break;
            a->el[j + 1] = a->el[j];
            j--;
        }
        a->el[j + 1] = tmp;
    }
    *result = args[0];
    return 0;
}

/* ACOPY(src, dst [, start [, count [, dstart]]]) */
static int fn_acopy(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *src = arg_array(ctx, args, nargs, 2, "ACOPY requires (source, dest[, start, count, dstart])");
    array_t *dst;
    int start, count, dstart, i;
    if (!src) return -1;
    if (args[1].type != VAL_ARRAY || !args[1].array) {
        ctx->error = "ACOPY requires (source, dest[, start, count, dstart])";
        return -1;
    }
    dst = args[1].array;
    start = num_arg(args, nargs, 2, 1);
    count = num_arg(args, nargs, 3, src->len - start + 1);
    dstart = num_arg(args, nargs, 4, 1);
    for (i = 0; i < count; i++) {
        int si = start - 1 + i, di = dstart - 1 + i;
        if (si < 0 || si >= src->len || di < 0 || di >= dst->len) break;
        dst->el[di] = src->el[si];
    }
    *result = args[1];
    return 0;
}

/* AINS(a, n) / ADEL(a, n): shift, the vacated element NIL; return the array */
static int fn_ains(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 2, "AINS requires (array, element)");
    int n, i;
    if (!a) return -1;
    n = num_arg(args, nargs, 1, 0) - 1;
    if (n < 0 || n >= a->len) { ctx->error = "AINS element out of range"; return -1; }
    for (i = a->len - 1; i > n; i--) a->el[i] = a->el[i - 1];
    a->el[n] = val_nil();
    *result = args[0];
    return 0;
}

static int fn_adel(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 2, "ADEL requires (array, element)");
    int n, i;
    if (!a) return -1;
    n = num_arg(args, nargs, 1, 0) - 1;
    if (n < 0 || n >= a->len) { ctx->error = "ADEL element out of range"; return -1; }
    for (i = n; i < a->len - 1; i++) a->el[i] = a->el[i + 1];
    a->el[a->len - 1] = val_nil();
    *result = args[0];
    return 0;
}

/* ---- The error system (Clipper's): ERRORBLOCK posts the handler, an
 * Error object describes the error, BREAK carries a value to RECOVER ---- */

/* ERRORBLOCK([block]): the handler posted; returns the one before */
static int fn_errorblock(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    *result = prog_get_errorblock();
    if (nargs >= 1) prog_set_errorblock(&args[0]);
    return 0;
}

/* ERRORNEW(): a blank Error object */
static int fn_errornew(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    object_t *o = prog_new_error_object(0, "");
    (void)args;
    (void)nargs;
    if (!o) { ctx->error = "Out of memory"; return -1; }
    *result = val_object(o);
    return 0;
}

/* BREAK([value]), the function form: out to the innermost RECOVER.  It
 * leaves as an expression error does; prog_error sees the pending BREAK
 * and takes the sequence without a handler or a message. */
static int fn_break(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)result;
    prog_set_break_value(nargs >= 1 ? &args[0] : NULL);
    ctx->error = "BREAK";
    return -1;
}

/* EVAL(block, args...) */
static int fn_eval(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    if (nargs < 1 || args[0].type != VAL_BLOCK) {
        ctx->error = "EVAL requires (block [, args...])";
        return -1;
    }
    return ast_eval_block(ctx, &args[0], args + 1, nargs - 1, result);
}

/* AEVAL(a, block [, start [, count]]): the block with each element and its
 * index; returns the array */
static int fn_aeval(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 2, "AEVAL requires (array, block)");
    int i, start, count;
    if (!a) return -1;
    if (args[1].type != VAL_BLOCK) { ctx->error = "AEVAL requires (array, block)"; return -1; }
    start = num_arg(args, nargs, 2, 1);
    count = num_arg(args, nargs, 3, a->len - start + 1);
    for (i = start - 1; i >= 0 && i < a->len && i < start - 1 + count; i++) {
        value_t ev[2], r;
        ev[0] = a->el[i];
        ev[1] = val_num((double)(i + 1));
        if (ast_eval_block(ctx, &args[1], ev, 2, &r) != 0) return -1;
    }
    *result = args[0];
    return 0;
}

/* ARRAY(n [, m]): n NIL elements, or n arrays of m */
static int fn_array(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a;
    if (nargs < 1 || args[0].type != VAL_NUM || args[0].num < 0) {
        ctx->error = "ARRAY requires (dimension [, dimension])";
        return -1;
    }
    if (args[0].num > ARRAY_ROOM || num_arg(args, nargs, 1, 0) < 0 || num_arg(args, nargs, 1, 0) > ARRAY_ROOM ||
        args[0].num * (num_arg(args, nargs, 1, 0) > 0 ? num_arg(args, nargs, 1, 0) : 1) > ARRAY_ROOM) {
        ctx->error = "Bound error: array dimension";
        return -1;
    }
    a = array_new_dims((int)args[0].num, num_arg(args, nargs, 1, 0));
    if (!a) { ctx->error = "Out of memory"; return -1; }
    *result = val_array(a);
    return 0;
}

/* AADD(a, value): appended; returns the value */
static int fn_aadd(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 2, "AADD requires (array, value)");
    if (!a) return -1;
    if (array_add(a, &args[1]) != 0) { ctx->error = "Out of memory"; return -1; }
    *result = args[1];
    return 0;
}

/* ASIZE(a, n): grown (NIL) or shrunk; returns the array */
static int fn_asize(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 2, "ASIZE requires (array, length)");
    if (!a) return -1;
    if (array_resize(a, num_arg(args, nargs, 1, a->len)) != 0) { ctx->error = "Out of memory"; return -1; }
    *result = args[0];
    return 0;
}

/* ATAIL(a): the last element (NIL when empty) */
static int fn_atail(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 1, "ATAIL requires (array)");
    if (!a) return -1;
    *result = a->len > 0 ? a->el[a->len - 1] : val_nil();
    return 0;
}

/* AFILL(a, value [, start [, count]]): returns the array */
static int fn_afill(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 2, "AFILL requires (array, value)");
    int i, start, count;
    if (!a) return -1;
    start = num_arg(args, nargs, 2, 1);
    count = num_arg(args, nargs, 3, a->len - start + 1);
    for (i = start - 1; i >= 0 && i < a->len && i < start - 1 + count; i++) a->el[i] = args[1];
    *result = args[0];
    return 0;
}

/* ACLONE(a): a copy, nested arrays copied too */
static array_t *clone_array(const array_t *a) {
    array_t *c = array_new(a->len);
    int i;
    if (!c) return NULL;
    for (i = 0; i < a->len; i++) {
        if (a->el[i].type == VAL_ARRAY && a->el[i].array) {
            array_t *sub = clone_array(a->el[i].array);
            if (!sub) return NULL;
            c->el[i] = val_array(sub);
        } else {
            c->el[i] = a->el[i];
        }
    }
    return c;
}

static int fn_aclone(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 1, "ACLONE requires (array)");
    array_t *c;
    if (!a) return -1;
    c = clone_array(a);
    if (!c) { ctx->error = "Out of memory"; return -1; }
    *result = val_array(c);
    return 0;
}

/* AFIELDS(a): field names into a 1-D array; a DECLAREd table [n,4] gets
 * name, type, length, decimals per row */
static int fn_afields(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a = arg_array(ctx, args, nargs, 1, "AFIELDS requires (array)");
    int fc, i;
    if (!a) return -1;
    if (!ctx->db || !dbf_is_open(ctx->db)) {
        *result = val_num(0);
        return 0;
    }
    fc = ctx->db->field_count;
    for (i = 0; i < fc && i < a->len; i++) {
        const dbf_field_t *f = &ctx->db->fields[i];
        char t[2];
        t[0] = f->type; t[1] = '\0';
        if (a->el[i].type == VAL_ARRAY && a->el[i].array && a->el[i].array->len >= 4) {
            array_t *row = a->el[i].array;
            row->el[0] = val_str(f->name);
            row->el[1] = val_str(t);
            row->el[2] = val_num((double)f->length);
            row->el[3] = val_num((double)f->decimals);
        } else {
            a->el[i] = val_str(f->name);
        }
        /* Clipper's AFIELDS(aNames, aTypes, aLens, aDecs): the parallel arrays */
        if (nargs >= 2 && args[1].type == VAL_ARRAY && args[1].array && i < args[1].array->len) args[1].array->el[i] = val_str(t);
        if (nargs >= 3 && args[2].type == VAL_ARRAY && args[2].array && i < args[2].array->len) args[2].array->el[i] = val_num((double)f->length);
        if (nargs >= 4 && args[3].type == VAL_ARRAY && args[3].array && i < args[3].array->len) args[3].array->el[i] = val_num((double)f->decimals);
    }
    *result = val_num((double)fc);
    return 0;
}

/* ---- String functions ---- */

static int fn_like(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_CHAR) {
        ctx->error = "LIKE requires (pattern, string)";
        return -1;
    }
    /* str_like(text, pattern): note LIKE(pattern, string) reverses args */
    *result = val_logic(str_like(val_text(&args[1]), val_text(&args[0])));
    return 0;
}

static int fn_chrtran(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[256];
    int bi = 0;
    (void)ctx;
    if (nargs < 3 || args[0].type != VAL_CHAR || args[1].type != VAL_CHAR || args[2].type != VAL_CHAR) {
        ctx->error = "CHRTRAN requires (string, from, to)";
        return -1;
    }
    {   /* character by character (codepage.h): the k-th of from becomes the
         * k-th of to, or goes when to is shorter */
        const char *s = val_text(&args[0]), *from = val_text(&args[1]), *to = val_text(&args[2]);
        int n = (int)strlen(s), nf = (int)strlen(from), nt = (int)strlen(to), i = 0;
        while (i < n && bi < (int)sizeof(buf) - 4) {
            unsigned c, f;
            int k = cp_decode(s + i, n - i, &c), j = 0, pos = 0, found = -1;
            while (j < nf) {
                j += cp_decode(from + j, nf - j, &f);
                if (f == c) { found = pos; break; }
                pos++;
            }
            if (found < 0) { memcpy(buf + bi, s + i, (size_t)k); bi += k; }
            else {
                int b = cp_offset(to, nt, found);
                if (b < nt) { unsigned t; int tk = cp_decode(to + b, nt - b, &t); memcpy(buf + bi, to + b, (size_t)tk); bi += tk; }
            }
            i += k;
        }
        buf[bi] = '\0';
    }
    *result = val_str(buf);
    return 0;
}

static void compute_soundex(const char *input, char *out) {
    static const char map[] = "01230120022455012623010202";
    const char *s = input;
    int bi = 1;
    char last;
    while (*s && !((*s >= 'A' && *s <= 'Z') || (*s >= 'a' && *s <= 'z'))) s++;
    if (!*s) { out[0] = '0'; out[1] = '0'; out[2] = '0'; out[3] = '0'; out[4] = '\0'; return; }
    out[0] = (*s >= 'a' && *s <= 'z') ? *s - 32 : *s;
    last = map[out[0] - 'A'];
    s++;
    while (*s && bi < 4) {
        char c = *s++;
        if (c >= 'a' && c <= 'z') c -= 32;
        if (c >= 'A' && c <= 'Z') {
            char code = map[c - 'A'];
            if (code != '0' && code != last) {
                out[bi++] = code;
                last = code;
            } else if (code == '0') {
                last = '0';
            }
        }
    }
    while (bi < 4) out[bi++] = '0';
    out[4] = '\0';
}

static int fn_difference(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char s1[5], s2[5];
    int count = 0, i;
    (void)ctx;
    if (nargs < 2 || args[0].type != VAL_CHAR || args[1].type != VAL_CHAR) {
        ctx->error = "DIFFERENCE requires (string1, string2)";
        return -1;
    }
    compute_soundex(val_text(&args[0]), s1);
    compute_soundex(val_text(&args[1]), s2);
    for (i = 0; i < 4; i++) {
        if (s1[i] == s2[i]) count++;
    }
    *result = val_num((double)count);
    return 0;
}

/* ---- Date functions ---- */

static int fn_gomonth(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx;
    if (nargs < 2 || args[0].type != VAL_DATE || args[1].type != VAL_NUM) {
        ctx->error = "GOMONTH requires (date, months)";
        return -1;
    }
    if (args[0].date == 0) {
        *result = val_date(0);
        return 0;
    }
    {
        int y, m, d, n, dim;
        date_from_jdn(args[0].date, &y, &m, &d);
        n = (int)args[1].num;
        m += n;
        while (m > 12) { m -= 12; y++; }
        while (m < 1) { m += 12; y--; }
        dim = date_days_in_month(y, m);
        if (d > dim) d = dim;
        *result = val_date(date_to_jdn(y, m, d));
    }
    return 0;
}

static int fn_dmy(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[32];
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "DMY requires (date)";
        return -1;
    }
    if (args[0].date == 0) {
        *result = val_str("");
        return 0;
    }
    {
        int y, m, d;
        date_from_jdn(args[0].date, &y, &m, &d);
        snprintf(buf, sizeof(buf), "%02d %s %04d", d, date_month_name(m), y);
    }
    *result = val_str(buf);
    return 0;
}

static int fn_mdy(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    char buf[32];
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_DATE) {
        ctx->error = "MDY requires (date)";
        return -1;
    }
    if (args[0].date == 0) {
        *result = val_str("");
        return 0;
    }
    {
        int y, m, d;
        date_from_jdn(args[0].date, &y, &m, &d);
        snprintf(buf, sizeof(buf), "%s %02d, %04d", date_month_name(m), d, y);
    }
    *result = val_str(buf);
    return 0;
}

/* ---- System stubs ---- */

static int fn_header(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)args; (void)nargs;
    if (ctx->db && dbf_is_open(ctx->db))
        *result = val_num((double)ctx->db->header_size);
    else
        *result = val_num(0);
    return 0;
}

static int fn_memory(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_num(640);
    return 0;
}

static int fn_diskspace(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    (void)ctx; (void)args; (void)nargs;
    *result = val_num(100000000);
    return 0;
}

/* ---- Tier 3: LOOKUP ---- */
static int fn_lookup(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    if (nargs < 3 || args[0].type != VAL_CHAR ||
        args[1].type != VAL_CHAR || args[2].type != VAL_CHAR) {
        ctx->error = "LOOKUP requires (ret_field, search_value, search_field)";
        return -1;
    }
    if (!ctx->db || !dbf_is_open(ctx->db)) {
        *result = val_str("");
        return 0;
    }
    {
        const char *ret_name = val_text(&args[0]);
        const char *search_val = val_text(&args[1]);
        const char *search_name = val_text(&args[2]);
        uint32_t saved_rec = ctx->db->current_record;
        uint32_t i;
        int found = 0;

        /* Find field indices */
        int ret_idx = -1, search_idx = -1;
        for (i = 0; i < (uint32_t)ctx->db->field_count; i++) {
            if (str_icmp(ctx->db->fields[i].name, ret_name) == 0) ret_idx = (int)i;
            if (str_icmp(ctx->db->fields[i].name, search_name) == 0) search_idx = (int)i;
        }
        if (ret_idx < 0 || search_idx < 0) {
            *result = val_str("");
            return 0;
        }

        for (i = 1; i <= ctx->db->record_count; i++) {
            char fval[256];
            dbf_read_record(ctx->db, i);
            if (ctx->db->record_buf[0] == '*') continue;
            dbf_get_field_raw(ctx->db, search_idx, fval, sizeof(fval));
            trim_right(fval);
            if (strcmp(fval, search_val) == 0) {
                char rval[256];
                dbf_get_field_raw(ctx->db, ret_idx, rval, sizeof(rval));
                trim_right(rval);
                *result = val_str(rval);
                found = 1;
                break;
            }
        }
        /* Restore original position */
        if (saved_rec > 0 && saved_rec <= ctx->db->record_count)
            dbf_read_record(ctx->db, saved_rec);
        if (!found) *result = val_str("");
    }
    return 0;
}

/* ---- Tier 3: SYS() ---- */
static int fn_sys(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int num;
    (void)ctx;
    if (nargs < 1 || args[0].type != VAL_NUM) {
        ctx->error = "SYS requires (number)";
        return -1;
    }
    num = (int)args[0].num;
    switch (num) {
    case 0:    *result = val_str("0"); break;
    case 1: {
        /* Julian day */
        time_t t = time(NULL);
        struct tm *tm = localtime(&t);
        int y = tm->tm_year + 1900, m = tm->tm_mon + 1, d = tm->tm_mday;
        int jd = (1461 * (y + 4800 + (m - 14)/12))/4 +
                 (367 * (m - 2 - 12 * ((m - 14)/12)))/12 -
                 (3 * ((y + 4900 + (m - 14)/12)/100))/4 + d - 32075;
        char buf[16];
        snprintf(buf, sizeof(buf), "%d", jd);
        *result = val_str(buf);
        break;
    }
    case 2: {
        /* Seconds since midnight */
        time_t t = time(NULL);
        struct tm *tm = localtime(&t);
        int secs = tm->tm_hour * 3600 + tm->tm_min * 60 + tm->tm_sec;
        char buf[16];
        snprintf(buf, sizeof(buf), "%d", secs);
        *result = val_str(buf);
        break;
    }
    case 3:    *result = val_str("0"); break;
    case 5:    *result = val_str("C:"); break;
    case 6:    *result = val_str("PRN"); break;
    case 10:   *result = val_str("640"); break;
    case 16: {
        const char *name = prog_get_program_name();
        *result = val_str(name ? name : "");
        break;
    }
    case 17:   *result = val_str("SLOW-32"); break;
    case 2001: *result = val_str("SLOW-32 xBase 1.0"); break;
    default:   *result = val_str(""); break;
    }
    return 0;
}

/* ---- Tier 3: SET() ---- */

/* ---- Tier 3: DBSTRUCT() ---- */
static int fn_dbstruct(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    array_t *a;
    int fc, i;
    (void)args; (void)nargs;
    if (!ctx->db || !dbf_is_open(ctx->db)) {
        *result = val_num(0);
        return 0;
    }
    fc = ctx->db->field_count;
    a = array_new_dims(fc, 4);
    if (!a) { *result = val_num(0); return 0; }
    for (i = 0; i < fc; i++) {
        array_t *row = a->el[i].array;
        char t[2];
        t[0] = ctx->db->fields[i].type; t[1] = '\0';
        row->el[0] = val_str(ctx->db->fields[i].name);
        row->el[1] = val_str(t);
        row->el[2] = val_num((double)ctx->db->fields[i].length);
        row->el[3] = val_num((double)ctx->db->fields[i].decimals);
    }
    *result = val_array(a);
    return 0;
}

/* ---- Dispatch table ---- */

typedef int (*func_impl_t)(expr_ctx_t *ctx, value_t *args, int nargs, value_t *result);

typedef struct {
    const char *name;
    func_impl_t fn;
} func_entry_t;

static const func_entry_t func_table[] = {
    /* Status */
    { "EOF",       fn_eof },
    { "BOF",       fn_bof },
    { "RECNO",     fn_recno },
    { "RECCOUNT",  fn_reccount },
    { "DELETED",   fn_deleted },
    { "FOUND",     fn_found },
    /* String */
    { "SUBSTR",    fn_substr },
    { "TRIM",      fn_trim },
    { "RTRIM",     fn_trim },     /* alias */
    { "LTRIM",     fn_ltrim },
    { "ALLTRIM",   fn_alltrim },
    { "UPPER",     fn_upper },
    { "LOWER",     fn_lower },
    { "AT",        fn_at },
    { "LEN",       fn_len },
    { "SPACE",     fn_space },
    { "REPLICATE", fn_replicate },
    { "PADL",      fn_padl },
    { "PADR",      fn_padr },
    { "PADC",      fn_padc },
    { "LEFT",      fn_left },
    { "RIGHT",     fn_right },
    { "STR",       fn_str },
    { "VAL",       fn_val },
    { "CHR",       fn_chr },
    { "ASC",       fn_asc },
    { "TYPE",      fn_type },
    /* Numeric */
    { "INT",       fn_int },
    { "ROUND",     fn_round },
    { "ABS",       fn_abs },
    { "MOD",       fn_mod },
    { "SQRT",      fn_sqrt },
    { "MAX",       fn_max },
    { "MIN",       fn_min },
    /* Date */
    { "DATE",      fn_date },
    { "DTOC",      fn_dtoc },
    { "CTOD",      fn_ctod },
    { "DAY",       fn_day },
    { "MONTH",     fn_month },
    { "YEAR",      fn_year },
    { "DOW",       fn_dow },
    { "CDOW",      fn_cdow },
    { "CMONTH",    fn_cmonth },
    { "DTOS",      fn_dtos },
    /* Screen */
    { "ROW",       fn_row },
    { "COL",       fn_col },
    { "PROW",      fn_prow },
    { "PCOL",      fn_pcol },
    /* Popup menu */
    { "BAR",       fn_bar },
    { "PROMPT",    fn_prompt_func },
    /* Menu bar */
    { "PAD",       fn_pad },
    { "POPUP",     fn_popup_func },
    /* String manipulation */
    { "STUFF",     fn_stuff },
    { "TRANSFORM", fn_transform },
    { "ISALPHA",   fn_isalpha },
    { "ISUPPER",   fn_isupper },
    { "ISLOWER",   fn_islower },
    /* Directory and File Services */
    { "ADIR",      fn_adir },
    { "CURDIR",    fn_curdir },
    { "FILE",      fn_file },
    /* Low-level File I/O */
    { "FOPEN",     fn_fopen },
    { "FCREATE",   fn_fcreate },
    { "FCLOSE",    fn_fclose },
    { "FREAD",     fn_fread }, { "FREADSTR", fn_freadstr },
    { "FWRITE",    fn_fwrite },
    { "FSEEK",     fn_fseek },
    { "FERROR",    fn_ferror },
    /* Misc */
    { "EMPTY",     fn_empty },
    { "IIF",       fn_iif }, { "IF", fn_iif }, { "PCOUNT", fn_pcount }, { "VALTYPE", fn_valtype }, { "QOUT", fn_qout }, { "QQOUT", fn_qqout }, { "PROCNAME", fn_procname }, { "PROCLINE", fn_procline },
    /* System */
    { "VERSION",   fn_version },
    { "OS",        fn_os },
    /* Keyboard */
    { "INKEY",     fn_inkey },
    { "LASTKEY",   fn_lastkey },
    { "READKEY",   fn_readkey },
    /* Debug */
    { "ERROR",     fn_error },
    { "MESSAGE",   fn_message },
    { "LINENO",    fn_lineno },
    { "PROGRAM",   fn_program },
    /* Database info */
    { "SELECT",    fn_select },
    { "ALIAS",     fn_alias },
    { "DBF",       fn_dbf },
    { "USED",      fn_used },
    { "FIELD",     fn_field },
    { "FCOUNT",    fn_fcount },
    { "FSIZE",     fn_fsize },
    { "FIELDNUM",  fn_fieldnum },
    { "FIELDPOS",  fn_fieldnum },   /* alias */
    { "NDX",       fn_ndx },
    { "KEY",       fn_key },
    { "ORDER",     fn_order },
    { "LUPDATE",   fn_lupdate },
    { "RECSIZE",   fn_recsize },
    /* Additional string */
    { "OCCURS",    fn_occurs },
    { "RAT",       fn_rat },
    { "PROPER",    fn_proper },
    { "STRTRAN",   fn_strtran },
    { "BETWEEN",   fn_between },
    { "SOUNDEX",   fn_soundex },
    /* Date/Time */
    { "TIME",      fn_time },
    { "SECONDS",   fn_seconds },
    /* System stubs */
    { "RLOCK",     fn_rlock },
    { "FLOCK",     fn_flock }, { "LOCK", fn_rlock },
    { "GETENV",    fn_getenv },
    /* SEEK() function form */
    { "SEEK",      fn_seek_func },
    /* Tier 2: Array functions */
    { "ALEN",      fn_alen },
    { "ERRORBLOCK", fn_errorblock }, { "ERRORNEW", fn_errornew }, { "BREAK", fn_break },
    /* The Get system, TBrowse and the screen functions (getsys.c) */
    { "GETNEW", fn_getnew }, { "READMODAL", fn_readmodal }, { "READVAR", fn_readvar }, { "UPDATED", fn_updated },
    { "READUPDATE", fn_readupdated }, { "READFORMAT", fn_readformat }, { "GETDOSETKE", fn_getdosetkey },
    { "READEXIT", fn_readexit }, { "READINSERT", fn_readinsert }, { "READKILL", fn_readkill },
    { "GETREADER", fn_getreader }, { "GETAPPLYKEY", fn_getapplykey },
    { "GETPREVALIDATE", fn_getprevalidate }, { "GETPOSTVALIDATE", fn_getpostvalidate },
    { "GETACTIVE", fn_getactive }, { "SETPOS", fn_setpos }, { "DEVPOS", fn_devpos }, { "DISPOUT", fn_dispout },
    { "DEVOUT", fn_devout }, { "MAXROW", fn_maxrow }, { "MAXCOL", fn_maxcol }, { "SETCOLOR", fn_setcolor },
    { "SETCURSOR", fn_setcursor }, { "SCROLL", fn_scroll }, { "DISPBOX", fn_dispbox },
    { "SAVESCREEN", fn_savescreen }, { "RESTSCREEN", fn_restscreen }, { "SETKEY", fn_setkey },
    { "OUTSTD", fn_outstd }, { "OUTERR", fn_outerr }, { "TONE", fn_noop_nil }, { "DISPBEGIN", fn_noop_nil },
    { "DISPEND", fn_noop_nil }, { "ISCOLOR", fn_iscolor },
    { "TBROWSENEW", fn_tbrowsenew }, { "TBROWSEDB", fn_tbrowsedb }, { "TBCOLUMNNEW", fn_tbcolumnnew },
    { "DBGOTOP", fn_dbgotop }, { "DBGOBOTTOM", fn_dbgobottom }, { "DBSKIP", fn_dbskip }, { "DBSKIPPER", fn_dbskipper },
    { "ARRAY",     fn_array },  { "EVAL", fn_eval },   { "AEVAL", fn_aeval },  { "AADD", fn_aadd },   { "ASIZE", fn_asize },
    { "ATAIL",     fn_atail },  { "AFILL", fn_afill }, { "ACLONE", fn_aclone },
    { "ASCAN",     fn_ascan },
    { "ASORT",     fn_asort },
    { "ACOPY",     fn_acopy },
    { "AINS",      fn_ains },
    { "ADEL",      fn_adel },
    { "AFIELDS",   fn_afields },
    /* Tier 2: String functions */
    { "LIKE",      fn_like },
    { "CHRTRAN",   fn_chrtran },
    { "KEYCHAR",   fn_keychar },
    { "CPCURRENT", fn_cpcurrent },
    { "CPDBF",     fn_cpdbf },
    { "BLEN",      fn_blen },
    { "BSUBSTR",   fn_bsubstr },
    { "BASC",      fn_basc },
    { "BCHR",      fn_bchr },
    { "DIFFERENCE", fn_difference },
    /* Tier 2: Date functions */
    { "GOMONTH",   fn_gomonth },
    { "DMY",       fn_dmy },
    { "MDY",       fn_mdy },
    /* Tier 2: System stubs */
    { "HEADER",    fn_header },
    { "MEMORY",    fn_memory },
    { "DISKSPACE", fn_diskspace },
    /* Tier 3: Compatibility */
    { "LOOKUP",    fn_lookup },
    { "SYS",       fn_sys },
    { "SET",       clipfn_set },   /* set.ch's numbering (clipfn.c) */
    { "DBSTRUCT",  fn_dbstruct },
    { NULL, NULL }
};

/* The builtin table has 124 entries and every call -- including every call of
 * a user-defined function, which must miss the whole table first -- walked it
 * with strcmp.  Open-addressed hash over the names, built on the first call. */
#define FUNC_HASH_SIZE 512
static const func_entry_t *func_hash[FUNC_HASH_SIZE];
static int func_hash_built;
static unsigned func_name_hash(const char *s) {
    unsigned h = 2166136261u;
    while (*s) { h ^= (unsigned char)*s++; h *= 16777619u; }
    return h;
}
static const func_entry_t *func_lookup(const char *upper) {
    unsigned i;
    if (!func_hash_built) {
        const func_entry_t *e;
        for (e = func_table; e->name; e++) {
            i = func_name_hash(e->name) & (FUNC_HASH_SIZE - 1);
            while (func_hash[i]) i = (i + 1) & (FUNC_HASH_SIZE - 1);
            func_hash[i] = e;
        }
        func_hash_built = 1;
    }
    i = func_name_hash(upper) & (FUNC_HASH_SIZE - 1);
    while (func_hash[i]) {
        if (strcmp(func_hash[i]->name, upper) == 0) return func_hash[i];
        i = (i + 1) & (FUNC_HASH_SIZE - 1);
    }
    return NULL;
}

static udf_callback_t udf_callback;

void func_set_udf_callback(udf_callback_t cb) {
    udf_callback = cb;
}

udf_callback_t func_get_udf_callback(void) {
    return udf_callback;
}

static const char *const *pending_refs;

const char *const *func_take_refs(void) {
    const char *const *r = pending_refs;
    pending_refs = NULL;
    return r;
}

int func_call_refs(expr_ctx_t *ctx, const char *name, value_t *args, int nargs,
                   const char *const *refs, value_t *result) {
    int rc;
    pending_refs = refs;
    rc = func_call(ctx, name, args, nargs, result);
    pending_refs = NULL;
    return rc;
}

/* A program's own function with a built-in's name replaces the built-in,
 * as the linker did for Clipper (CA's STRING.PRG defines PROPER); the
 * names so taken are kept here and asked of the UDF callback first */
static char (*override_names)[MEMVAR_NAMELEN];   /* grows: past 64, the built-in ran */
static int noverrides, override_cap;

void func_register_override(const char *name) {
    char upper[MEMVAR_NAMELEN];
    int i;
    for (i = 0; name[i] && i < MEMVAR_NAMELEN - 1; i++) upper[i] = (char)toupper((unsigned char)name[i]);
    upper[i] = '\0';
    if (!func_is_builtin(upper)) return;
    for (i = 0; i < noverrides; i++) if (strcmp(override_names[i], upper) == 0) return;
    if (noverrides == override_cap) {
        int ncap = override_cap ? override_cap * 2 : 64;
        char (*p)[MEMVAR_NAMELEN] = realloc(override_names, (size_t)ncap * sizeof *p);
        if (!p) return;
        override_names = p;
        override_cap = ncap;
    }
    strcpy(override_names[noverrides++], upper);
}

int func_is_overridden(const char *upper) {
    int i;
    for (i = 0; i < noverrides; i++) if (strcmp(override_names[i], upper) == 0) return 1;
    return 0;
}

int func_is_builtin(const char *name) {
    char upper[64];
    const clipfn_entry_t *c;
    int i;
    for (i = 0; name[i] && i < (int)sizeof(upper) - 1; i++) upper[i] = (char)toupper((unsigned char)name[i]);
    upper[i] = '\0';
    if (func_lookup(upper)) return 1;
    for (c = clipfn_table; c->name; c++) if (strcmp(c->name, upper) == 0) return 1;
    return 0;
}

/* A built-in's argument error, as Clipper's error system has it: the
 * arguments are the error's args, the function its operation, with its
 * own BASE subcode (Harbour's, which keeps Clipper's), and the call can
 * take a substitute -- a value the error handler returns is the call's
 * result (prog_error_substitute) */
static int fn_subcode(const char *upper) {
    static const struct { const char *name; int sub; } t[] = {
        { "ABS", 1089 }, { "INT", 1090 }, { "MIN", 1092 }, { "MAX", 1093 }, { "ROUND", 1094 },
        { "LOG", 1095 }, { "EXP", 1096 }, { "SQRT", 1097 }, { "VAL", 1098 }, { "STR", 1099 },
        { "TRIM", 1100 }, { "RTRIM", 1100 }, { "LTRIM", 1101 }, { "UPPER", 1102 }, { "LOWER", 1103 },
        { "CHR", 1104 }, { "SPACE", 1105 }, { "REPLICATE", 1106 }, { "ASC", 1107 }, { "AT", 1108 },
        { "SUBSTR", 1110 }, { "LEN", 1111 }, { "YEAR", 1112 }, { "MONTH", 1113 }, { "DAY", 1114 },
        { "DOW", 1115 }, { "CMONTH", 1116 }, { "CDOW", 1117 }, { "DTOC", 1118 }, { "CTOD", 1119 },
        { "DTOS", 1120 }, { "TYPE", 1121 }, { "TRANSFORM", 1122 }, { "AADD", 1123 }, { "LEFT", 1124 },
        { "STRTRAN", 1126 }, { "ALLTRIM", 2022 },
        { NULL, 0 } };
    int i;
    for (i = 0; t[i].name; i++) if (strcmp(t[i].name, upper) == 0) return t[i].sub;
    return 0;
}

static int fn_arg_error(expr_ctx_t *ctx, const char *upper, value_t *args, int nargs,
                        value_t *result, int rc) {
    if (rc == 0 || !ctx->error || !strstr(ctx->error, " requires ")) return rc;
    prog_error_args(args, nargs, upper, fn_subcode(upper), ctx->error);
    prog_error_cfunc(upper, ctx->error);
    if (prog_error_substitute(ctx, ERR_TYPE_MISMATCH, ctx->error, result)) {
        ctx->error = NULL;
        return 0;
    }
    return rc;
}

/* The built-in named `upper`: the whole name (n 0), or the first n
 * characters of it and of the built-in's */
static func_impl_t builtin_lookup(const char *upper, size_t n) {
    const func_entry_t *e;
    const clipfn_entry_t *c;
    if (n == 0) {
        if ((e = func_lookup(upper)) != NULL) return e->fn;
        for (c = clipfn_table; c->name; c++)   /* the rest of Clipper's set (clipfn.c) */
            if (strcmp(c->name, upper) == 0) return c->fn;
        return NULL;
    }
    for (e = func_table; e->name; e++)
        if (strncmp(e->name, upper, n) == 0) return e->fn;
    for (c = clipfn_table; c->name; c++)
        if (strncmp(c->name, upper, n) == 0) return c->fn;
    return NULL;
}

/* A built-in's run: a BREAK an error inside it raised (a USE's, its
 * handler BREAKing) fails the call, and its statement takes the BREAK */
static int builtin_run(func_impl_t fn, expr_ctx_t *ctx, value_t *args, int nargs, value_t *result) {
    int rc;
    prog_builtin_enter();
    rc = fn(ctx, args, nargs, result);
    if (prog_builtin_leave() && rc == 0) {
        ctx->error = "BREAK";
        rc = -1;
    }
    return rc;
}

/* A routine's call that failed: its error is the call's (a BREAK on its
 * way) -- or, -2, it was reported already, and the caller's expression
 * stops saying nothing more */
static int udf_call_failed(expr_ctx_t *ctx, int urc) {
    const char *msg;
    if (urc == -2) {
        ctx->error = NULL;
        return -1;
    }
    msg = prog_get_error_message();
    ctx->error = msg && msg[0] ? msg : "User-defined function failed";
    return -1;
}

int func_call(expr_ctx_t *ctx, const char *name, value_t *args, int nargs, value_t *result) {
    func_impl_t fn;
    char upper[64];
    int i;

    /* Uppercase the name for comparison */
    for (i = 0; name[i] && i < (int)sizeof(upper) - 1; i++) {
        char c = name[i];
        if (c >= 'a' && c <= 'z') c -= 32;
        upper[i] = c;
    }
    upper[i] = '\0';

    if (noverrides > 0 && udf_callback && func_is_overridden(upper)) {
        int urc = udf_callback(upper, args, nargs, result);
        if (urc == 0) return 0;
        if (urc < 0) return udf_call_failed(ctx, urc);
    }
    if ((fn = builtin_lookup(upper, 0)) != NULL) {
        /* a built-in takes values; one that wants the names of @ arguments
         * (FREAD's buffer) takes them itself, before this clears them */
        int rc = builtin_run(fn, ctx, args, nargs, result);
        pending_refs = NULL;
        return fn_arg_error(ctx, upper, args, nargs, result, rc);
    }

    /* Try user-defined function.
       Callback returns: 0=handled, >0=not found, <0=execution error. */
    if (udf_callback) {
        int urc = udf_callback(upper, args, nargs, result);
        if (urc == 0)
            return 0;
        if (urc < 0) return udf_call_failed(ctx, urc);
    }

    /* Clipper keeps the first 10 characters of a name: DBCLEARFILTER()
     * is DBCLEARFIL() */
    if (strlen(upper) > 10 && (fn = builtin_lookup(upper, 10)) != NULL) {
        int rc = builtin_run(fn, ctx, args, nargs, result);
        pending_refs = NULL;
        return fn_arg_error(ctx, upper, args, nargs, result, rc);
    }

    {
        snprintf(ctx->err_msg, sizeof(ctx->err_msg), "Unknown function: %s", name);
        ctx->error = ctx->err_msg;
    }
    /* Clipper's undefined function (a macro's call, at run time): the
     * name its operation, and a value the error handler returns stands
     * in for the call's */
    prog_error_args(NULL, 0, upper, 1001, ctx->error);
    if (prog_error_substitute(ctx, ERR_TYPE_MISMATCH, ctx->error, result)) {
        ctx->error = NULL;
        return 0;
    }
    return -1;
}
