/* Files, as QBasic has them (probed; LANGUAGE.md, Files): sequential text,
 * RANDOM files of records, BINARY ones of bytes, and the devices it knows
 * by name.  A file's text ends its lines as the host does. */
#include "fileio.h"
#include <ctype.h>
#include <dirent.h>
#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/stat.h>
#include <unistd.h>

#define CTRL_Z 26

typedef struct { sb_string_t *s; int off; } field_t;

struct file_handle {
    FILE *fp;                   /* (a file's; a device has none) */
    char *name;
    int dev, mode, access;
    int col, width;             /* PRINT #'s column, and WIDTH #'s */
    int reclen;                 /* RANDOM: the record's length, its buffer, */
    unsigned char *buf;         /* where text in it is read and written, */
    int bufpos;
    int rec;                    /* and the next record, from 1 */
    int at, last;               /* BINARY and RANDOM: the file's place, and 'r' or 'w' before it */
    int past;                   /* the last GET found less than it asked for */
    field_t *fields;            /* FIELD's strings */
    int nfields, fieldcap;
};

static file_handle_t *handles[MAX_FILE_HANDLES + 1];    /* (from 1) */
static error_t write_error;

/* --- names -------------------------------------------------------------- */

char *fileio_path(const char *name, int len) {
    char *p = malloc((size_t)len + 1);
    if (!p) return NULL;
    while (len > 0 && name[len - 1] == ' ') len--;
    if (len > 1 && name[1] == ':' && isalpha((unsigned char)name[0])) { name += 2; len -= 2; }
    for (int i = 0; i < len; i++) p[i] = name[i] == '\\' ? '/' : name[i];
    p[len] = '\0';
    return p;
}

static int is_dir(const char *path) {
    struct stat st;
    return stat(path, &st) == 0 && S_ISDIR(st.st_mode);
}

static int exists(const char *path) {
    struct stat st;
    return stat(path, &st) == 0;
}

/* whether the directory path is in (or would be) is there */
static int parent_there(const char *path) {
    const char *s = strrchr(path, '/');
    char *dir;
    int r;
    if (!s || s == path) return 1;
    dir = malloc((size_t)(s - path) + 1);
    if (!dir) return 1;
    memcpy(dir, path, (size_t)(s - path));
    dir[s - path] = '\0';
    r = is_dir(dir);
    free(dir);
    return r;
}

/* a name's path: CHR$(0), and a pattern or a colon (what: where they may
 * be), are in no file's */
enum { NAME_FILE, NAME_PATTERN, NAME_DEVICE };
static error_t file_path(const sb_string_t *name, int what, char **out) {
    char *p;
    if (memchr(name->data, 0, (size_t)name->len)) return ERR_BAD_FILE_NAME;
    p = fileio_path(name->data, name->len);
    if (!p) return ERR_OUT_OF_MEMORY;
    if ((what != NAME_PATTERN && strpbrk(p, "*?")) || (what != NAME_DEVICE && strchr(p, ':'))) {
        free(p);
        return ERR_BAD_FILE_NAME;
    }
    *out = p;
    return ERR_NONE;
}

static int open_name(const char *path) {
    for (int i = 1; i <= MAX_FILE_HANDLES; i++)
        if (handles[i] && handles[i]->fp && strcmp(handles[i]->name, path) == 0) return 1;
    return 0;
}

static int match(const char *p, const char *s) {
    for (; *p; p++, s++) {
        if (*p == '*') {
            for (p++; ; s++) {
                if (match(p, s)) return 1;
                if (!*s) return 0;
            }
        }
        if (!*s || (*p != '?' && toupper((unsigned char)*p) != toupper((unsigned char)*s))) return 0;
    }
    return !*s;
}

int fileio_match(const char *pattern, const char *name) {
    size_t n = strlen(pattern);
    if (match(pattern, name)) return 1;
    /* (DOS: a name with no extension matches NAME.*, and *.*) */
    if (n > 2 && strcmp(pattern + n - 2, ".*") == 0 && !strchr(name, '.')) {
        char *p = malloc(n);
        int r;
        if (!p) return 0;
        memcpy(p, pattern, n - 2);
        p[n - 2] = '\0';
        r = match(p, name);
        free(p);
        return r;
    }
    return 0;
}

static int name_order(const void *a, const void *b) {
    return strcmp(*(char *const *)a, *(char *const *)b);
}

void fileio_names_free(char **names) {
    for (char **p = names; p && *p; p++) free(*p);
    free(names);
}

error_t fileio_names(const char *spec, char ***names) {
    char *path = fileio_path(spec, (int)strlen(spec)), *dir, **list = NULL;
    const char *pat = "*";
    size_t dlen;
    int n = 0, cap = 0;
    struct dirent *e;
    DIR *d;
    if (!path) return ERR_OUT_OF_MEMORY;
    dlen = strlen(path);
    if (*path && !is_dir(path)) {
        char *s = strrchr(path, '/');
        pat = s ? s + 1 : path;
        dlen = s ? (size_t)(s - path) : 0;
        if (s == path) dlen = 1;
    }
    dir = malloc(dlen + 258);
    if (!dir) { free(path); return ERR_OUT_OF_MEMORY; }
    memcpy(dir, path, dlen);
    dir[dlen] = '\0';
    d = opendir(dlen ? dir : ".");
    while (d && (e = readdir(d)) != NULL) {
        size_t len = strlen(e->d_name);
        char *one;
        if (strcmp(e->d_name, ".") == 0 || strcmp(e->d_name, "..") == 0 || len > 255 ||
            !fileio_match(*pat ? pat : "*", e->d_name)) continue;
        if (n + 1 >= cap) {
            char **bigger = realloc(list, (size_t)(cap = cap ? cap * 2 : 16) * sizeof *list);
            if (!bigger) break;
            list = bigger;
        }
        one = malloc(len + 2);
        if (!one) break;
        strcpy(one, e->d_name);
        if (dlen && dir[dlen - 1] != '/') { dir[dlen] = '/'; strcpy(dir + dlen + 1, one); }
        else strcpy(dir + dlen, one);
        if (is_dir(dir)) strcat(one, "/");
        dir[dlen] = '\0';
        list[n++] = one;
        list[n] = NULL;
    }
    if (d) closedir(d);
    free(dir);
    free(path);
    if (n == 0) { free(list); return ERR_FILE_NOT_FOUND; }
    qsort(list, (size_t)n, sizeof *list, name_order);
    *names = list;
    return ERR_NONE;
}

/* --- OPEN and CLOSE ------------------------------------------------------ */

static void file_free(file_handle_t *f) {
    if (f->fp) fclose(f->fp);
    /* (FIELD's strings are the variables' own from here, and empty) */
    for (int i = 0; i < f->nfields; i++) {
        sb_string_t *s = f->fields[i].s;
        s->refcount -= FIELD_REFS;
        s->len = 0;
        s->data[0] = '\0';
        if (s->refcount <= 0) free(s);
    }
    free(f->fields);
    free(f->buf);
    free(f->name);
    free(f);
}

void fileio_close_all(void) {
    for (int i = 1; i <= MAX_FILE_HANDLES; i++)
        if (handles[i]) {
            file_free(handles[i]);
            handles[i] = NULL;
        }
}

error_t fileio_close(int handle) {
    if (handle == FILE_ALL) { fileio_close_all(); return ERR_NONE; }
    if (!INT16_OK(handle)) return ERR_OVERFLOW;
    if (handle < 1 || handle > MAX_FILE_HANDLES || !handles[handle]) return ERR_NONE;
    file_free(handles[handle]);
    handles[handle] = NULL;
    return ERR_NONE;
}

error_t fileio_mode(const value_t *v, int *mode) {
    if (v->type != VAL_STRING) return ERR_TYPE_MISMATCH;
    switch (toupper((unsigned char)v->sval->data[0])) {
    case 'I': *mode = FMODE_INPUT; break;
    case 'O': *mode = FMODE_OUTPUT; break;
    case 'A': *mode = FMODE_APPEND; break;
    case 'B': *mode = FMODE_BINARY; break;
    case 'R': *mode = FMODE_RANDOM; break;
    default: return ERR_BAD_FILE_MODE;
    }
    return ERR_NONE;
}

/* a name that is a device's, and what may be done with it */
static int device_of(const char *name, int mode, error_t *e) {
    static const struct { const char *name; int dev; } devs[] = {
        { "SCRN:", FDEV_SCREEN }, { "CONS:", FDEV_SCREEN }, { "CON", FDEV_SCREEN }, { "KYBD:", FDEV_KEYBOARD },
        { "LPT1:", FDEV_PRINTER }, { "LPT1", FDEV_PRINTER }, { "PRN", FDEV_PRINTER }, { "NUL", FDEV_NULL },
    };
    *e = ERR_NONE;
    for (int i = 0; i < (int)(sizeof devs / sizeof *devs); i++)
        if (strcasecmp(name, devs[i].name) == 0) {
            int dev = devs[i].dev;
            if (dev == FDEV_KEYBOARD ? mode != FMODE_INPUT : dev != FDEV_NULL && mode != FMODE_OUTPUT)
                *e = ERR_BAD_FILE_MODE;
            return dev;
        }
    if (strncasecmp(name, "COM", 3) == 0 && (name[3] == '1' || name[3] == '2') && name[4] == ':')
        *e = ERR_DEVICE_UNAVAILABLE;
    if ((strcasecmp(name, "LPT2:") == 0 || strcasecmp(name, "LPT3:") == 0)) *e = ERR_DEVICE_UNAVAILABLE;
    return FDEV_FILE;
}

/* APPEND's place: the end, or a Control-Z in the last 128 bytes, which
 * ended a DOS text */
static void append_place(FILE *fp) {
    long end, from;
    int c;
    fseek(fp, 0, SEEK_END);
    end = ftell(fp);
    from = end > 128 ? end - 128 : 0;
    fseek(fp, from, SEEK_SET);
    for (; from < end && (c = fgetc(fp)) != EOF; from++)
        if (c == CTRL_Z) { end = from; break; }
    fseek(fp, end, SEEK_SET);
}

static error_t open_error(const char *path) {
    if (errno == EMFILE || errno == ENFILE) return ERR_TOO_MANY_FILES;
    if (!parent_there(path)) return ERR_PATH_NOT_FOUND;
    return exists(path) || errno == EACCES ? ERR_PATH_ACCESS : ERR_FILE_NOT_FOUND;
}

error_t fileio_open(const sb_string_t *name, int mode, int handle, int reclen) {
    int access = mode & (FACC_READ | FACC_WRITE);
    file_handle_t *f;
    char *path;
    error_t e;
    mode &= 15;
    if (!INT16_OK(handle) || !INT16_OK(reclen)) return ERR_OVERFLOW;
    if (handle < 1 || handle > MAX_FILE_HANDLES) return ERR_BAD_FILE_NUMBER;
    if (reclen < 1) return ERR_ILLEGAL_FUNCTION_CALL;
    if (handles[handle]) return ERR_FILE_ALREADY_OPEN;
    if (!name->len) return ERR_BAD_FILE_NUMBER;
    e = file_path(name, NAME_DEVICE, &path);
    if (e != ERR_NONE) return e;
    f = calloc(1, sizeof *f);
    if (!f) { free(path); return ERR_OUT_OF_MEMORY; }
    f->name = path;
    f->mode = mode;
    f->access = access ? access : FACC_READ | FACC_WRITE;
    f->rec = 1;
    f->dev = device_of(path, mode, &e);
    if (f->dev == FDEV_FILE && e == ERR_NONE && strchr(path, ':')) e = ERR_BAD_FILE_NAME;
    if (e != ERR_NONE) { file_free(f); return e; }
    if (f->dev == FDEV_FILE) {
        if ((mode == FMODE_OUTPUT || mode == FMODE_APPEND) && open_name(path)) e = ERR_FILE_ALREADY_OPEN;
        else if (is_dir(path) || (mode == FMODE_OUTPUT && access == FACC_READ)) e = ERR_PATH_ACCESS;
        if (e != ERR_NONE) { file_free(f); return e; }
        errno = 0;
        if (mode == FMODE_INPUT) f->fp = fopen(path, "rb");
        else if (mode == FMODE_OUTPUT) f->fp = fopen(path, "wb");
        else {
            f->fp = fopen(path, "r+b");
            if (!f->fp && exists(path)) {           /* (a file only to be read) */
                if (mode != FMODE_APPEND) f->fp = fopen(path, "rb");
            } else if (!f->fp) f->fp = fopen(path, "w+b");
        }
        if (!f->fp) { e = open_error(path); file_free(f); return e; }
        if (mode == FMODE_APPEND) append_place(f->fp);
    }
    if (mode == FMODE_RANDOM) {
        f->reclen = reclen;
        f->buf = calloc(1, (size_t)reclen);
        if (!f->buf) { file_free(f); return ERR_OUT_OF_MEMORY; }
    }
    handles[handle] = f;
    return ERR_NONE;
}

/* --- the open files ------------------------------------------------------ */

error_t fileio_get(int handle, file_handle_t **f) {
    if (!INT16_OK(handle)) return ERR_OVERFLOW;
    if (handle < 1 || handle > MAX_FILE_HANDLES || !handles[handle]) return ERR_FILE_NOT_OPEN;
    *f = handles[handle];
    return ERR_NONE;
}

error_t fileio_reader(int handle, file_handle_t **f) {
    error_t e = fileio_get(handle, f);
    if (e != ERR_NONE) return e;
    if ((*f)->mode == FMODE_OUTPUT || (*f)->mode == FMODE_APPEND) return ERR_INPUT_PAST_END;    /* (QBasic's word for it) */
    return (*f)->mode == FMODE_BINARY ? ERR_BAD_FILE_MODE : ERR_NONE;
}

error_t fileio_writer(int handle, file_handle_t **f) {
    error_t e = fileio_get(handle, f);
    if (e != ERR_NONE) return e;
    return (*f)->mode == FMODE_INPUT || (*f)->mode == FMODE_BINARY ? ERR_BAD_FILE_MODE : ERR_NONE;
}

int *fileio_col(file_handle_t *f) { return &f->col; }
int fileio_width(file_handle_t *f) { return f->width; }
int fileio_device(const file_handle_t *f) { return f->dev; }
int fileio_reclen(const file_handle_t *f) { return f->reclen; }
void fileio_set_eof(file_handle_t *f, int past) { f->past = past; }

error_t fileio_set_width(int handle, int w) {
    file_handle_t *f;
    error_t e = fileio_get(handle, &f);
    if (e != ERR_NONE) return e;
    if (w < 1 || w > 255) return ERR_ILLEGAL_FUNCTION_CALL;
    f->width = w;
    return ERR_NONE;
}

int fileio_freefile(void) {
    for (int i = 1; i <= MAX_FILE_HANDLES; i++)
        if (!handles[i]) return i;
    return 0;
}

/* --- text ---------------------------------------------------------------- */

int fileio_getc(file_handle_t *f) {
    int c;
    if (f->mode == FMODE_RANDOM) return f->bufpos < f->reclen ? f->buf[f->bufpos++] : -1;
    if (f->dev == FDEV_KEYBOARD) { fflush(stdout); return getchar(); }
    if (!f->fp || (c = fgetc(f->fp)) == EOF) return -1;
    if (c == CTRL_Z && f->mode == FMODE_INPUT) { ungetc(c, f->fp); return -1; }     /* (a DOS text's end) */
    return c;
}

void fileio_ungetc(int c, file_handle_t *f) {
    if (f->mode == FMODE_RANDOM) f->bufpos--;
    else ungetc(c, f->dev == FDEV_KEYBOARD ? stdin : f->fp);
}

error_t fileio_end(const file_handle_t *f) {
    return f->mode == FMODE_RANDOM && !f->past ? ERR_FIELD_OVERFLOW : ERR_INPUT_PAST_END;
}

static int file_at(file_handle_t *f, int off, int what);

error_t fileio_input(file_handle_t *f, char *buf, int n, int *got) {
    int i, c;
    *got = n;
    if (f->mode == FMODE_BINARY) {
        if (!(f->access & FACC_READ)) return ERR_PATH_ACCESS;
        *got = file_at(f, f->at, 'r') ? (int)fread(buf, 1, (size_t)n, f->fp) : 0;
        f->at += *got;
        f->past = *got < n;
        return ERR_NONE;
    }
    if (f->mode == FMODE_OUTPUT || f->mode == FMODE_APPEND) return n ? ERR_INPUT_PAST_END : ERR_NONE;
    for (i = 0; i < n; i++) {
        if ((c = fileio_getc(f)) < 0) return fileio_end(f);
        buf[i] = (char)c;
    }
    return ERR_NONE;
}

static void fields_refresh(file_handle_t *f) {
    for (int i = 0; i < f->nfields; i++)
        memcpy(f->fields[i].s->data, f->buf + f->fields[i].off, (size_t)f->fields[i].s->len);
}

static void buf_putc(file_handle_t *f, int c) {
    if (f->bufpos < f->reclen) f->buf[f->bufpos++] = (unsigned char)c;
    else write_error = ERR_FIELD_OVERFLOW;
}

void fileio_write(file_handle_t *f, const char *s, int len) {
    if (f->mode == FMODE_RANDOM) {      /* (a record's lines end as DOS's do) */
        for (int i = 0; i < len; i++) {
            if (s[i] == '\n') buf_putc(f, '\r');
            buf_putc(f, s[i]);
        }
        fields_refresh(f);
    } else if (f->fp && len > 0 && fwrite(s, 1, (size_t)len, f->fp) != (size_t)len)
        write_error = ERR_DISK_FULL;
}

void fileio_write_end(file_handle_t *f) {
    if (f->mode == FMODE_RANDOM)
        while (f->bufpos + 2 < f->reclen) buf_putc(f, ' ');
    fileio_write(f, "\n", 1);
    f->col = 0;
}

error_t fileio_error(void) {
    error_t e = write_error;
    write_error = ERR_NONE;
    return e;
}

/* --- GET, PUT and SEEK --------------------------------------------------- */

error_t fileio_getput(int handle, file_handle_t **f) {
    error_t e = fileio_get(handle, f);
    if (e != ERR_NONE) return e;
    return (*f)->mode == FMODE_BINARY || (*f)->mode == FMODE_RANDOM ? ERR_NONE : ERR_BAD_FILE_MODE;
}

/* the file at byte off, to be read ('r') or written ('w'): a seek only
 * where it is elsewhere, or the other was done last */
static int file_at(file_handle_t *f, int off, int what) {
    if (!f->fp) return 0;
    if (f->last != what || ftell(f->fp) != off)
        if (fseek(f->fp, off, SEEK_SET) != 0) return 0;
    f->last = what;
    return 1;
}

/* the next item's or record's first byte; a file is 2GB at most */
static error_t place(file_handle_t *f, int *off) {
    long long at = f->mode == FMODE_RANDOM ? (long long)(f->rec - 1) * f->reclen : f->at;
    if (at > 0x7fffffffLL - 32767) return ERR_BAD_RECORD_NUMBER;
    *off = (int)at;
    return ERR_NONE;
}

static void moved(file_handle_t *f, int n) {
    if (f->mode == FMODE_RANDOM) { f->rec++; f->bufpos = 0; }
    else f->at += n;
}

static error_t get_at(file_handle_t *f, void *buf, int n, int *got) {
    int off, g = 0;
    error_t e = place(f, &off);
    if (e != ERR_NONE) return e;
    if (!(f->access & FACC_READ)) return ERR_PATH_ACCESS;
    if (file_at(f, off, 'r')) g = (int)fread(buf, 1, (size_t)n, f->fp);
    memset((char *)buf + g, 0, (size_t)(n - g));
    moved(f, g);
    f->past = g < n;
    if (got) *got = g;
    return ERR_NONE;
}

static error_t put_at(file_handle_t *f, const void *buf, int n) {
    int off;
    error_t e = place(f, &off);
    if (e != ERR_NONE) return e;
    if (!(f->access & FACC_WRITE)) return ERR_PATH_ACCESS;
    f->past = 0;
    if (f->fp) {
        if (!file_at(f, off, 'w')) return ERR_BAD_RECORD_NUMBER;
        if (fwrite(buf, 1, (size_t)n, f->fp) != (size_t)n || fflush(f->fp) != 0)
            return ferror(f->fp) && errno == EBADF ? ERR_PATH_ACCESS : ERR_DISK_FULL;
    }
    moved(f, n);
    return ERR_NONE;
}

static error_t one_record(const file_handle_t *f, int n) {
    if (f->mode != FMODE_RANDOM) return ERR_NONE;
    return f->nfields ? ERR_FIELD_ACTIVE : n > f->reclen ? ERR_BAD_RECORD_LENGTH : ERR_NONE;
}

error_t fileio_get_bytes(file_handle_t *f, void *buf, int n, int *got) {
    error_t e = one_record(f, n);
    return e != ERR_NONE ? e : get_at(f, buf, n, got);
}

error_t fileio_put_bytes(file_handle_t *f, const void *buf, int n) {
    error_t e = one_record(f, n);
    return e != ERR_NONE ? e : put_at(f, buf, n);
}

error_t fileio_get_buffer(int handle) {
    file_handle_t *f;
    error_t e = fileio_getput(handle, &f);
    if (e != ERR_NONE) return e;
    if (f->mode == FMODE_BINARY) return ERR_VARIABLE_REQUIRED;
    e = get_at(f, f->buf, f->reclen, NULL);
    if (e == ERR_NONE) fields_refresh(f);
    return e;
}

error_t fileio_put_buffer(int handle) {
    file_handle_t *f;
    error_t e = fileio_getput(handle, &f);
    if (e != ERR_NONE) return e;
    return f->mode == FMODE_BINARY ? ERR_VARIABLE_REQUIRED : put_at(f, f->buf, f->reclen);
}

error_t fileio_seek(int handle, int pos) {
    file_handle_t *f;
    error_t e = fileio_get(handle, &f);
    if (e != ERR_NONE) return e;
    if (pos < 1) return ERR_BAD_RECORD_NUMBER;
    f->past = 0;
    if (f->mode == FMODE_RANDOM) f->rec = pos;
    else if (f->mode == FMODE_BINARY) f->at = pos - 1;
    else if (f->fp) fseek(f->fp, pos - 1, SEEK_SET);
    return ERR_NONE;
}

/* --- FIELD --------------------------------------------------------------- */

static file_handle_t *field_file;       /* the FIELD statement's, until it fails */
static int field_off;

error_t fileio_field_begin(int handle) {
    file_handle_t *f;
    error_t e = fileio_get(handle, &f);
    field_file = NULL;
    if (e == ERR_OVERFLOW) return e;
    if (e != ERR_NONE || f->mode != FMODE_RANDOM) return ERR_BAD_FILE_MODE;
    field_file = f;
    field_off = 0;
    return ERR_NONE;
}

error_t fileio_field_item(int width, sb_string_t **out) {
    file_handle_t *f = field_file;
    sb_string_t *s;
    int n = 0;
    *out = NULL;
    if (!f) return ERR_NONE;
    field_file = NULL;
    if (!INT16_OK(width)) return ERR_OVERFLOW;
    if (width < 0) return ERR_ILLEGAL_FUNCTION_CALL;
    if (field_off + width > f->reclen) return ERR_FIELD_OVERFLOW;
    /* (those no variable holds any more: gone) */
    for (int i = 0; i < f->nfields; i++)
        if (f->fields[i].s->refcount == FIELD_REFS) free(f->fields[i].s);
        else f->fields[n++] = f->fields[i];
    f->nfields = n;
    if (n == f->fieldcap) {
        int cap = n ? n * 2 : 8;
        field_t *p = realloc(f->fields, (size_t)cap * sizeof *p);
        if (!p) return ERR_OUT_OF_MEMORY;
        f->fields = p;
        f->fieldcap = cap;
    }
    s = malloc(sizeof *s + (size_t)width);
    if (!s) return ERR_OUT_OF_MEMORY;
    s->refcount = FIELD_REFS + 1;
    s->len = width;
    memcpy(s->data, f->buf + field_off, (size_t)width);
    s->data[width] = '\0';
    f->fields[n].s = s;
    f->fields[n].off = field_off;
    f->nfields = n + 1;
    field_off += width;
    field_file = f;
    *out = s;
    return ERR_NONE;
}

void fileio_field_set(sb_string_t *s, const char *data) {
    for (int i = 1; i <= MAX_FILE_HANDLES; i++)
        for (int k = 0; handles[i] && k < handles[i]->nfields; k++)
            if (handles[i]->fields[k].s == s) {
                memcpy(handles[i]->buf + handles[i]->fields[k].off, data, (size_t)s->len);
                fields_refresh(handles[i]);
                return;
            }
}

/* --- the functions ------------------------------------------------------- */

error_t fileio_eof(int handle, int *out) {
    file_handle_t *f;
    error_t e = fileio_get(handle, &f);
    int c;
    if (e != ERR_NONE) return e;
    if (f->mode == FMODE_BINARY || f->mode == FMODE_RANDOM) { *out = f->past ? -1 : 0; return ERR_NONE; }
    if (f->dev != FDEV_FILE && f->dev != FDEV_NULL) return ERR_ILLEGAL_FUNCTION_CALL;
    if (f->mode != FMODE_INPUT) return ERR_BAD_FILE_MODE;
    c = fileio_getc(f);
    if (c >= 0) fileio_ungetc(c, f);
    *out = c < 0 ? -1 : 0;
    return ERR_NONE;
}

/* where a sequential file is, in bytes from 0 */
static int text_at(file_handle_t *f) {
    long at = f->fp ? ftell(f->fp) : 0;
    return at < 0 ? 0 : (int)at;
}

error_t fileio_pos(int handle, int *out) {
    file_handle_t *f;
    error_t e = fileio_get(handle, &f);
    if (e != ERR_NONE) return e;
    *out = f->mode == FMODE_RANDOM ? f->rec : f->mode == FMODE_BINARY ? f->at + 1 :
           f->fp ? text_at(f) + 1 : 0;
    return ERR_NONE;
}

/* LOC: the last record or byte got or put, or a sequential file's blocks of
 * 128 bytes, read (the one it is in too) or written */
error_t fileio_loc(int handle, int *out) {
    file_handle_t *f;
    error_t e = fileio_get(handle, &f);
    if (e != ERR_NONE) return e;
    if (!f->fp && f->dev != FDEV_NULL) return ERR_ILLEGAL_FUNCTION_CALL;
    if (f->mode == FMODE_RANDOM) *out = f->rec - 1;
    else if (f->mode == FMODE_BINARY) *out = f->at;
    else if (f->mode == FMODE_INPUT) *out = text_at(f) ? (text_at(f) + 127) / 128 : 1;
    else *out = text_at(f) / 128;
    return ERR_NONE;
}

error_t fileio_lof(int handle, int *out) {
    file_handle_t *f;
    error_t e = fileio_get(handle, &f);
    long at, end;
    if (e != ERR_NONE) return e;
    *out = 0;
    if (!f->fp) return f->dev == FDEV_NULL ? ERR_NONE : ERR_ILLEGAL_FUNCTION_CALL;
    at = ftell(f->fp);
    fseek(f->fp, 0, SEEK_END);
    end = ftell(f->fp);
    fseek(f->fp, at, SEEK_SET);
    f->last = 0;
    *out = end < 0 ? 0 : (int)end;
    return ERR_NONE;
}

error_t fileio_attr(int handle, int what, int *out) {
    static const int modes[] = { 0, 1, 2, 8, 32, 4 };
    file_handle_t *f;
    error_t e = fileio_get(handle, &f);
    if (e != ERR_NONE) return e;
    if (what != 1 && what != 2) return ERR_ILLEGAL_FUNCTION_CALL;
    *out = what == 1 ? modes[f->mode] : f->fp ? handle + 4 : 0;
    return ERR_NONE;
}

error_t fileio_lock(int handle, int has, int from, int to) {
    file_handle_t *f;
    error_t e = fileio_get(handle, &f);
    if (e != ERR_NONE) return e;
    if (has && f->mode == FMODE_RANDOM && (from < 1 || to < from))
        return ERR_BAD_RECORD_NUMBER;
    return ERR_NONE;
}

/* --- KILL, NAME and the directories -------------------------------------- */

error_t fileio_kill(const sb_string_t *name) {
    char *path, **names = NULL;
    error_t e = file_path(name, NAME_PATTERN, &path);
    int n = 0;
    if (e != ERR_NONE) return e;
    if (strpbrk(path, "*?")) {
        char *s = strrchr(path, '/');
        size_t dlen = s ? (size_t)(s - path) + 1 : 0;
        e = fileio_names(path, &names);
        for (char **p = names; e == ERR_NONE && *p; p++) {
            char *one;
            if ((*p)[strlen(*p) - 1] == '/') continue;
            one = malloc(dlen + strlen(*p) + 1);
            if (!one) { e = ERR_OUT_OF_MEMORY; break; }
            memcpy(one, path, dlen);
            strcpy(one + dlen, *p);
            if (open_name(one)) e = ERR_FILE_ALREADY_OPEN;
            else if (remove(one) != 0) e = ERR_PATH_ACCESS;
            else n++;
            free(one);
            if (e != ERR_NONE) break;
        }
        fileio_names_free(names);
        if (e == ERR_NONE && !n) e = ERR_FILE_NOT_FOUND;
    } else if (open_name(path)) e = ERR_FILE_ALREADY_OPEN;
    else if (!exists(path) || is_dir(path)) e = ERR_FILE_NOT_FOUND;
    else if (remove(path) != 0) e = ERR_PATH_ACCESS;
    free(path);
    return e;
}

error_t fileio_rename(const sb_string_t *from, const sb_string_t *to) {
    char *a, *b;
    error_t e = file_path(from, NAME_FILE, &a);
    if (e != ERR_NONE) return e;
    e = file_path(to, NAME_FILE, &b);
    if (e != ERR_NONE) { free(a); return e; }
    if (open_name(a)) e = ERR_FILE_ALREADY_OPEN;
    else if (!parent_there(a) || !parent_there(b)) e = ERR_PATH_NOT_FOUND;
    else if (!exists(a)) e = ERR_FILE_NOT_FOUND;
    else if (!*b) e = ERR_BAD_FILE_NAME;
    else if (exists(b)) e = ERR_FILE_EXISTS;
    else if (rename(a, b) != 0) e = errno == EXDEV ? ERR_ACROSS_DISKS : ERR_PATH_ACCESS;
    free(a);
    free(b);
    return e;
}

error_t fileio_mkdir(const sb_string_t *name) {
    char *path;
    error_t e = file_path(name, NAME_FILE, &path);
    if (e != ERR_NONE) return e;
    if (*path && !parent_there(path)) e = ERR_PATH_NOT_FOUND;
    else if (!*path || mkdir(path, 0777) != 0) e = ERR_PATH_ACCESS;
    free(path);
    return e;
}

error_t fileio_rmdir(const sb_string_t *name) {
    char *path;
    error_t e = file_path(name, NAME_FILE, &path);
    if (e != ERR_NONE) return e;
    if (*path && !is_dir(path)) e = ERR_PATH_NOT_FOUND;
    else if (!*path || rmdir(path) != 0) e = ERR_PATH_ACCESS;
    free(path);
    return e;
}

error_t fileio_chdir(const sb_string_t *name) {
    char *path;
    error_t e = file_path(name, NAME_FILE, &path);
    if (e != ERR_NONE) return e;
    if (*path && (!is_dir(path) || chdir(path) != 0)) e = ERR_PATH_NOT_FOUND;
    free(path);
    return e;
}
