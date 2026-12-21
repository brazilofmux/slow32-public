#include <stdio.h>
#include <string.h>
#include <ctype.h>
#include <stdarg.h>
#include <stdlib.h>
#include <sys/stat.h>
#include <dirent.h>
#define UTIL_NO_PRINTF_WRAP
#include "util.h"
#include "codepage.h"

void str_upper(char *s) {
    while (*s) {
        if (*s >= 'a' && *s <= 'z')
            *s -= 32;
        s++;
    }
}

int str_icmp(const char *a, const char *b) {
    while (*a && *b) {
        int ca = *a, cb = *b;
        if (ca >= 'a' && ca <= 'z') ca -= 32;
        if (cb >= 'a' && cb <= 'z') cb -= 32;
        if (ca != cb) return ca - cb;
        a++;
        b++;
    }
    return (unsigned char)*a - (unsigned char)*b;
}

/* ---- Files, their names' cases alike ----
 *
 * DOS never told a name's cases apart: a program that makes d1.dat and
 * reads D1.DAT reads the same file, and dBASE and Clipper programs are
 * written that way, and so is this interpreter, which writes a table's
 * base name upper-cased and a report's file as typed.  The Mac's usual
 * file system does not tell them apart either, and hid it; Linux's does.
 * So every file xbase opens, removes, renames or looks at is named here
 * first: as typed when that file is there, else as the file in its
 * directory whose name differs only in case (ASCII letters, as DOS
 * folded them), else as typed -- a new file is made as it is named. */
int xb_name_case(char *path, size_t size) {
    struct stat st;
    char dir[1024];
    const char *base;
    const char *slash;
    DIR *d;
    struct dirent *ent;
    int found = 0;
    if (!path[0] || stat(path, &st) == 0) return path[0] != 0;
    slash = strrchr(path, '/');
    base = slash ? slash + 1 : path;
    if (!*base) return 0;
    if (slash) {
        size_t n = (size_t)(slash - path);
        if (n >= sizeof dir) return 0;
        memcpy(dir, path, n);
        dir[n] = 0;
        if (n == 0) { dir[0] = '/'; dir[1] = 0; }
    } else {
        dir[0] = '.'; dir[1] = 0;
    }
    d = opendir(dir);
    if (!d) return 0;
    while (!found && (ent = readdir(d)) != NULL) {
        size_t at = (size_t)(base - path);
        if (str_icmp(ent->d_name, base) != 0) continue;
        if (at + strlen(ent->d_name) + 1 > size) break;
        strcpy(path + at, ent->d_name);
        found = 1;
    }
    closedir(d);
    return found;
}

static void xb_named(const char *name, char *out, size_t size) {
    if (strlen(name) + 1 > size) {   /* too long to look for: as typed */
        out[0] = 0;
        return;
    }
    strcpy(out, name);
    xb_name_case(out, size);
}

FILE *xb_fopen(const char *path, const char *mode) {
    char p[1024];
    xb_named(path, p, sizeof p);
    return fopen(p[0] ? p : path, mode);
}

int xb_remove(const char *path) {
    char p[1024];
    xb_named(path, p, sizeof p);
    return remove(p[0] ? p : path);
}

int xb_rename(const char *from, const char *to) {
    char f[1024], t[1024];
    xb_named(from, f, sizeof f);
    xb_named(to, t, sizeof t);
    return rename(f[0] ? f : from, t[0] ? t : to);
}

int xb_stat(const char *path, struct stat *st) {
    char p[1024];
    xb_named(path, p, sizeof p);
    return stat(p[0] ? p : path, st);
}

int str_imatch(const char *input, const char *prefix) {
    while (*prefix) {
        int ci = *input, cp = *prefix;
        if (ci >= 'a' && ci <= 'z') ci -= 32;
        if (cp >= 'a' && cp <= 'z') cp -= 32;
        if (ci != cp) return 0;
        input++;
        prefix++;
    }
    /* Word boundary: end of string, or whitespace/punctuation after prefix */
    if (*input == '\0' || *input == ' ' || *input == '\t' ||
        *input == ',' || *input == '(' || *input == '"' || *input == '\'')
        return 1;
    return 0;
}

char *skip_ws(const char *s) {
    while (*s == ' ' || *s == '\t') s++;
    return (char *)s;
}

void trim_right(char *s) {
    int len = strlen(s);
    while (len > 0 && (s[len-1] == ' ' || s[len-1] == '\t' ||
                       s[len-1] == '\r' || s[len-1] == '\n'))
        len--;
    s[len] = '\0';
}

int (*read_line_typed_ahead)(void);

int read_line(char *buf, int size) {
    int c, i = 0;
    fflush(stdout);
    /* keys typed ahead first: a program's look for Esc keeps them, and
     * the line went on without its first characters */
    while (read_line_typed_ahead && (c = read_line_typed_ahead()) != 0) {
        if (c == 13 || c == '\n') { buf[i] = '\0'; return i; }   /* Enter, or a piped line's newline the Esc check read ahead */
        if (c > 0 && c < 256 && c != '\n' && cp_key_char(c) < 0 && i < size - 1) buf[i++] = (char)c;   /* a control */
        else if (cp_key_char(c) >= 0 && i < size - 4)   /* a character's bytes (codepage.h) */
            i += cp_encode((unsigned)cp_key_char(c), buf + i);
    }
    while (i < size - 1) {
        c = getchar();
        if (c == -1) {  /* EOF */
            if (i == 0) return -1;
            break;
        }
        if (c == '\n') break;
        if (c == '\r') continue;
        buf[i++] = c;
    }
    buf[i] = '\0';
    cp_source_line(buf, size, cp_is_utf8(buf, (size_t)i));   /* typed or piped: UTF-8 if it is (codepage.h) */
    return (int)strlen(buf);
}

void str_copy(char *dst, const char *src, int n) {
    /* length + memcpy: the byte loop showed in every profile (lines, names,
     * values are copied constantly), and memcpy is the optimised routine */
    size_t len = strlen(src);
    if (n <= 0) return;
    if (len > (size_t)(n - 1)) len = (size_t)(n - 1);
    memcpy(dst, src, len);
    dst[len] = '\0';
}

void path_normalize(char *s) {
    while (*s) {
        if (*s == '\\') *s = '/';
        s++;
    }
}

int str_compare(const char *a, int la, const char *b, int lb, int mode) {
    int n, cmp;
    if (mode == STR_CMP_SET_EXACT) {
        while (la > 0 && a[la - 1] == ' ') la--;
        while (lb > 0 && b[lb - 1] == ' ') lb--;
    }
    n = la < lb ? la : lb;
    cmp = memcmp(a, b, (size_t)n);
    if (cmp != 0) return cmp;
    if (mode == STR_CMP_PREFIX) return la < lb ? -1 : 0;
    return la - lb;
}

int str_nicmp(const char *a, const char *b, int n) {
    int i;
    for (i = 0; i < n && *a && *b; i++, a++, b++) {
        int ca = *a, cb = *b;
        if (ca >= 'a' && ca <= 'z') ca -= 32;
        if (cb >= 'a' && cb <= 'z') cb -= 32;
        if (ca != cb) return ca - cb;
    }
    if (i == n) return 0;
    return (unsigned char)*a - (unsigned char)*b;
}

int is_ident_start(char c) {
    return (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c == '_';
}

int is_ident_char(char c) {
    return is_ident_start(c) || (c >= '0' && c <= '9');
}

/* Case-insensitive wildcard match: '*' matches any sequence, '?' matches any char */
int str_like(const char *text, const char *pattern) {
    const char *t = text;
    const char *p = pattern;
    const char *star = NULL;
    const char *star_text = NULL;

    for (;;) {
        char pc, tc;
        if (*p == '*') {
            while (*p == '*') p++;
            if (*p == '\0') return 1;
            star = p;
            star_text = t;
            continue;
        }

        if (*p == '\0') return *t == '\0';

        if (*t == '\0') {
            /* Remaining pattern must be all '*' to match */
            while (*p == '*') p++;
            return *p == '\0';
        }

        pc = *p;
        tc = *t;
        if (pc >= 'a' && pc <= 'z') pc -= 32;
        if (tc >= 'a' && tc <= 'z') tc -= 32;

        if (pc == '?' || pc == tc) {
            p++;
            t++;
            continue;
        }

        if (star) {
            star_text++;
            t = star_text;
            p = star;
            continue;
        }
        return 0;
    }
}

/* ---- Console output (see util.h) ---- */

static int g_at_bol = 1;
static void (*g_route)(const char *s);
static void (*g_console)(const char *s);   /* the terminal's, when there is one */

void out_set_console(void (*write)(const char *s)) {
    fflush(stdout);   /* what went before, out ahead of it */
    g_console = write;
}

static void console_put(const char *s) {
    if (g_console) g_console(s);
    else fputs(s, stdout);
}

int  out_at_line_start(void)     { return g_at_bol; }
void out_set_line_start(int bol) { g_at_bol = bol; }
void out_set_route(void (*route)(const char *s)) { g_route = route; }

void out_console(const char *s) {
    size_t len = strlen(s);
    if (!len) return;
    if (!g_at_bol && s[len - 1] == '\n' && s[0] != '\n')
        console_put("\n");
    console_put(s);
    g_at_bol = s[len - 1] == '\n';
}

int out_printf(const char *fmt, ...) {
    char small[1024];
    char *buf = small;
    va_list ap;
    int len;

    va_start(ap, fmt);
    len = vsnprintf(small, sizeof(small), fmt, ap);
    va_end(ap);
    if (len < 0)
        return len;
    if (len >= (int)sizeof(small)) {
        buf = malloc((size_t)len + 1);
        if (!buf)
            return -1;
        va_start(ap, fmt);
        vsnprintf(buf, (size_t)len + 1, fmt, ap);
        va_end(ap);
    }
    if (len > 0) {
        if (g_route) g_route(buf);
        else out_console(buf);
    }
    if (buf != small)
        free(buf);
    return len;
}
