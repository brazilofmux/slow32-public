/* libf77.c -- Fortran 77 formatted I/O runtime for SLOW-32.
 *
 * FORMAT is an interpreted mini-language, not something a compiler can
 * expand inline: the edit descriptors are consumed on demand as the I/O
 * list supplies items, repeat counts and nested groups have run-time
 * state, and when the list outlasts the format the format REVERTS --
 * restarting at the last top-level group rather than at the beginning.
 * So the compiler emits a format string plus a sequence of item calls,
 * and this walks the format between them.
 *
 * Numeric rendering defers to snprintf, which on SLOW-32 is David Gay's
 * dtoa; that is what makes F/E/D/G output match a reference Fortran's
 * digits instead of merely being close.
 *
 * Built for SLOW-32 with clang (see build.sh).  fortran/ is in the
 * tree's ordinary universe, so using the host toolchain to produce
 * guest code is the normal arrangement here.
 */
#include <stdio.h>
#include <string.h>
#include <math.h>
#include <stdlib.h>
#include <time.h>
#include <sys/time.h>
#include <ctype.h>
#include <unistd.h>
#include <setjmp.h>
#include <errno.h>
#include <stdarg.h>

#define FIO_MAXFMT   16384       /* a statement of 39 continuation lines is past 5,000 */
#define FIO_MAXLINE  1024        /* a numeric field's text; records grow (fio_room) */
#define FIO_NUMTOK   1024        /* a list-directed number's text */
#define FIO_MAXGROUP 64

/* What an absent OPTIONAL argument reads as, where f77 must evaluate one
 * to hand an intrinsic its own optional argument (f77_absent_arg): wide
 * enough for a COMPLEX*16. */
const int f77_absent[4] = { 0, 0, 0, 0 };

static const char *fio_fmt;      /* format text, without outer parens */
static int   fio_pos;            /* cursor into fio_fmt */
static int   fio_unit;
static char  fio_line0[FIO_MAXLINE], *fio_line = fio_line0;
static int   fio_linecap = FIO_MAXLINE;
static int   fio_len;

/* Repeat state for the descriptor currently being consumed. */
static int   fio_rep;            /* repeats left on the active descriptor */
static int   fio_desc;           /* active descriptor letter, 0 = none */
#define FIO_ESN 0x100            /* fio_desc of ES is FIO_ESN+'S', of EN FIO_ESN+'N' */
static int   fio_w, fio_d;       /* width and digits of the active one */
static int   fio_dgiven;         /* it has its .d (G0 need not) */
static int   fio_single;         /* the real being written is a REAL, not DOUBLE PRECISION */

/* Group stack: start position and remaining count of each open ( ). */
static int   fio_gstart[FIO_MAXGROUP];
static int   fio_gcount[FIO_MAXGROUP];
static int   fio_gdepth;
static int   fio_scale;    /* the kP scale factor in force */

/* Where the last TOP-LEVEL group began, for format reversion. */
static int   fio_revert;

static int   fio_listed;         /* 1 = list-directed (FMT=*) */
static int   fio_first_item;

/* Input state.  The format walker is shared between WRITE and READ;
 * fio_reading flips the direction of the record-affecting descriptors
 * (literals, X, /, end-of-format reversion). */
static int   fio_reading;        /* 1 = READ in progress */
static char  fio_rec0[FIO_MAXLINE], *fio_rec = fio_rec0;  /* current input record */
static int   fio_reccap = FIO_MAXLINE;
static int   fio_rlen;
static int   fio_rpos;
static int   fio_ldone;          /* list-directed: '/' seen, rest untouched */
static int   fio_l_pending;      /* list-directed r*c: repeats left on fio_ltok */
static int   fio_l_rep;          /* the item is a repeat of the last (r*c) */
static char  fio_ltok0[128], *fio_ltok = fio_ltok0;
static int   fio_ltokcap = 128;

/* Open units.  0/5/6 are preconnected (stderr/stdin/stdout, matching
 * gfortran) and may not be OPENed; everything else goes through the
 * table.  The name is kept for CLOSE (STATUS='DELETE'). */
#define FIO_MAXUNIT 1000                 /* units 0-999 */
#define FIO_MAXNAME 1024
static FILE *fio_ufile[FIO_MAXUNIT];
static char *fio_unamep[FIO_MAXUNIT];    /* the file's name, allocated; 0 none */
static const char *fio_uname(int unit) { return fio_unamep[unit] ? fio_unamep[unit] : ""; }
static void fio_set_uname(int unit, const char *nm) {
    free(fio_unamep[unit]);
    fio_unamep[unit] = nm[0] ? strdup(nm) : 0;
}
static int fio_udelim[FIO_MAXUNIT];      /* OPEN's DELIM=: 0 none, else the quote */
static int fio_uaction[FIO_MAXUNIT];     /* ... ACTION=: 0 READWRITE, 1 READ, 2 WRITE */
static int fio_uposn[FIO_MAXUNIT];       /* ... POSITION=: 0 ASIS, 1 REWIND, 2 APPEND */
/* Logical end of file set by ENDFILE (-1 = the physical end): a READ
 * at or past it sees end of file, a WRITE moves it. */
static long  fio_uend[FIO_MAXUNIT];
static int   fio_uend_init;
static int   fio_udirect[FIO_MAXUNIT];   /* ACCESS='DIRECT' */
static int   fio_uunf[FIO_MAXUNIT];      /* FORM='UNFORMATTED' */
static int   fio_uform[FIO_MAXUNIT];     /* ... as OPEN said it: 1 formatted, 2 not, 0 no OPEN */
static int   fio_urecl[FIO_MAXUNIT];     /* RECL= in bytes */
static int   fio_ubz[FIO_MAXUNIT];       /* BLANK='ZERO' */
static int   fio_rec_next;               /* REC= of the statement about to begin, or 0 */
static int   fio_uaeof[FIO_MAXUNIT];     /* positioned after the endfile record */
static int   fio_uwrote[FIO_MAXUNIT];    /* the last transfer was a sequential WRITE */
/* Unformatted record buffer: assembled on WRITE, consumed on READ. */
static char  fio_urec0[FIO_MAXLINE], *fio_urec = fio_urec0;
static int   fio_ureccap = FIO_MAXLINE;
static int   fio_ulen;
static int   fio_upos;
/* Internal file in progress (NULL = external): the CHARACTER entity's
 * records, each fio_ilen bytes, fio_inrec of them, fio_irec next. */
static char *fio_ibuf;
static int   fio_ilen;
static int   fio_inrec;
static int   fio_irec;
static int   fio_draining;       /* wr_end: no reversion at end of format */
static int   fio_bz;             /* BZ in effect: blanks in a field are zeros */
static int   fio_sp;             /* SP in effect: a plus sign on positive numbers */
static int   fio_e;              /* Ew.dEe exponent digits, 0 = default */
/* List-directed layout follows gfortran: INTEGER in a 12-wide field,
 * character items run together after one separating blank. */
static int   fio_prev_char;
static FILE *fio_in;             /* stream of the READ in progress */
static FILE *fio_out;            /* stream of the WRITE in progress */

/* --- errors in an I/O statement -----------------------------------------
 *
 * A statement with END=, ERR= or IOSTAT= announces them (f77_io_flags)
 * before it begins.  A condition one of them takes, wherever in the
 * statement it is met, is kept in fio_stat and the entry point it was
 * met in is left (fio_die, FIO_GUARD); the statement's other items then
 * do nothing, and its last call gives the status, 1 the end of the file
 * and 2 an error.  Any other stops the program with its message.  (Only
 * what was met where the statement began could be taken: a READ of text
 * that is no number stopped a program that had asked with IOSTAT=.) */
static int fio_flags;                    /* this statement's: 1 END=, 2 ERR=, 4 IOSTAT=, 8 EOR= */
static int fio_flags_next;
static int fio_stat;
static int fio_in_guard;
static jmp_buf fio_jb;
extern int setjmp(jmp_buf) __attribute__((returns_twice));      /* -fno-builtin: clang is not told */
void f77_io_flags(int f) { fio_flags_next = f; }

#define FIO_GUARD(call) do { \
        if (fio_stat) break; \
        if (!fio_flags || fio_in_guard) { call; break; } \
        fio_in_guard = 1; \
        if (!setjmp(fio_jb)) { call; } \
        fio_in_guard = 0; \
    } while (0)

/* The program stops: the output so far, the message, exit status 2. */
static void f77_vdie(const char *fmt, va_list ap) {
    fflush(stdout);
    fprintf(stderr, "f77: ");
    vfprintf(stderr, fmt, ap);
    fputc('\n', stderr);
    exit(2);
}
static void f77_die(const char *fmt, ...) {
    va_list ap;
    va_start(ap, fmt);
    f77_vdie(fmt, ap);
}

static int fio_catch(int st) { return fio_flags & (st == 1 ? 5 : 6); }
static void fio_die(int st, const char *fmt, ...) {
    if (fio_catch(st)) {
        fio_stat = st;
        longjmp(fio_jb, 1);
    }
    {
        va_list ap;
        va_start(ap, fmt);
        f77_vdie(fmt, ap);
    }
}

/* A buffer of at least n bytes: the first one is static, for the many
 * programs that need no other. */
static void fio_room(char **buf, int *cap, char *first, int n) {
    int c = *cap;
    char *t;
    if (n <= c) return;
    while (c < n) c = c > 0x3fffffff ? n : c * 2;
    t = (char *)malloc((size_t)c);
    if (!t) fio_die(2, "out of memory for a record of %d characters", n);
    memcpy(t, *buf, (size_t)*cap);
    if (*buf != first) free(*buf);
    *buf = t;
    *cap = c;
}

static void fio_exit_set(void);
/* A file that is there but may only be read: opened so, and *ro set for
 * the unit's ACTION -- a WRITE to one was lost, and IOSTAT= said 0. */
static FILE *fio_open_old(const char *nm, int *ro) {
    FILE *f = fopen(nm, "r+");
    *ro = 0;
    if (f) return f;
    f = fopen(nm, "r");
    if (f) *ro = 1;
    return f;
}

static FILE *fio_resolve(int unit, int writing) {
    if (unit >= 0 && unit < FIO_MAXUNIT && fio_ufile[unit]) return fio_ufile[unit];
    if (writing) {
        if (unit == 6) return stdout;
        if (unit == 0) return stderr;
        if (unit == 5) return stdout;    /* tolerated historically */
    } else {
        if (unit == 5 || unit == 0) return stdin;
    }
    if (unit > 0 && unit < FIO_MAXUNIT) {
        /* Preconnected unit: the file fort.N in the working directory,
         * created on first use (gfortran's convention). */
        char nm[FIO_MAXNAME];
        FILE *f;
        int ro;
        snprintf(nm, sizeof nm, "fort.%d", unit);
        f = fio_open_old(nm, &ro);
        if (!f) f = fopen(nm, "w+");
        if (f) {
            fio_ufile[unit] = f;
            fio_set_uname(unit, nm);
            fio_exit_set();
            fio_uend[unit] = -1;
            fio_uform[unit] = 0; fio_uaction[unit] = ro; fio_uposn[unit] = 0; fio_udelim[unit] = 0;
            fio_udirect[unit] = 0; fio_uunf[unit] = 0; fio_urecl[unit] = 0; fio_ubz[unit] = 0;
            return f;
        }
    }
    fio_die(2, "unit %d is not open for %s", unit, writing ? "WRITE" : "READ");
    return 0;
}

/* Case-insensitive match of a counted, possibly blank-padded Fortran
 * string against a keyword. */
static int fio_str_is(const char *s, int len, const char *kw) {
    int i;
    for (i = 0; i < len && kw[i]; i++) {
        int c = s[i];
        if (c >= 'a' && c <= 'z') c = c - 'a' + 'A';
        if (c != kw[i]) return 0;
    }
    if (kw[i]) return 0;
    for (; i < len; i++) if (s[i] != ' ') return 0;
    return 1;
}

/* The output line has a cursor (fio_col) distinct from its length:
 * X and T editing move the cursor, characters are written at it
 * (overwriting, or extending the line with blanks when the cursor is
 * past the end), so `T1` after text overprints and trailing X emits no
 * blanks -- both as gfortran does. */
static int fio_col;
static int fio_noadv;            /* this statement is non-advancing (f77_io_adv) */
static int fio_open_rec;         /* the record being flushed stays open: no end of record */
static void fio_putc(int c) {
    if (fio_col >= fio_linecap - 1) fio_room(&fio_line, &fio_linecap, fio_line0, fio_col + 2);
    while (fio_len < fio_col) fio_line[fio_len++] = ' ';
    fio_line[fio_col] = (char)c;
    fio_col++;
    if (fio_col > fio_len) fio_len = fio_col;
}

static void fio_puts(const char *s) {
    while (*s) fio_putc(*s++);
}

static int fio_unit;             /* unit of the statement in progress */

static void fio_flush_line(void) {
    FILE *f = fio_out ? fio_out : stdout;
    fio_line[fio_len] = 0;
    fio_col = 0;
    if (fio_ibuf) {
        int i;
        if (fio_irec >= fio_inrec) {
            fio_die(2, "WRITE past the end of an internal file");
        }
        if (fio_len > fio_ilen) {
            fio_die(2, "record longer than the internal file (%d > %d)", fio_len, fio_ilen);
        }
        memcpy(fio_ibuf + fio_irec * fio_ilen, fio_line, (size_t)fio_len);
        for (i = fio_len; i < fio_ilen; i++) fio_ibuf[fio_irec * fio_ilen + i] = ' ';
        fio_irec++;
        fio_len = 0;
        return;
    }
    if (fio_unit > 0 && fio_unit < FIO_MAXUNIT && fio_udirect[fio_unit]) {
        int recl = fio_urecl[fio_unit];
        int i;
        if (fio_len > recl) {
            fio_die(2, "record longer than RECL (%d > %d)", fio_len, recl);
        }
        fwrite(fio_line, 1, (size_t)fio_len, f);
        for (i = fio_len; i < recl; i++) fputc(' ', f);
        fio_len = 0;
        return;
    }
    /* All fio_len bytes: a CHARACTER item may hold CHAR(0), which
     * fputs took for the end of the record and dropped the rest. */
    fwrite(fio_line, 1, (size_t)fio_len, f);
    if (fio_open_rec) fio_open_rec = 0;    /* a non-advancing WRITE's record left open */
    else fputc('\n', f);
    fio_len = 0;
    if (fio_unit > 0 && fio_unit < FIO_MAXUNIT && fio_unit != 5 && fio_unit != 6)
        fio_uend[fio_unit] = ftell(f);
}

/* SP: a positive number gets a leading plus. */
static void fio_plus(char *buf) {
    if (!fio_sp) return;
    if (buf[0] == '-' || buf[0] == '+' || buf[0] == 0) return;
    memmove(buf + 1, buf, strlen(buf) + 1);
    buf[0] = '+';
}

static int fio_isdigit(int c) { return c >= '0' && c <= '9'; }

/* A numeric field one column too wide whose first character is the
 * optional zero before the decimal point drops that zero (F77
 * 13.5.9.2: the zero is optional, and gfortran omits it exactly then). */
static void fio_drop_zero(char *buf, int w) {
    int n = (int)strlen(buf);
    if (w < 0 || (w > 0 && n != w + 1)) return;     /* F0.d: the smallest field, so never the zero */
    /* the zero is optional only beside another digit: F1.0 of 0.01 is
     * "*", not "." */
    if (!fio_isdigit(buf[n - 1])) return;
    if (buf[0] == '0' && buf[1] == '.') memmove(buf, buf + 1, (size_t)n);
    else if ((buf[0] == '-' || buf[0] == '+') && buf[1] == '0' && buf[2] == '.') memmove(buf + 1, buf + 2, (size_t)(n - 1));
}

/* nX moves on and writes nothing: what a T went back over stays. */
static void fio_pad(int n) { if (n > 0) fio_col += n; }
/* Blanks that are part of a field are written -- a field's leading
 * blanks, G editing's trailer: (A,T1,A,I2) left the old record's
 * character where I2's blank belonged. */
static void fio_blanks(int n) { while (n-- > 0) fio_putc(' '); }

/* Right-justify `s` in a field of `w`; a field too narrow is filled
 * with asterisks, which is what Fortran does rather than overflowing. */
static void fio_field(const char *s, int w) {
    int n = (int)strlen(s);
    if (w <= 0) { fio_puts(s); return; }
    if (n > w) { while (w-- > 0) fio_putc('*'); return; }
    fio_blanks(w - n);
    fio_puts(s);
}

/* Fetch the next input record.  Returns 1 at end of file.  A record
 * shorter than the fields read from it behaves as if blank-padded,
 * which fio_field_in provides by supplying blanks past fio_rlen. */
/* Non-advancing I/O (F90 9.2.1.3.1): f77_io_adv, called before a READ or
 * WRITE begins, makes it non-advancing.  A WRITE's record is left open:
 * its characters go out with no end of record.  A READ's record stays
 * the unit's, its position with it, for the next READ (fio_pend*); one
 * that runs past the record's end has the end-of-record condition
 * (fio_eor: the item padded with blanks, the statement's other items
 * left), and SIZE= counts the characters its data edits took. */
static int fio_eor;
static int fio_size;
static int *fio_sizep;
static int fio_pend[FIO_MAXUNIT];
static char *fio_psave[FIO_MAXUNIT];
static int fio_plen[FIO_MAXUNIT], fio_ppos[FIO_MAXUNIT];
static int fio_pslot(int unit) { return unit > 0 && unit < FIO_MAXUNIT ? unit : 0; }
void f77_io_adv(const char *a, int alen, int *sizep) {
    int i = 0, j;
    while (i < alen && a[i] == ' ') i++;
    j = alen;
    while (j > i && a[j - 1] == ' ') j--;
    if (j - i == 2 && toupper((unsigned char)a[i]) == 'N' && toupper((unsigned char)a[i + 1]) == 'O') fio_noadv = 1;
    else if (j - i == 3 && toupper((unsigned char)a[i]) == 'Y' && toupper((unsigned char)a[i + 1]) == 'E' &&
             toupper((unsigned char)a[i + 2]) == 'S') fio_noadv = 0;
    else fio_noadv = -1;                 /* an error, when the statement begins */
    fio_sizep = sizep;
    fio_eor = 0;
    fio_size = 0;
}
/* A READ's data edit takes w columns: what SIZE= counts, and whether
 * the record ends first (non-advancing). */
static void fio_adv_take(int w) {
    int avail;
    if (!fio_noadv || !fio_reading) return;
    avail = fio_rlen - fio_rpos;
    if (avail < 0) avail = 0;
    fio_size += w < avail ? w : avail;
    if (w > avail) fio_eor = 1;
}
/* After a READ: 1 when it had the end-of-record condition. */
int f77_io_eor(void) { int r = fio_eor; fio_eor = 0; return r; }

static int fio_getrec(void) {
    if (fio_ibuf) {
        if (fio_irec >= fio_inrec) return 1;
        fio_room(&fio_rec, &fio_reccap, fio_rec0, fio_ilen + 1);
        memcpy(fio_rec, fio_ibuf + fio_irec * fio_ilen, (size_t)fio_ilen);
        fio_rlen = fio_ilen;
        fio_rpos = 0;
        fio_irec++;
        return 0;
    }
    if (fio_unit > 0 && fio_unit < FIO_MAXUNIT && fio_uend[fio_unit] >= 0 &&
        fio_in && ftell(fio_in) >= fio_uend[fio_unit]) { fio_uaeof[fio_unit] = 1; return 1; }
    if (fio_unit > 0 && fio_unit < FIO_MAXUNIT && fio_udirect[fio_unit]) {
        int recl = fio_urecl[fio_unit];
        size_t n;
        fio_room(&fio_rec, &fio_reccap, fio_rec0, recl + 1);
        n = fread(fio_rec, 1, (size_t)recl, fio_in);
        if (n == 0) return 1;
        fio_rlen = (int)n;
        fio_rpos = 0;
        return 0;
    }
    /* fgets, counted: a record may hold CHAR(0), where strlen stopped. */
    {
        FILE *in = fio_in ? fio_in : stdin;
        int c = 0, n = 0;
        while ((c = getc(in)) != EOF) {
            if (n >= fio_reccap - 1) fio_room(&fio_rec, &fio_reccap, fio_rec0, n + 2);
            fio_rec[n++] = (char)c;
            if (c == '\n') break;
        }
        if (n == 0) {
            if (fio_unit > 0 && fio_unit < FIO_MAXUNIT) fio_uaeof[fio_unit] = 1;
            return 1;
        }
        fio_rec[n] = '\0';
        fio_rlen = n;
    }
    while (fio_rlen > 0 &&
           (fio_rec[fio_rlen - 1] == '\n' || fio_rec[fio_rlen - 1] == '\r'))
        fio_rlen--;
    fio_rpos = 0;
    return 0;
}

static void fio_next_record(void) {
    if (fio_getrec()) {
        fio_die(1, "end of file on READ");
    }
}

static int fio_number(void) {
    int v = 0;
    while (fio_isdigit(fio_fmt[fio_pos]))
        v = v * 10 + (fio_fmt[fio_pos++] - '0');
    return v;
}

/* fort370: a format given at run time -- a CHARACTER variable, an
 * array, an expression -- is checked before it is used, as the compiler
 * checks the ones it can see (fort370 issues 24, 25).  Blanks are not
 * significant in a format outside its quoted strings and nH text (F77
 * 13.1.2, 3.1.6): VS FORTRAN takes ( 3I 2), and a format built with
 * WRITE (FMT, '(''('',I2,''I'',I2,'')'')') has them.  fio_fmt_prep
 * copies the format to fio_fbuf without them, up to its closing ),
 * a "string" made an 'string'; fio_fmt_check then refuses what is
 * certainly wrong.  A malformed format used to be read some other way:
 * (HI,MOM) skipped the M, O and M and reverted with no data descriptor,
 * one empty record per pass, 150,000 records. */
static char fio_fbuf[FIO_MAXFMT];
static const char *fio_fmt_why;          /* why the format was refused */
static int   fio_since_data;             /* a data descriptor since the last reversion */
static int   fio_ftext;                  /* fio_fbuf's end of the last nH or quoted text */

/* Digits here are a width, not a count: the last character copied
 * takes one (Iw, Tc, TLc, Fw.d, Ew.dEe), and BZ's Z does not. */
static int fio_fmt_width_next(int j) {
    int c, b;
    if (j == 0 || j == fio_ftext) return 0;
    c = toupper((unsigned char)fio_fbuf[j - 1]);
    b = j >= 2 ? toupper((unsigned char)fio_fbuf[j - 2]) : 0;
    if (c == 'Z') return b != 'B';
    return c == 'B' || c == 'I' || c == 'F' || c == 'E' || c == 'D' || c == 'G' ||
           c == 'L' || c == 'A' || c == 'O' || c == 'T' || c == 'R' || c == '.';
}

/* A byte of a format: fmtlen >= 0 is a CHARACTER of that length (no
 * terminator); fmtlen < 0 is a C string. */
static int fio_fmt_ch(const char *fmt, int fmtlen, int i) {
    if (fmtlen >= 0) {
        if (i < 0 || i >= fmtlen) return 0;
        return (unsigned char)fmt[i];
    }
    return (unsigned char)fmt[i];
}

static int fio_fmt_prep(const char *fmt, int fmtlen) {
    int i, j, depth, q, n;
    i = 0;
    j = 0;
    depth = 0;
    fio_ftext = -1;
    while (fio_fmt_ch(fmt, fmtlen, i) == ' ') i++;
    if (fio_fmt_ch(fmt, fmtlen, i) != '(') { fio_fmt_why = "a format begins with ("; return -1; }
    for (;;) {
        int c = fio_fmt_ch(fmt, fmtlen, i);
        if (j >= FIO_MAXFMT - 2) { fio_fmt_why = "the format is too long, or ends without its )"; return -1; }
        if (c == 0) { fio_fmt_why = "the format ends without its )"; return -1; }
        if (c == ' ') { i++; continue; }
        if (c == '\'' || c == '"') {
            q = c;
            fio_fbuf[j++] = '\'';
            i++;
            for (;;) {
                c = fio_fmt_ch(fmt, fmtlen, i);
                if (c == 0 || j >= FIO_MAXFMT - 3) { fio_fmt_why = "a quoted string runs past the end of the format"; return -1; }
                if (c == q) {
                    if (fio_fmt_ch(fmt, fmtlen, i + 1) != q) { i++; break; }
                    i++;                             /* '' or "" stands for one */
                }
                if (fio_fmt_ch(fmt, fmtlen, i) == '\'') fio_fbuf[j++] = '\'';
                fio_fbuf[j++] = (char)fio_fmt_ch(fmt, fmtlen, i);
                i++;
            }
            fio_fbuf[j++] = '\'';
            fio_ftext = j;
            continue;
        }
        if (fio_isdigit(c) && !fio_fmt_width_next(j)) {
            /* a count: nH takes the n characters after it as they are */
            n = 0;
            while (fio_isdigit(fio_fmt_ch(fmt, fmtlen, i)) || fio_fmt_ch(fmt, fmtlen, i) == ' ') {
                if (fio_fmt_ch(fmt, fmtlen, i) != ' ') {
                    if (j >= FIO_MAXFMT - 2) { fio_fmt_why = "the format is too long"; return -1; }
                    n = n * 10 + (fio_fmt_ch(fmt, fmtlen, i) - '0');
                    fio_fbuf[j++] = (char)fio_fmt_ch(fmt, fmtlen, i);
                }
                i++;
            }
            if (fio_fmt_ch(fmt, fmtlen, i) == 'H' || fio_fmt_ch(fmt, fmtlen, i) == 'h') {
                if (n == 0) { fio_fmt_why = "0H is no Hollerith string"; return -1; }
                if (j + n >= FIO_MAXFMT - 2) { fio_fmt_why = "the format is too long"; return -1; }
                fio_fbuf[j++] = (char)fio_fmt_ch(fmt, fmtlen, i);
                i++;
                while (n-- > 0) {
                    if (fio_fmt_ch(fmt, fmtlen, i) == 0) { fio_fmt_why = "nH wants more characters than the format has"; return -1; }
                    fio_fbuf[j++] = (char)fio_fmt_ch(fmt, fmtlen, i);
                    i++;
                }
                fio_ftext = j;
            }
            continue;
        }
        fio_fbuf[j++] = (char)c;
        i++;
        if (c == '(' && ++depth > FIO_MAXGROUP) { fio_fmt_why = "groups nested more than 63 deep"; return -1; }
        if (c == ')' && --depth == 0) break;  /* what follows is ignored (F77 13.1.1) */
    }
    fio_fbuf[j] = 0;
    return 0;
}

static int fio_fmt_digits(const char *s, int *i) {
    int v = 0;
    if (!fio_isdigit(s[*i])) return -1;
    while (fio_isdigit(s[*i])) { v = v * 10 + (s[*i] - '0'); *i = *i + 1; }
    return v;
}

/* The compiler's f77_check_format, on fio_fbuf: no blanks, an nH's
 * count known good, one ) at the end. */
static int fio_fmt_check(void) {
    const char *s = fio_fbuf;
    static char why[64];
    int i = 1, c, cnt;
    for (;;) {
        c = s[i];
        if (c == 0) return 0;
        if (c == ',' || c == '/' || c == ':' || c == '(' || c == ')') { i++; continue; }
        if (c == '\'') {
            i++;
            for (;;) {
                if (s[i] == '\'') { if (s[i + 1] == '\'') { i += 2; continue; } i++; break; }
                i++;
            }
            continue;
        }
        cnt = -1;
        if (c == '+' || c == '-') {
            i++;
            cnt = fio_fmt_digits(s, &i);
            if (cnt < 0 || toupper((unsigned char)s[i]) != 'P') { fio_fmt_why = "a sign belongs to a scale factor, nP"; return -1; }
        } else if (fio_isdigit(c)) {
            cnt = fio_fmt_digits(s, &i);
        }
        c = toupper((unsigned char)s[i]);
        if (c == 'H') {
            if (cnt < 0) { fio_fmt_why = "H needs its count, nH"; return -1; }
            i = i + 1 + cnt;                 /* fio_fmt_prep counted it */
            continue;
        }
        if (cnt == 0 && c != 'P') { fio_fmt_why = "a repeat count of zero"; return -1; }
        if (cnt >= 0 && (c == '(' || c == '/')) { i++; continue; }      /* 2/ is // (F90 10.6.2) */
        if (c == 'X' || (cnt >= 0 && c == 'P')) { i++; continue; }
        if (c == 'T') {
            i++;
            c = toupper((unsigned char)s[i]);
            if (c == 'L' || c == 'R') i++;
            if (fio_fmt_digits(s, &i) <= 0) { fio_fmt_why = "T, TL and TR take a column"; return -1; }
            continue;
        }
        if (c == 'S') {
            i++;
            c = toupper((unsigned char)s[i]);
            if (c == 'P' || c == 'S') i++;
            continue;
        }
        if (c == 'B' && (toupper((unsigned char)s[i + 1]) == 'N' || toupper((unsigned char)s[i + 1]) == 'Z')) { i += 2; continue; }
        if (c == 'A' || c == 'Z' || c == 'O' || c == 'B') {    /* Bw.m Ow.m Zw.m (F90), A[w] */
            i++;
            (void)fio_fmt_digits(s, &i);
            if (c != 'A' && s[i] == '.') { i++; (void)fio_fmt_digits(s, &i); }
            continue;
        }
        if (c == 'I' || c == 'F' || c == 'E' || c == 'D' || c == 'G' || c == 'L') {
            int w;
            i++;
            if (c == 'E' && (toupper((unsigned char)s[i]) == 'S' || toupper((unsigned char)s[i]) == 'N')) i++;   /* ES, EN (F90) */
            w = fio_fmt_digits(s, &i);
            if (w < 0) {
                sprintf(why, "%c needs a width", c);
                fio_fmt_why = why;
                return -1;
            }
            if (s[i] == '.') {
                i++;
                cnt = fio_fmt_digits(s, &i);
                if (cnt < 0) { fio_fmt_why = "a . needs digits after it"; return -1; }
                if (c == 'I' && w > 0 && cnt > w) { fio_fmt_why = "Iw.m needs m no more than w"; return -1; }
            }
            if ((c == 'E' || c == 'G' || c == 'D') && toupper((unsigned char)s[i]) == 'E') {
                i++;
                if (fio_fmt_digits(s, &i) < 0) { fio_fmt_why = "Ee needs its digits"; return -1; }
            }
            continue;
        }
        if (cnt >= 0) {
            fio_fmt_why = c == ')' || c == ',' || c == '/' || c == ':' ? "a count with no descriptor after it"
                                                : "a count before something that is no edit descriptor";
            return -1;
        }
        sprintf(why, "%c is no edit descriptor", s[i]);
        fio_fmt_why = why;
        return -1;
    }
}

/* The format as it was given, for the message: up to its ) or 80
 * characters. */
static void fio_fmt_fail(const char *fmt, int fmtlen) {
    int n = 0, depth = 0, c;
    while ((c = fio_fmt_ch(fmt, fmtlen, n)) != 0 && n < 80) {
        if (c == '(') depth++;
        if (c == ')' && --depth == 0) { n++; break; }
        n++;
    }
    fio_die(2, "FORMAT: %s\n  in: %.*s", fio_fmt_why, n, fmt);
}

/* 0, fio_fmt the checked format; -1 refused, the message written. */
static int fio_fmt_use(const char *fmt, int fmtlen) {
    if (fmt != fio_fbuf) {
        if (fio_fmt_prep(fmt, fmtlen) < 0 || fio_fmt_check() < 0) { fio_fmt_fail(fmt, fmtlen); return -1; }
    }
    fio_fmt = fio_fbuf;
    return 0;
}

/* Items remain and the format is at its end: it is used again from
 * the reversion point (F77 13.3) -- unless it has had no data
 * descriptor since it last was, when it would make empty records for
 * ever.  F77 forbids it; VS FORTRAN stops the program too. */
static void fio_no_data(void) {
    if (!fio_since_data) {
        fio_flush_line();
        fio_die(2, "FORMAT: no data edit descriptor for the items left");
    }
    fio_since_data = 0;
}

/* Walk the format, emitting literal items, until a DATA descriptor is
 * reached.  Returns its letter, or 0 if the format ran out with no data
 * descriptor left (which ends the record). */
static int fio_next_desc(void) {
    int c;
    int n;
    int item_start;
    int nneg;
    int guard = 0;

    for (;;) {
        if (++guard > 100000) return 0;          /* malformed format */
        c = fio_fmt[fio_pos];

        if (c == 0) {
            /* End of format.  If items remain, revert to the last
             * top-level group; otherwise the record is done.  On input,
             * a new record is taken where output would start a new
             * line. */
            if (fio_gdepth > 0) { fio_gdepth = 0; }
            if (fio_draining || fio_revert < 0) return 0;
            fio_no_data();
            fio_pos = fio_revert;
            if (fio_fmt[fio_pos] == 0) return 0;
            if (fio_reading) fio_next_record();
            else fio_flush_line();
            continue;
        }
        if (c == ' ' || c == ',') { fio_pos++; continue; }

        if (c == 'S' || c == 's') {
            /* S, SP, SS: optional plus sign control, sticky (13.5.6) */
            fio_pos++;
            if (fio_fmt[fio_pos] == 'P' || fio_fmt[fio_pos] == 'p') { fio_sp = 1; fio_pos++; }
            else if (fio_fmt[fio_pos] == 'S' || fio_fmt[fio_pos] == 's') { fio_sp = 0; fio_pos++; }
            else fio_sp = 0;
            continue;
        }
        if (c == ':') {
            /* colon editing: ends format control when no items remain */
            fio_pos++;
            if (fio_draining) return 0;
            continue;
        }
        if ((c == 'B' || c == 'b') &&
            (fio_fmt[fio_pos + 1] == 'N' || fio_fmt[fio_pos + 1] == 'n' ||
             fio_fmt[fio_pos + 1] == 'Z' || fio_fmt[fio_pos + 1] == 'z')) {
            /* BN / BZ: blank interpretation on input, sticky for the
             * rest of the statement (13.5.8). */
            fio_bz = (fio_fmt[fio_pos + 1] == 'Z' || fio_fmt[fio_pos + 1] == 'z');
            fio_pos += 2;
            continue;
        }

        if (c == '/') {
            fio_pos++;
            if (fio_reading) fio_next_record();
            else fio_flush_line();
            continue;
        }

        if (c == '\'') {
            if (fio_reading) fio_die(2, "READ: a quoted string in a format is for output");
            fio_pos++;
            while (fio_fmt[fio_pos]) {
                if (fio_fmt[fio_pos] == '\'') {
                    if (fio_fmt[fio_pos + 1] == '\'') {
                        if (!fio_reading) fio_putc('\'');
                        fio_pos += 2;
                        continue;
                    }
                    fio_pos++;
                    break;
                }
                if (!fio_reading) fio_putc(fio_fmt[fio_pos]);
                fio_pos++;
            }
            continue;
        }

        if (c == ')') {
            if (fio_gdepth == 0) {
                /* The outer close: the end of the format.  A format in
                 * a CHARACTER entity has no terminator after it, so
                 * this, not the NUL, is what ends it. */
                if (fio_draining || fio_revert < 0) return 0;
                fio_no_data();
                fio_pos = fio_revert;
                if (fio_fmt[fio_pos] == 0) return 0;
                if (fio_reading) fio_next_record();
                else fio_flush_line();
                continue;
            }
            fio_pos++;
            fio_gdepth--;
            if (--fio_gcount[fio_gdepth] > 0) {
                fio_pos = fio_gstart[fio_gdepth];
                fio_gdepth++;
            }
            continue;
        }

        item_start = fio_pos;
        nneg = 0;
        if (c == '-' && fio_isdigit(fio_fmt[fio_pos + 1])) { fio_pos++; nneg = 1; c = fio_fmt[fio_pos]; }
        n = fio_isdigit(c) ? fio_number() : 1;
        c = fio_fmt[fio_pos];

        if (c == '(') {
            fio_pos++;
            if (fio_gdepth < FIO_MAXGROUP) {
                fio_gstart[fio_gdepth] = fio_pos;
                fio_gcount[fio_gdepth] = n;
                fio_gdepth++;
                /* Reversion restarts at the last TOP-LEVEL group
                 * INCLUDING its repeat count, so remember where the
                 * count began -- not where the paren is.  Pointing at
                 * the paren silently drops the count, so `2(I2,'-')'
                 * printed one pair per record after reversion instead
                 * of two. */
                if (fio_gdepth == 1) fio_revert = item_start;
            }
            continue;
        }
        if (c == '/') {                           /* r/ */
            fio_pos++;
            while (n-- > 0) if (fio_reading) fio_next_record(); else fio_flush_line();
            continue;
        }
        if (c == 'X' || c == 'x') {
            fio_pos++;
            if (fio_reading) fio_rpos += n;   /* skip columns */
            else fio_pad(n);
            continue;
        }
        if (c == 'T' || c == 't') {
            /* Tn: to column n; TLn / TRn: n columns left / right */
            int dir = 0;
            fio_pos++;
            if (fio_fmt[fio_pos] == 'L' || fio_fmt[fio_pos] == 'l') { dir = -1; fio_pos++; }
            else if (fio_fmt[fio_pos] == 'R' || fio_fmt[fio_pos] == 'r') { dir = 1; fio_pos++; }
            n = fio_isdigit(fio_fmt[fio_pos]) ? fio_number() : 1;
            if (fio_reading) {
                if (dir == 0) fio_rpos = n - 1;
                else fio_rpos += dir * n;
                if (fio_rpos < 0) fio_rpos = 0;
            } else {
                if (dir == 0) fio_col = n - 1;
                else fio_col += dir * n;
                if (fio_col < 0) fio_col = 0;
            }
            continue;
        }
        if (c == 'H' || c == 'h') {
            fio_pos++;
            while (n-- > 0 && fio_fmt[fio_pos]) {
                if (!fio_reading) fio_putc(fio_fmt[fio_pos]);
                fio_pos++;
            }
            continue;
        }
        if (c == 'P' || c == 'p') { fio_pos++; fio_scale = nneg ? -n : n; continue; }   /* kP: sticky until the next P (13.5.9) */

        /* Data descriptors */
        if (c=='I'||c=='i'||c=='F'||c=='f'||c=='E'||c=='e'||
            c=='D'||c=='d'||c=='G'||c=='g'||c=='A'||c=='a'||
            c=='L'||c=='l'||c=='B'||c=='b'||c=='O'||c=='o'||c=='Z'||c=='z') {
            int esn = 0;
            fio_pos++;
            if ((c == 'E' || c == 'e') && (toupper((unsigned char)fio_fmt[fio_pos]) == 'S' ||
                                           toupper((unsigned char)fio_fmt[fio_pos]) == 'N')) {
                esn = toupper((unsigned char)fio_fmt[fio_pos]);        /* ES, EN (F90) */
                fio_pos++;
            }
            fio_w = fio_isdigit(fio_fmt[fio_pos]) ? fio_number() : 0;
            fio_d = 0;
            fio_dgiven = 0;
            if (fio_fmt[fio_pos] == '.') { fio_pos++; fio_d = fio_number(); fio_dgiven = 1; }
            /* Ew.dEe -- e digits in the exponent */
            fio_e = 0;
            if (fio_fmt[fio_pos] == 'E' || fio_fmt[fio_pos] == 'e') {
                int save = fio_pos;
                fio_pos++;
                if (fio_isdigit(fio_fmt[fio_pos])) fio_e = fio_number();
                else fio_pos = save;
            }
            if (fio_reading && fio_w == 0 && c != 'A' && c != 'a')
                fio_die(2, "FORMAT: a width of 0 is for output");
            fio_rep = n;
            fio_desc = esn ? FIO_ESN + esn : toupper((unsigned char)c);
            fio_since_data = 1;
            return fio_desc;
        }

        fio_pos++;   /* unknown descriptor: skip it rather than hang */
    }
}

/* Obtain the descriptor for the next item, honouring repeat counts. */
static int fio_want(void) {
    if (fio_eor) return 0;                 /* the record ended: the READ's other items are left */
    if (fio_desc && fio_rep > 0) return fio_desc;
    fio_desc = 0;
    return fio_next_desc();
}

/* Item and descriptor do not go together (F95 10.5): the types' names
 * as a programmer says them.  1.5 under I3 was written as 1. */
static void fio_no_match(const char *type, int d) {
    static const char *esn[2] = { "EN", "ES" };
    char c[2];
    c[0] = (char)d; c[1] = 0;
    fio_die(2, "%s: %s editing is not for %s item", fio_reading ? "READ" : "WRITE",
            d >= FIO_ESN ? esn[d == FIO_ESN + 'S'] : c, type);
}

static void fio_consumed(void) {
    if (fio_rep > 0) fio_rep--;
    if (fio_rep == 0) fio_desc = 0;
}

/* Fortran's E output is NOT C's.  C's %E gives `d.dddddd E-07`; the
 * Fortran E descriptor normalises the mantissa to less than one, giving
 * `0.dddddddE-06` -- same value, mantissa shifted one place right and
 * the exponent incremented.  Getting this wrong is invisible on small
 * examples and wrong on every real numeric report, so it is done by
 * rewriting C's output rather than by trying to coax printf into it.
 *
 * `letter` is the exponent letter to emit (E or D).
 */
/* The exponent of an E-family field, at q: Ew.dEe gives e digits after
 * the letter and sign; without e, two digits with the letter up to |exp|
 * 99, three digits and no letter up to 999 (13.5.9.2.2).  An exponent that
 * needs more digits than its field is written in full, which makes the
 * item too wide and the field asterisks.  Returns past it. */
static int fio_eover;
static char *fio_exp_out(char *q, int expv, int letter) {
    int sign = expv < 0 ? '-' : '+';
    int digits;
    char dbuf[16];
    int nd = 0;
    int i2;
    if (expv < 0) expv = -expv;
    digits = fio_e > 0 ? fio_e : (expv <= 99 ? 2 : 3);
    if (fio_e == 0 && expv > 99 && expv <= 999) { /* no letter */ }
    else *q++ = (char)letter;
    *q++ = (char)sign;
    do { dbuf[nd++] = (char)('0' + expv % 10); expv /= 10; } while (expv > 0 && nd < 15);
    while (nd < digits && nd < 15) dbuf[nd++] = '0';
    /* more digits than Ew.dEe gave: the field is asterisks however wide it is */
    if (fio_e > 0 && nd > fio_e) fio_eover = 1;
    for (i2 = nd - 1; i2 >= 0; i2--) *q++ = dbuf[i2];
    return q;
}

/* ESw.d and ENw.d (Fortran 90): ES one nonzero digit before the point and d
 * after; EN an exponent that is a multiple of 3 and one to three digits
 * before the point, d after.  The scale factor does not apply to either. */
static int fio_floor3(int e) { return e >= 0 ? (e / 3) * 3 : -(((-e) + 2) / 3) * 3; }

static void fio_esn(char *out, int outsz, double v, int d, int eng) {
    char tmp[FIO_MAXLINE];
    char cf[16];
    char dig[FIO_MAXLINE];
    char *p;
    char *q;
    int n;
    int i;
    int e;
    int e0;
    int lead;
    int neg;
    if (d < 0) d = 0;
    if (d > 500) d = 500;
    /* the exponent at full precision decides EN's digits ahead of the point */
    snprintf(tmp, sizeof tmp, "%.17E", v);
    p = strchr(tmp, 'E');
    e0 = (p && v != 0.0) ? (int)strtol(p + 1, 0, 10) : 0;
    lead = eng ? e0 - fio_floor3(e0) + 1 : 1;
    snprintf(cf, sizeof cf, "%%.%dE", lead + d - 1);
    snprintf(tmp, sizeof tmp, cf, v);
    p = tmp;
    neg = 0;
    if (*p == '-') { neg = 1; p++; }
    n = 0;
    for (i = 0; p[i] && p[i] != 'E'; i++) if (p[i] != '.' && n < (int)sizeof dig - 1) dig[n++] = p[i];
    e = p[i] == 'E' ? (int)strtol(p + i + 1, 0, 10) : 0;
    if (v == 0.0) e = 0;
    if (eng) {
        if (e != e0) {
            /* rounding carried to a power of ten: its digits are 1 and
             * zeros, so the new group's lead digits are only padding */
            lead = e - fio_floor3(e) + 1;
            while (n < lead + d && n < (int)sizeof dig - 1) dig[n++] = '0';
            if (n > lead + d) n = lead + d;     /* and no more of them: 999.9999 in EN15.3 was 1.00000E+03 */
        }
        e = fio_floor3(e);
    }
    q = out;
    if (neg) *q++ = '-';
    for (i = 0; i < lead && i < n; i++) *q++ = dig[i];
    *q++ = '.';
    for (; i < n && (q - out) < outsz - 8; i++) *q++ = dig[i];
    q = fio_exp_out(q, e, 'E');
    *q = 0;
}

static void fio_efmt(char *out, int outsz, double v, int nd, int letter) {
    char tmp[FIO_MAXLINE];
    char dig[FIO_MAXLINE];             /* the significant digits, the point dropped */
    char cf[16];
    char *p;
    char *q;
    int expv;
    int neg;
    int i;
    int n;
    int k;
    int nsig;

    k = fio_scale;
    if (nd <= 0 && k <= 0) {
        /* Ew.0 has no digit to show unless a scale factor puts one
         * ahead of the point (1PE9.0 is 4.E-02); six were printed */
        fio_flush_line();
        fio_die(2, "FORMAT: E, D and G with no digits (d = 0) need a positive scale factor");
    }
    if (nd < 0) nd = 0;
    if (k <= -nd || k >= nd + 2) k = 0;             /* out of 13.5.9's range: no effect */
    nsig = k > 0 ? nd + 1 : nd + k;                 /* significant digits shown */
    if (nsig < 1) nsig = 1;
    snprintf(cf, sizeof cf, "%%.%dE", nsig - 1);
    snprintf(tmp, sizeof tmp, cf, v);

    p = tmp;
    neg = 0;
    if (*p == '-') { neg = 1; p++; }
    else if (*p == '+') p++;

    /* Collect the significant digits, dropping the decimal point. */
    n = 0;
    q = out;
    i = 0;
    while (p[i] && p[i] != 'E' && p[i] != 'e') {
        if (p[i] != '.' && n < (int)sizeof dig) { dig[n] = p[i]; n++; }
        i++;
    }
    expv = 0;
    if (p[i] == 'E' || p[i] == 'e') expv = (int)strtol(p + i + 1, 0, 10);
    expv = expv + 1;                  /* mantissa moved below one */

    if (v == 0.0) expv = 0;           /* exact zero: all its digits are zeros */

    q = out;
    if (neg) *q++ = '-';
    if (k > 0) {                                    /* k digits ahead of the point */
        for (i = 0; i < k && i < n; i++) *q++ = dig[i];
        *q++ = '.';
        for (; i < n && (q - out) < outsz - 8; i++) *q++ = dig[i];
    } else {
        *q++ = '0';
        *q++ = '.';
        for (i = k; i < 0 && (q - out) < outsz - 8; i++) *q++ = '0';   /* |k| leading zeros */
        for (i = 0; i < n && (q - out) < outsz - 8; i++) *q++ = dig[i];
    }
    if (v != 0.0) expv = expv - k;    /* zero's exponent is 0 whatever k: 1PE10.2 is 0.00E+00 */
    q = fio_exp_out(q, expv, letter);
    *q = 0;
}

/* List-directed REAL output, gfortran's layout: one separating blank,
 * then for REAL(4) a 16-column field (DOUBLE: 25) holding either an F
 * form with 9 (17) significant digits right-justified in the first 12
 * (20) columns followed by 4 (5) blanks, when 0.1 <= |v| < 10^9
 * (10^17) or v is zero, or an ES form d.ddddddddE+ee (3-digit
 * exponent for DOUBLE) right-justified in the whole field. */
/* The digits of a list-directed real, no blanks around them; returns 1
 * for the F form, which sits fblanks short of the field's right edge. */
static int fio_list_real_text(char *buf, int bufsz, double v, int dbl) {
    char cf[16];
    double a = v < 0 ? -v : v;
    int sig = dbl ? 17 : 9;
    double lim = dbl ? 1e17 : 1e9;
    char *e;
    if (v != v || v - v != 0.0) {
        /* gfortran's Infinity, -Infinity, NaN */
        strcpy(buf, v != v ? "NaN" : v < 0 ? "-Infinity" : "Infinity");
        return 0;
    }
    if (v == 0.0 || (a >= 0.1 && a < lim)) {
        int intd = 0;
        double t = a;
        while (t >= 1.0) { t /= 10.0; intd++; }
        if (intd == 0) intd = 1;                 /* the 0 before the point */
        snprintf(cf, sizeof cf, "%%.%df", sig - ((a < 1.0 && a != 0.0) ? 0 : intd));
        snprintf(buf, (size_t)bufsz, cf, v);
        if (a < 1.0 && a != 0.0 && strlen(buf) > (size_t)(sig + 2 + (v < 0))) buf[sig + 2 + (v < 0)] = 0;
        /* every digit before the point, %.0f: the point all the same,
         * 299790016. as gfortran has it (it was 299790016) */
        if (!strchr(buf, '.') && strlen(buf) + 1 < (size_t)bufsz) strcat(buf, ".");
        return 1;
    }
    snprintf(cf, sizeof cf, "%%.%dE", sig - 1);
    snprintf(buf, (size_t)bufsz, cf, v);
    e = strchr(buf, 'E');
    if (e && dbl) {
        /* three exponent digits */
        int n = (int)strlen(e + 2);
        if (n < 3) { memmove(e + 2 + (3 - n), e + 2, (size_t)n + 1); memset(e + 2, '0', (size_t)(3 - n)); }
    }
    return 0;
}

static void fio_list_out_real(double v, int dbl) {
    char buf[64];
    int width = dbl ? 25 : 16;
    int fblanks = dbl ? 5 : 4;
    fio_putc(' ');
    if (fio_list_real_text(buf, sizeof buf, v, dbl)) {
        fio_field(buf, width - fblanks);
        fio_blanks(fblanks);               /* part of the field: written */
    } else {
        fio_field(buf, width);
    }
    fio_first_item = 0;
    fio_prev_char = 0;
}

/* --- entry points called by compiled Fortran ------------------------ */

static void fio_init_units(void) {
    int i;
    if (fio_uend_init) return;
    for (i = 0; i < FIO_MAXUNIT; i++) fio_uend[i] = -1;
    fio_uend_init = 1;
}

static void fio_wr_setup(const char *fmt, int fmtlen);
/* REC= announced by the compiler just before the statement begins. */
void f77_set_rec(int rec) { fio_rec_next = rec; }

/* Position a direct-access unit at the record the statement names. */
static void fio_position(FILE *f, int unit) {
    int rec = fio_rec_next;
    fio_rec_next = 0;
    if (unit <= 0 || unit >= FIO_MAXUNIT || !fio_udirect[unit]) {
        if (rec) fio_die(2, "REC= on unit %d, which is not open for direct access", unit);
        return;
    }
    if (rec <= 0) {
        fio_die(2, "a direct-access unit needs REC=");
    }
    fseek(f, (long)(rec - 1) * fio_urecl[unit], SEEK_SET);
}

/* One I/O statement at a time.  F77 has no I/O inside I/O, and the
 * statement state below is one set: a function referenced in a PRINT
 * list that did an internal WRITE took it over, and the outer record was
 * lost without a word (fort370 issue 39, from MV410).  Every statement's
 * begin marks it busy and its end, which every statement reaches, clears
 * it.  (F2003 allows recursive I/O to an internal
 * unit, and gfortran does it; this follows F77.) */
static int fio_busy;
static int fio_rd_single;
static void fio_enter(void) {
    if (fio_busy) {
        fflush(stdout);
        f77_die("an I/O statement in a function referenced in another's I/O list");
    }
    fio_busy = 1;
    fio_init_units();
    fio_flags = fio_flags_next;
    fio_flags_next = 0;
    fio_stat = 0;
    fio_in_guard = 0;
}
/* The statement's end: its status, and the state as the next finds it. */
static int fio_over(void) {
    int st = fio_stat;
    fio_stat = 0;
    fio_flags = 0;
    fio_busy = 0;
    fio_reading = 0;
    fio_ibuf = 0;
    fio_noadv = 0;
    fio_open_rec = 0;
    fio_draining = 0;
    fio_sizep = 0;
    fio_rec_next = 0;
    fio_rd_single = 0;
    if (st) fio_len = fio_col = 0;
    return st;
}

/* A sequential WRITE makes its record the file's last (F77 12.9.5.2.3):
 * what the file held after it is gone.  Nothing is cut while the writing
 * goes on; the unit's next REWIND, BACKSPACE, ENDFILE or CLOSE cuts the
 * file where the writing stopped.  (It stayed: a file rewritten shorter
 * and reopened gave back the old records past the new ones.) */
/* ACTION= of the unit's OPEN holds (F90 9.3.4.8): a WRITE to a unit
 * opened for READ wrote, and a READ of one opened for WRITE read. */
static void fio_action(int unit, int writing) {
    if (unit <= 0 || unit >= FIO_MAXUNIT || !fio_ufile[unit]) return;
    if (fio_uaction[unit] == (writing ? 1 : 2)) {
        fio_die(2, "%s unit %d, opened with ACTION='%s'", writing ? "WRITE to" : "READ from", unit, writing ? "READ" : "WRITE");
    }
}
/* A unit opened formatted or not holds to it (F77 12.9.1). */
static void fio_form(int unit, int unf) {
    if (unit > 0 && unit < FIO_MAXUNIT && fio_ufile[unit] && fio_uform[unit] == (unf ? 1 : 2))
        fio_die(2, "%s I/O on unit %d, opened %s", unf ? "unformatted" : "formatted", unit, unf ? "FORMATTED" : "UNFORMATTED");
}
static void fio_wrote(int unit) {
    if (unit > 0 && unit < FIO_MAXUNIT && fio_ufile[unit] && !fio_udirect[unit]) fio_uwrote[unit] = 1;
}
static void fio_cut(int unit, FILE *f) {
    if (unit <= 0 || unit >= FIO_MAXUNIT || !fio_uwrote[unit]) return;
    fio_uwrote[unit] = 0;
    fflush(f);
    ftruncate(fileno(f), (int)ftell(f));
}
/* A program that ends leaves its files as CLOSE would (F77 12.10.1). */
static void fio_at_exit(void) {
    int i;
    for (i = 1; i < FIO_MAXUNIT; i++) if (fio_ufile[i]) fio_cut(i, fio_ufile[i]);
}
static void fio_exit_set(void) {
    static int done;
    if (!done) { done = 1; atexit(fio_at_exit); }
}

static void fio_xwr_begin(int unit, const char *fmt, int fmtlen) {
    fio_init_units();
    fio_ibuf = 0;
    fio_out = fio_resolve(unit, 1);
    fio_form(unit, 0);
    fio_unit = unit;
    if (unit > 0 && unit < FIO_MAXUNIT) { fio_uunf[unit] = 0; fio_uaeof[unit] = 0; }
    fio_action(unit, 1);
    fio_position(fio_out, unit);
    fio_wrote(unit);                     /* not before: a WRITE refused leaves the file */
    fio_wr_setup(fmt, fmtlen);
}

/* --- unformatted I/O ----------------------------------------------------
 *
 * Sequential records carry a 4-byte length before and after the data
 * (gfortran's layout, so files are interchangeable with the oracle);
 * direct-access records are RECL bytes.  Items are raw bytes. */
static void fio_xwu_begin(int unit) {
    fio_init_units();
    fio_out = fio_resolve(unit, 1);
    fio_form(unit, 1);
    fio_unit = unit;
    if (unit > 0 && unit < FIO_MAXUNIT) { fio_uunf[unit] = 1; fio_uaeof[unit] = 0; }   /* BACKSPACE needs to know */
    fio_action(unit, 1);
    fio_position(fio_out, unit);
    fio_wrote(unit);                     /* not before: a WRITE refused leaves the file */
    fio_ulen = 0;
}
static void fio_xwu(const void *p, int n) {
    if (n <= 0) return;
    fio_room(&fio_urec, &fio_ureccap, fio_urec0, fio_ulen + n);
    memcpy(fio_urec + fio_ulen, p, (size_t)n);
    fio_ulen += n;
}
static void fio_xwu_end(void) {
    FILE *f = fio_out ? fio_out : stdout;
    if (fio_unit > 0 && fio_unit < FIO_MAXUNIT && fio_udirect[fio_unit]) {
        int recl = fio_urecl[fio_unit];
        if (fio_ulen > recl) {
            fio_die(2, "unformatted record longer than RECL");
        }
        fwrite(fio_urec, 1, (size_t)fio_ulen, f);
        while (fio_ulen < recl) { fputc(0, f); fio_ulen++; }
        return;
    }
    {
        unsigned char lw[4];
        int n = fio_ulen;
        lw[0] = (unsigned char)n; lw[1] = (unsigned char)(n >> 8);
        lw[2] = (unsigned char)(n >> 16); lw[3] = (unsigned char)(n >> 24);
        fwrite(lw, 1, 4, f);
        fwrite(fio_urec, 1, (size_t)n, f);
        fwrite(lw, 1, 4, f);
        if (fio_unit > 0 && fio_unit < FIO_MAXUNIT) fio_uend[fio_unit] = ftell(f);
    }
}
static void fio_ru_begin(int unit) {
    FILE *f;
    fio_init_units();
    f = fio_resolve(unit, 0);
    fio_form(unit, 1);
    fio_action(unit, 0);
    if (unit > 0 && unit < FIO_MAXUNIT) fio_uwrote[unit] = 0;
    fio_in = f;
    fio_unit = unit;
    if (unit > 0 && unit < FIO_MAXUNIT) fio_uunf[unit] = 1;
    fio_position(f, unit);
    fio_upos = 0;
    if (unit > 0 && unit < FIO_MAXUNIT && fio_udirect[unit]) {
        size_t n;
        fio_room(&fio_urec, &fio_ureccap, fio_urec0, fio_urecl[unit]);
        n = fread(fio_urec, 1, (size_t)fio_urecl[unit], f);
        fio_ulen = (int)n;
        if (n == 0) {
            fio_die(2, "READ past the end of a direct-access file");
        }
        return;
    }
    if (fio_uend[unit] >= 0 && ftell(f) >= fio_uend[unit]) {
        fio_uaeof[unit] = 1;
        fio_die(1, "end of file on READ");
    }
    {
        unsigned char lw[4];
        int n;
        if (fread(lw, 1, 4, f) != 4) {
            fio_uaeof[unit] = 1;
            fio_die(1, "end of file on READ");
        }
        n = lw[0] | (lw[1] << 8) | (lw[2] << 16) | (lw[3] << 24);
        if (n < 0) {
            fio_die(2, "bad unformatted record");
        }
        fio_room(&fio_urec, &fio_ureccap, fio_urec0, n);
        fio_ulen = (int)fread(fio_urec, 1, (size_t)n, f);
        fread(lw, 1, 4, f);
    }
    return;
}
static void fio_xru(void *p, int n) {
    if (n <= 0) return;
    if (fio_upos + n > fio_ulen) {
        fio_die(2, "unformatted READ past the end of the record");
    }
    memcpy(p, fio_urec + fio_upos, (size_t)n);
    fio_upos += n;
}

/* BACKSPACE: back over the previous record.  Formatted: scan back to
 * the newline before it; unformatted: the trailing length word says
 * how far.  After ENDFILE the endfile record is what is backed over. */
static void fio_xbackspace(int unit) {
    FILE *f;
    long pos;
    fio_pend[fio_pslot(unit)] = 0;          /* a non-advancing READ's record given up */
    fio_init_units();
    if (unit <= 0 || unit >= FIO_MAXUNIT || unit == 5 || unit == 6) return;
    f = fio_resolve(unit, 1);
    fio_cut(unit, f);
    fflush(f);
    pos = ftell(f);
    if (fio_uaeof[unit]) { fio_uaeof[unit] = 0; return; }   /* back over the endfile record */
    if (pos <= 0) return;
    if (fio_uunf[unit]) {
        unsigned char lw[4];
        long n;
        fseek(f, pos - 4, SEEK_SET);
        if (fread(lw, 1, 4, f) != 4) { fseek(f, 0L, SEEK_SET); return; }
        n = lw[0] | (lw[1] << 8) | (lw[2] << 16) | ((long)lw[3] << 24);
        fseek(f, pos - 8 - n, SEEK_SET);
        return;
    }
    pos -= 1;                                   /* the newline ending the previous record */
    while (pos > 0) {
        int c;
        fseek(f, pos - 1, SEEK_SET);
        c = fgetc(f);
        if (c == '\n') break;
        pos -= 1;
    }
    fseek(f, pos, SEEK_SET);
}

/* WRITE into an internal file: the CHARACTER entity at buf, nrec
 * records of len bytes. */
static void fio_xwr_begin_int(char *buf, int len, int nrec, const char *fmt, int fmtlen) {
    fio_init_units();
    fio_out = stdout;
    fio_unit = -1;
    fio_ibuf = buf;
    fio_ilen = len;
    fio_inrec = nrec;
    fio_irec = 0;
    fio_wr_setup(fmt, fmtlen);
}

static void fio_wr_setup(const char *fmt, int fmtlen) {
    fio_reading = 0;
    fio_len = 0;
    fio_col = 0;
    fio_sp = 0;
    fio_gdepth = 0;
    fio_scale = 0;
    fio_rep = 0;
    fio_desc = 0;
    fio_first_item = 1;
    fio_prev_char = 0;
    if (fmt == 0) {
        fio_listed = 1;
        fio_fmt = "";
        fio_pos = 0;
        fio_revert = -1;
        return;
    }
    fio_listed = 0;
    if (fio_fmt_use(fmt, fmtlen) < 0) return;
    fio_pos = 0;
    fio_revert = -1;
    fio_since_data = 0;
    /* Skip the outer parenthesis; just inside it is the reversion
     * point.  (It was the parenthesis itself, so a reversion made the
     * whole format a group and its last ')' a group's end, not the
     * format's -- and where no NUL follows the format, as in a
     * CHARACTER entity, the next reversion read on into whatever did.
     * From fort370, 2026-10-16.) */
    while (fio_fmt[fio_pos] == ' ') fio_pos++;
    if (fio_fmt[fio_pos] == '(') { fio_pos++; fio_revert = fio_pos; }
}

/* fort370: A editing of a numeric item -- FORTRAN 66 and IBM keep text
 * in INTEGER and REAL variables (DATA D/1H5/), and A writes the item's
 * bytes as they lie in storage: Aw with w no larger than the item takes
 * its first w bytes, a larger w pads on the left, A alone is the item's
 * size.  fio_want() has been called and returned 'A'. */
static void fio_xrd_s(char *p, int len);
static void fio_hol_out(const void *item, int n) {
    const char *b = (const char *)item;
    int len = n;
    int i;
    if (fio_w > 0 && fio_w < len) len = fio_w;
    else if (fio_w > len) fio_blanks(fio_w - len);
    for (i = 0; i < len; i++) fio_putc(b[i]);
    fio_consumed();
}

/* A list-directed integer, in the width of its kind: 12 columns for a
 * fullword, 7 for a halfword -- gfortran's layout, like the rest. */
static void fio_list_int(int v, int w) {
    char buf[32];
    snprintf(buf, sizeof buf, "%*d", w, v);
    fio_puts(buf);
    fio_first_item = 0;
    fio_prev_char = 0;
}

/* u in digits of `bits` bits each, m of them at least. */
static void fio_base_text(char *buf, unsigned long long u, int bits, int m) {
    int nd = 1, k;
    while (nd * bits < 64 && (u >> (nd * bits)) != 0) nd++;
    if (nd < m) nd = m;
    if (nd > FIO_MAXLINE - 1) nd = FIO_MAXLINE - 1;
    for (k = 0; k < nd; k++)
        buf[nd - 1 - k] = k * bits < 64 ? "0123456789ABCDEF"[(u >> (k * bits)) & ((1u << bits) - 1)] : '0';
    buf[nd] = 0;
}

static void fio_xwr_i(int v) {
    char buf[FIO_MAXLINE];             /* I50.40 is a field: m digits overran 32 */
    int d;
    if (fio_listed) { fio_list_int(v, 12); return; }
    d = fio_want();
    if (d == 0) return;
    if (d == 'A') { fio_hol_out(&v, (int)sizeof v); return; }
    if (d == 'G') fio_d = 0;                   /* Gw.d is Iw here (F95 10.5.4.1.1) */
    else if (d != 'I' && d != 'L' && d != 'B' && d != 'O' && d != 'Z') fio_no_match("an INTEGER", d);
    if (d == 'L') {
        if (fio_w > 1) fio_blanks(fio_w - 1);
        fio_putc(v ? 'T' : 'F');
        fio_consumed();
        return;
    }
    if (d == 'B' || d == 'O' || d == 'Z') {
        /* Bw.m, Ow.m, Zw.m (13.5.9.1): the bits as an unsigned number in
         * base 2, 8 or 16, m digits at least; Bw.0 of zero blanks */
        fio_base_text(buf, (unsigned int)v, d == 'B' ? 1 : d == 'O' ? 3 : 4, fio_d);
        if (v == 0 && fio_d == 0 && fio_fmt[fio_pos - 1] == '0' && fio_fmt[fio_pos - 2] == '.') buf[0] = 0;
        fio_field(buf, fio_w);
        fio_consumed();
        return;
    }
    if (fio_d > 0) {
        /* Iw.m: at least m digits, zero-filled */
        char dig[32];
        int nd;
        unsigned int u = v < 0 ? (unsigned int)(-(long)v) : (unsigned int)v;
        snprintf(dig, sizeof dig, "%u", u);
        nd = (int)strlen(dig);
        snprintf(buf, sizeof buf, "%s%0*d%s", v < 0 ? "-" : "", nd < fio_d ? fio_d - nd : 0, 0, dig);
        if (nd >= fio_d) snprintf(buf, sizeof buf, "%s%s", v < 0 ? "-" : "", dig);
    } else if (d == 'I' && fio_fmt[fio_pos - 1] == '0' && fio_fmt[fio_pos - 2] == '.' && v == 0) {
        buf[0] = 0;                        /* Iw.0 of zero: blanks */
    } else {
        snprintf(buf, sizeof buf, "%d", v);
    }
    fio_plus(buf);
    fio_field(buf, fio_w);
    fio_consumed();
}

/* v times 10**k with d digits after the point: the point moved in v's own
 * digits, not v multiplied -- 2.675D0 under 3PF25.15 is
 * 2674.999999999999822, and the product had rounded to 2675. */
static void fio_fscaled(char *buf, int bufsz, double v, int k, int d) {
    char t[FIO_MAXLINE], *q = buf;
    int n, ip, i, keep = d + k;            /* digits of v after its point */
    if (keep >= 0) {
        snprintf(t, sizeof t, "%.*f", keep, fabs(v));
        ip = 0;
        while (fio_isdigit(t[ip])) ip++;
        if (t[ip] == '.') memmove(t + ip, t + ip + 1, strlen(t + ip + 1) + 1);
    } else {
        /* rounded above its units: to -keep digits before the point */
        int e10;
        snprintf(t, sizeof t, "%.17e", fabs(v));
        e10 = v == 0.0 ? 0 : atoi(strchr(t, 'e') + 1);
        if (v == 0.0 || e10 + keep < -1) strcpy(t, "0");
        else if (e10 + keep == -1) {
            /* less than one unit: over half of it is one */
            double half = 5.0;
            for (i = 0; i < e10; i++) half *= 10.0;
            strcpy(t, fabs(v) > half ? "1" : "0");
        } else {
            char *e;
            snprintf(t, sizeof t, "%.*e", e10 + keep, fabs(v));
            e = strchr(t, 'e');
            i = atoi(e + 1) > e10;                 /* 9.96 rounded to 10.0 */
            *e = 0;
            if (t[1] == '.') memmove(t + 1, t + 2, strlen(t + 2) + 1);
            if (i) strcat(t, "0");
        }
        ip = (int)strlen(t) + -keep;               /* where v's point would be */
    }
    n = (int)strlen(t);
    ip += k;                                       /* digits before the new point */
    if (v < 0 || (v == 0 && 1.0 / v < 0)) *q++ = '-';
    i = 0;
    while (i < ip - 1 && i < n && t[i] == '0') i++;
    if (ip <= 0) *q++ = '0';
    for (; i < ip; i++) if (q < buf + bufsz - 2) *q++ = i < n ? t[i] : '0';
    *q++ = '.';
    for (i = ip; i < ip + d; i++)
        if (q < buf + bufsz - 1) *q++ = i >= 0 && i < n ? t[i] : '0';
    *q = 0;
}

static void fio_xwr_d(double v) {
    char buf[FIO_MAXLINE];             /* E199.192 is a field too */
    char cf[16];
    int d;
    if (fio_listed) { fio_list_out_real(v, 1); return; }
    d = fio_want();
    if (d == 0) return;
    if (d == 'A') { fio_hol_out(&v, (int)sizeof v); return; }   /* DOUBLE PRECISION text, 8 bytes */
    if (d == 'I' || d == 'L') fio_no_match("a REAL", d);
    if (d == 'B' || d == 'O' || d == 'Z') {
        /* its bits, as FORTRAN H and gfortran write them; %g of the value
         * was what came out */
        unsigned long long u;
        if (fio_single) { float f = (float)v; unsigned int w4; memcpy(&w4, &f, 4); u = w4; }
        else memcpy(&u, &v, 8);
        fio_base_text(buf, u, d == 'B' ? 1 : d == 'O' ? 3 : 4, fio_d);
        fio_field(buf, fio_w);
        fio_consumed();
        return;
    }
    if ((v != v || v - v != 0.0)) {
        /* Infinity and NaN under F, E, D, G, ES, EN: libgfortran's text.
         * "Infinity" when 8 columns are left after the sign, else "Inf", the sign
         * before it (- always, + under SP); "NaN" unsigned; asterisks below
         * 3 columns or where the sign will not fit.  It was formatted as a
         * number: E12.3 gave 0.INFE+01 (LAPACK's SBAL suite). */
        int w = fio_w;
        if (v != v) strcpy(buf, "NaN");
        else {
            char sgn = v < 0 ? '-' : fio_sp ? '+' : 0;
            const char *t = w - (sgn ? 1 : 0) >= 8 ? "Infinity" : "Inf";
            if (sgn) { buf[0] = sgn; strcpy(buf + 1, t); } else strcpy(buf, t);
        }
        fio_field(buf, w);                 /* asterisks when it does not fit */
        fio_consumed();
        return;
    }
    if (d == 'F') {
        if (fio_scale) fio_fscaled(buf, sizeof buf, v, fio_scale, fio_d);
        else {
            snprintf(cf, sizeof cf, "%%.%df", fio_d);
            snprintf(buf, sizeof buf, cf, v);
            /* Fw.0 keeps the decimal point ("3."); C's %.0f drops it. */
            if (fio_d == 0) strcat(buf, ".");
        }
        fio_plus(buf);
        fio_drop_zero(buf, fio_w);
    } else if (d == 'G' && fio_w == 0 && !fio_dgiven) {
        /* G0: the number as list-directed output has it, and no blanks */
        if (!fio_list_real_text(buf, sizeof buf, v, !fio_single) && v == v && v - v == 0.0) {
            /* its E form is 0.dddE+ee, every digit after the point */
            int k = fio_scale, e = fio_e;
            fio_scale = 0;
            fio_e = fio_single ? 0 : 3;
            fio_efmt(buf, sizeof buf, v, fio_single ? 9 : 17, 'E');
            fio_scale = k;
            fio_e = e;
        }
    } else if (d == 'G') {
        /* Gw.d: F form when the value, ROUNDED to d digits, is in
         * [0.1, 10^d), else E; the F form occupies w-4 columns and is
         * followed by four blanks.  The rounding decides: 0.099996 in
         * G12.4 is 0.1000, 9999.6 is 0.1000E+05 -- so the decimal
         * exponent is read off the value printed to d digits. */
        double a = v < 0 ? -v : v;
        int use_f = 0;
        int nd = fio_d > 0 ? fio_d : 1;
        int k = 1;                      /* digits before the point; zero is F(w-n).(d-1) */
        if (fio_d == 0) use_f = 0;      /* Gw.0 is Ew.0 */
        else if (a == 0.0) use_f = 1;
        else if (a == a && a - a == 0.0) {
            char eb[48];
            int e10;
            snprintf(eb, sizeof eb, "%.*E", nd - 1, a);
            e10 = atoi(strchr(eb, 'E') + 1);
            if (e10 >= -1 && e10 < nd) { use_f = 1; k = e10 + 1; }
        }
        if (use_f) {
            int tb = fio_e > 0 ? fio_e + 2 : 4;
            int fw = fio_w > 0 ? fio_w - tb : 0;        /* G0.d: as wide as it is */
            snprintf(cf, sizeof cf, "%%.%df", nd - k > 0 ? nd - k : 0);
            snprintf(buf, sizeof buf, cf, v);
            if (nd - k <= 0) strcat(buf, ".");
            fio_plus(buf);
            fio_drop_zero(buf, fio_w > 0 ? fw : -1);
            if (fio_w > 0 && (int)strlen(buf) > fw) {
                int j;                      /* too wide for w-n: w asterisks, no blanks */
                for (j = 0; j < fio_w; j++) fio_putc('*');
            } else {
                fio_field(buf, fw);
                fio_blanks(fio_w > 0 ? tb : 0);
            }
            fio_consumed();
            return;
        }
        fio_efmt(buf, sizeof buf, v, fio_d, 'E');
        fio_plus(buf);
        fio_drop_zero(buf, fio_w > 0 ? fio_w : -1);
    } else if (d == 'E' || d == 'D') {
        fio_efmt(buf, sizeof buf, v, fio_d, d);
        fio_plus(buf);
        fio_drop_zero(buf, fio_w > 0 ? fio_w : -1);
    } else if (d == FIO_ESN + 'S' || d == FIO_ESN + 'N') {
        fio_esn(buf, sizeof buf, v, fio_d, d == FIO_ESN + 'N');
        fio_plus(buf);
    } else {
        snprintf(buf, sizeof buf, "%g", v);
    }
    if (fio_eover) { fio_eover = 0; strcpy(buf, "**"); while ((int)strlen(buf) <= fio_w && strlen(buf) < sizeof buf - 1) strcat(buf, "*"); }
    fio_field(buf, fio_w);
    fio_consumed();
}

static void fio_xwr_r(float v) {
    if (fio_listed) { fio_list_out_real((double)v, 0); return; }
    if (fio_want() == 'A') { fio_hol_out(&v, (int)sizeof v); return; }   /* REAL text, 4 bytes */
    fio_single = 1;
    fio_xwr_d((double)v);
    fio_single = 0;
}

/* A COMPLEX item: two edit descriptors, or "(re,im)" list-directed. */
/* A COMPLEX or COMPLEX*16 item written list-directed: (re,im), each part
 * as list-directed output makes a real of its precision, trimmed, and the
 * pair right-justified after the record's blank -- in 35 columns for
 * COMPLEX, 53 for COMPLEX*16, gfortran's layout. */
static void fio_list_cplx(double re, double im, int dbl) {
    {
        char buf[64];
        int start0;
        fio_putc(' ');
        start0 = fio_len;
        fio_putc('(');
        fio_list_real_text(buf, sizeof buf, re, dbl);
        fio_puts(buf);
        fio_putc(',');
        fio_list_real_text(buf, sizeof buf, im, dbl);
        fio_puts(buf);
        fio_putc(')');
        /* gfortran right-justifies the pair after the blank */
        {
            int n = fio_len - start0;
            int pad = (dbl ? 53 : 35) - n;
            if (pad > 0) {
                fio_room(&fio_line, &fio_linecap, fio_line0, fio_len + pad + 1);
                memmove(fio_line + start0 + pad, fio_line + start0, (size_t)n);
                memset(fio_line + start0, ' ', (size_t)pad);
                fio_len += pad;
            }
            fio_col = fio_len;
        }
        fio_first_item = 0;
        fio_prev_char = 0;
    }
}

static void fio_xwr_c(float re, float im) {
    if (fio_listed) { fio_list_cplx((double)re, (double)im, 0); return; }
    fio_xwr_d((double)re);
    fio_xwr_d((double)im);
}

/* A COMPLEX*16 item, by its address: list-directed as one pair, formatted
 * as two DOUBLE PRECISION items, each taking the next edit descriptor. */
static void fio_xwr_z(const double *z) {
    double re = z[0], im = z[1];
    if (fio_listed) { fio_list_cplx(re, im, 1); return; }
    fio_xwr_d(re);
    fio_xwr_d(im);
}

static void fio_xwr_a(const char *s, int len) {
    int d;
    int i;
    if (fio_listed) {
        /* List-directed: the record's leading blank, then character
         * items run together with no separator (gfortran's layout). */
        int q = fio_unit > 0 && fio_unit < FIO_MAXUNIT && !fio_ibuf ? fio_udelim[fio_unit] : 0;
        if (q) {
            /* DELIM=: each item quoted, its quotes doubled, blanks between */
            fio_putc(' ');
            fio_putc(q);
            for (i = 0; i < len; i++) { if (s[i] == q) fio_putc(q); fio_putc(s[i]); }
            fio_putc(q);
            fio_first_item = 0;
            fio_prev_char = 0;
            return;
        }
        if (fio_first_item || !fio_prev_char) fio_putc(' ');
        for (i = 0; i < len; i++) fio_putc(s[i]);
        fio_first_item = 0;
        fio_prev_char = 1;
        return;
    }
    d = fio_want();
    if (d == 0) return;
    if (d != 'A' && d != 'G') fio_no_match("a CHARACTER", d);
    if (fio_w > 0 && fio_w < len) len = fio_w;
    else if (fio_w > len) fio_blanks(fio_w - len);
    for (i = 0; i < len; i++) fio_putc(s[i]);
    fio_consumed();
}

/* --- COMPLEX primitives ------------------------------------------------
 *
 * A COMPLEX is two floats; the compiler passes the parts as two words
 * and takes results back through an 8-byte frame temporary (`out`). */
float f77_cabs(float re, float im) { return (float)sqrt((double)re * re + (double)im * im); }

/* a / b: the textbook (ar br + ai bi, ai br - ar bi) / (br^2 + bi^2),
 * in double, where a product of two floats is exact -- so only the
 * sums and the quotients are rounded, and the result once more to
 * float.  A divisor far from 1 is first scaled by 2^64 at a time
 * (exact) so that its square stays in range: in float, br^2 + bi^2
 * overflowed past about 1.8E19 and underflowed below about 1E-19, and
 * (1E20,1E20) / (2E20,0) was NaN.  (From fort370.) */
void f77_cdiv(float *out, float ar, float ai, float br, float bi) {
    double k = 18446744073709551616.0;
    double c = br, d = bi, sc = 1.0, m, den;
    m = fabs(c) > fabs(d) ? fabs(c) : fabs(d);
    while (m > k) { c = c / k; d = d / k; m = m / k; sc = sc / k; }
    while (m > 0.0 && m < 1.0 / k) { c = c * k; d = d * k; m = m * k; sc = sc * k; }
    den = c * c + d * d;
    out[0] = (float)((ar * c + ai * d) / den * sc);
    out[1] = (float)((ai * c - ar * d) / den * sc);
}

void f77_cpow_i(float *out, float re, float im, int n) {
    double rr = 1.0, ri = 0.0;
    double br = re, bi = im;
    int neg = n < 0;
    unsigned k = (unsigned)(neg ? -n : n);
    while (k) {
        if (k & 1) { double t = rr * br - ri * bi; ri = rr * bi + ri * br; rr = t; }
        k >>= 1;
        if (k) { double t = br * br - bi * bi; bi = 2.0 * br * bi; br = t; }
    }
    if (neg) { double d = rr * rr + ri * ri; double t = rr / d; ri = -ri / d; rr = t; }
    out[0] = (float)rr; out[1] = (float)ri;
}

void f77_clog(float *out, float re, float im) {
    out[0] = (float)log(sqrt((double)re * re + (double)im * im));
    out[1] = (float)atan2((double)im, (double)re);
}
void f77_cexp(float *out, float re, float im) {
    double e = exp((double)re);
    out[0] = (float)(e * cos((double)im));
    out[1] = (float)(e * sin((double)im));
}
void f77_cpow_c(float *out, float ar, float ai, float br, float bi) {
    float l[2];
    double wr, wi;
    if (ar == 0.0f && ai == 0.0f) { out[0] = 0.0f; out[1] = 0.0f; return; }
    f77_clog(l, ar, ai);
    wr = (double)br * l[0] - (double)bi * l[1];
    wi = (double)br * l[1] + (double)bi * l[0];
    f77_cexp(out, (float)wr, (float)wi);
}
void f77_csqrt(float *out, float re, float im) {
    double m = sqrt((double)re * re + (double)im * im);
    double r = sqrt((m + fabs((double)re)) / 2.0);
    if (re >= 0.0f) { out[0] = (float)r; out[1] = (float)(r == 0.0 ? 0.0 : im / (2.0 * r)); }
    else { out[0] = (float)(r == 0.0 ? 0.0 : fabs((double)im) / (2.0 * r)); out[1] = (float)(im < 0.0f ? -r : r); }
}
void f77_csin(float *out, float re, float im) {
    out[0] = (float)(sin((double)re) * cosh((double)im));
    out[1] = (float)(cos((double)re) * sinh((double)im));
}
void f77_ccos(float *out, float re, float im) {
    out[0] = (float)(cos((double)re) * cosh((double)im));
    out[1] = (float)(-sin((double)re) * sinh((double)im));
}

/* --- COMPLEX*16 primitives ---------------------------------------------
 *
 * A COMPLEX*16 is two doubles, real then imaginary; the compiler passes
 * each by its address and takes results back through a 16-byte frame
 * temporary (`out`, which may be the address of an operand: every result
 * is formed in locals before it is stored). */

/* a / b by Smith's method: the divisor's larger part divides the other,
 * so no square of it is formed and none overflows.  gfortran's own
 * algorithm (libgcc's __divdc3) scales differently, so the last bit can
 * differ for some operands; the exact cases agree. */
void f77_zdiv(double *out, const double *a, const double *b) {
    double ar = a[0], ai = a[1], br = b[0], bi = b[1], r, den, re, im;
    if (fabs(br) >= fabs(bi)) {
        r = bi / br; den = br + bi * r;
        re = (ar + ai * r) / den; im = (ai - ar * r) / den;
    } else {
        r = br / bi; den = br * r + bi;
        re = (ar * r + ai) / den; im = (ai * r - ar) / den;
    }
    out[0] = re; out[1] = im;
}

/* z**n by binary exponentiation in libgfortran's order (pow_c8_i4):
 * a negative n inverts z first, then the bits of |n| from the bottom. */
void f77_zpow_i(double *out, const double *a, int n) {
    double pr = 1.0, pi = 0.0, xr = a[0], xi = a[1], t;
    unsigned u;
    if (n != 0) {
        if (n < 0) {
            double one[2] = { 1.0, 0.0 }, x[2] = { xr, xi }, q[2];
            u = 0u - (unsigned)n;
            f77_zdiv(q, one, x);
            xr = q[0]; xi = q[1];
        } else {
            u = (unsigned)n;
        }
        for (;;) {
            if (u & 1u) { t = pr * xr - pi * xi; pi = pr * xi + pi * xr; pr = t; }
            u >>= 1;
            if (!u) break;
            t = xr * xr - xi * xi; xi = xr * xi + xi * xr; xr = t;
        }
    }
    out[0] = pr; out[1] = pi;
}

/* z**w as exp(w log z); 0**w is 0, as f77_cpow_c has it. */
void f77_zpow_z(double *out, const double *a, const double *b) {
    double lr, li, wr, wi, e;
    if (a[0] == 0.0 && a[1] == 0.0) { out[0] = 0.0; out[1] = 0.0; return; }
    lr = log(hypot(a[0], a[1]));
    li = atan2(a[1], a[0]);
    wr = b[0] * lr - b[1] * li;
    wi = b[0] * li + b[1] * lr;
    e = exp(wr);
    out[0] = e * cos(wi);
    out[1] = e * sin(wi);
}

double f77_zabs(const double *a) { return hypot(a[0], a[1]); }

/* ALLOCATE and DEALLOCATE (Fortran 90).  The compiler keeps the
 * descriptor; these hand out and take back the storage.  stat is the
 * STAT= variable's address, or 0: with it an error sets it nonzero and the
 * program goes on, without it the error stops the program (F90 6.3).  The
 * values are gfortran's: 5014 (its LIBERROR_ALLOCATION) for either
 * ALLOCATE error, 1 for a DEALLOCATE of an array not allocated. */
/* STAT= is zero when its statement begins (the compiled code sets it)
 * and takes the first error; the objects after that one are left as they
 * are, as gfortran leaves them.  It was each object's own verdict, so a
 * later success wiped an earlier failure: DEALLOCATE (B4, B5, STAT=I)
 * with B4 not allocated gave 0. */
/* The blocks ALLOCATE made (and the copies of ALLOCATABLE components,
 * which DEALLOCATE may free as well): DEALLOCATE frees only these.  A
 * POINTER associated with anything else -- a TARGET, a section -- cannot
 * be deallocated (F90 6.3.3.2), and free() of it would wreck the heap.
 * An open-addressed set of addresses, its removed slots marked. */
static void **al_set;
static int al_cap, al_used;          /* slots, and those not empty */
#define AL_GONE ((void *)1)

static unsigned al_hash(void *p) { return ((unsigned)(long)p >> 3) * 2654435761u; }

static void al_add(void *p) {
    unsigned i;
    if ((al_used + 1) * 2 > al_cap) {
        void **old = al_set;
        int n = al_cap, k;
        al_cap = al_cap ? al_cap * 2 : 64;
        al_set = calloc((size_t)al_cap, sizeof *al_set);
        if (!al_set) { f77_die("ALLOCATE: out of memory"); }
        al_used = 0;
        for (k = 0; k < n; k++) if (old[k] && old[k] != AL_GONE) al_add(old[k]);
        free(old);
    }
    for (i = al_hash(p) & (unsigned)(al_cap - 1); al_set[i] && al_set[i] != AL_GONE; i = (i + 1) & (unsigned)(al_cap - 1)) ;
    if (!al_set[i]) al_used++;
    al_set[i] = p;
}

/* Take p out of the set: whether it was there. */
static int al_del(void *p) {
    unsigned i;
    if (!al_cap) return 0;
    for (i = al_hash(p) & (unsigned)(al_cap - 1); al_set[i]; i = (i + 1) & (unsigned)(al_cap - 1))
        if (al_set[i] == p) { al_set[i] = AL_GONE; return 1; }
    return 0;
}

/* a*b, or the largest int when that is more (f77_mul_size, compiler). */
int f77_mul_size(int a, int b) {
    long long n = (long long)a * b;
    return n > 2147483647 ? 2147483647 : (int)n;
}

void *f77_allocate(void *cur, int bytes, int *stat) {
    void *p;
    if (stat && *stat) return cur;
    if (cur) {
        if (stat) { *stat = 5014; return cur; }
        f77_die("ALLOCATE of an array already allocated");
    }
    p = malloc(bytes > 0 ? (size_t)bytes : 1);
    if (!p) {
        if (stat) { *stat = 5014; return 0; }
        if (bytes == 2147483647) f77_die("ALLOCATE: out of memory (2 GB or more)");
        f77_die("ALLOCATE: out of memory (%d bytes)", bytes);
    }
    al_add(p);
    return p;
}

void *f77_deallocate(void *cur, int *stat) {
    if (stat && *stat) return cur;
    if (!cur) {
        if (stat) { *stat = 1; return 0; }
        f77_die("DEALLOCATE of an array not allocated");
    }
    if (!al_del(cur)) {
        if (stat) { *stat = 2; return cur; }
        f77_die("DEALLOCATE of a POINTER whose target ALLOCATE did not make");
    }
    free(cur);
    return 0;
}

/* A whole ALLOCATABLE array about to be assigned: Fortran 95 wants it
 * allocated (f77_need_allocated in the compiler has the rest). */
void f77_need_allocated(void *cur, const char *name, int n) {
    if (cur) return;
    f77_die("%.*s is not allocated: Fortran 95 does not allocate an array by assigning to it (Fortran 2003 does)", n, name);
}

/* A subprogram's allocated, unSAVEd ALLOCATABLE arrays at its RETURN
 * (Fortran 95's rule; F90 left them undefined). */
void f77_dealloc_auto(void *cur) { if (cur) { al_del(cur); free(cur); } }

/* Structures as they start (Fortran 95's default initialization, and
 * ALLOCATABLE components unallocated): count of them, size bytes each,
 * at dst, each a copy of its type's image at tmpl -- zeros when tmpl is
 * null.  Nothing when dst is null: an absent OPTIONAL dummy, an ALLOCATE
 * that failed under STAT=. */
void f77_dfl_fill(char *dst, const char *tmpl, int size, int count) {
    int i;
    if (!dst) return;
    for (i = 0; i < count; i++) {
        if (tmpl) memcpy(dst + i * size, tmpl, (size_t)size);
        else memset(dst + i * size, 0, (size_t)size);
    }
}

/* ALLOCATABLE components (the Fortran 95 TR's): each one's descriptor
 * [base, (extent, stride) per dimension, lower bounds], as a pointer
 * array's.  f77_dta_free frees the component at p in count structures
 * stride bytes apart and leaves it unallocated; f77_dta_dup gives the
 * one at d storage of its own, a copy of what it describes (intrinsic
 * assignment's deep copy). */
void f77_dta_free(char *p, int count, int stride) {
    int i;
    for (i = 0; i < count; i++) {
        void **s = (void **)(p + i * stride);
        if (*s) { al_del(*s); free(*s); *s = 0; }
    }
}
void f77_dta_dup(int *d, int rank, int esize) {
    int k; int n = 1; char *q;
    if (!d[0]) return;
    for (k = 0; k < rank; k++) n *= d[1 + 2 * k] > 0 ? d[1 + 2 * k] : 0;
    q = (char *)malloc(n * esize > 0 ? (size_t)n * esize : 1);
    if (!q) { f77_die("out of memory copying an ALLOCATABLE component"); }
    al_add(q);
    {
        /* its elements in array element order, by its strides */
        int idx[7] = {0, 0, 0, 0, 0, 0, 0};
        int e;
        for (e = 0; e < n; e++) {
            int off = 0;
            for (k = 0; k < rank; k++) off += idx[k] * d[2 + 2 * k];
            memcpy(q + e * esize, (char *)d[0] + off * esize, (size_t)esize);
            for (k = 0; k < rank; k++) { if (++idx[k] < d[1 + 2 * k]) break; idx[k] = 0; }
        }
    }
    d[0] = (int)q;
    {
        int st = 1;
        for (k = 0; k < rank; k++) { d[2 + 2 * k] = st; st *= d[1 + 2 * k]; }
    }
}

/* An assumed-shape array's descriptor (Fortran 90), as the compiler
 * builds it: d[0] the base address, then per dimension d[1+2k] the
 * extent and d[2+2k] the stride, in elements.  f77_as_pack gives an
 * old-style callee the array's elements in one run: the base when the
 * strides already make one, else a heap copy, which f77_as_unpack copies
 * back and frees after the call (it does nothing to the base). */
static int f77_as_contig(const int *d, int rank) {
    int k;
    int want = 1;
    for (k = 0; k < rank; k++) {
        if (d[1 + 2 * k] > 1 && d[2 + 2 * k] != want) return 0;
        want *= d[1 + 2 * k];
    }
    return 1;
}

static void f77_as_walk(const int *d, int rank, int esz, char *run, int in) {
    int cnt[8];
    int k;
    int n = 1;
    long p;
    char *base = (char *)(long)d[0];
    for (k = 0; k < rank; k++) { cnt[k] = 0; n *= d[1 + 2 * k]; }
    for (p = 0; p < n; p++) {
        long off = 0;
        for (k = 0; k < rank; k++) off += (long)cnt[k] * d[2 + 2 * k];
        if (in) memcpy(run + p * esz, base + off * esz, (size_t)esz);
        else memcpy(base + off * esz, run + p * esz, (size_t)esz);
        for (k = 0; k < rank; k++) {
            if (++cnt[k] < d[1 + 2 * k]) break;
            cnt[k] = 0;
        }
    }
}

void *f77_as_pack(const int *d, int rank, int esz) {
    int k;
    int n = 1;
    char *run;
    /* an OPTIONAL dummy that is absent, passed on: absent still (its
     * descriptor was read at address 0) */
    if (!d) return 0;
    if (f77_as_contig(d, rank)) return (void *)(long)d[0];
    for (k = 0; k < rank; k++) n *= d[1 + 2 * k];
    run = malloc(n * esz > 0 ? (size_t)(n * esz) : 1);
    if (!run) {
        f77_die("out of memory for an array argument (%d bytes)", n * esz);
    }
    f77_as_walk(d, rank, esz, run, 1);
    return run;
}

/* An array constructor's values (Fortran 90) as the compiler evaluates
 * them, since their number can be known only by running the implied-DOs:
 * one 16-byte slot each (f77_vec_push), or for CHARACTER values the
 * first value's length each (f77_vec_pushn; F90 gives them one length).
 * f77_vec_take hands over the slots (freed with f77_dealloc_auto) and
 * frees the rest. */
typedef struct { char *p; int n; int cap; int esz; } f77_vec;

static void f77_vec_oom(void) { f77_die("out of memory for an array constructor"); }

void *f77_vec_new(void) {
    f77_vec *v = malloc(sizeof *v);
    if (!v || !(v->p = malloc(16 * 16))) f77_vec_oom();
    v->n = 0;
    v->cap = 16;
    v->esz = 16;
    return v;
}

void f77_vec_pushn(void *h, const void *val, int len) {
    f77_vec *v = h;
    if (v->n == 0 && len != v->esz) {
        char *q = realloc(v->p, (size_t)v->cap * (size_t)(len > 0 ? len : 1));
        if (!q) f77_vec_oom();
        v->p = q;
        v->esz = len;
    }
    if (v->n == v->cap) {
        char *q = realloc(v->p, (size_t)v->cap * 2 * (size_t)(v->esz > 0 ? v->esz : 1));
        if (!q) f77_vec_oom();
        v->p = q;
        v->cap *= 2;
    }
    memcpy(v->p + (long)v->n * v->esz, val, (size_t)v->esz);
    v->n++;
}

void f77_vec_push(void *h, const void *val) { f77_vec_pushn(h, val, 16); }

int f77_vec_count(void *h) { return ((f77_vec *)h)->n; }

void *f77_vec_take(void *h) {
    f77_vec *v = h;
    char *p = v->p;
    free(v);
    return p;
}

void f77_as_unpack(const int *d, int rank, int esz, void *run) {
    if (!d || run == (void *)(long)d[0]) return;
    f77_as_walk(d, rank, esz, run, 0);
    free(run);
}

/* CPU_TIME (Fortran 95): the processor time used, in seconds. */
void f77_cpu_time_r(float *t) { *t = (float)((double)clock() / CLOCKS_PER_SEC); }
void f77_cpu_time_d(double *t) { *t = (double)clock() / CLOCKS_PER_SEC; }

/* The Fortran 90 numeric model's manipulations (13.13): x arrives as a
 * double, isd says whether it is DOUBLE PRECISION (else REAL, whose
 * answer is a float's, returned widened). */
double f77_fraction(double x) {
    int e;
    if (x == 0.0) return x;             /* a zero keeps its sign */
    return frexp(x, &e);
}
double f77_set_exponent(double x, int i) {
    int e;
    if (x == 0.0) return x;
    return ldexp(frexp(x, &e), i);
}
double f77_scale(double x, int i, int isd) {
    return isd ? ldexp(x, i) : (double)ldexpf((float)x, i);
}
double f77_nearest(double x, double s, int isd) {
    if (s == 0.0) { f77_die("NEAREST with S = 0"); }
    if (isd) return nextafter(x, s > 0.0 ? HUGE_VAL : -HUGE_VAL);
    return (double)nextafterf((float)x, s > 0.0 ? HUGE_VALF : -HUGE_VALF);
}
double f77_spacing(double x, int isd) {
    int e; int p = isd ? 53 : 24; int emin = isd ? -1021 : -125;
    if (x == 0.0) return isd ? 2.2250738585072014e-308 : 1.1754943508222875e-38;
    (void)frexp(x, &e);
    if (e - p < emin - 1) return isd ? 2.2250738585072014e-308 : 1.1754943508222875e-38;
    return ldexp(1.0, e - p);
}
double f77_rrspacing(double x, int isd) {
    int e;
    if (x == 0.0) return 0.0;
    return ldexp(fabs(frexp(x, &e)), isd ? 53 : 24);
}
/* MODULO (13.13.68): A - FLOOR(A/P)*P, the sign of P's */
int f77_modulo_i(int a, int p) {
    int r;
    if (p == 0) { f77_die("MODULO with P = 0"); }
    r = a % p;
    if (r != 0 && ((r < 0) != (p < 0))) r += p;
    return r;
}
double f77_modulo_d(double a, double p, int isd) {
    if (isd) {
        double r = fmod(a, p);
        if (r == 0.0) return copysign(0.0, p);     /* P's sign, a zero's too */
        if ((r < 0.0) != (p < 0.0)) r += p;
        return r;
    } else {
        float r = fmodf((float)a, (float)p);
        if (r == 0.0f) return copysign(0.0, p);
        if ((r < 0.0f) != ((float)p < 0.0f)) r += (float)p;
        return (double)r;
    }
}

/* DATE_AND_TIME (13.13.25): each argument's address, or 0 when absent;
 * the CHARACTER ones with their lengths.  No time zone is known: UTC. */
void f77_date_and_time(char *d, int dl, char *t, int tl, char *z, int zl, int *v) {
    struct timeval tv;
    time_t now;
    struct tm *tm;
    char buf[16];
    int k;
    gettimeofday(&tv, 0);
    now = (time_t)tv.tv_sec;
    tm = gmtime(&now);
    if (d) {
        snprintf(buf, sizeof buf, "%04d%02d%02d", tm->tm_year + 1900, tm->tm_mon + 1, tm->tm_mday);
        for (k = 0; k < dl; k++) d[k] = k < 8 ? buf[k] : ' ';
    }
    if (t) {
        snprintf(buf, sizeof buf, "%02d%02d%02d.%03d", tm->tm_hour, tm->tm_min, tm->tm_sec, (int)(tv.tv_usec / 1000));
        for (k = 0; k < tl; k++) t[k] = k < 10 ? buf[k] : ' ';
    }
    if (z) for (k = 0; k < zl; k++) z[k] = k < 5 ? "+0000"[k] : ' ';
    if (v) {
        v[0] = tm->tm_year + 1900; v[1] = tm->tm_mon + 1; v[2] = tm->tm_mday; v[3] = 0;
        v[4] = tm->tm_hour; v[5] = tm->tm_min; v[6] = tm->tm_sec; v[7] = (int)(tv.tv_usec / 1000);
    }
}
/* SYSTEM_CLOCK (13.13.105): milliseconds of wall time, modulo COUNT_MAX+1. */
void f77_system_clock(int *c, int *r, int *m) {
    struct timeval tv;
    gettimeofday(&tv, 0);
    if (c) *c = (int)((((long long)tv.tv_sec * 1000) + tv.tv_usec / 1000) % 2147483647LL);
    if (r) *r = 1000;
    if (m) *m = 2147483647;
}

/* RANDOM_NUMBER and RANDOM_SEED (13.13.84-85): xoshiro128**, its state
 * the seed, four INTEGERs. */
static unsigned int f77_rng[4] = { 0x9e3779b9u, 0x243f6a88u, 0xb7e15162u, 0x85a308d3u };
static unsigned int f77_rng_next(void) {
    unsigned int *s = f77_rng;
    unsigned int r = s[1] * 5u;
    unsigned int t = s[1] << 9;
    r = ((r << 7) | (r >> 25)) * 9u;
    s[2] ^= s[0]; s[3] ^= s[1]; s[1] ^= s[2]; s[0] ^= s[3];
    s[2] ^= t;
    s[3] = (s[3] << 11) | (s[3] >> 21);
    return r;
}
void f77_random_seed(int *size, int *put, int *get) {
    int k;
    if (size) *size = 4;
    if (get) for (k = 0; k < 4; k++) get[k] = (int)f77_rng[k];
    if (put) {
        for (k = 0; k < 4; k++) f77_rng[k] = (unsigned int)put[k];
        if (!(f77_rng[0] | f77_rng[1] | f77_rng[2] | f77_rng[3])) f77_rng[0] = 1;
    }
    if (!size && !put && !get) {
        /* no argument: a seed of the processor's choosing, from the clock */
        struct timeval tv;
        gettimeofday(&tv, 0);
        f77_rng[0] ^= (unsigned int)tv.tv_sec; f77_rng[1] ^= (unsigned int)tv.tv_usec;
        if (!(f77_rng[0] | f77_rng[1] | f77_rng[2] | f77_rng[3])) f77_rng[0] = 1;
    }
}
static float f77_rng_r(void) { return (float)(f77_rng_next() >> 8) * (1.0f / 16777216.0f); }
static double f77_rng_d(void) {
    unsigned int a = f77_rng_next() >> 5, b = f77_rng_next() >> 6;
    return ((double)a * 67108864.0 + (double)b) * (1.0 / 9007199254740992.0);
}
/* ... their array arguments by descriptor (base, extent, stride) */
void f77_random_seed_d(int *size, int *pd, int *gd) {
    int k; int put[4]; int get[4];
    if ((pd && pd[1] < 4) || (gd && gd[1] < 4)) { f77_die("RANDOM_SEED's PUT and GET have 4 elements at least"); }
    if (pd) for (k = 0; k < 4; k++) put[k] = ((int *)pd[0])[k * pd[2]];
    f77_random_seed(size, pd ? put : 0, gd ? get : 0);
    if (gd) for (k = 0; k < 4; k++) ((int *)gd[0])[k * gd[2]] = get[k];
}
void f77_date_and_time_d(char *d, int dl, char *t, int tl, char *z, int zl, int *vd) {
    int v[8]; int k;
    if (vd && vd[1] < 8) { f77_die("DATE_AND_TIME's VALUES has 8 elements at least"); }
    f77_date_and_time(d, dl, t, tl, z, zl, vd ? v : 0);
    if (vd) for (k = 0; k < 8; k++) ((int *)vd[0])[k * vd[2]] = v[k];
}
void f77_random_r(float *x) { *x = f77_rng_r(); }
void f77_random_d(double *x) { *x = f77_rng_d(); }
/* ... an array's elements, through its descriptor (base, then extent and
 * stride, in elements, per dimension), in array element order */
void f77_random_desc(int *d, int rank, int isd) {
    int idx[7] = {0, 0, 0, 0, 0, 0, 0};
    int n = 1, k, e;
    for (k = 0; k < rank; k++) n *= d[1 + 2 * k] > 0 ? d[1 + 2 * k] : 0;
    for (e = 0; e < n; e++) {
        int off = 0;
        for (k = 0; k < rank; k++) off += idx[k] * d[2 + 2 * k];
        if (isd) ((double *)d[0])[off] = f77_rng_d();
        else ((float *)d[0])[off] = f77_rng_r();
        for (k = 0; k < rank; k++) { if (++idx[k] < d[1 + 2 * k]) break; idx[k] = 0; }
    }
}

/* LEN_TRIM (Fortran 90), and with it TRIM: the length less trailing
 * blanks. */
int f77_len_trim(const char *s, int n) {
    while (n > 0 && s[n - 1] == ' ') n = n - 1;
    return n;
}

/* EXPONENT (Fortran 90): e with x = m * 2**e, 0.5 <= |m| < 1; 0 for 0.  A
 * REAL argument arrives widened, which keeps its exponent. */
int f77_exponent(double x) {
    int e;
    if (x == 0.0) return 0;
    (void)frexp(x, &e);
    return e;
}

/* The COMPLEX*16 transcendentals: the formulas of the COMPLEX ones above,
 * in double.  gfortran calls the host's csqrt, cexp and so on, which can
 * round the last bit differently (the libm-host-difference ruling). */
void f77_zsqrt(double *out, const double *a) {
    double re = a[0], im = a[1];
    double m = hypot(re, im);
    double r = sqrt((m + fabs(re)) / 2.0);
    if (re >= 0.0) { out[0] = r; out[1] = r == 0.0 ? 0.0 : im / (2.0 * r); }
    else { out[0] = r == 0.0 ? 0.0 : fabs(im) / (2.0 * r); out[1] = im < 0.0 ? -r : r; }
}
void f77_zexp(double *out, const double *a) {
    double e = exp(a[0]), im = a[1];
    out[0] = e * cos(im);
    out[1] = e * sin(im);
}
void f77_zlog(double *out, const double *a) {
    double re = a[0], im = a[1];
    out[0] = log(hypot(re, im));
    out[1] = atan2(im, re);
}
void f77_zsin(double *out, const double *a) {
    double re = a[0], im = a[1];
    out[0] = sin(re) * cosh(im);
    out[1] = cos(re) * sinh(im);
}
void f77_zcos(double *out, const double *a) {
    double re = a[0], im = a[1];
    out[0] = cos(re) * cosh(im);
    out[1] = -sin(re) * sinh(im);
}

int f77_index(const char *a, int la, const char *b, int lb);

/* --- specific intrinsics as actual arguments ---------------------------
 *
 * F77 15.9.3 lets a specific intrinsic name be passed to a dummy
 * procedure; the compiler lowers intrinsics inline, so these are the
 * by-reference copies it passes the address of. */
int    f77i_iabs(int *x)              { return *x < 0 ? -*x : *x; }
float  f77i_abs(float *x)             { return *x < 0 ? -*x : *x; }
double f77i_dabs(double *x)           { return *x < 0 ? -*x : *x; }
float  f77i_sqrt(float *x)            { return (float)sqrt((double)*x); }
double f77i_dsqrt(double *x)          { return sqrt(*x); }
float  f77i_exp(float *x)             { return (float)exp((double)*x); }
double f77i_dexp(double *x)           { return exp(*x); }
float  f77i_alog(float *x)            { return (float)log((double)*x); }
double f77i_dlog(double *x)           { return log(*x); }
float  f77i_alog10(float *x)          { return (float)log10((double)*x); }
double f77i_dlog10(double *x)         { return log10(*x); }
float  f77i_sin(float *x)             { return (float)sin((double)*x); }
double f77i_dsin(double *x)           { return sin(*x); }
float  f77i_cos(float *x)             { return (float)cos((double)*x); }
double f77i_dcos(double *x)           { return cos(*x); }
float  f77i_tan(float *x)             { return (float)tan((double)*x); }
double f77i_dtan(double *x)           { return tan(*x); }
float  f77i_asin(float *x)            { return (float)asin((double)*x); }
double f77i_dasin(double *x)          { return asin(*x); }
float  f77i_acos(float *x)            { return (float)acos((double)*x); }
double f77i_dacos(double *x)          { return acos(*x); }
float  f77i_atan(float *x)            { return (float)atan((double)*x); }
double f77i_datan(double *x)          { return atan(*x); }
float  f77i_atan2(float *y, float *x) { return (float)atan2((double)*y, (double)*x); }
double f77i_datan2(double *y, double *x) { return atan2(*y, *x); }
float  f77i_sinh(float *x)            { return (float)sinh((double)*x); }
double f77i_dsinh(double *x)          { return sinh(*x); }
float  f77i_cosh(float *x)            { return (float)cosh((double)*x); }
double f77i_dcosh(double *x)          { return cosh(*x); }
float  f77i_tanh(float *x)            { return (float)tanh((double)*x); }
double f77i_dtanh(double *x)          { return tanh(*x); }
float  f77i_aint(float *x)            { return (float)trunc((double)*x); }
double f77i_dint(double *x)           { return trunc(*x); }
float  f77i_anint(float *x)           { return (float)round((double)*x); }
double f77i_dnint(double *x)          { return round(*x); }
int    f77i_nint(float *x)            { return (int)round((double)*x); }
int    f77i_idnint(double *x)         { return (int)round(*x); }
int    f77i_mod(int *a, int *b)       { return *a % *b; }
float  f77i_amod(float *a, float *b)  { return (float)fmod((double)*a, (double)*b); }
double f77i_dmod(double *a, double *b) { return fmod(*a, *b); }
int    f77i_isign(int *a, int *b)     { int v = *a < 0 ? -*a : *a; return *b < 0 ? -v : v; }
float  f77i_sign(float *a, float *b)  { float v = *a < 0 ? -*a : *a; return *b < 0 ? -v : v; }
double f77i_dsign(double *a, double *b) { double v = *a < 0 ? -*a : *a; return *b < 0 ? -v : v; }
int    f77i_idim(int *a, int *b)      { return *a > *b ? *a - *b : 0; }
float  f77i_dim(float *a, float *b)   { return *a > *b ? *a - *b : 0.0f; }
double f77i_ddim(double *a, double *b) { return *a > *b ? *a - *b : 0.0; }
double f77i_dprod(float *a, float *b) { return (double)*a * (double)*b; }
int    f77i_len(const char *s, int len) { (void)s; return len; }
int    f77i_index(const char *a, const char *b, int la, int lb) { return f77_index(a, la, b, lb); }
float  f77i_aimag(float *z)           { return z[1]; }
float  f77i_cabs(float *z)            { return (float)sqrt((double)z[0] * z[0] + (double)z[1] * z[1]); }
/* A COMPLEX function's value comes back as a function returning COMPLEX
 * does: the real part in r1, the imaginary in r2 -- a 64-bit value,
 * the real part its low word. */
static unsigned long long f77i_cret(const float *o) {
    union { float f[2]; unsigned long long u; } v;
    v.f[0] = o[0]; v.f[1] = o[1];
    return v.u;
}
unsigned long long f77i_csqrt(float *z) { float o[2]; f77_csqrt(o, z[0], z[1]); return f77i_cret(o); }
unsigned long long f77i_cexp(float *z)  { float o[2]; f77_cexp(o, z[0], z[1]); return f77i_cret(o); }
unsigned long long f77i_clog(float *z)  { float o[2]; f77_clog(o, z[0], z[1]); return f77i_cret(o); }
unsigned long long f77i_csin(float *z)  { float o[2]; f77_csin(o, z[0], z[1]); return f77i_cret(o); }
unsigned long long f77i_ccos(float *z)  { float o[2]; f77_ccos(o, z[0], z[1]); return f77i_cret(o); }
unsigned long long f77i_conjg(float *z) { float o[2]; o[0] = z[0]; o[1] = -z[1]; return f77i_cret(o); }

/* --- CHARACTER primitives --------------------------------------------- */

/* d(1:dl) = s(1:sl): copy, then blank-fill; memmove because F77 lets
 * the two overlap only when they coincide, and that must still work. */
void f77_strcpy(char *d, int dl, const char *s, int sl) {
    int n = sl < dl ? sl : dl;
    if (n > 0) memmove(d, s, (size_t)n);
    while (n < dl) d[n++] = ' ';
}

/* Compare with the shorter operand blank-extended: -1, 0, 1. */
int f77_strcmp(const char *a, int la, const char *b, int lb) {
    int n = la > lb ? la : lb;
    int i;
    for (i = 0; i < n; i++) {
        int ca = i < la ? (unsigned char)a[i] : ' ';
        int cb = i < lb ? (unsigned char)b[i] : ' ';
        if (ca != cb) return ca < cb ? -1 : 1;
    }
    return 0;
}

/* CHARACTER values whose length is known only at run time -- a // b,
 * REPEAT, ADJUSTL and ADJUSTR, the copy CALL P(TRIM(S)) passes.  Each
 * has a block of its own, known by the frame and the place in the code
 * it was asked for from.  A statement evaluates each such place once, so
 * a place that asks again is done with its last block; and a frame below
 * the one asking has returned, and its blocks go.  The list is in order
 * of frames, the deepest first.
 *
 * (They were in a ring of 64 KB.  A function that made many of them
 * while an earlier one of the statement waited -- TRIM(A)//F(N) -- wrote
 * over it, and so did two of more than half the ring's size: wrong
 * characters and no message.) */
typedef struct fio_blk { struct fio_blk *next; char *frame; void *site; int cap; } fio_blk;
static fio_blk *fio_blks;
int f77_mul_size(int a, int b);
#define FIO_HERE (char *)__builtin_frame_address(0), __builtin_return_address(0)
static char *f77_block(int n, char *frame, void *site) {
    fio_blk *b;
    fio_blk **at;
    if (n < 0) n = 0;
    while ((b = fio_blks) != 0 && b->frame < frame) { fio_blks = b->next; free(b); }
    for (at = &fio_blks; (b = *at) != 0 && b->frame == frame; at = &b->next)
        if (b->site == site) {
            *at = b->next;
            if (b->cap < n) { free(b); b = 0; }
            break;
        }
    if (!b || b->frame != frame || b->site != site) {
        int cap = n < 48 ? 48 : n;
        b = malloc(sizeof *b + (size_t)cap);
        if (!b) f77_die("out of memory for a CHARACTER value of %d bytes", n);
        b->frame = frame; b->site = site; b->cap = cap;
    }
    b->next = fio_blks;
    fio_blks = b;
    return (char *)(b + 1);
}
char *f77_cat(const char *a, int la, const char *b, int lb) {
    char *r;
    if (la < 0) la = 0;
    if (lb < 0) lb = 0;
    r = f77_block(la + lb, FIO_HERE);
    memcpy(r, a, (size_t)la);
    memcpy(r + la, b, (size_t)lb);
    return r;
}

/* REPEAT (Fortran 90): n copies of s. */
char *f77_repeat(const char *s, int ls, int n) {
    char *r;
    int i;
    if (n < 0) { f77_die("REPEAT with NCOPIES %d, less than 0", n); }
    if (ls < 0) ls = 0;
    r = f77_block(f77_mul_size(ls, n), FIO_HERE);
    for (i = 0; i < n && ls > 0; i++) memmove(r + i * ls, s, (size_t)ls);
    return r;
}

/* ADJUSTL and ADJUSTR (Fortran 90): s with its leading (trailing)
 * blanks moved to the other end. */
char *f77_adjust(const char *s, int n, int right) {
    char *r;
    int a; int b;
    r = f77_block(n, FIO_HERE);
    a = 0;
    b = n;
    if (right) { while (b > 0 && s[b - 1] == ' ') b--; memset(r, ' ', (size_t)(n - b)); memmove(r + n - b, s, (size_t)b); }
    else { while (a < n && s[a] == ' ') a++; memmove(r, s + a, (size_t)(n - a)); memset(r + n - a, ' ', (size_t)a); }
    return r;
}

/* SCAN and VERIFY (Fortran 90): the position, from 1, of the first (with
 * back, the last) character of s that is in set (VERIFY: is not); 0 when
 * there is none. */
int f77_scanset(const char *s, int ls, const char *set, int lset, int back, int verify) {
    int i; int k;
    for (k = 0; k < ls; k++) {
        int in;
        i = back ? ls - 1 - k : k;
        in = lset > 0 && memchr(set, s[i], (size_t)lset) != NULL;
        if (in != verify) return i + 1;
    }
    return 0;
}

/* INDEX with BACK (Fortran 90): the last position of b in a; with b of
 * no characters, LEN(a) + 1. */
int f77_index_back(const char *a, int la, const char *b, int lb) {
    int i;
    if (lb <= 0) return (la > 0 ? la : 0) + 1;
    for (i = la - lb; i >= 0; i--)
        if (memcmp(a + i, b, (size_t)lb) == 0) return i + 1;
    return 0;
}

/* INDEX: first position of b in a, 1-based; 0 when absent. */
int f77_index(const char *a, int la, const char *b, int lb) {
    int i;
    if (lb == 0) return la > 0 ? 1 : 0;
    for (i = 0; i + lb <= la; i++)
        if (memcmp(a + i, b, (size_t)lb) == 0) return i + 1;
    return 0;
}

static void fio_xwr_l(int v) {
    int d;
    if (fio_listed) {
        fio_putc(' ');
        fio_putc(v ? 'T' : 'F');
        fio_first_item = 0;
        fio_prev_char = 0;
        return;
    }
    d = fio_want();
    if (d == 0) { return; }
    if (d == 'A') { fio_hol_out(&v, (int)sizeof v); return; }
    if (d != 'L' && d != 'G') fio_no_match("a LOGICAL", d);
    if (fio_w > 1) fio_blanks(fio_w - 1);
    fio_putc(v ? 'T' : 'F');
    fio_consumed();
}

/* Finish the record: emit any trailing literal text, but stop at the
 * first data descriptor that has no item to feed it. */
static void fio_xwr_end(void) {
    /* A data descriptor with repeats left (3A1 with fewer than 3 items)
     * wants the next item itself: the record ends there, and the
     * literal after the group is not written.  Draining from a fresh
     * descriptor wrote it (found by fort370: 4('!',15A1) histogram
     * bars ended in a '!' that gfortran does not write). */
    if (!fio_listed && !(fio_desc && fio_rep > 0)) {
        /* Run the format out to its end or the next data descriptor
         * with no reversion: a WRITE with no items and a format ending
         * in a group, `3(/)`, reverted to that group for ever. */
        fio_draining = 1;
        fio_desc = 0;
        fio_rep = 0;
        fio_next_desc();
        fio_draining = 0;
    }
    fio_open_rec = fio_noadv && !fio_ibuf;
    fio_noadv = 0;
    fio_flush_line();
    fio_open_rec = 0;
    fio_ibuf = 0;
}

/* ENDFILE: the file ends here; a READ past this point sees end of
 * file until a WRITE moves the end. */
static void fio_xendfile(int unit) {
    FILE *f;
    fio_init_units();
    f = fio_resolve(unit, 1);
    if (f == stdout || f == stderr) return;
    /* the endfile record is the file's last: what followed is gone, after
     * a READ as after a WRITE */
    if (unit > 0 && unit < FIO_MAXUNIT && fio_ufile[unit] && !fio_udirect[unit]) fio_uwrote[unit] = 1;
    fio_cut(unit, f);
    fflush(f);
    if (unit > 0 && unit < FIO_MAXUNIT) {
        fio_uend[unit] = ftell(f);
        fio_uaeof[unit] = 1;       /* positioned after the endfile record */
    }
}

/* STOP 'text': the text on standard error, as gfortran writes it; the
 * compiled code then exits with status 0. */
void f77_stop(const char *s, int len) {
    fflush(stdout);
    fprintf(stderr, "STOP %.*s\n", len, s);
}

/* PAUSE [n | 'text']: report and continue (there is no operator). */
void f77_pause(const char *s, int len) {
    fflush(stdout);
    fprintf(stderr, "PAUSE %.*s\n", len, s);
}

/* --- formatted input ------------------------------------------------- */

/* Copy the next `w` columns of the record into `buf` with every blank
 * squeezed out (F77's default BLANK='NULL' for preconnected units: a
 * blank is no character at all, and an all-blank field is zero).
 * Columns past the end of the record read as blanks. */
static void fio_field_in(char *buf, int w) {
    int i;
    int c;
    int n = 0;
    int seen = 0;
    for (i = 0; i < w; i++) {
        c = (fio_rpos + i < fio_rlen) ? fio_rec[fio_rpos + i] : ' ';
        if (c == ',') {
            /* a comma ends a numeric field short of its width, the next
             * field beginning after it: the extension every compiler
             * since the card reader has had ("1, 235" read by 3I2) */
            w = i + 1;
            break;
        }
        if (c == ' ' || c == '\t') {
            /* BZ: a blank after the first nonblank is a zero */
            if (fio_bz && seen && n < FIO_MAXLINE - 1) buf[n++] = '0';
            continue;
        }
        seen = 1;
        if (n < FIO_MAXLINE - 1) buf[n++] = (char)c;
    }
    buf[n] = 0;
    fio_adv_take(w);
    fio_rpos += w;
}

/* A field or a list item that is no number of the kind wanted is an
 * error (F77 13.5.9: "a field of this form").  What parsed was kept and
 * the rest dropped: 'end' read by F20.0 was 0.0 and went on. */
static void fio_bad_num(const char *text) {
    fio_die(2, "READ: '%s' is no number", text);
}
/* Infinity and NaN, as output writes them and gfortran reads them: 1,
 * and the value. */
static int fio_in_infnan(const char *t, double *v) {
    char u[16];
    int i; int neg = 0;
    if (*t == '+') t++; else if (*t == '-') { neg = 1; t++; }
    for (i = 0; t[i] && i < 15; i++) u[i] = (char)toupper((unsigned char)t[i]);
    u[i] = 0;
    if (strcmp(u, "INF") == 0 || strcmp(u, "INFINITY") == 0) { *v = neg ? -HUGE_VAL : HUGE_VAL; return 1; }
    if (strncmp(u, "NAN", 3) == 0 && (u[3] == 0 || u[3] == '(')) { *v = nan(""); return 1; }
    return 0;
}
static int fio_in_int(int w) {
    char buf[FIO_MAXLINE];
    char *end;
    long v;
    fio_field_in(buf, w);
    if (!buf[0]) return 0;
    errno = 0;
    v = strtol(buf, &end, 10);
    if (errno == ERANGE) fio_die(2, "READ: %s is too large for an INTEGER", buf);
    if (end == buf || *end) fio_bad_num(buf);
    return (int)v;
}
/* B, O and Z input: digits of the base, the bits of the item */
static unsigned long long fio_in_base(int w, int base, int bytes) {
    char buf[FIO_MAXLINE];
    unsigned long long u = 0, top = bytes == 8 ? ~0ULL : 0xFFFFFFFFULL;
    int i;
    fio_field_in(buf, w);
    for (i = 0; buf[i]; i++) {
        int c = toupper((unsigned char)buf[i]), x;
        if (c == ' ') continue;
        x = c >= '0' && c <= '9' ? c - '0' : c >= 'A' && c <= 'F' ? c - 'A' + 10 : 99;
        if (x >= base) { fio_die(2, "bad digit '%c' in a B, O or Z input field", buf[i]); }
        if (u > (top - (unsigned int)x) / (unsigned int)base) fio_die(2, "READ: %s is too many bits for its item", buf);
        u = u * (unsigned int)base + (unsigned int)x;
    }
    return u;
}

static int fio_in_logical(int w) {
    char buf[FIO_MAXLINE];
    int i = 0;
    fio_field_in(buf, w);
    if (buf[i] == '.') i++;
    if (buf[i] == 'T' || buf[i] == 't') return 1;
    if (buf[i] == 'F' || buf[i] == 'f') return 0;
    if (buf[i] == 0) return 0;             /* all-blank field */
    fio_die(2, "bad LOGICAL input field '%s'", buf);
    return 0;   /* not reached; -fno-builtin hides exit's noreturn */
}

/* F/E/D/G input.  The field is normalised into one string that strtod
 * parses in a single call -- building the string rather than scaling
 * the value keeps the conversion correctly rounded, which is what lets
 * the digits match a reference Fortran after formatting.
 *
 * Rules folded in: D/Q exponent letters mean E; a bare +/- after the
 * mantissa starts an exponent ('1.5+3'); a field with no decimal point
 * has its rightmost `d` mantissa digits taken as fractional; the kP
 * scale factor divides by 10^k, but only when the field itself has no
 * exponent. */
/* A REAL item's text is read to the float nearest it, rounded once: read
 * to a double and narrowed, 1.00000005960464477550 was 3F800000, not
 * 3F800001.  fio_rd_single says the item is REAL or COMPLEX. */
static int fio_rd_single;
static double fio_strtor(const char *s, char **e) {
    return fio_rd_single ? (double)strtof(s, e) : strtod(s, e);
}

static double fio_in_real(int w, int d) {
    char raw[FIO_MAXLINE];
    char mant[FIO_MAXLINE];     /* mantissa digits only, no sign, no point */
    char num[FIO_MAXLINE + 16];
    int i;
    int n;
    int neg = 0;
    int has_point = 0;
    int has_exp = 0;
    int pfrac = 0;              /* mantissa digits after the point so far */
    int expv = 0;
    int esign = 1;
    int intlen;
    int k;

    fio_field_in(raw, w);
    if (!raw[0]) return 0.0;
    { double sv; if (fio_in_infnan(raw, &sv)) return sv; }

    i = 0;
    if (raw[i] == '+') i++;
    else if (raw[i] == '-') { neg = 1; i++; }

    n = 0;
    for (; raw[i] && !has_exp; i++) {
        int c = raw[i];
        if (c == '.') { if (has_point) fio_bad_num(raw); has_point = 1; continue; }
        if (fio_isdigit(c)) {
            if (n < FIO_MAXLINE - 1) mant[n++] = (char)c;
            if (has_point) pfrac++;
            continue;
        }
        if (c == 'E' || c == 'e' || c == 'D' || c == 'd' ||
            c == 'Q' || c == 'q') {
            has_exp = 1;
            if (raw[i + 1] == '+') i++;
            else if (raw[i + 1] == '-') { esign = -1; i++; }
            continue;
        }
        if (c == '+' || c == '-') {         /* bare signed exponent */
            has_exp = 1;
            if (c == '-') esign = -1;
            continue;
        }
        fio_bad_num(raw);
    }
    if (has_exp) {
        if (n > 0 && !raw[i]) fio_bad_num(raw);
        for (; raw[i]; i++) {
            if (!fio_isdigit(raw[i])) fio_bad_num(raw);
            expv = expv * 10 + (raw[i] - '0');
        }
        expv = expv * esign;
    }
    mant[n] = 0;
    if (n == 0) {
        /* no digit before the exponent, or none at all: zero -- ".",
         * "+", "E+00" (FCVS FM110 reads +.E00, and gfortran reads these) */
        return 0.0;
    }

    /* Where does the point go?  Explicit point: pfrac digits are
     * fractional.  No point: the rightmost d are. */
    intlen = has_point ? n - pfrac : n - d;
    if (!has_exp) expv = expv - fio_scale;

    k = 0;
    if (neg) num[k++] = '-';
    if (intlen <= 0) {
        num[k++] = '0';
        num[k++] = '.';
        for (i = intlen; i < 0; i++) num[k++] = '0';
        for (i = 0; i < n; i++) num[k++] = mant[i];
    } else {
        for (i = 0; i < intlen && i < n; i++) num[k++] = mant[i];
        num[k++] = '.';
        for (; i < n; i++) num[k++] = mant[i];
    }
    snprintf(num + k, sizeof num - k, "E%d", expv);
    return fio_strtor(num, 0);
}

/* --- list-directed input --------------------------------------------- */

/* Next list-directed value into fio_ltok.  Returns 0 with the token
 * filled, or 1 for the `/` terminator.  Handles r*c repeats and value
 * lists spanning records.  Null values (`1,,3`) are refused honestly
 * rather than mis-assigned. */
/* List-directed input tokens (13.6).  Values are separated by blanks,
 * a comma (with optional blanks), a slash (which ends the statement),
 * or the end of a record; two separators with nothing between them,
 * or a leading comma, are a NULL value, which leaves the item as it
 * was; r*c is c repeated r times and r* is r nulls.  A quoted constant
 * may hold blanks, commas and slashes, doubles its quote, and may
 * continue onto the next record.  Returns 0 with the token in fio_ltok
 * (fio_l_quoted says whether it was quoted), 1 for the slash, 2 for a
 * null value. */
static int fio_l_nulls;      /* nulls still owed by r* */
static int fio_l_after;      /* a value has been taken since the last separator */
static int fio_l_quoted;

static int fio_list_tok(void) {
    int c;
    int n;

    if (fio_l_nulls > 0) { fio_l_nulls--; return 2; }
    if (fio_l_pending > 0) { fio_l_pending--; fio_l_rep = 1; return 0; }
    fio_l_rep = 0;

    for (;;) {
        if (fio_rpos >= fio_rlen) { fio_next_record(); continue; }
        c = fio_rec[fio_rpos];
        if (c == ' ' || c == '\t') { fio_rpos++; continue; }
        if (c == ',') {
            fio_rpos++;
            if (!fio_l_after) return 2;          /* null value */
            fio_l_after = 0;
            continue;
        }
        break;
    }
    if (c == '/') { fio_rpos++; return 1; }

    n = 0;
    fio_l_quoted = 0;
    /* r* before a quoted constant: 3*'ab c' is that three times, and was
     * taken as text to the first blank, quotes and all */
    {
        int k = fio_rpos, r = 0;
        while (k < fio_rlen && fio_isdigit(fio_rec[k])) { if (r < 100000000) r = r * 10 + (fio_rec[k] - '0'); k++; }
        if (k > fio_rpos && k + 1 < fio_rlen && fio_rec[k] == '*' && (fio_rec[k + 1] == '\'' || fio_rec[k + 1] == '"')) {
            if (r == 0) fio_die(2, "zero repeat count in list-directed input");
            fio_l_pending = r - 1;
            fio_rpos = k + 1;
            c = fio_rec[fio_rpos];
        }
    }
    if (c == '\'' || c == '"') {
        int q = c;
        fio_l_quoted = 1;
        fio_rpos++;
        for (;;) {
            if (fio_rpos >= fio_rlen) { fio_next_record(); continue; }   /* continues on the next record */
            c = fio_rec[fio_rpos++];
            if (c == q) {
                if (fio_rpos < fio_rlen && fio_rec[fio_rpos] == q) { fio_rpos++; }
                else break;
            }
            { if (n >= fio_ltokcap - 1) fio_room(&fio_ltok, &fio_ltokcap, fio_ltok0, n + 2); fio_ltok[n++] = (char)c; }
        }
        fio_ltok[n] = 0;
        fio_l_after = 1;
        return 0;
    }
    while (fio_rpos < fio_rlen) {
        c = fio_rec[fio_rpos];
        if (c == ' ' || c == '\t' || c == ',' || c == '/') break;
        { if (n >= fio_ltokcap - 1) fio_room(&fio_ltok, &fio_ltokcap, fio_ltok0, n + 2); fio_ltok[n++] = (char)c; }
        fio_rpos++;
    }
    fio_ltok[n] = 0;
    fio_l_after = 1;

    /* r*value, or r* for r nulls: unsigned repeat count, then a star. */
    n = 0;
    while (fio_isdigit(fio_ltok[n])) n++;
    if (n > 0 && fio_ltok[n] == '*') {
        int r = (int)strtol(fio_ltok, 0, 10);
        if (r == 0) {
            fio_die(2, "zero repeat count in list-directed input");
        }
        if (fio_ltok[n + 1] == 0) { fio_l_nulls = r - 1; return 2; }
        if (r > 1) fio_l_pending = r - 1;
        memmove(fio_ltok, fio_ltok + n + 1, strlen(fio_ltok + n + 1) + 1);
    }
    return 0;
}

static double fio_list_real(void) {
    char num[FIO_NUMTOK + 1];
    int i;
    int j = 0;
    if (fio_l_quoted || strlen(fio_ltok) >= FIO_NUMTOK) fio_bad_num(fio_ltok);
    for (i = 0; fio_ltok[i]; i++) {
        int c = fio_ltok[i];
        if (c == ' ' || c == '\t') continue;            /* ( 1.0 , 2.0 ): blanks around a part */
        if (c == 'D' || c == 'd' || c == 'Q' || c == 'q') c = 'E';
        num[j++] = (char)c;
    }
    num[j] = 0;
    {
        char *end;
        double v;
        v = fio_strtor(num, &end);
        if (end != num && (*end == '+' || *end == '-') && fio_isdigit(end[1])) {
            /* 1.5+3: an exponent with no letter (13.5.9.2.1) */
            memmove(end + 1, end, strlen(end) + 1);
            *end = 'E';
            v = fio_strtor(num, &end);
        }
        if (end == num || *end) fio_bad_num(fio_ltok);
        return v;
    }
}

/* --- READ entry points ------------------------------------------------ */

/* Begin a READ: its first record is fetched now, so a READ with no
 * items skips one. */
static void fio_rd_setup(const char *fmt, int fmtlen);
static void fio_xrd_begin(int unit, const char *fmt, int fmtlen) {
    fio_init_units();
    fio_ibuf = 0;
    fio_in = fio_resolve(unit, 0);
    fio_form(unit, 0);
    fio_unit = unit;
    fio_action(unit, 0);
    if (unit > 0 && unit < FIO_MAXUNIT) { fio_uunf[unit] = 0; fio_uwrote[unit] = 0; }
    fio_position(fio_in, unit);
    fio_bz = (unit > 0 && unit < FIO_MAXUNIT) ? fio_ubz[unit] : 0;
    fio_rd_setup(fmt, fmtlen);
}

static void fio_xrd_begin_int(char *buf, int len, int nrec, const char *fmt, int fmtlen) {
    fio_init_units();
    fio_in = stdin;
    fio_unit = -1;
    fio_ibuf = buf;
    fio_ilen = len;
    fio_inrec = nrec;
    fio_irec = 0;
    fio_rd_setup(fmt, fmtlen);
}

static void fio_rd_setup(const char *fmt, int fmtlen) {
    if (fio_unit <= 0) fio_bz = 0;
    fio_l_nulls = 0;
    fio_l_after = 0;
    fio_l_quoted = 0;
    fio_reading = 1;
    fio_ldone = 0;
    fio_l_pending = 0;
    fio_gdepth = 0;
    fio_scale = 0;
    fio_rep = 0;
    fio_desc = 0;
    fio_len = 0;
    fio_listed = (fmt == 0);
    fio_fmt = "";
    fio_pos = 0;
    fio_revert = -1;
    fio_since_data = 0;
    if (!fio_listed && fio_fmt_use(fmt, fmtlen) < 0) return;
    if (!fio_listed) {
        while (fio_fmt[fio_pos] == ' ') fio_pos++;
        if (fio_fmt[fio_pos] == '(') { fio_pos++; fio_revert = fio_pos; }   /* inside it: see fio_wr_setup's */
    }
    if (!fio_ibuf && fio_pend[fio_pslot(fio_unit)]) {
        /* the record a non-advancing READ left, where it left it */
        int sl = fio_pslot(fio_unit);
        fio_room(&fio_rec, &fio_reccap, fio_rec0, fio_plen[sl] + 1);
        memcpy(fio_rec, fio_psave[sl], (size_t)fio_plen[sl]);
        fio_rlen = fio_plen[sl];
        fio_rpos = fio_ppos[sl];
        fio_pend[sl] = 0;
        return;
    }
    if (fio_getrec()) {
        fio_die(1, "end of file on READ");
    }
}

/* INTEGER and LOGICAL targets share TY_INT in the compiler, so both
 * arrive here; the format descriptor (or the token's first character,
 * list-directed) says which conversion applies. */
static int fio_list_take(void) {
    int t;
    if (fio_ldone) return 0;
    t = fio_list_tok();
    if (t == 1) fio_ldone = 1;
    return t == 0;
}
/* A LOGICAL, list-directed: T or F, or .T or .F, whatever follows (F77
 * 13.6.1); formatted as an INTEGER is, by its descriptor. */
static void fio_xrd_i(int *p);
static void fio_xrd_l(int *p) {
    const char *t;
    if (!fio_listed) {
        int d = fio_want();
        if (d == 0) return;
        if (d == 'A') { fio_xrd_s((char *)p, (int)sizeof *p); return; }
        if (d != 'L' && d != 'G') fio_no_match("a LOGICAL", d);
        *p = fio_in_logical(fio_w);
        fio_consumed();
        return;
    }
    if (!fio_list_take()) return;
    if (fio_l_quoted) fio_die(2, "READ: '%s' is neither T nor F", fio_ltok);
    t = fio_ltok[0] == '.' ? fio_ltok + 1 : fio_ltok;
    if (*t == 'T' || *t == 't') *p = 1;
    else if (*t == 'F' || *t == 'f') *p = 0;
    else fio_die(2, "READ: '%s' is neither T nor F", fio_ltok);
}
static void fio_xrd_i(int *p) {
    int d;
    if (fio_listed) {
        if (!fio_list_take()) return;
        {
            char *end;
            long v;
            errno = 0;
            v = strtol(fio_ltok, &end, 10);
            if (fio_l_quoted) fio_bad_num(fio_ltok);
            if (errno == ERANGE) fio_die(2, "READ: %s is too large for an INTEGER", fio_ltok);
            if (end == fio_ltok || *end) fio_bad_num(fio_ltok);
            *p = (int)v;
        }
        return;
    }
    d = fio_want();
    if (d == 0) return;
    if (d == 'L') *p = fio_in_logical(fio_w);
    else if (d == 'I' || d == 'G') *p = fio_in_int(fio_w);       /* Gw.d is Iw (F95 10.5.4.1.1): 12 under G4.2 was 0.12, and so 0 */
    else if (d == 'B' || d == 'O' || d == 'Z') *p = (int)fio_in_base(fio_w, d == 'B' ? 2 : d == 'O' ? 8 : 16, 4);
    else if (d == 'A') { fio_xrd_s((char *)p, (int)sizeof *p); return; }   /* text into an INTEGER */
    else fio_no_match("an INTEGER", d);
    fio_consumed();
}

/* fort370: an INTEGER*2 or LOGICAL*1 item, n bytes of storage (issue
 * 10).  A editing takes and gives its n bytes as they lie in storage,
 * as FORTRAN H's does: A2 of an INTEGER*2 is its two characters.  Any
 * other descriptor reads a fullword and keeps its low n bytes, a
 * halfword sign extended -- H keeps 4464 of 70000. */
static void fio_xrd_in(void *p, int n) {
    int t;
    if (!fio_listed && fio_want() == 'A') { fio_xrd_s((char *)p, n); return; }
    t = n == 2 ? *(short *)p : *(unsigned char *)p;     /* a null value leaves it */
    if (n == 1) fio_xrd_l(&t); else fio_xrd_i(&t);
    if (n == 2) *(short *)p = (short)t;
    else *(unsigned char *)p = (unsigned char)t;
}

static void fio_xwr_i(int v);
static void fio_xwr_in(int v, int n) {
    if (fio_listed && n == 2) { fio_list_int(v, 7); return; }
    if (!fio_listed && fio_want() == 'A') {
        short h = (short)v;
        unsigned char c = (unsigned char)v;
        if (n == 2) fio_hol_out(&h, 2);
        else fio_hol_out(&c, 1);
        return;
    }
    fio_xwr_i(v);
}

static void fio_xrd_d(double *p) {
    int d;
    if (fio_listed) {
        int t;
        if (fio_ldone) return;
        t = fio_list_tok();
        if (t == 1) { fio_ldone = 1; return; }
        if (t == 2) return;
        *p = fio_list_real();
        return;
    }
    d = fio_want();
    if (d == 0) return;
    if (d == 'I' || d == 'L') fio_no_match("a REAL", d);
    if (d == 'A') { fio_xrd_s((char *)p, (int)sizeof *p); return; }   /* text into a DOUBLE PRECISION */
    if (d == 'B' || d == 'O' || d == 'Z') {
        unsigned long long u = (unsigned long long)fio_in_base(fio_w, d == 'B' ? 2 : d == 'O' ? 8 : 16, 8);
        memcpy(p, &u, sizeof *p);
    }
    else *p = fio_in_real(fio_w, fio_d);
    fio_consumed();
}

static void fio_rd_r(float *p);
static void fio_xrd_r(float *p) {
    fio_rd_single = 1;
    fio_rd_r(p);
    fio_rd_single = 0;
}
static void fio_rd_r(float *p) {
    int d;
    if (fio_listed) {
        int t;
        if (fio_ldone) return;
        t = fio_list_tok();
        if (t == 1) { fio_ldone = 1; return; }
        if (t == 2) return;
        *p = (float)fio_list_real();
        return;
    }
    d = fio_want();
    if (d == 0) return;
    if (d == 'I' || d == 'L') fio_no_match("a REAL", d);
    if (d == 'A') { fio_xrd_s((char *)p, (int)sizeof *p); return; }   /* text into a REAL */
    if (d == 'B' || d == 'O' || d == 'Z') {
        unsigned int u = (unsigned int)fio_in_base(fio_w, d == 'B' ? 2 : d == 'O' ? 8 : 16, 4);
        memcpy(p, &u, sizeof *p);
    }
    else *p = (float)fio_in_real(fio_w, fio_d);
    fio_consumed();
}

/* CHARACTER input.  Aw: w > len takes the rightmost len characters,
 * w < len left-justifies and blank-fills; a bare A uses len.  Blanks
 * are data here, not squeezed.  List-directed: a quoted token (with
 * '' as the embedded quote) or an unquoted one. */
static void fio_xrd_s(char *p, int len) {
    int d;
    int w;
    int i;
    if (fio_listed) {
        int n;
        int t;
        if (fio_ldone) return;
        t = fio_list_tok();
        if (t == 1) { fio_ldone = 1; return; }
        if (t == 2) return;
        n = (int)strlen(fio_ltok);
        for (i = 0; i < len; i++) p[i] = i < n ? fio_ltok[i] : ' ';
        return;
    }
    d = fio_want();
    if (d == 0) return;
    if (d != 'A' && d != 'G') fio_no_match("a CHARACTER", d);
    w = fio_w > 0 ? fio_w : len;
    if (w >= len) {
        int skip = w - len;
        for (i = 0; i < len; i++) {
            int c = (fio_rpos + skip + i < fio_rlen) ? fio_rec[fio_rpos + skip + i] : ' ';
            p[i] = (char)c;
        }
    } else {
        for (i = 0; i < len; i++) {
            int c = (i < w && fio_rpos + i < fio_rlen) ? fio_rec[fio_rpos + i] : ' ';
            p[i] = (char)c;
        }
    }
    fio_adv_take(w);
    fio_rpos += w;
    fio_consumed();
}

/* COMPLEX input: two edit descriptors, or "(re, im)" list-directed. */
/* A COMPLEX or COMPLEX*16 value, list-directed, once its first token is
 * in fio_ltok: ( re , im ) with blanks anywhere inside, possibly split
 * over records, or a lone real (imaginary part 0). */
static double fio_l_re, fio_l_im;
static void fio_list_cplx_in1(double *re, double *im);
static void fio_list_cplx_in(double *re, double *im) {
    /* r*(re,im): the pair is parsed once -- its token is taken apart in
     * the parsing, and each repeat read the pieces */
    if (!fio_l_rep) fio_list_cplx_in1(&fio_l_re, &fio_l_im);
    *re = fio_l_re; *im = fio_l_im;
}
static void fio_list_cplx_in1(double *re, double *im) {
    if (fio_ltok[0] == '(') {
        /* ( re , im ) with blanks anywhere inside, possibly split
         * over records: gather the text up to the ')' and parse
         * the two numbers out of it. */
        char buf[FIO_NUMTOK];
        int n = 0;
        int i;
        char *comma;
        /* the tokenizer stopped at a blank or comma: pull the rest */
        for (i = 1; fio_ltok[i]; i++) if (n < (int)sizeof buf - 1) buf[n++] = fio_ltok[i];
        while (n == 0 || buf[n - 1] != ')') {
            int c;
            if (fio_rpos >= fio_rlen) { fio_next_record(); continue; }
            c = fio_rec[fio_rpos++];
            if (n < (int)sizeof buf - 1) buf[n++] = (char)c;
        }
        buf[n - 1] = 0;
        comma = strchr(buf, ',');
        if (comma) *comma = 0;
        strcpy(fio_ltok, buf);
        *re = fio_list_real();
        if (comma) { strcpy(fio_ltok, comma + 1); *im = fio_list_real(); }
        else *im = 0.0;
        fio_l_after = 1;
        return;
    }
    *re = fio_list_real();
    *im = 0.0;
}

static void fio_rd_c(float *p);
static void fio_xrd_c(float *p) {
    fio_rd_single = 1;
    fio_rd_c(p);
    fio_rd_single = 0;
}
static void fio_rd_c(float *p) {
    if (fio_listed) {
        int t;
        double re, im;
        if (fio_ldone) return;
        t = fio_list_tok();
        if (t == 1) { fio_ldone = 1; return; }
        if (t == 2) return;
        fio_list_cplx_in(&re, &im);
        p[0] = (float)re;
        p[1] = (float)im;
        return;
    }
    fio_xrd_r(p);
    fio_xrd_r(p + 1);
}

/* COMPLEX*16 input, as f77_rd_c: a READ item and NAMELIST's code 5 */
static void fio_xrd_z(double *p) {
    if (fio_listed) {
        int t;
        double re, im;
        if (fio_ldone) return;
        t = fio_list_tok();
        if (t == 1) { fio_ldone = 1; return; }
        if (t == 2) return;
        fio_list_cplx_in(&re, &im);
        p[0] = re;
        p[1] = im;
        return;
    }
    fio_xrd_d(p);
    fio_xrd_d(p + 1);
}

static void fio_xrd_end(void) {
    if (fio_noadv) {
        /* the record kept for the next READ, unless it ended here */
        int sl = fio_pslot(fio_unit);
        if (!fio_eor) {                    /* at its end too: the next READ meets the end of record */
            free(fio_psave[sl]);
            fio_psave[sl] = (char *)malloc((size_t)fio_rlen + 1);
            memcpy(fio_psave[sl], fio_rec, (size_t)fio_rlen);
            fio_plen[sl] = fio_rlen;
            fio_ppos[sl] = fio_rpos;
            fio_pend[sl] = 1;
        }
        if (fio_sizep) *fio_sizep = fio_size;
        if (fio_eor && !(fio_flags & 12)) {
            /* neither EOR= nor IOSTAT= to take it (F90 9.4.3) */
            fio_flags = 0;
            fio_die(2, "end of record on a READ with ADVANCE='NO'");
        }
    }
}

/* OPEN, CLOSE, REWIND, BACKSPACE, ENDFILE: a statement of one call.  One
 * in a function an I/O list refers to leaves that statement's state. */
#define FIO_STMT(call) do { \
        int of = fio_flags, os = fio_stat, og = fio_in_guard, st; \
        fio_init_units(); \
        fio_flags = fio_flags_next; fio_flags_next = 0; fio_stat = 0; fio_in_guard = 0; \
        FIO_GUARD(call); \
        st = fio_stat; \
        fio_flags = of; fio_stat = os; fio_in_guard = og; \
        return st; \
    } while (0)

static void fio_begin_x(void) {
    if (fio_noadv < 0) fio_die(2, "ADVANCE= is 'YES' or 'NO'");
}

/* --- the entry points ----------------------------------------------------
 *
 * One call begins a statement, one takes each item, one ends it and gives
 * its status (see fio_die). */
int f77_wr_begin(int unit, const char *fmt, int fmtlen) { fio_enter(); FIO_GUARD(fio_begin_x(); fio_xwr_begin(unit, fmt, fmtlen)); return fio_stat; }
int f77_wr_begin_int(char *buf, int len, int nrec, const char *fmt, int fmtlen) { fio_enter(); FIO_GUARD(fio_begin_x(); fio_xwr_begin_int(buf, len, nrec, fmt, fmtlen)); return fio_stat; }
int f77_wu_begin(int unit) { fio_enter(); FIO_GUARD(fio_begin_x(); fio_xwu_begin(unit)); return fio_stat; }
int f77_rd_begin(int unit, const char *fmt, int fmtlen) { fio_enter(); FIO_GUARD(fio_begin_x(); fio_xrd_begin(unit, fmt, fmtlen)); return fio_stat; }
int f77_rd_begin_int(char *buf, int len, int nrec, const char *fmt, int fmtlen) { fio_enter(); FIO_GUARD(fio_begin_x(); fio_xrd_begin_int(buf, len, nrec, fmt, fmtlen)); return fio_stat; }
int f77_ru_begin(int unit) { fio_enter(); FIO_GUARD(fio_ru_begin(unit)); return fio_stat; }
void f77_wr_i(int v) { FIO_GUARD(fio_xwr_i(v)); }
void f77_wr_in(int v, int n) { FIO_GUARD(fio_xwr_in(v, n)); }
void f77_wr_d(double v) { FIO_GUARD(fio_xwr_d(v)); }
void f77_wr_r(float v) { FIO_GUARD(fio_xwr_r(v)); }
void f77_wr_c(float re, float im) { FIO_GUARD(fio_xwr_c(re, im)); }
void f77_wr_z(const double *z) { FIO_GUARD(fio_xwr_z(z)); }
void f77_wr_a(const char *s, int len) { FIO_GUARD(fio_xwr_a(s, len)); }
void f77_wr_l(int v) { FIO_GUARD(fio_xwr_l(v)); }
void f77_wu(const void *p, int n) { FIO_GUARD(fio_xwu(p, n)); }
void f77_ru(void *p, int n) { FIO_GUARD(fio_xru(p, n)); }
void f77_rd_i(int *p) { FIO_GUARD(fio_xrd_i(p)); }
void f77_rd_l(int *p) { FIO_GUARD(fio_xrd_l(p)); }
void f77_rd_in(void *p, int n) { FIO_GUARD(fio_xrd_in(p, n)); }
void f77_rd_d(double *p) { FIO_GUARD(fio_xrd_d(p)); }
void f77_rd_r(float *p) { FIO_GUARD(fio_xrd_r(p)); }
void f77_rd_s(char *p, int len) { FIO_GUARD(fio_xrd_s(p, len)); }
void f77_rd_c(float *p) { FIO_GUARD(fio_xrd_c(p)); }
void f77_rd_z(double *p) { FIO_GUARD(fio_xrd_z(p)); }
int f77_wr_end(void) { FIO_GUARD(fio_xwr_end()); return fio_over(); }
int f77_wu_end(void) { FIO_GUARD(fio_xwu_end()); return fio_over(); }
int f77_rd_end(void) { FIO_GUARD(fio_xrd_end()); return fio_over(); }
int f77_ru_end(void) { return fio_over(); }
/* INQUIRE (IOLENGTH=n) list: the list goes into a record as an
 * unformatted WRITE's does, and only its length is taken. */
void f77_iolen_begin(void) { fio_enter(); fio_ulen = 0; }
int f77_iolen_end(void) { int n = fio_ulen; fio_over(); return n; }

/* --- NAMELIST --------------------------------------------------------- */

/* fort370: READ (u, name) and WRITE (u, name) of a NAMELIST group, as
 * FORTRAN H has them (fort370 issue 4).  The compiler calls
 *
 *     f77_nml_begin(unit, group, glen, reading, flags)
 *     f77_nml_dim(lo, extent)          -- per dimension, before an array
 *     f77_nml_item(name, nlen, code, addr, elen, nelem)   -- per item
 *     r = f77_nml_end()                -- 0, 1 end of file, 2 error
 *
 * Item codes: 1 INTEGER, 2 REAL, 3 DOUBLE PRECISION, 4 COMPLEX,
 * 5 COMPLEX*16, 6 LOGICAL, 7 CHARACTER (elen its length).
 *
 * WRITE writes FORTRAN H's layout: a record " &GROUP", then the items
 * as NAME=value,value,... packed into records, a NAME= or a value with
 * its comma never split, and " &END".  Each record begins with a
 * blank.  H fills 132 columns after it; here a record is as long as
 * the unit's records are (fio_nml_width), so a NAMELIST written to an
 * 80-byte data set can be punched, and read back.  Fields are H's:
 * INTEGER I11, REAL G15.8, DOUBLE PRECISION G23.16 with D for E,
 * zero as 0.0, COMPLEX (re,im) right-justified in 2w+3, LOGICAL T or
 * F; CHARACTER, which H has not, 'text' with each ' doubled.  The
 * digits are this runtime's own, exact.
 *
 * READ looks for &GROUP (or $GROUP) after column 1 of a record,
 * skipping the records before it, and takes what follows up to &END
 * ($END, or /): NAME=, NAME(s,...)= and values separated by commas or
 * blanks, r*value for r of them, r* or an empty place for values left
 * as they are.  It is all read and parsed at f77_nml_begin; each
 * f77_nml_item then stores its own values, so storage changes only in
 * the call that is given its address.  A name that is no item of the
 * group, a subscript out of range and too many values are errors. */

#define NML_MAXDIM 7
static int   nml_unit, nml_reading, nml_flags, nml_status;
static char  nml_grp[32];
static int   nml_ndim, nml_lo[NML_MAXDIM], nml_ext[NML_MAXDIM];
/* writing */
static char  *nml_line, *nml_pend;       /* grown to what a value needs (nml_room) */
static int   nml_linecap, nml_pendcap;
static int   nml_len, nml_width;
static int   nml_npend;
/* reading: the group's text, and the assignments parsed from it */
static char *nml_text;
static int   nml_tlen, nml_tcap;
#define NML_SUB_LB (-2147483647 - 1)     /* a subscript left out before ':' */
struct nml_asg { char name[32]; int nsub; int sub[NML_MAXDIM]; int first, count, used; };
struct nml_val { int start, len, rep; };          /* len 0: a null value */
static struct nml_asg *nml_asg;
static int   nml_nasg, nml_casg;
static struct nml_val *nml_val;
static int   nml_nval, nml_cval;
static char  nml_err[96];

/* The length of the unit's records, for the width of what WRITE packs
 * into them: 133 where nothing says (H's 132 columns and the blank). */
static int fio_nml_width(int unit) {
    (void)unit;
    return 133;
}

static void nml_room(char **b, int *cap, int n) {
    if (n <= *cap) return;
    n += FIO_MAXLINE;
    *b = (char *)realloc(*b, (size_t)n);
    if (!*b) fio_die(2, "out of memory for a NAMELIST record");
    *cap = n;
}

static void nml_record(const char *s, int n) {
    if (nml_status) return;
    f77_io_flags(nml_flags);
    f77_wr_begin(nml_unit, "(A)", 3);
    f77_wr_a(s, n);
    nml_status = f77_wr_end();
}

static void nml_flush(void) {
    if (nml_len > 1) nml_record(nml_line, nml_len);
    nml_line[0] = ' ';
    nml_len = 1;
}

/* One unit of output: a NAME= or a value with its comma. */
static void nml_put(const char *s, int n) {
    if (nml_len > 1 && nml_len + n > nml_width) nml_flush();
    nml_room(&nml_line, &nml_linecap, nml_len + n);
    memcpy(nml_line + nml_len, s, (size_t)n);
    nml_len += n;
}

/* A value waits for the next, which says whether a comma follows it. */
static void nml_put_pending(int comma) {
    if (nml_npend < 0) return;
    if (comma) nml_pend[nml_npend++] = ',';
    nml_put(nml_pend, nml_npend);
    nml_npend = -1;
}

static void nml_value(const char *s, int n) {
    nml_put_pending(1);
    nml_room(&nml_pend, &nml_pendcap, n + 1);             /* and its comma */
    memcpy(nml_pend, s, (size_t)n);
    nml_npend = n;
}

/* A value formatted by this runtime's own editing, into buf (w wide). */
static void nml_fmt(char *buf, int w, const char *fmt, int code, const void *p) {
    f77_wr_begin_int(buf, w, 1, fmt, -1);
    if (code == 1) f77_wr_i(*(const int *)p);
    else if (code == 2) f77_wr_r(*(const float *)p);
    else f77_wr_d(*(const double *)p);
    f77_wr_end();
    buf[w] = 0;
}

/* REAL (w 15) or DOUBLE PRECISION (w 23) as H writes it. */
static void nml_real(char *buf, double v, int dbl) {
    int w = dbl ? 23 : 15;
    int i;
    if (v == 0.0) {
        memset(buf, ' ', (size_t)w);
        memcpy(buf + 1, "0.0", 3);
        buf[w] = 0;
        return;
    }
    if (dbl) {
        nml_fmt(buf, w, "(G23.16)", 3, &v);
        for (i = 0; i < w; i++) if (buf[i] == 'E') buf[i] = 'D';
    } else {
        float r = (float)v;
        nml_fmt(buf, w, "(G15.8)", 2, &r);
    }
}

/* s without its leading blanks, and but for a zero (0.0 and its
 * padding, as H has it) its trailing ones, appended to out */
static int nml_trim_cat(char *out, int n, const char *s) {
    int a = 0, b = (int)strlen(s);
    while (a < b && s[a] == ' ') a++;
    if (!(b - a >= 3 && memcmp(s + a, "0.0", 3) == 0 && (a + 3 == b || s[a + 3] == ' ')))
        while (b > a && s[b - 1] == ' ') b--;
    memcpy(out + n, s + a, (size_t)(b - a));
    return n + (b - a);
}

void f77_nml_begin(int unit, const char *grp, int glen, int reading, int flags);
void f77_nml_dim(int lo, int ext);
void f77_nml_item(const char *name, int nlen, int code, void *addr, int elen, int nelem);
int f77_nml_end(void);

static void nml_text_add(const char *s, int n) {
    if (nml_tlen + n + 2 > nml_tcap) {
        int cap = nml_tcap ? nml_tcap * 2 : 4096;
        char *t;
        while (cap < nml_tlen + n + 2) cap *= 2;
        t = (char *)realloc(nml_text, (size_t)cap);
        if (!t) { f77_die("out of storage for a NAMELIST"); }
        nml_text = t;
        nml_tcap = cap;
    }
    memcpy(nml_text + nml_tlen, s, (size_t)n);
    nml_tlen += n;
    nml_text[nml_tlen] = 0;
}

static void nml_fail(const char *what) {
    if (nml_status == 0) {
        nml_status = 2;
        strncpy(nml_err, what, sizeof nml_err - 1);
        nml_err[sizeof nml_err - 1] = 0;
    }
}

static void nml_need_val(void) {
    struct nml_val *t;
    if (nml_nval < nml_cval) return;
    nml_cval = nml_cval ? nml_cval * 2 : 64;
    t = (struct nml_val *)realloc(nml_val, sizeof *nml_val * (size_t)nml_cval);
    if (!t) { f77_die("out of storage for a NAMELIST"); }
    nml_val = t;
}

static void nml_need_asg(void) {
    struct nml_asg *t;
    if (nml_nasg < nml_casg) return;
    nml_casg = nml_casg ? nml_casg * 2 : 16;
    t = (struct nml_asg *)realloc(nml_asg, sizeof *nml_asg * (size_t)nml_casg);
    if (!t) { f77_die("out of storage for a NAMELIST"); }
    nml_asg = t;
}

static int nml_namech(int c) { return isalnum((unsigned char)c) || c == '_' || c == '$' || c == '@' || c == '#'; }

/* Is the text at i a NAME= or NAME(...)= ?  Its end (past the =) in *end. */
static int nml_is_name(int i, int *end) {
    int j = i;
    if (j >= nml_tlen || !isalpha((unsigned char)nml_text[j])) return 0;
    while (j < nml_tlen && nml_namech(nml_text[j])) j++;
    while (j < nml_tlen && nml_text[j] == ' ') j++;
    if (j < nml_tlen && nml_text[j] == '(') {
        while (j < nml_tlen && nml_text[j] != ')') j++;
        if (j >= nml_tlen) return 0;
        j++;
        while (j < nml_tlen && nml_text[j] == ' ') j++;
    }
    if (j < nml_tlen && nml_text[j] == '=') { *end = j + 1; return 1; }
    return 0;
}

/* H writes a positive exponent with a blank for its sign, 0.5E 10:
 * a blank after the E or D of a number, before its digits, is a +. */
static int nml_exp_blank(int j) {
    int k;
    if (j < 2 || j + 1 >= nml_tlen) return 0;
    k = toupper((unsigned char)nml_text[j - 1]);
    if (k != 'E' && k != 'D') return 0;
    if (!isdigit((unsigned char)nml_text[j - 2]) && nml_text[j - 2] != '.') return 0;
    return isdigit((unsigned char)nml_text[j + 1]);
}

static void nml_parse(void) {
    int i = 0;
    struct nml_asg *a = 0;
    int sep = 1;                 /* a separator was the last thing seen */
    nml_nasg = 0;
    nml_nval = 0;
    while (i < nml_tlen && nml_status == 0) {
        int c = nml_text[i];
        int end;
        if (c == ' ') { i++; continue; }
        if (c == ',') {
            if (sep && a) {             /* an empty place: a null value */
                nml_need_val();
                nml_val[nml_nval].start = i; nml_val[nml_nval].len = 0; nml_val[nml_nval].rep = 1;
                nml_nval++; a->count++;
            }
            sep = 1;
            i++;
            continue;
        }
        if (nml_is_name(i, &end)) {
            int j = i, k = 0;
            nml_need_asg();
            a = &nml_asg[nml_nasg++];
            while (j < nml_tlen && nml_namech(nml_text[j]) && k < 31) a->name[k++] = (char)toupper((unsigned char)nml_text[j++]);
            a->name[k] = 0;
            while (j < nml_tlen && nml_namech(nml_text[j])) j++;
            while (j < nml_tlen && nml_text[j] == ' ') j++;
            a->nsub = 0;
            if (nml_text[j] == '(') {
                j++;
                for (;;) {
                    char *e;
                    long v;
                    while (nml_text[j] == ' ') j++;
                    if (nml_text[j] == ':') {
                        /* (:hi): from the dimension's lower bound */
                        v = NML_SUB_LB;
                        e = nml_text + j;
                    } else {
                        v = strtol(nml_text + j, &e, 10);
                        if (e == nml_text + j) { nml_fail("a subscript is no integer"); return; }
                    }
                    if (a->nsub < NML_MAXDIM) a->sub[a->nsub++] = (int)v;
                    j = (int)(e - nml_text);
                    while (nml_text[j] == ' ') j++;
                    if (nml_text[j] == ':') {
                        /* a section lo:hi names where the values start; they
                         * go on in array element order, so only a stride of 1
                         * is taken */
                        j++;
                        while (j < nml_tlen && nml_text[j] != ',' && nml_text[j] != ')') {
                            if (nml_text[j] == ':') {
                                char *e2;
                                if (strtol(nml_text + j + 1, &e2, 10) != 1) { nml_fail("a section with a stride other than 1 is not supported"); return; }
                            }
                            j++;
                        }
                    }
                    if (nml_text[j] == ',') { j++; continue; }
                    break;
                }
            }
            a->first = nml_nval;
            a->count = 0;
            a->used = 0;
            i = end;
            sep = 1;
            continue;
        }
        if (!a) { nml_fail("a value before the first NAME="); return; }
        {
            /* one value: up to a separator, outside quotes and parentheses */
            int s = i, rep = 1, depth = 0, q = 0;
            int j = i;
            while (j < nml_tlen && isdigit((unsigned char)nml_text[j])) j++;
            if (j > i && j < nml_tlen && nml_text[j] == '*') {
                rep = atoi(nml_text + i);
                if (rep <= 0) { nml_fail("a repeat count is not positive"); return; }
                s = j + 1;
            }
            j = s;
            while (j < nml_tlen) {
                int d = nml_text[j];
                if (q) { if (d == q) { if (j + 1 < nml_tlen && nml_text[j + 1] == q) j++; else q = 0; } j++; continue; }
                if (d == '\'' || d == '"') { q = d; j++; continue; }
                if (d == '(') depth++;
                else if (d == ')') depth--;
                else if (d == ' ' && nml_exp_blank(j)) nml_text[j] = '+';
                else if (depth <= 0 && (d == ',' || d == ' ')) break;
                j++;
            }
            nml_need_val();
            nml_val[nml_nval].start = s;
            nml_val[nml_nval].len = j - s;         /* r* alone: a null, r times */
            nml_val[nml_nval].rep = rep;
            nml_nval++;
            a->count++;
            i = j;
            sep = 0;
        }
    }
}

/* The group's text: from the record that starts &GROUP, after it, up
 * to &END.  Returns 1 at an end of file before or inside the group, 2
 * when a record cannot be read (both only where the statement takes them). */
static int nml_read_group(void) {
    char *rec = 0;
    int in = 0;
    int col1 = 0;                                    /* the group began in column 1: F90's records, read whole */
    int glen = (int)strlen(nml_grp);
    nml_tlen = 0;
    nml_text_add("", 0);
    for (;;) {
        int r, i, n;
        f77_io_flags(nml_flags);
        f77_rd_begin(nml_unit, "(A)", 3);
        n = fio_rlen + 1;                            /* the whole record, a blank after it */
        free(rec);
        rec = (char *)malloc((size_t)n + 4);
        if (!rec) { f77_die("out of storage for a NAMELIST"); }
        f77_rd_s(rec, n);
        r = f77_rd_end();
        if (r) { free(rec); return r; }
        while (n > 1 && rec[n - 1] == ' ') n--;
        i = col1 ? 0 : 1;                            /* column 1 is not read, as on H */
        if (!in) {
            int k;
            if (rec[0] == '&' || rec[0] == '$') { i = 0; col1 = 1; }   /* but a group there is F90's */
            while (i < n && rec[i] == ' ') i++;
            if (i >= n || (rec[i] != '&' && rec[i] != '$')) continue;
            for (k = 0; k < glen; k++)
                if (i + 1 + k >= n || toupper((unsigned char)rec[i + 1 + k]) != nml_grp[k]) break;
            if (k < glen || (i + 1 + glen < n && nml_namech(rec[i + 1 + glen]))) continue;
            in = 1;
            i = i + 1 + glen;
        }
        /* look for the end in this record, outside quotes */
        {
            int j, q = 0;
            for (j = i; j < n; j++) {
                int c = rec[j];
                if (q) { if (c == q) q = 0; continue; }
                if (c == '\'' || c == '"') { q = c; continue; }
                if (c == '!') { n = j; break; }      /* a comment to the record's end (Fortran 95, 10.9.1.6) */
                if (c == '/' || ((c == '&' || c == '$') && j + 3 < n &&
                    toupper((unsigned char)rec[j + 1]) == 'E' && toupper((unsigned char)rec[j + 2]) == 'N' &&
                    toupper((unsigned char)rec[j + 3]) == 'D')) {
                    nml_text_add(rec + i, j - i);
                    free(rec);
                    return 0;
                }
            }
            nml_text_add(rec + i, n - i);
            nml_text_add(" ", 1);
        }
    }
}

void f77_nml_begin(int unit, const char *grp, int glen, int reading, int flags) {
    int k;
    nml_unit = unit;
    nml_reading = reading;
    nml_flags = flags;
    fio_flags_next = 0;
    nml_status = 0;
    nml_ndim = 0;
    nml_err[0] = 0;
    if (glen > 31) glen = 31;
    for (k = 0; k < glen; k++) nml_grp[k] = (char)toupper((unsigned char)grp[k]);
    nml_grp[glen] = 0;
    if (!reading) {
        char hdr[40];
        hdr[0] = ' ';
        hdr[1] = '&';
        memcpy(hdr + 2, nml_grp, (size_t)glen);
        nml_record(hdr, glen + 2);
        nml_width = fio_nml_width(unit);
        if (nml_width < 20) nml_width = 20;
        if (nml_width > FIO_MAXLINE) nml_width = FIO_MAXLINE;
        nml_room(&nml_line, &nml_linecap, FIO_MAXLINE);
        nml_line[0] = ' ';
        nml_len = 1;
        nml_npend = -1;
        return;
    }
    nml_nasg = 0;
    nml_nval = 0;
    if ((k = nml_read_group()) != 0) { nml_status = k; return; }
    nml_parse();
}

void f77_nml_dim(int lo, int ext) {
    if (nml_ndim < NML_MAXDIM) { nml_lo[nml_ndim] = lo; nml_ext[nml_ndim] = ext; nml_ndim++; }
}

/* One value of the input into element p of an item. */
static void nml_store(const struct nml_val *v, int code, char *p, int elen) {
    const char *s = nml_text + v->start;
    int n = v->len;
    if (code == 6) {
        int i = 0, lv = 0;
        if (i < n && s[i] == '.') i++;
        if (i < n && toupper((unsigned char)s[i]) == 'T') lv = 1;
        else if (i < n && toupper((unsigned char)s[i]) == 'F') lv = 0;
        else nml_fail("a LOGICAL value is not T or F");
        if (elen == 1) *(unsigned char *)p = (unsigned char)lv;
        else if (elen == 2) *(short *)p = (short)lv;
        else *(int *)p = lv;
        return;
    }
    if (code == 7) {
        int i = 0, k = 0, q;
        if (n < 1 || (s[0] != '\'' && s[0] != '"')) { nml_fail("a CHARACTER value is not in quotes"); return; }
        q = s[0];
        for (i = 1; i < n; i++) {
            if (s[i] == q) { if (i + 1 < n && s[i + 1] == q) i++; else break; }
            if (k < elen) p[k++] = s[i];
        }
        while (k < elen) p[k++] = ' ';
        return;
    }
    {
        char buf[FIO_MAXLINE];
        int r;
        if (n >= FIO_MAXLINE) n = FIO_MAXLINE - 1;
        memcpy(buf, s, (size_t)n);
        buf[n] = 0;
        f77_io_flags(7);
        f77_rd_begin_int(buf, n, 1, 0, 0);
        if (code == 1) {
            int t = 0;
            f77_rd_i(&t);
            if (elen == 1) *(unsigned char *)p = (unsigned char)t;
            else if (elen == 2) *(short *)p = (short)t;
            else *(int *)p = t;
        }
        else if (code == 2) f77_rd_r((float *)p);
        else if (code == 3) f77_rd_d((double *)p);
        else if (code == 4) f77_rd_c((float *)p);
        else f77_rd_z((double *)p);
        r = f77_rd_end();
        if (r != 0) nml_fail("a value is no number");
    }
}

void f77_nml_item(const char *name, int nlen, int code, void *addr, int elen, int nelem) {
    char nm[32];
    int k, size;
    if (nlen > 31) nlen = 31;
    for (k = 0; k < nlen; k++) nm[k] = (char)toupper((unsigned char)name[k]);
    nm[nlen] = 0;
    size = code == 1 || code == 6 ? (elen > 0 ? elen : 4) : code == 2 ? 4 : code == 3 || code == 4 ? 8 : code == 5 ? 16 : elen;
    if (!nml_reading) {
        char buf[64];
        char eq[40];
        int e;
        memcpy(eq, nm, (size_t)nlen);
        eq[nlen] = '=';
        nml_put_pending(1);
        nml_put(eq, nlen + 1);
        for (e = 0; e < nelem; e++) {
            char *p = (char *)addr + (long)e * size;
            if (code == 1) {
                int iv = elen == 1 ? *(const unsigned char *)p : elen == 2 ? *(const short *)p : *(const int *)p;
                nml_fmt(buf, 11, "(I11)", 1, &iv); nml_value(buf, 11);
            }
            else if (code == 2) { nml_real(buf, *(float *)p, 0); nml_value(buf, 15); }
            else if (code == 3) { nml_real(buf, *(double *)p, 1); nml_value(buf, 23); }
            else if (code == 4 || code == 5) {
                char out[80], part[32];
                int n = 0, w = code == 5 ? 49 : 33, pad;
                double re = code == 5 ? ((double *)p)[0] : ((float *)p)[0];
                double im = code == 5 ? ((double *)p)[1] : ((float *)p)[1];
                out[n++] = '(';
                nml_real(part, re, code == 5);
                n = nml_trim_cat(out, n, part);
                out[n++] = ',';
                nml_real(part, im, code == 5);
                n = nml_trim_cat(out, n, part);
                out[n++] = ')';
                pad = w - n;
                if (pad > 0) { memmove(out + pad, out, (size_t)n); memset(out, ' ', (size_t)pad); n = w; }
                nml_value(out, n);
            }
            else if (code == 6) {
                int lv = elen == 1 ? *(const unsigned char *)p : elen == 2 ? *(const short *)p : *(const int *)p;
                nml_value(lv ? "T" : "F", 1);
            }
            else {
                char *out = (char *)malloc((size_t)elen * 2 + 2);   /* every one a quote */
                int n = 0, i;
                if (!out) fio_die(2, "out of memory for a NAMELIST value");
                out[n++] = '\'';
                for (i = 0; i < elen; i++) {
                    out[n++] = p[i];
                    if (p[i] == '\'') out[n++] = '\'';
                }
                out[n++] = '\'';
                nml_value(out, n);
                free(out);
            }
        }
        nml_ndim = 0;
        return;
    }
    if (nml_status == 0) {
        int a;
        for (a = 0; a < nml_nasg && nml_status == 0; a++) {
            struct nml_asg *g = &nml_asg[a];
            int el = 0, v;
            if (strcmp(g->name, nm) != 0) continue;
            g->used = 1;
            if (g->nsub > 0) {
                int stride = 1, d;
                if (g->nsub != nml_ndim) { nml_fail("the subscripts do not match the array"); break; }
                for (d = 0; d < g->nsub; d++) {
                    int s = g->sub[d] == NML_SUB_LB ? 0 : g->sub[d] - nml_lo[d];
                    if (s < 0 || s >= nml_ext[d]) { nml_fail("a subscript is out of range"); break; }
                    el += s * stride;
                    stride *= nml_ext[d];
                }
                if (nml_status) break;
            }
            for (v = g->first; v < g->first + g->count && nml_status == 0; v++) {
                int r;
                for (r = 0; r < nml_val[v].rep; r++) {
                    if (el >= nelem) { nml_fail("more values than the item has elements"); break; }
                    if (nml_val[v].len > 0) nml_store(&nml_val[v], code, (char *)addr + (long)el * size, elen);
                    el++;
                }
            }
        }
    }
    nml_ndim = 0;
}

int f77_nml_end(void) {
    if (!nml_reading) {
        nml_put_pending(0);
        nml_flush();
        nml_record(" &END", 5);
        return nml_status;
    }
    if (nml_status == 0) {
        int a;
        for (a = 0; a < nml_nasg; a++)
            if (!nml_asg[a].used) {
                char m[96];
                sprintf(m, "%s is no item of the NAMELIST", nml_asg[a].name);
                nml_fail(m);
                break;
            }
    }
    if (nml_status == 2 && !(nml_flags & 6)) {
        f77_die("NAMELIST &%s on unit %d: %s", nml_grp, nml_unit, nml_err);
    }
    return nml_status;
}

/* --- ** with an INTEGER exponent -------------------------------------- */

/* Binary exponentiation, the same shape gcc's __builtin_powi uses, so
 * rounding of the multiply chain matches a reference compiler's.  A
 * negative INTEGER exponent follows F77 integer division: 1/I**n,
 * which is 0 for |I| > 1.  Real bases take the reciprocal at the end
 * (one rounding, like powi). */
int f77_ipow(int a, int n) {
    int r;
    if (n < 0) {
        if (a == 1) return 1;
        if (a == -1) return (n & 1) ? -1 : 1;
        return 0;               /* |a| > 1 truncates; 0**negative is 0 */
    }
    r = 1;
    while (n > 0) {
        if (n & 1) r = r * a;
        n = n >> 1;
        if (n) a = a * a;       /* not past the last bit, where it may overflow */
    }
    return r;
}

/* The largest REAL and DOUBLE PRECISION magnitudes, a little under. */
#define F77_RHUGE 3.40e38
#define F77_DHUGE 1.79e308

/* Whether |x*y| stays at or under huge: x*y is safe without asking
 * when both are under 1e18, in any format. */
static int fio_pow_fits(double x, double y, double huge) {
    if (x < 0.0) x = -x;
    if (y < 0.0) y = -y;
    if (x <= 1e18 && y <= 1e18) return 1;
    return x <= 1.0 || y <= huge / x;
}

/* a**m.  With big, it stops and sets *big when a product would exceed
 * huge, rather than overflow. */
static double fio_dpow_u(double a, unsigned int m, int *big) {
    double r = 1.0;
    for (;;) {
        if (m & 1u) {
            if (big && !fio_pow_fits(r, a, F77_DHUGE)) { *big = 1; return 0.0; }
            r = r * a;
        }
        m = m >> 1;
        if (!m) return r;
        if (big && !fio_pow_fits(a, a, F77_DHUGE)) { *big = 1; return 0.0; }
        a = a * a;
    }
}

static float fio_rpow_u(float a, unsigned int m, int *big) {
    float r = 1.0f;
    for (;;) {
        if (m & 1u) {
            if (big && !fio_pow_fits(r, a, F77_RHUGE)) { *big = 1; return 0.0f; }
            r = r * a;
        }
        m = m >> 1;
        if (!m) return r;
        if (big && !fio_pow_fits(a, a, F77_RHUGE)) { *big = 1; return 0.0f; }
        a = a * a;
    }
}

/* A negative exponent is 1/a**-n; when a**-n is too large to hold but
 * its reciprocal is not too small (16.0**(-65), the smallest HFP
 * number), it is (1/a)**-n instead. */
double f77_dpow_i(double a, int n) {
    unsigned int m;
    int big = 0;
    double r;
    if (n >= 0) return fio_dpow_u(a, (unsigned int)n, 0);
    m = (unsigned int)0 - (unsigned int)n;
    r = fio_dpow_u(a, m, &big);
    return big ? fio_dpow_u(1.0 / a, m, 0) : 1.0 / r;
}

float f77_rpow_i(float a, int n) {
    unsigned int m;
    int big = 0;
    float r;
    if (n >= 0) return fio_rpow_u(a, (unsigned int)n, 0);
    m = (unsigned int)0 - (unsigned int)n;
    r = fio_rpow_u(a, m, &big);
    return big ? fio_rpow_u(1.0f / a, m, 0) : 1.0f / r;
}

/* --- OPEN / CLOSE / REWIND -------------------------------------------- */

/* OPEN (u, FILE='name' [, STATUS='OLD'|'NEW'|'UNKNOWN']).
 * Sequential formatted access, the only kind this runtime does.
 *   OLD:     the file must exist ("r+", read-only "r" as fallback).
 *   NEW:     the file must NOT exist; created "w+".
 *   UNKNOWN: OLD if it exists (no truncation!), otherwise NEW.
 * An OPEN on an already-open unit closes it first. */
/* OPEN.  Returns 0, or 2 for a failure the statement can recover from
 * (ERR=/IOSTAT= present); otherwise a failure is fatal here. */
/* OPEN's Fortran 90 specifiers, given before f77_open (f77_open_f90):
 * POSITION= ('APPEND' starts at the end), ACTION= (checked), PAD=
 * ('YES' only), DELIM= (list-directed CHARACTER output delimited). */
static const char *fio_o_pos, *fio_o_act, *fio_o_pad, *fio_o_delim;
static int fio_o_poslen, fio_o_actlen, fio_o_padlen, fio_o_delimlen;
void f77_open_f90(const char *pos, int poslen, const char *act, int actlen,
                  const char *pad, int padlen, const char *delim, int delimlen) {
    fio_o_pos = pos; fio_o_poslen = poslen; fio_o_act = act; fio_o_actlen = actlen;
    fio_o_pad = pad; fio_o_padlen = padlen; fio_o_delim = delim; fio_o_delimlen = delimlen;
}
static int fio_str_is(const char *s, int n, const char *want);
static void fio_xclose(int unit, const char *status, int slen);
static void fio_xopen(int unit, const char *name, int nlen,
             const char *status, int slen,
             const char *access, int alen,
             const char *form, int fmlen,
             const char *blank, int blen,
             int recl) {
    FILE *f = 0;
    char nm[FIO_MAXNAME];
    int direct;
    int unf;
    int scratch, bz;
    int act = 0, posn = 0, delim = 0, ro = 0;
    const char *o_pos = fio_o_pos, *o_act = fio_o_act, *o_pad = fio_o_pad, *o_delim = fio_o_delim;

    fio_o_pos = fio_o_act = fio_o_pad = fio_o_delim = 0;     /* this OPEN's, whatever comes of it */
    if (unit <= 0 || unit >= FIO_MAXUNIT || unit == 5 || unit == 6) {
        fio_die(2, "cannot OPEN unit %d", unit);
    }
    direct = (access && alen > 0 && fio_str_is(access, alen, "DIRECT"));
    unf = (form && fmlen > 0) ? fio_str_is(form, fmlen, "UNFORMATTED") : direct;
    /* a value that is neither of the two was the default: ACCESS='STREAM'
     * (Fortran 2003) opened a sequential file */
    if ((access && alen > 0 && !direct && !fio_str_is(access, alen, "SEQUENTIAL")) ||
        (form && fmlen > 0 && !unf && !fio_str_is(form, fmlen, "FORMATTED"))) {
        int isacc = access && alen > 0 && !direct && !fio_str_is(access, alen, "SEQUENTIAL");
        fio_die(2, "OPEN %s='%.*s' is not supported", isacc ? "ACCESS" : "FORM",
                isacc ? alen : fmlen, isacc ? access : form);
    }
    scratch = (status && slen > 0 && fio_str_is(status, slen, "SCRATCH"));
    if (direct && recl <= 0) {
        fio_die(2, "OPEN ACCESS='DIRECT' needs RECL=");
    }
    if (nlen > 0 && name) {
        while (nlen > 0 && name[nlen - 1] == ' ') nlen--;         /* Fortran pads: before the length is judged */
        if (nlen >= FIO_MAXNAME) {
            fio_die(2, "FILE= names more than %d characters in OPEN", FIO_MAXNAME - 1);
        }
        memcpy(nm, name, nlen);
        nm[nlen] = 0;
    } else {
        snprintf(nm, sizeof nm, "fort.%d", unit);
    }

    /* every specifier is looked at before any file is */
    bz = blank && blen > 0 && fio_str_is(blank, blen, "ZERO");
    if (blank && blen > 0 && !bz && !fio_str_is(blank, blen, "NULL")) fio_die(2, "OPEN BLANK= is NULL or ZERO");
    if (o_act && fio_o_actlen > 0) {
        if (fio_str_is(o_act, fio_o_actlen, "READ")) act = 1;
        else if (fio_str_is(o_act, fio_o_actlen, "WRITE")) act = 2;
        else if (!fio_str_is(o_act, fio_o_actlen, "READWRITE")) fio_die(2, "OPEN ACTION= is READ, WRITE or READWRITE");
    }
    if (o_pos && fio_o_poslen > 0) {
        if (fio_str_is(o_pos, fio_o_poslen, "APPEND")) posn = 2;
        else if (fio_str_is(o_pos, fio_o_poslen, "REWIND")) posn = 1;
        else if (!fio_str_is(o_pos, fio_o_poslen, "ASIS")) fio_die(2, "OPEN POSITION= is ASIS, REWIND or APPEND");
    }
    if (o_pad && fio_o_padlen > 0 && !fio_str_is(o_pad, fio_o_padlen, "YES")) fio_die(2, "OPEN PAD='NO' is not supported");
    if (o_delim && fio_o_delimlen > 0) {
        if (fio_str_is(o_delim, fio_o_delimlen, "APOSTROPHE")) delim = '\'';
        else if (fio_str_is(o_delim, fio_o_delimlen, "QUOTE")) delim = '"';
        else if (!fio_str_is(o_delim, fio_o_delimlen, "NONE")) fio_die(2, "OPEN DELIM= is APOSTROPHE, QUOTE or NONE");
    }
    if (scratch && nlen > 0 && name) fio_die(2, "OPEN STATUS='SCRATCH' has no FILE=");

    if (fio_ufile[unit]) {
        /* Reconnecting the same file changes its attributes only. */
        if (strcmp(fio_uname(unit), nm) == 0 && !scratch) {
            fio_udirect[unit] = direct; fio_uunf[unit] = unf; fio_urecl[unit] = recl;
            fio_uform[unit] = unf ? 2 : 1;
            fio_ubz[unit] = bz;
            if (o_delim) fio_udelim[unit] = delim;
            return;
        }
        fio_xclose(unit, 0, 0);          /* as if by CLOSE (F77 12.10.1.1) */
    }
    if (scratch) {
        f = tmpfile();
        if (!f) { fio_die(2, "OPEN cannot create a scratch file"); }
    } else if (status && slen > 0 && fio_str_is(status, slen, "OLD")) {
        f = fio_open_old(nm, &ro);
        if (!f) {
            fio_die(2, "OPEN STATUS='OLD': no such file '%s'", nm);
        }
    } else if (status && slen > 0 && fio_str_is(status, slen, "NEW")) {
        f = fopen(nm, "r");
        if (f) {
            fclose(f);
            fio_die(2, "OPEN STATUS='NEW': '%s' already exists", nm);
        }
        f = fopen(nm, "w+");
        if (!f) {
            fio_die(2, "OPEN cannot create '%s'", nm);
        }
    } else if (status && slen > 0 && fio_str_is(status, slen, "REPLACE")) {
        f = fopen(nm, "w+");                 /* Fortran 90: a new file, an old one deleted first */
        if (!f) {
            fio_die(2, "OPEN cannot create '%s'", nm);
        }
    } else if (!status || slen <= 0 ||
               fio_str_is(status, slen, "UNKNOWN")) {
        f = fio_open_old(nm, &ro);
        if (!f) f = fopen(nm, "w+");
        if (!f) {
            fio_die(2, "OPEN cannot open '%s'", nm);
        }
    } else {
        fio_die(2, "OPEN STATUS value is not supported");
    }
    if (ro && act != 1) {
        if (o_act && fio_o_actlen > 0) { fclose(f); fio_die(2, "OPEN ACTION='%s': '%s' can only be read", act == 2 ? "WRITE" : "READWRITE", nm); }
        act = 1;
    }
    fio_ufile[unit] = f;
    fio_udelim[unit] = delim;
    fio_uaction[unit] = act;
    fio_uposn[unit] = posn;
    if (posn == 2) fseek(f, 0, SEEK_END);
    fio_pend[unit] = 0;
    fio_uaeof[unit] = 0;
    fio_uwrote[unit] = 0;
    fio_uform[unit] = unf ? 2 : 1;
    fio_exit_set();
    fio_set_uname(unit, scratch ? "" : nm);
    fio_uend[unit] = -1;
    fio_udirect[unit] = direct;
    fio_uunf[unit] = unf;
    fio_urecl[unit] = recl;
    fio_ubz[unit] = bz;
}

int f77_open(int unit, const char *name, int nlen, const char *status, int slen, const char *access, int alen,
             const char *form, int fmlen, const char *blank, int blen, int recl) {
    FIO_STMT(fio_xopen(unit, name, nlen, status, slen, access, alen, form, fmlen, blank, blen, recl));
}

/* CLOSE (u [, STATUS='KEEP'|'DELETE']).  Closing a unit that is not
 * open is permitted and does nothing, as the standard says. */
static void fio_xclose(int unit, const char *status, int slen) {
    int del;
    fio_pend[fio_pslot(unit)] = 0;          /* a non-advancing READ's record given up */
    del = (status && slen > 0 && fio_str_is(status, slen, "DELETE"));
    if (status && slen > 0 && !del && !fio_str_is(status, slen, "KEEP")) {
        fio_die(2, "CLOSE STATUS='%.*s' is not supported", slen, status);
    }
    if (unit < 0 || unit >= FIO_MAXUNIT || !fio_ufile[unit]) return;
    if (status && slen > 0 && !del && !fio_unamep[unit]) fio_die(2, "CLOSE STATUS='KEEP' of a scratch file");
    fio_cut(unit, fio_ufile[unit]);
    fclose(fio_ufile[unit]);
    fio_ufile[unit] = 0;
    fio_uend[unit] = -1;
    if (del && fio_unamep[unit]) remove(fio_uname(unit));
    fio_set_uname(unit, "");
}
int f77_close(int unit, const char *status, int slen) { FIO_STMT(fio_xclose(unit, status, slen)); }

/* --- INQUIRE ------------------------------------------------------------
 *
 * f77_inquire looks the unit (or file) up and remembers what it found;
 * f77_inq then fills one specifier by code.  Values for an unconnected
 * unit follow gfortran: 'UNDEFINED' for ACCESS/FORM/BLANK, 'UNKNOWN'
 * for the yes/no ones, and the INTEGER ones unchanged. */
static int  inq_unit;        /* -1 none */
static int  inq_exist;
static int  inq_opened;
static char inq_name[FIO_MAXNAME];
static int  inq_named;
static int  inq_direct;
static int  inq_unf;
static int  inq_recl;
static long inq_nextrec;
static int  inq_bz;
static int  inq_action, inq_posn, inq_delim;

int f77_inquire(int unit, const char *file, int flen) {
    int i;
    fio_init_units();
    inq_unit = -1; inq_exist = 0; inq_opened = 0; inq_name[0] = 0; inq_named = 0;
    inq_direct = 0; inq_unf = 0; inq_recl = 0; inq_nextrec = 0; inq_bz = 0;
    inq_action = 0; inq_posn = 0; inq_delim = 0;
    if (file && flen > 0) {
        char nm[FIO_MAXNAME];
        FILE *f;
        int n = flen < FIO_MAXNAME - 1 ? flen : FIO_MAXNAME - 1;
        memcpy(nm, file, (size_t)n); nm[n] = 0;
        while (n > 0 && nm[n - 1] == ' ') nm[--n] = 0;
        strcpy(inq_name, nm);
        inq_named = 1;
        f = fopen(nm, "r");
        if (f) { inq_exist = 1; fclose(f); }
        for (i = 1; i < FIO_MAXUNIT; i++) {
            if (fio_ufile[i] && strcmp(fio_uname(i), nm) == 0) { inq_opened = 1; inq_unit = i; break; }
        }
        if (inq_opened) { unit = inq_unit; }
        else return 0;
    } else {
        if (unit < 0 || unit >= FIO_MAXUNIT) { inq_exist = 0; return 0; }
        inq_exist = 1;
        inq_unit = unit;
        if (unit == 5 || unit == 6 || unit == 0) {
            inq_opened = 1;
            strcpy(inq_name, unit == 5 ? "stdin" : unit == 6 ? "stdout" : "stderr");
            inq_named = 0;
            inq_action = unit == 5 ? 1 : 2;
            return 0;
        }
        if (!fio_ufile[unit]) { inq_opened = 0; return 0; }
        inq_opened = 1;
        strcpy(inq_name, fio_uname(unit));
        inq_named = inq_name[0] != 0;
    }
    inq_direct = fio_udirect[unit];
    inq_unf = fio_uunf[unit];
    inq_recl = fio_urecl[unit];
    inq_bz = fio_ubz[unit];
    inq_action = fio_uaction[unit];
    inq_posn = fio_uposn[unit];
    inq_delim = fio_udelim[unit];
    if (inq_posn) {
        /* where OPEN left it is the answer only while it is there (F90
         * 9.6.1.16): not REWIND past the first record, nor APPEND before the end */
        FILE *f = fio_ufile[unit];
        long at = ftell(f), end = at;
        if (inq_posn == 2) { fseek(f, 0, SEEK_END); end = ftell(f); fseek(f, at, SEEK_SET); }
        if (fio_pend[unit] || (inq_posn == 1 ? at != 0 : at != end)) inq_posn = 0;
    }
    if (inq_direct && inq_recl > 0) {
        fflush(fio_ufile[unit]);
        inq_nextrec = ftell(fio_ufile[unit]) / inq_recl + 1;
    }
    return 0;
}

static void inq_put_s(char *p, int len, const char *v) {
    int n = (int)strlen(v);
    int i;
    for (i = 0; i < len; i++) p[i] = i < n ? v[i] : ' ';
}

void f77_inq(int code, void *p, int len) {
    int *ip = (int *)p;
    char *cp = (char *)p;
    switch (code) {
    case 1: *ip = inq_exist; break;
    case 2: *ip = inq_opened; break;
    case 3: if (inq_opened || inq_unit >= 0) *ip = inq_unit; else *ip = -1; break;
    case 4: *ip = inq_opened ? inq_named : 0; break;
    case 5: if (inq_opened && inq_named) inq_put_s(cp, len, inq_name); break;
    case 6: inq_put_s(cp, len, !inq_opened ? "UNDEFINED" : inq_direct ? "DIRECT" : "SEQUENTIAL"); break;
    case 7: inq_put_s(cp, len, !inq_opened ? "UNKNOWN" : inq_direct ? "NO" : "YES"); break;
    case 8: inq_put_s(cp, len, !inq_opened ? "UNKNOWN" : inq_direct ? "YES" : "NO"); break;
    case 9: inq_put_s(cp, len, !inq_opened ? "UNDEFINED" : inq_unf ? "UNFORMATTED" : "FORMATTED"); break;
    case 10: inq_put_s(cp, len, !inq_opened ? "UNKNOWN" : inq_unf ? "NO" : "YES"); break;
    case 11: inq_put_s(cp, len, !inq_opened ? "UNKNOWN" : inq_unf ? "YES" : "NO"); break;
    case 12:                /* a sequential file's: the longest record it may have (F90 9.6.1.15) */
        if (inq_opened) *ip = inq_recl > 0 ? inq_recl : 2147483647;
        break;
    case 13: if (inq_opened && inq_direct) *ip = (int)inq_nextrec; break;
    case 14: inq_put_s(cp, len, (!inq_opened || inq_unf) ? "UNDEFINED" : inq_bz ? "ZERO" : "NULL"); break;
    /* Fortran 90's */
    case 15: inq_put_s(cp, len, !inq_opened ? "UNDEFINED" : inq_action == 1 ? "READ" : inq_action == 2 ? "WRITE" : "READWRITE"); break;
    case 16: inq_put_s(cp, len, (!inq_opened || inq_direct) ? "UNDEFINED" : inq_posn == 2 ? "APPEND" : inq_posn == 1 ? "REWIND" : "ASIS"); break;
    case 17: inq_put_s(cp, len, !inq_opened ? "UNKNOWN" : inq_action != 2 ? "YES" : "NO"); break;
    case 18: inq_put_s(cp, len, !inq_opened ? "UNKNOWN" : inq_action != 1 ? "YES" : "NO"); break;
    case 19: inq_put_s(cp, len, !inq_opened ? "UNKNOWN" : inq_action == 0 ? "YES" : "NO"); break;
    case 20: inq_put_s(cp, len, (!inq_opened || inq_unf) ? "UNDEFINED" : inq_delim == '\'' ? "APOSTROPHE" : inq_delim == '"' ? "QUOTE" : "NONE"); break;
    case 21: inq_put_s(cp, len, (!inq_opened || inq_unf) ? "UNDEFINED" : "YES"); break;
    default: break;
    }
}

static void fio_xrewind(int unit) {
    FILE *f;
    fio_pend[fio_pslot(unit)] = 0;          /* a non-advancing READ's record given up */
    fio_init_units();
    if (unit <= 0 || unit >= FIO_MAXUNIT || unit == 5 || unit == 6) {
        fio_die(2, "REWIND: unit %d cannot be rewound", unit);
    }
    f = fio_resolve(unit, 1);
    fio_cut(unit, f);
    fflush(f);
    fseek(f, 0L, SEEK_SET);
    fio_uaeof[unit] = 0;
}
int f77_rewind(int unit) { FIO_STMT(fio_xrewind(unit)); }
int f77_backspace(int unit) { FIO_STMT(fio_xbackspace(unit)); }
int f77_endfile(int unit) { FIO_STMT(fio_xendfile(unit)); }
