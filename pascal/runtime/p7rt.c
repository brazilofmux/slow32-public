/* p7rt.c -- the run-time library of p7, the ISO 7185 Pascal compiler.
 *
 * The interface is small on purpose, so that a port can write it again in
 * its own assembler.  Arguments are 32-bit words in the C calling
 * convention (a double takes two, r3:r4 when first), results in r1 (r1:r2
 * for a double).  f is the address of a file variable (below).
 *
 *   p7_init(argc, argv, input, output)   the program starts
 *   p7_fbind(f, k)           program parameter f is named by argument k
 *   p7_mode(m)               after p7_init: m = 1, Turbo Pascal's ways of
 *                            writing booleans, strings and reals
 *   p7_halt(c)               Turbo's halt: the program ends with status c
 *   p7_rand(s, n), p7_randr(s), p7_randz(s)   Turbo's random(n), random
 *                            and randomize, s the address of RandSeed
 *   p7_int(x), p7_frac(x)    Turbo's int and frac
 *
 * Turbo strings: a length byte, then up to 255 characters; d holds at most
 * max of them.  Their behaviour at the edges is TP 5.5's.
 *   p7_sasg(d, max, s)       d := s            p7_sarr(d, a, n)  d := a[1..n]
 *   p7_scat(d, a, b)         d := a + b (d may be a)
 *   p7_tcmp(a, b), p7_ccmp(c, b)   <0, 0, >0; c a char
 *   p7_copy(d, s, i, n)      d := copy(s, i, n)   p7_pos(sub, s)
 *   p7_ins(x, d, max, i)     insert(x, d, i)      p7_del(d, i, n)
 *   p7_stri(v, w, d, max), p7_strr(x, w, dg, d, max)   str
 *   p7_vali(s, &code), p7_valr(s, &code)   val
 *   p7_wrt(s, w, f), p7_rdt(f, d, max)   write and read of a string
 *
 * Turbo files.  In Turbo mode an I/O error does not end the program: it
 * sets the pending result, which later I/O leaves alone until IOResult;
 * under $I+ the compiled code calls p7_iochk after each operation.  A
 * typed or untyped file is opened for reading and writing both.
 *   p7_asgn(f, s), p7_ren(f, s)   assign and rename, s a Turbo string
 *   p7_apnd(f), p7_close(f), p7_erase(f), p7_flush(f), p7_trnc(f)
 *   p7_seek(f, n), p7_fpos(f), p7_fsize(f)   in records
 *   p7_trd(f, v), p7_twr(f, v)   a typed file's read and write of v
 *   p7_blkrd(f, v, n, got), p7_blkwr(f, v, n, got)   got 0: fewer is an error
 *   p7_iores(), p7_iochk(line)
 *   p7_fname(f, s, n)        f is named by the string s of n characters,
 *                            trailing blanks dropped (reset(f, s) under $E+)
 *   p7_done()                the program ends normally: every file closed
 *   p7_err(code, line)       a run-time error at a source line; never returns
 *
 *   p7_wri(v, w, f)          write(f, v: w), v an integer
 *   p7_wrc(c, w, f)          write(f, c: w), c a char
 *   p7_wrb(b, w, f)          write(f, b: w), b a boolean (0 or 1)
 *   p7_wrs(s, n, w, f)       write(f, s: w), s a string of n characters
 *   p7_wrr(x, w, d, f)       write(f, x: w: d), x a real; d = -maxint: write(f, x: w)
 *   p7_wln(f), p7_page(f)    writeln(f), page(f)
 *   p7_rdi(f), p7_rdc(f), p7_rdr(f)   read(f, v): integer, char, real
 *   p7_rdln(f)               readln(f)
 *   p7_reset(f, n, text), p7_rwrt(f, n, text)   n: the element's bytes
 *   p7_get(f), p7_put(f), p7_eof(f), p7_eoln(f)
 *   p7_fbuf(f)               the address of f^, its element there
 *   p7_finit(v, n), p7_fcls(v, n)   a local variable of n bytes, a file or
 *                            with files in it, made and gone
 *   p7_fgoto(sp)             a goto out of a routine: the files in the frames
 *                            below sp, its target's stack, gone
 *   p7_newz(n)               p7_new for a type with files in it
 *   p7_dspf(p, line, n)      dispose(p) of one, n bytes
 *
 *   p7_new(n)                new: n bytes, their address in r1
 *   p7_disp(p, line)         dispose(p)
 *   p7_scmp(a, b, n)         two strings of n characters: <0, 0 or >0
 *   p7_round(x), p7_trunc(x) round(x), trunc(x)
 *   p7_schk(s, lo, hi, line) a set has no element outside lo..hi
 *   p7_ln(x), p7_sqrt(x)     ln and sqrt, with ISO's errors
 *   p7_pack(src, dst, n, ss, ds)   pack and unpack: n elements of ss bytes
 *                            to ds bytes (a word and a byte differ)
 *
 * Sets are 32 bytes, element k at bit k % 32 of word k / 32 (the code p7
 * emits for "in" reads them so):
 *   p7_sadd(s, v, line)      include v; an error unless 0 <= v <= 255
 *   p7_srng(s, lo, hi, line) include lo..hi
 *   p7_sunn(d, a, b)         d := a + b      p7_sdif  d := a - b
 *   p7_sint(d, a, b)         d := a * b
 *   p7_seq(a, b)             a = b           p7_sle(a, b)  a <= b
 *
 * memcpy and memset are the C library's, and sin, cos, exp and atan its libm.
 *
 * A file variable is 32 bytes the run-time owns (struct p7file), then the
 * buffer variable f^.  Zero bytes are a file not yet reset or rewritten.
 * Reading is lazy, as ISO 7185 6.4.3.5 has it: f^ is filled when it is
 * looked at, so a program reading the terminal can prompt first.  A text
 * file's line end reads as a space with eoln true; a last line without one
 * reads as if it had one.
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <errno.h>
#include <time.h>
#include <unistd.h>
#include <dirent.h>
#include <poll.h>
#include <sys/stat.h>
#include "term.h"

typedef struct p7file {
    FILE *fp;
    int mode;       /* 0 none, 1 reading, 2 writing */
    int state;      /* reading: 0 f^ not filled, 1 filled, 2 at the end */
    int text;
    int size;       /* bytes in an element */
    int arg;        /* the program argument naming it, or 0; -k: fnames[k-1] */
    int eoln;       /* text, filled: f^ is the space standing for a line
                       end (Turbo: 2 one that is a CR alone) */
    int last;       /* text: the last character read was a line end (or none was);
                       writing: f^ has been given a value since the last put;
                       Turbo, mode 3: 2 opened to read only (FileMode 0) */
    unsigned char buf[4];
} p7file;

/* Turbo's file records (S5) */
/* In Turbo mode a file variable begins with TP's record, TextRec's
   layout (a FileRec is its first 128 bytes), and the run-time is given
   the address past it (docs/plans/swag.md, S5). */
#define TPREC 256
#define TP_HANDLE 0
#define TP_MODE 2
#define TP_SIZE 4           /* BufSize, or a FileRec's RecSize */
#define TP_PRIV 6           /* p7's: 1, a device driver's file */
#define TP_BPOS 8
#define TP_BEND 10
#define TP_BPTR 12
#define TP_OPEN 16
#define TP_INOUT 20
#define TP_FLUSH 24
#define TP_CLOSE 28
#define TP_NAME 48
#define TP_BUF 128
enum { fmClosed = 0xD7B0, fmInput, fmOutput, fmInOut };

static unsigned char *tprec(p7file *f)
{
    return (unsigned char *)f - TPREC;
}

static unsigned tpw(p7file *f, int o)
{
    unsigned char *r = tprec(f);
    return r[o] | (unsigned)r[o + 1] << 8;
}

static void tpsetw(p7file *f, int o, unsigned v)
{
    unsigned char *r = tprec(f);
    r[o] = (unsigned char)v;
    r[o + 1] = (unsigned char)(v >> 8);
}

static void *tpp(p7file *f, int o)
{
    void *p;
    memcpy(&p, tprec(f) + o, sizeof p);
    return p;
}

static void tpsetp(p7file *f, int o, void *p)
{
    memcpy(tprec(f) + o, &p, sizeof p);
}

static int tpdrv(p7file *f);
static void drvclose(p7file *f);
static void tpstd(p7file *f, unsigned mode);
static int drvopen(p7file *f, int writing);
static void tpopened(p7file *f, int writing);
static void tpassign(p7file *f, const char *name);
static void tpfollow(p7file *f);
static int drvget(p7file *f);

void p7_err(int code, int line);

static int p7_argc;
static char **p7_argv;

static p7file *p7_in, *p7_out;
static p7file *open_files[256];
static int nopen;

/* the lowest a frame may reach, 60 MB below main's (compile.sh links a
   64 MB stack); Turbo's $S- leaves the check out */
char *p7_stacklim;

void p7_init(int argc, char **argv, p7file *in, p7file *out)
{
    char here;
    p7_stacklim = (char *)(((unsigned long)&here & ~7UL) - (60UL << 20));
    p7_argc = argc;
    p7_argv = argv;
    p7_in = in;
    p7_out = out;
    in->fp = stdin;
    in->mode = 1;
    in->text = 1;
    in->size = 1;
    in->last = 1;
    out->fp = stdout;
    out->mode = 2;
    out->text = 1;
    out->size = 1;
}

static int turbo;
static int n87;          /* $N+: reals written as the 8087's */

void p7_mode(int m)
{
    turbo = m & 1;
    n87 = (m & 2) != 0;
    if (turbo) {                    /* input and output, TP's records */
        tpstd(p7_in, fmInput);
        tpstd(p7_out, fmOutput);
    }
}

/* Turbo's System variables the run-time reads: FileMode (how reset
   opens a typed or untyped file), ExitProc (the exit procedures'
   chain), ExitCode and ErrorAddr (what they are told) */
int p7_randseed;          /* RandSeed: units and the program share it */
unsigned char p7_filemode = 2;
void *p7_exitproc;
short p7_exitcode;
void *p7_erroraddr;

/* a parameterless p7 routine at p called from C: p7's code keeps
   none of the registers C's callees keep, so all it may touch are
   named clobbered, and the compiler saves what it needs */
static void p7call(void *p)
{
#ifdef __slow32__
    __asm__ __volatile__("jalr r31, %0, 0" : : "r"(p)
        : "r1", "r2", "r3", "r4", "r5", "r6", "r7", "r8", "r9", "r10",
          "r11", "r12", "r13", "r14", "r15", "r16", "r17", "r18", "r19",
          "r20", "r21", "r22", "r23", "r24", "r25", "r26", "r27", "r28",
          "r31", "memory");
#else
    ((void (*)(void))p)();
#endif
}

/* a p7 function of one word, called from C as p7call calls: its
   argument and result through two globals the asm names itself (llc
   cannot give memory operands registers here: docs/IMPROVEMENTS.md).
   An integer function's result is its 16 bits; the word's others are
   whatever the slot held, as p7's own callers know (gresult). */
int p7_fnarg, p7_fnres;

static int p7fn1(void *p, int arg)
{
    p7_fnarg = arg;
#ifdef __slow32__
    __asm__ __volatile__(
        "lui r1, %%hi(p7_fnarg)\n\t"
        "ldw r3, r1+%%lo(p7_fnarg)\n\t"
        "jalr r31, %0, 0\n\t"
        "lui r2, %%hi(p7_fnres)\n\t"
        "stw r2+%%lo(p7_fnres), r1"
        : : "r"(p)
        : "r1", "r2", "r3", "r4", "r5", "r6", "r7", "r8", "r9", "r10",
          "r11", "r12", "r13", "r14", "r15", "r16", "r17", "r18",
          "r19", "r20", "r21", "r22", "r23", "r24", "r25", "r26",
          "r27", "r28", "r31", "memory");
#else
    p7_fnres = ((int (*)(int))p)(arg);
#endif
    return (short)p7_fnres;
}

/* HeapError, a p7 function(size): 0 the error, 1 nil, 2 try again */
void *p7_heaperror;

static int p7heaperr(int size)
{
    return p7fn1(p7_heaperror, size);
}

/* the exit procedures, each taken off the chain before it is called,
   so that one may put the next back */
static void exitprocs(void)
{
    while (p7_exitproc) {
        void *p = p7_exitproc;
        p7_exitproc = 0;
        p7call(p);
    }
}

static void tpfail(int code, int line);

/* Turbo's RunError(code): a run-time error of the program's own */
void p7_runer(int code, int line)
{
    tpfail(code, line);
}

/* Turbo's halt: the exit procedures, the files closed, the status */
void p7_done(void);
void p7_halt(int code)
{
    p7_exitcode = (short)code;
    p7_erroraddr = 0;
    p7_done();
    exit(p7_exitcode);
}

/* a Turbo run-time error: the exit procedures told of it, which may
   clear ErrorAddr to say it has been dealt with; then the message */
static void tpfail(int code, int line)
{
    fflush(stdout);
    p7_exitcode = (short)code;
    p7_erroraddr = (void *)(long)(line ? line : 1);
    exitprocs();
    if (p7_erroraddr) {
        printf("Runtime error %03d at line %d.\n", code, line);
        fflush(stdout);
    }
    exit(p7_exitcode);
}

/* a virtual call with $R+: the object's link names a table (its
   instances' size, and the size negated) only if a constructor has set
   it */
void p7_vchk(const int *link, int line)
{
    int here;
    if (!link || (unsigned)link % 4 || link >= &here ||
        link[0] == 0 || link[0] + link[1] != 0)
        tpfail(210, line);
}

/* Turbo Pascal 5.5's generator, held to its own sequences: RandSeed :=
   RandSeed * 134775813 + 1; random(n) is the high 16 bits mod n, random
   the seed over 2^32 */
static unsigned nextseed(int *seed)
{
    unsigned s = (unsigned)*seed * 134775813u + 1u;
    *seed = (int)s;
    return s;
}

int p7_rand(int *seed, int n)
{
    unsigned s = nextseed(seed);
    return n == 0 ? 0 : (int)((s >> 16) % (unsigned)(n & 0xFFFF));
}

double p7_randr(int *seed)
{
    return nextseed(seed) / 4294967296.0;
}

void p7_randz(int *seed)
{
    *seed = (int)time(0);
}

double p7_int(double x)
{
    return x < 0 ? -floor(-x) : floor(x);
}

double p7_frac(double x)
{
    return x - p7_int(x);
}

/* ------------------------------------------------------ Turbo strings */

typedef unsigned char tstr;

void p7_sasg(tstr *d, int max, const tstr *s)
{
    int n = s[0] < max ? s[0] : max;
    memmove(d + 1, s + 1, (size_t)n);
    d[0] = (tstr)n;
}

/* a char array of n as a Turbo string; -n: BP 7's zero-based array,
   up to a #0 */
void p7_sarr(tstr *d, const char *a, int n)
{
    if (n < 0) {
        int k = 0;
        n = -n;
        while (k < n && a[k])
            k++;
        n = k;
    }
    if (n > 255)
        n = 255;
    memmove(d + 1, a, (size_t)n);
    d[0] = (tstr)n;
}

void p7_scat(tstr *d, const tstr *a, const tstr *b)
{
    int na = a[0], nb = b[0];
    if (na + nb > 255)
        nb = 255 - na;
    memmove(d + 1 + na, b + 1, (size_t)nb);
    if (d != a)
        memmove(d + 1, a + 1, (size_t)na);
    d[0] = (tstr)(na + nb);
}

int p7_tcmp(const tstr *a, const tstr *b)
{
    int i, n = a[0] < b[0] ? a[0] : b[0];
    for (i = 1; i <= n; i++)
        if (a[i] != b[i])
            return a[i] < b[i] ? -1 : 1;
    return a[0] - b[0];
}

int p7_ccmp(int c, const tstr *b)
{
    tstr a[2];
    a[0] = 1;
    a[1] = (tstr)c;
    return p7_tcmp(a, b);
}

void p7_copy(tstr *d, const tstr *s, int i, int n)
{
    if (i < 1)
        i = 1;
    if (i > s[0] || n < 0)
        n = 0;
    else if (n > s[0] - i + 1)
        n = s[0] - i + 1;
    memmove(d + 1, s + i, (size_t)n);
    d[0] = (tstr)n;
}

int p7_pos(const tstr *sub, const tstr *s)
{
    int i, n = sub[0];
    if (s[0] == 0)
        return 0;
    if (n == 0)
        return 1;           /* TP 5.5's answers, both */
    for (i = 1; i + n - 1 <= s[0]; i++)
        if (memcmp(s + i, sub + 1, (size_t)n) == 0)
            return i;
    return 0;
}

void p7_ins(const tstr *x, tstr *d, int max, int i)
{
    tstr t[512];
    int n = d[0], k;
    if (i < 1)
        i = 1;
    if (i > n + 1)
        i = n + 1;
    memcpy(t, d + 1, (size_t)(i - 1));
    memcpy(t + i - 1, x + 1, x[0]);
    memcpy(t + i - 1 + x[0], d + i, (size_t)(n - i + 1));
    k = n + x[0];
    if (k > max)
        k = max;
    memcpy(d + 1, t, (size_t)k);
    d[0] = (tstr)k;
}

void p7_del(tstr *d, int i, int n)
{
    int len = d[0];
    if (i < 1) {            /* TP 5.5 counts the run from i all the same */
        n += i - 1;
        i = 1;
    }
    if (i > len || n <= 0)
        return;
    if (n > len - i + 1)
        n = len - i + 1;
    memmove(d + i, d + i + n, (size_t)(len - i - n + 1));
    d[0] = (tstr)(len - n);
}

static void tostr(tstr *d, int max, const char *buf, int n, int w)
{
    tstr t[256];
    int pad = w > n ? w - n : 0, k;
    if (pad + n > 255)
        pad = 255 - n;
    memset(t + 1, ' ', (size_t)pad);
    memcpy(t + 1 + pad, buf, (size_t)n);
    k = pad + n;
    t[0] = (tstr)k;
    p7_sasg(d, max, t);
}

void p7_stri(int v, int w, tstr *d, int max)
{
    char buf[16];
    int n = sprintf(buf, "%d", v);
    tostr(d, max, buf, n, w);
}

static int tpreal(double x, int w, int d, char *buf);

void p7_strr(double x, int w, int dg, tstr *d, int max)
{
    char buf[400];
    int n;
    if (dg == -2147483647)
        dg = -1;
    n = tpreal(x, w, dg, buf);
    tostr(d, max, buf, n, w);
}

/* val: a number in s, leading blanks allowed; *code is 0, or the
   position of the first character that is wrong (and the value 0) */
int p7_vali(const tstr *s, int *code)
{
    int i = 1, n = s[0], neg = 0, any = 0, hex = 0;
    unsigned v = 0;
    while (i <= n && s[i] == ' ')
        i++;
    if (i <= n && (s[i] == '+' || s[i] == '-'))
        neg = s[i++] == '-';
    if (i <= n && s[i] == '$') {
        hex = 1;
        i++;
    }
    for (; i <= n; i++) {
        int c = s[i], dgt;
        if (c >= '0' && c <= '9')
            dgt = c - '0';
        else if (hex && c >= 'a' && c <= 'f')
            dgt = c - 'a' + 10;
        else if (hex && c >= 'A' && c <= 'F')
            dgt = c - 'A' + 10;
        else
            break;
        {
            unsigned long long nv =
                (unsigned long long)v * (hex ? 16u : 10u) + (unsigned)dgt;
            /* TP 5.5: decimal to 2147483647 whatever the sign (it
               refuses -2147483648, code 11); hex takes all 32 bits,
               $FFFFFFFF being -1 */
            unsigned lim = hex ? 4294967295u : 2147483647u;
            if (nv > lim) {
                *code = i;
                return 0;
            }
            v = (unsigned)nv;
        }
        any = 1;
    }
    if (i <= n || !any) {
        *code = i;
        return 0;
    }
    *code = 0;
    return neg ? (int)(0u - v) : (int)v;
}

double p7_valr(const tstr *s, int *code)
{
    char buf[257];
    int i = 1, n = s[0], k = 0, digits = 0;
    while (i <= n && s[i] == ' ')
        i++;
    if (i <= n && (s[i] == '+' || s[i] == '-'))
        buf[k++] = (char)s[i++];
    while (i <= n && s[i] >= '0' && s[i] <= '9') {
        buf[k++] = (char)s[i++];
        digits = 1;
    }
    if (i <= n && s[i] == '.') {
        buf[k++] = (char)s[i++];
        while (i <= n && s[i] >= '0' && s[i] <= '9') {
            buf[k++] = (char)s[i++];
            digits = 1;
        }
    }
    if (digits && i <= n && (s[i] == 'e' || s[i] == 'E')) {
        int j = i + 1, ed = 0;
        buf[k++] = 'e';
        if (j <= n && (s[j] == '+' || s[j] == '-'))
            buf[k++] = (char)s[j++];
        while (j <= n && s[j] >= '0' && s[j] <= '9') {
            buf[k++] = (char)s[j++];
            ed = 1;
        }
        if (!ed) {
            *code = j;
            return 0;
        }
        i = j;
    }
    if (i <= n || !digits) {
        *code = i;
        return 0;
    }
    buf[k] = 0;
    errno = 0;
    {
        double r = strtod(buf, 0);
        if (errno == ERANGE && isinf(r)) {
            *code = i;      /* TP 5.5: one past the end, 7 for '1e9999' */
            return 0;
        }
        *code = 0;
        return r;
    }
}

/* ------------------------------------------------------- Turbo's Dos */

void p7e_dosgetdate(unsigned short *y, unsigned short *m, unsigned short *d,
                    unsigned short *w)
{
    time_t t = time(0);
    struct tm *tm = localtime(&t);
    *y = (unsigned short)(tm->tm_year + 1900);
    *m = (unsigned short)(tm->tm_mon + 1);
    *d = (unsigned short)tm->tm_mday;
    *w = (unsigned short)tm->tm_wday;
}

void p7e_dosgettime(unsigned short *h, unsigned short *m, unsigned short *s,
                    unsigned short *c)
{
    time_t t = time(0);
    struct tm *tm = localtime(&t);
    *h = (unsigned short)tm->tm_hour;
    *m = (unsigned short)tm->tm_min;
    *s = (unsigned short)tm->tm_sec;
    *c = 0;
}

static void cstr(unsigned char *d, const char *s)
{
    size_t k = s ? strlen(s) : 0;
    if (k > 255)
        k = 255;
    if (k)
        memcpy(d + 1, s, k);
    d[0] = (unsigned char)k;
}

int p7e_dosenvcount(void)
{
    int n = 0;
    while (environ && environ[n])
        n++;
    return n;
}

void p7e_dosenvstr(int i, unsigned char *res)
{
    cstr(res, i >= 1 && i <= p7e_dosenvcount() ? environ[i - 1] : "");
}

void p7e_dosgetenv(const unsigned char *name, unsigned char *res)
{
    char n[256];
    memcpy(n, name + 1, name[0]);
    n[name[0]] = 0;
    cstr(res, getenv(n));
}

/* Turbo's ParamCount and ParamStr */
int p7_pcnt(void)
{
    return p7_argc > 0 ? p7_argc - 1 : 0;
}

void p7_pstr(unsigned char *d, int n)
{
    const char *a = n >= 0 && n < p7_argc ? p7_argv[n] : "";
    size_t k = strlen(a);
    if (k > 255)
        k = 255;
    memcpy(d + 1, a, k);
    d[0] = (unsigned char)k;
}

void p7_fbind(p7file *f, int k)
{
    f->arg = k;
}


/* names given by p7_fname, each a slot until its file is gone */
static char *fnames[256];
static p7file *fnowner[256];    /* whose name it is */

static void unname(p7file *f)
{
    int k = -f->arg - 1;
    /* a Turbo file in storage never set (GetMem's) can hold anything */
    if (k >= 0 && k < 256 && fnames[k] && fnowner[k] == f) {
        free(fnames[k]);
        fnames[k] = 0;
    }
    if (f->arg < 0)
        f->arg = 0;
}

void p7_fname(p7file *f, const char *s, int n)
{
    int k;
    while (n > 0 && s[n - 1] == ' ')
        n--;
    unname(f);
    for (k = 0; k < 256 && fnames[k]; k++)
        ;
    if (k == 256 || n == 0)
        p7_err(16, 0);
    fnames[k] = malloc((size_t)n + 1);
    if (!fnames[k])
        p7_err(9, 0);
    memcpy(fnames[k], s, (size_t)n);
    fnames[k][n] = 0;
    fnowner[k] = f;
    f->arg = -(k + 1);
}

static void forget(p7file *f)
{
    int i;
    for (i = 0; i < nopen; i++)
        if (open_files[i] == f) {
            open_files[i] = open_files[--nopen];
            return;
        }
}

static void closefile(p7file *f)
{
    if (tpdrv(f) && f->mode != 0)
        drvclose(f);
    if (f->fp && f->fp != stdin && f->fp != stdout)
        fclose(f->fp);
    forget(f);
    unname(f);
    memset(f, 0, sizeof *f);
}

/* the storage from lo up to hi is about to be something else: the files
   in it closed, and their names given back */
static void closerange(const char *lo, const char *hi)
{
    int i;
    for (i = 0; i < nopen;)
        if ((const char *)open_files[i] >= lo && (const char *)open_files[i] < hi)
            closefile(open_files[i]);       /* the last one is at i now */
        else
            i++;
    for (i = 0; i < 256; i++)
        if (fnames[i] && (const char *)fnowner[i] >= lo &&
            (const char *)fnowner[i] < hi)
            unname(fnowner[i]);
}

void p7_fcls(char *v, int n)
{
    closerange(v, v + n);
}

void p7_finit(char *v, int n)
{
    memset(v, 0, (size_t)n);
}

void p7_fgoto(char *sp)
{
    char here;
    closerange(&here, sp);
}

void p7_done(void)
{
    if (turbo)
        exitprocs();
    while (nopen > 0)
        closefile(open_files[0]);
    fflush(stdout);
}

/* Turbo's I/O errors do not end the program: the routine sets inoutres
   and returns, later I/O does nothing until IOResult has been asked, and
   under $I+ the compiled code calls p7_iochk after each operation.  ISO
   7185's end it at once.  ioerr says which: 1, return. */
short p7_inoutres;        /* Turbo's InOutRes, a System variable */
#define inoutres p7_inoutres

static int ioerr(int iso, int tp, int line)
{
    if (!turbo)
        p7_err(iso, line);
    if (!inoutres)
        inoutres = tp;
    return 1;
}

int p7_iores(void)
{
    int r = inoutres;
    inoutres = 0;
    return r;
}

void p7_iochk(int line)
{
    if (inoutres) {
        int r = inoutres;
        inoutres = 0;
        tpfail(r, line);
    }
}

/* a pending Turbo I/O error: the operation is not done */
#define PENDING (turbo && inoutres)

/* 0 if f may be written; else the error, and 1 */
static int wfile(p7file *f, int line)
{
    if (PENDING)
        return 1;
    if (f->mode == 2 || turbo && f->mode == 3)
        return 0;
    return ioerr(13, 105, line);
}

/* ------------------------------------------------------- Turbo's Crt */

/* Crt (pascal/units/crt.pas) on an ANSI terminal.  Once its unit has
   started (p7e_crtinit), every character written to standard output goes
   through crtout: it follows the cursor, keeps the text in the window, wraps
   at the window's right edge as TP does (the next line at once, so that a
   writeln after a full line leaves an empty one), and sends an SGR whenever
   the unit's TextAttr is not what the terminal last had.  Its keys come
   from the term service, in raw mode while one is read.  Screens are 80 by
   25, as TP's are. */
static int crt;                 /* Crt has started */
static unsigned char *crtattr;  /* its TextAttr */
static int lastattr = 7;
static int crow = 1, ccol = 1;  /* the cursor, where it is */
static int wrow = 1, wcol = 1;  /* and where a write statement began */
static int wx1 = 1, wy1 = 1, wx2 = 80, wy2 = 25;   /* the window */
static int keyinit, keyok, keynext = -1, keypeek = -1;

static void crtmove(void)
{
    printf("\033[%d;%dH", crow, ccol);
}

/* the screen's characters and attributes as the program left them, row
   r and column c (from 1) at [r - 1][c - 1]: a window narrower than the
   screen, whose part of a line no terminal scrolls, is drawn again from
   it */
static unsigned char scrch[25][80], scrat[25][80];

static void crtattrib(int a)
{
    static const char ansi[8] = { 0, 4, 2, 6, 1, 5, 3, 7 };  /* DOS's order */
    if (a != lastattr)
        printf("\033[0;%s%d;%d%sm", (a & 8) ? "1;" : "", 30 + ansi[a & 7],
               40 + ansi[(a >> 4) & 7], (a & 128) ? ";5" : "");
    lastattr = a;
}

/* the terminal is given TextAttr if it has another */
static void crtsgr(void)
{
    if (crtattr)
        crtattrib(*crtattr);
}

/* the window full width, so that the terminal can scroll it */
static int fullwidth(void)
{
    return wx1 == 1 && wx2 == 80;
}

/* cells x1..x2 of row r blank */
static void scrblank(int r, int x1, int x2)
{
    memset(&scrch[r - 1][x1 - 1], ' ', (size_t)(x2 - x1 + 1));
    memset(&scrat[r - 1][x1 - 1], crtattr ? *crtattr : 7,
           (size_t)(x2 - x1 + 1));
}

/* in the window, the rows from top down to its last go up one (or, down,
   down one), and a blank one comes in */
static void scrshift(int top, int down)
{
    size_t w = (size_t)(wx2 - wx1 + 1);
    int r, n = wy2 - top;
    for (r = 0; r < n; r++) {
        int to = down ? wy2 - r : top + r;
        int from = down ? to - 1 : to + 1;
        memcpy(&scrch[to - 1][wx1 - 1], &scrch[from - 1][wx1 - 1], w);
        memcpy(&scrat[to - 1][wx1 - 1], &scrat[from - 1][wx1 - 1], w);
    }
    scrblank(down ? top : wy2, wx1, wx2);
}

/* the window's rows from top on, drawn again */
static void scrdraw(int top)
{
    int r, x;
    for (r = top; r <= wy2; r++) {
        printf("\033[%d;%dH", r, wx1);
        for (x = wx1; x <= wx2; x++) {
            crtattrib(scrat[r - 1][x - 1]);
            putchar(scrch[r - 1][x - 1]);
        }
    }
    crtsgr();
}

/* the cursor to the window's left edge */
static void crtleft(void)
{
    ccol = wx1;
    if (wx1 == 1)
        putchar('\r');
    else
        crtmove();
}

/* the cursor down a line, the window scrolled if it is on the last */
static void crtdown(void)
{
    if (crow < wy2) {
        crow++;
        if (ccol == 1)
            putchar('\n');
        else
            crtmove();
        return;
    }
    crtsgr();                   /* the colour of the line that comes in */
    scrshift(wy1, 0);
    if (!fullwidth())
        scrdraw(wy1);
    else if (wy1 != 1 || wy2 != 25)
        printf("\033[%d;%dr\033[%d;1H\n\033[r", wy1, wy2, wy2);
    else {
        putchar('\n');
        if (ccol == 1)
            return;
    }
    crtmove();
}

static void crtout(int c)
{
    if (c == '\n')
        crtdown();
    else if (c == '\r')
        crtleft();
    else if (c == '\b') {
        if (ccol > wx1) {
            ccol--;
            crtmove();
        }
    } else if (c == 7)
        putchar(c);
    else {
        /* the PC has a picture for each other control character: here a
           blank, that the columns be right */
        if (c < ' ' || c == 127)
            c = ' ';
        crtsgr();
        putchar(c);
        scrch[crow - 1][ccol - 1] = (unsigned char)c;
        scrat[crow - 1][ccol - 1] = crtattr ? *crtattr : 7;
        if (++ccol > wx2) {
            crtleft();
            crtdown();
        }
    }
}

/* a character typed at the terminal, which has shown it itself */
static void crtecho(int c)
{
    if (c == '\n') {
        ccol = 1;
        if (crow < 25)
            crow++;
        else {
            memmove(scrch[0], scrch[1], 24 * 80);
            memmove(scrat[0], scrat[1], 24 * 80);
            scrblank(25, 1, 80);
        }
        if (crow > wy2 || wx1 > 1) {    /* back into the window */
            if (crow > wy2)
                crow = wy2;
            ccol = wx1;
            crtmove();
        }
    } else if (c >= ' ') {
        scrch[crow - 1][ccol - 1] = (unsigned char)c;
        scrat[crow - 1][ccol - 1] = crtattr ? *crtattr : 7;
        if (ccol < 80)
            ccol++;
    }
    wrow = crow;
    wcol = ccol;
}

static void drvput(p7file *f, int c);

static void oputc(int c, p7file *f)
{
    FILE *fp = f->fp;
    if (tpdrv(f))
        drvput(f, c);
    else if (crt && fp == stdout)
        crtout(c);
    else
        putc(c, fp);
}

static void owrite(const char *b, int n, p7file *f)
{
    FILE *fp = f->fp;
    if (tpdrv(f))
        while (n-- > 0)
            drvput(f, (unsigned char)*b++);
    else if (crt && fp == stdout)
        while (n-- > 0)
            crtout((unsigned char)*b++);
    else if (n > 0)
        fwrite(b, 1, (size_t)n, fp);
}

/* the end of a write statement: WhereX and WhereY see the cursor from here,
   as TP's buffered Crt output has it */
void p7_wend(void)
{
    wrow = crow;
    wcol = ccol;
}

static void crtdone(void)
{
    if (keyinit && keyok)
        term_cleanup();
    fflush(stdout);
}

void p7e_crtinit(unsigned char *attr)
{
    crt = 1;
    crtattr = attr;
    lastattr = *attr;
    memset(scrch, ' ', sizeof scrch);
    memset(scrat, *attr, sizeof scrat);
    atexit(crtdone);
}

void p7e_crtgotoxy(int x, int y)
{
    if (x < 1 || y < 1 || x > wx2 - wx1 + 1 || y > wy2 - wy1 + 1)
        return;
    crow = wrow = wy1 + y - 1;
    ccol = wcol = wx1 + x - 1;
    crtmove();
}

int p7e_crtwhx(void)
{
    return wcol - wx1 + 1;
}

int p7e_crtwhy(void)
{
    return wrow - wy1 + 1;
}

void p7e_crtclreol(void)
{
    int k;
    crtsgr();
    scrblank(crow, ccol, wx2);
    if (wx2 == 80)
        fputs("\033[K", stdout);
    else {
        for (k = ccol; k <= wx2; k++)
            putchar(' ');
        crtmove();
    }
}

void p7e_crtclrscr(void)
{
    int r;
    crtsgr();
    for (r = wy1; r <= wy2; r++)
        scrblank(r, wx1, wx2);
    if (fullwidth() && wy1 == 1 && wy2 == 25)
        fputs("\033[2J", stdout);
    else
        for (r = wy1; r <= wy2; r++) {
            crow = r;
            ccol = wx1;
            crtmove();
            p7e_crtclreol();
        }
    crow = wrow = wy1;
    ccol = wcol = wx1;
    crtmove();
}

void p7e_crtwindow(int x1, int y1, int x2, int y2)
{
    if (x1 < 1 || y1 < 1 || x2 > 80 || y2 > 25 || x1 > x2 || y1 > y2)
        return;
    wx1 = x1;
    wy1 = y1;
    wx2 = x2;
    wy2 = y2;
    p7e_crtgotoxy(1, 1);
}

/* insert or delete a row inside the window, then restore the region */
static void crtrow(int insert)
{
    crtsgr();
    scrshift(crow, insert);
    if (!fullwidth())
        scrdraw(crow);
    else {
        if (wy1 != 1 || wy2 != 25)
            printf("\033[%d;%dr", wy1, wy2);
        printf("\033[%d;%dH\033[%c", crow, wx1, insert ? 'L' : 'M');
        if (wy1 != 1 || wy2 != 25)
            fputs("\033[r", stdout);
    }
    crtmove();
}

void p7e_crtinsline(void)
{
    crtrow(1);
}

void p7e_crtdelline(void)
{
    crtrow(0);
}

/* Delay(ms); P7DELAY=0 in the environment makes it none, for a harness
   that runs programs to compare their output, not to watch them */
void p7e_crtdelay(int ms)
{
    static int nodelay = -1;
    fflush(stdout);
    if (nodelay < 0) {
        const char *e = getenv("P7DELAY");
        nodelay = e && !strcmp(e, "0");
    }
    if (ms > 0 && !nodelay)
        usleep((unsigned)ms * 1000u);
}

static void keystart(void)
{
    if (!keyinit) {
        keyinit = 1;
        keyok = term_init() == 0;
    }
    fflush(stdout);
}

/* a key: 0 then a scan code for one that is not a character, TP's way;
   the terminal's escape sequences made those */
int p7e_crtreadkey(void)
{
    int c;
    if (keynext >= 0) {
        c = keynext;
        keynext = -1;
        return c;
    }
    keystart();
    if (!keyok) {
        c = getchar();
        return c == EOF ? 26 : c;
    }
    term_set_raw(1);
    if (keypeek >= 0) {             /* a key KeyPressed read ahead */
        c = keypeek;
        keypeek = -1;
    } else
        c = term_getkey();
    if (c == 27 && term_wait_key(30)) {
        int d = term_getkey(), e = 0, scan = 0;
        if (d == '[' || d == 'O') {
            e = term_getkey();
            switch (e) {
            case 'A': scan = 72; break;     /* up */
            case 'B': scan = 80; break;     /* down */
            case 'C': scan = 77; break;     /* right */
            case 'D': scan = 75; break;     /* left */
            case 'H': scan = 71; break;     /* home */
            case 'F': scan = 79; break;     /* end */
            case 'P': scan = 59; break;     /* F1 .. F4 */
            case 'Q': scan = 60; break;
            case 'R': scan = 61; break;
            case 'S': scan = 62; break;
            default:
                if (e >= '0' && e <= '9') {
                    int n = e - '0', t;
                    while ((t = term_getkey()) >= '0' && t <= '9')
                        n = n * 10 + t - '0';
                    switch (n) {
                    case 1: case 7: scan = 71; break;
                    case 2: scan = 82; break;          /* insert */
                    case 3: scan = 83; break;          /* delete */
                    case 4: case 8: scan = 79; break;
                    case 5: scan = 73; break;          /* page up */
                    case 6: scan = 81; break;          /* page down */
                    case 15: scan = 63; break;         /* F5 */
                    case 17: case 18: case 19: case 20: case 21:
                        scan = 64 + n - 17; break;     /* F6 .. F10 */
                    }
                }
            }
        }
        if (scan) {
            keynext = scan;
            c = 0;
        }
    }
    term_set_raw(0);
    return c < 0 ? 26 : c;
}

int p7e_crtkeypressed(void)
{
    int k;
    if (keynext >= 0)
        return 1;
    keystart();
    if (!keyok) {                   /* no term service: poll stdin */
        struct pollfd p;
        p.fd = 0;
        p.events = POLLIN;
        p.revents = 0;
        /* a pending character, or the end (ReadKey then gives ^Z) */
        if (poll(&p, 1, 0) > 0 && (p.revents & (POLLIN | POLLHUP)))
            return 1;
        return 0;
    }
    if (keypeek >= 0)
        return 1;
    term_set_raw(1);
    k = term_kbhit();
    if (k) {
        /* a pipe at its end is "ready" too: the key is read ahead.  At
           the end of the input no key will ever come; "pressed", so that
           a program waiting on KeyPressed goes on, and ReadKey gives ^Z,
           DOS's end of file */
        keypeek = term_getkey();
        k = 1;
    }
    term_set_raw(0);
    return k;
}

static void pad(int n, p7file *fp)
{
    while (n-- > 0)
        oputc(' ', fp);
}

static void width(int w)
{
    if (w < 1 && !turbo)      /* Turbo takes 0 as "as wide as it needs" */
        p7_err(22, 0);
}

void p7_wri(int v, int w, p7file *f)
{
    char buf[12];
    unsigned u = v < 0 ? 0u - (unsigned)v : (unsigned)v;
    int n = 0;
    if (wfile(f, 0))
        return;
    width(w);
    do {
        buf[n++] = (char)('0' + u % 10);
        u /= 10;
    } while (u);
    if (v < 0)
        buf[n++] = '-';
    pad(w - n, f);
    while (n > 0)
        oputc(buf[--n], f);
}

void p7_wrc(int c, int w, p7file *f)
{
    if (wfile(f, 0))
        return;
    width(w);
    pad(w - 1, f);
    oputc(c, f);
}

/* ISO 7185 6.9.3.6: a string narrower than its field is padded on the left;
   a field narrower than the string takes its first characters. */
void p7_wrs(const char *s, int n, int w, p7file *f)
{
    if (wfile(f, 0))
        return;
    width(w);
    if (w < n && !turbo)      /* Turbo writes the whole string */
        n = w;
    pad(w - n, f);
    owrite(s, n, f);
}

/* BP 7's zero-based char array: its characters up to a #0 */
void p7_wrz(const char *s, int n, int w, p7file *f)
{
    int k = 0;
    while (k < n && s[k])
        k++;
    p7_wrs(s, k, w, f);
}

/* the case is implementation-defined; P5's is kept, and Turbo's */
void p7_wrb(int b, int w, p7file *f)
{
    if (turbo)
        p7_wrs(b ? "TRUE" : "FALSE", b ? 4 : 5, w, f);
    else
        p7_wrs(b ? "True" : "False", b ? 4 : 5, w, f);
}

/* Turbo's write of a string, padded on the left to w */
void p7_wrt(const tstr *s, int w, p7file *f)
{
    p7_wrs((const char *)s + 1, s[0], w, f);
}

/* BP 7's write of a PChar: its characters up to the #0, in w */
void p7_wrpc(const char *p, int w, p7file *f)
{
    int n = p ? (int)strlen(p) : 0;
    width(w);
    if (wfile(f, 0))
        return;
    pad(w - n, f);
    owrite(p ? p : "", n, f);
}

void p7_wln(p7file *f)
{
    if (wfile(f, 0))
        return;
    if (tpdrv(f)) {                 /* a driver sees TP's CR LF */
        drvput(f, 13);
        drvput(f, 10);
    } else {
        if (crt && f->fp == stdout)
            crtout('\r');           /* a line feed alone keeps the column */
        oputc('\n', f);
    }
}

void p7_page(p7file *f)
{
    if (wfile(f, 0))
        return;
    oputc('\f', f);
}

/* the line of the statement whose call into the run-time is under
   way, for an error the library finds itself (line 0) */
int p7_line;

void p7_err(int code, int line)
{
    static const char *const msg[] = {
        "error",
        "no case constant matches the selector",
        "mod by a divisor that is not positive",
        "division by zero",
        "index out of range",
        "value out of range",
        "nil pointer dereferenced",
        "dispose of nil",
        "set element out of range",
        "out of memory",
        "ln of a number not greater than zero",
        "sqrt of a negative number",
        "round of a number too large",
        "file not open for writing",
        "file not open for reading",
        "read past the end of a file",
        "cannot open the file",
        "a digit was expected",
        "integer too large",
        "integer overflow",
        "trunc of a number too large",
        "put with the file buffer undefined",
        "field width less than 1",
        "fraction digits less than 1",
        "reset of a file never written",
        "stack overflow",
        "real overflow",
        "real too large",
    };
    /* Turbo Pascal's numbers for the same errors (0: none of its own),
       held to TP 5.5 where it has them */
    static const short tpcode[] = {
        0, 0, 200, 200, 201, 201, 204, 204, 201, 203, 207, 207, 207,
        105, 104, 100, 2, 106, 106, 215, 207, 0, 0, 0, 2, 202,
        205, 106,
    };
    if (line == 0)
        line = p7_line;
    fflush(stdout);
    if (turbo && code > 0 && code < (int)(sizeof tpcode / sizeof tpcode[0])
        && tpcode[code]) {
        /* Turbo's message, on output, with the line for its address */
        tpfail(tpcode[code], line);
    }
    fprintf(stderr, "p7: run-time error at line %d: %s\n", line,
            code >= 0 && code < (int)(sizeof msg / sizeof msg[0]) ? msg[code] : "error");
    exit(2);
}

/* Turbo's heap has Mark and Release: there each block carries a header on
   a list, in the order the blocks came, so that Release can free all those
   after a mark.  ISO 7185's has none. */
typedef struct hblock {
    struct hblock *prev, *next;
    unsigned seq;
    int n;                  /* the block's bytes */
} hblock;
static hblock *heaplast;
static unsigned heapseq;

void *p7_new(int n)
{
    void *p;
    if (turbo) {
        hblock *h;
        for (;;) {
            h = malloc(sizeof *h + (n > 0 ? (size_t)n : 1));
            if (h)
                break;
            {   /* HeapError: 1 nil, 2 again, else the error */
                int r = p7_heaperror ? p7heaperr(n) : 0;
                if (r == 1)
                    return 0;
                if (r != 2)
                    p7_err(9, 0);
            }
        }
        h->prev = heaplast;
        h->next = 0;
        h->seq = ++heapseq;
        h->n = n;
        if (heaplast)
            heaplast->next = h;
        heaplast = h;
        return h + 1;
    }
    p = malloc(n > 0 ? (size_t)n : 1);
    if (!p)
        p7_err(9, 0);
    return p;
}

void *p7_newz(int n)
{
    void *p = p7_new(n);
    if (p)
        memset(p, 0, (size_t)n);
    return p;
}

static void unheap(hblock *h)
{
    h->seq = 0;                     /* p7_disp: disposed of */
    closerange((char *)(h + 1), (char *)(h + 1) + h->n);
    if (h->prev)
        h->prev->next = h->next;
    if (h->next)
        h->next->prev = h->prev;
    else
        heaplast = h->prev;
    free(h);
}

void p7_disp(void *p, int line)
{
    if (!p)
        p7_err(7, line);
    if (turbo) {
        hblock *h = (hblock *)p - 1;
        if (!h->seq)                /* a second time: error 204 */
            p7_err(7, line);
        unheap(h);
    } else
        free(p);
}

void p7_dspf(void *p, int line, int n)
{
    if (p && !turbo)
        closerange(p, (char *)p + n);
    p7_disp(p, line);
}

/* GetMem(p, n), FreeMem(p, n), Mark(p), Release(p): p a pointer
   variable's address */
void p7_getm(void **p, int n)
{
    *p = p7_new(n);
}

void p7_freem(void **p, int n)
{
    (void)n;
    p7_disp(*p, 0);
}

void p7_mark(void **p, int n)
{
    (void)n;
    *p = (void *)(size_t)(heapseq + 1);     /* the next block's number */
}

void p7_rels(void **p, int n)
{
    unsigned m = (unsigned)(size_t)*p;
    (void)n;
    while (heaplast && heaplast->seq >= m)
        unheap(heaplast);
}

/* Turbo's object assignment: n bytes, all but the target's link to its
   virtual-method table at off */
void p7_ocopy(unsigned char *d, const unsigned char *s, int n, int off)
{
    memmove(d, s, (size_t)off);
    memmove(d + off + 4, s + off + 4, (size_t)(n - off - 4));
}

/* MemAvail and MaxAvail: the heap is the host's, and large */
int p7_mavl(void)
{
    return 655360;
}

int p7_scmp(const unsigned char *a, const unsigned char *b, int n)
{
    int i;
    for (i = 0; i < n; i++)
        if (a[i] != b[i])
            return a[i] < b[i] ? -1 : 1;
    return 0;
}

/* Turbo: the elements outside lo..hi dropped; they are bytes' first and
   last */
void p7_smsk(unsigned char *s, int lo, int hi)
{
    memset(s, 0, (size_t)lo / 8);
    memset(s + hi / 8 + 1, 0, (size_t)(31 - hi / 8));
}

void p7_sadd(unsigned *s, int v, int line)
{
    if (v < 0 || v > 255)
        p7_err(8, line);
    s[v >> 5] |= 1u << (v & 31);
}

/* BP 7's Exclude */
void p7_sdel(unsigned *s, int v, int line)
{
    if (v < 0 || v > 255)
        p7_err(8, line);
    s[v >> 5] &= ~(1u << (v & 31));
}

void p7_srng(unsigned *s, int lo, int hi, int line)
{
    int v;
    if (lo > hi)
        return;
    if (lo < 0 || hi > 255)
        p7_err(8, line);
    for (v = lo; v <= hi; v++)
        s[v >> 5] |= 1u << (v & 31);
}

void p7_sunn(unsigned *d, const unsigned *a, const unsigned *b)
{
    int i;
    for (i = 0; i < 8; i++)
        d[i] = a[i] | b[i];
}

void p7_sdif(unsigned *d, const unsigned *a, const unsigned *b)
{
    int i;
    for (i = 0; i < 8; i++)
        d[i] = a[i] & ~b[i];
}

void p7_sint(unsigned *d, const unsigned *a, const unsigned *b)
{
    int i;
    for (i = 0; i < 8; i++)
        d[i] = a[i] & b[i];
}

int p7_seq(const unsigned *a, const unsigned *b)
{
    int i;
    for (i = 0; i < 8; i++)
        if (a[i] != b[i])
            return 0;
    return 1;
}

int p7_sle(const unsigned *a, const unsigned *b)
{
    int i;
    for (i = 0; i < 8; i++)
        if (a[i] & ~b[i])
            return 0;
    return 1;
}

/* ISO 7185 6.9.3.4.1: a floating-point field is a sign (a minus or a space),
   a digit, a point, digits, "e", a sign, and the exponent; at least one
   digit after the point.  6.9.3.4.2: fixed point is a minus if negative,
   then the digits, d of them after the point.  Either is right-justified
   in w. */
/* Turbo Pascal's real to text, held to TP 5.5's output (docs/plans/
   turbo.md).  Its real has a 40-bit significand.  The value is rounded
   once, half away from zero, at the digit asked for or at its 11th
   significant digit, whichever comes first; a fixed form shows zeros
   past that.  With no fraction digits given, a field of w shows w - 7 of
   them in E form, from 1 to 10.  A fixed form shows at most 11. */
/* With $N+ the 8087's writer: no 40-bit rounding (its extended holds a
   double whole), 18 significant digits, a field of w showing w - 9 of
   them in E form (1 to 17), a four-digit exponent. */
static int tpreal(double x, int w, int d, char *buf)
{
    char dg[48];     /* the value's digits: d0.d1d2... times 10^e */
    char v[400];
    int e, neg, n = 0, i, k, p, r, hi, cnt;
    int sig = n87 ? 18 : 11;
    if (x == 0)
        x = 0;       /* no negative zero */
    else if (n87)
        ;
    else {
        int b;
        double m = frexp(x, &b);
        x = ldexp(rint(ldexp(m, 40)), b - 40);
    }
    neg = x < 0;
    if (neg)
        x = -x;
    {
        char t[64];
        snprintf(t, sizeof t, "%.40e", x);
        dg[0] = t[0];
        for (i = 1; i <= 40; i++)
            dg[i] = t[i + 1];
        e = atoi(t + 43);
    }
    if (d < 0 || (n87 && x != 0 && e >= 36)) {
        /* E form; $N+ gives a fixed form of 10^36 or more this way too,
           all 18 digits */
        int nd = d < 0 ? w - (n87 ? 9 : 7) : sig - 1;
        if (nd < 1) nd = 1;
        if (nd > sig - 1) nd = sig - 1;
        if (dg[nd + 1] >= '5') {
            for (k = nd; k >= 0 && dg[k] == '9'; k--)
                dg[k] = '0';
            if (k < 0) {
                dg[0] = '1';
                e++;
            } else
                dg[k]++;
        }
        buf[n++] = neg ? '-' : ' ';
        buf[n++] = dg[0];
        buf[n++] = '.';
        for (i = 1; i <= nd; i++)
            buf[n++] = dg[i];
        n += sprintf(buf + n, n87 ? "E%c%04d" : "E%c%02d", e < 0 ? '-' : '+',
                     e < 0 ? -e : e);
        return n;
    }
    if (d > sig)
        d = sig;
    /* places hi (room for a carry) down to -d, then the rounding digit;
       rounded at place r, the last kept */
    r = -d;
    if (x != 0 && e - (sig - 1) > r)
        r = e - (sig - 1);
    hi = (e > 0 ? e : 0) + 1;
    cnt = hi + d + 1;
    if (cnt > (int)sizeof v)
        cnt = sizeof v;
    for (k = 0; k < cnt; k++) {
        p = hi - k;     /* place value 10^p */
        v[k] = (x != 0 && p >= r && e - p >= 0 && e - p <= 40)
               ? dg[e - p] : '0';
    }
    p = r - 1;          /* the digit that decides the rounding */
    if (x != 0 && e - p >= 0 && e - p <= 40 && dg[e - p] >= '5') {
        for (k = hi - r; k >= 0 && v[k] == '9'; k--)
            v[k] = '0';
        if (k >= 0)
            v[k]++;
    }
    if (neg)
        buf[n++] = '-';
    for (k = 0; k < hi && v[k] == '0'; k++)
        ;
    for (; k <= hi; k++)
        buf[n++] = v[k];
    if (d > 0) {
        buf[n++] = '.';
        for (i = 1; i <= d; i++)
            buf[n++] = v[hi + i];
    }
    return n;
}

/* |x| lies exactly half way between two numbers of d places after the
   point (d may be negative: 10, 100, ... apart).  A double with k bits
   after the point has k digits there, the last a 5, so for d >= 0 it is
   one with d + 1 of them. */
static int halfway(double x, int d)
{
    double p = 1;
    x = fabs(x);
    if (d >= 0) {
        double y;
        if (d > 1074)
            return 0;
        y = ldexp(x, d + 1);
        return y < 9007199254740992.0 && floor(y) == y && fmod(y, 2) == 1;
    }
    if (d < -22)        /* 5 to the 23rd has more bits than a double */
        return 0;
    while (d++ < 0)
        p *= 10;
    return fmod(x, p) == p / 2;
}

/* x as printf's %.*e or %.*f has it, but a half rounded away from zero
   (ISO 6.9.3.4: half a unit is added and the rest cut off), and a minus
   only before a digit that is not 0 */
static int isoreal(double x, int expo, int d, char *buf, int size)
{
    const char *form = expo ? "%.*e" : "%.*f";
    char t[640];
    int n, i, k, place = d;
    n = snprintf(buf, size, form, d, x);
    /* one place more: the exponent before the rounding, and all of a
       number that is half way */
    k = snprintf(t, sizeof t, form, d + 1, x);
    i = n;
    if (expo) {
        i = (int)(strchr(buf, 'e') - buf);
        k = (int)(strchr(t, 'e') - t);
        place = d - atoi(t + k + 1);
    }
    /* printf rounds a half to an even digit; if that was down, the digit
       is the one cut off at, and one more never carries */
    if (halfway(x, place) && buf[i - 1] == t[k - 2])
        buf[i - 1]++;
    if (buf[0] == '-') {
        for (i = 1; buf[i] == '0' || buf[i] == '.'; i++)
            ;
        if (buf[i] == 0 || buf[i] == 'e') {
            memmove(buf, buf + 1, n);
            n--;
        }
    }
    return n;
}

void p7_wrr(double x, int w, int d, p7file *f)
{
    /* a double's integer part is about 309 digits, plus a fraction */
    char buf[640];
    int n, digits;
    if (turbo) {
        width(w);
        if (d == -2147483647)
            d = -1;
        n = tpreal(x, w, d, buf);
        if (wfile(f, 0))
            return;
        pad(w - n, f);
        owrite(buf, n, f);
        return;
    }
    width(w);
    if (d == -2147483647)     /* no fraction digits given */
        d = -1;
    else if (d < 1)
        p7_err(23, 0);
    if (d < 0) {
        digits = w - 7;
        if (digits < 1)
            digits = 1;
        if (digits > 300)
            digits = 300;
        n = isoreal(x, 1, digits, buf + 1, sizeof buf - 1);
        /* a third digit of the exponent takes one of the fraction's */
        if (digits > 1 && buf[1 + n - 4] != 'e') {
            digits--;
            n = isoreal(x, 1, digits, buf + 1, sizeof buf - 1);
        }
        if (buf[1] == '-')
            memmove(buf, buf + 1, n + 1);
        else {
            buf[0] = ' ';
            n++;
        }
    } else {
        if (d > 300)
            d = 300;
        n = isoreal(x, 0, d, buf, sizeof buf);
    }
    if (n < 0 || n >= (int)sizeof buf)
        n = (int)sizeof buf - 1;
    if (wfile(f, 0))
        return;
    pad(w - n, f);
    owrite(buf, n, f);
}

int p7_round(double x)
{
    double a = fabs(x), r = floor(a);
    /* not floor(a + 0.5): the sum is rounded itself, to 1 for the number
       just below a half */
    if (a - r >= 0.5)
        r = r + 1;
    if (x < 0)
        r = -r;
    /* NaN fails both comparisons.  -2147483648 is a representable int */
    if (!(r >= -2147483648.0 && r <= 2147483647.0))
        p7_err(12, 0);
    return (int)r;
}

double p7_ln(double x)
{
    if (!(x > 0))
        p7_err(10, 0);
    return log(x);
}

double p7_sqrt(double x)
{
    if (x < 0)
        p7_err(11, 0);
    return sqrt(x);
}

/* ---------------------------------------------------------------- files */

/* why name could not be opened, as DOS numbers it: 3 its directory
   is not there, 5 it is there and refused, else 2 */
static int doserrno(const char *name)
{
    struct stat st;
    char d[1024];
    const char *sl = strrchr(name, '/');
    if (stat(name, &st) == 0)
        return 5;
    if (sl && sl != name) {
        size_t k = (size_t)(sl - name);
        if (k >= sizeof d)
            k = sizeof d - 1;
        memcpy(d, name, k);
        d[k] = 0;
        if (stat(d, &st) != 0 || !S_ISDIR(st.st_mode))
            return 3;
    }
    return 2;
}

/* writing: 0 reset, 1 rewrite, 2 append (Turbo's).  A Turbo typed or
   untyped file is opened for both reading and writing, mode 3. */
/* append's file: at its end, or at a ^Z in its last 128 bytes, which is
   cut off with what follows, as TP has it */
static FILE *openappend(const char *name)
{
    unsigned char b[128];
    long end, at;
    int n, k;
    FILE *fp = fopen(name, "r+b");
    if (!fp)
        return 0;
    fseek(fp, 0, SEEK_END);
    end = ftell(fp);
    at = end > 128 ? end - 128 : 0;
    fseek(fp, at, SEEK_SET);
    n = (int)fread(b, 1, 128, fp);
    for (k = 0; k < n && b[k] != 26; k++)
        ;
    at = k < n ? at + k : end;
    fseek(fp, at, SEEK_SET);
    if (at < end) {
        fflush(fp);
        ftruncate(fileno(fp), (int)at);
    }
    return fp;
}

static int isdir(const char *name)
{
    struct stat st;
    return stat(name, &st) == 0 && S_ISDIR(st.st_mode);
}

static void openf(p7file *f, int size, int text, int writing)
{
    const char *name = 0;
    int both = turbo && !text;
    if (PENDING)
        return;
    /* a text file a program's device driver serves */
    if (turbo && text && drvopen(f, writing))
        return;
    /* Input and Output as the program got them; once assign, or the
       era's reset(input, name), has named one, it opens as any file
       does: TP 5.5 reads the named file, and says 2 for a missing one */
    if ((f == p7_in || f == p7_out) && f->arg >= 0) {
        if (f->mode != (writing ? 2 : 1))
            ioerr(writing ? 13 : 14, writing ? 105 : 104, 0);
        /* neither rewound nor emptied: what went down a pipe cannot be
           taken back, and a program must not answer otherwise for a
           file; TP 5.5 does neither either */
        return;
    }
    if (f->arg > 0 && f->arg < p7_argc)
        name = p7_argv[f->arg];
    else if (f->arg < 0)
        name = fnames[-f->arg - 1];
    if (turbo && !name) {           /* Turbo: never assigned */
        ioerr(24, 102, 0);
        return;
    }
    if (name && !*name) {           /* Turbo's assign(f, ''): the console */
        if (f->fp && f->fp != stdin && f->fp != stdout)
            fclose(f->fp);
        f->fp = writing ? stdout : stdin;
    } else if (name) {
        if (f->fp && f->fp != stdin && f->fp != stdout)
            fclose(f->fp);
        if (isdir(name))
            f->fp = 0;
        else if (writing == 2)
            f->fp = openappend(name);
        else if (both)     /* FileMode 0: reset opens to read only */
            f->fp = fopen(name, writing ? "w+b" :
                          p7_filemode == 0 ? "rb" : "r+b");
        else
            f->fp = fopen(name, writing ? "wb" : "rb");
    } else if (!f->fp) {
        if (!writing)
            p7_err(24, 0);
        f->fp = tmpfile();
    } else if (writing) {
        fclose(f->fp);
        f->fp = tmpfile();
    } else {
        fflush(f->fp);
        rewind(f->fp);
    }
    if (!f->fp) {
        f->mode = 0;
        ioerr(16, name ? doserrno(name) : 2, 0);
        return;
    }
    forget(f);
    if (nopen < 256)
        open_files[nopen++] = f;
    f->mode = both ? 3 : writing ? 2 : 1;
    f->state = 0;
    f->text = text;
    f->size = size;
    f->eoln = 0;
    f->last = both && !writing && p7_filemode == 0 ? 2 : !writing;
    tpopened(f, writing);
}

void p7_reset(p7file *f, int size, int text)
{
    openf(f, size, text, 0);
}

void p7_rwrt(p7file *f, int size, int text)
{
    openf(f, size, text, 1);
}

/* ------------------------------------------------------ Turbo's files */

/* assign(f, name): name a Turbo string; '' the console */
void p7_asgn(p7file *f, const tstr *s)
{
    unname(f);
    {
        int k;
        for (k = 0; k < 256 && fnames[k]; k++)
            ;
        if (k == 256)
            p7_err(16, 0);
        fnames[k] = malloc((size_t)s[0] + 1);
        if (!fnames[k])
            p7_err(9, 0);
        memcpy(fnames[k], s + 1, s[0]);
        fnames[k][s[0]] = 0;
        {   /* DOS's directory separator is the host's */
            char *q;
            for (q = fnames[k]; *q; q++)
                if (*q == '\\')
                    *q = '/';
        }
        {   /* DOS's device names: CON the console (as ''), NUL nothing,
               PRN and LPT1-3 the list file the Printer unit writes */
            char u[8];
            int j;
            for (j = 0; j < 7 && fnames[k][j]; j++)
                u[j] = (char)(fnames[k][j] >= 'a' && fnames[k][j] <= 'z'
                              ? fnames[k][j] - 32 : fnames[k][j]);
            u[j] = 0;
            if (j > 0 && u[j - 1] == ':')
                u[--j] = 0;
            if (fnames[k][j + (fnames[k][j] == ':')] == 0) {
                const char *dev = 0;
                if (!strcmp(u, "CON"))
                    dev = "";
                else if (!strcmp(u, "NUL"))
                    dev = "/dev/null";
                else if (!strcmp(u, "PRN") || !strcmp(u, "LPT1") ||
                         !strcmp(u, "LPT2") || !strcmp(u, "LPT3"))
                    dev = "PRN";
                if (dev) {
                    free(fnames[k]);
                    fnames[k] = malloc(strlen(dev) + 1);
                    if (!fnames[k])
                        p7_err(9, 0);
                    strcpy(fnames[k], dev);
                }
            }
        }
        fnowner[k] = f;
        f->arg = -(k + 1);
    }
    if (turbo)
        tpassign(f, fnames[-f->arg - 1]);
}

void p7_apnd(p7file *f)
{
    openf(f, 1, 1, 2);
}

void p7_close(p7file *f)
{
    if (PENDING)
        return;
    if (f->mode == 0) {
        ioerr(0, 103, 0);
        return;
    }
    if (tpdrv(f)) {
        drvclose(f);
        return;
    }
    if (turbo)
        tpsetw(f, TP_MODE, fmClosed);
    if (f->fp && f->fp != stdin && f->fp != stdout)
        fclose(f->fp);
    else if (f->fp)
        fflush(f->fp);
    f->fp = 0;
    f->mode = 0;
    forget(f);
}

static const char *fname(p7file *f)
{
    return f->arg < 0 ? fnames[-f->arg - 1] : 0;
}

/* ----------------------------------------- Turbo's directories, Dos */

/* a Turbo string as a C one, in b (256 bytes) */
static char *tcs(char *b, const tstr *s)
{
    memcpy(b, s + 1, s[0]);
    b[s[0]] = 0;
    return b;
}

/* DOS paths use \; the host uses / */
static void dosslash(char *b)
{
    char *p;
    for (p = b; *p; p++)
        if (*p == '\\')
            *p = '/';
}

/* ChDir, MkDir, RmDir: IOResult 3 (no such path) or 5 (refused) */
void p7_chdir(const tstr *s, int line)
{
    char b[256];
    if (s[0] == 0)              /* TP: ChDir('') does nothing */
        return;
    tcs(b, s);
    dosslash(b);
    if (!PENDING && chdir(b) != 0)
        ioerr(16, errno == ENOENT ? 3 : 5, line);
}

void p7_mkdir(const tstr *s, int line)
{
    char b[256];
    tcs(b, s);
    dosslash(b);
    if (!PENDING && mkdir(b, 0777) != 0)
        ioerr(16, errno == ENOENT ? 3 : 5, line);
}

void p7_rmdir(const tstr *s, int line)
{
    char b[256];
    tcs(b, s);
    dosslash(b);
    if (!PENDING && rmdir(b) != 0)
        ioerr(16, errno == ENOENT ? 3 : 5, line);
}

/* GetDir(drive, s): the current directory, whatever the drive */
void p7_gdir(int drive, tstr *s, int max)
{
    char b[1024];
    (void)drive;
    if (!getcwd(b, sizeof b))
        strcpy(b, "/");
    tostr(s, max, b, (int)strlen(b), 0);
}

/* DOS's attributes for what stat says: directories $10, files $20
   (archive), not writable $01, a dot file hidden ($02) */
static int dosattr(const char *path, const struct stat *st)
{
    const char *b = strrchr(path, '/');
    int a;
    b = b ? b + 1 : path;
    a = S_ISDIR(st->st_mode) ? 0x10 : 0x20;
    if (!(st->st_mode & S_IWUSR))
        a |= 0x01;
    if (b[0] == '.' && strcmp(b, ".") && strcmp(b, ".."))
        a |= 0x02;
    return a;
}

/* a time as DOS packs it, the local time */
static int dostime(time_t t)
{
    struct tm *tm = localtime(&t);
    if (!tm || tm->tm_year < 80)
        return 0;
    return (tm->tm_year - 80) << 25 | (tm->tm_mon + 1) << 21 |
           tm->tm_mday << 16 | tm->tm_hour << 11 | tm->tm_min << 5 |
           tm->tm_sec / 2;
}

/* GetFAttr(f, attr): the error (DosError) */
int p7e_dosgetfattr(p7file *f, unsigned short *attr)
{
    struct stat st;
    const char *n;
    f = (p7file *)((unsigned char *)f + TPREC);   /* past TP's record */
    n = fname(f);
    if (!n || stat(n, &st) != 0)
        return 2;
    *attr = (unsigned short)dosattr(n, &st);
    return 0;
}

/* SetFAttr(f, attr): only read-only means something here */
int p7e_dossetfattr(p7file *f, int attr)
{
    struct stat st;
    const char *n;
    f = (p7file *)((unsigned char *)f + TPREC);   /* past TP's record */
    n = fname(f);
    if (!n || stat(n, &st) != 0)
        return 2;
    if (chmod(n, attr & 1 ? st.st_mode & ~0222 : st.st_mode | S_IWUSR))
        return 5;
    return 0;
}

/* GetFTime(f, time): its modification time, packed */
int p7e_dosgetftime(p7file *f, int *t)
{
    struct stat st;
    const char *n;
    f = (p7file *)((unsigned char *)f + TPREC);   /* past TP's record */
    n = fname(f);
    if (!n || stat(n, &st) != 0)
        return 6;
    *t = dostime(st.st_mtime);
    return 0;
}

int p7e_dosexists(const tstr *s)
{
    char b[256];
    struct stat st;
    tcs(b, s);
    dosslash(b);
    return stat(b, &st) == 0 && !S_ISDIR(st.st_mode);
}

/* FExpand: the path made whole, from the current directory, with . and
   .. taken out */
void p7e_dosfexpand(const tstr *s, tstr *res)
{
    char in[256], b[1024], out[1024], *p;
    char *part[256];
    int n = 0, k;
    tcs(in, s);
    for (p = in; *p; p++)
        if (*p == '\\')
            *p = '/';
    if (in[0] == '/')
        strcpy(b, in);
    else {
        if (!getcwd(b, sizeof b - 300))
            strcpy(b, "/");
        strcat(b, "/");
        strcat(b, in);
    }
    for (p = strtok(b, "/"); p && n < 256; p = strtok(0, "/"))
        if (!strcmp(p, ".."))
            n = n > 0 ? n - 1 : 0;
        else if (strcmp(p, "."))
            part[n++] = p;
    out[0] = 0;
    for (k = 0; k < n; k++) {
        strcat(out, "/");
        strcat(out, part[k]);
    }
    cstr(res, n ? out : "/");
}

/* FindFirst and FindNext.  A search's matches are gathered at once,
   sorted by name (the host's order is no order); SearchRec's first fill
   byte numbers the search.  DOS's rule for attributes: plain and
   read-only files always match, directories and hidden files only when
   asked for. */
#define NSEARCH 16
static struct search {
    char **names;
    int n, next;
} searches[NSEARCH];

/* one 8.3 field: * and ? do not cross the dot that split the name */
static int fieldmatch(const char *p, int pn, const char *s, int sn)
{
    int i = 0, j = 0;
    while (i < pn) {
        if (p[i] == '*') {
            for (; j <= sn; j++)
                if (fieldmatch(p + i + 1, pn - i - 1, s + j, sn - j))
                    return 1;
            return 0;
        }
        if (j >= sn)
            return 0;
        if (p[i] != '?') {
            int a = p[i], b = s[j];
            if (a >= 'a' && a <= 'z') a -= 32;
            if (b >= 'a' && b <= 'z') b -= 32;
            if (a != b)
                return 0;
        }
        i++;
        j++;
    }
    return j == sn;
}

static void split83(const char *s, const char **name, int *nlen,
                    const char **ext, int *elen)
{
    const char *dot = strrchr(s, '.');
    if (dot) {
        *name = s;
        *nlen = (int)(dot - s);
        *ext = dot + 1;
        *elen = (int)strlen(dot + 1);
    } else {
        *name = s;
        *nlen = (int)strlen(s);
        *ext = "";
        *elen = 0;
    }
}

/* DOS matches the name and the extension separately.  * does not
   match a file that has an extension; *.* does, and is special-cased */
static int dosmatch(const char *p, const char *s)
{
    const char *pn, *pe, *sn, *se;
    int pnl, pel, snl, sel;
    split83(p, &pn, &pnl, &pe, &pel);
    split83(s, &sn, &snl, &se, &sel);
    return fieldmatch(pn, pnl, sn, snl) && fieldmatch(pe, pel, se, sel);
}

static int byname(const void *a, const void *b)
{
    return strcmp(*(char *const *)a, *(char *const *)b);
}

/* SearchRec as Turbo lays it out: fill 21, attr 1, time 4, size 4,
   name string[12] */
int p7e_dosfindnext(unsigned char *sr);
void p7e_dosfindclose(unsigned char *sr);

int p7e_dosfindfirst(const tstr *pat, int attr, unsigned char *sr)
{
    char b[256], dir[256], *slash, *pp;
    DIR *d;
    struct dirent *e;
    struct search *s;
    int k;
    for (k = 1; k < NSEARCH && searches[k].names; k++)
        ;
    if (k == NSEARCH) {            /* the oldest given up */
        k = 1;
        p7e_dosfindclose((unsigned char *)"\1");
    }
    s = &searches[k];
    tcs(b, pat);
    for (pp = b; *pp; pp++)
        if (*pp == '\\')
            *pp = '/';
    slash = strrchr(b, '/');
    if (slash) {
        memcpy(dir, b, (size_t)(slash - b + 1));
        dir[slash - b + 1] = 0;
        pp = slash + 1;
    } else {
        strcpy(dir, "");
        pp = b;
    }
    d = opendir(*dir ? dir : ".");
    if (!d)
        return 3;
    s->names = malloc(sizeof(char *));
    s->n = 0;
    s->next = 0;
    while ((e = readdir(d)) != 0) {
        char path[1024];
        struct stat st;
        int a;
        int star = !strcmp(pp, "*.*");
        if (!star && !dosmatch(pp, e->d_name))
            continue;
        snprintf(path, sizeof path, "%s%s", dir, e->d_name);
        if (stat(path, &st) != 0)
            continue;
        a = dosattr(path, &st);
        if ((a & 0x12) & ~attr)
            continue;
        s->names = realloc(s->names, (size_t)(s->n + 1) * sizeof(char *));
        s->names[s->n++] = strdup(path);
    }
    closedir(d);
    qsort(s->names, (size_t)s->n, sizeof(char *), byname);
    memset(sr, 0, 43);
    sr[0] = (unsigned char)k;
    return p7e_dosfindnext(sr);
}

int p7e_dosfindnext(unsigned char *sr)
{
    struct search *s = sr[0] < NSEARCH ? &searches[sr[0]] : 0;
    struct stat st;
    const char *path, *b;
    int t, z;
    if (!s || !s->names)
        return 18;
    if (s->next >= s->n) {
        p7e_dosfindclose(sr);
        return 18;
    }
    path = s->names[s->next++];
    if (stat(path, &st) != 0)
        return p7e_dosfindnext(sr);
    b = strrchr(path, '/');
    b = b ? b + 1 : path;
    sr[21] = (unsigned char)dosattr(path, &st);
    t = dostime(st.st_mtime);
    z = S_ISDIR(st.st_mode) ? 0 : (int)st.st_size;   /* DOS's */
    memcpy(sr + 22, &t, 4);
    memcpy(sr + 26, &z, 4);
    cstr(sr + 30, b);
    if (sr[30] > 12)
        sr[30] = 12;
    return 0;
}

void p7e_dosfindclose(unsigned char *sr)
{
    struct search *s = &searches[sr[0] < NSEARCH ? sr[0] : 0];
    int k;
    for (k = 0; k < s->n; k++)
        free(s->names[k]);
    free(s->names);
    s->names = 0;
    s->n = 0;
}

/* ------------------------------------------ Turbo's file records (S5) */

/* the run-time's own OpenFunc, InOutFunc, FlushFunc and CloseFunc, as
   Assign puts them: a mark, never called */
static int tpnative(void)
{
    return 0;
}

/* Assign: the record as TP's Assign leaves it */
static void tpassign(p7file *f, const char *name)
{
    unsigned char *r = tprec(f);
    size_t k = strlen(name);
    memset(r, 0, TPREC);
    tpsetw(f, TP_MODE, fmClosed);
    tpsetw(f, TP_SIZE, 128);
    tpsetp(f, TP_BPTR, r + TP_BUF);
    tpsetp(f, TP_OPEN, (void *)tpnative);
    tpsetp(f, TP_INOUT, (void *)tpnative);
    tpsetp(f, TP_FLUSH, (void *)tpnative);
    tpsetp(f, TP_CLOSE, (void *)tpnative);
    if (k > 79)
        k = 79;
    memcpy(r + TP_NAME, name, k);
}

/* input and output: assigned to the console, open */
static void tpstd(p7file *f, unsigned mode)
{
    tpassign(f, "");
    tpsetw(f, TP_MODE, mode);
    tpsetw(f, TP_HANDLE, mode == fmInput ? 0 : 1);
}

/* a text file a program's device driver serves */
static int tpdrv(p7file *f)
{
    return turbo && tpw(f, TP_PRIV) == 1;
}

/* one of a driver's functions, of the record: its result, an I/O
   error if not 0 */
static int drvcall(p7file *f, int o)
{
    void *fn = tpp(f, o);
    int r;
    if (!fn || fn == (void *)tpnative)
        return 0;
    r = p7fn1(fn, (int)(long)tprec(f));
    if (r)
        ioerr(0, r, 0);
    return r;
}

/* Reset, Rewrite, Append of a text file whose OpenFunc is a program's:
   1 if so (done) */
static int drvopen(p7file *f, int writing)
{
    void *fn = tpp(f, TP_OPEN);
    if (!fn || fn == (void *)tpnative)
        return 0;
    forget(f);
    if (nopen < 256)
        open_files[nopen++] = f;
    tpsetw(f, TP_PRIV, 1);
    tpsetw(f, TP_MODE, writing == 0 ? fmInput : writing == 1 ? fmOutput
                                                             : fmInOut);
    tpsetw(f, TP_BPOS, 0);
    tpsetw(f, TP_BEND, 0);
    f->fp = 0;
    f->mode = writing ? 2 : 1;
    f->state = 0;
    f->text = 1;
    f->size = 1;
    f->eoln = 0;
    f->last = !writing;
    drvcall(f, TP_OPEN);
    if (tpw(f, TP_MODE) == fmInOut)     /* Append: output from here */
        tpsetw(f, TP_MODE, fmOutput);
    return 1;
}

/* a driver's next character, EOF at its end */
static int drvget(p7file *f)
{
    unsigned char *b;
    unsigned pos;
    if (tpw(f, TP_BPOS) >= tpw(f, TP_BEND)) {
        tpsetw(f, TP_BPOS, 0);
        tpsetw(f, TP_BEND, 0);
        drvcall(f, TP_INOUT);
        if (tpw(f, TP_BPOS) >= tpw(f, TP_BEND))
            return EOF;
    }
    b = tpp(f, TP_BPTR);
    pos = tpw(f, TP_BPOS);
    tpsetw(f, TP_BPOS, pos + 1);
    return b[pos] == 26 ? EOF : b[pos];   /* ^Z, the end, as TP has it */
}

static void drvput(p7file *f, int c)
{
    unsigned char *b = tpp(f, TP_BPTR);
    unsigned pos = tpw(f, TP_BPOS);
    b[pos] = (unsigned char)c;
    tpsetw(f, TP_BPOS, pos + 1);
    if (pos + 1 >= tpw(f, TP_SIZE))
        drvcall(f, TP_INOUT);
}

/* Close of a driver's file: the buffer written, then CloseFunc */
static void drvclose(p7file *f)
{
    if (tpw(f, TP_MODE) == fmOutput && tpw(f, TP_BPOS) > 0)
        drvcall(f, TP_INOUT);
    drvcall(f, TP_CLOSE);
    tpsetw(f, TP_MODE, fmClosed);
    tpsetw(f, TP_PRIV, 0);
    f->mode = 0;
    forget(f);
}

/* the end of a Read, Readln, Write or Writeln of a text file */
void p7_tend(p7file *f)
{
    if (tpdrv(f) && f->mode != 0)
        drvcall(f, TP_FLUSH);
}

/* an open file's record after a native open */
static void tpopened(p7file *f, int writing)
{
    if (!turbo)
        return;
    tpsetw(f, TP_PRIV, 0);
    tpsetw(f, TP_MODE, !f->text ? fmInOut : writing ? fmOutput : fmInput);
    tpsetw(f, TP_HANDLE, f->fp ? (unsigned)fileno(f->fp) : 0);
    if (!f->text)
        tpsetw(f, TP_SIZE, (unsigned)f->size);
}

/* a program may write Mode and RecSize itself, TP's way of reading a
   text file as an untyped one for a while: the run-time follows */
static void tpfollow(p7file *f)
{
    unsigned m;
    if (!turbo || !f->text || f->mode == 0 || tpdrv(f))
        return;
    m = tpw(f, TP_MODE);
    if (m == fmInOut && f->mode != 3) {
        if (f->mode == 1 && f->state == 1) {     /* the read-ahead back */
            ungetc(f->eoln ? '\n' : f->buf[0], f->fp);
            f->state = 0;
        }
        f->mode = 3;
        f->size = (int)tpw(f, TP_SIZE) ? (int)tpw(f, TP_SIZE) : 1;
    } else if (m == fmInput && f->mode == 3) {
        f->mode = 1;
        f->size = 1;
        f->state = 0;
    } else if (f->mode == 3)
        f->size = (int)tpw(f, TP_SIZE) ? (int)tpw(f, TP_SIZE) : 1;
}


void p7_erase(p7file *f)
{
    const char *n = fname(f);
    if (PENDING)
        return;
    if (!n)
        ioerr(0, 102, 0);
    else if (remove(n) != 0)
        ioerr(0, doserrno(n), 0);
}

void p7_ren(p7file *f, const tstr *s)
{
    char to[256];
    struct stat st;
    const char *n = fname(f);
    if (PENDING)
        return;
    memcpy(to, s + 1, s[0]);
    to[s[0]] = 0;
    dosslash(to);
    if (!n) {
        ioerr(0, 102, 0);
        return;
    }
    /* DOS does not rename onto a file that is there */
    if (stat(n, &st) == 0 && stat(to, &st) == 0) {
        ioerr(0, 5, 0);
        return;
    }
    if (rename(n, to) != 0) {
        ioerr(0, doserrno(n), 0);
        return;
    }
    p7_asgn(f, s);
}

void p7_flush(p7file *f)
{
    if (PENDING)
        return;
    if (f->mode == 0)
        ioerr(0, 103, 0);
    else if (f->mode != 1)          /* one being read: nothing to do */
        fflush(f->fp);
}

/* the open random-access file f, or the error */
static int rafile(p7file *f)
{
    if (PENDING)
        return 1;
    tpfollow(f);
    if (f->mode != 3)
        return ioerr(0, 103, 0);
    return 0;
}

/* 1, and the error, if f was opened to read only */
static int readonly(p7file *f)
{
    return f->last == 2 && ioerr(0, 5, 0);
}

static long fsize(p7file *f)
{
    long here = ftell(f->fp), end;
    fseek(f->fp, 0, SEEK_END);
    end = ftell(f->fp);
    fseek(f->fp, here, SEEK_SET);
    return end;
}

int p7_fsize(p7file *f)
{
    return rafile(f) ? 0 : (int)(fsize(f) / f->size);
}

int p7_fpos(p7file *f)
{
    return rafile(f) ? 0 : (int)(ftell(f->fp) / f->size);
}

void p7_seek(p7file *f, int n)
{
    if (rafile(f))
        return;
    if (n < 0)          /* past the end is no error, as in TP 5.5 */
        ioerr(0, 1, 0);
    else
        fseek(f->fp, (long)n * f->size, SEEK_SET);
}

/* Truncate(f): the file ends at the current position; the console, a
   device, has no end to move */
void p7_trnc(p7file *f)
{
    long here;
    if (rafile(f) || readonly(f))
        return;
    if (f->fp == stdin || f->fp == stdout)
        return;
    fflush(f->fp);
    here = ftell(f->fp);
    if (here < 0 || ftruncate(fileno(f->fp), (int)here) != 0)
        ioerr(0, 5, 0);
}

/* read(f, v) and write(f, v) of a typed file: one record at v */
void p7_trd(p7file *f, void *v)
{
    if (rafile(f))
        return;
    fseek(f->fp, 0, SEEK_CUR);
    if (fread(v, 1, (size_t)f->size, f->fp) != (size_t)f->size)
        ioerr(0, 100, 0);
}

void p7_twr(p7file *f, const void *v)
{
    if (rafile(f) || readonly(f))
        return;
    fseek(f->fp, 0, SEEK_CUR);
    if (fwrite(v, 1, (size_t)f->size, f->fp) != (size_t)f->size)
        ioerr(0, 101, 0);
}

/* blockread/blockwrite of n records at v; *got takes how many were, or
   when got is 0 fewer is an error */
void p7_blkrd(p7file *f, void *v, int n, int *got)
{
    size_t k;
    if (rafile(f)) {
        if (got)
            *got = 0;
        return;
    }
    fseek(f->fp, 0, SEEK_CUR);
    k = fread(v, (size_t)f->size, (size_t)n, f->fp);
    if (got)
        *got = (int)k;
    else if (k != (size_t)n)
        ioerr(0, 100, 0);
}

void p7_blkwr(p7file *f, const void *v, int n, int *got)
{
    size_t k;
    if (rafile(f) || readonly(f)) {
        if (got)
            *got = 0;
        return;
    }
    fseek(f->fp, 0, SEEK_CUR);
    k = fwrite(v, (size_t)f->size, (size_t)n, f->fp);
    if (got)
        *got = (int)k;
    else if (k != (size_t)n)
        ioerr(0, 101, 0);
}

/* fill f^ if it is not: 0, or 1 after an error (Turbo) */
static int fill(p7file *f)
{
    int c;
    if (PENDING)
        return 1;
    tpfollow(f);
    if (f->mode != 1)
        return ioerr(14, 104, 0);
    if (f->state != 0)
        return 0;
    if (!f->text) {
        if (fread(f->buf, 1, (size_t)f->size, f->fp) == (size_t)f->size)
            f->state = 1;
        else
            f->state = 2;
        return 0;
    }
    c = tpdrv(f) ? drvget(f) : getc(f->fp);
    if (crt && f->fp == stdin && isatty(0))
        crtecho(c);
    f->eoln = 1;
    if (turbo && c == '\r') {
        /* TP's line end is a CR, an LF after it passed over (and this
           host's, an LF alone) */
        c = tpdrv(f) ? drvget(f) : getc(f->fp);
        if (c != '\n') {
            f->eoln = 2;
            if (c != EOF)
                tpdrv(f) ? (void)tpsetw(f, TP_BPOS, tpw(f, TP_BPOS) - 1)
                          : (void)ungetc(c, f->fp);
        }
        c = '\n';
    }
    if (turbo && (c == EOF || c == 26)) {
        /* a Turbo text ends at a ^Z, or with its last character, line
           end or not */
        f->state = 2;
        return 0;
    }
    if (c == EOF) {
        if (!f->last) {             /* the last line had no line end */
            f->buf[0] = ' ';
            f->eoln = 1;
            f->last = 1;
            f->state = 1;
        } else
            f->state = 2;
        return 0;
    }
    f->last = c == '\n';
    if (!f->last)
        f->eoln = 0;
    f->buf[0] = (unsigned char)(f->last ? ' ' : c);
    f->state = 1;
    return 0;
}

void *p7_fbuf(p7file *f)
{
    if (f->mode == 1)
        fill(f);
    else if (f->mode == 2)
        f->last = 1;        /* f^ is being given a value */
    return f->buf;
}

int p7_eof(p7file *f)
{
    if (turbo && f->mode == 3)
        return rafile(f) ? 1 : ftell(f->fp) >= fsize(f);
    if (f->mode == 2)
        return 1;
    if (turbo && !PENDING && f->mode == 0)
        return ioerr(0, 103, 0);
    if (fill(f))
        return 1;
    return f->state == 2;
}

/* Turbo's eof of a text file: one that is not being read is error 104 */
int p7_teof(p7file *f)
{
    if (PENDING)
        return 1;
    tpfollow(f);
    if (f->mode == 3)
        return p7_eof(f);
    return fill(f) || f->state == 2;
}

/* Turbo's SeekEoln and SeekEof: eoln and eof past blanks and tabs, and
   for SeekEof past line ends */
int p7_seln(p7file *f)
{
    while (!fill(f) && f->state == 1 && !f->eoln && f->buf[0] <= ' ')
        f->state = 0;
    return f->state != 1 || f->eoln;
}

int p7_seof(p7file *f)
{
    while (!fill(f) && f->state == 1 && f->buf[0] <= ' ')
        f->state = 0;
    return f->state != 1;
}

/* Turbo's read of a string: the characters up to the line end (not taken),
   at most max of them */
void p7_rdt(p7file *f, tstr *d, int max)
{
    int n = 0;
    while (n < max) {
        if (fill(f) || f->state == 2 || f->eoln)
            break;
        d[++n] = f->buf[0];
        f->state = 0;
    }
    d[0] = (tstr)n;
}

/* BP 7's read of a PChar or a zero-based char array: the characters up
   to the line end (not taken) into p, at most max, a #0 after */
void p7_rdpc(char *p, int max, p7file *f)
{
    int n = 0;
    while (n < max) {
        if (fill(f) || f->state == 2 || f->eoln)
            break;
        p[n++] = (char)f->buf[0];
        f->state = 0;
    }
    p[n] = 0;
}

int p7_eoln(p7file *f)
{
    if (fill(f))
        return 1;
    if (f->state == 2) {
        if (turbo)
            return 1;       /* Turbo: true at the end of the file */
        p7_err(15, 0);
    }
    return f->eoln != 0;
}

void p7_get(p7file *f)
{
    fill(f);
    if (f->state == 2) {
        /* Turbo {$I-} records it; ISO ends the program */
        if (turbo)
            ioerr(15, 100, 0);
        else
            p7_err(15, 0);
        return;
    }
    f->state = 0;
}

void p7_put(p7file *f)
{
    if (wfile(f, 0))
        return;
    if (!f->last)
        p7_err(21, 0);
    fwrite(f->buf, 1, (size_t)f->size, f->fp);
    f->last = 0;
}

int p7_rdc(p7file *f)
{
    int c;
    if (fill(f))
        return 0;
    if (f->state == 2) {
        if (turbo)
            return 26;      /* Turbo: ^Z at the end of the file */
        p7_err(15, 0);
    }
    if (turbo && f->eoln) {
        /* Turbo: a line end is a CR, then (unless it was one alone) an
           LF, whatever the host has */
        if (f->eoln == 2)
            f->state = 0;
        else {
            f->eoln = 0;
            f->buf[0] = '\n';
        }
        return '\r';
    }
    c = f->buf[0];
    f->state = 0;
    return c;
}

void p7_rdln(p7file *f)
{
    if (fill(f))
        return;
    while (f->state != 2 && !f->eoln) {
        f->state = 0;
        if (fill(f))
            return;
    }
    if (f->state == 2) {
        if (turbo)
            return;         /* Turbo: readln at the end is no error */
        p7_err(15, 0);
    }
    f->state = 0;
}

/* blanks and line ends before a number: 0, or 1 when there is none */
static int skipblanks(p7file *f)
{
    if (fill(f))
        return 1;
    while (f->state == 1 && (f->buf[0] == ' ' ||
                             turbo && f->buf[0] < ' ')) {
        f->state = 0;
        if (fill(f))
            return 1;
    }
    if (f->state == 2) {
        /* TP 5.5 reads a number at the end as 0, no error, under $I+
           and $I- alike (SWAG's programs count on it) */
        if (turbo)
            return 1;
        p7_err(15, 0);
    }
    return 0;
}

static int peekc(p7file *f)
{
    if (fill(f))
        return -1;
    return f->state == 1 && !f->eoln ? f->buf[0] : -1;
}

/* Turbo's number: the characters up to a blank, a control character or
   the end, taken whole and given to val; 0, or 1 when there is none */
static int tptoken(p7file *f, tstr *t)
{
    int n = 0;
    if (skipblanks(f))
        return 1;
    while (f->state == 1 && !f->eoln && f->buf[0] > ' ') {
        if (n < 255)
            t[++n] = f->buf[0];
        f->state = 0;
        if (fill(f))
            return 1;
    }
    t[0] = (tstr)n;
    return 0;
}

int p7_rdi(p7file *f)
{
    int neg = 0, c, any = 0;
    long long v = 0;
    if (turbo) {
        tstr t[256];
        if (tptoken(f, t))
            return 0;
        neg = p7_vali(t, &c);
        if (c)
            ioerr(17, 106, 0);
        return neg;
    }
    if (skipblanks(f))
        return 0;
    c = peekc(f);
    if (c == '+' || c == '-') {
        neg = c == '-';
        f->state = 0;
        c = peekc(f);
    }
    while (c >= '0' && c <= '9') {
        v = v * 10 + (c - '0');
        if (v > 2147483647LL + neg) {
            ioerr(18, 106, 0);
            return 0;
        }
        any = 1;
        f->state = 0;
        c = peekc(f);
    }
    if (!any) {
        ioerr(17, 106, 0);
        return 0;
    }
    return (int)(neg ? -v : v);
}

double p7_rdr(p7file *f)
{
    char buf[400];
    int n = 0, c, digits = 0;
    if (turbo) {
        tstr t[256];
        double r;
        if (tptoken(f, t))
            return 0;
        r = p7_valr(t, &c);
        if (c)
            ioerr(17, 106, 0);
        return r;
    }
    if (skipblanks(f))
        return 0;
    c = peekc(f);
#define TAKE() do { if (n < 398) buf[n++] = (char)c; f->state = 0; c = peekc(f); } while (0)
#define BAD() do { ioerr(17, 106, 0); return 0; } while (0)
    if (c == '+' || c == '-')
        TAKE();
    while (c >= '0' && c <= '9') {
        TAKE();
        digits++;
    }
    if (!digits)
        BAD();
    if (c == '.') {
        TAKE();
        if (!(c >= '0' && c <= '9'))
            BAD();
        while (c >= '0' && c <= '9')
            TAKE();
    }
    if (c == 'e' || c == 'E') {
        TAKE();
        if (c == '+' || c == '-')
            TAKE();
        if (!(c >= '0' && c <= '9'))
            BAD();
        while (c >= '0' && c <= '9')
            TAKE();
    }
#undef TAKE
#undef BAD
    buf[n] = 0;
    errno = 0;
    {
        double r = strtod(buf, 0);
        if (errno == ERANGE && isinf(r)) {
            ioerr(27, 106, 0);
            return 0;
        }
        return r;
    }
}

void p7_pack(const unsigned char *src, unsigned char *dst, int n, int ss, int ds)
{
    int k;
    for (k = 0; k < n; k++, src += ss, dst += ds) {
        if (ss == ds)
            memcpy(dst, src, (size_t)ss);
        else if (ds == 1)
            *dst = *src;                    /* little-endian: the low byte */
        else {
            memset(dst, 0, (size_t)ds);
            *dst = *src;
        }
    }
}

int p7_trunc(double x)
{
    /* trunc(-2147483648.9) is -2147483648; a NaN fails the comparisons */
    if (!(x < 2147483648.0 && x > -2147483649.0))
        p7_err(20, 0);
    return (int)x;
}

void p7_schk(const unsigned *s, int lo, int hi, int line)
{
    int v;
    for (v = 0; v < 256; v++)
        if ((s[v >> 5] >> (v & 31)) & 1)
            if (v < lo || v > hi)
                p7_err(8, line);
}
