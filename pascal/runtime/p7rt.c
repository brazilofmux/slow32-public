/* p7rt.c -- the run-time library of p7, the ISO 7185 Pascal compiler.
 *
 * The interface is small on purpose, so that a port can write it again in
 * its own assembler: every routine takes 32-bit integers (or an address) in
 * the C calling convention and returns nothing.
 *
 *   p7_init(argc, argv)      the program starts
 *   p7_done()                the program ends normally
 *   p7_wri(v, w)             write(v: w), v an integer
 *   p7_wrc(c, w)             write(c: w), c a char
 *   p7_wrb(b, w)             write(b: w), b a boolean (0 or 1)
 *   p7_wrs(s, n, w)          write(s: w), s a string of n characters
 *   p7_wln()                 writeln
 *   p7_err(code, line)       a run-time error at a source line; never returns
 *   p7_new(n)                new: n bytes, their address in r1
 *   p7_disp(p, line)         dispose(p)
 *   p7_scmp(a, b, n)         two strings of n characters: <0, 0 or >0 in r1
 *
 * Sets are 32 bytes, element k at bit k % 32 of word k / 32 (the code p7
 * emits for "in" reads them so):
 *   p7_sadd(s, v, line)      include v; an error unless 0 <= v <= 255
 *   p7_srng(s, lo, hi, line) include lo..hi
 *   p7_sunn(d, a, b)         d := a + b      p7_sdif  d := a - b
 *   p7_sint(d, a, b)         d := a * b
 *   p7_seq(a, b)             a = b, in r1    p7_sle(a, b)  a <= b
 *
 * memcpy and memset are the C library's.
 */
#include <stdio.h>
#include <stdlib.h>

static int p7_argc;
static char **p7_argv;

void p7_init(int argc, char **argv)
{
    p7_argc = argc;
    p7_argv = argv;
}

void p7_done(void)
{
    fflush(stdout);
}

static void pad(int n)
{
    while (n-- > 0)
        putchar(' ');
}

void p7_wri(int v, int w)
{
    char buf[12];
    unsigned u = v < 0 ? 0u - (unsigned)v : (unsigned)v;
    int n = 0;
    do {
        buf[n++] = (char)('0' + u % 10);
        u /= 10;
    } while (u);
    if (v < 0)
        buf[n++] = '-';
    pad(w - n);
    while (n > 0)
        putchar(buf[--n]);
}

void p7_wrc(int c, int w)
{
    pad(w - 1);
    putchar(c);
}

/* ISO 7185 6.9.3.6: a string narrower than its field is padded on the left;
   a field narrower than the string takes its first characters. */
void p7_wrs(const char *s, int n, int w)
{
    int i;
    if (w < n)
        n = w;
    pad(w - n);
    for (i = 0; i < n; i++)
        putchar(s[i]);
}

/* the case is implementation-defined; P5's is kept */
void p7_wrb(int b, int w)
{
    p7_wrs(b ? "True" : "False", b ? 4 : 5, w);
}

void p7_wln(void)
{
    putchar('\n');
}

void p7_err(int code, int line)
{
    static const char *const msg[] = {
        "error",
        "no case constant matches the selector",
        "mod by a divisor that is not positive",
        "div by zero",
        "index out of range",
        "value out of range",
        "nil pointer dereferenced",
        "dispose of nil",
        "set element out of range",
        "out of memory",
    };
    fflush(stdout);
    fprintf(stderr, "p7: run-time error at line %d: %s\n", line,
            code >= 0 && code < (int)(sizeof msg / sizeof msg[0]) ? msg[code] : "error");
    exit(2);
}

void *p7_new(int n)
{
    void *p = malloc(n > 0 ? (size_t)n : 1);
    if (!p)
        p7_err(9, 0);
    return p;
}

void p7_disp(void *p, int line)
{
    if (!p)
        p7_err(7, line);
    free(p);
}

int p7_scmp(const unsigned char *a, const unsigned char *b, int n)
{
    int i;
    for (i = 0; i < n; i++)
        if (a[i] != b[i])
            return a[i] < b[i] ? -1 : 1;
    return 0;
}

void p7_sadd(unsigned *s, int v, int line)
{
    if (v < 0 || v > 255)
        p7_err(8, line);
    s[v >> 5] |= 1u << (v & 31);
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
