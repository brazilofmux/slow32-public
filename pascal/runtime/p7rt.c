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
 * Reals are doubles, in r3:r4 when they are arguments and r1:r2 when results:
 *   p7_wrr(x, w, d)          write(x: w: d); d < 0: write(x: w)
 *   p7_round(x)              round(x), in r1
 *   p7_ln(x), p7_sqrt(x)     ln and sqrt, with ISO's errors
 *
 * memcpy and memset are the C library's, and sin, cos, exp and atan its libm.
 */
#include <stdio.h>
#include <stdlib.h>
#include <math.h>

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
        "ln of a number not greater than zero",
        "sqrt of a negative number",
        "round of a number too large",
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

/* ISO 7185 6.9.3.4.1: a floating-point field is a sign (a minus or a space),
   a digit, a point, digits, "e", a sign, and the exponent; at least one
   digit after the point.  6.9.3.4.2: fixed point is a minus if negative,
   then the digits, d of them after the point.  Either is right-justified
   in w. */
void p7_wrr(double x, int w, int d)
{
    char buf[400];
    int n, digits;
    if (d < 0) {
        digits = w - 7;
        if (digits < 1)
            digits = 1;
        if (digits > 300)
            digits = 300;
        n = snprintf(buf + 1, sizeof buf - 1, "%.*e", digits, x);
        if (buf[1] == '-') {
            n = snprintf(buf, sizeof buf, "%.*e", digits, x);
        } else {
            buf[0] = ' ';
            n++;
        }
    } else {
        if (d > 300)
            d = 300;
        n = snprintf(buf, sizeof buf, "%.*f", d, x);
    }
    pad(w - n);
    fwrite(buf, 1, (size_t)n, stdout);
}

int p7_round(double x)
{
    double r = x < 0 ? -floor(-x + 0.5) : floor(x + 0.5);
    if (r > 2147483647.0 || r < -2147483647.0)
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
