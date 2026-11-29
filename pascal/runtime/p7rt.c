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
    };
    fflush(stdout);
    fprintf(stderr, "p7: run-time error at line %d: %s\n", line,
            code >= 0 && code < (int)(sizeof msg / sizeof msg[0]) ? msg[code] : "error");
    exit(2);
}
