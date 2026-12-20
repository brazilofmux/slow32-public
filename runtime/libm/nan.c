/* nan, nanf and nanl.  C defines nan("n") as strtod("NAN(n)", NULL), and
 * nanf and nanl by strtof and strtold (7.12.11.2), so they are written
 * that way: the payload strtod gives a NaN (an integer in C's notation,
 * runtime/dtoa.c) is nan's too.  musl's ignore their argument. */
#include <math.h>
#include <stdlib.h>
#include <string.h>

/* "NAN(" s ")", in buf if it fits, else allocated; NULL if it cannot be */
static char *nan_text(const char *s, char *buf, size_t size)
{
    size_t n = strlen(s);
    char *t = n + 6 <= size ? buf : malloc(n + 6);
    if (t) {
        memcpy(t, "NAN(", 4);
        memcpy(t + 4, s, n);
        t[n + 4] = ')';
        t[n + 5] = '\0';
    }
    return t;
}

double nan(const char *tagp)
{
    char buf[64], *t = nan_text(tagp, buf, sizeof buf);
    double r = t ? strtod(t, NULL) : __builtin_nan("");
    if (t != buf)
        free(t);
    return r;
}

float nanf(const char *tagp)
{
    char buf[64], *t = nan_text(tagp, buf, sizeof buf);
    float r = t ? strtof(t, NULL) : __builtin_nanf("");
    if (t != buf)
        free(t);
    return r;
}

long double nanl(const char *tagp)
{
    return nan(tagp);
}
