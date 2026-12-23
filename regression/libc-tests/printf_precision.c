/* HOSTLEG -- integers with more digits asked for than the conversion
 * buffer holds ("%.40d" printed the number alone), and %#lx of zero. */
#include <limits.h>
#include <stdio.h>
#include <string.h>
static char b[8000];
#define P(...) (r = sprintf(b, __VA_ARGS__), printf("%d [%s]\n", r, b))
int main(void) {
    int r;
    P("%#lx %#lX %#lo %#llx %#x %#hhx", 0L, 0L, 0L, 0LL, 0, 0);
    P("%.40d|%.35u|%.33x|%.64llo|%.50lld", -123, 7u, 0xabc, LLONG_MAX, LLONG_MIN);
    P("%45.40d|%-45.40d|%+.31d|% .30d|%.29d|%.32d", 5, 5, 5, 5, 5, -5);
    P("%#.40x|%#.40o|%#40.35x|%050.40d", 0xabc, 077, 0xabc, 9);
    P("%#.0o|%#.0x|%.0d|%+.0d|%5.0d|", 0, 0, 0, 0, 0);
    r = snprintf(b, sizeof b, "%.4095d", -1);
    printf("%d %u\n", r, (unsigned)strlen(b));
    r = snprintf(b, 10, "%.300d", 1);
    printf("%d [%s]\n", r, b);
    return 0;
}
