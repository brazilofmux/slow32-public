/* HOSTLEG -- strtod and strtof where both libraries were wrong:
 *   - nan(n) was a signalling NaN, its quiet bit clear; the payload is
 *     glibc's, n as an integer in C's notation;
 *   - strtof of a hexadecimal constant with a second point ("0x5.4.e")
 *     read the point's "e" as a digit when it checked a tie, and rounded
 *     0x51cf56.4 away from even;
 *   - a subnormal result from a hexadecimal constant that is not exact
 *     set no ERANGE, and strtof set it for one that is (ERANGE on
 *     underflow is the implementation's choice, 7.22.1.3p10; this is
 *     glibc's, and the decimal path's).
 * Bits are printed, not %a: the host writes subnormals in another form. */
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int main(void)
{
    static const char *t[] = {
        "nan(123)", "-nan(0x7b)", "NAN(017)x", "nan()", "nan(_x)", "nan(abc",
        "0x51cf56.4.e", "0x1.0000018p0", "0x1.0000008p0",
        "0xbf48707p-1084", "0x1p-1074", "0x3p-1075", "0xep-134", "0x1.8p-149",
        "0x1p-1080", "4.9e-324", "2.5e-324",
    };
    for (int i = 0; i < (int)(sizeof t / sizeof t[0]); i++) {
        char *e;
        double d;
        float f;
        unsigned long long db;
        unsigned fb;
        int de, fe;
        errno = 0;
        d = strtod(t[i], &e);
        de = errno == ERANGE;
        errno = 0;
        f = strtof(t[i], &e);
        fe = errno == ERANGE;
        memcpy(&db, &d, sizeof db);
        memcpy(&fb, &f, sizeof fb);
        printf("%-16s %016llx %d  %08x %d  %d\n", t[i], db, de, fb, fe, (int)(e - t[i]));
    }
    return 0;
}
