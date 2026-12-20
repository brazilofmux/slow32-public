/* HOSTLEG -- nan("n") is strtod("NAN(n)", NULL), nanf strtof's and
 * nanl strtold's (7.12.11.2).  musl's nan, nanf and nanl ignored their
 * argument while strtod kept the payload (selfhost ISSUES-139), so
 * nan("123") and strtod("NAN(123)", NULL) were different NaNs (the C
 * manual's chapter 14); runtime/libm/nan.c calls strtod now. */
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int main(void)
{
    static const char *s[] = { "", "123", "0x7b", "017", "abc", "1 2", "-1", "_",
                               "99999999999999999999999",
                               "0000000000000000000000000000000000000000000000000000000000000000000042" };
    unsigned i;

    for (i = 0; i < sizeof s / sizeof s[0]; i++) {
        char t[100];
        double d = nan(s[i]), sd;
        float f = nanf(s[i]), sf;
        long double l = nanl(s[i]), sl;
        unsigned long long bd, bsd, bl, bsl;
        unsigned bf, bsf;
        snprintf(t, sizeof t, "NAN(%s)", s[i]);
        sd = strtod(t, NULL);
        sf = strtof(t, NULL);
        sl = strtold(t, NULL);
        memcpy(&bd, &d, 8);
        memcpy(&bsd, &sd, 8);
        memcpy(&bf, &f, 4);
        memcpy(&bsf, &sf, 4);
        memcpy(&bl, &l, 8);
        memcpy(&bsl, &sl, 8);
        printf("%-8.8s %016llx %08x %016llx %d\n", s[i], bd, bf, bl, bd == bsd && bf == bsf && bl == bsl);
    }
    return 0;
}
