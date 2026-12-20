/* HOSTLEG -- strchr and strrchr convert their int to char (7.24.5.2,
 * 7.24.5.5), so 0x100 and -0x100 are the null character and find the
 * string's terminator.  Both libraries tested c itself against 0 and
 * found nothing.  The values come through a volatile: clang computes a
 * strchr of constants itself and never calls the library. */
#include <stdio.h>
#include <string.h>

int main(void)
{
    static const char s[] = "ab\x80\xff";
    volatile int cs[] = { 0, 0x100, -0x100, 0x180, -1, 0xff, 'a' + 0x100, 0x200 };
    for (int i = 0; i < 8; i++) {
        int c = cs[i];
        const char *p = strchr(s, c), *q = strrchr(s, c);
        const char *m = memchr(s, c, sizeof s);
        printf("%d: %d %d %d\n", c, p ? (int)(p - s) : -1,
               q ? (int)(q - s) : -1, m ? (int)(m - s) : -1);
    }
    return 0;
}
