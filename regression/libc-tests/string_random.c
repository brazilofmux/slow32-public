/* HOSTLEG -- <string.h> on random strings: the bytes include 0x80, 0xff
 * and 0x01, the character arguments run from -300 to 300, lengths and
 * counts from 0 to past the strings' ends, and memmove overlaps either
 * way.  One checksum for each group of functions.  It found strchr and
 * strrchr missing the terminator for 0x100 in both libraries
 * (string_char). */
#include <stdio.h>
#include <string.h>

static unsigned long long st = 88172645463325252ull;
static unsigned rnd(void)
{
    st ^= st << 13;
    st ^= st >> 7;
    st ^= st << 17;
    return (unsigned)st;
}

enum { CMP, CHR, RCHR, MEMCHR, SPN, PBRK, STR, LEN, NCPY, CAT, MOVE, SET,
       TOK, COLL, NGROUPS };
static const char *names[NGROUPS] = {
    "strcmp strncmp memcmp", "strchr", "strrchr", "memchr",
    "strspn strcspn", "strpbrk", "strstr", "strlen", "strncpy",
    "strcpy strcat strncat", "memcpy memmove", "memset", "strtok",
    "strcoll strxfrm",
};
static unsigned sum[NGROUPS];

static void mix(int g, long v) { sum[g] = (sum[g] ^ (unsigned)v) * 16777619u; }
static int sg(int v) { return v < 0 ? -1 : v > 0; }
static long at(const char *p, const char *base) { return p ? p - base : -1; }

static void fill(char *s, int n)
{
    static const char al[] = "ab\x80\xff\x01 c";
    for (int i = 0; i < n; i++)
        s[i] = al[rnd() % 7];
    s[n] = 0;
}

int main(void)
{
    char a[80] = {0}, b[80] = {0}, c[200], d[200];
    int i;

    for (int it = 0; it < 3000; it++) {
        int na = rnd() % 40, nb = rnd() % 6, k = rnd() % 45;
        int ch = (int)(rnd() % 600) - 300;
        fill(a, na);
        fill(b, nb);

        mix(CMP, sg(strcmp(a, b)));
        mix(CMP, sg(strncmp(a, b, k)));
        mix(CMP, sg(memcmp(a, b, k < nb ? k : nb)));
        mix(CHR, at(strchr(a, ch), a));
        mix(RCHR, at(strrchr(a, ch), a));
        mix(MEMCHR, at(memchr(a, ch, na), a));
        mix(SPN, strspn(a, b));
        mix(SPN, strcspn(a, b));
        mix(PBRK, at(strpbrk(a, b), a));
        mix(STR, at(strstr(a, b), a));
        mix(LEN, strlen(a));

        memset(c, 'Z', sizeof c);
        strncpy(c, a, k);
        for (i = 0; i < 50; i++)
            mix(NCPY, c[i]);

        memset(c, 'Z', sizeof c);
        strcpy(c, b);
        strncat(c, a, k);
        strcat(c, b);
        for (i = 0; i < 100; i++)
            mix(CAT, c[i]);

        memset(d, 'Q', sizeof d);
        memcpy(d, a, 80);
        {
            int to = rnd() % 30, n = rnd() % 50, from = rnd() % 30;
            memmove(d + to, d + from, n);
        }
        for (i = 0; i < 90; i++)
            mix(MOVE, d[i]);

        memset(c, ch, k);
        for (i = 0; i < k; i++)
            mix(SET, c[i]);

        {
            int count = 0;
            char *p;
            strcpy(c, a);
            for (p = strtok(c, b); p; p = strtok(NULL, b)) {
                mix(TOK, p - c);
                mix(TOK, strlen(p));
                count++;
            }
            mix(TOK, count);
        }

        mix(COLL, sg(strcoll(a, b)));
        mix(COLL, strxfrm(d, a, k));
        if (strlen(a) < (size_t)k)
            mix(COLL, sg(strcmp(d, a)));
    }
    for (i = 0; i < NGROUPS; i++)
        printf("%08x %s\n", sum[i], names[i]);
    return 0;
}
