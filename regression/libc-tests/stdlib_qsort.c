/* HOSTLEG -- qsort on inputs that made both libraries' quicksort
 * quadratic: every key equal to the pivot went to one side, and 20,000
 * equal keys took 200 million comparisons (the C manual's chapter 13).
 * Each shape is sorted and checked, and its comparisons must stay under
 * 40 * n, about 3 * n * log2(n); the host's library is far inside that
 * too.  Then random arrays of several element sizes, sorted in order with
 * the same elements, and bsearch over them. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static long ncmp;
static size_t esz;

static int cmpi(const void *a, const void *b)
{
    int x = *(const int *)a, y = *(const int *)b;
    ncmp++;
    return (x > y) - (x < y);
}

static int cmpe(const void *a, const void *b) { return memcmp(a, b, esz); }

static unsigned long long st = 77;
static unsigned rnd(void)
{
    st ^= st << 13;
    st ^= st >> 7;
    st ^= st << 17;
    return (unsigned)st;
}

int main(void)
{
    enum { N = 20000 };
    static const char *shape[] = { "ascending", "descending", "equal",
                                   "scattered", "two keys", "organ pipe" };
    static int a[N];
    static unsigned char buf[3000 * 12], copy[3000 * 12];
    static const size_t sizes[] = { 1, 3, 4, 8, 12 };
    int s, i, bad = 0;

    for (s = 0; s < 6; s++) {
        for (i = 0; i < N; i++)
            a[i] = s == 0 ? i : s == 1 ? N - i : s == 2 ? 7
                 : s == 3 ? (int)((i * 2654435761u) >> 8) : s == 4 ? i % 2
                 : i < N / 2 ? i : N - i;
        ncmp = 0;
        qsort(a, N, sizeof a[0], cmpi);
        for (i = 1; i < N && a[i - 1] <= a[i]; i++)
            ;
        printf("%-10s sorted %d within 40n %d\n", shape[s], i == N, ncmp < 40L * N);
    }

    for (int it = 0; it < 300; it++) {
        size_t n = rnd() % (it < 150 ? 40 : 3000), j;
        unsigned long s1 = 0, s2 = 0;
        int mod = 1 + rnd() % 300;
        unsigned char k = 5, *f;
        esz = sizes[rnd() % 5];
        for (j = 0; j < n * esz; j++)
            buf[j] = (unsigned char)(rnd() % mod);
        memcpy(copy, buf, n * esz);
        qsort(buf, n, esz, cmpe);
        for (j = 1; j < n; j++)
            if (memcmp(buf + (j - 1) * esz, buf + j * esz, esz) > 0)
                bad++;
        for (j = 0; j < n * esz; j++) {
            s1 += (unsigned long)buf[j] * (j % esz + 1);
            s2 += (unsigned long)copy[j] * (j % esz + 1);
        }
        if (s1 != s2)
            bad++;
        if (esz == 1) {
            f = bsearch(&k, buf, n, 1, cmpe);
            if (f ? *f != 5 : memchr(buf, 5, n) != NULL)
                bad++;
        }
    }
    printf("random: %d wrong\n", bad);
    return 0;
}
