/* qsort, qsort_r and bsearch, for both C libraries: the clang runtime
 * builds this file, and selfhost/stage08/libc/qsort.c is a link to it.
 *
 * Introsort.  Each step takes a median of several elements as the pivot
 * (below) and partitions with Hoare's two scans, each
 * stopping at a key equal to the pivot, so that equal keys are divided
 * evenly.  The two copies this replaces sent every key equal to the
 * pivot to one side, and an array of equal keys took n*n/2 comparisons:
 * 20,000 of them, 200 million (the C manual's chapter 13).  The smaller
 * side is sorted by a recursive call and the larger by the loop, so the
 * stack holds at most log2(n) frames, and when the partitions have gone
 * 2*log2(n) deep without the array getting small, heapsort finishes the
 * range: no input is quadratic.  Ranges of 16 or fewer are sorted by
 * insertion.  The comparison function is called only with pointers into
 * the array. */
#include <stdint.h>
#include <stdlib.h>

typedef int (*qs_cmp)(const void *, const void *, void *);

#define QS_SMALL 16

/* exchange two elements: by word when both are aligned and the size is a
 * whole number of words */
static void qs_swap(char *a, char *b, size_t size)
{
    if ((((uintptr_t)a | (uintptr_t)b | size) & (sizeof(unsigned) - 1)) == 0) {
        unsigned *p = (unsigned *)(void *)a, *q = (unsigned *)(void *)b, t;
        for (size /= sizeof(unsigned); size > 0; size--) {
            t = *p;
            *p++ = *q;
            *q++ = t;
        }
        return;
    }
    while (size-- > 0) {
        char t = *a;
        *a++ = *b;
        *b++ = t;
    }
}

static void qs_insertion(char *base, size_t n, size_t size, qs_cmp cmp, void *arg)
{
    for (size_t i = 1; i < n; i++)
        for (size_t j = i; j > 0 && cmp(base + (j - 1) * size, base + j * size, arg) > 0; j--)
            qs_swap(base + (j - 1) * size, base + j * size, size);
}

/* move element i down the heap of the first n elements */
static void qs_sift(char *base, size_t i, size_t n, size_t size, qs_cmp cmp, void *arg)
{
    for (;;) {
        size_t k = 2 * i + 1;
        if (k >= n)
            return;
        if (k + 1 < n && cmp(base + k * size, base + (k + 1) * size, arg) < 0)
            k++;
        if (cmp(base + i * size, base + k * size, arg) >= 0)
            return;
        qs_swap(base + i * size, base + k * size, size);
        i = k;
    }
}

static void qs_heapsort(char *base, size_t n, size_t size, qs_cmp cmp, void *arg)
{
    size_t i;
    for (i = n / 2; i-- > 0;)
        qs_sift(base, i, n, size, cmp, arg);
    for (i = n; --i > 0;) {
        qs_swap(base, base + i * size, size);
        qs_sift(base, 0, i, size, cmp, arg);
    }
}

/* the one of three elements whose key is between the others' */
static char *qs_med3(char *a, char *b, char *c, qs_cmp cmp, void *arg)
{
    if (cmp(a, b, arg) < 0)
        return cmp(b, c, arg) < 0 ? b : cmp(a, c, arg) < 0 ? c : a;
    return cmp(b, c, arg) > 0 ? b : cmp(a, c, arg) > 0 ? c : a;
}

static void qs_sort(char *base, size_t n, size_t size, qs_cmp cmp, void *arg, int depth)
{
    while (n > QS_SMALL) {
        char *a, *b, *c;
        size_t i, j;

        if (depth-- == 0) {
            qs_heapsort(base, n, size, cmp, arg);
            return;
        }
        /* the pivot, to the front: the median of the first, middle and
         * last elements, or for more than 40 the median of three such
         * medians spread over the range (Tukey's ninther, as Bentley and
         * McIlroy's qsort has it), which an organ pipe does not fool */
        a = base;
        b = base + (n / 2) * size;
        c = base + (n - 1) * size;
        if (n > 40) {
            size_t d = (n / 8) * size;
            a = qs_med3(a, a + d, a + 2 * d, cmp, arg);
            b = qs_med3(b - d, b, b + d, cmp, arg);
            c = qs_med3(c - 2 * d, c - d, c, cmp, arg);
        }
        qs_swap(base, qs_med3(a, b, c, cmp, arg), size);

        /* both scans stop at a key equal to the pivot, so equal keys are
         * exchanged and divided evenly between the two sides */
        i = 0;
        j = n;
        for (;;) {
            do i++; while (i < n && cmp(base + i * size, base, arg) < 0);
            do j--; while (cmp(base + j * size, base, arg) > 0);
            if (i >= j)
                break;
            qs_swap(base + i * size, base + j * size, size);
        }
        qs_swap(base, base + j * size, size);
        /* [0, j) no greater than the pivot, now at j; (j, n) no less */
        if (j <= n - j - 1) {
            qs_sort(base, j, size, cmp, arg, depth);
            base += (j + 1) * size;
            n -= j + 1;
        } else {
            qs_sort(base + (j + 1) * size, n - j - 1, size, cmp, arg, depth);
            n = j;
        }
    }
    qs_insertion(base, n, size, cmp, arg);
}

void qsort_r(void *base, size_t nmemb, size_t size, qs_cmp cmp, void *arg)
{
    int depth = 0;
    size_t n;

    if (base == NULL || nmemb < 2 || size == 0 || cmp == NULL)
        return;
    for (n = nmemb; n > 1; n >>= 1)
        depth += 2;
    qs_sort((char *)base, nmemb, size, cmp, arg, depth);
}

/* qsort is qsort_r with the comparison function as the argument, held in
 * a structure: a function pointer does not convert to void * */
struct qs_plain { int (*cmp)(const void *, const void *); };

static int qs_call_plain(const void *a, const void *b, void *arg)
{
    return ((struct qs_plain *)arg)->cmp(a, b);
}

void qsort(void *base, size_t nmemb, size_t size, int (*compar)(const void *, const void *))
{
    struct qs_plain p;
    p.cmp = compar;
    qsort_r(base, nmemb, size, qs_call_plain, &p);
}

void *bsearch(const void *key, const void *base, size_t nmemb, size_t size,
              int (*compar)(const void *, const void *))
{
    const char *array = (const char *)base;
    size_t left = 0, right = nmemb;

    if (base == NULL || size == 0 || compar == NULL)
        return NULL;
    while (left < right) {
        size_t mid = left + (right - left) / 2;
        const char *elem = array + mid * size;
        int r = compar(key, elem);
        if (r < 0)
            right = mid;
        else if (r > 0)
            left = mid + 1;
        else
            return (void *)elem;
    }
    return NULL;
}
