/* Calls from functions of the DBT's own tier to the routines the DBT does
 * itself (tools/dbt/ftier-test.sh): the 64-bit divisions, in line in the
 * tier, and memcpy, memmove, memset and memcmp, one host call with the
 * arguments in registers.  Every sign and edge of the divisions, a zero
 * divisor (the guest routine's own answer), the memory routines over
 * sizes and overlaps, and last a memcpy into code, which must fault where
 * it does without the tier.  The output is compared with the DBT's
 * without the tier. */
#include <stdio.h>
#include <string.h>
#include <stdint.h>

uint64_t __udivdi3(uint64_t, uint64_t);
uint64_t __umoddi3(uint64_t, uint64_t);
int64_t __divdi3(int64_t, int64_t);
int64_t __moddi3(int64_t, int64_t);

static volatile int64_t vs[] = { 0, 1, -1, 2, -2, 7, -7, 1000000007, -1000000007,
                                 0x123456789ALL, -0x123456789ALL, INT64_MAX, INT64_MIN };
static volatile uint64_t vu[] = { 0, 1, 2, 3, 7, 0xFFFFFFFFull, 0x100000000ull, 1000000007,
                                  0x123456789ABCDEFull, 0x8000000000000000ull, UINT64_MAX };
#define NS (int)(sizeof vs / sizeof vs[0])
#define NU (int)(sizeof vu / sizeof vu[0])

static uint64_t h = 1469598103934665603ull;
static void mix(uint64_t v) { h = (h ^ v) * 1099511628211ull; }

__attribute__((noinline)) static void divisions(void)
{
    for (int i = 0; i < NS; i++)
        for (int j = 1; j < NS; j++) {          /* the zero divisor: below */
            mix((uint64_t)__divdi3(vs[i], vs[j]));
            mix((uint64_t)__moddi3(vs[i], vs[j]));
        }
    for (int i = 0; i < NU; i++)
        for (int j = 1; j < NU; j++) {
            mix(vu[i] / vu[j]);
            mix(vu[i] % vu[j]);
        }
    printf("divisions %016llx\n", (unsigned long long)h);
    /* a zero divisor: the guest routine answers */
    printf("by zero %llx %llx %llx %llx\n", (unsigned long long)__udivdi3(vu[4], 0),
           (unsigned long long)__umoddi3(vu[4], 0), (unsigned long long)__divdi3(vs[5], 0),
           (unsigned long long)__moddi3(vs[6], 0));
}

static unsigned char a[300], b[300];
static volatile unsigned big = 16;

__attribute__((noinline)) static void memory(void)
{
    for (int i = 0; i < 300; i++) a[i] = (unsigned char)(i * 7 + 3);
    for (unsigned n = 0; n < 260; n += 13) {
        memcpy(b, a + n / 3, n);
        mix(memcmp(a, b, n) < 0 ? 1 : memcmp(a, b, n) > 0 ? 2 : 3);
        memmove(a + 5, a, n);                   /* overlapping, both ways */
        memmove(a, a + 3, n);
        memset(b + n / 2, (int)n, n / 2 + 1);
        for (int i = 0; i < 300; i++) mix(a[i] + 256u * b[i]);
    }
    printf("memory %016llx\n", (unsigned long long)h);
}

int main(void)
{
    divisions();
    memory();
    fflush(stdout);
    memcpy((void *)0x10, a, big);               /* into code: the guest's memcpy faults */
    printf("not reached\n");
    return 0;
}
