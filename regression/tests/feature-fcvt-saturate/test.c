/* Floating-point to integer conversion at and past the ends of the
 * destination's range (docs/SPEC.md 4.7): truncation toward zero, the
 * nearest end of the range for a value past it, 0 for a NaN.  Until
 * 2026-12-14 those results were Unspecified, and an engine on an x86-64
 * host gave 0x80000000 where one on AArch64 saturated.  The instructions
 * are written out: a C cast of an out-of-range value is undefined. */
#include <stdio.h>
#include <string.h>

static unsigned w_s(float f)  { unsigned r; __asm__ volatile ("fcvt.w.s %0, %1"  : "=r"(r) : "r"(f)); return r; }
static unsigned wu_s(float f) { unsigned r; __asm__ volatile ("fcvt.wu.s %0, %1" : "=r"(r) : "r"(f)); return r; }

static unsigned w_d(double d) {
    unsigned h[2], r; memcpy(h, &d, 8);
    __asm__ volatile ("add r6, %1, r0\n\tadd r7, %2, r0\n\tfcvt.w.d %0, r6"
                      : "=r"(r) : "r"(h[0]), "r"(h[1]) : "r6", "r7");
    return r;
}
static unsigned wu_d(double d) {
    unsigned h[2], r; memcpy(h, &d, 8);
    __asm__ volatile ("add r6, %1, r0\n\tadd r7, %2, r0\n\tfcvt.wu.d %0, r6"
                      : "=r"(r) : "r"(h[0]), "r"(h[1]) : "r6", "r7");
    return r;
}
#define L_S(name, insn) \
static unsigned long long name(float f) { unsigned lo, hi; \
    __asm__ volatile (insn " r6, %2\n\tadd %0, r6, r0\n\tadd %1, r7, r0" \
                      : "=r"(lo), "=r"(hi) : "r"(f) : "r6", "r7"); \
    return (unsigned long long)hi << 32 | lo; }
#define L_D(name, insn) \
static unsigned long long name(double d) { unsigned h[2], lo, hi; memcpy(h, &d, 8); \
    __asm__ volatile ("add r8, %2, r0\n\tadd r9, %3, r0\n\t" insn " r6, r8\n\t" \
                      "add %0, r6, r0\n\tadd %1, r7, r0" \
                      : "=r"(lo), "=r"(hi) : "r"(h[0]), "r"(h[1]) : "r6", "r7", "r8", "r9"); \
    return (unsigned long long)hi << 32 | lo; }
L_S(l_s, "fcvt.l.s")
L_S(lu_s, "fcvt.lu.s")
L_D(l_d, "fcvt.l.d")
L_D(lu_d, "fcvt.lu.d")

static volatile double vals[] = {
    0.0, -0.0, 0.75, -0.75, -1.0, 2147483647.0, 2147483648.0,
    -2147483648.0, -2147483649.0, 4294967295.0, 4294967296.0, 1e10, -1e10,
    9223372036854775807.0, 9223372036854775808.0, -9223372036854775808.0,
    -1e19, 18446744073709551615.0, 18446744073709551616.0, 1e30, -1e30,
};

int main(void)
{
    double inf = 1.0 / vals[0], nan_ = inf - inf;
    double extra[] = { inf, -inf, nan_, -nan_ };
    int n = sizeof vals / sizeof vals[0];
    for (int i = 0; i < n + 4; i++) {
        double d = i < n ? vals[i] : extra[i - n];
        float f = (float)d;
        printf("%-22.17g s  w %08x wu %08x  l %016llx lu %016llx\n",
               d, w_s(f), wu_s(f), l_s(f), lu_s(f));
        printf("%-22s d  w %08x wu %08x  l %016llx lu %016llx\n",
               "", w_d(d), wu_d(d), l_d(d), lu_d(d));
    }
    return 0;
}
