// Floating point to integer past the range, and of a NaN, by functions a
// tier library takes: the nearest end of the range, and 0 (docs/SPEC.md
// 4.7).  LLVM's plain fptosi and fptoui have no value there: folded, they
// give anything, and compiled, what the host's instruction gives, which is
// SLOW-32's answer on arm64 and not on x86-64.  k*: of constants LLVM can
// fold; v*: of values it cannot see.
#include <stdint.h>
#include <stdio.h>

#define NI __attribute__((noinline))
// a function of no arguments: op of the constant hi:lo (a float in lo), a pair
// being an even register and the next
#define K(name, op, lo, hi) \
    __asm__(".text\n.globl " #name "\n" #name ":\n    li r4, " #lo "\n    li r5, " #hi "\n" \
            "    " op " r4, r4\n    add r1, r4, r0\n    add r2, r5, r0\n    jalr r0, r31, 0\n");
#define ONE(name, op, F, I, biglo, bighi, neglo, neghi, nanlo, nanhi)               \
    NI I v##name(F a) { return (I)a; }                                             \
    I kbig##name(void); I kneg##name(void); I knan##name(void);                    \
    K(kbig##name, op, biglo, bighi) K(kneg##name, op, neglo, neghi) K(knan##name, op, nanlo, nanhi)
#define S(name, op, I) ONE(name, op, float, I, 0x7149F2CA, 0, 0xF149F2CA, 0, 0x7FC00000, 0)
#define D(name, op, I) ONE(name, op, double, I, 0x39A08CEA, 0x46293E59, 0x39A08CEA, 0xC6293E59, 0, 0x7FF80000)
S(ws, "fcvt.w.s", int32_t)
S(wus, "fcvt.wu.s", uint32_t)
D(wd, "fcvt.w.d", int32_t)
D(wud, "fcvt.wu.d", uint32_t)
S(ls, "fcvt.l.s", int64_t)
S(lus, "fcvt.lu.s", uint64_t)
D(ld, "fcvt.l.d", int64_t)
D(lud, "fcvt.lu.d", uint64_t)

int main(void) {
    static const double at[] = { 0.0, -0.5, 1.5, -1.5, 2147483647.0, 2147483648.0, -2147483648.0, -2147483904.0,
        4294967295.0, 4294967296.0, 9223372036854774784.0, 9223372036854775808.0, -9223372036854775808.0,
        18446744073709549568.0, 18446744073709551616.0, 1e30, -1e30, __builtin_inf(), -__builtin_inf(), __builtin_nan("") };
#define SHOW(name, F) \
    printf(#name); \
    printf(" %llx %llx %llx", (unsigned long long)kbig##name(), (unsigned long long)kneg##name(), (unsigned long long)knan##name()); \
    for (unsigned i = 0; i < sizeof at / sizeof *at; i++) printf(" %llx", (unsigned long long)v##name((F)at[i])); \
    printf("\n");
    SHOW(ws, float) SHOW(wus, float) SHOW(wd, double) SHOW(wud, double)
    SHOW(ls, float) SHOW(lus, float) SHOW(ld, double) SHOW(lud, double)
    return 0;
}
