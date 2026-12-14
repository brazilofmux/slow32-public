/* s32_fcvt.h -- SLOW-32's floating-point to integer conversions
 * (docs/SPEC.md 4.7): truncate toward zero; a value past the
 * destination's range gives its nearest end (saturation); a NaN gives 0.
 * AArch64's FCVTZS/FCVTZU do exactly this; x86-64's CVTTSS2SI does not.
 *
 * Before 2026-12-14 the result for a NaN or a value out of range was
 * Unspecified, and each engine converted with a C cast -- undefined
 * behaviour in C, compiled to whatever the host's instruction gives, so
 * the reference interpreter itself answered 0x7FFFFFFF on an AArch64
 * host and 0x80000000 on an x86-64 one.
 *
 * A float argument is converted to double first, exactly.  Shared by the
 * reference interpreter, slow32-fast, the DBT's helper and qemu's
 * (target/slow32 keeps a copy, as of s32_errno.h).
 */
#ifndef S32_FCVT_H
#define S32_FCVT_H

#include <stdint.h>

static inline int32_t s32_fcvt_w(double a) {
    if (a != a) return 0;
    if (a >= 2147483648.0) return INT32_MAX;
    if (a <= -2147483649.0) return INT32_MIN;
    return (int32_t)a;
}

static inline uint32_t s32_fcvt_wu(double a) {
    if (a != a || a <= -1.0) return 0;
    if (a >= 4294967296.0) return UINT32_MAX;
    return (uint32_t)a;
}

/* -2^63 is exact in a double, and the next double below it is out of
   range: everything >= -2^63 truncates into range. */
static inline int64_t s32_fcvt_l(double a) {
    if (a != a) return 0;
    if (a >= 9223372036854775808.0) return INT64_MAX;
    if (a < -9223372036854775808.0) return INT64_MIN;
    return (int64_t)a;
}

static inline uint64_t s32_fcvt_lu(double a) {
    if (a != a || a <= -1.0) return 0;
    if (a >= 18446744073709551616.0) return UINT64_MAX;
    return (uint64_t)a;
}

#endif /* S32_FCVT_H */
