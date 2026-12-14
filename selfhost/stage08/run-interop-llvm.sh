#!/usr/bin/env bash
# Mixed-compiler link test: one .s32x from BOTH clang (LLVM slow32 backend)
# and selfhost stage08 s12cc, calling each other in both directions.
#
# Verified interoperable (gates below): int/pointer args, >8 args on the
# stack, long long register pairs + r1:r2 return, s12cc->clang callbacks,
# s12cc code against clang's crt0/libc_debug, integer varargs defined by
# s12cc and called by clang (call-site convention is shared; va_*
# machinery is callee-private), double arguments (clang's aligned-pair
# convention, closed 2026-08-24), and struct-by-value in BOTH directions
# (clang's byval convention, closed 2026-08-24: the caller copies the
# struct into its own frame and passes the copy's address in a stack
# slot that reserves the struct's full rounded size — never an argument
# register — with stack slots laid out in argument order; struct RETURN
# uses the shared hidden-pointer-in-r3 sret convention), and _Complex
# (a structure of its parts to both, closed 2026-11-01).
#
# Link recipe: the s12cc side needs selfhost/stage08/builtins64.s (__muldi3;
# clang inlines MUL via UMUL_LOHI) and builtins_fp64.s (__fp64_mul etc.;
# clang uses HW FP). Both coexist with runtime/libs32.s32a.
set -euo pipefail
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"
LLVM_BIN="${LLVM_BIN:-$HOME/llvm-project/build/bin}"
EMU="${EMU:-$ROOT/tools/emulator/slow32-fast}"
RUN="${RUN:-$ROOT/tools/emulator/slow32}"
AS="$ROOT/tools/assembler/slow32asm"
LD="$ROOT/tools/linker/s32-ld"
CC_S32X="$SCRIPT_DIR/cc.s32x"
W="$(mktemp -d /tmp/interop-llvm.XXXXXX)"
trap '[ "${KEEP:-0}" = 1 ] || rm -rf "$W"' EXIT

cat > "$W/lib_s12.c" <<'EOF'
extern int cb(int x);
int add3(int a, int b, int c) { return a + b + c; }
int sum9(int a, int b, int c, int d, int e, int f, int g, int h, int i) {
    return a + b + c + d + e + f + g + h + i;
}
unsigned long long mul64(unsigned long long a, unsigned int b) { return a * b; }
int call_back_twice(int seed) { return cb(seed) + cb(seed + 1); }
typedef char *va_list;
int vsum(int n, ...) {
    va_list ap; int i; int s;
    __builtin_va_start(ap, n);
    s = 0;
    for (i = 0; i < n; i++) s = s + __builtin_va_arg(ap, int);
    __builtin_va_end(ap);
    return s;
}
double dmul(double a, double b) { return a * b; }
/* A structure through the ellipsis: the address of the caller's copy in
 * the next word slot, in both directions. */
struct Tri { int a; int b; int c; };
int vtri(int n, ...) {
    va_list ap; struct Tri t; int after;
    __builtin_va_start(ap, n);
    t = __builtin_va_arg(ap, struct Tri);
    after = __builtin_va_arg(ap, int);
    __builtin_va_end(ap);
    return n * 1000 + t.a * 100 + t.b * 10 + t.c + after;
}
/* _Complex: a structure of its two parts to both compilers -- clang
 * passes, returns and varargs it as one; the product here is
 * runtime/complex_rt.c's __muldc3 */
double _Complex cmulc(double _Complex a, double _Complex b) { return a * b + 1.0; }
float _Complex cfneg(float _Complex z) { return -z; }
extern double _Complex cjoin(double r, double i);
double drive_cjoin(void) { double _Complex z = cjoin(1.5, -2.5); return __real__ z * 10 + __imag__ z; }
double vcsum(int n, ...) {
    va_list ap; double _Complex acc = 0; int i;
    __builtin_va_start(ap, n);
    for (i = 0; i < n; i++) acc += __builtin_va_arg(ap, double _Complex);
    __builtin_va_end(ap);
    return __real__ acc * 100 + __imag__ acc;
}
extern int cvtri(int n, ...);
int drive_vtri(void) { struct Tri t; t.a = 7; t.b = 8; t.c = 9; return cvtri(1, t, 42); }
struct Pt { int x; int y; };
int ptsum(struct Pt p) { return p.x + p.y; }
struct Pt mkpt(int x, int y) { struct Pt p; p.x = x; p.y = y; return p; }
struct Big { int a[6]; };
int bigmix(int a,int b,int c,int d,int e,int f,int g,int h,
           struct Big s, int i, int j) {
    return a + h + s.a[0] + s.a[5] + i + j;
}
/* Struct LAYOUT across the boundary: doubles and long longs align to
 * 4 in the SLOW-32 ABI, so this struct is 16 bytes with d at offset 4
 * and t at offset 12.  Passed by pointer, so only offsets are probed. */
struct Mix { char c; double d; int t; };
int mixlayout(struct Mix *m) {
    if (sizeof(struct Mix) != 16) return -1;
    if (m->c != 'x' || m->d != 2.5 || m->t != 77) return -2;
    m->t = 78;
    return 0;
}
/* Bit-field LAYOUT across the boundary (W13): bits share bytes with
 * the members around them, a field that would cross its type's
 * boundary starts at the next one, :0 skips to a boundary.  Each side
 * writes fields the other reads. */
struct Bits { char c; unsigned a : 3; _Bool f : 1; unsigned short h : 9;
              char e; unsigned w : 30; int : 0; signed char s : 4; };
int bitslayout(struct Bits *b) {
    if (sizeof(struct Bits) != 16) return -1;
    if (b->c != 'b' || b->a != 5 || b->f != 1 || b->h != 300 || b->e != 'e' ||
        b->w != 0x2345678 || b->s != -3) return -2;
    b->a = 2; b->h = 511; b->s = 7; b->w = 1;
    return 0;
}
/* s12cc caller -> LLVM-built byval callee: the callee mutates its
 * copy; our local must come back untouched (proves the caller-side
 * copy). */
extern int cmut(struct Pt p);
int drive_cmut(void) {
    struct Pt p; int r;
    p.x = 5; p.y = 6;
    r = cmut(p);
    if (p.x != 5 || p.y != 6) return -1;
    return r;
}
/* Issue #6: implicit int -> long long argument promotion.  A plain
 * int argument bound to a 64-bit parameter must widen to a full pair
 * (sign- or zero-extended); before the fix only the low word was
 * marshalled and the high word was whatever the register held. */
/* A struct too big for r1:r2 comes back through the hidden pointer the
 * caller passes in r3.  The LLVM callee leaves r1 alone, so the caller
 * must take the result from its own temporary, not from r1 (stage08 used
 * r1 -- a stage08 callee returns the pointer there, an LLVM one does not;
 * found compiling SLOW-32 xBase's generated C against its clang runtime) */
extern struct Big mkbig(int k);
int drive_mkbig(void) {
    struct Big b; int i;
    b = mkbig(3);
    for (i = 0; i < 6; i++) if (b.a[i] != 3 * 10 + i) return i + 1;
    if (mkbig(4).a[5] != 45) return 7;
    return 0;
}
/* The same with a double parameter given an int, inside a statement
 * expression, the shape xBase's generated C has: the hidden pointer in
 * r3, the double in the aligned pair r5:r6 after it, converted from 3.
 * stage08 skipped every conversion inside ({ ... }) and passed the int 3
 * in r4. */
/* A struct-returning stage08 function whose return is a ?: of two
 * structures, called by LLVM code: the result must be copied into the
 * caller's hidden buffer.  sema typed `c ? s1 : s2` as an int, so the
 * return gave back the chosen arm's address and copied nothing -- an
 * LLVM caller read an untouched buffer.  The same cause passed one word
 * for a ?: given by value (drive_condarg, to LLVM's sumbig). */
struct Big pickbig(int k) {
    struct Big x, y;
    int i;
    for (i = 0; i < 6; i++) { x.a[i] = i + 1; y.a[i] = i + 11; }
    return k ? x : y;
}
extern int sumbig(struct Big b);
int drive_condarg(int k) {
    struct Big x, y;
    int i;
    for (i = 0; i < 6; i++) { x.a[i] = i + 1; y.a[i] = i + 11; }
    return sumbig(k ? x : y);
}
extern struct Big mkbigd(double d, int k);
int drive_mkbigd(void) {
    struct Big b;
    ({ b = mkbigd(3, 5); 0; });
    if (b.a[0] != 30 || b.a[1] != 5) return 1;
    if (({ struct Big t; t = mkbigd(2.5, 6); t.a[0] + t.a[1]; }) != 31) return 2;
    return 0;
}
extern long long negate64(long long v);
int drive_promote(void) {
    int k; int m;
    k = 7; m = -5;
    if (mul64(k, 7) != 49ULL) return 1;
    if (negate64(m) != 5LL) return 2;
    if (negate64(2) != -2LL) return 3;
    return 0;
}
/* char and short parameters arrive converted: the caller sign- or zero-
 * extends (clang's signext/zeroext), and clang's callee adds the
 * registers as they come.  stage08 passed the int unconverted until
 * 2026-12-13: 0x1FFFF reached narrow4 as itself four times. */
extern int narrow4(signed char a, unsigned char b, short c, unsigned short d);
int drive_narrow(void) {
    int x;
    int (*fp)(signed char, unsigned char, short, unsigned short);
    x = 0x1FFFF;                    /* -1, 255, -1 and 65535 */
    fp = narrow4;
    return narrow4(x, x, x, x) + fp(x, x, x, x);
}
EOF
cat > "$W/main_clang.c" <<'EOF'
#include <stdio.h>
#include <string.h>
extern int add3(int, int, int);
extern int sum9(int,int,int,int,int,int,int,int,int);
extern unsigned long long mul64(unsigned long long, unsigned int);
extern int call_back_twice(int);
extern int vsum(int, ...);
extern double dmul(double, double);
#include <stdarg.h>
struct Tri { int a; int b; int c; };
extern int vtri(int, ...);
extern int drive_vtri(void);
int cvtri(int n, ...) {
    va_list ap; struct Tri t; int after;
    va_start(ap, n);
    t = va_arg(ap, struct Tri);
    after = va_arg(ap, int);
    va_end(ap);
    return n * 1000 + t.a * 100 + t.b * 10 + t.c + after;
}
struct Pt { int x; int y; };
extern int ptsum(struct Pt);
extern struct Pt mkpt(int x, int y);
struct Big { int a[6]; };
extern int bigmix(int,int,int,int,int,int,int,int, struct Big, int, int);
struct Mix { char c; double d; int t; };
extern int mixlayout(struct Mix *m);
struct Bits { char c; unsigned a : 3; _Bool f : 1; unsigned short h : 9;
              char e; unsigned w : 30; int : 0; signed char s : 4; };
extern int bitslayout(struct Bits *b);
extern int drive_cmut(void);
extern int drive_promote(void);
extern int drive_narrow(void);
int narrow4(signed char a, unsigned char b, short c, unsigned short d) { return a + b + c + d; }
long long negate64(long long v) { return -v; }
struct Big mkbig(int k) { struct Big b; int i; for (i = 0; i < 6; i++) b.a[i] = k * 10 + i; return b; }
extern struct Big pickbig(int k);
extern int drive_condarg(int k);
int sumbig(struct Big b) { int s = 0, i; for (i = 0; i < 6; i++) s += b.a[i]; return s; }
extern int drive_mkbig(void);
struct Big mkbigd(double d, int k) { struct Big b; int i; for (i = 0; i < 6; i++) b.a[i] = 0; b.a[0] = (int)(d * 10); b.a[1] = k; return b; }
extern int drive_mkbigd(void);
int cmut(struct Pt p) { p.x = p.x + 100; return p.x + p.y; }
int cb(int x) { return x * 10; }
extern double _Complex cmulc(double _Complex a, double _Complex b);
extern float _Complex cfneg(float _Complex z);
extern double drive_cjoin(void);
extern double vcsum(int n, ...);
double _Complex cjoin(double r, double i) { return __builtin_complex(r, i); }
int main(void) {
    int fail = 0;
    if (add3(1,2,3) != 6) { fail = 1; printf("GATE add3 FAIL\n"); }
    if (sum9(1,2,3,4,5,6,7,8,9) != 45) { fail = 1; printf("GATE sum9 FAIL\n"); }
    if (mul64(0x100000001ULL, 7u) != 0x700000007ULL) { fail = 1; printf("GATE mul64 FAIL\n"); }
    if (call_back_twice(4) != 90) { fail = 1; printf("GATE callback FAIL\n"); }
    if (vsum(3, 10, 20, 30) != 60) { fail = 1; printf("GATE varargs FAIL\n"); }
    if (dmul(2.5, 4.0) != 10.0) { fail = 1; printf("GATE double FAIL\n"); }
    struct Tri tr = { 7, 8, 9 };
    if (vtri(1, tr, 42) != 1831) { fail = 1; printf("GATE varargs-struct clang->stage08 FAIL\n"); }
    if (drive_vtri() != 1831) { fail = 1; printf("GATE varargs-struct stage08->clang FAIL\n"); }
    struct Pt p; p.x = 30; p.y = 12;
    if (ptsum(p) != 42) { fail = 1; printf("GATE struct-arg FAIL\n"); }
    struct Pt q = mkpt(7, 8);
    if (q.x != 7 || q.y != 8) { fail = 1; printf("GATE struct-ret FAIL\n"); }
    struct Big bg = {{21, 0, 0, 0, 0, 22}};
    if (bigmix(1,2,3,4,5,6,7,8, bg, 10, 11) != 73) { fail = 1; printf("GATE struct-stack-mix FAIL\n"); }
    if (drive_cmut() != 111) { fail = 1; printf("GATE struct-byval-copy FAIL\n"); }
    if (drive_promote() != 0) { fail = 1; printf("GATE arg-promote FAIL (%d)\n", drive_promote()); }
    if (drive_narrow() != 131576) { fail = 1; printf("GATE narrow-args stage08->clang FAIL (%d)\n", drive_narrow()); }
    if (drive_mkbig() != 0) { fail = 1; printf("GATE struct-ret-big FAIL (%d)\n", drive_mkbig()); }
    if (drive_mkbigd() != 0) { fail = 1; printf("GATE struct-ret-double FAIL (%d)\n", drive_mkbigd()); }
    if (pickbig(1).a[5] != 6 || pickbig(0).a[0] != 11) { fail = 1; printf("GATE struct-ret-cond FAIL\n"); }
    if (drive_condarg(1) != 21 || drive_condarg(0) != 81) { fail = 1; printf("GATE struct-arg-cond FAIL\n"); }
    struct Mix mx; mx.c = 'x'; mx.d = 2.5; mx.t = 77;
    if (sizeof(struct Mix) != 16 || mixlayout(&mx) != 0 || mx.t != 78) {
        fail = 1; printf("GATE struct-layout FAIL\n");
    }
    struct Bits bt; memset(&bt, 0, sizeof bt);
    bt.c = 'b'; bt.a = 5; bt.f = 1; bt.h = 300; bt.e = 'e'; bt.w = 0x2345678; bt.s = -3;
    if (sizeof(struct Bits) != 16 || bitslayout(&bt) != 0 || bt.c != 'b' || bt.a != 2 ||
        bt.f != 1 || bt.h != 511 || bt.e != 'e' || bt.w != 1 || bt.s != 7) {
        fail = 1; printf("GATE bit-field-layout FAIL\n");
    }
    double _Complex cm = cmulc(__builtin_complex(1.0, 2.0), __builtin_complex(3.0, -1.0));
    if (__real__ cm != 6.0 || __imag__ cm != 5.0) { fail = 1; printf("GATE complex-arg-ret FAIL\n"); }
    float _Complex cf = cfneg(__builtin_complex(1.0f, -2.0f));
    if (__real__ cf != -1.0f || __imag__ cf != 2.0f) { fail = 1; printf("GATE complex-float FAIL\n"); }
    if (drive_cjoin() != 12.5) { fail = 1; printf("GATE complex-ret stage08->clang FAIL\n"); }
    if (vcsum(2, __builtin_complex(1.0, 2.0), __builtin_complex(3.0, 4.0)) != 406.0) {
        fail = 1; printf("GATE complex-varargs FAIL\n");
    }
    if (!fail) printf("INTEROP OK\n");
    return fail;
}
EOF
"$LLVM_BIN/clang" -target slow32-unknown-none -S -emit-llvm -O2 -I"$ROOT/runtime/include" "$W/main_clang.c" -o "$W/main.ll"
"$LLVM_BIN/llc" -mtriple=slow32-unknown-none "$W/main.ll" -o "$W/main.s"
"$AS" "$W/main.s" "$W/main.s32o" >/dev/null
"$EMU" "$CC_S32X" "$W/lib_s12.c" "$W/lib_s12.s" >/dev/null 2>&1
[ -s "$W/lib_s12.s" ] || { echo "s12cc produced no output"; exit 1; }
"$AS" "$W/lib_s12.s" "$W/lib_s12.s32o" >/dev/null
"$AS" "$SCRIPT_DIR/builtins64.s" "$W/b64.s32o" >/dev/null
"$AS" "$SCRIPT_DIR/builtins_fp64.s" "$W/bfp64.s32o" >/dev/null
"$LD" -o "$W/interop.s32x" "$ROOT/runtime/crt0.s32o" "$W/main.s32o" "$W/lib_s12.s32o" \
      "$W/b64.s32o" "$W/bfp64.s32o" "$ROOT/runtime/libm.s32a" "$ROOT/runtime/libc_debug.s32a" "$ROOT/runtime/libs32.s32a" >/dev/null
# main returns nonzero when a gate fails: keep going, so the gate is named
out="$("$RUN" "$W/interop.s32x" 2>&1)" || true
echo "$out" | grep -E "GATE|diverge|INTEROP"
echo "$out" | grep -q "INTEROP OK" && echo "PASS: LLVM<->stage08 scalar interop" || { echo "FAIL"; exit 1; }
