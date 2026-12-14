// A frame realigned for a local aligned past 16 bytes: the buffer must be
// aligned in every frame shape -- a call with stack arguments, an
// exception caught in the realigned frame (the landing pad recomputes
// SP from FP), a variadic function.  The frame lowering realigned
// nothing until 2026-12-13, and a 64-byte-aligned buffer was wherever
// the frame put it.
#include <cstdarg>
#include <cstdio>

__attribute__((noinline)) int low(void *p, int m) {
    return (int)(unsigned long)p & m;
}
__attribute__((noinline)) void thrower(int, int, int, int, int, int, int,
                                       int, int i) {
    if (i) throw i;
}
__attribute__((noinline)) int caught(int k) {
    alignas(64) volatile char buf[64];
    buf[0] = 1;
    int r = 0;
    try {
        thrower(1, 2, 3, 4, 5, 6, 7, 8, k);
    } catch (int x) {
        r = x * 100 + low((void *)buf, 63);
    }
    return r + low((void *)buf, 63);
}
__attribute__((noinline)) double vsum(int n, ...) {
    alignas(32) volatile double acc[4];
    va_list ap;
    va_start(ap, n);
    acc[0] = 0;
    for (int i = 0; i < n; i++) acc[0] += va_arg(ap, double);
    va_end(ap);
    return acc[0] + low((void *)acc, 31);
}
int main() {
    int a = caught(5), b = caught(0);
    double s = vsum(4, 1.0, 2.0, 3.0, 4.5);
    std::printf("caught %d %d, vsum %g\n", a, b, s);
    std::printf("%s\n", a == 500 && b == 0 && s == 10.5 ? "PASS" : "FAIL");
    return 0;
}
