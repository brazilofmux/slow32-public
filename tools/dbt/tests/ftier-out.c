// Calls out of the function tier to functions it leaves to the blocks, here
// for calling setjmp, from loops it takes: what the callee does besides
// returning (dbt.c, tier_known_run).  longjmp to the callee itself and
// again from the call after, past it to a frame further out, through frames
// of both kinds nested, and an exit from inside.  Each is done often enough for the host's stack to run
// out if a level were left behind.
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>

#define NI __attribute__((noinline))
static jmp_buf in, out, never, deep[8];
static volatile unsigned sink;

NI unsigned mix(unsigned a, unsigned b) {            // the tier takes it
    unsigned r = a;
    for (int i = 0; i < 3; i++) r = r * 33 + (b ^ (r >> 7));
    return r;
}
NI void jump(jmp_buf b, unsigned x) {       // and this
    sink += mix(x, 3);
    longjmp(b, (int)(x & 7) + 1);
}
NI unsigned plain(unsigned x) {                      // left out: returns
    if (x == 0xFFFFFFFFu && setjmp(never) == 0) jump(never, x);
    return mix(x, 1);
}
// left out: comes back to itself, `twice` once more after that
NI unsigned self(unsigned x) {
    volatile unsigned n = 0;
    int c = setjmp(in);
    if (c) n += (unsigned)c;
    if (n == 0) jump(in, x);
    if (c && n < 9 && (x & 1)) jump(in, x);
    return mix(x, n);
}
NI unsigned past(unsigned x) {              // left out: goes past its caller
    jmp_buf b;
    if (x % 5 == 0 && setjmp(b) == 0) { sink++; if (x % 10 == 0) jump(b, x); }
    if (x % 7 == 0) jump(out, x);
    return mix(x, 5);
}
NI unsigned run_plain(unsigned n) {
    unsigned h = 1;
    for (unsigned i = 0; i < n; i++) h = mix(h, plain(i ^ h));
    return h;
}
NI unsigned run_self(unsigned n) {
    unsigned h = 2;
    for (unsigned i = 0; i < n; i++) h = mix(h, self(i));
    return h;
}
NI unsigned run_past(unsigned from, unsigned n, unsigned *at) {
    unsigned h = 3;
    for (unsigned i = from; i < n; i++) { *at = i; h = mix(h, past(i)); }
    return h;
}
NI unsigned over(unsigned n) {              // left out: past() comes back here
    static unsigned at;
    volatile unsigned h = 4;
    at = 0;
    if (setjmp(out)) { h += at; at++; }
    h = mix(h, run_past(at, n, &at));
    return h;
}
// blocks and tier by turns, each level with a jmp_buf, and from the
// innermost to one of them
static unsigned rung(int d, unsigned x);
NI unsigned step(int d, unsigned x) { return mix(x, rung(d + 1, x + 1)); }
NI static unsigned rung(int d, unsigned x) {
    if (d == 8) jump(deep[x % 8], x);
    int c = setjmp(deep[d]);
    if (c) return mix(x, (unsigned)c);
    return step(d, x) + (unsigned)d;
}
NI unsigned run_rungs(unsigned n) {
    unsigned h = 5;
    for (unsigned i = 0; i < n; i++) h = mix(h, rung(0, i));
    return h;
}
NI unsigned last(unsigned x) {                       // left out: ends the program
    if (x == 0xFFFFFFFFu && setjmp(never) == 0) jump(never, x);
    if (x == 5000) { printf("out at %u\n", x); exit(7); }
    if (x % 1000 == 0) { printf("%u", x / 1000); putchar(10); fflush(stdout); }
    return mix(x, 2);
}
NI unsigned run_last(unsigned n) {
    unsigned h = 6;
    for (unsigned i = 1; i < n; i++) h = mix(h, last(i));
    return h;
}

int main(void) {
    printf("plain %u\n", run_plain(300000));
    printf("self %u\n", run_self(200000));
    printf("over %u\n", over(200000));
    printf("rungs %u\n", run_rungs(50000));
    printf("%u\n", sink);
    printf("not reached %u\n", run_last(10000));
    return 0;
}
