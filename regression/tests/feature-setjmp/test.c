/* setjmp and longjmp (C11 7.13): a longjmp out of a deep call, the
 * value 0 arriving as 1, nested buffers, one buffer used again and
 * again, and locals in callee-saved registers that are not changed
 * between the setjmp and the longjmp keeping their values. */
#include <setjmp.h>
#include <stdio.h>

static jmp_buf outer, inner;

static __attribute__((noinline)) int deep(int n, int v) {
    if (n == 0) longjmp(outer, v);
    return deep(n - 1, v) + 1;
}

static __attribute__((noinline)) void to_outer(void) { longjmp(outer, 7); }

static __attribute__((noinline)) int mix(int a, int b) {
    /* values that live across the calls, in callee-saved registers */
    int x = a * 3 + b, y = a ^ (b << 2), z = a - b;
    int r = setjmp(outer);
    if (r == 0) deep(12, a);
    return r * 1000 + x + y + z;
}

int main(void) {
    volatile int count = 0;
    int r;

    r = setjmp(outer);
    if (r == 0) deep(5, 42);
    printf("deep: %d\n", r);

    r = setjmp(outer);
    if (r == 0) longjmp(outer, 0);
    printf("zero: %d\n", r);

    r = setjmp(outer);
    if (r == 0) {
        int s = setjmp(inner);
        if (s == 0) longjmp(inner, 3);
        printf("inner: %d\n", s);
        to_outer();
        printf("not reached\n");
    }
    printf("outer: %d\n", r);

    r = setjmp(outer);
    count++;
    if (count < 5) longjmp(outer, count);
    printf("again: %d %d\n", r, (int)count);

    printf("mix: %d %d\n", mix(5, 9), mix(-4, 2));
    return 0;
}
