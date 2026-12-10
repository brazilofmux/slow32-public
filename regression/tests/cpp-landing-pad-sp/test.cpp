/* An exception thrown by a call that has arguments on the stack.  The caller
 * has moved sp down for them, and a landing pad is reached without the code
 * that moves it back: sp stayed low, and the function returned through
 * whatever lay below its saved lr.  The unwinder corrects sp from the CFI,
 * and in a function with a frame pointer the landing pad takes it from fp. */
#include <stdio.h>

/* nine arguments: one goes on the stack, and the caller moves sp for it */
__attribute__((noinline)) int nine(int a, int b, int c, int d, int e, int f,
                                   int g, int h, int i) {
    if (i < 0) throw i;
    return a + b + c + d + e + f + g + h + i;
}

/* the handler is in the function that moved sp: it must find its frame,
 * its saved registers and its return address where the prologue put them */
__attribute__((noinline)) int caller(int n, int *seen) {
    char local[24];
    int r;
    snprintf(local, sizeof(local), "local %d", n);
    try {
        r = nine(1, 2, 3, 4, 5, 6, 7, 8, n);
    } catch (int e) {
        *seen += 1;
        printf("caught %d, %s\n", e, local);
        r = e;
    }
    return r;
}

/* the same with a frame pointer, many times over: sp must not creep */
__attribute__((noinline)) int framed(int n) {
    int i, caught = 0;
    volatile char *fp = (volatile char *)__builtin_frame_address(0);
    for (i = 0; i < n; i++) {
        try {
            nine(1, 2, 3, 4, 5, 6, 7, 8, -i - 1);
        } catch (int e) {
            caught += e == -i - 1;
        }
    }
    return fp ? caught : -1;
}

struct D { const char *s; ~D() { printf("~D %s\n", s); } };

/* ... and a cleanup, which goes on to _Unwind_Resume */
__attribute__((noinline)) int through(int n) {
    D d = { "through" };
    return nine(8, 7, 6, 5, 4, 3, 2, 1, n) + (int)(d.s != 0);
}

int main(void) {
    int seen = 0, sum = 0, i;
    for (i = -3; i < 3; i++) sum += caller(i, &seen);
    printf("%d caught, sum %d\n", seen, sum);
    for (i = -2; i < 2; i++) {
        try {
            printf("through %d\n", through(i));
        } catch (int e) {
            printf("out of through: %d\n", e);
        }
    }
    printf("framed: %d\n", framed(20000));
    return 0;
}
