/* Functions that make something of the address they return to, as libf77's
   f77_cat tells one string temporary of a statement from another by it:
   called straight, through a pointer, by a function that ends in one, and
   with the address kept in the frame (tools/dbt/ftier-test.sh: the same
   output with and without the tier; DBT-43). */
#include <stdio.h>

#define NI __attribute__((noinline))
#define RET ((unsigned)__builtin_return_address(0))

static unsigned last[4];
static int same, n;

/* how often two calls in a row were from one place */
NI unsigned here(unsigned x) { unsigned r = RET; same += last[0] == r; last[0] = r; return x * 3 + 1; }
/* ends in here: here's address is its own */
NI unsigned tail(unsigned x) { return here(x ^ 5); }
NI unsigned mix(unsigned x) { return x ^ x >> 3 ^ x << 7; }
/* every callee-saved register wanted: the address waits in the frame */
NI unsigned spill(unsigned x)
{
    unsigned r = RET;
    x = mix(x);
    __asm__ volatile("" ::: "r11", "r12", "r13", "r14", "r15", "r16", "r17", "r18", "r19", "r20",
                     "r21", "r22", "r23", "r24", "r25", "r26", "r27", "r28", "r30");
    x = mix(x);
    same += last[1] == r; last[1] = r;
    return x;
}
typedef unsigned fn_t(unsigned);
NI unsigned there(unsigned x) { unsigned r = RET; same += last[2] == r; last[2] = r; return x + 7; }
fn_t *volatile pointer = there;

NI unsigned two(unsigned x) { unsigned a = here(x), b = here(a + 1); return a ^ b; }
NI unsigned twotail(unsigned x) { unsigned a = tail(x), b = tail(a + 1); return a ^ b; }
NI unsigned twospill(unsigned x) { unsigned a = spill(x), b = spill(a + 1); return a ^ b; }
NI unsigned twoptr(unsigned x, fn_t *f) { unsigned a = f(x), b = f(a + 1); return a ^ b; }

int main(void)
{
    unsigned s = 0;
    int c[4];
    for (int k = 0; k < 4; k++) {
        same = 0;
        for (n = 0; n < 3000; n++)
            s = s * 31 + (k == 0 ? two(n) : k == 1 ? twotail(n) : k == 2 ? twospill(n) : twoptr(n, pointer));
        c[k] = same;
    }
    printf("%08x: %d %d %d %d\n", s, c[0], c[1], c[2], c[3]);
    return 0;
}
