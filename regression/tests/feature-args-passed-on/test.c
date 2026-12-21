/* A function that passes its arguments on, unread, through a pointer:
   the callee reads arguments the function in the middle never does. */
#include <stdio.h>

struct ops { unsigned (*f)(unsigned, unsigned, unsigned); unsigned (*g)(unsigned, unsigned, unsigned); };

static unsigned mix(unsigned a, unsigned b, unsigned c) { return a * 31u + b * 7u + c; }
static unsigned diff(unsigned a, unsigned b, unsigned c) { return (a ^ b) - c; }

/* reads only its last argument, then jumps through a pointer */
__attribute__((noinline)) static unsigned pass_f(unsigned a, unsigned b, unsigned c, const struct ops *o)
{
    return o->f(a, b, c);
}
__attribute__((noinline)) static unsigned pass_g(unsigned a, unsigned b, unsigned c, const struct ops *o)
{
    return o->g(a, b, c);
}

static const struct ops ops = { mix, diff };
static unsigned (*const passes[2])(unsigned, unsigned, unsigned, const struct ops *) = { pass_f, pass_g };

int main(void)
{
    unsigned s = 0, t = 0;
    for (unsigned i = 0; i < 1000; i++) {
        s += pass_f(i, i * 3u, i ^ 5u, &ops);             /* direct */
        s ^= pass_g(s, i, 77u, &ops);
        t += passes[i & 1](i + 1u, t, i * i, &ops);       /* through a pointer */
    }
    printf("%u %u\n", s, t);
    return 0;
}
