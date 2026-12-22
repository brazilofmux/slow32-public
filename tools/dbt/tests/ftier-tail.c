// S32_FTIER=jit, two things that only its speed would tell, and that
// ftier-test.sh reads from -v:
// a function translated while what it ends in a jump to is still cold --
// when that is translated too, by a later wave, the jump goes to it, and
// no longer back through the DBT each time;
// and main, entered once, whose loop a branch closes: it goes on in the
// tier from its loop head.
#include <stdio.h>

__attribute__((noinline)) unsigned later(unsigned x, unsigned y) { return (x ^ (x >> 7)) * 31u + y; }
__attribute__((noinline)) unsigned first(unsigned i, unsigned h) {
    if (i < 1000000u) return h + i;
    return later(h, i);
}
__attribute__((noinline)) unsigned run(unsigned from, unsigned h) {
    for (unsigned i = from; i < from + 100u; i++) h = first(i, h);
    return h;
}

int main(void) {
    unsigned h = 1;
    for (unsigned i = 0; i < 4000000u; i += 100u) h = run(i, h);
    printf("%08x\n", h);
    return 0;
}
