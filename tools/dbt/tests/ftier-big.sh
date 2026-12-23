#!/bin/bash
# Writes a program (to $1.c and $1.s) with a function too large for one
# host branch to reach across (1 MB), called directly by functions of the
# tier: it must be left to the blocks, and a store of it that faults be
# told where it does (tools/dbt/ftier-test.sh).
# It calls a function of the tier directly as it starts, and later, which
# is translated over the bytes it had, must not get those calls written
# into it.
awk 'BEGIN {
    print "\t.text\n\t.globl big\nbig:\n\taddi sp, sp, -16\n\tstw sp+12, lr\n\tstw sp+8, r11\n\tstw sp+4, r12"
    print "\tadd r11, r3, r0\n\tadd r12, r4, r0\n\taddi r1, r0, 5\n\tbeq r5, r0, .Lend"
    for (i = 0; i < 300; i++) print "\tadd r3, r1, r0\n\tjal r31, small"
    for (i = 0; i < 60000; i++)
        printf "\tldw r6, r11+%d\n\tadd r1, r1, r6\n\tstw r12+%d, r1\n", (i % 64) * 4, (i * 7 % 64) * 4
    print ".Lend:\n\taddi r1, r1, 1\n\tldw r12, sp+4\n\tldw r11, sp+8\n\tldw lr, sp+12\n\taddi sp, sp, 16\n\tjalr r0, r31, 0"
    print "\t.globl small\nsmall:\n\taddi r1, r3, 3\n\tjalr r0, r31, 0"
    print "\t.globl later\nlater:\n\tadd r1, r3, r0"
    for (i = 0; i < 3000; i++) printf "\txori r1, r1, %d\n\tadd r1, r1, r4\n", i % 1000 + 1
    print "\tjalr r0, r31, 0"
}' > "$1.s"
cat > "$1.c" <<'C'
#include <stdio.h>
unsigned big(unsigned *, unsigned *, unsigned);
unsigned later(unsigned, unsigned);
static unsigned a[64], b[64];
__attribute__((noinline)) static unsigned call(unsigned *q, unsigned k) { return big(a, q, k) * 3 + k; }
int main(void)
{
    for (int i = 0; i < 64; i++) a[i] = i * 7;
    for (unsigned k = 0; k < 30; k++) printf("%u %u\n", call(b, k % 3), later(k, k * 3));
    fflush(stdout);
    printf("%u\n", call((unsigned *)0x100, 1));
    return 0;
}
C
