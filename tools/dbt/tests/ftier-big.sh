#!/bin/bash
# Writes a program (to $1.c and $1.s) with a function too large for one
# host branch to reach across (1 MB), called directly by functions of the
# tier: it must be left to the blocks, and a store of it that faults be
# told where it does (tools/dbt/ftier-test.sh).
awk 'BEGIN {
    print "\t.text\n\t.globl big\nbig:\n\taddi r1, r0, 5\n\tbeq r5, r0, .Lend"
    for (i = 0; i < 60000; i++)
        printf "\tldw r6, r3+%d\n\tadd r1, r1, r6\n\tstw r4+%d, r1\n", (i % 64) * 4, (i * 7 % 64) * 4
    print ".Lend:\n\taddi r1, r1, 1\n\tjalr r0, r31, 0"
}' > "$1.s"
cat > "$1.c" <<'C'
#include <stdio.h>
unsigned big(unsigned *, unsigned *, unsigned);
static unsigned a[64], b[64];
__attribute__((noinline)) static unsigned call(unsigned *q, unsigned k) { return big(a, q, k) * 3 + k; }
int main(void)
{
    for (int i = 0; i < 64; i++) a[i] = i * 7;
    for (unsigned k = 0; k < 30; k++) printf("%u\n", call(b, k % 3));
    fflush(stdout);
    printf("%u\n", call((unsigned *)0x100, 1));
    return 0;
}
C
