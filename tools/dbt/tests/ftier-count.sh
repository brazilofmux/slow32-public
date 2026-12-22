#!/bin/bash
# Writes a program (to $1.c and $1.s) of 60 loops with a second loop head
# partway through the body, as numval_scan in libcob has: a call at the end
# of some passes, in a block of its own, goes back to it.  Another block
# holds the rest of the loop, and S32_FTIER=jit's counter at the second head can run
# out on a pass after the first, when registers written further down the
# body are only in host registers (DBT-39).  Each function's counter runs
# out once, so each is called for its own number of passes
# (tools/dbt/ftier-test.sh).
awk 'BEGIN {
    print "\t.text\n.Lleaf:\n\txori r9, r9, 21\n\tjalr r0, r31, 0"
    for (k = 0; k < 60; k++) {
        printf "\t.globl f%d\nf%d:\n\taddi sp, sp, -8\n\tstw sp+0, lr\n", k, k
        printf "\taddi r1, r0, %d\n\taddi r5, r3, 1\n\taddi r6, r3, 2\n", k
        printf ".A%d:\n\tadd r1, r1, r5\n\txor r1, r1, r6\n", k
        printf ".B%d:\n\taddi r4, r4, -1\n\tslli r8, r1, 2\n\tadd r1, r1, r8\n\tadd r1, r1, r9\n\tadd r1, r1, r5\n", k
        printf "\tbeq r4, r0, .D%d\n\tadd r5, r5, r1\n\txori r6, r5, %d\n\taddi r9, r6, 5\n", k, 17 * k + 3
        printf "\tandi r7, r4, 7\n\tbne r7, r0, .A%d\n\tjal r31, .Lleaf\n\tjal r0, .B%d\n", k, k
        printf ".D%d:\n\tadd r1, r1, r5\n\txor r1, r1, r6\n\tldw lr, sp+0\n\taddi sp, sp, 8\n\tjalr r0, r31, 0\n", k
    }
}' > "$1.s"
{
    echo '#include <stdio.h>'
    for k in $(seq 0 59); do echo "unsigned f$k(unsigned, unsigned, unsigned, unsigned, unsigned, unsigned, unsigned);"; done
    echo 'int main(void)'; echo '{'
    for k in $(seq 0 59); do
        echo "    for (unsigned i = 0; i < 40; i++) printf(\"%08x%c\", f$k(i, $((k % 23 + 1)) + i % 3, 0, 0, 0, 0, i), i % 8 == 7 ? 10 : 32);"
    done
    echo '    return 0;'; echo '}'
} > "$1.c"
