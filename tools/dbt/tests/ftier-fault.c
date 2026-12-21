/* An access past guest memory, or a store below the W^X limit, from a
 * function the DBT's own tier takes (tools/dbt/ftier-test.sh).  The tier
 * does not check a load against the top of memory: past it the access
 * faults on the reservation, and the signal handler finds the guest pc
 * and the address in the host registers.  Built once for each case, with
 * -DOP='r' (word load), 'b' (byte load) or 'w' (word store) and
 * -DADDR=...; the fault line must be the one the DBT prints without the
 * tier. */
#include <stdio.h>

__attribute__((noinline)) unsigned rd(volatile unsigned *p) { return *p; }
__attribute__((noinline)) unsigned rdb(volatile unsigned char *p) { return *p; }
__attribute__((noinline)) void wr(volatile unsigned *p, unsigned v) { *p = v; }

int main(void)
{
    unsigned a = ADDR;
    printf("go\n");
    fflush(stdout);
    switch (OP) {
    case 'r': printf("%u\n", rd((volatile unsigned *)a)); break;
    case 'b': printf("%u\n", rdb((volatile unsigned char *)a)); break;
    case 'w': wr((volatile unsigned *)a, 7); break;
    }
    return 0;
}
