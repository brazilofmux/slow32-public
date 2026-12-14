/* A frame larger than the stack: its lowest byte lies in the gap between
 * the host window and the stack, which belongs to no region (docs/SPEC.md
 * 6.2), and touching it faults.  The DBT has guarded the gap since
 * 2026-12-14 (tools/dbt/ISSUES.md, DBT-33); before, it ran on.  The first
 * access is the lowest byte, so every engine that checks faults at the
 * same address: the DBT's guard is rounded to host pages, and a stack
 * overflowing a word at a time reaches it later than the reference's
 * check.  qemu does not check the gap (skip_qemu). */
#include <stdio.h>

__attribute__((noinline)) static void big(void)
{
    volatile char a[1536 * 1024];   /* half a megabyte past a 1 MB stack */
    a[0] = 1;
    a[sizeof a - 1] = a[0];
}

int main(void)
{
    printf("before\n");
    fflush(stdout);
    big();
    printf("not reached\n");
    return 0;
}
