/* What a program may do with its stack beyond calls and returns, under the
 * function tier (tools/dbt/ftier-test.sh).  Built once for each case, with
 * -DCASE=n; the output must be the DBT's without the tier.
 *  1  a main loop that longjmp comes back to 20,000 times, past functions
 *     of the tier: each left a level, and the 4096th ended the run
 *  2  a recursion 20,000 deep that goes through a function calling setjmp
 *     (the blocks run it) at every other call, and longjmps out of it
 *  3  a collector that scans the stack, setjmp's result not looked at
 *  4  the same, "if (setjmp(regs) == 0) collect()"
 *  5  coroutines: a context switch in assembly
 * In 3 and 4 the only pointer to a live object is in a register of the
 * caller, which the tier keeps in a host register: it must take nothing. */
#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>

#if CASE == 1
static jmp_buf jb;
static volatile int sink;
__attribute__((noinline)) static void thrower(int n) { sink += n; longjmp(jb, n & 1); }
__attribute__((noinline)) static int mid(int n) { int a = sink + n; thrower(n); return a + sink; }
int main(void)
{
    volatile int i, ones = 0;
    for (i = 0; i < 20000; i++) {
        int r = setjmp(jb);
        if (r == 0) mid(i);
        ones += r;
    }
    printf("%d %d %d\n", i, sink, ones);
    return 0;
}

#elif CASE == 2
static volatile int throwing;
static jmp_buf *top;
__attribute__((noinline)) static int blocks(int n);
__attribute__((noinline)) static int tier(int n)
{
    if (n == 0) { if (throwing) longjmp(*top, 1); return 1; }
    return blocks(n - 1) * 3 + n;
}
__attribute__((noinline)) static int blocks(int n)
{
    jmp_buf j;
    jmp_buf *volatile outer = top;
    volatile int r = 0;
    if (setjmp(j) == 0) { if (n % 1000 == 0) top = &j; r = tier(n); }
    else r = 77;
    top = outer;
    return r;
}
int main(void)
{
    for (throwing = 0; throwing < 2; throwing++)
        for (int n = 10; n <= 20000; n = n == 1000 ? 20000 : n * 10) printf("%d %d %d\n", throwing, n, blocks(n));
    return 0;
}

#elif CASE == 3 || CASE == 4
typedef struct node { struct node *next, *all; unsigned v; int mark; } node;
static node *all;
static uintptr_t *base;
static int live, made;
static node pool[4096];
static node *freed;
__attribute__((noinline)) static void mark(uintptr_t p)
{
    while (p >= (uintptr_t)pool && p < (uintptr_t)(pool + 4096) && (p - (uintptr_t)pool) % sizeof(node) == 0) {
        node *n = (node *)p;
        if (n->mark) return;
        n->mark = 1;
        p = (uintptr_t)n->next;
    }
}
__attribute__((noinline)) static void scan(uintptr_t *lo)
{
    for (uintptr_t *p = lo; p < base; p++) mark(*p);
    live = 0;
    for (node **pp = &all; *pp; ) {
        node *n = *pp;
        if (n->mark) { n->mark = 0; live++; pp = &n->all; }
        else { *pp = n->all; n->v = 0xDEAD; n->next = freed; freed = n; }
    }
}
__attribute__((noinline)) static void collect(void)
{
    jmp_buf regs;
#if CASE == 3
    setjmp(regs);
    scan((uintptr_t *)&regs);
#else
    if (setjmp(regs) == 0) scan((uintptr_t *)&regs);
#endif
}
__attribute__((noinline)) static node *cons(unsigned v, node *next)
{
    static volatile uintptr_t hold;
    hold = (uintptr_t)next;             /* not a root: the caller has it */
    if (++made % 7 == 0) collect();
    node *n = freed;
    if (!n) { puts("out of nodes"); exit(1); }
    freed = n->next;
    n->v = v; n->next = next; n->all = all; all = n;
    return n;
}
__attribute__((noinline)) static unsigned work(unsigned k)
{
    node *a = 0, *b = 0;
    for (unsigned i = 0; i < 40; i++) { a = cons(i * k, a); b = cons(i + k, b); }
    unsigned s = 0;
    for (node *p = a; p; p = p->next) s = s * 31 + p->v;
    for (node *p = b; p; p = p->next) s = s * 37 + p->v;
    return s;
}
int main(void)
{
    uintptr_t here = 0;
    base = &here + 1;
    for (int i = 0; i < 4096; i++) { pool[i].next = freed; freed = &pool[i]; }
    unsigned s = 0;
    for (unsigned k = 1; k < 200; k++) s = s * 7 + work(k);
    printf("%u\n", s);
    return 0;
}

#elif CASE == 5
__asm__(".text\n.globl co_switch\nco_switch:\n"
        " addi r29, r29, -80\n"
        " stw r29+0, r11\n stw r29+4, r12\n stw r29+8, r13\n stw r29+12, r14\n stw r29+16, r15\n"
        " stw r29+20, r16\n stw r29+24, r17\n stw r29+28, r18\n stw r29+32, r19\n stw r29+36, r20\n"
        " stw r29+40, r21\n stw r29+44, r22\n stw r29+48, r23\n stw r29+52, r24\n stw r29+56, r25\n"
        " stw r29+60, r26\n stw r29+64, r27\n stw r29+68, r28\n stw r29+72, r30\n stw r29+76, r31\n"
        " stw r3+0, r29\n ldw r29, r4+0\n"
        " ldw r11, r29+0\n ldw r12, r29+4\n ldw r13, r29+8\n ldw r14, r29+12\n ldw r15, r29+16\n"
        " ldw r16, r29+20\n ldw r17, r29+24\n ldw r18, r29+28\n ldw r19, r29+32\n ldw r20, r29+36\n"
        " ldw r21, r29+40\n ldw r22, r29+44\n ldw r23, r29+48\n ldw r24, r29+52\n ldw r25, r29+56\n"
        " ldw r26, r29+60\n ldw r27, r29+64\n ldw r28, r29+68\n ldw r30, r29+72\n ldw r31, r29+76\n"
        " addi r29, r29, 80\n jalr r0, r31, 0\n");
void co_switch(unsigned **from, unsigned **to);
static unsigned *main_sp, *co_sp, stack[4096];
static volatile unsigned value;
__attribute__((noinline)) static void yield(unsigned v) { value = v; co_switch(&co_sp, &main_sp); }
static void coroutine(void)
{
    for (unsigned i = 0;; i++) { yield(i * 7); if (i % 3 == 0) yield(i + 7); }
}
__attribute__((noinline)) static unsigned next(void) { co_switch(&main_sp, &co_sp); return value; }
int main(void)
{
    unsigned s = 0;
    co_sp = &stack[4096 - 24];
    co_sp[19] = (unsigned)coroutine;
    for (int i = 0; i < 100000; i++) s = s * 31 + next();
    printf("%u\n", s);
    return 0;
}
#endif
