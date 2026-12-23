/* cg_limits.h -- the limits of the cross-compilers' tables, both of them.
 *
 * Most tables here are arrays, and each used to be written past its end, or
 * stop taking entries, without a word: a program with 65 KB of initialized
 * data, 1,025 strings or 513 calls in one function compiled and printed the
 * wrong answer (selfhost ISSUES-149).  Every count now goes through
 * cg_count, which refuses the program at the limit.
 */
#ifndef CG_LIMITS_H
#define CG_LIMITS_H

static void cg_full(char *what, int max) {
    fdputs("cross cc: program too large: more than ", 2);
    fdputuint(2, max);
    fdputs(" ", 2);
    fdputs(what, 2);
    fdputs("\n", 2);
    exit(1);
}

/* n + 1, entry n having been written: there is always room for one more */
static int cg_count(int n, int max, char *what) {
    if (n + 1 >= max) cg_full(what, max - 1);
    return n + 1;
}

/* a buffer whose writers count past its end without writing */
static void cg_room(int len, int max, char *what) {
    if (len > max) cg_full(what, max);
}

/* p, of *cap ints, with room for need */
static int *cg_ints(int *p, int cap, int need) {
    int *q;
    if (need <= cap) return p;
    q = (int *)realloc(p, (unsigned long)need * sizeof(int));
    if (!q) { fdputs("cross cc: out of memory\n", 2); exit(1); }
    return q;
}

#endif
