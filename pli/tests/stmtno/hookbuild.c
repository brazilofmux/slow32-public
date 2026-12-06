/* run-tests.sh's host build of pli with pli370's listing hooks: each
 * statement's number and line, as PL/I (F)'s listing has them, and
 * each reference to a name, on stderr.  The reference hook takes a Sym,
 * so it is defined after pli's source. */
#include <stdio.h>
static void pli_stmt_hook(int line, int n) { fprintf(stderr, "STMT %d %d\n", line, n); }
static void pli_msg_hook(int line, char *kind, char *msg) { (void)line; (void)kind; (void)msg; }
#include "pli.c"
static void pli_ref_hook(Sym *s, char *name, int line, int stno) {
    if (!s) { fprintf(stderr, "REF %s (no Sym) line %d stmt %d\n", name, line, stno); return; }
    fprintf(stderr, "REF %s%s%s line %d stmt %d%s\n", s->parent ? s->parent->name : "",
            s->parent ? "." : "", s->name, line, stno, s->implicit ? " implicit" : "");
}
