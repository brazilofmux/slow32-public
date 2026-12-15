/* pli.c -- PL/I compiler for SLOW-32 (Subset G, X3.74-1987, first).
 *
 * One translation unit, as the tree's compilers are: this file
 * includes the rest.  Source in, SLOW-32 assembly out.
 *
 *     pli prog.pli prog.s
 *
 * Ragel scans (pli_lexer.rl), recursive descent parses the whole
 * procedure into a tree (pli_parse.h), and one attribute walk over the
 * tree makes the HIR (pli_walk.h, pli_lower.h, pli_stmt.h) for the
 * optimizer and back end fortran/ already has -- its headers by include
 * path, not a copy: f77_shim.h and f77_contract.h are the backend's
 * view of a front end, which pli fills as f77 does.
 *
 * The OPTIONS(MAIN) procedure links by its own name; a `main` the
 * compiler adds starts the run time (libpli), calls it, and finishes.
 */
#include <stdio.h>
#include <time.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <fcntl.h>
#include <math.h>
#include <float.h>
#include <ctype.h>

#include "f77_shim.h"
#include "f77_contract.h"

#include "pli_lexer_gen.c"
#include "hir.h"
#include "hir_alias.h"
#include "hir_ssa.h"
#include "hir_opt.h"
#include "hir_licm.h"
#include "hir_burg.h"
#include "hir_regalloc.h"
#include "pli_parse.h"
#include "pli_walk.h"
#include "pli_lower.h"
#include "pli_float.h"
#include "pli_bits.h"
#include "pli_stmt.h"
#include "hir_codegen.h"

static char *read_file(char *path, int *np);

/* --- %INCLUDE's text ---------------------------------------------------
 *
 * %INCLUDE text-name; (G CL23-CL24): the text-name's form is the
 * implementation's (G 1.5.1 item 9) -- an identifier, looked for as
 * NAME, NAME.pli, name.pli, NAME.inc and name.inc beside the file that
 * includes it, or a string, a path from there.  The preprocessor that
 * does it, with the rest of IBM's % statements, is pli_pp.h. */

static char *dir_of(char *path) {
    char *d;
    char *sl;
    d = pl_save(path, (int)strlen(path));
    sl = strrchr(d, '/');
    if (sl) sl[1] = 0; else d[0] = 0;
    return d;
}

/* the one place %INCLUDE's text is found and read, with stdio:
 * NULL if it is not there.  An identifier is looked for beside the
 * including file as NAME, NAME.pli, name.pli, NAME.inc, name.inc; a
 * string is a path from there.  pli370 replaces it (a PDS member of
 * SYSLIB on MVS); *where is the file found, for its own inclusions */
static char *slurp(FILE *fp, int *n) {
    char *buf;
    int cap;
    int k;
    int c;
    cap = 4096;
    buf = malloc((size_t)cap + 1);
    if (!buf) { fdputs("pli: out of memory\n", 2); exit(1); }
    k = 0;
    while ((c = getc(fp)) != EOF) {
        if (k == cap) {
            cap = cap * 2;
            buf = realloc(buf, (size_t)cap + 1);
            if (!buf) { fdputs("pli: out of memory\n", 2); exit(1); }
        }
        buf[k++] = (char)c;
    }
    buf[k] = 0;
    *n = k;
    return buf;
}

static char *pl_include_read(const char *dir, const char *name, int isstring, int *n, char **where) {
    static char path[1024];
    char low[256];
    int i;
    FILE *fp;
    static const char *form[5] = { "%s%s", "%s%s.pli", "%s%s.pli", "%s%s.inc", "%s%s.inc" };
    if (isstring) {
        if (name[0] == '/') snprintf(path, sizeof(path), "%s", name);
        else snprintf(path, sizeof(path), "%s%s", dir, name);
        fp = fopen(path, "r");
    } else {
        for (i = 0; name[i] && i < 255; i++) low[i] = (char)tolower((unsigned char)name[i]);
        low[i] = 0;
        fp = NULL;
        for (i = 0; i < 5 && !fp; i++) {
            snprintf(path, sizeof(path), form[i], dir, (i == 2 || i == 4) ? low : name);
            fp = fopen(path, "r");
        }
    }
    if (!fp) return NULL;
    {
        char *b;
        b = slurp(fp, n);
        fclose(fp);
        *where = pl_save(path, (int)strlen(path));
        return b;
    }
}

#include "pli_pp.h"

static char *read_file(char *path, int *np) {
    int fd;
    int cap;
    int n;
    char *buf;
    fd = open(path, O_RDONLY);
    if (fd < 0) return NULL;
    cap = 1 << 16;
    buf = malloc((size_t)cap + 1);
    n = 0;
    for (;;) {
        int r;
        if (n == cap) {
            cap = cap * 2;
            buf = realloc(buf, (size_t)cap + 1);
            if (!buf) { fdputs("pli: out of memory\n", 2); exit(1); }
        }
        r = (int)read(fd, buf + n, (size_t)(cap - n));
        if (r <= 0) break;
        n = n + r;
    }
    close(fd);
    buf[n] = 0;
    *np = n;
    return buf;
}

/* the text of the line at i within the margins: [*a, *b) */
static void proc_cols(char *src, int n, int i, int *a, int *b) {
    int e;
    for (e = i; e < n && src[e] != '\n'; e++) ;
    *a = i;
    *b = e;
    if (pl_margin_l > 1 || pl_margin_r > 0) {
        if (pl_margin_r > 0 && i + pl_margin_r < e) *b = i + pl_margin_r;
        if (pl_margin_l > 1) *a = i + pl_margin_l - 1 < *b ? i + pl_margin_l - 1 : *b;
    }
}

/* how many lines after the *PROCESS line at i continue it: none if it
 * has its ;, else those through the next ; -- each of options only
 * (names, numbers, parentheses, commas, blanks, quoted strings),
 * nothing after the ;, at most eight; none if they are not, so a
 * *PROCESS with its ; left off is still one line */
static int proc_more(char *src, int n, int i) {
    int a;
    int b;
    int k;
    int q;
    int lines;
    proc_cols(src, n, i, &a, &b);
    q = 0;
    for (k = a; k < b; k++) {
        if (src[k] == '\'') q = !q;
        else if (src[k] == ';' && !q) return 0;
    }
    for (lines = 1; lines <= 8; lines++) {
        while (i < n && src[i] != '\n') i++;
        if (i >= n) return 0;
        i++;
        proc_cols(src, n, i, &a, &b);
        for (k = a; k < b; k++) {
            unsigned char c;
            c = (unsigned char)src[k];
            if (c == '\'') { for (k++; k < b && src[k] != '\''; k++) ; continue; }
            if (c == ';') {
                for (k++; k < b; k++) if (src[k] != ' ' && src[k] != '\t' && src[k] != '\r') return 0;
                return lines;
            }
            if (!(isalnum(c) || c == '_' || c == '(' || c == ')' || c == ',' || c == ' ' || c == '\t' ||
                  c == '\r' || c == '-' || c == '+' || c == '.' || c == '=')) return 0;
        }
    }
    return 0;
}

/* *PROCESS and %PROCESS lines (IBM's, beyond G): compiler options,
 * not PL/I; blanked to their line end, so the lines keep their numbers.
 * *PROCESS is in column 1; %PROCESS may follow blanks. */
static void process_lines(char *src, int n) {
    int i;
    int j;
    int k;
    int ok;
    int line;
    i = 0;
    line = 1;
    while (i < n) {
        j = i;
        while (j < n && (src[j] == ' ' || src[j] == '\t')) j++;
        /* *PROCESS: column 1, or with --margins the column before the
         * left margin (V-format sources: column 9, after the numbers) */
        if (pl_margin_l > 2 && i + pl_margin_l - 2 < n && src[i + pl_margin_l - 2] == '*')
            j = i + pl_margin_l - 2;
        ok = j < n && (src[j] == '%' || (src[j] == '*' && (j == i || (pl_margin_l > 2 && j == i + pl_margin_l - 2))));
        if (ok) {
            /* % or * then PROCESS, blanks between them allowed */
            j++;
            while (j < n && src[j] == ' ') j++;
            ok = j + 7 <= n;
            j--;
        }
        for (k = 0; ok && k < 7; k++)
            if (toupper((unsigned char)src[j + 1 + k]) != "PROCESS"[k]) ok = 0;
        if (ok && j + 8 < n && (isalnum((unsigned char)src[j + 8]) || src[j + 8] == '_')) ok = 0;
        if (ok) j = i;
        if (ok) {
            int e;
            int more;
            if (pl_strict) pl_error_at(line, "*PROCESS is not PL/I: a compiler's options");
            more = proc_more(src, n, i);
            while (j < n && src[j] != '\n') src[j++] = ' ';
            /* continued (IBM's: "you can continue the %PROCESS
             * statement onto the next line"): through its ; */
            for (; more > 0; more--) {
                i = j + 1;
                line++;
                for (e = i; e < n && src[e] != '\n'; e++) src[e] = ' ';
                j = e;
            }
        }
        while (i < n && src[i] != '\n') i++;
        i++;
        line++;
    }
}

/* --prefix=c,c,...: IBM's PREFIX option, the conditions named enabled
 * where no prefix of the program says otherwise; 1 if all are known */
static int set_prefix(char *l) {
    char nm[32];
    int k;
    int n;
    while (*l) {
        n = 0;
        while (*l && *l != ',' && n < 31) nm[n++] = (char)toupper((unsigned char)*l++);
        nm[n] = 0;
        if (*l == ',') l++;
        k = comp_cond(nm);
        if (!k && (!strcmp(nm, "SUBSCRIPTRANGE") || !strcmp(nm, "SUBRG"))) k = C_SUBSCRIPTRANGE;
        if (!k && (!strcmp(nm, "STRINGRANGE") || !strcmp(nm, "STRG"))) k = C_STRINGRANGE;
        if (!k && (!strcmp(nm, "STRINGSIZE") || !strcmp(nm, "STRZ"))) k = C_STRINGSIZE;
        if (!k) return 0;
        pl_prefix_on |= 1 << k;
    }
    return 1;
}

int main(int argc, char **argv) {
    char *src;
    int n;
    int fd;
    int i;
    Ast *root;
    Sym *ext;

    int ppout;
    ppout = 0;
    while (argc > 3 && argv[1][0] == '-' && argv[1][1] == '-') {
        if (strcmp(argv[1], "--strict") == 0) pl_strict = 1;
        else if (strcmp(argv[1], "--pp") == 0) ppout = 1;
        else if (strncmp(argv[1], "--prefix=", 9) == 0 && set_prefix(argv[1] + 9))
            ;
        else if (strncmp(argv[1], "--margins=", 10) == 0 &&
                 sscanf(argv[1] + 10, "%d,%d", &pl_margin_l, &pl_margin_r) == 2 &&
                 pl_margin_l >= 1 && pl_margin_r >= pl_margin_l && pl_margin_r <= 1000)
            ;
        else {
            fdputs("pli: unknown option ", 2);
            fdputs(argv[1], 2);
            fdputc('\n', 2);
            return 2;
        }
        argv++;
        argc--;
    }
    if (argc != 3) {
        fdputs("usage: pli [--strict] [--margins=L,R] [--pp] [--prefix=c,...] source.pli output.s\n", 2);
        return 2;
    }
    pl_inname = argv[1];
    src = read_file(argv[1], &n);
    if (!src) {
        fdputs("pli: cannot open ", 2);
        fdputs(argv[1], 2);
        fdputc('\n', 2);
        return 1;
    }
    process_lines(src, n);
    {
        /* margins, then the preprocessor if a % is written: the text the
         * lexer reads, and which source line each of its lines is */
        PPOut mo;
        PPOut po;
        int *lm;
        lm = NULL;
        if (pl_margin_l) {
            margins_apply(src, n, &mo);
            src = mo.s;
            n = mo.n;
            lm = mo.lm;
        }
        if (pp_needed(src, n)) {
            pp_run(src, n, lm, argv[1], &po);
            src = po.s;
            n = po.n;
            lm = po.lm;
        }
        if (ppout) {
            /* the preprocessed text, for comparing with PL/I (F)'s deck */
            int fo;
            fo = open(argv[2], O_WRONLY | O_CREAT | O_TRUNC, 0644);
            if (fo < 0 || write(fo, src, (size_t)n) != n) { fdputs("pli: cannot write output\n", 2); return 1; }
            close(fo);
            return pl_nerr > 0;
        }
        pl_lex(src, n);
        if (lm)
            for (i = 0; i < tk_n; i++) tk_line[i] = lm[tk_line[i] - 1];
        pl_strrep();
    }
    if (pl_nerr > 0) { fdputs("pli: compilation failed\n", 2); return 1; }
    root = pl_parse();
    if (!root || pl_nerr > 0) { fdputs("pli: compilation failed\n", 2); return 1; }
    if (root->k == S_PROC) {
        /* the external procedure's name, in the block around it */
        ext = new_sym(pl_outer, root->lbl[0], SK_PROC, root->line);
        ext->ty.k = TK_ENTRY;
        ext->proc = root;
        ext->link = proc_link(root, pl_outer);
        entry_syms(root, pl_outer);
        unit_add(root, pl_outer);
    } else {
        /* a package: its declarations and procedures in one block */
        Blk *pk;
        pk = blk_make(root, pl_outer);
        units_in(root->body, pk);
    }
    implicit_decls(root);
    entry_shapes();
    if (pl_nerr > 0) { fdputs("pli: compilation failed\n", 2); return 1; }
    uplevel_layout();

    /* OPTIONS(MAIN), if a procedure has it, is the program's start; a
     * compilation without one is procedures for another to call */
    pl_main = NULL;
    for (i = 0; i < pu_n; i++)
        if (pu_ast[i]->flags & F_MAIN) {
            if (pl_main) pl_error_at(pu_ast[i]->line, "a second OPTIONS(MAIN)");
            else if (strchr(pu_ast[i]->blk->link, '.')) pl_error_at(pu_ast[i]->line, "OPTIONS(MAIN) is for an external procedure");
            else pl_main = pu_ast[i];
        }
    /* the main procedure's parameter: IBM's PARM -- on SLOW-32 the
     * program's arguments, on MVS the step's PARM, which libc370 makes
     * argv (G 2.4.11.4 leaves OPTIONS(MAIN) to the implementation) --
     * one CHARACTER VARYING, nothing else, on both targets: the main
     * stub passes that string whatever the procedure declares */
    if (pl_main && pl_main->args) {
        Sym *s;
        s = param_sym(pl_main->blk, 0);
        if (pl_main->args->next || !s || s->kind != SK_VAR || s->members || s->ndim
            || s->ty.k != TK_CHAR || !s->ty.var || s->ty.pic)
            pl_error_at(pl_main->line, "a main procedure's parameter is its arguments, one "
                        "CHARACTER VARYING string (IBM's PARM); no other is taken");
    }
    if (pl_nerr > 0) { fdputs("pli: compilation failed\n", 2); return 1; }

    /* the units: every procedure, then the C entry if there is a MAIN;
     * a procedure linking by HOST.NAME or PACKAGE.NAME is local */
    /* a procedure with ENTRY statements is its body, NAME.body, local;
     * its name and each entry's are stubs that call it */
    {
        int nu;
        int ns;
        int j;
        ns = 0;
        for (i = 0; i < pu_n; i++)
            if (pu_ast[i]->eidx) ns = ns + 1 + pu_ast[i]->eidx;
        nu = pu_n + ns + (pl_main ? 1 : 0);
        if (nu > MAX_UNIT) { pl_error_at(1, "too many procedures"); fdputs("pli: compilation failed\n", 2); return 1; }
        pl_nunits = nu;
        j = pu_n;
        for (i = 0; i < pu_n; i++) {
            Ast *e;
            if (!pu_ast[i]->eidx) continue;
            pu_esig[j] = pu_ast[i];
            pu_ebody[j] = pu_ast[i];
            pu_node[j].name = pu_ast[i]->blk->link;
            j = j + 1;
            for (e = pu_ast[i]->body; e; e = e->next)
                if (e->k == S_ENTRY && e->esig) {
                    pu_esig[j] = e->esig;
                    pu_ebody[j] = pu_ast[i];
                    pu_node[j].name = e->esig->blk->link;
                    j = j + 1;
                }
        }
        for (i = 0; i < nu; i++) {
            pu_node[i].unit = i;
            pu_node[i].next = i + 1 < nu ? &pu_node[i + 1] : NULL;
            pu_node[i].body = NULL;
            pu_node[i].is_varargs = 0;
            if (i < pu_n && pu_ast[i]->eidx) {
                pu_node[i].name = body_link(pu_ast[i]);
                pu_node[i].is_static = 1;
            } else if (i < pu_n) {
                pu_node[i].name = pu_ast[i]->blk->link;
                pu_node[i].is_static = strchr(pu_ast[i]->blk->link, '.') != NULL;
            } else if (i < pu_n + ns) {
                pu_ast[i] = NULL;
                pu_node[i].is_static = strchr(pu_node[i].name, '.') != NULL;
            } else {
                pu_ast[i] = NULL;
                pu_node[i].name = "main";
                pu_node[i].is_static = 0;
            }
        }
    }
    pl_program.body = &pu_node[0];

    fd = open(argv[2], O_WRONLY | O_CREAT | O_TRUNC, 0644);
    if (fd < 0) { fdputs("pli: cannot open output\n", 2); return 1; }
    cg_fd = fd;
    cg_outpath = argv[2];
    gen_program(&pl_program);
    pl_ext_comm();
    cg_flush();
    close(fd);
    if (pl_nerr > 0) {
        fdputs("pli: compilation failed\n", 2);
        unlink(argv[2]);
        return 1;
    }
    return 0;
}
