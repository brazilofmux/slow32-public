/* s32-cobc: IF, DECLARATIVES, exception conditions, PERFORM.  A part of one translation unit, included by
 * s32-cobc.c in order; not a header to include anywhere else. */

/* ---- IF ---------------------------------------------------------------- */

/* IF as a node (docs/plans/frontend-pass.md, step 4): the condition and
 * both branches are read whole -- each branch's statements parsed once,
 * their code cut out as a Block -- and then the IF's code is laid out. */
typedef struct {
    Cond *c;
    Block then_b, else_b;
    int then_ns, else_ns;       /* the branch is NEXT SENTENCE */
    int has_else;
} IfStmt;

/* an IF branch: NEXT SENTENCE, or one or more statements -- not none
 * (statement-1 and statement-2 are required: 85 IF syntax rule 1; 2023
 * 14.9.19.3 rule 1); returns whether it was NEXT SENTENCE */
static int parse_branch_body(Block *b)
{
    b->line = NULL; b->n = 0;
    if (at_word("next")) {
        advance(); expect_word("sentence");
        return 1;
    }
    if (at_scope_end() || at_word("else") || at_word("end-if"))
        die_at(cur()->line, "IF: the condition, and ELSE, are each followed by a statement or NEXT SENTENCE (%s)",
               g_std < 2002 ? "X3.23-1985 IF syntax rule 1" : "2023 14.9.19.3 rule 1");
    int b0 = block_begin(); parse_statements(); *b = block_cut(b0);
    return 0;
}

/* a branch's code: NEXT SENTENCE's jump, or its block */
static void emit_branch(const Block *b, int ns)
{
    if (ns) {
        if (g_sentence_label < 0) g_sentence_label = new_label();
        emit_jump(g_sentence_label);
    } else block_put(b);
}

/* a branch that is one jump: GO TO, or NEXT SENTENCE -- its target */
static int branch_jump(const Block *b, int ns, char *t, int cap)
{
    if (ns) {
        if (g_sentence_label < 0) g_sentence_label = new_label();
        snprintf(t, (size_t)cap, ".L%d", g_sentence_label);
        return 1;
    }
    return block_is_jump(b, t, cap);
}

static void emit_if(IfStmt *s)
{
    /* a branch that only jumps (IF c GO TO p) is the condition's own
     * branch to the target, not a branch around a jump; an empty THEN
     * (CONTINUE) branches round the ELSE */
    char tgt[96];
    if (branch_jump(&s->then_b, s->then_ns, tgt, sizeof tgt)) {
        int L = new_label(), b0 = g_nasm;
        cond_jump_true(s->c, L);
        if (!g_noemit) retarget(b0, L, tgt);
        if (s->has_else) emit_branch(&s->else_b, s->else_ns);
        return;
    }
    if (s->has_else && branch_jump(&s->else_b, s->else_ns, tgt, sizeof tgt)) {
        int L = new_label(), b0 = g_nasm;
        cond_jump_false(s->c, L);
        if (!g_noemit) retarget(b0, L, tgt);
        emit_branch(&s->then_b, s->then_ns);
        return;
    }
    if (s->has_else && !s->then_ns && !s->then_b.n) {
        int Lend = new_label();
        cond_jump_true(s->c, Lend);
        emit_branch(&s->else_b, s->else_ns);
        emit_label(Lend);
        return;
    }
    int Lelse = new_label();
    cond_jump_false(s->c, Lelse);
    emit_branch(&s->then_b, s->then_ns);
    if (s->has_else) {
        int Lend = new_label();
        if (!s->then_ns && !block_ends_jump(&s->then_b)) emit_jump(Lend);  /* a THEN ending in GO TO falls nowhere */
        emit_label(Lelse);
        emit_branch(&s->else_b, s->else_ns);
        emit_label(Lend);
    } else emit_label(Lelse);
}

static int lw_if(IfStmt *s);        /* lower.h */
static void parse_if(void)
{
    IfStmt s; memset(&s, 0, sizeof s);
    s.c = parse_cond();
    accept_word("then");
    s.then_ns = parse_branch_body(&s.then_b);
    if (accept_word("else")) { s.has_else = 1; s.else_ns = parse_branch_body(&s.else_b); }
    if ((s.then_ns || s.else_ns) && at_word("end-if"))
        die_at(cur()->line, "IF with NEXT SENTENCE ends at the period, not END-IF (%s)", g_std < 2002 ? "X3.23-1985 IF syntax rule 3" : "2023 14.9.19 format 2");
    accept_word("end-if");
    lw_if(&s);                          /* an island's too (lower.h): its placeholder, then the text over the branches' text */
    emit_if(&s);
}

/* ---- DECLARATIVES: USE AFTER ERROR PROCEDURE --------------------------- */

static File *expect_file(void);
static void emit_file_addr(const char *reg, File *f);
static File *g_io_file;             /* the file the statement being parsed acts on, for the USE dispatch */

/* ---- exception conditions (COBOL 2002 14.6.13; cobol ISSUES-53) ------- */

/* ISO/IEC 1989:2023 Table 13: every exception-name, its level (1 EC-ALL,
 * 2 a group, 3 a condition) and its fatality, 'F' fatal, 'N' nonfatal,
 * 'I' implementor-defined (taken here as nonfatal).  EC-USER-suffix names
 * are the user's, level 3 and nonfatal, and are added as they are met. */
static const struct { const char *name; char level; char fatal; } g_ec[] = {
    { "EC-ALL", 1, 0 },
    { "EC-ARGUMENT", 2, 0 },
    { "EC-ARGUMENT-FUNCTION", 3, 'F' },
    { "EC-ARGUMENT-IMP", 3, 'I' },
    { "EC-BOUND", 2, 0 },
    { "EC-BOUND-FUNC-RET-VALUE", 3, 'N' },
    { "EC-BOUND-IMP", 3, 'I' },
    { "EC-BOUND-ODO", 3, 'F' },
    { "EC-BOUND-OVERFLOW", 3, 'N' },
    { "EC-BOUND-PTR", 3, 'F' },
    { "EC-BOUND-REF-MOD", 3, 'F' },
    { "EC-BOUND-SET", 3, 'N' },
    { "EC-BOUND-SUBSCRIPT", 3, 'F' },
    { "EC-BOUND-TABLE-LIMIT", 3, 'F' },
    { "EC-CONTINUE", 2, 0 },
    { "EC-CONTINUE-IMP", 3, 'I' },
    { "EC-CONTINUE-LESS-THAN-ZERO", 3, 'N' },
    { "EC-DATA", 2, 0 },
    { "EC-DATA-CONVERSION", 3, 'N' },
    { "EC-DATA-IMP", 3, 'I' },
    { "EC-DATA-INCOMPATIBLE", 3, 'F' },
    { "EC-DATA-NOT-FINITE", 3, 'F' },
    { "EC-DATA-OVERFLOW", 3, 'F' },
    { "EC-DATA-PTR-NULL", 3, 'F' },
    { "EC-EXTERNAL", 2, 0 },
    { "EC-EXTERNAL-DATA-MISMATCH", 3, 'F' },
    { "EC-EXTERNAL-FILE-MISMATCH", 3, 'F' },
    { "EC-EXTERNAL-FORMAT-CONFLICT", 3, 'F' },
    { "EC-EXTERNAL-IMP", 3, 'I' },
    { "EC-FLOW", 2, 0 },
    { "EC-FLOW-APPLY-COMMIT", 3, 'F' },
    { "EC-FLOW-COMMIT", 3, 'F' },
    { "EC-FLOW-GLOBAL-EXIT", 3, 'F' },
    { "EC-FLOW-GLOBAL-GOBACK", 3, 'F' },
    { "EC-FLOW-IMP", 3, 'I' },
    { "EC-FLOW-RELEASE", 3, 'F' },
    { "EC-FLOW-REPORT", 3, 'F' },
    { "EC-FLOW-RETURN", 3, 'F' },
    { "EC-FLOW-ROLLBACK", 3, 'F' },
    { "EC-FLOW-SEARCH", 3, 'F' },
    { "EC-FLOW-USE", 3, 'F' },
    { "EC-FUNCTION", 2, 0 },
    { "EC-FUNCTION-ARG-OMITTED", 3, 'F' },
    { "EC-FUNCTION-IMP", 3, 'I' },
    { "EC-FUNCTION-NOT-FOUND", 3, 'F' },
    { "EC-FUNCTION-PTR-INVALID", 3, 'F' },
    { "EC-FUNCTION-PTR-NULL", 3, 'F' },
    { "EC-I-O", 2, 0 },
    { "EC-I-O-AT-END", 3, 'N' },
    { "EC-I-O-EOP", 3, 'N' },
    { "EC-I-O-EOP-OVERFLOW", 3, 'N' },
    { "EC-I-O-FILE-SHARING", 3, 'N' },
    { "EC-I-O-IMP", 3, 'I' },
    { "EC-I-O-INVALID-KEY", 3, 'N' },
    { "EC-I-O-LINAGE", 3, 'F' },
    { "EC-I-O-LOGIC-ERROR", 3, 'F' },
    { "EC-I-O-PERMANENT-ERROR", 3, 'F' },
    { "EC-I-O-RECORD-CONTENT", 3, 'F' },
    { "EC-I-O-RECORD-OPERATION", 3, 'N' },
    { "EC-I-O-WARNING", 3, 'N' },
    { "EC-IMP", 2, 0 },
    /* { "EC-IMP-suffix", 3, 'I' },  pattern entry (implementor/user supplies suffix), not a literal name */
    { "EC-LOCALE", 2, 0 },
    { "EC-LOCALE-IMP", 3, 'I' },
    { "EC-LOCALE-INCOMPATIBLE", 3, 'F' },
    { "EC-LOCALE-INVALID", 3, 'F' },
    { "EC-LOCALE-INVALID-PTR", 3, 'F' },
    { "EC-LOCALE-MISSING", 3, 'F' },
    { "EC-LOCALE-SIZE", 3, 'F' },
    { "EC-MCS", 2, 0 },
    { "EC-MCS-ABNORMAL-TERMINATION", 3, 'N' },
    { "EC-MCS-IMP", 3, 'I' },
    { "EC-MCS-INVALID-TAG", 3, 'N' },
    { "EC-MCS-MESSAGE-LENGTH", 3, 'N' },
    { "EC-MCS-NO-REQUESTER", 3, 'N' },
    { "EC-MCS-NO-SERVER", 3, 'N' },
    { "EC-MCS-NORMAL-TERMINATION", 3, 'N' },
    { "EC-MCS-REQUESTOR-FAILED", 3, 'N' },
    { "EC-OO", 2, 0 },
    { "EC-OO-ARG-OMITTED", 3, 'F' },
    { "EC-OO-CONFORMANCE", 3, 'F' },
    { "EC-OO-EXCEPTION", 3, 'F' },
    { "EC-OO-IMP", 3, 'I' },
    { "EC-OO-METHOD", 3, 'F' },
    { "EC-OO-NULL", 3, 'F' },
    { "EC-OO-RESOURCE", 3, 'F' },
    { "EC-OO-UNIVERSAL", 3, 'F' },
    { "EC-ORDER", 2, 0 },
    { "EC-ORDER-IMP", 3, 'I' },
    { "EC-ORDER-NOT-SUPPORTED", 3, 'F' },
    { "EC-OVERFLOW", 2, 0 },
    { "EC-OVERFLOW-IMP", 3, 'I' },
    { "EC-OVERFLOW-STRING", 3, 'N' },
    { "EC-OVERFLOW-UNSTRING", 3, 'N' },
    { "EC-PROGRAM", 2, 0 },
    { "EC-PROGRAM-ARG-MISMATCH", 3, 'F' },
    { "EC-PROGRAM-ARG-OMITTED", 3, 'F' },
    { "EC-PROGRAM-CANCEL-ACTIVE", 3, 'F' },
    { "EC-PROGRAM-IMP", 3, 'I' },
    { "EC-PROGRAM-NOT-FOUND", 3, 'F' },
    { "EC-PROGRAM-PTR-NULL", 3, 'F' },
    { "EC-PROGRAM-RECURSIVE-CALL", 3, 'F' },
    { "EC-PROGRAM-RESOURCES", 3, 'F' },
    { "EC-RAISING", 2, 0 },
    { "EC-RAISING-IMP", 3, 'I' },
    { "EC-RAISING-NOT-SPECIFIED", 3, 'F' },
    { "EC-RANGE", 2, 0 },
    { "EC-RANGE-IMP", 3, 'I' },
    { "EC-RANGE-INDEX", 3, 'F' },
    { "EC-RANGE-INSPECT-SIZE", 3, 'F' },
    { "EC-RANGE-INVALID", 3, 'N' },
    { "EC-RANGE-PERFORM-VARYING", 3, 'F' },
    { "EC-RANGE-PTR", 3, 'F' },
    { "EC-RANGE-SEARCH-INDEX", 3, 'N' },
    { "EC-RANGE-SEARCH-NO-MATCH", 3, 'N' },
    { "EC-REPORT", 2, 0 },
    { "EC-REPORT-ACTIVE", 3, 'F' },
    { "EC-REPORT-COLUMN-OVERLAP", 3, 'N' },
    { "EC-REPORT-FILE-MODE", 3, 'F' },
    { "EC-REPORT-IMP", 3, 'I' },
    { "EC-REPORT-INACTIVE", 3, 'F' },
    { "EC-REPORT-LINE-OVERLAP", 3, 'N' },
    { "EC-REPORT-NOT-TERMINATED", 3, 'N' },
    { "EC-REPORT-PAGE-LIMIT", 3, 'N' },
    { "EC-REPORT-PAGE-WIDTH", 3, 'N' },
    { "EC-REPORT-SUM-SIZE", 3, 'F' },
    { "EC-REPORT-VARYING", 3, 'F' },
    { "EC-SCREEN", 2, 0 },
    { "EC-SCREEN-FIELD-OVERLAP", 3, 'N' },
    { "EC-SCREEN-IMP", 3, 'I' },
    { "EC-SCREEN-ITEM-TRUNCATED", 3, 'N' },
    { "EC-SCREEN-LINE-NUMBER", 3, 'N' },
    { "EC-SCREEN-STARTING-COLUMN", 3, 'N' },
    { "EC-SIZE", 2, 0 },
    { "EC-SIZE-ADDRESS", 3, 'F' },
    { "EC-SIZE-EXPONENTIATION", 3, 'F' },
    { "EC-SIZE-IMP", 3, 'I' },
    { "EC-SIZE-OVERFLOW", 3, 'F' },
    { "EC-SIZE-TRUNCATION", 3, 'F' },
    { "EC-SIZE-UNDERFLOW", 3, 'F' },
    { "EC-SIZE-ZERO-DIVIDE", 3, 'F' },
    { "EC-SORT-MERGE", 2, 0 },
    { "EC-SORT-MERGE-ACTIVE", 3, 'F' },
    { "EC-SORT-MERGE-FILE-OPEN", 3, 'F' },
    { "EC-SORT-MERGE-IMP", 3, 'I' },
    { "EC-SORT-MERGE-RELEASE", 3, 'F' },
    { "EC-SORT-MERGE-RETURN", 3, 'F' },
    { "EC-SORT-MERGE-SEQUENCE", 3, 'F' },
    { "EC-STORAGE", 2, 0 },
    { "EC-STORAGE-IMP", 3, 'I' },
    { "EC-STORAGE-NOT-ALLOC", 3, 'N' },
    { "EC-STORAGE-NOT-AVAIL", 3, 'N' },
    { "EC-USER", 2, 0 },
    /* { "EC-USER-suffix", 3, 'N' },  pattern entry (implementor/user supplies suffix), not a literal name */
    { "EC-VALIDATE", 2, 0 },
    { "EC-VALIDATE-CONTENT", 3, 'N' },
    { "EC-VALIDATE-FORMAT", 3, 'N' },
    { "EC-VALIDATE-IMP", 3, 'I' },
    { "EC-VALIDATE-RELATION", 3, 'N' },
    { "EC-VALIDATE-VARYING", 3, 'F' },
    { NULL, 0, 0 }
};
#define NEC (int)(sizeof g_ec / sizeof g_ec[0] - 1)
static char g_ecu[64][64]; static int g_necu;             /* EC-USER-suffix names met so far */
/* TURN for one file (7.3.25 rules 4, 6, 8; cobol ISSUES-87): an override
 * of checking for one EC-I-O condition and one file, over the setting
 * for all files; a TURN without a file clears a condition's overrides */
typedef struct { int ec, file; unsigned char on, loc; } EcFile;
/* The exception checking in force at a point in the source (cobol
 * ISSUES-53, -87, -94): each level-3 condition's checking and WITH
 * LOCATION, the per-file overrides, and the setting EC-USER-names not
 * yet met will take.  One state, saved and restored whole. */
typedef struct {
    unsigned char on[NEC + 64], loc[NEC + 64];
    EcFile *f; int nf, fcap;
    int user_on, user_loc;
} EcState;
static EcState g_ecs;
static void ecs_copy(EcState *d, const EcState *s)
{
    EcFile *f = d->f; int cap = d->fcap;
    if (cap < s->nf) { cap = s->nf + 16; f = xrealloc(f, (size_t)cap * sizeof *f); }
    *d = *s; d->f = f; d->fcap = cap;
    if (s->nf) memcpy(d->f, s->f, (size_t)s->nf * sizeof *s->f);
}

static const char *ec_name(int i) { return i < NEC ? g_ec[i].name : g_ecu[i - NEC]; }
static int ec_level(int i) { return i < NEC ? g_ec[i].level : 3; }
static int ec_fatal(int i) { return i < NEC && g_ec[i].fatal == 'F'; }

/* the index of an exception-name, or -1; a new EC-USER-suffix is added */
static int ec_find(const char *w, int line)
{
    /* written in the source (line > 0): EC-I-O-WARNING is 2023's (E.3.3 item 18) */
    if (line > 0 && g_std < 2023 && !strcasecmp(w, "ec-i-o-warning"))
        die_at(line, "EC-I-O-WARNING is COBOL 2023 (14.6.13.1.2); compile with -std=2023");
    for (int i = 0; i < NEC; i++) if (!strcasecmp(w, g_ec[i].name)) return i;
    if (!strncasecmp(w, "ec-user-", 8) && w[8]) {
        size_t n = strlen(w);
        for (size_t k = 8; k < n; k++) if (!isalnum((unsigned char)w[k]) && w[k] != '-' && w[k] != '_') return -1;
        if (w[n - 1] == '-' || w[n - 1] == '_') return -1;
        for (int i = 0; i < g_necu; i++) if (!strcasecmp(w, g_ecu[i])) return NEC + i;
        if (g_necu == 64) die_at(line, "more than 64 EC-USER exception-names");
        snprintf(g_ecu[g_necu], sizeof g_ecu[0], "%s", w);
        for (char *c = g_ecu[g_necu]; *c; c++) *c = (char)toupper((unsigned char)*c);
        g_ecs.on[NEC + g_necu] = (unsigned char)g_ecs.user_on; g_ecs.loc[NEC + g_necu] = (unsigned char)g_ecs.user_loc;
        return NEC + g_necu++;
    }
    return -1;
}

/* a level-3 name's level-2 group */
static int ec_group(int i)
{
    if (i >= NEC) return ec_find("EC-USER", 0);
    int best = -1; size_t bl = 0;
    for (int k = 0; k < NEC; k++) {
        if (g_ec[k].level != 2) continue;
        size_t l = strlen(g_ec[k].name);
        if (l > bl && !strncmp(g_ec[i].name, g_ec[k].name, l) && g_ec[i].name[l] == '-') { best = k; bl = l; }
    }
    return best;
}

static int ec_on_io(const char *name, int file);
/* an exception-checking PERFORM (2023 14.9.28 format 3; cobol ISSUES-89)
 * whose imperative-statement-1 is being compiled: its WHEN phrases, the
 * labels of their handlers, and the data words a raise leaves for the
 * handler's return -- where to resume, and whether the condition was
 * fatal (general rule 20) */
typedef struct { int *ec, *file, n, cap, label; } EcpWhen;
typedef struct { EcpWhen *w; int nw, wcap, Lother, Lcommon, Lend, id; } Ecp;
static int stmt_end_label(void) { if (g_stmt_end == -1) g_stmt_end = new_label(); return g_stmt_end; }
static File *g_sort_sd;     /* the SD of the SORT or MERGE being compiled, once begun */
/* leave the statement: what its expressions had on libcob's stacks goes,
 * and a SORT begun ends */
static void emit_stmt_skip(void)
{
    if (g_stmt_end == -2) return;
    if (g_sort_sd) { emit_file_addr("r3", g_sort_sd); emit_call("cob_sort_abandon"); }
    emit_call("cob_ec_abandon");
    emit_jump(stmt_end_label());
}
static void ec_location(char *b, size_t n);

static Ecp **g_ecp; static int g_necp, g_ecp_cap, g_ecp_handler;
static int g_in_decl;
/* the unit's PROCEDURE DIVISION ... RAISING list (the exception-names it
 * may hand its caller; EC-USER ones are checked against it), and whether
 * >>PROPAGATE ON was in force where the unit began */
static int g_raising[32], g_nraising, g_propagate;
/* the allowed list as a literal: NUL-separated names, a double NUL at the end */
static const char *raising_pool(void)
{
    char buf[32 * 64]; int n = 0;
    for (int i = 0; i < g_nraising; i++) { const char *nm = ec_name(g_raising[i]); size_t l = strlen(nm) + 1; memcpy(buf + n, nm, l); n += (int)l; }
    buf[n++] = 0;
    return lit_label((const unsigned char *)buf, n);
}
/* GOBACK RAISING / EXIT PROGRAM RAISING's hand-off to the caller:
 * name NULL for LAST EXCEPTION */
static void emit_ec_propagate(const char *name)
{
    if (name) emit_la("r3", lit_label((const unsigned char *)name, (int)strlen(name) + 1)); else emit_li("r3", 0);
    emit_la("r4", raising_pool());
    emit_call("cob_ec_propagate");
}
/* after a CALL or a function invocation returns: the condition the callee
 * handed over, raised here as this unit's own when its checking is on
 * (14.9.18.4 rule 1b) -- the names enabled here, one table, one call */
static void emit_ec_propagated(void)
{
    int on[NEC + 64], n = 0;
    for (int i = 0; i < NEC + g_necu; i++) {
        if (ec_level(i) == 3) { if (g_ecs.on[i]) on[n++] = i; continue; }
        /* a group (and EC-ALL) stands for the names the caller cannot know
         * -- a user name the callee made up -- when the whole group is on:
         * the runtime matches a propagated name by its group */
        int all = 1, any = 0;
        if (!strcmp(ec_name(i), "EC-USER")) { all = g_ecs.user_on; any = 1; }
        else for (int j = 0; j < NEC + g_necu; j++) if (ec_level(j) == 3 && ec_group(j) == i) { any = 1; if (!g_ecs.on[j]) all = 0; }
        if (ec_level(i) == 1) { all = 1; for (int j = 0; j < NEC + g_necu; j++) if (ec_level(j) == 3 && !g_ecs.on[j]) all = 0; any = 1; }
        if (any && all) on[n++] = i;
    }
    if (!n) return;
    char *buf = xmalloc((size_t)(n + g_necu) * 66 + 1); int len = 0, noff = 0;
    for (int k = 0; k < n; k++) { const char *nm = ec_name(on[k]); size_t l = strlen(nm) + 1; memcpy(buf + len, nm, l); len += (int)l; }
    /* a user name this unit has off, EC-USER being on: listed with a '-', so that the group does not take it */
    if (g_ecs.user_on) for (int j = NEC; j < NEC + g_necu; j++) if (!g_ecs.on[j]) { len += sprintf(buf + len, "-%s", ec_name(j)) + 1; noff++; }
    emit_la("r3", lit_label((const unsigned char *)buf, len)); emit_li("r4", n + noff);
    emit_call("cob_ec_propagated");
    int Ldone = new_label();
    emit("\tblt r1, r0, .L%d", Ldone);
    for (int k = 0; k < n; k++) {
        int Lnext = new_label();
        emit_li("r2", k); emit("\tbne r1, r2, .L%d", Lnext);
        if ((!strcmp(ec_name(on[k]), "EC-USER") ? g_ecs.user_loc : g_ecs.loc[on[k]]) && g_cur_stmt[0]) {    /* raised by this CALL, or the statement the function is in */
            char loc[256]; ec_location(loc, sizeof loc);
            emit_la("r3", lit_label((const unsigned char *)g_cur_stmt, (int)strlen(g_cur_stmt) + 1));
            emit_la("r4", lit_label((const unsigned char *)loc, (int)strlen(loc) + 1));
            emit_call("cob_ec_where");
        }
        emit_ec_dispatch(on[k]);                /* the runtime recorded the exact name; here its WHEN, USE or end */
        emit_jump(Ldone);
        emit_label(Lnext);
    }
    emit_label(Ldone);
    free(buf);
}
/* RAISING {EXCEPTION exception-name | LAST EXCEPTION | identifier} on
 * GOBACK (14.9.18) and EXIT PROGRAM (14.9.14 format 2) */
static void parse_raising_phrase(int line)
{
    expect_word("raising");
    if (g_std < 2002) die_at(line, "RAISING is COBOL 2002; compile with -std=2002");
    if (accept_word("last")) {
        accept_word("exception");
        if (!g_in_decl && !g_ecp_handler) die_at(line, "RAISING LAST EXCEPTION is for a declarative procedure or a WHEN phrase (2023 14.9.18.3 rule 5)");
        emit_ec_propagate(NULL);
        return;
    }
    accept_word("exception");
    if (cur()->kind != T_WORD || strncasecmp(cur()->s, "ec-", 3))
        die_at(line, "RAISING an object reference is object orientation, not implemented; RAISING EXCEPTION exception-name is taken");
    int i = ec_find(cur()->s, cur()->line);
    if (i < 0) die_at(cur()->line, "'%s' is not an exception-name", cur()->s);
    if (ec_level(i) != 3) die_at(cur()->line, "RAISING needs a level-3 exception-name, not %s (2023 14.9.18.3 rule 2)", ec_name(i));
    if (!strncasecmp(ec_name(i), "EC-USER", 7)) {
        int ok = 0;
        for (int k = 0; k < g_nraising; k++) if (g_raising[k] == i) ok = 1;
        if (!ok) die_at(cur()->line, "%s is not in this unit's PROCEDURE DIVISION RAISING phrase (2023 14.9.18.3 rule 2)", ec_name(i));
    }
    advance();
    emit_ec_propagate(ec_name(i));
}

static void ecf_set(int c, int file, int on, int loc)
{
    EcState *st = &g_ecs;
    for (int k = 0; k < st->nf; k++) if (st->f[k].ec == c && st->f[k].file == file) { st->f[k].on = (unsigned char)on; st->f[k].loc = (unsigned char)loc; return; }
    if (st->nf == st->fcap) {
        st->fcap = st->fcap ? 2 * st->fcap : 16;
        st->f = xrealloc(st->f, (size_t)st->fcap * sizeof *st->f);
    }
    st->f[st->nf].ec = c; st->f[st->nf].file = file; st->f[st->nf].on = (unsigned char)on; st->f[st->nf].loc = (unsigned char)loc; st->nf++;
}
static void ecf_clear(int c)
{
    EcState *st = &g_ecs;
    int m = 0;
    for (int k = 0; k < st->nf; k++) if (st->f[k].ec != c) st->f[m++] = st->f[k];
    st->nf = m;
}
/* checking for condition c on file index file (-1: none), and WITH LOCATION */
static int ec_on_file(int c, int file, int *loc)
{
    for (int k = 0; file >= 0 && k < g_ecs.nf; k++)
        if (g_ecs.f[k].ec == c && g_ecs.f[k].file == file) { if (loc) *loc = g_ecs.f[k].loc; return g_ecs.f[k].on; }
    if (loc) *loc = g_ecs.loc[c];
    return g_ecs.on[c];
}
/* checking for condition c everywhere: on, and no file's override off */
static int ec_on_all(int c)
{
    if (!g_ecs.on[c]) return 0;
    for (int k = 0; k < g_ecs.nf; k++) if (g_ecs.f[k].ec == c && !g_ecs.f[k].on) return 0;
    return 1;
}
/* does exception-name i cover level-3 condition c: itself, its group's,
 * or EC-ALL's -- EC-I-O-WARNING only by its own name (14.6.13.1.2) */
static int ec_covers(int i, int c)
{
    if (ec_level(c) != 3) return 0;
    if (c == ec_find("EC-I-O-WARNING", 0) && c != i) return 0;
    int lv = ec_level(i);
    return c == i || lv == 1 || (lv == 2 && ec_group(c) == i);
}
/* does name i (at level 1, or EC-USER) also decide the EC-USER-names not yet met */
static int ec_covers_later_users(int i) { return ec_level(i) == 1 || (i < NEC && !strcmp(g_ec[i].name, "EC-USER")); }
/* one condition's checking set, for all files (their overrides cleared)
 * or for one */
static void ec_turn_c(int c, int file, int on, int loc)
{
    if (file >= 0) { ecf_set(c, file, on, on && loc); return; }
    g_ecs.on[c] = (unsigned char)on; g_ecs.loc[c] = (unsigned char)(on && loc);
    ecf_clear(c);
}

/* >>TURN name [file-name] ... CHECKING {ON [WITH LOCATION] | OFF} (2023 7.3.25) */
/* >>PUSH / >>POP of the positional directives (2023 7.3.22, 7.3.20): the
 * checking state, REF-MOD-ZERO-LENGTH, FLAG-14 -- each its own stack */
static EcState g_push_ecs[64]; static int g_npush_ecs;
static int g_push_rmz[64], g_npush_rmz;
static unsigned char g_push_f14[64][NF14]; static int g_npush_f14;
static void emit_ec_raise_note(int i);
static void push_dir_pos(const char *nm, int all, Tok *d)
{
    if (all || !strcasecmp(nm, "turn")) { if (g_npush_ecs == 64) die_at(d->line, ">>PUSH TURN nests deeper than 64"); ecs_copy(&g_push_ecs[g_npush_ecs++], &g_ecs); }
    if (all || !strcasecmp(nm, "ref-mod-zero-length")) { if (g_npush_rmz == 64) die_at(d->line, ">>PUSH REF-MOD-ZERO-LENGTH nests deeper than 64"); g_push_rmz[g_npush_rmz++] = g_refmod_zero | (g_refmod_zero_set << 1); }
    if (all || !strcasecmp(nm, "flag-14")) { if (g_npush_f14 == 64) die_at(d->line, ">>PUSH FLAG-14 nests deeper than 64"); memcpy(g_push_f14[g_npush_f14++], g_f14, sizeof g_f14); }
}
static void pop_dir_pos(const char *nm, int all, Tok *d)
{
    int did = 0;
    if (all || !strcasecmp(nm, "turn")) { if (g_npush_ecs) { ecs_copy(&g_ecs, &g_push_ecs[--g_npush_ecs]); did = 1; } }
    if (all || !strcasecmp(nm, "ref-mod-zero-length")) { if (g_npush_rmz) { int v = g_push_rmz[--g_npush_rmz]; g_refmod_zero = v & 1; g_refmod_zero_set = v >> 1; did = 1; } }
    if (all || !strcasecmp(nm, "flag-14")) { if (g_npush_f14) { memcpy(g_f14, g_push_f14[--g_npush_f14], sizeof g_f14); did = 1; } }
    if (!did && !all) warn_at(d->line, ">>POP %s: nothing was pushed (2023 7.3.20.4 rule 2)", nm);
}

static void apply_turn(Tok *d)
{
    char buf[512]; snprintf(buf, sizeof buf, "%s", d->s);
    if (!strncasecmp(buf, "propagate-unit", 14)) { g_propagate = 1; return; }   /* copy.h's mark: >>PROPAGATE ON where this unit began */
    if (!strncasecmp(buf, "flag-14", 7)) { const char *e = f14_set(buf, g_f14); if (e) die_at(d->line, "%s", e); return; }
    if (!strncasecmp(buf, "push", 4) || !strncasecmp(buf, "pop", 3)) {
        int push = tolower((unsigned char)buf[1]) == 'u';
        const char *p = buf + (push ? 4 : 3); while (*p == ' ' || *p == '\t') p++;
        char nm[64]; int k = 0; for (; *p && *p != ' ' && *p != '\t' && k < 63; p++) nm[k++] = (char)tolower((unsigned char)*p); nm[k] = 0;
        int all = !strcmp(nm, "all");
        if (push) push_dir_pos(nm, all, d); else pop_dir_pos(nm, all, d);
        return;
    }
    if (!strncasecmp(buf, "ref-mod-zero-length", 19)) {
        if (g_std < 2014) die_at(d->line, ">>REF-MOD-ZERO-LENGTH is COBOL 2023 (7.3.23), taken under -std=2014; compile with -std=2014");
        const char *p = buf + 19; while (*p == ' ' || *p == '\t') p++;
        g_refmod_zero = !strncasecmp(p, "on", 2); g_refmod_zero_set = 1;
        return;
    }
    char *w[64]; int nw = 0;
    for (char *t = strtok(buf, " \t"); t && nw < 64; t = strtok(NULL, " \t")) w[nw++] = t;
    int k = 1, names[64], files[64], nn = 0;       /* w[0] is TURN */
    while (k < nw && strcasecmp(w[k], "checking")) {
        if (strncasecmp(w[k], "ec-", 3)) {
            /* a file-name after an exception-name (rule 1: a word not EC-) */
            if (!nn) die_at(d->line, ">>TURN: '%s' is not an exception-name", w[k]);
            char lw[64]; int q = 0; for (; w[k][q] && q < 63; q++) lw[q] = (char)tolower((unsigned char)w[k][q]); lw[q] = 0;
            File *f = file_find(lw);
            if (!f) die_at(d->line, ">>TURN: '%s' is not a file-name", w[k]);
            const char *en = ec_name(names[nn - 1]);
            if (strncmp(en, "EC-I-O", 6)) die_at(d->line, ">>TURN: a file-name follows only an EC-I-O exception-name (2023 7.3.25.3 rule 4)");
            if (files[nn - 1] >= 0) { if (nn == 64) die_at(d->line, ">>TURN: too many names"); names[nn] = names[nn - 1]; nn++; }
            files[nn - 1] = (int)(f - g_files); k++;
            continue;
        }
        int i = ec_find(w[k], d->line);
        if (i < 0) die_at(d->line, ">>TURN: '%s' is not an exception-name", w[k]);
        if (nn == 64) die_at(d->line, ">>TURN: too many names");
        names[nn] = i; files[nn] = -1; nn++; k++;
    }
    if (!nn || k >= nw) die_at(d->line, ">>TURN needs exception-names and CHECKING ON or OFF");
    for (int a = 0; a < nn; a++)
        for (int b = a + 1; b < nn; b++)
            if (names[a] == names[b] && files[a] == files[b])
                die_at(d->line, ">>TURN names %s%s%s twice (2023 7.3.25.3 rule 3)", ec_name(names[a]),
                       files[a] >= 0 ? " for " : "", files[a] >= 0 ? g_files[files[a]].name : "");
    k++;
    int on = 1, loc = 0;
    if (k < nw && !strcasecmp(w[k], "off")) { on = 0; k++; }
    else {
        if (k < nw && !strcasecmp(w[k], "on")) k++;
        if (k < nw && !strcasecmp(w[k], "with")) k++;
        if (k < nw && !strcasecmp(w[k], "location")) { loc = 1; k++; }
    }
    if (k < nw) die_at(d->line, ">>TURN: unexpected '%s'", w[k]);
    for (int j = 0; j < nn; j++) {
        int i = names[j];
        for (int c = 0; c < NEC + g_necu; c++) if (ec_covers(i, c)) ec_turn_c(c, files[j], on, loc);
        if (files[j] < 0 && ec_covers_later_users(i)) { g_ecs.user_on = on; g_ecs.user_loc = on && loc; }
    }
}

static int unit_use_own_from(void);

/* the directives the parser has reached */
static void apply_dirs(void)
{
    while (g_ndir_done < g_ndir && g_dir[g_ndir_done].pos <= g_tp) apply_turn(&g_dir[g_ndir_done++].tok);
}

/* the unit's declarative sections: each USE names files or open modes.
 * After an I/O statement the compiler emits the choice: this unit's USE
 * for the file, then this unit's for the open mode, then outward through
 * the containing programs' GLOBAL ones (X3.23-1985 USE general rules). */
typedef struct { int sec, unit, global, mode; File *file; int ec; } UseEntry;   /* ec: an exception-name's index (USE AFTER EXCEPTION CONDITION), else -1 */
static UseEntry g_use[64]; static int g_nuse;
static struct { int unit, sec; int rep; } g_rwuse[16]; static int g_nrwuse;   /* USE BEFORE REPORTING sections: their report, for SUPPRESS */

/* USE [GLOBAL] AFTER [STANDARD] {ERROR|EXCEPTION} PROCEDURE [ON] {file... | INPUT | OUTPUT | I-O | EXTEND} */
static void parse_use(void)
{
    int line = cur()->line;
    if (!g_in_decl) die_at(line, "USE belongs in a DECLARATIVES section");
    /* immediately after the section header, a sentence by itself
     * (X3.23-1985 USE rule 1; 2023 14.9.49.3 rule 1) */
    if (g_cur_sec_id < 0 || g_tp < 4 || g_tok[g_tp - 2].kind != T_PERIOD || !is_word(&g_tok[g_tp - 3], "section"))   /* USE itself is g_tp - 1 */
        die_at(line, "USE immediately follows its section header (2023 14.9.49.3 rule 1)");
    int global = accept_word("global");
    if (accept_word("before")) {
        expect_word("reporting");
        if (cur()->kind != T_WORD) die_at(line, "USE BEFORE REPORTING needs a report group name");
        RGroup *g = NULL; Report *r = NULL;
        for (int i = g_report_base; i < g_nreport && !g; i++)
            for (int k = 0; k < g_reports[i].ng; k++)
                if (g_reports[i].g[k].name[0] && !strcmp(g_reports[i].g[k].name, cur()->s)) { r = &g_reports[i]; g = &g_reports[i].g[k]; break; }
        if (!g) die_at(line, "'%s' is not a report group", cur()->s);
        if (g->use_sec >= 0) die_at(line, "two USE BEFORE REPORTING procedures for '%s'", cur()->s);
        advance();
        g->use_sec = g_cur_sec_id;
        if (g_nrwuse == 16) die_at(line, "too many USE BEFORE REPORTING sections");
        g_rwuse[g_nrwuse].unit = g_unit; g_rwuse[g_nrwuse].sec = g_cur_sec_id; g_rwuse[g_nrwuse].rep = (int)(r - g_reports);
        g_nrwuse++;
        (void)global;
        if (cur()->kind != T_PERIOD) die_at(cur()->line, "the USE statement is a sentence by itself (2023 14.9.49.3 rule 1)");
        return;
    }
    if (at_word("for") && is_word(cur() + 1, "debugging")) {
        /* the section's uses of the module's special register stay quiet */
        static const char *dbg[] = { "debug-item", "debug-line", "debug-name", "debug-sub-1", "debug-sub-2",
                                     "debug-sub-3", "debug-contents", NULL };
        for (int i = 0; dbg[i] && g_npoison < 64; i++) snprintf(g_poison[g_npoison++], sizeof g_poison[0], "%s", dbg[i]);
        die_at(line, "USE FOR DEBUGGING is the Debug module, obsolete in COBOL 85 (item 18) and not implemented here");
    }
    expect_word("after");
    if ((at_word("exception") && is_word(cur() + 1, "condition")) || at_word("ec")) {
        /* USE AFTER EXCEPTION CONDITION exception-name ... (2023 14.9.49 format 3) */
        if (g_std < 2002) die_at(line, "USE AFTER EXCEPTION CONDITION is COBOL 2002; compile with -std=2002");
        if (global) die_at(line, "USE GLOBAL is not allowed with EXCEPTION CONDITION (2023 14.9.49.2, format 3 has no GLOBAL)");
        if (!accept_word("ec")) { advance(); advance(); }
        int any = 0;
        while (cur()->kind == T_WORD && !strncmp(cur()->s, "ec-", 3)) {
            int i = ec_find(cur()->s, cur()->line);
            if (i < 0) die_at(cur()->line, "'%s' is not an exception-name", cur()->s);
            advance();
            if (at_word("file")) {
                /* exception-name-2 FILE file-name-2 ... (format 3): an EC-I-O
                 * condition of those files only (rules 13, 14) */
                if (strncmp(ec_name(i), "EC-I-O", 6)) die_at(cur()->line, "FILE follows only an exception-name beginning EC-I-O (2023 14.9.49.3 rule 13)");
                advance();
                int nf = 0;
                while (cur()->kind == T_WORD && file_find(cur()->s)) {
                    File *f = expect_file();
                    if (f->org == COB_ORG_SORT) die_at(line, "'%s' is a sort or merge file and takes no USE procedure (2023 14.9.49.3 rule 2)", f->name);
                    for (int u = 0; u < g_nuse; u++)
                        if (g_use[u].unit == g_unit && g_use[u].ec == i && g_use[u].file == f)
                            die_at(line, "%s FILE %s is in two USE statements (2023 14.9.49.3 rule 14)", ec_name(i), f->name);
                    if (g_nuse == 64) die_at(line, "too many USE procedures");
                    g_use[g_nuse].sec = g_cur_sec_id; g_use[g_nuse].unit = g_unit; g_use[g_nuse].global = 0;
                    g_use[g_nuse].mode = 0; g_use[g_nuse].file = f; g_use[g_nuse].ec = i;
                    g_nuse++; nf++;
                }
                if (!nf) die_at(cur()->line, "USE AFTER %s FILE needs a file-name", ec_name(i));
                any = 1;
                continue;
            }
            /* the same name in two USE statements is allowed: the first
             * in the source is the one selected (14.9.49.4 rule 3) */
            if (g_nuse == 64) die_at(line, "too many USE procedures");
            g_use[g_nuse].sec = g_cur_sec_id; g_use[g_nuse].unit = g_unit; g_use[g_nuse].global = 0;
            g_use[g_nuse].mode = 0; g_use[g_nuse].file = NULL; g_use[g_nuse].ec = i;
            g_nuse++; any = 1;
        }
        if (!any) die_at(line, "USE AFTER EXCEPTION CONDITION needs an exception-name");
        if (cur()->kind != T_PERIOD) die_at(cur()->line, "the USE statement is a sentence by itself (2023 14.9.49.3 rule 1)");
        return;
    }
    if (at_word("exception") && is_word(cur() + 1, "object")) die_at(line, "USE AFTER EXCEPTION OBJECT is object orientation, not implemented");
    accept_word("standard");
    if (!accept_word("error") && !accept_word("exception")) die_at(line, "USE AFTER ... : expected ERROR or EXCEPTION PROCEDURE (the other USE forms are not implemented)");
    expect_word("procedure"); accept_word("on");
    int sec = g_cur_sec_id, any = 0;
    for (;;) {
        int mode = 0;
        if (accept_word("input")) mode = COB_OPEN_INPUT;
        else if (accept_word("output")) mode = COB_OPEN_OUTPUT;
        else if (accept_word("i-o")) mode = COB_OPEN_IO;
        else if (accept_word("extend")) mode = COB_OPEN_EXTEND;
        File *f = NULL;
        if (!mode) {
            if (!(cur()->kind == T_WORD && file_find(cur()->s))) break;
            f = expect_file();
            if (f->org == COB_ORG_SORT)
                die_at(line, "'%s' is a sort or merge file and takes no USE procedure (2023 14.9.49.3 rule 2)", f->name);
        }
        for (int i = 0; i < g_nuse; i++)
            if (g_use[i].unit == g_unit && g_use[i].ec < 0 && g_use[i].mode == mode && g_use[i].file == f)
                die_at(line, mode ? "two USE procedures for the same open mode (2023 14.9.49.3 rule 7)" : "two USE procedures for file '%s' (2023 14.9.49.3 rule 8)", f ? f->name : "");
        if (g_nuse == 64) die_at(line, "too many USE procedures");
        g_use[g_nuse].sec = sec; g_use[g_nuse].unit = g_unit; g_use[g_nuse].global = global; g_use[g_nuse].mode = mode; g_use[g_nuse].file = f; g_use[g_nuse].ec = -1;
        g_nuse++; any = 1;
    }
    if (!any) die_at(line, "USE AFTER ERROR PROCEDURE needs a file-name or INPUT/OUTPUT/I-O/EXTEND");
    if (cur()->kind != T_PERIOD) die_at(cur()->line, "the USE statement is a sentence by itself (2023 14.9.49.3 rule 1)");
}

/* after an I/O statement, with its result in SLOT_C: if the condition is
 * not handled by the statement's own clause and a USE procedure applies,
 * perform that section (the runtime picks it: the file's, else the open
 * mode's), then continue with the next statement */
static void unit_use_range(int level, int *from, int *to);
static int unit_use_own_from(void);                     /* where this unit's own USE entries begin */
static int ecp_target(int i, int fidx, Ecp **ep, int *other);

/* is there a USE AFTER ERROR procedure the file could reach (its own, or
 * one for an open mode, here or GLOBAL in a containing program)? */
static int file_has_use(File *f)
{
    for (int level = g_udepth; level >= 0; level--) {
        int from, to;
        if (level == g_udepth) { from = unit_use_own_from(); to = g_nuse; } else unit_use_range(level, &from, &to);
        for (int i = from; i < to; i++) {
            UseEntry *u = &g_use[i];
            if (level < g_udepth && !u->global) continue;
            if (u->ec >= 0) continue;
            if (u->file == f || u->mode) return 1;
        }
    }
    return 0;
}
/* AT END or INVALID KEY with no USE procedure for the file: the 1985 text
 * requires the phrase (READ rule 2, and the keyed statements' likewise);
 * here the FILE STATUS or the run's stop takes the condition */
static void io_phrase_required(File *f, const char *w, int line)
{
    if (!at_word(w) && !(at_word("not") && is_word(peek(1), w)) && !file_has_use(f)) bp(BP_E18_NO_ATEND, line);
}

static void emit_use_dispatch(File *f, int has_clause)
{
    /* the candidates, in the order the text gives them: this unit's USE
     * for the file, its USE for the open mode, then each containing
     * program's GLOBAL ones the same way */
    UseEntry *c[64]; int nc = 0, any_mode = 0;
    for (int level = g_udepth; level >= 0; level--) {
        int from, to;
        if (level == g_udepth) { from = unit_use_own_from(); to = g_nuse; } else unit_use_range(level, &from, &to);
        for (int pass = 0; pass < 2; pass++)
            for (int i = from; i < to; i++) {
                UseEntry *u = &g_use[i];
                if (level < g_udepth && !u->global) continue;
                if (u->ec >= 0) continue;                 /* an exception-name's, not a file's */
                if (pass == 0 ? u->file != f : !u->mode) continue;
                if (u->mode) any_mode = 1;
                c[nc++] = u;
            }
    }
    /* SLOT_C after the statement: 0 fine, 1 the statement's own condition,
     * 2 an error with a FILE STATUS to record it, 3 an error nothing but a
     * USE procedure can take -- the run stops if none does */
    int Ldone = new_label();
    /* EC-I-O (cobol ISSUES-58): with checking on, the condition the I-O
     * status names (2023 9.1.13) -- after the statement's own phrase and
     * the file's and the open mode's USE AFTER ERROR procedures, before
     * the run stops for want of one (USE general rule 3) */
    int fidx = (int)(f - g_files);
    int warn = ec_on_io("EC-I-O-WARNING", fidx), Lwarn = warn ? new_label() : 0;
    emit("\tldw r13, sp+%d", SLOT_C);
    emit("\tbeq r13, r0, .L%d", warn ? Lwarn : Ldone);
    if (has_clause) {
        int ae = ec_on_io("EC-I-O-AT-END", fidx), ik = ec_on_io("EC-I-O-INVALID-KEY", fidx);
        int Lmine = ae || ik ? new_label() : Ldone, Lother = new_label();
        emit_li("r2", 1); emit(ae || ik ? "\tbne r13, r2, .L%d" : "\tbeq r13, r2, .L%d", ae || ik ? Lother : Lmine);
        if (ae || ik) {                             /* the phrase takes the condition, which is raised (14.6.13.1.4 rule 1) */
            g_ec_file = f->oname; g_ec_fidx = fidx;
            for (int k = 1; k <= 2; k++) {
                if (!(k == 1 ? ae : ik)) continue;
                int Ln = new_label();
                emit_call("cob_io_class"); emit_li("r2", k); emit("\tbne r1, r2, .L%d", Ln);
                emit_ec_raise_note(ec_find(k == 1 ? "EC-I-O-AT-END" : "EC-I-O-INVALID-KEY", 0));
                emit_label(Ln);
            }
            g_ec_file = NULL; g_ec_fidx = -1;
            emit_jump(Ldone);
        }
        emit_label(Lother);
    }
    static const struct { const char *name; int digit; } ecio[] = {
        { "EC-I-O-AT-END", 1 }, { "EC-I-O-INVALID-KEY", 2 }, { "EC-I-O-PERMANENT-ERROR", 3 },
        { "EC-I-O-LOGIC-ERROR", 4 }, { "EC-I-O-RECORD-OPERATION", 5 }, { "EC-I-O-FILE-SHARING", 6 },
        { "EC-I-O-RECORD-CONTENT", 7 }, { "EC-I-O-IMP", 9 }, { NULL, 0 } };
    /* WHEN EXCEPTION file-name-1 or an open mode, in the innermost
     * exception-checking PERFORM that has one: the file's, else the
     * mode's (14.9.49.4 rules 3a-b, 5) -- ahead of every USE, which the
     * WHEN replaces (14.9.28 rule 17) */
    for (int k = g_necp - 1; k >= 0; k--) {
        Ecp *e = g_ecp[k];
        int byfile = -1, bymode[8] = { 0 }, anym = 0;
        for (int w = 0; w < e->nw; w++)
            for (int q = 0; q < e->w[w].n; q++) {
                if (e->w[w].ec[q] >= 0) continue;
                int fk = e->w[w].file[q];
                if (fk == fidx && byfile < 0) byfile = e->w[w].label;
                if (fk <= -10 && -10 - fk < 8) { bymode[-10 - fk] = e->w[w].label; anym = 1; }
            }
        if (byfile < 0 && !anym) continue;
        char lab[32]; snprintf(lab, sizeof lab, ".L%d", stmt_end_label());
        if (byfile < 0) { emit_file_addr("r3", f); emit_call("cob_open_mode"); emit("	add r12, r0, r1"); }
        for (int m = 0; m < 8; m++) {
            if (byfile < 0 && !bymode[m]) continue;
            int Lnext = new_label();
            if (byfile < 0) { emit_li("r2", m); emit("	bne r12, r2, .L%d", Lnext); }
            emit_li("r3", e->id); emit_la("r4", lab); emit_li("r5", 0); emit("	add r6, sp, r0");
            emit_call("cob_ecp_push");
            emit_jump(byfile >= 0 ? byfile : bymode[m]);
            emit_label(Lnext);
            if (byfile >= 0) break;
        }
        break;                                          /* the innermost one that has any decides */
    }
    /* inside imperative-statement-1 of an exception-checking PERFORM, a
     * condition a WHEN phrase takes goes there, and a USE procedure that
     * would match is ignored (14.9.28 rules 17, 18; cobol ISSUES-94 E8) */
    int taken[16] = { 0 }, any_taken = 0;
    for (int k = 0; g_necp && ecio[k].name; k++) {
        Ecp *e; int r, i = ec_find(ecio[k].name, 0);
        if (ec_on_io(ecio[k].name, fidx) && ecp_target(i, fidx, &e, &r) >= 0) { taken[k] = 1; any_taken = 1; }
    }
    if (any_taken) {
        emit_call("cob_io_class");                  /* the status's first digit; r13 survives */
        for (int k = 0; ecio[k].name; k++) {
            if (!taken[k]) continue;
            int Lnext = new_label();
            emit_li("r2", ecio[k].digit);
            emit("\tbne r1, r2, .L%d", Lnext);
            g_ec_file = f->oname; g_ec_fidx = fidx;
            emit_ec_raise(ec_find(ecio[k].name, 0));
            g_ec_file = NULL; g_ec_fidx = -1;
            emit_jump(Ldone);
            emit_label(Lnext);
        }
    }
    if (any_mode) { emit_file_addr("r3", f); emit_call("cob_open_mode"); emit("\tadd r12, r0, r1"); }
    for (int i = 0; i < nc; i++) {
        int Lnext = new_label(), Lret = new_label();
        char lab[32]; snprintf(lab, sizeof lab, ".L%d", Lret);
        if (c[i]->mode) { emit_li("r2", c[i]->mode); emit("\tbne r12, r2, .L%d", Lnext); }
        if (c[i]->global) { emit_li("r3", 1); emit_call("cob_use_global"); }   /* a GLOBAL declarative under way: GOBACK and EXIT PROGRAM inside it are conditions */
        emit_para_cell("r3", c[i]->unit, c[i]->sec);
        emit_la("r4", lab);
        emit_call("cob_perform_push");
        emit("\tjal r0, .Lp%d_%d", c[i]->unit, c[i]->sec);
        emit_label(Lret);
        if (c[i]->global) { emit_li("r3", -1); emit_call("cob_use_global"); }
        else {
            emit_call("cob_ec_take_resume");           /* left by RESUME AT NEXT STATEMENT */
            emit("\tbeq r1, r0, .L%d", Ldone);
            emit_stmt_skip();
        }
        emit_jump(Ldone);
        emit_label(Lnext);
    }
    int any = 0;
    for (int k = 0; ecio[k].name; k++) if (ec_on_io(ecio[k].name, fidx) && !taken[k]) any = 1;
    if (any) {
        emit_call("cob_io_class");                  /* the status's first digit; r13 survives */
        for (int k = 0; ecio[k].name; k++) {
            if (!ec_on_io(ecio[k].name, fidx) || taken[k]) continue;
            int Lnext = new_label();
            emit_li("r2", ecio[k].digit);
            emit("\tbne r1, r2, .L%d", Lnext);
            g_ec_file = f->oname; g_ec_fidx = fidx;
            emit_ec_raise(ec_find(ecio[k].name, 0));      /* a fatal one ends the run here */
            g_ec_file = NULL; g_ec_fidx = -1;
            emit_jump(Ldone);
            emit_label(Lnext);
        }
    }
    emit_li("r2", 3);
    emit("\tbne r13, r2, .L%d", Ldone);
    emit_file_addr("r3", f);
    emit_call("cob_io_unhandled");
    if (warn) {
        /* a successful statement whose status is not 00: EC-I-O-WARNING,
         * only when turned on by its own name (7.3.25 rule 4) */
        emit_jump(Ldone);
        emit_label(Lwarn);
        emit_call("cob_io_class");
        emit("\tbne r1, r0, .L%d", Ldone);
        g_ec_file = f->oname; g_ec_fidx = fidx;
        emit_ec_raise(ec_find("EC-I-O-WARNING", 0));
        g_ec_file = NULL; g_ec_fidx = -1;
    }
    emit_label(Ldone);
}

/* ---- PERFORM ---------------------------------------------------------- */

static int g_ncnt;      /* TIMES counters */
static int *g_cnt_unit; static int g_cnt_cap;   /* the unit each counter belongs to */

/* what a PERFORM performs: a range of procedures, or its own statements
 * -- an inline body, parsed once into a Block and placed by the loop's
 * layout (docs/plans/frontend-pass.md, step 4) */
typedef struct {
    Para *from, *thru;
    int inline_body;
    int Lexit;                  /* after END-PERFORM, for EXIT PERFORM (-1: COBOL 85, which has none) */
    int Lcycle;                 /* the inline body's end, for EXIT PERFORM CYCLE (-1: none) */
    Block blk;                  /* the inline body's code */
} Body;

/* the inline PERFORMs being compiled, innermost last: where EXIT PERFORM
 * goes, and EXIT PERFORM CYCLE (-1: not allowed) (2023 14.9.14.4 rules
 * 4-5; cobol ISSUES-90) */
static struct { int Lexit, Lcycle; } g_pstk[64]; static int g_npstk;
static void pstk_push(int lexit, int lcycle)
{
    if (g_npstk == 64) die_at(cur()->line, "inline PERFORMs nested more than 64 deep");
    g_pstk[g_npstk].Lexit = lexit; g_pstk[g_npstk].Lcycle = lcycle; g_npstk++;
}
/* EXIT PARAGRAPH and EXIT SECTION: the current paragraph's and section's
 * end, made when an EXIT asks for it (rules 6-7) */
static int g_exit_par_label = -1, g_exit_sec_label = -1;
static void end_par_label(void) { if (g_exit_par_label >= 0) { emit_label(g_exit_par_label); g_exit_par_label = -1; } }
static void end_sec_label(void) { if (g_exit_sec_label >= 0) { emit_label(g_exit_sec_label); g_exit_sec_label = -1; } }

static void emit_body(Body *b);
