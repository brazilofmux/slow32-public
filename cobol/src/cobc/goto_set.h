/* s32-cobc: GO TO, SET.  A part of one translation unit, included by
 * s32-cobc.c in order; not a header to include anywhere else. */

/* ---- GO TO, SET ------------------------------------------------------- */

/* declaratives and the rest meet only by PERFORM (2023 14.9.49.3 rules
 * 3-4; X3.23-1985 USE rules 3-4): a declarative procedure names no
 * nondeclarative one, and a declarative one is named from outside its
 * section only by PERFORM */
static void decl_ref_check(const Para *p, int is_perform, int line)
{
    if (g_in_decl && !p->in_decl)
        die_at(line, "a declarative procedure refers to '%s', which is not in the declaratives (2023 14.9.49.3 rule 3)", p->oname);
    if (!is_perform && p->in_decl) {
        int here = g_cur_sec_id, there = p->is_section ? p->id : p->section;
        if (!g_in_decl || here != there)
            die_at(line, "'%s' is in a declarative section: it is named from outside that section only by PERFORM (2023 14.9.49.3 rule 4)", p->oname);
    }
}

/* an unconditional GO TO ends its run of imperative statements (2023
 * 14.9.17.3 rule 2; X3.23-1985 GO TO syntax rule 2): nothing after it
 * could be reached */
static void goto_last_check(void)
{
    if (cur()->kind == T_WORD && is_verb(cur()->s))
        die_at(cur()->line, "a GO TO is the last statement of its sequence; '%s' after it is never reached (%s)", cur()->s,
               g_std < 2002 ? "X3.23-1985 GO TO syntax rule 2" : "2023 14.9.17.3 rule 2");
}

static int lw_go_to(int target);           /* lower.h */
static void parse_goto(void)
{
    if (g_in_finally) die_at(cur()->line, "GO TO in a FINALLY phrase: no statement there transfers control out of the PERFORM (2023 14.9.28.4 rule 16)");
    if (g_in_ecp_when) die_at(cur()->line, "GO TO in a WHEN phrase of an exception-checking PERFORM (2023 14.9.17.3 rule 3)");
    accept_word("to");
    Para *ps[64]; int n = 0;
    while (at_para_name(cur()) && !at_word("depending") && !(cur()->kind == T_WORD && (is_verb(cur()->s) || is_terminator(cur()->s))) && para_find(cur()->s)) {
        if (n >= 64) die_at(cur()->line, "too many GO TO targets");
        ps[n++] = expect_para();
        decl_ref_check(ps[n - 1], 0, cur()->line);
    }
    int altered = g_cur_para && is_altered_para(g_cur_para->name);
    if (!n && !altered && at_para_name(cur()) && !(cur()->kind == T_WORD && (is_verb(cur()->s) || is_terminator(cur()->s))) &&
        !at_word("depending"))
        die_at(cur()->line, "'%s' is not a paragraph or section", cur()->s);
    if (!n && !altered) die_at(cur()->line, "GO TO without a procedure-name: the paragraph is not named in any ALTER");
    if (altered && n <= 1 && !at_word("depending")) {
        /* through the paragraph's cell, which ALTER rewrites */
        if (g_naltcell == 64) die_at(cur()->line, "too many altered paragraphs");
        g_altcell[g_naltcell].para = g_cur_para->id; g_altcell[g_naltcell].target = n ? ps[0]->id : -1; g_naltcell++;
        if (n) pc_goto(ps[0], "goto");
        char lab[32]; snprintf(lab, sizeof lab, ".Lalt%d_%d", g_unit, g_cur_para->id);
        emit_la("r1", lab);
        emit("\tldw r1, r1+0");
        emit("\tjalr r0, r1, 0");
        goto_last_check();
        return;
    }
    if (accept_word("depending")) {
        accept_word("on");
        Opnd o; parse_operand(&o);
        if (o.kind != O_REF || !is_int_item(o.ref.sym)) die_at(o.line, "GO TO DEPENDING ON needs an integer item");
        emit_incompat(&o);
        if (is_hot_int(o.ref.sym)) emit_hot_value(&o);
        else { Arg a[2] = { arg_ref(&o.ref), arg_desc(sym_desc(o.ref.sym)) }; emit_args(a, 2); emit_call("cob_load_int"); }
        for (int i = 0; i < n; i++) {
            emit_li("r2", i + 1);
            emit("\tbeq r1, r2, .Lp%d_%d", g_unit, ps[i]->id);
            pc_goto(ps[i], "depending");
        }
        return;
    }
    if (n != 1) die_at(cur()->line, "GO TO with several procedure-names needs DEPENDING ON");
    lw_go_to(ps[0]->id);                    /* an island's too (lower.h): a branch, inside an inlined range that holds the target */
    emit("\tjal r0, .Lp%d_%d", g_unit, ps[0]->id);
    pc_goto(ps[0], "goto");
    goto_last_check();
}

/* How well a WHEN (or USE) exception-name w, for file wf (-1: none),
 * matches condition i raised on file fidx: the order of USE general rule
 * 3c-3g (14.9.49.4), which 14.9.28 rule 17 points at -- the name with its
 * file, its group with the file, the name, the group, EC-ALL.  0 best;
 * -1 no match. */
static int ec_match_rank(int w, int wf, int i, int fidx)
{
    int g = ec_group(i);
    if (wf >= 0) {
        if (wf != fidx) return -1;
        return w == i ? 0 : w == g ? 1 : -1;
    }
    return w == i ? 2 : w == g ? 3 : w == ec_find("EC-ALL", 0) ? 4 : -1;
}

/* the WHEN phrase of the innermost exception-checking PERFORM that takes
 * condition i here, or -1; *other set for a WHEN OTHER.  A fatal
 * condition goes to a WHEN that names it or its hierarchy only, never to
 * WHEN OTHER (14.6.13.1.3 rule 4); a nonfatal one to WHEN OTHER when no
 * WHEN names it (14.9.28 rule 18). */
static int ecp_target(int i, int fidx, Ecp **ep, int *other)
{
    for (int k = g_necp - 1; k >= 0; k--) {
        Ecp *e = g_ecp[k];
        int best = -1, rank = 5;
        for (int w = 0; w < e->nw; w++)
            for (int q = 0; q < e->w[w].n; q++) {
                int r = ec_match_rank(e->w[w].ec[q], e->w[w].file[q], i, fidx);
                if (r >= 0 && r < rank) { rank = r; best = e->w[w].label; }
            }
        *ep = e; *other = 0;
        if (best >= 0) return best;
        if (e->Lother >= 0 && !ec_fatal(i)) { *other = 1; return e->Lother; }
    }
    return -1;
}

/* a raise inside imperative-statement-1 that a WHEN takes: the resume
 * point and fatality onto libcob's stack of them (a recursive activation's
 * raise pushes its own; cobol ISSUES-94 E9), then the phrase; returns 1
 * when a WHEN took it */
static int ecp_dispatch(int i)
{
    Ecp *e; int other;
    int target = ecp_target(i, g_ec_fidx, &e, &other);
    if (target < 0) return 0;
    char lab[32]; snprintf(lab, sizeof lab, ".L%d", stmt_end_label());
    emit_li("r3", e->id);
    emit_la("r4", lab);
    emit_li("r5", ec_fatal(i) | (other ? 2 : 0));
    emit("\tadd r6, sp, r0");                   /* the activation's frame */
    emit_call("cob_ecp_push");
    emit_jump(target);
    return 1;
}

/* after exception condition i is raised: a WHEN of the exception-checking
 * PERFORM around it, else the declarative that applies -- this program's
 * USE for the name, else its group's, else EC-ALL's (2023 14.6.13.1.3-4)
 * -- then stop the run if i is fatal */
static void emit_ec_dispatch(int i)
{
    if (g_ec_note) return;
    if (g_necp && ecp_dispatch(i)) return;          /* the WHEN takes it; USE does not (17) */
    int cand[3] = { i, ec_group(i), ec_find("EC-ALL", 0) }, sec = -1;
    /* a USE naming the condition's file first, level 3 then level 2
     * (14.9.49.4 rules 3c-d); then those naming no file (3e-g) */
    for (int c = 0; c < 2 && sec < 0 && g_ec_fidx >= 0; c++)
        for (int u = unit_use_own_from(); u < g_nuse; u++)
            if (g_use[u].unit == g_unit && g_use[u].ec >= 0 && g_use[u].ec == cand[c] && g_use[u].file &&
                (int)(g_use[u].file - g_files) == g_ec_fidx) { sec = g_use[u].sec; break; }
    for (int c = 0; c < 3 && sec < 0; c++)
        for (int u = unit_use_own_from(); u < g_nuse; u++)
            if (g_use[u].unit == g_unit && g_use[u].ec >= 0 && !g_use[u].file && g_use[u].ec == cand[c]) { sec = g_use[u].sec; break; }
    if (sec >= 0) {
        int Lret = new_label();
        char lab[32]; snprintf(lab, sizeof lab, ".L%d", Lret);
        emit_para_cell("r3", g_unit, sec);
        emit_la("r4", lab);
        emit_call("cob_use_push");                  /* EC-FLOW-USE when it is active already (E14) */
        emit("\tjal r0, .Lp%d_%d", g_unit, sec);
        emit_label(Lret);
    } else if (g_propagate) {
        /* >>PROPAGATE ON: a condition nothing here takes goes to the caller
         * as GOBACK RAISING LAST EXCEPTION would hand it (7.3.21.4 rule 2) */
        emit_ec_propagate(NULL);
        pc_rec_leave();
        emit("\tjal r0, .Lgb%d", g_unit);
        return;
    }
    /* abnormal run unit termination (14.6.12), unless the declarative left
     * by RESUME: the statement is over then, whatever it had done so far */
    if (ec_fatal(i)) {
        emit_call(sec >= 0 ? "cob_ec_abort_unless_resumed" : "cob_ec_abort");
        if (sec >= 0) emit_stmt_skip();
    } else if (sec >= 0) {
        int Lon = new_label();
        emit_call("cob_ec_take_resume");
        emit("\tbeq r1, r0, .L%d", Lon);
        emit_stmt_skip();
        emit_label(Lon);
    }
}

/* RESUME AT {NEXT STATEMENT | procedure-name} (2023 14.9.33): in a
 * declarative, or in a WHEN phrase of an exception-checking PERFORM (NEXT
 * STATEMENT only, rule 1).  NEXT STATEMENT leaves the procedure as its
 * end would -- the declarative section's exit, the phrase's return to its
 * resume point -- with the mark that lets a fatal condition's return go
 * on instead of ending the run (cob_resume_mark).  A procedure-name is a
 * GO TO out of the declarative, its PERFORM frame dropped first. */
static void parse_resume(void)
{
    int line = cur()->line;
    accept_word("at");
    int next = 0;
    if (accept_word("next")) { expect_word("statement"); next = 1; }
    if (g_in_ecp_when) {
        if (!next) die_at(line, "RESUME in a WHEN phrase of an exception-checking PERFORM takes NEXT STATEMENT (2023 14.9.33.3 rule 1)");
        if (!g_ecp_when_cur) die_at(line, "internal: RESUME in a WHEN phrase without its PERFORM");
        emit_call("cob_resume_mark");
        emit_li("r3", g_ecp_when_cur->id);
        emit("\tadd r4, sp, r0");
        emit_ecp_end(g_ecp_when_cur);
        emit_call("cob_ecp_pop");
        emit("\tjalr r0, r1, 0");
        return;
    }
    if (!g_in_decl || g_cur_sec_id < 0) die_at(line, "RESUME is written in a declarative, or in a WHEN phrase of an exception-checking PERFORM (2023 14.9.33.3 rule 1)");
    for (int u = 0; u < g_nuse; u++)
        if (g_use[u].unit == g_unit && g_use[u].sec == g_cur_sec_id && g_use[u].global)
            die_at(line, "RESUME in a declarative whose USE is GLOBAL (2023 14.9.33.3 rule 2)");
    if (next) {
        emit_call("cob_resume_mark");
        if (g_exit_sec_label < 0) g_exit_sec_label = new_label();   /* as EXIT SECTION: the section's exit returns to the statement's end */
        emit_jump(g_exit_sec_label);
        return;
    }
    if (!at_para_name(cur()) || !para_find(cur()->s)) die_at(cur()->line, "RESUME AT needs NEXT STATEMENT or a procedure-name (2023 14.9.33.2)");
    Para *p = expect_para();
    if (para_decl_sec(p) >= 0) die_at(line, "RESUME AT names a procedure in the nondeclarative part (2023 14.9.33.3 rule 3)");
    emit_para_cell("r3", g_unit, g_cur_sec_id);         /* the declarative's frame, abandoned */
    emit_call("cob_perform_exit");
    emit("\tjal r0, .Lp%d_%d", g_unit, p->id);
    pc_goto(p, "goto");
}

/* EC-SIZE (cobol ISSUES-55): with checking on for any of the conditions a
 * statement's arithmetic can meet, the statement is compiled as if it had
 * a SIZE ERROR phrase, and the phrase's place raises the condition libcob
 * saw -- EC-SIZE-ZERO-DIVIDE, -OVERFLOW (the 18-digit intermediate), or
 * -TRUNCATION (a result too large for its receiver), 14.7.5 */
static int ec_size_on(void)
{
    if (g_std < 2002) return 0;
    static const char *n[] = { "EC-SIZE-ZERO-DIVIDE", "EC-SIZE-OVERFLOW", "EC-SIZE-TRUNCATION", "EC-SIZE-EXPONENTIATION", "EC-SIZE-UNDERFLOW" };
    for (int k = 0; k < 5; k++) if (g_ecs.on[ec_find(n[k], 0)]) return 1;
    return 0;
}

static void emit_ec_size(void)
{
    static const char *n[] = { "EC-SIZE-ZERO-DIVIDE", "EC-SIZE-OVERFLOW", "EC-SIZE-TRUNCATION", "EC-SIZE-EXPONENTIATION", "EC-SIZE-UNDERFLOW" };   /* the runtime's size_kind 1-5 */
    int Ldone = new_label();
    emit_call("cob_size_kind");
    emit("\tadd r13, r1, r0");
    for (int k = 0; k < 5; k++) {
        int i = ec_find(n[k], 0);
        if (!g_ecs.on[i]) continue;
        int Lnext = new_label();
        emit_li("r2", k + 1);
        emit("\tbne r13, r2, .L%d", Lnext);
        emit_ec_raise(i);
        emit_jump(Ldone);
        emit_label(Lnext);
    }
    emit_label(Ldone);
}

static int ec_on_name(const char *name) { return g_std >= 2002 && g_ecs.on[ec_find(name, 0)]; }
/* an EC-I-O condition for one file: its TURN for that file, else for all */
static int ec_on_io(const char *name, int file) { return g_std >= 2002 && ec_on_file(ec_find(name, 0), file, NULL); }

/* EXCEPTION-LOCATION's string (2002 15.25.2 rule 2b), known here: the
 * program-name; the paragraph, OF its section, or the section; the line.
 * The line is implementor-defined: its number, and the copybook's name
 * before it when the statement came from one. */
static void ec_location(char *b, size_t n)
{
    int k = snprintf(b, n, "%s; ", g_progid_orig);
    Para *p = g_cur_para;
    if (p && !p->is_section && p->section > 0)
        k += snprintf(b + k, n - (size_t)k, "%s OF %s; ", p->oname, g_para[p->section - 1].oname);
    else if (p) k += snprintf(b + k, n - (size_t)k, "%s; ", p->oname);
    else k += snprintf(b + k, n - (size_t)k, "; ");
    const Tok *t = g_stmt_tok;
    if (t && t->file && g_ntok && g_tok[0].file && strcmp(t->file, g_tok[0].file)) {
        const char *base = strrchr(t->file, '/');
        snprintf(b + k, n - (size_t)k, "%s:%d", base ? base + 1 : t->file, t->line);
    } else snprintf(b + k, n - (size_t)k, "%d", t ? t->line : 0);
}

/* raise condition i here: the last exception status, the statement's
 * name when WITH LOCATION turned it on, then the declarative and fatality */
static void emit_ec_raise(int i)
{
    char nm[64]; snprintf(nm, sizeof nm, "%s", ec_name(i));
    emit_la("r3", lit_label((const unsigned char *)nm, (int)strlen(nm) + 1));
    int loc = g_ecs.loc[i];
    if (g_ec_fidx >= 0) ec_on_file(i, g_ec_fidx, &loc);
    if (loc && g_cur_stmt[0]) emit_la("r4", lit_label((const unsigned char *)g_cur_stmt, (int)strlen(g_cur_stmt) + 1));
    else emit_li("r4", 0);
    if (loc) {
        char loc[256]; ec_location(loc, sizeof loc);
        emit_la("r5", lit_label((const unsigned char *)loc, (int)strlen(loc) + 1));
    } else emit_li("r5", 0);
    if (g_ec_file) emit_la("r6", lit_label((const unsigned char *)g_ec_file, (int)strlen(g_ec_file) + 1));
    else emit_li("r6", 0);
    emit_call("cob_ec_raise");
    emit_ec_dispatch(i);
}

/* A condition the runtime detects: when its checking is on, ask the
 * runtime (fn, with r3 set up by `args`) and raise it if the answer is
 * nonzero (want 1) or zero (want 0).  Nothing is emitted when checking
 * is off: the statement runs as before. */
/* ... noted, and no more: the statement has a phrase for it */
static void emit_ec_raise_note(int i) { g_ec_note++; emit_ec_raise(i); g_ec_note--; }
static void emit_ec_query(const char *name, const char *fn, int want)
{
    if (!ec_on_name(name)) return;
    int Lok = new_label();
    emit_call(fn);
    emit(want ? "\tbeq r1, r0, .L%d" : "\tbne r1, r0, .L%d", Lok);
    emit_ec_raise(ec_find(name, 0));
    emit_label(Lok);
}

/* RAISE EXCEPTION exception-name (2023 14.9.29).  Everything is known here:
 * whether checking is on at this statement, the declarative that applies
 * (the name's own USE, its group's, EC-ALL's), and whether the condition
 * is fatal.  Checking off: the statement does nothing. */
static void parse_raise(void)
{
    int line = cur()->line;
    if (!accept_word("exception")) die_at(line, "RAISE of an exception object is object orientation, not implemented");
    if (cur()->kind != T_WORD) die_at(line, "RAISE EXCEPTION needs an exception-name");
    int i = ec_find(cur()->s, line);
    if (i < 0) die_at(line, "'%s' is not an exception-name", cur()->s);
    if (ec_level(i) != 3) die_at(line, "RAISE needs a level-3 exception-name, not %s", ec_name(i));
    if (g_ecp_handler) die_at(line, "RAISE in a WHEN or FINALLY phrase of an exception-checking PERFORM (2023 14.9.29.3 rule 4)");
    advance();
    if (!g_ecs.on[i]) return;
    emit_ec_raise(i);
}

/* SET formats 1 and 2 (X3.23-1985 6.23; 2023 14.9.39): what an operand is */
enum { SK_OTHER, SK_INDEX, SK_IXD, SK_INT };
static int set_kind(Sym *s)
{
    if (s->is_index) return SK_INDEX;
    if (!s->is_group && s->usage == U_INDEX) return SK_IXD;
    if (is_numeric_sym(s) && s->usage != U_FLOAT && s->usage != U_DFLOAT && s->pi.scale <= 0) return SK_INT;
    return SK_OTHER;
}

/* is SET's sending operand an arithmetic expression, not an operand
 * alone?  (only where one is allowed: 2002 and later, index receivers) */
static int set_at_expr(int never)
{
    if (never) return 0;
    if (!at_operand()) return 1;                /* (, a sign */
    int save = g_tp; Opnd o;
    g_noemit++; parse_operand(&o); int more = at_arith_op(); g_noemit--;
    g_tp = save;
    return more;
}

/* SET's arithmetic-expression-1 or -2 when it is not a whole number on
 * its face: its value, once, into sp+SLOT_A; with EC-BOUND-SUBSCRIPT
 * checked, a value that is not an integer raises it and the receivers
 * are left alone (2023 14.9.39.4 rules 2 and 3) */
static void emit_set_value(Opnd *v, int Lskip)
{
    int was = g_wide, wasf = g_fstmt, chk = ec_on_name("EC-BOUND-SUBSCRIPT");
    if (opnds_wide(v, 1) || g_fstmt || g_qstmt || (v->kind == O_FUNC && v->fwnum)) g_wide = 1;
    emit_push_opnd(v);
    emit_call(chk ? "cob_pop_pos" : "cob_pop_int");
    g_wide = was; g_fstmt = wasf;
    emit("\tstw sp+%d, r1", SLOT_A);
    if (chk) {
        int Lok = new_label();
        emit_call("cob_pos_nonint");
        emit("\tbeq r1, r0, .L%d", Lok);
        emit_ec_raise(ec_find("EC-BOUND-SUBSCRIPT", 0));
        emit_jump(Lskip);
        emit_label(Lok);
    }
}

/* SET condition-name TO TRUE or FALSE: the literal goes in by the VALUE
 * clause's rules (2023 14.9.39.4 rules 6-7), not MOVE's.  They differ
 * for an edited item given an alphanumeric literal: VALUE places the
 * characters as written (13.18.63.3 rules 4 and 7-8), MOVE would edit
 * them -- and then the condition was false after SET ... TO TRUE */
static void set_cond_move(Opnd *v, Ref *p)
{
    Sym *x = p->sym;
    int alnum = v->kind == O_STR || v->kind == O_ALL ||
                (v->kind == O_FIG && v->tok && strncmp(v->tok->s, "zero", 4));
    if (alnum && !x->is_group && !p->rm &&
        (x->pi.category == PIC_NUMERIC_EDITED || x->pi.category == PIC_ALPHANUMERIC_EDITED)) {
        p->rm = 1; p->rm_start = 1; p->rm_len = x->size;
    }
    int just = x->just, desc = x->desc_id;
    if (just) { x->just = 0; x->desc_id = -1; }        /* a VALUE is not affected by JUSTIFIED (13.18.63.4) */
    emit_move(v, p);
    if (just) { x->just = just; x->desc_id = desc; }
}

static void env_text_args(Opnd *o, const char *what);
/* SET screen-name-1 ATTRIBUTE {BELL | BLINK | HIGHLIGHT | LOWLIGHT |
 * REVERSE-VIDEO | UNDERLINE} {ON | OFF} ... (2023 14.9.39 format 6; rules
 * 15-16): the bits of every slot of the screen or group changed in place
 * (the slot table is writable), so the next DISPLAY or ACCEPT paints
 * them so */
static void parse_set_attribute(Screen *sc, int first, int count, int line)
{
    expect_word("attribute");
    unsigned seen = 0; int hl = 0, any = 0;
    while (cur()->kind == T_WORD && !is_verb(cur()->s)) {
        static const struct { const char *w; int flags, rsv; } at[] = {
            { "bell", 0, COB_SR_BELL }, { "beep", 0, COB_SR_BELL }, { "blink", 0, COB_SR_BLINK }, { "highlight", COB_SF_HIGHLIGHT, 0 },
            { "lowlight", COB_SF_LOWLIGHT, 0 }, { "reverse-video", COB_SF_REVERSE, 0 }, { "underline", COB_SF_UNDERLINE, 0 }, { NULL, 0, 0 } };
        int k = -1;
        for (int i = 0; at[i].w; i++) if (at_word(at[i].w)) k = i;
        if (k < 0) break;
        Tok *t = cur(); advance();
        unsigned bit = (unsigned)(at[k].flags | (at[k].rsv << 8));
        if (seen & bit) die_at(t->line, "SET ATTRIBUTE: %s twice (2023 14.9.39.3 rule 15)", tok_orig(t));
        seen |= bit;
        if (at[k].flags & (COB_SF_HIGHLIGHT | COB_SF_LOWLIGHT)) { if (hl) die_at(t->line, "SET ATTRIBUTE: HIGHLIGHT and LOWLIGHT in one statement (2023 14.9.39.3 rule 16)"); hl = 1; }
        int on;
        if (accept_word("on")) on = 1; else if (accept_word("off")) on = 0; else die_at(cur()->line, "SET ATTRIBUTE %s needs ON or OFF (2023 14.9.39 format 6)", tok_orig(t));
        char rec[48]; snprintf(rec, sizeof rec, ".Lscrf%d_%d", sc->unit, (int)(sc - g_screens));
        for (int i = first; i < first + count && i < sc->nf; i++) {
            if (at[k].flags) {
                emit_la_off("r2", rec, i * SCRF_SIZE + 1); emit("\tldbu r1, r2+0");
                if (on) emit("\tori r1, r1, %d", at[k].flags); else emit("\tandi r1, r1, %d", 255 & ~at[k].flags);
                emit("\tstb r2+0, r1");
            } else {
                emit_la_off("r2", rec, i * SCRF_SIZE + 30); emit("\tldhu r1, r2+0");
                if (on) emit("\tori r1, r1, %d", at[k].rsv); else emit("\tandi r1, r1, %d", 0xFFFF & ~at[k].rsv);
                emit("\tsth r2+0, r1");
            }
        }
        any = 1;
    }
    if (!any) die_at(line, "SET ATTRIBUTE names BELL, BLINK, HIGHLIGHT, LOWLIGHT, REVERSE-VIDEO or UNDERLINE (2023 14.9.39 format 6)");
}
static Sym *g_search_dyn[16]; static int g_nsearch_dyn;   /* the dynamic tables whose SEARCH is being parsed (EC-FLOW-SEARCH, decided here) */
static void parse_set(void)
{
    Ref rs[MAXOPS]; int nr = 0;
    if (at_word("size") && is_word(peek(1), "of") && !sym_lookup_quiet("size")) {
        /* format 16 (2023 14.9.39): SET SIZE OF dynamic-length-item TO integer |
         * expression -- its length (rules 33-34, 37-39): characters added are
         * spaces; a negative value is length 0 and EC-STORAGE-NOT-AVAIL, one
         * past the maximum is the maximum and the condition */
        int line = cur()->line;
        if (g_std < 2014) die_at(line, "SET SIZE OF is COBOL 2014 (2023 14.9.39 format 16); compile with -std=2014");
        advance(); advance();
        Ref r; parse_ref(&r); no_constrec_recv(&r, "SET SIZE OF");
        if (!r.sym->dynl || r.user_rm) die_at(r.line, "SET SIZE OF '%s': a dynamic-length elementary item, whole (2023 14.9.39.3 rule 33)", r.sym->name);
        expect_word("to");
        Ref slot = r; slot.rm = 0; slot.rm_dynl = 0; slot.rm_start = 0; slot.rm_len = 0;
        if (cur()->kind == T_NUM && peek(1)->kind != T_OP) {
            Tok *v = cur();
            if (strpbrk(v->s, ".,") || v->s[0] == '-') die_at(v->line, "SET SIZE OF %s: integer-2 is a nonnegative integer (2023 14.9.39.3 rule 34)", r.sym->name);
            long n = atol(v->s); advance();
            long lim = r.sym->dynl_limit ? r.sym->dynl_limit : COB_DYNL_MAX;
            if (n > lim) die_at(v->line, "SET SIZE OF %s TO %ld: above its maximum size %ld (2023 14.9.39.3 rule 34)", r.sym->name, n, lim);
            emit_li("r5", n);
        } else {
            Expr *e = parse_expr();
            emit_expr(e); emit_call("cob_pop_int"); emit("\tadd r5, r1, r0");
        }
        emit("\tstw sp+%d, r5", SLOT_A);
        emit_ref_addr(&slot, "r3");
        char dl[32]; snprintf(dl, sizeof dl, ".Ldynl%d_%d", g_unit, r.sym->dynl_id);
        emit_la("r4", dl); emit("\tldw r5, sp+%d", SLOT_A);
        emit_call("cob_dynl_size");
        if (ec_on_name("EC-STORAGE-NOT-AVAIL")) {
            int Lok = new_label();
            emit("\tbeq r1, r0, .L%d", Lok);
            emit_ec_raise(ec_find("EC-STORAGE-NOT-AVAIL", 0));
            emit_label(Lok);
        }
        return;
    }
    if (cur()->kind == T_WORD && sym_lookup_quiet(cur()->s) && sym_lookup_quiet(cur()->s)->cap_of >= 0) {
        /* format 14 (2023 14.9.39): SET capacity-name TO | UP BY | DOWN BY
         * integer or expression -- the dynamic-capacity table's capacity
         * (rules 29-31; 8.5.1.9.4): clamped to its minimum, EC-BOUND-SET
         * past its expected capacity, EC-BOUND-TABLE-LIMIT past the
         * implementor's (unchanged), a negative value EC-BOUND-SUBSCRIPT */
        g_set_capacity = 1;
        Ref r; parse_ref(&r); no_constrec_recv(&r, "SET");
        g_set_capacity = 0;
        Sym *tbl = &g_sym[r.sym->cap_of];
        for (int k = 0; k < g_nsearch_dyn; k++)
            if (g_search_dyn[k] == tbl) die_at(r.line, "SET %s inside a SEARCH of its table '%s': the capacity is not changed during a SEARCH of the table (2023 14.9.39.4 rule 31, EC-FLOW-SEARCH)", r.sym->name, tbl->name);
        int mode = accept_word("to") ? 0 : accept_word("up") ? 1 : accept_word("down") ? 2 : -1;
        if (mode < 0) die_at(cur()->line, "SET %s: expected TO, UP BY or DOWN BY (2023 14.9.39 format 14)", r.sym->name);
        if (mode) expect_word("by");
        if (cur()->kind == T_NUM && peek(1)->kind != T_OP) {
            Tok *v = cur();
            if (strpbrk(v->s, ".,") || v->s[0] == '-') die_at(v->line, "SET %s: integer-1 is a nonnegative integer (2023 14.9.39.3 rule 30)", r.sym->name);
            long n = atol(v->s); advance();
            if (mode == 0 && (n < tbl->dyn_min || (tbl->dyn_to && n > tbl->dyn_to)))
                die_at(v->line, "SET %s TO %ld: not less than the table's minimum %d%s%d (2023 14.9.39.3 rule 30)", r.sym->name, n, tbl->dyn_min,
                       tbl->dyn_to ? " and not greater than its expected capacity " : "", tbl->dyn_to ? tbl->dyn_to : 0);
            emit_li("r6", n);
        } else {
            Expr *e = parse_expr();
            emit_expr(e); emit_call("cob_pop_int"); emit("\tadd r6, r1, r0");
        }
        emit_item_addr("r3", tbl, tbl->offset);
        char dl[32]; snprintf(dl, sizeof dl, ".Ldyn%d_%d", g_unit, tbl->dyn_id);
        emit_la("r4", dl); emit_li("r5", mode);
        emit_call("cob_dyn_set");
        int c1 = ec_on_name("EC-BOUND-SUBSCRIPT"), c3 = ec_on_name("EC-BOUND-TABLE-LIMIT"), c5 = ec_on_name("EC-BOUND-SET");
        if (c1 || c3 || c5) {
            int Lok = new_label();
            if (c1) { int Ln = new_label(); emit_li("r2", COB_DYN_SUBSCRIPT); emit("\tbne r1, r2, .L%d", Ln); emit_ec_raise(ec_find("EC-BOUND-SUBSCRIPT", 0)); emit_jump(Lok); emit_label(Ln); }
            if (c3) { int Ln = new_label(); emit_li("r2", COB_DYN_LIMIT); emit("\tbne r1, r2, .L%d", Ln); emit_ec_raise(ec_find("EC-BOUND-TABLE-LIMIT", 0)); emit_jump(Lok); emit_label(Ln); }
            if (c5) { int Ln = new_label(); emit_li("r2", COB_DYN_SET); emit("\tbne r1, r2, .L%d", Ln); emit_ec_raise(ec_find("EC-BOUND-SET", 0)); emit_label(Ln); }
            emit_label(Lok);
        }
        return;
    }
    if (cur()->kind == T_WORD && is_word(peek(1), "attribute") && !sym_lookup_quiet(cur()->s)) {
        char lab[40]; int first, count; int line = cur()->line;
        Screen *sc = screen_ref(cur()->s, lab, sizeof lab, &first, &count);
        if (!sc) die_at(line, "SET %s ATTRIBUTE: '%s' is not a screen-name (2023 14.9.39 format 6)", cur()->s, cur()->s);
        advance();
        parse_set_attribute(sc, first, count, line);
        return;
    }
    if (at_word("content") && is_word(peek(1), "of") && !sym_lookup_quiet("content")) {
        /* format 15 (2023 14.9.39): SET CONTENT OF item ... TO FARTHEST-FROM-ZERO
         * | NEAREST-TO-ZERO [IN-ARITHMETIC-RANGE] [SIGN NEGATIVE|POSITIVE] |
         * FLOAT-INFINITY | FLOAT-NOT-A-NUMBER | FLOAT-NOT-A-NUMBER-SIGNALING
         * [SIGN ...]: the item's extreme or special values (cob_set_content) */
        int line = cur()->line;
        if (g_std < 2014) die_at(line, "SET CONTENT OF is COBOL 2014 (2023 14.9.39 format 15); compile with -std=2014");
        advance(); advance();
        while (cur()->kind == T_WORD && !at_word("to")) {
            if (nr == MAXOPS) die_at(cur()->line, "too many SET receivers");
            parse_ref(&rs[nr]); check_receiver(&rs[nr]); nr++;
        }
        if (!nr) die_at(line, "SET CONTENT OF names at least one item");
        expect_word("to");
        Tok *t = cur();
        int what = at_word("farthest-from-zero") ? 1 : at_word("nearest-to-zero") ? 2 : at_word("float-infinity") ? 3 :
                   at_word("float-not-a-number") ? 4 : at_word("float-not-a-number-signaling") ? 5 : 0;
        if (!what) die_at(t->line, "SET CONTENT OF ... TO: expected FARTHEST-FROM-ZERO, NEAREST-TO-ZERO, FLOAT-INFINITY, FLOAT-NOT-A-NUMBER or FLOAT-NOT-A-NUMBER-SIGNALING, found %s", tok_desc(t));
        advance();
        int inrange = 0, sign = 0;
        if (what <= 2 && accept_word("in-arithmetic-range")) inrange = 1;    /* changes nothing here: NATIVE's range holds every item's extreme (docs/usage.md) */
        (void)inrange;
        if (accept_word("sign")) { if (accept_word("negative")) sign = -1; else if (accept_word("positive")) sign = 1; else die_at(cur()->line, "SET CONTENT OF ... SIGN: NEGATIVE or POSITIVE"); }
        for (int i = 0; i < nr; i++) {
            Sym *s = rs[i].sym;
            if (s->is_group || !is_numeric_sym(s) || rs[i].rm) die_at(rs[i].line, "SET CONTENT OF '%s': a numeric data item (2023 14.9.39.3 rule 31)", s->name);
            if (what >= 3 && s->usage != U_FLOAT && s->usage != U_DFLOAT)
                die_at(rs[i].line, "SET CONTENT OF '%s' TO %s: a floating-point item (2023 14.9.39.3 rule 32)", s->name, tok_orig(t));
            /* rule 31: a signed item whose positive and negative extremes differ in magnitude -- two's complement -- names the SIGN */
            if (what == 1 && !sign && s->pi.is_signed && (s->usage == U_COMP5 || usage_is_native(s->usage)))
                die_at(rs[i].line, "SET CONTENT OF '%s' TO FARTHEST-FROM-ZERO: a two's-complement item's extremes differ in magnitude, so the SIGN phrase is required (2023 14.9.39.3 rule 31a)", s->name);
            emit_ref_addr(&rs[i], "r3"); emit_desc_addr("r4", sym_desc(s));
            emit_li("r5", what); emit_li("r6", sign);
            emit_call("cob_set_content");
        }
        return;
    }
    if (at_word("locale") && !sym_lookup_quiet("locale")) {
        /* format 11 (2023 14.9.39, rules 21-27): SET LOCALE category | USER-DEFAULT TO
         * locale-name | pointer-item (a saved locale, format 12's) | USER-DEFAULT |
         * SYSTEM-DEFAULT (docs/plans/locale.md).  The runtime's cob_loc_set takes the
         * category (-1 LC_ALL) and the locale's index, -2 the user default, -3 the
         * system default (POSIX); its result says a user default stood in for a
         * locale the environment named and the table lacks: EC-LOCALE-MISSING */
        int line = cur()->line;
        if (g_std < 2002) die_at(line, "SET LOCALE is COBOL 2002 (2023 14.9.39 format 11); compile with -std=2002");
        advance();
        static const char *const cats[] = { "lc_collate", "lc_ctype", "lc_messages", "lc_monetary", "lc_numeric", "lc_time" };
        int cat = -9, ud = 0;
        if (accept_word("lc_all")) cat = -1;
        else if (accept_word("user-default")) ud = 1;
        else for (int c = 0; c < 6; c++) if (accept_word(cats[c])) { cat = c; break; }
        if (cat == -9 && !ud) die_at(cur()->line, "SET LOCALE: expected LC_ALL, LC_COLLATE, LC_CTYPE, LC_MESSAGES, LC_MONETARY, LC_NUMERIC, LC_TIME or USER-DEFAULT (2023 14.9.39 format 11)");
        expect_word("to");
        if (accept_word("user-default")) {
            if (ud) die_at(line, "SET LOCALE USER-DEFAULT TO USER-DEFAULT: the TO phrase names a locale-name or a saved locale (2023 14.9.39.3 rule 25)");
            emit_li("r3", cat); emit_li("r4", -2); emit_call("cob_loc_set");
            if (ec_on_name("EC-LOCALE-MISSING")) {
                int Lok = new_label();
                emit("\tbeq r1, r0, .L%d", Lok);
                emit_ec_raise(ec_find("EC-LOCALE-MISSING", 0));
                emit_label(Lok);
            }
            return;
        }
        if (accept_word("system-default")) {
            if (ud) { emit_li("r3", -3); emit_call("cob_loc_set_user_default"); }
            else { emit_li("r3", cat); emit_li("r4", -3); emit_call("cob_loc_set"); }
            return;
        }
        if (cur()->kind == T_WORD && locale_find(cur()->s) >= 0 && !sym_lookup_quiet(cur()->s)) {
            int li = g_locale[locale_find(cur()->s)].idx; advance();
            if (ud) { emit_li("r3", li); emit_call("cob_loc_set_user_default"); }
            else { emit_li("r3", cat); emit_li("r4", li); emit_call("cob_loc_set"); }
            return;
        }
        /* identifier-10: a data-pointer holding a saved locale (rules 21, 27) */
        if (!at_operand()) die_at(cur()->line, "SET LOCALE ... TO: expected a locale-name, USER-DEFAULT, SYSTEM-DEFAULT or a data-pointer item (2023 14.9.39 format 11)");
        Ref r; parse_ref(&r);
        if (r.sym->is_group || r.sym->usage != U_POINTER || r.sym->uvar == UV_PPTR || r.sym->uvar == UV_FPTR)
            die_at(r.line, "SET LOCALE ... TO '%s': a locale-name, USER-DEFAULT, SYSTEM-DEFAULT, or a data-pointer item holding a saved locale (2023 14.9.39.3 rules 26-27)", r.sym->name);
        emit_ref_addr(&r, "r4"); emit("\tldw r4, r4+0");
        if (ud) { emit("\tadd r3, r4, r0"); emit_call("cob_loc_user_default_from"); }
        else { emit_li("r3", cat); emit_call("cob_loc_restore"); }
        if (ec_on_name("EC-LOCALE-INVALID-PTR")) {
            int Lok = new_label();
            emit("\tbeq r1, r0, .L%d", Lok);
            emit_ec_raise(ec_find("EC-LOCALE-INVALID-PTR", 0));
            emit_label(Lok);
        }
        return;
    }
    if (at_word("environment") && !sym_lookup_quiet("environment")) {
        /* SET ENVIRONMENT name TO value (GnuCOBOL's own; BP-G1, taken only
         * under -dialect=gnucobol): a variable the run unit's later
         * ACCEPT ... FROM ENVIRONMENT reads */
        int line = cur()->line;
        bp(BP_G1_SET_ENVIRONMENT, line);
        advance();
        Opnd no; parse_operand(&no);
        env_text_args(&no, "SET ENVIRONMENT");
        emit("\tstw sp+%d, r3", SLOT_A); emit("\tstw sp+%d, r4", SLOT_B);
        expect_word("to");
        Opnd vo; parse_operand(&vo);
        env_text_args(&vo, "SET ENVIRONMENT ... TO");
        emit("\tadd r5, r3, r0"); emit("\tadd r6, r4, r0");
        emit("\tldw r3, sp+%d", SLOT_A); emit("\tldw r4, sp+%d", SLOT_B);
        emit_call("cob_env_set_named");
        return;
    }
    if (g_std >= 2002 && at_word("last") && is_word(peek(1), "exception")) {
        /* SET LAST EXCEPTION TO OFF (2023 14.9.39): no exception condition exists */
        advance(); advance(); expect_word("to"); expect_word("off");
        emit_call("cob_ec_clear");
        return;
    }
    if (cur()->kind == T_WORD && switch_find(cur()->s) && switch_find(cur()->s)->on < 0) {
        /* SET {mnemonic-name ... TO ON | OFF}... (NC174A: SET SW-1 TO ON SW-2 TO OFF) */
        while (cur()->kind == T_WORD && switch_find(cur()->s) && switch_find(cur()->s)->on < 0) {
            int sws[8], ns = 0;
            while (cur()->kind == T_WORD && switch_find(cur()->s) && switch_find(cur()->s)->on < 0) {
                if (ns < 8) sws[ns++] = switch_find(cur()->s)->sw;
                advance();
            }
            expect_word("to");
            int v = 0;
            if (accept_word("on")) v = 1; else if (accept_word("off")) v = 0;
            else die_at(cur()->line, "SET switch: expected ON or OFF");
            emit_la("r3", "cob_switches"); emit_li("r1", v);
            for (int i = 0; i < ns; i++) emit("\tstw r3+%d, r1", 4 * (sws[i] - 1));
        }
        return;
    }
    int raddr[MAXOPS], nptr = 0;
    while (at_operand()) {
        if (nr >= MAXOPS) die_at(cur()->line, "too many items in SET");
        raddr[nr] = 0;
        if (at_word("address") && is_word(peek(1), "of") && !sym_lookup_quiet("address")) {
            /* SET ADDRESS OF data-name (format 7): a based entry's implicit
             * pointer (2023 14.9.39.3 rule 18); a LINKAGE record's cell
             * likewise, as IBM and GnuCOBOL allow */
            int line = cur()->line;
            if (g_std < 2002) die_at(line, "ADDRESS OF is COBOL 2002; compile with -std=2002");
            advance(); advance();
            g_noemit++; parse_ref(&rs[nr]); g_noemit--;
            Sym *x = rs[nr].sym;
            if (rs[nr].nsub || rs[nr].rm || x->parent >= 0 || !(x->is_based || x->is_linkage))
                die_at(line, "SET ADDRESS OF '%s': it is a BASED entry, or a LINKAGE record at level 01 or 77 (2023 14.9.39.3 rule 18)", x->name);
            raddr[nr] = 1;
        } else { g_noemit++; parse_ref(&rs[nr]); g_noemit--; }   /* a receiver: identified immediately before it is changed (2023 14.9.39.4), its calls then (recv_calls) */
        check_receiver(&rs[nr]);
        if (raddr[nr] || (!rs[nr].sym->is_group && rs[nr].sym->usage == U_POINTER)) nptr++;
        nr++;
        if (at_word("attribute"))
            die_at(cur()->line, "SET ... ATTRIBUTE (a screen item's attributes, 2023 14.9.39 format 6) is not implemented");
    }
    if (!nr) die_at(cur()->line, "SET needs an item");
    if (at_word("to") && is_word(peek(1), "entry"))
        die_at(cur()->line, "SET ... TO ENTRY is IBM's; the standard's program-pointer value is ADDRESS OF PROGRAM (2023 8.4.3.13, 14.9.39 format 9)");
    if (nptr && nptr != nr) die_at(rs[0].line, "SET: pointer receivers are not mixed with others");
    if (nptr && accept_word("to")) {
        /* formats 7 and 9: the value once, then each receiver in order;
         * the receivers of one category, the value of it or NULL (rules
         * 17, 21); a restricted program-pointer takes NULL or a value
         * restricted to the same prototype (rule 22) */
        int cat = raddr[0] ? 1 : rs[0].sym->uvar == UV_PPTR ? 2 : rs[0].sym->uvar == UV_FPTR ? 3 : 1;
        for (int i = 1; i < nr; i++) {
            int c = raddr[i] ? 1 : rs[i].sym->uvar == UV_PPTR ? 2 : rs[i].sym->uvar == UV_FPTR ? 3 : 1;
            if (c != cat) die_at(rs[i].line, "SET: '%s' is a %s among %s receivers (2023 14.9.39.3 rules 17, 21)", rs[i].sym->name, ptr_cat_name(c), ptr_cat_name(cat));
        }
        if (at_word("locale") && !sym_lookup_quiet("locale")) {
            /* format 12 (save-locale; 2023 14.9.39 rules 26-28): SET pointer TO LOCALE
             * LC_ALL | USER-DEFAULT -- the current locale, or the user default, saved
             * where a later format 11 can take it from */
            int line = cur()->line;
            if (g_std < 2002) die_at(line, "SET ... TO LOCALE is COBOL 2002 (2023 14.9.39 format 12); compile with -std=2002");
            advance();
            int ud = accept_word("user-default") ? 1 : accept_word("lc_all") ? 0 : -1;
            if (ud < 0) die_at(cur()->line, "SET ... TO LOCALE: expected LC_ALL or USER-DEFAULT (2023 14.9.39 format 12)");
            if (cat != 1 || raddr[0]) die_at(line, "SET ... TO LOCALE: the receiver is a data-pointer item (2023 14.9.39.3 rule 28)");
            emit_li("r3", ud); emit_call("cob_loc_save");
            emit("\tstw sp+%d, r1", SLOT_A);
            for (int i = 0; i < nr; i++) {
                recv_calls(&rs[i]);
                emit_ref_addr(&rs[i], "r3");
                emit("\tldw r1, sp+%d", SLOT_A);
                emit("\tstw r3+0, r1");
            }
            return;
        }
        Opnd v; parse_operand(&v);
        int vc = opnd_ptr_cat(&v);
        if (!vc)
            die_at(v.line, cat == 1 ? "SET of a data pointer takes ADDRESS OF, a pointer item or NULL (2023 14.9.39.3 rule 17)" :
                           cat == 3 ? "SET of a function-pointer takes ADDRESS OF FUNCTION, a function-pointer item or NULL (2023 14.9.39.3 rule 20)" :
                           "SET of a program-pointer takes ADDRESS OF PROGRAM, a program-pointer item or NULL (2023 14.9.39.3 rule 21)");
        if (vc > 0 && vc != cat)
            die_at(v.line, "SET: a %s value for a %s receiver (2023 14.9.39.3 rules 17, 20, 21)", ptr_cat_name(vc), ptr_cat_name(cat));
        if (vc > 0 && cat == 2)
            for (int i = 0; i < nr; i++)
                if (rs[i].sym->ptr_proto[0] && strcmp(rs[i].sym->ptr_proto, opnd_ptr_proto(&v)))
                    die_at(v.line, "SET '%s': restricted to the prototype %s, it takes NULL or a program-pointer value restricted to the same (2023 14.9.39.3 rule 22)",
                           rs[i].sym->name, rs[i].sym->ptr_proto);
        if (vc > 0 && cat == 3)
            /* format 8: the two prototypes have the same signature (rule
             * 20) -- the same prototype here; an ADDRESS OF FUNCTION
             * identifier carries none and is taken, the name being the
             * program's business at run time */
            for (int i = 0; i < nr; i++)
                if (opnd_ptr_proto(&v)[0] && !fnsig_same(rs[i].sym->ptr_proto, opnd_ptr_proto(&v)))
                    die_at(v.line, "SET '%s': a function-pointer TO %s takes NULL or a function-pointer value whose prototype has the same signature; %s's differs (2023 14.9.39.3 rule 20)",
                           rs[i].sym->name, rs[i].sym->ptr_proto, opnd_ptr_proto(&v));
        emit_ptr_value(&v, "r1");
        emit("\tstw sp+%d, r1", SLOT_A);
        for (int i = 0; i < nr; i++) {
            recv_calls(&rs[i]);
            if (raddr[i]) emit_la("r3", g_sym[rs[i].sym->record].label);
            else emit_ref_addr(&rs[i], "r3");
            emit("\tldw r1, sp+%d", SLOT_A);
            emit("\tstw r3+0, r1");
        }
        return;
    }
    if (nptr) {
        /* format 10: SET pointer UP|DOWN BY n, in bytes */
        int down = 0;
        if (accept_word("up")) down = 0; else if (accept_word("down")) down = 1;
        else die_at(cur()->line, "expected TO, UP BY or DOWN BY in SET");
        expect_word("by");
        Opnd v; parse_operand(&v); check_numeric_opnd(&v);
        emit_incompat(&v);
        for (int i = 0; i < nr; i++) {
            if (raddr[i]) die_at(rs[i].line, "SET ADDRESS OF ... UP or DOWN: set a pointer item instead (2023 14.9.39 format 10)");
            recv_calls(&rs[i]);
            emit_push(&v); emit_call("cob_pop_int");
            emit("\tstw sp+%d, r1", SLOT_A);
            emit_ref_addr(&rs[i], "r3");
            emit("\tldw r2, r3+0");
            if (ec_on_name("EC-DATA-PTR-NULL")) {
                int Lok = new_label();
                emit("\tbne r2, r0, .L%d", Lok);
                emit_ec_raise(ec_find("EC-DATA-PTR-NULL", 0));
                emit_label(Lok);
                emit_ref_addr(&rs[i], "r3");
                emit("\tldw r2, r3+0");
            }
            emit("\tldw r1, sp+%d", SLOT_A);
            emit("\t%s r2, r2, r1", down ? "sub" : "add");
            emit("\tstw r3+0, r2");
        }
        return;
    }
    if (accept_word("to")) {
        if (accept_word("true")) {
            for (int i = 0; i < nr; i++) {
                Sym *c = rs[i].sym;
                if (!c->is_cond) die_at(rs[i].line, "'%s' is not a condition-name", c->name);
                Opnd v = lit_opnd(c->cv_lo[0]);
                if (c->cv_all & 1u) v.kind = O_ALL;
                recv_calls(&rs[i]);
                Ref p = rs[i]; p.sym = &g_sym[c->parent]; ref_resolve_bits(&p);
                set_cond_move(&v, &p);
            }
            return;
        }
        if (accept_word("false")) {
            if (g_std < 2002) die_at(cur()->line, "SET ... TO FALSE is COBOL 2002; compile with -std=2002");
            /* the conditional variable takes the FALSE phrase's literal
             * (2023 14.9.39.4 rule 7) */
            for (int i = 0; i < nr; i++) {
                Sym *c = rs[i].sym;
                if (!c->is_cond) die_at(rs[i].line, "'%s' is not a condition-name", c->name);
                if (!c->cv_false) die_at(rs[i].line, "SET '%s' TO FALSE: its VALUE clause has no FALSE phrase (2023 14.9.39.3 rule 7)", c->name);
                Opnd v = lit_opnd(c->cv_false);
                recv_calls(&rs[i]);
                Ref p = rs[i]; p.sym = &g_sym[c->parent]; ref_resolve_bits(&p);
                set_cond_move(&v, &p);
            }
            return;
        }
        /* format 1: which sending operand each receiver takes (X3.23-1985
         * SET general rule 5's table; 2023 14.9.39.3 rules 1-4) */
        int e85 = g_std < 2002, allix = 1;
        for (int i = 0; i < nr; i++) {
            int k = set_kind(rs[i].sym);
            if (k == SK_OTHER)
                die_at(rs[i].line, "SET '%s' TO: the receiver is an index-name, an index data item or an integer item (%s)", rs[i].sym->name,
                       e85 ? "X3.23-1985 SET syntax rule 2" : "2023 14.9.39.3 rule 1");
            if (k != SK_INDEX) allix = 0;
        }
        Opnd v;
        if (set_at_expr(e85 || !allix)) v = expr_opnd();
        else parse_operand(&v);
        if (at_arith_op())
            die_at(v.line, "SET ... TO an arithmetic expression: %s", e85 ? "that is COBOL 2002; compile with -std=2002" :
                   "every receiver is an index-name (2023 14.9.39.3 rules 3-4)");
        int sk = v.kind == O_REF && !v.ref.rm ? set_kind(v.ref.sym) : SK_OTHER;
        int whole = sk == SK_INT || (v.kind == O_NUM && v.num.scale == 0);
        for (int i = 0; i < nr; i++) {
            int k = set_kind(rs[i].sym);
            if (k == SK_INT && sk != SK_INDEX)
                die_at(rs[i].line, "SET '%s' TO: an integer item is set only from an index-name (%s)", rs[i].sym->name,
                       e85 ? "X3.23-1985 SET general rule 3c" : "2023 14.9.39.3 rule 4");
            if (k == SK_IXD && sk != SK_INDEX && sk != SK_IXD)
                die_at(rs[i].line, "SET '%s' TO: an index data item is set only from an index-name or an index data item (%s)", rs[i].sym->name,
                       e85 ? "X3.23-1985 SET general rule 3b" : "2023 14.9.39.3 rules 2-3");
            if (k == SK_INDEX && e85 && v.kind == O_NUM && (v.num.neg || strspn(v.num.digits, "0") == (size_t)v.num.ndigits))
                die_at(v.line, "SET '%s' TO: the integer is positive (X3.23-1985 SET syntax rule 4)", rs[i].sym->name);
            if (k == SK_INDEX && sk != SK_INDEX && sk != SK_IXD && !whole) {
                if (e85)
                    die_at(v.line, "SET '%s' TO: an index-name is set from an index-name, an index data item, an integer item or an integer (X3.23-1985 SET syntax rules 2 and 4)", rs[i].sym->name);
                check_numeric_opnd(&v);         /* arithmetic-expression-1 (2023 14.9.39 format 1) */
            }
        }
        if (v.kind != O_EXPR) emit_incompat(&v);
        if (allix && sk != SK_INDEX && sk != SK_IXD && !whole) {
            /* arithmetic-expression-1: its value once, then each index
             * (2023 14.9.39.4 rule 2) */
            int Lskip = new_label();
            emit_set_value(&v, Lskip);
            for (int i = 0; i < nr; i++) {
                recv_calls(&rs[i]);
                emit_ref_addr(&rs[i], "r3");
                emit("\tldw r1, sp+%d", SLOT_A);
                emit("\tstw r3+0, r1");
            }
            emit_label(Lskip);
            return;
        }
        if (nr > 1 && move_needs_temp(&v, rs, nr) == 1) sender_snapshot(&v);    /* read once: SET I J TO N (I) (14.9.39.4 rule 2) */
        for (int i = 0; i < nr; i++) { recv_calls(&rs[i]); emit_move(&v, &rs[i]); }
        return;
    }
    int down = 0;
    if (accept_word("up")) down = 0; else if (accept_word("down")) down = 1;
    else die_at(cur()->line, "expected TO, UP BY or DOWN BY in SET");
    expect_word("by");
    int e85 = g_std < 2002;
    for (int i = 0; i < nr; i++)
        if (set_kind(rs[i].sym) != SK_INDEX)
            die_at(rs[i].line, "SET '%s' UP BY or DOWN BY: the receiver is an index-name (%s)", rs[i].sym->name,
                   e85 ? "X3.23-1985 SET format 2" : "2023 14.9.39 format 2");
    Opnd v;
    if (set_at_expr(e85)) v = expr_opnd();
    else parse_operand(&v);
    if (at_arith_op()) die_at(v.line, "SET ... UP BY or DOWN BY an arithmetic expression is COBOL 2002; compile with -std=2002");
    check_numeric_opnd(&v);
    int whole = (v.kind == O_REF && !v.ref.rm && set_kind(v.ref.sym) == SK_INT) || (v.kind == O_NUM && v.num.scale == 0);
    if (!whole && e85)
        die_at(v.line, "SET ... UP BY or DOWN BY: an integer item or an integer (X3.23-1985 SET syntax rule 3)");
    if (!whole) {
        /* arithmetic-expression-2: its value once, then each index
         * (2023 14.9.39.4 rules 3-4) */
        int Lskip = new_label();
        emit_set_value(&v, Lskip);
        for (int i = 0; i < nr; i++) {
            recv_calls(&rs[i]);
            emit_ref_addr(&rs[i], "r3");
            emit("\tldw r2, r3+0");
            emit("\tldw r1, sp+%d", SLOT_A);
            emit("\t%s r2, r2, r1", down ? "sub" : "add");
            emit("\tstw r3+0, r2");
        }
        emit_label(Lskip);
        return;
    }
    emit_incompat(&v); emit_incompat_refs(rs, nr);      /* the receivers are summed too */
    if (nr > 1 && move_needs_temp(&v, rs, nr) == 1) sender_snapshot(&v);        /* rule 3, as above */
    for (int i = 0; i < nr; i++) {
        recv_calls(&rs[i]);
        Opnd ops[1] = { v };
        int hot = opnd_hot_int(&v) && ref_hot_store(&rs[i], down, ops_all_nonneg(ops, 1));
        int rd[1] = { 0 };
        if (hot) emit_hot_sum(ops, 1); else emit_push(&v);
        emit_store_receivers(&rs[i], rd, 1, hot, 0, down, 0, ops_sum_mag(ops, 1), ops_all_nonneg(ops, 1));
    }
}
