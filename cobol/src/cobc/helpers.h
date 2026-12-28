/* s32-cobc: small emission helpers.  A part of one translation unit, included by
 * s32-cobc.c in order; not a header to include anywhere else. */

/* ---- small emission helpers ------------------------------------------- */

static void emit_rw_ldw(Report *r, int off, const char *reg)
{
    emit_report_addr("r1", r);
    emit("\tldw %s, r1+%d", reg, off);
}

static void emit_rw_stw_imm(Report *r, int off, int v)
{
    emit_report_addr("r1", r);
    emit_li("r2", v);
    emit("\tstw r1+%d, r2", off);
}

static void emit_rw_move_sym(int from, int to)
{
    emit_item_addr("r3", &g_sym[from], g_sym[from].offset);
    emit_desc_addr("r4", sym_desc(&g_sym[from]));
    emit_item_addr("r5", &g_sym[to], g_sym[to].offset);
    emit_desc_addr("r6", sym_desc(&g_sym[to]));
    emit_call("cob_move");
}

/* counter += source (both plain items): through the numeric stack */
static void emit_rw_add_into(int src, int ctr)
{
    emit_item_addr("r3", &g_sym[src], g_sym[src].offset);
    emit_desc_addr("r4", sym_desc(&g_sym[src]));
    emit_call("cob_push");
    emit_item_addr("r3", &g_sym[ctr], g_sym[ctr].offset);
    emit_desc_addr("r4", sym_desc(&g_sym[ctr]));
    emit_li("r5", 0);
    emit_call("cob_top_addto");
    emit_call("cob_drop");
}

static void emit_rw_zero(int ctr)
{
    emit_li("r3", 0); emit_li("r4", 0); emit_li("r5", 0);
    emit_call("cob_push_lit");
    emit_item_addr("r3", &g_sym[ctr], g_sym[ctr].offset);
    emit_desc_addr("r4", sym_desc(&g_sym[ctr]));
    emit_li("r5", 0);
    emit_call("cob_top_store");
    emit_call("cob_drop");
}

/* a SUM entry under a PRESENT WHEN, its own, its line's or its group's:
 * whether it is there, in its word of the report block.  Absent, it is as
 * if it had not been written, and its counter is not reset (2023 13.18.41.4
 * rules 2b and 3g): so neither is it added to another, or what it goes on
 * holding would be added twice.  (A condition on a VARYING item has no one
 * answer for the entry: it is there.) */
static void rw_present(int tp, int Lskip);
static void emit_rw_sums_present(Report *r, int level)
{
    for (int gi = 0; gi < r->ng; gi++) {
        RGroup *g = &r->g[gi];
        if (g->type != RG_CONTROL_FOOTING || g->ctl_level != level) continue;
        for (int li = 0; li < g->nl; li++)
            for (int fi = 0; fi < g->l[li].nf; fi++) {
                RLine *ln = &g->l[li];
                RField *f = &ln->f[fi];
                int lt = ln->vary_sym || f->loose ? 0 : ln->present_tp, ft = f->vary_sym ? 0 : f->present_tp;
                if (!f->has_sum || !(g->present_tp || lt || ft)) continue;
                if (!f->pres) f->pres = ++r->npres;
                int Labsent = new_label();
                emit_rw_stw_imm(r, RW_OFF_PRES + 4 * (f->pres - 1), 0);
                if (g->present_tp) rw_present(g->present_tp, Labsent);
                if (lt) rw_present(lt, Labsent);
                if (ft) rw_present(ft, Labsent);
                emit_rw_stw_imm(r, RW_OFF_PRES + 4 * (f->pres - 1), 1);
                emit_label(Labsent);
            }
    }
}
static int emit_rw_if_present(Report *r, const RField *f)      /* a label to be put after what an absent one is not to do; -1 */
{
    if (!f->pres) return -1;
    int L = new_label();
    emit_rw_ldw(r, RW_OFF_PRES + 4 * (f->pres - 1), "r2");
    emit("\tbeq r2, r0, .L%d", L);
    return L;
}

/* the counter arithmetic a control level L owes when it breaks, before its
 * footing presents: the counters of that footing summed into others of its
 * own (crossfooting), in the order the entries stand, then into those of
 * the footings above (rolling forward) -- whichever level resets them, so a
 * RESET counter's running total goes up at each break (X3.23-1985 XIII
 * 3.19.4 rule 9, 3.20.4 rule 10; 2023 13.18.54.4 rule 7).  After it, the
 * counters resetting at L go to zero. */
static void emit_rw_rolls(Report *r, int level)
{
    for (int own = 1; own >= 0; own--) {
    emit_rw_sums_present(r, level);             /* again after the crossfooting: a condition may be on a total */
    for (int gi = 0; gi < r->ng; gi++)
        for (int li = 0; li < r->g[gi].nl; li++)
            for (int fi = 0; fi < r->g[gi].l[li].nf; fi++) {
                RField *f = &r->g[gi].l[li].f[fi];
                if (!f->has_sum) continue;
                for (int k = 0; k < f->nsum; k++) {
                    int gs = -1; const RField *from = NULL;
                    if (!f->sum_is_ctr[k]) continue;
                    for (int gj = 0; gj < r->ng && gs < 0; gj++)
                        for (int lj = 0; lj < r->g[gj].nl && gs < 0; lj++)
                            for (int fj = 0; fj < r->g[gj].l[lj].nf; fj++)
                                if (r->g[gj].l[lj].f[fj].ctr_sym == f->sum_sym[k]) { gs = gj; from = &r->g[gj].l[lj].f[fj]; break; }
                    if (gs >= 0 && r->g[gs].ctl_level == level && (gs == gi) == own) {
                        int L = emit_rw_if_present(r, from);
                        emit_rw_add_into(f->sum_sym[k], f->ctr_sym);
                        if (L >= 0) emit_label(L);
                    }
                }
            }
    }
}

static void emit_rw_resets(Report *r, int level)
{
    for (int gi = 0; gi < r->ng; gi++)
        for (int li = 0; li < r->g[gi].nl; li++)
            for (int fi = 0; fi < r->g[gi].l[li].nf; fi++) {
                RField *f = &r->g[gi].l[li].f[fi];
                if (!f->has_sum || f->reset_lvl != level) continue;
                int L = r->g[gi].ctl_level == level ? emit_rw_if_present(r, f) : -1;
                emit_rw_zero(f->ctr_sym);
                if (L >= 0) emit_label(L);
            }
}

/* the page advance: pad, count, and render the page heading */
/* the PAGE FOOTING groups, on a page that was started */
static void emit_page_footing(Report *r)
{
    int any = 0;
    for (int k = 0; k < r->ng; k++) if (r->g[k].type == RG_PAGE_FOOTING) any = 1;
    if (!any) return;
    int Lskip = new_label();
    emit_report_addr("r3", r);
    emit_call("cob_rw_page_started");
    emit("\tbeq r1, r0, .L%d", Lskip);
    for (int k = 0; k < r->ng; k++)
        if (r->g[k].type == RG_PAGE_FOOTING) emit_report_group(r, &r->g[k]);
    emit_label(Lskip);
}

static void emit_page_advance(Report *r)
{
    emit_page_footing(r);
    emit_report_addr("r3", r);
    emit_call("cob_rw_page_end");
    for (int k = 0; k < r->ng; k++)
        if (r->g[k].type == RG_PAGE_HEADING) emit_report_group(r, &r->g[k]);
}

/* render one group's lines at this point in the code; a body line that
 * would pass its bound spills onto a new page first.  The body groups
 * are DETAIL, CONTROL HEADING and CONTROL FOOTING (X3.23 VIII); a
 * CONTROL FOOTING's bound is the RD FOOTING line, the others' LAST
 * DETAIL -- the runtime reads the kind from is_body (1 or 2). */
/* COBOL 2002's Report Writer clauses at emission (standard-queue item 37):
 * PRESENT WHEN's condition, parsed at its recorded position and branched
 * on; VARYING's item set FROM before the first repetition and stepped BY
 * after each; an OCCURS count, or the DEPENDING ON item's value */
static void rw_present(int tp, int Lskip)
{
    int save = g_tp; g_tp = tp;
    Cond *c = parse_cond();
    g_tp = save;
    cond_jump_false(c, Lskip);
}
static void rw_vary_set(int sym, int tp, int step)
{
    if (!sym) return;
    Ref rs; memset(&rs, 0, sizeof rs); rs.sym = &g_sym[sym]; rs.line = rs.sym->line;
    int rounded = 0;
    if (tp) { int save = g_tp; g_tp = tp; Expr *e = parse_expr(); g_tp = save; emit_expr(e); }
    else { NumLit one; numlit_from_int(&one, 1); Opnd o; memset(&o, 0, sizeof o); o.kind = O_NUM; o.num = one; o.line = rs.line; emit_push_opnd(&o); }
    emit_store_receivers(&rs, &rounded, 1, 0, !step, 0, 0, -1, 0);   /* FROM: stored; BY: added */
}
/* the repetitions of an OCCURS: n, or at run time the DEPENDING ON item's
 * value -- the k-th repetition (from 1) is skipped to Lend when it is past
 * the count */
static void rw_occ_check(int dep_tp, int k, int Lend)
{
    if (!dep_tp) return;
    int save = g_tp; g_tp = dep_tp;
    Ref dr; parse_ref(&dr);
    g_tp = save;
    Opnd o; memset(&o, 0, sizeof o); o.kind = O_REF; o.ref = dr; o.line = dr.line;
    emit_incompat(&o);
    { Arg a[2] = { arg_ref(&dr), arg_desc(sym_desc(dr.sym)) }; emit_args(a, 2); emit_call("cob_load_int"); }
    emit_li("r2", k);
    emit("\tblt r1, r2, .L%d", Lend);
}
/* the leftmost column of a printable item (2023 13.18.14.4 rule 6): the
 * number as LEFT, RIGHT or CENTER names it */
static int rw_left_col(const RField *f, int number)
{
    int w = rfield_cols(f);
    if (f->col_mode == 1) return number - w + 1;
    if (f->col_mode == 2) return (w & 1) ? number - (w - 1) / 2 : number - w / 2 + 1;
    return number;
}
static void emit_report_field(Report *r, RGroup *g, RField *f, int col, int rel);
static void emit_report_group_tail(Report *r, RGroup *g, int is_body, int Lsupp);
/* one of a line's repetitions: its number, absolute or relative */
static void rw_line_pos(const RLine *ln, int rep, int *abs, int *plus)
{
    *abs = ln->abs; *plus = ln->plus;
    if (ln->nlines) { if (ln->lines[rep] < 0) { *abs = 0; *plus = -ln->lines[rep]; } else { *abs = ln->lines[rep]; *plus = 0; } }
    else if (ln->occ && rep > 0) { if (ln->occ_step) { if (*abs) *abs += rep * ln->occ_step; else { *abs = 0; *plus = ln->occ_step; } } }
}
static int rw_line_reps(const RLine *ln) { return ln->nlines ? ln->nlines : ln->occ ? (ln->occ_to ? ln->occ_to : ln->occ) : 1; }
/* the page fit test of a body group: the lines it has now, PRESENT WHEN and
 * DEPENDING ON taken into account, shown to the runtime; and a page advance
 * until it fits (cob_rw_fit) */
static void emit_rw_lines_now(Report *r, RGroup *g, int is_body)
{
    emit_call("cob_rw_fit_begin");
    for (int i = 0; i < g->nl; i++) {
        RLine *ln = &g->l[i];
        int Lline_end = new_label(), reps = rw_line_reps(ln);
        if (ln->present_tp) rw_vary_set(ln->vary_sym, ln->vary_from_tp, 0);
        for (int rep = 0; rep < reps; rep++) {
            int Lrep_end = new_label(), labs, lplus;
            if (rep > 0 && ln->occ_to) rw_occ_check(ln->occ_dep_tp, rep + 1, Lline_end);
            if (ln->present_tp) rw_present(ln->present_tp, Lrep_end);
            rw_line_pos(ln, rep, &labs, &lplus);
            emit_report_addr("r3", r);
            emit_li("r4", labs); emit_li("r5", lplus); emit_li("r6", is_body); emit_li("r7", (ln->nf > 0) | (ln->np ? 2 : 0));
            emit_call("cob_rw_fit_line");
            emit_label(Lrep_end);
            if (ln->present_tp && rep + 1 < reps) rw_vary_set(ln->vary_sym, ln->vary_by_tp, 1);
        }
        emit_label(Lline_end);
    }
}
static void emit_rw_fit(Report *r, RGroup *g, int is_body)
{
    if (!g->nl || g->l[0].none) return;
    int Lagain = new_label(), Lfits = new_label();
    emit_label(Lagain);
    emit_rw_lines_now(r, g, is_body);
    emit_report_addr("r3", r); emit_li("r4", is_body);
    emit_call("cob_rw_fit");
    emit("\tbeq r1, r0, .L%d", Lfits);
    emit_page_advance(r);
    emit_jump(Lagain);
    emit_label(Lfits);
}
/* a USE BEFORE REPORTING procedure is a range this statement PERFORMs: said
 * to the passes that keep items in registers, which would else take what the
 * procedure changes for unchanged (lower.h; cobol ISSUES-184) */
static void rw_note_use(int sec)
{
    lw_note_perform(sec, -1);
    pc_perform(&g_para[sec - 1], NULL, "once");
}
/* the USE BEFORE REPORTING procedure of a group, performed */
static void emit_rw_use(const RGroup *g)
{
    int Lret = new_label();
    char lab[32]; snprintf(lab, sizeof lab, ".L%d", Lret);
    emit_call("cob_rw_use_in");                   /* a GENERATE, INITIATE or TERMINATE reached from here is EC-FLOW-REPORT */
    rw_note_use(g->use_sec);
    emit_para_cell("r3", g_unit, g->use_sec);
    emit_la("r4", lab);
    emit_call("cob_perform_push");
    emit("\tjal r0, .Lp%d_%d", g_unit, g->use_sec);
    emit_label(Lret);
    emit_call("cob_rw_use_out");
}
static void emit_report_group(Report *r, RGroup *g)
{
    int is_body = g->type == RG_DETAIL || g->type == RG_CONTROL_HEADING ? 1
                : g->type == RG_CONTROL_FOOTING ? 2 : 0;
    int Lsupp = -1;
    int Lgroup_absent = -1;
    if (g->present_tp) { Lgroup_absent = new_label(); rw_present(g->present_tp, Lgroup_absent); }   /* PRESENT WHEN on the 01: the group omitted (13.18.41.4 rule 2b) */
    if (g->use_sec >= 0) {
        emit_rw_use(g);
        Lsupp = new_label();
        emit_rw_ldw(r, RW_OFF_SUPPRESS, "r2");
        int Lrender = new_label();
        emit("\tbeq r2, r0, .L%d", Lrender);
        emit_rw_stw_imm(r, RW_OFF_SUPPRESS, 0);
        emit_jump(Lsupp);
        emit_label(Lrender);
    }
    if (is_body) emit_rw_fit(r, g, is_body);
    if ((g->type == RG_REPORT_FOOTING || g->type == RG_PAGE_FOOTING) && g->nl && !g->l[0].none) {
        emit_rw_lines_now(r, g, 0);
        emit_report_addr("r3", r); emit_li("r4", g->type == RG_REPORT_FOOTING);
        emit_call("cob_rw_foot_begin");
    }
    /* every line absent: it is a group that prints nothing, and neither its
     * NEXT GROUP nor GROUP INDICATE hears of it (X3.23-1985 XIII 3.10.8 rule 6e) */
    int may_be_empty = g->nl && !g->l[0].none;
    for (int i = 0; i < g->nl; i++) if (!g->l[i].present_tp) may_be_empty = 0;
    if (may_be_empty) {
        if (!is_body && g->type != RG_REPORT_FOOTING && g->type != RG_PAGE_FOOTING) emit_rw_lines_now(r, g, 0);
        if (Lgroup_absent < 0) Lgroup_absent = new_label();
        emit_call("cob_rw_lines_now");
        emit("\tbeq r1, r0, .L%d", Lgroup_absent);
    }
    for (int i = 0; i < g->nl; i++) {
        RLine *ln = &g->l[i];
        if (ln->none) break;                    /* a group that prints nothing */
        /* the line's repetitions (2002): a multiple LINE clause's numbers, or
         * OCCURS (vertical, STEP or the relative number); VARYING stepped
         * between; PRESENT WHEN on the entry skips the line */
        int reps = rw_line_reps(ln);
        int Lline_end = new_label();
        rw_vary_set(ln->vary_sym, ln->vary_from_tp, 0);
        for (int rep = 0; rep < reps; rep++) {
        int Lrep_end = new_label();
        if (rep > 0 && ln->occ_to) rw_occ_check(ln->occ_dep_tp, rep + 1, Lline_end);
        if (ln->present_tp) rw_present(ln->present_tp, Lrep_end);
        int labs, lplus;
        rw_line_pos(ln, rep, &labs, &lplus);
        if (is_body) {
            emit_report_addr("r3", r);
            emit_li("r4", labs); emit_li("r5", lplus); emit_li("r6", is_body);
            emit_call("cob_rw_line_overflows");
            int Lok = new_label();
            emit("\tbeq r1, r0, .L%d", Lok);
            emit_page_advance(r);
            emit_label(Lok);
        }
        /* the line's position first: LINE-COUNTER holds it while the SOURCE
         * items are moved (X3.23 VIII-5 2.4.5: the PH line prints 1) */
        emit_report_addr("r3", r);
        emit_li("r4", labs); emit_li("r5", lplus);
        emit_li("r6", is_body);
        emit_call("cob_rw_line_begin");
        for (int k = 0; k < ln->nf; k++) {
            RField *f = &ln->f[k];
            if (!f->column) continue;               /* no COLUMN: not presented (X3.23-1985 XIII 3.11.4 rule 1) */
            int Lfield_end = new_label();
            if (f->present_tp) rw_present(f->present_tp, Lfield_end);
            int freps = f->ncols ? f->ncols : f->occ ? (f->occ_to ? f->occ_to : f->occ) : 1;
            rw_vary_set(f->vary_sym, f->vary_from_tp, 0);
            for (int j = 0; j < freps; j++) {
                if (j > 0 && f->occ_to) rw_occ_check(f->occ_dep_tp, j + 1, Lfield_end);
                int col = f->ncols ? rw_left_col(f, f->cols[j]) : f->col_rel ? f->column : rw_left_col(f, f->column);
                if (f->occ && j > 0 && !f->col_rel) col += j * f->occ_step;
                emit_report_field(r, g, f, col, f->col_rel);
                if (j + 1 < freps) rw_vary_set(f->vary_sym, f->vary_by_tp, 1);
            }
            emit_label(Lfield_end);
        }
        emit_report_addr("r3", r);
        emit_li("r4", is_body);
        emit_call("cob_rw_line_write");
        emit_label(Lrep_end);
        if (rep + 1 < reps) rw_vary_set(ln->vary_sym, ln->vary_by_tp, 1);
        }
        emit_label(Lline_end);
    }
    emit_report_group_tail(r, g, is_body, Lsupp);
    if (Lgroup_absent >= 0) emit_label(Lgroup_absent);          /* not even its NEXT GROUP */
}

/* one printable item onto the line: at col, or (rel) col beyond the line's
 * horizontal counter; a SUM entry prints its counter */
static void emit_report_field(Report *r, RGroup *g, RField *f, int col, int rel)
{
            int Lgi = -1;
            if (f->gi && g->type == RG_DETAIL) {    /* GROUP INDICATE: spaces except first after a page or break */
                Lgi = new_label();
                emit_rw_ldw(r, RW_OFF_GI, "r2");
                emit("\tandi r2, r2, %d", 1 << (int)(g - r->g));
                emit("\tbeq r2, r0, .L%d", Lgi);
            }
            Arg a[4];
            a[0] = arg_imm(col);
            a[1] = arg_desc(rfield_desc(f));
            if (f->ctr_sym) {                       /* a SUM entry prints its counter */
                Ref *rf = xmalloc(sizeof *rf);
                memset(rf, 0, sizeof *rf);
                rf->sym = &g_sym[f->ctr_sym]; rf->line = f->line;
                a[2] = arg_ref(rf); a[3] = arg_desc(sym_desc(rf->sym));
            } else if (f->has_source) {
                if (!f->source) {                   /* parsed at the first GENERATE, kept */
                    f->source = xmalloc(sizeof *f->source);
                    int save_tp = g_tp;
                    g_tp = f->source_tp; parse_ref(f->source); g_tp = save_tp;
                }
                Ref *rf = f->source;
                if (rf->sym->is_cond) die_at(f->line, "SOURCE '%s' is a condition-name", rf->sym->name);
                if (sym_is_national(rf->sym) && f->pi.category != PIC_NATIONAL)
                    die_at(f->line, "SOURCE '%s' is national: it goes to a national field (PICTURE N), not this one (2023 14.9.25.3 rule 3)", rf->sym->name);
                a[2] = arg_ref(rf); a[3] = arg_desc(sym_desc(rf->sym));
            } else if (f->value->kind == T_STR) {
                a[2] = arg_label(lit_label((unsigned char *)f->value->s, f->value->len));
                a[3] = arg_desc(f->value->nat ? nat_desc(f->value->len) : str_desc(f->value->len));
            } else {
                NumLit n; numlit_parse(f->value, &n);
                int d; a[2] = arg_label(num_lit_label(&n, &d)); a[3] = arg_desc(d);
            }
            emit_args(a, 4);
            /* a numeric SOURCE to a numeric, edited or alphanumeric field:
             * cob_rw_field is cob_move to the print line, which takes the
             * item's number, or the digits of it */
            if (!f->ctr_sym && f->has_source && !f->source->rm && is_numeric_sym(f->source->sym) &&
                (f->pi.category == PIC_NUMERIC || f->pi.category == PIC_NUMERIC_EDITED ||
                 f->pi.category == PIC_ALPHANUMERIC || f->pi.category == PIC_ALPHANUMERIC_EDITED))
                cen_bless(f->source->sym);
            emit_call(rel ? "cob_rw_field_rel" : "cob_rw_field");
            if (Lgi >= 0) emit_label(Lgi);
}

static void emit_report_group_tail(Report *r, RGroup *g, int is_body, int Lsupp)
{
    if (g->type == RG_DETAIL) {
        int gi_any = 0;
        for (int i = 0; i < g->nl; i++) for (int k = 0; k < g->l[i].nf; k++) if (g->l[i].f[k].gi) gi_any = 1;
        if (gi_any) {                               /* this group's GROUP INDICATE fields wait for the next page or break */
            emit_report_addr("r1", r);
            emit("\tldw r2, r1+%d", RW_OFF_GI);
            emit_li("r3", ~(1 << (int)(g - r->g)));
            emit("\tand r2, r2, r3");
            emit("\tstw r1+%d, r2", RW_OFF_GI);
        }
    }
    if (g->next_kind) {
        int Lskip = -1;
        if (g->type == RG_CONTROL_FOOTING) {        /* NEXT GROUP on a CF applies only at its own break level (VIII 2.15.4(3)) */
            Lskip = new_label();
            emit_rw_ldw(r, RW_OFF_BRK, "r2");
            emit_li("r3", g->ctl_level);
            emit("\tbne r2, r3, .L%d", Lskip);
        }
        emit_report_addr("r3", r);
        emit_li("r4", g->next_kind | (is_body ? 0 : 16));
        emit_li("r5", g->next_n);
        emit_call("cob_rw_next_group");
        if (Lskip >= 0) emit_label(Lskip);
    }
    if (Lsupp >= 0) emit_label(Lsupp);
}

/* a CODE on one report of a file is on each report of it (X3.23-1985 XIII
 * 3.6.3 rule 2; 2023 13.18.12.3 rule 3) */
static void rw_check_code(Report *r)
{
    int any = 0, all = 1;
    for (int i = g_report_base; i < g_nreport; i++) {
        if (g_reports[i].file != r->file) continue;
        int has = g_reports[i].code_lit || g_reports[i].code_tp;
        any |= has; all &= has;
    }
    if (any && !all) die_at(r->line, "CODE is on one report of the file '%s' but not on each (2023 13.18.12.3 rule 3)", g_files[r->file].name);
}

/* a report's CODE for the runtime: the literal once, at INITIATE; an
 * identifier's value at each body group's start (GENERATE) */
static void emit_rw_code(Report *r)
{
    if (r->code_lit) {
        Arg a[3] = { arg_imm(0), arg_label(lit_label((unsigned char *)r->code_lit->s, r->code_lit->len)), arg_imm(r->code_lit->len) };
        emit_args(a + 1, 2);
        emit("\tadd r5, r4, r0"); emit("\tadd r4, r3, r0");
        emit_report_addr("r3", r);
        emit_call("cob_rw_code");
    } else if (r->code_tp) {
        if (!r->code_ref) {                     /* parsed at first use, kept */
            r->code_ref = xmalloc(sizeof *r->code_ref);
            int save = g_tp; g_tp = r->code_tp;
            parse_ref(r->code_ref);
            g_tp = save;
        }
        Ref cr = *r->code_ref;
        if (cr.sym->is_group || (cr.sym->pi.category != PIC_ALPHANUMERIC))
            die_at(cr.line, "CODE: '%s' is not an alphanumeric data item (2023 13.18.12.3 rule 2)", cr.sym->name);
        Arg a[2] = { arg_ref(&cr), arg_imm(cr.sym->size) };
        emit_args(a, 2);
        emit("\tadd r5, r4, r0"); emit("\tadd r4, r3, r0");
        emit_report_addr("r3", r);
        emit_call("cob_rw_code");
    }
}

/* no GENERATE, INITIATE or TERMINATE in a USE BEFORE REPORTING procedure
 * (X3.23-1985 USE rule 7; 2023 14.9.49.3 rule 10) */
static void rw_not_in_use(const char *verb, int line)
{
    if (!g_in_decl) return;
    for (int i = 0; i < g_nrwuse; i++)
        if (g_rwuse[i].unit == g_unit && g_rwuse[i].sec == g_cur_sec_id)
            die_at(line, "%s in a USE BEFORE REPORTING procedure (2023 14.9.49.3 rule 10)", verb);
}

static void parse_initiate(void)
{
    rw_not_in_use("INITIATE", cur()->line);
    /* INITIATE report-name ... (X3.23-1985 XIII 4.2) */
    do {
        Report *r = expect_report();
        rw_check_code(r);
        emit_ec_query("EC-FLOW-REPORT", "cob_rw_in_use", 1);         /* inside a USE BEFORE REPORTING procedure (2023 14.9.49.3 rule 10, 14.9.21.4) */
        emit_report_addr("r3", r);
        emit_ec_query("EC-REPORT-ACTIVE", "cob_rw_active", 1);       /* INITIATE of an active report (14.9.21.4 rule 1) */
        if (ec_on_name("EC-REPORT-FILE-MODE")) {
            /* the report's file not open OUTPUT or EXTEND (14.9.21.4 rule 2) */
            int Lok = new_label();
            emit_file_addr("r3", &g_files[r->file]); emit_call("cob_open_mode");
            emit_li("r2", COB_OPEN_OUTPUT); emit("\tbeq r1, r2, .L%d", Lok);
            emit_li("r2", COB_OPEN_EXTEND); emit("\tbeq r1, r2, .L%d", Lok);
            emit_ec_raise(ec_find("EC-REPORT-FILE-MODE", 0));
            emit_label(Lok);
        }
        emit_report_addr("r3", r);
        emit_call("cob_rw_initiate");
        for (int gi = 0; gi < r->ng; gi++)              /* the sum counters: 0 (X3.23-1985 XIII 3.19.4 rule 12) */
            for (int li = 0; li < r->g[gi].nl; li++)
                for (int fi = 0; fi < r->g[gi].l[li].nf; fi++)
                    if (r->g[gi].l[li].f[fi].has_sum) emit_rw_zero(r->g[gi].l[li].f[fi].ctr_sym);
        if (r->code_lit) emit_rw_code(r);
    } while (cur()->kind == T_WORD && report_find(cur()->s));
}

/* the counters a GENERATE subtotals: plain (non-counter) sources, the
 * UPON list honoured (X3.23 VIII 2.21.4(11)) */
static void emit_rw_subtotals(Report *r, RGroup *det)
{
    for (int gi = 0; gi < r->ng; gi++)
        for (int li = 0; li < r->g[gi].nl; li++)
            for (int fi = 0; fi < r->g[gi].l[li].nf; fi++) {
                RField *f = &r->g[gi].l[li].f[fi];
                if (!f->has_sum) continue;
                for (int k = 0; k < f->nsum; k++) {
                    if (f->sum_is_ctr[k]) continue;
                    /* once, or with UPON as many times as its own clause names this detail (2023 13.18.54.4 rule 7) */
                    int upon = 0, hits = 0;
                    for (int u = 0; u < f->nupon; u++)
                        if (f->upon_cl[u] == f->sum_cl[k]) { upon = 1; if (det && &r->g[f->upon_g[u]] == det) hits++; }
                    for (int n = upon ? hits : 1; n > 0; n--) emit_rw_add_into(f->sum_sym[k], f->ctr_sym);
                }
            }
}

/* the control footing sequence for every level from the most minor up
 * to `to_level` (1 = most major, 0 = FINAL too): the rolls, the group,
 * the resets -- a level with no footing group still rolls and resets */
static void emit_rw_cf_level(Report *r, int L)
{
    emit_rw_rolls(r, L);
    for (int k = 0; k < r->ng; k++)
        if (r->g[k].type == RG_CONTROL_FOOTING && r->g[k].ctl_level == L) emit_report_group(r, &r->g[k]);
    emit_rw_resets(r, L);
}

static void emit_rw_generate_1(Report *r, RGroup *det)
{
    rw_resolve(r);
    int Lsense = new_label(), Lbody = new_label();
    emit_rw_ldw(r, RW_OFF_FIRST_GEN, "r2");
    emit("\tbne r2, r0, .L%d", Lsense);

    /* the first GENERATE: the controls remembered, the REPORT HEADING,
     * the first page, CONTROL HEADINGs FINAL then major to minor */
    for (int L = 0; L < r->nctl; L++) emit_rw_move_sym(r->ctl_sym[L], r->ctl_clone[L]);
    emit_rw_stw_imm(r, RW_OFF_FIRST_GEN, 1);
    for (int k = 0; k < r->ng; k++) if (r->g[k].type == RG_REPORT_HEADING) emit_report_group(r, &r->g[k]);
    {
        int Lpg = new_label();
        emit_rw_ldw(r, 52, "r2");                   /* next_page: a REPORT HEADING that kept the page to itself */
        emit("\tbeq r2, r0, .L%d", Lpg);
        emit_report_addr("r3", r);
        emit_call("cob_rw_page_end");
        emit_label(Lpg);
        emit_report_addr("r3", r);
        emit_call("cob_rw_first_page");
        for (int k = 0; k < r->ng; k++) if (r->g[k].type == RG_PAGE_HEADING) emit_report_group(r, &r->g[k]);
    }
    for (int L = 0; L <= r->nctl; L++)
        for (int k = 0; k < r->ng; k++)
            if (r->g[k].type == RG_CONTROL_HEADING && r->g[k].ctl_level == L) emit_report_group(r, &r->g[k]);
    emit_jump(Lbody);

    emit_label(Lsense);
    if (r->nctl) {
        /* sense: the most major control whose value moved */
        int Lfound = new_label();
        emit_rw_stw_imm(r, RW_OFF_BRK, 0);
        for (int L = 1; L <= r->nctl; L++) {
            Sym *it = &g_sym[r->ctl_sym[L - 1]], *cl = &g_sym[r->ctl_clone[L - 1]];
            emit_item_addr("r3", it, it->offset); emit_desc_addr("r4", sym_desc(it));
            emit_item_addr("r5", cl, cl->offset); emit_desc_addr("r6", sym_desc(cl));
            emit_call("cob_cmp");
            int Lnx = new_label();
            emit("\tbeq r1, r0, .L%d", Lnx);
            emit_report_addr("r1", r); emit_li("r2", L);
            emit("\tstw r1+%d, r2", RW_OFF_BRK);
            emit_jump(Lfound);
            emit_label(Lnx);
        }
        emit_jump(Lbody);
        emit_label(Lfound);
        /* CONTROL FOOTINGs, most minor up to the break level.  During
         * them the control items themselves hold the prior values (VIII
         * 2.21.4(13)): the new values wait aside, the clones move in --
         * so a USE BEFORE REPORTING procedure sees what the footing sees */
        for (int L = 0; L < r->nctl; L++) {
            emit_rw_move_sym(r->ctl_sym[L], r->ctl_held[L]);
            emit_rw_move_sym(r->ctl_clone[L], r->ctl_sym[L]);
        }
        for (int L = r->nctl; L >= 1; L--) {
            int Lskip = new_label();
            emit_rw_ldw(r, RW_OFF_BRK, "r2");
            emit_li("r3", L);
            emit("\tblt r3, r2, .L%d", Lskip);      /* L < brk: this level did not break */
            emit_rw_cf_level(r, L);
            emit_label(Lskip);
        }
        for (int L = 0; L < r->nctl; L++) {
            emit_rw_move_sym(r->ctl_held[L], r->ctl_sym[L]);
            emit_rw_move_sym(r->ctl_sym[L], r->ctl_clone[L]);
        }
        emit_report_addr("r1", r);
        emit_li("r2", -1);
        emit("\tstw r1+%d, r2", RW_OFF_GI);
        for (int L = 1; L <= r->nctl; L++) {
            int Lskip = new_label();
            emit_rw_ldw(r, RW_OFF_BRK, "r2");
            emit_li("r3", L);
            emit("\tblt r3, r2, .L%d", Lskip);
            for (int k = 0; k < r->ng; k++)
                if (r->g[k].type == RG_CONTROL_HEADING && r->g[k].ctl_level == L) emit_report_group(r, &r->g[k]);
            emit_label(Lskip);
        }
    }
    emit_label(Lbody);
    /* GENERATE report-name of a report with one detail: all that GENERATE of
     * that detail does, its UPON sums and USE procedure too, but no line of
     * it (X3.23-1985 XIII 3.20.4 rule 11; 2023 14.9.16.4 rule 2) */
    RGroup *sole = det;
    int nde = 0;
    if (!det) for (int k = 0; k < r->ng; k++) if (r->g[k].type == RG_DETAIL) { sole = &r->g[k]; nde++; }
    if (nde > 1) sole = NULL;
    emit_rw_subtotals(r, sole);
    if (det) emit_report_group(r, det);
    else if (sole && sole->use_sec >= 0) {
        int Labsent = new_label();
        if (sole->present_tp) rw_present(sole->present_tp, Labsent);
        emit_rw_use(sole); emit_rw_stw_imm(r, RW_OFF_SUPPRESS, 0);
        emit_label(Labsent);
    }
}

/* A GENERATE is the whole report -- its breaks, its headings and footings, a
 * page turned at every line -- some thousands of instructions, and a hundred
 * GENERATEs of one report were 2 MB, past what a call reaches (cobol
 * ISSUES-185).  So its code is made once for a report and detail, at the first
 * GENERATE of it, and set down after the unit's last paragraph; each GENERATE
 * PERFORMs it: the runtime's PERFORM stack, a cell of its own, a jump to a
 * .Lp label, as a paragraph is performed, which is what the passes that read
 * the code know.  They also ask a statement's lines which items it touches:
 * the marks after the jump name the records the body does, and the USE
 * procedures it performs are noted at each GENERATE.
 *
 * Not shared: where any exception condition is checked, since a condition
 * names its statement and resumes after it; and a body with a user function's
 * call, which is made before its statement. */
static int lw_text_names(const Block *t, const char *label);   /* lower.h, as the next three */
static int lw_is_place(const char *l, int *st);
static int lw_perf_count(void);
static int lw_perf_lo(int k);
typedef struct { int unit, rep, det, rmz, decl, id; Block body; char **rec; int nrec; int *use, nuse; } RwBody;
static RwBody *g_rwbody; static int g_nrwbody, g_rwbodycap;
static int rw_any_checked(void)
{
    if (g_ecs.user_on) return 1;
    for (int c = 0; c < NEC + g_necu; c++) if (g_ecs.on[c]) return 1;
    for (int k = 0; k < g_ecs.nf; k++) if (g_ecs.f[k].on) return 1;
    return 0;
}
static void rw_body_records(RwBody *b)
{
    for (int i = g_sym_base; i < g_nsym; i++) {
        if (!g_sym[i].label[0] || !lw_text_names(&b->body, g_sym[i].label)) continue;
        int k; for (k = 0; k < b->nrec && strcmp(b->rec[k], g_sym[i].label); k++) ;
        if (k < b->nrec) continue;
        b->rec = xrealloc(b->rec, (size_t)(b->nrec + 1) * sizeof *b->rec);
        b->rec[b->nrec++] = xstrndup(g_sym[i].label, strlen(g_sym[i].label));
    }
}
static void emit_rw_generate(Report *r, RGroup *det)
{
    int rep = (int)(r - g_reports), dn = det ? (int)(det - r->g) : -1, k, made = 0;
    if (g_noemit || rw_any_checked()) { emit_rw_generate_1(r, det); return; }
    for (k = 0; k < g_nrwbody; k++) {
        RwBody *b = &g_rwbody[k];
        if (b->unit == g_unit && b->rep == rep && b->det == dn && b->rmz == g_refmod_zero && b->decl == g_in_decl) break;
    }
    if (k == g_nrwbody) {
        if (g_slot_base) { emit_rw_generate_1(r, det); return; }
        int from = block_begin(), calls = g_stmt_calls.n, perf0 = lw_perf_count(), st;
        emit_rw_generate_1(r, det);
        if (g_stmt_calls.n != calls) return;
        for (int i = from; i < g_nasm; i++) if (lw_is_place(g_asm[i], &st)) return;
        if (g_nrwbody == g_rwbodycap) { g_rwbodycap = g_rwbodycap ? 2 * g_rwbodycap : 8; g_rwbody = xrealloc(g_rwbody, (size_t)g_rwbodycap * sizeof *g_rwbody); }
        RwBody *b = &g_rwbody[g_nrwbody++]; memset(b, 0, sizeof *b);
        b->unit = g_unit; b->rep = rep; b->det = dn; b->rmz = g_refmod_zero; b->decl = g_in_decl; b->id = g_nrwbody;
        b->body = block_cut(from);
        rw_body_records(b);
        b->nuse = lw_perf_count() - perf0; b->use = xmalloc((size_t)(b->nuse + 1) * sizeof *b->use);
        for (int i = 0; i < b->nuse; i++) b->use[i] = lw_perf_lo(perf0 + i);
        made = 1;
    }
    const RwBody *b = &g_rwbody[k];
    if (!made) for (int i = 0; i < b->nuse; i++) rw_note_use(b->use[i]);
    int Lret = new_label();
    char lab[32]; snprintf(lab, sizeof lab, ".L%d", Lret);
    char cell[32]; snprintf(cell, sizeof cell, ".Lpgx%d_%d", g_unit, b->id);
    emit_la("r3", cell);
    emit_la("r4", lab);
    emit_call("cob_perform_push");
    emit("\tjal r0, .Lpg%d_%d", g_unit, b->id);
    emit_label(Lret);
    for (int i = 0; i < b->nrec; i++) emit("#@N %s", b->rec[i]);
}
/* the bodies of the unit whose procedure division ends here: passed over by
 * what falls out of its last paragraph */
static void emit_rw_bodies(void)
{
    int any = 0;
    for (int k = 0; k < g_nrwbody; k++) {
        RwBody *b = &g_rwbody[k];
        if (b->unit != g_unit) continue;
        if (!any) emit("\tjal r0, .Lgb%d", g_unit);
        any = 1;
        char cell[32]; snprintf(cell, sizeof cell, ".Lpgx%d_%d", g_unit, b->id);
        emit(".Lpg%d_%d:", g_unit, b->id);
        block_put(&b->body);
        emit_la("r3", cell);
        emit_call("cob_perform_exit");
        emit("\tbeq r1, r0, .Lgb%d", g_unit);
        emit("\tjalr r0, r1, 0");
        emit("\t.data"); emit("\t.p2align 2"); emit("%s:", cell); emit("\t.word 0"); emit("\t.text");
        free(b->body.line); b->body.line = NULL; b->unit = -1;
    }
}

static void parse_terminate_1(Report *r);
static void parse_terminate(void)
{
    rw_not_in_use("TERMINATE", cur()->line);
    /* TERMINATE report-name ... (X3.23-1985 XIII 4.4) */
    do parse_terminate_1(expect_report());
    while (cur()->kind == T_WORD && report_find(cur()->s));
}
static void parse_terminate_1(Report *r)
{
    rw_resolve(r);
    emit_ec_query("EC-FLOW-REPORT", "cob_rw_in_use", 1);
    emit_report_addr("r3", r);
    emit_ec_query("EC-REPORT-INACTIVE", "cob_rw_active", 0);        /* TERMINATE of an inactive report (2023 14.9.46.4 rule 1) */
    int Lend = new_label();
    emit_rw_ldw(r, RW_OFF_FIRST_GEN, "r2");
    emit("\tbeq r2, r0, .L%d", Lend);              /* no GENERATE ran: TERMINATE presents nothing */
    /* a break in the most major control, FINAL included, then the
     * REPORT FOOTING; the footings read the last GENERATE's values */
    emit_rw_stw_imm(r, RW_OFF_BRK, r->ctl_final ? 0 : 1);      /* the highest level there is: NEXT GROUP of a footing below it has no effect (3.16.4 rule 3) */
    for (int L = 0; L < r->nctl; L++) {         /* the footings read the last GENERATE's values */
        emit_rw_move_sym(r->ctl_sym[L], r->ctl_held[L]);
        emit_rw_move_sym(r->ctl_clone[L], r->ctl_sym[L]);
    }
    for (int L = r->nctl; L >= 1; L--) emit_rw_cf_level(r, L);
    if (r->ctl_final || r->nctl == 0) emit_rw_cf_level(r, 0);
    emit_page_footing(r);                       /* the page's last group, before the REPORT FOOTING (VIII 3.4.4) */
    for (int k = 0; k < r->ng; k++) if (r->g[k].type == RG_REPORT_FOOTING) emit_report_group(r, &r->g[k]);
    for (int L = 0; L < r->nctl; L++) emit_rw_move_sym(r->ctl_held[L], r->ctl_sym[L]);
    emit_report_addr("r3", r);
    emit_call("cob_rw_terminate");
    emit_rw_stw_imm(r, RW_OFF_FIRST_GEN, 0);
    emit_label(Lend);
}

static void parse_generate(void)
{
    rw_not_in_use("GENERATE", cur()->line);
    Tok *t = cur();
    if (t->kind != T_WORD) die_at(t->line, "expected a report group after GENERATE");
    Report *r = NULL; RGroup *g = NULL;
    for (int i = g_report_base; i < g_nreport && !g; i++)
        for (int k = 0; k < g_reports[i].ng; k++)
            if (g_reports[i].g[k].name[0] && !strcmp(g_reports[i].g[k].name, t->s)) { r = &g_reports[i]; g = &g_reports[i].g[k]; break; }
    if (!g) {
        r = report_find(t->s);
        if (!r) die_at(t->line, "'%s' is not a report group", t->s);
        /* summary reporting: the RD has a CONTROL clause and at most one
         * DETAIL group (X3.23-1985 XIII 4.3.3 rule 2; the body group, 3.20.3 rule 7) */
        int ndet = 0;
        for (int k = 0; k < r->ng; k++) ndet += r->g[k].type == RG_DETAIL;
        if (!r->nctl && !r->ctl_final) die_at(t->line, "GENERATE %s: the RD has no CONTROL clause (X3.23-1985 XIII 4.3.3 rule 2a)", r->name);
        if (ndet > 1 && g_std < 2002)          /* 1985's rule; 2002 and 2023 drop it */
            die_at(t->line, "GENERATE %s: the RD has %d DETAIL groups, one at most (X3.23-1985 XIII 4.3.3 rule 2b; 2002 allows more -- compile with -std=2002)", r->name, ndet);
        advance();
        emit_ec_query("EC-FLOW-REPORT", "cob_rw_in_use", 1);
        emit_report_addr("r3", r);
        emit_ec_query("EC-REPORT-INACTIVE", "cob_rw_active", 0);    /* GENERATE for an inactive report (2023 14.9.16.4 rule 1) */
        if (r->code_tp) emit_rw_code(r);
        emit_rw_generate(r, NULL);                  /* GENERATE report-name: summary reporting */
        return;
    }
    if (g->type != RG_DETAIL) die_at(t->line, "GENERATE needs a DETAIL group or the report-name");
    advance();
    emit_ec_query("EC-FLOW-REPORT", "cob_rw_in_use", 1);
    emit_report_addr("r3", r);
    emit_ec_query("EC-REPORT-INACTIVE", "cob_rw_active", 0);
    if (r->code_tp) emit_rw_code(r);
    emit_rw_generate(r, g);
}
