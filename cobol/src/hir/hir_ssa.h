/* COPIED from selfhost/src/hir_ssa.h at 4dc9b60a.
 * cobol/ keeps its own copy by ruling (docs/plans/census.md): selfhost must be
 * free to evolve without breaking s32-cobc, and selfhost never depends on
 * anything built elsewhere in the tree.  Do NOT symlink this back.  Re-sync
 * deliberately, and record the new vintage here. */
/* hir_ssa.h -- SSA construction for s12cc
 *
 * Phase B: CFG, RPO, dominator tree, DF, phi insertion, renaming.
 * Promotes scalar local ALLOCAs (not params, arrays, structs) to SSA.
 */

/* --- CFG arrays --- */
/* Successor lists use a CSR-style layout: each block b owns the slots
 * ssa_succ[ssa_soff[b] .. ssa_soff[b] + ssa_nsucc[b]).  ssa_soff[] is
 * assigned by a running cursor in ssa_build_cfg.  This supports an
 * arbitrary number of successors per block (e.g. jump-table dispatch),
 * not just the BR/BRC max of 2.
 *
 * Sized for total CFG edges in a function, not 2*blocks: a single dense
 * switch contributes up to its distinct-target count (bounded by case
 * count / HL_JT_MAX_SPAN).  4096 (the old 2-per-block bound) could be
 * exhausted by one large switch plus ordinary control flow, so allow ample
 * headroom; ssa_build_cfg still range-checks and aborts cleanly on overflow. */
static int *ssa_succ;         /* grown (tables.h, TAB_SSA_SUCC) */
static int ssa_succ_cap;
static int *ssa_nsucc;
static int *ssa_soff;

static int *ssa_pred;         /* grown (TAB_SSA_PRED) */
static int ssa_pred_cap;
static int *ssa_pbase;
static int *ssa_npred;

/* --- RPO --- */
static int *ssa_rpo;
static int *ssa_rpo_ord;
static int ssa_rpo_cnt;

/* --- Dominators --- */
static int *ssa_idom;
static int *ssa_dpre;          /* its place in a walk of the dominator tree, -1 if unreachable */
static int *ssa_dsize;         /* the blocks it dominates, itself included */

/* --- Dominance frontier --- */
/* Block b's frontier is ssa_dfc[b] entries at ssa_dfv + ssa_dfo[b], in
 * the order they are found.  The entries live in one array grown to fit
 * (it was a fixed 64 per block, 4MB of it: "too many dominance-frontier
 * entries" stopped stage08 on generated C -- s32-sbc's programs, whose
 * dispatch loop gives blocks frontiers of hundreds -- and dropping an
 * entry would cost a phi, a wrong reaching definition nothing notices).
 * ssa_dfst stamps the blocks b has been added to, for the duplicates. */
static int *ssa_dfv;
static int ssa_dfvcap;
static int *ssa_dfo;
static int *ssa_dfc;
static int *ssa_dfst;

/* --- Promotable variables --- */
/* the promoted variables, grown (tables.h, TAB_SSA_PROMO, with
 * ssa_vtop and placement's lists): 4096 of them were a silent cap --
 * salvoend's dispatch function sat on it exactly */
static int *ssa_promo;
static int ssa_promo_cap;
static int ssa_npromo;

/* The function calls setjmp.  A longjmp brings control back to that
 * call with the callee-saved registers as they were when setjmp was
 * first called and memory as it is now -- so a local kept in a register
 * goes back to an old value, and one kept in memory does not.  The
 * standard asks only that volatile locals keep what was last stored;
 * here every named local of such a function stays in memory, which
 * gives volatile ones what they are owed and the rest more.  The
 * allocator, for its part, gives each spilled value a slot of its own
 * in such a function (hir_regalloc.h): a slot shared by two values with
 * disjoint lifetimes is disjoint only along paths the flow graph has,
 * and the way back from longjmp is not one of them.  (selfhost
 * ISSUES-75: the library had no setjmp until then, so no program this
 * compiler built had called it.) */
static int ssa_fn_setjmp;

static int ssa_is_setjmp_name(char *nm) {
    if (nm == NULL) return 0;
    if (strcmp(nm, "setjmp") == 0) return 1;
    if (strcmp(nm, "_setjmp") == 0) return 1;
    if (strcmp(nm, "sigsetjmp") == 0) return 1;
    if (strcmp(nm, "__sigsetjmp") == 0) return 1;
    return 0;
}
static int ssa_phi_base; /* h_ninst before phi insertion */
static int ssa_late;     /* ssa_sroa_late is promoting: older phis stay */

/* --- PHI optimization (linked lists per block) --- */
static int *ssa_phi_head;
static int *ssa_phi_next;

/* hl_nparams defined in hir_lower.h (shared) */

/* --- Dom tree children (flat) --- */
static int *ssa_dtc;          /* grown (TAB_SSA_DTC) */
static int ssa_dtc_cap;
static int *ssa_dtc_base;
static int *ssa_dtc_cnt;

/* --- Rename: per-variable value stack --- */
/* The stacks are threaded through the push log (from fort370, where
 * the fixed-depth stacks overran their table).  Pushes and pops are in
 * strict stack order along the dominator-tree walk, so a push is the
 * log entry that records it: the variable (ssa_plog), its value
 * (ssa_pval) and the variable's previous top (ssa_pprev).  ssa_vtop[v]
 * is the log index of v's top, or -1 when only the undefined value is
 * on it.  This replaced a 1024-deep stack per variable -- 16MB of
 * table, and a depth ceiling raised from 64 to 256 to 1024 as
 * functions in tools/dbt hit it; what is left is the push log's. */
static int *ssa_vtop;
#define SSA_DEMOTE_BLOCKS 16384   /* = HL_BLOCK_BUDGET: past it, ...      */
#define SSA_DEMOTE_PHIS   64      /* ... a variable with more phis stays in memory */
/* Pruned SSA (ssa_insert_phis): a variable gets a phi only where its
 * stores' iterated frontier meets the blocks it is live into.  Minimal
 * SSA placed one at every block of the frontier: in a BASIC program's
 * 465KB dispatch function (salvoend at 128KB chunks: 26K blocks, ~4,000
 * variables, nearly all locals of inlined helpers) that was ~320 phis a
 * variable through the dispatch loop and the error exit, 13M phi
 * arguments, all but a few dead.  Per variable, two lists threaded
 * through ssa_ent_blk/ssa_ent_next: ssa_dhead[v], the blocks storing it;
 * ssa_uhead[v], the blocks reading it before any store of their own
 * (upward-exposed); ssa_khead[v], the blocks with a store ssa_rename
 * will see (before the block's first terminator), which end liveness.
 * ssa_vlast[v] is the block of v's last store in the scan; ssa_pidx
 * maps an alloca to its index in ssa_promo (or -1), so neither
 * placement nor ssa_rename searches ssa_promo per access. */
static int *ssa_dhead;
static int *ssa_uhead;
static int *ssa_khead;
static int *ssa_vlast;
static int *ssa_alloca_ok;   /* ssa_find_promo's, per alloca (TAB_HL_ALLOCA) */

/* room for n more promoted variables */
static void ssa_promo_room(int n) {
    if (ssa_npromo + n <= ssa_promo_cap) return;
    if (ssa_promo_cap == 0) {
        tab_add((char **)&ssa_promo, (int)sizeof(int), TAB_SSA_PROMO, 0);
        tab_add((char **)&ssa_vtop, (int)sizeof(int), TAB_SSA_PROMO, 0);
        tab_add((char **)&ssa_dhead, (int)sizeof(int), TAB_SSA_PROMO, 0);
        tab_add((char **)&ssa_uhead, (int)sizeof(int), TAB_SSA_PROMO, 0);
        tab_add((char **)&ssa_khead, (int)sizeof(int), TAB_SSA_PROMO, 0);
        tab_add((char **)&ssa_vlast, (int)sizeof(int), TAB_SSA_PROMO, 0);
    }
    tab_grow(TAB_SSA_PROMO, &ssa_promo_cap, 1024, ssa_npromo + n);
}
static int *ssa_ent_blk;
static int *ssa_ent_next;
static int *ssa_pidx;
static int ssa_npidx;     /* entries of ssa_pidx in use; 0 = none */
static int *ssa_live;     /* per block: v + 1 when v is live into it */
static int *ssa_lwl;      /* the liveness worklist */

/* --- Rename: DFS stack --- */
/* the depth-first stacks: a block is on one at most once, so they are
 * block-indexed tables (hir_blk_table) and grow with the blocks */
static int *ssa_rblk;
static int *ssa_rci;
static int *ssa_rmark;

/* --- Rename: push log for backtracking --- */
static int *ssa_plog;         /* grown (TAB_SSA_PLOG) */
static int *ssa_pval;
static int *ssa_pprev;
static int ssa_plog_cap;
static int ssa_plog_n;

/* --- Temp arrays (reused across passes) --- */
static int *ssa_vis;
static int *ssa_post;
static int *ssa_tmp1;  /* cnt / wl */
static int *ssa_tmp2;  /* has_phi */
static int *ssa_tmp3;  /* in_wl */

/* ------------------------------------------------------------ */

static int ssa_find_promo_idx(int inst) {
    int i;
    if (inst < 0) return -1;
    if (h_kind[inst] != HI_ALLOCA) return -1;
    if (inst < ssa_npidx) return ssa_pidx[inst];
    i = 0;
    while (i < ssa_npromo) {
        if (ssa_promo[i] == inst) return i;
        i = i + 1;
    }
    return -1;
}

static int ssa_phi_find_arg(int phi, int pred) {
    int base;
    int cnt;
    int j;
    base = h_pbase[phi];
    cnt = h_pcnt[phi];
    j = 0;
    while (j < cnt) {
        if (h_pblk[base + j] == pred) return h_pval[base + j];
        j = j + 1;
    }
    return -1;
}

/* ------------------------------------------------------------ */
/* Step 1: Build CFG successor/predecessor lists                */
/* ------------------------------------------------------------ */

static void ssa_build_cfg(void) {
    int b;
    int term;
    int k;
    int total;
    int i;
    int s;
    int pb;
    int cursor;

    b = 0;
    while (b < bb_nblk) {
        ssa_nsucc[b] = 0;
        ssa_npred[b] = 0;
        b = b + 1;
    }

    /* Build successors from terminators.
       A terminator is the LAST instruction of its block, by contract:
       the codegen emits a block's instructions in order and drops the
       branch of a RET or BR to the block laid out next (GitHub issue
       72), so an instruction after the terminator would RUN.  The C
       lowering skips statements after one (hl_stmt's ND_BLOCK loop);
       the Fortran front did not, at a statement after RETURN, and FCVS
       FM509 ran the next ENTRY's body through a phantom dummy.  Stop
       here rather than miscompile.

       ssa_soff[b] is the cursor position where block b's successor
       slots begin in the flat ssa_succ[] pool; cursor advances by the
       number of successors emitted for each block. */
    cursor = 0;
    b = 0;
    while (b < bb_nblk) {
        ssa_soff[b] = cursor;
        if (bb_start[b] >= bb_end[b]) { b = b + 1; continue; }
        term = bb_start[b];
        while (term < bb_end[b]) {
            k = h_kind[term];
            if (hi_is_terminator(k)) break;
            term = term + 1;
        }
        if (term < bb_end[b]) {
            i = term + 1;
            while (i < bb_end[b]) {
                if (h_kind[i] != HI_NOP) {
                    fdputs("s12cc: instructions after a block's terminator (fn=", 2);
                    fdputs(hl_cur_fn_dbg ? hl_cur_fn_dbg : "?", 2);
                    fdputs(")\n", 2);
                    exit(1);
                }
                i = i + 1;
            }
            k = h_kind[term];
            if (k == HI_BR) {
                tab_room1((char **)&ssa_succ, (int)sizeof(int), TAB_SSA_SUCC, &ssa_succ_cap, 16384, cursor + 1);
                ssa_succ[cursor] = h_val[term];
                ssa_nsucc[b] = 1;
            } else if (k == HI_BRC) {
                tab_room1((char **)&ssa_succ, (int)sizeof(int), TAB_SSA_SUCC, &ssa_succ_cap, 16384, cursor + 2);
                ssa_succ[cursor] = h_src2[term];
                ssa_succ[cursor + 1] = h_val[term];
                ssa_nsucc[b] = 2;
            } else if (k == HI_JMPTAB) {
                /* Successors = the DISTINCT destination blocks among the
                 * default and every table entry.  Dedup so each edge is
                 * listed once (duplicates would inflate predecessor counts
                 * and break per-predecessor phi-arg matching). */
                int base; int span; int t; int u; int seen; int n;
                base = hjt_base[term];
                span = hjt_span[term];
                n = 0;
                /* default first */
                tab_room1((char **)&ssa_succ, (int)sizeof(int), TAB_SSA_SUCC, &ssa_succ_cap, 16384, cursor + 1);
                ssa_succ[cursor] = h_val[term];
                n = 1;
                t = 0;
                while (t < span) {
                    int tgt;
                    tgt = hjt_target[base + t];
                    seen = 0;
                    u = 0;
                    while (u < n) {
                        if (ssa_succ[cursor + u] == tgt) { seen = 1; break; }
                        u = u + 1;
                    }
                    if (!seen) {
                        tab_room1((char **)&ssa_succ, (int)sizeof(int), TAB_SSA_SUCC, &ssa_succ_cap, 16384, cursor + n + 1);
                        ssa_succ[cursor + n] = tgt;
                        n = n + 1;
                    }
                    t = t + 1;
                }
                ssa_nsucc[b] = n;
            }
        }
        cursor = cursor + ssa_nsucc[b];
        b = b + 1;
    }

    /* Count predecessors (with bounds validation on targets) */
    b = 0;
    while (b < bb_nblk) {
        i = 0;
        while (i < ssa_nsucc[b]) {
            s = ssa_succ[ssa_soff[b] + i];
            if (s >= 0 && s < bb_nblk) {
                ssa_npred[s] = ssa_npred[s] + 1;
                i = i + 1;
            } else {
                /* Invalid target — swap-remove: move the last edge into this
                 * slot and shrink.  Correct for any successor count (1, 2, or
                 * the N of a jump table); order is irrelevant to all readers. */
                ssa_succ[ssa_soff[b] + i] = ssa_succ[ssa_soff[b] + ssa_nsucc[b] - 1];
                ssa_nsucc[b] = ssa_nsucc[b] - 1;
                /* Don't increment i — retry current slot which now has the moved edge */
            }
        }
        b = b + 1;
    }

    /* Compute pred bases */
    total = 0;
    b = 0;
    while (b < bb_nblk) {
        ssa_pbase[b] = total;
        total = total + ssa_npred[b];
        ssa_npred[b] = 0;
        b = b + 1;
    }
    tab_room1((char **)&ssa_pred, (int)sizeof(int), TAB_SSA_PRED, &ssa_pred_cap, 8192, total);

    /* Fill predecessors (with bounds validation) */
    b = 0;
    while (b < bb_nblk) {
        i = 0;
        while (i < ssa_nsucc[b]) {
            s = ssa_succ[ssa_soff[b] + i];
            if (s >= 0 && s < bb_nblk) {
                pb = ssa_pbase[s] + ssa_npred[s];
                ssa_pred[pb] = b;
                ssa_npred[s] = ssa_npred[s] + 1;
            }
            i = i + 1;
        }
        b = b + 1;
    }
}

/* ------------------------------------------------------------ */
/* Step 2: Compute RPO via iterative DFS                        */
/* ------------------------------------------------------------ */

static void ssa_compute_rpo(void) {
    int top;
    int b;
    int i;
    int s;
    int post_n;

    b = 0;
    while (b < bb_nblk) {
        ssa_vis[b] = 0;
        ssa_rpo[b] = -1;
        b = b + 1;
    }
    post_n = 0;

    top = 0;
    ssa_rblk[0] = 0;
    ssa_rci[0] = 0;
    ssa_vis[0] = 1;

    while (top >= 0) {
        b = ssa_rblk[top];
        i = ssa_rci[top];
        if (i < ssa_nsucc[b]) {
            ssa_rci[top] = i + 1;
            s = ssa_succ[ssa_soff[b] + i];
            if (!ssa_vis[s]) {
                ssa_vis[s] = 1;
                top = top + 1;
                if (top >= hir_blk_cap) {
                    fdputs("s12cc: RPO DFS stack overflow\n", 2);
                    exit(1);
                }
                ssa_rblk[top] = s;
                ssa_rci[top] = 0;
            }
        } else {
            ssa_post[post_n] = b;
            post_n = post_n + 1;
            top = top - 1;
        }
    }

    /* Reverse post-order = reversed post_order */
    ssa_rpo_cnt = post_n;
    i = 0;
    while (i < post_n) {
        ssa_rpo_ord[i] = ssa_post[post_n - 1 - i];
        ssa_rpo[ssa_rpo_ord[i]] = i;
        i = i + 1;
    }
}

/* ------------------------------------------------------------ */
/* Step 3: Compute immediate dominators (Cooper-Harvey-Kennedy)  */
/* ------------------------------------------------------------ */

static int ssa_intersect(int b1, int b2) {
    int guard;
    guard = 0;
    while (b1 != b2) {
        while (ssa_rpo[b1] > ssa_rpo[b2]) {
            if (b1 == ssa_idom[b1]) return b1; /* at root */
            b1 = ssa_idom[b1];
        }
        while (ssa_rpo[b2] > ssa_rpo[b1]) {
            if (b2 == ssa_idom[b2]) return b2; /* at root */
            b2 = ssa_idom[b2];
        }
        guard = guard + 1;
        if (guard > bb_nblk) return 0; /* bail to entry */
    }
    return b1;
}

/* Number the dominator tree, so that ssa_dominates need not climb it: a
 * block's descendants are the ssa_dsize[b] numbers from ssa_dpre[b].  In
 * reverse postorder a block comes after its dominator. */
static void ssa_number_dtree(void) {
    int b;
    int d;
    int ri;

    b = 0;
    while (b < bb_nblk) {
        ssa_dpre[b] = -1;
        ssa_dsize[b] = 0;
        b = b + 1;
    }
    ri = ssa_rpo_cnt - 1;
    while (ri > 0) {
        b = ssa_rpo_ord[ri];
        ssa_dsize[b] = ssa_dsize[b] + 1;
        d = ssa_idom[b];
        if (d >= 0) ssa_dsize[d] = ssa_dsize[d] + ssa_dsize[b];
        ri = ri - 1;
    }
    ssa_dsize[0] = ssa_dsize[0] + 1;
    ssa_dpre[0] = 0;
    ssa_tmp1[0] = 1;               /* the next number free under each block */
    ri = 1;
    while (ri < ssa_rpo_cnt) {
        b = ssa_rpo_ord[ri];
        d = ssa_idom[b];
        if (d >= 0) {
            ssa_dpre[b] = ssa_tmp1[d];
            ssa_tmp1[d] = ssa_tmp1[d] + ssa_dsize[b];
            ssa_tmp1[b] = ssa_dpre[b] + 1;
        }
        ri = ri + 1;
    }
}

/* Does block a dominate block b?  (A block dominates itself; an
 * unreachable one dominates, and is dominated by, no other.) */
static int ssa_dominates(int a, int b) {
    int a_to_b;
    if (a < 0 || b < 0) return 0;
    if (a == b) return 1;
    a_to_b = ssa_dpre[b] - ssa_dpre[a];
    return a_to_b > 0 && a_to_b < ssa_dsize[a];     /* (no size: unreachable) */
}

static void ssa_compute_idom(void) {
    int changed;
    int ri;
    int b;
    int j;
    int p;
    int new_idom;

    b = 0;
    while (b < bb_nblk) {
        ssa_idom[b] = -1;
        b = b + 1;
    }
    ssa_idom[0] = 0;

    changed = 1;
    while (changed) {
        changed = 0;
        ri = 1;
        while (ri < ssa_rpo_cnt) {
            b = ssa_rpo_ord[ri];
            new_idom = -1;
            j = 0;
            while (j < ssa_npred[b]) {
                p = ssa_pred[ssa_pbase[b] + j];
                if (ssa_idom[p] >= 0) {
                    if (new_idom < 0) {
                        new_idom = p;
                    } else {
                        new_idom = ssa_intersect(new_idom, p);
                    }
                }
                j = j + 1;
            }
            if (new_idom >= 0 && ssa_idom[b] != new_idom) {
                ssa_idom[b] = new_idom;
                changed = 1;
            }
            ri = ri + 1;
        }
    }
    ssa_number_dtree();
}

/* ------------------------------------------------------------ */
/* Step 4: Compute dominance frontiers                           */
/* ------------------------------------------------------------ */

/* One pass of the frontier walk (Cooper, Harvey, Kennedy): fill 0
 * counts each block's entries into ssa_dfc, fill 1 stores them at
 * ssa_dfo, in the same order. */
static void ssa_df_walk(int fill) {
    int b;
    int j;
    int p;
    int runner;

    b = 0;
    while (b < bb_nblk) {
        ssa_dfc[b] = 0;
        ssa_dfst[b] = 0;
        b = b + 1;
    }
    b = 0;
    while (b < bb_nblk) {
        if (ssa_npred[b] < 2) { b = b + 1; continue; }
        if (ssa_idom[b] < 0) { b = b + 1; continue; }
        j = 0;
        while (j < ssa_npred[b]) {
            p = ssa_pred[ssa_pbase[b] + j];
            runner = p;
            while (runner >= 0 && runner != ssa_idom[b]) {
                /* b into DF(runner), once */
                if (ssa_dfst[runner] != b + 1) {
                    ssa_dfst[runner] = b + 1;
                    if (fill) ssa_dfv[ssa_dfo[runner] + ssa_dfc[runner]] = b;
                    ssa_dfc[runner] = ssa_dfc[runner] + 1;
                }
                /* Stop at root (self-dominating entry node) */
                if (runner == ssa_idom[runner]) break;
                runner = ssa_idom[runner];
            }
            j = j + 1;
        }
        b = b + 1;
    }
}

static void ssa_compute_df(void) {
    int b;
    int total;

    ssa_df_walk(0);
    total = 0;
    b = 0;
    while (b < bb_nblk) {
        ssa_dfo[b] = total;
        total = total + ssa_dfc[b];
        b = b + 1;
    }
    if (total > ssa_dfvcap) {
        int cap;
        cap = ssa_dfvcap ? ssa_dfvcap : 4096;
        while (cap < total) cap = cap * 2;
        ssa_dfv = (int *)realloc(ssa_dfv, (unsigned long)cap * sizeof(int));
        if (!ssa_dfv) {
            fdputs("s12cc: out of memory (dominance frontiers)\n", 2);
            exit(1);
        }
        ssa_dfvcap = cap;
    }
    ssa_df_walk(1);
}

/* ------------------------------------------------------------ */
/* Step 5: Find promotable ALLOCAs                               */
/* ------------------------------------------------------------ */

static void ssa_find_promo(void) {
    int i;
    int j;
    int k;
    int a;
    int n2;
    int bad;
    int *ok;

    /* The promo list is rebuilt at the end of this scan; clear it up
     * front so nothing consults the PREVIOUS function's entries. */
    ssa_npromo = 0;
    ok = ssa_alloca_ok;

    /* Mark all allocas as potentially promotable */
    i = 0;
    while (i < hl_nalloca) {
        ok[i] = 1;
        i = i + 1;
    }

    /* A function that calls setjmp keeps its named locals in memory
     * (slot ids are the parser's, one per declaration; 0 is a temp of
     * the lowering's own, which does not live across a statement). */
    ssa_fn_setjmp = 0;
    i = 0;
    while (i < h_ninst) {
        if (h_kind[i] == HI_CALL && ssa_is_setjmp_name(h_name[i])) ssa_fn_setjmp = 1;
        i = i + 1;
    }
    if (ssa_fn_setjmp) {
        i = 0;
        while (i < hl_nalloca) {
            if (hl_aslot[i] != 0) ok[i] = 0;
            i = i + 1;
        }
    }

    /* Every reference to an alloca other than as the address of a LOAD
     * or STORE of its own type takes its address: stored as a value, a
     * call argument, an operand of arithmetic, a phi's argument.  A
     * PUNNED access counts too: `*(unsigned long long *)&d` is a LOAD on
     * d's alloca, so the old scan happily promoted d -- the pun then
     * read a stale slot or a wrong-class register (cc-a64: every such
     * pun returned stack junk; d35_fp_loads).  al_same_rep says which
     * accesses are of the slot's own type.  (An earlier version consulted ssa_promo[] here while
     * it still held the previous function's list, and promoted an
     * escaping alloca whose id collided with a stale entry.) */
    i = 0;
    while (i < h_ninst) {
        k = h_kind[i];
        if (k == HI_NOP) { i = i + 1; continue; }
        n2 = 0;
        while (n2 < hi_nrefs(i)) {
            a = hi_ref(i, n2);
            if (a >= 0 && h_kind[a] == HI_ALLOCA) {
                bad = 1;
                if (hi_ref_is_addr(i, n2) && !h_vol[i])
                    bad = !al_same_rep(h_ty[i], h_ty[a]);
                if (bad) {
                    j = 0;
                    while (j < hl_nalloca) {
                        if (hl_ainst[j] == a) ok[j] = 0;
                        j = j + 1;
                    }
                }
            }
            n2 = n2 + 1;
        }
        i = i + 1;
    }

    /* Diagnostic: print summary so the caller can see find_promo
     * running for every function. */
    if (getenv("CC_X64_PROMO_DEBUG")) {
        int n_rejected = 0;
        int xi = 0;
        while (xi < hl_nalloca) { if (!ok[xi]) n_rejected = n_rejected + 1; xi = xi + 1; }
        fdputs("PROMO_SUMMARY: ninst=", 2); fdputuint(2, h_ninst);
        fdputs(" hl_nalloca=", 2); fdputuint(2, hl_nalloca);
        fdputs(" rejected=", 2); fdputuint(2, n_rejected);
        fdputs("\n", 2);
    }

    /* Diagnostic: dump rejection reasons when CC_X64_PROMO_DEBUG is set.
     * Prints each non-promotable alloca with its inst index plus the
     * first instruction that rejected it.  Correlate with --hir-dump. */
    if (getenv("CC_X64_PROMO_DEBUG")) {
        i = 0;
        while (i < hl_nalloca) {
            if (!ok[i]) {
                int reason_inst = -1;
                int reason_kind = 0;
                char *reason_why = "(?)";
                int xi = 0;
                while (xi < h_ninst) {
                    int xk = h_kind[xi];
                    if (h_src1[xi] == hl_ainst[i] && xk != HI_LOAD && xk != HI_STORE) {
                        reason_inst = xi; reason_kind = xk;
                        reason_why = "src1-non-load-store"; break;
                    }
                    if (h_src2[xi] == hl_ainst[i] &&
                        xk != HI_BR && xk != HI_BRC &&
                        xk != HI_PHI && xk != HI_NOP) {
                        reason_inst = xi; reason_kind = xk;
                        reason_why = "src2"; break;
                    }
                    if ((xk == HI_CALL || xk == HI_CALLP ||
                         xk == HI_A64_DBT_TRAMPOLINE ||
                         xk == HI_X64_DBT_TRAMPOLINE) &&
                        h_cbase[xi] >= 0) {
                        int cj = 0;
                        while (cj < h_val[xi]) {
                            if (h_carg[h_cbase[xi] + cj] == hl_ainst[i]) {
                                reason_inst = xi; reason_kind = xk;
                                reason_why = "call-arg"; break;
                            }
                            cj = cj + 1;
                        }
                        if (reason_inst >= 0) break;
                    }
                    xi = xi + 1;
                }
                fdputs("PROMO_REJECT: ninst=", 2); fdputuint(2, h_ninst);
                fdputs(" alloca i", 2);
                fdputuint(2, hl_ainst[i]);
                fdputs(" off=", 2); fdputuint(2, hl_aoff[i]);
                fdputs(" reason=", 2); fdputs(reason_why, 2);
                if (reason_inst >= 0) {
                    fdputs(" inst=", 2); fdputuint(2, reason_inst);
                    fdputs(" k=", 2); fdputuint(2, reason_kind);
                }
                fdputs("\n", 2);
            }
            i = i + 1;
        }
    }

    /* Collect promotable ALLOCAs */
    ssa_npromo = 0;
    i = 0;
    while (i < hl_nalloca) {
        if (ok[i]) {
            ssa_promo_room(1);
            ssa_promo[ssa_npromo] = hl_ainst[i];
            ssa_npromo = ssa_npromo + 1;
        }
        i = i + 1;
    }
}

/* ------------------------------------------------------------ */
/* Step 6: Build dominator tree children lists                   */
/* ------------------------------------------------------------ */

static void ssa_build_dtree(void) {
    int b;
    int total;
    int p;

    /* Use ssa_tmp1 as cnt[] (static, avoids large stack frame) */
    b = 0;
    while (b < bb_nblk) {
        ssa_tmp1[b] = 0;
        b = b + 1;
    }

    b = 1;
    while (b < bb_nblk) {
        if (ssa_idom[b] >= 0 && ssa_idom[b] != b) {
            ssa_tmp1[ssa_idom[b]] = ssa_tmp1[ssa_idom[b]] + 1;
        }
        b = b + 1;
    }

    total = 0;
    b = 0;
    while (b < bb_nblk) {
        ssa_dtc_base[b] = total;
        ssa_dtc_cnt[b] = 0;
        total = total + ssa_tmp1[b];
        b = b + 1;
    }
    tab_room1((char **)&ssa_dtc, (int)sizeof(int), TAB_SSA_DTC, &ssa_dtc_cap, 8192, total);

    b = 1;
    while (b < bb_nblk) {
        if (ssa_idom[b] >= 0 && ssa_idom[b] != b) {
            p = ssa_idom[b];
            ssa_dtc[ssa_dtc_base[p] + ssa_dtc_cnt[p]] = b;
            ssa_dtc_cnt[p] = ssa_dtc_cnt[p] + 1;
        }
        b = b + 1;
    }
}

/* ------------------------------------------------------------ */
/* Step 7: Insert phi nodes                                      */
/* ------------------------------------------------------------ */

static int ssa_ent_add(int n, int v, int b, int *head) {
    ssa_ent_blk[n] = b;
    ssa_ent_next[n] = head[v];
    head[v] = n;
    return n + 1;
}

static void ssa_insert_phis(void) {
    int v;
    int i;
    int b;
    int d;
    int di;
    int phi;
    int ty;
    int j;
    int wh;
    int wt;
    int k;
    int n;
    int e;

    ssa_phi_base = h_ninst;

    /* the alloca -> variable map, and room for the lists: a store can
     * be on two of them, a read on one */
    ssa_pidx = (int *)malloc((ssa_phi_base + 1) * (int)sizeof(int));
    n = 0;
    i = 0;
    while (i < ssa_phi_base) {
        if (h_kind[i] == HI_LOAD || h_kind[i] == HI_STORE) n = n + 2;
        i = i + 1;
    }
    ssa_ent_blk = (int *)malloc((n + 1) * (int)sizeof(int));
    ssa_ent_next = (int *)malloc((n + 1) * (int)sizeof(int));
    if (!ssa_pidx || !ssa_ent_blk || !ssa_ent_next) {
        fdputs("s12cc: out of memory (SSA)\n", 2);
        exit(1);
    }
    i = 0;
    while (i < ssa_phi_base) { ssa_pidx[i] = -1; i = i + 1; }
    v = 0;
    while (v < ssa_npromo) {
        ssa_pidx[ssa_promo[v]] = v;
        ssa_dhead[v] = -1;
        ssa_uhead[v] = -1;
        ssa_khead[v] = -1;
        ssa_vlast[v] = -1;
        v = v + 1;
    }
    ssa_npidx = ssa_phi_base;

    /* The stores' blocks, from every store (as minimal SSA had them) */
    e = 0;
    i = 0;
    while (i < ssa_phi_base) {
        if (h_kind[i] == HI_STORE) {
            v = ssa_find_promo_idx(h_src1[i]);
            if (v >= 0) e = ssa_ent_add(e, v, h_blk[i], ssa_dhead);
        }
        i = i + 1;
    }
    /* The upward-exposed reads, from what ssa_rename will see: each
     * block up to its first terminator */
    b = 0;
    while (b < bb_nblk) {
        i = bb_start[b];
        while (i < bb_end[b]) {
            k = h_kind[i];
            if (k == HI_LOAD || k == HI_STORE) {
                v = ssa_find_promo_idx(h_src1[i]);
                if (v >= 0) {
                    if (k == HI_STORE) {
                        if (ssa_vlast[v] != b) e = ssa_ent_add(e, v, b, ssa_khead);
                        ssa_vlast[v] = b;
                    } else if (ssa_vlast[v] != b) e = ssa_ent_add(e, v, b, ssa_uhead);
                }
            }
            i = i + 1;
            if (hi_is_terminator(k)) break;
        }
        b = b + 1;
    }

    /* Stamps, so nothing is cleared per variable -- ssa_tmp2: v + 1,
     * the block has v's phi (-(v + 1) while liveness runs: it stores v);
     * ssa_tmp3: v + 1, it stores v or has its phi (on the worklist once);
     * ssa_live: v + 1, v is live into it. */
    b = 0;
    while (b < bb_nblk) {
        ssa_tmp2[b] = 0;
        ssa_tmp3[b] = 0;
        ssa_live[b] = 0;
        b = b + 1;
    }

    v = 0;
    while (v < ssa_npromo) {
        ty = h_ty[ssa_promo[v]];
        /* never read before a store in the same block: no phi is used */
        if (ssa_uhead[v] < 0) { v = v + 1; continue; }

        /* the worklist: the blocks storing v */
        wh = 0;
        wt = 0;
        e = ssa_dhead[v];
        while (e >= 0) {
            b = ssa_ent_blk[e];
            if (ssa_tmp3[b] != v + 1) {
                ssa_tmp3[b] = v + 1;
                ssa_tmp1[wt] = b;
                wt = wt + 1;
            }
            e = ssa_ent_next[e];
        }

        /* v is live into the blocks that read it first, and from there
         * back through each predecessor that does not store it */
        e = ssa_khead[v];
        while (e >= 0) { ssa_tmp2[ssa_ent_blk[e]] = -(v + 1); e = ssa_ent_next[e]; }
        n = 0;
        e = ssa_uhead[v];
        while (e >= 0) {
            b = ssa_ent_blk[e];
            if (ssa_live[b] != v + 1) {
                ssa_live[b] = v + 1;
                ssa_lwl[n] = b;
                n = n + 1;
            }
            e = ssa_ent_next[e];
        }
        k = 0;
        while (k < n) {
            b = ssa_lwl[k];
            k = k + 1;
            j = 0;
            while (j < ssa_npred[b]) {
                d = ssa_pred[ssa_pbase[b] + j];
                if (ssa_live[d] != v + 1 && ssa_tmp2[d] != -(v + 1)) {
                    ssa_live[d] = v + 1;
                    ssa_lwl[n] = d;
                    n = n + 1;
                }
                j = j + 1;
            }
        }

        /* the iterated frontier, where v is live: the phi blocks, in
         * the order found (ssa_lwl, free again once liveness is done) */
        n = 0;
        while (wh < wt) {
            b = ssa_tmp1[wh];
            wh = wh + 1;
            di = 0;
            while (di < ssa_dfc[b]) {
                d = ssa_dfv[ssa_dfo[b] + di];
                if (ssa_tmp2[d] != v + 1 && ssa_live[d] == v + 1 && ssa_rpo[d] >= 0) {
                    ssa_tmp2[d] = v + 1;
                    ssa_lwl[n] = d;
                    n = n + 1;
                    if (ssa_tmp3[d] != v + 1) {
                        ssa_tmp3[d] = v + 1;
                        ssa_tmp1[wt] = d;
                        wt = wt + 1;
                    }
                }
                di = di + 1;
            }
        }

        /* A variable live through a function far past the inliner's block
         * budget, merging at hundreds of blocks, stays in memory: one
         * load a read, one store a write.  Promoted, each of its phis
         * spilled, and every edge into each copied it frame slot to frame
         * slot -- salvoend at 128KB chunks: ~92 such variables (the
         * dispatch loop's state), 32K phis, 269K copies through the stack,
         * most of its 3M instructions.  No hand-written function in the
         * gates comes near the block count. */
        if (bb_nblk > SSA_DEMOTE_BLOCKS && n > SSA_DEMOTE_PHIS) {
            ssa_pidx[ssa_promo[v]] = -1;
            v = v + 1;
            continue;
        }

        k = 0;
        while (k < n) {
            d = ssa_lwl[k];
            k = k + 1;
            /* Emit PHI, pre-allocate arg slots */
            phi = hi_emit(HI_PHI, ty, -1, -1, v, NULL);
            h_blk[phi] = d;
            h_pbase[phi] = h_nparg;
            h_pcnt[phi] = ssa_npred[d];
            hir_parg_room(ssa_npred[d]);
            j = 0;
            while (j < ssa_npred[d]) {
                h_pblk[h_nparg] = ssa_pred[ssa_pbase[d] + j];
                h_pval[h_nparg] = -1;
                h_nparg = h_nparg + 1;
                j = j + 1;
            }
        }
        v = v + 1;
    }
    free(ssa_ent_blk);
    free(ssa_ent_next);

    /* Build PHI lists per block for fast lookup in ssa_rename.  A late
     * pass (ssa_sroa_late) keeps the first construction's phis on the
     * lists and adds its own in front of them. */
    b = 0;
    while (b < bb_nblk && !ssa_late) { ssa_phi_head[b] = -1; b = b + 1; }
    i = ssa_phi_base;
    while (i < h_ninst) {
        if (h_kind[i] == HI_PHI) {
            b = h_blk[i];
            ssa_phi_next[i] = ssa_phi_head[b];
            ssa_phi_head[b] = i;
        }
        i = i + 1;
    }
}

/* ------------------------------------------------------------ */
/* Step 8: Rename variables (iterative DFS on domtree)           */
/* ------------------------------------------------------------ */

static void ssa_vpush(int v, int val) {
    if (ssa_plog_n >= ssa_plog_cap) {
        if (ssa_plog_cap == 0) {
            tab_add((char **)&ssa_plog, (int)sizeof(int), TAB_SSA_PLOG, 0);
            tab_add((char **)&ssa_pval, (int)sizeof(int), TAB_SSA_PLOG, 0);
            tab_add((char **)&ssa_pprev, (int)sizeof(int), TAB_SSA_PLOG, 0);
        }
        tab_grow(TAB_SSA_PLOG, &ssa_plog_cap, 8192, ssa_plog_n + 1);
    }
    ssa_plog[ssa_plog_n] = v;
    ssa_pval[ssa_plog_n] = val;
    ssa_pprev[ssa_plog_n] = ssa_vtop[v];
    ssa_vtop[v] = ssa_plog_n;
    ssa_plog_n = ssa_plog_n + 1;
}

static int ssa_vcur(int v) {
    if (ssa_vtop[v] < 0) return -1;
    return ssa_pval[ssa_vtop[v]];
}

static void ssa_rename(void) {
    int top;
    int b;
    int ci;
    int nch;
    int child;
    int i;
    int k;
    int v;
    int val;
    int si;
    int s;
    int j;
    int phi_v;

    /* Init variable stacks: all start with undef (-1) */
    v = 0;
    while (v < ssa_npromo) {
        ssa_vtop[v] = -1;            /* the undefined value */
        v = v + 1;
    }
    ssa_plog_n = 0;

    /* DFS from entry block */
    top = 0;
    ssa_rblk[0] = 0;
    ssa_rci[0] = -1;
    ssa_rmark[0] = 0;

    while (top >= 0) {
        b = ssa_rblk[top];
        ci = ssa_rci[top];

        if (ci == -1) {
            /* First visit: process block b */
            ssa_rmark[top] = ssa_plog_n;

            /* Process PHI nodes in block b (they define the variable) */
            i = ssa_phi_head[b];
            while (i >= 0) {
                phi_v = h_val[i];
                if (i >= ssa_phi_base) ssa_vpush(phi_v, i);
                i = ssa_phi_next[i];
            }

            /* Process regular instructions (stop at first terminator
               to avoid processing dead code after goto/break/return) */
            i = bb_start[b];
            while (i < bb_end[b]) {
                k = h_kind[i];
                if (k == HI_LOAD) {
                    v = ssa_find_promo_idx(h_src1[i]);
                    if (v >= 0) {
                        val = ssa_vcur(v);
                        h_kind[i] = HI_COPY;
                        h_src1[i] = val;
                    }
                } else if (k == HI_STORE) {
                    v = ssa_find_promo_idx(h_src1[i]);
                    if (v >= 0) {
                        ssa_vpush(v, h_src2[i]);
                        h_kind[i] = HI_NOP;
                    }
                }
                if (hi_is_terminator(k)) {
                    i = i + 1;
                    break;
                }
                i = i + 1;
            }

            /* Fill phi args in successors */
            si = 0;
            while (si < ssa_nsucc[b]) {
                s = ssa_succ[ssa_soff[b] + si];
                i = ssa_phi_head[s];
                while (i >= 0) {
                    /* A phi from before SSA construction (i < ssa_phi_base:
                     * a ?: or && the lowering joined itself) has no variable
                     * behind it -- its h_val is not a promoted-variable index,
                     * and looking it up read ssa_vtop out of bounds.  The
                     * value was never used, but the read faulted the
                     * compiler on SLOW-32 (cfuzz seed 40: a 64-bit ?: before
                     * a switch). */
                    if (i < ssa_phi_base) { i = ssa_phi_next[i]; continue; }
                    phi_v = h_val[i];
                    val = ssa_vcur(phi_v);
                    /* Find this pred's slot in phi args */
                    j = 0;
                    while (j < h_pcnt[i] && i >= ssa_phi_base) {
                        if (h_pblk[h_pbase[i] + j] == b) {
                            h_pval[h_pbase[i] + j] = val;
                        }
                        j = j + 1;
                    }
                    i = ssa_phi_next[i];
                }
                si = si + 1;
            }

            ssa_rci[top] = 0;
        } else {
            nch = ssa_dtc_cnt[b];
            if (ci < nch) {
                child = ssa_dtc[ssa_dtc_base[b] + ci];
                ssa_rci[top] = ci + 1;
                top = top + 1;
                if (top >= hir_blk_cap) {
                    fdputs("s12cc: SSA DFS stack overflow\n", 2);
                    exit(1);
                }
                ssa_rblk[top] = child;
                ssa_rci[top] = -1;
            } else {
                /* Backtrack: pop variable stacks */
                while (ssa_plog_n > ssa_rmark[top]) {
                    ssa_plog_n = ssa_plog_n - 1;
                    v = ssa_plog[ssa_plog_n];
                    ssa_vtop[v] = ssa_pprev[ssa_plog_n];
                }
                top = top - 1;
            }
        }
    }
    /* the alloca map ssa_insert_phis made is for this construction only */
    free(ssa_pidx);
    ssa_pidx = NULL;
    ssa_npidx = 0;
}

/* ------------------------------------------------------------ */
/* Main entry point                                              */
/* ------------------------------------------------------------ */


/* =================================================================
 * Pair-alloca splitting (DIVERGENCE: SLOW-32 targets only)
 *
 * On SLOW-32, hir_lower reads a double or long long local as two
 * TY_INT word accesses: LOAD [A] for the lo half and LOAD [ADDI(A,4)]
 * for the hi half.  ssa_find_promo sees the ADDI as address-taken and
 * the width mismatch as a pun, so no 8-byte local was ever promoted
 * -- every fp64 operation in a C loop reloaded and re-stored both
 * halves through the frame, and the register allocator's pair
 * machinery (which took LINPACK-F77 to 1.048x clang) never saw C
 * doubles at all.
 *
 * Split each conforming 8-byte alloca into two independent TY_INT
 * allocas: A keeps the lo half (retyped), a fresh sibling at
 * offset+4 takes the hi half, the ADDI(+4) nodes' loads and stores
 * are redirected to the sibling and the ADDIs NOPed.  The existing
 * scalar mem2reg then promotes both halves, phis form per word, and
 * ra_build_pairs pairs them back up at every fp64 pseudo-call.
 *
 * Conformity: every reference to A must be a LOAD/STORE of size 4 at
 * displacement 0, or an ADDI(A, 4) whose own uses are all such
 * LOAD/STOREs.  Any other use -- address passed to a call, stored as
 * a value, referenced by a phi, a different displacement -- rejects
 * the alloca untouched.  The x64/a64 crosses share this file but
 * lower 8-byte locals natively; they leave ssa_split_pairs unset.
 * ================================================================= */
static int ssa_split_pairs;

/* what the splitter knows of each instruction and alloca: */
static int *sp_home;            /* inst -> the alloca (hl_ainst's index) whose lo or
                                 * hi address it is, -1 if neither */
static char *sp_hi;             /* inst -> 1 for a hi address, ADDI(A, 4) */
static int *sp_nhi;             /* alloca -> its hi addresses, -1 once refused */
static int sp_n;                /* the instructions there were to begin with */

/* The use of v is one no half can have: refuse v's alloca.  hi says which
 * addresses are being judged. */
static void sp_refuse(int v, int hi) {
    if (v < 0 || v >= sp_n || sp_home[v] < 0 || sp_hi[v] != hi) return;
    if (sp_nhi[sp_home[v]] >= 0 && getenv("HIR_RA_DEBUG")) {
        fdputs("PAIRSPLIT refused alloca=", 2);
        fdputuint(2, (unsigned)hl_ainst[sp_home[v]]);
        fdputc(10, 2);
    }
    sp_nhi[sp_home[v]] = -1;
}

/* Judge instruction i's uses of the lo addresses (hi 0) or the hi ones (1) */
static void sp_judge(int i, int hi) {
    int k;
    int q;
    int v;
    k = h_kind[i];
    v = h_src1[i];
    if (v >= 0 && v < sp_n && v != i && sp_home[v] >= 0 && sp_hi[v] == hi) {
        if ((k == HI_LOAD || k == HI_STORE) && ty_size(h_ty[i]) == 4 &&
            !ty_is_fp(h_ty[i]) && h_val[i] == 0) {
            /* an access to that half */
        } else if (!hi && k == HI_ADDI && h_val[i] == 4) {
            sp_home[i] = sp_home[v];
            sp_hi[i] = 1;
            if (sp_nhi[sp_home[v]] >= 0) {
                sp_nhi[sp_home[v]] = sp_nhi[sp_home[v]] + 1;
                if (sp_nhi[sp_home[v]] > 256) sp_refuse(v, hi);
            }
        } else {
            sp_refuse(v, hi);
        }
    }
    if (k != HI_BR && k != HI_BRC && k != HI_PHI && h_src2[i] != i)
        sp_refuse(h_src2[i], hi);
    if ((k == HI_CALL || k == HI_CALLP || k == HI_A64_DBT_TRAMPOLINE ||
         k == HI_X64_DBT_TRAMPOLINE) && h_cbase[i] >= 0) {
        q = 0;
        while (q < h_val[i]) { sp_refuse(h_carg[h_cbase[i] + q], hi); q = q + 1; }
    }
    if (k == HI_PHI && h_pbase[i] >= 0) {
        q = 0;
        while (q < h_pcnt[i]) { sp_refuse(h_pval[h_pbase[i] + q], hi); q = q + 1; }
    }
}

/* (The function is read a fixed number of times, not once for each local:
 * a machine-written one has thousands of both.  selfhost ISSUES-152) */
static void ssa_split_pair_allocas(void) {
    int j;
    int i;
    int k;
    int v;
    int a_inst;
    int ah;
    int na;
    int any;
    int *half;                  /* alloca -> its hi half's, -1 if not split */

    na = hl_nalloca;
    any = 0;
    j = 0;
    while (j < na && !any) {
        a_inst = hl_ainst[j];
        if (a_inst >= 0 && h_kind[a_inst] == HI_ALLOCA &&
            ty_size(h_ty[a_inst]) == 8 && !ty_is_struct(h_ty[a_inst])) any = 1;
        j = j + 1;
    }
    if (!any) return;

    sp_n = h_ninst;
    sp_home = (int *)malloc((unsigned)sp_n * sizeof(int));
    sp_hi = (char *)malloc((unsigned)sp_n);
    sp_nhi = (int *)malloc((unsigned)na * sizeof(int));
    half = (int *)malloc((unsigned)na * sizeof(int));
    if (!sp_home || !sp_hi || !sp_nhi || !half) {
        fdputs("s12cc: out of memory\n", 2);
        exit(1);
    }
    i = 0;
    while (i < sp_n) { sp_home[i] = -1; sp_hi[i] = 0; i = i + 1; }
    j = 0;
    while (j < na) {
        half[j] = -1;
        sp_nhi[j] = -1;
        a_inst = hl_ainst[j];
        if (a_inst >= 0 && h_kind[a_inst] == HI_ALLOCA && sp_home[a_inst] < 0 &&
            ty_size(h_ty[a_inst]) == 8 && !ty_is_struct(h_ty[a_inst])) {
            sp_home[a_inst] = j;
            sp_nhi[j] = 0;
        }
        j = j + 1;
    }
    /* The hi addresses must feed only word loads and stores: they are
     * judged when all of them are known. */
    k = 0;
    while (k < 2) {
        i = 0;
        while (i < sp_n) {
            if (h_kind[i] != HI_NOP) sp_judge(i, k);
            i = i + 1;
        }
        k = k + 1;
    }

    j = 0;
    while (j < na) {
        if (sp_nhi[j] < 0) { j = j + 1; continue; }
        a_inst = hl_ainst[j];
        hl_alloca_room(1);

        /* Mint the hi-half alloca (same 8-byte slot, upper word). */
        hir_inst_room(1);
        ah = h_ninst;
        h_kind[ah] = HI_ALLOCA;
        h_ty[ah] = TY_INT;
        h_src1[ah] = -1;
        h_src2[ah] = -1;
        h_val[ah] = hl_aoff[j] + 4;
        h_name[ah] = 0;
        h_blk[ah] = h_blk[a_inst];
        h_cbase[ah] = -1;
        h_pbase[ah] = -1;
        h_pcnt[ah] = 0;
        h_ld_ro[ah] = 0;
        h_no_remat[ah] = 0;
        h_ninst = h_ninst + 1;
        hl_aoff[hl_nalloca] = hl_aoff[j] + 4;
        hl_aslot[hl_nalloca] = hl_aslot[j];     /* the half of a named local is that local's (ssa_find_promo asks) */
        hl_ainst[hl_nalloca] = ah;
        hl_nalloca = hl_nalloca + 1;

        h_ty[a_inst] = TY_INT;
        half[j] = ah;
        j = j + 1;
    }

    i = 0;
    while (i < sp_n) {
        v = h_src1[i];
        if ((h_kind[i] == HI_LOAD || h_kind[i] == HI_STORE) &&
            v >= 0 && v < sp_n && sp_hi[v] && half[sp_home[v]] >= 0)
            h_src1[i] = half[sp_home[v]];
        i = i + 1;
    }
    i = 0;
    while (i < sp_n) {
        if (sp_hi[i] && half[sp_home[i]] >= 0) {
            h_kind[i] = HI_NOP;
            h_src1[i] = -1;
            h_src2[i] = -1;
        }
        i = i + 1;
    }
    free(sp_home);
    free(sp_hi);
    free(sp_nhi);
    free(half);
}

/* =================================================================
 * Late scalar replacement of small local arrays (SLOW-32 only)
 *
 * `unsigned char s[16]` indexed by an unrolled loop's counter is
 * s[i] with i a variable when SSA is first built, so ssa_find_promo
 * sees ADD(A, i) and keeps the array in the frame.  Once hir_opt has
 * folded the counter, every access is LOAD/STORE [ADDI(A, c)], and
 * the array is sixteen independent bytes that only happen to live
 * next to each other: AES's state went to memory and back sixteen
 * times a round.
 *
 * ssa_sroa_late runs after hir_opt.  An alloca qualifies when every
 * use of it, or of an ADDI chain off it, is the address of a LOAD or
 * STORE at displacement 0, the accesses at each offset agree on type,
 * and no two overlap.  Each offset becomes its own alloca (the
 * original keeps offset 0), the ADDIs are NOPed, and phis and renaming
 * run again for the new allocas alone: ssa_late keeps the first
 * construction's phis where they are.  The caller reruns hir_opt.
 * Anything else -- an address passed to a call, stored, merged by a
 * phi, an access past SSA_SR_MAXB -- leaves the alloca alone.  A
 * function that calls setjmp keeps its locals in memory, as
 * ssa_find_promo does.
 * ================================================================= */
#define SSA_SR_MAXB 128
#define SSA_SR_MAXN 128
static int ssa_sr_node[SSA_SR_MAXN];    /* the alloca and the ADDIs off it */
static int ssa_sr_noff[SSA_SR_MAXN];
static int ssa_sr_fty[SSA_SR_MAXB];     /* access type of the field at this offset */
static int ssa_sr_cov[SSA_SR_MAXB];     /* 1 + offset of the field covering this byte */
static int ssa_sr_fa[SSA_SR_MAXB];      /* the field's alloca */

static char *ssa_sr_flag;  /* per alloca: 1 accessed, 2 refused */

/* This module's tables, grown with the function's blocks and
 * instructions (hir_tab_add, hir.h): registered once, before any
 * block of the first function is made. */
static int ssa_tables_done;
static void ssa_tables(void) {
    if (ssa_tables_done) return;
    ssa_tables_done = 1;
    hir_blk_table((char **)&ssa_nsucc, (int)sizeof(int));
    hir_blk_table((char **)&ssa_soff, (int)sizeof(int));
    hir_blk_table((char **)&ssa_pbase, (int)sizeof(int));
    hir_blk_table((char **)&ssa_npred, (int)sizeof(int));
    hir_blk_table((char **)&ssa_rpo, (int)sizeof(int));
    hir_blk_table((char **)&ssa_rpo_ord, (int)sizeof(int));
    hir_blk_table((char **)&ssa_dpre, (int)sizeof(int));
    hir_blk_table((char **)&ssa_dsize, (int)sizeof(int));
    hir_blk_table((char **)&ssa_idom, (int)sizeof(int));
    hir_blk_table((char **)&ssa_dfo, (int)sizeof(int));
    hir_blk_table((char **)&ssa_dfc, (int)sizeof(int));
    hir_blk_table((char **)&ssa_dfst, (int)sizeof(int));
    hir_blk_table((char **)&ssa_phi_head, (int)sizeof(int));
    hir_blk_table((char **)&ssa_dtc_base, (int)sizeof(int));
    hir_blk_table((char **)&ssa_dtc_cnt, (int)sizeof(int));
    hir_blk_table((char **)&ssa_vis, (int)sizeof(int));
    hir_blk_table((char **)&ssa_post, (int)sizeof(int));
    hir_blk_table((char **)&ssa_tmp1, (int)sizeof(int));
    hir_blk_table((char **)&ssa_tmp2, (int)sizeof(int));
    hir_blk_table((char **)&ssa_tmp3, (int)sizeof(int));
    tab_add((char **)&ssa_alloca_ok, (int)sizeof(int), TAB_HL_ALLOCA, hl_alloca_cap);
    hir_blk_table((char **)&ssa_rblk, (int)sizeof(int));
    hir_blk_table((char **)&ssa_rci, (int)sizeof(int));
    hir_blk_table((char **)&ssa_rmark, (int)sizeof(int));
    hir_blk_table((char **)&ssa_live, (int)sizeof(int));
    hir_blk_table((char **)&ssa_lwl, (int)sizeof(int));
    hir_inst_table((char **)&ssa_phi_next, (int)sizeof(int));
    hir_inst_table((char **)&ssa_sr_flag, (int)sizeof(char));
}

/* One pass over the function to find the allocas worth checking one
 * at a time: those with a field access and no use that refuses them.
 * Roots and offsets are al_roots' (hir_alias.h). */
static void ssa_sr_mark(int v, int ok_use) {
    int r;
    if (v < 0 || v >= al_n) return;
    r = al_root[v];
    if (r < 0) return;
    if (!ok_use) ssa_sr_flag[r] = 2;
    else if (ssa_sr_flag[r] == 0) ssa_sr_flag[r] = 1;
}

static void ssa_sr_filter(void) {
    int i;
    int k;
    int n;
    al_roots();
    i = 0;
    while (i < al_n) { ssa_sr_flag[i] = 0; i = i + 1; }
    i = 0;
    while (i < al_n) {
        if (al_is_step(i) && (al_roff[i] < 0 || al_roff[i] >= SSA_SR_MAXB))
            ssa_sr_flag[al_root[i]] = 2;
        i = i + 1;
    }
    i = 0;
    while (i < al_n) {
        k = h_kind[i];
        /* a step's operands are accounted for by the root it derives */
        if (k == HI_NOP || al_is_step(i)) { i = i + 1; continue; }
        n = 0;
        while (n < hi_nrefs(i)) {
            ssa_sr_mark(hi_ref(i, n), hi_ref_is_addr(i, n) && h_val[i] == 0 && !h_vol[i]);
            n = n + 1;
        }
        i = i + 1;
    }
}

static int ssa_sr_find(int n, int inst) {
    int q;
    q = 0;
    while (q < n) {
        if (ssa_sr_node[q] == inst) return q;
        q = q + 1;
    }
    return -1;
}

/* The steps off a: every instruction rooted at it.  0 when there are
 * more than SSA_SR_MAXN or one leaves the field window. */
static int ssa_sr_nodes(int a) {
    int n;
    int i;
    n = 1;
    ssa_sr_node[0] = a;
    ssa_sr_noff[0] = 0;
    i = 0;
    while (i < al_n) {
        if (i != a && al_root[i] == a && h_kind[i] != HI_NOP) {
            if (n >= SSA_SR_MAXN) return 0;
            if (al_roff[i] < 0 || al_roff[i] >= SSA_SR_MAXB) return 0;
            ssa_sr_node[n] = i;
            ssa_sr_noff[n] = al_roff[i];
            n = n + 1;
        }
        i = i + 1;
    }
    return n;
}

/* Every use of the n nodes is a field access that fits; record the
 * fields.  Returns the number of accesses, or -1 to leave a alone. */
static int ssa_sr_check(int n) {
    int i;
    int k;
    int q;
    int m;
    int b;
    int off;
    int sz;
    int nacc;
    b = 0;
    while (b < SSA_SR_MAXB) { ssa_sr_fty[b] = -1; ssa_sr_cov[b] = 0; b = b + 1; }
    nacc = 0;
    i = 0;
    while (i < h_ninst) {
        k = h_kind[i];
        if (k == HI_NOP) { i = i + 1; continue; }
        m = 0;
        while (m < hi_nrefs(i)) {
            q = ssa_sr_find(n, hi_ref(i, m));
            if (q >= 0) {
                if (hi_ref_is_addr(i, m)) {
                    /* a field access: record it */
                    if (h_val[i] != 0) return -1;
                    off = ssa_sr_noff[q];
                    sz = ty_size(h_ty[i]);
                    if (sz <= 0 || off + sz > SSA_SR_MAXB) return -1;
                    if (ssa_sr_fty[off] == -1) {
                        b = off;
                        while (b < off + sz) {
                            if (ssa_sr_cov[b]) return -1;
                            ssa_sr_cov[b] = off + 1;
                            b = b + 1;
                        }
                        ssa_sr_fty[off] = h_ty[i];
                    } else if (ssa_sr_fty[off] != h_ty[i]) {
                        return -1;
                    }
                    nacc = nacc + 1;
                } else if (ssa_sr_find(n, i) < 0) {
                    /* a use that is not a step off the array: stored as
                     * a value, passed, merged, computed with */
                    return -1;
                }
            }
            m = m + 1;
        }
        i = i + 1;
    }
    /* A field must start where its bytes say it does: an access in the
     * middle of another one's bytes was refused above, and a field
     * whose start byte is also covered by an earlier one is too. */
    b = 0;
    while (b < SSA_SR_MAXB) {
        if (ssa_sr_fty[b] != -1 && ssa_sr_cov[b] != b + 1) return -1;
        b = b + 1;
    }
    return nacc;
}

/* Split a (hl_ainst[j]) into one alloca per field. */
static void ssa_sr_split(int j, int n) {
    int a;
    int b;
    int i;
    int q;
    int f;
    a = hl_ainst[j];
    b = 0;
    while (b < SSA_SR_MAXB) {
        ssa_sr_fa[b] = -1;
        if (ssa_sr_fty[b] != -1) {
            if (b == 0) {
                f = a;
            } else {
                hir_inst_room(1);
                f = h_ninst;
                h_kind[f] = HI_ALLOCA;
                h_src1[f] = -1;
                h_src2[f] = -1;
                h_val[f] = hl_aoff[j] + b;
                h_name[f] = 0;
                h_blk[f] = h_blk[a];
                h_cbase[f] = -1;
                h_pbase[f] = -1;
                h_pcnt[f] = 0;
                h_ld_ro[f] = 0;
                h_no_remat[f] = 0;
                h_ninst = h_ninst + 1;
                hl_aoff[hl_nalloca] = hl_aoff[j] + b;
                hl_aslot[hl_nalloca] = hl_aslot[j];
                hl_ainst[hl_nalloca] = f;
                hl_nalloca = hl_nalloca + 1;
            }
            h_ty[f] = ssa_sr_fty[b];
            ssa_sr_fa[b] = f;
            ssa_promo[ssa_npromo] = f;
            ssa_npromo = ssa_npromo + 1;
        }
        b = b + 1;
    }
    i = 0;
    while (i < h_ninst) {
        if ((h_kind[i] == HI_LOAD || h_kind[i] == HI_STORE) && h_src1[i] >= 0) {
            q = ssa_sr_find(n, h_src1[i]);
            if (q >= 0) h_src1[i] = ssa_sr_fa[ssa_sr_noff[q]];
        }
        i = i + 1;
    }
    q = 1;
    while (q < n) {
        i = ssa_sr_node[q];
        h_kind[i] = HI_NOP;
        h_src1[i] = -1;
        h_src2[i] = -1;
        q = q + 1;
    }
}

static int ssa_sroa_late(void) {
    int j;
    int nj;
    int a;
    int n;
    int nf;
    int b;

    if (ssa_fn_setjmp || bb_nblk < 1) return 0;
    ssa_sr_filter();
    ssa_npromo = 0;
    nj = hl_nalloca;
    j = 0;
    while (j < nj) {
        a = hl_ainst[j];
        if (a >= 0 && h_kind[a] == HI_ALLOCA && ssa_sr_flag[a] == 1) {
            n = ssa_sr_nodes(a);
            if (n > 0 && ssa_sr_check(n) > 0) {
                nf = 0;
                b = 0;
                while (b < SSA_SR_MAXB) {
                    if (ssa_sr_fty[b] != -1) nf = nf + 1;
                    b = b + 1;
                }
                hl_alloca_room(nf);
                ssa_promo_room(nf);
                ssa_sr_split(j, n);
            }
        }
        j = j + 1;
    }
    if (ssa_npromo == 0) return 0;

    ssa_build_cfg();
    ssa_compute_rpo();
    ssa_compute_idom();
    ssa_compute_df();
    ssa_build_dtree();
    hl_cur_blk = -1;
    ssa_late = 1;
    ssa_insert_phis();
    ssa_rename();
    ssa_late = 0;
    return 1;
}

/* JMPTAB edges cannot carry phi copies (hir_codegen.h).  Lowering already
 * trampolines C switch fall-through (GitHub issue 64), but a goto into a
 * case -- Ragel `st15:` falling into `case 15:` in lex_next -- is another
 * predecessor that only shows up once the whole function is lowered.
 * Split those table targets: JMPTAB -> trampoline BR -> case, so the
 * case's extra edge is a normal BR and can shuffle.  GitHub issue 75. */
static int ssa_jmptab_split_multi(void) {
    int b;
    int term;
    int k;
    int base;
    int span;
    int t;
    int u;
    int tgt;
    int tramp;
    int saved;
    int changed;
    int seen;

    changed = 0;
    b = 0;
    while (b < bb_nblk) {
        if (bb_start[b] >= 0 && bb_start[b] < bb_end[b]) {
            term = bb_start[b];
            while (term < bb_end[b]) {
                k = h_kind[term];
                if (hi_is_terminator(k)) break;
                term = term + 1;
            }
            if (term < bb_end[b] && h_kind[term] == HI_JMPTAB) {
                base = hjt_base[term];
                span = hjt_span[term];
                t = 0;
                while (t < span) {
                    tgt = hjt_target[base + t];
                    seen = 0;
                    u = 0;
                    while (u < t) {
                        if (hjt_target[base + u] == tgt) { seen = 1; break; }
                        u = u + 1;
                    }
                    if (!seen && tgt >= 0 && tgt < bb_nblk && ssa_npred[tgt] > 1) {
                        tramp = hir_new_block();
                        saved = hl_cur_blk;
                        hl_cur_blk = tramp;
                        bb_start[tramp] = h_ninst;
                        bb_end[tramp] = h_ninst;
                        hi_emit(HI_BR, 0, -1, -1, tgt, NULL);
                        hl_cur_blk = saved;
                        u = t;
                        while (u < span) {
                            if (hjt_target[base + u] == tgt) {
                                hjt_target[base + u] = tramp;
                            }
                            u = u + 1;
                        }
                        changed = 1;
                    }
                    t = t + 1;
                }
            }
        }
        b = b + 1;
    }
    return changed;
}

static void hir_ssa_construct(void) {
    int b;

    if (bb_nblk < 1) {
        ssa_phi_base = h_ninst;
        return;
    }

    if (ssa_split_pairs) ssa_split_pair_allocas();

    ssa_build_cfg();
    if (ssa_jmptab_split_multi()) {
        ssa_build_cfg();
    }

    /* Always init phi linked lists (codegen uses them even with 0 promos).
     * After the JMPTAB split so trampoline blocks are included. */
    b = 0;
    while (b < bb_nblk) { ssa_phi_head[b] = -1; b = b + 1; }

    ssa_compute_rpo();
    ssa_compute_idom();
    ssa_compute_df();
    /* The dominator-tree children are built whether or not anything
     * gets promoted: the allocator's call-site splitting walks them
     * (rs_build's numbering, GitHub issue 67) long after this pass.  They
     * used to be built only past the early return below, so a function
     * with nothing to promote read the previous function's table -- a
     * Fortran CHARACTER function with three RETURN arms (FCVS FM715,
     * CF716) had its result pointer "split" into a copy that two of the
     * arms read without ever having executed it, and f77_strcpy wrote
     * to address 0.  Found by the Fortran front at the 2026-10-11
     * re-sync; latent for C. */
    ssa_build_dtree();
    ssa_find_promo();

    if (ssa_npromo == 0) {
        ssa_phi_base = h_ninst;
        return;
    }

    /* Detach current block so hi_emit during phi insertion
       doesn't corrupt bb_end of the last lowered block */
    hl_cur_blk = -1;
    ssa_insert_phis();
    ssa_rename();
}
