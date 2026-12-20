/* hir_lower.h -- AST to HIR lowering for s12cc
 *
 * Walks each function's AST and emits HIR instructions.
 * Phase A: no SSA, locals accessed via alloca+load/store.
 * Ternary/&&/|| use temp stack slots to merge values.
 */

/* --- Alloca map: fp-offset → HIR instruction --- */
/* Raised from 256 for inlining: every inline instance mints fresh
 * parameter and result slots, so a function with many inlined call
 * sites needs far more entries than a hand-written one.  (dtoa.c hit
 * the old ceiling immediately.)  hl_inl_candidate also refuses to
 * inline once capacity runs low, so exhausting this is a missed
 * optimisation rather than a failed compile. */
/* inlining and unrolling stop growing a function past this many blocks */
#define HL_BLOCK_BUDGET 16384
/* ... and past this many instructions (the tables grow; these are the
 * old ceilings, kept as budgets so a function that big is not made bigger) */
#define HL_INST_BUDGET 262144
/* the function's allocas, grown (tables.h, TAB_HL_ALLOCA).  A fixed
 * 8192 of them stopped salvoend's lowering, and a compiler temporary
 * past them went unregistered -- the wrong-code case
 * hl_emit_temp_alloca's comment describes. */
static int *hl_aoff;
static int *hl_aslot;  /* Node->slot_id; 0 = temp keyed by offset */
static int *hl_atag;   /* the inlined splice it belongs to (hl_inl_tag); 0 = the function's own */
static int *hl_ainst;
static int hl_nalloca;
static int hl_alloca_cap;
/* (slot, offset, splice) -> the first alloca with that key, so a lookup
 * finds what the search of every alloca found, without the search: on
 * xbc's long mains it was quadratic (selfhost ISSUES-120).  Open
 * addressing; hl_apos[i] is where alloca i's key sits, -1 for a later
 * alloca with a key already there (hl_emit_temp_alloca's can repeat). */
static int *hl_ah;      /* alloca index, -1 empty */
static int hl_ah_cap;   /* a power of two, or 0 */
static int hl_ah_n;
static int *hl_apos;

/* room for n more allocas */
static void hl_alloca_room(int n) {
    if (hl_nalloca + n <= hl_alloca_cap) return;
    if (hl_alloca_cap == 0) {
        tab_add((char **)&hl_aoff, (int)sizeof(int), TAB_HL_ALLOCA, 0);
        tab_add((char **)&hl_aslot, (int)sizeof(int), TAB_HL_ALLOCA, 0);
        tab_add((char **)&hl_atag, (int)sizeof(int), TAB_HL_ALLOCA, 0);
        tab_add((char **)&hl_ainst, (int)sizeof(int), TAB_HL_ALLOCA, 0);
        tab_add((char **)&hl_apos, (int)sizeof(int), TAB_HL_ALLOCA, 0);
    }
    tab_grow(TAB_HL_ALLOCA, &hl_alloca_cap, 1024, hl_nalloca + n);
}

/* where the key is in hl_ah, or the empty place it would go */
static int hl_ah_at(int offset, int slot_id, int tag) {
    unsigned x;
    int p;
    int a;
    x = (unsigned)offset * 40503 + (unsigned)slot_id * 9973 + (unsigned)tag * 31;
    x = x ^ (x >> 13);
    p = (int)(x & (unsigned)(hl_ah_cap - 1));
    while (hl_ah[p] >= 0) {
        a = hl_ah[p];
        if (hl_aslot[a] == slot_id && hl_aoff[a] == offset && hl_atag[a] == tag) return p;
        p = (p + 1) & (hl_ah_cap - 1);
    }
    return p;
}

static void hl_ah_grow(void) {
    int i;
    int p;
    if (hl_ah) free(hl_ah);
    hl_ah_cap = hl_ah_cap ? hl_ah_cap * 2 : 1024;
    hl_ah = (int *)malloc((unsigned long)hl_ah_cap * sizeof(int));
    if (!hl_ah) {
        fdputs("s12cc: out of memory (allocas)\n", 2);
        exit(1);
    }
    i = 0;
    while (i < hl_ah_cap) { hl_ah[i] = -1; i = i + 1; }
    i = 0;
    while (i < hl_nalloca) {
        if (hl_apos[i] >= 0) {
            p = hl_ah_at(hl_aoff[i], hl_aslot[i], hl_atag[i]);
            hl_ah[p] = i;
            hl_apos[i] = p;
        }
        i = i + 1;
    }
}

/* alloca i is new: key it, unless an earlier one has its key */
static void hl_ah_note(int i) {
    int p;
    if ((hl_ah_n + 1) * 2 > hl_ah_cap) {
        hl_apos[i] = -1;    /* not keyed yet: grow skips it */
        hl_ah_grow();
    }
    p = hl_ah_at(hl_aoff[i], hl_aslot[i], hl_atag[i]);
    if (hl_ah[p] >= 0) { hl_apos[i] = -1; return; }
    hl_ah[p] = i;
    hl_apos[i] = p;
    hl_ah_n = hl_ah_n + 1;
}

/* a new function: empty the keys the last one left */
static void hl_ah_reset(void) {
    int i;
    i = 0;
    while (i < hl_nalloca) {
        if (hl_apos[i] >= 0) hl_ah[hl_apos[i]] = -1;
        i = i + 1;
    }
    hl_ah_n = 0;
}

/* Temp stack for merge values (&&, ||, ternary), structure returns,
 * inlined frames: compiler temporaries past the parser's locals.  Each
 * lives no longer than the statement that made it, so hl_stmt gives a
 * statement's room back when it ends -- a function of many statements
 * each calling something that returns a structure took a slot per call
 * (xbc's generated programs: a 4,600-line test asked for a 1.5 MB
 * frame and overran its stack).  Not when the function calls setjmp,
 * for the parser's reason: a longjmp can come back into a statement
 * after later ones have run. */
static int hl_temp_stack;
static int hl_keep_temps;       /* 1: the function calls setjmp */
static int hl_temp_max;         /* the deepest hl_temp_stack so far: what hl_func
                                 * leaves in hl_temp_stack, the frame's size so far
                                 * for a backend (cc-a64 sizes its frame from it) */

/* --- Loop break/continue targets --- */
static int *hl_break_blk;
static int *hl_cont_blk;
static int hl_loop_depth;
static int hl_loop_depth_cap;

/* room for need entries (tables.h, TAB_HL_LOOP) */
static void hl_loop_room(int need) {
    if (need <= hl_loop_depth_cap) return;
    if (hl_loop_depth_cap == 0) {
        tab_add((char **)&hl_break_blk, (int)sizeof(int), TAB_HL_LOOP, 0);
        tab_add((char **)&hl_cont_blk, (int)sizeof(int), TAB_HL_LOOP, 0);
    }
    tab_grow(TAB_HL_LOOP, &hl_loop_depth_cap, 64, need);
}

/* a loop's (or a switch's) break and continue targets, pushed: 64 of
 * them were written without a bound */
static void hl_loop_push(int brk, int cont) {
    hl_loop_room(hl_loop_depth + 1);
    hl_break_blk[hl_loop_depth] = brk;
    hl_cont_blk[hl_loop_depth] = cont;
    hl_loop_depth = hl_loop_depth + 1;
}

/* Depth the current inlined body started at (GitHub issue 73): its
 * loops and switches push ABOVE the caller's, so a callee `break`
 * can only see the callee's own targets.  Resetting the depth to 0
 * instead made a callee loop overwrite hl_break_blk[0] -- the
 * caller's outermost loop -- and a caller `break` after the splice
 * jumped to the callee loop's exit (sqlite's balance() hung). */
static int hl_inl_loop_base;
static int hl_inl_sw_base;

/* --- Switch state --- */
/* the case labels of the switches open, outermost first, grown
 * (TAB_HL_CASE; SQLite came within a quarter of the fixed 1024) */
static int *hl_sw_val;
static int *hl_sw_valhi;   /* a case value's HI word, for long long switches */
static int *hl_sw_blk;
static int hl_case_cap;
static int *hl_sw_base;
static int *hl_sw_count;
static int *hl_sw_def;
static int *hl_sw_cur;
static int hl_sw_depth;
static int hl_sw_depth_cap;

/* room for need entries (tables.h, TAB_HL_SWNEST) */
static void hl_sw_room(int need) {
    if (need <= hl_sw_depth_cap) return;
    if (hl_sw_depth_cap == 0) {
        tab_add((char **)&hl_sw_base, (int)sizeof(int), TAB_HL_SWNEST, 0);
        tab_add((char **)&hl_sw_count, (int)sizeof(int), TAB_HL_SWNEST, 0);
        tab_add((char **)&hl_sw_def, (int)sizeof(int), TAB_HL_SWNEST, 0);
        tab_add((char **)&hl_sw_cur, (int)sizeof(int), TAB_HL_SWNEST, 0);
    }
    tab_grow(TAB_HL_SWNEST, &hl_sw_depth_cap, 32, need);
}

static int *hl_sw_ord;
static char *hl_sw_ft;     /* 1 if this case slot is a fall-through target */
static int  *hl_jt_tr_blk; /* trampoline block per unique fall-through dest */
static int  *hl_jt_tr_dst;
static int  hl_jt_ntr;

/* room for case slot i */
static void hl_case_room(int i) {
    if (i < hl_case_cap) return;
    if (hl_case_cap == 0) {
        tab_add((char **)&hl_sw_val, (int)sizeof(int), TAB_HL_CASE, 0);
        tab_add((char **)&hl_sw_valhi, (int)sizeof(int), TAB_HL_CASE, 0);
        tab_add((char **)&hl_sw_blk, (int)sizeof(int), TAB_HL_CASE, 0);
        tab_add((char **)&hl_sw_ord, (int)sizeof(int), TAB_HL_CASE, 0);
        tab_add(&hl_sw_ft, 1, TAB_HL_CASE, 0);
        tab_add((char **)&hl_jt_tr_blk, (int)sizeof(int), TAB_HL_CASE, 0);
        tab_add((char **)&hl_jt_tr_dst, (int)sizeof(int), TAB_HL_CASE, 0);
    }
    tab_grow(TAB_HL_CASE, &hl_case_cap, 256, i + 1);
}

/* --- Jump-table lowering (issue #32) --- */
/* Max span (case-value range hi-lo+1) we will materialise as a jump table.
 * Bounds the .data table size (HL_JT_MAX_SPAN * 4 bytes) and the build
 * buffer below. */
#define HL_JT_MAX_SPAN 1024
static int hl_jt_tgt[HL_JT_MAX_SPAN];   /* per-index target block (build buffer) */

/* --- Goto label map --- */
static int *hl_goto_id;      /* grown (TAB_HL_GOTO) */
static int *hl_goto_blk;
static int *hl_goto_def;  /* the label was lowered: a goto to one that never was is an error */
static int hl_ngoto;
static int hl_goto_cap;

/* --- 64-bit twin-value tracking --- */
/* After hl_expr() for a TY_LLONG expression, hl_hi holds the hi word index.
 * Callers must save hl_hi before calling hl_expr() again. */
static int hl_hi;
static int hl_struct_ret;   /* 1 if current func returns struct via hidden ptr */
static int hl_retptr_alloca; /* alloca index for hidden __retptr param */
static int hl_ret_size;     /* struct return size in bytes */

/* Widen a 32-bit value to 64-bit (sign or zero extend) */
static void hl_widen64(int val, int from_ty, int *out_lo, int *out_hi) {
    int c31;
    *out_lo = val;
    if (from_ty & TY_UNSIGNED) {
        *out_hi = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
    } else {
        c31 = hi_emit(HI_ICONST, TY_INT, -1, -1, 31, NULL);
        *out_hi = hi_emit(HI_SRA, TY_INT, val, c31, 0, NULL);
    }
}

#ifdef S12CC_X64_HOST
/* The 64-bit hosts' counterpart of hl_widen64: an int-class value
 * (int, char, short; not a pointer, which is already 64 bits wide
 * there, and not long long) becomes a full 64-bit register value by
 * SEXT32 / ZEXT32 according to its signedness.  Every place a 32-bit
 * value flows into a 64-bit slot must go through this: a `sub w` or
 * `mov w` leaves the upper half zero, so `int64_t d = -16;`,
 * `d = x;`, `d += x;`, `return x;` from a long long function and a
 * mixed ternary all stored 0x00000000FFFFFFF0 (GitHub issue 82, found
 * when the self-hosted DBT first ran through cc-a64 again). */
static int hl_widen_native64(int val, int from_ty) {
    if (ty_is_llong(from_ty)) return val;
    if (ty_is_ptr(from_ty)) return val;
    if (ty_is_fp(from_ty)) return val;
    if (from_ty & TY_UNSIGNED) return hi_emit(HI_ZEXT32, TY_LLONG, val, -1, 0, NULL);
    return hi_emit(HI_SEXT32, TY_LLONG, val, -1, 0, NULL);
}
#endif

/* Promote a 32-bit value (int or float) to f64 twin pair via helper call.
 * After return, hl_hi holds the hi word. */
static int hl_promote_to_f64(int val, int from_ty);

/* Number of physical params (set by hl_func, used by hl_expr for VA_START) */
static int hl_nparams;

/* Forward declarations */
static int hl_expr(Node *n);
static int hl_addr(Node *n);
static void hl_stmt(Node *n);
/* Used by the inliner before its definition (GitHub issue 71). */
static int hl_narrow(int ty, int lv);

/* --- Helpers --- */

/* =================================================================
 * Function inlining (SLOW-32 and the crosses; gated by hl_inline_max)
 *
 * Not an AST transform: the callee's body AST is LOWERED AGAIN at the
 * call site, with its frame shifted into the caller's.  That buys three
 * things a clone-and-splice would not.  Evaluation order and
 * conditionality are preserved for free -- a call inside `a && f(b)` is
 * lowered where the && already put it, so no call-position whitelist is
 * needed.  No AST cloning means no node renaming and no aliasing
 * hazards.  And the callee's locals become ordinary allocas in the
 * caller's frame, so mem2reg (and ssa_split_pair_allocas for its
 * doubles) promotes them exactly like the caller's own.
 *
 * The frame is relocated by ONE constant shift rather than a
 * per-variable map: reserve locals_size bytes in the caller and map
 * every callee offset to `off - shift`.  Arrays and structs come along
 * without needing their sizes, and 8-alignment survives because the
 * shift is a multiple of 8.
 *
 * `return` inside an inlined body stores to a result slot and branches
 * to a continuation block (hl_inl_ret_blk) instead of emitting HI_RET.
 *
 * Refused: non-statics (DCE cannot drop the out-of-line copy, so a
 * splice is pure duplication), address-taken, varargs, struct
 * parameters or struct return, bodies containing labels or goto
 * (label scoping is per-function), recursion (direct or mutual, via
 * the active stack), anything over budget, and statics whose whole-TU
 * copy count would grow .text (GitHub issue 73).
 *
 * Loops are allowed when the whole-TU rule says the body will vanish.
 * The earlier blanket refusal was measured on LINPACK's daxpy -- a
 * non-static loop kernel with many dynamic iterations, the shape this
 * policy already excludes.  Small one-site statics that happen to
 * contain a loop are the helpers clang -Os deletes and we did not.
 * ================================================================= */
#define HL_INL_MAX_DEPTH 3
static Node *hl_prog;            /* program root; set by the codegen driver */
static int   hl_inline_max;      /* node budget; 0 disables inlining */
/* GitHub issue 73: a static with ONE call site just moves, so it gets
 * its own, larger budget (hl_inl_move_max) -- except into a huge caller
 * (body over hl_inl_huge nodes), where a medium body is refused: the
 * splice there only grows a frame that is already the worst one. */
static int   hl_inl_move_max;    /* budget for ncalls==1 statics */
static int   hl_inl_huge;        /* caller size above which medium bodies are refused */
/* A body this small goes into every site whatever the call count: the
 * splice is about the size of the call it replaces, and the call
 * clobbers every caller-saved register besides. */
static int   hl_inl_tiny;
static int   hl_inl_caller_sz;   /* current function's body size, capped at hl_inl_huge+1 */
static int   hl_inl_depth;
static Node *hl_inl_stack[HL_INL_MAX_DEPTH];
static int   hl_inl_shift;       /* callee frame -> caller frame */
/* Which splice is being lowered (0: none), so its locals' allocas are
 * its own.  Slot ids restart with each function, and once statements
 * give their temporaries back two splices in different statements can
 * be shifted to the same place: callee B's slot 3 would find callee A's
 * alloca, of another type -- two variables on one alloca. */
static int   hl_inl_tag;
static int   hl_inl_serial;      /* splices so far in this function */
static int   hl_inl_ret_blk;     /* continuation block for `return` */
static int   hl_inl_res;         /* result alloca, -1 when void */
static int   hl_inl_res_ty;
static int   hl_inl_direct;      /* 1: single tail return, no slot/cont */
static int   hl_inl_rv;          /* captured return value for direct */
static int   hl_inl_rv_hi;
static int   hl_stat_inlined;
static int   hl_stat_inl_sel;    /* statics selected for whole-TU splice */
static int   hl_stat_inl_direct; /* splices that skipped the result slot */

/* Whole-TU picture, filled by hl_inl_prepare.  Direct ND_CALL counts,
 * address-taken (ND_FUNC_REF and data relocs), and a per-function ok
 * bit: only those statics are spliced, so DCE can drop the body. */
static int   hl_inl_nsym;
static char **hl_inl_name;
static Node **hl_inl_fn;
static int *hl_inl_ncalls;
static char *hl_inl_taken;
static char *hl_inl_recur;
static char *hl_inl_ok;
static int hl_inl_nsym_cap;

/* room for need entries (tables.h, TAB_HL_INLSYM) */
static void hl_inl_room(int need) {
    if (need <= hl_inl_nsym_cap) return;
    if (hl_inl_nsym_cap == 0) {
        tab_add((char **)&hl_inl_name, (int)sizeof(char *), TAB_HL_INLSYM, 0);
        tab_add((char **)&hl_inl_fn, (int)sizeof(Node *), TAB_HL_INLSYM, 0);
        tab_add((char **)&hl_inl_ncalls, (int)sizeof(int), TAB_HL_INLSYM, 0);
        tab_add((char **)&hl_inl_taken, (int)sizeof(char), TAB_HL_INLSYM, 0);
        tab_add((char **)&hl_inl_recur, (int)sizeof(char), TAB_HL_INLSYM, 0);
        tab_add((char **)&hl_inl_ok, (int)sizeof(char), TAB_HL_INLSYM, 0);
    }
    tab_grow(TAB_HL_INLSYM, &hl_inl_nsym_cap, 512, need);
}


/* Callee offsets are relocated by one constant; 0 when not inlining. */
static int hl_map_off(int off) {
    return off - hl_inl_shift;
}

static int hl_get_alloca_id(int offset, int ty, int slot_id) {
    int p;
    if (hl_ah_cap > 0) {
        p = hl_ah_at(offset, slot_id, hl_inl_tag);
        if (hl_ah[p] >= 0) return hl_ainst[hl_ah[p]];
    }
    hl_alloca_room(1);
    hl_aoff[hl_nalloca] = offset;
    hl_aslot[hl_nalloca] = slot_id;
    hl_atag[hl_nalloca] = hl_inl_tag;
    hl_ainst[hl_nalloca] = hi_emit(HI_ALLOCA, ty, -1, -1, offset, NULL);
    hl_nalloca = hl_nalloca + 1;
    hl_ah_note(hl_nalloca - 1);
    return hl_ainst[hl_nalloca - 1];
}

static int hl_get_alloca(int offset, int ty) {
    return hl_get_alloca_id(offset, ty, 0);
}

static int hl_alloc_temp(void) {
    hl_temp_stack = hl_temp_stack + 4;
    return 0 - hl_temp_stack;
}

/* Emit a fresh HI_ALLOCA for a compiler-generated temp (&&/||, ternary,
 * struct return slot, f64 split, etc.) AND register it in hl_ainst so
 * SSA's mem2reg pass can promote it.  Without registration, the alloca
 * was created but invisible to find_promo, leaving every LOAD/STORE on
 * the temp slot unconverted -- the alloca's spill slot then read stack
 * garbage on entry edges where the parallel-copy never fired.
 *
 * Use this everywhere a non-source-level local needs an HI_ALLOCA. */
static int hl_emit_temp_alloca(int ty, int offset) {
    int inst;
    inst = hi_emit(HI_ALLOCA, ty, -1, -1, offset, NULL);
    hl_alloca_room(1);
    hl_aoff[hl_nalloca] = offset;
    hl_aslot[hl_nalloca] = 0;
    hl_atag[hl_nalloca] = hl_inl_tag;
    hl_ainst[hl_nalloca] = inst;
    hl_nalloca = hl_nalloca + 1;
    hl_ah_note(hl_nalloca - 1);
    return inst;
}

/* Type to use for an HIR address expression (pointer arithmetic, alloca
 * results, struct member offsets, etc.).  On 64-bit hosts this MUST be
 * a wide type so the codegen emits 64-bit ADD/SPILL/RELOAD; otherwise
 * the upper 32 bits of stack/heap addresses get dropped.  On 32-bit
 * SLOW-32 native, TY_INT is the right width. */
#ifdef S12CC_X64_HOST
#define HL_ADDR_TY  (TY_PTR | TY_VOID)
#else
#define HL_ADDR_TY  TY_INT
#endif

static int hl_label_block(int label_id) {
    int i;
    i = 0;
    while (i < hl_ngoto) {
        if (hl_goto_id[i] == label_id) return hl_goto_blk[i];
        i = i + 1;
    }
    if (hl_ngoto >= hl_goto_cap) {
        if (hl_goto_cap == 0) {
            tab_add((char **)&hl_goto_id, (int)sizeof(int), TAB_HL_GOTO, 0);
            tab_add((char **)&hl_goto_blk, (int)sizeof(int), TAB_HL_GOTO, 0);
            tab_add((char **)&hl_goto_def, (int)sizeof(int), TAB_HL_GOTO, 0);
        }
        tab_grow(TAB_HL_GOTO, &hl_goto_cap, 512, hl_ngoto + 1);
    }
    hl_goto_id[hl_ngoto] = label_id;
    hl_goto_def[hl_ngoto] = 0;
    hl_goto_blk[hl_ngoto] = hir_new_block();
    hl_ngoto = hl_ngoto + 1;
    return hl_goto_blk[hl_ngoto - 1];
}

static void hl_label_defined(int label_id) {
    int i;
    i = 0;
    while (i < hl_ngoto) {
        if (hl_goto_id[i] == label_id) hl_goto_def[i] = 1;
        i = i + 1;
    }
}

/* A statement that unconditionally transfers control, so the next case
 * label is NOT reached by fall-through from it. */
static int hl_stmt_terminates(Node *s) {
    if (!s) return 0;
    if (s->kind == ND_RETURN) return 1;
    if (s->kind == ND_BREAK) return 1;
    if (s->kind == ND_CONTINUE) return 1;
    if (s->kind == ND_GOTO) return 1;
    return 0;
}

/* A case/default under a CONTROL statement of this list -- a loop or
 * an if, not an inner switch (its labels are its own).  under_ctrl
 * says the list itself is inside one.  A plain compound statement
 * passes the flag through: `case A: { ...; case B: ... }` is
 * sqlite3VdbeExec's OP_ReopenIdx falling into OP_OpenRead, and its
 * 184-case switch was a compare tree for it, ~25 instructions per
 * opcode dispatched against a table's 6.  A label in a block is
 * reached by fall-through from the block, which hl_sw_mark_ft gives a
 * trampoline; a label inside a loop (Duff's device) would make the
 * table an entry into the loop's middle, and that still declines
 * (GitHub issue 51 / test_duff_jt.c). */
static int hl_sw_has_nested_label(Node *cs, int under_ctrl) {
    while (cs) {
        if (cs->kind == ND_CASE || cs->kind == ND_DEFAULT) {
            if (under_ctrl) {
                if (getenv("HIR_SW_DEBUG")) {
                    fdputs("  nested label kind=", 2);
                    fdputuint(2, (unsigned)cs->kind);
                    fdputs(" val=", 2);
                    fdputuint(2, (unsigned)cs->val);
                    fdputc(10, 2);
                }
                return 1;
            }
        } else if (cs->kind == ND_BLOCK) {
            if (cs->body && hl_sw_has_nested_label(cs->body, under_ctrl)) return 1;
        } else if (cs->kind != ND_SWITCH) {
            if (cs->body && hl_sw_has_nested_label(cs->body, 1)) return 1;
            if (cs->els && hl_sw_has_nested_label(cs->els, 1)) return 1;
        }
        cs = cs->next;
    }
    return 0;
}

/* Case labels under a loop or an if (Duff's device) refuse a jump
 * table (GitHub issue 51 / test_duff_jt.c).  Top-level fall-through
 * and labels inside plain blocks take per-case trampolines (GitHub
 * issue 64). */
static int hl_switch_nested_labels(Node *body) {
    if (!body || body->kind != ND_BLOCK) return 1;  /* unknown shape: be safe */
    return hl_sw_has_nested_label(body->body, 0);
}

/* Mark case slots entered by fall-through.  Slots are numbered in
 * hl_sw_prescan's order, so this walk recurses exactly as it does.  At
 * the top level a label follows its predecessor unless that one
 * transfers control; `case A: case B:` is coalesced (one block, no
 * extra edge).  A label inside a nested block is reached from the
 * block's flow and is marked without looking: the trampoline costs one
 * jump on entry from the table, and ssa_jmptab_split_multi would add
 * it anyway once the CFG shows the second predecessor. */
static int hl_sw_ft_idx;
static void hl_sw_mark_ft_walk(Node *s, int depth, int sw_b, int sw_n) {
    Node *prev;
    int seen_label;
    prev = NULL;
    seen_label = 0;
    while (s) {
        if (s->kind == ND_CASE) {
            int coalesced;
            coalesced = (prev && prev->kind == ND_CASE);
            if (hl_sw_ft_idx < sw_n) {
                if (depth > 0) hl_sw_ft[sw_b + hl_sw_ft_idx] = 1;
                else if (seen_label && !coalesced && !hl_stmt_terminates(prev))
                    hl_sw_ft[sw_b + hl_sw_ft_idx] = 1;
            }
            seen_label = 1;
            hl_sw_ft_idx = hl_sw_ft_idx + 1;
        } else if (s->kind == ND_DEFAULT) {
            seen_label = 1;
        } else if (s->kind != ND_SWITCH) {
            if (s->body) hl_sw_mark_ft_walk(s->body, depth + 1, sw_b, sw_n);
            if (s->els) hl_sw_mark_ft_walk(s->els, depth + 1, sw_b, sw_n);
        }
        prev = s;
        s = s->next;
    }
}

static void hl_sw_mark_ft(Node *body, int sw_b, int sw_n) {
    int i;
    i = 0;
    while (i < sw_n) { hl_sw_ft[sw_b + i] = 0; i = i + 1; }
    if (!body || body->kind != ND_BLOCK) return;
    hl_sw_ft_idx = 0;
    hl_sw_mark_ft_walk(body->body, 0, sw_b, sw_n);
}

static int hl_sw_less_val(int a, int b, int is_unsigned) {
    if (is_unsigned) return ((unsigned)a) < ((unsigned)b);
    return a < b;
}

static void hl_sw_sort_cases(int sw_b, int sw_n, int is_unsigned) {
    int i;
    int j;
    int key;
    int keyv;
    int curv;

    i = 0;
    while (i < sw_n) {
        hl_sw_ord[sw_b + i] = sw_b + i;
        i = i + 1;
    }

    i = 1;
    while (i < sw_n) {
        key = hl_sw_ord[sw_b + i];
        keyv = hl_sw_val[key];
        j = i - 1;
        while (j >= 0) {
            curv = hl_sw_val[hl_sw_ord[sw_b + j]];
            if (!hl_sw_less_val(keyv, curv, is_unsigned)) break;
            hl_sw_ord[sw_b + j + 1] = hl_sw_ord[sw_b + j];
            j = j - 1;
        }
        hl_sw_ord[sw_b + j + 1] = key;
        i = i + 1;
    }
}

#ifndef S12CC_X64_HOST
/* A switch on a long long: compare both words of every case.  It
 * dispatched on the LO word with 32-bit case values, so 0x100000001
 * matched case 1 (6.8.4.2p5: the controlling expression keeps its
 * promoted type, and so do the case constants).  A linear chain: long
 * long switches are rare, and the jump table and binary search are
 * 32-bit. */
static void hl_sw_emit_chain64(int lo, int hi, int def_blk, int sw_b, int sw_n) {
    int sw_i;
    int cv;
    int eq_lo;
    int eq_hi;
    int both;
    int next_blk;
    sw_i = 0;
    while (sw_i < sw_n) {
        cv = hi_emit(HI_ICONST, TY_INT, -1, -1, hl_sw_val[sw_b + sw_i], NULL);
        eq_lo = hi_emit(HI_SEQ, TY_INT, lo, cv, 0, NULL);
        cv = hi_emit(HI_ICONST, TY_INT, -1, -1, hl_sw_valhi[sw_b + sw_i], NULL);
        eq_hi = hi_emit(HI_SEQ, TY_INT, hi, cv, 0, NULL);
        both = hi_emit(HI_AND, TY_INT, eq_lo, eq_hi, 0, NULL);
        next_blk = hir_new_block();
        hi_emit(HI_BRC, 0, both, hl_sw_blk[sw_b + sw_i], next_blk, NULL);
        hl_switch_block(next_blk);
        sw_i = sw_i + 1;
    }
    hi_emit(HI_BR, 0, -1, -1, def_blk, NULL);
}
#endif

static void hl_sw_emit_chain(int lv, int def_blk, int sw_b, int sw_n) {
    int sw_i;
    int cv;
    int cmp;
    int next_blk;

    sw_i = 0;
    while (sw_i < sw_n) {
        cv = hi_emit(HI_ICONST, TY_INT, -1, -1, hl_sw_val[sw_b + sw_i], NULL);
        cmp = hi_emit(HI_SEQ, TY_INT, lv, cv, 0, NULL);
        next_blk = hir_new_block();
        hi_emit(HI_BRC, 0, cmp, hl_sw_blk[sw_b + sw_i], next_blk, NULL);
        hl_switch_block(next_blk);
        sw_i = sw_i + 1;
    }

    hi_emit(HI_BR, 0, -1, -1, def_blk, NULL);
}

static void hl_sw_emit_bsearch(int lv, int def_blk, int lt_kind, int lo, int hi) {
    int mid;
    int idx;
    int c;
    int cv;
    int cmp_eq;
    int cmp_lt;
    int neq_blk;
    int left_blk;
    int right_blk;

    if (lo > hi) {
        hi_emit(HI_BR, 0, -1, -1, def_blk, NULL);
        return;
    }

    mid = lo + (hi - lo) / 2;
    idx = hl_sw_ord[mid];
    c = hl_sw_val[idx];
    cv = hi_emit(HI_ICONST, TY_INT, -1, -1, c, NULL);
    cmp_eq = hi_emit(HI_SEQ, TY_INT, lv, cv, 0, NULL);
    if (lo == hi) {
        hi_emit(HI_BRC, 0, cmp_eq, hl_sw_blk[idx], def_blk, NULL);
        return;
    }

    neq_blk = hir_new_block();
    hi_emit(HI_BRC, 0, cmp_eq, hl_sw_blk[idx], neq_blk, NULL);

    hl_switch_block(neq_blk);
    cv = hi_emit(HI_ICONST, TY_INT, -1, -1, c, NULL);
    cmp_lt = hi_emit(lt_kind, TY_INT, lv, cv, 0, NULL);
    left_blk = hir_new_block();
    right_blk = hir_new_block();
    hi_emit(HI_BRC, 0, cmp_lt, left_blk, right_blk, NULL);

    hl_switch_block(left_blk);
    hl_sw_emit_bsearch(lv, def_blk, lt_kind, lo, mid - 1);

    hl_switch_block(right_blk);
    hl_sw_emit_bsearch(lv, def_blk, lt_kind, mid + 1, hi);
}

/* Try to lower the switch as an O(1) jump table.  Returns 1 if emitted,
 * 0 if it declined (caller falls back to the comparison tree).
 *
 * JMPTAB edges cannot carry phi copies, so every table target must be
 * single-predecessor.  Table holes already route through one trampoline
 * (BR default).  A case entered by fall-through from the previous case
 * gets its own trampoline (GitHub issue 64): the table points at a
 * block that only the JMPTAB reaches, and that block BRs to the real
 * case, which is a normal edge and can carry copies.  Cases that are
 * only reached from the table stay direct, so the common path costs
 * nothing.  A goto into a case (Ragel `st15:` falling into `case 15:`)
 * is a second predecessor that this pass cannot see yet; SSA splits
 * those after the CFG is complete (GitHub issue 75).
 *
 * Emits in the CURRENT block:
 *     idx = lv - lo                  (skipped when lo == 0)
 *     if ((unsigned)idx < span) -> jt_blk else -> def_blk
 *   jt_blk:  JMPTAB idx -> table[idx]
 *   dtramp:  BR def_blk              (only when there are holes)
 *   ctramp:  BR case_blk             (per fall-through case) */
static int hl_sw_emit_jumptable(int lv, int def_blk, int sw_b, int sw_n,
                                Node *body) {
    int i;
    int lo;
    int hi;
    int v;
    int span;
    int idx;
    int span_c;
    int cmp;
    int jt_blk;
    int dtramp;
    int hole_tgt;
    int has_holes;
    unsigned urange;
    int dest;
    int t;
    int tramp;

    lo = hl_sw_val[sw_b];
    hi = lo;
    i = 1;
    while (i < sw_n) {
        v = hl_sw_val[sw_b + i];
        if (v < lo) lo = v;
        if (v > hi) hi = v;
        i = i + 1;
    }
    /* Compute span (hi-lo+1) via unsigned subtraction.  hi >= lo always, so
     * the unsigned difference is the exact mathematical range with no overflow.
     * The signed `hi - lo + 1` is undefined behaviour when the case values
     * straddle the full int range (e.g. both INT_MIN and INT_MAX present);
     * it happens to wrap to <=0 or >HL_JT_MAX_SPAN and so was caught by the old
     * guards, but that relied on two's-complement wrap.  Bailing once urange
     * reaches HL_JT_MAX_SPAN keeps span a small positive int, which also keeps
     * every `hl_jt_tgt[caseval - lo]` index below in [0,span). */
    urange = (unsigned)hi - (unsigned)lo;
    if (getenv("HIR_SW_DEBUG")) {
        fdputs("SWITCH cases=", 2);
        fdputuint(2, (unsigned)sw_n);
        fdputs(" lo=", 2);
        fdputuint(2, (unsigned)lo);
        fdputs(" hi=", 2);
        fdputuint(2, (unsigned)hi);
        fdputc(10, 2);
    }
    if (urange >= (unsigned)HL_JT_MAX_SPAN) {
        if (getenv("HIR_SW_DEBUG")) fdputs("  declined: range\n", 2);
        return 0;  /* too big */
    }
    span = (int)urange + 1;
    if (span > 4 * sw_n) {
        if (getenv("HIR_SW_DEBUG")) fdputs("  declined: sparse\n", 2);
        return 0;                     /* too sparse */
    }

    has_holes = (span > sw_n);
    dtramp = -1;
    hole_tgt = def_blk;
    if (has_holes) {
        dtramp = hir_new_block();
        hole_tgt = dtramp;
    }

    hl_sw_mark_ft(body, sw_b, sw_n);

    /* A coalesced label shares its block with the one before it
     * (hl_sw_prescan).  If that block is a fall-through target then EVERY
     * slot naming it has to go through the trampoline, not just the slot
     * the fall-through lands on.  Marking only the first left
     * `case 0: r++; case 1: case 2: ...` with table[2] pointing straight
     * at the shared block -- a second predecessor reached by a JMPTAB
     * edge, which cannot carry the phi copy -- and f(2) returned 4
     * instead of 2. */
    i = 0;
    while (i < sw_n) {
        if (hl_sw_ft[sw_b + i]) {
            t = 0;
            while (t < sw_n) {
                if (hl_sw_blk[sw_b + t] == hl_sw_blk[sw_b + i]) {
                    hl_sw_ft[sw_b + t] = 1;
                }
                t = t + 1;
            }
        }
        i = i + 1;
    }
    hl_jt_ntr = 0;

    /* Build the per-index target table: holes -> hole trampoline,
     * fall-through cases -> per-case trampoline, others -> case block. */
    i = 0;
    while (i < span) { hl_jt_tgt[i] = hole_tgt; i = i + 1; }
    i = 0;
    while (i < sw_n) {
        dest = hl_sw_blk[sw_b + i];
        tramp = dest;
        if (hl_sw_ft[sw_b + i]) {
            tramp = -1;
            t = 0;
            while (t < hl_jt_ntr) {
                if (hl_jt_tr_dst[t] == dest) { tramp = hl_jt_tr_blk[t]; break; }
                t = t + 1;
            }
            if (tramp < 0) {
                tramp = hir_new_block();
                hl_jt_tr_blk[hl_jt_ntr] = tramp;
                hl_jt_tr_dst[hl_jt_ntr] = dest;
                hl_jt_ntr = hl_jt_ntr + 1;
            }
        }
        hl_jt_tgt[hl_sw_val[sw_b + i] - lo] = tramp;
        i = i + 1;
    }

    /* idx = lv - lo */
    if (lo == 0) {
        idx = lv;
    } else {
        v = hi_emit(HI_ICONST, TY_INT, -1, -1, lo, NULL);
        idx = hi_emit(HI_SUB, TY_INT, lv, v, 0, NULL);
    }

    /* Bounds check, unsigned: idx in [0,span) ? jt_blk : def_blk. */
    span_c = hi_emit(HI_ICONST, TY_INT, -1, -1, span, NULL);
    cmp = hi_emit(HI_SLTU, TY_INT, idx, span_c, 0, NULL);
    jt_blk = hir_new_block();
    hi_emit(HI_BRC, 0, cmp, jt_blk, def_blk, NULL);

    /* Dispatch.  Pass def = -1: all successors come from the table (holes
     * already point at the trampoline), so the JMPTAB adds no spurious
     * edge to def_blk. */
    hl_switch_block(jt_blk);
    hi_emit_jmptab(idx, -1, hl_jt_tgt, span);

    if (has_holes) {
        hl_switch_block(dtramp);
        hi_emit(HI_BR, 0, -1, -1, def_blk, NULL);
    }
    i = 0;
    while (i < hl_jt_ntr) {
        hl_switch_block(hl_jt_tr_blk[i]);
        hi_emit(HI_BR, 0, -1, -1, hl_jt_tr_dst[i], NULL);
        i = i + 1;
    }
    return 1;
}

/* Integer <-> floating-point conversions, every width and signedness.
 *
 * Unsigned sources and destinations used to take the signed
 * conversions, and a cast between long long and float moved the bits
 * across unconverted: (float)(long long)1 was 1.4e-45 and
 * (double)3000000000u was -1294967296.0, on SLOW-32 and on both native
 * hosts alike.  It is how the self-hosted dbt-x64 came to run FCVT.S.L
 * and FCVT.D.WU wrong (tools/dbt/ISSUES.md, DBT-20).
 *
 * HI_FCVT_ItoF carries the source's shape in h_val (HL_CVT_UNS,
 * HL_CVT_64), so a back end need not trust the operand's h_ty; an
 * HI_FCVT_FtoI's own type is its destination's.  On SLOW-32 each
 * conversion touching a register pair is an __fp64_cvt_* call, which
 * the back end emits as a single FCVT. */
#define HL_CVT_UNS 1
#define HL_CVT_64  2

/* append v to the flat call-argument pool -- every writer goes through
 * here: most had no bound at all on the fixed 32768 */
static void hl_carg_push(int v) {
    hir_carg_room(1);
    h_carg[h_ncarg] = v;
    h_ncarg = h_ncarg + 1;
}

static int hl_cvt_call(char *fn, int a, int b, int nargs, int pair_result) {
    int cb;
    int r;
    cb = h_ncarg;
    hl_carg_push(a);
    if (nargs == 2) {
        hl_carg_push(b);
    }
    r = hi_emit(HI_CALL, TY_INT, -1, -1, nargs, fn);
    h_cbase[r] = cb;
    if (pair_result) hl_hi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
    return r;
}

/* val of integer type from_ty to float or double to_ty.  val_hi is a
 * SLOW-32 long long's high word.  A SLOW-32 double result leaves its
 * high word in hl_hi. */
static int hl_int_to_fp(int val, int val_hi, int from_ty, int to_ty) {
    int uns;
    int wide;
    uns = (from_ty & TY_UNSIGNED) != 0;
    wide = ty_is_llong(from_ty);
#ifdef S12CC_NATIVE_F64
    val_hi = (uns ? HL_CVT_UNS : 0) | (wide ? HL_CVT_64 : 0);
    if (ty_is_double(to_ty))
        return hi_emit(HI_FCVT_ItoF, TY_DOUBLE, val, -1, val_hi, NULL);
    return hi_emit(HI_FCVT_ItoF, TY_FLOAT, val, -1, val_hi, NULL);
#else
    if (ty_is_double(to_ty)) {
        if (wide)
            return hl_cvt_call(uns ? "__fp64_cvt_ultoD" : "__fp64_cvt_ltoD",
                               val, val_hi, 2, 1);
        return hl_cvt_call(uns ? "__fp64_cvt_utoD" : "__fp64_cvt_itoD",
                           val, -1, 1, 1);
    }
    if (wide)
        return hl_cvt_call(uns ? "__fp64_cvt_ultoF" : "__fp64_cvt_ltoF",
                           val, val_hi, 2, 0);
    return hi_emit(HI_FCVT_ItoF, TY_FLOAT, val, -1, uns ? HL_CVT_UNS : 0, NULL);
#endif
}

/* val of float or double type from_ty (val_hi: a SLOW-32 double's high
 * word) to integer type to_ty.  A SLOW-32 long long result leaves its
 * high word in hl_hi. */
static int hl_fp_to_int(int val, int val_hi, int from_ty, int to_ty) {
#ifdef S12CC_NATIVE_F64
    return hi_emit(HI_FCVT_FtoI, to_ty, val, -1, 0, NULL);
#else
    int uns;
    int wide;
    uns = (to_ty & TY_UNSIGNED) != 0;
    wide = ty_is_llong(to_ty);
    if (ty_is_double(from_ty)) {
        if (wide)
            return hl_cvt_call(uns ? "__fp64_cvt_DtoUL" : "__fp64_cvt_DtoL",
                               val, val_hi, 2, 1);
        return hl_cvt_call(uns ? "__fp64_cvt_DtoU" : "__fp64_cvt_DtoI",
                           val, val_hi, 2, 0);
    }
    if (wide)
        return hl_cvt_call(uns ? "__fp64_cvt_FtoUL" : "__fp64_cvt_FtoL",
                           val, -1, 1, 1);
    return hi_emit(HI_FCVT_FtoI, to_ty, val, -1, 0, NULL);
#endif
}

/* a op b in floating type ty (TK_PLUS, TK_MINUS, TK_STAR, TK_SLASH).
 * a_hi/b_hi: a SLOW-32 double's high words; the result's is left in
 * hl_hi. */
static int hl_fp_arith(int op, int a, int a_hi, int b, int b_hi, int ty) {
    int k;
    if (op == TK_PLUS) k = HI_FADD;
    else if (op == TK_MINUS) k = HI_FSUB;
    else if (op == TK_STAR) k = HI_FMUL;
    else k = HI_FDIV;
#ifndef S12CC_NATIVE_F64
    if (ty_is_double(ty)) {
        int cb;
        int r;
        cb = h_ncarg;
        hl_carg_push(a);
        hl_carg_push(a_hi);
        hl_carg_push(b);
        hl_carg_push(b_hi);
        if (k == HI_FADD) r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_add");
        else if (k == HI_FSUB) r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_sub");
        else if (k == HI_FMUL) r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_mul");
        else r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_div");
        h_cbase[r] = cb;
        hl_hi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
        return r;
    }
#endif
    return hi_emit(k, ty_is_double(ty) ? TY_DOUBLE : TY_FLOAT, a, b, 0, NULL);
}

/* Promote an int, long long or float to f64 twin pair via helper call.
 * A long long's high word is read from hl_hi: every caller promotes
 * the operand it has just evaluated.  After return, hl_hi holds the
 * hi word. */
static int hl_promote_to_f64(int val, int from_ty) {
    if (ty_is_float(from_ty))
        return hl_cvt_call("__fp64_cvt_ftoD", val, -1, 1, 1);
    return hl_int_to_fp(val, hl_hi, from_ty, TY_DOUBLE);
}

/* Unsigned 32-bit divide/modulo: SLOW-32 has only signed DIV/REM
 * instructions, so unsigned goes through the platform libcalls
 * (__udivsi3/__umodsi3 in libs32), matching clang.  A signed rem of
 * a large unsigned value went negative — W_LumpNameHash's
 * `hash % numlumps` sent every WAD lookup to the wrong bucket. */
static int hl_udivmod32(int lv, int rv, int is_rem) {
    int cb;
    int r;
    unsigned a;
    unsigned b;
    int sh;
    /* A constant divisor is folded, as clang does: both constant, the
     * value; a power of two, a shift or a mask.  sizeof is size_t now,
     * and sizeof(a) / sizeof(a[0]) had become a call to __udivsi3. */
    if (h_kind[rv] == HI_ICONST && h_val[rv] != 0) {
        b = (unsigned)h_val[rv];
        if (h_kind[lv] == HI_ICONST) {
            a = (unsigned)h_val[lv];
            return hi_emit(HI_ICONST, TY_INT | TY_UNSIGNED, -1, -1,
                           (int)(is_rem ? a % b : a / b), NULL);
        }
        if ((b & (b - 1u)) == 0u) {
            if (is_rem)
                return hi_emit(HI_AND, TY_INT | TY_UNSIGNED, lv,
                               hi_emit(HI_ICONST, TY_INT, -1, -1, (int)(b - 1u), NULL), 0, NULL);
            sh = 0;
            while ((1u << sh) != b) sh = sh + 1;
            return hi_emit(HI_SRL, TY_INT | TY_UNSIGNED, lv,
                           hi_emit(HI_ICONST, TY_INT, -1, -1, sh, NULL), 0, NULL);
        }
    }
    cb = h_ncarg;
    hl_carg_push(lv);
    hl_carg_push(rv);
    if (is_rem) {
        r = hi_emit(HI_CALL, TY_INT | TY_UNSIGNED, -1, -1, 2, "__umodsi3");
    } else {
        r = hi_emit(HI_CALL, TY_INT | TY_UNSIGNED, -1, -1, 2, "__udivsi3");
    }
    h_cbase[r] = cb;
    return r;
}

/* Map AST binary operator token to HIR instruction kind */
/* A binary node's machine type for choosing its operation: a comparison
 * is int, and whether it compares unsigned is sema's AT_UCMP. */
/* Does binary n take the 64-bit path: a long long result or a long long
 * compared -- but not p - q, typed ptrdiff_t (long long on the 64-bit
 * crosses) yet a pointer difference, divided by the element further on
 * (272d2fba sent int *'s here, undivided).  A helper: hl_expr may not
 * grow (stage07). */
static int hl_is_ll_binop(Node *n) {
    if (n->op == TK_MINUS && ty_is_ptr(n->lhs->ty) && ty_is_ptr(n->rhs->ty)) return 0;
    if (ty_is_llong(n->ty)) return 1;
    return sema_is_cmp(n->op) && (ty_is_llong(n->lhs->ty) || ty_is_llong(n->rhs->ty));
}

/* A VLA object (parser.h ps_local_vla): a local whose C type's size is
 * known only at run time.  Its slot holds the array's address. */
static int hl_is_vla_obj(Node *n) {
    return n->kind == ND_VAR && n->is_local && n->cty > 0 && ct_runtime_size(n->cty);
}

/* sp moved down by sz bytes, rounded to a word: the new sp, the VLA. */
static int hl_vla_alloc(int sz) {
    int t;
    int m;
    int sp;
    t = hi_emit(HI_ADDI, TY_INT, sz, -1, 3, NULL);
    m = hi_emit(HI_ICONST, TY_INT, -1, -1, -4, NULL);
    t = hi_emit(HI_AND, TY_INT, t, m, 0, NULL);
    sp = hi_emit(HI_GETSP, TY_INT, -1, -1, 0, NULL);
    sp = hi_emit(HI_SUB, HL_ADDR_TY, sp, t, 0, NULL);
    hi_emit(HI_SETSP, TY_INT, sp, -1, 0, NULL);
    return sp;
}

/* Is n's value an array, by its C type -- *p where p points to one? */
static int hl_is_array_value(Node *n) {
    return n->cty > 0 && ct_is_array(n->cty);
}

/* The bytes one step of pointer p moves (6.5.6p8).  The machine type
 * says, except for a pointer to an array, which it spells as a pointer
 * to the element -- int (*q)[3] is an int * -- so q + 1 stepped 4 bytes
 * and not 12; the C type knows.  The parser's own rows (a[i] on a 2-D
 * array: the sum it builds carries arr_cols and is already scaled by the
 * row) are not asked: op is that sum. */
static int hl_pointee_size(Node *op, Node *p) {
    int t;
    t = p->cty > 0 ? ct_decay(p->cty) : 0;
    if (op->arr_cols == 0 && t > 0 && ct_is_ptr(t) && ct_is_array(ct_baseof(t)) &&
        ct_sizeof(ct_baseof(t)) > 0)
        return ct_sizeof(ct_baseof(t));
    return ty_size(ty_deref(p->ty));
}

/* The size of what p points to when it is known only at run time -- a
 * pointer to a VLA, int (*q)[n] -- as a value; -1 otherwise. */
static int hl_pointee_vm(Node *op, Node *p) {
    int t;
    t = p->cty > 0 ? ct_decay(p->cty) : 0;
    if (op->arr_cols == 0 && t > 0 && ct_is_ptr(t) && ct_runtime_size(ct_baseof(t)))
        return hl_expr(ps_vla_size(ct_baseof(t)));
    return -1;
}

/* v, an index, scaled by what p points to (6.5.6p8). */
static int hl_scale(int v, Node *op, Node *p) {
    int sz;
    int c;
    sz = hl_pointee_vm(op, p);
    if (sz >= 0) return hi_emit(HI_MUL, TY_INT, v, sz, 0, NULL);
    sz = hl_pointee_size(op, p);
    if (sz <= 1) return v;
    c = hi_emit(HI_ICONST, TY_INT, -1, -1, sz, NULL);
    return hi_emit(HI_MUL, TY_INT, v, c, 0, NULL);
}

static int hl_cmp_ty(Node *n) {
    if (n->attr & AT_UCMP) return n->ty | TY_UNSIGNED;
    return n->ty;
}

static int hl_binop_kind(int op, int ty) {
    if (op == TK_PLUS) return HI_ADD;
    if (op == TK_MINUS) return HI_SUB;
    if (op == TK_STAR) return HI_MUL;
    if (op == TK_SLASH) return HI_DIV;
    if (op == TK_PERCENT) return HI_REM;
    if (op == TK_AMP) return HI_AND;
    if (op == TK_PIPE) return HI_OR;
    if (op == TK_CARET) return HI_XOR;
    if (op == TK_LSHIFT) return HI_SLL;
    if (op == TK_RSHIFT) {
        if (ty & TY_UNSIGNED) return HI_SRL;
        return HI_SRA;
    }
    if (op == TK_EQ) return HI_SEQ;
    if (op == TK_NE) return HI_SNE;
    if (op == TK_LT) {
        if (ty & TY_UNSIGNED) return HI_SLTU;
        return HI_SLT;
    }
    if (op == TK_GT) {
        if (ty & TY_UNSIGNED) return HI_SGTU;
        return HI_SGT;
    }
    if (op == TK_LE) {
        if (ty & TY_UNSIGNED) return HI_SLEU;
        return HI_SLE;
    }
    if (op == TK_GE) {
        if (ty & TY_UNSIGNED) return HI_SGEU;
        return HI_SGE;
    }
    return HI_ADD;
}

/* --- Bit-field load/store helpers ---
 *
 * Storage units are 1/2/4 bytes (char/short/int base type, enforced by
 * the parser).  Load extracts via SLL/SRA-or-SRL: shift the bit-field's
 * MSB to bit 31, then shift right with the right arithmetic to fill
 * the high bits (sign-extend for signed, zero-extend for unsigned).
 * Store is read-modify-write at the storage-unit granularity. */
static int hl_bf_extract(int unit_val, int width, int boff, int is_unsigned) {
    int left_shift;
    int right_shift;
    int sl_imm;
    int sr_imm;
    int shifted;
    int op;
    left_shift = 32 - width - boff;
    right_shift = 32 - width;
    if (left_shift != 0) {
        sl_imm = hi_emit(HI_ICONST, TY_INT, -1, -1, left_shift, NULL);
        shifted = hi_emit(HI_SLL, TY_INT, unit_val, sl_imm, 0, NULL);
    } else {
        shifted = unit_val;
    }
    if (right_shift == 0) return shifted;
    op = is_unsigned ? HI_SRL : HI_SRA;
    sr_imm = hi_emit(HI_ICONST, TY_INT, -1, -1, right_shift, NULL);
    return hi_emit(op, TY_INT, shifted, sr_imm, 0, NULL);
}

static int hl_bf_load(int base_addr, int unit_ty, int width, int boff,
                      int is_unsigned) {
    int unit_val;
    unit_val = hi_emit(HI_LOAD, unit_ty, base_addr, -1, 0, NULL);
    return hl_bf_extract(unit_val, width, boff, is_unsigned);
}

/* Store the low `width` bits of new_bits into the storage unit at base_addr,
 * preserving the surrounding bits.  Returns the post-truncation low-`width`
 * value (useful for chained assignment results). */
static int hl_bf_store(int base_addr, int unit_ty, int width, int boff,
                       int new_bits) {
    int mask;
    int shifted_mask;
    int inv_mask;
    int mask_const;
    int inv_const;
    int boff_const;
    int new_masked;
    int new_shifted;
    int old_val;
    int cleared;
    int new_unit;
    /* Use unsigned shift so width==32 yields 0 (not undefined).  In C the
     * stage07 compiler uses int, so (1<<32) is UB; we guard width==32. */
    if (width == 32) {
        mask = -1;
    } else {
        mask = (1 << width) - 1;
    }
    shifted_mask = mask << boff;
    inv_mask = ~shifted_mask;
    mask_const = hi_emit(HI_ICONST, TY_INT, -1, -1, mask, NULL);
    new_masked = hi_emit(HI_AND, TY_INT, new_bits, mask_const, 0, NULL);
    if (boff != 0) {
        boff_const = hi_emit(HI_ICONST, TY_INT, -1, -1, boff, NULL);
        new_shifted = hi_emit(HI_SLL, TY_INT, new_masked, boff_const, 0, NULL);
    } else {
        new_shifted = new_masked;
    }
    inv_const = hi_emit(HI_ICONST, TY_INT, -1, -1, inv_mask, NULL);
    old_val = hi_emit(HI_LOAD, unit_ty, base_addr, -1, 0, NULL);
    cleared = hi_emit(HI_AND, TY_INT, old_val, inv_const, 0, NULL);
    new_unit = hi_emit(HI_OR, TY_INT, cleared, new_shifted, 0, NULL);
    hi_emit(HI_STORE, unit_ty, base_addr, new_unit, 0, NULL);
    return new_masked;
}

/* Compute the address of a bit-field's storage unit (the base struct
 * address plus the unit's byte offset). */
static int hl_bf_unit_addr(Node *member) {
    int addr;
    addr = hl_addr(member->lhs);
    addr = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, member->val, NULL);
    if (member->is_vol) h_voladdr[addr] = 1;
    return addr;
}

/* Storage-unit load type for a bit-field member: its declared base
 * type's, or the narrower unit #pragma pack left it (bit_unit).  Use the
 * UNSIGNED form so the load zero-extends; the extract step adds the
 * correct sign bits. */
static int hl_bf_unit_ty(Node *member) {
    if (member->bit_unit == 1) return TY_CHAR | TY_UNSIGNED;
    if (member->bit_unit == 2) return TY_SHORT | TY_UNSIGNED;
    if (member->bit_unit == 4) return TY_INT | TY_UNSIGNED;
    return (member->ty & TY_BASE_MASK) | TY_UNSIGNED;
}

/* A packed bit-field across 3 or 5 bytes (bit_unit): its unit is read
 * and written as 2 or 4 bytes, then the byte after them.  The byte's
 * address, marked volatile as the unit's is. */
static int hl_bf_hi_addr(int base_addr, Node *m) {
    int a;
    a = hi_emit(HI_ADDI, HL_ADDR_TY, base_addr, -1, m->bit_unit - 1, NULL);
    if (m->is_vol) h_voladdr[a] = 1;
    return a;
}

/* A bit-field member's value, from its unit at base_addr. */
static int hl_bf_read(int base_addr, Node *m) {
    int uns;
    int lo;
    int hi;
    int sh;
    int lbits;
    uns = (m->ty & TY_UNSIGNED) != 0;
    if (m->bit_unit != 3 && m->bit_unit != 5)
        return hl_bf_load(base_addr, hl_bf_unit_ty(m), m->bit_width, m->bit_off, uns);
    lbits = (m->bit_unit - 1) * 8;
    lo = hi_emit(HI_LOAD, (m->bit_unit == 3 ? TY_SHORT : TY_INT) | TY_UNSIGNED, base_addr, -1, 0, NULL);
    hi = hi_emit(HI_LOAD, TY_CHAR | TY_UNSIGNED, hl_bf_hi_addr(base_addr, m), -1, 0, NULL);
    if (m->bit_off != 0) {
        sh = hi_emit(HI_ICONST, TY_INT, -1, -1, m->bit_off, NULL);
        lo = hi_emit(HI_SRL, TY_INT, lo, sh, 0, NULL);
    }
    sh = hi_emit(HI_ICONST, TY_INT, -1, -1, lbits - m->bit_off, NULL);
    hi = hi_emit(HI_SLL, TY_INT, hi, sh, 0, NULL);
    return hl_bf_extract(hi_emit(HI_OR, TY_INT, lo, hi, 0, NULL), m->bit_width, 0, uns);
}

/* Store the low bit_width bits of new_bits into bit-field m's unit at
 * base_addr; the value stored, as hl_bf_store. */
static int hl_bf_write(int base_addr, Node *m, int new_bits) {
    int lw;
    int sh;
    if (m->bit_unit != 3 && m->bit_unit != 5)
        return hl_bf_store(base_addr, hl_bf_unit_ty(m), m->bit_width, m->bit_off, new_bits);
    lw = (m->bit_unit - 1) * 8 - m->bit_off;     /* the bits below the last byte */
    hl_bf_store(base_addr, (m->bit_unit == 3 ? TY_SHORT : TY_INT) | TY_UNSIGNED, lw, m->bit_off, new_bits);
    sh = hi_emit(HI_ICONST, TY_INT, -1, -1, lw, NULL);
    hl_bf_store(hl_bf_hi_addr(base_addr, m), TY_CHAR | TY_UNSIGNED, m->bit_width - lw, 0,
                hi_emit(HI_SRL, TY_INT, new_bits, sh, 0, NULL));
    return hl_bf_extract(new_bits, m->bit_width, 0, 1);
}

/* --- Address computation (lvalue → HIR addr instruction) --- */

/* sema's complex temporaries (ND_CTEMP): a stack slot each, by number,
 * the first time the function's lowering meets it -- the way a structure
 * return gets its slot.  A complex one's value is its address, as any
 * structure's is; the one other kind, a pointer, is loaded. */
static int *hl_ctemp_num;
static int *hl_ctemp_inst;
static int hl_nctemp;
static int hl_ctemp_cap;

static int hl_ctemp_addr(Node *n) {
    int i;
    int sz;
    i = 0;
    while (i < hl_nctemp) {
        if (hl_ctemp_num[i] == n->val) return hl_ctemp_inst[i];
        i = i + 1;
    }
    if (hl_nctemp + 1 > hl_ctemp_cap) {
        if (hl_ctemp_cap == 0) {
            tab_add((char **)&hl_ctemp_num, (int)sizeof(int), TAB_HL_CTEMP, 0);
            tab_add((char **)&hl_ctemp_inst, (int)sizeof(int), TAB_HL_CTEMP, 0);
        }
        tab_grow(TAB_HL_CTEMP, &hl_ctemp_cap, 64, hl_nctemp + 1);
    }
    sz = ty_size(n->ty);
    sz = ((sz + 7) / 8) * 8;
    hl_temp_stack = hl_temp_stack + sz;
    hl_ctemp_num[hl_nctemp] = n->val;
    hl_ctemp_inst[hl_nctemp] = hl_emit_temp_alloca(HL_ADDR_TY, 0 - hl_temp_stack);
    hl_nctemp = hl_nctemp + 1;
    return hl_ctemp_inst[hl_nctemp - 1];
}

static int hl_addr(Node *n) {
    int addr;

    if (n->kind == ND_CTEMP) return hl_ctemp_addr(n);

    /* A volatile lvalue's address is marked (h_voladdr), and every
     * LOAD and STORE through it, or through an ADDI off it, is a volatile
     * access (hi_emit).  A volatile local's alloca stays marked for the
     * function: every access to it is volatile. */
    if (n->kind == ND_VAR) {
        if (n->is_local) {
            /* hl_map_off relocates an inlined callee's frame; identity
             * when not inlining. */
            addr = hl_get_alloca_id(hl_map_off(n->offset), n->ty, n->slot_id);
            /* a VLA object: the array is where its slot points */
            if (hl_is_vla_obj(n)) return hi_emit(HI_LOAD, HL_ADDR_TY, addr, -1, 0, NULL);
        } else {
            /* Global variable address */
            addr = hi_emit(HI_GADDR, TY_PTR + (n->ty & TY_BASE_MASK), -1, -1, 0, n->name);
        }
        if (n->is_vol) h_voladdr[addr] = 1;
        return addr;
    }

    /* Dereference: address of *p is just value of p */
    if (n->kind == ND_UNARY && n->op == TK_STAR) {
        addr = hl_expr(n->lhs);
        if (n->is_vol && addr >= 0) h_voladdr[addr] = 1;
        return addr;
    }

    /* Member access: base address + offset.  Use HL_ADDR_TY (8-byte ptr
     * on a64) so the codegen treats the result as wide and doesn't spill
     * it as a 32-bit int (would truncate the address). */
    if (n->kind == ND_MEMBER) {
        if (n->bit_width > 0) {
            p_error("cannot take address of bit-field (hir)");
            return -1;
        }
        addr = hl_addr(n->lhs);
        /* Keep field-zero aggregate accesses distinct from plain scalar
         * allocas; mem2reg is allowed to promote scalars, not subobjects. */
        addr = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, n->val, NULL);
        if (n->is_vol) h_voladdr[addr] = 1;
        return addr;
    }

    if (n->kind == ND_COMMA) {
        hl_expr(n->lhs);
        return hl_addr(n->rhs);
    }

    /* Struct-valued call: lowering already materializes the result in a
     * caller temp and yields its address (the retptr), so the "address of"
     * a struct call is just its value.  Covers `return val_integer(0);`
     * and member access on a call result. */
    if ((n->kind == ND_CALL || n->kind == ND_CALL_PTR || n->kind == ND_TERNARY) && ty_is_struct(n->ty)) {
        return hl_expr(n);     /* a struct ?: is the chosen arm's address, as a call's result is */
    }

    /* va_arg(ap, struct T).m: its value is the address of the caller's
     * copy (hl_va_arg_struct), as a call's is.  It was "not an lvalue". */
    if (n->kind == ND_VA_ARG && ty_is_struct(n->ty)) {
        return hl_expr(n);
    }

    /* Struct assignment used as a value (a = b = c chains, or taking a
     * member of an assignment): hl_expr returns the destination address. */
    if (n->kind == ND_ASSIGN && ty_is_struct(n->ty)) {
        return hl_expr(n);
    }

    p_error("not an lvalue (hir)");
    return -1;
}

/* Copy sz bytes from src_addr to dst_addr.  Small blocks are copied
 * inline a word at a time; anything over HL_COPY_INLINE bytes calls
 * memcpy.  Unrolled copies were quadratic in disguise: regal's
 * 16KB ReconcileResult returned by value became 4,100 word copies,
 * each lui+addi+add+ldw / lui+addi+add+stw on a far frame slot --
 * reconcile() alone was 178,000 instructions, 100x clang's file. */
#define HL_COPY_INLINE 64
static void hl_copy_block(int dst_addr, int src_addr, int sz) {
    int off;
    int sp;
    int dp;
    int tmp;
    int cb;
    int r;
    if (sz > HL_COPY_INLINE) {
        cb = h_ncarg;
        hl_carg_push(dst_addr);
        hl_carg_push(src_addr);
        hl_carg_push(hi_emit(HI_ICONST, TY_INT, -1, -1, sz, NULL));
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 3, "memcpy");
        h_cbase[r] = cb;
        return;
    }
    off = 0;
    while (off + 4 <= sz) {
        sp = hi_emit(HI_ADDI, HL_ADDR_TY, src_addr, -1, off, NULL);
        tmp = hi_emit(HI_LOAD, TY_INT, sp, -1, 0, NULL);
        dp = hi_emit(HI_ADDI, HL_ADDR_TY, dst_addr, -1, off, NULL);
        hi_emit(HI_STORE, TY_INT, dp, tmp, 0, NULL);
        off = off + 4;
    }
    while (off < sz) {
        sp = hi_emit(HI_ADDI, HL_ADDR_TY, src_addr, -1, off, NULL);
        tmp = hi_emit(HI_LOAD, TY_CHAR, sp, -1, 0, NULL);
        dp = hi_emit(HI_ADDI, HL_ADDR_TY, dst_addr, -1, off, NULL);
        hi_emit(HI_STORE, TY_CHAR, dp, tmp, 0, NULL);
        off = off + 1;
    }
}

#ifndef S12CC_X64_HOST
/* Byval struct argument (clang's SLOW-32 convention): the caller copies
 * the struct into a fresh temp in its own frame and passes the temp's
 * ADDRESS in a stack slot that reserves the struct's full rounded size
 * (never an argument register) — see hi_abi_assign tag 16+k.  The copy
 * is per-call so a callee that writes through the pointer only touches
 * this call's private copy.  Returns the temp's alloca; kept out of
 * hl_expr so its frame stays under stage07's 12-bit offset ceiling. */
static int hl_byval_arg(int src_addr, int sz) {
    int tmp;
    int ci;
    int so;
    int dn;
    int tv;

    hl_temp_stack = hl_temp_stack + ((sz + 3) / 4) * 4;
    tmp = hl_emit_temp_alloca(HL_ADDR_TY, 0 - hl_temp_stack);
    hl_copy_block(tmp, src_addr, sz);
    return tmp;
}

/* How a structure argument travels: as a byval slot of its size, as
 * clang passes it -- or, past a variadic callee's fixed parameters, as
 * the address of the caller's copy in an ordinary word slot, which is
 * what both compilers' va_arg fetches (clang lowers va_arg of an
 * aggregate as a pointer load; the backend's CC_SLOW32_VarArgCall
 * agrees).  Returns the h_carg tag. */
static int hl_struct_arg_tag(char *callee, int idx, int sz) {
    int np;
    if (callee && find_func_varargs(callee)) {
        np = find_func_nparams(callee);
        if (np >= 0 && idx >= np) return 0;
    }
    return HI_TAG_BYVAL + (sz + 3) / 4;
}

/* va_arg(ap, struct T): the slot holds the address of the caller's
 * copy (hl_struct_arg_tag); the structure's value is that address. */
static int hl_va_arg_struct(int ap_addr) {
    int ap_val;
    int ptr;
    int new_ap;
    ap_val = hi_emit(HI_LOAD, TY_INT, ap_addr, -1, 0, NULL);
    ptr = hi_emit(HI_LOAD, TY_INT, ap_val, -1, 0, NULL);
    new_ap = hi_emit(HI_ADDI, TY_INT, ap_val, -1, 4, NULL);
    hi_emit(HI_STORE, TY_INT, ap_addr, new_ap, 0, NULL);
    return ptr;
}

/* va_start: the first variadic word.  The prologue saves the argument
 * registers the fixed parameters leave (r3 + hl_nparams .. r10) just
 * below the caller's stack arguments, so the walk is contiguous from
 * the frame's incoming-argument base; fixed parameters past the eighth
 * register word are on the stack, and are skipped.  hl_nparams counts
 * words: a long long or double parameter is two. */
static int hl_va_start_val(void) {
    int fp;
    fp = hi_emit(HI_GETFP, TY_INT, -1, -1, 0, NULL);
    if (hl_nparams > 8)
        return hi_emit(HI_ADDI, TY_INT, fp, -1, (hl_nparams - 8) * 4, NULL);
    return fp;
}
#endif

#ifndef S12CC_X64_HOST
/* C truthiness of a lowered value: `x != 0`.  A raw pair word is NOT
 * that for wide types — doubles must FP-compare against +0.0 (dtoa's
 * `if (!dval(&u))` fired for 255.0 because the pair's LO word is 0,
 * and -0.0 must be falsy), floats must FEQ against +0.0f bits, and
 * llong pairs must OR both words.  Plain ints pass through. */
static int hl_truthy(int ty, int lv) {
    int d_hi;
    int z;
    int cb;
    int r;

    if (ty_is_double(ty)) {
        d_hi = hl_hi;
        cb = h_ncarg;
        hl_carg_push(lv);
        hl_carg_push(d_hi);
        z = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
        hl_carg_push(z);
        hl_carg_push(z);
        r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_eq");
        h_cbase[r] = cb;
        return hi_emit(HI_NOT, TY_INT, r, -1, 0, NULL);
    }
    if (ty_is_float(ty)) {
        z = hi_emit(HI_ICONST, TY_FLOAT, -1, -1, 0, NULL);
        r = hi_emit(HI_FEQ, TY_INT, lv, z, 0, NULL);
        return hi_emit(HI_NOT, TY_INT, r, -1, 0, NULL);
    }
    if (ty_is_llong(ty)) {
        return hi_emit(HI_OR, TY_INT, lv, hl_hi, 0, NULL);
    }
    return lv;
}
#else
static int hl_truthy(int ty, int lv) {
    (void)ty;
    return lv;
}
#endif

/* A floating value of type ty converted to _Bool (6.3.1.2): 1 when it
 * is not zero.  A double's high word is in hl_hi.  For a compound
 * assignment to a _Bool with a floating rhs: b += 0.5 converted the sum
 * to int first, and 0.5 became 0. */
static int hl_fp_bool(int v, int ty) {
#ifdef S12CC_NATIVE_F64
    int z;
    int r;
    z = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
    z = hl_int_to_fp(z, -1, TY_INT, ty);
    r = hi_emit(HI_FEQ, TY_INT, v, z, 0, NULL);
    return hi_emit(HI_NOT, TY_INT, r, -1, 0, NULL);
#else
    return hl_truthy(ty, v);
#endif
}

/* A compound assignment's operation on a bit-field's value old_val and
 * the rhs's rv (just evaluated: a double's high word is in hl_hi).  A
 * floating rhs: in its type, then back (6.5.16.2p3) -- s.x += 1.75 added
 * the double's low word.  Otherwise in the promoted type (6.3.1.1p2): a
 * field narrower than int is int, so 6 / -2 is -3. */
static int hl_bf_op(Node *n, int old_val, int rv) {
    int rv_hi;
    int ct;
    int t;
    if (ty_is_fp(n->rhs->ty) && (n->op == TK_PLUS || n->op == TK_MINUS ||
                                 n->op == TK_STAR || n->op == TK_SLASH)) {
        rv_hi = hl_hi;
        ct = n->rhs->ty;
        old_val = hl_int_to_fp(old_val, -1, nd_bf_promoted(n->lhs), ct);
        old_val = hl_fp_arith(n->op, old_val, hl_hi, rv, rv_hi, ct);
        if (n->lhs->cty > 0 && ct_kindof(ct_unqual(n->lhs->cty)) == CT_BOOL)
            return hl_fp_bool(old_val, ct);
        return hl_fp_to_int(old_val, hl_hi, ct, TY_INT);
    }
    t = nd_bf_promoted(n->lhs);
    if (n->op != TK_LSHIFT && n->op != TK_RSHIFT &&
        (n->rhs->ty & TY_UNSIGNED) && ty_size(n->rhs->ty) >= 4)
        t = t | TY_UNSIGNED;
    return hi_emit(hl_binop_kind(n->op, t), TY_INT, old_val, rv, 0, NULL);
}

/* Lower a condition expression to a branchable truth value. */
static int hl_cond_val(Node *n) {
    int lv;
    lv = hl_expr(n);
    return hl_truthy(n->ty, lv);
}

/* is hi the sign extension of lo -- SRA lo, 31 -- as hl_widen64 makes it?
 * a zero: the zero extension it makes of an unsigned word */
static int hl_is_sext_hi(int lo, int hi) {
    if (hi < 0 || h_kind[hi] != HI_SRA || h_src1[hi] != lo) return 0;
    return h_src2[hi] >= 0 && h_kind[h_src2[hi]] == HI_ICONST && h_val[h_src2[hi]] == 31;
}
static int hl_is_zext_hi(int hi) { return hi >= 0 && h_kind[hi] == HI_ICONST && h_val[hi] == 0; }
/* the low 64 bits of a product of pairs: MULHU and two MULs; when both
 * operands are sign-extended words (hl_widen64's SRA by 31), MUL and MULH
 * alone, and zero-extended ones MUL and MULHU.  Was a __muldi3 call.
 * Returns lo, hi in hl_hi. */
static int hl_ll_mul(int lv, int lv_hi, int rv, int rv_hi) {
    int r_lo;
    int r_hi;
    r_lo = hi_emit(HI_MUL, TY_INT, lv, rv, 0, NULL);
    if (hl_is_sext_hi(lv, lv_hi) && hl_is_sext_hi(rv, rv_hi)) {
        hl_hi = hi_emit(HI_MULH, TY_INT, lv, rv, 0, NULL);
        return r_lo;
    }
    if (hl_is_zext_hi(lv_hi) && hl_is_zext_hi(rv_hi)) {
        hl_hi = hi_emit(HI_MULHU, TY_INT, lv, rv, 0, NULL);
        return r_lo;
    }
    r_hi = hi_emit(HI_MULHU, TY_INT, lv, rv, 0, NULL);
    r_hi = hi_emit(HI_ADD, TY_INT, r_hi, hi_emit(HI_MUL, TY_INT, lv, rv_hi, 0, NULL), 0, NULL);
    hl_hi = hi_emit(HI_ADD, TY_INT, r_hi, hi_emit(HI_MUL, TY_INT, lv_hi, rv, 0, NULL), 0, NULL);
    return r_lo;
}
/* A pair shift by a count known only at run time, without branches
 * (was a __ashldi3/__lshrdi3/__ashrdi3 call).  m = n & 31 shifts within
 * a word; bit 5 of n, spread to a mask, picks the word that crossed.
 * The picks are and/or selects rather than xor tricks so that a count
 * which turns constant later -- an inlined ror64(x, 14) -- folds back
 * to the constant-shift sequence: a mask of 0 or -1 erases one arm.
 * The bits crossing words move by 32 - m, which is 32 when m is 0;
 * zm (0 then, else -1) drops that term rather than trusting what a
 * shift by 32 gives. */
static int hl_ll_shift_var(int op, int uns, int lv, int lv_hi, int n) {
    int m;
    int sh;
    int zm;
    int bm;
    int nbm;
    int t;
    int u;
    int s;
    m = hi_emit(HI_AND, TY_INT, n, hi_emit(HI_ICONST, TY_INT, -1, -1, 31, NULL), 0, NULL);
    sh = hi_emit(HI_SUB, TY_INT, hi_emit(HI_ICONST, TY_INT, -1, -1, 32, NULL), m, 0, NULL);
    zm = hi_emit(HI_SNE, TY_INT, m, hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL), 0, NULL);
    zm = hi_emit(HI_NEG, TY_INT, zm, -1, 0, NULL);
    bm = hi_emit(HI_SLL, TY_INT, n, hi_emit(HI_ICONST, TY_INT, -1, -1, 26, NULL), 0, NULL);
    bm = hi_emit(HI_SRA, TY_INT, bm, hi_emit(HI_ICONST, TY_INT, -1, -1, 31, NULL), 0, NULL);
    nbm = hi_emit(HI_BNOT, TY_INT, bm, -1, 0, NULL);
    if (op == TK_LSHIFT) {
        t = hi_emit(HI_SLL, TY_INT, lv, m, 0, NULL);
        u = hi_emit(HI_AND, TY_INT, hi_emit(HI_SRL, TY_INT, lv, sh, 0, NULL), zm, 0, NULL);
        u = hi_emit(HI_OR, TY_INT, hi_emit(HI_SLL, TY_INT, lv_hi, m, 0, NULL), u, 0, NULL);
        hl_hi = hi_emit(HI_OR, TY_INT, hi_emit(HI_AND, TY_INT, u, nbm, 0, NULL),
                        hi_emit(HI_AND, TY_INT, t, bm, 0, NULL), 0, NULL);
        return hi_emit(HI_AND, TY_INT, t, nbm, 0, NULL);
    }
    t = hi_emit(uns ? HI_SRL : HI_SRA, TY_INT, lv_hi, m, 0, NULL);
    u = hi_emit(HI_AND, TY_INT, hi_emit(HI_SLL, TY_INT, lv_hi, sh, 0, NULL), zm, 0, NULL);
    u = hi_emit(HI_OR, TY_INT, hi_emit(HI_SRL, TY_INT, lv, m, 0, NULL), u, 0, NULL);
    if (uns)
        hl_hi = hi_emit(HI_AND, TY_INT, t, nbm, 0, NULL);
    else {
        s = hi_emit(HI_SRA, TY_INT, lv_hi, hi_emit(HI_ICONST, TY_INT, -1, -1, 31, NULL), 0, NULL);
        hl_hi = hi_emit(HI_OR, TY_INT, hi_emit(HI_AND, TY_INT, t, nbm, 0, NULL),
                        hi_emit(HI_AND, TY_INT, s, bm, 0, NULL), 0, NULL);
    }
    return hi_emit(HI_OR, TY_INT, hi_emit(HI_AND, TY_INT, u, nbm, 0, NULL),
                   hi_emit(HI_AND, TY_INT, t, bm, 0, NULL), 0, NULL);
}
#ifndef S12CC_X64_HOST
/* Pair llong binary op for the RMW paths (compound assign, ++/--),
 * mirroring the ND_BINOP pair lowering: result lo returned, hi left
 * in hl_hi.  op is the TK_ operator token; shifts take rv as a plain
 * int count.  The old scalar RMW tail silently dropped the HI word —
 * dtoa's `dbits |= 0x8000000000000000ull` lost the implicit mantissa
 * bit and every digit came out wrong. */
static int hl_ll_op(int op, int uns, int lv, int lv_hi, int rv, int rv_hi) {
    int r_lo;
    int r_hi;
    int carry;
    int cb;

    if (op == TK_PLUS) {
        r_lo = hi_emit(HI_ADD, TY_INT, lv, rv, 0, NULL);
        carry = hi_emit(HI_SLTU, TY_INT, r_lo, lv, 0, NULL);
        r_hi = hi_emit(HI_ADD, TY_INT, lv_hi, rv_hi, 0, NULL);
        hl_hi = hi_emit(HI_ADD, TY_INT, r_hi, carry, 0, NULL);
        return r_lo;
    }
    if (op == TK_MINUS) {
        carry = hi_emit(HI_SLTU, TY_INT, lv, rv, 0, NULL);
        r_lo = hi_emit(HI_SUB, TY_INT, lv, rv, 0, NULL);
        r_hi = hi_emit(HI_SUB, TY_INT, lv_hi, rv_hi, 0, NULL);
        hl_hi = hi_emit(HI_SUB, TY_INT, r_hi, carry, 0, NULL);
        return r_lo;
    }
    if (op == TK_AMP) {
        r_lo = hi_emit(HI_AND, TY_INT, lv, rv, 0, NULL);
        hl_hi = hi_emit(HI_AND, TY_INT, lv_hi, rv_hi, 0, NULL);
        return r_lo;
    }
    if (op == TK_PIPE) {
        r_lo = hi_emit(HI_OR, TY_INT, lv, rv, 0, NULL);
        hl_hi = hi_emit(HI_OR, TY_INT, lv_hi, rv_hi, 0, NULL);
        return r_lo;
    }
    if (op == TK_CARET) {
        r_lo = hi_emit(HI_XOR, TY_INT, lv, rv, 0, NULL);
        hl_hi = hi_emit(HI_XOR, TY_INT, lv_hi, rv_hi, 0, NULL);
        return r_lo;
    }
    if (op == TK_LSHIFT || op == TK_RSHIFT)
        return hl_ll_shift_var(op, uns, lv, lv_hi, rv);
    if (op == TK_STAR) return hl_ll_mul(lv, lv_hi, rv, rv_hi);
    /* div / rem via libcalls */
    cb = h_ncarg;
    hl_carg_push(lv);
    hl_carg_push(lv_hi);
    hl_carg_push(rv);
    hl_carg_push(rv_hi);
    if (op == TK_SLASH)
        r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, uns ? "__udivdi3" : "__divdi3");
    else if (op == TK_PERCENT)
        r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, uns ? "__umoddi3" : "__moddi3");
    else {
        p_error("unsupported llong compound op (hir)");
        return -1;
    }
    h_cbase[r_lo] = cb;
    hl_hi = hi_emit(HI_CALLHI, TY_INT, r_lo, -1, 0, NULL);
    return r_lo;
}
#endif

/* --- Expression lowering --- */

/* Bounded node count: returns a value > limit as soon as it exceeds it,
 * so a huge callee costs a short walk rather than a full traversal. */
static int hl_inl_size(Node *n, int limit) {
    int c;
    c = 0;
    /* a list walked, not recursed along (selfhost ISSUES-145) */
    while (n) {
        /* A cast is free or one instruction: BlaMka's x + y + 2 *
         * (uint64_t)(uint32_t)x * (uint32_t)y was five casts over the
         * tiny-inline limit, and its 64 call sites in Argon2's fill loop
         * cost a third of the run. */
        c = c + ((n->kind == ND_CAST) ? 0 : 1);
        if (c > limit) return c;
        c = c + hl_inl_size(n->lhs, limit - c);
        if (c > limit) return c;
        c = c + hl_inl_size(n->rhs, limit - c);
        if (c > limit) return c;
        c = c + hl_inl_size(n->cond, limit - c);
        if (c > limit) return c;
        c = c + hl_inl_size(n->body, limit - c);
        if (c > limit) return c;
        c = c + hl_inl_size(n->init, limit - c);
        if (c > limit) return c;
        c = c + hl_inl_size(n->step, limit - c);
        if (c > limit) return c;
        c = c + hl_inl_size(n->els, limit - c);
        if (c > limit) return c;
        c = c + hl_inl_size(n->args, limit - c);
        if (c > limit) return c;
        n = n->next;
    }
    return c;
}

/* Labels and goto are function-scoped in the lowering's fixup table, so
 * a spliced copy would collide with the caller's. */
static int hl_inl_has_labels(Node *n) {
    /* a list walked, not recursed along (selfhost ISSUES-145) */
    for (; n; n = n->next) {
        if (n->kind == ND_GOTO || n->kind == ND_LABEL) return 1;
        if (hl_inl_has_labels(n->lhs)) return 1;
        if (hl_inl_has_labels(n->rhs)) return 1;
        if (hl_inl_has_labels(n->cond)) return 1;
        if (hl_inl_has_labels(n->body)) return 1;
        if (hl_inl_has_labels(n->init)) return 1;
        if (hl_inl_has_labels(n->step)) return 1;
        if (hl_inl_has_labels(n->els)) return 1;
        if (hl_inl_has_labels(n->args)) return 1;
    }
    return 0;
}

static int hl_inl_find_sym(char *name, int add) {
    int i;
    if (!name) return -1;
    i = 0;
    while (i < hl_inl_nsym) {
        if (strcmp(hl_inl_name[i], name) == 0) return i;
        i = i + 1;
    }
    if (!add) return -1;
    hl_inl_room(hl_inl_nsym + 1);
    hl_inl_name[hl_inl_nsym] = name;
    hl_inl_fn[hl_inl_nsym] = 0;
    hl_inl_ncalls[hl_inl_nsym] = 0;
    hl_inl_taken[hl_inl_nsym] = 0;
    hl_inl_recur[hl_inl_nsym] = 0;
    hl_inl_ok[hl_inl_nsym] = 0;
    hl_inl_nsym = hl_inl_nsym + 1;
    return hl_inl_nsym - 1;
}

/* Iterate `next` rather than recurse: VdbeExec's statement list is
 * thousands long and would blow the guest stack. */
static void hl_inl_walk(Node *n, char *cur) {
    int k;
    while (n) {
        if (n->kind == ND_CALL && n->name) {
            k = hl_inl_find_sym(n->name, 1);
            if (k >= 0) {
                hl_inl_ncalls[k] = hl_inl_ncalls[k] + 1;
                if (cur && strcmp(cur, n->name) == 0)
                    hl_inl_recur[k] = 1;
            }
        }
        if (n->kind == ND_FUNC_REF && n->name) {
            k = hl_inl_find_sym(n->name, 1);
            if (k >= 0) hl_inl_taken[k] = 1;
        }
        hl_inl_walk(n->lhs, cur);
        hl_inl_walk(n->rhs, cur);
        hl_inl_walk(n->cond, cur);
        hl_inl_walk(n->body, cur);
        hl_inl_walk(n->init, cur);
        hl_inl_walk(n->step, cur);
        hl_inl_walk(n->els, cur);
        hl_inl_walk(n->args, cur);
        n = n->next;
    }
}

/* Whole-TU size model: splice every site and drop the original iff
 * extra copies of the body cost less than the prologue plus the call
 * overhead we no longer emit.  ncalls==1 always wins (the body just
 * moves).  Units are AST nodes, not instructions -- close enough to
 * refuse the 10-site helpers that turned an unfiltered budget 20 into
 * a 13% sqlite loss.  Same-compiler A/B on sqlite: -0.68% / -122
 * functions vs inliner off. */
static int hl_inl_sel_one(Node *fn, int k) {
    Node *pp;
    int sz;
    int lim;
    int ncalls;
    int extra;
    int saved;
    if (!fn || k < 0) return 0;
    if (!fn->is_static || !fn->body) return 0;
    if (hl_inl_taken[k] || hl_inl_recur[k]) return 0;
    if (fn->is_varargs) return 0;
    if (ty_is_struct(fn->ty)) return 0;
    if (fn->bit_width > 4) return 0;    /* its frame is realigned: a caller's would not be */
    if (fn->arr_cols) return 0;         /* variably modified: sizes in its own frame's locals */
    pp = fn->args;
    while (pp) {
        if (ty_is_struct(pp->ty)) return 0;
        pp = pp->next;
    }
    ncalls = hl_inl_ncalls[k];
    if (ncalls < 1) return 0;
    if (hl_inl_has_labels(fn->body)) return 0;
    lim = hl_inline_max;
    if (hl_inl_tiny > lim) lim = hl_inl_tiny;
    if (ncalls == 1 && hl_inl_move_max > lim) lim = hl_inl_move_max;
    sz = hl_inl_size(fn->body, lim);
    if (sz > lim) return 0;
    if (ncalls > 1 && sz > hl_inl_tiny) {
        int per;
        extra = (ncalls - 1) * sz;
        /* A 64-bit argument or result travels as a register pair, so
         * the call site the splice removes is that much bigger: ror64
         * on uint64_t was refused at 12 sites and every SHA-512 round
         * paid for twelve calls. */
        per = 6;
        if (ty_is_llong(fn->ty) || ty_is_double(fn->ty)) per = per + 2;
        pp = fn->args;
        while (pp) {
            if (ty_is_llong(pp->ty) || ty_is_double(pp->ty)) per = per + 2;
            pp = pp->next;
        }
        saved = 8 + ncalls * per;
        if (extra >= saved) return 0;
    }
    return 1;
}

static void hl_inl_prepare(Node *prog) {
    Node *fn;
    int i;
    int k;
    hl_inl_nsym = 0;
    hl_stat_inl_sel = 0;
    if (!prog || hl_inline_max <= 0) return;
    fn = prog->body;
    while (fn) {
        if (fn->kind == ND_FUNC && fn->name) {
            k = hl_inl_find_sym(fn->name, 1);
            if (k >= 0) hl_inl_fn[k] = fn;
        }
        fn = fn->next;
    }
    fn = prog->body;
    while (fn) {
        if (fn->kind == ND_FUNC)
            hl_inl_walk(fn->body, fn->name);
        fn = fn->next;
    }
    i = 0;
    while (i < ps_ngirelocs) {
        if (ps_girel_kind[i] != GIRELOC_STRING) {
            if (ps_girel_name[i]) {
                k = hl_inl_find_sym(ps_girel_name[i], 1);
                if (k >= 0) hl_inl_taken[k] = 1;
            } else if (ps_girel_idx[i] >= 0 && ps_girel_idx[i] < ps_nglobals) {
                k = hl_inl_find_sym(ps_gname[ps_girel_idx[i]], 1);
                if (k >= 0) hl_inl_taken[k] = 1;
            }
        }
        i = i + 1;
    }
    i = 0;
    while (i < hl_inl_nsym) {
        hl_inl_ok[i] = (char)hl_inl_sel_one(hl_inl_fn[i], i);
        if (hl_inl_ok[i]) hl_stat_inl_sel = hl_stat_inl_sel + 1;
        i = i + 1;
    }
}

/* Is `fn` worth and safe to inline at this point? */
static Node *hl_inl_candidate(Node *call) {
    Node *fn;
    Node *pp;
    int i;
    int k;
    int sz;
    int lim;

    if (hl_inline_max <= 0) return NULL;
    if (hl_inl_depth >= HL_INL_MAX_DEPTH) return NULL;
    if (!call || !call->name) return NULL;
    k = hl_inl_find_sym(call->name, 0);
    if (k < 0 || !hl_inl_ok[k]) return NULL;
    fn = hl_inl_fn[k];
    if (!fn) return NULL;
    /* Recursion, direct or mutual -- the prepare bit catches self
     * recursion; the stack catches A-inlines-B-inlines-A. */
    i = 0;
    while (i < hl_inl_depth) {
        if (hl_inl_stack[i] == fn) return NULL;
        i = i + 1;
    }
    /* Argument count must match the parameter list exactly; a mismatch
     * means an unprototyped or wrongly-called function, and the
     * out-of-line call keeps whatever behaviour it had. */
    {
        Node *a;
        int na;
        int np;
        na = 0; a = call->args;  while (a)  { na = na + 1; a = a->next; }
        np = 0; pp = fn->args;   while (pp) { np = np + 1; pp = pp->next; }
        if (na != np) return NULL;
    }
    lim = hl_inline_max;
    if (hl_inl_tiny > lim) lim = hl_inl_tiny;
    if (hl_inl_move_max > lim) lim = hl_inl_move_max;
    sz = hl_inl_size(fn->body, lim);
    /* A medium body (over the ordinary budget) does not go into a huge
     * caller; the out-of-line copy stays for that site (DCE keeps any
     * body still referenced). */
    if (sz > hl_inline_max && sz > hl_inl_tiny &&
        hl_inl_caller_sz > hl_inl_huge) return NULL;
    /* Degrade gracefully rather than failing the compile.  The HIR
     * headroom is proportional to what this splice will emit --
     * a flat margin let s12cc.c's biggest functions run the arrays
     * out and abort the build.  The old "already-huge callers get
     * nothing" /2 cutoff refused every splice into VdbeExec and left
     * residual jals that kept the out-of-line copy.  Limits have
     * grown since (HL_INST_BUDGET 262144); proportional headroom is
     * enough, and a missed splice here is a missed DCE. */
    /* Reserve generously: SSA phi insertion and the LICM split /
     * strength-reduction passes all APPEND to h_ninst after
     * lowering finishes, so the budget has to cover them too. */
    if (h_ninst + sz * 16 + 4096 >= HL_INST_BUDGET) return NULL;
    /* Blocks too: every splice adds the callee's control flow plus
     * a continuation.  The tables grow (hir_blk_grow); this is a size
     * budget, the old ceiling's, so a function already that big is not
     * made bigger. */
    if (bb_nblk + sz + 64 >= HL_BLOCK_BUDGET) return NULL;
    return fn;
}

/* Full unrolling of small counted loops.  A `for` whose init sets a
 * local int to a constant, whose condition compares it with a
 * constant and whose step adds a constant, and whose body neither
 * changes the variable nor leaves early (no assignment to it, no
 * address taken, no break or continue of its own), runs exactly the
 * number of times hl_unroll_trips simulates.  It is lowered as that
 * many straight-line copies of body-then-step, with no tests and no
 * blocks between them; mem2reg then makes the variable a constant in
 * each copy and the indexes fold.  AES's sixteen-byte state loops,
 * with indexes like (i + 4*(i%4)) % 16, became fixed offsets, and
 * stores and loads of the state met in one block; clang unrolls them
 * all.  Innermost loops only, into a budget of S12CC_UNROLL nodes
 * (copies times body size). */
static int hl_unroll_budget;

static int hl_same_lvar(Node *a, Node *b) {
    return a && b && a->kind == ND_VAR && b->kind == ND_VAR &&
           a->is_local && b->is_local && !a->is_array &&
           a->offset == b->offset && a->slot_id == b->slot_id;
}

/* Anything in the body that makes the trip count other than the
 * simulated one, or that cannot be lowered twice: a nested loop, goto
 * or label, asm, a statement expression, the variable assigned or its
 * address taken, a break (outside a nested switch) or a continue. */
static int hl_unroll_blocked(Node *n, Node *v, int in_sw) {
    int k;
    int sw;
    /* a list walked, not recursed along (selfhost ISSUES-145) */
    for (; n; n = n->next) {
        k = n->kind;
        if (k == ND_WHILE || k == ND_FOR || k == ND_DO_WHILE ||
            k == ND_GOTO || k == ND_LABEL || k == ND_ASM ||
            k == ND_STMT_EXPR || k == ND_CONTINUE)
            return 1;
        if (k == ND_BREAK && !in_sw) return 1;
        if (k == ND_UNARY && n->op == TK_AMP && hl_same_lvar(n->lhs, v))
            return 1;
        if ((k == ND_ASSIGN || k == ND_COMP_ASSIGN || k == ND_POST_INC ||
             k == ND_POST_DEC) && hl_same_lvar(n->lhs, v))
            return 1;
        /* A switch covers its own body's breaks, not its siblings': the flag
         * goes to the children only.  Passed along n->next too, a `break`
         * after a switch in the loop body counted as the switch's, the loop
         * was unrolled and the break left with no loop around it ("break
         * outside loop/switch"; cfuzz seed 94). */
        sw = in_sw || k == ND_SWITCH;
        if (hl_unroll_blocked(n->lhs, v, sw)) return 1;
        if (hl_unroll_blocked(n->rhs, v, sw)) return 1;
        if (hl_unroll_blocked(n->cond, v, sw)) return 1;
        if (hl_unroll_blocked(n->body, v, sw)) return 1;
        if (hl_unroll_blocked(n->init, v, sw)) return 1;
        if (hl_unroll_blocked(n->step, v, sw)) return 1;
        if (hl_unroll_blocked(n->els, v, sw)) return 1;
        if (hl_unroll_blocked(n->args, v, sw)) return 1;
    }
    return 0;
}

static int hl_unroll_trips(Node *n) {
    Node *v;
    Node *c;
    Node *s;
    int x;
    int lim;
    int stp;
    int trips;
    int go;
    int sz;
    int uns;

    if (hl_unroll_budget <= 0 || hl_inl_depth > 0) return 0;
    if (n->kind != ND_FOR || !n->init || !n->cond || !n->step || !n->body) return 0;
    if (n->init->kind != ND_ASSIGN || !n->init->rhs || n->init->rhs->kind != ND_NUM) return 0;
    v = n->init->lhs;
    if (!v || v->kind != ND_VAR || !v->is_local || v->is_array) return 0;
    if ((v->ty & ~TY_UNSIGNED) != TY_INT) return 0;
    uns = (v->ty & TY_UNSIGNED) != 0;
    c = n->cond;
    if (c->kind != ND_BINOP || !hl_same_lvar(c->lhs, v) ||
        !c->rhs || c->rhs->kind != ND_NUM) return 0;
    if (c->op != TK_LT && c->op != TK_LE && c->op != TK_GT &&
        c->op != TK_GE && c->op != TK_NE) return 0;
    s = n->step;
    if (s->kind == ND_POST_INC && hl_same_lvar(s->lhs, v)) stp = 1;
    else if (s->kind == ND_POST_DEC && hl_same_lvar(s->lhs, v)) stp = -1;
    else if (s->kind == ND_COMP_ASSIGN && hl_same_lvar(s->lhs, v) &&
             s->rhs && s->rhs->kind == ND_NUM &&
             (s->op == TK_PLUS || s->op == TK_MINUS)) {
        stp = s->rhs->val;
        if (s->op == TK_MINUS) stp = 0 - stp;
    } else return 0;
    if (stp == 0 || stp > 4096 || stp < -4096) return 0;
    x = n->init->rhs->val;
    lim = c->rhs->val;
    if (x > 65536 || x < -65536 || lim > 65536 || lim < -65536) return 0;
    if (uns && (x < 0 || lim < 0)) return 0;
    trips = 0;
    while (1) {
        if (c->op == TK_LT) go = x < lim;
        else if (c->op == TK_LE) go = x <= lim;
        else if (c->op == TK_GT) go = x > lim;
        else if (c->op == TK_GE) go = x >= lim;
        else go = x != lim;
        if (uns && x < 0) return 0;
        if (!go) break;
        trips = trips + 1;
        if (trips > 16) return 0;
        x = x + stp;
    }
    if (trips < 2) return 0;
    if (hl_unroll_blocked(n->body, v, 0)) return 0;
    sz = hl_inl_size(n->body, hl_unroll_budget + 1);
    if (sz * trips > hl_unroll_budget) return 0;
    if (h_ninst + sz * trips * 16 + 4096 >= HL_INST_BUDGET) return 0;
    if (bb_nblk + (sz + 4) * trips + 64 >= HL_BLOCK_BUDGET) return 0;
    return trips;
}

/* Peeling the last iteration.  A counted `for` (as above, but any trip
 * count and nested loops allowed) whose body tests the variable against
 * a constant, where the test comes out one way on every pass but the
 * last -- AES's `if (r != 14)` round, MixColumns skipped on the final
 * round -- is lowered as the loop for all passes but the last, with
 * that `if` lowered as decided, then the body once more, decided the
 * other way, and the step.  The loop keeps no branch for it, and no join
 * where the two arms' values meet: there the arms' results interfered
 * (each MixColumns output is born while the round's other inputs are
 * still live), so the allocator paid a copy for most of them every pass.
 * The loop's own test becomes `v != last`.  Refused: an early exit from
 * this loop (break or continue of its own), goto, labels, asm, statement
 * expressions, the variable assigned or its address taken, inside an
 * inlined body, or a body over S12CC_PEEL nodes (it is lowered twice). */
static int hl_peel_budget;
static Node *hl_peel_if[16];      /* the decided ifs, while their copy is lowered */
static int hl_peel_take[16];      /* 1: the then-arm, 0: the else-arm */
static int hl_npeel_if;
static Node *hl_pp_if[8];         /* hl_peel_plan's result: the ifs ... */
static int hl_pp_loop[8];         /* ... what each tests to inside the loop ... */
static int hl_pp_n;               /* ... and how many */

static int hl_peel_blocked(Node *n, Node *v, int in_loop, int in_sw) {
    int k;
    int lp;
    int sw;
    /* a list walked, not recursed along (selfhost ISSUES-145) */
    for (; n; n = n->next) {
        k = n->kind;
        if (k == ND_GOTO || k == ND_LABEL || k == ND_ASM || k == ND_STMT_EXPR)
            return 1;
        if (k == ND_BREAK && !in_loop && !in_sw) return 1;
        if (k == ND_CONTINUE && !in_loop) return 1;
        if (k == ND_UNARY && n->op == TK_AMP && hl_same_lvar(n->lhs, v))
            return 1;
        if ((k == ND_ASSIGN || k == ND_COMP_ASSIGN || k == ND_POST_INC ||
             k == ND_POST_DEC) && hl_same_lvar(n->lhs, v))
            return 1;
        /* a nested loop or switch covers its own children, not its siblings */
        lp = in_loop || k == ND_WHILE || k == ND_FOR || k == ND_DO_WHILE;
        sw = in_sw || k == ND_SWITCH;
        if (hl_peel_blocked(n->lhs, v, lp, sw)) return 1;
        if (hl_peel_blocked(n->rhs, v, lp, sw)) return 1;
        if (hl_peel_blocked(n->cond, v, lp, sw)) return 1;
        if (hl_peel_blocked(n->body, v, lp, sw)) return 1;
        if (hl_peel_blocked(n->init, v, lp, sw)) return 1;
        if (hl_peel_blocked(n->step, v, lp, sw)) return 1;
        if (hl_peel_blocked(n->els, v, lp, sw)) return 1;
        if (hl_peel_blocked(n->args, v, lp, sw)) return 1;
    }
    return 0;
}

/* A comparison of v with a constant, at v = x: 1/0, or -1 if c is not one */
static int hl_peel_test(Node *c, Node *v, int x, int uns) {
    int a;
    int b;
    int op;
    if (!c || c->kind != ND_BINOP || !c->lhs || !c->rhs) return -1;
    op = c->op;
    if (op != TK_EQ && op != TK_NE && op != TK_LT && op != TK_LE &&
        op != TK_GT && op != TK_GE) return -1;
    if (hl_same_lvar(c->lhs, v) && c->rhs->kind == ND_NUM) { a = x; b = c->rhs->val; }
    else if (hl_same_lvar(c->rhs, v) && c->lhs->kind == ND_NUM) { a = c->lhs->val; b = x; }
    else return -1;
    if (uns && (a < 0 || b < 0)) return -1;
    if (op == TK_EQ) return a == b;
    if (op == TK_NE) return a != b;
    if (op == TK_LT) return a < b;
    if (op == TK_LE) return a <= b;
    if (op == TK_GT) return a > b;
    return a >= b;
}

/* The ifs in the body the last pass decides differently.  x0, stp and
 * trips give the variable's values. */
static void hl_peel_find(Node *n, Node *v, int x0, int stp, int trips, int uns) {
    int t;
    int k;
    int first;
    int same;
    /* a list walked, not recursed along (selfhost ISSUES-145) */
    for (; n; n = n->next) {
        if (n->kind == ND_IF && hl_pp_n < 8) {
            first = hl_peel_test(n->cond, v, x0, uns);
            if (first >= 0) {
                same = 1;
                k = 1;
                while (k < trips - 1) {
                    t = hl_peel_test(n->cond, v, x0 + k * stp, uns);
                    if (t != first) { same = 0; break; }
                    k = k + 1;
                }
                if (same && hl_peel_test(n->cond, v, x0 + (trips - 1) * stp, uns) != first) {
                    hl_pp_if[hl_pp_n] = n;
                    hl_pp_loop[hl_pp_n] = first;
                    hl_pp_n = hl_pp_n + 1;
                }
            }
        }
        hl_peel_find(n->lhs, v, x0, stp, trips, uns);
        hl_peel_find(n->rhs, v, x0, stp, trips, uns);
        hl_peel_find(n->body, v, x0, stp, trips, uns);
        hl_peel_find(n->els, v, x0, stp, trips, uns);
        hl_peel_find(n->init, v, x0, stp, trips, uns);
        hl_peel_find(n->step, v, x0, stp, trips, uns);
    }
}

/* The loop's new condition (v != last), or NULL: no peel. */
static Node *hl_peel_plan(Node *n) {
    Node *v;
    Node *c;
    Node *s;
    Node *nc;
    Node *nn;
    int x;
    int x0;
    int lim;
    int stp;
    int trips;
    int go;
    int uns;

    hl_pp_n = 0;
    if (hl_peel_budget <= 0 || hl_inl_depth > 0) return NULL;
    if (n->kind != ND_FOR || !n->init || !n->cond || !n->step || !n->body) return NULL;
    if (n->init->kind != ND_ASSIGN || !n->init->rhs || n->init->rhs->kind != ND_NUM) return NULL;
    v = n->init->lhs;
    if (!v || v->kind != ND_VAR || !v->is_local || v->is_array) return NULL;
    if ((v->ty & ~TY_UNSIGNED) != TY_INT) return NULL;
    uns = (v->ty & TY_UNSIGNED) != 0;
    c = n->cond;
    if (c->kind != ND_BINOP || !hl_same_lvar(c->lhs, v) ||
        !c->rhs || c->rhs->kind != ND_NUM) return NULL;
    if (c->op != TK_LT && c->op != TK_LE && c->op != TK_GT &&
        c->op != TK_GE && c->op != TK_NE) return NULL;
    s = n->step;
    if (s->kind == ND_POST_INC && hl_same_lvar(s->lhs, v)) stp = 1;
    else if (s->kind == ND_POST_DEC && hl_same_lvar(s->lhs, v)) stp = -1;
    else if (s->kind == ND_COMP_ASSIGN && hl_same_lvar(s->lhs, v) &&
             s->rhs && s->rhs->kind == ND_NUM &&
             (s->op == TK_PLUS || s->op == TK_MINUS)) {
        stp = s->rhs->val;
        if (s->op == TK_MINUS) stp = 0 - stp;
    } else return NULL;
    if (stp == 0 || stp > 4096 || stp < -4096) return NULL;
    x0 = n->init->rhs->val;
    lim = c->rhs->val;
    if (x0 > 65536 || x0 < -65536 || lim > 65536 || lim < -65536) return NULL;
    if (uns && (x0 < 0 || lim < 0)) return NULL;
    x = x0;
    trips = 0;
    while (1) {
        if (c->op == TK_LT) go = x < lim;
        else if (c->op == TK_LE) go = x <= lim;
        else if (c->op == TK_GT) go = x > lim;
        else if (c->op == TK_GE) go = x >= lim;
        else go = x != lim;
        if (uns && x < 0) return NULL;
        if (!go) break;
        trips = trips + 1;
        if (trips > 200000) return NULL;
        x = x + stp;
    }
    if (trips < 2) return NULL;
    if (hl_peel_blocked(n->body, v, 0, 0)) return NULL;
    if (hl_inl_size(n->body, hl_peel_budget + 1) > hl_peel_budget) return NULL;
    hl_peel_find(n->body, v, x0, stp, trips, uns);
    if (hl_pp_n == 0) return NULL;
    nc = (Node *)malloc(sizeof(Node));
    nn = (Node *)malloc(sizeof(Node));
    if (!nc || !nn) { hl_pp_n = 0; return NULL; }
    memcpy(nc, c, sizeof(Node));
    memcpy(nn, c->rhs, sizeof(Node));
    nn->val = x0 + (trips - 1) * stp;
    nc->op = TK_NE;
    nc->rhs = nn;
    return nc;
}

/* The decided arm of an if this peel fixed: 1 then, 0 else, -1 not one */
static int hl_peel_decided(Node *n) {
    int j;
    j = hl_npeel_if - 1;
    while (j >= 0) {
        if (hl_peel_if[j] == n) return hl_peel_take[j];
        j = j - 1;
    }
    return -1;
}

/* Lower n peeled (hl_peel_plan gave nc): the rotated loop on nc, its ifs
 * decided as inside the loop, then one more body + step with them
 * decided as on the last pass. */
static void hl_for_peeled(Node *n, Node *nc) {
    int base;
    int np;
    int j;
    int cv;
    int pre_blk;
    int body_blk;
    int latch_blk;
    int exit_blk;
    np = hl_pp_n;
    base = hl_npeel_if;
    if (base + np > 16) np = 16 - base;
    j = 0;
    while (j < np) {
        hl_peel_if[base + j] = hl_pp_if[j];
        hl_peel_take[base + j] = hl_pp_loop[j];
        j = j + 1;
    }
    hl_npeel_if = base + np;

    pre_blk = hir_new_block();
    body_blk = hir_new_block();
    latch_blk = hir_new_block();
    exit_blk = hir_new_block();
    hl_expr(n->init);
    cv = hl_cond_val(nc);
    hi_emit(HI_BRC, 0, cv, pre_blk, exit_blk, NULL);
    hl_switch_block(pre_blk);
    hi_emit(HI_BR, 0, -1, -1, body_blk, NULL);
    hl_loop_push(exit_blk, latch_blk);
    hl_switch_block(body_blk);
    hl_stmt(n->body);
    if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, latch_blk, NULL);
    hl_switch_block(latch_blk);
    hl_expr(n->step);
    cv = hl_cond_val(nc);
    hi_emit(HI_BRC, 0, cv, body_blk, exit_blk, NULL);
    hl_loop_depth = hl_loop_depth - 1;
    hl_switch_block(exit_blk);

    /* the last pass: every decided if the other way */
    j = 0;
    while (j < np) {
        hl_peel_take[base + j] = !hl_peel_take[base + j];
        j = j + 1;
    }
    hl_stmt(n->body);
    if (!hl_terminated()) hl_expr(n->step);
    hl_npeel_if = base;
}

static int hl_inl_count_returns(Node *n) {
    int c;
    c = 0;
    /* a list walked, not recursed along (selfhost ISSUES-145) */
    for (; n; n = n->next) {
        if (n->kind == ND_RETURN) c = c + 1;
        c = c + hl_inl_count_returns(n->lhs);
        c = c + hl_inl_count_returns(n->rhs);
        c = c + hl_inl_count_returns(n->cond);
        c = c + hl_inl_count_returns(n->body);
        c = c + hl_inl_count_returns(n->init);
        c = c + hl_inl_count_returns(n->step);
        c = c + hl_inl_count_returns(n->els);
        c = c + hl_inl_count_returns(n->args);
    }
    return c;
}

/* One `return` and it is the last statement: the spliced body can fall
 * through with the value in a HIR inst.  No result alloca, no
 * continuation block, no extra BR.  `if (x) return a; return b` has
 * two returns and keeps the slot+phi path. */
static int hl_inl_is_tail_ret(Node *body) {
    Node *s;
    if (hl_inl_count_returns(body) != 1) return 0;
    s = body;
    if (s && s->kind == ND_BLOCK) s = s->body;
    while (s && s->next) s = s->next;
    return s && s->kind == ND_RETURN;
}

/* Lower a call by splicing the callee's body in.  Returns the result
 * value (and sets hl_hi for 64-bit results), or -1 for void. */
/* A call's per-argument arrays: nt of them, one block, as many entries
 * each as the call has arguments (hl_call_n says how many).  They were
 * fixed at 32 -- "too many call args (limit 32)", where C11 5.2.4.1 asks
 * for 127 -- and the inliner, which counted them while lowering them,
 * gave up at the 33rd with the first 32 already emitted. */
static int hl_call_n;
static int *hl_call_arrays(Node *args, int nt) {
    Node *a;
    int *b;
    hl_call_n = 0;
    a = args;
    while (a) { hl_call_n = hl_call_n + 1; a = a->next; }
    b = (int *)malloc((unsigned long)(nt * (hl_call_n + 1)) * sizeof(int));
    if (!b) {
        fdputs("s12cc: out of memory (call arguments)\n", 2);
        exit(1);
    }
    return b;
}

static int hl_inline_call(Node *call, Node *fn) {
    int *av;
    int *av_hi;
    int nargs;
    int save_shift;
    int save_ret_blk;
    int save_res;
    int save_res_ty;
    int save_direct;
    int save_rv;
    int save_rv_hi;
    int save_loop;
    int save_sw;
    int save_tag;
    int frame;
    int ret_blk;
    int res;
    int direct;
    int rv;
    Node *a;
    Node *pp;
    int i;

    /* 1. Actuals are evaluated in the CALLER's frame, before the shift
     *    moves offsets, and in argument order. */
    nargs = 0;
    av = hl_call_arrays(call->args, 2);
    av_hi = av + hl_call_n + 1;
    a = call->args;
    while (a) {
        av[nargs] = hl_expr(a);
        av_hi[nargs] = (ty_is_llong(a->ty) || ty_is_double(a->ty)) ? hl_hi : -1;
        nargs = nargs + 1;
        a = a->next;
    }

    /* 2. Reserve the callee's frame in the caller, 8-aligned so its
     *    doubles keep their alignment. */
    frame = fn->locals_size;
    if (frame < 0) frame = 0;
    frame = ((frame + 7) / 8) * 8;
    hl_temp_stack = ((hl_temp_stack + 7) / 8) * 8;

    save_shift = hl_inl_shift;
    save_ret_blk = hl_inl_ret_blk;
    save_res = hl_inl_res;
    save_res_ty = hl_inl_res_ty;
    save_direct = hl_inl_direct;
    save_rv = hl_inl_rv;
    save_rv_hi = hl_inl_rv_hi;
    save_loop = hl_inl_loop_base;
    save_sw = hl_inl_sw_base;

    /* Shift by the high-water mark BEFORE reserving, so the callee's
     * offsets (which run [-locals_size, 0)) land INSIDE the region we
     * are about to claim.  Taking the post-bump value put them below
     * the reserved area -- outside the frame the prologue allocates --
     * where they collided with later temps and with the caller's saved
     * registers.  LINPACK's residual check caught it only once a
     * callee big enough to allocate temps afterwards was inlined. */
    hl_inl_shift = hl_temp_stack;
    hl_temp_stack = hl_temp_stack + frame;
    save_tag = hl_inl_tag;
    hl_inl_serial = hl_inl_serial + 1;
    hl_inl_tag = hl_inl_serial;
    hl_inl_stack[hl_inl_depth] = fn;
    hl_inl_depth = hl_inl_depth + 1;
    hl_inl_depth_dbg = hl_inl_depth;
    /* A `break` in the callee must not bind to a caller loop: fence
     * the depths rather than zero them (see hl_inl_loop_base). */
    hl_inl_loop_base = hl_loop_depth;
    hl_inl_sw_base = hl_sw_depth;

    /* 3. Result: a single tail `return` falls through with the value
     *    in a HIR inst (GitHub issue 73 splice quality).  Multiple
     *    returns still use a slot + continuation so SSA can phi. */
    res = -1;
    ret_blk = -1;
    direct = hl_inl_is_tail_ret(fn->body);
    hl_inl_direct = direct;
    hl_inl_rv = -1;
    hl_inl_rv_hi = -1;
    if (!direct) {
        if (fn->ty != TY_VOID) {
            hl_temp_stack = hl_temp_stack + 8;
            res = hl_emit_temp_alloca(fn->ty, 0 - hl_temp_stack);
        }
        ret_blk = hir_new_block();
    }
    hl_inl_ret_blk = ret_blk;
    hl_inl_res = res;
    hl_inl_res_ty = fn->ty;

    /* 4. Bind parameters: store each actual into the (shifted) slot the
     *    callee's body already refers to. */
    pp = fn->args;
    i = 0;
    while (pp) {
        int slot;
        if (ty_is_llong(pp->ty) || ty_is_double(pp->ty)) {
#ifdef S12CC_X64_HOST
            slot = hl_get_alloca_id(hl_map_off(pp->offset), pp->ty, pp->slot_id);
            hi_emit(HI_STORE, pp->ty, slot, av[i], 0, NULL);
#else
            /* 8-byte typed, like a local of the type, so that
             * ssa_split_pair_allocas can take the word pair apart and
             * mem2reg promote it; a TY_INT slot kept every pair in
             * memory, stored and never read again. */
            slot = hl_get_alloca_id(hl_map_off(pp->offset), pp->ty, pp->slot_id);
            hi_emit(HI_STORE, TY_INT, slot, av[i], 0, NULL);
            {
                int a4;
                a4 = hi_emit(HI_ADDI, TY_INT, slot, -1, 4, NULL);
                hi_emit(HI_STORE, TY_INT, a4, av_hi[i], 0, NULL);
            }
#endif
        } else {
            slot = hl_get_alloca_id(hl_map_off(pp->offset), pp->ty, pp->slot_id);
            hi_emit(HI_STORE, pp->ty, slot, hl_narrow(pp->ty, av[i]), 0, NULL);
        }
        i = i + 1;
        pp = pp->next;
    }

    /* 5. The body.  ND_RETURN inside now stores to `res` and branches,
     *    or (direct) captures the value and falls through. */
    hl_stmt(fn->body);
    if (ret_blk >= 0) {
        if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, ret_blk, NULL);
        hl_switch_block(ret_blk);
    }

    /* 6. Result. */
    rv = -1;
    hl_hi = -1;
    if (direct) {
        rv = hl_inl_rv;
        hl_hi = hl_inl_rv_hi;
        hl_stat_inl_direct = hl_stat_inl_direct + 1;
    } else if (res >= 0) {
        if (ty_is_llong(fn->ty) || ty_is_double(fn->ty)) {
#ifdef S12CC_X64_HOST
            rv = hi_emit(HI_LOAD, fn->ty, res, -1, 0, NULL);
#else
            {
                int a4;
                rv = hi_emit(HI_LOAD, TY_INT, res, -1, 0, NULL);
                a4 = hi_emit(HI_ADDI, TY_INT, res, -1, 4, NULL);
                hl_hi = hi_emit(HI_LOAD, TY_INT, a4, -1, 0, NULL);
            }
#endif
        } else {
            rv = hi_emit(HI_LOAD, fn->ty, res, -1, 0, NULL);
        }
    }

    hl_inl_depth = hl_inl_depth - 1;
    hl_inl_shift = save_shift;
    hl_inl_tag = save_tag;
    hl_inl_ret_blk = save_ret_blk;
    hl_inl_res = save_res;
    hl_inl_res_ty = save_res_ty;
    hl_inl_direct = save_direct;
    hl_inl_rv = save_rv;
    hl_inl_rv_hi = save_rv_hi;
    hl_inl_loop_base = save_loop;
    hl_inl_sw_base = save_sw;
    hl_stat_inlined = hl_stat_inlined + 1;
    free(av);
    return rv;
}

/* Narrow a value to a char or short type.  C converts on assignment
 * (including += and ++/--), on parameter passing and on return; a
 * local of that type promoted to a register kept the wide value
 * (sqlite3StrIHash's u8 accumulator came back as 5443, and a column's
 * stored hash never matched again).  Return-site narrowing hid that
 * for `return h`; a compare of the local after `h += c` still saw 260
 * (GitHub issue 43). */
static int hl_narrow(int ty, int lv) {
    int tmp;
    if (ty_is_ptr(ty)) return lv;
    if ((ty & TY_BASE_MASK) == TY_CHAR) {
        if (ty & TY_UNSIGNED) {
            tmp = hi_emit(HI_ICONST, TY_INT, -1, -1, 255, NULL);
            return hi_emit(HI_AND, TY_INT, lv, tmp, 0, NULL);
        }
        tmp = hi_emit(HI_ICONST, TY_INT, -1, -1, 24, NULL);
        lv = hi_emit(HI_SLL, TY_INT, lv, tmp, 0, NULL);
        return hi_emit(HI_SRA, TY_INT, lv, tmp, 0, NULL);
    }
    if ((ty & TY_BASE_MASK) == TY_SHORT) {
        if (ty & TY_UNSIGNED) {
            tmp = hi_emit(HI_ICONST, TY_INT, -1, -1, 65535, NULL);
            return hi_emit(HI_AND, TY_INT, lv, tmp, 0, NULL);
        }
        tmp = hi_emit(HI_ICONST, TY_INT, -1, -1, 16, NULL);
        lv = hi_emit(HI_SLL, TY_INT, lv, tmp, 0, NULL);
        return hi_emit(HI_SRA, TY_INT, lv, tmp, 0, NULL);
    }
    return lv;
}

static int hl_ret_ty;   /* the current function's return type, for hl_narrow at return */

#ifndef S12CC_X64_HOST
/* c ? K1 : K2 for integer constants: K2 ^ ((K1 ^ K2) & -(c != 0)).
 * Three or four instructions in line, against a branch, a block split
 * and a phi; AES's xtime, (x & 0x80) ? 0x1b : 0, sat in every
 * MixColumns step and cut the round into blocks that CSE and load
 * forwarding could not see across.  Out of hl_expr, whose frame
 * stage07 can no longer grow. */
static int hl_const_select_ok(Node *n) {
    return n->lhs->kind == ND_NUM && n->rhs->kind == ND_NUM &&
           !ty_is_llong(n->ty) && !ty_is_fp(n->ty) && !ty_is_ptr(n->ty) &&
           !ty_is_llong(n->lhs->ty) && !ty_is_llong(n->rhs->ty) &&
           !ty_is_llong(n->cond->ty) && !ty_is_fp(n->cond->ty) &&
           !ty_is_ptr(n->cond->ty);
}

static int hl_const_select(Node *n) {
    int cv;
    int k;
    int sb;
    int sc;
    cv = hl_cond_val(n->cond);
    k = h_kind[cv];
    if (k >= HI_SEQ && k <= HI_SGEU) {
        sb = cv;
    } else {
        sc = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
        sb = hi_emit(HI_SNE, TY_INT, cv, sc, 0, NULL);
    }
    sb = hi_emit(HI_NEG, TY_INT, sb, -1, 0, NULL);
    sc = hi_emit(HI_ICONST, TY_INT, -1, -1, n->lhs->val ^ n->rhs->val, NULL);
    sb = hi_emit(HI_AND, TY_INT, sb, sc, 0, NULL);
    if (n->rhs->val == 0) return sb;
    sc = hi_emit(HI_ICONST, TY_INT, -1, -1, n->rhs->val, NULL);
    return hi_emit(HI_XOR, TY_INT, sb, sc, 0, NULL);
}
#endif

#ifndef S12CC_X64_HOST
/* memcpy(d, s, N) with N a small constant and d or s a local array:
 * copy element by element, in the array's own element type.  As a call
 * the array's address escapes and ssa_sroa_late leaves it in memory --
 * AES's `memcpy(out, s, 16)` kept the whole state in the frame; as
 * element loads and stores the state stays in registers and the copy
 * is sixteen stores. */
static Node *hl_mc_local(Node *a) {
    while (a && a->kind == ND_CAST) a = a->lhs;
    if (!a || a->kind != ND_VAR || !a->is_local || !a->is_array || a->arr_cols)
        return 0;
    return a;
}

static int hl_mc_elem(Node *v) {
    int ty;
    ty = v->ty;
    if (ty_is_ptr(ty)) ty = ty_deref(ty);
    if (ty_is_struct(ty) || ty_is_fp(ty)) return -1;
    if (ty_size(ty) != 1 && ty_size(ty) != 2 && ty_size(ty) != 4) return -1;
    return ty;
}

static int hl_small_memcpy_ok(Node *n) {
    Node *d;
    Node *s;
    Node *z;
    Node *v;
    int ty;
    if (!n->name || strcmp(n->name, "memcpy") != 0) return 0;
    d = n->args;
    if (!d) return 0;
    s = d->next;
    if (!s) return 0;
    z = s->next;
    if (!z || z->next || z->kind != ND_NUM) return 0;
    v = hl_mc_local(d);
    if (!v) v = hl_mc_local(s);
    if (!v) {
        /* Through pointers: words and a byte tail, as hl_copy_block
         * copies a struct (unaligned words are permitted).  SQLite's
         * sqlite3VdbeMemShallowCopy copies MEMCELLSIZE bytes a million
         * times in the 200,000-row run, sqlite3IsNaN eight bytes into a
         * double; each was a call. */
        return (z->val > 0 && z->val <= HL_COPY_INLINE) ? 2 : 0;
    }
    ty = hl_mc_elem(v);
    if (ty < 0) return 0;
    if (z->val <= 0 || z->val > 64 || z->val % ty_size(ty) != 0 ||
        z->val / ty_size(ty) > 16)
        return 0;
    return 1;
}

static int hl_small_memcpy(Node *n) {
    Node *v;
    int ty;
    int sz;
    int dv;
    int sv;
    int off;
    int t;
    v = hl_mc_local(n->args);
    if (!v) v = hl_mc_local(n->args->next);
    dv = hl_expr(n->args);
    sv = hl_expr(n->args->next);
    if (!v) {
        hl_copy_block(dv, sv, (int)n->args->next->next->val);
        return dv;
    }
    ty = hl_mc_elem(v);
    sz = ty_size(ty);
    off = 0;
    while (off < n->args->next->next->val) {
        t = hi_emit(HI_LOAD, ty, off ? hi_emit(HI_ADDI, HL_ADDR_TY, sv, -1, off, NULL) : sv,
                    -1, 0, NULL);
        hi_emit(HI_STORE, ty, off ? hi_emit(HI_ADDI, HL_ADDR_TY, dv, -1, off, NULL) : dv,
                t, 0, NULL);
        off = off + sz;
    }
    return dv;
}
#endif

/* A value stored into a _Bool is 0 or 1 (6.3.1.2): the C type says when.
 * For the stores whose new value the lowering computes itself --
 * compound assignment, ++ and -- -- where sema cannot insert the test. */
static int hl_bool_value(Node *n, int v) {
    int z;
    if (n->cty <= 0 || ct_kindof(ct_unqual(n->cty)) != CT_BOOL) return v;
    z = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
    return hi_emit(HI_SNE, TY_INT, v, z, 0, NULL);
}

#ifndef S12CC_NATIVE_F64
/* Postfix ++/-- on a soft-pair double, as the compound-assignment path
 * does it: old_lo is only the LO word, and HI_FADD with TY_DOUBLE has
 * no slow32 pattern -- the float path added a float 1.0 to the low word,
 * and d++ left d as it was.  The value is the old pair (hl_hi = its HI).
 * Kept out of hl_expr, which is already the largest function stage07
 * compiles. */
static int hl_postincdec_f64(int addr, int old_lo, int inc) {
    int a4;
    int old_hi;
    int one;
    int one_hi;
    int cb;
    int r_lo;
    a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
    old_hi = hi_emit(HI_LOAD, TY_INT, a4, -1, 0, NULL);
    one = hi_emit(HI_ICONST, TY_INT, -1, -1, 1, NULL);
    one = hl_promote_to_f64(one, TY_INT);
    one_hi = hl_hi;
    cb = h_ncarg;
    hl_carg_push(old_lo);
    hl_carg_push(old_hi);
    hl_carg_push(one);
    hl_carg_push(one_hi);
    if (inc)
        r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_add");
    else
        r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_sub");
    h_cbase[r_lo] = cb;
    hl_hi = hi_emit(HI_CALLHI, TY_INT, r_lo, -1, 0, NULL);
    hi_emit(HI_STORE, TY_INT, addr, r_lo, 0, NULL);
    a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
    hi_emit(HI_STORE, TY_INT, a4, hl_hi, 0, NULL);
    hl_hi = old_hi;
    return old_lo;
}
#endif

/* hl_expr, with sema's complex temporaries before it (its body is the
 * compiler's largest function, and is kept from growing) */
static int hl_expr_main(Node *n);
static int hl_expr(Node *n) {
    if (n && n->kind == ND_CTEMP) {
        if (ty_is_struct(n->ty)) return hl_ctemp_addr(n);
        return hi_emit(HI_LOAD, n->ty, hl_ctemp_addr(n), -1, 0, NULL);
    }
    if (n && (n->kind == ND_CPLX || n->kind == ND_CPART)) {
        p_error("a complex operation outside a function needs constant operands");
        return -1;
    }
    return hl_expr_main(n);
}

static int hl_expr_main(Node *n) {
    int lv;
    int rv;
    int cv;
    int addr;
    int val;
    int zero;
    int tmp;
    int tmp_off;
    int elem_sz;
    int scale;
    int kind;
    int rhs_blk;
    int then_blk;
    int else_blk;
    int join_blk;
    int carg_base;
    int nargs;
    int i;
    int old_val;
    int new_val;
    int callee;
    Node *a;

    if (!n) return -1;

    /* Integer literal */
    if (n->kind == ND_NUM) {
        if (ty_is_llong(n->ty)) {
            /* 64-bit literal — HIR's h_val is only 32 bits, so a single
             * HI_ICONST can't carry the full value.  Materialise it the
             * same way ND_FNUM does for native doubles: alloca 8 bytes,
             * store lo at +0 and hi at +4, then LOAD as TY_LLONG.  On
             * 64-bit hosts (cc-x64 / cc-a64) the codegen's spill-load
             * collapse makes the alloca virtual when the value is used
             * in registers; on slow32 native the alloca / store / load
             * fall out as regular memory ops, which is the only way to
             * stage a 64-bit constant on that target. */
            int ilo;
            int ihi;
#ifdef S12CC_X64_HOST
            int tmp_alloca;
            int addr4;
            hl_temp_stack = hl_temp_stack + 8;
            tmp_alloca = hl_emit_temp_alloca(TY_LLONG, 0 - hl_temp_stack);
            ilo = hi_emit(HI_ICONST, TY_INT, -1, -1, n->val, NULL);
            ihi = hi_emit(HI_ICONST, TY_INT, -1, -1, n->val_hi, NULL);
            hi_emit(HI_STORE, TY_INT, tmp_alloca, ilo, 0, NULL);
            addr4 = hi_emit(HI_ADDI, HL_ADDR_TY, tmp_alloca, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, addr4, ihi, 0, NULL);
            return hi_emit(HI_LOAD, n->ty, tmp_alloca, -1, 0, NULL);
#else
            /* slow32 native: TY_LLONG is two 32-bit halves, passed via
             * the hl_hi side channel. */
            ilo = hi_emit(HI_ICONST, TY_INT, -1, -1, n->val, NULL);
            ihi = hi_emit(HI_ICONST, TY_INT, -1, -1, n->val_hi, NULL);
            hl_hi = ihi;
            return ilo;
#endif
        }
        return hi_emit(HI_ICONST, n->ty, -1, -1, n->val, NULL);
    }

    /* Float/double literal */
    if (n->kind == ND_FNUM) {
        if (ty_is_double(n->ty)) {
#ifdef S12CC_NATIVE_F64
            /* Native: materialise the 64-bit constant via a temp alloca
             * (two int STOREs lo/hi, then one TY_DOUBLE LOAD).  The
             * codegen will collapse alloca+store+load into a register
             * mov in most cases via SLF.  TODO: dedicated HI_DCONST
             * with rodata pool would be cleaner. */
            int tmp_alloca;
            int flo;
            int fhi;
            int addr4;
            hl_temp_stack = hl_temp_stack + 8;
            tmp_alloca = hl_emit_temp_alloca(TY_DOUBLE, 0 - hl_temp_stack);
            flo = hi_emit(HI_ICONST, TY_INT, -1, -1, n->val, NULL);
            fhi = hi_emit(HI_ICONST, TY_INT, -1, -1, n->val_hi, NULL);
            hi_emit(HI_STORE, TY_INT, tmp_alloca, flo, 0, NULL);
            addr4 = hi_emit(HI_ADDI, HL_ADDR_TY, tmp_alloca, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, addr4, fhi, 0, NULL);
            return hi_emit(HI_LOAD, TY_DOUBLE, tmp_alloca, -1, 0, NULL);
#else
            /* f64: lo bits in val, hi bits in val_hi — treated like llong */
            int flo;
            int fhi;
            flo = hi_emit(HI_ICONST, TY_INT, -1, -1, n->val, NULL);
            fhi = hi_emit(HI_ICONST, TY_INT, -1, -1, n->val_hi, NULL);
            hl_hi = fhi;
            return flo;
#endif
        }
        /* f32: bits stored as int, same representation */
        return hi_emit(HI_ICONST, TY_FLOAT, -1, -1, n->val, NULL);
    }

    /* String literal */
    if (n->kind == ND_STRING) {
        return hi_emit(HI_SADDR, n->ty, -1, -1, n->val, NULL);
    }

    /* GNU inline asm subset */
    if (n->kind == ND_ASM) {
        if (n->val == ASM_A64_MRS_CNTVCT) {
            val = hi_emit(HI_A64_MRS_CNTVCT, n->lhs ? n->lhs->ty : TY_LLONG,
                          -1, -1, 0, NULL);
            if (n->lhs) {
                addr = hl_addr(n->lhs);
                hi_emit(HI_STORE, n->lhs->ty, addr, val, 0, NULL);
            }
            return val;
        }
        if (n->val == ASM_A64_DBT_TRAMPOLINE) {
            int av[8];
            int base;
            Node *aa;
            aa = n->args;
            nargs = 0;
            while (aa) {
                if (nargs >= 8) p_error("too many asm args");
                av[nargs] = hl_expr(aa);
                nargs = nargs + 1;
                aa = aa->next;
            }
            base = h_ncarg;
            i = 0;
            while (i < nargs) {
                hl_carg_push(av[i]);
                i = i + 1;
            }
            val = hi_emit(HI_A64_DBT_TRAMPOLINE, TY_INT, -1, -1, nargs, NULL);
            h_cbase[val] = base;
            return val;
        }
        if (n->val == ASM_A64_DC_CVAU || n->val == ASM_A64_IC_IVAU) {
            if (!n->args) p_error("cache maintenance asm needs one operand");
            val = hl_expr(n->args);
            if (n->val == ASM_A64_DC_CVAU)
                return hi_emit(HI_A64_DC_CVAU, TY_INT, val, -1, 0, NULL);
            return hi_emit(HI_A64_IC_IVAU, TY_INT, val, -1, 0, NULL);
        }
        if (n->val == ASM_A64_DSB_ISH) {
            return hi_emit(HI_A64_DSB_ISH, TY_INT, -1, -1, 0, NULL);
        }
        if (n->val == ASM_A64_ISB) {
            return hi_emit(HI_A64_ISB, TY_INT, -1, -1, 0, NULL);
        }
        if (n->val == ASM_X64_RDTSC) {
            /* Outputs are "=a"(lo), "=d"(hi) — two 32-bit lvalues.
             * Lower as: emit HI_X64_RDTSC with src1 = &lo, src2 = &hi.
             * Codegen issues `lfence;rdtsc` and stores eax/edx via the
             * passed pointers. */
            int lo_addr; int hi_addr;
            Node *out;
            out = n->lhs;
            if (!out || !out->next) p_error("rdtsc asm needs two outputs");
            lo_addr = hl_addr(out);
            hi_addr = hl_addr(out->next);
            return hi_emit(HI_X64_RDTSC, TY_INT, lo_addr, hi_addr, 0, NULL);
        }
        if (n->val == ASM_X64_DBT_TRAMPOLINE) {
            int av[8];
            int base;
            Node *aa;
            aa = n->args;
            nargs = 0;
            while (aa) {
                if (nargs >= 8) p_error("too many asm args");
                av[nargs] = hl_expr(aa);
                nargs = nargs + 1;
                aa = aa->next;
            }
            base = h_ncarg;
            i = 0;
            while (i < nargs) {
                hl_carg_push(av[i]);
                i = i + 1;
            }
            val = hi_emit(HI_X64_DBT_TRAMPOLINE, TY_INT, -1, -1, nargs, NULL);
            h_cbase[val] = base;
            return val;
        }
        if (n->val == ASM_S32_GETSP) return hi_emit(HI_GETSP, TY_INT, -1, -1, 0, NULL);
        if (n->val == ASM_S32_SETSP) {
            val = hl_expr(n->args);
            hi_emit(HI_SETSP, TY_INT, val, -1, 0, NULL);
            return val;
        }
        if (n->val == ASM_S32_VLA_ALLOC) return hl_vla_alloc(hl_expr(n->args));
        p_error("unsupported inline asm");
        return -1;
    }

    /* Variable */
    if (n->kind == ND_VAR) {
        if (n->is_array || ty_is_struct(n->ty) || hl_is_vla_obj(n)) {
            return hl_addr(n);
        }
        addr = hl_addr(n);
#ifdef S12CC_X64_HOST
        if (ty_is_llong(n->ty))
            return hi_emit(HI_LOAD, TY_LLONG, addr, -1, 0, NULL);
#endif
#ifdef S12CC_NATIVE_F64
        if (ty_is_double(n->ty))
            return hi_emit(HI_LOAD, TY_DOUBLE, addr, -1, 0, NULL);
#endif
        if (ty_is_llong(n->ty) || ty_is_double(n->ty)) {
            lv = hi_emit(HI_LOAD, TY_INT, addr, -1, 0, NULL);
            tmp = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            hl_hi = hi_emit(HI_LOAD, TY_INT, tmp, -1, 0, NULL);
            return lv;
        }
        return hi_emit(HI_LOAD, n->ty, addr, -1, 0, NULL);
    }

    /* Assignment */
    if (n->kind == ND_ASSIGN) {
        /* Bit-field LHS: RMW the storage unit; return rhs as the
         * assignment-expression value (C99 says the converted value, but
         * truncation is only observable on overflow, which most callers
         * don't depend on). */
        if (n->lhs->kind == ND_MEMBER && n->lhs->bit_width > 0) {
            int base_addr;
            int rhs_val;
            base_addr = hl_bf_unit_addr(n->lhs);
            rhs_val = hl_expr(n->rhs);
            hl_bf_write(base_addr, n->lhs, rhs_val);
            return rhs_val;
        }
        if (ty_is_struct(n->ty)) {
            /* Struct assignment: word-by-word copy */
            int sa;
            int da;
            int sz;
            int off;
            int tmp;
            int sp;
            int dp;
            sa = hl_expr(n->rhs);  /* address of source (works for vars, calls, members) */
            da = hl_addr(n->lhs);
            sz = ty_size(n->ty);
            hl_copy_block(da, sa, sz);
            return da;
        }
#ifdef S12CC_X64_HOST
        if (ty_is_llong(n->ty)) {
            val = hl_expr(n->rhs);
            val = hl_widen_native64(val, n->rhs->ty);
            addr = hl_addr(n->lhs);
            hi_emit(HI_STORE, TY_LLONG, addr, val, 0, NULL);
            return val;
        }
#endif
        if (ty_is_llong(n->ty)) {
            int val_hi;
            int addr4;
            val = hl_expr(n->rhs);
            val_hi = hl_hi;
            if (!ty_is_llong(n->rhs->ty)) {
                hl_widen64(val, n->rhs->ty, &val, &val_hi);
            }
            addr = hl_addr(n->lhs);
            hi_emit(HI_STORE, TY_INT, addr, val, 0, NULL);
            addr4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, addr4, val_hi, 0, NULL);
            hl_hi = val_hi;
            return val;
        }
        if (ty_is_double(n->ty)) {
#ifdef S12CC_NATIVE_F64
            /* Native: single 8-byte STORE.  Promote the rhs through
             * HI_FCVT_*toD if it isn't already a double. */
            val = hl_expr(n->rhs);
            if (!ty_is_double(n->rhs->ty)) {
                if (ty_is_float(n->rhs->ty)) {
                    val = hi_emit(HI_FCVT_FtoD, TY_DOUBLE, val, -1, 0, NULL);
                } else {
                    val = hl_int_to_fp(val, -1, n->rhs->ty, TY_DOUBLE);
                }
            }
            addr = hl_addr(n->lhs);
            hi_emit(HI_STORE, TY_DOUBLE, addr, val, 0, NULL);
            return val;
#else
            int val_hi;
            int addr4;
            val = hl_expr(n->rhs);
            val_hi = hl_hi;
            if (!ty_is_double(n->rhs->ty)) {
                val = hl_promote_to_f64(val, n->rhs->ty);
                val_hi = hl_hi;
            }
            addr = hl_addr(n->lhs);
            hi_emit(HI_STORE, TY_INT, addr, val, 0, NULL);
            addr4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, addr4, val_hi, 0, NULL);
            hl_hi = val_hi;
            return val;
#endif
        }
        val = hl_expr(n->rhs);
        val = hl_narrow(n->ty, val);
        addr = hl_addr(n->lhs);
        hi_emit(HI_STORE, n->ty, addr, val, 0, NULL);
        return val;
    }

    /* Unary operations */
    if (n->kind == ND_UNARY) {
        if (n->op == TK_MINUS) {
#ifdef S12CC_X64_HOST
            if (ty_is_llong(n->ty)) {
                lv = hl_expr(n->lhs);
                return hi_emit(HI_NEG, TY_LLONG, lv, -1, 0, NULL);
            }
#endif
            if (ty_is_llong(n->ty)) {
                int lv_hi;
                int r_lo;
                int r_hi;
                int borrow;
                int z;
                lv = hl_expr(n->lhs);
                lv_hi = hl_hi;
                if (!ty_is_llong(n->lhs->ty)) hl_widen64(lv, n->lhs->ty, &lv, &lv_hi);
                z = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
                r_lo = hi_emit(HI_SUB, TY_INT, z, lv, 0, NULL);
                borrow = hi_emit(HI_SLTU, TY_INT, z, lv, 0, NULL);
                r_hi = hi_emit(HI_SUB, TY_INT, z, lv_hi, 0, NULL);
                r_hi = hi_emit(HI_SUB, TY_INT, r_hi, borrow, 0, NULL);
                hl_hi = r_hi;
                return r_lo;
            }
            lv = hl_expr(n->lhs);
            if (ty_is_double(n->lhs->ty)) {
#ifdef S12CC_NATIVE_F64
                return hi_emit(HI_FNEG, TY_DOUBLE, lv, -1, 0, NULL);
#else
                int d_hi;
                int cb;
                d_hi = hl_hi;
                cb = h_ncarg;
                hl_carg_push(lv);
                hl_carg_push(d_hi);
                lv = hi_emit(HI_CALL, TY_INT, -1, -1, 2, "__fp64_neg");
                h_cbase[lv] = cb;
                hl_hi = hi_emit(HI_CALLHI, TY_INT, lv, -1, 0, NULL);
                return lv;
#endif
            }
            if (ty_is_float(n->lhs->ty))
                return hi_emit(HI_FNEG, TY_FLOAT, lv, -1, 0, NULL);
            return hi_emit(HI_NEG, n->ty, lv, -1, 0, NULL);
        }
        if (n->op == TK_BANG) {
#ifdef S12CC_X64_HOST
            if (ty_is_llong(n->lhs->ty)) {
                lv = hl_expr(n->lhs);
                return hi_emit(HI_NOT, TY_INT, lv, -1, 0, NULL);
            }
#endif
            if (ty_is_llong(n->lhs->ty)) {
                int lv_hi;
                int eq_lo;
                int eq_hi;
                int z;
                lv = hl_expr(n->lhs);
                lv_hi = hl_hi;
                z = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
                eq_lo = hi_emit(HI_SEQ, TY_INT, lv, z, 0, NULL);
                eq_hi = hi_emit(HI_SEQ, TY_INT, lv_hi, z, 0, NULL);
                return hi_emit(HI_AND, TY_INT, eq_lo, eq_hi, 0, NULL);
            }
#ifndef S12CC_X64_HOST
            /* !double / !float are FP compares against +0.0 — a raw
             * word NOT is pair-blind (dtoa returned "0" for 255.0). */
            if (ty_is_fp(n->lhs->ty)) {
                lv = hl_expr(n->lhs);
                lv = hl_truthy(n->lhs->ty, lv);
                return hi_emit(HI_NOT, TY_INT, lv, -1, 0, NULL);
            }
#endif
            lv = hl_expr(n->lhs);
            return hi_emit(HI_NOT, n->ty, lv, -1, 0, NULL);
        }
        if (n->op == TK_TILDE) {
#ifdef S12CC_X64_HOST
            if (ty_is_llong(n->ty)) {
                lv = hl_expr(n->lhs);
                return hi_emit(HI_BNOT, TY_LLONG, lv, -1, 0, NULL);
            }
#endif
            if (ty_is_llong(n->ty)) {
                int lv_hi;
                lv = hl_expr(n->lhs);
                lv_hi = hl_hi;
                if (!ty_is_llong(n->lhs->ty)) hl_widen64(lv, n->lhs->ty, &lv, &lv_hi);
                lv = hi_emit(HI_BNOT, TY_INT, lv, -1, 0, NULL);
                hl_hi = hi_emit(HI_BNOT, TY_INT, lv_hi, -1, 0, NULL);
                return lv;
            }
            lv = hl_expr(n->lhs);
            return hi_emit(HI_BNOT, n->ty, lv, -1, 0, NULL);
        }
        if (n->op == TK_STAR) {
            lv = hl_expr(n->lhs);
            if (n->is_vol && lv >= 0) h_voladdr[lv] = 1;
            if (ty_is_struct(n->ty)) return lv;
            /* *q, q pointing to an array: the array, decayed -- the
             * address q holds, not a load from it */
            if (hl_is_array_value(n)) return lv;
#ifdef S12CC_X64_HOST
            if (ty_is_llong(n->ty)) {
                return hi_emit(HI_LOAD, TY_LLONG, lv, -1, 0, NULL);
            }
#endif
#ifdef S12CC_NATIVE_F64
            if (ty_is_double(n->ty)) {
                return hi_emit(HI_LOAD, TY_DOUBLE, lv, -1, 0, NULL);
            }
#endif
            if (ty_is_double(n->ty) || ty_is_llong(n->ty)) {
                int t2;
                val = hi_emit(HI_LOAD, TY_INT, lv, -1, 0, NULL);
                t2 = hi_emit(HI_ADDI, HL_ADDR_TY, lv, -1, 4, NULL);
                hl_hi = hi_emit(HI_LOAD, TY_INT, t2, -1, 0, NULL);
                return val;
            }
            return hi_emit(HI_LOAD, n->ty, lv, -1, 0, NULL);
        }
        if (n->op == TK_AMP) {
            return hl_addr(n->lhs);
        }
        p_error("unknown unary (hir)");
        return -1;
    }

    /* Binary operations */
    if (n->kind == ND_BINOP) {
        /* Short-circuit && */
        if (n->op == TK_LAND) {
            tmp_off = hl_alloc_temp();
            tmp = hl_emit_temp_alloca(TY_INT, tmp_off);
            lv = hl_cond_val(n->lhs);
            rhs_blk = hir_new_block();
            else_blk = hir_new_block();
            join_blk = hir_new_block();
            hi_emit(HI_BRC, 0, lv, rhs_blk, else_blk, NULL);

            hl_switch_block(rhs_blk);
            rv = hl_cond_val(n->rhs);
            zero = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
            val = hi_emit(HI_SNE, TY_INT, rv, zero, 0, NULL);
            hi_emit(HI_STORE, TY_INT, tmp, val, 0, NULL);
            hi_emit(HI_BR, 0, -1, -1, join_blk, NULL);

            hl_switch_block(else_blk);
            zero = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
            hi_emit(HI_STORE, TY_INT, tmp, zero, 0, NULL);
            hi_emit(HI_BR, 0, -1, -1, join_blk, NULL);

            hl_switch_block(join_blk);
            return hi_emit(HI_LOAD, TY_INT, tmp, -1, 0, NULL);
        }

        /* Short-circuit || */
        if (n->op == TK_LOR) {
            tmp_off = hl_alloc_temp();
            tmp = hl_emit_temp_alloca(TY_INT, tmp_off);
            lv = hl_cond_val(n->lhs);
            rhs_blk = hir_new_block();
            then_blk = hir_new_block();
            join_blk = hir_new_block();
            hi_emit(HI_BRC, 0, lv, then_blk, rhs_blk, NULL);

            hl_switch_block(rhs_blk);
            rv = hl_cond_val(n->rhs);
            zero = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
            val = hi_emit(HI_SNE, TY_INT, rv, zero, 0, NULL);
            hi_emit(HI_STORE, TY_INT, tmp, val, 0, NULL);
            hi_emit(HI_BR, 0, -1, -1, join_blk, NULL);

            hl_switch_block(then_blk);
            val = hi_emit(HI_ICONST, TY_INT, -1, -1, 1, NULL);
            hi_emit(HI_STORE, TY_INT, tmp, val, 0, NULL);
            hi_emit(HI_BR, 0, -1, -1, join_blk, NULL);

            hl_switch_block(join_blk);
            return hi_emit(HI_LOAD, TY_INT, tmp, -1, 0, NULL);
        }

        /* 64-bit binary operations */
        if (hl_is_ll_binop(n)) {
#ifdef S12CC_X64_HOST
        {
            int llong_cmp;
            llong_cmp = sema_is_cmp(n->op) && (ty_is_llong(n->lhs->ty) || ty_is_llong(n->rhs->ty));
            lv = hl_expr(n->lhs);
            rv = hl_expr(n->rhs);
            /* Widen non-llong operand to llong if the other is llong */
            if (ty_is_llong(n->lhs->ty) && !ty_is_llong(n->rhs->ty)) {
                if (n->rhs->ty & TY_UNSIGNED)
                    rv = hi_emit(HI_ZEXT32, TY_LLONG, rv, -1, 0, NULL);
                else
                    rv = hi_emit(HI_SEXT32, TY_LLONG, rv, -1, 0, NULL);
            }
            if (ty_is_llong(n->rhs->ty) && !ty_is_llong(n->lhs->ty)) {
                if (n->lhs->ty & TY_UNSIGNED)
                    lv = hi_emit(HI_ZEXT32, TY_LLONG, lv, -1, 0, NULL);
                else
                    lv = hi_emit(HI_SEXT32, TY_LLONG, lv, -1, 0, NULL);
            }
            if (n->op == TK_PLUS) return hi_emit(HI_ADD, TY_LLONG, lv, rv, 0, NULL);
            if (n->op == TK_MINUS) return hi_emit(HI_SUB, TY_LLONG, lv, rv, 0, NULL);
            if (n->op == TK_STAR) return hi_emit(HI_MUL, TY_LLONG, lv, rv, 0, NULL);
            if (n->op == TK_SLASH) {
                if (n->ty & TY_UNSIGNED) return hi_emit(HI_DIV, TY_LLONG | TY_UNSIGNED, lv, rv, 0, NULL);
                return hi_emit(HI_DIV, TY_LLONG, lv, rv, 0, NULL);
            }
            if (n->op == TK_PERCENT) {
                if (n->ty & TY_UNSIGNED) return hi_emit(HI_REM, TY_LLONG | TY_UNSIGNED, lv, rv, 0, NULL);
                return hi_emit(HI_REM, TY_LLONG, lv, rv, 0, NULL);
            }
            if (n->op == TK_AMP) return hi_emit(HI_AND, TY_LLONG, lv, rv, 0, NULL);
            if (n->op == TK_PIPE) return hi_emit(HI_OR, TY_LLONG, lv, rv, 0, NULL);
            if (n->op == TK_CARET) return hi_emit(HI_XOR, TY_LLONG, lv, rv, 0, NULL);
            if (n->op == TK_LSHIFT) return hi_emit(HI_SLL, TY_LLONG, lv, rv, 0, NULL);
            if (n->op == TK_RSHIFT) {
                if (n->ty & TY_UNSIGNED) return hi_emit(HI_SRL, TY_LLONG, lv, rv, 0, NULL);
                return hi_emit(HI_SRA, TY_LLONG, lv, rv, 0, NULL);
            }
            if (n->op == TK_EQ) return hi_emit(HI_SEQ, TY_INT, lv, rv, 0, NULL);
            if (n->op == TK_NE) return hi_emit(HI_SNE, TY_INT, lv, rv, 0, NULL);
            if (n->op == TK_LT) {
                if (llong_cmp && (hl_cmp_ty(n) & TY_UNSIGNED))
                    return hi_emit(HI_SLTU, TY_INT, lv, rv, 0, NULL);
                return hi_emit(HI_SLT, TY_INT, lv, rv, 0, NULL);
            }
            if (n->op == TK_GT) {
                if (llong_cmp && (hl_cmp_ty(n) & TY_UNSIGNED))
                    return hi_emit(HI_SGTU, TY_INT, lv, rv, 0, NULL);
                return hi_emit(HI_SGT, TY_INT, lv, rv, 0, NULL);
            }
            if (n->op == TK_LE) {
                if (llong_cmp && (hl_cmp_ty(n) & TY_UNSIGNED))
                    return hi_emit(HI_SLEU, TY_INT, lv, rv, 0, NULL);
                return hi_emit(HI_SLE, TY_INT, lv, rv, 0, NULL);
            }
            if (n->op == TK_GE) {
                if (llong_cmp && (hl_cmp_ty(n) & TY_UNSIGNED))
                    return hi_emit(HI_SGEU, TY_INT, lv, rv, 0, NULL);
                return hi_emit(HI_SGE, TY_INT, lv, rv, 0, NULL);
            }
        }
#endif
            int lv_hi;
            int rv_hi;
            int r_lo;
            int r_hi;
            int carry;
            int carg_base2;
            int eq_lo;
            int eq_hi;
            int hi_lt;
            int hi_eq;
            int lo_lt;
            int tmp2;

            lv = hl_expr(n->lhs);
            lv_hi = hl_hi;
            if (!ty_is_llong(n->lhs->ty)) hl_widen64(lv, n->lhs->ty, &lv, &lv_hi);
            rv = hl_expr(n->rhs);
            rv_hi = hl_hi;
            if (!ty_is_llong(n->rhs->ty)) hl_widen64(rv, n->rhs->ty, &rv, &rv_hi);

            if (n->op == TK_PLUS) {
                r_lo = hi_emit(HI_ADD, TY_INT, lv, rv, 0, NULL);
                carry = hi_emit(HI_SLTU, TY_INT, r_lo, lv, 0, NULL);
                r_hi = hi_emit(HI_ADD, TY_INT, lv_hi, rv_hi, 0, NULL);
                r_hi = hi_emit(HI_ADD, TY_INT, r_hi, carry, 0, NULL);
                hl_hi = r_hi;
                return r_lo;
            }
            if (n->op == TK_MINUS) {
                carry = hi_emit(HI_SLTU, TY_INT, lv, rv, 0, NULL);
                r_lo = hi_emit(HI_SUB, TY_INT, lv, rv, 0, NULL);
                r_hi = hi_emit(HI_SUB, TY_INT, lv_hi, rv_hi, 0, NULL);
                r_hi = hi_emit(HI_SUB, TY_INT, r_hi, carry, 0, NULL);
                hl_hi = r_hi;
                return r_lo;
            }
            if (n->op == TK_AMP) {
                r_lo = hi_emit(HI_AND, TY_INT, lv, rv, 0, NULL);
                hl_hi = hi_emit(HI_AND, TY_INT, lv_hi, rv_hi, 0, NULL);
                return r_lo;
            }
            if (n->op == TK_PIPE) {
                r_lo = hi_emit(HI_OR, TY_INT, lv, rv, 0, NULL);
                hl_hi = hi_emit(HI_OR, TY_INT, lv_hi, rv_hi, 0, NULL);
                return r_lo;
            }
            if (n->op == TK_CARET) {
                r_lo = hi_emit(HI_XOR, TY_INT, lv, rv, 0, NULL);
                hl_hi = hi_emit(HI_XOR, TY_INT, lv_hi, rv_hi, 0, NULL);
                return r_lo;
            }
            /* Comparisons — result is TY_INT */
            if (n->op == TK_EQ) {
                eq_lo = hi_emit(HI_SEQ, TY_INT, lv, rv, 0, NULL);
                eq_hi = hi_emit(HI_SEQ, TY_INT, lv_hi, rv_hi, 0, NULL);
                return hi_emit(HI_AND, TY_INT, eq_lo, eq_hi, 0, NULL);
            }
            if (n->op == TK_NE) {
                eq_lo = hi_emit(HI_SNE, TY_INT, lv, rv, 0, NULL);
                eq_hi = hi_emit(HI_SNE, TY_INT, lv_hi, rv_hi, 0, NULL);
                return hi_emit(HI_OR, TY_INT, eq_lo, eq_hi, 0, NULL);
            }
            if (n->op == TK_LT) {
                if (hl_cmp_ty(n) & TY_UNSIGNED) {
                    hi_lt = hi_emit(HI_SLTU, TY_INT, lv_hi, rv_hi, 0, NULL);
                    hi_eq = hi_emit(HI_SEQ, TY_INT, lv_hi, rv_hi, 0, NULL);
                } else {
                    hi_lt = hi_emit(HI_SLT, TY_INT, lv_hi, rv_hi, 0, NULL);
                    hi_eq = hi_emit(HI_SEQ, TY_INT, lv_hi, rv_hi, 0, NULL);
                }
                lo_lt = hi_emit(HI_SLTU, TY_INT, lv, rv, 0, NULL);
                tmp2 = hi_emit(HI_AND, TY_INT, hi_eq, lo_lt, 0, NULL);
                return hi_emit(HI_OR, TY_INT, hi_lt, tmp2, 0, NULL);
            }
            if (n->op == TK_GT) {
                if (hl_cmp_ty(n) & TY_UNSIGNED) {
                    hi_lt = hi_emit(HI_SLTU, TY_INT, rv_hi, lv_hi, 0, NULL);
                    hi_eq = hi_emit(HI_SEQ, TY_INT, lv_hi, rv_hi, 0, NULL);
                } else {
                    hi_lt = hi_emit(HI_SLT, TY_INT, rv_hi, lv_hi, 0, NULL);
                    hi_eq = hi_emit(HI_SEQ, TY_INT, lv_hi, rv_hi, 0, NULL);
                }
                lo_lt = hi_emit(HI_SLTU, TY_INT, rv, lv, 0, NULL);
                tmp2 = hi_emit(HI_AND, TY_INT, hi_eq, lo_lt, 0, NULL);
                return hi_emit(HI_OR, TY_INT, hi_lt, tmp2, 0, NULL);
            }
            if (n->op == TK_LE) {
                /* a <= b  is  !(b < a) */
                if (hl_cmp_ty(n) & TY_UNSIGNED) {
                    hi_lt = hi_emit(HI_SLTU, TY_INT, rv_hi, lv_hi, 0, NULL);
                    hi_eq = hi_emit(HI_SEQ, TY_INT, lv_hi, rv_hi, 0, NULL);
                } else {
                    hi_lt = hi_emit(HI_SLT, TY_INT, rv_hi, lv_hi, 0, NULL);
                    hi_eq = hi_emit(HI_SEQ, TY_INT, lv_hi, rv_hi, 0, NULL);
                }
                lo_lt = hi_emit(HI_SLTU, TY_INT, rv, lv, 0, NULL);
                tmp2 = hi_emit(HI_AND, TY_INT, hi_eq, lo_lt, 0, NULL);
                tmp2 = hi_emit(HI_OR, TY_INT, hi_lt, tmp2, 0, NULL);
                return hi_emit(HI_NOT, TY_INT, tmp2, -1, 0, NULL);
            }
            if (n->op == TK_GE) {
                /* a >= b  is  !(a < b) */
                if (hl_cmp_ty(n) & TY_UNSIGNED) {
                    hi_lt = hi_emit(HI_SLTU, TY_INT, lv_hi, rv_hi, 0, NULL);
                    hi_eq = hi_emit(HI_SEQ, TY_INT, lv_hi, rv_hi, 0, NULL);
                } else {
                    hi_lt = hi_emit(HI_SLT, TY_INT, lv_hi, rv_hi, 0, NULL);
                    hi_eq = hi_emit(HI_SEQ, TY_INT, lv_hi, rv_hi, 0, NULL);
                }
                lo_lt = hi_emit(HI_SLTU, TY_INT, lv, rv, 0, NULL);
                tmp2 = hi_emit(HI_AND, TY_INT, hi_eq, lo_lt, 0, NULL);
                tmp2 = hi_emit(HI_OR, TY_INT, hi_lt, tmp2, 0, NULL);
                return hi_emit(HI_NOT, TY_INT, tmp2, -1, 0, NULL);
            }
            /* Mul in instructions (hl_ll_mul); Div/Rem/Shifts -- a CALL to the helper */
            if (n->op == TK_STAR) return hl_ll_mul(lv, lv_hi, rv, rv_hi);
            if (n->op == TK_SLASH) {
                carg_base2 = h_ncarg;
                hl_carg_push(lv);
                hl_carg_push(lv_hi);
                hl_carg_push(rv);
                hl_carg_push(rv_hi);
                if (hl_cmp_ty(n) & TY_UNSIGNED) {
                    r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__udivdi3");
                } else {
                    r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__divdi3");
                }
                h_cbase[r_lo] = carg_base2;
                hl_hi = hi_emit(HI_CALLHI, TY_INT, r_lo, -1, 0, NULL);
                return r_lo;
            }
            if (n->op == TK_PERCENT) {
                carg_base2 = h_ncarg;
                hl_carg_push(lv);
                hl_carg_push(lv_hi);
                hl_carg_push(rv);
                hl_carg_push(rv_hi);
                if (hl_cmp_ty(n) & TY_UNSIGNED) {
                    r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__umoddi3");
                } else {
                    r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__moddi3");
                }
                h_cbase[r_lo] = carg_base2;
                hl_hi = hi_emit(HI_CALLHI, TY_INT, r_lo, -1, 0, NULL);
                return r_lo;
            }
            if (n->op == TK_LSHIFT) {
                /* Constant shifts directly; variable ones via hl_ll_shift_var */
                if (n->rhs->kind == ND_NUM && n->rhs->val >= 0 && n->rhs->val <= 63) {
                    int sn;
                    int sc;
                    sn = n->rhs->val;
                    if (sn == 0) {
                        hl_hi = lv_hi;
                        return lv;
                    }
                    if (sn < 32) {
                        sc = hi_emit(HI_ICONST, TY_INT, -1, -1, sn, NULL);
                        r_lo = hi_emit(HI_SLL, TY_INT, lv, sc, 0, NULL);
                        sc = hi_emit(HI_ICONST, TY_INT, -1, -1, sn, NULL);
                        r_hi = hi_emit(HI_SLL, TY_INT, lv_hi, sc, 0, NULL);
                        sc = hi_emit(HI_ICONST, TY_INT, -1, -1, 32 - sn, NULL);
                        tmp2 = hi_emit(HI_SRL, TY_INT, lv, sc, 0, NULL);
                        hl_hi = hi_emit(HI_OR, TY_INT, r_hi, tmp2, 0, NULL);
                        return r_lo;
                    }
                    if (sn == 32) {
                        hl_hi = lv;
                        return hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
                    }
                    /* sn > 32 */
                    sc = hi_emit(HI_ICONST, TY_INT, -1, -1, sn - 32, NULL);
                    hl_hi = hi_emit(HI_SLL, TY_INT, lv, sc, 0, NULL);
                    return hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
                }
                return hl_ll_shift_var(TK_LSHIFT, 0, lv, lv_hi, rv);
            }
            if (n->op == TK_RSHIFT) {
                /* Constant shifts directly; variable ones via hl_ll_shift_var */
                if (n->rhs->kind == ND_NUM && n->rhs->val >= 0 && n->rhs->val <= 63) {
                    int sn;
                    int sc;
                    int is_arith;
                    sn = n->rhs->val;
                    is_arith = !(n->ty & TY_UNSIGNED);
                    if (sn == 0) {
                        hl_hi = lv_hi;
                        return lv;
                    }
                    if (sn < 32) {
                        sc = hi_emit(HI_ICONST, TY_INT, -1, -1, sn, NULL);
                        r_lo = hi_emit(HI_SRL, TY_INT, lv, sc, 0, NULL);
                        sc = hi_emit(HI_ICONST, TY_INT, -1, -1, 32 - sn, NULL);
                        tmp2 = hi_emit(HI_SLL, TY_INT, lv_hi, sc, 0, NULL);
                        r_lo = hi_emit(HI_OR, TY_INT, r_lo, tmp2, 0, NULL);
                        sc = hi_emit(HI_ICONST, TY_INT, -1, -1, sn, NULL);
                        hl_hi = hi_emit(is_arith ? HI_SRA : HI_SRL, TY_INT,
                                        lv_hi, sc, 0, NULL);
                        return r_lo;
                    }
                    if (sn == 32) {
                        r_lo = lv_hi;
                        if (is_arith) {
                            sc = hi_emit(HI_ICONST, TY_INT, -1, -1, 31, NULL);
                            hl_hi = hi_emit(HI_SRA, TY_INT, lv_hi, sc, 0, NULL);
                        } else {
                            hl_hi = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
                        }
                        return r_lo;
                    }
                    /* sn > 32 */
                    sc = hi_emit(HI_ICONST, TY_INT, -1, -1, sn - 32, NULL);
                    r_lo = hi_emit(is_arith ? HI_SRA : HI_SRL, TY_INT,
                                   lv_hi, sc, 0, NULL);
                    if (is_arith) {
                        sc = hi_emit(HI_ICONST, TY_INT, -1, -1, 31, NULL);
                        hl_hi = hi_emit(HI_SRA, TY_INT, lv_hi, sc, 0, NULL);
                    } else {
                        hl_hi = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
                    }
                    return r_lo;
                }
                return hl_ll_shift_var(TK_RSHIFT, (n->ty & TY_UNSIGNED) != 0,
                                       lv, lv_hi, rv);
            }
            /* Logical && || handled elsewhere */
        }

        /* Pointer difference: (a - b) / elem_sz.  Scaling b like an
         * index multiplied one POINTER by the element size — doom's
         * `lump_p - lumpinfo` returned a huge negative "index" and
         * every W_GetNumForName bombed as not-found. */
        if (n->op == TK_MINUS && ty_is_ptr(n->lhs->ty) && ty_is_ptr(n->rhs->ty)) {
            int diff;
            int diff_ty;
            elem_sz = hl_pointee_size(n, n->lhs);
            lv = hl_expr(n->lhs);
            rv = hl_expr(n->rhs);
            /* The difference is as wide as a pointer.  On the 64-bit
             * hosts a TY_INT SUB is a 32-bit `sub w`, whose result has
             * a zeroed upper half; sema types p - q as a pointer, so
             * `(int64_t)(p - q)` was a no-op on top of that and
             * `(int64_t)(p - q) >> 2` came out as an unsigned 32-bit
             * shift (GitHub issue 82: the self-hosted DBT's chain-patch
             * range check said every branch was out of range). */
#ifdef S12CC_X64_HOST
            diff_ty = TY_LLONG;
#else
            diff_ty = TY_INT;
#endif
            diff = hi_emit(HI_SUB, diff_ty, lv, rv, 0, NULL);
            scale = hl_pointee_vm(n, n->lhs);
            if (scale >= 0) return hi_emit(HI_DIV, diff_ty, diff, scale, 0, NULL);
            if (elem_sz > 1) {
                scale = hi_emit(HI_ICONST, diff_ty, -1, -1, elem_sz, NULL);
                diff = hi_emit(HI_DIV, diff_ty, diff, scale, 0, NULL);
            }
            return diff;
        }

        /* Pointer arithmetic: scale the integer operand */
        if ((n->op == TK_PLUS || n->op == TK_MINUS) && ty_is_ptr(n->lhs->ty)) {
            lv = hl_expr(n->lhs);
            rv = hl_scale(hl_expr(n->rhs), n, n->lhs);
            if (n->op == TK_PLUS) {
                return hi_emit(HI_ADD, n->ty, lv, rv, 0, NULL);
            }
            return hi_emit(HI_SUB, n->ty, lv, rv, 0, NULL);
        }
        /* integer + pointer (6.5.6p2: either order): the integer, now on
         * the left, is the one scaled.  3 + ia added 3 bytes, and 2[a] --
         * *(2 + a) -- read between elements. */
        if (n->op == TK_PLUS && ty_is_ptr(n->rhs->ty)) {
            lv = hl_scale(hl_expr(n->lhs), n, n->rhs);
            rv = hl_expr(n->rhs);
            return hi_emit(HI_ADD, n->ty, lv, rv, 0, NULL);
        }

        /* Floating-point binary operations (f64).
         *
         * Slow32 / x64 hosts use libcalls with int-pair representation
         * (lo, hi).  S12CC_NATIVE_F64 hosts (a64) emit native HI_F* with
         * TY_DOUBLE — single V-class value, no pair packing. */
        if (ty_is_double(n->lhs->ty) || ty_is_double(n->rhs->ty)) {
#ifdef S12CC_NATIVE_F64
            /* Both operands as single TY_DOUBLE values; promote
             * non-double operands via HI_FCVT_*toD. */
            int lvn; int rvn;
            lvn = hl_expr(n->lhs);
            if (!ty_is_double(n->lhs->ty)) {
                if (ty_is_float(n->lhs->ty)) {
                    lvn = hi_emit(HI_FCVT_FtoD, TY_DOUBLE, lvn, -1, 0, NULL);
                } else {
                    /* int → double */
                    lvn = hl_int_to_fp(lvn, -1, n->lhs->ty, TY_DOUBLE);
                }
            }
            rvn = hl_expr(n->rhs);
            if (!ty_is_double(n->rhs->ty)) {
                if (ty_is_float(n->rhs->ty)) {
                    rvn = hi_emit(HI_FCVT_FtoD, TY_DOUBLE, rvn, -1, 0, NULL);
                } else {
                    rvn = hl_int_to_fp(rvn, -1, n->rhs->ty, TY_DOUBLE);
                }
            }
            if (n->op == TK_PLUS)  return hi_emit(HI_FADD, TY_DOUBLE, lvn, rvn, 0, NULL);
            if (n->op == TK_MINUS) return hi_emit(HI_FSUB, TY_DOUBLE, lvn, rvn, 0, NULL);
            if (n->op == TK_STAR)  return hi_emit(HI_FMUL, TY_DOUBLE, lvn, rvn, 0, NULL);
            if (n->op == TK_SLASH) return hi_emit(HI_FDIV, TY_DOUBLE, lvn, rvn, 0, NULL);
            if (n->op == TK_EQ)    return hi_emit(HI_FEQ, TY_INT, lvn, rvn, 0, NULL);
            if (n->op == TK_NE) {
                int v;
                v = hi_emit(HI_FEQ, TY_INT, lvn, rvn, 0, NULL);
                return hi_emit(HI_NOT, TY_INT, v, -1, 0, NULL);
            }
            if (n->op == TK_LT) return hi_emit(HI_FLT, TY_INT, lvn, rvn, 0, NULL);
            if (n->op == TK_LE) return hi_emit(HI_FLE, TY_INT, lvn, rvn, 0, NULL);
            if (n->op == TK_GT) return hi_emit(HI_FLT, TY_INT, rvn, lvn, 0, NULL);
            if (n->op == TK_GE) return hi_emit(HI_FLE, TY_INT, rvn, lvn, 0, NULL);
            /* Fallthrough: shouldn't reach here for valid ops. */
#else
            int lv_hi;
            int rv_hi;
            int cb;
            int r;
            /* Evaluate and promote left operand to double */
            lv = hl_expr(n->lhs);
            if (ty_is_double(n->lhs->ty)) {
                lv_hi = hl_hi;
            } else {
                lv = hl_promote_to_f64(lv, n->lhs->ty);
                lv_hi = hl_hi;
            }
            /* Evaluate and promote right operand to double */
            rv = hl_expr(n->rhs);
            if (ty_is_double(n->rhs->ty)) {
                rv_hi = hl_hi;
            } else {
                rv = hl_promote_to_f64(rv, n->rhs->ty);
                rv_hi = hl_hi;
            }
            /* Comparisons: result is single int, no CALLHI */
            if (n->op == TK_EQ || n->op == TK_NE ||
                n->op == TK_LT || n->op == TK_LE ||
                n->op == TK_GT || n->op == TK_GE) {
                if (n->op == TK_GT || n->op == TK_GE) {
                    /* Swap operands: GT→LT, GE→LE */
                    cb = h_ncarg;
                    hl_carg_push(rv);
                    hl_carg_push(rv_hi);
                    hl_carg_push(lv);
                    hl_carg_push(lv_hi);
                    if (n->op == TK_GT) {
                        r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_lt");
                    } else {
                        r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_le");
                    }
                    h_cbase[r] = cb;
                    return r;
                }
                cb = h_ncarg;
                hl_carg_push(lv);
                hl_carg_push(lv_hi);
                hl_carg_push(rv);
                hl_carg_push(rv_hi);
                if (n->op == TK_LT) {
                    r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_lt");
                } else if (n->op == TK_LE) {
                    r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_le");
                } else {
                    r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_eq");
                }
                h_cbase[r] = cb;
                if (n->op == TK_NE) {
                    return hi_emit(HI_NOT, TY_INT, r, -1, 0, NULL);
                }
                return r;
            }
            /* Arithmetic: result is double pair */
            cb = h_ncarg;
            hl_carg_push(lv);
            hl_carg_push(lv_hi);
            hl_carg_push(rv);
            hl_carg_push(rv_hi);
            if (n->op == TK_PLUS)  r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_add");
            else if (n->op == TK_MINUS) r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_sub");
            else if (n->op == TK_STAR)  r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_mul");
            else r = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_div");
            h_cbase[r] = cb;
            hl_hi = hi_emit(HI_CALLHI, TY_INT, r, -1, 0, NULL);
            return r;
#endif
        }

        /* Floating-point binary operations (f32) */
        if (ty_is_float(n->lhs->ty) || ty_is_float(n->rhs->ty)) {
            /* The other operand may be an integer of any width: convert
             * it (it was used as the float's bits; DBT-20). */
            lv = hl_expr(n->lhs);
            if (!ty_is_fp(n->lhs->ty))
                lv = hl_int_to_fp(lv, hl_hi, n->lhs->ty, TY_FLOAT);
            rv = hl_expr(n->rhs);
            if (!ty_is_fp(n->rhs->ty))
                rv = hl_int_to_fp(rv, hl_hi, n->rhs->ty, TY_FLOAT);
            if (n->op == TK_PLUS)  return hi_emit(HI_FADD, TY_FLOAT, lv, rv, 0, NULL);
            if (n->op == TK_MINUS) return hi_emit(HI_FSUB, TY_FLOAT, lv, rv, 0, NULL);
            if (n->op == TK_STAR)  return hi_emit(HI_FMUL, TY_FLOAT, lv, rv, 0, NULL);
            if (n->op == TK_SLASH) return hi_emit(HI_FDIV, TY_FLOAT, lv, rv, 0, NULL);
            if (n->op == TK_EQ)    return hi_emit(HI_FEQ, TY_INT, lv, rv, 0, NULL);
            if (n->op == TK_NE) {
                val = hi_emit(HI_FEQ, TY_INT, lv, rv, 0, NULL);
                return hi_emit(HI_NOT, TY_INT, val, -1, 0, NULL);
            }
            if (n->op == TK_LT) return hi_emit(HI_FLT, TY_INT, lv, rv, 0, NULL);
            if (n->op == TK_LE) return hi_emit(HI_FLE, TY_INT, lv, rv, 0, NULL);
            if (n->op == TK_GT) return hi_emit(HI_FLT, TY_INT, rv, lv, 0, NULL);
            if (n->op == TK_GE) return hi_emit(HI_FLE, TY_INT, rv, lv, 0, NULL);
        }

        /* Regular binary op */
        lv = hl_expr(n->lhs);
        rv = hl_expr(n->rhs);
        kind = hl_binop_kind(n->op, hl_cmp_ty(n));
#ifndef S12CC_X64_HOST
        /* SLOW-32 has only signed DIV/REM instructions; unsigned goes
         * through the libs32 libcalls.  Cross hosts divide natively. */
        if ((kind == HI_DIV || kind == HI_REM) && (n->ty & TY_UNSIGNED) &&
            !ty_is_llong(n->ty)) {
            return hl_udivmod32(lv, rv, kind == HI_REM);
        }
#endif
        return hi_emit(kind, n->ty, lv, rv, 0, NULL);
    }

    /* Compound assignment (+=, -=, etc.) */
    if (n->kind == ND_COMP_ASSIGN) {
        /* Bit-field LHS: extract old, apply op, RMW the unit. */
        if (n->lhs->kind == ND_MEMBER && n->lhs->bit_width > 0) {
            int base_addr;
            int unsigned_bf;
            int rhs_val;
            int new_val;
            int kop;
            base_addr = hl_bf_unit_addr(n->lhs);
            unsigned_bf = (n->lhs->ty & TY_UNSIGNED) != 0;
            old_val = hl_bf_read(base_addr, n->lhs);
            rhs_val = hl_expr(n->rhs);
            new_val = hl_bf_op(n, old_val, rhs_val);
            new_val = hl_bool_value(n->lhs, new_val);
            hl_bf_write(base_addr, n->lhs, new_val);
            /* the value is the field's new value, cut to its width:
             * (s.x += 1) for a 3-bit x holding 7 was 8 */
            return hl_bf_extract(new_val, n->lhs->bit_width, 0, unsigned_bf);
        }
        addr = hl_addr(n->lhs);
        old_val = hi_emit(HI_LOAD, n->ty, addr, -1, 0, NULL);
        rv = hl_expr(n->rhs);
        /* An operation in a floating type wider than the LHS: an
         * integer LHS with a float or double rhs (`k += 1.5`), or a
         * float LHS with a double rhs.  C computes in the rhs's type
         * and converts the result back; the paths below took the rhs
         * for a value of the LHS's type, so `k += 1.5` added the
         * double's low word (DBT-20). */
        if (ty_is_fp(n->rhs->ty) && !ty_is_double(n->ty) && !ty_is_ptr(n->ty) &&
            (!ty_is_fp(n->ty) || ty_is_double(n->rhs->ty)) &&
            (n->op == TK_PLUS || n->op == TK_MINUS ||
             n->op == TK_STAR || n->op == TK_SLASH)) {
            int ct;
            int rv_hi;
            int ov_hi;
            ct = n->rhs->ty;
            rv_hi = hl_hi;
            ov_hi = -1;
#ifndef S12CC_X64_HOST
            if (ty_is_llong(n->ty)) {
                int a4;
                a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
                old_val = hi_emit(HI_LOAD, TY_INT, addr, -1, 0, NULL);
                ov_hi = hi_emit(HI_LOAD, TY_INT, a4, -1, 0, NULL);
            }
#endif
            if (ty_is_float(n->ty)) {
#ifdef S12CC_NATIVE_F64
                old_val = hi_emit(HI_FCVT_FtoD, TY_DOUBLE, old_val, -1, 0, NULL);
#else
                old_val = hl_promote_to_f64(old_val, n->ty);
                ov_hi = hl_hi;
#endif
            } else {
                old_val = hl_int_to_fp(old_val, ov_hi, n->ty, ct);
                ov_hi = hl_hi;
            }
            new_val = hl_fp_arith(n->op, old_val, ov_hi, rv, rv_hi, ct);
            if (ty_is_float(n->ty)) {
#ifdef S12CC_NATIVE_F64
                new_val = hi_emit(HI_FCVT_DtoF, TY_FLOAT, new_val, -1, 0, NULL);
#else
                new_val = hl_cvt_call("__fp64_cvt_DtoF", new_val, hl_hi, 2, 0);
#endif
            } else if (n->cty > 0 && ct_kindof(ct_unqual(n->cty)) == CT_BOOL) {
                new_val = hl_fp_bool(new_val, ct);
            } else {
                new_val = hl_fp_to_int(new_val, hl_hi, ct, n->ty);
            }
#ifndef S12CC_X64_HOST
            if (ty_is_llong(n->ty)) {
                int a4;
                hi_emit(HI_STORE, TY_INT, addr, new_val, 0, NULL);
                a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
                hi_emit(HI_STORE, TY_INT, a4, hl_hi, 0, NULL);
                return new_val;
            }
#endif
            new_val = hl_bool_value(n, new_val);
            new_val = hl_narrow(n->ty, new_val);
            hi_emit(HI_STORE, n->ty, addr, new_val, 0, NULL);
            return new_val;
        }
        /* Scale for pointer arithmetic */
        if (ty_is_ptr(n->ty) && (n->op == TK_PLUS || n->op == TK_MINUS)) {
            rv = hl_scale(rv, n, n->lhs);
        }
        /* Float / double LHS: promote the rhs to the LHS's FP type and
         * emit HI_F*.  hl_binop_kind below would return integer HI_ADD
         * etc., which is wrong for FP destinations. */
#ifndef S12CC_NATIVE_F64
        if (ty_is_double(n->ty)) {
            /* Soft-pair f64: old_val above loaded only the LO word.
             * Load the pair, promote the rhs, libcall, store the pair.
             * (HI_FADD w/ TY_DOUBLE has no slow32 BURG pattern — the
             * old code here silently dropped the op: `d += step` was a
             * no-op and every sbasic FOR loop spun forever.) */
            int a4;
            int old_hi;
            int rv_hi;
            int cb;
            int r_lo;
            a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            old_hi = hi_emit(HI_LOAD, TY_INT, a4, -1, 0, NULL);
            if (ty_is_double(n->rhs->ty)) {
                rv_hi = hl_hi;
            } else {
                rv = hl_promote_to_f64(rv, n->rhs->ty);
                rv_hi = hl_hi;
            }
            cb = h_ncarg;
            hl_carg_push(old_val);
            hl_carg_push(old_hi);
            hl_carg_push(rv);
            hl_carg_push(rv_hi);
            if (n->op == TK_PLUS)
                r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_add");
            else if (n->op == TK_MINUS)
                r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_sub");
            else if (n->op == TK_STAR)
                r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_mul");
            else
                r_lo = hi_emit(HI_CALL, TY_INT, -1, -1, 4, "__fp64_div");
            h_cbase[r_lo] = cb;
            hl_hi = hi_emit(HI_CALLHI, TY_INT, r_lo, -1, 0, NULL);
            hi_emit(HI_STORE, TY_INT, addr, r_lo, 0, NULL);
            a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, a4, hl_hi, 0, NULL);
            return r_lo;
        }
#endif
        if (ty_is_float(n->ty) || ty_is_double(n->ty)) {
            int rhs_ty;
            int fkind;
            rhs_ty = n->rhs->ty;
            if (ty_is_double(n->ty) && !ty_is_double(rhs_ty)) {
                if (ty_is_float(rhs_ty))
                    rv = hi_emit(HI_FCVT_FtoD, TY_DOUBLE, rv, -1, 0, NULL);
                else
                    rv = hl_int_to_fp(rv, hl_hi, rhs_ty, TY_DOUBLE);
            } else if (ty_is_float(n->ty) && !ty_is_fp(rhs_ty)) {
                rv = hl_int_to_fp(rv, hl_hi, rhs_ty, TY_FLOAT);
            }
            if (n->op == TK_PLUS)       fkind = HI_FADD;
            else if (n->op == TK_MINUS) fkind = HI_FSUB;
            else if (n->op == TK_STAR)  fkind = HI_FMUL;
            else                         fkind = HI_FDIV;  /* TK_SLASH */
            new_val = hi_emit(fkind, n->ty, old_val, rv, 0, NULL);
            hi_emit(HI_STORE, n->ty, addr, new_val, 0, NULL);
            return new_val;
        }
#ifndef S12CC_X64_HOST
        if (ty_is_llong(n->ty)) {
            /* Pair RMW: the scalar tail below is pair-blind (loads,
             * ops, and stores only the LO word). */
            int a4;
            int old_lo;
            int old_hi;
            int rv_hi2;
            old_lo = hi_emit(HI_LOAD, TY_INT, addr, -1, 0, NULL);
            a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            old_hi = hi_emit(HI_LOAD, TY_INT, a4, -1, 0, NULL);
            if (ty_is_llong(n->rhs->ty)) {
                rv_hi2 = hl_hi;
            } else {
                hl_widen64(rv, n->rhs->ty, &rv, &rv_hi2);
            }
            new_val = hl_ll_op(n->op, (n->ty & TY_UNSIGNED) != 0,
                               old_lo, old_hi, rv, rv_hi2);
            hi_emit(HI_STORE, TY_INT, addr, new_val, 0, NULL);
            a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, a4, hl_hi, 0, NULL);
            return new_val;
        }
#endif
        kind = hl_binop_kind(n->op, n->ty);
#ifndef S12CC_X64_HOST
        if ((kind == HI_DIV || kind == HI_REM) && (n->ty & TY_UNSIGNED) &&
            !ty_is_llong(n->ty)) {
            new_val = hl_udivmod32(old_val, rv, kind == HI_REM);
        } else {
            new_val = hi_emit(kind, n->ty, old_val, rv, 0, NULL);
        }
#else
        if (ty_is_llong(n->ty) && n->rhs) rv = hl_widen_native64(rv, n->rhs->ty);
        new_val = hi_emit(kind, n->ty, old_val, rv, 0, NULL);
#endif
        /* Prefix ++ is this node.  Wrap before the store so a promoted
         * u8/u16 local is 4 after 250+10, not 260 (GitHub issue 43). */
        new_val = hl_bool_value(n, new_val);
        new_val = hl_narrow(n->ty, new_val);
        hi_emit(HI_STORE, n->ty, addr, new_val, 0, NULL);
        return new_val;
    }

    /* Postfix ++ / -- */
    if (n->kind == ND_POST_INC || n->kind == ND_POST_DEC) {
        /* Bit-field LHS: extract old, +/-1, RMW unit, return old. */
        if (n->lhs->kind == ND_MEMBER && n->lhs->bit_width > 0) {
            int base_addr;
            int one;
            int new_val;
            base_addr = hl_bf_unit_addr(n->lhs);
            old_val = hl_bf_read(base_addr, n->lhs);
            one = hi_emit(HI_ICONST, TY_INT, -1, -1, 1, NULL);
            if (n->kind == ND_POST_INC) {
                new_val = hi_emit(HI_ADD, TY_INT, old_val, one, 0, NULL);
            } else {
                new_val = hi_emit(HI_SUB, TY_INT, old_val, one, 0, NULL);
            }
            new_val = hl_bool_value(n->lhs, new_val);  /* a _Bool field: b++ is 1 */
            hl_bf_write(base_addr, n->lhs, new_val);
            return old_val;
        }
        addr = hl_addr(n->lhs);
        old_val = hi_emit(HI_LOAD, n->ty, addr, -1, 0, NULL);
#ifndef S12CC_X64_HOST
        if (ty_is_llong(n->ty)) {
            /* Pair RMW: carry/borrow across both words; the scalar
             * path below only touches the LO word. */
            int a4;
            int old_hi;
            int one;
            int zero_hi;
            int nl;
            a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            old_hi = hi_emit(HI_LOAD, TY_INT, a4, -1, 0, NULL);
            one = hi_emit(HI_ICONST, TY_INT, -1, -1, 1, NULL);
            zero_hi = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
            nl = hl_ll_op((n->kind == ND_POST_INC) ? TK_PLUS : TK_MINUS, 0,
                          old_val, old_hi, one, zero_hi);
            hi_emit(HI_STORE, TY_INT, addr, nl, 0, NULL);
            a4 = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, a4, hl_hi, 0, NULL);
            hl_hi = old_hi;
            return old_val;
        }
#endif
#ifndef S12CC_NATIVE_F64
        if (ty_is_double(n->ty))
            return hl_postincdec_f64(addr, old_val, n->kind == ND_POST_INC);
#endif
        /* Float / double: scale is a 1.0 of the right FP type, op is
         * HI_FADD / HI_FSUB. */
        if (ty_is_float(n->ty) || ty_is_double(n->ty)) {
            int one_int;
            int one_fp;
            int fkind;
            one_int = hi_emit(HI_ICONST, TY_INT, -1, -1, 1, NULL);
            if (ty_is_double(n->ty))
                one_fp = hi_emit(HI_FCVT_ItoF, TY_DOUBLE, one_int, -1, 0, NULL);
            else
                one_fp = hi_emit(HI_FCVT_ItoF, TY_FLOAT, one_int, -1, 0, NULL);
            fkind = (n->kind == ND_POST_INC) ? HI_FADD : HI_FSUB;
            new_val = hi_emit(fkind, n->ty, old_val, one_fp, 0, NULL);
            hi_emit(HI_STORE, n->ty, addr, new_val, 0, NULL);
            return old_val;
        }
        elem_sz = 1;
        scale = -1;
        if (ty_is_ptr(n->ty)) {
            elem_sz = hl_pointee_size(n, n->lhs);
            scale = hl_pointee_vm(n, n->lhs);
        }
        if (scale < 0) scale = hi_emit(HI_ICONST, TY_INT, -1, -1, elem_sz, NULL);
        if (n->kind == ND_POST_INC) {
            new_val = hi_emit(HI_ADD, n->ty, old_val, scale, 0, NULL);
        } else {
            new_val = hi_emit(HI_SUB, n->ty, old_val, scale, 0, NULL);
        }
        new_val = hl_bool_value(n, new_val);
        new_val = hl_narrow(n->ty, new_val);
        hi_emit(HI_STORE, n->ty, addr, new_val, 0, NULL);
        return old_val;
    }

    /* Ternary c ? a : b */
    if (n->kind == ND_TERNARY) {
        /* Peephole: when both arms are the integer constants {0,1} and the
         * condition is a plain 32-bit integer, the result is just a
         * normalized boolean of the condition.  Building the control-flow
         * diamond + phi (below) for this turns a single SETcc/CSET into a
         * branch plus a redundant store/load/phi.  The SLOW-32 emulator's
         * comparison handlers (h_slt / h_seq / h_sgt / ... are all
         * `cond ? 1 : 0`) are the hot case.  Evaluate the condition once —
         * exactly as the diamond would — and fold:
         *     c ? 1 : 0  ==  (c != 0)   [== c itself when c is a compare]
         *     c ? 0 : 1  ==  (c == 0)
         * A comparison result has type TY_INT, so it satisfies the
         * "simple integer condition" guard; pointer / long long / fp
         * conditions fall through to the diamond unchanged.  This lives in
         * the shared lowering, so x64 / a64 / slow32 all benefit. */
        if (n->lhs->kind == ND_NUM && n->rhs->kind == ND_NUM &&
            n->lhs->val_hi == 0 && n->rhs->val_hi == 0 &&
            ((n->lhs->val == 1 && n->rhs->val == 0) ||
             (n->lhs->val == 0 && n->rhs->val == 1)) &&
            !ty_is_llong(n->cond->ty) && !ty_is_fp(n->cond->ty) &&
            !ty_is_ptr(n->cond->ty)) {
            int ck;
            int zero;
            cv = hl_cond_val(n->cond);
            ck = h_kind[cv];
            if (n->lhs->val == 1) {
                /* c ? 1 : 0 */
                if (ck >= HI_SEQ && ck <= HI_SGEU) return cv;
                zero = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
                return hi_emit(HI_SNE, TY_INT, cv, zero, 0, NULL);
            }
            /* c ? 0 : 1 — logical NOT of the condition */
            zero = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
            return hi_emit(HI_SEQ, TY_INT, cv, zero, 0, NULL);
        }
#ifndef S12CC_X64_HOST
        /* Any two integer constants: a mask, not a diamond. */
        if (hl_const_select_ok(n)) return hl_const_select(n);
#endif
        tmp_off = hl_alloc_temp();
        tmp = hl_emit_temp_alloca(n->ty, tmp_off);
        cv = hl_cond_val(n->cond);
        then_blk = hir_new_block();
        else_blk = hir_new_block();
        join_blk = hir_new_block();
        hi_emit(HI_BRC, 0, cv, then_blk, else_blk, NULL);

#ifndef S12CC_X64_HOST
        if (ty_is_llong(n->ty) || ty_is_double(n->ty)) {
            /* Pair-typed result: both words must flow through the temp.
             * Storing only the lo word leaves the join reading whatever
             * hl_hi last held — an arm that never executed. */
            int t4;

            hl_switch_block(then_blk);
            val = hl_expr(n->lhs);
            if (ty_is_double(n->ty)) {
                /* result is double: CONVERT the int, long long or float
                 * arm (sema doesn't insert arm casts) */
                if (!ty_is_double(n->lhs->ty))
                    val = hl_promote_to_f64(val, n->lhs->ty);
            } else if (!ty_is_llong(n->lhs->ty)) {
                hl_widen64(val, n->lhs->ty, &val, &hl_hi);
            }
            hi_emit(HI_STORE, TY_INT, tmp, val, 0, NULL);
            t4 = hi_emit(HI_ADDI, HL_ADDR_TY, tmp, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, t4, hl_hi, 0, NULL);
            hi_emit(HI_BR, 0, -1, -1, join_blk, NULL);

            hl_switch_block(else_blk);
            val = hl_expr(n->rhs);
            if (ty_is_double(n->ty)) {
                if (!ty_is_double(n->rhs->ty))
                    val = hl_promote_to_f64(val, n->rhs->ty);
            } else if (!ty_is_llong(n->rhs->ty)) {
                hl_widen64(val, n->rhs->ty, &val, &hl_hi);
            }
            hi_emit(HI_STORE, TY_INT, tmp, val, 0, NULL);
            t4 = hi_emit(HI_ADDI, HL_ADDR_TY, tmp, -1, 4, NULL);
            hi_emit(HI_STORE, TY_INT, t4, hl_hi, 0, NULL);
            hi_emit(HI_BR, 0, -1, -1, join_blk, NULL);

            hl_switch_block(join_blk);
            val = hi_emit(HI_LOAD, TY_INT, tmp, -1, 0, NULL);
            t4 = hi_emit(HI_ADDI, HL_ADDR_TY, tmp, -1, 4, NULL);
            hl_hi = hi_emit(HI_LOAD, TY_INT, t4, -1, 0, NULL);
            return val;
        }
#endif

        hl_switch_block(then_blk);
        val = hl_expr(n->lhs);
#ifdef S12CC_X64_HOST
        if (ty_is_llong(n->ty)) val = hl_widen_native64(val, n->lhs->ty);
#endif
        if (ty_is_fp(n->ty) && !ty_is_fp(n->lhs->ty))
            val = hl_int_to_fp(val, hl_hi, n->lhs->ty, n->ty); /* an integer arm of an FP result (DBT-20) */
#ifdef S12CC_NATIVE_F64
        else if (ty_is_double(n->ty) && ty_is_float(n->lhs->ty))
            val = hi_emit(HI_FCVT_FtoD, TY_DOUBLE, val, -1, 0, NULL);
#endif
        hi_emit(HI_STORE, n->ty, tmp, val, 0, NULL);
        hi_emit(HI_BR, 0, -1, -1, join_blk, NULL);

        hl_switch_block(else_blk);
        val = hl_expr(n->rhs);
#ifdef S12CC_X64_HOST
        if (ty_is_llong(n->ty)) val = hl_widen_native64(val, n->rhs->ty);
#endif
        if (ty_is_fp(n->ty) && !ty_is_fp(n->rhs->ty))
            val = hl_int_to_fp(val, hl_hi, n->rhs->ty, n->ty);
#ifdef S12CC_NATIVE_F64
        else if (ty_is_double(n->ty) && ty_is_float(n->rhs->ty))
            val = hi_emit(HI_FCVT_FtoD, TY_DOUBLE, val, -1, 0, NULL);
#endif
        hi_emit(HI_STORE, n->ty, tmp, val, 0, NULL);
        hi_emit(HI_BR, 0, -1, -1, join_blk, NULL);

        hl_switch_block(join_blk);
        return hi_emit(HI_LOAD, n->ty, tmp, -1, 0, NULL);
    }

    /* Type cast */
    if (n->kind == ND_CAST) {
        int src_is_native64;
        int dst_is_native64;
        lv = hl_expr(n->lhs);
        /* On 64-bit hosts (cc-x64 / cc-a64) pointers are already 64-bit
         * register values.  A `(long long)ptr` or `(uintptr_t)ptr` cast
         * must NOT sign- or zero-extend from 32 bits — it's a no-op.
         * Same in reverse: `(char *)long_long_value` must not truncate
         * to 32 bits. */
        src_is_native64 = ty_is_llong(n->lhs->ty) ||
                          (ty_is_ptr(n->lhs->ty) && ty_ptr_size == 8);
        dst_is_native64 = ty_is_llong(n->ty) ||
                          (ty_is_ptr(n->ty) && ty_ptr_size == 8);
        /* Integer <-> floating point, every width and signedness, ahead
         * of the widening and truncating cases below: excluding only
         * double, they took long long <-> float and moved the bits
         * across unconverted. */
        if (ty_is_fp(n->ty) && !ty_is_fp(n->lhs->ty) && !ty_is_ptr(n->lhs->ty))
            return hl_int_to_fp(lv, hl_hi, n->lhs->ty, n->ty);
        if (ty_is_fp(n->lhs->ty) && !ty_is_fp(n->ty) && !ty_is_ptr(n->ty) &&
            (n->ty & TY_BASE_MASK) != TY_VOID)
            return hl_fp_to_int(lv, hl_hi, n->lhs->ty, n->ty);
#ifdef S12CC_X64_HOST
        if (dst_is_native64 && !src_is_native64 && !ty_is_double(n->lhs->ty)) {
            /* x64: explicit widening via SEXT32/ZEXT32 (optimizer won't fold) */
            if (n->lhs->ty & TY_UNSIGNED)
                return hi_emit(HI_ZEXT32, TY_LLONG, lv, -1, 0, NULL);
            else
                return hi_emit(HI_SEXT32, TY_LLONG, lv, -1, 0, NULL);
        }
#endif
        if (dst_is_native64 && !src_is_native64 && !ty_is_double(n->lhs->ty)) {
            /* Widen 32->64 */
            hl_widen64(lv, n->lhs->ty, &lv, &hl_hi);
            return lv;
        }
        if (!dst_is_native64 && !ty_is_double(n->ty) && src_is_native64) {
#ifdef S12CC_X64_HOST
            /* Truncate 64->32 on a 64-bit host.  The value is one
             * register; "just use it" left a 64-bit producer behind the
             * int-typed result, and both back ends size a compare by
             * its operands' producers, so `(int32_t)(d >> 2) < -(1 << 25)`
             * became a 64-bit compare against a zero-extended 32-bit
             * constant (GitHub issue 82).  Re-produce the value at 32
             * bits: sxtw/movslq (or a zeroing mov for unsigned) typed
             * as the destination, then char/short narrowing as usual. */
            if (!ty_is_fp(n->ty)) {
                if (n->ty & TY_UNSIGNED)
                    lv = hi_emit(HI_ZEXT32, n->ty, lv, -1, 0, NULL);
                else
                    lv = hi_emit(HI_SEXT32, n->ty, lv, -1, 0, NULL);
                return hl_narrow(n->ty, lv);
            }
#endif
            /* Truncate 64->32: just use lo word */
            return lv;
        }
        if (dst_is_native64 && src_is_native64) {
            /* Both 64-bit (pointer ↔ long long, or pointer ↔ pointer):
             * the value is already a 64-bit register, no conversion. */
            return lv;
        }
        /* float → double */
        if (ty_is_double(n->ty) && ty_is_float(n->lhs->ty)) {
#ifdef S12CC_NATIVE_F64
            return hi_emit(HI_FCVT_FtoD, TY_DOUBLE, lv, -1, 0, NULL);
#else
            return hl_promote_to_f64(lv, n->lhs->ty);
#endif
        }
        /* double → float */
        if (ty_is_float(n->ty) && ty_is_double(n->lhs->ty)) {
#ifdef S12CC_NATIVE_F64
            return hi_emit(HI_FCVT_DtoF, TY_FLOAT, lv, -1, 0, NULL);
#else
            int d_hi;
            int cb;
            d_hi = hl_hi;
            cb = h_ncarg;
            hl_carg_push(lv);
            hl_carg_push(d_hi);
            lv = hi_emit(HI_CALL, TY_INT, -1, -1, 2, "__fp64_cvt_DtoF");
            h_cbase[lv] = cb;
            return lv;
#endif
        }
        /* Narrowing to char: truncate + sign/zero extend */
        if (!ty_is_ptr(n->ty) && (n->ty & TY_BASE_MASK) == TY_CHAR) {
            if (n->ty & TY_UNSIGNED) {
                tmp = hi_emit(HI_ICONST, TY_INT, -1, -1, 255, NULL);
                return hi_emit(HI_AND, TY_INT, lv, tmp, 0, NULL);
            } else {
                tmp = hi_emit(HI_ICONST, TY_INT, -1, -1, 24, NULL);
                lv = hi_emit(HI_SLL, TY_INT, lv, tmp, 0, NULL);
                return hi_emit(HI_SRA, TY_INT, lv, tmp, 0, NULL);
            }
        }
        /* Narrowing to short */
        if (!ty_is_ptr(n->ty) && (n->ty & TY_BASE_MASK) == TY_SHORT) {
            if (n->ty & TY_UNSIGNED) {
                tmp = hi_emit(HI_ICONST, TY_INT, -1, -1, 65535, NULL);
                return hi_emit(HI_AND, TY_INT, lv, tmp, 0, NULL);
            } else {
                tmp = hi_emit(HI_ICONST, TY_INT, -1, -1, 16, NULL);
                lv = hi_emit(HI_SLL, TY_INT, lv, tmp, 0, NULL);
                return hi_emit(HI_SRA, TY_INT, lv, tmp, 0, NULL);
            }
        }
        return lv;
    }

    /* Comma operator */
    if (n->kind == ND_COMMA) {
        hl_expr(n->lhs);
        return hl_expr(n->rhs);
    }

    /* GNU statement expression: lower the body's side effects, then
     * return the value of the trailing expression.  The block was
     * parsed in its own scope so locals declared inside don't leak;
     * their stack offsets are already baked into the captured lhs. */
    if (n->kind == ND_STMT_EXPR) {
        if (n->body) hl_stmt(n->body);
        return hl_expr(n->lhs);
    }

    /* Member access */
    if (n->kind == ND_MEMBER) {
        if (n->bit_width > 0) return hl_bf_read(hl_bf_unit_addr(n), n);
        addr = hl_addr(n);
        if (ty_is_struct(n->ty) || n->is_array) return addr;
#ifdef S12CC_X64_HOST
        if (ty_is_llong(n->ty))
            return hi_emit(HI_LOAD, TY_LLONG, addr, -1, 0, NULL);
#endif
#ifdef S12CC_NATIVE_F64
        if (ty_is_double(n->ty))
            return hi_emit(HI_LOAD, TY_DOUBLE, addr, -1, 0, NULL);
#endif
        if (ty_is_double(n->ty) || ty_is_llong(n->ty)) {
            lv = hi_emit(HI_LOAD, TY_INT, addr, -1, 0, NULL);
            tmp = hi_emit(HI_ADDI, HL_ADDR_TY, addr, -1, 4, NULL);
            hl_hi = hi_emit(HI_LOAD, TY_INT, tmp, -1, 0, NULL);
            return lv;
        }
        return hi_emit(HI_LOAD, n->ty, addr, -1, 0, NULL);
    }

    /* va_start / va_arg */
#ifdef S12CC_X64_HOST
    /* x64: VA_START produces the initial tagged pointer; VA_ARG extracts
     * a value; VA_NEXT advances the pointer.  The va_list variable goes
     * through explicit STORE/LOAD so SSA can promote it. */
    if (n->kind == ND_VA_START) {
        addr = hl_addr(n->lhs);
        val = hi_emit(HI_VA_START, TY_PTR, -1, -1, hl_nparams, NULL);
        hi_emit(HI_STORE, TY_PTR, addr, val, 0, NULL);
        return val;
    }
    if (n->kind == ND_VA_ARG) {
        int cur_ap;
        int arg_val;
        int next_ap;
        addr = hl_addr(n->lhs);
        cur_ap = hi_emit(HI_LOAD, TY_PTR, addr, -1, 0, NULL);
        arg_val = hi_emit(HI_VA_ARG, n->ty, cur_ap, -1, 0, NULL);
        next_ap = hi_emit(HI_VA_NEXT, TY_PTR, cur_ap, -1, 0, NULL);
        hi_emit(HI_STORE, TY_PTR, addr, next_ap, 0, NULL);
        return arg_val;
    }
#else
    /* SLOW-32: va_start(ap, last) → ap = __getfp() */
    if (n->kind == ND_VA_START) {
        addr = hl_addr(n->lhs);
        val = hl_va_start_val();
        hi_emit(HI_STORE, TY_INT, addr, val, 0, NULL);
        return val;
    }

    /* SLOW-32: va_arg(ap, type) → val = *ap; ap += 4; return val */
    if (n->kind == ND_VA_ARG) {
        int ap_val;
        int new_ap;
        addr = hl_addr(n->lhs);
        if (ty_is_struct(n->ty)) return hl_va_arg_struct(addr);
        ap_val = hi_emit(HI_LOAD, TY_INT, addr, -1, 0, NULL);
        if (ty_is_llong(n->ty) || ty_is_double(n->ty)) {
            /* 64-bit: load lo and hi words, advance ap by 8 */
            int lo;
            int ap4;
            int hi;
            lo = hi_emit(HI_LOAD, TY_INT, ap_val, -1, 0, NULL);
            ap4 = hi_emit(HI_ADDI, TY_INT, ap_val, -1, 4, NULL);
            hi = hi_emit(HI_LOAD, TY_INT, ap4, -1, 0, NULL);
            new_ap = hi_emit(HI_ADDI, TY_INT, ap_val, -1, 8, NULL);
            hi_emit(HI_STORE, TY_INT, addr, new_ap, 0, NULL);
            hl_hi = hi;
            return lo;
        }
        val = hi_emit(HI_LOAD, n->ty, ap_val, -1, 0, NULL);
        new_ap = hi_emit(HI_ADDI, TY_INT, ap_val, -1, 4, NULL);
        hi_emit(HI_STORE, TY_INT, addr, new_ap, 0, NULL);
        return val;
    }
#endif

    /* Direct function call */
    if (n->kind == ND_CALL) {
        int *av;
        int *av_hi;
        {
            Node *inl_fn;
            inl_fn = hl_inl_candidate(n);
            if (inl_fn) return hl_inline_call(n, inl_fn);
        }
#ifndef S12CC_X64_HOST
        if (hl_small_memcpy_ok(n)) return hl_small_memcpy(n);
#endif
        int *is64;      /* 0 = word, 1 = llong pair, 2 = double pair.
                           (Pointers into hl_call_arrays' block: hl_expr's
                           frame is near stage07's 12-bit offset ceiling.) */
        int callee_var;
        int phys_count;
        int ret_ty;

#ifdef S12CC_NATIVE_F64
        /* Recognise __builtin_sqrt / __builtin_sqrtf and emit HI_FSQRT
         * directly.  Lets libc_a64/math_stubs.c self-compile and drop
         * the host-gcc step. */
        if (n->name) {
            int is_sqrtd; int is_sqrtf;
            is_sqrtd = (strcmp(n->name, "__builtin_sqrt") == 0);
            is_sqrtf = (strcmp(n->name, "__builtin_sqrtf") == 0);
            if ((is_sqrtd || is_sqrtf) && n->args && !n->args->next) {
                int sv;
                sv = hl_expr(n->args);
                return hi_emit(HI_FSQRT,
                               is_sqrtd ? TY_DOUBLE : TY_FLOAT,
                               sv, -1, 0, NULL);
            }
        }
#endif

        /* Lower all arguments first (inner calls may use h_carg) */
        av = hl_call_arrays(n->args, 3);
        av_hi = av + hl_call_n + 1;
        is64 = av_hi + hl_call_n + 1;
        a = n->args;
        nargs = 0;
        while (a) {
            av[nargs] = hl_expr(a);
            if (ty_is_llong(a->ty) || ty_is_double(a->ty)) {
#ifdef S12CC_X64_HOST
                av_hi[nargs] = -1;
                is64[nargs] = 0;
#else
                av_hi[nargs] = hl_hi;
                is64[nargs] = ty_is_double(a->ty) ? 2 : 1;
#endif
            } else {
                av_hi[nargs] = -1;
                is64[nargs] = 0;
#ifndef S12CC_X64_HOST
                if (ty_is_struct(a->ty)) {
                    /* clang byval: pass the address of a private copy in
                     * a size-reserving stack slot (hl_byval_arg). */
                    av[nargs] = hl_byval_arg(av[nargs], ty_size(a->ty));
                    is64[nargs] = hl_struct_arg_tag(n->name, nargs, ty_size(a->ty));
                }
#endif
            }
            nargs = nargs + 1;
            a = a->next;
        }
        /* Non-varargs doubles occupy aligned register pairs (clang's
         * f64 ABI); varargs calls pack sequentially so the callee's
         * va_arg walk stays gapless. */
        callee_var = (n->name != NULL) ? find_func_varargs(n->name) : 0;
        /* Now record args in h_carg, expanding 64-bit args to lo/hi pairs */
        carg_base = h_ncarg;
        phys_count = 0;
        i = 0;
        while (i < nargs) {
            hir_carg_room(1);
            h_carg[h_ncarg] = av[i];
            if (is64[i] >= HI_TAG_BYVAL) {
                h_carg_tag[h_ncarg] = is64[i];
            } else {
                h_carg_tag[h_ncarg] = (is64[i] == 2 && !callee_var) ? 1 : 0;
            }
            h_ncarg = h_ncarg + 1;
            phys_count = phys_count + 1;
            if (is64[i] == 1 || is64[i] == 2) {
                hir_carg_room(1);
                h_carg[h_ncarg] = av_hi[i];
                h_carg_tag[h_ncarg] = (is64[i] == 2 && !callee_var) ? 2 : 0;
                h_ncarg = h_ncarg + 1;
                phys_count = phys_count + 1;
            }
            i = i + 1;
        }
        free(av);
        ret_ty = find_func_type(n->name);
        if (ty_is_struct(ret_ty)) {
            /* Struct return: allocate temp, pass address as hidden first arg */
            int tmp_alloca;
            int tmp_sz;
            tmp_sz = ty_size(ret_ty);
            tmp_sz = ((tmp_sz + 3) / 4) * 4;
            hl_temp_stack = hl_temp_stack + tmp_sz;
            tmp_alloca = hl_emit_temp_alloca(HL_ADDR_TY, 0 - hl_temp_stack);
            /* Shift existing cargs right by 1 to make room for hidden
             * first arg.  Tags must move with their values or a double's
             * pair tags land on the wrong flat slots and caller/callee
             * disagree on its register pair. */
            hir_carg_room(1);
            i = h_ncarg;
            while (i > carg_base) {
                h_carg[i] = h_carg[i - 1];
                h_carg_tag[i] = h_carg_tag[i - 1];
                i = i - 1;
            }
            h_carg[carg_base] = tmp_alloca;
            h_carg_tag[carg_base] = 0;
            h_ncarg = h_ncarg + 1;
            phys_count = phys_count + 1;
            i = hi_emit(HI_CALL, HL_ADDR_TY, -1, -1, phys_count, n->name);
            h_cbase[i] = carg_base;
            /* The struct is in the temporary whose address went in as the
             * hidden argument: take it from there, not from r1.  A stage08
             * callee returns the pointer, an LLVM one does not (SLOW-32
             * xBase's generated C, linked with its clang-built runtime,
             * got garbage from every value_t-returning call) */
            return tmp_alloca;
        }
        /* Pass ret_ty as h_ty (not the historical TY_INT placeholder) so
         * codegen / regalloc can route the result to V0 for float returns
         * vs X0 for int/ptr.  Slow32 backends ignore h_ty here; a64
         * backend uses it via ra_class_of to pick the right ABI return
         * register. */
        i = hi_emit(HI_CALL, ret_ty, -1, -1, phys_count, n->name);
        h_cbase[i] = carg_base;
#ifdef S12CC_X64_HOST
        /* x64: 64-bit return is a single value, no CALLHI needed */
#else
        if (ty_is_llong(ret_ty) || ty_is_double(ret_ty)) {
            hl_hi = hi_emit(HI_CALLHI, TY_INT, i, -1, 0, NULL);
        }
#endif
        return i;
    }

    /* Function reference (bare function name as address) */
    if (n->kind == ND_FUNC_REF) {
        return hi_emit(HI_FADDR, TY_INT, -1, -1, 0, n->name);
    }

    /* Indirect call through expression */
    if (n->kind == ND_CALL_PTR) {
        int *av;
        int *av_hi2;
        int *is64_2;     /* tri-state like is64 */
        int phys_count2;
        callee = hl_expr(n->lhs);
        av = hl_call_arrays(n->args, 3);
        av_hi2 = av + hl_call_n + 1;
        is64_2 = av_hi2 + hl_call_n + 1;
        a = n->args;
        nargs = 0;
        while (a) {
            av[nargs] = hl_expr(a);
            if (ty_is_llong(a->ty) || ty_is_double(a->ty)) {
#ifdef S12CC_X64_HOST
                av_hi2[nargs] = -1;
                is64_2[nargs] = 0;
#else
                av_hi2[nargs] = hl_hi;
                is64_2[nargs] = ty_is_double(a->ty) ? 2 : 1;
#endif
            } else {
                av_hi2[nargs] = -1;
                is64_2[nargs] = 0;
#ifndef S12CC_X64_HOST
                if (ty_is_struct(a->ty)) {
                    /* clang byval, same as the direct-call path. */
                    av[nargs] = hl_byval_arg(av[nargs], ty_size(a->ty));
                    is64_2[nargs] = HI_TAG_BYVAL + (ty_size(a->ty) + 3) / 4;
                }
#endif
            }
            nargs = nargs + 1;
            a = a->next;
        }
        carg_base = h_ncarg;
        phys_count2 = 0;
        i = 0;
        while (i < nargs) {
            hir_carg_room(1);
            h_carg[h_ncarg] = av[i];
            if (is64_2[i] >= HI_TAG_BYVAL) {
                h_carg_tag[h_ncarg] = is64_2[i];
            } else {
                h_carg_tag[h_ncarg] = (is64_2[i] == 2 && !n->is_varargs) ? 1 : 0;
            }
            h_ncarg = h_ncarg + 1;
            phys_count2 = phys_count2 + 1;
            if (is64_2[i] == 1 || is64_2[i] == 2) {
                hir_carg_room(1);
                h_carg[h_ncarg] = av_hi2[i];
                h_carg_tag[h_ncarg] = (is64_2[i] == 2 && !n->is_varargs) ? 2 : 0;
                h_ncarg = h_ncarg + 1;
                phys_count2 = phys_count2 + 1;
            }
            i = i + 1;
        }
        free(av);
        if (ty_is_struct(n->ty)) {
            /* A structure return, as the direct path has it: the address
             * of a caller temporary goes in as the hidden first argument,
             * and the value is that temporary.  It went in as nothing,
             * so the callee stored through its first argument: (f)(5),
             * fp(5) and tgmath's csqrt(z) faulted. */
            int tmp_alloca2;
            int tmp_sz2;
            tmp_sz2 = ((ty_size(n->ty) + 3) / 4) * 4;
            hl_temp_stack = hl_temp_stack + tmp_sz2;
            tmp_alloca2 = hl_emit_temp_alloca(HL_ADDR_TY, 0 - hl_temp_stack);
            hir_carg_room(1);
            i = h_ncarg;
            while (i > carg_base) {
                h_carg[i] = h_carg[i - 1];
                h_carg_tag[i] = h_carg_tag[i - 1];
                i = i - 1;
            }
            h_carg[carg_base] = tmp_alloca2;
            h_carg_tag[carg_base] = 0;
            h_ncarg = h_ncarg + 1;
            phys_count2 = phys_count2 + 1;
            i = hi_emit(HI_CALLP, HL_ADDR_TY, callee, -1, phys_count2, NULL);
            h_cbase[i] = carg_base;
            return tmp_alloca2;
        }
        i = hi_emit(HI_CALLP, n->ty, callee, -1, phys_count2, NULL);
        h_cbase[i] = carg_base;
#ifdef S12CC_X64_HOST
        /* x64: 64-bit return is a single value, no CALLHI needed */
#else
        /* Same as the direct-call path: a long long or double return is
         * a lo/hi pair.  Without CALLHI the lo word was treated as an
         * int and later converted with fcvt.d.w (GitHub issue 69). */
        if (ty_is_llong(n->ty) || ty_is_double(n->ty)) {
            hl_hi = hi_emit(HI_CALLHI, TY_INT, i, -1, 0, NULL);
        }
#endif
        return i;
    }

    p_error("unknown expression node (hir)");
    return -1;
}

/* --- Statement lowering --- */


/* Register every case/default label reachable in this statement list
 * without crossing into an inner switch (which owns its own labels).
 * Same traversal order as hl_stmt: a statement's body, then its else. */
static void hl_sw_prescan(Node *cs, int sw_d, int sw_b) {
    int sw_n;
    int prev_case;
    prev_case = 0;
    while (cs) {
        if (cs->kind == ND_CASE) {
            sw_n = hl_sw_count[sw_d];
            /* (GitHub issue 51: this write once had no bound at all) */
            hl_case_room(sw_b + sw_n);
            hl_sw_val[sw_b + sw_n] = cs->val;
            hl_sw_valhi[sw_b + sw_n] = cs->val_hi;
            /* `case A: case B:` -- labels with no statement between them --
             * SHARE one block rather than getting one each.  Giving each its
             * own made the first fall through to the second.  Jump-table
             * successor walk already dedups identical targets. */
            if (prev_case && sw_n > 0) {
                hl_sw_blk[sw_b + sw_n] = hl_sw_blk[sw_b + sw_n - 1];
            } else {
                hl_sw_blk[sw_b + sw_n] = hir_new_block();
            }
            hl_sw_count[sw_d] = sw_n + 1;
            prev_case = 1;
        } else if (cs->kind == ND_DEFAULT) {
            hl_sw_def[sw_d] = hir_new_block();
            prev_case = 0;
        } else if (cs->kind != ND_SWITCH) {
            if (cs->body) hl_sw_prescan(cs->body, sw_d, sw_b);
            if (cs->els) hl_sw_prescan(cs->els, sw_d, sw_b);
            prev_case = 0;
        } else {
            prev_case = 0;
        }
        cs = cs->next;
    }
}

/* Does statement s hold a label anywhere inside it?  A block walk that
 * skips what follows a terminator must not skip one: goto in; { in: ... }
 * dropped the block with its label, then every statement after it, and
 * left the function empty (6.8.6.1: a goto may jump into a block). */
static int hl_stmt_has_label(Node *s) {
    Node *c;
    if (!s) return 0;
    if (s->kind == ND_LABEL || s->kind == ND_CASE || s->kind == ND_DEFAULT) return 1;
    if (s->kind == ND_BLOCK) {
        c = s->body;
        while (c) {
            if (hl_stmt_has_label(c)) return 1;
            c = c->next;
        }
        return 0;
    }
    if (s->kind == ND_EXPR_STMT || s->kind == ND_RETURN) return 0;
    return hl_stmt_has_label(s->body) || hl_stmt_has_label(s->els);
}

/* At a function's end: every label a goto named must have been lowered. */
static void hl_check_labels(void) {
    int i;
    i = 0;
    while (i < hl_ngoto) {
        if (!hl_goto_def[i]) p_error("goto to a label not defined in this function");
        i = i + 1;
    }
}

static void hl_stmt_body(Node *n);

static void hl_stmt(Node *n) {
    int saved_stack;
    int saved_nctemp;
    saved_stack = hl_temp_stack;
    saved_nctemp = hl_nctemp;
    hl_stmt_body(n);
    if (hl_temp_stack > hl_temp_max) hl_temp_max = hl_temp_stack;
    if (hl_keep_temps) return;
    hl_temp_stack = saved_stack;
    /* sema's numbers are the unit's, but an inlined body is lowered at
     * each splice: its temporaries must get room again, not the slot
     * the last splice had */
    hl_nctemp = saved_nctemp;
}

static void hl_stmt_body(Node *n) {
    int sw_hi;
    int cv;
    int lv;
    int cmp;
    int head_blk;
    int body_blk;
    int step_blk;
    int exit_blk;
    int then_blk;
    int else_blk;
    int end_blk;
    int brk_blk;
    int def_blk;
    int case_blk;
    int next_blk;
    int sw_d;
    int sw_b;
    int sw_n;
    int sw_i;
    int cd;
    int ci;
    int lbl_blk;
    int zero_inst;
    int lt_kind;
    int use_bs;
    int use_jt;
    Node *s;
    Node *cs;

    if (!n) return;

    /* Return */
    if (n->kind == ND_RETURN) {
        /* Inside an inlined body a return is an assignment to the
         * result slot plus a branch to the continuation. */
        if (hl_inl_depth > 0) {
            if (hl_inl_direct) {
                if (n->lhs) {
                    lv = hl_expr(n->lhs);
                    if (hl_inl_res_ty != TY_VOID)
                        lv = hl_narrow(hl_inl_res_ty, lv);
#ifdef S12CC_X64_HOST
                    if (ty_is_llong(hl_inl_res_ty)) lv = hl_widen_native64(lv, n->lhs->ty);
#endif
                    hl_inl_rv = lv;
                    hl_inl_rv_hi = hl_hi;
                }
                /* Tail return: fall through.  A leftover terminator
                 * would be a BR to a block we never created. */
                return;
            }
            if (n->lhs && hl_inl_res >= 0) {
                lv = hl_expr(n->lhs);
                if (ty_is_llong(hl_inl_res_ty) || ty_is_double(hl_inl_res_ty)) {
#ifdef S12CC_X64_HOST
                    lv = hl_narrow(hl_inl_res_ty, lv);
                    if (ty_is_llong(hl_inl_res_ty)) lv = hl_widen_native64(lv, n->lhs->ty);
                    hi_emit(HI_STORE, hl_inl_res_ty, hl_inl_res, lv, 0, NULL);
#else
                    {
                        int a4;
                        int vhi;
                        vhi = hl_hi;
                        hi_emit(HI_STORE, TY_INT, hl_inl_res, lv, 0, NULL);
                        a4 = hi_emit(HI_ADDI, TY_INT, hl_inl_res, -1, 4, NULL);
                        hi_emit(HI_STORE, TY_INT, a4, vhi, 0, NULL);
                    }
#endif
                } else {
                    lv = hl_narrow(hl_inl_res_ty, lv);
                    hi_emit(HI_STORE, hl_inl_res_ty, hl_inl_res, lv, 0, NULL);
                }
            } else if (n->lhs) {
                (void)hl_expr(n->lhs);   /* void context: side effects only */
            }
            hi_emit(HI_BR, 0, -1, -1, hl_inl_ret_blk, NULL);
            return;
        }
        if (n->lhs && hl_struct_ret) {
            /* Struct return: copy struct to hidden __retptr, then return ptr.
             * Always copied, as the clang convention has it.  sema typed
             * `c ? s1 : s2` as an int until 2026-10-30, and the return then
             * went the scalar way: the chosen arm's address back in r1 and
             * nothing copied, an empty buffer for an LLVM caller (selfhost
             * ISSUES-104).  An expression not typed as the struct is still
             * taken as its address and copied. */
            {
                int src_addr;
                int dst_addr;
                int copy_i;
                int copy_sz;
                int tmp;
                int src_off;
                int dst_off;
                src_addr = ty_is_struct(n->lhs->ty) ? hl_addr(n->lhs) : hl_expr(n->lhs);
                dst_addr = hi_emit(HI_LOAD, HL_ADDR_TY, hl_retptr_alloca, -1, 0, NULL);
                copy_sz = hl_ret_size;
                copy_i = copy_sz;
                hl_copy_block(dst_addr, src_addr, copy_sz);
                hi_emit(HI_RET, 0, dst_addr, -1, 0, NULL);
            }
        } else if (n->lhs) {
            lv = hl_expr(n->lhs);
            lv = hl_narrow(hl_ret_ty, lv);   /* both targets: a u8 function returns a u8 */
#ifdef S12CC_X64_HOST
            if (ty_is_llong(hl_ret_ty)) lv = hl_widen_native64(lv, n->lhs->ty);
            hi_emit(HI_RET, 0, lv, -1, 0, NULL);
#else
            if (ty_is_llong(n->lhs->ty) || ty_is_double(n->lhs->ty)) {
                hi_emit(HI_RET, 0, lv, hl_hi, 0, NULL);
            } else {
                hi_emit(HI_RET, 0, lv, -1, 0, NULL);
            }
#endif
        } else {
            hi_emit(HI_RET, 0, -1, -1, 0, NULL);
        }
        return;
    }

    /* If / If-else */
    if (n->kind == ND_IF) {
        if (hl_npeel_if > 0 && hl_peel_decided(n) >= 0) {
            /* a test a peeled loop decided (hl_for_peeled) */
            if (hl_peel_decided(n)) hl_stmt(n->body);
            else if (n->els) hl_stmt(n->els);
            return;
        }
        cv = hl_cond_val(n->cond);
        if (n->els) {
            then_blk = hir_new_block();
            else_blk = hir_new_block();
            end_blk = hir_new_block();
            hi_emit(HI_BRC, 0, cv, then_blk, else_blk, NULL);

            hl_switch_block(then_blk);
            hl_stmt(n->body);
            if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, end_blk, NULL);

            hl_switch_block(else_blk);
            hl_stmt(n->els);
            if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, end_blk, NULL);

            hl_switch_block(end_blk);
        } else {
            then_blk = hir_new_block();
            end_blk = hir_new_block();
            hi_emit(HI_BRC, 0, cv, then_blk, end_blk, NULL);

            hl_switch_block(then_blk);
            hl_stmt(n->body);
            if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, end_blk, NULL);

            hl_switch_block(end_blk);
        }
        return;
    }

    /* While and for with a condition are rotated: tested once on entry,
     * then at the bottom, so a pass costs one conditional branch where
     * the top-tested shape paid that plus a jump back (SQLite's hottest
     * jumps were back edges).  The condition is lowered twice -- the
     * way the inliner re-lowers a body -- and each evaluation still
     * happens exactly when the source says.  The entry test goes to a
     * preheader block of its own, so LICM keeps a single-entry place to
     * hoist into; codegen falls through it. */
    if ((n->kind == ND_WHILE || n->kind == ND_FOR) && n->cond) {
        int pre_blk;
        int latch_blk;
        int ntrips;
        ntrips = hl_unroll_trips(n);
        if (ntrips == 0 && n->kind == ND_FOR) {
            Node *pc;
            pc = hl_peel_plan(n);
            if (pc) { hl_for_peeled(n, pc); return; }
        }
        if (ntrips > 0) {
            /* The condition is a variable against a constant: no side
             * effect is skipped by not evaluating it. */
            hl_expr(n->init);
            while (ntrips > 0) {
                hl_stmt(n->body);
                /* a copy that always returns ends the loop: nothing after
                 * it runs, and nothing may follow a terminator ("instructions
                 * after a block's terminator"; cfuzz, `{ x; return k; }`) */
                if (hl_terminated()) break;
                hl_expr(n->step);
                ntrips = ntrips - 1;
            }
            return;
        }
        pre_blk = hir_new_block();
        body_blk = hir_new_block();
        latch_blk = hir_new_block();
        exit_blk = hir_new_block();

        if (n->kind == ND_FOR && n->init) hl_expr(n->init);
        cv = hl_cond_val(n->cond);
        hi_emit(HI_BRC, 0, cv, pre_blk, exit_blk, NULL);

        hl_switch_block(pre_blk);
        hi_emit(HI_BR, 0, -1, -1, body_blk, NULL);

        hl_loop_push(exit_blk, latch_blk);

        hl_switch_block(body_blk);
        hl_stmt(n->body);
        if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, latch_blk, NULL);

        hl_switch_block(latch_blk);
        if (n->kind == ND_FOR && n->step) hl_expr(n->step);
        cv = hl_cond_val(n->cond);
        hi_emit(HI_BRC, 0, cv, body_blk, exit_blk, NULL);

        hl_loop_depth = hl_loop_depth - 1;
        hl_switch_block(exit_blk);
        return;
    }

    /* While */
    if (n->kind == ND_WHILE) {
        head_blk = hir_new_block();
        body_blk = hir_new_block();
        exit_blk = hir_new_block();

        hi_emit(HI_BR, 0, -1, -1, head_blk, NULL);

        hl_switch_block(head_blk);
        cv = hl_cond_val(n->cond);
        hi_emit(HI_BRC, 0, cv, body_blk, exit_blk, NULL);

        hl_loop_push(exit_blk, head_blk);

        hl_switch_block(body_blk);
        hl_stmt(n->body);
        if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, head_blk, NULL);

        hl_loop_depth = hl_loop_depth - 1;
        hl_switch_block(exit_blk);
        return;
    }

    /* Do-while */
    if (n->kind == ND_DO_WHILE) {
        body_blk = hir_new_block();
        step_blk = hir_new_block();
        exit_blk = hir_new_block();

        hi_emit(HI_BR, 0, -1, -1, body_blk, NULL);

        hl_loop_push(exit_blk, step_blk);

        hl_switch_block(body_blk);
        hl_stmt(n->body);
        if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, step_blk, NULL);

        hl_switch_block(step_blk);
        cv = hl_cond_val(n->cond);
        hi_emit(HI_BRC, 0, cv, body_blk, exit_blk, NULL);

        hl_loop_depth = hl_loop_depth - 1;
        hl_switch_block(exit_blk);
        return;
    }

    /* For */
    if (n->kind == ND_FOR) {
        head_blk = hir_new_block();
        body_blk = hir_new_block();
        step_blk = hir_new_block();
        exit_blk = hir_new_block();

        if (n->init) hl_expr(n->init);
        hi_emit(HI_BR, 0, -1, -1, head_blk, NULL);

        hl_switch_block(head_blk);
        cv = hl_cond_val(n->cond);
        hi_emit(HI_BRC, 0, cv, body_blk, exit_blk, NULL);

        hl_loop_push(exit_blk, step_blk);

        hl_switch_block(body_blk);
        hl_stmt(n->body);
        if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, step_blk, NULL);

        hl_switch_block(step_blk);
        if (n->step) hl_expr(n->step);
        hi_emit(HI_BR, 0, -1, -1, head_blk, NULL);

        hl_loop_depth = hl_loop_depth - 1;
        hl_switch_block(exit_blk);
        return;
    }

    /* Switch */
    if (n->kind == ND_SWITCH) {
        sw_d = hl_sw_depth;
        hl_sw_room(sw_d + 1);
        sw_b = 0;
        if (sw_d > 0) {
            sw_b = hl_sw_base[sw_d - 1] + hl_sw_count[sw_d - 1];
        }
        hl_sw_base[sw_d] = sw_b;
        hl_sw_count[sw_d] = 0;
        hl_sw_def[sw_d] = -1;

        /* Pre-scan body for case/default, allocate blocks.  Labels can
         * sit at any statement depth below the switch (SQLite's
         * OP_OpenRead/OP_OpenWrite are inside OP_ReopenIdx's braces, which
         * fall into them; Duff's device puts them in a do-while), so the
         * scan descends, in the order hl_stmt will visit. */
        if (n->body && n->body->kind == ND_BLOCK) {
            hl_sw_prescan(n->body->body, sw_d, sw_b);
        }

        brk_blk = hir_new_block();
        if (hl_sw_def[sw_d] >= 0) {
            def_blk = hl_sw_def[sw_d];
        } else {
            def_blk = brk_blk;
        }

        /* Push break target. A switch only provides `break`, not
         * `continue` — `continue` must skip past the switch and reach
         * the enclosing loop. Inherit the parent's continue target
         * (or -1 if there is no enclosing loop) so that `continue`
         * inside a `case` body doesn't read stale hl_cont_blk[] data.
         */
        hl_loop_push(brk_blk, hl_loop_depth > 0 ? hl_cont_blk[hl_loop_depth - 1] : -1);

        /* Evaluate switch expression */
        lv = hl_expr(n->cond);
        sw_hi = -1;
#ifndef S12CC_X64_HOST
        if (n->cond && ty_is_llong(n->cond->ty)) sw_hi = hl_hi;
#endif

        sw_n = hl_sw_count[sw_d];
        if (n->cond && (n->cond->ty & TY_UNSIGNED)) lt_kind = HI_SLTU;
        else lt_kind = HI_SLT;

        /* Issue #32 dispatch selection:
         *   1. dense switch without nested labels -> O(1) jump table
         *      (top-level fall-through uses per-case trampolines,
         *      GitHub issue 64; Duff's device still refuses)
         *   2. >= 6 cases                       -> balanced binary tree
         *   3. otherwise                        -> linear comparison chain
         *
         * HI_JMPTAB codegen exists for the native SLOW-32 target (hir_codegen.h)
         * and the x64 cross backend (hir_codegen_x64.h).  The a64 cross backend
         * (hir_codegen_a64.h) has no HI_JMPTAB handler yet, so emitting a JMPTAB
         * there would silently produce no dispatch and miscompile dense
         * switches; gate it off for a64 (it falls back to the binary-search /
         * comparison-chain paths below, which are correct). */
        use_jt = 0;
#ifndef S12CC_X64_HOST
        if (sw_hi >= 0) {
            hl_sw_emit_chain64(lv, sw_hi, def_blk, sw_b, sw_n);
            use_jt = 1;      /* dispatched: skip the 32-bit paths */
        }
#endif
#ifndef S12CC_TARGET_A64
        if (!use_jt && sw_n >= 5 && !hl_switch_nested_labels(n->body)) {
            use_jt = hl_sw_emit_jumptable(lv, def_blk, sw_b, sw_n, n->body);
        } else if (getenv("HIR_SW_DEBUG")) {
            fdputs("SWITCH cases=", 2);
            fdputuint(2, (unsigned)sw_n);
            fdputs(sw_n >= 5 ? " declined: nested labels\n" : " declined: small\n", 2);
        }
#endif
        if (!use_jt) {
            use_bs = (sw_n >= 6);
            if (use_bs) {
                hl_sw_sort_cases(sw_b, sw_n, (lt_kind == HI_SLTU));
                hl_sw_emit_bsearch(lv, def_blk, lt_kind, sw_b, sw_b + sw_n - 1);
            } else {
                hl_sw_emit_chain(lv, def_blk, sw_b, sw_n);
            }
        }

        /* Generate body with case cursor */
        hl_sw_cur[sw_d] = 0;
        hl_sw_depth = sw_d + 1;
        hl_stmt(n->body);
        hl_sw_depth = sw_d;

        /* Break label */
        if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, brk_blk, NULL);
        hl_switch_block(brk_blk);
        hl_loop_depth = hl_loop_depth - 1;
        return;
    }

    /* Case label */
    if (n->kind == ND_CASE) {
        cd = hl_sw_depth - 1;
        ci = hl_sw_cur[cd];
        case_blk = hl_sw_blk[hl_sw_base[cd] + ci];
        hl_sw_cur[cd] = ci + 1;
        /* A label coalesced with the previous one (see hl_sw_prescan) maps to
         * the block we are already in: no branch, and no hl_switch_block --
         * that resets bb_start/bb_end and would drop what is already here. */
        if (case_blk == hl_cur_blk) return;
        /* Fall-through from previous block */
        if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, case_blk, NULL);
        hl_switch_block(case_blk);
        return;
    }

    /* Default label */
    if (n->kind == ND_DEFAULT) {
        cd = hl_sw_depth - 1;
        def_blk = hl_sw_def[cd];
        if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, def_blk, NULL);
        hl_switch_block(def_blk);
        return;
    }

    /* Break */
    if (n->kind == ND_BREAK) {
        if (hl_loop_depth < 1 + hl_inl_loop_base) p_error("break outside loop/switch");
        hi_emit(HI_BR, 0, -1, -1, hl_break_blk[hl_loop_depth - 1], NULL);
        return;
    }

    /* Continue */
    if (n->kind == ND_CONTINUE) {
        if (hl_loop_depth < 1 + hl_inl_loop_base || hl_cont_blk[hl_loop_depth - 1] < 0)
            p_error("continue outside loop");
        hi_emit(HI_BR, 0, -1, -1, hl_cont_blk[hl_loop_depth - 1], NULL);
        return;
    }

    /* Goto */
    if (n->kind == ND_GOTO) {
        lbl_blk = hl_label_block(n->val);
        hi_emit(HI_BR, 0, -1, -1, lbl_blk, NULL);
        return;
    }

    /* Label */
    if (n->kind == ND_LABEL) {
        lbl_blk = hl_label_block(n->val);
        hl_label_defined(n->val);
        if (!hl_terminated()) hi_emit(HI_BR, 0, -1, -1, lbl_blk, NULL);
        hl_switch_block(lbl_blk);
        if (n->body) hl_stmt(n->body);
        return;
    }

    /* Block */
    if (n->kind == ND_BLOCK) {
        s = n->body;
        while (s) {
            if (hl_terminated() && s->kind != ND_LABEL &&
                s->kind != ND_CASE && s->kind != ND_DEFAULT) {
                if (!hl_stmt_has_label(s)) {
                    s = s->next;
                    continue;
                }
                /* unreachable from above, reachable through its label:
                 * lowered into a block of its own */
                hl_switch_block(hir_new_block());
            }
            hl_stmt(s);
            s = s->next;
        }
        return;
    }

    /* Expression statement */
    if (n->kind == ND_EXPR_STMT) {
        if (n->lhs) hl_expr(n->lhs);
        return;
    }

    p_error("unknown statement node (hir)");
}

/* hl_nparams declared above (near forward declarations) for SSA + VA_START */

/* --- Lower one function --- */

static void hl_func(Node *fn) {
    int entry;
    hl_cur_fn_dbg = fn->name;
    int pi;
    int param_inst;
    int param_alloca;

    hir_reset();
    if (hl_ah_cap > 0) hl_ah_reset();
    hl_nalloca = 0;
    hl_nctemp = 0;
    hl_inl_caller_sz = 0;
    if (hl_inline_max > 0) hl_inl_caller_sz = hl_inl_size(fn->body, hl_inl_huge + 1);
    hl_nparams = fn->nparams;  /* will be updated by param expansion for llong */
    hl_hi = -1;
    hl_temp_stack = fn->locals_size;
    hl_temp_max = hl_temp_stack;
    hl_keep_temps = fn->calls_setjmp;
    hl_inl_tag = 0;
    hl_inl_serial = 0;
    hl_loop_depth = 0;
    hl_sw_depth = 0;
    hl_inl_loop_base = 0;
    hl_inl_sw_base = 0;
    hl_ngoto = 0;
    hl_struct_ret = ty_is_struct(fn->ty) ? 1 : 0;
    hl_ret_ty = fn->ty;
    hl_retptr_alloca = -1;
    hl_ret_size = hl_struct_ret ? ty_size(fn->ty) : 0;

    entry = hir_new_block();
    hl_switch_block(entry);

    /* Emit PARAM+STORE for each parameter (enables SSA promotion) */
    {
        int phys_idx;
        int param_hi;
        int a4;
        Node *pp;
        phys_idx = 0;

        hl_param_room(2 * fn->nparams + 2);   /* two a parameter at most, and a hidden one */

        /* Pass 1: emit EVERY HI_PARAM before any copy/store code.  A
         * PARAM's incoming register is only pinned from its def point
         * onward; if the copy loop for an earlier param runs first, the
         * allocator may hand a later param's incoming register to one
         * of the copy's address temps (this clobbered a second struct
         * param's pointer in r5 before it was ever read). */
        if (hl_struct_ret) {
            /* Hidden first param for struct return.  On 64-bit hosts the
             * retptr is a pointer (8 bytes); using TY_INT silently
             * truncates to 32 bits. */
            hl_pp_inst[0] = hi_emit(HI_PARAM, HL_ADDR_TY, -1, -1, 0, NULL);
            phys_idx = 1;
        }
        pp = fn->args;
        while (pp) {
            if (ty_is_struct(pp->ty)) {
#ifndef S12CC_X64_HOST
                /* clang byval: the pointer to the caller's copy arrives
                 * in a stack slot reserving the struct's rounded size,
                 * never in a register.  A varargs fn can't mix that slot
                 * with the register save area's contiguous va walk. */
                if (fn->is_varargs)
                    p_error("struct parameter in varargs function (slow32)");
                if (phys_idx < 64)
                    hl_param_tags[phys_idx] =
                        HI_TAG_BYVAL + (ty_size(pp->ty) + 3) / 4;
#endif
                hl_pp_inst[phys_idx] = hi_emit(HI_PARAM, HL_ADDR_TY, -1, -1, phys_idx, NULL);
                phys_idx = phys_idx + 1;
            } else if (ty_is_llong(pp->ty) || ty_is_double(pp->ty)) {
#ifdef S12CC_X64_HOST
                hl_pp_inst[phys_idx] = hi_emit(HI_PARAM, pp->ty, -1, -1, phys_idx, NULL);
                phys_idx = phys_idx + 1;
#else
                /* Doubles in NON-VARARGS functions sit in an aligned
                 * register pair (tags 1/2 -> hi_abi_assign). */
                if (phys_idx < 62 && ty_is_double(pp->ty) && !fn->is_varargs) {
                    hl_param_tags[phys_idx] = 1;
                    hl_param_tags[phys_idx + 1] = 2;
                }
                hl_pp_inst[phys_idx] = hi_emit(HI_PARAM, TY_INT, -1, -1, phys_idx, NULL);
                hl_pp_inst[phys_idx + 1] = hi_emit(HI_PARAM, TY_INT, -1, -1, phys_idx + 1, NULL);
                phys_idx = phys_idx + 2;
#endif
            } else {
#ifdef S12CC_X64_HOST
                hl_pp_inst[phys_idx] = hi_emit(HI_PARAM, pp->ty, -1, -1, phys_idx, NULL);
#else
                hl_pp_inst[phys_idx] = hi_emit(HI_PARAM, TY_INT, -1, -1, phys_idx, NULL);
#endif
                phys_idx = phys_idx + 1;
            }
            pp = pp->next;
        }
        hl_nparams = phys_idx;

        /* Pass 2: store/copy each param into its local slot. */
        phys_idx = 0;
        if (hl_struct_ret) {
            hl_retptr_alloca = hl_get_alloca(fn->offset, HL_ADDR_TY);
            hi_emit(HI_STORE, HL_ADDR_TY, hl_retptr_alloca, hl_pp_inst[0], 0, NULL);
            phys_idx = 1;
        }
        pp = fn->args;
        while (pp) {
            if (ty_is_struct(pp->ty)) {
                /* Struct parameter (pass-by-value semantics): caller
                 * passes a pointer to the source struct in one arg
                 * register; we copy its bytes into the local slot at
                 * pp->offset so subsequent references to pp work via
                 * the usual fp + pp->offset + member_offset path, and
                 * callee mutations stay local.  Mirrors the inline
                 * byte-copy loop used on the struct-return path. */
                int param_ptr;
                int local_addr;
                int copy_i;
                int copy_sz;
                int src_off;
                int dst_off;
                int tmp;

                param_ptr = hl_pp_inst[phys_idx];
                local_addr = hl_get_alloca_id(pp->offset, pp->ty, pp->slot_id);
                copy_sz = ty_size(pp->ty);
                copy_i = copy_sz;
                hl_copy_block(local_addr, param_ptr, copy_sz);
                phys_idx = phys_idx + 1;
            } else if (ty_is_llong(pp->ty) || ty_is_double(pp->ty)) {
#ifdef S12CC_X64_HOST
                param_inst = hl_pp_inst[phys_idx];
                param_alloca = hl_get_alloca_id(pp->offset, pp->ty, pp->slot_id);
                hi_emit(HI_STORE, pp->ty, param_alloca, param_inst, 0, NULL);
                phys_idx = phys_idx + 1;
#else
                /* Both llong and double arrive as a lo/hi word pair. */
                param_inst = hl_pp_inst[phys_idx];
                param_hi = hl_pp_inst[phys_idx + 1];
                /* 8-byte typed for ssa_split_pair_allocas (hl_inline_call) */
                param_alloca = hl_get_alloca_id(pp->offset, pp->ty, pp->slot_id);
                hi_emit(HI_STORE, TY_INT, param_alloca, param_inst, 0, NULL);
                a4 = hi_emit(HI_ADDI, TY_INT, param_alloca, -1, 4, NULL);
                hi_emit(HI_STORE, TY_INT, a4, param_hi, 0, NULL);
                phys_idx = phys_idx + 2;
#endif
            } else {
#ifdef S12CC_X64_HOST
                /* x64: preserve pointer types (8 bytes) vs int (4 bytes) */
                param_inst = hl_pp_inst[phys_idx];
                param_alloca = hl_get_alloca_id(pp->offset, pp->ty, pp->slot_id);
                hi_emit(HI_STORE, pp->ty, param_alloca, param_inst, 0, NULL);
#else
                /* Typed as declared: a char or short slot typed TY_INT
                 * made every byte LOAD of the parameter a pun, and
                 * mem2reg left it in memory (stw then ldbu at entry). */
                param_inst = hl_pp_inst[phys_idx];
                param_alloca = hl_get_alloca_id(pp->offset, pp->ty, pp->slot_id);
                param_inst = hl_narrow(pp->ty, param_inst);   /* a u8 arrives as the caller left it */
                hi_emit(HI_STORE, pp->ty, param_alloca, param_inst, 0, NULL);
#endif
                phys_idx = phys_idx + 1;
            }
            pp = pp->next;
        }
        hl_nparams = phys_idx;
        /* Resolve the incoming-parameter ABI locations (register or
         * stack) for the allocator's preferences and the codegen
         * entry sequence. */
        hl_param_nflat = phys_idx;
        {
            int pm_i;
            int pm_ord;
            hi_abi_assign(hl_param_tags, hl_param_nflat, hl_param_map);
            /* Byte offsets from the incoming sp: byval slots reserve
             * the struct's rounded size, everything else one word. */
            pm_ord = 0;
            pm_i = 0;
            while (pm_i < hl_param_nflat) {
                if (hl_param_map[pm_i] < 0) {
                    hl_param_stkord[pm_i] = pm_ord;
                    if (hl_param_tags[pm_i] >= HI_TAG_BYVAL) {
                        pm_ord = pm_ord + (hl_param_tags[pm_i] - HI_TAG_BYVAL) * 4;
                    } else {
                        pm_ord = pm_ord + 4;
                    }
                } else {
                    hl_param_stkord[pm_i] = -1;
                }
                pm_i = pm_i + 1;
            }
        }
    }

    hl_stmt(fn->body);

    hl_check_labels();

    /* Ensure function ends with a return.  Reaching the } of main
     * returns 0 (C99 5.1.2.2.3); it returned whatever r1 last held --
     * printf's count, for a program ending in a printf. */
    if (!hl_terminated()) {
        if (fn->name && strcmp(fn->name, "main") == 0) {
            int zero;
            zero = hi_emit(HI_ICONST, TY_INT, -1, -1, 0, NULL);
            hi_emit(HI_RET, 0, zero, -1, 0, NULL);
        } else {
            hi_emit(HI_RET, 0, -1, -1, 0, NULL);
        }
    }
    /* Each statement gave its room back, so the count is near the
     * locals again; the backends size the frame from it (before
     * selfhost ISSUES-119 the count only grew, and cc-a64 still reads
     * it: varargs functions overran their frames without this). */
    hl_temp_stack = hl_temp_max;
}
