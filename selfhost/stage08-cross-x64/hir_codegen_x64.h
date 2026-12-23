/* hir_codegen_x64.h -- HIR to x86-64 code generator with register allocation
 *
 * Uses IRC graph-coloring register allocation (hir_regalloc_x64.h) to
 * assign 13 registers (RBX, R12-R15, RSI, RDI, RCX, RDX, R8-R11).
 * RAX is reserved as scratch.  RCX/RDX are allocatable but saved/restored
 * around codegen patterns that use them as scratch (CMP, SIB, etc.).
 *
 * Requires: x64_encode.h, codegen_x64.h (for infrastructure arrays),
 *           hir.h, hir_lower.h, hir_ssa.h, hir_opt.h, hir_licm.h,
 *           hir_regalloc_x64.h
 */

#ifndef HIR_CODEGEN_X64_H
#define HIR_CODEGEN_X64_H

/* ============================================================================
 * Per-function state
 * ============================================================================ */

static int hx_frame_size;            /* total frame size */
static int hx_is_varargs;            /* 1 if current function is variadic */
static int hx_fn_nparams;            /* number of named params */
static int hx_param_need_temp;       /* 1 if prologue needs temp area for args */
static int hx_param_temp_base;       /* RBP offset of param temp area */
static int hx_va_save_off;           /* RBP offset of varargs control block */
static int hx_va_named_gp;           /* named params in the 6 GP arg regs */
static int hx_va_named_fp;           /* named params in XMM0..XMM7 */
static int hx_va_named_stack;        /* named params spilled to stack */
static int hx_no_frame;             /* 1 if function needs no frame (no spills, no callee-saves) */

/* SysV x64 varargs control + save area (bytes from hx_va_save_off):
 *   +0:   gp_ptr
 *   +8:   gp_left   (remaining of 6 GP regs)
 *   +16:  fp_ptr
 *   +24:  fp_left   (remaining of 8 XMM regs)
 *   +32:  stack_ptr
 *   +40:  pad
 *   +48:  GP save (6 × 8 = 48)  — rdi,rsi,rdx,rcx,r8,r9
 *   +96:  XMM save (8 × 8 = 64)
 * Total 160 bytes.  va_list points at this block. */
#define HX_VA_GP_PTR     0
#define HX_VA_GP_LEFT    8
#define HX_VA_FP_PTR     16
#define HX_VA_FP_LEFT    24
#define HX_VA_STACK_PTR  32
#define HX_VA_X_BASE     48
#define HX_VA_V_BASE     96
#define HX_VA_AREA_BYTES 160
#define HX_VA_NGP        6
#define HX_VA_NFP        8

/* Block code offsets for jump patching */
static int *hx_blk_off;  /* code offset of block start, -1=not yet */
static int *hx_loop_head; /* 1 if block is a back-edge target (loop header) */

static int hx_loop_align = 0;           /* loop-header alignment in bytes (S32_LOOP_ALIGN), 0=off */
static int hx_loop_offset = 0;          /* extra NOP bytes after align, lands loop head at mod-align=offset (S32_LOOP_OFFSET) */

/* Forward jump patches: jump at patch_off targets block patch_blk */
#define HX_MAX_BPATCH 65536
static int hx_bpatch_blk[HX_MAX_BPATCH];
static int hx_bpatch_off[HX_MAX_BPATCH];  /* offset of rel32 in x64_buf */
static int hx_nbpatch;

/* Jump-table entry patches (HI_JMPTAB).  Each table entry is a 4-byte
 * PC-relative offset (target_block_off - table_base_off) written into the
 * .text stream; resolved after block layout when all hx_blk_off[] are final. */
#define HX_MAX_JTENT 8192
static int hx_jtent_off[HX_MAX_JTENT];   /* offset of the 4-byte entry in x64_buf */
static int hx_jtent_blk[HX_MAX_JTENT];   /* target block for this entry */
static int hx_jtent_base[HX_MAX_JTENT];  /* table base offset (the entry is rel to this) */
static int hx_njtent;

/* ADDI folding: hx_addi_folded_flag[i]=1 if load/store i has a folded ADDI,
 * hx_addi_folded_disp[i] = the displacement to use in [base+disp] form. */
static int *hx_addi_folded_flag;
static int *hx_addi_folded_disp;
/* Legacy name for ADDI emitter check (1 if this ADDI was folded) */
static int *hx_addi_folded;

/* SIB fold: LOAD/STORE with [base + index*scale] addressing.
 * For LOAD:  src1=base, src2=index (rewritten), scale in hx_sib_scale.
 * For STORE: src1=base, src2=value (unchanged), index in hx_sib_index.
 * NOTE: hx_sib_index[] is declared in hir_regalloc_x64.h (for liveness). */
static int *hx_sib_flag;     /* 1 if this load/store uses SIB */
static int *hx_sib_scale;    /* SIB scale: 1=*2, 2=*4, 3=*8 */

/* RMW fold: STORE addr, ADD(LOAD(addr), ICONST) → addl $imm, disp(%base) */
static int *hx_rmw_flag;     /* 1 if this store is RMW-folded */
static int *hx_rmw_disp;     /* displacement from base */
static int *hx_rmw_imm;      /* immediate to add */

/* ALU+SIB: ADD/AND/OR/XOR with SIB memory source operand.
 * src1 = register operand, src2 = SIB base.
 * Index stored in hx_alu_sib_idx[] (declared in hir_regalloc_x64.h). */
static int *hx_alu_sib_flag;
static int *hx_alu_sib_scale;

/* x86-64 SysV ABI argument registers */
static int hx_arg_reg[6];
static int *hx_phi_insts;
static int *hx_phi_vals;

/* This module's tables, grown with the function's blocks and
 * instructions (hir_tab_add, hir.h): registered once, before any
 * block of the first function is made. */
static int hx_tables_done;
static void hx_tables(void) {
    if (hx_tables_done) return;
    hx_tables_done = 1;
    hir_blk_table((char **)&hx_blk_off, (int)sizeof(int));
    hir_blk_table((char **)&hx_loop_head, (int)sizeof(int));
    hir_inst_table((char **)&hx_addi_folded_flag, (int)sizeof(int));
    hir_inst_table((char **)&hx_addi_folded_disp, (int)sizeof(int));
    hir_inst_table((char **)&hx_addi_folded, (int)sizeof(int));
    hir_inst_table((char **)&hx_sib_flag, (int)sizeof(int));
    hir_inst_table((char **)&hx_sib_scale, (int)sizeof(int));
    hir_inst_table((char **)&hx_rmw_flag, (int)sizeof(int));
    hir_inst_table((char **)&hx_rmw_disp, (int)sizeof(int));
    hir_inst_table((char **)&hx_rmw_imm, (int)sizeof(int));
    hir_inst_table((char **)&hx_alu_sib_flag, (int)sizeof(int));
    hir_inst_table((char **)&hx_alu_sib_scale, (int)sizeof(int));
    hir_inst_table((char **)&hx_phi_insts, (int)sizeof(int));
    hir_inst_table((char **)&hx_phi_vals, (int)sizeof(int));
}

/* --- CX/DX save/restore state ---
 *
 * RCX and RDX are allocatable but still used as scratch by some codegen
 * patterns.  When any value in the function is allocated to CX/DX, we
 * reserve a frame slot and emit save/restore around every scratch use.
 * This is conservative but correct. */
static int hx_cx_save_off;
static int hx_dx_save_off;
static int hx_has_cx_alloc;
static int hx_has_dx_alloc;

/* ============================================================================
 * Helpers
 * ============================================================================ */

/* Is this type 64-bit on x86-64? */
static int hx_is_wide(int ty) {
    /* "wide" = needs 8-byte memory access on x64.  Pointers, long long,
     * and double all fit.  Float (4 bytes) does not. */
    return ty_is_ptr(ty) || ty_is_llong(ty) || ty_is_double(ty);
}

static void hx_die(char *msg, int idx) {
    fdputs("cc-x64 --hir: ", 2);
    fdputs(msg, 2);
    if (idx >= 0) {
        fdputs(" at HIR inst ", 2);
        fdputuint(2, idx);
    }
    fdputs("\n", 2);
    exit(1);
}

/* --- CX/DX save/restore helpers ---
 * Called around scratch uses of RCX/RDX.  Emit save/restore whenever
 * ANY value in the function is allocated to that register.  This is
 * conservative but correct — the fine-grained per-instruction tracking
 * had gaps that caused self-hosting crashes. */

static void hx_save_cx(void) {
    if (hx_has_cx_alloc)
        x64_mov_mr64(X64_RBP, hx_cx_save_off, X64_RCX);
}
static void hx_restore_cx(void) {
    if (hx_has_cx_alloc)
        x64_mov_rm64(X64_RCX, X64_RBP, hx_cx_save_off);
}
static void hx_save_dx(void) {
    if (hx_has_dx_alloc)
        x64_mov_mr64(X64_RBP, hx_dx_save_off, X64_RDX);
}
static void hx_restore_dx(void) {
    if (hx_has_dx_alloc)
        x64_mov_rm64(X64_RDX, X64_RBP, hx_dx_save_off);
}

/* Safe restore: don't restore if this instruction's result lives
 * in that register (the result would be overwritten). */
static void hx_restore_cx_safe(int idx) {
    if (ra_reg[idx] != X64_RCX) hx_restore_cx();
}
static void hx_restore_dx_safe(int idx) {
    if (ra_reg[idx] != X64_RDX) hx_restore_dx();
}

/* Find global variable index by name.  Returns -1 if not found. */
static int hx_find_global(char *name) {
    int i;
    i = 0;
    while (i < cg_nglobals) {
        if (cg_strcmp(cg_glob_name[i], name) == 0) return i;
        i = i + 1;
    }
    return -1;
}

/* Compute the deepest x64 frame offset already occupied by lowered HIR
 * allocas.  This must include lowering-introduced temporaries, not just
 * parser-level locals_size, or regalloc spill slots can overlap them. */
static int hx_hir_frame_base(Node *fn) {
    int base;
    int i;
    int off;
    int has_alloca;

    /* Start with 0 and only reserve space if there are actual allocas
     * or parser-level locals that need stack slots. */
    has_alloca = 0;
    i = 0;
    while (i < h_ninst) {
        if (h_kind[i] == HI_ALLOCA) {
            has_alloca = 1;
            break;
        }
        i = i + 1;
    }

    if (!has_alloca) return 0;

    base = 16 + fn->locals_size * 2;
    i = 0;
    while (i < h_ninst) {
        if (h_kind[i] == HI_ALLOCA && h_val[i] < 0) {
            off = 0 - cg_x64_offset(h_val[i]);
            if (off > base) base = off;
        }
        i = i + 1;
    }
    return base;
}


/* ============================================================================
 * Value materialization -- load an HIR value into an x64 register
 * ============================================================================ */

static void hx_mat(int inst, int reg) {
    int k;
    int off;
    int gi;

    if (inst < 0) {
        x64_xor_rr(reg, reg);
        return;
    }

    /* Regalloc: if value is in a physical register, use it directly */
    if (ra_reg[inst] >= 0) {
        if (reg != ra_reg[inst])
            x64_mov_rr64(reg, ra_reg[inst]);
        return;
    }

    k = h_kind[inst];

    /* Rematerializable: ICONST */
    if (k == HI_ICONST) {
        if (h_val[inst] == 0) {
            x64_xor_rr(reg, reg);
        } else if (hx_is_wide(h_ty[inst])) {
            /* HIR integer constants are 32-bit values; for wide x64 uses,
             * preserve signed semantics instead of zero-extending. */
            x64_mov_ri(reg, h_val[inst]);
            x64_movsxd(reg, reg);
        } else {
            x64_mov_ri(reg, h_val[inst]);
        }
        return;
    }

    /* Rematerializable: ALLOCA -- address of local variable */
    if (k == HI_ALLOCA) {
        x64_lea(reg, X64_RBP, cg_x64_offset(h_val[inst]));
        return;
    }

    /* Rematerializable: GETFP -- frame pointer value */
    if (k == HI_GETFP) {
        x64_mov_rr64(reg, X64_RBP);
        return;
    }

    /* GADDR, SADDR, FADDR -- address constants that need relocations.
     * These are NOT rematerialized in the slot-allocation sense (each
     * occurrence would add a relocation) but we handle them here for
     * the case where the value had its slot optimized away or for
     * direct use.  Normally they go through the spill slot. */
    if (k == HI_GADDR || k == HI_SADDR || k == HI_FADDR) {
        /* Into reg itself, and nothing else touched: these went through RAX
         * whatever was asked for, and an operand already there was lost --
         * 3u & ga[i] became (address of ga) & ga[i] (selfhost ISSUES-149). */
        gi = (k == HI_GADDR) ? hx_find_global(h_name[inst]) : -1;
        if (gi >= 0 || k == HI_SADDR) {
            cg_data_reloc(gi >= 0 ? DRELOC_GLOBAL : DRELOC_STRING, gi >= 0 ? gi : h_val[inst]);
        } else {
            /* a function, or an external: a call patch holds the address */
            cg_cpatch_name[cg_ncpatches] = h_name[inst];
            cg_cpatch_off[cg_ncpatches] = -(x64_off + 2 + 1);
            cg_ncpatches = cg_count(cg_ncpatches, CG_MAX_CALL_PATCHES, "calls");
        }
        x64_mov_ri64(reg, 0, 0);
        return;
    }

    /* Default: load from spill slot */
    off = ra_spill_off[inst];
    if (off != 0) {
        x64_mov_rm64(reg, X64_RBP, off);
    } else {
        /* No slot (unused value or error) -- zero */
        x64_xor_rr(reg, reg);
    }
}

/* Load an FP value (float or double) into an XMM register.
 *
 * Floating-point HIR values are never assigned to GPRs by regalloc
 * (see gc_writeback in hir_regalloc_x64.h) — they always live in 8-byte
 * spill slots.  This helper covers the spill-slot reload path plus a
 * couple of remat-style cases (HI_FCONST, fall-back zero).
 *
 * RAX is used as a scratch GPR for FCONST materialisation. */
static void hx_load_xmm(int inst, int xmm) {
    int off;
    int is_d;
    if (inst < 0) {
        x64_xor_rr64(X64_RAX, X64_RAX);
        x64_movq_xmm_r(xmm, X64_RAX);
        return;
    }
    is_d = ty_is_double(h_ty[inst]);
    if (h_kind[inst] == HI_FCONST ||
        (h_kind[inst] == HI_ICONST && !is_d)) {
        /* f64 FCONST not supported; lower never emits one.  An f32
         * literal is an HI_ICONST typed TY_FLOAT: a rematerialised
         * constant with no slot, which fell to the zero below, so
         * `float f = 1.5f; f * i` was 0 (DBT-20). */
        x64_mov_ri(X64_RAX, h_val[inst]);
        x64_movd_xmm_r(xmm, X64_RAX);
        return;
    }
    off = ra_spill_off[inst];
    if (off != 0) {
        if (is_d) x64_movsd_rm(xmm, X64_RBP, off);
        else      x64_movss_rm(xmm, X64_RBP, off);
        return;
    }
    /* No slot — zero (defensive). */
    x64_xor_rr64(X64_RAX, X64_RAX);
    if (is_d) x64_movq_xmm_r(xmm, X64_RAX);
    else      x64_movd_xmm_r(xmm, X64_RAX);
}

/* Store an XMM value to inst's spill slot.  Width is selected by the
 * inst's type (float → 4 bytes, double → 8 bytes). */
static void hx_store_xmm(int inst, int xmm) {
    int off;
    int is_d;
    if (inst < 0) return;
    off = ra_spill_off[inst];
    if (off == 0) return;
    is_d = ty_is_double(h_ty[inst]);
    if (is_d) x64_movsd_mr(X64_RBP, off, xmm);
    else      x64_movss_mr(X64_RBP, off, xmm);
}

/* Store a value to its destination (physical register or spill slot). */
static void hx_spill(int inst, int reg) {
    int off;
    if (inst < 0) return;

    /* Regalloc: if value has a physical register, move to it */
    if (ra_reg[inst] >= 0) {
        if (reg != ra_reg[inst])
            x64_mov_rr64(ra_reg[inst], reg);
        return;
    }

    /* Rematerializable: no store needed (regenerated on demand) */
    if (hi_is_remat(h_kind[inst]) &&
        h_kind[inst] != HI_GADDR &&
        h_kind[inst] != HI_SADDR &&
        h_kind[inst] != HI_FADDR) {
        return;
    }

    /* Store to spill slot */
    off = ra_spill_off[inst];
    if (off == 0) return;
    x64_mov_mr64(X64_RBP, off, reg);
}

/* ============================================================================
 * Block label management
 * ============================================================================ */

/* Record a forward jump to a block.  The rel32 at patch_off will be
 * resolved when the block's code offset is known. */
static void hx_jump_to_block(int blk) {
    /* Branch-straddle mitigation: pad BEFORE computing the backward rel (and
     * before the forward placeholder) so x64_off is final when the rel is
     * derived.  No-op unless S32_BRANCH32 is set. */
    x64_branch_pad(5);
    if (hx_blk_off[blk] >= 0) {
        /* Backward: block already emitted, compute displacement */
        x64_jmp_rel32(hx_blk_off[blk] - (x64_off + 5));
    } else {
        /* Forward: emit placeholder, record patch */
        x64_byte(0xE9);
        hx_bpatch_blk[hx_nbpatch] = blk;
        hx_bpatch_off[hx_nbpatch] = x64_off;
        hx_nbpatch = cg_count(hx_nbpatch, HX_MAX_BPATCH, "branches in a function");
        x64_dword(0);
    }
}

/* Emit conditional jump (cc) to a block. */
static void hx_jcc_to_block(int cc, int blk) {
    x64_branch_pad(6);
    if (hx_blk_off[blk] >= 0) {
        x64_jcc_rel32(cc, hx_blk_off[blk] - (x64_off + 6));
    } else {
        x64_byte(0x0F);
        x64_byte(cc);
        hx_bpatch_blk[hx_nbpatch] = blk;
        hx_bpatch_off[hx_nbpatch] = x64_off;
        hx_nbpatch = cg_count(hx_nbpatch, HX_MAX_BPATCH, "branches in a function");
        x64_dword(0);
    }
}

/* Define a block's code offset and resolve pending patches. */
static void hx_define_block(int blk) {
    int i;
    hx_blk_off[blk] = x64_off;
    cg_room(x64_off, X64_BUF_SIZE, "bytes of code");
    i = 0;
    while (i < hx_nbpatch) {
        if (hx_bpatch_blk[i] == blk) {
            x64_patch_rel32(hx_bpatch_off[i], x64_off);
            /* Remove by swapping with last */
            hx_nbpatch = hx_nbpatch - 1;
            hx_bpatch_blk[i] = hx_bpatch_blk[hx_nbpatch];
            hx_bpatch_off[i] = hx_bpatch_off[hx_nbpatch];
        } else {
            i = i + 1;
        }
    }
}

/* ============================================================================
 * PHI copy emission
 *
 * Before branching from from_blk to to_blk, resolve all PHI nodes in
 * to_blk.  Since all values are spilled, we use a push/pop strategy
 * to avoid clobbering issues with swaps.
 * ============================================================================ */

static void hx_phi_copies(int from_blk, int to_blk) {
    int i;
    int n;
    int v;

    /* Collect PHI nodes and their source values for this edge */
    n = 0;
    i = ssa_phi_head[to_blk];
    while (i >= 0) {
        /* Not a dead one: its interval is empty, so the register it has may
         * be another's, a phi of this same block's for one, and the copy
         * would be over it (selfhost ISSUES-149). */
        if (h_kind[i] == HI_PHI && ra_iend[i] > ra_pos[i]) {
            if (n >= hir_inst_cap) hx_die("too many PHI copies on edge", i);
            v = ssa_phi_find_arg(i, from_blk);
            hx_phi_insts[n] = i;
            hx_phi_vals[n] = v;
            n = n + 1;
        }
        i = ssa_phi_next[i];
    }
    if (n == 0) return;

    /* Phase 1: push all source values (left to right) */
    i = 0;
    while (i < n) {
        hx_mat(hx_phi_vals[i], X64_RAX);
        x64_push(X64_RAX);
        i = i + 1;
    }

    /* Phase 2: pop to destinations (right to left, LIFO) */
    i = n - 1;
    while (i >= 0) {
        x64_pop(X64_RAX);
        hx_spill(hx_phi_insts[i], X64_RAX);
        i = i - 1;
    }
}

/* Does the edge from_blk -> to_blk carry any PHI copies?  A PHI in to_blk
 * produces a copy on every incoming edge, so the presence of any PHI node in
 * to_blk means this edge is non-empty.  Used by the BRC fallthrough optimizer
 * to decide whether the not-taken edge can be branched to directly (without a
 * staged phi-copy block). */
static int hx_edge_has_phi(int from_blk, int to_blk) {
    int i;
    i = ssa_phi_head[to_blk];
    while (i >= 0) {
        if (h_kind[i] == HI_PHI && ra_iend[i] > ra_pos[i]) return 1;
        i = ssa_phi_next[i];
    }
    return 0;
}

/* ============================================================================
 * Register-aware helpers: hx_src / hx_dst / hx_maybe_spill
 *
 * These avoid the RAX detour when values are already in registers.
 * hx_src returns the register holding a value (no code if allocated).
 * hx_dst returns the register to write the result into.
 * hx_maybe_spill stores the result to its spill slot if needed.
 * ============================================================================ */

/* Return register containing value.  If allocated, returns the physical
 * register (no code emitted).  Otherwise materializes into scratch. */
static int hx_src(int inst, int scratch) {
    if (inst < 0) {
        x64_xor_rr(scratch, scratch);
        return scratch;
    }
    if (ra_reg[inst] >= 0) return ra_reg[inst];
    hx_mat(inst, scratch);
    return scratch;
}

/* Return destination register for a result.  If allocated, returns the
 * physical register.  Otherwise returns RAX (scratch). */
static int hx_dst(int inst) {
    if (ra_reg[inst] >= 0) return ra_reg[inst];
    return X64_RAX;
}

/* If inst is spilled (not in a register), store RAX to its spill slot. */
static void hx_maybe_spill(int inst) {
    int off;
    if (ra_reg[inst] >= 0) return;
    if (hi_is_remat(h_kind[inst]) &&
        h_kind[inst] != HI_GADDR &&
        h_kind[inst] != HI_SADDR &&
        h_kind[inst] != HI_FADDR) return;
    off = ra_spill_off[inst];
    if (off == 0) return;
    x64_mov_mr64(X64_RBP, off, X64_RAX);
}

/* Emit mov dr, sr (64-bit) only if registers differ. */
static void hx_mov_if_needed64(int dr, int sr) {
    if (dr != sr) x64_mov_rr64(dr, sr);
}

/* Emit mov dr, sr (32-bit) only if registers differ. */
static void hx_mov_if_needed(int dr, int sr) {
    if (dr != sr) x64_mov_rr(dr, sr);
}

/* ============================================================================
 * Typed memory access helpers
 * ============================================================================ */

/* Load from [addr_reg + 0] into dst_reg with appropriate width for ty. */
static void hx_load_typed(int dst, int addr, int ty) {
    if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_CHAR) {
        if (ty & TY_UNSIGNED)
            x64_movzx_rm8(dst, addr, 0);
        else
            x64_movsx_rm8(dst, addr, 0);
    } else if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_SHORT) {
        if (ty & TY_UNSIGNED)
            x64_movzx_rm16(dst, addr, 0);
        else
            x64_movsx_rm16(dst, addr, 0);
    } else if (hx_is_wide(ty)) {
        x64_mov_rm64(dst, addr, 0);
    } else {
        x64_mov_rm(dst, addr, 0);
    }
}

/* Store src_reg to [addr_reg + 0] with appropriate width for ty. */
static void hx_store_typed(int addr, int src, int ty) {
    if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_CHAR) {
        x64_mov_mr8(addr, 0, src);
    } else if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_SHORT) {
        x64_mov_mr16(addr, 0, src);
    } else if (hx_is_wide(ty)) {
        x64_mov_mr64(addr, 0, src);
    } else {
        x64_mov_mr(addr, 0, src);
    }
}

/* Load from [addr_reg + disp] into dst_reg with appropriate width for ty. */
static void hx_load_typed_off(int dst, int addr, int disp, int ty) {
    if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_CHAR) {
        if (ty & TY_UNSIGNED)
            x64_movzx_rm8(dst, addr, disp);
        else
            x64_movsx_rm8(dst, addr, disp);
    } else if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_SHORT) {
        if (ty & TY_UNSIGNED)
            x64_movzx_rm16(dst, addr, disp);
        else
            x64_movsx_rm16(dst, addr, disp);
    } else if (hx_is_wide(ty)) {
        x64_mov_rm64(dst, addr, disp);
    } else {
        x64_mov_rm(dst, addr, disp);
    }
}

/* Store src_reg to [addr_reg + disp] with appropriate width for ty. */
static void hx_store_typed_off(int addr, int disp, int src, int ty) {
    if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_CHAR) {
        x64_mov_mr8(addr, disp, src);
    } else if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_SHORT) {
        x64_mov_mr16(addr, disp, src);
    } else if (hx_is_wide(ty)) {
        x64_mov_mr64(addr, disp, src);
    } else {
        x64_mov_mr(addr, disp, src);
    }
}

/* Materialize an incoming PARAM value into dst_reg with the correct width.
 * SysV leaves the upper 32 bits of integer argument registers undefined,
 * so non-wide params must be canonicalized with 32-bit moves/loads. */
static void hx_param_to_reg(int dst_reg, int param_inst, int param_idx, int from_temp) {
    int ty;
    int wide;
    int src_off;

    ty = h_ty[param_inst];
    wide = hx_is_wide(ty);
    if (from_temp && param_idx < 6) src_off = hx_param_temp_base + param_idx * 8;
    else src_off = 16 + (param_idx - 6) * 8;

    if (param_idx < 6 && !from_temp) {
        if (wide) {
            if (dst_reg != hx_arg_reg[param_idx])
                x64_mov_rr64(dst_reg, hx_arg_reg[param_idx]);
        } else {
            if (dst_reg != hx_arg_reg[param_idx])
                x64_mov_rr(dst_reg, hx_arg_reg[param_idx]);
        }
    } else {
        if (wide) x64_mov_rm64(dst_reg, X64_RBP, src_off);
        else x64_mov_rm(dst_reg, X64_RBP, src_off);
    }
}

/* Store an incoming PARAM value to a spill slot with the correct width.
 * Non-wide params are canonicalized into RAX with a 32-bit move/load
 * before the full 64-bit spill store, so later 64-bit spill reloads are safe. */
static void hx_param_to_spill(int spill_off, int param_inst, int param_idx, int from_temp) {
    int ty;
    int wide;
    int src_off;

    ty = h_ty[param_inst];
    wide = hx_is_wide(ty);
    if (from_temp && param_idx < 6) src_off = hx_param_temp_base + param_idx * 8;
    else src_off = 16 + (param_idx - 6) * 8;

    if (param_idx < 6 && !from_temp) {
        if (wide) x64_mov_rr64(X64_RAX, hx_arg_reg[param_idx]);
        else x64_mov_rr(X64_RAX, hx_arg_reg[param_idx]);
    } else {
        if (wide) x64_mov_rm64(X64_RAX, X64_RBP, src_off);
        else x64_mov_rm(X64_RAX, X64_RBP, src_off);
    }
    x64_mov_mr64(X64_RBP, spill_off, X64_RAX);
}

/* ============================================================================
 * Tail call detection + inline epilogue
 *
 * Mirrors hcg_is_tailcall() / hcg_emit_epilogue_inline() in hir_codegen.h.
 * Without TCO, every `return foo(...)` consumes a host stack frame.  In
 * dbt-x64 this caused unbounded stack growth on chained dispatch paths
 * (translate_branch_common → translate_jalr → ...), eventually exhausting
 * even a 256 MB ulimit on the Forth/stage02 self-host workload.
 * ============================================================================ */

/* Returns 1 if `inst`'s value is statically derivable from the current
 * frame (i.e., is or contains an HI_ALLOCA address).  Such values become
 * dangling pointers across a tail call — passing them as an arg would let
 * the callee read/write our destroyed locals.  Stops the walk at HI_LOAD /
 * HI_CALL / HI_PHI, where the value is no longer statically known to be
 * frame-derived. */
static int hx_expr_points_to_frame(int inst, int depth) {
    int k;
    if (inst < 0) return 0;
    if (depth > 8) return 1;                  /* be conservative on giveup */
    k = h_kind[inst];
    if (k == HI_ALLOCA) return 1;
    if (k == HI_LOAD) return 0;               /* loaded value: unknown */
    if (k == HI_CALL || k == HI_CALLP) return 0;
    if (k == HI_PHI) return 0;
    if (hx_expr_points_to_frame(h_src1[inst], depth + 1)) return 1;
    if (hx_expr_points_to_frame(h_src2[inst], depth + 1)) return 1;
    return 0;
}

/* Returns 1 if the CALL at idx is immediately followed by RET(CALL_result)
 * in the same basic block, with no CALLHI and no stack-spilled args. */
static int hx_is_tailcall(int idx) {
    int blk;
    int end;
    int j;
    int jk;
    int nargs;
    int base;
    int ai;

    /* Conservative guards */
    if (hx_is_varargs) return 0;             /* varargs caller — leave alone */
    nargs = h_val[idx];
    if (nargs > 6) return 0;                  /* stack args — too complex to TCO */

    /* If any arg points into our local frame (e.g., `&local`, a local
     * array, `&local.field`), we cannot tail-call: tearing down our frame
     * before the jump leaves the callee dereferencing freed stack.
     * Concrete case observed: fprintf does
     *   return fmt_core(fmt, args, fmt_putc_file, &ctx);
     * where `args` is a local char*[8] and `&ctx` is a local pointer. */
    base = h_cbase[idx];
    ai = 0;
    while (ai < nargs) {
        if (hx_expr_points_to_frame(h_carg[base + ai], 0)) return 0;
        ai = ai + 1;
    }

    /* No tail call from a frameless function: there's nothing to undo,
     * and emitting an inline epilogue when hx_no_frame is set would emit
     * a pop %rbp that was never pushed.  A direct `jmp` works either
     * way; let the normal call+ret path handle frameless callers (it's
     * already optimal for them — RAX returns via the trailing ret). */
    /* Actually frameless is still fine for TCO: just emit jmp and skip
     * the epilogue.  But the no_frame fast path in the CALL emitter
     * doesn't push/save anything, so jmp directly preserves correctness. */

    blk = h_blk[idx];
    end = bb_end[blk];

    /* Scan forward for next non-NOP instruction */
    j = idx + 1;
    while (j < end && h_kind[j] == HI_NOP) j = j + 1;
    if (j >= end) return 0;
    jk = h_kind[j];

    /* CALLHI follows = 64-bit return needed; can't tail-call (caller
     * expects to read RDX too).  On x86-64 the full 64-bit return is in
     * RAX anyway, but the HIR layer still emits a CALLHI; keep the guard
     * for ABI parity with the SLOW-32 backend. */
    if (jk == HI_CALLHI) return 0;

    /* Must be RET whose value is exactly this CALL's result. */
    if (jk != HI_RET) return 0;
    if (h_src1[j] != idx) return 0;
    if (h_src2[j] >= 0) return 0;             /* 64-bit hi-word return */

    return 1;
}

/* Emit the in-line epilogue used by tail calls.  Same as the function's
 * normal epilogue but without the trailing RET — the caller's RET (or, for
 * a tail call, the callee's eventual RET) takes care of returning. */
static void hx_emit_epilogue_inline(void) {
    int i;

    if (hx_no_frame) return;                  /* nothing to restore */

    /* Restore callee-saved registers in the same order the epilogue uses. */
    i = 0;
    while (i < ra_ncsave) {
        x64_mov_rm64(ra_csave_reg[i], X64_RBP, ra_csave_off[i]);
        i = i + 1;
    }

    /* Tear down frame: rsp ← rbp; pop rbp. */
    x64_mov_rr64(X64_RSP, X64_RBP);
    x64_pop(X64_RBP);
}

/* ============================================================================
 * Instruction emission
 * ============================================================================ */

static void hx_emit_inst(int idx) {
    int k;
    int ty;
    int wide;
    int target;
    int fall;
    int nargs;
    int nreg;
    int nstack;
    int outgoing;
    int j;
    int arg_idx;

    k = h_kind[idx];
    ty = h_ty[idx];
    wide = hx_is_wide(ty);

    /* NOP, PHI -- no code emitted (PHIs handled at block edges) */
    if (k == HI_NOP || k == HI_PHI) return;

    /* Rematerializable instructions -- no code emitted at definition site;
     * they are regenerated on demand by hx_mat(). */
    if (k == HI_ICONST || k == HI_ALLOCA || k == HI_GETFP) return;

    /* GADDR, SADDR, FADDR -- emit the relocation and store to slot.
     * We need to do this once at definition and load from slot on use
     * to avoid duplicate relocations. */
    if (k == HI_GADDR || k == HI_SADDR || k == HI_FADDR) {
        hx_mat(idx, X64_RAX);
        hx_spill(idx, X64_RAX);
        return;
    }

    /* COPY: src1 → dst */
    if (k == HI_COPY) {
        {
        int sr;
        int dr;
        sr = hx_src(h_src1[idx], X64_RAX);
        dr = hx_dst(idx);
        hx_mov_if_needed64(dr, sr);
        hx_maybe_spill(idx);
        }
        return;
    }

    /* ADDI: src1 + immediate → dst
     * If BURG selected this as MEM or SADDR, it was folded — no code.
     * If codegen folded it into a load/store addressing mode, also no code.
     * Otherwise emit LEA or ADD. */
    if (k == HI_ADDI) {
        {
        int pat;
        int sel_nt;
        pat = bg_sel[idx];
        sel_nt = (pat >= 0) ? bg_pnt[pat] : -1;
        /* If result NT is MEM or SADDR, this ADDI is folded into a parent
         * load/store — no code emitted at definition site. */
        if (sel_nt == BG_MEM || sel_nt == BG_SADDR || sel_nt == BG_IMM) {
            /* Folded or constant-propagated: no code */
        } else if (hx_addi_folded[idx]) {
            /* Will be folded into load/store addressing mode: no code */
        } else {
            int sr;
            int dr;
            sr = hx_src(h_src1[idx], X64_RAX);
            dr = hx_dst(idx);
            hx_mov_if_needed64(dr, sr);
            if (h_val[idx] != 0) x64_add_ri64(dr, h_val[idx]);
            hx_maybe_spill(idx);
        }
        }
        return;
    }

    /* PARAM: already stored in prologue, nothing to do here */
    if (k == HI_PARAM) return;

    /* --- Binary ALU: dst = s1 OP s2 ---
     *
     * If src2 is ICONST, use immediate form (add dr, imm) to avoid a
     * register load.  MUL uses the three-operand imul dr, s1r, imm.
     *
     * Commutative ops (ADD, MUL, AND, OR, XOR): if dr==s2r, swap operands.
     * Non-commutative (SUB): if dr==s2r, save s2 to RDX first.
     * x64 ops are destructive (dst = dst OP src), so we mov s1→dr first. */

    if (k == HI_ADD || k == HI_SUB || k == HI_MUL ||
        k == HI_AND || k == HI_OR  || k == HI_XOR) {

        /* ALU+SIB: op dr, [base + index*scale]
         * Safe only if dr doesn't alias the SIB base or index, since
         * mov dr,s1r would clobber them.  If dr==s1r (coalesced), no
         * mov is needed and it's always safe. Otherwise check for alias. */
        if (hx_alu_sib_flag[idx]) {
            int adr;
            int as1r;
            int abr;
            int air;
            int alu_sib_ok;
            int memr;
            adr = hx_dst(idx);
            as1r = hx_src(h_src1[idx], X64_RAX);
            if (as1r == X64_RCX || as1r == X64_RDX) {
                if (adr != as1r) {
                    if (wide) hx_mov_if_needed64(adr, as1r);
                    else hx_mov_if_needed(adr, as1r);
                    as1r = adr;
                }
            }
            /* Materialize SIB base and index into scratch registers.
             * Must avoid clobbering allocated values:
             * - If index is in RCX, use RDX as scratch for base (and vice versa)
             * - Always save before using a register as scratch */
            {
            int idx_inst;
            int idx_in_cx;
            int base_scratch;
            int index_scratch;
            idx_inst = hx_alu_sib_idx[idx];
            idx_in_cx = (idx_inst >= 0 && ra_reg[idx_inst] == X64_RCX);
            /* Choose scratch for base that doesn't conflict with index */
            if (idx_in_cx) {
                base_scratch = X64_RDX;
                index_scratch = X64_RCX; /* index already there */
            } else {
                base_scratch = X64_RCX;
                index_scratch = X64_RDX;
            }
            if (base_scratch == X64_RCX) hx_save_cx(); else hx_save_dx();
            abr = hx_src(h_src2[idx], base_scratch);
            if (index_scratch == X64_RCX) hx_save_cx(); else hx_save_dx();
            air = hx_src(idx_inst, index_scratch);
            }
            alu_sib_ok = 1;
            if (wide) alu_sib_ok = 0;
            if (adr == X64_RCX || adr == X64_RDX) alu_sib_ok = 0;
            if (adr != as1r && (adr == abr || adr == air)) {
                alu_sib_ok = 0;
            }
            if (alu_sib_ok) {
                hx_mov_if_needed(adr, as1r);
                if (k == HI_ADD) x64_add_rm_sib(adr, abr, air, hx_alu_sib_scale[idx], 0);
                else if (k == HI_AND) x64_and_rm_sib(adr, abr, air, hx_alu_sib_scale[idx], 0);
                else if (k == HI_OR) x64_or_rm_sib(adr, abr, air, hx_alu_sib_scale[idx], 0);
                else x64_xor_rm_sib(adr, abr, air, hx_alu_sib_scale[idx], 0);
                hx_restore_dx_safe(idx);
                hx_restore_cx_safe(idx);
                hx_maybe_spill(idx);
                return;
            }
            /* Alias conflict: fall through to regular ALU path.
             * The NOPed LOAD won't emit; hx_src(s2) will materialize
             * from the SIB base register, and the ALU path handles
             * the rest. But src2 was rewritten to the SIB base, not
             * the load — we need to materialize the load manually. */
            /* Emit SIB load first (before any clobbering), then alu */
            memr = X64_RCX;
            if (adr == X64_RCX) memr = X64_RDX;
            if (wide) x64_mov_rm64_sib(memr, abr, air, hx_alu_sib_scale[idx], 0);
            else x64_mov_rm_sib(memr, abr, air, hx_alu_sib_scale[idx], 0);
            if (wide) hx_mov_if_needed64(adr, as1r);
            else hx_mov_if_needed(adr, as1r);
            if (k == HI_ADD) {
                if (wide) x64_add_rr64(adr, memr);
                else x64_add_rr(adr, memr);
            } else if (k == HI_AND) {
                if (wide) x64_and_rr64(adr, memr);
                else x64_and_rr(adr, memr);
            } else if (k == HI_OR) {
                if (wide) x64_or_rr64(adr, memr);
                else x64_or_rr(adr, memr);
            } else {
                if (wide) x64_xor_rr64(adr, memr);
                else x64_xor_rr(adr, memr);
            }
            hx_restore_dx_safe(idx);
            hx_restore_cx_safe(idx);
            hx_maybe_spill(idx);
            return;
        }

        {
        int s1r;
        int s2r;
        int dr;
        int commute;
        int tmp;
        int s2_inst;
        int imm_val;
        int use_imm;

        commute = (k != HI_SUB);
        s2_inst = h_src2[idx];

        /* BURG-driven immediate selection: if the selected pattern has
         * an IMM operand, use immediate form */
        use_imm = 0;
        {
        int pat;
        int lnt_p;
        int rnt_p;
        int reg_src;
        pat = bg_sel[idx];
        lnt_p = (pat >= 0) ? bg_plnt[pat] : -1;
        rnt_p = (pat >= 0) ? bg_prnt[pat] : -1;
        reg_src = -1;
        if (rnt_p == BG_IMM && !wide) {
            imm_val = h_val[s2_inst];
            reg_src = h_src1[idx];
            use_imm = 1;
        } else if (lnt_p == BG_IMM && commute && !wide) {
            imm_val = h_val[h_src1[idx]];
            reg_src = h_src2[idx];
            use_imm = 1;
        }
        }

        if (use_imm) {
            /* Immediate form: op dr, imm (reg_src has the register operand) */
            int reg_src;
            reg_src = (bg_prnt[bg_sel[idx]] == BG_IMM) ? h_src1[idx] : h_src2[idx];
            dr = hx_dst(idx);
            s1r = hx_src(reg_src, X64_RAX);
            if (k == HI_MUL) {
                x64_imul_rri(dr, s1r, imm_val);
            } else {
                hx_mov_if_needed(dr, s1r);
            }
            if (k == HI_ADD) x64_add_ri(dr, imm_val);
            else if (k == HI_SUB) x64_sub_ri(dr, imm_val);
            else if (k == HI_MUL) { }
            else if (k == HI_AND) x64_and_ri(dr, imm_val);
            else if (k == HI_OR)  x64_or_ri(dr, imm_val);
            else if (k == HI_XOR) x64_xor_ri(dr, imm_val);
        }
        /* Memory-operand form: op dr, [rbp+disp]
         * When src2 is a single-use LOAD(MEM) in the same block,
         * fold the load into the ALU instruction.  Not for MUL (no
         * memory-operand imul form we use), wide values, or narrow
         * loads that require sign/zero extension. */
        else if (!wide && k != HI_MUL &&
                 s2_inst >= 0 && h_kind[s2_inst] == HI_LOAD &&
                 bg_uses[s2_inst] == 1 &&
                 h_blk[s2_inst] == h_blk[idx] &&
                 !(!ty_is_ptr(h_ty[s2_inst]) &&
                   (((h_ty[s2_inst] & TY_BASE_MASK) == TY_CHAR) ||
                    ((h_ty[s2_inst] & TY_BASE_MASK) == TY_SHORT))) &&
                 bg_plnt[(bg_sel[s2_inst] >= 0) ? bg_sel[s2_inst] : 0] == BG_MEM &&
                 bg_sel[s2_inst] >= 0) {
            int foff;
            foff = bg_foff[h_src1[s2_inst]];
            dr = hx_dst(idx);
            s1r = hx_src(h_src1[idx], X64_RAX);
            hx_mov_if_needed(dr, s1r);
            if (k == HI_ADD) x64_add_rm(dr, X64_RBP, foff);
            else if (k == HI_SUB) x64_sub_rm(dr, X64_RBP, foff);
            else if (k == HI_AND) x64_and_rm(dr, X64_RBP, foff);
            else if (k == HI_OR)  x64_or_rm(dr, X64_RBP, foff);
            else if (k == HI_XOR) x64_xor_rm(dr, X64_RBP, foff);
        } else {
            /* Register form.
             * Choose scratch for s2 that doesn't conflict with s1's register.
             * If s1 is in RCX, use RDX as scratch (and vice versa). */
            {
            int s2_scratch;
            int saved_cx;
            int saved_dx;
            saved_cx = 0;
            saved_dx = 0;
            dr = hx_dst(idx);
            s1r = hx_src(h_src1[idx], X64_RAX);
            s2_scratch = X64_RCX;
            if (s1r == X64_RCX) s2_scratch = X64_RDX;
            if (s2_scratch == X64_RCX) { hx_save_cx(); saved_cx = 1; }
            else { hx_save_dx(); saved_dx = 1; }
            s2r = hx_src(h_src2[idx], s2_scratch);

            /* Handle dr==s2r conflict */
            if (dr == s2r && dr != s1r) {
                if (commute) { tmp = s1r; s1r = s2r; s2r = tmp; }
                else {
                    /* Non-commutative (HI_SUB): need a temp to hold s2,
                     * then emit `mov dr, s1r; sub dr, tmp_r`.  Critical:
                     * tmp_r must NOT be s1r — moving s2 into s1's
                     * register would destroy s1 before the mov-to-dr
                     * uses it (silent miscompile, no crash).
                     *
                     * The natural choice is the OPPOSITE of s2_scratch
                     * (RCX↔RDX), but s2_scratch was already chosen to
                     * avoid s1r when s1r was RCX, leaving the opposite
                     * (RCX) as the conflict.  Symmetric for s1r=RDX.
                     * Fall back to RAX in either case — the regalloc
                     * never assigns RAX as a value-holding slot, so
                     * clobbering it is always safe and no save is
                     * needed.
                     *
                     * Found via diff-test d08_struct_passing: signed
                     * char RMW `p->sb = (char)(p->sb - 1)` lowered to
                     * SUB(load_sb_in_RCX, const_1).  dr was RDX, s2_
                     * scratch RCX, original tmp_r was RCX = s1r → s1
                     * silently overwritten with `1`, computing 1-1=0
                     * instead of sb-1. */
                    int tmp_r;
                    tmp_r = (s2_scratch == X64_RCX) ? X64_RDX : X64_RCX;
                    if (tmp_r == s1r) tmp_r = X64_RAX;
                    if (tmp_r == X64_RCX && !saved_cx) { hx_save_cx(); saved_cx = 1; }
                    if (tmp_r == X64_RDX && !saved_dx) { hx_save_dx(); saved_dx = 1; }
                    x64_mov_rr64(tmp_r, s2r); s2r = tmp_r;
                }
            }
            if (wide) hx_mov_if_needed64(dr, s1r); else hx_mov_if_needed(dr, s1r);

            if (k == HI_ADD) { if (wide) x64_add_rr64(dr, s2r); else x64_add_rr(dr, s2r); }
            else if (k == HI_SUB) { if (wide) x64_sub_rr64(dr, s2r); else x64_sub_rr(dr, s2r); }
            else if (k == HI_MUL) { if (wide) x64_imul_rr64(dr, s2r); else x64_imul_rr(dr, s2r); }
            else if (k == HI_AND) { if (wide) x64_and_rr64(dr, s2r); else x64_and_rr(dr, s2r); }
            else if (k == HI_OR)  { if (wide) x64_or_rr64(dr, s2r); else x64_or_rr(dr, s2r); }
            else if (k == HI_XOR) { if (wide) x64_xor_rr64(dr, s2r); else x64_xor_rr(dr, s2r); }
            if (saved_dx) hx_restore_dx_safe(idx);
            if (saved_cx) hx_restore_cx_safe(idx);
            }
        }

        hx_maybe_spill(idx);
        }
        return;
    }

    /* DIV/REM: fixed registers (RAX dividend, RDX extension, result in RAX/RDX).
     * Clobber tracking ensures no live value occupies RCX/RDX at this point. */
    if (k == HI_DIV || k == HI_REM) {
        {
        int div_result_reg;
        int div_dr;
        hx_mat(h_src1[idx], X64_RAX);
        hx_mat(h_src2[idx], X64_RCX);
        if (wide) {
            if (ty & TY_UNSIGNED) { x64_xor_rr(X64_RDX, X64_RDX); x64_div64(X64_RCX); }
            else { x64_cqo(); x64_idiv64(X64_RCX); }
        } else {
            if (ty & TY_UNSIGNED) { x64_zero(X64_RDX); x64_div(X64_RCX); }
            else { x64_cdq(); x64_idiv(X64_RCX); }
        }
        div_result_reg = (k == HI_DIV) ? X64_RAX : X64_RDX;
        div_dr = hx_dst(idx);
        if (div_dr != div_result_reg) {
            if (wide) x64_mov_rr64(div_dr, div_result_reg);
            else x64_mov_rr(div_dr, div_result_reg);
        }
        hx_maybe_spill(idx);
        }
        return;
    }

    /* --- Shifts: immediate count uses shl/shr/sar dr, imm;
     *             variable count requires CL --- */

    if (k == HI_SLL || k == HI_SRA || k == HI_SRL) {
        int s1r;
        int dr;
        int s2_inst;

        dr = hx_dst(idx);
        s1r = hx_src(h_src1[idx], X64_RAX);
        s2_inst = h_src2[idx];

        if (s2_inst >= 0 && h_kind[s2_inst] == HI_ICONST) {
            /* Shift by immediate constant */
            int cnt;
            cnt = h_val[s2_inst];
            if (wide) hx_mov_if_needed64(dr, s1r); else hx_mov_if_needed(dr, s1r);
            if (k == HI_SLL) x64_shl_ri(dr, cnt);
            else if (k == HI_SRA) x64_sar_ri(dr, cnt);
            else x64_shr_ri(dr, cnt);
        } else {
            /* Variable shift: count in CL.
             * s1 might be in RCX (its last use is here, so clobber
             * tracking doesn't prevent it).  Handle by moving s1 to
             * dr first, then loading count to CL. */
            int s2r;
            s2r = hx_src(s2_inst, X64_RCX);
            if (s1r == X64_RCX && s2r != X64_RCX) {
                /* s1 is in RCX — save to dr before loading count */
                if (dr != X64_RCX) {
                    if (wide) hx_mov_if_needed64(dr, s1r);
                    else hx_mov_if_needed(dr, s1r);
                    x64_mov_rr(X64_RCX, s2r);
                } else {
                    /* dr is RAX (spilled) — use RAX as temp */
                    x64_mov_rr(X64_RAX, X64_RCX);
                    x64_mov_rr(X64_RCX, s2r);
                    dr = X64_RAX;
                }
            } else {
                if (s2r != X64_RCX) x64_mov_rr(X64_RCX, s2r);
                if (wide) hx_mov_if_needed64(dr, s1r);
                else hx_mov_if_needed(dr, s1r);
            }
            if (k == HI_SLL) { if (wide) x64_shl_cl64(dr); else x64_shl_cl(dr); }
            else if (k == HI_SRA) { if (wide) x64_sar_cl64(dr); else x64_sar_cl(dr); }
            else { if (wide) x64_shr_cl64(dr); else x64_shr_cl(dr); }
        }
        hx_maybe_spill(idx);
        return;
    }

    /* --- Unary ops: dr = OP(s1) --- */

    if (k == HI_NEG) {
        int sr;
        int dr;
        sr = hx_src(h_src1[idx], X64_RAX);
        dr = hx_dst(idx);
        if (wide) { hx_mov_if_needed64(dr, sr); x64_neg64(dr); }
        else { hx_mov_if_needed(dr, sr); x64_neg(dr); }
        hx_maybe_spill(idx);
        return;
    }

    if (k == HI_NOT) {
        /* Logical NOT: result = (src == 0) ? 1 : 0.
         * Always compute into RAX (SETcc writes AL), then move to dr. */
        int sr;
        int dr;
        sr = hx_src(h_src1[idx], X64_RAX);
        if (hx_is_wide(h_ty[h_src1[idx]])) x64_test_rr64(sr, sr);
        else x64_test_rr(sr, sr);
        x64_sete(X64_RAX);
        x64_movzx_rr8(X64_RAX, X64_RAX);
        dr = hx_dst(idx);
        hx_mov_if_needed(dr, X64_RAX);
        hx_maybe_spill(idx);
        return;
    }

    if (k == HI_BNOT) {
        int sr;
        int dr;
        sr = hx_src(h_src1[idx], X64_RAX);
        dr = hx_dst(idx);
        if (wide) { hx_mov_if_needed64(dr, sr); x64_not64(dr); }
        else { hx_mov_if_needed(dr, sr); x64_not(dr); }
        hx_maybe_spill(idx);
        return;
    }

    /* --- Comparisons: CMP s1, s2 then SETcc → RAX → dr --- */

    if (k >= HI_SEQ && k <= HI_SGEU) {
        int cmp_wide;
        int s1r;
        int s2r;
        int dr;
        int pat;
        int rnt_p;
        int ca;
        int cb;
        ca = h_src1[idx];
        cb = h_src2[idx];
        cmp_wide = hx_is_wide(h_ty[ca]) || hx_is_wide(h_ty[cb]);
        pat = bg_sel[idx];
        rnt_p = (pat >= 0) ? bg_prnt[pat] : -1;

        /* Comparison with zero → TEST */
        if (cb >= 0 && h_kind[cb] == HI_ICONST && h_val[cb] == 0 &&
            (k == HI_SEQ || k == HI_SNE)) {
            s1r = hx_src(ca, X64_RAX);
            if (cmp_wide) x64_test_rr64(s1r, s1r);
            else x64_test_rr(s1r, s1r);
        }
        /* Comparison with immediate → CMP r, imm */
        else if (rnt_p == BG_IMM && !cmp_wide) {
            s1r = hx_src(ca, X64_RAX);
            x64_cmp_ri(s1r, h_val[cb]);
        } else {
            {
            int cmp_scratch;
            s1r = hx_src(ca, X64_RAX);
            cmp_scratch = X64_RCX;
            if (s1r == X64_RCX) cmp_scratch = X64_RDX;
            if (cmp_scratch == X64_RCX) hx_save_cx(); else hx_save_dx();
            s2r = hx_src(cb, cmp_scratch);
            if (cmp_wide) x64_cmp_rr64(s1r, s2r);
            else x64_cmp_rr(s1r, s2r);
            if (cmp_scratch == X64_RCX) hx_restore_cx(); else hx_restore_dx();
            }
        }

        if (k == HI_SEQ) x64_sete(X64_RAX);
        else if (k == HI_SNE) x64_setne(X64_RAX);
        else if (k == HI_SLT) x64_setl(X64_RAX);
        else if (k == HI_SGT) x64_setg(X64_RAX);
        else if (k == HI_SLE) x64_setle(X64_RAX);
        else if (k == HI_SGE) x64_setge(X64_RAX);
        else if (k == HI_SLTU) x64_setb(X64_RAX);
        else if (k == HI_SGTU) x64_seta(X64_RAX);
        else if (k == HI_SLEU) x64_setbe(X64_RAX);
        else if (k == HI_SGEU) x64_setae(X64_RAX);

        /* Zero-extend the SETcc byte (AL) straight into the destination,
         * rather than movzx into RAX and then MOV to dst.  When the result
         * is spilled, hx_dst returns RAX so hx_maybe_spill still finds it
         * there. */
        dr = hx_dst(idx);
        x64_movzx_rr8(dr, X64_RAX);
        hx_maybe_spill(idx);
        return;
    }

    /* --- Memory ops --- */

    if (k == HI_LOAD) {
        int ar;
        int dr;
        int pat;
        int lnt;
        pat = bg_sel[idx];
        lnt = (pat >= 0) ? bg_plnt[pat] : -1;
        dr = hx_dst(idx);
        if (lnt == BG_MEM) {
            /* BURG: load from frame-relative [RBP + disp] */
            int foff;
            foff = bg_foff[h_src1[idx]];
            hx_load_typed_off(dr, X64_RBP, foff, ty);
        } else if (lnt == BG_SADDR) {
            /* BURG: load from symbol address [+ constant offset].
             * Use RAX for base address; even if dr==RAX, the load
             * instruction reads [RAX+off] then writes dr. */
            int base_inst;
            int soff;
            base_inst = bg_ssym[h_src1[idx]];
            soff = bg_soff[h_src1[idx]];
            if (base_inst < 0) hx_die("invalid folded SADDR in load", idx);
            hx_mat(base_inst, X64_RAX);
            hx_load_typed_off(dr, X64_RAX, soff, ty);
        } else {
            /* Fold ADDI displacement: if this load has a pre-folded ADDI,
             * src1 already points to the base and disp is saved. */
            if (hx_addi_folded_flag[idx]) {
                ar = hx_src(h_src1[idx], X64_RAX);
                hx_load_typed_off(dr, ar, hx_addi_folded_disp[idx], ty);
            } else if (hx_sib_flag[idx]) {
                /* SIB: src1=base, src2=index, scale in hx_sib_scale.
                 * Choose scratch for index that doesn't conflict with base. */
                int br;
                int ir;
                int sib_scratch;
                br = hx_src(h_src1[idx], X64_RAX);
                sib_scratch = X64_RCX;
                if (br == X64_RCX) sib_scratch = X64_RDX;
                if (sib_scratch == X64_RCX) hx_save_cx(); else hx_save_dx();
                ir = hx_src(h_src2[idx], sib_scratch);
                /* Load width is determined by ty.  Without these byte/short
                 * specializations the SIB path would emit a 32-bit `mov`
                 * for an int8_t/int16_t field, reading 3-4 garbage bytes
                 * past the field. */
                if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_CHAR) {
                    if (ty & TY_UNSIGNED)
                        x64_movzx_rm8_sib(dr, br, ir, hx_sib_scale[idx], 0);
                    else
                        x64_movsx_rm8_sib(dr, br, ir, hx_sib_scale[idx], 0);
                } else if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_SHORT) {
                    if (ty & TY_UNSIGNED)
                        x64_movzx_rm16_sib(dr, br, ir, hx_sib_scale[idx], 0);
                    else
                        x64_movsx_rm16_sib(dr, br, ir, hx_sib_scale[idx], 0);
                } else if (wide) {
                    x64_mov_rm64_sib(dr, br, ir, hx_sib_scale[idx], 0);
                } else {
                    x64_mov_rm_sib(dr, br, ir, hx_sib_scale[idx], 0);
                }
                if (sib_scratch == X64_RCX) hx_restore_cx_safe(idx);
                else hx_restore_dx_safe(idx);
            } else {
                ar = hx_src(h_src1[idx], X64_RAX);
                hx_load_typed(dr, ar, ty);
            }
        }
        hx_maybe_spill(idx);
        return;
    }

    if (k == HI_STORE) {
        int ar;
        int vr;
        int pat;
        int lnt;

        /* RMW: addl $imm, disp(%base) */
        if (hx_rmw_flag[idx]) {
            ar = hx_src(h_src1[idx], X64_RAX);
            x64_add_mi(ar, hx_rmw_disp[idx], hx_rmw_imm[idx]);
            return;
        }

        pat = bg_sel[idx];
        lnt = (pat >= 0) ? bg_plnt[pat] : -1;
        if (lnt == BG_MEM) {
            /* BURG: store to frame-relative [RBP + disp] */
            int foff;
            foff = bg_foff[h_src1[idx]];
            vr = hx_src(h_src2[idx], X64_RAX);
            hx_store_typed_off(X64_RBP, foff, vr, ty);
        } else if (lnt == BG_SADDR) {
            /* BURG: store to symbol address [+ constant offset].
             * Get value first; if it's in a register, use RAX for base.
             * If value is spilled (in RAX), use RCX for base with save/restore. */
            int base_inst;
            int soff;
            base_inst = bg_ssym[h_src1[idx]];
            soff = bg_soff[h_src1[idx]];
            if (base_inst < 0) hx_die("invalid folded SADDR in store", idx);
            vr = hx_src(h_src2[idx], X64_RAX);
            if (vr == X64_RAX) {
                /* Value was spilled/remat'd into RAX. GADDR mat always goes
                 * through RAX, so move value to RCX first, then mat base. */
                hx_save_cx();
                x64_mov_rr64(X64_RCX, X64_RAX);
                hx_mat(base_inst, X64_RAX);
                hx_store_typed_off(X64_RAX, soff, X64_RCX, ty);
                hx_restore_cx();
            } else {
                /* Value in register (not RAX). Mat base into RAX safely. */
                hx_mat(base_inst, X64_RAX);
                hx_store_typed_off(X64_RAX, soff, vr, ty);
            }
        } else {
            /* Fold ADDI displacement into store addressing mode */
            if (hx_addi_folded_flag[idx]) {
                {
                int st_scratch;
                ar = hx_src(h_src1[idx], X64_RAX);
                st_scratch = X64_RCX;
                if (ar == X64_RCX) st_scratch = X64_RDX;
                if (st_scratch == X64_RCX) hx_save_cx(); else hx_save_dx();
                vr = hx_src(h_src2[idx], st_scratch);
                hx_store_typed_off(ar, hx_addi_folded_disp[idx], vr, ty);
                if (st_scratch == X64_RCX) hx_restore_cx(); else hx_restore_dx();
                }
            } else if (hx_sib_flag[idx]) {
                /* SIB: src1=base, src2=value, index in hx_sib_index.
                 * Need 3 registers: base(RAX), value, index.
                 * Choose scratch for value/index to avoid conflicts. */
                int br;
                int ir;
                int val_scratch;
                int idx_scratch;
                br = hx_src(h_src1[idx], X64_RAX);
                if (br == X64_RCX || br == X64_RDX) {
                    x64_mov_rr64(X64_RAX, br);
                    br = X64_RAX;
                }
                val_scratch = X64_RDX;
                idx_scratch = X64_RCX;
                /* If the index is allocated to val_scratch (RDX),
                 * materializing the value into RDX would clobber the
                 * index — and hx_src(index, ...) below would then return
                 * RDX (per ra_reg[]) pointing at the value, not the index.
                 * Swap scratches so the index stays in its register. */
                if (hx_sib_index[idx] >= 0 &&
                    ra_reg[hx_sib_index[idx]] == X64_RDX) {
                    val_scratch = X64_RCX;
                    idx_scratch = X64_RDX;
                }
                if (val_scratch == X64_RCX) hx_save_cx(); else hx_save_dx();
                vr = hx_src(h_src2[idx], val_scratch);
                /* If value ended up in the index scratch reg, swap scratches */
                if (vr == idx_scratch) {
                    idx_scratch = val_scratch;
                    /* value is in RCX, so use RDX for index */
                }
                if (idx_scratch == X64_RCX) hx_save_cx(); else hx_save_dx();
                ir = hx_src(hx_sib_index[idx], idx_scratch);
                /* Store width is determined by ty.  Without these byte/short
                 * specializations the SIB path would emit a 32-bit `mov`
                 * for an int8_t/int16_t store, clobbering 3-4 bytes past
                 * the field. */
                if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_CHAR) {
                    x64_mov_mr8_sib(br, ir, hx_sib_scale[idx], 0, vr);
                } else if (!ty_is_ptr(ty) && (ty & TY_BASE_MASK) == TY_SHORT) {
                    x64_mov_mr16_sib(br, ir, hx_sib_scale[idx], 0, vr);
                } else if (wide) {
                    x64_mov_mr64_sib(br, ir, hx_sib_scale[idx], 0, vr);
                } else {
                    x64_mov_mr_sib(br, ir, hx_sib_scale[idx], 0, vr);
                }
                hx_restore_cx();
                hx_restore_dx();
            } else {
                {
                int st_scratch;
                ar = hx_src(h_src1[idx], X64_RAX);
                st_scratch = X64_RCX;
                if (ar == X64_RCX) st_scratch = X64_RDX;
                if (st_scratch == X64_RCX) hx_save_cx(); else hx_save_dx();
                vr = hx_src(h_src2[idx], st_scratch);
                hx_store_typed(ar, vr, ty);
                if (st_scratch == X64_RCX) hx_restore_cx(); else hx_restore_dx();
                }
            }
        }
        return;
    }

    /* --- Control flow --- */

    if (k == HI_BR) {
        int cur_blk;
        cur_blk = h_blk[idx];
        target = h_val[idx];
        hx_phi_copies(cur_blk, target);
        /* Elide jump if target is the next block in layout order */
        if (target != cur_blk + 1) {
            hx_jump_to_block(target);
        }
        return;
    }

    if (k == HI_BRC) {
        int cur_blk;
        int true_blk;
        int false_blk;
        int inv_cc;
        int cmp_idx;
        int false_patch;
        int direct_false;

        cur_blk = h_blk[idx];
        true_blk = h_src2[idx];    /* target if condition is TRUE */
        false_blk = h_val[idx];    /* target if condition is FALSE */

        /* Fallthrough optimization: when the TRUE block is the next block in
         * layout and the FALSE edge carries no phi copies, emit Jcc(inv)
         * straight to false_blk and fall through into the true-edge phi copies
         * and then into true_blk.  This drops the unconditional `jmp true_blk`
         * the staged layout would otherwise emit.  (Mirrors the a64 sibling's
         * direct_notaken path.) */
        direct_false = (true_blk == cur_blk + 1 &&
                        !hx_edge_has_phi(cur_blk, false_blk));

        cmp_idx = hx_brc_fuse[idx];
        if (cmp_idx >= 0) {
            /* Fused compare-and-branch: emit CMP/TEST + inverted Jcc */
            int ck;
            int s1r;
            int s2r;
            int cmp_wide;
            int ca;
            int cb;

            ck = hx_cmp_kind[cmp_idx];
            ca = h_src1[cmp_idx];
            cb = h_src2[cmp_idx];
            cmp_wide = hx_is_wide(h_ty[ca]) || hx_is_wide(h_ty[cb]);

            /* Check for comparison with zero → TEST */
            if (cb >= 0 && h_kind[cb] == HI_ICONST && h_val[cb] == 0 &&
                (ck == HI_SEQ || ck == HI_SNE)) {
                s1r = hx_src(ca, X64_RAX);
                if (cmp_wide) x64_test_rr64(s1r, s1r);
                else x64_test_rr(s1r, s1r);
            } else if (ca >= 0 && h_kind[ca] == HI_ICONST && h_val[ca] == 0 &&
                       (ck == HI_SEQ || ck == HI_SNE)) {
                s1r = hx_src(cb, X64_RAX);
                if (cmp_wide) x64_test_rr64(s1r, s1r);
                else x64_test_rr(s1r, s1r);
            }
            /* Check for comparison with immediate → CMP r, imm */
            else if (cb >= 0 && h_kind[cb] == HI_ICONST && !cmp_wide) {
                s1r = hx_src(ca, X64_RAX);
                x64_cmp_ri(s1r, h_val[cb]);
            } else {
                {
                int cmp_scratch;
                s1r = hx_src(ca, X64_RAX);
                cmp_scratch = X64_RCX;
                if (s1r == X64_RCX) cmp_scratch = X64_RDX;
                if (cmp_scratch == X64_RCX) hx_save_cx(); else hx_save_dx();
                s2r = hx_src(cb, cmp_scratch);
                if (cmp_wide) x64_cmp_rr64(s1r, s2r);
                else x64_cmp_rr(s1r, s2r);
                if (cmp_scratch == X64_RCX) hx_restore_cx(); else hx_restore_dx();
                }
            }

            /* Inverted condition: jump to false path when condition is FALSE */
            if (ck == HI_SEQ) inv_cc = X64_CC_NE;
            else if (ck == HI_SNE) inv_cc = X64_CC_E;
            else if (ck == HI_SLT) inv_cc = X64_CC_GE;
            else if (ck == HI_SGT) inv_cc = X64_CC_LE;
            else if (ck == HI_SLE) inv_cc = X64_CC_G;
            else if (ck == HI_SGE) inv_cc = X64_CC_L;
            else if (ck == HI_SLTU) inv_cc = X64_CC_AE;
            else if (ck == HI_SGTU) inv_cc = X64_CC_BE;
            else if (ck == HI_SLEU) inv_cc = X64_CC_A;
            else inv_cc = X64_CC_B;  /* SGEU → JB */
        } else {
            /* Unfused: TEST condition + JE */
            int cr;
            cr = hx_src(h_src1[idx], X64_RAX);
            if (hx_is_wide(h_ty[h_src1[idx]])) x64_test_rr64(cr, cr);
            else x64_test_rr(cr, cr);
            inv_cc = X64_CC_E;
        }

        if (direct_false) {
            /* Jcc(inv) -> false_blk directly; the false edge has no phi (gated
             * above), so no false-path staging is needed.  Fall through into
             * the true-edge phi copies and then into true_blk (= next block). */
            hx_jcc_to_block(inv_cc, false_blk);
            hx_phi_copies(cur_blk, true_blk);
            return;
        }

        /* Jump to false path when condition is FALSE */
        false_patch = x64_jcc_placeholder(inv_cc);

        /* True path: phi copies + jump to true_blk */
        hx_phi_copies(cur_blk, true_blk);
        hx_jump_to_block(true_blk);

        /* False path */
        x64_patch_rel32(false_patch, x64_off);
        hx_phi_copies(cur_blk, false_blk);
        if (false_blk != cur_blk + 1) {
            hx_jump_to_block(false_blk);
        }
        return;
    }

    /* Jump-table dispatch (issue #32).  src1 = index, already normalised to
     * [0,span) and bounds-checked by the preceding BRC, so the table lookup
     * always lands on a valid entry.  No phi copies: the lowering routes every
     * JMPTAB edge to a single-predecessor block.
     *
     * We emit a PC-relative jump table inline right after the indirect jump
     * (the jmp is unconditional, so control never falls into the table data).
     * Each 4-byte entry holds (target_block_off - table_base_off); combined
     * with the RIP-relative table address this gives a position-independent
     * dispatch needing no relocations.  RCX/RDX/RAX are reserved scratch
     * (never allocated post the scratch-reservation fix), so we use them
     * freely.  Entries are patched after block layout (hx_blk_off final). */
    if (k == HI_JMPTAB) {
        int jt_base;
        int span;
        int t;
        int idx_r;
        int lea_disp_off;
        int table_off;

        jt_base = hjt_base[idx];
        span = hjt_span[idx];

        /* index -> ECX (32-bit move zero-extends, so the full RCX index used
         * by the SIB below has clean upper bits even for an in-register src). */
        idx_r = hx_src(h_src1[idx], X64_RCX);
        x64_mov_rr(X64_RCX, idx_r);

        /* lea rdx, [rip+disp]   (disp patched to the table below) */
        x64_byte(0x48); x64_byte(0x8D); x64_byte(0x15);
        lea_disp_off = x64_off;
        x64_dword(0);
        /* movslq rax, [rdx + rcx*4]   (rax = signed 32-bit table entry) */
        x64_byte(0x48); x64_byte(0x63); x64_byte(0x04); x64_byte(0x8A);
        /* add rax, rdx   (rax = table_base + entry = target address) */
        x64_byte(0x48); x64_byte(0x01); x64_byte(0xD0);
        /* jmp *rax */
        x64_byte(0xFF); x64_byte(0xE0);

        /* Table base is here; fix the lea's RIP-relative displacement. */
        table_off = x64_off;
        x64_patch_rel32(lea_disp_off, table_off);

        /* Emit span placeholder entries; record each for post-layout patching. */
        t = 0;
        while (t < span) {
            if (hx_njtent >= HX_MAX_JTENT) hx_die("too many jump-table entries", idx);
            hx_jtent_off[hx_njtent] = x64_off;
            hx_jtent_blk[hx_njtent] = hjt_target[jt_base + t];
            hx_jtent_base[hx_njtent] = table_off;
            hx_njtent = hx_njtent + 1;
            x64_dword(0);
            t = t + 1;
        }
        return;
    }

    if (k == HI_RET) {
        if (h_src1[idx] >= 0) {
            hx_mat(h_src1[idx], X64_RAX);
        }
        if (hx_no_frame) {
            /* Frameless: emit ret directly, no epilogue needed */
            x64_ret();
        } else if (h_blk[idx] == bb_nblk - 1) {
            /* This RET terminates the last block in layout order; the epilogue
             * is emitted immediately after the block loop, so fall straight
             * into it instead of emitting `jmp epilogue` (return value is
             * already in RAX). */
        } else {
            /* Jump to epilog */
            x64_jmp_rel32(0);
            /* Record patch -- epilog offset not known yet */
            hx_bpatch_blk[hx_nbpatch] = -1;  /* special: epilog */
            hx_bpatch_off[hx_nbpatch] = x64_off - 4;
            hx_nbpatch = cg_count(hx_nbpatch, HX_MAX_BPATCH, "branches in a function");
        }
        return;
    }

    /* --- x86-64 inline-asm subset (tools/dbt) --- */

    if (k == HI_X64_RDTSC) {
        /* Inputs: src1 = address of `lo` (uint32 *), src2 = address of `hi`.
         * Effects: emit `lfence; rdtsc`, then store eax → [src1], edx → [src2].
         * Materialize the address operands into RBX and RDI before the
         * timestamp read so eax/edx aren't clobbered.  RBX is callee-saved
         * (must be preserved by the surrounding regalloc bookkeeping
         * already, since RDTSC is treated like a call); RDI is caller-saved
         * scratch.  Neither is the result of the rdtsc itself. */
        x64_lfence();
        x64_rdtsc();
        /* eax has lo, edx has hi.  Materialize address operands into
         * registers that aren't ax/dx, then store. */
        hx_mat(h_src1[idx], X64_RBX);
        x64_mov_mr(X64_RBX, 0, X64_RAX);   /* mov [rbx], eax  (32-bit) */
        hx_mat(h_src2[idx], X64_RBX);
        x64_mov_mr(X64_RBX, 0, X64_RDX);   /* mov [rbx], edx  (32-bit) */
        return;
    }

    if (k == HI_X64_DBT_TRAMPOLINE) {
        /* Trampoline that mirrors the inline asm in tools/dbt/dbt.c
         * execute_translated() for x86-64.  Args (in h_carg order):
         *     0: cpu          → rax  (then mov rbp, rax inside the asm)
         *     1: mem_base     → rcx  (then mov r14, rcx)
         *     2: block        → rdx  (call *rdx)
         *     3: compact_table→ rsi  (then mov r13, rsi)
         *
         * The asm saves all 6 callee-saved GPRs on the stack, sets up the
         * translated-block register convention (rbp=cpu, r14=mem_base,
         * r13=compact_table), calls *rdx, then restores. */
        nargs = h_val[idx];
        if (nargs != 4) p_error("x64 dbt trampoline expects 4 args");

        /* Push args in order, then pop into target regs.  The push/pop
         * dance avoids any aliasing if regalloc already placed an arg
         * value into one of the destination registers. */
        j = 0;
        while (j < nargs) {
            arg_idx = h_carg[h_cbase[idx] + j];
            hx_mat(arg_idx, X64_RAX);
            x64_push(X64_RAX);
            j = j + 1;
        }
        /* Load back: stack now has [cpu, mem_base, block, compact_table]
         * with compact_table at SP and cpu at SP+24. */
        x64_mov_rm64(X64_RSI, X64_RSP, 0);   /* compact_table → rsi */
        x64_mov_rm64(X64_RDX, X64_RSP, 8);   /* block         → rdx */
        x64_mov_rm64(X64_RCX, X64_RSP, 16);  /* mem_base      → rcx */
        x64_mov_rm64(X64_RAX, X64_RSP, 24);  /* cpu           → rax */
        x64_add_ri64(X64_RSP, 32);

        /* Trampoline proper: save callee-saves, set up translated-block
         * register convention, call *rdx, restore. */
        x64_push(X64_RBP);
        x64_push(X64_RBX);
        x64_push(X64_R12);
        x64_push(X64_R13);
        x64_push(X64_R14);
        x64_push(X64_R15);
        x64_mov_rr64(X64_RBP, X64_RAX);   /* rbp = cpu */
        x64_mov_rr64(X64_R14, X64_RCX);   /* r14 = mem_base */
        x64_mov_rr64(X64_R13, X64_RSI);   /* r13 = compact_table */
        x64_call_r(X64_RDX);
        x64_pop(X64_R15);
        x64_pop(X64_R14);
        x64_pop(X64_R13);
        x64_pop(X64_R12);
        x64_pop(X64_RBX);
        x64_pop(X64_RBP);
        return;
    }

    /* --- Function calls --- */

    /* Builtin: __syscall(nr, a0, a1, a2, a3, a4, a5) → inline syscall */
    if (k == HI_CALL && h_name[idx] && cg_strcmp(h_name[idx], "__syscall") == 0) {
        int sc_regs[7];
        int dr;
        sc_regs[0] = X64_RAX;  sc_regs[1] = X64_RDI;  sc_regs[2] = X64_RSI;
        sc_regs[3] = X64_RDX;  sc_regs[4] = X64_R10;  sc_regs[5] = X64_R8;
        sc_regs[6] = X64_R9;
        nargs = h_val[idx];
        /* Push all args to stack, then load into syscall registers */
        j = 0;
        while (j < nargs) {
            arg_idx = h_carg[h_cbase[idx] + j];
            hx_mat(arg_idx, X64_RAX);
            x64_push(X64_RAX);
            j = j + 1;
        }
        j = 0;
        while (j < nargs && j < 7) {
            x64_mov_rm64(sc_regs[j], X64_RSP, (nargs - 1 - j) * 8);
            j = j + 1;
        }
        if (nargs > 0) x64_add_ri64(X64_RSP, nargs * 8);
        x64_syscall();
        /* Result in RAX */
        dr = hx_dst(idx);
        if (dr != X64_RAX) x64_mov_rr64(dr, X64_RAX);
        hx_maybe_spill(idx);
        return;
    }

    if (k == HI_CALL || k == HI_CALLP) {
        int temp_bytes;
        int pad;
        int is_tail;
        int fast;
        nargs = h_val[idx];
        is_tail = hx_is_tailcall(idx);

        /* For indirect call, save callee address first.
         * Use hx_src to avoid clobbering allocatable registers. */
        if (k == HI_CALLP) {
            int callee_r;
            callee_r = hx_src(h_src1[idx], X64_RAX);
            x64_push(callee_r);  /* save callee */
        }

        nreg = nargs < 6 ? nargs : 6;
        nstack = nargs > 6 ? nargs - 6 : 0;
        fast = (nstack == 0);

        if (fast) {
            /* Fast path: ≤6 args (direct OR indirect call).  Marshal each
             * arg value into its ABI register.
             *
             * A fixed-direction pass is NOT safe in general: a source value
             * can itself live in an ABI arg register (this happens once
             * values whose last use is a call argument are allowed into
             * caller-saved registers), so writing one arg's target may
             * clobber another arg's source.  Emit the moves in dependency
             * order instead — a move is "ready" when its destination
             * register is not still needed as some other pending move's
             * source.  Any remaining strongly-connected (cyclic) moves are
             * register→register (immediate/spill sources are never blocked)
             * and are realized with a balanced push/pop permutation: all
             * sources are read (pushed) before any target is written
             * (popped), which needs no scratch register and leaves RSP
             * 16-byte aligned at the CALL.  The common no-conflict case —
             * including the emulator's threaded-dispatch `di->handler()`
             * indirect call — still emits exactly one MOV per arg. */
            int mc_tgt[6];
            int mc_src[6];   /* arg value's phys reg, or -1 if not in a reg */
            int mc_arg[6];
            int mc_done[6];
            int mc_left;
            int mc_prog;
            int ai;
            int bi;
            mc_left = nreg;
            ai = 0;
            while (ai < nreg) {
                mc_arg[ai] = h_carg[h_cbase[idx] + ai];
                mc_tgt[ai] = hx_arg_reg[ai];
                mc_src[ai] = (mc_arg[ai] >= 0) ? ra_reg[mc_arg[ai]] : -1;
                mc_done[ai] = 0;
                ai = ai + 1;
            }
            mc_prog = 1;
            while (mc_left > 0 && mc_prog) {
                mc_prog = 0;
                ai = 0;
                while (ai < nreg) {
                    if (!mc_done[ai]) {
                        int blocked;
                        blocked = 0;
                        bi = 0;
                        while (bi < nreg) {
                            if (bi != ai && !mc_done[bi] && mc_src[bi] >= 0 &&
                                mc_src[bi] == mc_tgt[ai]) {
                                blocked = 1;
                            }
                            bi = bi + 1;
                        }
                        if (!blocked) {
                            hx_mat(mc_arg[ai], mc_tgt[ai]);
                            mc_done[ai] = 1;
                            mc_left = mc_left - 1;
                            mc_prog = 1;
                        }
                    }
                    ai = ai + 1;
                }
            }
            if (mc_left > 0) {
                /* Break register cycles: push all pending register sources
                 * (reads), then pop into targets in mirror order (writes). */
                ai = 0;
                while (ai < nreg) {
                    if (!mc_done[ai] && mc_src[ai] >= 0) x64_push(mc_src[ai]);
                    ai = ai + 1;
                }
                ai = nreg - 1;
                while (ai >= 0) {
                    if (!mc_done[ai] && mc_src[ai] >= 0) {
                        x64_pop(mc_tgt[ai]);
                        mc_done[ai] = 1;
                        mc_left = mc_left - 1;
                    }
                    ai = ai - 1;
                }
                /* Any leftover moves now have non-register sources and are
                 * unblocked; emit them directly. */
                ai = 0;
                while (ai < nreg) {
                    if (!mc_done[ai]) {
                        hx_mat(mc_arg[ai], mc_tgt[ai]);
                        mc_done[ai] = 1;
                        mc_left = mc_left - 1;
                    }
                    ai = ai + 1;
                }
            }
            /* Alignment: in the function body RSP is 16-byte aligned.
             * Direct call: nothing pushed → RSP%16==0 at the CALL (correct).
             * Indirect call: the callee push made RSP%16==8, but we pop it
             * back before the CALL (see emission below), restoring %16==0. */
        } else {
            /* Slow path: >6 args or indirect call.
             * Push all args to stack, reload into arg registers. */
            temp_bytes = nargs * 8;
            if (k == HI_CALLP) temp_bytes = temp_bytes + 8;
            outgoing = nstack * 8;
            pad = (16 - ((temp_bytes + outgoing) & 15)) & 15;
            outgoing = outgoing + pad;

            j = 0;
            while (j < nargs) {
                arg_idx = h_carg[h_cbase[idx] + j];
                hx_mat(arg_idx, X64_RAX);
                x64_push(X64_RAX);
                j = j + 1;
            }

            j = 0;
            while (j < nreg) {
                x64_mov_rm64(hx_arg_reg[j], X64_RSP, (nargs - 1 - j) * 8);
                j = j + 1;
            }

            if (outgoing > 0) {
                x64_sub_ri64(X64_RSP, outgoing);
                j = 0;
                while (j < nstack) {
                    x64_mov_rm64(X64_RAX, X64_RSP,
                                 outgoing + (nstack - 1 - j) * 8);
                    x64_mov_mr64(X64_RSP, j * 8, X64_RAX);
                    j = j + 1;
                }
            }
        }

        /* --- Tail call: skip ret, jump straight to callee ---
         * Stack invariant at this point:
         *   Fast path: args already in arg regs, nothing pushed.
         *   Slow path (nstack==0): nargs*8 + pad bytes of temp data on
         *   stack (the args we just pushed and reloaded), plus 8 bytes
         *   above that for CALLP's saved callee.
         * For the tail jmp we must: (a) get the callee into a scratch
         * register if indirect, (b) pop the temp area, (c) restore
         * callee-saves + frame, (d) jmp.  No `add rsp, cleanup` after
         * because we never come back. */
        if (is_tail) {
            /* For CALLP, recover the callee address before we pop.  In the
             * fast path no args were pushed, so the callee sits at [RSP]. */
            if (k == HI_CALLP) {
                if (fast) x64_mov_rm64(X64_RAX, X64_RSP, 0);
                else x64_mov_rm64(X64_RAX, X64_RSP, outgoing + nargs * 8);
            }
            /* Drop temp area (mirrors normal cleanup but pre-jump).  In the
             * fast path only the indirect-call callee (8 bytes) is on the
             * stack; in the slow path it is the pushed args + outgoing + the
             * CALLP callee.  This matters for frameless tail calls, where the
             * inline epilogue does NOT reset RSP. */
            if (fast) {
                if (k == HI_CALLP) x64_add_ri64(X64_RSP, 8);
            } else if (nstack > 0 || k == HI_CALLP) {
                int cleanup;
                cleanup = nargs * 8 + outgoing;
                if (k == HI_CALLP) cleanup = cleanup + 8;
                if (cleanup > 0) x64_add_ri64(X64_RSP, cleanup);
            }
            /* Inline epilogue: restore callee-saves and tear down frame. */
            hx_emit_epilogue_inline();
            /* Jump in place of call. */
            if (k == HI_CALLP) {
                x64_jmp_r(X64_RAX);
            } else {
                /* Direct jmp rel32 — same R_X86_64_PC32 patch shape as
                 * the call below (both have a 4-byte displacement at off+1
                 * relative to off+5). */
                x64_byte(0xE9);
                cg_cpatch_name[cg_ncpatches] = h_name[idx];
                cg_cpatch_off[cg_ncpatches] = x64_off;
                cg_ncpatches = cg_count(cg_ncpatches, CG_MAX_CALL_PATCHES, "calls");
                x64_dword(0);
            }
            return;
        }

        /* Emit the call */
        if (k == HI_CALLP) {
            if (fast) {
                /* Fast path: callee is at [RSP] (only thing pushed).  Pop it
                 * into RAX — this both recovers the address and re-aligns RSP
                 * to 16 for the CALL.  No post-call cleanup needed. */
                x64_pop(X64_RAX);
                x64_call_r(X64_RAX);
            } else {
                /* Slow path: callee sits above the pushed args / outgoing. */
                x64_mov_rm64(X64_RAX, X64_RSP, outgoing + nargs * 8);
                x64_call_r(X64_RAX);
            }
        } else {
            /* Direct call */
            x64_byte(0xE8);
            cg_cpatch_name[cg_ncpatches] = h_name[idx];
            cg_cpatch_off[cg_ncpatches] = x64_off;
            cg_ncpatches = cg_count(cg_ncpatches, CG_MAX_CALL_PATCHES, "calls");
            x64_dword(0);
        }

        /* Clean up stack.  Fast path pushed nothing (direct) or already
         * popped the callee (indirect), so only the slow path cleans up. */
        if (!fast && (nstack > 0 || k == HI_CALLP)) {
            int cleanup;
            cleanup = nargs * 8 + outgoing;
            if (k == HI_CALLP) cleanup = cleanup + 8;
            if (cleanup > 0) x64_add_ri64(X64_RSP, cleanup);
        }

        /* Store return value */
        if (hi_has_value(k)) {
            hx_spill(idx, X64_RAX);
        }
        return;
    }

    /* CALLHI: high 32 bits of 64-bit return.  On x64, the full 64-bit
     * result is already stored in the CALL instruction's slot.  Load it
     * and shift right by 32 to extract the upper half (SLOW-32 hi word). */
    if (k == HI_CALLHI) {
        int dr;
        hx_mat(h_src1[idx], X64_RAX);  /* load full 64-bit CALL result */
        /* shr rax, 32 — REX.W C1 /5 ib */
        x64_byte(0x48); x64_byte(0xC1); x64_byte(0xE8); x64_byte(32);
        dr = hx_dst(idx);
        hx_mov_if_needed(dr, X64_RAX);
        hx_maybe_spill(idx);
        return;
    }

    /* --- Widening: 32→64 sign/zero extend --- */

    if (k == HI_SEXT32) {
        int sr;
        int dr;
        sr = hx_src(h_src1[idx], X64_RAX);
        dr = hx_dst(idx);
        x64_movsxd(dr, sr);
        hx_maybe_spill(idx);
        return;
    }

    if (k == HI_ZEXT32) {
        int sr;
        int dr;
        sr = hx_src(h_src1[idx], X64_RAX);
        dr = hx_dst(idx);
        /* mov r32d, r32d zero-extends to 64-bit */
        x64_mov_rr(dr, sr);
        hx_maybe_spill(idx);
        return;
    }

    /* --- Floating-point ops (SSE2 scalar) ---
     *
     * FP values always live in spill slots — codegen loads operands into
     * XMM0/XMM1 scratch, computes, stores XMM0 back to the dst spill slot.
     * Comparison results land in a GPR (boolean) via SETcc + SETNP-AND for
     * IEEE-754 ordered semantics. */
    if (k == HI_FADD || k == HI_FSUB || k == HI_FMUL || k == HI_FDIV) {
        int is_d;
        is_d = ty_is_double(h_ty[idx]);
        hx_load_xmm(h_src1[idx], X64_XMM0);
        hx_load_xmm(h_src2[idx], X64_XMM1);
        if (is_d) {
            if      (k == HI_FADD) x64_addsd(X64_XMM0, X64_XMM1);
            else if (k == HI_FSUB) x64_subsd(X64_XMM0, X64_XMM1);
            else if (k == HI_FMUL) x64_mulsd(X64_XMM0, X64_XMM1);
            else                   x64_divsd(X64_XMM0, X64_XMM1);
        } else {
            if      (k == HI_FADD) x64_addss(X64_XMM0, X64_XMM1);
            else if (k == HI_FSUB) x64_subss(X64_XMM0, X64_XMM1);
            else if (k == HI_FMUL) x64_mulss(X64_XMM0, X64_XMM1);
            else                   x64_divss(X64_XMM0, X64_XMM1);
        }
        hx_store_xmm(idx, X64_XMM0);
        return;
    }
    if (k == HI_FNEG) {
        /* Sign-flip via xor with 0x80000000 (f32) / 0x8000_0000_0000_0000 (f64).
         * Build the mask in RAX, ferry to XMM1, xorps/xorpd. */
        int is_d;
        is_d = ty_is_double(h_ty[idx]);
        hx_load_xmm(h_src1[idx], X64_XMM0);
        if (is_d) {
            x64_mov_ri64(X64_RAX, 0, 0x80000000);
            x64_movq_xmm_r(X64_XMM1, X64_RAX);
            x64_xorpd(X64_XMM0, X64_XMM1);
        } else {
            x64_mov_ri(X64_RAX, 0x80000000);
            x64_movd_xmm_r(X64_XMM1, X64_RAX);
            x64_xorps(X64_XMM0, X64_XMM1);
        }
        hx_store_xmm(idx, X64_XMM0);
        return;
    }
    if (k == HI_FSQRT) {
        int is_d;
        is_d = ty_is_double(h_ty[idx]);
        hx_load_xmm(h_src1[idx], X64_XMM0);
        if (is_d) x64_sqrtsd(X64_XMM0, X64_XMM0);
        else      x64_sqrtss(X64_XMM0, X64_XMM0);
        hx_store_xmm(idx, X64_XMM0);
        return;
    }
    if (k == HI_FEQ || k == HI_FLT || k == HI_FLE) {
        /* IEEE-754 ordered semantics: result is (cmp_cc) AND (not unordered).
         * UCOMI* sets ZF=PF=CF=1 on unordered, so SETNP gives !unordered. */
        int is_d;
        int dr;
        is_d = ty_is_double(h_ty[h_src1[idx]]);
        hx_load_xmm(h_src1[idx], X64_XMM0);
        hx_load_xmm(h_src2[idx], X64_XMM1);
        if (is_d) x64_ucomisd(X64_XMM0, X64_XMM1);
        else      x64_ucomiss(X64_XMM0, X64_XMM1);
        if (k == HI_FEQ)      x64_sete(X64_RAX);
        else if (k == HI_FLT) x64_setb(X64_RAX);
        else                  x64_setbe(X64_RAX);
        hx_save_dx();
        x64_setnp(X64_RDX);
        x64_and_rr(X64_RAX, X64_RDX);
        hx_restore_dx_safe(idx);
        x64_movzx_rr8(X64_RAX, X64_RAX);
        dr = hx_dst(idx);
        hx_mov_if_needed(dr, X64_RAX);
        hx_maybe_spill(idx);
        return;
    }
    if (k == HI_FCVT_ItoF) {
        /* int → float/double.  Source is in a GPR; the source's width
         * and signedness are in h_val (HL_CVT_64, HL_CVT_UNS).  SSE
         * converts signed integers only: an unsigned 32-bit source is
         * zero-extended and converted as 64 bits, and an unsigned
         * 64-bit source with its top bit set is halved -- the low bit
         * folded in so the rounding stays correct -- converted, and
         * doubled (DBT-20). */
        int sr;
        int dst_d;
        int src_64;
        int src_uns;
        int p_big;
        int p_done;
        sr = hx_src(h_src1[idx], X64_RAX);
        dst_d = ty_is_double(h_ty[idx]);
        src_64 = (h_val[idx] & 2) != 0;
        src_uns = (h_val[idx] & 1) != 0;
        if (src_uns && !src_64) {
            x64_mov_rr(X64_RAX, sr);          /* zero-extends */
            sr = X64_RAX;
            src_64 = 1;
        } else if (src_uns) {
            if (sr != X64_RAX) x64_mov_rr64(X64_RAX, sr);
            x64_test_rr64(X64_RAX, X64_RAX);
            p_big = x64_jcc_placeholder(X64_CC_S);
            if (dst_d) x64_cvtsi2sd_64(X64_XMM0, X64_RAX);
            else       x64_cvtsi2ss_64(X64_XMM0, X64_RAX);
            p_done = x64_jmp_placeholder();
            x64_patch_rel32(p_big, x64_off);
            hx_save_dx();
            x64_mov_rr64(X64_RDX, X64_RAX);
            x64_shr_ri64(X64_RDX, 1);
            x64_and_ri(X64_RAX, 1);
            x64_or_rr64(X64_RDX, X64_RAX);
            if (dst_d) {
                x64_cvtsi2sd_64(X64_XMM0, X64_RDX);
                x64_addsd(X64_XMM0, X64_XMM0);
            } else {
                x64_cvtsi2ss_64(X64_XMM0, X64_RDX);
                x64_addss(X64_XMM0, X64_XMM0);
            }
            hx_restore_dx();                  /* the result is an XMM */
            x64_patch_rel32(p_done, x64_off);
            hx_store_xmm(idx, X64_XMM0);
            return;
        }
        if (dst_d) {
            if (src_64) x64_cvtsi2sd_64(X64_XMM0, sr);
            else        x64_cvtsi2sd_32(X64_XMM0, sr);
        } else {
            if (src_64) x64_cvtsi2ss_64(X64_XMM0, sr);
            else        x64_cvtsi2ss_32(X64_XMM0, sr);
        }
        hx_store_xmm(idx, X64_XMM0);
        return;
    }
    if (k == HI_FCVT_FtoI) {
        /* float/double → int (truncating).  Source FP width from src,
         * dest GPR width and signedness from dst.  An unsigned 32-bit
         * result is the low half of a 64-bit conversion; an unsigned
         * 64-bit one at or above 2^63 is converted less 2^63, and the
         * top bit put back (DBT-20). */
        int dr;
        int src_d;
        int dst_64;
        int p_big;
        int p_done;
        src_d = ty_is_double(h_ty[h_src1[idx]]);
        dst_64 = hx_is_wide(h_ty[idx]);
        hx_load_xmm(h_src1[idx], X64_XMM0);
        dr = hx_dst(idx);
        if (h_ty[idx] & TY_UNSIGNED) {
            if (!dst_64) {
                if (src_d) x64_cvttsd2si_64(X64_RAX, X64_XMM0);
                else       x64_cvttss2si_64(X64_RAX, X64_XMM0);
                x64_mov_rr(dr, X64_RAX);      /* low half, zero-extended */
                hx_maybe_spill(idx);
                return;
            }
            if (src_d) {
                x64_mov_ri64(X64_RAX, 0, 0x43E00000);   /* 2^63 */
                x64_movq_xmm_r(X64_XMM1, X64_RAX);
                x64_ucomisd(X64_XMM0, X64_XMM1);
            } else {
                x64_mov_ri(X64_RAX, 0x5F000000);        /* 2^63 */
                x64_movd_xmm_r(X64_XMM1, X64_RAX);
                x64_ucomiss(X64_XMM0, X64_XMM1);
            }
            p_big = x64_jcc_placeholder(X64_CC_AE);
            if (src_d) x64_cvttsd2si_64(X64_RAX, X64_XMM0);
            else       x64_cvttss2si_64(X64_RAX, X64_XMM0);
            p_done = x64_jmp_placeholder();
            x64_patch_rel32(p_big, x64_off);
            if (src_d) {
                x64_subsd(X64_XMM0, X64_XMM1);
                x64_cvttsd2si_64(X64_RAX, X64_XMM0);
            } else {
                x64_subss(X64_XMM0, X64_XMM1);
                x64_cvttss2si_64(X64_RAX, X64_XMM0);
            }
            x64_btc_ri64(X64_RAX, 63);
            x64_patch_rel32(p_done, x64_off);
            if (dr != X64_RAX) x64_mov_rr64(dr, X64_RAX);
            hx_maybe_spill(idx);
            return;
        }
        if (src_d) {
            if (dst_64) x64_cvttsd2si_64(dr, X64_XMM0);
            else        x64_cvttsd2si_32(dr, X64_XMM0);
        } else {
            if (dst_64) x64_cvttss2si_64(dr, X64_XMM0);
            else        x64_cvttss2si_32(dr, X64_XMM0);
        }
        hx_maybe_spill(idx);
        return;
    }
    if (k == HI_FCVT_FtoD) {
        hx_load_xmm(h_src1[idx], X64_XMM0);
        x64_cvtss2sd(X64_XMM0, X64_XMM0);
        hx_store_xmm(idx, X64_XMM0);
        return;
    }
    if (k == HI_FCVT_DtoF) {
        hx_load_xmm(h_src1[idx], X64_XMM0);
        x64_cvtsd2ss(X64_XMM0, X64_XMM0);
        hx_store_xmm(idx, X64_XMM0);
        return;
    }
    if (k == HI_FCONST) {
        /* f64 FCONST (val + val_hi) is not emitted by the current lower
         * — only f32 constants would land here, and even those are rare
         * in practice (DBT sources don't use FP literals). */
        if (ty_is_double(h_ty[idx])) {
            hx_die("HI_FCONST f64 not supported", idx);
        }
        x64_mov_ri(X64_RAX, h_val[idx]);
        x64_movd_xmm_r(X64_XMM0, X64_RAX);
        hx_store_xmm(idx, X64_XMM0);
        return;
    }
    /* HI_FADDR is handled by the existing GADDR/SADDR/FADDR remat path
     * in hx_mat — it produces a GPR address, not an FP value. */

    /* --- Varargs (control-block va_list; see HX_VA_* layout) --- */

    if (k == HI_VA_START) {
        int dr;
        (void)h_val[idx];
        dr = hx_dst(idx);
        x64_lea(dr, X64_RBP, hx_va_save_off);
        hx_maybe_spill(idx);
        return;
    }

    if (k == HI_VA_ARG) {
        /* h_src1 = pointer to control block.  Mutates gp/fp/stack
         * fields in place; result in GPR or XMM depending on type. */
        int sr;
        int dr;
        int va_ty;
        int is_fp_arg;
        int left_off;
        int ptr_off;
        int patch_use_stack;
        int patch_after;

        hx_save_cx();
        hx_save_dx();
        sr = hx_src(h_src1[idx], X64_RAX);
        if (sr != X64_RAX) x64_mov_rr64(X64_RAX, sr);

        va_ty = ty;
        is_fp_arg = ty_is_fp(va_ty);
        /* a double comes from the GP slots too (see hx_va_named_gp) */
        left_off = HX_VA_GP_LEFT;
        ptr_off  = HX_VA_GP_PTR;

        /* RCX = left count */
        x64_mov_rm(X64_RCX, X64_RAX, left_off);
        x64_test_rr64(X64_RCX, X64_RCX);
        patch_use_stack = x64_jcc_placeholder(X64_CC_E);

        /* Register path */
        x64_mov_rm64(X64_RDX, X64_RAX, ptr_off);  /* slot addr */
        if (is_fp_arg) {
            if (ty_is_double(va_ty)) x64_movsd_rm(X64_XMM0, X64_RDX, 0);
            else                     x64_movss_rm(X64_XMM0, X64_RDX, 0);
        } else if (hx_is_wide(va_ty)) {
            x64_mov_rm64(X64_RDX, X64_RDX, 0);
        } else if (!ty_is_ptr(va_ty) && (va_ty & TY_BASE_MASK) == TY_CHAR) {
            if (va_ty & TY_UNSIGNED) x64_movzx_rm8(X64_RDX, X64_RDX, 0);
            else x64_movsx_rm8(X64_RDX, X64_RDX, 0);
        } else if (!ty_is_ptr(va_ty) && (va_ty & TY_BASE_MASK) == TY_SHORT) {
            if (va_ty & TY_UNSIGNED) x64_movzx_rm16(X64_RDX, X64_RDX, 0);
            else x64_movsx_rm16(X64_RDX, X64_RDX, 0);
        } else {
            x64_mov_rm(X64_RDX, X64_RDX, 0);
        }
        /* Advance ptr and decrement left — need a fresh load of ptr for
         * the non-FP path where RDX was overwritten by the value. */
        if (is_fp_arg) {
            x64_mov_rm64(X64_RCX, X64_RAX, ptr_off);
            x64_add_ri64(X64_RCX, 8);
            x64_mov_mr64(X64_RAX, ptr_off, X64_RCX);
        } else {
            /* RDX holds the value; reload ptr into RCX, advance, store. */
            x64_mov_rm64(X64_RCX, X64_RAX, ptr_off);
            x64_add_ri64(X64_RCX, 8);
            x64_mov_mr64(X64_RAX, ptr_off, X64_RCX);
        }
        x64_mov_rm(X64_RCX, X64_RAX, left_off);
        x64_sub_ri(X64_RCX, 1);
        x64_mov_mr(X64_RAX, left_off, X64_RCX);
        patch_after = x64_jmp_placeholder();

        /* Stack path */
        x64_patch_rel32(patch_use_stack, x64_off);
        x64_mov_rm64(X64_RCX, X64_RAX, HX_VA_STACK_PTR);
        if (is_fp_arg) {
            if (ty_is_double(va_ty)) x64_movsd_rm(X64_XMM0, X64_RCX, 0);
            else                     x64_movss_rm(X64_XMM0, X64_RCX, 0);
        } else if (hx_is_wide(va_ty)) {
            x64_mov_rm64(X64_RDX, X64_RCX, 0);
        } else if (!ty_is_ptr(va_ty) && (va_ty & TY_BASE_MASK) == TY_CHAR) {
            if (va_ty & TY_UNSIGNED) x64_movzx_rm8(X64_RDX, X64_RCX, 0);
            else x64_movsx_rm8(X64_RDX, X64_RCX, 0);
        } else if (!ty_is_ptr(va_ty) && (va_ty & TY_BASE_MASK) == TY_SHORT) {
            if (va_ty & TY_UNSIGNED) x64_movzx_rm16(X64_RDX, X64_RCX, 0);
            else x64_movsx_rm16(X64_RDX, X64_RCX, 0);
        } else {
            x64_mov_rm(X64_RDX, X64_RCX, 0);
        }
        x64_add_ri64(X64_RCX, 8);
        x64_mov_mr64(X64_RAX, HX_VA_STACK_PTR, X64_RCX);

        x64_patch_rel32(patch_after, x64_off);
        if (is_fp_arg) {
            hx_store_xmm(idx, X64_XMM0);
        } else {
            dr = hx_dst(idx);
            if (dr != X64_RDX) x64_mov_rr64(dr, X64_RDX);
            hx_maybe_spill(idx);
        }
        hx_restore_dx_safe(idx);
        hx_restore_cx_safe(idx);
        return;
    }

    if (k == HI_VA_NEXT) {
        /* Identity — control block mutated by HI_VA_ARG. */
        int sr;
        int dr;
        sr = hx_src(h_src1[idx], X64_RAX);
        dr = hx_dst(idx);
        if (dr != sr) x64_mov_rr64(dr, sr);
        hx_maybe_spill(idx);
        return;
    }
}

/* ============================================================================
 * Function generation
 * ============================================================================ */

/* May the load ld be read at `use' instead, folded into it?  Both in the
 * block's own body, and nothing between them that may write memory:
 * `t = a[i]; a[j] = 50; return t + x;` added 50. */
static int hx_load_may_sink(int ld, int use) {
    int b;
    int k;
    b = h_blk[use];
    if (h_blk[ld] != b || ld >= use || ld < bb_start[b] || use >= bb_end[b]) return 0;
    ld = ld + 1;
    while (ld < use) {
        k = h_kind[ld];
        if (k == HI_STORE || k == HI_CALL || k == HI_CALLP ||
            k == HI_VA_START || k == HI_VA_ARG || k == HI_VA_NEXT ||
            k == HI_X64_DBT_TRAMPOLINE) return 0;
        ld = ld + 1;
    }
    return 1;
}

static void hx_gen_func(Node *fn) {
    int b;
    int i;
    int k;
    int fs;
    int pidx;
    Node *pp;

    hx_arg_reg[0] = X64_RDI;
    hx_arg_reg[1] = X64_RSI;
    hx_arg_reg[2] = X64_RDX;
    hx_arg_reg[3] = X64_RCX;
    hx_arg_reg[4] = X64_R8;
    hx_arg_reg[5] = X64_R9;

    hx_is_varargs = fn->is_varargs;
    hx_fn_nparams = fn->nparams;
    hx_va_save_off = 0;
    hx_va_named_gp = 0;
    hx_va_named_fp = 0;
    hx_va_named_stack = 0;
    if (hx_is_varargs) {
        Node *vp;
        int v_ngrn;
        int v_nsrn;
        v_ngrn = 0;
        v_nsrn = 0;
        if (ty_is_struct(fn->ty)) v_ngrn = 1;  /* hidden sret in rdi */
        /* Every argument, a double too, travels in the GP sequence:
         * HI_CALL marshals each one into the next of rdi..r9 (as bits,
         * for a double), then the stack -- cc-x64's own convention, not
         * SysV's, and every caller of a cc-x64 variadic function is
         * cc-x64.  So the named ones are counted there, and HI_VA_ARG
         * takes a double from the GP slots as well.  Counted as SysV
         * (doubles in XMM), va_arg(double) read the XMM save area, which
         * no caller filled: it came out right when XMM0 happened to hold
         * the value, and the arguments after it shifted by one -- dbt-x64's
         * -Q probe line ("[%7.1fs] PC=%08X ...") printed garbage and then
         * faulted on a %s. */
        vp = fn->args;
        while (vp) {
            if (v_ngrn < HX_VA_NGP) v_ngrn = v_ngrn + 1;
            else hx_va_named_stack = hx_va_named_stack + 1;
            vp = vp->next;
        }
        hx_va_named_gp = v_ngrn;
        hx_va_named_fp = v_nsrn;
    }

    /* Align function entry to 16-byte boundary for better icache/branch
     * prediction behavior.  Pad with INT3 (0xCC). */
    while (x64_off & 15) {
        x64_byte(0xCC);
    }

    /* Record function in symbol table (after varargs check so we don't
     * leave a partial entry on fatal error) */
    cg_func_name[cg_nfuncs] = fn->name;
    cg_func_off[cg_nfuncs] = x64_off;
    cg_func_is_local[cg_nfuncs] = fn->is_static;
    cg_nfuncs = cg_count(cg_nfuncs, CG_MAX_FUNCS, "functions");

    /* --- Run HIR pipeline --- */
    licm_stat_hoisted = 0;
    /* every block table this compiler has, before the first block */
    al_tables(); ssa_tables(); ho_tables(); licm_tables(); bx_tables(); rx_tables(); hx_tables();
    hl_func(fn);
    hir_ssa_construct();
    hir_opt();
    hir_licm();

    /* --- BURG instruction selection --- */
    hir_burg();

    /* --- Fold single-use ADDIs into load/store addressing modes ---
     * Must happen BEFORE regalloc so the NOPed ADDIs don't consume registers.
     * Only fold ADDIs in the BURG fallback path (not already MEM/SADDR).
     * When folding, rewrite the LOAD/STORE's src1 to point to the ADDI's
     * base register and save the displacement.  This ensures liveness
     * analysis correctly tracks the base register, not the dead ADDI. */
    i = 0;
    while (i < h_ninst) {
        hx_addi_folded[i] = 0;
        hx_addi_folded_flag[i] = 0;
        hx_addi_folded_disp[i] = 0;
        i = i + 1;
    }
    i = 0;
    while (i < h_ninst) {
        k = h_kind[i];
        if (k == HI_LOAD || k == HI_STORE) {
            int addr_inst;
            int burg_lnt;
            int bp;
            addr_inst = h_src1[i];
            bp = bg_sel[i];
            burg_lnt = (bp >= 0) ? bg_plnt[bp] : -1;
            if (burg_lnt != BG_MEM && burg_lnt != BG_SADDR) {
                if (addr_inst >= 0 && h_kind[addr_inst] == HI_ADDI &&
                    bg_uses[addr_inst] == 1 && h_blk[addr_inst] == h_blk[i]) {
                    /* Save displacement and rewrite src1 to the ADDI's base.
                     * This ensures liveness tracks the base, not the dead ADDI. */
                    hx_addi_folded_flag[i] = 1;
                    hx_addi_folded_disp[i] = h_val[addr_inst];
                    h_src1[i] = h_src1[addr_inst];
                    hx_addi_folded[addr_inst] = 1;
                    h_kind[addr_inst] = HI_NOP;
                }
            }
        }
        i = i + 1;
    }

    /* --- Fold scaled-index addressing (SIB) into LOAD/STORE ---
     * Pattern: LOAD [ADD(base, SLL(index, 1..3))]
     *    or    STORE [ADD(base, SLL(index, 1..3))], value
     * For LOAD:  rewrite src1=base, src2=index (newly tracked for liveness).
     * For STORE: rewrite src1=base; index saved in hx_sib_index[].
     * The ADD and SLL are NOPed so they don't consume registers. */
    i = 0;
    while (i < h_ninst) {
        hx_sib_flag[i] = 0;
        hx_sib_scale[i] = 0;
        hx_sib_index[i] = -1;
        i = i + 1;
    }
    i = 0;
    while (i < h_ninst) {
        k = h_kind[i];
        if ((k == HI_LOAD || k == HI_STORE) &&
            !hx_addi_folded_flag[i]) {
            int addr;
            int burg_lnt;
            int bp;
            addr = h_src1[i];
            bp = bg_sel[i];
            burg_lnt = (bp >= 0) ? bg_plnt[bp] : -1;
            if (burg_lnt != BG_MEM && burg_lnt != BG_SADDR &&
                addr >= 0 && h_kind[addr] == HI_ADD &&
                hx_is_wide(h_ty[addr]) &&
                bg_uses[addr] == 1 && h_blk[addr] == h_blk[i]) {
                int lhs;
                int rhs;
                int base_i;
                int idx_i;
                int sll_i;
                int shift;
                lhs = h_src1[addr];
                rhs = h_src2[addr];
                base_i = -1; idx_i = -1; sll_i = -1; shift = -1;
                /* ADD(base, SLL(index, const)) */
                if (rhs >= 0 && h_kind[rhs] == HI_SLL &&
                    bg_uses[rhs] == 1 && h_blk[rhs] == h_blk[i]) {
                    int sc;
                    sc = h_src2[rhs];
                    if (sc >= 0 && h_kind[sc] == HI_ICONST &&
                        h_val[sc] >= 1 && h_val[sc] <= 3) {
                        base_i = lhs;
                        idx_i = h_src1[rhs];
                        sll_i = rhs;
                        shift = h_val[sc];
                    }
                }
                /* ADD(SLL(index, const), base) — commutative */
                if (base_i < 0 && lhs >= 0 && h_kind[lhs] == HI_SLL &&
                    bg_uses[lhs] == 1 && h_blk[lhs] == h_blk[i]) {
                    int sc;
                    sc = h_src2[lhs];
                    if (sc >= 0 && h_kind[sc] == HI_ICONST &&
                        h_val[sc] >= 1 && h_val[sc] <= 3) {
                        base_i = rhs;
                        idx_i = h_src1[lhs];
                        sll_i = lhs;
                        shift = h_val[sc];
                    }
                }
                if (base_i >= 0 && idx_i >= 0 && sll_i >= 0) {
                    hx_sib_flag[i] = 1;
                    hx_sib_scale[i] = shift;
                    /* Rewrite LOAD: src1=base, src2=index */
                    h_src1[i] = base_i;
                    if (k == HI_LOAD) {
                        h_src2[i] = idx_i;
                    } else {
                        /* STORE: src2 stays as the value to store.
                         * Index tracked via side array. */
                        hx_sib_index[i] = idx_i;
                    }
                    /* NOP the consumed ADD and SLL */
                    h_kind[addr] = HI_NOP;
                    h_kind[sll_i] = HI_NOP;
                }
            }
        }
        i = i + 1;
    }

    /* --- Fold ALU+SIB: ADD(reg, SIB_LOAD) → add reg, [base+idx*scale] ---
     * If a SIB-folded LOAD has exactly 1 use and that use is a commutative
     * ALU op (ADD/AND/OR/XOR), fuse the load into the ALU as a memory
     * source operand.  Rewrite: ALU.src1=reg operand, ALU.src2=SIB base,
     * index in hx_alu_sib_idx[].  NOP the LOAD. */
    i = 0;
    while (i < h_ninst) {
        hx_alu_sib_flag[i] = 0;
        hx_alu_sib_idx[i] = -1;
        i = i + 1;
    }
    i = 0;
    while (i < h_ninst) {
        k = h_kind[i];
        /* Only 32-bit commutative ALU ops */
        if ((k == HI_ADD || k == HI_AND || k == HI_OR || k == HI_XOR) &&
            !hx_is_wide(h_ty[i])) {
            int s1;
            int s2;
            int ld;
            int reg_src;
            s1 = h_src1[i];
            s2 = h_src2[i];
            ld = -1; reg_src = -1;
            /* Check src2 is a SIB load with 1 use.  Refuse to fuse narrow
             * (char/short) loads: the memory-operand ALU form emits a
             * 32-bit `add reg, [base+idx*scale]` which would read 32 bits
             * from a 1- or 2-byte-element array, picking up adjacent
             * elements as garbage high bits.  These have to go through a
             * separate movzx/movsx via the regular SIB load path. */
            if (s2 >= 0 && h_kind[s2] == HI_LOAD && hx_sib_flag[s2] &&
                bg_uses[s2] == 1 && h_blk[s2] == h_blk[i] &&
                !(!ty_is_ptr(h_ty[s2]) &&
                  (((h_ty[s2] & TY_BASE_MASK) == TY_CHAR) ||
                   ((h_ty[s2] & TY_BASE_MASK) == TY_SHORT)))) {
                ld = s2; reg_src = s1;
            }
            /* Commutative: also check src1 */
            if (ld < 0 && s1 >= 0 && h_kind[s1] == HI_LOAD && hx_sib_flag[s1] &&
                bg_uses[s1] == 1 && h_blk[s1] == h_blk[i] &&
                !(!ty_is_ptr(h_ty[s1]) &&
                  (((h_ty[s1] & TY_BASE_MASK) == TY_CHAR) ||
                   ((h_ty[s1] & TY_BASE_MASK) == TY_SHORT)))) {
                ld = s1; reg_src = s2;
            }
            if (ld >= 0 && !hx_load_may_sink(ld, i)) ld = -1;
            if (ld >= 0 && reg_src >= 0) {
                hx_alu_sib_flag[i] = 1;
                hx_alu_sib_scale[i] = hx_sib_scale[ld];
                hx_alu_sib_idx[i] = h_src2[ld];  /* LOAD.src2 = SIB index */
                /* Rewrite ALU: src1=reg operand, src2=SIB base (LOAD.src1) */
                h_src1[i] = reg_src;
                h_src2[i] = h_src1[ld];
                /* NOP the load */
                h_kind[ld] = HI_NOP;
            }
        }
        i = i + 1;
    }

    /* --- Fold read-modify-write: STORE addr, ADD(LOAD(addr), ICONST) ---
     * Emits addl $imm, disp(%base) for patterns like e->pc += 4.
     * NOPs the LOAD and ADD; rewrites STORE src2 to -1.
     *
     * Refuse to fold for char/short STOREs: x64_add_mi emits a 32-bit
     * `addl r/m32, imm` which would write 4 bytes to a 1- or 2-byte
     * location, silently clobbering adjacent struct fields.  The
     * unfolded path correctly emits a typed STORE through the
     * narrow-write helpers. */
    i = 0;
    while (i < h_ninst) {
        hx_rmw_flag[i] = 0;
        i = i + 1;
    }
    i = 0;
    while (i < h_ninst) {
        k = h_kind[i];
        if (k == HI_STORE && !hx_sib_flag[i] && !hx_is_wide(h_ty[i]) &&
            !(!ty_is_ptr(h_ty[i]) &&
              (((h_ty[i] & TY_BASE_MASK) == TY_CHAR) ||
               ((h_ty[i] & TY_BASE_MASK) == TY_SHORT)))) {
            int val;
            int st_addr;
            val = h_src2[i];
            if (val >= 0 && h_kind[val] == HI_ADD &&
                bg_uses[val] == 1 && h_blk[val] == h_blk[i]) {
                int add_lhs;
                int add_rhs;
                int ld_inst;
                int imm_inst;
                add_lhs = h_src1[val];
                add_rhs = h_src2[val];
                ld_inst = -1; imm_inst = -1;
                /* ADD(LOAD, ICONST) */
                if (add_lhs >= 0 && h_kind[add_lhs] == HI_LOAD &&
                    add_rhs >= 0 && h_kind[add_rhs] == HI_ICONST &&
                    bg_uses[add_lhs] == 1) {
                    ld_inst = add_lhs; imm_inst = add_rhs;
                }
                /* ADD(ICONST, LOAD) */
                if (ld_inst < 0 && add_rhs >= 0 && h_kind[add_rhs] == HI_LOAD &&
                    add_lhs >= 0 && h_kind[add_lhs] == HI_ICONST &&
                    bg_uses[add_rhs] == 1) {
                    ld_inst = add_rhs; imm_inst = add_lhs;
                }
                /* the load too is 32 bits, and nothing wrote in between */
                if (ld_inst >= 0 &&
                    (hx_is_wide(h_ty[ld_inst]) ||
                     (!ty_is_ptr(h_ty[ld_inst]) &&
                      (((h_ty[ld_inst] & TY_BASE_MASK) == TY_CHAR) ||
                       ((h_ty[ld_inst] & TY_BASE_MASK) == TY_SHORT))) ||
                     !hx_load_may_sink(ld_inst, i))) ld_inst = -1;
                if (ld_inst >= 0 && imm_inst >= 0) {
                    /* Compare addresses: both may be ADDI-folded or raw */
                    int st_base;
                    int ld_base;
                    int st_disp;
                    int ld_disp;
                    st_base = h_src1[i];
                    ld_base = h_src1[ld_inst];
                    st_disp = hx_addi_folded_flag[i] ? hx_addi_folded_disp[i] : 0;
                    ld_disp = hx_addi_folded_flag[ld_inst] ? hx_addi_folded_disp[ld_inst] : 0;
                    if (st_base == ld_base && st_disp == ld_disp) {
                        hx_rmw_flag[i] = 1;
                        hx_rmw_disp[i] = st_disp;
                        hx_rmw_imm[i] = h_val[imm_inst];
                        /* NOP the load and add; STORE src2 no longer needed */
                        h_kind[ld_inst] = HI_NOP;
                        h_kind[val] = HI_NOP;
                        h_src2[i] = -1;
                    }
                }
            }
        }
        i = i + 1;
    }

    /* --- Post-RMW ADDI fold ---
     * RMW fold reduced some ADDI use counts.  Re-scan for ADDIs that now
     * have a single use by an RMW store and fold them into the RMW disp. */
    i = 0;
    while (i < h_ninst) {
        if (hx_rmw_flag[i]) {
            int addr_inst;
            addr_inst = h_src1[i];
            if (addr_inst >= 0 && h_kind[addr_inst] == HI_ADDI &&
                !hx_addi_folded_flag[i] && h_blk[addr_inst] == h_blk[i]) {
                /* Count remaining uses of this ADDI (after RMW NOPed some) */
                int uses;
                int j;
                int jk;
                uses = 0;
                j = 0;
                while (j < h_ninst) {
                    jk = h_kind[j];
                    if (jk != HI_NOP) {
                        if (h_src1[j] == addr_inst) uses = uses + 1;
                        if (h_src2[j] >= 0 && h_src2[j] == addr_inst) uses = uses + 1;
                    }
                    j = j + 1;
                }
                if (uses == 1) {
                    /* Fold: combine ADDI offset with RMW displacement */
                    hx_rmw_disp[i] = hx_rmw_disp[i] + h_val[addr_inst];
                    h_src1[i] = h_src1[addr_inst];
                    hx_addi_folded[addr_inst] = 1;
                    h_kind[addr_inst] = HI_NOP;
                }
            }
        }
        i = i + 1;
    }

    /* --- Register allocation ---
     * Start spill allocation below the deepest lowered alloca, not just the
     * parser's locals_size.  Lowering can introduce extra HI_ALLOCA temps
     * after parsing, and those already occupy fixed frame slots once scaled
     * through cg_x64_offset().  If we ignore them, spill slots can alias
     * allocas inside large functions like predecode(). */
    hl_temp_stack = hx_hir_frame_base(fn);
    hx_identify_fusions();
    hir_regalloc();
    if (getenv("CC_X64_VERIFY")) {
        ra_verify(fn->name ? fn->name : (char *)"<anon>");
    }

    /* Assign spill slots for GADDR/SADDR/FADDR (regalloc treats them as
     * rematerializable, but we cache relocation results to avoid duplicates) */
    i = 0;
    while (i < h_ninst) {
        k = h_kind[i];
        if ((k == HI_GADDR || k == HI_SADDR || k == HI_FADDR) &&
            ra_reg[i] < 0 && ra_spill_off[i] == 0) {
            hl_temp_stack = hl_temp_stack + 8;
            ra_spill_off[i] = 0 - hl_temp_stack;
        }
        i = i + 1;
    }

    /* --- Detect arg-register conflicts for prologue ---
     * With caller-saved registers allocatable, a PARAM may be assigned
     * to a register that's also an incoming-arg register for a different
     * parameter.  If so, allocate a temp area in the frame. */
    hx_param_need_temp = 0;
    hx_param_temp_base = 0;
    {
    int pi;
    int param_exists[6];
    /* Record which physical param slots actually carry a value */
    pi = 0;
    while (pi < 6) { param_exists[pi] = 0; pi = pi + 1; }
    i = 0;
    while (i < h_ninst) {
        if (h_kind[i] == HI_PARAM && h_val[i] >= 0 && h_val[i] < 6)
            param_exists[h_val[i]] = 1;
        i = i + 1;
    }
    /* Check for conflict: PARAM allocated to a register that's the arg
     * register of a DIFFERENT param that actually exists. */
    i = 0;
    while (i < h_ninst && !hx_param_need_temp) {
        if (h_kind[i] == HI_PARAM && ra_reg[i] >= 0) {
            pidx = h_val[i];
            if (pidx < 6) {
                pi = 0;
                while (pi < 6 && !hx_param_need_temp) {
                    if (hx_arg_reg[pi] == ra_reg[i] && pi != pidx && param_exists[pi])
                        hx_param_need_temp = 1;
                    pi = pi + 1;
                }
            }
        }
        i = i + 1;
    }
    if (hx_param_need_temp) {
        /* Demote all register-allocated PARAMs to spilled.  The regalloc
         * may assign the same register to multiple PARAMs (their live
         * ranges don't overlap after SSA), but the prologue loads them
         * simultaneously from the temp area, causing clobbers. */
        i = 0;
        while (i < h_ninst) {
            if (h_kind[i] == HI_PARAM && ra_reg[i] >= 0 && ra_spill_off[i] == 0) {
                hl_temp_stack = hl_temp_stack + 8;
                ra_spill_off[i] = 0 - hl_temp_stack;
                ra_reg[i] = -1;
            }
            i = i + 1;
        }
        hl_temp_stack = hl_temp_stack + 48;  /* 6 * 8 bytes for arg save area */
        hx_param_temp_base = 0 - hl_temp_stack;
    }
    }

    /* --- Varargs control block + GP/XMM save (HX_VA_AREA_BYTES). --- */
    if (hx_is_varargs) {
        hl_temp_stack = hl_temp_stack + HX_VA_AREA_BYTES;
        hx_va_save_off = 0 - hl_temp_stack;
    }

    /* --- CX/DX save slots (only if those registers are allocated) --- */
    hx_has_cx_alloc = ra_used[RA_SLOT_RCX];
    hx_has_dx_alloc = ra_used[RA_SLOT_RDX];
    hx_cx_save_off = 0;
    hx_dx_save_off = 0;
    if (hx_has_cx_alloc) {
        hl_temp_stack = hl_temp_stack + 8;
        hx_cx_save_off = 0 - hl_temp_stack;
    }
    if (hx_has_dx_alloc) {
        hl_temp_stack = hl_temp_stack + 8;
        hx_dx_save_off = 0 - hl_temp_stack;
    }

    /* --- Compute frame size --- */
    fs = hl_temp_stack;
    fs = (fs + 15) & ~15;  /* 16-byte align */
    hx_frame_size = fs;

    /* --- No-frame optimization: skip prologue/epilogue if possible --- */
    hx_no_frame = 0;
    if (fs == 0 && ra_ncsave == 0 && !hx_is_varargs && !hx_param_need_temp) {
        hx_no_frame = 1;
    }

    /* --- Init block offsets --- */
    hx_nbpatch = 0;
    hx_njtent = 0;
    b = 0;
    while (b < bb_nblk) {
        hx_blk_off[b] = -1;
        b = b + 1;
    }

    /* --- Prologue --- */
    if (!hx_no_frame) {
        x64_push(X64_RBP);
        x64_mov_rr64(X64_RBP, X64_RSP);
        if (fs > 0) x64_sub_ri64(X64_RSP, fs);
    }

    /* Save callee-saved registers used by regalloc */
    i = 0;
    while (i < ra_ncsave) {
        x64_mov_mr64(X64_RBP, ra_csave_off[i], ra_csave_reg[i]);
        i = i + 1;
    }

    /* Varargs: save GP + XMM regs and fill the control block. */
    if (hx_is_varargs) {
        int gp_left;
        int fp_left;
        i = 0;
        while (i < HX_VA_NGP) {
            x64_mov_mr64(X64_RBP, hx_va_save_off + HX_VA_X_BASE + i * 8,
                         hx_arg_reg[i]);
            i = i + 1;
        }
        i = 0;
        while (i < HX_VA_NFP) {
            x64_movsd_mr(X64_RBP, hx_va_save_off + HX_VA_V_BASE + i * 8, i);
            i = i + 1;
        }

        gp_left = HX_VA_NGP - hx_va_named_gp;
        if (gp_left < 0) gp_left = 0;
        if (gp_left > 0) {
            x64_lea(X64_RAX, X64_RBP,
                    hx_va_save_off + HX_VA_X_BASE + hx_va_named_gp * 8);
        } else {
            x64_lea(X64_RAX, X64_RBP, 16 + hx_va_named_stack * 8);
        }
        x64_mov_mr64(X64_RBP, hx_va_save_off + HX_VA_GP_PTR, X64_RAX);
        x64_mov_ri(X64_RAX, gp_left);
        x64_mov_mr(X64_RBP, hx_va_save_off + HX_VA_GP_LEFT, X64_RAX);

        fp_left = HX_VA_NFP - hx_va_named_fp;
        if (fp_left < 0) fp_left = 0;
        if (fp_left > 0) {
            x64_lea(X64_RAX, X64_RBP,
                    hx_va_save_off + HX_VA_V_BASE + hx_va_named_fp * 8);
        } else {
            x64_lea(X64_RAX, X64_RBP, 16 + hx_va_named_stack * 8);
        }
        x64_mov_mr64(X64_RBP, hx_va_save_off + HX_VA_FP_PTR, X64_RAX);
        x64_mov_ri(X64_RAX, fp_left);
        x64_mov_mr(X64_RBP, hx_va_save_off + HX_VA_FP_LEFT, X64_RAX);

        x64_lea(X64_RAX, X64_RBP, 16 + hx_va_named_stack * 8);
        x64_mov_mr64(X64_RBP, hx_va_save_off + HX_VA_STACK_PTR, X64_RAX);
    }

    /* Store incoming args to their allocated register or spill slot. */
    if (hx_param_need_temp) {
        /* Two-phase: save all 6 arg registers to temp area, then
         * distribute to spill slots.  We CANNOT load directly into
         * allocated registers here because the regalloc may assign the
         * same register to multiple PARAMs (short-lived: define → store).
         * Loading the second would clobber the first.  All PARAMs were
         * demoted to spilled during the need_temp detection phase. */
        int pi;
        pi = 0;
        while (pi < 6) {
            x64_mov_mr64(X64_RBP, hx_param_temp_base + pi * 8, hx_arg_reg[pi]);
            pi = pi + 1;
        }
        i = 0;
        while (i < h_ninst) {
            if (h_kind[i] == HI_PARAM) {
                pidx = h_val[i];
                if (ra_spill_off[i] != 0) {
                    hx_param_to_spill(ra_spill_off[i], i, pidx, 1);
                }
            }
            i = i + 1;
        }
    } else {
        /* No conflicts: direct move (fast path) */
        i = 0;
        while (i < h_ninst) {
            if (h_kind[i] == HI_PARAM) {
                pidx = h_val[i];
                if (ra_reg[i] >= 0) {
                    hx_param_to_reg(ra_reg[i], i, pidx, 0);
                } else if (ra_spill_off[i] != 0) {
                    hx_param_to_spill(ra_spill_off[i], i, pidx, 0);
                }
            }
            i = i + 1;
        }
    }

    /* --- Identify loop headers (back-edge targets) for alignment ---
     * Blocks are laid out in index order, so a branch from block s to a
     * target t with t <= s is a back-edge and t is a loop header (gcc's
     * -falign-loops target). Only computed when the knob is on. */
    if (hx_loop_align > 0) {
        b = 0;
        while (b < bb_nblk) { hx_loop_head[b] = 0; b = b + 1; }
        i = 0;
        while (i < h_ninst) {
            int sk = h_kind[i];
            if (sk == HI_BR || sk == HI_BRC) {
                int sb = h_blk[i];
                int t = h_val[i];                 /* BR target / BRC false edge */
                if (t >= 0 && t <= sb) hx_loop_head[t] = 1;
                if (sk == HI_BRC) {
                    t = h_src2[i];                /* BRC true edge */
                    if (t >= 0 && t <= sb) hx_loop_head[t] = 1;
                }
            }
            i = i + 1;
        }
    }

    /* --- Emit blocks --- */
    b = 0;
    while (b < bb_nblk) {
        int term;
        int j;

        /* Align loop headers to the S32_LOOP_ALIGN boundary (executable NOP
         * padding — a header may also be reached by fall-through on entry).
         * Skip block 0 (function entry is already 16B-aligned). This pins the
         * hot loop's absolute alignment so its DSB packing is invariant under
         * .text shifts, the gcc-style robustness lever (sweep-validate N). */
        if (hx_loop_align > 0 && b > 0 && hx_loop_head[b]) {
            x64_align(hx_loop_align);
            /* Optional phase offset: after aligning to mod-align=0, emit
             * hx_loop_offset more 1-byte NOPs so the loop head lands at
             * mod-align=offset. These precede the block label, so the hot
             * back-edge target is after them (zero per-iteration cost); they
             * execute once on fall-through entry. mod-N=0 is often a mediocre
             * DSB phase (sweep showed ~48-mod-64 is the fast one); this lets
             * the optimal phase be dialed in. */
            {
                int koff = hx_loop_offset;
                while (koff > 0) { x64_nop(); koff = koff - 1; }
            }
        }

        hx_define_block(b);

        /* Emit PHI nodes -- these are no-ops (handled at edges) */
        i = ssa_phi_head[b];
        while (i >= 0) {
            i = ssa_phi_next[i];
        }

        /* Find the block's terminator (last branching instruction). */
        term = -1;
        i = bb_end[b] - 1;
        while (i >= bb_start[b]) {
            int tk = h_kind[i];
            if (hi_is_terminator(tk)) {
                term = i;
                break;
            }
            if (tk != HI_NOP) break;
            i = i - 1;
        }

        /* LICM-hoisted clones can have a two-way dependency with this
         * block's body:
         *  - clones whose operands are defined in earlier blocks (or are
         *    rematerialisable) are safe to emit at the TOP of the block,
         *    and the body's own instructions can use them.  Example: a
         *    hoisted `ADDI ctx, 0x8cc` referencing the function param.
         *  - clones whose operands are defined in THIS block's body
         *    (e.g. a hoisted `ADDI cpu, 0xa8` after `cpu = ctx->cpu` in
         *    the entry block) must be emitted AFTER the body so they see
         *    the loaded value.
         * Split the hoisted list into "early" (top) and "late" (bottom)
         * based on whether each clone references any def from this block. */
        {
            int top_first = -1;
            int top_last = -1;
            int bot_first = -1;
            int bot_last = -1;
            int h = licm_head[b];
            while (h >= 0) {
                int next_h = licm_next[h];
                int dep_local = ra_dep_local(h, b);
                /* Append to top or bottom list */
                if (!dep_local) {
                    licm_next[h] = -1;
                    if (top_last >= 0) licm_next[top_last] = h;
                    else                top_first = h;
                    top_last = h;
                } else {
                    licm_next[h] = -1;
                    if (bot_last >= 0) licm_next[bot_last] = h;
                    else                bot_first = h;
                    bot_last = h;
                }
                h = next_h;
            }

            /* Emit top-hoisted (no body deps) first. */
            j = top_first;
            while (j >= 0) { hx_emit_inst(j); j = licm_next[j]; }

            /* Emit body, with bottom-hoisted (body-dep) inserted before
             * the terminator. */
            i = bb_start[b];
            while (i < bb_end[b]) {
                if (i == term) {
                    j = bot_first;
                    while (j >= 0) { hx_emit_inst(j); j = licm_next[j]; }
                    bot_first = -1;
                    hx_emit_inst(i);
                } else if (h_kind[i] != HI_NOP && h_kind[i] != HI_PHI) {
                    hx_emit_inst(i);
                }
                i = i + 1;
            }
            if (bot_first >= 0) {
                j = bot_first;
                while (j >= 0) { hx_emit_inst(j); j = licm_next[j]; }
            }
        }

        b = b + 1;
    }

    /* --- Epilogue --- */
    {
    int epi_off;
    epi_off = x64_off;

    if (hx_no_frame) {
        /* No frame: just RET */
        x64_ret();
    } else {
        /* Restore callee-saved registers */
        i = 0;
        while (i < ra_ncsave) {
            x64_mov_rm64(ra_csave_reg[i], X64_RBP, ra_csave_off[i]);
            i = i + 1;
        }

        x64_mov_rr64(X64_RSP, X64_RBP);
        x64_pop(X64_RBP);
        x64_ret();
    }

    cg_room(x64_off, X64_BUF_SIZE, "bytes of code");
    /* Resolve epilog patches (RET instructions jump here) */
    i = 0;
    while (i < hx_nbpatch) {
        if (hx_bpatch_blk[i] == -1) {
            x64_patch_rel32(hx_bpatch_off[i], epi_off);
            hx_nbpatch = hx_nbpatch - 1;
            hx_bpatch_blk[i] = hx_bpatch_blk[hx_nbpatch];
            hx_bpatch_off[i] = hx_bpatch_off[hx_nbpatch];
        } else {
            i = i + 1;
        }
    }

    /* Resolve jump-table entries: each entry = target_block_off - table_base
     * (all hx_blk_off[] are final now).  Written little-endian into .text. */
    i = 0;
    while (i < hx_njtent) {
        int v;
        int eo;
        v = hx_blk_off[hx_jtent_blk[i]] - hx_jtent_base[i];
        eo = hx_jtent_off[i];
        x64_buf[eo]     = v & 0xFF;
        x64_buf[eo + 1] = (v >> 8) & 0xFF;
        x64_buf[eo + 2] = (v >> 16) & 0xFF;
        x64_buf[eo + 3] = (v >> 24) & 0xFF;
        i = i + 1;
    }
    }
}

/* ============================================================================
 * Program generation -- mirrors gen_program() from codegen_x64.h
 * but uses hx_gen_func() for function codegen.
 * ============================================================================ */

static void hx_gen_program(Node *prog, int compile_only) {
    Node *fn;
    int entry_off;
    int i;

    /* Initialize state (same as gen_program) */
    i = 0;
    while (i < CG_MAX_LABELS) {
        cg_lbl_off[i] = -1;
        i = i + 1;
    }
    cg_npatches = 0;
    cg_nfuncs = 0;
    cg_ncpatches = 0;
    cg_ndrelocs = 0;
    cg_nstrings = 0;
    cg_str_pool_used = 0;
    cg_nglobals = 0;
    x64_off = 0;
    cg_object_mode = compile_only;

    /* Layout-perturbation knob (measurement only).  When the environment
     * variable S32_TEXT_PAD is set to a byte count, emit that many dead
     * padding bytes at the very start of .text so every function in this
     * object shifts uniformly.  A benchmark harness sweeps this to vary the
     * hot code's absolute alignment (mod 16/32/64) while keeping relative
     * layout and behavior fixed — separating a change's true dynamic effect
     * from layout luck.  Unset (all normal builds) → 0 → no-op.  The pad is
     * never executed (it precedes the first function; symbols are recorded
     * after it).  Only emitted in object mode so the executable _start path
     * is untouched. */
    if (compile_only) {
        char *s32_pad;
        s32_pad = getenv("S32_TEXT_PAD");
        if (s32_pad) {
            int npad;
            int pi;
            npad = 0;
            pi = 0;
            while (s32_pad[pi] >= '0' && s32_pad[pi] <= '9') {
                npad = npad * 10 + (s32_pad[pi] - '0');
                pi = pi + 1;
            }
            pi = 0;
            while (pi < npad) {
                x64_byte(0xCC);
                pi = pi + 1;
            }
        }
    }

    /* Hot-loop alignment knob.  S32_LOOP_ALIGN=N aligns loop-header blocks
     * (back-edge targets) to an N-byte boundary, the gcc -falign-loops
     * analogue.  gcc gets a 1.0% layout spread this way vs cc-x64's ~20%
     * (no loop alignment); pinning the hot dispatch loop's start makes its
     * DSB packing invariant under .text shifts.
     * DEFAULT 32 — Kagura sweep (Xeon 8259CL, REPS=15, 2026-06-29) over
     * S32_LOOP_ALIGN x layout pad: N=32 collapses the layout spread
     * 20.4%->2.7% (gcc-like) and drops the MEDIAN 1.25->1.13s. N=16 is worse
     * (30.4%, bimodal — sensitive granularity is 32B, not 16B); N=64 ties N=32
     * but wastes more padding. The stable phase (~1.13) is still above
     * cc-x64's lucky-best 1.08 and gcc's 1.06 (mod-32=0 isn't the optimal DSB
     * phase — that was ~48-mod-64); closing that needs align-to-64-plus-offset,
     * a follow-up. Set S32_LOOP_ALIGN=0 to disable (e.g. to sweep). */
    hx_loop_align = 32;
    {
        char *s32_la;
        s32_la = getenv("S32_LOOP_ALIGN");
        if (s32_la) {
            int v;
            int li;
            v = 0;
            li = 0;
            while (s32_la[li] >= '0' && s32_la[li] <= '9') {
                v = v * 10 + (s32_la[li] - '0');
                li = li + 1;
            }
            hx_loop_align = v;
        }
    }
    /* S32_LOOP_OFFSET=K: land the loop head at mod-(align)=K instead of 0.
     * Default 0 until the optimal phase is swept in (mod-N=0 is mediocre). */
    hx_loop_offset = 0;
    {
        char *s32_lo;
        s32_lo = getenv("S32_LOOP_OFFSET");
        if (s32_lo) {
            int v;
            int li;
            v = 0;
            li = 0;
            while (s32_lo[li] >= '0' && s32_lo[li] <= '9') {
                v = v * 10 + (s32_lo[li] - '0');
                li = li + 1;
            }
            hx_loop_offset = v;
        }
    }
    /* S32_BRANCH32: pad so no branch crosses a 32-byte boundary (Jcc-erratum /
     * DSB mitigation, gcc -mbranches-within-32B-boundaries analogue).
     * DEFAULT ON — Kagura sweep (Xeon 8259CL, REPS=15, 2026-06-29): combined
     * with ALIGN=32 it gives median ~1.07s (== gcc's 1.06) at spread 4.7%,
     * vs ALIGN=32 alone 1.13/2.7% — a ~5% gap-close to gcc parity. Crucially
     * it is SOURCE-ROBUST: it fixes every straddling branch everywhere, unlike
     * the S32_LOOP_OFFSET phase hack which is overfit to one loop's layout.
     * Set S32_BRANCH32=0 to disable (e.g. to sweep/measure). */
    x64_branch32 = 1;
    {
        char *s32_b32;
        s32_b32 = getenv("S32_BRANCH32");
        if (s32_b32) {
            x64_branch32 = (s32_b32[0] != '0');
        }
    }

    /* Collect globals from parser */
    collect_globals(prog);

    /* Emit _start / __save_envp stubs (executable mode only) */
    if (!compile_only) {
        /* Fallback __save_envp (just ret) */
        cg_func_name[cg_nfuncs] = "__save_envp";
        cg_func_off[cg_nfuncs] = x64_off;
        cg_nfuncs = cg_count(cg_nfuncs, CG_MAX_FUNCS, "functions");
        x64_ret();
    }

    entry_off = x64_off;

    if (!compile_only) {
        /* _start stub: same as gen_program */
        x64_xor_rr(X64_RBP, X64_RBP);
        x64_mov_rm(X64_RDI, X64_RSP, 0);
        x64_lea(X64_RSI, X64_RSP, 8);
        x64_movsxd(X64_RAX, X64_RDI);
        x64_add_ri64(X64_RAX, 1);
        x64_byte(0x48); x64_byte(0xC1); x64_byte(0xE0); x64_byte(0x03);
        x64_add_rr64(X64_RAX, X64_RSI);
        x64_mov_rr64(X64_RDX, X64_RAX);
        x64_push(X64_RSI);
        x64_push(X64_RDI);
        x64_mov_rr64(X64_RDI, X64_RDX);
        x64_byte(0xE8);
        cg_cpatch_name[cg_ncpatches] = "__save_envp";
        cg_cpatch_off[cg_ncpatches] = x64_off;
        cg_ncpatches = cg_count(cg_ncpatches, CG_MAX_CALL_PATCHES, "calls");
        x64_dword(0);
        x64_pop(X64_RDI);
        x64_pop(X64_RSI);
        x64_byte(0xE8);
        cg_cpatch_name[cg_ncpatches] = "main";
        cg_cpatch_off[cg_ncpatches] = x64_off;
        cg_ncpatches = cg_count(cg_ncpatches, CG_MAX_CALL_PATCHES, "calls");
        x64_dword(0);
        x64_mov_rr(X64_RDI, X64_RAX);
        x64_mov_ri(X64_RAX, 60);
        x64_syscall();
    }

    /* Generate all functions via HIR pipeline */
    fn = prog->body;
    while (fn) {
        if (fn->kind == ND_FUNC) {
            hx_gen_func(fn);
        }
        fn = fn->next;
    }

    /* Copy string pool from lexer (same as gen_program) */
    i = 0;
    cg_room(lex_strpool_len, CG_STRING_POOL_SZ, "bytes of strings");
    while (i < lex_strpool_len) {
        cg_str_pool[i] = lex_strpool[i];
        i = i + 1;
    }
    cg_str_pool_used = lex_strpool_len;
    cg_nstrings = 0;
    i = 0;
    while (i < lex_str_count && lex_str_off[i] < lex_strpool_len) {   /* the literals (the table grows: tables.h) */
        cg_str_off[i] = lex_str_off[i];
        cg_str_len[i] = lex_str_len[i];
        cg_nstrings = cg_count(cg_nstrings, CG_MAX_STRINGS, "strings");
        i = i + 1;
    }

    /* Build data sections */
    gen_data_sections(prog);

    /* Record code size */
    cg_olen = x64_off;

    if (compile_only) return;

    /* Executable mode: resolve and set up ELF */
    elf_init();
    elf_set_text(x64_buf, x64_off);
    if (cg_rodata_len > 0) elf_set_rodata(cg_rodata, cg_rodata_len);
    if (cg_data_len > 0 || cg_bss_size > 0) elf_set_data(cg_data, cg_data_len);
    if (cg_bss_size > 0) elf_set_bss(cg_bss_size);
    elf_set_entry(entry_off);

    resolve_calls();
    resolve_relocations();
}

#endif /* HIR_CODEGEN_X64_H */
