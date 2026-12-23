// SLOW-32 DBT: AArch64 Block Translator Implementation
// Stage 1 - Correctness-first dynamic binary translation
//
// AArch64 register convention:
//   X20 = cpu_state pointer (callee-saved)
//   X21 = mem_base pointer  (callee-saved)
//   X22 = compact_table pointer (callee-saved, Stage 3)
//   W0  = primary scratch
//   W1  = secondary scratch
//   W2  = tertiary scratch
//   W3-W15 = general scratch

#include "translate.h"
#include "block_cache.h"
#include "shadow_interp.h"
#include "hooks.h"
#include "stage5_burg.h"
#include "stage5_lift.h"
#include "divrem.h"
#include <stdio.h>
#include <string.h>
#include <stdlib.h>  // for getenv

/* Patch target for an instruction already emitted at `off`.
 *
 * emit_inst stops WRITING when the block overflows but the translator
 * keeps recording patch offsets, and emit_offset() can equal capacity
 * exactly -- so the offset is in range while the four-byte write at it
 * is not, and the patch lands on the page after the mapping.  That is a
 * SIGSEGV inside the translator, not a bad guest: the stage08-built
 * SQLite shell hit it in emit_mem_access_check (GitHub issue 52; the
 * emit_patch_rel32 half was DBT-16).  Hand back a scratch word instead
 * and flag the overflow -- the block is discarded before it can be
 * committed or executed. */
static uint32_t a64_patch_trash;

static inline uint32_t *a64_patch_ptr(emit_ctx_t *e, size_t off) {
    if (off + 4 > e->capacity) {
        e->overflow = true;
        return &a64_patch_trash;
    }
    return (uint32_t *)(e->buf + off);
}


// Debug flag - set to 1 to enable translation tracing
#ifndef DBT_TRACE
#define DBT_TRACE 0
#endif

uint32_t superblock_profile_min_samples = SUPERBLOCK_PROFILE_MIN_SAMPLES;
uint32_t superblock_taken_pct_threshold = SUPERBLOCK_TAKEN_PCT_THRESHOLD;
uint32_t cmp_branch_fusion_count = 0;  // Global fusion counter for stats
uint32_t cmp_branch_fusion_carry_skipped = 0; // Unsigned fusions skipped in strict-carry mode
uint32_t cbz_peephole_count = 0;      // CBZ/CBNZ peephole counter for stats
uint32_t native_stub_count = 0;       // Native intrinsic stub counter
uint32_t stage5_emit_side_exits = 0;

static bool a64_emit_trace_enabled = false;
static bool a64_emit_trace_pc_has_filter = false;
static uint32_t a64_emit_trace_pc = 0;

static bool a64_emit_trace_matches_pc(uint32_t pc) {
    if (!a64_emit_trace_enabled) return false;
    return !a64_emit_trace_pc_has_filter || pc == a64_emit_trace_pc;
}

// Forward declarations for the FP helpers (defined below, used by the
// instruction dispatch switch).
static void translate_fp_f32_arith(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2);
static void translate_fp_f64_arith(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2);
static void translate_fp_f32_unary(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1);
static void translate_fp_f64_unary(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1);
static void translate_fp_f32_cmp(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2);
static void translate_fp_f64_cmp(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2);
static void translate_fp_cvt(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1);


// ============================================================================
// Instruction decoding (shared with x86-64 translator)
// ============================================================================

decoded_inst_t decode_instruction(uint32_t raw) {
    decoded_inst_t inst = {0};
    inst.raw = raw;
    inst.opcode = raw & 0x7F;

    switch (inst.opcode) {
        // R-type: register-register
        case OP_ADD: case OP_SUB: case OP_XOR: case OP_OR: case OP_AND:
        case OP_SLL: case OP_SRL: case OP_SRA:
        case OP_SLT: case OP_SLTU: case OP_MUL: case OP_MULH:
        case OP_DIV: case OP_REM: case OP_SEQ: case OP_SNE:
        case OP_SGT: case OP_SGTU: case OP_SLE: case OP_SLEU:
        case OP_SGE: case OP_SGEU: case OP_MULHU:
        // Floating-point R-type
        case OP_FADD_S: case OP_FSUB_S: case OP_FMUL_S: case OP_FDIV_S:
        case OP_FSQRT_S: case OP_FEQ_S: case OP_FLT_S: case OP_FLE_S:
        case OP_FCVT_W_S: case OP_FCVT_WU_S: case OP_FCVT_S_W: case OP_FCVT_S_WU:
        case OP_FNEG_S: case OP_FABS_S:
        case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D:
        case OP_FSQRT_D: case OP_FEQ_D: case OP_FLT_D: case OP_FLE_D:
        case OP_FCVT_W_D: case OP_FCVT_WU_D: case OP_FCVT_D_W: case OP_FCVT_D_WU:
        case OP_FCVT_D_S: case OP_FCVT_S_D: case OP_FNEG_D: case OP_FABS_D:
        case OP_FCVT_L_S: case OP_FCVT_LU_S: case OP_FCVT_S_L: case OP_FCVT_S_LU:
        case OP_FCVT_L_D: case OP_FCVT_LU_D: case OP_FCVT_D_L: case OP_FCVT_D_LU:
            inst.format = FMT_R;
            inst.rd = (raw >> 7) & 0x1F;
            inst.rs1 = (raw >> 15) & 0x1F;
            inst.rs2 = (raw >> 20) & 0x1F;
            break;

        // I-type with zero-extended immediate
        case OP_ORI: case OP_ANDI: case OP_XORI: case OP_SLTIU:
            inst.format = FMT_I;
            inst.rd = (raw >> 7) & 0x1F;
            inst.rs1 = (raw >> 15) & 0x1F;
            inst.imm = (raw >> 20) & 0xFFF;  // Zero-extend
            break;

        // I-type with sign-extended immediate
        case OP_ADDI: case OP_SLLI: case OP_SRLI: case OP_SRAI: case OP_SLTI:
        case OP_LDB: case OP_LDH: case OP_LDW: case OP_LDBU: case OP_LDHU:
        case OP_JALR:
            inst.format = FMT_I;
            inst.rd = (raw >> 7) & 0x1F;
            inst.rs1 = (raw >> 15) & 0x1F;
            inst.imm = ((int32_t)raw) >> 20;  // Sign-extend
            break;

        // S-type (store)
        case OP_STB: case OP_STH: case OP_STW:
            inst.format = FMT_S;
            inst.rs1 = (raw >> 15) & 0x1F;
            inst.rs2 = (raw >> 20) & 0x1F;
            inst.imm = (int32_t)(((raw >> 7) & 0x1F) | ((raw >> 20) & 0xFE0));
            if (inst.imm & 0x800) inst.imm |= 0xFFFFF000;
            break;

        // B-type (branch)
        case OP_BEQ: case OP_BNE: case OP_BLT: case OP_BGE:
        case OP_BLTU: case OP_BGEU:
            inst.format = FMT_B;
            inst.rs1 = (raw >> 15) & 0x1F;
            inst.rs2 = (raw >> 20) & 0x1F;
            inst.imm = (((raw >> 8) & 0xF) << 1) |
                       (((raw >> 25) & 0x3F) << 5) |
                       (((raw >> 7) & 0x1) << 11) |
                       (((int32_t)raw >> 31) << 12);
            break;

        // U-type (upper immediate)
        case OP_LUI:
            inst.format = FMT_U;
            inst.rd = (raw >> 7) & 0x1F;
            inst.imm = raw & 0xFFFFF000;
            break;

        // J-type (jump)
        case OP_JAL: {
            inst.format = FMT_J;
            inst.rd = (raw >> 7) & 0x1F;
            uint32_t imm20 = (raw >> 31) & 0x1;
            uint32_t imm10_1 = (raw >> 21) & 0x3FF;
            uint32_t imm11 = (raw >> 20) & 0x1;
            uint32_t imm19_12 = (raw >> 12) & 0xFF;
            inst.imm = (imm20 << 20) | (imm19_12 << 12) | (imm11 << 11) | (imm10_1 << 1);
            if (inst.imm & 0x100000) inst.imm |= 0xFFE00000;
            break;
        }

        // Special instructions
        case OP_NOP: case OP_YIELD: case OP_DEBUG: case OP_HALT: case OP_ASSERT_EQ:
            inst.format = FMT_R;
            inst.rs1 = (raw >> 15) & 0x1F;
            if (inst.opcode == OP_ASSERT_EQ) {
                inst.rs2 = (raw >> 20) & 0x1F;
            }
            break;

        default:
            break;
    }

    return inst;
}

// ============================================================================
// Helper functions
// ============================================================================

void translate_init(translate_ctx_t *ctx, dbt_cpu_state_t *cpu) {
    memset(ctx, 0, sizeof(*ctx));
    ctx->cpu = cpu;
    ctx->cache = NULL;  // Stage 1 mode
    ctx->block = NULL;
    ctx->side_exit_info_enabled = false;
    ctx->avoid_backedge_extend = false;
    ctx->peephole_enabled = false;
}

void translate_init_cached(translate_ctx_t *ctx, dbt_cpu_state_t *cpu, block_cache_t *cache) {
    memset(ctx, 0, sizeof(*ctx));
    ctx->cpu = cpu;
    ctx->cache = cache;  // Stage 2 mode
    ctx->block = NULL;
    ctx->inline_lookup_enabled = true;   // Stage 3: inline hash-probe lookup
    // RAS disabled on AArch64 (2026-08-23): emit_ras_predict here never
    // consumed its prediction — it popped the stack, compared, discarded
    // the flags, and fell into the generic inline probe anyway. That cost
    // ~10 dead insts per return plus ~7 per call for emit_ras_push, in
    // the hottest block of every call-heavy workload (Forth EXIT was 26
    // host insts; the rv32 sibling does the same job in 11 with no RAS).
    // If a real RAS is ever wanted, port the x64 one properly — on hit it
    // must shortcut, not re-probe.
    ctx->ras_enabled = false;
    ctx->superblock_enabled = true;
    ctx->superblock_depth = 0;
    ctx->side_exit_info_enabled = false;
    ctx->avoid_backedge_extend = false;
    ctx->peephole_enabled = false;
    ctx->reg_cache_enabled = true;  // Stage 5: enable register caching
}

// ============================================================================
// Stage 5: Per-block register allocation (7-slot, callee-saved)
// ============================================================================

// AArch64 callee-saved registers available for guest reg caching.
// W20/W21/W22 are reserved for cpu_state/mem_base/compact_table.
// W29 (FP) and W30 (LR) are preserved by ABI convention.
static const a64_reg_t reg_alloc_hosts[REG_ALLOC_SLOTS] = {
    W19, W23, W24, W25, W26, W27, W28, A64_NOREG
};
// Note: REG_ALLOC_SLOTS=8 but we only have 7 usable AArch64 callee-saved regs.
// Slot 7 is A64_NOREG and will never be allocated.

static void reg_alloc_reset(translate_ctx_t *ctx) {
    memset(ctx->reg_alloc, 0, sizeof(ctx->reg_alloc));
    for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
        ctx->reg_alloc[i].guest_reg = -1;
    }
    memset(ctx->reg_alloc_map, -1, sizeof(ctx->reg_alloc_map));
    ctx->reg_cache_hits = 0;
    ctx->reg_cache_misses = 0;
}

// Forward declarations
static void bounds_elim_invalidate(translate_ctx_t *ctx, uint8_t guest_reg);
static inline a64_reg_t resolve_src(translate_ctx_t *ctx, uint8_t guest_reg, a64_reg_t scratch);

// Return the host register for a cached guest register, or A64_NOREG if not cached.
static inline a64_reg_t guest_host_reg(translate_ctx_t *ctx, uint8_t guest_reg) {
    if (!ctx->reg_cache_enabled || guest_reg == 0) return A64_NOREG;
    int8_t slot = ctx->reg_alloc_map[guest_reg];
    return (slot >= 0) ? reg_alloc_hosts[slot] : A64_NOREG;
}

// Mark a cached guest register as written (dirty).
// Used when the translate function writes directly into the cached host register.
static inline void reg_cache_mark_written(translate_ctx_t *ctx, uint8_t guest_reg) {
    pending_write_t *pw = &ctx->pending_write;
    ctx->reg_constants[guest_reg].valid = false;
    bounds_elim_invalidate(ctx, guest_reg);
    if (pw->valid && pw->guest_reg == guest_reg) {
        pw->valid = false;
        ctx->emit.rax_pending = false;
    }
    ctx->reg_cache_hits++;
    int8_t slot = ctx->reg_alloc_map[guest_reg];
    ctx->reg_alloc[slot].dirty = true;
}

// ============================================================================
// Select-idiom fusion (see docs/plans/engine-room.md, "the idiom contract")
//
// The LLVM backend's canonical branchless select is
//     C  = setcc(a, b)          ; 0 or 1
//     M  = sub r0, C            ; 0 or 0xFFFFFFFF — anchored on r0 for
//                               ; provability (an allocated zero cannot be
//                               ; proven zero across blocks)
//     t2 = xor T, F
//     u  = and t2, M
//     rd = xor F, u             ; = C ? T : F
// The five ops carry a 5-deep dependent chain on the (often loop-carried)
// select result. Recognized here, the final XOR becomes CMP a,b + CSEL
// rd, T, F, cond — 2 host insts, 2-deep. The intermediate instructions
// still emit (dead-temp analysis may drop their stores); only the final
// XOR is replaced, so a partial or mismatched pattern is never unsound.
// ============================================================================

uint32_t select_fusion_count = 0;   // fusions taken (for -s stats)

static int select_fuse_enabled = -1;
static bool select_fusion_on(void) {
    if (select_fuse_enabled < 0) {
        const char *v = getenv("S32_DBT_NO_SELECT_FUSE");
        select_fuse_enabled = (v && v[0] && v[0] != '0') ? 0 : 1;
    }
    return select_fuse_enabled == 1;
}

// Register defined by a decoded instruction (0 = none; r0 never counts).
static uint8_t inst_def_reg(const decoded_inst_t *d) {
    switch (d->format) {
        case FMT_R: case FMT_I: case FMT_U: case FMT_J:
            return d->rd;
        default:
            return 0;
    }
}

// True if d writes reg: its rd, or rd+1 for a register-pair result.
static bool inst_defines(const decoded_inst_t *d, uint8_t reg) {
    uint8_t rd = inst_def_reg(d);
    return rd != 0 && (rd == reg || (op_writes_rd_pair(d->opcode) && rd + 1 == reg));
}

// True if `reg` is defined by any instruction in (lo, hi) exclusive.
static bool defined_between(const decoded_inst_t *decoded, int lo, int hi,
                            uint8_t reg) {
    if (reg == 0) return false;
    for (int i = lo + 1; i < hi; i++) {
        if (inst_defines(&decoded[i], reg)) return true;
    }
    return false;
}

// Index of the last def of `reg` strictly before `before` (-1 if none).
static int last_def_before(const decoded_inst_t *decoded, int before,
                           uint8_t reg) {
    if (reg == 0) return -1;
    for (int i = before - 1; i >= 0; i--) {
        if (inst_defines(&decoded[i], reg)) return i;
    }
    return -1;
}

static bool setcc_to_cond(uint8_t opcode, uint8_t *cond_out) {
    switch (opcode) {
        case OP_SEQ:  *cond_out = COND_EQ; return true;
        case OP_SNE:  *cond_out = COND_NE; return true;
        case OP_SLT:  *cond_out = COND_LT; return true;
        case OP_SLTU: *cond_out = COND_LO; return true;
        case OP_SGT:  *cond_out = COND_GT; return true;
        case OP_SGTU: *cond_out = COND_HI; return true;
        case OP_SLE:  *cond_out = COND_LE; return true;
        case OP_SLEU: *cond_out = COND_LS; return true;
        case OP_SGE:  *cond_out = COND_GE; return true;
        case OP_SGEU: *cond_out = COND_HS; return true;
        default: return false;
    }
}

// The forms clang writes today defeat a scan that needs every operand to
// survive in its register: its allocator reuses the compare's operand for
// the boolean (`seq r7, r7, r1`) and T's register for T ^ F (`xor r8, r8,
// r6`), and writes T ^ F against a constant as `xori t2, F, imm`, where T
// is the constant.  So the values are followed rather than the names.  A
// compare operand the window destroys is copied, just before the setcc,
// into a carrier register, and a T that does not survive is copied just
// before the inner XOR (W13 for a, W14 for b, W15 for T; nothing else in
// a block uses them, and no translated instruction calls the host
// mid-block).  The carriers serve one window at a time.  The window opens
// at the setcc or the inner XOR, whichever is first, and closes at the
// final XOR; no in-block back-edge may land inside it, since that path
// reaches the XOR without passing what opened it.
#define SELECT_CARRY_A W13
#define SELECT_CARRY_B W14
#define SELECT_CARRY_T W15

static void select_idiom_scan(translate_ctx_t *ctx,
                              const decoded_inst_t *decoded, int inst_count,
                              uint32_t start_pc) {
    ctx->select_fuse_count = 0;
    if (!select_fusion_on()) return;
    int carry_busy_until = -1;      // index of the last carrying window's XOR

    for (int k = 0; k < inst_count; k++) {
        if (ctx->select_fuse_count >= MAX_SELECT_FUSIONS) break;
        const decoded_inst_t *fx = &decoded[k];
        if (fx->opcode != OP_XOR || fx->rd == 0) continue;

        // Try both operand orders for rd = xor(F, u)
        for (int swap = 0; swap < 2; swap++) {
            uint8_t f = swap ? fx->rs2 : fx->rs1;
            uint8_t u = swap ? fx->rs1 : fx->rs2;
            if (u == 0 || f == 0 || u == f) continue;

            int j = last_def_before(decoded, k, u);
            if (j < 0 || decoded[j].opcode != OP_AND) continue;
            if (defined_between(decoded, j, k, u)) continue;

            // AND operands: one is the mask, the other the T^F temp
            for (int mswap = 0; mswap < 2; mswap++) {
                uint8_t m  = mswap ? decoded[j].rs2 : decoded[j].rs1;
                uint8_t t2 = mswap ? decoded[j].rs1 : decoded[j].rs2;
                if (m == 0 || t2 == 0 || m == t2) continue;

                int s = last_def_before(decoded, j, m);
                if (s < 0 || decoded[s].opcode != OP_SUB) continue;
                if (decoded[s].rs1 != 0) continue;         // must be r0 - C
                if (defined_between(decoded, s, j, m)) continue;
                uint8_t c = decoded[s].rs2;
                if (c == 0) continue;

                int x = last_def_before(decoded, j, t2);
                if (x < 0) continue;
                if (defined_between(decoded, x, j, t2)) continue;

                // t2 = T ^ F, or t2 = F ^ imm (T the constant imm)
                uint8_t T = 0;
                bool t_const = false, carry_t = false;
                if (decoded[x].opcode == OP_XOR) {
                    if (decoded[x].rs1 == f && decoded[x].rs2 != f) {
                        T = decoded[x].rs2;
                    } else if (decoded[x].rs2 == f && decoded[x].rs1 != f) {
                        T = decoded[x].rs1;
                    } else {
                        continue;
                    }
                    carry_t = T != 0 && (T == t2 || defined_between(decoded, x, k, T));
                } else if (decoded[x].opcode == OP_XORI && decoded[x].rs1 == f) {
                    t_const = true;
                } else {
                    continue;
                }
                // F is read at the XOR as the inner XOR read it
                if (f == t2 || defined_between(decoded, x, k, f)) continue;

                int i0 = last_def_before(decoded, s, c);
                uint8_t cond;
                if (i0 < 0 || !setcc_to_cond(decoded[i0].opcode, &cond))
                    continue;
                if (decoded[i0].format != FMT_R) continue;
                if (defined_between(decoded, i0, s, c)) continue;

                uint8_t a = decoded[i0].rs1, b = decoded[i0].rs2;
                bool carry_a = a != 0 && (c == a || defined_between(decoded, i0, k, a));
                bool carry_b = b != 0 && (c == b || defined_between(decoded, i0, k, b));
                // The window opens at the setcc or the inner XOR, whichever
                // is first: a loop that re-runs the setcc but not the inner
                // XOR leaves t2 holding an earlier T ^ F
                int first = x < i0 ? x : i0;
                if ((carry_a || carry_b || carry_t) && first <= carry_busy_until)
                    continue;

                bool backedge_splits = false;
                for (int t = 0; t < ctx->backedge_target_count; t++) {
                    uint32_t tpc = ctx->backedge_targets[t];
                    if (tpc > start_pc + (uint32_t)first * 4u &&
                        tpc <= start_pc + (uint32_t)k * 4u) {
                        backedge_splits = true;
                        break;
                    }
                }
                if (backedge_splits) continue;

                if (carry_a || carry_b || carry_t) carry_busy_until = k;
                int n = ctx->select_fuse_count++;
                ctx->select_fuse[n].xor_pc  = start_pc + (uint32_t)k * 4u;
                ctx->select_fuse[n].carry_pc = start_pc + (uint32_t)i0 * 4u;
                ctx->select_fuse[n].carry_a = carry_a;
                ctx->select_fuse[n].carry_b = carry_b;
                ctx->select_fuse[n].rd      = fx->rd;
                ctx->select_fuse[n].rT      = T;
                ctx->select_fuse[n].t_recover = 0;
                ctx->select_fuse[n].carry_t = carry_t;
                ctx->select_fuse[n].carry_t_pc = start_pc + (uint32_t)x * 4u;
                ctx->select_fuse[n].t_const = t_const;
                ctx->select_fuse[n].t_imm = (uint32_t)decoded[x].imm;
                ctx->select_fuse[n].rF      = f;
                ctx->select_fuse[n].cmp_rs1 = a;
                ctx->select_fuse[n].cmp_rs2 = b;
                ctx->select_fuse[n].cond    = cond;
                goto next_xor;
            }
        }
        next_xor:;
    }
}

// Copy a guest register's current value into a carrier.  A pending write
// of it is read where it waits and left waiting for its own reader.
static void select_carry_one(translate_ctx_t *ctx, uint8_t reg, a64_reg_t dst) {
    pending_write_t *pw = &ctx->pending_write;
    if (pw->valid && pw->guest_reg == reg) {
        emit_mov_w32_w32(&ctx->emit, dst, pw->host_reg);
        return;
    }
    a64_reg_t h = resolve_src(ctx, reg, dst);
    if (h != dst) emit_mov_w32_w32(&ctx->emit, dst, h);
}

// Before the setcc (and the inner XOR) of a carrying window: copy the
// values the window destroys into their carriers.
static void select_carry_copy(translate_ctx_t *ctx) {
    for (int n = 0; n < ctx->select_fuse_count; n++) {
        if (ctx->select_fuse[n].carry_pc == ctx->guest_pc) {
            if (ctx->select_fuse[n].carry_a)
                select_carry_one(ctx, ctx->select_fuse[n].cmp_rs1, SELECT_CARRY_A);
            if (ctx->select_fuse[n].carry_b)
                select_carry_one(ctx, ctx->select_fuse[n].cmp_rs2, SELECT_CARRY_B);
        }
        if (ctx->select_fuse[n].carry_t && ctx->select_fuse[n].carry_t_pc == ctx->guest_pc)
            select_carry_one(ctx, ctx->select_fuse[n].rT, SELECT_CARRY_T);
    }
}

// Pre-scan block: tally register usage, dead temporary analysis, back-edge detection,
// and select top-used guest registers for caching in host callee-saved registers.
static bool is_backedge_target(translate_ctx_t *ctx, uint32_t pc);
static void reg_alloc_prescan(translate_ctx_t *ctx, uint32_t start_pc) {
    uint32_t use_count[32] = {0};

    memset(ctx->dead_temp_skip, 0, sizeof(ctx->dead_temp_skip));
    ctx->loop_written_regs = 0;
    ctx->backedge_target_count = 0;
    ctx->has_backedge = false;
    ctx->backedge_target_pc = 0;

    decoded_inst_t decoded[MAX_BLOCK_INSTS];
    uint32_t pc = start_pc;
    int inst_count = 0;

    while (inst_count < MAX_BLOCK_INSTS) {
        if (pc >= ctx->cpu->code_limit || (ctx->cpu->code_limit - pc) < 4)
            break;

        uint32_t raw = *(uint32_t *)(ctx->cpu->mem_base + pc);
        decoded_inst_t inst = decode_instruction(raw);
        decoded[inst_count] = inst;

        // Tally register usage (skip r0)
        switch (inst.format) {
            case FMT_R:
                if (inst.rd != 0)  use_count[inst.rd]++;
                if (inst.rs1 != 0) use_count[inst.rs1]++;
                if (inst.rs2 != 0) use_count[inst.rs2]++;
                break;
            case FMT_I:
                if (inst.rd != 0)  use_count[inst.rd]++;
                if (inst.rs1 != 0) use_count[inst.rs1]++;
                break;
            case FMT_S:
                if (inst.rs1 != 0) use_count[inst.rs1]++;
                if (inst.rs2 != 0) use_count[inst.rs2]++;
                break;
            case FMT_B:
                if (inst.rs1 != 0) use_count[inst.rs1]++;
                if (inst.rs2 != 0) use_count[inst.rs2]++;
                break;
            case FMT_U:
                if (inst.rd != 0) use_count[inst.rd]++;
                break;
            case FMT_J:
                if (inst.rd != 0) use_count[inst.rd]++;
                break;
        }

        // Stop at block-ending instructions
        bool is_block_end = false;
        switch (inst.opcode) {
            case OP_JAL:
                is_block_end = true;
                break;
            case OP_JALR:
            case OP_HALT: case OP_DEBUG: case OP_YIELD:
                is_block_end = true;
                break;
            case OP_BEQ: case OP_BNE: case OP_BLT: case OP_BGE:
            case OP_BLTU: case OP_BGEU:
                // For superblock mode, forward branches continue on fall-through
                if (ctx->superblock_enabled && inst.imm > 0) {
                    // Continue scanning fall-through (mirrors superblock heuristic)
                } else {
                    // Detect in-block back-edge: backward branch targeting within this block
                    if (inst.imm < 0 && ctx->reg_cache_enabled) {
                        uint32_t target = pc + 4 + inst.imm;
                        if (target >= start_pc) {
                            ctx->has_backedge = true;
                            ctx->backedge_target_pc = target;
                            bool seen = false;
                            for (int i = 0; i < ctx->backedge_target_count; i++) {
                                if (ctx->backedge_targets[i] == target) {
                                    seen = true;
                                    break;
                                }
                            }
                            if (!seen && ctx->backedge_target_count < MAX_BLOCK_INSTS) {
                                ctx->backedge_targets[ctx->backedge_target_count++] = target;
                            }

                            // Compute registers written in the loop body
                            // NOTE: this linear index formula is only valid
                            // because OP_JAL ends the block above, keeping pc and
                            // the decoded[] index in lockstep. The x86-64 twin
                            // inlines forward JALs and therefore must look the
                            // target up by pc instead — see translate.c and
                            // ISSUES.md #14. If JAL inlining is ever added here,
                            // this must become a pc lookup too, or
                            // loop_written_regs silently comes back empty.
                            uint32_t target_idx = (target - start_pc) / 4;
                            for (int k = (int)target_idx; k <= inst_count; k++) {
                                uint8_t wr = 0;
                                switch (decoded[k].format) {
                                    case FMT_R: case FMT_I: case FMT_U: case FMT_J:
                                        wr = decoded[k].rd; break;
                                    default: break;
                                }
                                if (wr != 0) ctx->loop_written_regs |= (1u << wr);
                                if (wr != 0 && wr < 31 && op_writes_rd_pair(decoded[k].opcode))
                                    ctx->loop_written_regs |= (1u << (wr + 1));
                            }
                        }
                    }
                    is_block_end = true;
                }
                break;
            default:
                break;
        }
        if (is_block_end) {
            inst_count++;
            break;
        }

        pc += 4;
        inst_count++;
    }

    // Recognize canonical mask-selects for CMP+CSEL fusion
    select_idiom_scan(ctx, decoded, inst_count, start_pc);

    // Dead temporary elimination: backward liveness scan.
    //
    // The "dead temp" optimization (can_skip_store) lets us avoid emitting a
    // memory STR when a guest reg is written, read once, then overwritten
    // within the block — the value lives only in the host scratch. But this
    // analysis only counts in-block reads. In superblock mode, forward
    // conditional branches are deferred as side exits that can leave the
    // block at any point. If a side exit fires between our "skipped" write
    // and the in-block overwrite, control transfers to a chained block that
    // reloads from memory — and finds the stale pre-write value.
    //
    // To stay correct, treat each forward conditional branch (FMT_B, imm > 0)
    // as a conservative "live" point during the backward scan: bump every
    // register's read count above the dead-temp threshold, so any write
    // before the branch can't be marked skippable. Without this, e.g.
    // dtoa_strtod's "addi r15, fp, -96; stw r15, ...; ...; beq ...; ...;
    // addi r15, fp, -96 (overwrite)" pattern looks like a dead temp because
    // the in-block overwrite happens after the BEQ — but the BEQ-taken path
    // never reaches the overwrite, so memory's r15 must be written.
    {
        int read_count_before_write[32];
        for (int r = 0; r < 32; r++)
            read_count_before_write[r] = 2;  // Conservative: assume live at block end

        for (int i = inst_count - 1; i >= 0; i--) {
            decoded_inst_t *dinst = &decoded[i];
            uint8_t wr = 0;
            uint8_t r1 = 0, r2 = 0;

            switch (dinst->format) {
                case FMT_R: wr = dinst->rd; r1 = dinst->rs1; r2 = dinst->rs2; break;
                case FMT_I: wr = dinst->rd; r1 = dinst->rs1; break;
                case FMT_S: r1 = dinst->rs1; r2 = dinst->rs2; break;
                case FMT_B: r1 = dinst->rs1; r2 = dinst->rs2; break;
                case FMT_U: wr = dinst->rd; break;
                case FMT_J: wr = dinst->rd; break;
            }

            // Forward conditional branch in superblock mode → potential side
            // exit. Conservatively keep all registers live across it.
            if (dinst->format == FMT_B && ctx->superblock_enabled && dinst->imm > 0) {
                for (int r = 1; r < 32; r++) {
                    if (read_count_before_write[r] < 2) read_count_before_write[r] = 2;
                }
            }

            if (wr != 0) {
                ctx->dead_temp_skip[i] = (read_count_before_write[wr] <= 1);
                read_count_before_write[wr] = 0;
                // a pair result overwrites rd+1 as well
                if (wr < 31 && op_writes_rd_pair(dinst->opcode))
                    read_count_before_write[wr + 1] = 0;
            }

            if (r1 != 0) read_count_before_write[r1]++;
            if (r2 != 0) read_count_before_write[r2]++;
            // A function tier counter before this instruction (S32_FTIER=jit)
            // may leave the block there: every register is live at it, as
            // at a side exit
            if (dbt_ftier_count_at && i > 0) {
                uint32_t ipc = start_pc + 4u * (uint32_t)i;
                if (dbt_ftier_count_at(ipc) || dbt_ftier_count_in(ipc))
                    for (int r = 1; r < 32; r++)
                        if (read_count_before_write[r] < 2) read_count_before_write[r] = 2;
            }
            // A fused select reads its compare operands (those not
            // carried) and a direct T again at its XOR, beyond what the
            // XOR itself names: a write of one of them read only by the
            // setcc is not dead (isafuzz seed 324, Stage 1)
            for (int n = 0; n < ctx->select_fuse_count; n++) {
                if (ctx->select_fuse[n].xor_pc != start_pc + (uint32_t)i * 4u) continue;
                if (!ctx->select_fuse[n].carry_a && ctx->select_fuse[n].cmp_rs1)
                    read_count_before_write[ctx->select_fuse[n].cmp_rs1]++;
                if (!ctx->select_fuse[n].carry_b && ctx->select_fuse[n].cmp_rs2)
                    read_count_before_write[ctx->select_fuse[n].cmp_rs2]++;
                if (!ctx->select_fuse[n].carry_t && !ctx->select_fuse[n].t_const &&
                    ctx->select_fuse[n].rT)
                    read_count_before_write[ctx->select_fuse[n].rT]++;
            }
            // ...and a pair operand reads rs+1, which the instruction does
            // not name: without this an FLE.D reading r25 as rs2+1 let the
            // store of r25 before it be skipped (isafuzz seed 2813)
            if (dinst->format == FMT_R) {
                if (r1 != 0 && r1 < 31 && op_reads_rs1_pair(dinst->opcode))
                    read_count_before_write[r1 + 1]++;
                if (r2 != 0 && r2 < 31 && op_reads_rs2_pair(dinst->opcode))
                    read_count_before_write[r2 + 1]++;
            }
        }
    }

    // Select top-N guest registers for caching (only when reg_cache_enabled)
    if (ctx->reg_cache_enabled) {
        // 7 usable slots (slot 7 = A64_NOREG, skip)
        for (int s = 0; s < REG_ALLOC_SLOTS; s++) {
            if (reg_alloc_hosts[s] == A64_NOREG) break;
            int best = -1;
            uint32_t best_count = 0;
            for (int r = 1; r < 32; r++) {
                if (use_count[r] > best_count) {
                    best_count = use_count[r];
                    best = r;
                }
            }
            if (best < 0 || best_count == 0) break;

            ctx->reg_alloc[s].guest_reg = (uint8_t)best;
            ctx->reg_alloc[s].dirty = false;
            ctx->reg_alloc_map[best] = (int8_t)s;
            use_count[best] = 0;  // Remove from consideration
        }
    }
}

// Emit prologue: load allocated guest registers into host callee-saved registers
static void reg_alloc_emit_prologue(translate_ctx_t *ctx) {
    emit_ctx_t *e = &ctx->emit;
    for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
        if (ctx->reg_alloc[i].guest_reg <= 0) continue;
        // LDR Wd, [X20, #offset]
        emit_ldr_w32_imm(e, reg_alloc_hosts[i], W20,
                         GUEST_REG_OFFSET(ctx->reg_alloc[i].guest_reg));
    }
}

// Constant propagation helpers
static inline void const_prop_reset(translate_ctx_t *ctx) {
    for (int i = 0; i < 32; i++)
        ctx->reg_constants[i].valid = false;
    ctx->reg_constants[0].valid = true;
    ctx->reg_constants[0].value = 0;
}

// At a back-edge target, only invalidate constants for registers actually
// written inside the loop body — loop-invariant registers (e.g., a counter
// limit or a known-zero comparison register) keep their tracked values, which
// lets fusions like SUBS-then-B.cond fire on counter loops where the compare
// is against a register that holds a constant.
static inline void const_prop_reset_loop_written(translate_ctx_t *ctx) {
    for (int r = 1; r < 32; r++) {
        if (ctx->loop_written_regs & (1u << r)) {
            ctx->reg_constants[r].valid = false;
        }
    }
}

// Bounds check elimination helpers
static inline void bounds_elim_reset(translate_ctx_t *ctx) {
    ctx->validated_range_count = 0;
}

static void bounds_elim_invalidate(translate_ctx_t *ctx, uint8_t guest_reg) {
    for (int i = 0; i < ctx->validated_range_count; i++) {
        if (ctx->validated_ranges[i].guest_reg == guest_reg) {
            ctx->validated_ranges[i] = ctx->validated_ranges[--ctx->validated_range_count];
            i--;
        }
    }
}

static int bounds_elim_lookup(translate_ctx_t *ctx, uint8_t base_reg,
                              int32_t offset, uint32_t access_size,
                              bool is_store) {
    if (base_reg == 0) return 0;
    uint32_t access_lo = (uint32_t)offset;
    uint32_t access_hi = (uint32_t)offset + access_size;
    for (int i = 0; i < ctx->validated_range_count; i++) {
        if (ctx->validated_ranges[i].guest_reg == base_reg) {
            if (access_lo >= ctx->validated_ranges[i].lo_offset &&
                access_hi <= ctx->validated_ranges[i].hi_end) {
                if (!is_store) return 2;
                if (ctx->validated_ranges[i].is_store_ok) return 2;
                return 1;
            }
        }
    }
    return 0;
}

static void bounds_elim_record(translate_ctx_t *ctx, uint8_t base_reg,
                               int32_t offset, uint32_t access_size,
                               bool is_store) {
    if (base_reg == 0) return;
    uint32_t new_lo = (uint32_t)offset;
    uint32_t new_hi = (uint32_t)offset + access_size;

    for (int i = 0; i < ctx->validated_range_count; i++) {
        if (ctx->validated_ranges[i].guest_reg == base_reg) {
            if (new_lo < ctx->validated_ranges[i].lo_offset)
                ctx->validated_ranges[i].lo_offset = new_lo;
            if (new_hi > ctx->validated_ranges[i].hi_end)
                ctx->validated_ranges[i].hi_end = new_hi;
            if (is_store)
                ctx->validated_ranges[i].is_store_ok = true;
            return;
        }
    }
    if (ctx->validated_range_count < MAX_VALIDATED_RANGES) {
        int idx = ctx->validated_range_count++;
        ctx->validated_ranges[idx].guest_reg = base_reg;
        ctx->validated_ranges[idx].lo_offset = new_lo;
        ctx->validated_ranges[idx].hi_end = new_hi;
        ctx->validated_ranges[idx].is_store_ok = is_store;
    }
}

static inline bool is_backedge_target(translate_ctx_t *ctx, uint32_t pc) {
    if (!ctx->has_backedge) return false;
    for (int i = 0; i < ctx->backedge_target_count; i++) {
        if (ctx->backedge_targets[i] == pc) return true;
    }
    return false;
}

// Look up host code offset for a guest PC within the current block.
// Returns the host offset, or (size_t)-1 if not found.
static size_t pc_map_lookup(translate_ctx_t *ctx, uint32_t guest_pc) {
    for (int i = 0; i < ctx->pc_map_count; i++) {
        if (ctx->pc_map[i].guest_pc == guest_pc)
            return ctx->pc_map[i].host_offset;
    }
    return (size_t)-1;
}

// Stats counter for SUBS/ANDS-then-B.cond fusion
uint32_t flag_branch_fusion_count = 0;

// AArch64 S-bit OR-masks for converting ALU instructions to flag-setting.
//   ADD/SUB family (immediate or shifted-register): bit 29 = S
//   AND/BIC (logical): opc field bits 29-30; AND opc=00 → ANDS opc=11
#define A64_S_BIT_ADDSUB  0x20000000u
#define A64_S_BIT_LOGICAL 0x60000000u

// Record that the just-emitted ALU instruction can be promoted to flag-setting
// to fuse with a subsequent CMP-vs-zero + B.cond. Caller invokes this after the
// emit so emit_offset() points at the byte AFTER the 4-byte ALU instruction.
static inline void set_pending_flags(translate_ctx_t *ctx, uint8_t dst_guest_reg,
                                     uint32_t s_bit_mask) {
    ctx->pending_flags.valid = true;
    ctx->pending_flags.host_offset = emit_offset(&ctx->emit) - 4;
    ctx->pending_flags.dst_guest_reg = dst_guest_reg;
    ctx->pending_flags.s_bit_mask = s_bit_mask;
}

// Returns true if `guest_reg` is known to hold the constant zero (either it's
// the hard-wired r0 or constant-propagation tracked it as 0).
static inline bool is_known_zero(translate_ctx_t *ctx, uint8_t guest_reg) {
    if (guest_reg == 0) return true;
    return ctx->reg_constants[guest_reg].valid &&
           ctx->reg_constants[guest_reg].value == 0;
}

// Try to fuse a pending flag-setting ALU op with this branch. Returns true if
// the fusion fired: caller should skip emitting any explicit CMP and go
// directly to B.cond emission. The pending ALU instruction has been patched
// in place to set flags.
static bool try_pending_flags_fusion(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2) {
    if (!ctx->pending_flags.valid) {
        if (DBT_TRACE) fprintf(stderr, "  [flags-fuse] miss: not valid\n");
        return false;
    }
    // Was the pending ALU the most recent emit? If anything else was emitted
    // since (e.g., a deferred flush), the offsets won't match.
    if (emit_offset(&ctx->emit) != ctx->pending_flags.host_offset + 4) {
        if (DBT_TRACE) fprintf(stderr, "  [flags-fuse] miss: offset %zu != %zu+4\n",
                emit_offset(&ctx->emit), ctx->pending_flags.host_offset);
        ctx->pending_flags.valid = false;
        return false;
    }

    uint8_t fd = ctx->pending_flags.dst_guest_reg;
    bool match = false;
    if (rs1 == fd && is_known_zero(ctx, rs2)) match = true;
    else if (rs2 == fd && is_known_zero(ctx, rs1)) match = true;
    if (!match) {
        if (DBT_TRACE) fprintf(stderr, "  [flags-fuse] miss: rs1=%d rs2=%d fd=%d zero1=%d zero2=%d\n",
                rs1, rs2, fd, is_known_zero(ctx, rs1), is_known_zero(ctx, rs2));
        return false;
    }

    // Patch the ALU instruction: OR-in the S-bit mask. SUB → SUBS, AND → ANDS.
    uint32_t *inst = a64_patch_ptr(&ctx->emit, ctx->pending_flags.host_offset);
    *inst |= ctx->pending_flags.s_bit_mask;
    ctx->pending_flags.valid = false;
    flag_branch_fusion_count++;
    if (DBT_TRACE) fprintf(stderr, "  [flags-fuse] HIT at off %zu, dst=r%d\n",
            ctx->pending_flags.host_offset, fd);
    return true;
}

// ============================================================================
// Pending write management (dead temporary elimination)
// ============================================================================

static inline void flush_pending_write(translate_ctx_t *ctx) {
    pending_write_t *pw = &ctx->pending_write;
    if (!pw->valid) return;
    // STR Wd, [X20, #offset]
    emit_str_w32_imm(&ctx->emit, pw->host_reg,
                     W20, GUEST_REG_OFFSET(pw->guest_reg));
    pw->valid = false;
    ctx->emit.rax_pending = false;
}

// ============================================================================
// Compare-Branch Fusion: pending condition management
// ============================================================================

// Invert an AArch64 condition code (flip bit 0)
static inline a64_cond_t invert_cond(a64_cond_t cond) {
    return (a64_cond_t)(cond ^ 1);
}

// Map comparison opcode to AArch64 condition code
static a64_cond_t cmp_opcode_to_cond(uint8_t opcode) {
    switch (opcode) {
        case OP_SLT:  case OP_SLTI:  return COND_LT;
        case OP_SLTU: case OP_SLTIU: return COND_LO;
        case OP_SEQ:  return COND_EQ;
        case OP_SNE:  return COND_NE;
        case OP_SGT:  return COND_GT;
        case OP_SGTU: return COND_HI;
        case OP_SLE:  return COND_LE;
        case OP_SLEU: return COND_LS;
        case OP_SGE:  return COND_GE;
        case OP_SGEU: return COND_HS;
        default:      return COND_AL;
    }
}

// Look ahead: can the comparison result be fused with the next branch?
// Pattern: Sxx rd, rs1, rs2; BEQ/BNE rd, r0, target
static bool can_fuse_with_next(translate_ctx_t *ctx, uint8_t rd) {
    dbt_cpu_state_t *cpu = ctx->cpu;
    uint32_t next_pc = ctx->guest_pc + 4;

    if (next_pc + 4 > cpu->code_limit) return false;

    uint32_t raw = *(uint32_t *)(cpu->mem_base + next_pc);
    uint8_t opcode = raw & 0x7F;

    // Only BEQ and BNE can be fused
    if (opcode != OP_BEQ && opcode != OP_BNE) return false;

    uint8_t rs1 = (raw >> 15) & 0x1F;
    uint8_t rs2 = (raw >> 20) & 0x1F;

    // Pattern: Bxx rd, r0, target (testing comparison result against zero)
    return (rs1 == rd && rs2 == 0) || (rs2 == rd && rs1 == 0);
}

// Materialize a deferred comparison into its destination register.
// Emits CMP + CSET + store. On AArch64, none of these modify flags,
// but we only call this when the comparison is NOT being fused with a branch.
static void materialize_pending_cond(translate_ctx_t *ctx) {
    if (!ctx->pending_cond.valid) return;

    emit_ctx_t *e = &ctx->emit;
    uint8_t opcode = ctx->pending_cond.opcode;
    uint8_t rd = ctx->pending_cond.rd;
    uint8_t c_rs1 = ctx->pending_cond.rs1;
    uint8_t c_rs2 = ctx->pending_cond.rs2;
    bool rs2_is_imm = ctx->pending_cond.rs2_is_imm;
    int32_t imm = ctx->pending_cond.imm;

    // Clear valid BEFORE emitting to avoid re-entrant flush
    ctx->pending_cond.valid = false;

    // Emit the comparison
    a64_reg_t s1 = resolve_src(ctx, c_rs1, W0);

    if (rs2_is_imm) {
        if (imm >= 0 && (uint32_t)imm < 4096) {
            emit_cmp_w32_imm(e, s1, (uint32_t)imm);
        } else if (imm < 0 && (uint32_t)(-imm) < 4096) {
            emit_cmn_w32_imm(e, s1, (uint32_t)(-imm));
        } else {
            emit_mov_w32_imm32(e, W1, (uint32_t)imm);
            emit_cmp_w32_w32(e, s1, W1);
        }
    } else {
        a64_reg_t s2 = resolve_src(ctx, c_rs2, W1);
        emit_cmp_w32_w32(e, s1, s2);
    }

    // Emit CSET + store
    a64_cond_t cond = cmp_opcode_to_cond(opcode);
    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        emit_cset_w32(e, hd, cond);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_cset_w32(e, W0, cond);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

static inline void flush_pending_cond(translate_ctx_t *ctx) {
    materialize_pending_cond(ctx);
}

// Flush all dirty cached registers to memory, plus pending write/cond.
static void reg_cache_flush(translate_ctx_t *ctx) {
    flush_pending_cond(ctx);
    flush_pending_write(ctx);
    if (!ctx->reg_cache_enabled) return;
    emit_ctx_t *e = &ctx->emit;
    for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
        if (ctx->reg_alloc[i].guest_reg <= 0 || !ctx->reg_alloc[i].dirty) continue;
        // STR Wd, [X20, #offset]
        emit_str_w32_imm(e, reg_alloc_hosts[i], W20,
                         GUEST_REG_OFFSET(ctx->reg_alloc[i].guest_reg));
        // NOTE: Do NOT clear dirty here! Multiple code paths (branch taken/fall-through)
        // all call flush, but only one executes at runtime. Each path must emit its own.
    }
}

// INVARIANT: the AArch64 register cache assigns guest->slot mappings once in
// reg_alloc_prescan() and NEVER reassigns or evicts a slot mid-block. The
// in-block back-edge optimization and the deferred-side-exit snapshots rely
// on this: a back-edge re-enters earlier emitted code that assumes the
// prescan mapping. If mid-block eviction is ever introduced, those paths need
// the stability machinery the x86-64 translate.c uses (backedge_snapshot).
// A dead evictor helper (flush_cached_host_regs) was removed here 2026-07-09.

void dbt_set_emit_trace(bool enabled, bool has_pc_filter, uint32_t pc) {
    a64_emit_trace_enabled = enabled;
    a64_emit_trace_pc_has_filter = has_pc_filter;
    a64_emit_trace_pc = pc;
}

static void a64_dump_emitted_block(translate_ctx_t *ctx, void *entry) {
    if (!a64_emit_trace_enabled) return;
    if (a64_emit_trace_pc_has_filter && ctx->block_start_pc != a64_emit_trace_pc) return;

    uint32_t *words = (uint32_t *)entry;
    int count = (int)(ctx->emit.offset / 4);
    fprintf(stderr, "A64 emit block pc=0x%08X bytes=%d\n",
            ctx->block_start_pc, (int)ctx->emit.offset);
    for (int i = 0; i < count; i++) {
        fprintf(stderr, "  %04X: %08X\n", i * 4, words[i]);
    }
}

// ============================================================================
// Guest register load/store (with optional register caching)
// ============================================================================

// Load guest register into AArch64 register (handles r0 = 0)
void emit_load_guest_reg(translate_ctx_t *ctx, a64_reg_t dst, uint8_t guest_reg) {
    emit_ctx_t *e = &ctx->emit;
    pending_write_t *pw = &ctx->pending_write;

    if (guest_reg == 0) {
        // r0 is always 0
        if (pw->valid && dst == pw->host_reg) {
            flush_pending_write(ctx);
        }
        // MOVZ Wd, #0
        emit_movz_w32(e, dst, 0, 0);
        return;
    }

    // Dead temporary elimination: check pending write
    if (pw->valid) {
        if (guest_reg == pw->guest_reg) {
            // Value is already in pending.host_reg
            a64_reg_t preg = pw->host_reg;
            if (!pw->can_skip_store) {
                // Level 1: still need memory store for later reads
                emit_str_w32_imm(e, preg, W20, GUEST_REG_OFFSET(guest_reg));
            }
            pw->valid = false;
            ctx->emit.rax_pending = false;
            if (dst != preg) {
                emit_mov_w32_w32(e, dst, preg);
            }
            ctx->reg_cache_hits++;
            return;
        }
        if (dst == pw->host_reg) {
            // About to clobber the pending register — flush first
            flush_pending_write(ctx);
        }
    }

    // Register caching: check if guest_reg is in a cached host register
    if (ctx->reg_cache_enabled) {
        int8_t slot = ctx->reg_alloc_map[guest_reg];
        if (slot >= 0) {
            ctx->reg_cache_hits++;
            a64_reg_t host_reg = reg_alloc_hosts[slot];
            if (dst != host_reg) {
                emit_mov_w32_w32(e, dst, host_reg);
            }
            return;
        }
        ctx->reg_cache_misses++;
    }

    // Load from CPU state: LDR Wd, [X20, #offset]
    emit_ldr_w32_imm(e, dst, W20, GUEST_REG_OFFSET(guest_reg));
}

// Store AArch64 register to guest register (handles r0 = discard)
void emit_store_guest_reg(translate_ctx_t *ctx, uint8_t guest_reg, a64_reg_t src) {
    emit_ctx_t *e = &ctx->emit;
    pending_write_t *pw = &ctx->pending_write;
    if (guest_reg == 0) return;

    // Constant propagation: non-constant write invalidates known value
    ctx->reg_constants[guest_reg].valid = false;
    bounds_elim_invalidate(ctx, guest_reg);

    // Discard pending write for same register
    if (pw->valid && pw->guest_reg == guest_reg) {
        pw->valid = false;
        ctx->emit.rax_pending = false;
    }

    // Register caching: if allocated, move into host register and mark dirty
    if (ctx->reg_cache_enabled) {
        int8_t slot = ctx->reg_alloc_map[guest_reg];
        if (slot >= 0) {
            ctx->reg_cache_hits++;
            a64_reg_t host_reg = reg_alloc_hosts[slot];
            if (src != host_reg) {
                emit_mov_w32_w32(e, host_reg, src);
            }
            ctx->reg_alloc[slot].dirty = true;
            return;
        }
    }

    // Dead temporary elimination: defer W0 stores as pending writes
    if (src == W0) {
        flush_pending_write(ctx);
        pw->guest_reg = guest_reg;
        pw->host_reg = W0;
        pw->valid = true;
        ctx->emit.rax_pending = true;
        pw->can_skip_store = ctx->dead_temp_skip[ctx->current_inst_idx];
        return;
    }

    // Non-W0, non-cached stores — store immediately
    ctx->reg_cache_misses++;
    emit_str_w32_imm(e, src, W20, GUEST_REG_OFFSET(guest_reg));
}

// Store immediate to guest register
void emit_store_guest_reg_imm32(translate_ctx_t *ctx, uint8_t guest_reg, uint32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    pending_write_t *pw = &ctx->pending_write;
    if (guest_reg == 0) return;

    ctx->reg_constants[guest_reg].valid = true;
    ctx->reg_constants[guest_reg].value = imm;
    bounds_elim_invalidate(ctx, guest_reg);

    if (pw->valid && pw->guest_reg == guest_reg) {
        pw->valid = false;
        ctx->emit.rax_pending = false;
    }

    // Register caching: if allocated, load immediate into host register
    if (ctx->reg_cache_enabled) {
        int8_t slot = ctx->reg_alloc_map[guest_reg];
        if (slot >= 0) {
            ctx->reg_cache_hits++;
            emit_mov_w32_imm32(e, reg_alloc_hosts[slot], imm);
            ctx->reg_alloc[slot].dirty = true;
            return;
        }
        ctx->reg_cache_misses++;
    }

    // AArch64: no memory-immediate store — load imm into W1, then store
    // Use W1 to avoid clobbering pending W0
    emit_mov_w32_imm32(e, W1, imm);
    emit_str_w32_imm(e, W1, W20, GUEST_REG_OFFSET(guest_reg));
}

// ============================================================================
// Exit sequences
// ============================================================================

void emit_exit(translate_ctx_t *ctx, exit_reason_t reason, uint32_t next_pc) {
    emit_ctx_t *e = &ctx->emit;

    reg_cache_flush(ctx);

    // Store next PC: MOV W1, #next_pc; STR W1, [X20, #PC_OFFSET]
    emit_mov_w32_imm32(e, W1, next_pc);
    emit_str_w32_imm(e, W1, W20, CPU_PC_OFFSET);

    // Store exit reason: MOV W1, #reason; STR W1, [X20, #EXIT_REASON_OFFSET]
    emit_mov_w32_imm32(e, W1, (uint32_t)reason);
    emit_str_w32_imm(e, W1, W20, CPU_EXIT_REASON_OFFSET);

    // Ensure guest stores are visible before host-side MMIO processing.
    if (reason == EXIT_YIELD || reason == EXIT_HALT) {
        emit_dmb_ishst(e);
    }

    // Return to dispatcher
    emit_ret_lr(e);
}

void emit_exit_with_info(translate_ctx_t *ctx, exit_reason_t reason,
                         uint32_t next_pc, uint32_t info) {
    emit_ctx_t *e = &ctx->emit;

    reg_cache_flush(ctx);

    emit_mov_w32_imm32(e, W1, next_pc);
    emit_str_w32_imm(e, W1, W20, CPU_PC_OFFSET);

    emit_mov_w32_imm32(e, W1, (uint32_t)reason);
    emit_str_w32_imm(e, W1, W20, CPU_EXIT_REASON_OFFSET);

    emit_mov_w32_imm32(e, W1, info);
    emit_str_w32_imm(e, W1, W20, CPU_EXIT_INFO_OFFSET);

    emit_ret_lr(e);
}

// Exit with info from register (e.g., fault address in W0)
static void emit_exit_with_info_reg(translate_ctx_t *ctx, exit_reason_t reason,
                                    uint32_t next_pc, a64_reg_t info_reg) {
    emit_ctx_t *e = &ctx->emit;

    reg_cache_flush(ctx);

    emit_mov_w32_imm32(e, W1, next_pc);
    emit_str_w32_imm(e, W1, W20, CPU_PC_OFFSET);

    emit_mov_w32_imm32(e, W1, (uint32_t)reason);
    emit_str_w32_imm(e, W1, W20, CPU_EXIT_REASON_OFFSET);

    // Store info register (may be W0 or other)
    emit_str_w32_imm(e, info_reg, W20, CPU_EXIT_INFO_OFFSET);

    emit_ret_lr(e);
}

// ============================================================================
// Chained exit (Stage 1: always return to dispatcher)
// ============================================================================

static void emit_exit_chained(translate_ctx_t *ctx, uint32_t target_pc, int exit_idx) {
    emit_ctx_t *e = &ctx->emit;
    (void)exit_idx;

    reg_cache_flush(ctx);

    // Store target PC
    emit_mov_w32_imm32(e, W1, target_pc);
    emit_str_w32_imm(e, W1, W20, CPU_PC_OFFSET);

    if (ctx->cache == NULL || paranoid_mode) {
        // Stage 1/paranoid: always return to C dispatcher so shadow verification
        // can run after each translated guest block.
        emit_mov_w32_imm32(e, W1, EXIT_BRANCH);
        emit_str_w32_imm(e, W1, W20, CPU_EXIT_REASON_OFFSET);
        emit_ret_lr(e);
        return;
    }

    // Stage 2: chain to target if already translated
    // In paranoid/no-chain mode, skip direct chaining — always go through
    // shared_branch_exit so every block exit returns to the C dispatch loop.
    translated_block_t *target = (paranoid_mode || dbt_no_chain) ? NULL
                                               : cache_lookup(ctx->cache, target_pc);

    if (target && target->host_code) {
        // Target already translated - emit direct B
        int64_t rel = (int64_t)((uint8_t *)target->host_code - emit_ptr(e));
        emit_b(e, (int32_t)rel);

        if (ctx->block && exit_idx < MAX_BLOCK_EXITS) {
            cache_record_exit(ctx->cache, ctx->block, exit_idx, target_pc,
                              emit_ptr(e) - 4);  // patch_site is the B instruction
            ctx->block->exits[exit_idx].chained = true;
        }
    } else {
        // Target not yet translated — probe compact table first, then
        // fall back to shared_branch_exit.  The PATCH SITE is the probe's
        // first instruction, not the fallback B after it: when the target is
        // translated later, cache_patch_jmp rewrites that instruction into a
        // direct B and the probe becomes dead code.  Recording the fallback
        // instead left every edge whose target came second paying the probe
        // (8 instructions and an indirect BR) for the life of the process --
        // measured 2026-09-13 as the whole of the branch kernel's gap to the
        // riscv sibling (ISSUES.md).
        uint8_t *probe_head = emit_ptr(e);
        uint32_t hash_offset = compact_hash(target_pc) << 4;

        // Compute entry pointer: X2 = X22 + hash_offset
        emit_mov_w32_imm32(e, W1, hash_offset);
        emit_add_x64_x64_w32_uxtw(e, W2, W22, W1);    // X2 = &compact_table[hash]

        // Compare entry.guest_pc with target_pc
        emit_ldr_w32_imm(e, W4, W2, 0);                // W4 = entry.guest_pc
        emit_mov_w32_imm32(e, W1, target_pc);
        emit_cmp_w32_w32(e, W4, W1);                   // match?

        // B.NE miss
        size_t bne_miss = emit_offset(e);
        emit_b_cond(e, COND_NE, 0);                    // patch later

        // Hit: jump to native_code
        emit_ldr_x64_imm(e, W4, W2, 8);                // X4 = entry.native_code
        emit_br(e, W4);                                 // BR X4

        // miss:
        {
            size_t here = emit_offset(e);
            int32_t rel = (int32_t)(here - bne_miss);
            uint32_t *inst = a64_patch_ptr(e, bne_miss);
            int32_t imm19 = rel >> 2;
            *inst = (*inst & ~(0x7FFFF << 5)) | ((imm19 & 0x7FFFF) << 5);
        }

        // Fall through to shared_branch_exit (the unpatched path's miss exit)
        uint8_t *miss_site = emit_ptr(e);
        int64_t rel = (int64_t)(ctx->cache->shared_branch_exit - miss_site);
        emit_b(e, (int32_t)rel);

        if (ctx->block && exit_idx < MAX_BLOCK_EXITS) {
            cache_record_exit(ctx->cache, ctx->block, exit_idx, target_pc, probe_head);
            cache_record_pending_chain(ctx->cache, ctx->block, exit_idx, target_pc);
        }
    }
}

// ============================================================================
// Compact chained exit (for superblock deferred side exits)
// Same as emit_exit_chained() but WITHOUT reg_cache_flush() — caller already
// flushed from the register allocation snapshot.
// ============================================================================

static void emit_exit_chained_compact(translate_ctx_t *ctx, uint32_t target_pc, int exit_idx) {
    emit_ctx_t *e = &ctx->emit;

    // Store target PC
    emit_mov_w32_imm32(e, W1, target_pc);
    emit_str_w32_imm(e, W1, W20, CPU_PC_OFFSET);

    if (ctx->cache == NULL || paranoid_mode) {
        // Stage 1/paranoid: always return to C dispatcher so shadow verification
        // can run after each translated guest block.
        emit_mov_w32_imm32(e, W1, EXIT_BRANCH);
        emit_str_w32_imm(e, W1, W20, CPU_EXIT_REASON_OFFSET);
        emit_ret_lr(e);
        return;
    }

    // Stage 2+: chain to target if already translated
    translated_block_t *target = (paranoid_mode || dbt_no_chain) ? NULL
                                               : cache_lookup(ctx->cache, target_pc);

    if (target && target->host_code) {
        // Target already translated - emit direct B
        int64_t rel = (int64_t)((uint8_t *)target->host_code - emit_ptr(e));
        emit_b(e, (int32_t)rel);

        if (ctx->block && exit_idx < MAX_BLOCK_EXITS) {
            cache_record_exit(ctx->cache, ctx->block, exit_idx, target_pc,
                              emit_ptr(e) - 4);
            ctx->block->exits[exit_idx].chained = true;
        }
    } else {
        // Target not yet translated — jump to shared_branch_exit
        uint8_t *patch_site = emit_ptr(e);
        int64_t rel = (int64_t)(ctx->cache->shared_branch_exit - patch_site);
        emit_b(e, (int32_t)rel);

        if (ctx->block && exit_idx < MAX_BLOCK_EXITS) {
            cache_record_exit(ctx->cache, ctx->block, exit_idx, target_pc, patch_site);
            cache_record_pending_chain(ctx->cache, ctx->block, exit_idx, target_pc);
        }
    }
}

// ============================================================================
// Deferred side exit emission (superblock cold stubs)
// Called after the main translation loop to emit out-of-line exit stubs
// for each superblock side exit (taken branch path).
// ============================================================================

static void emit_deferred_side_exits(translate_ctx_t *ctx) {
    emit_ctx_t *e = &ctx->emit;

    for (int i = 0; i < ctx->deferred_exit_count; i++) {
        size_t cold_offset = emit_offset(e);

        // Patch B.cond imm19 to point here
        size_t bcond_off = ctx->deferred_exits[i].jmp_patch_offset;
        int32_t rel = (int32_t)(cold_offset - bcond_off);
        uint32_t *inst = a64_patch_ptr(e, bcond_off);
        int32_t imm19 = rel >> 2;
        *inst = (*inst & ~(0x7FFFF << 5)) | ((imm19 & 0x7FFFF) << 5);

        // Flush pending write from snapshot
        if (ctx->deferred_exits[i].pending_write_valid) {
            emit_str_w32_imm(e, ctx->deferred_exits[i].pending_write_host_reg, W20,
                             GUEST_REG_OFFSET(ctx->deferred_exits[i].pending_write_guest_reg));
        }

        // Flush dirty cached regs from snapshot
        for (int s = 0; s < REG_ALLOC_SLOTS; s++) {
            int8_t g = ctx->deferred_exits[i].snapshot[s].guest_reg;
            if (g <= 0 || !ctx->deferred_exits[i].snapshot[s].dirty) continue;
            emit_str_w32_imm(e, reg_alloc_hosts[s], W20, GUEST_REG_OFFSET(g));
        }

        // Record branch_pc for profiling
        int exit_idx = ctx->deferred_exits[i].exit_idx;
        if (ctx->block && exit_idx < MAX_BLOCK_EXITS) {
            ctx->block->exits[exit_idx].branch_pc = ctx->deferred_exits[i].branch_pc;
        }

        // Emit compact exit (store PC + chain/dispatcher jump)
        emit_exit_chained_compact(ctx, ctx->deferred_exits[i].target_pc, exit_idx);
    }
}

// ============================================================================
// Inline indirect lookup (Stage 3)
// Emits a 4-probe hash lookup directly in generated code for JALR targets.
// Avoids returning to the C dispatcher when the target block is cached.
//
// Structure per probe:
//   [advance index] → load block ptr → CBZ null→miss
//   → load guest_pc → CMP → B.NE → [next probe]
//   → [HIT: flush + LDR host_code + BR]  (exits generated code)
// After all probes: [MISS: flush + store PC + jump to native dispatcher]
// ============================================================================

// Compact direct-mapped lookup table probe (single probe, X22 = compact_table base)
static void emit_inline_lookup(translate_ctx_t *ctx, a64_reg_t target_reg) {
    emit_ctx_t *e = &ctx->emit;

    reg_cache_flush(ctx);

    // Save target in W3 (need it for comparison and fallback)
    if (target_reg != W3) {
        emit_mov_w32_w32(e, W3, target_reg);
    }

    // Store target PC (needed by native_dispatcher on miss)
    emit_str_w32_imm(e, W3, W20, CPU_PC_OFFSET);

    // Compute hash: (target >> 2) & COMPACT_TABLE_MASK
    emit_lsr_w32_imm(e, W1, W3, 2);                          // W1 = target >> 2
    if (!emit_and_w32_imm(e, W1, W1, COMPACT_TABLE_MASK)) {  // W1 &= 0xFFFF
        emit_mov_w32_imm32(e, W2, COMPACT_TABLE_MASK);
        emit_and_w32(e, W1, W1, W2);
    }

    // W1 *= 16 (sizeof(compact_entry_t))
    emit_lsl_w32_imm(e, W1, W1, 4);                          // W1 = hash * 16

    // X2 = &compact_table[hash]
    emit_add_x64_x64_w32_uxtw(e, W2, W22, W1);              // X2 = X22 + W1(UXTW)

    // Compare entry.guest_pc with target
    emit_ldr_w32_imm(e, W4, W2, 0);                          // W4 = entry.guest_pc
    emit_cmp_w32_w32(e, W4, W3);                             // match?

    // B.NE miss
    size_t bne_miss = emit_offset(e);
    emit_b_cond(e, COND_NE, 0);                              // patch later

    // Hit: jump to native_code
    emit_ldr_x64_imm(e, W4, W2, 8);                          // X4 = entry.native_code
    emit_br(e, W4);                                           // BR X4

    // miss:
    {
        size_t here = emit_offset(e);
        int32_t rel = (int32_t)(here - bne_miss);
        uint32_t *inst = a64_patch_ptr(e, bne_miss);
        int32_t imm19 = rel >> 2;
        *inst = (*inst & ~(0x7FFFF << 5)) | ((imm19 & 0x7FFFF) << 5);
    }

    // Fallback: store exit reason + jump to native dispatcher
    emit_mov_w32_imm32(e, W1, EXIT_INDIRECT);
    emit_str_w32_imm(e, W1, W20, CPU_EXIT_REASON_OFFSET);

    if (ctx->cache && ctx->cache->native_dispatcher) {
        int64_t rel = (int64_t)(ctx->cache->native_dispatcher - emit_ptr(e));
        emit_b(e, (int32_t)rel);
    } else {
        emit_ret_lr(e);
    }
}

// ============================================================================
// Return Address Stack (Stage 3 Phase 2)
// ============================================================================

// Push return address onto RAS at JAL call sites (rd == REG_LR)
static void emit_ras_push(translate_ctx_t *ctx, uint32_t return_pc) {
    emit_ctx_t *e = &ctx->emit;

    // Load ras_top index
    emit_ldr_w32_imm(e, W1, W20, CPU_RAS_TOP_OFFSET);      // W1 = ras_top

    // Compute byte offset: W2 = W1 << 2 (each entry is 4 bytes)
    emit_lsl_w32_imm(e, W2, W1, 2);                         // W2 = ras_top * 4

    // Store return_pc at ras_stack[ras_top]
    emit_mov_w32_imm32(e, W3, return_pc);                    // W3 = return_pc
    emit_add_w32_imm(e, W2, W2, CPU_RAS_STACK_OFFSET);      // W2 = byte offset into cpu_state
    emit_str_w32_reg_uxtw(e, W3, W20, W2);                  // [X20 + W2] = return_pc

    // Increment top with wrap: ras_top = (ras_top + 1) & RAS_MASK
    emit_add_w32_imm(e, W1, W1, 1);                         // W1++
    if (!emit_and_w32_imm(e, W1, W1, RAS_MASK)) {           // W1 &= RAS_MASK
        emit_mov_w32_imm32(e, W2, RAS_MASK);
        emit_and_w32(e, W1, W1, W2);
    }
    emit_str_w32_imm(e, W1, W20, CPU_RAS_TOP_OFFSET);       // store new ras_top
}

// Predict return address from RAS and perform inline lookup.
// target_reg holds the actual computed return target.
// If RAS prediction matches, we use it for inline lookup (should hit fast).
// If mismatch, use the actual target instead.
static void emit_ras_predict(translate_ctx_t *ctx, a64_reg_t target_reg) {
    emit_ctx_t *e = &ctx->emit;

    // Save actual target in W8 (higher scratch, survives RAS operations)
    if (target_reg != W8) {
        emit_mov_w32_w32(e, W8, target_reg);
    }

    // Decrement ras_top with wrap: ras_top = (ras_top - 1) & RAS_MASK
    emit_ldr_w32_imm(e, W1, W20, CPU_RAS_TOP_OFFSET);       // W1 = ras_top
    emit_sub_w32_imm(e, W1, W1, 1);                          // W1--
    if (!emit_and_w32_imm(e, W1, W1, RAS_MASK)) {            // W1 &= RAS_MASK
        emit_mov_w32_imm32(e, W2, RAS_MASK);
        emit_and_w32(e, W1, W1, W2);
    }
    emit_str_w32_imm(e, W1, W20, CPU_RAS_TOP_OFFSET);       // store new ras_top

    // Load predicted return address: W0 = ras_stack[ras_top]
    emit_lsl_w32_imm(e, W2, W1, 2);                          // W2 = ras_top * 4
    emit_add_w32_imm(e, W2, W2, CPU_RAS_STACK_OFFSET);       // byte offset into cpu_state
    emit_ldr_w32_reg_uxtw(e, W0, W20, W2);                   // W0 = predicted PC

    // Compare predicted vs actual
    emit_cmp_w32_w32(e, W0, W8);                              // predicted == actual?

    // If match → use predicted (W0) for inline lookup
    // If mismatch → use actual (W8) for inline lookup
    // CSEL W0, W0, W8, EQ  — select predicted if match, actual otherwise
    // Actually, both paths do inline lookup with the same value anyway (the actual target).
    // The RAS prediction matters because the inline lookup hash probe is more likely
    // to hit on probe 0 for predicted targets (they were recently translated).
    // So: always use W8 (actual target) for inline lookup.
    // The point of RAS is just to avoid the native dispatcher, not to predict differently.
    // Actually, looking at the x86 code again: if prediction matches, it uses the predicted
    // value for inline lookup because it's more likely to be a hot block.
    // If mismatch, it still does inline lookup with the actual target.
    // For simplicity, just do inline lookup with the actual target always.
    emit_inline_lookup(ctx, W8);
}

// ============================================================================
// Memory access helpers
// ============================================================================

// Compute guest address into W0: W0 = guest_regs[rs1] + imm
static void emit_compute_addr(translate_ctx_t *ctx, uint8_t rs1, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;

    if (rs1 == 0) {
        flush_pending_write(ctx);
        emit_mov_w32_imm32(e, W0, (uint32_t)imm);
        return;
    }

    // Constant folding
    if (ctx->reg_constants[rs1].valid) {
        uint32_t addr = ctx->reg_constants[rs1].value + (uint32_t)imm;
        flush_pending_write(ctx);
        emit_mov_w32_imm32(e, W0, addr);
        return;
    }

    emit_load_guest_reg(ctx, W0, rs1);
    if (imm != 0) {
        if (imm > 0 && (uint32_t)imm < 4096) {
            emit_add_w32_imm(e, W0, W0, (uint32_t)imm);
        } else if (imm < 0 && (uint32_t)(-imm) < 4096) {
            emit_sub_w32_imm(e, W0, W0, (uint32_t)(-imm));
        } else {
            emit_mov_w32_imm32(e, W2, (uint32_t)imm);
            emit_add_w32(e, W0, W0, W2);
        }
    }
}

// Memory access check: bounds, alignment, MMIO, W^X
// addr_reg holds the guest address (typically W0)
static void emit_mem_access_check(translate_ctx_t *ctx, a64_reg_t addr_reg,
                                  uint32_t access_size,
                                  exit_reason_t reason, bool is_store,
                                  uint8_t base_guest_reg, int32_t offset) {
    emit_ctx_t *e = &ctx->emit;
    dbt_cpu_state_t *cpu = ctx->cpu;

    if (cpu->bounds_checks_disabled) return;

    int coverage = bounds_elim_lookup(ctx, base_guest_reg, offset, access_size, is_store);
    if (coverage == 2) return;
    bool skip_bounds = (coverage == 1);

    // On AArch64, we use forward branches to skip over fault paths.
    // Collect patch sites for B.cond instructions.
    size_t fault_patches[8];
    int fault_count = 0;

    if (cpu->mem_size < access_size) {
        emit_exit_with_info_reg(ctx, reason, ctx->guest_pc, addr_reg);
        return;
    }

    // 1. Bounds check
    if (!skip_bounds) {
        uint32_t limit = cpu->mem_size - access_size;
        // CMP addr, #limit; B.HI fault
        emit_mov_w32_imm32(e, W3, limit);
        emit_cmp_w32_w32(e, addr_reg, W3);
        fault_patches[fault_count++] = emit_offset(e);
        emit_b_cond(e, COND_HI, 0);  // Patch later

        // 2. Alignment check
        if (cpu->align_traps_enabled && access_size > 1) {
            // TST addr, #(access_size-1); B.NE fault
            emit_mov_w32_imm32(e, W3, access_size - 1);
            emit_tst_w32(e, addr_reg, W3);
            fault_patches[fault_count++] = emit_offset(e);
            emit_b_cond(e, COND_NE, 0);
        }

        // 3. MMIO disabled check
        if (!cpu->mmio_enabled && cpu->mmio_base != 0) {
            // Fault only for addr in [mmio_base, mmio_base + 64 KiB).
            // Use an unsigned delta check so this path only contributes a
            // fault branch; cc-a64 has miscompiled the older "ok branch"
            // patch list by targeting the fault stub instead of ok_offset.
            emit_mov_w32_imm32(e, W3, cpu->mmio_base);
            emit_sub_w32(e, W3, addr_reg, W3);
            emit_mov_w32_imm32(e, W4, 0xFFFF);
            emit_cmp_w32_w32(e, W3, W4);
            fault_patches[fault_count++] = emit_offset(e);
            emit_b_cond(e, COND_LS, 0);  // delta <= 0xFFFF -> fault
        }
    }

    // 4. W^X check — stores only
    if (is_store && cpu->wxorx_enabled) {
        uint32_t wx_limit = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
        if (wx_limit > 0) {
            emit_mov_w32_imm32(e, W3, wx_limit);
            emit_cmp_w32_w32(e, addr_reg, W3);
            fault_patches[fault_count++] = emit_offset(e);
            emit_b_cond(e, COND_LO, 0);  // addr < wx_limit -> fault
        }
    }

    if (fault_count == 0) {
        if (!skip_bounds) {
            bounds_elim_record(ctx, base_guest_reg, offset, access_size, is_store);
        } else if (is_store) {
            bounds_elim_record(ctx, base_guest_reg, offset, access_size, true);
        }
        return;
    }

    // Success path: B over fault handler
    size_t ok_branch = emit_offset(e);
    emit_b(e, 0);  // Patch later

    // Fault path
    size_t fault_offset = emit_offset(e);
    if (addr_reg != W0) {
        emit_mov_w32_w32(e, W0, addr_reg);
    }
    emit_exit_with_info_reg(ctx, reason, ctx->guest_pc, W0);

    // Patch all branches
    size_t ok_offset = emit_offset(e);

    // Patch ok_branch (unconditional B)
    emit_patch_rel32(e, ok_branch, ok_offset);

    // Patch fault branches (B.cond)
    for (int i = 0; i < fault_count; i++) {
        size_t patch = fault_patches[i];
        int32_t rel = (int32_t)(fault_offset - patch);
        // Patch B.cond: bits [23:5] = imm19 = rel/4
        uint32_t *inst = a64_patch_ptr(e, patch);
        int32_t imm19 = rel >> 2;
        *inst = (*inst & ~(0x7FFFF << 5)) | ((imm19 & 0x7FFFF) << 5);
    }

    // Record validated range
    if (!skip_bounds) {
        bounds_elim_record(ctx, base_guest_reg, offset, access_size, is_store);
    } else if (is_store) {
        bounds_elim_record(ctx, base_guest_reg, offset, access_size, true);
    }
}

// ============================================================================
// 3-operand register resolution helper
// Returns the host register holding guest_reg:
//   - If cached, returns the cached host register (zero-cost)
//   - Otherwise, loads into the given scratch register and returns scratch
// ============================================================================

static inline a64_reg_t resolve_src(translate_ctx_t *ctx, uint8_t guest_reg, a64_reg_t scratch) {
    pending_write_t *pw = &ctx->pending_write;
    a64_reg_t h = guest_host_reg(ctx, guest_reg);
    if (h != A64_NOREG) {
        // If caller plans to use `scratch` as a destination and we currently
        // have a deferred pending write in that same host register, flush now.
        // Otherwise a following MOV scratch, h can clobber the pending value.
        if (pw->valid &&
            pw->host_reg == scratch &&
            h != scratch) {
            flush_pending_write(ctx);
        }
        return h;
    }
    emit_load_guest_reg(ctx, scratch, guest_reg);
    return scratch;
}

// ============================================================================
// Arithmetic translations
// ============================================================================

void translate_add(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    // Constant folding
    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        uint32_t result = ctx->reg_constants[rs1].value + ctx->reg_constants[rs2].value;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        // 3-operand cached path: ADD hd, src1, src2
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        bool emitted_flag_settable = false;
        if (rs2 == 0) {
            if (s1 != hd) emit_mov_w32_w32(e, hd, s1);
        } else {
            a64_reg_t s2 = resolve_src(ctx, rs2, W1);
            emit_add_w32(e, hd, s1, s2);
            emitted_flag_settable = true;
        }
        reg_cache_mark_written(ctx, rd);
        if (emitted_flag_settable) set_pending_flags(ctx, rd, A64_S_BIT_ADDSUB);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        if (rs2 != 0) {
            a64_reg_t s2 = resolve_src(ctx, rs2, W1);
            emit_add_w32(e, W0, W0, s2);
        }
        emit_store_guest_reg(ctx, rd, W0);
    }
}

void translate_sub(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        uint32_t result = ctx->reg_constants[rs1].value - ctx->reg_constants[rs2].value;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        bool emitted_flag_settable = false;
        if (rs2 == 0) {
            if (s1 != hd) emit_mov_w32_w32(e, hd, s1);
        } else {
            a64_reg_t s2 = resolve_src(ctx, rs2, W1);
            emit_sub_w32(e, hd, s1, s2);
            emitted_flag_settable = true;
        }
        reg_cache_mark_written(ctx, rd);
        if (emitted_flag_settable) set_pending_flags(ctx, rd, A64_S_BIT_ADDSUB);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        if (rs2 != 0) {
            a64_reg_t s2 = resolve_src(ctx, rs2, W1);
            emit_sub_w32(e, W0, W0, s2);
        }
        emit_store_guest_reg(ctx, rd, W0);
    }
}

void translate_addi(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (rs1 == 0) {
        emit_store_guest_reg_imm32(ctx, rd, (uint32_t)imm);
        return;
    }

    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = ctx->reg_constants[rs1].value + (uint32_t)imm;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    a64_reg_t dst = (hd != A64_NOREG) ? hd : W0;
    a64_reg_t s1 = resolve_src(ctx, rs1, W0);

    bool emitted_flag_settable = false;
    if (imm == 0) {
        if (s1 != dst) emit_mov_w32_w32(e, dst, s1);
    } else if (imm > 0 && (uint32_t)imm < 4096) {
        emit_add_w32_imm(e, dst, s1, (uint32_t)imm);
        emitted_flag_settable = true;
    } else if (imm < 0 && (uint32_t)(-imm) < 4096) {
        emit_sub_w32_imm(e, dst, s1, (uint32_t)(-imm));
        emitted_flag_settable = true;
    } else {
        emit_mov_w32_imm32(e, W1, (uint32_t)imm);
        emit_add_w32(e, dst, s1, W1);
        emitted_flag_settable = true;
    }

    if (hd != A64_NOREG) {
        reg_cache_mark_written(ctx, rd);
        if (emitted_flag_settable) set_pending_flags(ctx, rd, A64_S_BIT_ADDSUB);
    } else {
        emit_store_guest_reg(ctx, rd, W0);
    }
}

// ============================================================================
// Logical translations
// ============================================================================

void translate_and(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        emit_store_guest_reg_imm32(ctx, rd, ctx->reg_constants[rs1].value & ctx->reg_constants[rs2].value);
        return;
    }

    {
        a64_reg_t hd = guest_host_reg(ctx, rd);
        if (hd != A64_NOREG) {
            a64_reg_t s1 = resolve_src(ctx, rs1, W0);
            a64_reg_t s2 = resolve_src(ctx, rs2, W1);
            emit_and_w32(e, hd, s1, s2);
            reg_cache_mark_written(ctx, rd);
            set_pending_flags(ctx, rd, A64_S_BIT_LOGICAL);
        } else {
            emit_load_guest_reg(ctx, W0, rs1);
            a64_reg_t s2 = resolve_src(ctx, rs2, W1);
            emit_and_w32(e, W0, W0, s2);
            emit_store_guest_reg(ctx, rd, W0);
        }
    }
}

void translate_or(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        emit_store_guest_reg_imm32(ctx, rd, ctx->reg_constants[rs1].value | ctx->reg_constants[rs2].value);
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        if (rs2 == 0) {
            if (s1 != hd) emit_mov_w32_w32(e, hd, s1);
        } else {
            a64_reg_t s2 = resolve_src(ctx, rs2, W1);
            emit_orr_w32(e, hd, s1, s2);
        }
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        if (rs2 != 0) {
            a64_reg_t s2 = resolve_src(ctx, rs2, W1);
            emit_orr_w32(e, W0, W0, s2);
        }
        emit_store_guest_reg(ctx, rd, W0);
    }
}

// Stats counter for shifted-EOR fold
uint32_t shifted_eor_fold_count = 0;

void translate_xor(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        emit_store_guest_reg_imm32(ctx, rd, ctx->reg_constants[rs1].value ^ ctx->reg_constants[rs2].value);
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);

    // Shifted-EOR fold: if the previous SLLI/SRLI/SRAI's result is one of our
    // operands AND nothing else has been emitted since (offset still matches),
    // recompute the shift inline instead of reading the shift's result. This
    // shortens the dep chain — the standalone shift issues in parallel with
    // this EOR.
    if (hd != A64_NOREG && ctx->pending_shift.valid &&
        emit_offset(e) == ctx->pending_shift.host_offset_after) {
        uint8_t sd = ctx->pending_shift.dst_guest_reg;
        uint8_t shifted_src = ctx->pending_shift.src_guest_reg;
        uint8_t other = 0;
        bool match = false;
        if (rs1 == sd && rs2 != sd) { match = true; other = rs2; }
        else if (rs2 == sd && rs1 != sd) { match = true; other = rs1; }
        if (match) {
            // EOR rd, other, shifted_src, <kind> #imm
            a64_reg_t rn_reg = resolve_src(ctx, other, W0);
            a64_reg_t rm_reg = resolve_src(ctx, shifted_src, W1);
            emit_eor_w32_shifted(e, hd, rn_reg, rm_reg,
                                 ctx->pending_shift.kind, ctx->pending_shift.imm);
            reg_cache_mark_written(ctx, rd);
            ctx->pending_shift.valid = false;
            shifted_eor_fold_count++;
            return;
        }
    }
    ctx->pending_shift.valid = false;

    if (hd != A64_NOREG) {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_eor_w32(e, hd, s1, s2);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_eor_w32(e, W0, W0, s2);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

// Replace the blend-final XOR of a recognized mask-select with CMP+CSEL.
// Returns true if fused (caller skips translate_xor). See select_idiom_scan.
static bool try_select_fusion(translate_ctx_t *ctx, const decoded_inst_t *inst) {
    if (ctx->select_fuse_count == 0) return false;
    for (int n = 0; n < ctx->select_fuse_count; n++) {
        if (ctx->select_fuse[n].xor_pc != ctx->guest_pc) continue;
        if (ctx->select_fuse[n].rd != inst->rd) return false;    // shape drift

        emit_ctx_t *e = &ctx->emit;
        uint8_t rd = ctx->select_fuse[n].rd;
        ctx->pending_shift.valid = false;

        a64_reg_t s1 = ctx->select_fuse[n].carry_a ? SELECT_CARRY_A
                     : resolve_src(ctx, ctx->select_fuse[n].cmp_rs1, W0);
        a64_reg_t s2 = ctx->select_fuse[n].carry_b ? SELECT_CARRY_B
                     : resolve_src(ctx, ctx->select_fuse[n].cmp_rs2, W1);
        emit_cmp_w32_w32(e, s1, s2);
        a64_reg_t hT;
        if (ctx->select_fuse[n].carry_t) {
            hT = SELECT_CARRY_T;
        } else if (ctx->select_fuse[n].t_const) {
            // W0 may hold a write still waiting to be stored (the AND's u)
            if (ctx->pending_write.valid && ctx->pending_write.host_reg == W0)
                flush_pending_write(ctx);
            emit_mov_w32_imm32(e, W0, ctx->select_fuse[n].t_imm);
            hT = W0;
        } else {
            hT = resolve_src(ctx, ctx->select_fuse[n].rT, W0);
        }
        a64_reg_t hF = resolve_src(ctx, ctx->select_fuse[n].rF, W1);

        a64_reg_t hd = guest_host_reg(ctx, rd);
        if (hd != A64_NOREG) {
            emit_csel_w32(e, hd, hT, hF, (a64_cond_t)ctx->select_fuse[n].cond);
            reg_cache_mark_written(ctx, rd);
        } else {
            emit_csel_w32(e, W2, hT, hF, (a64_cond_t)ctx->select_fuse[n].cond);
            emit_store_guest_reg(ctx, rd, W2);
        }
        select_fusion_count++;
        return true;
    }
    return false;
}

void translate_andi(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (rs1 == 0) {
        emit_store_guest_reg_imm32(ctx, rd, 0);
        return;
    }

    if (ctx->reg_constants[rs1].valid) {
        emit_store_guest_reg_imm32(ctx, rd, ctx->reg_constants[rs1].value & (uint32_t)imm);
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    a64_reg_t dst = (hd != A64_NOREG) ? hd : W0;
    a64_reg_t s1 = resolve_src(ctx, rs1, W0);
    if (!emit_and_w32_imm(e, dst, s1, (uint32_t)imm)) {
        emit_mov_w32_imm32(e, W1, (uint32_t)imm);
        emit_and_w32(e, dst, s1, W1);
    }
    if (hd != A64_NOREG) {
        reg_cache_mark_written(ctx, rd);
        set_pending_flags(ctx, rd, A64_S_BIT_LOGICAL);
    } else {
        emit_store_guest_reg(ctx, rd, W0);
    }
}

void translate_ori(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (rs1 == 0) {
        emit_store_guest_reg_imm32(ctx, rd, (uint32_t)imm);
        return;
    }

    if (ctx->reg_constants[rs1].valid) {
        emit_store_guest_reg_imm32(ctx, rd, ctx->reg_constants[rs1].value | (uint32_t)imm);
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    a64_reg_t dst = (hd != A64_NOREG) ? hd : W0;
    a64_reg_t s1 = resolve_src(ctx, rs1, W0);
    if (imm == 0) {
        if (s1 != dst) emit_mov_w32_w32(e, dst, s1);
    } else if (!emit_orr_w32_imm(e, dst, s1, (uint32_t)imm)) {
        emit_mov_w32_imm32(e, W1, (uint32_t)imm);
        emit_orr_w32(e, dst, s1, W1);
    }
    if (hd != A64_NOREG) reg_cache_mark_written(ctx, rd);
    else emit_store_guest_reg(ctx, rd, W0);
}

void translate_xori(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (rs1 == 0) {
        emit_store_guest_reg_imm32(ctx, rd, (uint32_t)imm);
        return;
    }

    if (ctx->reg_constants[rs1].valid) {
        emit_store_guest_reg_imm32(ctx, rd, ctx->reg_constants[rs1].value ^ (uint32_t)imm);
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    a64_reg_t dst = (hd != A64_NOREG) ? hd : W0;
    a64_reg_t s1 = resolve_src(ctx, rs1, W0);
    if (imm == 0) {
        if (s1 != dst) emit_mov_w32_w32(e, dst, s1);
    } else if (!emit_eor_w32_imm(e, dst, s1, (uint32_t)imm)) {
        emit_mov_w32_imm32(e, W1, (uint32_t)imm);
        emit_eor_w32(e, dst, s1, W1);
    }
    if (hd != A64_NOREG) reg_cache_mark_written(ctx, rd);
    else emit_store_guest_reg(ctx, rd, W0);
}

// ============================================================================
// Shift translations
// ============================================================================

void translate_sll(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_lslv_w32(e, hd, s1, s2);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_lslv_w32(e, W0, W0, s2);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

void translate_srl(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_lsrv_w32(e, hd, s1, s2);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_lsrv_w32(e, W0, W0, s2);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

void translate_sra(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_asrv_w32(e, hd, s1, s2);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_asrv_w32(e, W0, W0, s2);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

// Record that the just-emitted shift instruction is a fold candidate. The
// next ALU op that reads dst can fuse the shift into its shifted-register
// operand (the original shift stays for cache correctness, but its result
// drops off the dependency chain).
static inline void set_pending_shift(translate_ctx_t *ctx, uint8_t dst,
                                     uint8_t src, uint8_t kind, uint8_t imm) {
    // In-place shifts (dst == src) are NOT fold candidates: the emitted
    // shift already overwrote the source register, so a consumer folding
    // "src, LSL #imm" would apply the shift a second time. Found by
    // --paranoid-lite on lua's branchless min/max (slli r1,r1,1; xor ...):
    // luaD_growstack silently computed 4*size instead of 2*size.
    if (imm == 0 || dst == src || guest_host_reg(ctx, src) == A64_NOREG) {
        ctx->pending_shift.valid = false;
        return;
    }
    ctx->pending_shift.valid = true;
    ctx->pending_shift.host_offset_after = emit_offset(&ctx->emit);
    ctx->pending_shift.dst_guest_reg = dst;
    ctx->pending_shift.src_guest_reg = src;
    ctx->pending_shift.kind = kind;
    ctx->pending_shift.imm = imm;
}

void translate_slli(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_constants[rs1].valid) {
        emit_store_guest_reg_imm32(ctx, rd, ctx->reg_constants[rs1].value << (imm & 31));
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    a64_reg_t dst = (hd != A64_NOREG) ? hd : W0;
    a64_reg_t s1 = resolve_src(ctx, rs1, W0);
    if ((imm & 31) != 0) {
        emit_lsl_w32_imm(e, dst, s1, imm & 31);
    } else if (s1 != dst) {
        emit_mov_w32_w32(e, dst, s1);
    }
    if (hd != A64_NOREG) reg_cache_mark_written(ctx, rd);
    else emit_store_guest_reg(ctx, rd, W0);
    set_pending_shift(ctx, rd, rs1, 0 /* LSL */, imm & 31);
}

void translate_srli(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_constants[rs1].valid) {
        emit_store_guest_reg_imm32(ctx, rd, ctx->reg_constants[rs1].value >> (imm & 31));
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    a64_reg_t dst = (hd != A64_NOREG) ? hd : W0;
    a64_reg_t s1 = resolve_src(ctx, rs1, W0);
    if ((imm & 31) != 0) {
        emit_lsr_w32_imm(e, dst, s1, imm & 31);
    } else if (s1 != dst) {
        emit_mov_w32_w32(e, dst, s1);
    }
    if (hd != A64_NOREG) reg_cache_mark_written(ctx, rd);
    else emit_store_guest_reg(ctx, rd, W0);
    set_pending_shift(ctx, rd, rs1, 1 /* LSR */, imm & 31);
}

void translate_srai(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_constants[rs1].valid) {
        emit_store_guest_reg_imm32(ctx, rd, (uint32_t)((int32_t)ctx->reg_constants[rs1].value >> (imm & 31)));
        return;
    }

    a64_reg_t hd = guest_host_reg(ctx, rd);
    a64_reg_t dst = (hd != A64_NOREG) ? hd : W0;
    a64_reg_t s1 = resolve_src(ctx, rs1, W0);
    if ((imm & 31) != 0) {
        emit_asr_w32_imm(e, dst, s1, imm & 31);
    } else if (s1 != dst) {
        emit_mov_w32_w32(e, dst, s1);
    }
    if (hd != A64_NOREG) reg_cache_mark_written(ctx, rd);
    else emit_store_guest_reg(ctx, rd, W0);
    set_pending_shift(ctx, rd, rs1, 2 /* ASR */, imm & 31);
}

// ============================================================================
// Comparison translations
// AArch64: CMP + CSET replaces x86 CMP + SETcc + MOVZX
// With compare-branch fusion: defer CMP when next instruction is BEQ/BNE
// ============================================================================

static void translate_cmp_set(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1,
                              uint8_t rs2, uint8_t opcode) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    // Constant folding
    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        int32_t v1 = (int32_t)ctx->reg_constants[rs1].value;
        int32_t v2 = (int32_t)ctx->reg_constants[rs2].value;
        uint32_t u1 = ctx->reg_constants[rs1].value;
        uint32_t u2 = ctx->reg_constants[rs2].value;
        uint32_t result = 0;
        switch (opcode) {
            case OP_SLT:  result = (v1 < v2) ? 1 : 0; break;
            case OP_SLTU: result = (u1 < u2) ? 1 : 0; break;
            case OP_SEQ:  result = (u1 == u2) ? 1 : 0; break;
            case OP_SNE:  result = (u1 != u2) ? 1 : 0; break;
            case OP_SGT:  result = (v1 > v2) ? 1 : 0; break;
            case OP_SGTU: result = (u1 > u2) ? 1 : 0; break;
            case OP_SLE:  result = (v1 <= v2) ? 1 : 0; break;
            case OP_SLEU: result = (u1 <= u2) ? 1 : 0; break;
            case OP_SGE:  result = (v1 >= v2) ? 1 : 0; break;
            case OP_SGEU: result = (u1 >= u2) ? 1 : 0; break;
        }
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    // Compare-branch fusion: defer if next instruction is BEQ/BNE testing rd
    if (can_fuse_with_next(ctx, rd)) {
        flush_pending_cond(ctx);
        ctx->pending_cond.opcode = opcode;
        ctx->pending_cond.rd = rd;
        ctx->pending_cond.rs1 = rs1;
        ctx->pending_cond.rs2 = rs2;
        ctx->pending_cond.rs2_is_imm = false;
        ctx->pending_cond.inst_idx = ctx->current_inst_idx;
        ctx->pending_cond.valid = true;
        ctx->reg_constants[rd].valid = false;
        return;
    }

    // Not fusible — emit immediately
    a64_cond_t cond = cmp_opcode_to_cond(opcode);
    a64_reg_t s1 = resolve_src(ctx, rs1, W0);
    a64_reg_t s2 = resolve_src(ctx, rs2, W1);
    emit_cmp_w32_w32(e, s1, s2);
    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        emit_cset_w32(e, hd, cond);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_cset_w32(e, W0, cond);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

void translate_slt(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SLT);
}
void translate_sltu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SLTU);
}
void translate_seq(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SEQ);
}
void translate_sne(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SNE);
}
void translate_sgt(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SGT);
}
void translate_sgtu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SGTU);
}
void translate_sle(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SLE);
}
void translate_sleu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SLEU);
}
void translate_sge(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SGE);
}
void translate_sgeu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_cmp_set(ctx, rd, rs1, rs2, OP_SGEU);
}

void translate_slti(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = ((int32_t)ctx->reg_constants[rs1].value < imm) ? 1 : 0;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    // Compare-branch fusion: defer if next instruction is BEQ/BNE testing rd
    if (can_fuse_with_next(ctx, rd)) {
        flush_pending_cond(ctx);
        ctx->pending_cond.opcode = OP_SLTI;
        ctx->pending_cond.rd = rd;
        ctx->pending_cond.rs1 = rs1;
        ctx->pending_cond.rs2 = 0;
        ctx->pending_cond.rs2_is_imm = true;
        ctx->pending_cond.imm = imm;
        ctx->pending_cond.inst_idx = ctx->current_inst_idx;
        ctx->pending_cond.valid = true;
        ctx->reg_constants[rd].valid = false;
        return;
    }

    {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        if (imm >= 0 && (uint32_t)imm < 4096) {
            emit_cmp_w32_imm(e, s1, (uint32_t)imm);
        } else if (imm < 0 && (uint32_t)(-imm) < 4096) {
            emit_cmn_w32_imm(e, s1, (uint32_t)(-imm));
        } else {
            emit_mov_w32_imm32(e, W1, (uint32_t)imm);
            emit_cmp_w32_w32(e, s1, W1);
        }
        a64_reg_t hd = guest_host_reg(ctx, rd);
        if (hd != A64_NOREG) {
            emit_cset_w32(e, hd, COND_LT);
            reg_cache_mark_written(ctx, rd);
        } else {
            emit_cset_w32(e, W0, COND_LT);
            emit_store_guest_reg(ctx, rd, W0);
        }
    }
}

void translate_sltiu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = (ctx->reg_constants[rs1].value < (uint32_t)imm) ? 1 : 0;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    // Compare-branch fusion: defer if next instruction is BEQ/BNE testing rd
    if (can_fuse_with_next(ctx, rd)) {
        flush_pending_cond(ctx);
        ctx->pending_cond.opcode = OP_SLTIU;
        ctx->pending_cond.rd = rd;
        ctx->pending_cond.rs1 = rs1;
        ctx->pending_cond.rs2 = 0;
        ctx->pending_cond.rs2_is_imm = true;
        ctx->pending_cond.imm = imm;
        ctx->pending_cond.inst_idx = ctx->current_inst_idx;
        ctx->pending_cond.valid = true;
        ctx->reg_constants[rd].valid = false;
        return;
    }

    {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        if ((uint32_t)imm < 4096) {
            emit_cmp_w32_imm(e, s1, (uint32_t)imm);
        } else {
            emit_mov_w32_imm32(e, W1, (uint32_t)imm);
            emit_cmp_w32_w32(e, s1, W1);
        }
        a64_reg_t hd = guest_host_reg(ctx, rd);
        if (hd != A64_NOREG) {
            emit_cset_w32(e, hd, COND_LO);
            reg_cache_mark_written(ctx, rd);
        } else {
            emit_cset_w32(e, W0, COND_LO);
            emit_store_guest_reg(ctx, rd, W0);
        }
    }
}

// ============================================================================
// Multiply/Divide translations
// AArch64 advantages: 3-operand MUL/SDIV/UDIV, no implicit registers,
// no INT32_MIN/-1 guard needed (SDIV returns INT32_MIN on AArch64)
// ============================================================================

void translate_mul(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_mul_w32(e, hd, s1, s2);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_mul_w32(e, W0, W0, s2);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

// MULH / MULHU: the 64-bit product in the X form of the destination, its
// high word shifted down.  Through the register cache like MUL and DIV:
// the memory round trip these made for every high word cost the COBOL
// islands' division-by-ten (mulhu by the reciprocal) twice what two udivs
// had (kmove 0.10 -> 0.21 s).
void translate_mulh(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_smull(e, hd, s1, s2);
        emit_asr_x64_imm(e, hd, hd, 32);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_smull(e, W0, W0, s2);
        emit_asr_x64_imm(e, W0, W0, 32);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

void translate_mulhu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        a64_reg_t s1 = resolve_src(ctx, rs1, W0);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_umull(e, hd, s1, s2);
        emit_lsr_x64_imm(e, hd, hd, 32);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_load_guest_reg(ctx, W0, rs1);
        a64_reg_t s2 = resolve_src(ctx, rs2, W1);
        emit_umull(e, W0, W0, s2);
        emit_lsr_x64_imm(e, W0, W0, 32);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

// ============================================================================
// Divide/Remainder translations
// AArch64 SDIV gives INT32_MIN / -1 = INT32_MIN, as SLOW-32 does, but
// x / 0 = 0 where SLOW-32 says 0xFFFFFFFF.  A branch around the SDIV
// puts that right without lengthening the quotient's dependence chain
// (a CSINV after it cost the pi spigot 8%: the quotient is often the
// loop-carried value).  REM is SDIV then MSUB, and with the quotient
// fixed x % 0 = x - (-1 * 0) = x.  A DIV and a REM of the same
// operands share one SDIV (divrem.h); the partner's half waits in W12,
// which nothing else uses, and is handed over by a 64-bit MOV -- which
// the core eliminates at rename where a 32-bit one costs a cycle (W12's
// upper half is zero: only 32-bit operations write it).
// ============================================================================

// q = s1 / s2 with SLOW-32's x / 0 = -1:
//     cbnz s2, 1f ; movn q, #0 ; b 2f ; 1: sdiv q, s1, s2 ; 2:
static void emit_sdiv_s32(emit_ctx_t *e, a64_reg_t q, a64_reg_t s1, a64_reg_t s2) {
    emit_cbnz_w32(e, s2, 12);
    emit_inst(e, 0x12800000 | (q & 0x1F));       // MOVN Wq, #0 = 0xFFFFFFFF
    emit_b(e, 8);
    emit_sdiv_w32(e, q, s1, s2);
}

static void translate_divrem(translate_ctx_t *ctx, uint8_t op, uint8_t rd,
                             uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t other = (op == OP_DIV) ? OP_REM : OP_DIV;
    a64_reg_t hd;

    if (divrem_take(ctx, op, rs1, rs2)) {
        hd = guest_host_reg(ctx, rd);
        if (hd != A64_NOREG) {
            emit_mov_x64_x64(e, hd, W12);
            reg_cache_mark_written(ctx, rd);
        } else {
            emit_store_guest_reg(ctx, rd, W12);
        }
        return;
    }
    bool pair = divrem_partner_ahead(ctx->cpu, ctx->guest_pc, other, rd, rs1, rs2);

    a64_reg_t s1 = resolve_src(ctx, rs1, W0);
    a64_reg_t s2 = resolve_src(ctx, rs2, W1);
    // The quotient: straight into rd's cached register when that is safe
    // (the REM partner needs it held instead, in W12).
    a64_reg_t q = W2;
    hd = guest_host_reg(ctx, rd);
    if (op == OP_REM && pair) q = W12;
    else if (op == OP_DIV && hd != A64_NOREG && hd != s1 && hd != s2) q = hd;

    emit_sdiv_s32(e, q, s1, s2);
    // The remainder's MSUB needs the quotient at the very cycle the next
    // use of it does -- in a loop, the multiply that carries it -- and
    // the older MSUB takes the multiplier first.  One EOR in between
    // (an ALU operation no core treats as a move) delays the MSUB a
    // cycle and lets the loop go on: the pi spigot ran 3.5% faster on an
    // M5 Max, as fast as the hand-scheduled loop.  Only when paired: a
    // lone REM's quotient has no other consumer to compete with.
    a64_reg_t m = q;
    if (pair) { emit_eor_w32(e, W3, q, WZR); m = W3; }
    if (op == OP_DIV) {
        if (pair) emit_msub_w32(e, W12, m, s2, s1);
        if (q == hd) reg_cache_mark_written(ctx, rd);
        else emit_store_guest_reg(ctx, rd, q);
    } else {
        emit_msub_w32(e, W0, m, s2, s1);
        emit_store_guest_reg(ctx, rd, W0);
    }
    if (pair) divrem_hold(ctx, other, rs1, rs2);
}

void translate_div(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_divrem(ctx, OP_DIV, rd, rs1, rs2);
}

void translate_rem(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_divrem(ctx, OP_REM, rd, rs1, rs2);
}

// DIVU not defined as a separate opcode in SLOW-32 (no OP_DIVU),
// but included for completeness if needed later.

// ============================================================================
// Upper immediate
// ============================================================================

void translate_lui(translate_ctx_t *ctx, uint8_t rd, int32_t imm) {
    if (rd == 0) return;
    emit_store_guest_reg_imm32(ctx, rd, (uint32_t)imm);
}

// ============================================================================
// Memory translations
// Guest memory: mem_base (X21) + guest_addr (Wn, zero-extended via UXTW)
// ============================================================================

void translate_ldw(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    emit_compute_addr(ctx, rs1, imm);  // Result in W0
    emit_mem_access_check(ctx, W0, 4, EXIT_FAULT_LOAD, false, base_reg, imm);
    // LDR W1, [X21, W0, UXTW]
    emit_ldr_w32_reg_uxtw(e, W1, W21, W0);
    emit_store_guest_reg(ctx, rd, W1);
}

void translate_ldh(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, W0, 2, EXIT_FAULT_LOAD, false, base_reg, imm);
    // LDRSH W1, [X21, W0, UXTW] — sign-extend halfword
    emit_ldrsh_w32_reg_uxtw(e, W1, W21, W0);
    emit_store_guest_reg(ctx, rd, W1);
}

void translate_ldb(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, W0, 1, EXIT_FAULT_LOAD, false, base_reg, imm);
    // LDRSB W1, [X21, W0, UXTW] — sign-extend byte
    emit_ldrsb_w32_reg_uxtw(e, W1, W21, W0);
    emit_store_guest_reg(ctx, rd, W1);
}

void translate_ldhu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, W0, 2, EXIT_FAULT_LOAD, false, base_reg, imm);
    // LDRH W1, [X21, W0, UXTW] — zero-extend halfword
    emit_ldrh_reg_uxtw(e, W1, W21, W0);
    emit_store_guest_reg(ctx, rd, W1);
}

void translate_ldbu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, W0, 1, EXIT_FAULT_LOAD, false, base_reg, imm);
    // LDRB W1, [X21, W0, UXTW] — zero-extend byte
    emit_ldrb_reg_uxtw(e, W1, W21, W0);
    emit_store_guest_reg(ctx, rd, W1);
}

void translate_stw(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    emit_compute_addr(ctx, rs1, imm);  // W0 = address
    emit_mem_access_check(ctx, W0, 4, EXIT_FAULT_STORE, true, base_reg, imm);
    // Load value to store into W1
    emit_load_guest_reg(ctx, W1, rs2);
    // STR W1, [X21, W0, UXTW]
    emit_str_w32_reg_uxtw(e, W1, W21, W0);
}

void translate_sth(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, W0, 2, EXIT_FAULT_STORE, true, base_reg, imm);
    emit_load_guest_reg(ctx, W1, rs2);
    emit_strh_reg_uxtw(e, W1, W21, W0);
}

void translate_stb(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, W0, 1, EXIT_FAULT_STORE, true, base_reg, imm);
    emit_load_guest_reg(ctx, W1, rs2);
    emit_strb_reg_uxtw(e, W1, W21, W0);
}

// ============================================================================
// Control flow translations
// ============================================================================

void translate_jal(translate_ctx_t *ctx, uint8_t rd, int32_t imm) {
    uint32_t return_pc = ctx->guest_pc + 4;
    uint32_t target_pc = ctx->guest_pc + imm;

    // Store return address
    if (rd != 0) {
        emit_store_guest_reg_imm32(ctx, rd, return_pc);
    }

    // RAS push: if this is a call (rd == REG_LR), push return address
    if (ctx->ras_enabled && rd == REG_LR) {
        emit_ras_push(ctx, return_pc);
    }

    // Record the exit edge (paranoid-lite's shadow uses branch_pc to know
    // where a translated plain jump chopped the block)
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = ctx->guest_pc;
    }

    // Exit with branch to target (chainable in Stage 2)
    emit_exit_chained(ctx, target_pc, ctx->exit_idx++);
}

void translate_jalr(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t return_pc = ctx->guest_pc + 4;

    // Calculate target: (rs1 + imm) & ~1
    emit_load_guest_reg(ctx, W0, rs1);
    if (imm != 0) {
        if (imm > 0 && (uint32_t)imm < 4096) {
            emit_add_w32_imm(e, W0, W0, (uint32_t)imm);
        } else if (imm < 0 && (uint32_t)(-imm) < 4096) {
            emit_sub_w32_imm(e, W0, W0, (uint32_t)(-imm));
        } else {
            emit_mov_w32_imm32(e, W2, (uint32_t)imm);
            emit_add_w32(e, W0, W0, W2);
        }
    }
    // AND W0, W0, #~1 (clear low bit)
    if (!emit_and_w32_imm(e, W0, W0, ~1u)) {
        emit_mov_w32_imm32(e, W2, ~1u);
        emit_and_w32(e, W0, W0, W2);
    }

    // Store return address (use W2 to preserve W0=target)
    if (rd != 0) {
        a64_reg_t hd = guest_host_reg(ctx, rd);
        if (hd != A64_NOREG) {
            emit_mov_w32_imm32(e, hd, return_pc);
            ctx->reg_alloc[ctx->reg_alloc_map[rd]].dirty = true;
        } else {
            emit_mov_w32_imm32(e, W2, return_pc);
            emit_str_w32_imm(e, W2, W20, GUEST_REG_OFFSET(rd));
        }
        ctx->reg_constants[rd].valid = false;
        bounds_elim_invalidate(ctx, rd);
    }

    // Inline lookup for indirect jumps (Stage 3)
    bool is_return = (rd == 0 && rs1 == REG_LR && imm == 0);

    if (ctx->ras_enabled && is_return && ctx->inline_lookup_enabled && ctx->cache && !dbt_no_chain) {
        // RAS-predicted return: pop predicted PC, do inline lookup
        emit_ras_predict(ctx, W0);
    } else if (ctx->inline_lookup_enabled && ctx->cache && !dbt_no_chain) {
        // Generic indirect: inline 4-probe hash lookup
        emit_inline_lookup(ctx, W0);
    } else {
        // Stage 1-2 fallback: store PC + exit to dispatcher
        reg_cache_flush(ctx);
        emit_str_w32_imm(e, W0, W20, CPU_PC_OFFSET);
        emit_mov_w32_imm32(e, W1, EXIT_INDIRECT);
        emit_str_w32_imm(e, W1, W20, CPU_EXIT_REASON_OFFSET);
        emit_ret_lr(e);
    }
}

// ============================================================================
// Branch translations
// ============================================================================

static bool translate_branch_common(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2,
                                    int32_t imm, a64_cond_t cond) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t branch_pc = ctx->guest_pc;
    uint32_t fall_pc = ctx->guest_pc + 4;
    uint32_t taken_pc = fall_pc + imm;  // PC+4 + imm
    bool branch_is_eq_ne = (cond == COND_EQ || cond == COND_NE);
    bool fused = false;
    a64_reg_t cbz_reg = A64_NOREG;
    bool cbz_is_nz = false;

    // Compare-branch fusion: consume pending_cond if this branch tests its rd
    if (ctx->pending_cond.valid) {
        uint8_t prd = ctx->pending_cond.rd;
        // Pattern: BEQ/BNE prd, r0, target — one operand is prd, other is r0
        if (branch_is_eq_ne &&
            ((rs1 == prd && rs2 == 0) || (rs2 == prd && rs1 == 0))) {
            // Extract deferred comparison state
            uint8_t saved_opcode = ctx->pending_cond.opcode;
            uint8_t c_rs1 = ctx->pending_cond.rs1;
            uint8_t c_rs2 = ctx->pending_cond.rs2;
            bool rs2_is_imm = ctx->pending_cond.rs2_is_imm;
            int32_t saved_imm = ctx->pending_cond.imm;
            int saved_idx = ctx->pending_cond.inst_idx;

            // Clear pending before emitting to avoid re-entrant flush
            ctx->pending_cond.valid = false;

            // Emit the deferred comparison
            a64_reg_t s1 = resolve_src(ctx, c_rs1, W0);
            if (rs2_is_imm) {
                if (saved_imm >= 0 && (uint32_t)saved_imm < 4096) {
                    emit_cmp_w32_imm(e, s1, (uint32_t)saved_imm);
                } else if (saved_imm < 0 && (uint32_t)(-saved_imm) < 4096) {
                    emit_cmn_w32_imm(e, s1, (uint32_t)(-saved_imm));
                } else {
                    emit_mov_w32_imm32(e, W1, (uint32_t)saved_imm);
                    emit_cmp_w32_w32(e, s1, W1);
                }
            } else {
                a64_reg_t s2 = resolve_src(ctx, c_rs2, W1);
                emit_cmp_w32_w32(e, s1, s2);
            }

            // If rd is NOT dead, materialize the comparison result.
            // On AArch64, CSET/STR don't modify flags, so this is safe
            // between CMP and B.cond.
            bool rd_is_dead = ctx->dead_temp_skip[saved_idx];
            if (!rd_is_dead) {
                a64_cond_t cmp_cond = cmp_opcode_to_cond(saved_opcode);
                a64_reg_t hd = guest_host_reg(ctx, prd);
                if (hd != A64_NOREG) {
                    emit_cset_w32(e, hd, cmp_cond);
                    reg_cache_mark_written(ctx, prd);
                } else {
                    emit_cset_w32(e, W2, cmp_cond);
                    emit_store_guest_reg(ctx, prd, W2);
                }
            }

            // Determine the fused branch condition:
            // The comparison set cond (e.g., SLT → COND_LT).
            // BNE rd, r0 = "branch if comparison was true" → use cond directly
            // BEQ rd, r0 = "branch if comparison was false" → invert cond
            a64_cond_t fused_cond = cmp_opcode_to_cond(saved_opcode);
            if (cond == COND_EQ) {
                fused_cond = invert_cond(fused_cond);
            }
            cond = fused_cond;
            fused = true;
            cmp_branch_fusion_count++;
        }
    }

    if (!fused) {
        // SUBS/ANDS-then-B.cond fusion: if the immediately previous host
        // instruction was a flag-settable ALU writing the register being
        // tested against zero, retroactively make it set flags. Skip the CMP.
        if (branch_is_eq_ne && try_pending_flags_fusion(ctx, rs1, rs2)) {
            fused = true;
        } else {
            // Standard comparison: flush any stale pending_cond
            ctx->pending_flags.valid = false;
            flush_pending_cond(ctx);

            if ((cond == COND_EQ || cond == COND_NE) && (rs1 == 0 || rs2 == 0)) {
                // CBZ/CBNZ: skip CMP entirely, saves 2 instructions
                uint8_t nonzero_reg = (rs1 == 0) ? rs2 : rs1;
                cbz_reg = resolve_src(ctx, nonzero_reg, W0);
                cbz_is_nz = (cond == COND_NE);
                cbz_peephole_count++;
            } else if (rs1 == 0 || rs2 == 0) {
                // CMP-against-zero: saves 1 instruction (no MOVZ needed)
                uint8_t nonzero_reg = (rs1 == 0) ? rs2 : rs1;
                a64_reg_t s = resolve_src(ctx, nonzero_reg, W0);
                if (rs1 == 0) {
                    // Comparing 0 vs rs2: flags must reflect (0 - rs2)
                    emit_cmp_w32_w32(e, WZR, s);
                } else {
                    // Comparing rs1 vs 0
                    emit_cmp_w32_imm(e, s, 0);
                }
            } else {
                a64_reg_t s1 = resolve_src(ctx, rs1, W0);
                a64_reg_t s2 = resolve_src(ctx, rs2, W1);
                emit_cmp_w32_w32(e, s1, s2);
            }
        }
    }

    // ---- In-block back-edge: emit direct conditional branch back to loop body ----
    // When the taken target lies inside the current block AND the cache slot
    // assignments are stable across iterations (guaranteed by AArch64's static
    // prescan-based allocation), we can branch directly to the loop body and
    // skip the side-exit's flush + inline-lookup + chain entirely.
    {
        size_t backedge_host_offset = (size_t)-1;
        // is_backedge_target() gate: the direct branch may only target a PC
        // the prescan (or lifter CFG) knew was a loop head when it was
        // translated. Only then is the pc_map offset a clean re-entry point:
        // pending write/cond state was flushed BEFORE the offset was recorded,
        // and const-prop was reset for loop-written registers. A back-edge the
        // prescan couldn't see (e.g. its branch lies beyond a JAL that
        // superblock jump-over inlining skipped) may land on a lazily-emitted
        // pending-write flush (str W0 -> guest reg) that re-executes every
        // iteration with clobbered scratch — silent register corruption
        // (found via cpp-exception-basic: DWARF CFI loop corrupted r13).
        if (imm < 0 && ctx->reg_cache_enabled &&
            taken_pc >= ctx->block_start_pc &&
            is_backedge_target(ctx, taken_pc)) {
            backedge_host_offset = pc_map_lookup(ctx, taken_pc);
        }

        if (backedge_host_offset != (size_t)-1) {
            // Loop-iteration correctness: deferred side exits emitted during the
            // loop body captured a dirty-snapshot at translation time. After the
            // back-edge fires, registers in loop_written_regs are dirty in the
            // cache even if they were clean at the deferred exit's snapshot.
            // Conservatively promote them to dirty so flushes are emitted.
            for (int di = 0; di < ctx->deferred_exit_count; di++) {
                for (int s = 0; s < REG_ALLOC_SLOTS; s++) {
                    int8_t g = ctx->deferred_exits[di].snapshot[s].guest_reg;
                    if (g <= 0) continue;
                    if (ctx->loop_written_regs & (1u << (uint8_t)g)) {
                        ctx->deferred_exits[di].snapshot[s].dirty = true;
                    }
                }
            }

            // A deferred pending write must be materialized before looping:
            // the loop body was emitted assuming guest slots/cached regs are
            // current, and the STR would never execute on the loop-back path.
            // STR does not affect flags, so this is safe after the CMP above.
            flush_pending_write(ctx);

            // Emit conditional branch directly to loop body (taken case).
            size_t bcond_offset = emit_offset(e);
            int32_t rel = (int32_t)backedge_host_offset - (int32_t)bcond_offset;
            if (cbz_reg != A64_NOREG) {
                if (cbz_is_nz) emit_cbnz_w32(e, cbz_reg, rel);
                else            emit_cbz_w32(e, cbz_reg, rel);
            } else {
                emit_b_cond(e, cond, rel);
            }

            // Fall-through (loop exit): chained side-exit with fall_pc.
            if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
                ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
            }
            emit_exit_chained(ctx, fall_pc, ctx->exit_idx++);

            return true;  // Block ends
        }
    }

    // ---- Superblock extension: inline the hot path, defer the cold path ----
    {
        bool can_extend = ctx->superblock_enabled &&
                          ctx->superblock_depth < MAX_SUPERBLOCK_DEPTH &&
                          imm > 0 &&  // Forward branch only (fall-through is hot)
                          ctx->exit_idx < MAX_SUPERBLOCK_EXITS - 1 &&
                          ctx->deferred_exit_count < MAX_BLOCK_EXITS;
        if (ctx->avoid_backedge_extend && imm < 0) can_extend = false;

        // Debug bisection: only extend blocks whose start PC is below the
        // given limit (SLOW32_DBT_SB_PC_BELOW=0xNNN). Lets a wrong-code run
        // be binary-searched down to the guilty superblock.
        {
            static long sb_pc_below = -2;
            if (sb_pc_below == -2) {
                const char *env = getenv("SLOW32_DBT_SB_PC_BELOW");
                sb_pc_below = env ? (long)strtoul(env, NULL, 0) : -1;
            }
            if (sb_pc_below >= 0 && ctx->block_start_pc >= (uint32_t)sb_pc_below)
                can_extend = false;
        }

        if (can_extend) {
            int de_idx = ctx->deferred_exit_count;
            uint32_t inline_pc = fall_pc;
            uint32_t side_exit_pc = taken_pc;
            a64_cond_t side_cond = cond;
            bool side_cbz_is_nz = cbz_is_nz;

            if (fall_pc < ctx->cpu->code_limit && (ctx->cpu->code_limit - fall_pc) >= 4) {
                uint32_t fall_raw = *(uint32_t *)(ctx->cpu->mem_base + fall_pc);
                decoded_inst_t fall_inst = decode_instruction(fall_raw);
                if (fall_inst.opcode == OP_JAL && fall_inst.rd == 0) {
                    // Common jump-over shape:
                    //   b<cond> body
                    //   jal     exit
                    // body:
                    // Inline the body and make the cold exit be the jump target.
                    inline_pc = taken_pc;
                    side_exit_pc = fall_pc + fall_inst.imm;
                    side_cond = invert_cond(cond);
                    side_cbz_is_nz = !cbz_is_nz;
                }
            }

            // Flush pending write before snapshot so cold stub doesn't need it
            flush_pending_write(ctx);

            // Emit B.cond/CBZ/CBNZ to cold stub (placeholder, patched in emit_deferred_side_exits)
            size_t bcond_patch = emit_offset(e);
            if (cbz_reg != A64_NOREG) {
                if (side_cbz_is_nz) emit_cbnz_w32(e, cbz_reg, 0);
                else                emit_cbz_w32(e, cbz_reg, 0);
            } else {
                emit_b_cond(e, side_cond, 0);  // imm19=0 placeholder
            }

            // Snapshot register allocation state for the deferred cold exit
            ctx->deferred_exits[de_idx].jmp_patch_offset = bcond_patch;
            ctx->deferred_exits[de_idx].target_pc = side_exit_pc;
            ctx->deferred_exits[de_idx].exit_idx = ctx->exit_idx++;
            ctx->deferred_exits[de_idx].branch_pc = ctx->guest_pc;
            ctx->deferred_exits[de_idx].pending_write_valid = false;

            for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
                ctx->deferred_exits[de_idx].snapshot[i].guest_reg = ctx->reg_alloc[i].guest_reg;
                ctx->deferred_exits[de_idx].snapshot[i].dirty = ctx->reg_alloc[i].dirty;
                ctx->deferred_exits[de_idx].snapshot[i].last_use = ctx->reg_alloc[i].last_use;
            }

            // Record side exit PC for profiling
            if (ctx->side_exit_emitted < MAX_BLOCK_EXITS) {
                ctx->side_exit_pcs[ctx->side_exit_emitted] = ctx->guest_pc;
            }
            ctx->side_exit_emitted++;
            ctx->deferred_exit_count++;

            // Let the outer loop's normal increment advance to the selected
            // inline PC.  Keeping advancement in one place avoids skipping the
            // first instruction of the inline path in cc-a64-built dbt-a64.
            ctx->superblock_depth++;
            ctx->guest_pc = inline_pc - 4;
            return false;  // Block continues (superblock extension)
        }
    }

    // ---- Standard dual-exit (no superblock) ----

    // Special path for the narrow Stage 5 A64 owning emission:
    // turn this branch into a real in-block jump instead of an exit.
    if (ctx->force_internal_branch && ctx->internal_branch_target != 0) {
        size_t placeholder = emit_offset(e);
        if (cbz_reg != A64_NOREG) {
            if (cbz_is_nz) emit_cbnz_w32(e, cbz_reg, 0);
            else            emit_cbz_w32(e, cbz_reg, 0);
        } else {
            emit_b_cond(e, cond, 0);
        }
        ctx->last_internal_fixup_offset = placeholder;
        ctx->last_internal_fixup_target = ctx->internal_branch_target;
        ctx->force_internal_branch = false;
        ctx->internal_branch_target = 0;
        return true;
    }

    // B.cond/CBZ/CBNZ to taken path (jump over not-taken exit)
    size_t bcond_patch = emit_offset(e);
    if (cbz_reg != A64_NOREG) {
        if (cbz_is_nz) emit_cbnz_w32(e, cbz_reg, 0);
        else            emit_cbz_w32(e, cbz_reg, 0);
    } else {
        emit_b_cond(e, cond, 0);  // Patch later
    }

    // Not-taken path: exit with fall_pc
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
    }
    emit_exit_chained(ctx, fall_pc, ctx->exit_idx++);

    // Taken path: patch B.cond to here
    size_t taken_offset = emit_offset(e);
    {
        int32_t rel = (int32_t)(taken_offset - bcond_patch);
        uint32_t *inst = a64_patch_ptr(e, bcond_patch);
        int32_t imm19 = rel >> 2;
        *inst = (*inst & ~(0x7FFFF << 5)) | ((imm19 & 0x7FFFF) << 5);
    }

    // Exit with taken_pc
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
    }
    emit_exit_chained(ctx, taken_pc, ctx->exit_idx++);

    return true;  // Block ends at branch
}

bool translate_beq(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, COND_EQ);
}
bool translate_bne(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, COND_NE);
}
bool translate_blt(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, COND_LT);
}
bool translate_bge(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, COND_GE);
}
bool translate_bltu(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, COND_LO);
}
bool translate_bgeu(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, COND_HS);
}

// ============================================================================
// Special instructions
// ============================================================================

void translate_nop(translate_ctx_t *ctx) {
    (void)ctx;
}

void translate_halt(translate_ctx_t *ctx) {
    emit_exit(ctx, EXIT_HALT, ctx->guest_pc + 4);
}

void translate_debug(translate_ctx_t *ctx, uint8_t rs1) {
    emit_ctx_t *e = &ctx->emit;

    // Load character to output
    emit_load_guest_reg(ctx, W0, rs1);
    emit_str_w32_imm(e, W0, W20, CPU_EXIT_INFO_OFFSET);

    emit_exit(ctx, EXIT_DEBUG, ctx->guest_pc + 4);
}

void translate_yield(translate_ctx_t *ctx) {
    emit_exit(ctx, EXIT_YIELD, ctx->guest_pc + 4);
}

void translate_assert_eq(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, W0, rs1);
    emit_load_guest_reg(ctx, W1, rs2);
    emit_cmp_w32_w32(e, W0, W1);

    // B.EQ over fail path
    size_t beq_patch = emit_offset(e);
    emit_b_cond(e, COND_EQ, 0);

    // Fail path
    emit_exit(ctx, EXIT_ASSERT_FAIL, ctx->guest_pc);

    // Success: patch B.EQ to here
    size_t success_offset = emit_offset(e);
    {
        int32_t rel = (int32_t)(success_offset - beq_patch);
        uint32_t *inst = a64_patch_ptr(e, beq_patch);
        int32_t imm19 = rel >> 2;
        *inst = (*inst & ~(0x7FFFF << 5)) | ((imm19 & 0x7FFFF) << 5);
    }
}

// ============================================================================
// Floating-point (inline AArch64 NEON/VFP)
// ============================================================================

static void translate_fp_f32_arith(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    flush_pending_write(ctx);
    emit_load_guest_reg(ctx, W0, rs1);
    emit_load_guest_reg(ctx, W1, rs2);
    emit_fmov_s_w32(e, 0, W0);
    emit_fmov_s_w32(e, 1, W1);
    switch (opcode) {
        case OP_FADD_S: emit_fadd_s(e, 0, 0, 1); break;
        case OP_FSUB_S: emit_fsub_s(e, 0, 0, 1); break;
        case OP_FMUL_S: emit_fmul_s(e, 0, 0, 1); break;
        case OP_FDIV_S: emit_fdiv_s(e, 0, 0, 1); break;
    }
    emit_fmov_w32_s(e, W0, 0);
    emit_store_guest_reg(ctx, rd, W0);
}

static void translate_fp_f64_arith(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0 || rd == 31) return;
    emit_ctx_t *e = &ctx->emit;
    flush_pending_write(ctx);
    // Load 64-bit pair into X0, X1
    emit_load_guest_reg(ctx, W0, rs1);
    emit_load_guest_reg(ctx, W1, rs1 + 1);
    emit_orr_x64_lsl(e, W0, W0, W1, 32); // X0 = rs1 | (rs1+1 << 32)
    emit_load_guest_reg(ctx, W1, rs2);
    emit_load_guest_reg(ctx, W2, rs2 + 1);
    emit_orr_x64_lsl(e, W1, W1, W2, 32); // X1 = rs2 | (rs2+1 << 32)
    emit_fmov_d_x64(e, 0, W0);
    emit_fmov_d_x64(e, 1, W1);
    switch (opcode) {
        case OP_FADD_D: emit_fadd_d(e, 0, 0, 1); break;
        case OP_FSUB_D: emit_fsub_d(e, 0, 0, 1); break;
        case OP_FMUL_D: emit_fmul_d(e, 0, 0, 1); break;
        case OP_FDIV_D: emit_fdiv_d(e, 0, 0, 1); break;
    }
    emit_fmov_x64_d(e, W0, 0);
    emit_store_guest_reg(ctx, rd, W0);
    emit_lsr_x64_imm(e, W1, W0, 32);
    emit_store_guest_reg(ctx, rd + 1, W1);
}

static void translate_fp_f32_unary(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    flush_pending_write(ctx);
    emit_load_guest_reg(ctx, W0, rs1);
    emit_fmov_s_w32(e, 0, W0);
    switch (opcode) {
        case OP_FSQRT_S: emit_fsqrt_s(e, 0, 0); break;
        case OP_FABS_S:  emit_fabs_s(e, 0, 0);  break;
        case OP_FNEG_S:  emit_fneg_s(e, 0, 0);  break;
    }
    emit_fmov_w32_s(e, W0, 0);
    emit_store_guest_reg(ctx, rd, W0);
}

static void translate_fp_f64_unary(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1) {
    if (rd == 0 || rd == 31) return;
    emit_ctx_t *e = &ctx->emit;
    flush_pending_write(ctx);
    emit_load_guest_reg(ctx, W0, rs1);
    emit_load_guest_reg(ctx, W1, rs1 + 1);
    emit_orr_x64_lsl(e, W0, W0, W1, 32);
    emit_fmov_d_x64(e, 0, W0);
    switch (opcode) {
        case OP_FSQRT_D: emit_fsqrt_d(e, 0, 0); break;
        case OP_FABS_D:  emit_fabs_d(e, 0, 0);  break;
        case OP_FNEG_D:  emit_fneg_d(e, 0, 0);  break;
    }
    emit_fmov_x64_d(e, W0, 0);
    emit_store_guest_reg(ctx, rd, W0);
    emit_lsr_x64_imm(e, W1, W0, 32);
    emit_store_guest_reg(ctx, rd + 1, W1);
}

static void translate_fp_f32_cmp(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    flush_pending_write(ctx);
    emit_load_guest_reg(ctx, W0, rs1);
    emit_load_guest_reg(ctx, W1, rs2);
    emit_fmov_s_w32(e, 0, W0);
    emit_fmov_s_w32(e, 1, W1);
    emit_fcmp_s(e, 0, 1);
    a64_cond_t cond = COND_AL;
    switch (opcode) {
        case OP_FEQ_S: cond = COND_EQ; break;
        case OP_FLT_S: cond = COND_MI; break; // N=1 (LT)
        case OP_FLE_S: cond = COND_LS; break; // C=0 or Z=1 (LE)
    }
    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        emit_cset_w32(e, hd, cond);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_cset_w32(e, W0, cond);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

static void translate_fp_f64_cmp(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    flush_pending_write(ctx);
    emit_load_guest_reg(ctx, W0, rs1);
    emit_load_guest_reg(ctx, W1, rs1 + 1);
    emit_orr_x64_lsl(e, W0, W0, W1, 32);
    emit_load_guest_reg(ctx, W1, rs2);
    emit_load_guest_reg(ctx, W2, rs2 + 1);
    emit_orr_x64_lsl(e, W1, W1, W2, 32);
    emit_fmov_d_x64(e, 0, W0);
    emit_fmov_d_x64(e, 1, W1);
    emit_fcmp_d(e, 0, 1);
    a64_cond_t cond = COND_AL;
    switch (opcode) {
        case OP_FEQ_D: cond = COND_EQ; break;
        case OP_FLT_D: cond = COND_MI; break;
        case OP_FLE_D: cond = COND_LS; break;
    }
    a64_reg_t hd = guest_host_reg(ctx, rd);
    if (hd != A64_NOREG) {
        emit_cset_w32(e, hd, cond);
        reg_cache_mark_written(ctx, rd);
    } else {
        emit_cset_w32(e, W0, cond);
        emit_store_guest_reg(ctx, rd, W0);
    }
}

static void translate_fp_cvt(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    flush_pending_write(ctx);
    
    switch (opcode) {
        case OP_FCVT_S_D: // D -> S
            emit_load_guest_reg(ctx, W0, rs1);
            emit_load_guest_reg(ctx, W1, rs1 + 1);
            emit_orr_x64_lsl(e, W0, W0, W1, 32);
            emit_fmov_d_x64(e, 0, W0);
            emit_fcvt_s_d(e, 0, 0);
            emit_fmov_w32_s(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            break;
        case OP_FCVT_D_S: // S -> D
            if (rd == 31) return;
            emit_load_guest_reg(ctx, W0, rs1);
            emit_fmov_s_w32(e, 0, W0);
            emit_fcvt_d_s(e, 0, 0);
            emit_fmov_x64_d(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            emit_lsr_x64_imm(e, W1, W0, 32);
            emit_store_guest_reg(ctx, rd + 1, W1);
            break;
        case OP_FCVT_W_S: // S -> W signed
            emit_load_guest_reg(ctx, W0, rs1);
            emit_fmov_s_w32(e, 0, W0);
            emit_fcvtzs_w32_s(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            break;
        case OP_FCVT_WU_S: // S -> W unsigned
            emit_load_guest_reg(ctx, W0, rs1);
            emit_fmov_s_w32(e, 0, W0);
            emit_fcvtzu_w32_s(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            break;
        case OP_FCVT_S_W: // W signed -> S
            emit_load_guest_reg(ctx, W0, rs1);
            emit_scvtf_s_w32(e, 0, W0);
            emit_fmov_w32_s(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            break;
        case OP_FCVT_S_WU: // W unsigned -> S
            emit_load_guest_reg(ctx, W0, rs1);
            emit_ucvtf_s_w32(e, 0, W0);
            emit_fmov_w32_s(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            break;
        case OP_FCVT_W_D: // D -> W signed
            emit_load_guest_reg(ctx, W0, rs1);
            emit_load_guest_reg(ctx, W1, rs1 + 1);
            emit_orr_x64_lsl(e, W0, W0, W1, 32);
            emit_fmov_d_x64(e, 0, W0);
            emit_fcvtzs_w32_d(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            break;
        case OP_FCVT_WU_D: // D -> W unsigned
            emit_load_guest_reg(ctx, W0, rs1);
            emit_load_guest_reg(ctx, W1, rs1 + 1);
            emit_orr_x64_lsl(e, W0, W0, W1, 32);
            emit_fmov_d_x64(e, 0, W0);
            emit_fcvtzu_w32_d(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            break;
        case OP_FCVT_D_W: // W signed -> D
            if (rd == 31) return;
            emit_load_guest_reg(ctx, W0, rs1);
            emit_scvtf_d_w32(e, 0, W0);
            emit_fmov_x64_d(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            emit_lsr_x64_imm(e, W1, W0, 32);
            emit_store_guest_reg(ctx, rd + 1, W1);
            break;
        case OP_FCVT_D_WU: // W unsigned -> D
            if (rd == 31) return;
            emit_load_guest_reg(ctx, W0, rs1);
            emit_ucvtf_d_w32(e, 0, W0);
            emit_fmov_x64_d(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            emit_lsr_x64_imm(e, W1, W0, 32);
            emit_store_guest_reg(ctx, rd + 1, W1);
            break;
        case OP_FCVT_L_S: // S -> L signed
            if (rd == 31) return;
            emit_load_guest_reg(ctx, W0, rs1);
            emit_fmov_s_w32(e, 0, W0);
            emit_fcvtzs_x64_s(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            emit_lsr_x64_imm(e, W1, W0, 32);
            emit_store_guest_reg(ctx, rd + 1, W1);
            break;
        case OP_FCVT_LU_S: // S -> L unsigned
            if (rd == 31) return;
            emit_load_guest_reg(ctx, W0, rs1);
            emit_fmov_s_w32(e, 0, W0);
            emit_fcvtzu_x64_s(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            emit_lsr_x64_imm(e, W1, W0, 32);
            emit_store_guest_reg(ctx, rd + 1, W1);
            break;
        case OP_FCVT_S_L: // L signed -> S
            emit_load_guest_reg(ctx, W0, rs1);
            emit_load_guest_reg(ctx, W1, rs1 + 1);
            emit_orr_x64_lsl(e, W0, W0, W1, 32);
            emit_scvtf_s_x64(e, 0, W0);
            emit_fmov_w32_s(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            break;
        case OP_FCVT_S_LU: // L unsigned -> S
            emit_load_guest_reg(ctx, W0, rs1);
            emit_load_guest_reg(ctx, W1, rs1 + 1);
            emit_orr_x64_lsl(e, W0, W0, W1, 32);
            emit_ucvtf_s_x64(e, 0, W0);
            emit_fmov_w32_s(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            break;
        case OP_FCVT_L_D: // D -> L signed
            if (rd == 31) return;
            emit_load_guest_reg(ctx, W0, rs1);
            emit_load_guest_reg(ctx, W1, rs1 + 1);
            emit_orr_x64_lsl(e, W0, W0, W1, 32);
            emit_fmov_d_x64(e, 0, W0);
            emit_fcvtzs_x64_d(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            emit_lsr_x64_imm(e, W1, W0, 32);
            emit_store_guest_reg(ctx, rd + 1, W1);
            break;
        case OP_FCVT_LU_D: // D -> L unsigned
            if (rd == 31) return;
            emit_load_guest_reg(ctx, W0, rs1);
            emit_load_guest_reg(ctx, W1, rs1 + 1);
            emit_orr_x64_lsl(e, W0, W0, W1, 32);
            emit_fmov_d_x64(e, 0, W0);
            emit_fcvtzu_x64_d(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            emit_lsr_x64_imm(e, W1, W0, 32);
            emit_store_guest_reg(ctx, rd + 1, W1);
            break;
        case OP_FCVT_D_L: // L signed -> D
            if (rd == 31) return;
            emit_load_guest_reg(ctx, W0, rs1);
            emit_load_guest_reg(ctx, W1, rs1 + 1);
            emit_orr_x64_lsl(e, W0, W0, W1, 32);
            emit_scvtf_d_x64(e, 0, W0);
            emit_fmov_x64_d(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            emit_lsr_x64_imm(e, W1, W0, 32);
            emit_store_guest_reg(ctx, rd + 1, W1);
            break;
        case OP_FCVT_D_LU: // L unsigned -> D
            if (rd == 31) return;
            emit_load_guest_reg(ctx, W0, rs1);
            emit_load_guest_reg(ctx, W1, rs1 + 1);
            emit_orr_x64_lsl(e, W0, W0, W1, 32);
            emit_ucvtf_d_x64(e, 0, W0);
            emit_fmov_x64_d(e, W0, 0);
            emit_store_guest_reg(ctx, rd, W0);
            emit_lsr_x64_imm(e, W1, W0, 32);
            emit_store_guest_reg(ctx, rd + 1, W1);
            break;
    }
}

void translate_fp_r_type(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd,
                         uint8_t rs1, uint8_t rs2) {
    switch (opcode) {
        case OP_FADD_S: case OP_FSUB_S: case OP_FMUL_S: case OP_FDIV_S:
            translate_fp_f32_arith(ctx, opcode, rd, rs1, rs2); break;
        case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D:
            translate_fp_f64_arith(ctx, opcode, rd, rs1, rs2); break;
        case OP_FSQRT_S: case OP_FABS_S: case OP_FNEG_S:
            translate_fp_f32_unary(ctx, opcode, rd, rs1); break;
        case OP_FSQRT_D: case OP_FABS_D: case OP_FNEG_D:
            translate_fp_f64_unary(ctx, opcode, rd, rs1); break;
        case OP_FEQ_S: case OP_FLT_S: case OP_FLE_S:
            translate_fp_f32_cmp(ctx, opcode, rd, rs1, rs2); break;
        case OP_FEQ_D: case OP_FLT_D: case OP_FLE_D:
            translate_fp_f64_cmp(ctx, opcode, rd, rs1, rs2); break;
        case OP_FCVT_W_S: case OP_FCVT_WU_S: case OP_FCVT_S_W: case OP_FCVT_S_WU:
        case OP_FCVT_W_D: case OP_FCVT_WU_D: case OP_FCVT_D_W: case OP_FCVT_D_WU:
        case OP_FCVT_D_S: case OP_FCVT_S_D:
        case OP_FCVT_L_S: case OP_FCVT_LU_S: case OP_FCVT_S_L: case OP_FCVT_S_LU:
        case OP_FCVT_L_D: case OP_FCVT_LU_D: case OP_FCVT_D_L: case OP_FCVT_D_LU:
            translate_fp_cvt(ctx, opcode, rd, rs1); break;
    }
}

// ============================================================================
// Main translation function
// ============================================================================

translated_block_fn translate_block(translate_ctx_t *ctx) {
    dbt_cpu_state_t *cpu = ctx->cpu;
    emit_ctx_t *e = &ctx->emit;

    dbt_jit_writable_begin();

    // Reset emitter
    emit_init(e, cpu->code_buffer, cpu->code_buffer_size);

    // Save entry point
    void *entry = emit_ptr(e);

    ctx->guest_pc = cpu->pc;
    ctx->block_start_pc = cpu->pc;
    ctx->inst_count = 0;
    ctx->side_exit_emitted = 0;
    ctx->deferred_exit_count = 0;
    ctx->pc_map_count = 0;
    ctx->pending_write.valid = false;
    ctx->emit.rax_pending = false;
    ctx->pending_cond.valid = false;
    ctx->pending_flags.valid = false;
    ctx->pending_shift.valid = false;
    ctx->current_inst_idx = 0;
    ctx->has_backedge = false;
    ctx->backedge_target_pc = 0;
    ctx->backedge_target_count = 0;
    ctx->exit_idx = 0;
    memset(ctx->side_exit_pcs, 0, sizeof(ctx->side_exit_pcs));
    memset(ctx->dead_temp_skip, 0, sizeof(ctx->dead_temp_skip));
    reg_alloc_reset(ctx);
    const_prop_reset(ctx);
    bounds_elim_reset(ctx);

    if (a64_emit_trace_matches_pc(cpu->pc)) {
        fprintf(stderr, "A64 prescan begin pc=0x%08X\n", cpu->pc);
    }

    // Prescan for dead temporary elimination
    reg_alloc_prescan(ctx, cpu->pc);

    if (a64_emit_trace_matches_pc(cpu->pc)) {
        fprintf(stderr, "A64 prescan end pc=0x%08X\n", cpu->pc);
    }

    if (DBT_TRACE) {
        fprintf(stderr, "DBT: Translating block at PC=0x%08X (AArch64)\n", cpu->pc);
    }

    if (a64_emit_trace_matches_pc(cpu->pc)) {
        fprintf(stderr, "A64 translate begin pc=0x%08X\n", cpu->pc);
    }

    ctx->divrem.valid = false;
    while (ctx->inst_count < MAX_BLOCK_INSTS) {
        if (ctx->guest_pc >= cpu->code_limit ||
            (cpu->code_limit - ctx->guest_pc) < 4) {
            emit_exit_with_info(ctx, EXIT_FAULT_FETCH, ctx->guest_pc, ctx->guest_pc);
            goto block_done;
        }
        if (cpu->align_traps_enabled && (ctx->guest_pc & 3u) != 0) {
            emit_exit_with_info(ctx, EXIT_FAULT_FETCH, ctx->guest_pc, ctx->guest_pc);
            goto block_done;
        }

        // Flush pending writes at back-edge targets
        if (is_backedge_target(ctx, ctx->guest_pc)) {
            flush_pending_write(ctx);
            const_prop_reset_loop_written(ctx);
            bounds_elim_reset(ctx);
        }

        // Record guest PC → host offset
        if (ctx->pc_map_count < MAX_BLOCK_INSTS) {
            ctx->pc_map[ctx->pc_map_count].guest_pc = ctx->guest_pc;
            ctx->pc_map[ctx->pc_map_count].host_offset = emit_offset(e);
            ctx->pc_map_count++;
        }

        // Fetch and decode
        uint32_t raw = *(uint32_t *)(cpu->mem_base + ctx->guest_pc);
        decoded_inst_t inst = decode_instruction(raw);
        divrem_note(ctx, &inst, is_backedge_target(ctx, ctx->guest_pc));

        if (DBT_TRACE) {
            fprintf(stderr, "  [%d] PC=0x%08X: raw=0x%08X op=0x%02X rd=%d rs1=%d rs2=%d imm=%d\n",
                    ctx->inst_count, ctx->guest_pc, raw, inst.opcode,
                    inst.rd, inst.rs1, inst.rs2, inst.imm);
        }

        if (a64_emit_trace_matches_pc(ctx->block_start_pc)) {
            fprintf(stderr, "A64 translate inst idx=%d pc=0x%08X raw=0x%08X op=0x%02X imm=%d\n",
                    ctx->inst_count, ctx->guest_pc, raw, inst.opcode, inst.imm);
        }

        ctx->current_inst_idx = ctx->inst_count;
        select_carry_copy(ctx);

        // Translate based on opcode
        switch (inst.opcode) {
            // Arithmetic
            case OP_ADD:  translate_add(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SUB:  translate_sub(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_ADDI: translate_addi(ctx, inst.rd, inst.rs1, inst.imm); break;

            // Logical
            case OP_AND:  translate_and(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_OR:   translate_or(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_XOR:
                if (try_select_fusion(ctx, &inst)) break;
                translate_xor(ctx, inst.rd, inst.rs1, inst.rs2);
                break;
            case OP_ANDI: translate_andi(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_ORI:  translate_ori(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_XORI: translate_xori(ctx, inst.rd, inst.rs1, inst.imm); break;

            // Shifts
            case OP_SLL:  translate_sll(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SRL:  translate_srl(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SRA:  translate_sra(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLLI: translate_slli(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_SRLI: translate_srli(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_SRAI: translate_srai(ctx, inst.rd, inst.rs1, inst.imm); break;

            // Comparisons
            case OP_SLT:  translate_slt(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLTU: translate_sltu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SEQ:  translate_seq(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SNE:  translate_sne(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SGT:  translate_sgt(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SGTU: translate_sgtu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLE:  translate_sle(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLEU: translate_sleu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SGE:  translate_sge(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SGEU: translate_sgeu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLTI: translate_slti(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_SLTIU:translate_sltiu(ctx, inst.rd, inst.rs1, inst.imm); break;

            // Multiply/Divide
            case OP_MUL:  translate_mul(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_MULH: translate_mulh(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_MULHU: translate_mulhu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_DIV:  translate_div(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_REM:  translate_rem(ctx, inst.rd, inst.rs1, inst.rs2); break;

            // Floating-point
            case OP_FADD_S: case OP_FSUB_S: case OP_FMUL_S: case OP_FDIV_S:
            case OP_FSQRT_S: case OP_FEQ_S: case OP_FLT_S: case OP_FLE_S:
            case OP_FCVT_W_S: case OP_FCVT_WU_S: case OP_FCVT_S_W: case OP_FCVT_S_WU:
            case OP_FNEG_S: case OP_FABS_S:
            case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D:
            case OP_FSQRT_D: case OP_FEQ_D: case OP_FLT_D: case OP_FLE_D:
            case OP_FCVT_W_D: case OP_FCVT_WU_D: case OP_FCVT_D_W: case OP_FCVT_D_WU:
            case OP_FCVT_D_S: case OP_FCVT_S_D: case OP_FNEG_D: case OP_FABS_D:
            case OP_FCVT_L_S: case OP_FCVT_LU_S: case OP_FCVT_S_L: case OP_FCVT_S_LU:
            case OP_FCVT_L_D: case OP_FCVT_LU_D: case OP_FCVT_D_L: case OP_FCVT_D_LU:
                translate_fp_r_type(ctx, inst.opcode, inst.rd, inst.rs1, inst.rs2);
                break;

            // Upper immediate
            case OP_LUI:  translate_lui(ctx, inst.rd, inst.imm); break;

            // Memory
            case OP_LDW:  translate_ldw(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_LDH:  translate_ldh(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_LDB:  translate_ldb(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_LDHU: translate_ldhu(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_LDBU: translate_ldbu(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_STW:  translate_stw(ctx, inst.rs1, inst.rs2, inst.imm); break;
            case OP_STH:  translate_sth(ctx, inst.rs1, inst.rs2, inst.imm); break;
            case OP_STB:  translate_stb(ctx, inst.rs1, inst.rs2, inst.imm); break;

            // Control flow (block-ending)
            case OP_JAL:
                translate_jal(ctx, inst.rd, inst.imm);
                goto block_done;

            case OP_JALR:
                translate_jalr(ctx, inst.rd, inst.rs1, inst.imm);
                goto block_done;

            case OP_BEQ:
                if (translate_beq(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                break;

            case OP_BNE:
                if (translate_bne(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                break;

            case OP_BLT:
                if (translate_blt(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                break;

            case OP_BGE:
                if (translate_bge(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                break;

            case OP_BLTU:
                if (translate_bltu(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                break;

            case OP_BGEU:
                if (translate_bgeu(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                break;

            // Special (block-ending)
            case OP_HALT:
                translate_halt(ctx);
                goto block_done;

            case OP_DEBUG:
                translate_debug(ctx, inst.rs1);
                goto block_done;

            case OP_YIELD:
                translate_yield(ctx);
                goto block_done;

            case OP_ASSERT_EQ:
                translate_assert_eq(ctx, inst.rs1, inst.rs2);
                break;

            case OP_NOP:
                translate_nop(ctx);
                break;

            default:
                // Illegal opcode: a fault when executed (SPEC.md 4.6), not when translated
                emit_exit(ctx, EXIT_ILLEGAL, ctx->guest_pc);
                goto block_done;
        }

        ctx->guest_pc += 4;
        ctx->inst_count++;
    }

    // Reached max instructions: the next block begins at guest_pc, and the
    // exit is a chainable one (a plain jump's), not a trip through the
    // dispatcher -- which it was: a straight run past MAX_BLOCK_INSTS paid a
    // lookup every time it executed (the COBOL islands' loop with the
    // division-by-ten reciprocal: 3,000,000 lookups, 0.10 -> 0.21 s).
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) ctx->block->exits[ctx->exit_idx].branch_pc = ctx->guest_pc;
    emit_exit_chained(ctx, ctx->guest_pc, ctx->exit_idx++);

block_done:
    if (ctx->block) {
        ctx->block->reg_cache_hits = ctx->reg_cache_hits;
        ctx->block->reg_cache_misses = ctx->reg_cache_misses;
    }
    cpu->code_buffer_used = emit_offset(e);
    a64_dump_emitted_block(ctx, entry);

#ifdef __aarch64__
    // ARM I-cache is not coherent with D-cache — must flush after writing code
    dbt_clear_icache(entry, (uint8_t *)entry + cpu->code_buffer_used);
#endif

    dbt_jit_writable_end();

    return (translated_block_fn)entry;
}

// ============================================================================
// Intrinsic recognition: emit native stubs for known functions (AArch64)
// ============================================================================

// Helper: emit stub prologue (save LR around host BLR calls)
// STP X29, X30, [SP, #-16]!
static void emit_a64_stub_prologue(emit_ctx_t *e) {
    // In STP/LDP, register 31 in the Rn field = SP (not XZR)
    emit_stp_x64_pre(e, W29, W30, WZR, -16);  // WZR=31=SP in load/store context
}

// Helper: emit stub epilogue with RAS prediction + inline lookup.
// Replaces the old EXIT_INDIRECT path that bypassed all chaining.
static void emit_a64_stub_epilogue(translate_ctx_t *ctx) {
    emit_ctx_t *e = &ctx->emit;

    // Restore host frame (STP was done in prologue)
    emit_ldp_x64_post(e, W29, W30, WZR, 16);

    // Load guest return address
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(REG_LR));

    // Intrinsic stubs don't use the register cache. Temporarily disable it
    // so reg_cache_flush() inside emit_ras_predict/emit_inline_lookup
    // doesn't flush stale allocations left over from a previous block.
    bool saved_rc = ctx->reg_cache_enabled;
    bool saved_pw = ctx->pending_write.valid;
    bool saved_pc = ctx->pending_cond.valid;
    ctx->reg_cache_enabled = false;
    ctx->pending_write.valid = false;
    ctx->pending_cond.valid = false;

    // Use the same dispatch as translate_jalr for returns
    if (ctx->ras_enabled && ctx->inline_lookup_enabled && ctx->cache && !dbt_no_chain) {
        emit_ras_predict(ctx, W0);
    } else if (ctx->inline_lookup_enabled && ctx->cache && !dbt_no_chain) {
        emit_inline_lookup(ctx, W0);
    } else {
        emit_str_w32_imm(e, W0, W20, CPU_PC_OFFSET);
        emit_mov_w32_imm32(e, W0, EXIT_INDIRECT);
        emit_str_w32_imm(e, W0, W20, CPU_EXIT_REASON_OFFSET);
        emit_ret_lr(e);
    }

    ctx->reg_cache_enabled = saved_rc;
    ctx->pending_write.valid = saved_pw;
    ctx->pending_cond.valid = saved_pc;
}

// The function tier's counters (translate.h).  x16 and x17 hold nothing
// between guest instructions here, and cbnz leaves the flags alone.
uint32_t *(*dbt_ftier_count_at)(uint32_t pc);
uint32_t *(*dbt_ftier_count_in)(uint32_t pc);
uint32_t dbt_ftier_wanted;

static void emit_ftier_count(translate_ctx_t *ctx, uint32_t *ctr, uint32_t pc, bool in_block) {
    emit_ctx_t *e = &ctx->emit;
    flush_pending_cond(ctx);                    // on both paths, as a loop head does
    flush_pending_write(ctx);
    emit_mov_x64_imm64(e, W16, (uint64_t)(uintptr_t)ctr);
    emit_ldr_w32_imm(e, W17, W16, 0);
    emit_sub_w32_imm(e, W17, W17, 1);
    emit_str_w32_imm(e, W17, W16, 0);
    size_t skip = emit_offset(e);
    emit_cbnz_w32(e, W17, 0);
    // The registers that differ from cr: those dirty here, and those a loop
    // in the block writes, which a back-edge brings round in host registers
    // without storing them (as the deferred exits allow for) -- to anywhere
    // in the loop, not its head alone (DBT-39).  Not before the prologue:
    // nothing is in host registers there.
    if (ctx->reg_cache_enabled)
        for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
            int8_t g = ctx->reg_alloc[i].guest_reg;
            if (g <= 0) continue;
            if (ctx->reg_alloc[i].dirty || (in_block && (ctx->loop_written_regs & (1u << (uint8_t)g))))
                emit_str_w32_imm(e, reg_alloc_hosts[i], W20, GUEST_REG_OFFSET(g));
        }
    emit_mov_x64_imm64(e, W16, (uint64_t)(uintptr_t)&dbt_ftier_wanted);
    emit_mov_w32_imm32(e, W17, 1);
    emit_str_w32_imm(e, W17, W16, 0);
    emit_mov_w32_imm32(e, W17, pc);
    emit_str_w32_imm(e, W17, W20, CPU_PC_OFFSET);
    emit_mov_w32_imm32(e, W17, EXIT_INDIRECT);
    emit_str_w32_imm(e, W17, W20, CPU_EXIT_REASON_OFFSET);
    emit_ret_lr(e);
    if (!e->overflow) {
        uint32_t *w = (uint32_t *)(e->buf + skip);
        *w |= (((uint32_t)(emit_offset(e) - skip) >> 2) & 0x7FFFFu) << 5;
    }
}

// Helper: emit BLR to a host function via X8
static void emit_a64_call_host(emit_ctx_t *e, void *fn) {
    emit_mov_x64_imm64(e, W8, (uint64_t)(uintptr_t)fn);
    emit_blr(e, W8);
}

// Helper: combine two 32-bit guest regs (lo, hi) into X0 as a 64-bit double
// Loads regs[lo_reg] → W0, regs[hi_reg] → W1, combines: X0 = W0 | (X1 << 32)
static void emit_a64_load_f64_args(emit_ctx_t *e, int lo_reg, int hi_reg) {
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(lo_reg));
    emit_ldr_w32_imm(e, W1, W20, GUEST_REG_OFFSET(hi_reg));
    // ORR X0, X0, X1, LSL #32
    emit_orr_x64_lsl(e, W0, W0, W1, 32);
    // FMOV D0, X0
    emit_fmov_d_x64(e, 0, W0);
}

// Helper: store D0 result to guest r1:r2 (lo:hi)
static void emit_a64_store_f64_result(emit_ctx_t *e) {
    // FMOV X0, D0
    emit_fmov_x64_d(e, W0, 0);
    // Store low 32 bits to r1
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));
    // LSR X0, X0, #32 → high 32 bits
    emit_lsr_x64_imm(e, W0, W0, 32);
    // Store to r2
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(2));
}

// ---- Shared helpers for intrinsic stubs ----

// Patch an array of CBZ/B.cond sites. Both use imm19 at bits[23:5].
static void patch_imm19_branches(emit_ctx_t *e, size_t *offsets, int count, size_t target) {
    for (int i = 0; i < count; i++) {
        int32_t rel = (int32_t)(target - offsets[i]);
        uint32_t *patch = a64_patch_ptr(e, offsets[i]);
        int32_t imm19 = rel >> 2;
        *patch = (*patch & ~(0x7FFFF << 5)) | ((imm19 & 0x7FFFF) << 5);
    }
}

// Emit a fault return sequence for intrinsic stubs (restores stack frame first).
//
// info_reg holds the guest fault address. It may be W0 (common for dest/a
// ranges). Store exit_info BEFORE reusing W0 as scratch for PC/reason, or a
// call with info_reg==W0 reports the exit reason (e.g. 7) as the address.
static void emit_a64_stub_fault_exit(translate_ctx_t *ctx, exit_reason_t reason, a64_reg_t info_reg) {
    emit_ctx_t *e = &ctx->emit;
    emit_ldp_x64_post(e, W29, W30, WZR, 16);
    emit_str_w32_imm(e, info_reg, W20, CPU_EXIT_INFO_OFFSET);
    emit_mov_w32_imm32(e, W0, ctx->guest_pc);
    emit_str_w32_imm(e, W0, W20, CPU_PC_OFFSET);
    emit_mov_w32_imm32(e, W0, (uint32_t)reason);
    emit_str_w32_imm(e, W0, W20, CPU_EXIT_REASON_OFFSET);
    emit_ret_lr(e);
}

// Dynamic access check for intrinsic stubs.
// Emits branches to caller-provided fault target patch list.
// Semantics match x86 DBT dynamic checks:
//   - size == 0 => success
//   - bounds check on [addr, addr+size)
//   - MMIO-disabled overlap check
//   - W^X check for stores
static void emit_stub_range_check_a64(translate_ctx_t *ctx,
                                      a64_reg_t addr_reg,
                                      a64_reg_t size_reg,
                                      bool is_store,
                                      size_t *fault_patches,
                                      int *fault_count) {
    emit_ctx_t *e = &ctx->emit;
    dbt_cpu_state_t *cpu = ctx->cpu;

    if (cpu->bounds_checks_disabled) return;

    size_t ok_patches[4];
    int ok_count = 0;

    // size == 0 => ok
    ok_patches[ok_count++] = emit_offset(e);
    emit_cbz_w32(e, size_reg, 0);

    // size > mem_size => fault
    emit_ldr_w32_imm(e, W3, W20, CPU_MEM_SIZE_OFFSET);
    emit_cmp_w32_w32(e, size_reg, W3);
    fault_patches[(*fault_count)++] = emit_offset(e);
    emit_b_cond(e, COND_HI, 0);

    // addr > mem_size - size => fault
    emit_sub_w32(e, W4, W3, size_reg);
    emit_cmp_w32_w32(e, addr_reg, W4);
    fault_patches[(*fault_count)++] = emit_offset(e);
    emit_b_cond(e, COND_HI, 0);

    // MMIO disabled window overlap check for dynamic ranges
    if (!cpu->mmio_enabled && cpu->mmio_base != 0) {
        // end = addr + size
        emit_add_w32(e, W5, addr_reg, size_reg);

        // if end <= mmio_base => ok
        emit_mov_w32_imm32(e, W4, cpu->mmio_base);
        emit_cmp_w32_w32(e, W5, W4);
        ok_patches[ok_count++] = emit_offset(e);
        emit_b_cond(e, COND_LS, 0);

        // if addr >= mmio_base + 0x10000 => ok
        emit_mov_w32_imm32(e, W4, cpu->mmio_base + 0x10000);
        emit_cmp_w32_w32(e, addr_reg, W4);
        ok_patches[ok_count++] = emit_offset(e);
        emit_b_cond(e, COND_HS, 0);

        // overlap => fault
        emit_cmp_w32_w32(e, WZR, WZR);  // Always EQ
        fault_patches[(*fault_count)++] = emit_offset(e);
        emit_b_cond(e, COND_EQ, 0);
    }

    // W^X check — stores only
    if (is_store && cpu->wxorx_enabled) {
        uint32_t wx_limit = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
        if (wx_limit > 0) {
            emit_mov_w32_imm32(e, W4, wx_limit);
            emit_cmp_w32_w32(e, addr_reg, W4);
            fault_patches[(*fault_count)++] = emit_offset(e);
            emit_b_cond(e, COND_LO, 0);
        }
    }

    patch_imm19_branches(e, ok_patches, ok_count, emit_offset(e));
}

// memcpy / memmove stub
// Guest: r3=dest, r4=src, r5=count, r1=return(dest)
static bool emit_native_memcpy_stub_a64(translate_ctx_t *ctx, translated_block_t *block,
                                         bool is_memmove) {
    emit_ctx_t *e = &ctx->emit;

    emit_a64_stub_prologue(e);

    // Load guest regs
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));   // dest
    emit_ldr_w32_imm(e, W1, W20, GUEST_REG_OFFSET(4));   // src
    emit_ldr_w32_imm(e, W2, W20, GUEST_REG_OFFSET(5));   // count

    // Store dest as return value in r1
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));

    // count == 0 => no-op
    size_t done_patch = emit_offset(e);
    emit_cbz_w32(e, W2, 0);

    // Dynamic checks: src (load) and dest (store)
    size_t fault_load_patches[8];
    int fault_load_count = 0;
    size_t fault_store_patches[8];
    int fault_store_count = 0;
    emit_stub_range_check_a64(ctx, W1, W2, false, fault_load_patches, &fault_load_count);
    emit_stub_range_check_a64(ctx, W0, W2, true, fault_store_patches, &fault_store_count);

    // Bounds OK — convert guest addresses to host pointers
    emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);
    emit_add_x64_x64_w32_uxtw(e, W1, W21, W1);

    // Call host memcpy/memmove
    if (is_memmove) {
        emit_a64_call_host(e, (void *)memmove);
    } else {
        emit_a64_call_host(e, (void *)memcpy);
    }

    size_t done_offset = emit_offset(e);
    patch_imm19_branches(e, &done_patch, 1, done_offset);
    emit_a64_stub_epilogue(ctx);

    size_t fault_load_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_LOAD, W1);

    size_t fault_store_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_STORE, W0);

    patch_imm19_branches(e, fault_load_patches, fault_load_count, fault_load_offset);
    patch_imm19_branches(e, fault_store_patches, fault_store_count, fault_store_offset);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

/* The guest's memcmp returns *p1 - *p2 at the first difference, not merely
 * a sign.  C only promises the sign, but the differential harnesses compare
 * engine outputs byte for byte, so the stub has to return what the guest
 * code would have returned rather than what the host's memcmp happens to.
 * Mirrors s32_memcmp_exact in translate.c; regression/tests/stdlib-memcmp-order
 * pins the contract and fails on an inverted sign or a skipped byte 0. */
static int s32_memcmp_exact_a64(const unsigned char *a, const unsigned char *b, uint32_t n) {
    for (uint32_t i = 0; i < n; i++)
        if (a[i] != b[i]) return (int)a[i] - (int)b[i];
    return 0;
}

// memcmp stub
// Guest: r3=a, r4=b, r5=n -> r1=result
// Both operands are reads, so both range checks are loads.  COBOL routes
// every comparison of two identical unsigned DISPLAY descriptors here (#29),
// which is what makes this a hot entry point rather than a libc convenience.
// A hook (hooks.h, docs/dbt-hooks.md): call dbt_hook_call(cpu, mem, idx);
// done returns to r31 as the intrinsic stubs do, a decline branches to the
// routine's implementation (the thunk's jump target) as a chained exit.
static bool emit_hook_stub_a64(translate_ctx_t *ctx, translated_block_t *block, int idx) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t decline_pc = ctx->cpu->hooks[idx].decline_pc;

    if (ctx->cpu->hooks[idx].tier_fn) {
        // A function of the tier (tier.h): called directly with the
        // register file and guest memory, it never declines.  The way in
        // is the cost to beat: through dbt_hook_call it was half the gain.
        emit_a64_stub_prologue(e);
        emit_add_x64_imm(e, W0, W20, GUEST_REG_OFFSET(0));
        emit_mov_x64_x64(e, W1, W21);
        emit_a64_call_host(e, ctx->cpu->hooks[idx].tier_fn);
        size_t resume_patch = 0;
        if (ctx->cpu->hooks[idx].tier_resumes) {
            // the DBT's own tier returns 0, or the pc where the blocks go on
            resume_patch = emit_offset(e);
            emit_cbnz_w32(e, W0, 0);
        }
        emit_a64_stub_epilogue(ctx);
        if (ctx->cpu->hooks[idx].tier_resumes) {
            patch_imm19_branches(e, &resume_patch, 1, emit_offset(e));
            emit_ldp_x64_post(e, W29, W30, WZR, 16);
            emit_str_w32_imm(e, W0, W20, CPU_PC_OFFSET);
            emit_mov_w32_imm32(e, W0, EXIT_INDIRECT);
            emit_str_w32_imm(e, W0, W20, CPU_EXIT_REASON_OFFSET);
            emit_ret_lr(e);
        }
        block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
        block->guest_size = 4;
        return !e->overflow;
    }

    emit_a64_stub_prologue(e);
    emit_mov_x64_x64(e, W0, W20);                  // cpu
    emit_mov_x64_x64(e, W1, W21);                  // guest memory
    emit_mov_w32_imm32(e, W2, (uint32_t)idx);
    emit_a64_call_host(e, (void *)dbt_hook_call);
    size_t decline_patch = emit_offset(e);
    emit_cbnz_w32(e, W0, 0);
    emit_a64_stub_epilogue(ctx);

    patch_imm19_branches(e, &decline_patch, 1, emit_offset(e));
    emit_ldp_x64_post(e, W29, W30, WZR, 16);       // the prologue's frame
    // The stub holds nothing in the register cache: without this,
    // emit_exit_chained's flush would store the previous block's stale
    // allocations over the guest's arguments (as the epilogue notes).
    bool saved_rc = ctx->reg_cache_enabled;
    bool saved_pw = ctx->pending_write.valid;
    bool saved_pc = ctx->pending_cond.valid;
    ctx->reg_cache_enabled = false;
    ctx->pending_write.valid = false;
    ctx->pending_cond.valid = false;
    translated_block_t *saved_block = ctx->block;
    ctx->block = block;                            // so the exit is recorded for chaining
    emit_exit_chained(ctx, decline_pc, 0);
    ctx->block = saved_block;
    ctx->reg_cache_enabled = saved_rc;
    ctx->pending_write.valid = saved_pw;
    ctx->pending_cond.valid = saved_pc;

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// The stub of a tier's function: the function returns into it from under
// the blocks, which may be flushed before it returns, so the stub is where
// no flush takes it back (DBT-48; translate.c has x86-64's).
#define TIER_STUB_BYTES 384
static uint8_t *tier_stub_a64(translate_ctx_t *ctx, int idx, bool may_flush) {
    dbt_hook_t *hk = &ctx->cpu->hooks[idx];
    if (hk->stub) return hk->stub;
    uint8_t *code = cache_keep(ctx->cache, TIER_STUB_BYTES, may_flush);
    if (!code) return NULL;
    translated_block_t none;
    memset(&none, 0, sizeof(none));
    emit_init(&ctx->emit, code, TIER_STUB_BYTES);
    if (!emit_hook_stub_a64(ctx, &none, idx) || ctx->emit.overflow) return NULL;
    dbt_clear_icache(code, code + emit_offset(&ctx->emit));
    return hk->stub = code;
}

static bool emit_native_memcmp_stub_a64(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;

    emit_a64_stub_prologue(e);

    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));   // a
    emit_ldr_w32_imm(e, W1, W20, GUEST_REG_OFFSET(4));   // b
    emit_ldr_w32_imm(e, W2, W20, GUEST_REG_OFFSET(5));   // n

    // n == 0 compares equal and reads nothing, so it must not fault even on
    // an out-of-range pointer: store the result first, then skip the checks.
    emit_mov_w32_imm32(e, W3, 0);
    emit_str_w32_imm(e, W3, W20, GUEST_REG_OFFSET(1));
    size_t done_patch = emit_offset(e);
    emit_cbz_w32(e, W2, 0);

    size_t fault_a_patches[8];
    int fault_a_count = 0;
    size_t fault_b_patches[8];
    int fault_b_count = 0;
    emit_stub_range_check_a64(ctx, W0, W2, false, fault_a_patches, &fault_a_count);
    emit_stub_range_check_a64(ctx, W1, W2, false, fault_b_patches, &fault_b_count);

    // Bounds OK - convert guest addresses to host pointers
    emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);
    emit_add_x64_x64_w32_uxtw(e, W1, W21, W1);

    emit_a64_call_host(e, (void *)s32_memcmp_exact_a64);
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));   // r1 = result

    size_t done_offset = emit_offset(e);
    patch_imm19_branches(e, &done_patch, 1, done_offset);
    emit_a64_stub_epilogue(ctx);

    // Each operand reports its own address, as memcpy's two exits do.
    size_t fault_a_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_LOAD, W0);

    size_t fault_b_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_LOAD, W1);

    patch_imm19_branches(e, fault_a_patches, fault_a_count, fault_a_offset);
    patch_imm19_branches(e, fault_b_patches, fault_b_count, fault_b_offset);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// memchr stub
// Guest: r3=s, r4=c, r5=n -> r1 = where the first c is in s[0..n), or 0
// The guest's memchr reads as far as the first match and no further, so a
// count that reaches past the end of memory is a fault only when the byte
// is not found before it (memchr(p, 0, SIZE_MAX) is how rawmemchr is
// spelled).  So: the search is over what memory there is from s; not
// found, and the count wanted more than that, is the fault the guest's
// own loop would take -- a load at the first address past memory.  With
// -U there are no checks, as in the other stubs.
static bool emit_native_memchr_stub_a64(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;
    dbt_cpu_state_t *cpu = ctx->cpu;
    bool checked = !cpu->bounds_checks_disabled;

    emit_a64_stub_prologue(e);

    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));   // s
    emit_ldr_w32_imm(e, W1, W20, GUEST_REG_OFFSET(4));   // c
    emit_ldr_w32_imm(e, W2, W20, GUEST_REG_OFFSET(5));   // n
    emit_mov_w32_w32(e, W23, W0);                        // the guest address, kept across the call

    // n == 0 reads nothing and finds nothing, whatever s is
    emit_mov_w32_imm32(e, W3, 0);
    emit_str_w32_imm(e, W3, W20, GUEST_REG_OFFSET(1));
    size_t done_patch = emit_offset(e);
    emit_cbz_w32(e, W2, 0);

    size_t fault_s_patch = 0, fault_end_patch = 0;
    if (checked) {
        emit_ldr_w32_imm(e, W3, W20, CPU_MEM_SIZE_OFFSET);
        emit_cmp_w32_w32(e, W0, W3);
        fault_s_patch = emit_offset(e);
        emit_b_cond(e, COND_HS, 0);                      // s itself is past memory
        emit_sub_w32(e, W4, W3, W0);                     // what memory there is from s
        emit_cmp_w32_w32(e, W2, W4);
        size_t fits_patch = emit_offset(e);
        emit_b_cond(e, COND_LS, 0);
        emit_mov_w32_w32(e, W2, W4);
        patch_imm19_branches(e, &fits_patch, 1, emit_offset(e));
    }

    emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);
    emit_a64_call_host(e, (void *)memchr);
    size_t notfound_patch = emit_offset(e);
    emit_cbz_x64(e, W0, 0);
    emit_sub_x64(e, W0, W0, W21);                        // a guest address again
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));
    emit_a64_stub_epilogue(ctx);

    // not found (r1 is 0 already): within the count, or out of memory first?
    patch_imm19_branches(e, &notfound_patch, 1, emit_offset(e));
    if (checked) {
        emit_ldr_w32_imm(e, W2, W20, GUEST_REG_OFFSET(5));
        emit_ldr_w32_imm(e, W3, W20, CPU_MEM_SIZE_OFFSET);
        emit_sub_w32(e, W4, W3, W23);
        emit_cmp_w32_w32(e, W2, W4);
        fault_end_patch = emit_offset(e);
        emit_b_cond(e, COND_HI, 0);
    }
    patch_imm19_branches(e, &done_patch, 1, emit_offset(e));
    emit_a64_stub_epilogue(ctx);

    if (checked) {
        patch_imm19_branches(e, &fault_s_patch, 1, emit_offset(e));
        emit_a64_stub_fault_exit(ctx, EXIT_FAULT_LOAD, W23);
        patch_imm19_branches(e, &fault_end_patch, 1, emit_offset(e));
        emit_ldr_w32_imm(e, W23, W20, CPU_MEM_SIZE_OFFSET);     // the first address past memory
        emit_a64_stub_fault_exit(ctx, EXIT_FAULT_LOAD, W23);
    }

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// memset stub
// Guest: r3=dest, r4=value(byte), r5=count, r1=return(dest)
static bool emit_native_memset_stub_a64(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;

    emit_a64_stub_prologue(e);

    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));   // dest
    emit_ldr_w32_imm(e, W1, W20, GUEST_REG_OFFSET(4));   // value
    emit_ldr_w32_imm(e, W2, W20, GUEST_REG_OFFSET(5));   // count

    // Store dest as return value
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));

    // count == 0 => no-op
    size_t done_patch = emit_offset(e);
    emit_cbz_w32(e, W2, 0);

    size_t fault_store_patches[8];
    int fault_store_count = 0;
    emit_stub_range_check_a64(ctx, W0, W2, true, fault_store_patches, &fault_store_count);

    // Bounds OK
    emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);
    // W1 = value, W2 = count already set

    emit_a64_call_host(e, (void *)memset);

    size_t done_offset = emit_offset(e);
    patch_imm19_branches(e, &done_patch, 1, done_offset);
    emit_a64_stub_epilogue(ctx);

    size_t fault_store_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_STORE, W0);

    patch_imm19_branches(e, fault_store_patches, fault_store_count, fault_store_offset);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// strlen stub
// Guest: r3=str → r1=length
static bool emit_native_strlen_stub_a64(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;
    dbt_cpu_state_t *cpu = ctx->cpu;

    emit_a64_stub_prologue(e);

    // -U (unsafe): emit a direct host strlen call with no generated checks.
    if (cpu->bounds_checks_disabled) {
        emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));
        emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);
        emit_a64_call_host(e, (void *)strlen);
        emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));
        emit_a64_stub_epilogue(ctx);

        block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
        block->guest_size = 4;
        return !e->overflow;
    }

    // Load guest r3 (string pointer)
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));
    // Save guest addr in callee-saved reg for fault reporting.
    emit_mov_w32_w32(e, W23, W0);

    // Bounds check: addr < mem_size
    emit_ldr_w32_imm(e, W3, W20, CPU_MEM_SIZE_OFFSET);
    emit_cmp_w32_w32(e, W0, W3);
    // B.HS → fault (unsigned >=)
    size_t fault_patch_offset = emit_offset(e);
    emit_b_cond(e, COND_HS, 0);  // patch later

    // X0 = X21 + W0, UXTW (host pointer to string start)
    emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);
    // Save host start pointer in callee-saved X19 across the host call.
    emit_mov_x64_x64(e, W19, W0);

    // memchr(str, 0, mem_size - addr)
    emit_mov_w32_imm32(e, W1, 0);          // search for null
    emit_sub_w32(e, W2, W3, W23);          // W2 = mem_size - addr

    emit_a64_call_host(e, (void *)memchr);

    // If NULL (not found) → fault
    emit_cbz_x64(e, W0, 0);  // patch later
    size_t null_patch_offset = emit_offset(e) - 4;

    // length = result - start (both host pointers, 64-bit subtraction)
    emit_sub_x64(e, W0, W0, W19);

    // Store length to guest r1
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));

    emit_a64_stub_epilogue(ctx);

    // Fault path (bounds check or null not found)
    size_t fault_offset = emit_offset(e);

    // Patch the B.HS to jump here
    int32_t fault_rel1 = (int32_t)(fault_offset - fault_patch_offset);
    uint32_t *patch1 = a64_patch_ptr(e, fault_patch_offset);
    int32_t imm19_1 = fault_rel1 >> 2;
    *patch1 = (*patch1 & ~(0x7FFFF << 5)) | ((imm19_1 & 0x7FFFF) << 5);

    // Patch the CBZ to jump here
    int32_t fault_rel2 = (int32_t)(fault_offset - null_patch_offset);
    uint32_t *patch2 = a64_patch_ptr(e, null_patch_offset);
    int32_t imm19_2 = fault_rel2 >> 2;
    *patch2 = (*patch2 & ~(0x7FFFF << 5)) | ((imm19_2 & 0x7FFFF) << 5);

    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_LOAD, W23);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// memswap stub (byte-by-byte swap loop using host pointers)
// Guest: r3=a, r4=b, r5=count, no return value
static bool emit_native_memswap_stub_a64(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;

    emit_a64_stub_prologue(e);

    // Load guest registers
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));   // a
    emit_ldr_w32_imm(e, W1, W20, GUEST_REG_OFFSET(4));   // b
    emit_ldr_w32_imm(e, W2, W20, GUEST_REG_OFFSET(5));   // count

    // count == 0 => no-op
    size_t done_patch = emit_offset(e);
    emit_cbz_w32(e, W2, 0);

    // Dynamic checks: both ranges are stores.
    size_t fault_a_patches[8];
    int fault_a_count = 0;
    size_t fault_b_patches[8];
    int fault_b_count = 0;
    emit_stub_range_check_a64(ctx, W0, W2, true, fault_a_patches, &fault_a_count);
    emit_stub_range_check_a64(ctx, W1, W2, true, fault_b_patches, &fault_b_count);

    // Bounds OK — convert to host pointers
    // X9 = X21 + W0, UXTW (host ptr a)
    emit_add_x64_x64_w32_uxtw(e, W9, W21, W0);
    // X10 = X21 + W1, UXTW (host ptr b)
    emit_add_x64_x64_w32_uxtw(e, W10, W21, W1);
    // W2 = count (loop counter)

    // Byte swap loop:
    //   .Lloop:
    //     CBZ W2, .Ldone
    //     LDRB W3, [X9]
    //     LDRB W4, [X10]
    //     STRB W4, [X9]
    //     STRB W3, [X10]
    //     ADD X9, X9, #1
    //     ADD X10, X10, #1
    //     SUB W2, W2, #1
    //     B .Lloop
    //   .Ldone:

    size_t loop_top = emit_offset(e);

    // CBZ W2, .Ldone (patch later)
    size_t cbz_offset = emit_offset(e);
    emit_cbz_w32(e, W2, 0);  // placeholder

    // LDRB W3, [X9, #0]
    emit_ldrb_imm(e, W3, W9, 0);
    // LDRB W4, [X10, #0]
    emit_ldrb_imm(e, W4, W10, 0);
    // STRB W4, [X9, #0]
    emit_strb_imm(e, W4, W9, 0);
    // STRB W3, [X10, #0]
    emit_strb_imm(e, W3, W10, 0);

    // Advance pointers
    emit_add_x64_imm(e, W9, W9, 1);
    emit_add_x64_imm(e, W10, W10, 1);
    // Decrement counter
    emit_sub_w32_imm(e, W2, W2, 1);
    // B .Lloop
    int32_t loop_rel = (int32_t)(loop_top - emit_offset(e));
    emit_b(e, loop_rel);

    // .Ldone: patch CBZ
    size_t done_offset = emit_offset(e);
    int32_t cbz_rel = (int32_t)(done_offset - cbz_offset);
    uint32_t *cbz_patch = a64_patch_ptr(e, cbz_offset);
    int32_t cbz_imm19 = cbz_rel >> 2;
    *cbz_patch = (*cbz_patch & ~(0x7FFFF << 5)) | ((cbz_imm19 & 0x7FFFF) << 5);

    patch_imm19_branches(e, &done_patch, 1, done_offset);
    emit_a64_stub_epilogue(ctx);

    size_t fault_a_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_STORE, W0);

    size_t fault_b_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_STORE, W1);

    patch_imm19_branches(e, fault_a_patches, fault_a_count, fault_a_offset);
    patch_imm19_branches(e, fault_b_patches, fault_b_count, fault_b_offset);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// ---- Math function stubs (11 signatures) ----

// SIG_F32_F32: float fn(float)
// Guest: r3=float_bits → r1=float_bits
static bool emit_native_math_f32_unary_a64(translate_ctx_t *ctx, translated_block_t *block,
                                            void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    // Load r3 → W0, then FMOV S0, W0
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));
    emit_fmov_s_w32(e, 0, W0);

    emit_a64_call_host(e, host_fn);

    // FMOV W0, S0 → store to r1
    emit_fmov_w32_s(e, W0, 0);
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));

    emit_a64_stub_epilogue(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_F64_F64: double fn(double)
// Guest: r3=low32, r4=high32 → r1=low32, r2=high32
static bool emit_native_math_f64_unary_a64(translate_ctx_t *ctx, translated_block_t *block,
                                            void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    emit_a64_load_f64_args(e, 3, 4);  // r3:r4 → D0

    emit_a64_call_host(e, host_fn);

    emit_a64_store_f64_result(e);  // D0 → r1:r2

    emit_a64_stub_epilogue(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_F32_F32_F32: float fn(float, float)
// Guest: r3=x, r4=y → r1=result
static bool emit_native_math_f32_binary_a64(translate_ctx_t *ctx, translated_block_t *block,
                                             void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    // r3 → S0
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));
    emit_fmov_s_w32(e, 0, W0);
    // r4 → S1
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(4));
    emit_fmov_s_w32(e, 1, W0);

    emit_a64_call_host(e, host_fn);

    // S0 → r1
    emit_fmov_w32_s(e, W0, 0);
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));

    emit_a64_stub_epilogue(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_F64_F64_F64: double fn(double, double)
// Guest: r3:r4=x, r5:r6=y → r1:r2=result
static bool emit_native_math_f64_binary_a64(translate_ctx_t *ctx, translated_block_t *block,
                                             void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    // r3:r4 → D0
    emit_a64_load_f64_args(e, 3, 4);
    // r5:r6 → D1
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(5));
    emit_ldr_w32_imm(e, W1, W20, GUEST_REG_OFFSET(6));
    emit_orr_x64_lsl(e, W0, W0, W1, 32);
    emit_fmov_d_x64(e, 1, W0);

    emit_a64_call_host(e, host_fn);

    emit_a64_store_f64_result(e);

    emit_a64_stub_epilogue(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_F64_F64_I32: double fn(double, int)  — ldexp
// Guest: r3:r4=double, r5=int → r1:r2=result
static bool emit_native_math_f64_i32_a64(translate_ctx_t *ctx, translated_block_t *block,
                                          void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    // r3:r4 → D0
    emit_a64_load_f64_args(e, 3, 4);
    // r5 → W0 (AAPCS64: int arg in W0)
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(5));

    emit_a64_call_host(e, host_fn);

    emit_a64_store_f64_result(e);

    emit_a64_stub_epilogue(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_F32_F32_I32: float fn(float, int)  — ldexpf
// Guest: r3=float, r4=int → r1=result
static bool emit_native_math_f32_i32_a64(translate_ctx_t *ctx, translated_block_t *block,
                                          void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    // r3 → S0
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));
    emit_fmov_s_w32(e, 0, W0);
    // r4 → W0 (int arg)
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(4));

    emit_a64_call_host(e, host_fn);

    // S0 → r1
    emit_fmov_w32_s(e, W0, 0);
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));

    emit_a64_stub_epilogue(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_F64_F64_DPTR: double fn(double, double*)  — modf
// Guest: r3:r4=double, r5=guest_ptr → r1:r2=result, *ptr written
static bool emit_native_math_f64_dptr_a64(translate_ctx_t *ctx, translated_block_t *block,
                                           void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    // r3:r4 → D0
    emit_a64_load_f64_args(e, 3, 4);
    // r5 -> guest pointer (store 8 bytes)
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(5));
    emit_mov_w32_imm32(e, W2, 8);
    size_t fault_patches[8];
    int fault_count = 0;
    emit_stub_range_check_a64(ctx, W0, W2, true, fault_patches, &fault_count);

    // guest ptr -> host ptr in X0
    emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);

    emit_a64_call_host(e, host_fn);

    emit_a64_store_f64_result(e);

    emit_a64_stub_epilogue(ctx);

    size_t fault_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_STORE, W0);
    patch_imm19_branches(e, fault_patches, fault_count, fault_offset);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_F64_F64_IPTR: double fn(double, int*)  — frexp
// Guest: r3:r4=double, r5=guest_ptr → r1:r2=result, *ptr written
static bool emit_native_math_f64_iptr_a64(translate_ctx_t *ctx, translated_block_t *block,
                                           void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    emit_a64_load_f64_args(e, 3, 4);
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(5));
    emit_mov_w32_imm32(e, W2, 4);
    size_t fault_patches[8];
    int fault_count = 0;
    emit_stub_range_check_a64(ctx, W0, W2, true, fault_patches, &fault_count);

    emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);

    emit_a64_call_host(e, host_fn);

    emit_a64_store_f64_result(e);

    emit_a64_stub_epilogue(ctx);

    size_t fault_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_STORE, W0);
    patch_imm19_branches(e, fault_patches, fault_count, fault_offset);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_F32_F32_FPTR: float fn(float, float*)  — modff
// Guest: r3=float, r4=guest_ptr → r1=result, *ptr written
static bool emit_native_math_f32_fptr_a64(translate_ctx_t *ctx, translated_block_t *block,
                                           void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    // r3 → S0
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));
    emit_fmov_s_w32(e, 0, W0);
    // r4 -> guest pointer (store 4 bytes)
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(4));
    emit_mov_w32_imm32(e, W2, 4);
    size_t fault_patches[8];
    int fault_count = 0;
    emit_stub_range_check_a64(ctx, W0, W2, true, fault_patches, &fault_count);

    // guest ptr -> host ptr in X0
    emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);

    emit_a64_call_host(e, host_fn);

    // S0 → r1
    emit_fmov_w32_s(e, W0, 0);
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));

    emit_a64_stub_epilogue(ctx);

    size_t fault_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_STORE, W0);
    patch_imm19_branches(e, fault_patches, fault_count, fault_offset);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_F32_F32_IPTR2: float fn(float, int*)  — frexpf
// Guest: r3=float, r4=guest_ptr → r1=result, *ptr written
static bool emit_native_math_f32_iptr_a64(translate_ctx_t *ctx, translated_block_t *block,
                                           void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(3));
    emit_fmov_s_w32(e, 0, W0);
    emit_ldr_w32_imm(e, W0, W20, GUEST_REG_OFFSET(4));
    emit_mov_w32_imm32(e, W2, 4);
    size_t fault_patches[8];
    int fault_count = 0;
    emit_stub_range_check_a64(ctx, W0, W2, true, fault_patches, &fault_count);

    emit_add_x64_x64_w32_uxtw(e, W0, W21, W0);

    emit_a64_call_host(e, host_fn);

    emit_fmov_w32_s(e, W0, 0);
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));

    emit_a64_stub_epilogue(ctx);

    size_t fault_offset = emit_offset(e);
    emit_a64_stub_fault_exit(ctx, EXIT_FAULT_STORE, W0);
    patch_imm19_branches(e, fault_patches, fault_count, fault_offset);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// SIG_I32_F64: int fn(double)  — isnan, isinf, isfinite
// Guest: r3:r4=double → r1=int result
static bool emit_native_math_i32_f64_a64(translate_ctx_t *ctx, translated_block_t *block,
                                          void *host_fn) {
    emit_ctx_t *e = &ctx->emit;
    emit_a64_stub_prologue(e);

    emit_a64_load_f64_args(e, 3, 4);

    emit_a64_call_host(e, host_fn);

    // Result is in W0 (int), store to r1
    emit_str_w32_imm(e, W0, W20, GUEST_REG_OFFSET(1));

    emit_a64_stub_epilogue(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// Dispatch to the correct math emitter based on signature type
static bool emit_native_math_stub_a64(translate_ctx_t *ctx, translated_block_t *block,
                                       void *host_fn, uint8_t sig) {
    switch (sig) {
        case SIG_F32_F32:      return emit_native_math_f32_unary_a64(ctx, block, host_fn);
        case SIG_F64_F64:      return emit_native_math_f64_unary_a64(ctx, block, host_fn);
        case SIG_F32_F32_F32:  return emit_native_math_f32_binary_a64(ctx, block, host_fn);
        case SIG_F64_F64_F64:  return emit_native_math_f64_binary_a64(ctx, block, host_fn);
        case SIG_F64_F64_I32:  return emit_native_math_f64_i32_a64(ctx, block, host_fn);
        case SIG_F32_F32_I32:  return emit_native_math_f32_i32_a64(ctx, block, host_fn);
        case SIG_F64_F64_DPTR: return emit_native_math_f64_dptr_a64(ctx, block, host_fn);
        case SIG_F64_F64_IPTR: return emit_native_math_f64_iptr_a64(ctx, block, host_fn);
        case SIG_F32_F32_FPTR: return emit_native_math_f32_fptr_a64(ctx, block, host_fn);
        case SIG_F32_F32_IPTR2:return emit_native_math_f32_iptr_a64(ctx, block, host_fn);
        case SIG_I32_F64:      return emit_native_math_i32_f64_a64(ctx, block, host_fn);
        default: return false;
    }
}

// ---- try_emit_intrinsic_a64: main entry point ----

static translated_block_t *try_emit_intrinsic_a64(translate_ctx_t *ctx, uint32_t guest_pc) {
    // A stub's fault is reported at ctx->guest_pc: the routine's entry.
    // Unset, it was whatever the last translation left there, which was
    // the call that reached the routine only by luck (DBT-35).
    ctx->guest_pc = guest_pc;
    dbt_cpu_state_t *cpu = ctx->cpu;
    if (!cpu->intrinsics_enabled) return NULL;

    bool (*emitter)(translate_ctx_t *, translated_block_t *) = NULL;
    bool is_memmove = false;
    void *math_fn = NULL;
    uint8_t math_sig = 0;
    int hook = dbt_hook_at(cpu, guest_pc);

    if (hook >= 0) {
        // a hook: emit_hook_stub_a64
    } else if (cpu->intrinsic_memcpy && guest_pc == cpu->intrinsic_memcpy) {
        // Use emit_native_memcpy_stub_a64 with is_memmove=false
    } else if (cpu->intrinsic_memset && guest_pc == cpu->intrinsic_memset) {
        emitter = emit_native_memset_stub_a64;
    } else if (cpu->intrinsic_memmove && guest_pc == cpu->intrinsic_memmove) {
        is_memmove = true;
    } else if (cpu->intrinsic_strlen && guest_pc == cpu->intrinsic_strlen) {
        emitter = emit_native_strlen_stub_a64;
    } else if (cpu->intrinsic_memswap && guest_pc == cpu->intrinsic_memswap) {
        emitter = emit_native_memswap_stub_a64;
    } else if (cpu->intrinsic_memcmp && guest_pc == cpu->intrinsic_memcmp) {
        emitter = emit_native_memcmp_stub_a64;
    } else if (cpu->intrinsic_memchr && guest_pc == cpu->intrinsic_memchr) {
        emitter = emit_native_memchr_stub_a64;
    } else {
        // Check math intercept table
        for (int i = 0; i < cpu->num_intercepts; i++) {
            if (cpu->intercepts[i].guest_addr == guest_pc) {
                math_fn = cpu->intercepts[i].host_fn;
                math_sig = cpu->intercepts[i].sig;
                break;
            }
        }
        if (!math_fn) return NULL;
    }

    block_cache_t *cache = ctx->cache;
    if (!cache) return NULL;

    uint8_t *kept = NULL;
    if (hook >= 0 && cpu->hooks[hook].tier_fn) {
        kept = tier_stub_a64(ctx, hook, true);
        if (!kept) return NULL;                 // no room: it stays in the blocks
    }

    // Allocate block
    translated_block_t *block = cache_alloc_block(cache, guest_pc);
    if (!block) {
        cache_flush(cache);
        block = cache_alloc_block(cache, guest_pc);
        if (!block) return NULL;
    }

    if (kept) {
        memset(block, 0, sizeof(*block));
        block->guest_pc = guest_pc;
        block->host_code = kept;
        block->guest_size = 4;
        block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
        native_stub_count++;
        cache_insert(cache, block);
        cache_chain_incoming(cache, block);
        return block;
    }

    uint8_t *code_start = cache_get_code_ptr(cache);
    if (!code_start) {
        cache_flush(cache);
        block = cache_alloc_block(cache, guest_pc);
        code_start = cache_get_code_ptr(cache);
        if (!code_start || !block) return NULL;
    }

    emit_ctx_t *e = &ctx->emit;
    /* Capacity from the ALIGNED start, not from code_buffer_used:
     * cache_get_code_ptr rounds up, so the difference (up to 15 bytes)
     * was capacity the emitter did not have. */
    emit_init(e, code_start,
              cache->code_buffer_size -
              (uint32_t)(code_start - cache->code_buffer));
    memset(block, 0, sizeof(*block));
    block->guest_pc = guest_pc;
    block->host_code = code_start;

    const char *name = "unknown";
    if (hook >= 0) name = "hook";
    else if (math_fn) name = "math";
    else if (emitter == emit_native_memset_stub_a64) name = "memset";
    else if (emitter == emit_native_strlen_stub_a64) name = "strlen";
    else if (emitter == emit_native_memswap_stub_a64) name = "memswap";
    else if (emitter == emit_native_memcmp_stub_a64) name = "memcmp";
    else if (emitter == emit_native_memchr_stub_a64) name = "memchr";
    else if (is_memmove) name = "memmove";
    else name = "memcpy";

    bool ok;
    if (hook >= 0) {
        ok = emit_hook_stub_a64(ctx, block, hook);
    } else if (math_fn) {
        ok = emit_native_math_stub_a64(ctx, block, math_fn, math_sig);
    } else if (emitter) {
        ok = emitter(ctx, block);
    } else {
        ok = emit_native_memcpy_stub_a64(ctx, block, is_memmove);
    }

    if (!ok) return NULL;

    /* A stub emitted into a buffer tail truncates exactly the way a
     * translated block does, and committing it runs the patch writers
     * past the mapping (GitHub issue 52).  Decline instead: the caller
     * falls through to a normal translation of the same PC, which is
     * slower and correct.  The block slot is not inserted, so dropping
     * it costs nothing but the slot, which the next flush reclaims. */
    if (e->overflow) return NULL;

    native_stub_count++;
    block->host_size = emit_offset(e);
    if (DBT_TRACE) {
        fprintf(stderr, "DBT: Emitted intrinsic stub '%s' at PC=0x%08X (%u bytes)\n",
                name, guest_pc, block->host_size);
    }
    a64_dump_emitted_block(ctx, code_start);
    cache_commit_code(cache, block->host_size);
    cache_insert(cache, block);
    cache_chain_incoming(cache, block);
    return block;
}

// A function the tier has translated since its entry block was: that
// block's first instruction (its counter) becomes a branch to a hook stub,
// so every way in -- chained jumps, lookups -- goes to the tier.  Nothing
// is freed, so this is safe with frames anywhere on the host stack.  The
// stub is not in the hash table: the old block is how it is found.
bool dbt_ftier_patch_entry(translate_ctx_t *ctx, uint32_t pc) {
    block_cache_t *cache = ctx->cache;
    dbt_cpu_state_t *cpu = ctx->cpu;
    int hook = dbt_hook_at(cpu, pc);
    if (!cache || hook < 0) return false;
    translated_block_t *old = cache_lookup(cache, pc);
    if (!old || !(old->flags & BLOCK_FLAG_FTCOUNT)) return false;
    dbt_jit_writable_begin();
    ctx->guest_pc = pc;
    uint8_t *code = tier_stub_a64(ctx, hook, false);        // (a flush would take `old')
    bool ok = code != NULL;
    if (ok) {
        int64_t d = (code - (uint8_t *)old->host_code) / 4;
        *(uint32_t *)old->host_code = 0x14000000u | ((uint32_t)d & 0x03FFFFFFu);   // b stub
        dbt_clear_icache(old->host_code, (uint8_t *)old->host_code + 4);
        old->flags &= ~(uint32_t)BLOCK_FLAG_FTCOUNT;
    }
    dbt_jit_writable_end();
    return ok;
}

// ============================================================================
// Stage 2: translate_block_cached
// ============================================================================

translated_block_t *translate_block_cached(translate_ctx_t *ctx, uint32_t guest_pc) {
    dbt_jit_writable_begin();

    dbt_cpu_state_t *cpu = ctx->cpu;

    block_cache_t *cache = ctx->cache;
    if (!cache) {
        fprintf(stderr, "DBT: translate_block_cached called without cache!\n");
        dbt_jit_writable_end();
        return NULL;
    }

    // Flush if hash table is too full (prevents infinite loop in linear probing)
    if (cache_needs_flush(cache)) {
        cache_flush(cache);
    }

    // Flush if the remaining code buffer cannot hold a worst-case block, so the
    // emitter cannot overflow mid-block near the end of the buffer.  (The x64
    // translator has had both guards; the a64 one had neither, and the first
    // guest big enough to fill the 4MB buffer -- the stage08-built SQLite
    // shell, 1.9MB of guest code -- emitted a truncated block whose branch
    // patches wrote past the mapping: SIGSEGV in emit_patch_rel32.  DBT-16.)
    //
    // BOTH guards run before the intrinsic attempt, as they do on x64:
    // an intrinsic stub emitted into the tail truncates the same way, and
    // that path used to commit without ever testing overflow (issue 52).
    if ((uint64_t)cache->code_buffer_used + DBT_MAX_BLOCK_HOST_BYTES >
        cache->code_buffer_size) {
        cache_flush(cache);
    }

    // Check for intrinsic recognition before normal translation
    translated_block_t *intrinsic_block = try_emit_intrinsic_a64(ctx, guest_pc);
    if (intrinsic_block) { dbt_jit_writable_end(); return intrinsic_block; }

    emit_ctx_t *e = &ctx->emit;
    bool saved_superblock_enabled = ctx->superblock_enabled;
    bool forced_no_superblock = false;
    bool overflow_retry = false;

    // Allocate a block, flushing once if the pool is exhausted (x64 order).
    translated_block_t *block = cache_alloc_block(cache, guest_pc);
    if (!block) {
        cache_flush(cache);
        block = cache_alloc_block(cache, guest_pc);
        if (!block) { dbt_jit_writable_end(); return NULL; }
    }

    uint8_t *code_start = cache_get_code_ptr(cache);
    if (!code_start) {
        cache_flush(cache);
        block = cache_alloc_block(cache, guest_pc);
        code_start = cache_get_code_ptr(cache);
        if (!block || !code_start) { dbt_jit_writable_end(); return NULL; }
    }
    void *entry = code_start;
    uint32_t code_avail = 0;

retry_translate:
    code_avail = cache->code_buffer_size -
                 (uint32_t)(code_start - cache->code_buffer);
    emit_init(e, code_start, code_avail);
    memset(block, 0, sizeof(*block));
    block->guest_pc = guest_pc;
    block->host_code = code_start;
    entry = emit_ptr(e);

    ctx->block = block;
    ctx->exit_idx = 0;
    ctx->guest_pc = guest_pc;
    cpu->pc = guest_pc;
    ctx->block_start_pc = guest_pc;
    ctx->inst_count = 0;
    ctx->side_exit_emitted = 0;
    ctx->deferred_exit_count = 0;
    ctx->pc_map_count = 0;
    ctx->pending_write.valid = false;
    ctx->emit.rax_pending = false;
    ctx->pending_cond.valid = false;
    ctx->pending_flags.valid = false;
    ctx->pending_shift.valid = false;
    ctx->current_inst_idx = 0;
    ctx->has_backedge = false;
    ctx->backedge_target_pc = 0;
    ctx->backedge_target_count = 0;
    memset(ctx->side_exit_pcs, 0, sizeof(ctx->side_exit_pcs));
    memset(ctx->dead_temp_skip, 0, sizeof(ctx->dead_temp_skip));
    reg_alloc_reset(ctx);
    const_prop_reset(ctx);
    bounds_elim_reset(ctx);

    reg_alloc_prescan(ctx, guest_pc);

    if (dbt_ftier_count_at) {                   // a function's entry: its first instruction
        uint32_t *ctr = dbt_ftier_count_at(guest_pc);
        if (ctr) block->flags |= BLOCK_FLAG_FTCOUNT;
        else ctr = dbt_ftier_count_in(guest_pc);          // or a loop head
        if (ctr) emit_ftier_count(ctx, ctr, guest_pc, false);
    }

    if (ctx->reg_cache_enabled) {
        reg_alloc_emit_prologue(ctx);
    }

    if (DBT_TRACE) {
        fprintf(stderr, "DBT: Translating cached block at PC=0x%08X (AArch64)\n", guest_pc);
    }

    ctx->divrem.valid = false;
    while (ctx->inst_count < MAX_BLOCK_INSTS) {
        if (ctx->guest_pc >= cpu->code_limit ||
            (cpu->code_limit - ctx->guest_pc) < 4) {
            emit_exit_with_info(ctx, EXIT_FAULT_FETCH, ctx->guest_pc, ctx->guest_pc);
            break;
        }
        if (cpu->align_traps_enabled && (ctx->guest_pc & 3u) != 0) {
            emit_exit_with_info(ctx, EXIT_FAULT_FETCH, ctx->guest_pc, ctx->guest_pc);
            break;
        }

        if (is_backedge_target(ctx, ctx->guest_pc)) {
            // At back-edge targets, flush all state so the loop iteration
            // sees consistent memory values for non-cached register accesses.
            reg_cache_flush(ctx);
            const_prop_reset_loop_written(ctx);
            bounds_elim_reset(ctx);
        }

        if (ctx->pc_map_count < MAX_BLOCK_INSTS) {
            ctx->pc_map[ctx->pc_map_count].guest_pc = ctx->guest_pc;
            ctx->pc_map[ctx->pc_map_count].host_offset = emit_offset(e);
            ctx->pc_map_count++;
        }

        if (dbt_ftier_count_at) {               // an entry inside the block, or a loop head
            uint32_t *ctr = ctx->guest_pc != guest_pc ? dbt_ftier_count_at(ctx->guest_pc) : NULL;
            if (!ctr && (ctx->guest_pc != guest_pc || is_backedge_target(ctx, ctx->guest_pc)))
                ctr = dbt_ftier_count_in(ctx->guest_pc);
            if (ctr) emit_ftier_count(ctx, ctr, ctx->guest_pc, true);
        }

        uint32_t raw = *(uint32_t *)(cpu->mem_base + ctx->guest_pc);
        decoded_inst_t inst = decode_instruction(raw);
        divrem_note(ctx, &inst, is_backedge_target(ctx, ctx->guest_pc));

        if (a64_emit_trace_matches_pc(ctx->block_start_pc)) {
            fprintf(stderr, "A64 translate cached inst idx=%d pc=0x%08X raw=0x%08X op=0x%02X imm=%d\n",
                    ctx->inst_count, ctx->guest_pc, raw, inst.opcode, inst.imm);
        }

        ctx->current_inst_idx = ctx->inst_count;
        select_carry_copy(ctx);

        switch (inst.opcode) {
            case OP_ADD:  translate_add(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SUB:  translate_sub(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_ADDI: translate_addi(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_AND:  translate_and(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_OR:   translate_or(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_XOR:
                if (try_select_fusion(ctx, &inst)) break;
                translate_xor(ctx, inst.rd, inst.rs1, inst.rs2);
                break;
            case OP_ANDI: translate_andi(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_ORI:  translate_ori(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_XORI: translate_xori(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_SLL:  translate_sll(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SRL:  translate_srl(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SRA:  translate_sra(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLLI: translate_slli(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_SRLI: translate_srli(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_SRAI: translate_srai(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_SLT:  translate_slt(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLTU: translate_sltu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SEQ:  translate_seq(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SNE:  translate_sne(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SGT:  translate_sgt(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SGTU: translate_sgtu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLE:  translate_sle(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLEU: translate_sleu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SGE:  translate_sge(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SGEU: translate_sgeu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_SLTI: translate_slti(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_SLTIU:translate_sltiu(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_MUL:  translate_mul(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_MULH: translate_mulh(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_MULHU: translate_mulhu(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_DIV:  translate_div(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_REM:  translate_rem(ctx, inst.rd, inst.rs1, inst.rs2); break;
            case OP_LUI:  translate_lui(ctx, inst.rd, inst.imm); break;
            case OP_LDW:  translate_ldw(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_LDH:  translate_ldh(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_LDB:  translate_ldb(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_LDHU: translate_ldhu(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_LDBU: translate_ldbu(ctx, inst.rd, inst.rs1, inst.imm); break;
            case OP_STW:  translate_stw(ctx, inst.rs1, inst.rs2, inst.imm); break;
            case OP_STH:  translate_sth(ctx, inst.rs1, inst.rs2, inst.imm); break;
            case OP_STB:  translate_stb(ctx, inst.rs1, inst.rs2, inst.imm); break;
            case OP_JAL:
                translate_jal(ctx, inst.rd, inst.imm); goto cached_done;
            case OP_JALR: translate_jalr(ctx, inst.rd, inst.rs1, inst.imm); goto cached_done;
            case OP_BEQ:  if (translate_beq(ctx, inst.rs1, inst.rs2, inst.imm)) goto cached_done; break;
            case OP_BNE:  if (translate_bne(ctx, inst.rs1, inst.rs2, inst.imm)) goto cached_done; break;
            case OP_BLT:  if (translate_blt(ctx, inst.rs1, inst.rs2, inst.imm)) goto cached_done; break;
            case OP_BGE:  if (translate_bge(ctx, inst.rs1, inst.rs2, inst.imm)) goto cached_done; break;
            case OP_BLTU: if (translate_bltu(ctx, inst.rs1, inst.rs2, inst.imm)) goto cached_done; break;
            case OP_BGEU: if (translate_bgeu(ctx, inst.rs1, inst.rs2, inst.imm)) goto cached_done; break;
            case OP_HALT:  translate_halt(ctx); goto cached_done;
            case OP_DEBUG: translate_debug(ctx, inst.rs1); goto cached_done;
            case OP_YIELD: translate_yield(ctx); goto cached_done;
            case OP_ASSERT_EQ: translate_assert_eq(ctx, inst.rs1, inst.rs2); break;
            case OP_NOP:   translate_nop(ctx); break;

            // Floating-point
            case OP_FADD_S: case OP_FSUB_S: case OP_FMUL_S: case OP_FDIV_S:
            case OP_FSQRT_S: case OP_FEQ_S: case OP_FLT_S: case OP_FLE_S:
            case OP_FCVT_W_S: case OP_FCVT_WU_S: case OP_FCVT_S_W: case OP_FCVT_S_WU:
            case OP_FNEG_S: case OP_FABS_S:
            case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D:
            case OP_FSQRT_D: case OP_FEQ_D: case OP_FLT_D: case OP_FLE_D:
            case OP_FCVT_W_D: case OP_FCVT_WU_D: case OP_FCVT_D_W: case OP_FCVT_D_WU:
            case OP_FCVT_D_S: case OP_FCVT_S_D: case OP_FNEG_D: case OP_FABS_D:
            case OP_FCVT_L_S: case OP_FCVT_LU_S: case OP_FCVT_S_L: case OP_FCVT_S_LU:
            case OP_FCVT_L_D: case OP_FCVT_LU_D: case OP_FCVT_D_L: case OP_FCVT_D_LU:
                translate_fp_r_type(ctx, inst.opcode, inst.rd, inst.rs1, inst.rs2);
                break;

            default:
                // Illegal opcode: a fault when executed (SPEC.md 4.6), not when translated
                emit_exit(ctx, EXIT_ILLEGAL, ctx->guest_pc);
                goto cached_done;
        }

        ctx->guest_pc += 4;
        ctx->inst_count++;
    }

    // Reached max instructions: a chainable exit (see the stage-4 path above)
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) ctx->block->exits[ctx->exit_idx].branch_pc = ctx->guest_pc;
    emit_exit_chained(ctx, ctx->guest_pc, ctx->exit_idx++);

cached_done:
    // Emit deferred side exits (superblock cold stubs)
    if (ctx->deferred_exit_count > 0) {
        emit_deferred_side_exits(ctx);
    }

    block->host_code = (uint8_t *)entry;
    block->host_size = emit_offset(e);
    block->guest_size = (ctx->inst_count + 1) * 4;
    block->reg_cache_hits = ctx->reg_cache_hits;
    block->reg_cache_misses = ctx->reg_cache_misses;

    // Code-buffer overflow guard: the emitter ran past the remaining buffer,
    // so the block is truncated.  Do NOT commit or execute it.  Flush once to
    // reclaim the whole buffer and retry; if it still doesn't fit, the block
    // is larger than the entire buffer -- bail.  (Mirrors translate.c.)
    if (e->overflow) {
        if (!overflow_retry) {
            overflow_retry = true;
            cache_flush(cache);
            block = cache_alloc_block(cache, guest_pc);
            code_start = cache_get_code_ptr(cache);
            if (!block || !code_start) {
                fprintf(stderr, "DBT: alloc failed after code-buffer overflow flush\n");
                dbt_jit_writable_end();
                return NULL;
            }
            ctx->superblock_enabled = saved_superblock_enabled && !forced_no_superblock;
            goto retry_translate;
        }
        fprintf(stderr,
                "DBT: block at PC=0x%08X does not fit in code buffer; aborting\n",
                guest_pc);
        dbt_jit_writable_end();
        return NULL;
    }

    if (ctx->avoid_backedge_extend && ctx->superblock_enabled &&
        ctx->side_exit_emitted > 0 && !forced_no_superblock) {
        bool has_backedge = false;
        for (uint32_t eidx = 0; eidx < block->exit_count; eidx++) {
            block_exit_t *ex = &block->exits[eidx];
            if (ex->branch_pc != 0 && ex->target_pc < ex->branch_pc) {
                has_backedge = true;
                break;
            }
        }
        if (has_backedge) {
            forced_no_superblock = true;
            ctx->superblock_enabled = false;
            ctx->superblock_depth = 0;
            goto retry_translate;
        }
    }

    a64_dump_emitted_block(ctx, entry);
    cache_commit_code(cache, block->host_size);

    // Update superblock metadata
    if (ctx->side_exit_emitted > 0) {
        uint32_t stored = ctx->side_exit_emitted;
        if (stored > MAX_BLOCK_EXITS) stored = MAX_BLOCK_EXITS;
        block->side_exit_count = (uint8_t)stored;
        memcpy(block->side_exit_pcs, ctx->side_exit_pcs, sizeof(uint32_t) * stored);
        cache->superblock_count++;
        cache->side_exit_emitted += ctx->side_exit_emitted;
    }

    // Paranoid-lite: record this block's exact guest-PC footprint so the
    // shadow interpreter can follow superblock inlining and in-block loops.
    // Skip blocks whose exits overflowed the metadata array — the shadow
    // needs every exit edge to know where native execution chops.
    if (paranoid_lite_mode && ctx->pc_map_count > 0 &&
        ctx->exit_idx <= MAX_BLOCK_EXITS) {
        uint32_t lite_pcs[MAX_BLOCK_INSTS];
        for (int i = 0; i < ctx->pc_map_count; i++)
            lite_pcs[i] = ctx->pc_map[i].guest_pc;
        shadow_lite_attach_footprint(block, lite_pcs, ctx->pc_map_count);
    }

    // Insert into hash table so cache_lookup can find it
    cache_insert(cache, block);

    // Chain any pending blocks that were waiting for this one
    cache_chain_pending(cache, block);

    ctx->block = NULL;
    ctx->superblock_enabled = saved_superblock_enabled;
    dbt_jit_writable_end();
    return block;
}
