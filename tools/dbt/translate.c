// SLOW-32 DBT: Block Translator Implementation
// Stage 4 - Superblock extension

#define RC_TRACE 0  // Set to 1 to trace LRU cache operations

#include "translate.h"
#include "block_cache.h"
#include "shadow_interp.h"
#include "hooks.h"
#include "stage5_lift.h"
#include "stage5_burg.h"
#include "divrem.h"
#include "../../common/s32_fcvt.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <time.h>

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

static void emit_exit_chained(translate_ctx_t *ctx, uint32_t target_pc, int exit_idx);
static void emit_exit_chained_compact(translate_ctx_t *ctx, uint32_t target_pc, int exit_idx);
static x64_reg_t rc_read(translate_ctx_t *ctx, uint8_t guest_reg);
static x64_reg_t rc_write(translate_ctx_t *ctx, uint8_t guest_reg);
static inline void flush_pending_cond(translate_ctx_t *ctx);

/* Function-pointer type for `emit_jcc_*_rel32` emitters.  Named so that
 * cast sites can use `(emit_jcc_fn_t)` instead of the bare function-
 * pointer cast syntax `(void (*)(emit_ctx_t *, int32_t))`, which the
 * self-hosted s12cc front-end (used by selfhost/stage08-cross-x64 to compile
 * this file) does not parse. */
typedef void (*emit_jcc_fn_t)(emit_ctx_t *, int32_t);

// Side-exit emission is always enabled. (STAGE5_LIFT_BUDGET is now in stage5_lift.h for sharing with AArch64 Hybrid path)

static bool dbt_nop_compact_enabled(void) { return true; }
static bool dbt_peephole_jcc_fold_enabled(void) { return true; }

typedef enum {
    STAGE5_SIDE_EXIT_MODE_EQNE = 0,    // BEQ/BNE
    STAGE5_SIDE_EXIT_MODE_EQNE_U = 1,  // BEQ/BNE/BLTU/BGEU
    STAGE5_SIDE_EXIT_MODE_ALL = 2      // + BLT/BGE
} stage5_side_exit_mode_t;

typedef enum {
    STAGE5_SIDE_EXIT_UNSIGNED_NONE = 0,
    STAGE5_SIDE_EXIT_UNSIGNED_BOTH = 1,
    STAGE5_SIDE_EXIT_UNSIGNED_BLTU = 2,
    STAGE5_SIDE_EXIT_UNSIGNED_BGEU = 3
} stage5_side_exit_unsigned_mode_t;

static stage5_side_exit_mode_t stage5_side_exit_mode(void) { return STAGE5_SIDE_EXIT_MODE_ALL; }
static stage5_side_exit_unsigned_mode_t stage5_side_exit_unsigned_mode(void) { return STAGE5_SIDE_EXIT_UNSIGNED_BOTH; }

static inline bool stage5_side_exit_opcode_supported(uint8_t opcode);

static void stage5_trace_deferred_exit(const char *phase,
                                       const translate_ctx_t *ctx,
                                       int deferred_idx) {
    (void)phase; (void)ctx; (void)deferred_idx;
}

static void stage5_trace_deferred_exit_flush(const translate_ctx_t *ctx,
                                             int deferred_idx,
                                             bool full_flush) {
    (void)ctx; (void)deferred_idx; (void)full_flush;
}

static void stage5_count_deferred_exit_flush(const translate_ctx_t *ctx,
                                             int deferred_idx,
                                             bool full_flush) {
    if (!ctx) return;
    if (deferred_idx < 0 || deferred_idx >= ctx->deferred_exit_count) return;
    (void)full_flush;

    const int di = deferred_idx;

    for (int s = 0; s < REG_ALLOC_SLOTS; s++) {
        if (ctx->deferred_exits[di].snapshot[s].guest_reg != 15) continue;
        if (ctx->deferred_exits[di].snapshot[s].dirty) {
        }
        break;
    }
}

static void stage5_trace_translated_block(const translate_ctx_t *ctx,
                                          const translated_block_t *block) {
    (void)ctx;
    (void)block;
}

static void stage5_trace_translated_block_guest_words(const translate_ctx_t *ctx,
                                                      const translated_block_t *block) {
    (void)ctx;
    (void)block;
}

static void stage5_trace_translated_block_host_bytes(const translate_ctx_t *ctx,
                                                     const translated_block_t *block) {
    (void)ctx;
    (void)block;
}

static void stage5_trace_backedge_dirty_promotion(uint32_t branch_pc,
                                                  uint32_t taken_pc,
                                                  int deferred_idx,
                                                  int slot_idx,
                                                  uint8_t guest_reg) {
    (void)branch_pc;
    (void)taken_pc;
    (void)deferred_idx;
    (void)slot_idx;
    (void)guest_reg;
}

static void stage5_trace_exit_slot(const char *phase,
                                   const translate_ctx_t *ctx,
                                   uint32_t branch_pc,
                                   int exit_idx,
                                   uint32_t target_pc,
                                   int deferred_idx) {
    (void)phase;
    (void)ctx;
    (void)branch_pc;
    (void)exit_idx;
    (void)target_pc;
    (void)deferred_idx;
}

static inline bool stage5_side_exit_supported(const stage5_ir_node_t *n) {
    if (!n) return false;
    if (!n->is_side_exit || n->kind != STAGE5_IR_BRANCH) return false;
    return stage5_side_exit_opcode_supported(n->opcode);
}

static inline bool stage5_side_exit_opcode_supported(uint8_t opcode) {
    // Lifted opcodes may carry internal flag bits in the high bit; side-exit
    // policy is defined on the canonical 7-bit ISA opcode.
    opcode &= 0x7F;
    if (opcode == OP_BEQ || opcode == OP_BNE) return true;
    stage5_side_exit_mode_t mode = stage5_side_exit_mode();
    if (mode >= STAGE5_SIDE_EXIT_MODE_EQNE_U &&
        (opcode == OP_BLTU || opcode == OP_BGEU)) {
        stage5_side_exit_unsigned_mode_t umode = stage5_side_exit_unsigned_mode();
        if (umode == STAGE5_SIDE_EXIT_UNSIGNED_BOTH) return true;
        if (umode == STAGE5_SIDE_EXIT_UNSIGNED_BLTU && opcode == OP_BLTU) return true;
        if (umode == STAGE5_SIDE_EXIT_UNSIGNED_BGEU && opcode == OP_BGEU) return true;
        return false;
    }
    if (mode >= STAGE5_SIDE_EXIT_MODE_ALL &&
        (opcode == OP_BLT || opcode == OP_BGE)) {
        return true;
    }
    return false;
}

static inline uint64_t stage5_now_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}

static inline void stage5_translate_jal_jump_compact(translate_ctx_t *ctx,
                                                     uint8_t rd, int32_t imm);
static inline bool stage5_translate_bne_compact(translate_ctx_t *ctx,
                                                uint8_t rs1, uint8_t rs2, int32_t imm);
static inline bool stage5_translate_beq_compact(translate_ctx_t *ctx,
                                                uint8_t rs1, uint8_t rs2, int32_t imm);
static inline bool stage5_translate_branch_terminal(translate_ctx_t *ctx,
                                                    uint8_t opcode,
                                                    uint8_t rs1, uint8_t rs2,
                                                    int32_t imm);

static inline bool stage5_emit_single_terminal(translate_ctx_t *ctx,
                                                uint8_t opcode,
                                                uint8_t rd,
                                                uint8_t rs1,
                                                uint8_t rs2,
                                                int32_t imm,
                                                stage5_burg_pattern_t emitted_pattern) {
    opcode &= 0x7F;
    switch (opcode) {
        case OP_JAL:
            if (emitted_pattern == STAGE5_BURG_PATTERN_JAL_JUMP) {
                stage5_translate_jal_jump_compact(ctx, rd, imm);
            } else {
                translate_jal(ctx, rd, imm);
            }
            return true;
        case OP_JALR:
            translate_jalr(ctx, rd, rs1, imm);
            return true;
        case OP_HALT:
            translate_halt(ctx);
            return true;
        case OP_DEBUG:
            translate_debug(ctx, rs1);
            return true;
        case OP_YIELD:
            translate_yield(ctx);
            return true;
        case OP_BEQ:
            return stage5_translate_beq_compact(ctx, rs1, rs2, imm);
        case OP_BNE:
            return stage5_translate_bne_compact(ctx, rs1, rs2, imm);
        case OP_BLT:
        case OP_BGE:
        case OP_BLTU:
        case OP_BGEU:
            return stage5_translate_branch_terminal(ctx, opcode, rs1, rs2, imm);
        default:
            return false;
    }
}




static inline void stage5_translate_jal_jump_compact(translate_ctx_t *ctx,
                                                     uint8_t rd, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t return_pc = ctx->guest_pc + 4;
    uint32_t target_pc = ctx->guest_pc + imm;

    if (rd != 0) {
        emit_mov_r32_imm32(e, RAX, return_pc);
        emit_store_guest_reg(ctx, rd, RAX);
    }
    if (ctx->block) {
        ctx->block->flags |= BLOCK_FLAG_DIRECT;
    }
    emit_exit_chained(ctx, target_pc, ctx->exit_idx++);
}

// Size-first direct branch fast path for single-instruction BNE regions.
// This intentionally skips Stage4 superblock/backedge branch shaping.
static inline bool stage5_translate_bne_compact(translate_ctx_t *ctx,
                                                uint8_t rs1, uint8_t rs2, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t fall_pc = ctx->guest_pc + 4;
    uint32_t taken_pc = fall_pc + imm;
    uint32_t branch_pc = ctx->guest_pc;

    if (ctx->block) {
        ctx->block->flags |= BLOCK_FLAG_DIRECT;
    }

    if (ctx->pending_cond.valid) {
        flush_pending_cond(ctx);
    }

    if (ctx->reg_cache_enabled) {
        if (rs1 == 0 && rs2 == 0) {
            emit_xor_r32_r32(e, RAX, RAX);
        } else if (rs1 == 0) {
            x64_reg_t h2 = rc_read(ctx, rs2);
            emit_test_r32_r32(e, h2, h2);
        } else if (rs2 == 0) {
            x64_reg_t h1 = rc_read(ctx, rs1);
            emit_test_r32_r32(e, h1, h1);
        } else {
            x64_reg_t h1 = rc_read(ctx, rs1);
            x64_reg_t h2 = rc_read(ctx, rs2);
            emit_cmp_r32_r32(e, h1, h2);
        }
    } else {
        if (rs1 == 0 && rs2 == 0) {
            emit_xor_r32_r32(e, RAX, RAX);
        } else if (rs1 == 0) {
            emit_load_guest_reg(ctx, RAX, rs2);
            emit_test_r32_r32(e, RAX, RAX);
        } else if (rs2 == 0) {
            emit_load_guest_reg(ctx, RAX, rs1);
            emit_test_r32_r32(e, RAX, RAX);
        } else {
            emit_load_guest_reg(ctx, RAX, rs1);
            emit_load_guest_reg(ctx, RCX, rs2);
            emit_cmp_r32_r32(e, RAX, RCX);
        }
    }

    size_t jcc_patch = emit_offset(e) + 2;
    emit_jne_rel32(e, 0);

    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
    }
    emit_exit_chained(ctx, fall_pc, ctx->exit_idx++);

    size_t taken_offset = emit_offset(e);
    emit_patch_rel32(e, jcc_patch, taken_offset);
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
    }
    emit_exit_chained(ctx, taken_pc, ctx->exit_idx++);

    return true;
}

static inline bool stage5_translate_beq_compact(translate_ctx_t *ctx,
                                                 uint8_t rs1, uint8_t rs2, int32_t imm);

static inline bool stage5_translate_branch_terminal(translate_ctx_t *ctx,
                                                    uint8_t opcode,
                                                    uint8_t rs1, uint8_t rs2,
                                                    int32_t imm) {
    bool saved_superblock = ctx->superblock_enabled;
    ctx->superblock_enabled = false;
    bool ended = false;
    switch (opcode) {
        case OP_BEQ:
            ended = stage5_translate_beq_compact(ctx, rs1, rs2, imm);
            break;
        case OP_BNE:
            ended = stage5_translate_bne_compact(ctx, rs1, rs2, imm);
            break;
        case OP_BLT:
            ended = translate_blt(ctx, rs1, rs2, imm);
            break;
        case OP_BGE:
            ended = translate_bge(ctx, rs1, rs2, imm);
            break;
        case OP_BLTU:
            ended = translate_bltu(ctx, rs1, rs2, imm);
            break;
        case OP_BGEU:
            ended = translate_bgeu(ctx, rs1, rs2, imm);
            break;
        default:
            ended = false;
            break;
    }
    ctx->superblock_enabled = saved_superblock;
    return ended;
}

// Size-first direct branch fast path for single-instruction BEQ regions.
// This intentionally skips Stage4 superblock/backedge branch shaping.
static inline bool stage5_translate_beq_compact(translate_ctx_t *ctx,
                                                uint8_t rs1, uint8_t rs2, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t fall_pc = ctx->guest_pc + 4;
    uint32_t taken_pc = fall_pc + imm;
    uint32_t branch_pc = ctx->guest_pc;

    if (ctx->block) {
        ctx->block->flags |= BLOCK_FLAG_DIRECT;
    }

    if (ctx->pending_cond.valid) {
        flush_pending_cond(ctx);
    }

    if (ctx->reg_cache_enabled) {
        if (rs1 == 0 && rs2 == 0) {
            emit_xor_r32_r32(e, RAX, RAX);
        } else if (rs1 == 0) {
            x64_reg_t h2 = rc_read(ctx, rs2);
            emit_test_r32_r32(e, h2, h2);
        } else if (rs2 == 0) {
            x64_reg_t h1 = rc_read(ctx, rs1);
            emit_test_r32_r32(e, h1, h1);
        } else {
            x64_reg_t h1 = rc_read(ctx, rs1);
            x64_reg_t h2 = rc_read(ctx, rs2);
            emit_cmp_r32_r32(e, h1, h2);
        }
    } else {
        if (rs1 == 0 && rs2 == 0) {
            emit_xor_r32_r32(e, RAX, RAX);
        } else if (rs1 == 0) {
            emit_load_guest_reg(ctx, RAX, rs2);
            emit_test_r32_r32(e, RAX, RAX);
        } else if (rs2 == 0) {
            emit_load_guest_reg(ctx, RAX, rs1);
            emit_test_r32_r32(e, RAX, RAX);
        } else {
            emit_load_guest_reg(ctx, RAX, rs1);
            emit_load_guest_reg(ctx, RCX, rs2);
            emit_cmp_r32_r32(e, RAX, RCX);
        }
    }

    size_t jcc_patch = emit_offset(e) + 2;
    emit_je_rel32(e, 0);

    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
    }
    emit_exit_chained(ctx, fall_pc, ctx->exit_idx++);

    size_t taken_offset = emit_offset(e);
    emit_patch_rel32(e, jcc_patch, taken_offset);
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
    }
    emit_exit_chained(ctx, taken_pc, ctx->exit_idx++);

    return true;
}


// Forward declarations (defined below)
static void emit_exit_with_info_reg(translate_ctx_t *ctx, exit_reason_t reason,
                                     uint32_t next_pc, x64_reg_t info_reg);
static void reg_cache_flush(translate_ctx_t *ctx);
static void flush_cached_host_regs(translate_ctx_t *ctx, x64_reg_t r1, x64_reg_t r2);
static void emit_indirect_lookup(translate_ctx_t *ctx, x64_reg_t target_reg);
static void emit_ras_predict(translate_ctx_t *ctx, x64_reg_t target_reg);

// ============================================================================
// Instruction decoding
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
            // Sign-extend: low 5 bits from bits [11:7], high 7 bits from bits [31:25]
            inst.imm = (int32_t)(((raw >> 7) & 0x1F) | ((raw >> 20) & 0xFE0));
            // Sign extend from 12 bits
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
                       (((raw >> 31) & 0x1) << 12);
            if (inst.imm & 0x1000) inst.imm |= 0xFFFFE000;  // Sign-extend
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
            if (inst.imm & 0x100000) inst.imm |= 0xFFE00000;  // Sign-extend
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
            // Unknown opcode - will be handled by fallback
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
    ctx->reg_cache_enabled = true;  // LRU cache always active
    ctx->side_exit_info_enabled = false;
    ctx->avoid_backedge_extend = false;
    ctx->peephole_enabled = false;
}

void translate_init_cached(translate_ctx_t *ctx, dbt_cpu_state_t *cpu, block_cache_t *cache) {
    memset(ctx, 0, sizeof(*ctx));
    ctx->cpu = cpu;
    ctx->cache = cache;  // Stage 2 mode
    ctx->block = NULL;
}


// ============================================================================
// Stage 5: Per-block register allocation (8-slot fully-associative)
// ============================================================================

static const x64_reg_t reg_alloc_hosts[REG_ALLOC_SLOTS] = {
    RBX, RSI, RDI, R12, R15, R11, R8, R9
};

static void reg_alloc_reset(translate_ctx_t *ctx) {
    memset(ctx->reg_alloc, 0, sizeof(ctx->reg_alloc));
    for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
        ctx->reg_alloc[i].guest_reg = -1;
    }
    memset(ctx->reg_alloc_map, -1, sizeof(ctx->reg_alloc_map));
    ctx->rc_clock = 0;
    ctx->reg_cache_hits = 0;
    ctx->reg_cache_misses = 0;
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
// select result. Recognized here, the final XOR becomes CMP a,b + CMOVcc
// rd, T/F — 2 host insts, 2-deep. The intermediate instructions still
// emit; only the final XOR is replaced, so a partial or mismatched
// pattern is never unsound.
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

// A compare operand whose register is clobbered before the blend XOR can
// still be fused if its defining op is one of these reg-op-imm shapes and
// the source register survives: recompute value = src <op> imm at the
// fusion point. (Regalloc routinely reuses the setcc operand's register
// for the mask — the canonical benchmark hot loop does exactly this.)
static bool select_remat_op_ok(uint8_t opcode) {
    switch (opcode) {
        case OP_ADDI: case OP_ANDI: case OP_ORI: case OP_XORI:
        case OP_SLLI: case OP_SRLI: case OP_SRAI:
            return true;
        default:
            return false;
    }
}

// Route for one compare operand read by instruction `at`, needed again at
// the fusion point `k`: direct (still in its register) or rematerialized.
// `clobbered`: `at` itself overwrites the operand (the setcc's boolean
// lands on its own operand, `seq r7, r7, r1`), so only a remat serves.
// On success fills {op, src, imm}: op 0 = direct read of `reg`.
static bool select_operand_route(translate_ctx_t *ctx,
                                 const decoded_inst_t *decoded,
                                 const uint32_t *pcs,
                                 int at, int k, uint8_t reg, bool clobbered,
                                 uint8_t *op, uint8_t *src, int32_t *imm) {
    *op = 0; *src = reg; *imm = 0;
    if (!clobbered && !defined_between(decoded, at, k, reg)) return true;

    int da = last_def_before(decoded, at, reg);
    if (da < 0) return false;
    if (decoded[da].format != FMT_I) return false;
    if (!select_remat_op_ok(decoded[da].opcode)) return false;
    uint8_t s = decoded[da].rs1;
    if (defined_between(decoded, da, k, s)) return false;
    // An in-block back-edge entering in (def, XOR]: only the first time
    // round is the operand what its def made it.  We are here because the
    // register is written again before the XOR, so after that it holds what
    // the loop left in it, and the def made again would be the wrong value
    // (tierfuzz seeds 186, 1000, 1027; DBT-47).
    for (int t = 0; t < ctx->backedge_target_count; t++) {
        uint32_t tpc = ctx->backedge_targets[t];
        if (tpc > pcs[da] && tpc <= pcs[k]) return false;
    }
    *op = decoded[da].opcode;
    *src = s;
    *imm = decoded[da].imm;
    return true;
}

// Map a setcc opcode to the x86 condition nibble (setcc/cmovcc share it).
static bool setcc_to_cc(uint8_t opcode, uint8_t *cc_out) {
    switch (opcode) {
        case OP_SEQ:  *cc_out = 0x4; return true;   // E
        case OP_SNE:  *cc_out = 0x5; return true;   // NE
        case OP_SLT:  *cc_out = 0xC; return true;   // L
        case OP_SLTU: *cc_out = 0x2; return true;   // B
        case OP_SGT:  *cc_out = 0xF; return true;   // G
        case OP_SGTU: *cc_out = 0x7; return true;   // A
        case OP_SLE:  *cc_out = 0xE; return true;   // LE
        case OP_SLEU: *cc_out = 0x6; return true;   // BE
        case OP_SGE:  *cc_out = 0xD; return true;   // GE
        case OP_SGEU: *cc_out = 0x3; return true;   // AE
        default: return false;
    }
}

// `pcs` carries the actual guest PC of each decoded instruction — the
// prescan inlines forward JAL r0 jumps, so index*4 is not a valid mapping.
static void select_idiom_scan(translate_ctx_t *ctx,
                              const decoded_inst_t *decoded,
                              const uint32_t *pcs, int inst_count) {
    ctx->select_fuse_count = 0;
    if (!select_fusion_on()) return;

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

                // Identify T and F from the inner XOR's operands
                uint8_t T;
                if (decoded[x].opcode == OP_XORI && decoded[x].rs1 == f) {
                    T = t2;                // t2 = F ^ imm: T is t2 ^ F below
                } else if (decoded[x].opcode != OP_XOR) {
                    continue;
                } else if (decoded[x].rs1 == f && decoded[x].rs2 != f) {
                    T = decoded[x].rs2;
                } else if (decoded[x].rs2 == f && decoded[x].rs1 != f) {
                    T = decoded[x].rs1;
                } else {
                    continue;
                }
                if (T == 0) continue;
                if (f == t2) continue;     // F's register destroyed by the inner XOR
                // In-place inner XOR (t2 written over T's register) destroys
                // T — but T is always recoverable at the fusion point as
                // t2 ^ F, the exact values the literal blend XOR would read.
                bool t_recover = (T == t2);

                int i0 = last_def_before(decoded, s, c);
                uint8_t cc;
                if (i0 < 0 || !setcc_to_cc(decoded[i0].opcode, &cc))
                    continue;
                if (decoded[i0].format != FMT_R) continue;
                if (defined_between(decoded, i0, s, c)) continue;

                uint8_t a = decoded[i0].rs1, b = decoded[i0].rs2;
                // Compare operands must be available at the fusion point,
                // either live in their register or rematerializable; an
                // in-place setcc (the boolean over its own operand, e.g.
                // `addi r3,r0,255; sgtu r3,r1,r3`) leaves only the remat
                uint8_t a_op, a_src, b_op, b_src;
                int32_t a_imm, b_imm;
                if (!select_operand_route(ctx, decoded, pcs,
                                          i0, k, a, c == a, &a_op, &a_src, &a_imm))
                    continue;
                if (!select_operand_route(ctx, decoded, pcs,
                                          i0, k, b, c == b, &b_op, &b_src, &b_imm))
                    continue;
                // T and F must survive untouched until the fusion point
                if (defined_between(decoded, x, k, T)) continue;
                if (defined_between(decoded, x, k, f)) continue;

                // An in-block back-edge landing strictly inside the window
                // would re-run the fused CMP with post-loop operand values
                // while the literal chain would have kept the pre-loop mask;
                // the window opens at the setcc or the inner XOR, whichever
                // is first (a loop that re-runs the setcc but not the inner
                // XOR leaves t2 holding an earlier T ^ F).
                int first = x < i0 ? x : i0;
                bool backedge_splits = false;
                for (int t = 0; t < ctx->backedge_target_count; t++) {
                    uint32_t tpc = ctx->backedge_targets[t];
                    if (tpc > pcs[first] && tpc <= pcs[k]) {
                        backedge_splits = true;
                        break;
                    }
                }
                if (backedge_splits) continue;

                int n = ctx->select_fuse_count++;
                ctx->select_fuse[n].xor_pc  = pcs[k];
                ctx->select_fuse[n].rd      = fx->rd;
                ctx->select_fuse[n].rT      = T;
                ctx->select_fuse[n].rF      = f;
                ctx->select_fuse[n].cmp_rs1 = a;
                ctx->select_fuse[n].cmp_rs2 = b;
                ctx->select_fuse[n].cond    = cc;
                ctx->select_fuse[n].a_op    = a_op;
                ctx->select_fuse[n].a_src   = a_src;
                ctx->select_fuse[n].a_imm   = a_imm;
                ctx->select_fuse[n].b_op    = b_op;
                ctx->select_fuse[n].b_src   = b_src;
                ctx->select_fuse[n].b_imm   = b_imm;
                ctx->select_fuse[n].t_recover = t_recover ? 1 : 0;
                goto next_xor;
            }
        }
        next_xor:;
    }
}

// Pre-scan block for back-edge detection and jump inlining boundaries.
// With LRU demand-driven allocation, register counting and dead-temp
// analysis are no longer needed — the cache naturally handles both.
static void reg_alloc_prescan(translate_ctx_t *ctx, uint32_t start_pc) {
    dbt_cpu_state_t *cpu = ctx->cpu;
    uint32_t pc = start_pc;
    int inst_count = 0;
    decoded_inst_t decoded[MAX_BLOCK_INSTS];
    uint32_t inst_pcs[MAX_BLOCK_INSTS];

    ctx->loop_written_regs = 0;
    ctx->loop_used_regs = 0;
    ctx->backedge_target_count = 0;
    ctx->has_backedge = false;
    ctx->backedge_target_pc = 0;

    while (inst_count < MAX_BLOCK_INSTS) {
        if (pc >= cpu->code_limit || (cpu->code_limit - pc) < 4)
            break;

        uint32_t raw = *(uint32_t *)(cpu->mem_base + pc);
        decoded_inst_t inst = decode_instruction(raw);
        decoded[inst_count] = inst;
        inst_pcs[inst_count] = pc;

        // Stop at block-ending instructions
        bool is_block_end = false;
        switch (inst.opcode) {
            case OP_JAL: {
                // Inline forward unconditional jumps (JAL r0) in prescan
                // to match what the translator does
                uint32_t jal_target = pc + inst.imm;
                if (inst.rd == 0 &&
                    jal_target > pc &&
                    jal_target < cpu->code_limit &&
                    inst_count < MAX_BLOCK_INSTS - 4) {
                    inst_count++;
                    pc = jal_target;
                    continue;
                }
                is_block_end = true;
                break;
            }
            case OP_JALR:
            case OP_HALT:
            case OP_DEBUG:
            case OP_YIELD:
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

                            // Compute registers used in the loop body (target to current).
                            // Locate the target by PC rather than arithmetic: the
                            // forward-JAL inlining above advances pc to the jump
                            // target while the index advances by one, so pc and
                            // index are NOT in lockstep and (target - start_pc)/4
                            // overshoots. Getting this wrong silently leaves
                            // loop_written_regs empty, which leaves a deferred side
                            // exit's dirty snapshot stale and drops a register
                            // writeback on loop exit (issue #14).
                            int target_idx = -1;
                            for (int k = 0; k <= inst_count; k++) {
                                if (inst_pcs[k] == target) { target_idx = k; break; }
                            }
                            for (int k = target_idx; target_idx >= 0 && k <= inst_count; k++) {
                                uint8_t wr = 0;
                                switch (decoded[k].format) {
                                    case FMT_R: case FMT_I: case FMT_U: case FMT_J:
                                        wr = decoded[k].rd; break;
                                    default: break;
                                }
                                if (wr != 0) ctx->loop_written_regs |= (1u << wr);
                                if (wr != 0 && wr < 31 && op_writes_rd_pair(decoded[k].opcode))
                                    ctx->loop_written_regs |= (1u << (wr + 1));
                                // Track all registers used (read or written)
                                uint8_t rs1 = decoded[k].rs1;
                                uint8_t rs2 = decoded[k].rs2;
                                if (wr != 0) ctx->loop_used_regs |= (1u << wr);
                                if (rs1 != 0) ctx->loop_used_regs |= (1u << rs1);
                                if (rs2 != 0 && decoded[k].format == FMT_R)
                                    ctx->loop_used_regs |= (1u << rs2);
                                // Branch source registers
                                if (decoded[k].format == FMT_B) {
                                    if (decoded[k].rs1 != 0)
                                        ctx->loop_used_regs |= (1u << decoded[k].rs1);
                                    if (decoded[k].rs2 != 0)
                                        ctx->loop_used_regs |= (1u << decoded[k].rs2);
                                }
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

    // Recognize canonical mask-selects for CMP+CMOVcc fusion.
    // Runs after the loop so backedge_targets is complete.
    select_idiom_scan(ctx, decoded, inst_pcs, inst_count);
}

// Dead temporary elimination: flush any pending write to memory
// Forward declarations
static void reg_cache_flush(translate_ctx_t *ctx);

static void bounds_elim_invalidate(translate_ctx_t *ctx, uint8_t guest_reg);

// ============================================================================
// LRU demand-driven register cache
// ============================================================================

// Find slot containing guest_reg, or -1 (O(1) via map)
static inline int rc_find(translate_ctx_t *ctx, int guest_reg) {
    if (guest_reg <= 0 || guest_reg >= 32) return -1;
    return ctx->reg_alloc_map[guest_reg];
}

// Allocate a free slot, evicting LRU if full. Returns slot index.
static int rc_alloc(translate_ctx_t *ctx) {
    // First: look for a free slot
    for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
        if (ctx->reg_alloc[i].guest_reg < 0) return i;
    }
    // All full: evict LRU
    int lru = 0;
    for (int i = 1; i < REG_ALLOC_SLOTS; i++) {
        if (ctx->reg_alloc[i].last_use < ctx->reg_alloc[lru].last_use)
            lru = i;
    }
    // Writeback if dirty
    if (ctx->reg_alloc[lru].dirty) {
        if (RC_TRACE) fprintf(stderr, "    rc_evict: slot%d r%d dirty→flush\n", lru, ctx->reg_alloc[lru].guest_reg);
        emit_mov_m32_r32(&ctx->emit, RBP,
                         GUEST_REG_OFFSET(ctx->reg_alloc[lru].guest_reg),
                         reg_alloc_hosts[lru]);
    } else {
        if (RC_TRACE) fprintf(stderr, "    rc_evict: slot%d r%d clean\n", lru, ctx->reg_alloc[lru].guest_reg);
    }
    // Clear map entry for evicted guest reg
    ctx->reg_alloc_map[ctx->reg_alloc[lru].guest_reg] = -1;
    ctx->reg_alloc[lru].guest_reg = -1;
    ctx->reg_alloc[lru].dirty = false;
    return lru;
}

// Read guest register — returns host register holding its value.
// Loads from memory on cache miss. r0 → XOR RAX,RAX, returns RAX.
static x64_reg_t rc_read(translate_ctx_t *ctx, uint8_t guest_reg) {
    if (guest_reg == 0) {
        emit_xor_r32_r32(&ctx->emit, RAX, RAX);
        return RAX;
    }
    int slot = rc_find(ctx, guest_reg);
    if (slot >= 0) {
        ctx->reg_alloc[slot].last_use = ++ctx->rc_clock;
        ctx->reg_cache_hits++;
        if (RC_TRACE) fprintf(stderr, "    rc_read(r%d) HIT slot%d=host%d\n", guest_reg, slot, reg_alloc_hosts[slot]);
        return reg_alloc_hosts[slot];
    }
    // Cache miss: allocate and load
    ctx->reg_cache_misses++;
    slot = rc_alloc(ctx);
    if (RC_TRACE) fprintf(stderr, "    rc_read(r%d) MISS→slot%d=host%d\n", guest_reg, slot, reg_alloc_hosts[slot]);
    emit_mov_r32_m32(&ctx->emit, reg_alloc_hosts[slot], RBP,
                     GUEST_REG_OFFSET(guest_reg));
    ctx->reg_alloc[slot].guest_reg = (int8_t)guest_reg;
    ctx->reg_alloc[slot].dirty = false;
    ctx->reg_alloc[slot].last_use = ++ctx->rc_clock;
    ctx->reg_alloc_map[guest_reg] = (int8_t)slot;
    return reg_alloc_hosts[slot];
}

// Write guest register — returns host register to write into. Marks dirty.
// r0 → returns RAX (discard target).
static x64_reg_t rc_write(translate_ctx_t *ctx, uint8_t guest_reg) {
    if (guest_reg == 0) return RAX;
    int slot = rc_find(ctx, guest_reg);
    if (slot < 0) {
        slot = rc_alloc(ctx);
        ctx->reg_alloc[slot].guest_reg = (int8_t)guest_reg;
        ctx->reg_alloc_map[guest_reg] = (int8_t)slot;
        if (RC_TRACE) fprintf(stderr, "    rc_write(r%d) NEW→slot%d=host%d\n", guest_reg, slot, reg_alloc_hosts[slot]);
    } else {
        if (RC_TRACE) fprintf(stderr, "    rc_write(r%d) HIT slot%d=host%d\n", guest_reg, slot, reg_alloc_hosts[slot]);
    }
    ctx->reg_alloc[slot].dirty = true;
    ctx->reg_alloc[slot].last_use = ++ctx->rc_clock;
    // Invalidate constant propagation and bounds for this register
    ctx->reg_constants[guest_reg].valid = false;
    bounds_elim_invalidate(ctx, guest_reg);
    return reg_alloc_hosts[slot];
}

// Flush all dirty slots to memory. Does NOT clear dirty flags
// (multiple exit paths each need their own flush code).
static void rc_flush(translate_ctx_t *ctx) {
    if (RC_TRACE) {
        fprintf(stderr, "  rc_flush: ");
        for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
            if (ctx->reg_alloc[i].guest_reg >= 0) {
                fprintf(stderr, "[%d:r%d%s] ", i, ctx->reg_alloc[i].guest_reg,
                        ctx->reg_alloc[i].dirty ? "*" : "");
            }
        }
        fprintf(stderr, "\n");
    }
    for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
        if (ctx->reg_alloc[i].guest_reg >= 0 && ctx->reg_alloc[i].dirty) {
            emit_mov_m32_r32(&ctx->emit, RBP,
                             GUEST_REG_OFFSET(ctx->reg_alloc[i].guest_reg),
                             reg_alloc_hosts[i]);
        }
    }
}

// Evict a specific host register from the cache (flush + deallocate).
// Used before JALR code that clobbers R8/R9 as scratch.
static void rc_evict_host(translate_ctx_t *ctx, x64_reg_t host_reg) {
    for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
        if (reg_alloc_hosts[i] == host_reg && ctx->reg_alloc[i].guest_reg >= 0) {
            if (ctx->reg_alloc[i].dirty) {
                emit_mov_m32_r32(&ctx->emit, RBP,
                                 GUEST_REG_OFFSET(ctx->reg_alloc[i].guest_reg),
                                 reg_alloc_hosts[i]);
            }
            ctx->reg_alloc_map[ctx->reg_alloc[i].guest_reg] = -1;
            ctx->reg_alloc[i].guest_reg = -1;
            ctx->reg_alloc[i].dirty = false;
            return;
        }
    }
}

// Write an immediate value to a guest register via the cache.
static void rc_write_imm(translate_ctx_t *ctx, uint8_t guest_reg, uint32_t imm) {
    if (guest_reg == 0) return;
    // Record constant for propagation
    ctx->reg_constants[guest_reg].valid = true;
    ctx->reg_constants[guest_reg].value = imm;
    bounds_elim_invalidate(ctx, guest_reg);
    x64_reg_t hd = rc_write(ctx, guest_reg);
    // rc_write invalidated constants, so re-set them
    ctx->reg_constants[guest_reg].valid = true;
    ctx->reg_constants[guest_reg].value = imm;
    emit_mov_r32_imm32(&ctx->emit, hd, imm);
}


// Reset all constant propagation state (e.g., at block start or back-edge targets)
static inline void const_prop_reset(translate_ctx_t *ctx) {
    memset(ctx->reg_constants, 0, sizeof(ctx->reg_constants));
    ctx->reg_constants[0].valid = true;
    ctx->reg_constants[0].value = 0;
}

// Reset all bounds check elimination state (at block start or back-edge targets)
static inline void bounds_elim_reset(translate_ctx_t *ctx) {
    ctx->validated_range_count = 0;
}

void translate_reset_for_block(translate_ctx_t *ctx, uint32_t guest_pc) {
    ctx->guest_pc = guest_pc;
    ctx->block_start_pc = guest_pc;
    ctx->inst_count = 0;
    ctx->side_exit_emitted = 0;
    ctx->deferred_exit_count = 0;
    ctx->pc_map_count = 0;
    ctx->pending_write.valid = false;
    ctx->emit.rax_pending = false;
    ctx->pending_cond.valid = false;
    ctx->current_inst_idx = 0;
    ctx->has_backedge = false;
    ctx->backedge_target_pc = 0;
    ctx->backedge_target_count = 0;
    ctx->backedge_snapshot_valid = false;
    ctx->select_fuse_count = 0;
    
    // side_exit_pcs does not need a reset if side_exit_emitted is 0.
    // It is used as a linear buffer.

    reg_alloc_reset(ctx);
    const_prop_reset(ctx);
    bounds_elim_reset(ctx);
}

// Check if an access is already covered by a previously validated range.
// Returns: 0 = not covered, 1 = bounds covered (may still need W^X),
//          2 = fully covered (bounds + W^X if needed)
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
                return 1;  // bounds ok, but W^X not yet checked
            }
        }
    }
    return 0;
}

// Record a validated range after emitting a bounds check
static void bounds_elim_record(translate_ctx_t *ctx, uint8_t base_reg,
                               int32_t offset, uint32_t access_size,
                               bool is_store) {
    if (base_reg == 0) return;
    uint32_t new_lo = (uint32_t)offset;
    uint32_t new_hi = (uint32_t)offset + access_size;

    // Try to extend an existing range for the same base register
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
    // New entry
    if (ctx->validated_range_count < MAX_VALIDATED_RANGES) {
        int idx = ctx->validated_range_count++;
        ctx->validated_ranges[idx].guest_reg = base_reg;
        ctx->validated_ranges[idx].lo_offset = new_lo;
        ctx->validated_ranges[idx].hi_end = new_hi;
        ctx->validated_ranges[idx].is_store_ok = is_store;
    }
}

// Invalidate validated ranges when a base register is modified
static void bounds_elim_invalidate(translate_ctx_t *ctx, uint8_t guest_reg) {
    for (int i = 0; i < ctx->validated_range_count; i++) {
        if (ctx->validated_ranges[i].guest_reg == guest_reg) {
            ctx->validated_ranges[i] = ctx->validated_ranges[--ctx->validated_range_count];
            i--;  // re-check this index
        }
    }
}

static inline bool is_backedge_target(translate_ctx_t *ctx, uint32_t pc) {
    if (!ctx->has_backedge) return false;
    for (int i = 0; i < ctx->backedge_target_count; i++) {
        if (ctx->backedge_targets[i] == pc) {
            return true;
        }
    }
    return false;
}


// Materialize a deferred comparison into its destination register
static void materialize_pending_cond(translate_ctx_t *ctx) {
    if (!ctx->pending_cond.valid) return;

    emit_ctx_t *e = &ctx->emit;
    uint8_t opcode = ctx->pending_cond.opcode;
    uint8_t rd = ctx->pending_cond.rd;
    uint8_t rs1 = ctx->pending_cond.rs1;
    uint8_t rs2 = ctx->pending_cond.rs2;
    bool rs2_is_imm = ctx->pending_cond.rs2_is_imm;
    int32_t imm = ctx->pending_cond.imm;

    // Reset valid bit BEFORE emitting to prevent re-entrant materialization
    ctx->pending_cond.valid = false;

    // Load operands into scratch regs first so they remain stable even if
    // cache activity would otherwise evict/reassign backing host registers.
    emit_load_guest_reg(ctx, RAX, rs1);
    if (rs2_is_imm) {
        emit_cmp_r32_imm32(e, RAX, imm);
    } else {
        emit_load_guest_reg(ctx, RCX, rs2);
        emit_cmp_r32_r32(e, RAX, RCX);
    }

    // Determine correct setcc based on opcode
    void (*emit_setcc_fn)(emit_ctx_t *, x64_reg_t) = NULL;
    switch (opcode) {
        case OP_SLT:  case OP_SLTI:  emit_setcc_fn = emit_setl;  break;
        case OP_SLTU: case OP_SLTIU: emit_setcc_fn = emit_setb;  break;
        case OP_SEQ:                 emit_setcc_fn = emit_sete;  break;
        case OP_SNE:                 emit_setcc_fn = emit_setne; break;
        case OP_SGT:                 emit_setcc_fn = emit_setg;  break;
        case OP_SGTU:                emit_setcc_fn = emit_seta;  break;
        case OP_SLE:                 emit_setcc_fn = emit_setle; break;
        case OP_SLEU:                emit_setcc_fn = emit_setbe; break;
        case OP_SGE:                 emit_setcc_fn = emit_setge; break;
        case OP_SGEU:                emit_setcc_fn = emit_setae; break;
        default:
            fprintf(stderr, "materialize_pending_cond: unknown opcode 0x%02X\n", opcode);
            return;
    }

    if (emit_setcc_fn) {
        emit_setcc_fn(e, RAX);
        emit_movzx_r32_r8(e, RAX, RAX);
        emit_store_guest_reg(ctx, rd, RAX);
    }
}

static inline void flush_pending_cond(translate_ctx_t *ctx) {
    materialize_pending_cond(ctx);
}

static void reg_cache_flush(translate_ctx_t *ctx) {
    flush_pending_cond(ctx);
    if (ctx->reg_cache_enabled) {
        rc_flush(ctx);
    }
}

// Flush using a snapshot of the register cache state (for deferred side exits).
// Uses the snapshotted state, NOT the current ctx->reg_alloc, because
// superblock continuation may have evicted/reassigned slots.
static void reg_alloc_flush_snapshot(translate_ctx_t *ctx, int deferred_idx) {
    emit_ctx_t *e = &ctx->emit;
    bool full = ctx->deferred_exits[deferred_idx].force_full_flush;
    for (int s = 0; s < REG_ALLOC_SLOTS; s++) {
        int8_t greg = ctx->deferred_exits[deferred_idx].snapshot[s].guest_reg;
        if (greg < 0) continue;
        bool should_flush = full || ctx->deferred_exits[deferred_idx].snapshot[s].dirty;
        if (should_flush) {
            emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(greg), reg_alloc_hosts[s]);
        }
    }
}

// Evict R8 and R9 from the cache (used before JALR scratch).
static void flush_cached_host_regs(translate_ctx_t *ctx, x64_reg_t r1, x64_reg_t r2) {
    rc_evict_host(ctx, r1);
    rc_evict_host(ctx, r2);
}

// Load guest register into a specific x86-64 register.
// With LRU, this reads via the cache then moves to dst.
void emit_load_guest_reg(translate_ctx_t *ctx, x64_reg_t dst, uint8_t guest_reg) {
    if (guest_reg == 0) {
        // Zero the destination directly without clobbering RAX
        emit_xor_r32_r32(&ctx->emit, dst, dst);
        return;
    }
    if (!ctx->reg_cache_enabled) {
        emit_mov_r32_m32(&ctx->emit, dst, RBP, GUEST_REG_OFFSET(guest_reg));
        return;
    }
    x64_reg_t src = rc_read(ctx, guest_reg);
    if (dst != src) {
        emit_mov_r32_r32(&ctx->emit, dst, src);
    }
}

// Store x86-64 register to guest register via the cache.
void emit_store_guest_reg(translate_ctx_t *ctx, uint8_t guest_reg, x64_reg_t src) {
    if (guest_reg == 0) return;
    if (!ctx->reg_cache_enabled) {
        ctx->reg_constants[guest_reg].valid = false;
        bounds_elim_invalidate(ctx, guest_reg);
        emit_mov_m32_r32(&ctx->emit, RBP, GUEST_REG_OFFSET(guest_reg), src);
        return;
    }
    x64_reg_t dst = rc_write(ctx, guest_reg);
    if (dst != src) {
        emit_mov_r32_r32(&ctx->emit, dst, src);
    }
}

// Store immediate to guest register via the cache.
void emit_store_guest_reg_imm32(translate_ctx_t *ctx, uint8_t guest_reg, uint32_t imm) {
    if (!ctx->reg_cache_enabled) {
        if (guest_reg == 0) return;
        ctx->reg_constants[guest_reg].valid = true;
        ctx->reg_constants[guest_reg].value = imm;
        bounds_elim_invalidate(ctx, guest_reg);
        emit_mov_m32_imm32(&ctx->emit, RBP, GUEST_REG_OFFSET(guest_reg), imm);
        return;
    }
    rc_write_imm(ctx, guest_reg, imm);
}

// Emit exit sequence
void emit_exit(translate_ctx_t *ctx, exit_reason_t reason, uint32_t next_pc) {
    emit_ctx_t *e = &ctx->emit;
    const char *saved_tag = e->trace_tag;

    reg_cache_flush(ctx);  // also flushes pending_cond

    // Store next PC
    if (e->trace_enabled) {
        e->trace_tag = "exit_pc";
    }
    emit_mov_m32_imm32(e, RBP, CPU_PC_OFFSET, next_pc);

    // Store exit reason
    if (e->trace_enabled) {
        e->trace_tag = "exit_reason";
    }
    emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, reason);
    e->trace_tag = saved_tag;

    // Return to dispatcher
    emit_ret(e);
}

// Emit exit with info
void emit_exit_with_info(translate_ctx_t *ctx, exit_reason_t reason,
                         uint32_t next_pc, uint32_t info) {
    emit_ctx_t *e = &ctx->emit;
    const char *saved_tag = e->trace_tag;

    reg_cache_flush(ctx);

    // Store next PC
    if (e->trace_enabled) {
        e->trace_tag = "exit_pc";
    }
    emit_mov_m32_imm32(e, RBP, CPU_PC_OFFSET, next_pc);

    // Store exit reason
    if (e->trace_enabled) {
        e->trace_tag = "exit_reason";
    }
    emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, reason);

    // Store exit info
    if (e->trace_enabled) {
        e->trace_tag = "exit_info";
    }
    emit_mov_m32_imm32(e, RBP, CPU_EXIT_INFO_OFFSET, info);
    e->trace_tag = saved_tag;

    emit_ret(e);
}

static void emit_exit_with_info_reg(translate_ctx_t *ctx, exit_reason_t reason,
                                    uint32_t next_pc, x64_reg_t info_reg) {
    emit_ctx_t *e = &ctx->emit;
    const char *saved_tag = e->trace_tag;

    reg_cache_flush(ctx);

    if (e->trace_enabled) {
        e->trace_tag = "exit_pc";
    }
    emit_mov_m32_imm32(e, RBP, CPU_PC_OFFSET, next_pc);

    if (e->trace_enabled) {
        e->trace_tag = "exit_reason";
    }
    emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, reason);

    if (e->trace_enabled) {
        e->trace_tag = "exit_info";
    }
    emit_mov_m32_r32(e, RBP, CPU_EXIT_INFO_OFFSET, info_reg);
    e->trace_tag = saved_tag;

    emit_ret(e);
}

// ============================================================================
// Arithmetic translations
// ============================================================================

void translate_add(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    // Constant folding: both operands known
    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        uint32_t result = ctx->reg_constants[rs1].value + ctx->reg_constants[rs2].value;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (rs2 != 0) {
            emit_load_guest_reg(ctx, RCX, rs2);
            emit_add_r32_r32(e, RAX, RCX);
        }
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    // LRU direct path: sources first, then destination
    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t h2 = rc_read(ctx, rs2);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd == h1)       emit_add_r32_r32(e, hd, h2);       // rd==rs1: in-place
    else if (hd == h2)  emit_add_r32_r32(e, hd, h1);       // rd==rs2: commutative
    else { emit_mov_r32_r32(e, hd, h1); emit_add_r32_r32(e, hd, h2); }
}

void translate_sub(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    // Constant folding: both operands known
    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        uint32_t result = ctx->reg_constants[rs1].value - ctx->reg_constants[rs2].value;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (rs2 != 0) {
            emit_load_guest_reg(ctx, RCX, rs2);
            emit_sub_r32_r32(e, RAX, RCX);
        }
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    // LRU direct path
    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t h2 = rc_read(ctx, rs2);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd == h1)       emit_sub_r32_r32(e, hd, h2);       // rd==rs1: in-place
    else if (hd == h2) { emit_neg_r32(e, hd); emit_add_r32_r32(e, hd, h1); } // rd==rs2: NEG+ADD
    else { emit_mov_r32_r32(e, hd, h1); emit_sub_r32_r32(e, hd, h2); }
}

void translate_addi(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (rs1 == 0) {
        emit_store_guest_reg_imm32(ctx, rd, (uint32_t)imm);
        return;
    }

    // Constant folding: if rs1 is a known constant, compute result at translate time
    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = ctx->reg_constants[rs1].value + (uint32_t)imm;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (imm != 0) emit_add_r32_imm32(e, RAX, imm);
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    // LRU direct path
    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    if (imm != 0) emit_add_r32_imm32(e, hd, imm);
}

// ============================================================================
// Logical translations
// ============================================================================

void translate_and(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (rs1 == 0 || rs2 == 0) {
        emit_store_guest_reg_imm32(ctx, rd, 0);
        return;
    }

    // Constant folding: both operands known
    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        uint32_t result = ctx->reg_constants[rs1].value & ctx->reg_constants[rs2].value;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        emit_load_guest_reg(ctx, RCX, rs2);
        emit_and_r32_r32(e, RAX, RCX);
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t h2 = rc_read(ctx, rs2);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd == h1)       emit_and_r32_r32(e, hd, h2);
    else if (hd == h2)  emit_and_r32_r32(e, hd, h1);       // Commutative
    else { emit_mov_r32_r32(e, hd, h1); emit_and_r32_r32(e, hd, h2); }
}

void translate_or(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    // Constant folding: both operands known
    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        uint32_t result = ctx->reg_constants[rs1].value | ctx->reg_constants[rs2].value;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (rs2 != 0) {
            emit_load_guest_reg(ctx, RCX, rs2);
            emit_or_r32_r32(e, RAX, RCX);
        }
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t h2 = rc_read(ctx, rs2);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd == h1)       emit_or_r32_r32(e, hd, h2);
    else if (hd == h2)  emit_or_r32_r32(e, hd, h1);        // Commutative
    else { emit_mov_r32_r32(e, hd, h1); emit_or_r32_r32(e, hd, h2); }
}

void translate_xor(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    // Constant folding: both operands known
    if (ctx->reg_constants[rs1].valid && ctx->reg_constants[rs2].valid) {
        uint32_t result = ctx->reg_constants[rs1].value ^ ctx->reg_constants[rs2].value;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (rs2 != 0) {
            emit_load_guest_reg(ctx, RCX, rs2);
            emit_xor_r32_r32(e, RAX, RCX);
        }
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t h2 = rc_read(ctx, rs2);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd == h1)       emit_xor_r32_r32(e, hd, h2);
    else if (hd == h2)  emit_xor_r32_r32(e, hd, h1);       // Commutative
    else { emit_mov_r32_r32(e, hd, h1); emit_xor_r32_r32(e, hd, h2); }
}

// Produce one compare operand for a select fusion into scratch reg `dst`:
// either the register's live value or its rematerialized def (src <op> imm).
// Runs before the CMP, so flag clobbering here is harmless.
static void emit_select_cmp_operand(translate_ctx_t *ctx, x64_reg_t dst,
                                    uint8_t op, uint8_t reg, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    emit_load_guest_reg(ctx, dst, reg);
    switch (op) {
        case 0:       break;
        case OP_ADDI: emit_add_r32_imm32(e, dst, imm); break;
        case OP_ANDI: emit_and_r32_imm32(e, dst, imm); break;
        case OP_ORI:  emit_or_r32_imm32(e, dst, imm); break;
        case OP_XORI: emit_xor_r32_imm32(e, dst, imm); break;
        case OP_SLLI: if (imm & 0x1F) emit_shl_r32_imm8(e, dst, imm & 0x1F); break;
        case OP_SRLI: if (imm & 0x1F) emit_shr_r32_imm8(e, dst, imm & 0x1F); break;
        case OP_SRAI: if (imm & 0x1F) emit_sar_r32_imm8(e, dst, imm & 0x1F); break;
    }
}

// Replace the blend-final XOR of a recognized mask-select with CMP+CMOVcc.
// Returns true if fused (caller skips translate_xor). See select_idiom_scan.
static bool try_select_fusion(translate_ctx_t *ctx, const decoded_inst_t *inst) {
    if (ctx->select_fuse_count == 0) return false;
    for (int n = 0; n < ctx->select_fuse_count; n++) {
        if (ctx->select_fuse[n].xor_pc != ctx->guest_pc) continue;
        if (ctx->select_fuse[n].rd != inst->rd) return false;    // shape drift

        emit_ctx_t *e = &ctx->emit;

        // Operands into stable scratch regs (cache slots never alias RAX/RCX;
        // materialize_pending_cond uses the same discipline). The T/F loads
        // sit between CMP and CMOVcc — they are guaranteed non-r0 by the
        // scan, so emit_load_guest_reg emits only MOVs and flags survive.
        uint8_t cc = ctx->select_fuse[n].cond;

        if (!ctx->reg_cache_enabled) {
            // Scratch-reg path: everything staged through RAX/RCX/RDX.
            if (ctx->select_fuse[n].t_recover) {
                emit_load_guest_reg(ctx, RDX, ctx->select_fuse[n].rT);  // rT holds t2
                emit_load_guest_reg(ctx, RAX, ctx->select_fuse[n].rF);
                emit_xor_r32_r32(e, RDX, RAX);                          // RDX = T
            }
            // a_src/b_src hold the operand register itself in the direct case
            emit_select_cmp_operand(ctx, RAX, ctx->select_fuse[n].a_op,
                                    ctx->select_fuse[n].a_src,
                                    ctx->select_fuse[n].a_imm);
            emit_select_cmp_operand(ctx, RCX, ctx->select_fuse[n].b_op,
                                    ctx->select_fuse[n].b_src,
                                    ctx->select_fuse[n].b_imm);
            emit_cmp_r32_r32(e, RAX, RCX);
            if (ctx->select_fuse[n].t_recover) {
                emit_load_guest_reg(ctx, RCX, ctx->select_fuse[n].rF);
                emit_cmovcc_r32_r32(e, cc, RCX, RDX);
            } else {
                emit_load_guest_reg(ctx, RAX, ctx->select_fuse[n].rT);
                emit_load_guest_reg(ctx, RCX, ctx->select_fuse[n].rF);
                emit_cmovcc_r32_r32(e, cc, RCX, RAX);  // RCX = cond ? T : F
            }
            emit_store_guest_reg(ctx, inst->rd, RCX);
            select_fusion_count++;
            return true;
        }

        // Reg-cache path: operate on cached host registers directly — the
        // ideal shape is just CMP + CMOVcc. The reads below keep T/F/a/b as
        // the 4 most-recently-used slots, so no rc_alloc here can evict
        // them (REG_ALLOC_SLOTS is 8); evictions and cache-miss fills emit
        // only MOVs, which preserve the CMP flags.
        x64_reg_t hT;
        if (ctx->select_fuse[n].t_recover) {
            // T destroyed by an in-place T^F: recover T = t2 ^ F into RDX
            // before the CMP (XOR clobbers flags)
            emit_load_guest_reg(ctx, RDX, ctx->select_fuse[n].rT);      // rT holds t2
            emit_xor_r32_r32(e, RDX, rc_read(ctx, ctx->select_fuse[n].rF));
            hT = RDX;
        } else {
            hT = rc_read(ctx, ctx->select_fuse[n].rT);
        }
        // An r0 operand goes through its scratch too: rc_read(0) zeroes
        // RAX and returns it, which would wipe an `a` rematerialized there
        // (isafuzz seed 369: `srli r31, r2, 1; sle r21, r31, r0` compared
        // 0 with 0)
        x64_reg_t ha, hb;
        if (ctx->select_fuse[n].a_op || ctx->select_fuse[n].cmp_rs1 == 0) {
            emit_select_cmp_operand(ctx, RAX, ctx->select_fuse[n].a_op,
                                    ctx->select_fuse[n].a_src,
                                    ctx->select_fuse[n].a_imm);
            ha = RAX;
        } else {
            ha = rc_read(ctx, ctx->select_fuse[n].cmp_rs1);
        }
        if (ctx->select_fuse[n].b_op || ctx->select_fuse[n].cmp_rs2 == 0) {
            emit_select_cmp_operand(ctx, RCX, ctx->select_fuse[n].b_op,
                                    ctx->select_fuse[n].b_src,
                                    ctx->select_fuse[n].b_imm);
            hb = RCX;
        } else {
            hb = rc_read(ctx, ctx->select_fuse[n].cmp_rs2);
        }
        emit_cmp_r32_r32(e, ha, hb);
        x64_reg_t hF = rc_read(ctx, ctx->select_fuse[n].rF);
        x64_reg_t hd = rc_write(ctx, inst->rd);
        if (hd == hT) {
            // rd aliases T: select F on the inverted condition instead
            emit_cmovcc_r32_r32(e, cc ^ 1, hd, hF);
        } else {
            if (hd != hF) emit_mov_r32_r32(e, hd, hF);
            emit_cmovcc_r32_r32(e, cc, hd, hT);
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

    // Constant folding
    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = ctx->reg_constants[rs1].value & (uint32_t)imm;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        emit_and_r32_imm32(e, RAX, imm);
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    emit_and_r32_imm32(e, hd, imm);
}

void translate_ori(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (rs1 == 0) {
        emit_store_guest_reg_imm32(ctx, rd, (uint32_t)imm);
        return;
    }

    // Constant folding
    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = ctx->reg_constants[rs1].value | (uint32_t)imm;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (imm != 0) emit_or_r32_imm32(e, RAX, imm);
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    if (imm != 0) emit_or_r32_imm32(e, hd, imm);
}

void translate_xori(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (rs1 == 0) {
        emit_store_guest_reg_imm32(ctx, rd, (uint32_t)imm);
        return;
    }

    // Constant folding
    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = ctx->reg_constants[rs1].value ^ (uint32_t)imm;
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (imm != 0) emit_xor_r32_imm32(e, RAX, imm);
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    if (imm != 0) emit_xor_r32_imm32(e, hd, imm);
}

// ============================================================================
// Shift translations
// ============================================================================

void translate_sll(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (rs2 != 0) { emit_load_guest_reg(ctx, RCX, rs2); emit_shl_r32_cl(e, RAX); }
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t h2 = (rs2 != 0) ? rc_read(ctx, rs2) : (x64_reg_t)0;
    x64_reg_t hd = rc_write(ctx, rd);
    if (rs2 != 0) emit_mov_r32_r32(e, RCX, h2);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    if (rs2 != 0) emit_shl_r32_cl(e, hd);
}

void translate_srl(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (rs2 != 0) { emit_load_guest_reg(ctx, RCX, rs2); emit_shr_r32_cl(e, RAX); }
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t h2 = (rs2 != 0) ? rc_read(ctx, rs2) : (x64_reg_t)0;
    x64_reg_t hd = rc_write(ctx, rd);
    if (rs2 != 0) emit_mov_r32_r32(e, RCX, h2);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    if (rs2 != 0) emit_shr_r32_cl(e, hd);
}

void translate_sra(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if (rs2 != 0) { emit_load_guest_reg(ctx, RCX, rs2); emit_sar_r32_cl(e, RAX); }
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t h2 = (rs2 != 0) ? rc_read(ctx, rs2) : (x64_reg_t)0;
    x64_reg_t hd = rc_write(ctx, rd);
    if (rs2 != 0) emit_mov_r32_r32(e, RCX, h2);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    if (rs2 != 0) emit_sar_r32_cl(e, hd);
}

void translate_slli(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    // Constant folding
    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = ctx->reg_constants[rs1].value << (imm & 0x1F);
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if ((imm & 0x1F) != 0) emit_shl_r32_imm8(e, RAX, imm & 0x1F);
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    if ((imm & 0x1F) != 0) emit_shl_r32_imm8(e, hd, imm & 0x1F);
}

void translate_srli(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    // Constant folding
    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = ctx->reg_constants[rs1].value >> (imm & 0x1F);
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if ((imm & 0x1F) != 0) emit_shr_r32_imm8(e, RAX, imm & 0x1F);
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    if ((imm & 0x1F) != 0) emit_shr_r32_imm8(e, hd, imm & 0x1F);
}

void translate_srai(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    // Constant folding (arithmetic right shift)
    if (ctx->reg_constants[rs1].valid) {
        uint32_t result = (uint32_t)((int32_t)ctx->reg_constants[rs1].value >> (imm & 0x1F));
        emit_store_guest_reg_imm32(ctx, rd, result);
        return;
    }

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        if ((imm & 0x1F) != 0) emit_sar_r32_imm8(e, RAX, imm & 0x1F);
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd != h1) emit_mov_r32_r32(e, hd, h1);
    if ((imm & 0x1F) != 0) emit_sar_r32_imm8(e, hd, imm & 0x1F);
}

// ============================================================================
// Comparison translations
// ============================================================================

// Peephole lookahead: check if the next instruction is a BEQ/BNE testing 'rd'
// against r0, which enables compare-branch fusion.
static bool can_fuse_with_next(translate_ctx_t *ctx, uint8_t rd) {
    dbt_cpu_state_t *cpu = ctx->cpu;
    uint32_t next_pc = ctx->guest_pc + 4;

    // Bounds check: need 4 bytes for the next instruction
    if (next_pc + 4 > cpu->code_limit) return false;

    uint32_t raw = *(uint32_t *)(cpu->mem_base + next_pc);
    uint8_t opcode = raw & 0x7F;

    // Only BEQ and BNE can be fused
    if (opcode != OP_BEQ && opcode != OP_BNE) return false;

    // Extract rs1 and rs2 from B-type encoding
    uint8_t rs1 = (raw >> 15) & 0x1F;
    uint8_t rs2 = (raw >> 20) & 0x1F;

    // Pattern: Bxx rd, r0, target  (testing comparison result against zero)
    return (rs1 == rd && rs2 == 0) || (rs2 == rd && rs1 == 0);
}

static inline bool cmp_op_uses_carry(uint8_t opcode) {
    return opcode == OP_SLTU || opcode == OP_SGTU || opcode == OP_SLEU ||
           opcode == OP_SGEU || opcode == OP_SLTIU;
}

// Emit a comparison immediately (non-deferred path)
static void emit_cmp_set_immediate(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2,
                                   void (*emit_setcc)(emit_ctx_t *, x64_reg_t)) {
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_cache_enabled) {
        // LRU direct path: read sources from cache, compare, set result
        x64_reg_t h1 = rc_read(ctx, rs1);
        x64_reg_t h2 = rc_read(ctx, rs2);
        emit_cmp_r32_r32(e, h1, h2);
        // SETcc into RAX (safe scratch), then store to rd
        emit_setcc(e, RAX);
        emit_movzx_r32_r8(e, RAX, RAX);
        emit_store_guest_reg(ctx, rd, RAX);
    } else {
        emit_load_guest_reg(ctx, RAX, rs1);
        emit_load_guest_reg(ctx, RCX, rs2);
        emit_cmp_r32_r32(e, RAX, RCX);
        emit_setcc(e, RAX);
        emit_movzx_r32_r8(e, RAX, RAX);
        emit_store_guest_reg(ctx, rd, RAX);
    }
}

// Helper for compare and set
static void translate_cmp_set(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2,
                              uint8_t opcode) {
    if (rd == 0) return;

    // Only defer if the next instruction is a fusible BEQ/BNE
    if (can_fuse_with_next(ctx, rd)) {
        if (ctx->strict_carry && cmp_op_uses_carry(opcode)) {
            cmp_branch_fusion_carry_skipped++;
        } else {
            // Flush any existing pending condition
            flush_pending_cond(ctx);

            // Defer the comparison for fusion with the next branch
            ctx->pending_cond.opcode = opcode;
            ctx->pending_cond.rd = rd;
            ctx->pending_cond.rs1 = rs1;
            ctx->pending_cond.rs2 = rs2;
            ctx->pending_cond.rs2_is_imm = false;

            ctx->pending_cond.valid = true;
            // Invalidate constant for rd — the comparison writes rd even though
            // the store is deferred for fusion
            ctx->reg_constants[rd].valid = false;
            return;
        }
    }

    // Not fusible — emit the comparison immediately
    void (*emit_setcc_fn)(emit_ctx_t *, x64_reg_t) = NULL;
    switch (opcode) {
        case OP_SLT:  emit_setcc_fn = emit_setl;  break;
        case OP_SLTU: emit_setcc_fn = emit_setb;  break;
        case OP_SEQ:  emit_setcc_fn = emit_sete;  break;
        case OP_SNE:  emit_setcc_fn = emit_setne; break;
        case OP_SGT:  emit_setcc_fn = emit_setg;  break;
        case OP_SGTU: emit_setcc_fn = emit_seta;  break;
        case OP_SLE:  emit_setcc_fn = emit_setle; break;
        case OP_SLEU: emit_setcc_fn = emit_setbe; break;
        case OP_SGE:  emit_setcc_fn = emit_setge; break;
        case OP_SGEU: emit_setcc_fn = emit_setae; break;
    }
    emit_cmp_set_immediate(ctx, rd, rs1, rs2, emit_setcc_fn);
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

    if (can_fuse_with_next(ctx, rd)) {
        flush_pending_cond(ctx);
        ctx->pending_cond.opcode = OP_SLTI;
        ctx->pending_cond.rd = rd;
        ctx->pending_cond.rs1 = rs1;
        ctx->pending_cond.rs2_is_imm = true;
        ctx->pending_cond.imm = imm;
        ctx->pending_cond.valid = true;
        ctx->reg_constants[rd].valid = false;
        return;
    }

    // Not fusible — emit immediately
    emit_ctx_t *e = &ctx->emit;
    if (ctx->reg_cache_enabled) {
        x64_reg_t h1 = rc_read(ctx, rs1);
        emit_cmp_r32_imm32(e, h1, imm);
        x64_reg_t hd = rc_write(ctx, rd);
        emit_setl(e, hd);
        emit_movzx_r32_r8(e, hd, hd);
    } else {
        emit_load_guest_reg(ctx, RAX, rs1);
        emit_cmp_r32_imm32(e, RAX, imm);
        emit_setl(e, RAX);
        emit_movzx_r32_r8(e, RAX, RAX);
        emit_store_guest_reg(ctx, rd, RAX);
    }
}

void translate_sltiu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;

    if (can_fuse_with_next(ctx, rd)) {
        if (ctx->strict_carry) {
            cmp_branch_fusion_carry_skipped++;
        } else {
            flush_pending_cond(ctx);
            ctx->pending_cond.opcode = OP_SLTIU;
            ctx->pending_cond.rd = rd;
            ctx->pending_cond.rs1 = rs1;
            ctx->pending_cond.rs2_is_imm = true;
            ctx->pending_cond.imm = imm;

            ctx->pending_cond.valid = true;
            ctx->reg_constants[rd].valid = false;
            return;
        }
    }

    // Not fusible — emit immediately
    emit_ctx_t *e = &ctx->emit;
    if (ctx->reg_cache_enabled) {
        x64_reg_t h1 = rc_read(ctx, rs1);
        emit_cmp_r32_imm32(e, h1, imm);
        x64_reg_t hd = rc_write(ctx, rd);
        emit_setb(e, hd);
        emit_movzx_r32_r8(e, hd, hd);
    } else {
        emit_load_guest_reg(ctx, RAX, rs1);
        emit_cmp_r32_imm32(e, RAX, imm);
        emit_setb(e, RAX);
        emit_movzx_r32_r8(e, RAX, RAX);
        emit_store_guest_reg(ctx, rd, RAX);
    }
}

// ============================================================================
// Multiply/Divide translations
// ============================================================================

void translate_mul(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (!ctx->reg_cache_enabled) {
        emit_load_guest_reg(ctx, RAX, rs1);
        emit_load_guest_reg(ctx, RCX, rs2);
        emit_imul_r32_r32(e, RAX, RCX);
        emit_store_guest_reg(ctx, rd, RAX);
        return;
    }

    // LRU: IMUL r32, r32 works with any registers; commutative
    x64_reg_t h1 = rc_read(ctx, rs1);
    x64_reg_t h2 = rc_read(ctx, rs2);
    x64_reg_t hd = rc_write(ctx, rd);
    if (hd == h1)       emit_imul_r32_r32(e, hd, h2);
    else if (hd == h2)  emit_imul_r32_r32(e, hd, h1);  // Commutative
    else { emit_mov_r32_r32(e, hd, h1); emit_imul_r32_r32(e, hd, h2); }
}

void translate_mulh(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_cache_enabled) {
        x64_reg_t h1 = rc_read(ctx, rs1);
        // rc_read(r0) zeroes RAX and returns it, and the MOV below then
        // overwrites that zero: "mulhu rd, rX, r0" computed rX * rX
        // (isafuzz on kagura).  Give r0 its own zeroed scratch.
        x64_reg_t h2 = RCX;
        if (rs2 == 0) emit_xor_r32_r32(e, RCX, RCX);
        else h2 = rc_read(ctx, rs2);
        emit_mov_r32_r32(e, RAX, h1);
        emit_imul_one_r32(e, h2);   // edx:eax = eax * h2 (signed)
        x64_reg_t hd = rc_write(ctx, rd);
        emit_mov_r32_r32(e, hd, RDX);  // High part
    } else {
        emit_load_guest_reg(ctx, RAX, rs1);
        emit_load_guest_reg(ctx, RCX, rs2);
        emit_imul_one_r32(e, RCX);
        emit_mov_r32_r32(e, RAX, RDX);
        emit_store_guest_reg(ctx, rd, RAX);
    }
}

void translate_mulhu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;

    if (ctx->reg_cache_enabled) {
        x64_reg_t h1 = rc_read(ctx, rs1);
        // rc_read(r0) zeroes RAX and returns it, and the MOV below then
        // overwrites that zero: "mulhu rd, rX, r0" computed rX * rX
        // (isafuzz on kagura).  Give r0 its own zeroed scratch.
        x64_reg_t h2 = RCX;
        if (rs2 == 0) emit_xor_r32_r32(e, RCX, RCX);
        else h2 = rc_read(ctx, rs2);
        emit_mov_r32_r32(e, RAX, h1);
        emit_mul_r32(e, h2);   // edx:eax = eax * h2 (unsigned)
        x64_reg_t hd = rc_write(ctx, rd);
        emit_mov_r32_r32(e, hd, RDX);  // High part
    } else {
        emit_load_guest_reg(ctx, RAX, rs1);
        emit_load_guest_reg(ctx, RCX, rs2);
        emit_mul_r32(e, RCX);
        emit_mov_r32_r32(e, RAX, RDX);
        emit_store_guest_reg(ctx, rd, RAX);
    }
}

// rs1 / rs2 with SLOW-32's results on every path: quotient in EAX,
// remainder in EDX.  SLOW-32 defines x / 0 = 0xFFFFFFFF and x % 0 = x
// (no host trap), and INT32_MIN / -1 = INT32_MIN, % = 0 -- both of which
// native IDIV would raise SIGFPE on, so they are guarded here.
static void emit_divrem(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2) {
    emit_ctx_t *e = &ctx->emit;

    // IDIV requires dividend in EDX:EAX and divisor in any register.
    // Use emit_load_guest_reg (handles r0 safely) for source loading.
    emit_load_guest_reg(ctx, RAX, rs1);
    emit_load_guest_reg(ctx, RCX, rs2);

    // Guard: divide by zero.
    emit_cmp_r32_imm32(e, RCX, 0);
    emit_jne_rel32(e, 0);
    size_t patch_not_zero = e->offset - 4;
    emit_mov_r32_r32(e, RDX, RAX);               // remainder = rs1
    emit_mov_r32_imm32(e, RAX, 0xFFFFFFFF);      // quotient = -1
    emit_jmp_rel32(e, 0);
    size_t patch_zero_done = e->offset - 4;
    emit_patch_rel32(e, patch_not_zero, e->offset);

    // Guard: INT32_MIN / -1
    emit_cmp_r32_imm32(e, RCX, -1);
    emit_jne_rel32(e, 0);
    size_t patch_not_neg1 = e->offset - 4;
    emit_cmp_r32_imm32(e, RAX, (int32_t)0x80000000);
    emit_jne_rel32(e, 0);
    size_t patch_not_intmin = e->offset - 4;
    emit_xor_r32_r32(e, RDX, RDX);               // remainder 0, quotient INT32_MIN (in EAX)
    emit_jmp_rel32(e, 0);
    size_t patch_skip_idiv = e->offset - 4;

    emit_patch_rel32(e, patch_not_neg1, e->offset);
    emit_patch_rel32(e, patch_not_intmin, e->offset);
    emit_cdq(e);
    emit_idiv_r32(e, RCX);

    emit_patch_rel32(e, patch_skip_idiv, e->offset);
    emit_patch_rel32(e, patch_zero_done, e->offset);
}

// DIV and REM share emit_divrem; a partner of the same operands ahead
// (divrem.h) gets the other half in R10, which nothing else uses.
static void translate_divrem(translate_ctx_t *ctx, uint8_t op, uint8_t rd,
                             uint8_t rs1, uint8_t rs2) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t other = (op == OP_DIV) ? OP_REM : OP_DIV;

    if (divrem_take(ctx, op, rs1, rs2)) {
        emit_store_guest_reg(ctx, rd, R10);
        return;
    }
    emit_divrem(ctx, rs1, rs2);
    if (divrem_partner_ahead(ctx->cpu, ctx->guest_pc, other, rd, rs1, rs2)) {
        emit_mov_r32_r32(e, R10, op == OP_DIV ? RDX : RAX);
        divrem_hold(ctx, other, rs1, rs2);
    }
    emit_store_guest_reg(ctx, rd, op == OP_DIV ? RAX : RDX);
}

void translate_div(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_divrem(ctx, OP_DIV, rd, rs1, rs2);
}

void translate_rem(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    translate_divrem(ctx, OP_REM, rd, rs1, rs2);
}

// ============================================================================
// Upper immediate
// ============================================================================

void translate_lui(translate_ctx_t *ctx, uint8_t rd, int32_t imm) {
    if (rd == 0) return;
    emit_store_guest_reg_imm32(ctx, rd, (uint32_t)imm);
}

// ============================================================================
// Memory translations
// ============================================================================

static void emit_mem_access_check(translate_ctx_t *ctx, x64_reg_t addr_reg,
                                  uint32_t access_size,
                                  exit_reason_t reason, bool is_store,
                                  uint8_t base_guest_reg, int32_t offset) {
    emit_ctx_t *e = &ctx->emit;
    dbt_cpu_state_t *cpu = ctx->cpu;

    // -U flag: skip all checks (unsafe, for benchmarking)
    if (cpu->bounds_checks_disabled) return;

    // Bounds check elimination: skip if already validated
    int coverage = bounds_elim_lookup(ctx, base_guest_reg, offset, access_size, is_store);
    if (coverage == 2) {
        // Fully covered — skip all checks
        return;
    }
    bool skip_bounds = (coverage == 1);

    size_t fault_jumps[8];
    int fault_count = 0;
    size_t ok_jumps[8];
    int ok_count = 0;

    if (cpu->mem_size < access_size) {
        emit_exit_with_info_reg(ctx, reason, ctx->guest_pc, addr_reg);
        return;
    }

    // 1. Bounds check — skip if already validated for this base+offset range
    if (!skip_bounds) {
        uint32_t limit = cpu->mem_size - access_size;
        emit_cmp_r32_imm32(e, addr_reg, (int32_t)limit);
        fault_jumps[fault_count++] = emit_offset(e) + 2;
        emit_ja_rel32(e, 0);

        // 2. Alignment check — only when align_traps_enabled && access_size > 1
        if (cpu->align_traps_enabled && access_size > 1) {
            emit_mov_r32_r32(e, RDX, addr_reg);
            emit_and_r32_imm32(e, RDX, (int32_t)(access_size - 1));
            fault_jumps[fault_count++] = emit_offset(e) + 2;
            emit_jne_rel32(e, 0);
        }

        // 3. MMIO disabled check — only when mmio_base != 0 && !mmio_enabled
        if (!cpu->mmio_enabled && cpu->mmio_base != 0) {
            emit_cmp_r32_imm32(e, addr_reg, (int32_t)cpu->mmio_base);
            ok_jumps[ok_count++] = emit_offset(e) + 2;
            emit_jb_rel32(e, 0);
            emit_cmp_r32_imm32(e, addr_reg, (int32_t)(cpu->mmio_base + 0x10000));
            fault_jumps[fault_count++] = emit_offset(e) + 2;
            emit_jb_rel32(e, 0);
        }
    }

    // 4. W^X check — stores only, only when wxorx_enabled
    //    Needed even when bounds are skipped (unless fully covered)
    if (is_store && cpu->wxorx_enabled) {
        uint32_t wx_limit = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
        if (wx_limit > 0) {
            emit_cmp_r32_imm32(e, addr_reg, (int32_t)wx_limit);
            fault_jumps[fault_count++] = emit_offset(e) + 2;
            emit_jb_rel32(e, 0);
        }
    }

    if (fault_count == 0 && ok_count == 0) {
        // No checks were emitted (e.g., skip_bounds with no W^X)
        // Record the range and return
        if (!skip_bounds) {
            bounds_elim_record(ctx, base_guest_reg, offset, access_size, is_store);
        } else if (is_store) {
            // Update existing range's is_store_ok
            bounds_elim_record(ctx, base_guest_reg, offset, access_size, true);
        }
        return;
    }

    // Success path — jump over fault handler
    size_t ok_jump = emit_offset(e) + 1;
    emit_jmp_rel32(e, 0);

    // Fault path — need address in RAX for exit_info
    size_t fault_offset = emit_offset(e);
    if (addr_reg != RAX) {
        emit_mov_r32_r32(e, RAX, addr_reg);
    }
    emit_exit_with_info_reg(ctx, reason, ctx->guest_pc, RAX);

    // Patch all jumps
    size_t ok_offset = emit_offset(e);
    emit_patch_rel32(e, ok_jump, ok_offset);
    for (int i = 0; i < fault_count; i++) {
        emit_patch_rel32(e, fault_jumps[i], fault_offset);
    }
    for (int i = 0; i < ok_count; i++) {
        emit_patch_rel32(e, ok_jumps[i], ok_offset);
    }

    // Record validated range after successful check emission
    if (!skip_bounds) {
        bounds_elim_record(ctx, base_guest_reg, offset, access_size, is_store);
    } else if (is_store) {
        // W^X was checked — update the existing range
        bounds_elim_record(ctx, base_guest_reg, offset, access_size, true);
    }
}

// Memory access check for dynamic sizes (e.g., memcpy/memset)
// Assumes addr_reg and size_reg are 32-bit, size_reg is bytes.
static void emit_mem_access_check_dynamic(translate_ctx_t *ctx,
                                          x64_reg_t addr_reg,
                                          x64_reg_t size_reg,
                                          exit_reason_t reason,
                                          bool is_store) {
    emit_ctx_t *e = &ctx->emit;
    dbt_cpu_state_t *cpu = ctx->cpu;

    // -U flag: skip all checks (unsafe, for benchmarking)
    if (cpu->bounds_checks_disabled) return;

    // This check sequence uses R8/R9 scratch registers.
    if (ctx->reg_cache_enabled) {
        flush_cached_host_regs(ctx, R8, R9);
    }

    size_t fault_jumps[8];
    int fault_count = 0;
    size_t ok_jumps[8];
    int ok_count = 0;

    // size == 0 => ok (no access)
    emit_test_r32_r32(e, size_reg, size_reg);
    ok_jumps[ok_count++] = emit_offset(e) + 2;
    emit_je_rel32(e, 0);

    // size > mem_size => fault
    emit_cmp_r32_imm32(e, size_reg, (int32_t)cpu->mem_size);
    fault_jumps[fault_count++] = emit_offset(e) + 2;
    emit_ja_rel32(e, 0);

    // addr <= mem_size - size
    emit_mov_r32_imm32(e, R8, cpu->mem_size);
    emit_sub_r32_r32(e, R8, size_reg);
    emit_cmp_r32_r32(e, addr_reg, R8);
    fault_jumps[fault_count++] = emit_offset(e) + 2;
    emit_ja_rel32(e, 0);

    // MMIO disabled window check for dynamic ranges
    if (!cpu->mmio_enabled && cpu->mmio_base != 0) {
        // end = addr + size
        emit_mov_r32_r32(e, R9, addr_reg);
        emit_add_r32_r32(e, R9, size_reg);

        // if end <= mmio_base => ok
        emit_cmp_r32_imm32(e, R9, (int32_t)cpu->mmio_base);
        ok_jumps[ok_count++] = emit_offset(e) + 2;
        emit_jbe_rel32(e, 0);

        // if addr >= mmio_base + 0x10000 => ok
        emit_cmp_r32_imm32(e, addr_reg, (int32_t)(cpu->mmio_base + 0x10000));
        ok_jumps[ok_count++] = emit_offset(e) + 2;
        emit_jae_rel32(e, 0);

        // overlap => fault
        fault_jumps[fault_count++] = emit_offset(e) + 1;
        emit_jmp_rel32(e, 0);
    }

    // W^X check — stores only
    if (is_store && cpu->wxorx_enabled) {
        uint32_t wx_limit = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
        if (wx_limit > 0) {
            emit_cmp_r32_imm32(e, addr_reg, (int32_t)wx_limit);
            fault_jumps[fault_count++] = emit_offset(e) + 2;
            emit_jb_rel32(e, 0);
        }
    }

    // Success path — jump over fault handler
    size_t ok_jump = emit_offset(e) + 1;
    emit_jmp_rel32(e, 0);

    // Fault path — need address in RAX for exit_info
    size_t fault_offset = emit_offset(e);
    if (addr_reg != RAX) {
        emit_mov_r32_r32(e, RAX, addr_reg);
    }
    emit_exit_with_info_reg(ctx, reason, ctx->guest_pc, RAX);

    // Patch all jumps
    size_t ok_offset = emit_offset(e);
    emit_patch_rel32(e, ok_jump, ok_offset);
    for (int i = 0; i < fault_count; i++) {
        emit_patch_rel32(e, fault_jumps[i], fault_offset);
    }
    for (int i = 0; i < ok_count; i++) {
        emit_patch_rel32(e, ok_jumps[i], ok_offset);
    }
}

// Helper to compute address — returns the register holding the effective address.
// When the base register is allocated and imm==0, returns the host register directly
// (no instructions emitted). When allocated and imm!=0, uses LEA (1 inst vs 2).
static x64_reg_t emit_compute_addr(translate_ctx_t *ctx, uint8_t rs1, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    if (rs1 == 0) {

        emit_mov_r32_imm32(e, RAX, (uint32_t)imm);
        return RAX;
    }

    // Constant folding: if rs1 is a known constant, fold address at translate time
    if (ctx->reg_constants[rs1].valid) {
        uint32_t addr = ctx->reg_constants[rs1].value + (uint32_t)imm;

        emit_mov_r32_imm32(e, RAX, addr);
        return RAX;
    }

    // LRU direct path: rc_read returns the cached host register
    if (ctx->reg_cache_enabled) {
        x64_reg_t host = rc_read(ctx, rs1);
        if (imm == 0) return host;  // No MOV needed — use cached reg directly
        // LEA: base+offset into RAX without clobbering cached host reg
        emit_lea_r32_r32_disp(e, RAX, host, imm);
        return RAX;
    }

    // Non-cache path
    emit_load_guest_reg(ctx, RAX, rs1);
    if (imm != 0) {
        emit_add_r32_imm32(e, RAX, imm);
    }
    return RAX;
}

void translate_ldw(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    // Disable range tracking when address was constant-folded
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    x64_reg_t addr = emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, addr, 4, EXIT_FAULT_LOAD, false, base_reg, imm);
    if (ctx->reg_cache_enabled) {
        x64_reg_t hd = rc_write(ctx, rd);
        emit_mov_r32_m32_idx(e, hd, R14, addr);
    } else {
        emit_mov_r32_m32_idx(e, RCX, R14, addr);
        emit_store_guest_reg(ctx, rd, RCX);
    }
}

void translate_ldh(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    x64_reg_t addr = emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, addr, 2, EXIT_FAULT_LOAD, false, base_reg, imm);
    if (ctx->reg_cache_enabled) {
        x64_reg_t hd = rc_write(ctx, rd);
        emit_movsx_r32_m16_idx(e, hd, R14, addr);
    } else {
        emit_movsx_r32_m16_idx(e, RCX, R14, addr);
        emit_store_guest_reg(ctx, rd, RCX);
    }
}

void translate_ldb(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    x64_reg_t addr = emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, addr, 1, EXIT_FAULT_LOAD, false, base_reg, imm);
    if (ctx->reg_cache_enabled) {
        x64_reg_t hd = rc_write(ctx, rd);
        emit_movsx_r32_m8_idx(e, hd, R14, addr);
    } else {
        emit_movsx_r32_m8_idx(e, RCX, R14, addr);
        emit_store_guest_reg(ctx, rd, RCX);
    }
}

void translate_ldhu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    x64_reg_t addr = emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, addr, 2, EXIT_FAULT_LOAD, false, base_reg, imm);
    if (ctx->reg_cache_enabled) {
        x64_reg_t hd = rc_write(ctx, rd);
        emit_movzx_r32_m16_idx(e, hd, R14, addr);
    } else {
        emit_movzx_r32_m16_idx(e, RCX, R14, addr);
        emit_store_guest_reg(ctx, rd, RCX);
    }
}

void translate_ldbu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    if (rd == 0) return;
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    x64_reg_t addr = emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, addr, 1, EXIT_FAULT_LOAD, false, base_reg, imm);
    if (ctx->reg_cache_enabled) {
        x64_reg_t hd = rc_write(ctx, rd);
        emit_movzx_r32_m8_idx(e, hd, R14, addr);
    } else {
        emit_movzx_r32_m8_idx(e, RCX, R14, addr);
        emit_store_guest_reg(ctx, rd, RCX);
    }
}

void translate_stw(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    x64_reg_t addr = emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, addr, 4, EXIT_FAULT_STORE, true, base_reg, imm);
    if (ctx->reg_cache_enabled) {
        if (rs2 == 0) {
            // r0 = 0: can't use rc_read(0) here because it XORs RAX, clobbering addr
            emit_xor_r32_r32(e, RCX, RCX);
            emit_mov_m32_r32_idx(e, R14, addr, RCX);
        } else {
            x64_reg_t h2 = rc_read(ctx, rs2);
            emit_mov_m32_r32_idx(e, R14, addr, h2);
        }
    } else {
        emit_load_guest_reg(ctx, RCX, rs2);
        emit_mov_m32_r32_idx(e, R14, addr, RCX);
    }
}

void translate_sth(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    x64_reg_t addr = emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, addr, 2, EXIT_FAULT_STORE, true, base_reg, imm);
    if (ctx->reg_cache_enabled) {
        if (rs2 == 0) {
            emit_xor_r32_r32(e, RCX, RCX);
            emit_mov_m16_r16_idx(e, R14, addr, RCX);
        } else {
            x64_reg_t h2 = rc_read(ctx, rs2);
            emit_mov_m16_r16_idx(e, R14, addr, h2);
        }
    } else {
        emit_load_guest_reg(ctx, RCX, rs2);
        emit_mov_m16_r16_idx(e, R14, addr, RCX);
    }
}

void translate_stb(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint8_t base_reg = (rs1 != 0 && ctx->reg_constants[rs1].valid) ? 0 : rs1;

    x64_reg_t addr = emit_compute_addr(ctx, rs1, imm);
    emit_mem_access_check(ctx, addr, 1, EXIT_FAULT_STORE, true, base_reg, imm);
    if (ctx->reg_cache_enabled) {
        if (rs2 == 0) {
            emit_xor_r32_r32(e, RCX, RCX);
            emit_mov_m8_r8_idx(e, R14, addr, RCX);
        } else {
            x64_reg_t h2 = rc_read(ctx, rs2);
            emit_mov_m8_r8_idx(e, R14, addr, h2);
        }
    } else {
        emit_load_guest_reg(ctx, RCX, rs2);
        emit_mov_m8_r8_idx(e, R14, addr, RCX);
    }
}

// ============================================================================
// Control flow translations
// ============================================================================

// Helper for Stage 2 chained exits
// Emits a patchable jump that can be chained to a target block
static void emit_exit_chained(translate_ctx_t *ctx, uint32_t target_pc, int exit_idx) {
    emit_ctx_t *e = &ctx->emit;
    const char *saved_tag = e->trace_tag;

    reg_cache_flush(ctx);  // also flushes pending_cond

    // Store target PC in case we return to dispatcher or need it for debug
    if (e->trace_enabled) {
        e->trace_tag = "exit_pc";
    }
    emit_mov_m32_imm32(e, RBP, CPU_PC_OFFSET, target_pc);

    if (ctx->cache == NULL) {
        // Stage 1 mode: always return to dispatcher
        if (e->trace_enabled) {
            e->trace_tag = "exit_reason";
        }
        emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, EXIT_BRANCH);
        e->trace_tag = saved_tag;
        emit_ret(e);
        return;
    }

    // Stage 2 mode: try to chain, or emit patchable jump to dispatcher
    translated_block_t *target = (paranoid_mode || paranoid_lite_mode || dbt_no_chain)
                                               ? NULL
                                               : cache_lookup(ctx->cache, target_pc);

    // Record the patch site (where the rel32 offset will be)
    uint8_t *patch_site = emit_ptr(e) + 1;  // After jmp opcode (E9)

    if (target && target->host_code) {
        // Target already translated - emit direct jump
        int64_t rel = (int64_t)(target->host_code - (patch_site + 4));
        emit_jmp_rel32(e, (int32_t)rel);

        // Record as already chained
        if (ctx->block && exit_idx < MAX_BLOCK_EXITS) {
            cache_record_exit(ctx->cache, ctx->block, exit_idx, target_pc, patch_site);
            ctx->block->exits[exit_idx].chained = true;
            stage5_trace_exit_slot("record-direct", ctx,
                                   ctx->block->exits[exit_idx].branch_pc,
                                   exit_idx, target_pc, -1);
        }
    } else {
        // Target not yet translated - probe compact table first, then
        // fall back to shared_branch_exit (patchable for later chaining).
        // Once the target is translated and populates the compact table,
        // the probe will hit and the chained JMP becomes dead code.

        if (paranoid_mode) {
            // Paranoid mode: skip compact table probe, go straight to
            // shared_branch_exit so the dispatcher runs the shadow check.
            patch_site = emit_ptr(e) + 1;
            int64_t rel = (int64_t)(ctx->cache->shared_branch_exit - (patch_site + 4));
            emit_jmp_rel32(e, (int32_t)rel);
        } else {
            // Compact table probe (compile-time constant hash):
            //   mov eax, HASH*16
            //   lea rcx, [r13 + rax]    (R13 SIB mod=01 workaround)
            //   cmp [rcx], target_pc
            //   jne miss
            //   jmp [rcx + 8]
            // miss:
            //   jmp shared_branch_exit  (patchable)
            uint32_t hash_offset = compact_hash(target_pc) << 4;
            emit_mov_r32_imm32(e, RAX, hash_offset);

            // lea rcx, [r13 + rax + 0] — R13 needs mod=01 disp8=0
            emit_byte(e, REX_BASE | REX_W | REX_B);   // REX.WB
            emit_byte(e, 0x8D);                         // LEA
            emit_byte(e, MODRM(MOD_DISP8, RCX, RSP));   // mod=01, reg=RCX, rm=SIB
            emit_byte(e, SIB(0, RAX, R13 & 7));         // scale=1, index=RAX, base=R13
            emit_byte(e, 0x00);                          // disp8=0

            // cmp dword [rcx], target_pc  (81 39 imm32)
            emit_byte(e, 0x81);
            emit_byte(e, 0x39);
            emit_dword(e, target_pc);

            // jne miss (short jump over jmp [rcx+8])
            emit_byte(e, 0x75);
            emit_byte(e, 0x03);  // skip 3 bytes (jmp [rcx+8])

            // jmp [rcx + 8]  (FF 61 08)
            emit_byte(e, 0xFF);
            emit_byte(e, 0x61);
            emit_byte(e, 0x08);

            // miss: jmp shared_branch_exit (patchable)
            patch_site = emit_ptr(e) + 1;

            int64_t rel = (int64_t)(ctx->cache->shared_branch_exit - (patch_site + 4));
            emit_jmp_rel32(e, (int32_t)rel);
        }

        // Record for later chaining
        if (ctx->block && exit_idx < MAX_BLOCK_EXITS) {
            cache_record_exit(ctx->cache, ctx->block, exit_idx, target_pc, patch_site);
            cache_record_pending_chain(ctx->cache, ctx->block, exit_idx, target_pc);
            stage5_trace_exit_slot("record-shared", ctx,
                                   ctx->block->exits[exit_idx].branch_pc,
                                   exit_idx, target_pc, -1);
        }
    }
}

// Helper for compact chained exits using shared branch exit stub.
// Used for out-of-line (cold) side exit stubs. Only emits:
//   reg_cache_flush (if enabled)
//   mov [rbp+PC], target_pc
//   jmp target_host_code   (if already chained)
//   OR jmp shared_branch_exit (if not yet chained; will be patched later)
//
// This saves ~10 bytes per unchained exit vs emit_exit_chained because
// the exit_reason store is in the shared stub, not inlined.
static void emit_exit_chained_compact(translate_ctx_t *ctx, uint32_t target_pc,
                                      int exit_idx) {
    emit_ctx_t *e = &ctx->emit;

    // Note: reg_cache_flush must be done by caller with correct snapshot
    flush_pending_cond(ctx);

    // Store target PC
    emit_mov_m32_imm32(e, RBP, CPU_PC_OFFSET, target_pc);

    if (ctx->cache == NULL) {
        // Stage 1 mode: fallback to full exit
        emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, EXIT_BRANCH);
        emit_ret(e);
        return;
    }

    // Try to chain to already-translated target
    translated_block_t *target = (paranoid_mode || paranoid_lite_mode || dbt_no_chain)
                                               ? NULL
                                               : cache_lookup(ctx->cache, target_pc);
    uint8_t *patch_site = emit_ptr(e) + 1;  // After jmp opcode (E9)

    if (target && target->host_code) {
        // Target already translated - emit direct jump
        int64_t rel = (int64_t)(target->host_code - (patch_site + 4));
        emit_jmp_rel32(e, (int32_t)rel);

        if (ctx->block && exit_idx < MAX_BLOCK_EXITS) {
            cache_record_exit(ctx->cache, ctx->block, exit_idx, target_pc, patch_site);
            ctx->block->exits[exit_idx].chained = true;
            stage5_trace_exit_slot("record-compact-direct", ctx,
                                   ctx->block->exits[exit_idx].branch_pc,
                                   exit_idx, target_pc, -1);
        }
    } else {
        // Not yet translated - jump to shared_branch_exit (sets EXIT_REASON + ret)
        // This will be patched later when the target is translated
        int64_t rel = (int64_t)(ctx->cache->shared_branch_exit - (patch_site + 4));
        emit_jmp_rel32(e, (int32_t)rel);

        if (ctx->block && exit_idx < MAX_BLOCK_EXITS) {
            cache_record_exit(ctx->cache, ctx->block, exit_idx, target_pc, patch_site);
            cache_record_pending_chain(ctx->cache, ctx->block, exit_idx, target_pc);
            stage5_trace_exit_slot("record-compact-shared", ctx,
                                   ctx->block->exits[exit_idx].branch_pc,
                                   exit_idx, target_pc, -1);
        }
    }
}

// Emit all deferred (out-of-line) side exit stubs at the current emit position.
// Called after the hot path of the block is complete.
static void emit_deferred_side_exits(translate_ctx_t *ctx) {
    emit_ctx_t *e = &ctx->emit;

    for (int i = 0; i < ctx->deferred_exit_count; i++) {
        stage5_trace_deferred_exit("emit", ctx, i);
        // Patch the inline jmp to point here
        size_t cold_offset = emit_offset(e);
        emit_patch_rel32(e, ctx->deferred_exits[i].jmp_patch_offset, cold_offset);

        // Flush state from branch point snapshot (not current translation state)
        if (ctx->reg_cache_enabled) {
            // Flush register cache from snapshot
            stage5_count_deferred_exit_flush(ctx, i,
                ctx->deferred_exits[i].force_full_flush);
            stage5_trace_deferred_exit_flush(ctx, i,
                ctx->deferred_exits[i].force_full_flush);
            reg_alloc_flush_snapshot(ctx, i);
        }

        // Record branch_pc on block exit
        if (ctx->block && ctx->deferred_exits[i].exit_idx < MAX_BLOCK_EXITS) {
            ctx->block->exits[ctx->deferred_exits[i].exit_idx].branch_pc =
                ctx->deferred_exits[i].branch_pc;
            stage5_trace_exit_slot("emit-branchpc", ctx,
                                   ctx->deferred_exits[i].branch_pc,
                                   ctx->deferred_exits[i].exit_idx,
                                   ctx->deferred_exits[i].target_pc, i);
        }

        // Emit compact exit (mov PC + jmp shared/chained)
        emit_exit_chained_compact(ctx, ctx->deferred_exits[i].target_pc,
                                  ctx->deferred_exits[i].exit_idx);
        stage5_trace_exit_slot("emit-exit", ctx,
                               ctx->deferred_exits[i].branch_pc,
                               ctx->deferred_exits[i].exit_idx,
                               ctx->deferred_exits[i].target_pc, i);
    }
}

// ============================================================================
// Stage 3: Inline indirect branch lookup (compact direct-mapped table)
// ============================================================================

// Emit compact table probe for indirect branches.
// target_reg contains the guest PC to look up.
// R13 = compact_table base (16-byte entries).
// On hit: jumps directly to host code.
// On miss: jumps to native_dispatcher for full linear-probe fallback.
//
// Code emitted (~30 bytes):
//   mov [rbp+PC], target_reg        ; store target for fallback
//   mov ecx, target_reg
//   shr ecx, 2
//   and ecx, COMPACT_TABLE_MASK
//   shl rcx, 4                      ; rcx *= 16 (entry size)
//   lea rdx, [r13 + rcx + 0]        ; rdx = &compact_table[hash]
//   cmp [rdx], target_reg           ; match?
//   jne miss
//   jmp [rdx + 8]                   ; jump to native code
// miss:
//   jmp native_dispatcher
//
static void emit_compact_probe_indirect(translate_ctx_t *ctx,
                                        x64_reg_t target_reg) {
    emit_ctx_t *e = &ctx->emit;

    reg_cache_flush(ctx);

    // Store target PC (needed by native_dispatcher on miss)
    emit_mov_m32_r32(e, RBP, CPU_PC_OFFSET, target_reg);

    // Compute hash: (target >> 2) & COMPACT_TABLE_MASK
    if (target_reg != RCX) {
        emit_mov_r32_r32(e, RCX, target_reg);
    }
    emit_shr_r32_imm8(e, RCX, 2);
    emit_and_r32_imm32(e, RCX, COMPACT_TABLE_MASK);

    // rcx *= 16 (shift left 4 to scale by sizeof(compact_entry_t))
    // Use 64-bit shift so upper bits are clear
    emit_byte(e, REX_BASE | REX_W);   // REX.W
    emit_byte(e, 0xC1);               // shl r/m64, imm8
    emit_byte(e, MODRM(MOD_DIRECT, 4, RCX));
    emit_byte(e, 4);

    // lea rdx, [r13 + rcx]
    // R13 (low 3 bits = 101 = RBP) with mod=00 means [disp32], NOT [R13].
    // Must use mod=01 with disp8=0 to encode [R13 + index].
    emit_byte(e, REX_BASE | REX_W | REX_B);  // REX.WB (B for R13 base)
    emit_byte(e, 0x8D);                       // LEA
    emit_byte(e, MODRM(MOD_DISP8, RDX, RSP));  // mod=01, reg=RDX, rm=100 (SIB)
    emit_byte(e, SIB(0, RCX, R13 & 7));         // scale=1, index=RCX, base=R13
    emit_byte(e, 0x00);                          // disp8 = 0

    // cmp [rdx], target_reg  (compare guest_pc at entry[0])
    emit_cmp_m32_r32(e, RDX, 0, target_reg);

    // jne miss
    size_t miss_patch = emit_offset(e) + 2;
    emit_jne_rel32(e, 0);

    // Hit! jmp [rdx + 8]  (jump to native_code pointer at entry[8])
    // FF 62 08 = jmp [rdx + 8]
    emit_byte(e, 0xFF);
    emit_byte(e, 0x62);
    emit_byte(e, 0x08);

    // miss:
    size_t miss_target = emit_offset(e);
    emit_patch_rel32(e, miss_patch, miss_target);

    // Store exit reason = EXIT_INDIRECT
    emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, EXIT_INDIRECT);

    // Jump to native dispatcher for full linear-probe lookup
    if (ctx->cache && ctx->cache->native_dispatcher) {
        uint8_t *dispatcher = ctx->cache->native_dispatcher;
        int32_t rel = (int32_t)(dispatcher - (emit_ptr(e) + 5));
        emit_jmp_rel32(e, rel);
    } else {
        emit_ret(e);
    }
}

// Emit inline hash table lookup for indirect branches
// target_reg contains the guest PC to jump to
// On hit: jumps directly to host code
// On miss: falls back to dispatcher
static void emit_indirect_lookup(translate_ctx_t *ctx, x64_reg_t target_reg) {
    emit_compact_probe_indirect(ctx, target_reg);
}


// ============================================================================
// Stage 3 Phase 2: Return Address Stack (RAS)
// ============================================================================

// Push a return address onto the RAS
// Called at JAL sites when rd == r31 (call instruction)
static void emit_ras_push(translate_ctx_t *ctx, uint32_t return_pc) {
    emit_ctx_t *e = &ctx->emit;

    // RAS is a circular buffer: ras_stack[ras_top++ & RAS_MASK] = return_pc
    //
    // Algorithm:
    // 1. Load current top index
    // 2. Store return_pc at ras_stack[top]
    // 3. Increment top with wrap (top = (top + 1) & RAS_MASK)

    // 1. Load ras_top into ECX
    emit_mov_r32_m32(e, RCX, RBP, CPU_RAS_TOP_OFFSET);

    // 2. Store return_pc at ras_stack[top]
    // ras_stack is at CPU_RAS_STACK_OFFSET, each entry is 4 bytes
    emit_mov_m32_imm32_sib(e, RBP, RCX, 4, CPU_RAS_STACK_OFFSET, return_pc);

    // 3. Increment top with wrap: top = (top + 1) & RAS_MASK
    emit_add_r32_imm32(e, RCX, 1);
    emit_and_r32_imm32(e, RCX, RAS_MASK);
    emit_mov_m32_r32(e, RBP, CPU_RAS_TOP_OFFSET, RCX);
}

// Predict return address using RAS
// Called at JALR r0, r31, 0 sites (return instruction)
// target_reg contains the actual return address from r31
// On RAS hit: jumps directly to the predicted block via compact table
// On RAS miss: falls through to compact table lookup with actual target
static void emit_ras_predict(translate_ctx_t *ctx, x64_reg_t target_reg) {
    emit_ctx_t *e = &ctx->emit;

    // Algorithm:
    // 1. Decrement top with wrap: top = (top - 1) & RAS_MASK
    // 2. Load predicted_pc = ras_stack[top]
    // 3. Compare with actual target
    // 4. If equal: compact table probe with predicted_pc
    // 5. If not equal: compact table probe with actual target

    // Save actual target to R8 (we need it if RAS misses)
    if (target_reg != R8) {
        emit_mov_r64_r64(e, R8, target_reg);
    }

    // 1. Decrement top with wrap
    emit_mov_r32_m32(e, RCX, RBP, CPU_RAS_TOP_OFFSET);
    emit_sub_r32_imm32(e, RCX, 1);
    emit_and_r32_imm32(e, RCX, RAS_MASK);
    emit_mov_m32_r32(e, RBP, CPU_RAS_TOP_OFFSET, RCX);

    // 2. Load predicted_pc from ras_stack[top]
    emit_mov_r32_m32_sib(e, RAX, RBP, RCX, 4, CPU_RAS_STACK_OFFSET);

    // 3. Compare predicted with actual (R8)
    emit_cmp_r32_r32(e, RAX, R8);
    size_t mismatch_patch = emit_offset(e) + 2;
    emit_jne_rel32(e, 0);  // -> mismatch (use actual target)

    // 4. RAS hit! Use predicted_pc (already in RAX) for compact table probe
    emit_compact_probe_indirect(ctx, RAX);

    // 5. RAS mismatch - use actual target (R8) instead
    size_t mismatch_path = emit_offset(e);
    emit_patch_rel32(e, mismatch_patch, mismatch_path);

    // Fall through to compact table probe with actual target
    emit_compact_probe_indirect(ctx, R8);
}

void translate_jal(translate_ctx_t *ctx, uint8_t rd, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t return_pc = ctx->guest_pc + 4;
    uint32_t target_pc = ctx->guest_pc + imm;

    // Store return address if rd != 0
    if (rd != 0) {

        emit_mov_r32_imm32(e, RAX, return_pc);
        emit_store_guest_reg(ctx, rd, RAX);
    }

    // Mark this as a call for profiling
    if (ctx->block && rd == REG_LR) {
        ctx->block->flags |= BLOCK_FLAG_CALL;
    }

    // Stage 3 Phase 2: Push return address to RAS for calls
    if (ctx->ras_enabled && rd == REG_LR) {
        emit_ras_push(ctx, return_pc);
    }

    // Record the exit edge (paranoid-lite's shadow uses branch_pc to know
    // where a translated plain jump chopped the block)
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = ctx->guest_pc;
    }

    // Exit with branch to target (chainable)
    emit_exit_chained(ctx, target_pc, ctx->exit_idx++);
}

void translate_jalr(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t return_pc = ctx->guest_pc + 4;

    // Calculate target: (rs1 + imm) & ~1
    emit_load_guest_reg(ctx, RAX, rs1);
    if (imm != 0) {
        emit_add_r32_imm32(e, RAX, imm);
    }
    emit_and_r32_imm32(e, RAX, (int32_t)~1u);

    // Flush R8/R9 cached values before using them as scratch.
    // JALR always ends the block, so no reload is needed.
    flush_cached_host_regs(ctx, R8, R9);

    // Store return address if rd != 0
    // Do this BEFORE we potentially clobber RAX with lookup code.
    // IMPORTANT: Store directly to memory, NOT through the register cache.
    // rc_write() can re-allocate the just-evicted R8 slot for rd, emitting
    // MOV R8, RAX which clobbers the saved target.  JALR always ends the
    // block, so caching rd provides no benefit.
    if (rd != 0) {
        // Save target temporarily
        emit_mov_r64_r64(e, R8, RAX);
        // Write return address directly to guest register memory
        emit_mov_m32_imm32(e, RBP, GUEST_REG_OFFSET(rd), return_pc);
        // Invalidate any stale cache entry for rd
        if (ctx->reg_cache_enabled) {
            int slot = rc_find(ctx, rd);
            if (slot >= 0) {
                ctx->reg_alloc_map[rd] = -1;
                ctx->reg_alloc[slot].guest_reg = -1;
                ctx->reg_alloc[slot].dirty = false;
            }
        }
        // Restore target
        emit_mov_r64_r64(e, RAX, R8);
    }

    // Mark block flags for profiling
    bool is_return = (rd == 0 && rs1 == REG_LR && imm == 0);
    if (ctx->block) {
        ctx->block->flags |= BLOCK_FLAG_INDIRECT;
        if (is_return) {
            ctx->block->flags |= BLOCK_FLAG_RETURN;
        }
    }

    // Stage 3 Phase 2: Use RAS prediction for returns
    if (ctx->ras_enabled && is_return && ctx->inline_lookup_enabled) {
        emit_ras_predict(ctx, RAX);
    }
    // Stage 3: Use inline hash lookup if enabled
    else if (ctx->inline_lookup_enabled && ctx->cache) {
        emit_indirect_lookup(ctx, RAX);
    } else {
        // Stage 2 fallback: return to dispatcher.
        // MUST flush the register cache — the RAS/inline-lookup paths do
        // this inside emit_ras_predict/emit_indirect_lookup, but this path
        // returns directly; without it, dirty cached guest registers never
        // reach cpu->regs (found by --paranoid-lite: __slow32_fetch_args'
        // r1=0 return value was lost under no-chain, and the caller then
        // took the wrong branch). Park the target in R8 first: pending-cond
        // materialization inside reg_cache_flush clobbers RAX/RCX. R8 was
        // evicted from the cache above, so it is free scratch here.
        emit_mov_r64_r64(e, R8, RAX);
        reg_cache_flush(ctx);
        emit_mov_m32_r32(e, RBP, CPU_PC_OFFSET, R8);
        emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, EXIT_INDIRECT);
        emit_ret(e);
    }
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

// Helper for conditional branches
// NOTE: SLOW-32 branches are PC+4 relative, not PC relative!
// Returns true if the block should end, false if superblock continues
static bool translate_branch_common(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2,
                                    int32_t imm,
                                    void (*emit_jcc)(emit_ctx_t *, int32_t),
                                    void (*emit_jcc_inv)(emit_ctx_t *, int32_t),
                                    uint8_t inv_cc) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t fall_pc = ctx->guest_pc + 4;
    uint32_t taken_pc = fall_pc + imm;  // PC+4 + imm
    uint32_t branch_pc = ctx->guest_pc;

    // Mark as direct (both exits can be chained)
    if (ctx->block) {
        ctx->block->flags |= BLOCK_FLAG_DIRECT;
    }

    // Stage 4: Check if we should extend past this branch (superblock mode)
    // Heuristic: forward branches (imm > 0) are likely not taken
    bool can_extend = ctx->superblock_enabled &&
                      ctx->superblock_depth < MAX_SUPERBLOCK_DEPTH &&
                      imm > 0 &&  // Forward branch - fall-through is likely
                      ctx->exit_idx < MAX_SUPERBLOCK_EXITS - 1;
    if (ctx->avoid_backedge_extend && imm < 0) {
        can_extend = false;
    }

    // Compare-Branch Fusion
    bool fused = false;
    if (ctx->pending_cond.valid) {
        // We have a deferred comparison. Is it the one this branch is testing?
        // Branch instructions (BEQ/BNE/...) in SLOW-32 test if (rs1 == rs2).
        // Common pattern: SLT r1, r2, r3; BNE r1, r0, label.
        // This is testing if (r2 < r3) != 0, which is just (r2 < r3).

        bool match = (rs2 == 0 && rs1 == ctx->pending_cond.rd) ||
                     (rs1 == 0 && rs2 == ctx->pending_cond.rd);
        if (match) {
            // FUSION OPPORTUNITY: Bxx rd, r0, target where rd is the result of a comparison
            uint8_t cmp_op = ctx->pending_cond.opcode;
            uint8_t c_rs1 = ctx->pending_cond.rs1;
            uint8_t c_rs2 = ctx->pending_cond.rs2;
            bool c_rs2_is_imm = ctx->pending_cond.rs2_is_imm;
            int32_t c_imm = ctx->pending_cond.imm;
            uint8_t c_rd = ctx->pending_cond.rd;

            // Discard the pending condition BEFORE emitting anything to avoid
            // re-entrant flushes in emit_load_guest_reg clobbering registers.
            ctx->pending_cond.valid = false;

            if (DBT_TRACE) {
                fprintf(stderr, "  [fusion] Fusing branch at 0x%08X with comparison opcode 0x%02X\n",
                        branch_pc, cmp_op);
            }

            // 1. Emit the comparison
            x64_reg_t cmp_a, cmp_b;
            if (ctx->reg_cache_enabled) {
                cmp_a = rc_read(ctx, c_rs1);
                if (c_rs2_is_imm) {
                    emit_cmp_r32_imm32(e, cmp_a, c_imm);
                } else {
                    cmp_b = rc_read(ctx, c_rs2);
                    emit_cmp_r32_r32(e, cmp_a, cmp_b);
                }
            } else {
                emit_load_guest_reg(ctx, RAX, c_rs1);
                cmp_a = RAX;
                if (c_rs2_is_imm) {
                    emit_cmp_r32_imm32(e, RAX, c_imm);
                } else {
                    emit_load_guest_reg(ctx, RCX, c_rs2);
                    emit_cmp_r32_r32(e, RAX, RCX);
                }
            }

            // 2. Materialize the comparison result into rd.
            //    SETCC, MOVZX, and MOV/store do NOT modify x86 flags,
            //    so the fused Jcc below still reads the correct CMP flags.
            {
                void (*emit_setcc_fn)(emit_ctx_t *, x64_reg_t) = NULL;
                switch (cmp_op) {
                    case OP_SLT:  case OP_SLTI:  emit_setcc_fn = emit_setl;  break;
                    case OP_SLTU: case OP_SLTIU: emit_setcc_fn = emit_setb;  break;
                    case OP_SEQ:                 emit_setcc_fn = emit_sete;  break;
                    case OP_SNE:                 emit_setcc_fn = emit_setne; break;
                    case OP_SGT:                 emit_setcc_fn = emit_setg;  break;
                    case OP_SGTU:                emit_setcc_fn = emit_seta;  break;
                    case OP_SLE:                 emit_setcc_fn = emit_setle; break;
                    case OP_SLEU:                emit_setcc_fn = emit_setbe; break;
                    case OP_SGE:                 emit_setcc_fn = emit_setge; break;
                    case OP_SGEU:                emit_setcc_fn = emit_setae; break;
                }
                if (emit_setcc_fn) {
                    emit_setcc_fn(e, RAX);
                    emit_movzx_r32_r8(e, RAX, RAX);
                    emit_store_guest_reg(ctx, c_rd, RAX);
                }
            }

            // 3. Map SLOW-32 comparison + branch condition to x86-64 condition codes
            // We are testing: if ((c_rs1 OP c_rs2) BRANCH_TYPE 0) jump target
            // where BRANCH_TYPE is == (BEQ) or != (BNE).

            bool is_beq = (inv_cc == 0x05); // BEQ's inverted CC is 0x85 (JNE), low nibble 5
            bool is_bne = (inv_cc == 0x04); // BNE's inverted CC is 0x84 (JE), low nibble 4

            if (is_beq || is_bne) {
                // Determine the base x86 condition for the comparison 'cmp_op'
                uint8_t base_cc = 0;     // e.g., 0x84 for JE
                uint8_t base_cc_inv = 0; // e.g., 0x85 for JNE

                switch (cmp_op) {
                    case OP_SLT:  case OP_SLTI:  base_cc = 0x8C; base_cc_inv = 0x8D; break; // JL / JGE
                    case OP_SLTU: case OP_SLTIU: base_cc = 0x82; base_cc_inv = 0x83; break; // JB / JAE
                    case OP_SEQ:                 base_cc = 0x84; base_cc_inv = 0x85; break; // JE / JNE
                    case OP_SNE:                 base_cc = 0x85; base_cc_inv = 0x84; break; // JNE / JE
                    case OP_SGT:                 base_cc = 0x8F; base_cc_inv = 0x8E; break; // JG / JLE
                    case OP_SGTU:                base_cc = 0x87; base_cc_inv = 0x86; break; // JA / JBE
                    case OP_SLE:                 base_cc = 0x8E; base_cc_inv = 0x8F; break; // JLE / JG
                    case OP_SLEU:                base_cc = 0x86; base_cc_inv = 0x87; break; // JBE / JA
                    case OP_SGE:                 base_cc = 0x8D; base_cc_inv = 0x8C; break; // JGE / JL
                    case OP_SGEU:                base_cc = 0x83; base_cc_inv = 0x82; break; // JAE / JB
                }

                if (is_bne) {
                    // if (cond != 0) jump  =>  jump if comparison was TRUE
                    emit_jcc = (emit_jcc_fn_t)emit_jcc_rel32_from_cc(base_cc);
                    emit_jcc_inv = (emit_jcc_fn_t)emit_jcc_rel32_from_cc(base_cc_inv);
                    inv_cc = base_cc_inv & 0x0F;
                } else {
                    // if (cond == 0) jump  =>  jump if comparison was FALSE
                    emit_jcc = (emit_jcc_fn_t)emit_jcc_rel32_from_cc(base_cc_inv);
                    emit_jcc_inv = (emit_jcc_fn_t)emit_jcc_rel32_from_cc(base_cc);
                    inv_cc = base_cc & 0x0F;
                }

                if (emit_jcc) {
                    fused = true;
                }
            }
        }

        if (!fused) {
            // Not a fusion candidate, materialize it now
            flush_pending_cond(ctx);
        }
    }

    if (!fused) {
        // Standard comparison logic
        const char *saved_tag_cmp = e->trace_tag;
        if (e->trace_enabled) {
            e->trace_tag = "branch_compare";
        }
        if (ctx->reg_cache_enabled) {
            // LRU direct: rc_read returns cached host regs
            if (rs1 == 0 && rs2 == 0) {
                emit_xor_r32_r32(e, RAX, RAX);
            } else if (rs1 == 0) {
                // Bcc rs1, rs2 needs the flags of (rs1 - rs2) = (0 - rs2).
                // TEST h2,h2 yields the flags of (rs2 - 0) -- the REVERSED
                // compare.  ZF is the same either way, so BEQ/BNE survived it,
                // but SF/OF/CF are not, so BLT/BGE/BLTU/BGEU came out inverted.
                // Materialize the zero and compare in the correct direction.
                x64_reg_t h2 = rc_read(ctx, rs2);
                emit_xor_r32_r32(e, RAX, RAX);
                emit_cmp_r32_r32(e, RAX, h2);
            } else if (rs2 == 0) {
                // (rs1 - 0): TEST is exact here (CF=OF=0, as for CMP rs1,0).
                x64_reg_t h1 = rc_read(ctx, rs1);
                emit_test_r32_r32(e, h1, h1);
            } else {
                x64_reg_t h1 = rc_read(ctx, rs1);
                x64_reg_t h2 = rc_read(ctx, rs2);
                emit_cmp_r32_r32(e, h1, h2);
            }
        } else if (rs1 == 0 && rs2 == 0) {
        
            emit_xor_r32_r32(e, RAX, RAX);
        } else if (rs1 == 0) {
            // See above: compare 0 against rs2, not rs2 against 0.
            emit_load_guest_reg(ctx, RCX, rs2);
            emit_xor_r32_r32(e, RAX, RAX);
            emit_cmp_r32_r32(e, RAX, RCX);
        } else if (rs2 == 0) {
            emit_load_guest_reg(ctx, RAX, rs1);
            emit_test_r32_r32(e, RAX, RAX);
        } else {
            emit_load_guest_reg(ctx, RAX, rs1);
            emit_load_guest_reg(ctx, RCX, rs2);
            emit_cmp_r32_r32(e, RAX, RCX);
        }
        e->trace_tag = saved_tag_cmp;
    }

    if (can_extend) {
        // Superblock mode: out-of-line side exit for taken path
        //
        // Layout:
        //     cmp rs1, rs2
        //     jcc_inv skip              ; if condition FALSE, skip trampoline
        //     jmp cold_stub_N           ; 5-byte jump to cold exit at end of block
        // skip:
        //     <continue with fall-through>  ; hot path
        //
        // Cold stubs are emitted at end of block by emit_deferred_side_exits().

        // Jump over trampoline if condition is FALSE (not taken)
        // Short jcc (2 bytes: 7x 05) skips exactly the 5-byte jmp rel32
        (void)emit_jcc_inv;
        emit_jcc_short(e, inv_cc, 5);

        // Emit 5-byte trampoline jmp to cold stub (patched later)
        size_t jmp_patch = emit_offset(e) + 1;  // After E9 opcode
        emit_jmp_rel32(e, 0);  // Placeholder, will be patched

        // Record deferred side exit (to be emitted at end of block)
        if (ctx->deferred_exit_count < MAX_BLOCK_EXITS) {
            int di = ctx->deferred_exit_count++;
            ctx->deferred_exits[di].jmp_patch_offset = jmp_patch;
            ctx->deferred_exits[di].target_pc = taken_pc;
            ctx->deferred_exits[di].exit_idx = ctx->exit_idx;
            ctx->deferred_exits[di].branch_pc = branch_pc;
            // Snapshot full LRU cache state for flushing in cold stub
            memcpy(ctx->deferred_exits[di].snapshot, ctx->reg_alloc,
                   sizeof(ctx->reg_alloc));
            ctx->deferred_exits[di].force_full_flush = false;
            stage5_trace_deferred_exit("capture", ctx, di);
            stage5_trace_exit_slot("capture", ctx, branch_pc,
                                   ctx->deferred_exits[di].exit_idx,
                                   ctx->deferred_exits[di].target_pc, di);

        }

        if (ctx->side_exit_emitted < MAX_BLOCK_EXITS) {
            ctx->side_exit_pcs[ctx->side_exit_emitted] = branch_pc;
        }

        ctx->exit_idx++;
        ctx->side_exit_emitted++;

        // Increment superblock depth and continue with fall-through (hot path)
        ctx->superblock_depth++;
        ctx->guest_pc = fall_pc;
        ctx->inst_count++;

        if (DBT_TRACE) {
            fprintf(stderr, "  [superblock] Extended past branch at 0x%08X, depth=%d\n",
                    fall_pc - 4, ctx->superblock_depth);
        }

        return false;  // Don't end block - continue translating
    }

    // Check for in-block back-edge: if the taken target is within this block,
    // we can emit a direct jmp back to the loop body, skipping the register
    // flush and prologue reload entirely. This is a major win for tight loops.
    //
    // Only sound if the target was a KNOWN back-edge target when its code was
    // emitted (is_backedge_target => cache flush + const-prop/bounds reset at
    // the target). A back-edge discovered mid-extension (e.g. via a jump-over
    // inline looping to earlier code in the same superblock) points at code
    // specialized on first-iteration constants — wrong on iteration >= 2.
    // Fall back to the normal side exit in that case.
    size_t backedge_host_offset = (size_t)-1;
    // is_backedge_target() gate: the direct jmp may only target a PC the
    // prescan knew was a loop head when it was translated. Only then is the
    // pc_map offset a clean re-entry point (const-prop/bounds-elim were reset
    // and the cache snapshot was captured BEFORE the offset was recorded).
    // A back-edge the prescan couldn't see — e.g. its branch lies beyond a
    // JAL that superblock jump-over inlining skipped — may land mid-stream on
    // code carrying translation-time linear-path assumptions (found on the
    // AArch64 twin of this path via cpp-exception-basic, where a lazily
    // flushed pending write corrupted r13 on every loop iteration).
    // The snapshot-pc check also prevents reconciling against the wrong
    // snapshot when a block contains more than one loop head.
    if (imm < 0 && ctx->reg_cache_enabled &&
        taken_pc >= ctx->block_start_pc &&
        is_backedge_target(ctx, taken_pc) &&
        ctx->backedge_snapshot_valid &&
        ctx->backedge_snapshot_pc == taken_pc) {
        backedge_host_offset = pc_map_lookup(ctx, taken_pc);
    }

    if (backedge_host_offset != (size_t)-1) {
        if (ctx->side_exit_emitted > 0) {
        }
        // In-block back-edge: emit tight loop
        //   [compare]
        //   jcc taken_path
        //   [fall-through: flush + exit with fall_pc]
        //   taken_path:
        //   [jmp directly to loop body - no flush, no PC store]

        // IMPORTANT: The back-edge loop means cached registers can accumulate
        // dirty changes across iterations. Any deferred side exit in the loop
        // body has a dirty_snapshot captured during the first (translation-time)
        // pass, which may not reflect registers dirtied in subsequent iterations.
        // Mark registers written in the loop as dirty in all deferred exit snapshots
        // so they are correctly flushed if a side exit is taken after iterating.
        for (int di = 0; di < ctx->deferred_exit_count; di++) {
            for (int s = 0; s < REG_ALLOC_SLOTS; s++) {
                if (ctx->deferred_exits[di].snapshot[s].guest_reg < 0) continue;
                uint8_t guest_reg = (uint8_t)ctx->deferred_exits[di].snapshot[s].guest_reg;
                if (ctx->loop_written_regs & (1u << guest_reg)) {
                    if (!ctx->deferred_exits[di].snapshot[s].dirty) {
                        stage5_trace_backedge_dirty_promotion(branch_pc, taken_pc,
                                                              di, s, guest_reg);
                    }
                    ctx->deferred_exits[di].snapshot[s].dirty = true;
                }
            }
        }

        size_t jcc_patch = emit_offset(e) + 2;
        emit_jcc(e, 0);  // Placeholder

        // Fall-through path: exit the loop
        if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
            ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
        }
        emit_exit_chained(ctx, fall_pc, ctx->exit_idx++);

        // Taken path: jump back to loop body.
        // Check if cache is "stable" — same slot assignments as at the
        // back-edge target. If stable, host regs already hold correct values
        // from the previous iteration, so we can skip the flush entirely.
        size_t taken_offset = emit_offset(e);
        emit_patch_rel32(e, jcc_patch, taken_offset);

        // Reconcile the cache with the loop head's snapshot, slot by slot.
        // A slot still holding the guest register it held at the head is
        // not reloaded: the value is in the host register the head's code
        // reads.  Every other slot is stored first if dirty (all stores before any
        // load: a register that moved from slot j to slot i is in memory by
        // the time slot i loads it), then loaded with the head's register.
        // A loop with one register more than the cache has slots used to
        // flush and reload all eight on every pass -- and with them its
        // loop-carried value, through memory: a pi spigot's quotient chain
        // ran through a store and a load, 13% of its time on a Cascade Lake.
        bool mismatched[REG_ALLOC_SLOTS];
        for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
            mismatched[i] = !ctx->backedge_snapshot_valid ||
                ctx->backedge_snapshot[i].guest_reg != ctx->reg_alloc[i].guest_reg;
        }
        // A slot that matches but was clean at the head and is dirty now
        // is stored too, and keeps its value: the body's code thinks it
        // clean, and an eviction there would drop it without a writeback.
        for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
            bool store = mismatched[i] ||
                !ctx->backedge_snapshot[i].dirty;
            if (store && ctx->reg_alloc[i].guest_reg >= 0 &&
                ctx->reg_alloc[i].dirty) {
                emit_mov_m32_r32(e, RBP,
                    GUEST_REG_OFFSET(ctx->reg_alloc[i].guest_reg),
                    reg_alloc_hosts[i]);
            }
        }
        for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
            if (mismatched[i] && ctx->backedge_snapshot[i].guest_reg >= 0) {
                emit_mov_r32_m32(&ctx->emit, reg_alloc_hosts[i], RBP,
                    GUEST_REG_OFFSET(ctx->backedge_snapshot[i].guest_reg));
            }
        }

        // Jump directly to the host offset of the back-edge target
        int32_t rel = (int32_t)backedge_host_offset - (int32_t)(emit_offset(e) + 5);
        emit_jmp_rel32(e, rel);

        if (DBT_TRACE) {
            fprintf(stderr, "  [loop] In-block back-edge at 0x%08X -> 0x%08X (host offset %zu)\n",
                    branch_pc, taken_pc, backedge_host_offset);
        }

        return true;  // Block ends
    }

    // Normal mode: end block with both exits
    // Jump to taken path if condition true
    size_t jcc_patch = emit_offset(e) + 2;  // After 0F XX comes the rel32
    emit_jcc(e, 0);  // Placeholder

    // Fall-through path: exit with fall_pc (exit_idx = 0)
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
    }
    emit_exit_chained(ctx, fall_pc, ctx->exit_idx++);

    // Taken path
    size_t taken_offset = emit_offset(e);
    emit_patch_rel32(e, jcc_patch, taken_offset);
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) {
        ctx->block->exits[ctx->exit_idx].branch_pc = branch_pc;
    }
    emit_exit_chained(ctx, taken_pc, ctx->exit_idx++);

    return true;  // Block ends
}

static bool emit_trace_enabled = false;
static bool emit_trace_pc_has_filter = false;
static uint32_t emit_trace_pc = 0;

void dbt_set_emit_trace(bool enabled, bool has_pc_filter, uint32_t pc) {
    emit_trace_enabled = enabled;
    emit_trace_pc_has_filter = has_pc_filter;
    emit_trace_pc = pc;
}

// Return the length of the x86-64 instruction at code[offset], or 0 if unknown.
// Only needs to handle instructions the DBT emitter generates.
static int x64_insn_length(const uint8_t *code, size_t offset, size_t len) {
    size_t i = offset;
    if (i >= len) return 0;

    // SSE mandatory prefixes (0xF3, 0x66) come before REX
    uint8_t sse_prefix = 0;
    if (code[i] == 0xF3 || code[i] == 0x66) {
        sse_prefix = code[i];
        i++;
        if (i >= len) return 0;
    }

    // Consume REX prefix (0x40-0x4F)
    uint8_t rex = 0;
    if (code[i] >= 0x40 && code[i] <= 0x4F) {
        rex = code[i];
        i++;
        if (i >= len) return 0;
    }

    uint8_t op = code[i];

    // SSE instructions with F3 prefix: F3 [REX] 0F xx modrm
    if (sse_prefix == 0xF3 && op == 0x0F) {
        if (i + 2 >= len) return 0;
        uint8_t op2 = code[i + 1];
        // addss(58), subss(5C), mulss(59), divss(5E), sqrtss(51),
        // cvtsi2ss(2A), cvttss2si(2C) — all reg-reg = prefix+[REX]+0F+op+modrm
        if (op2 == 0x58 || op2 == 0x5C || op2 == 0x59 || op2 == 0x5E ||
            op2 == 0x51 || op2 == 0x2A || op2 == 0x2C) {
            return (int)(i - offset + 3); // 0F + op2 + modrm
        }
        return 0;
    }

    // SSE instructions with 66 prefix: 66 [REX] 0F xx modrm
    if (sse_prefix == 0x66 && op == 0x0F) {
        if (i + 2 >= len) return 0;
        uint8_t op2 = code[i + 1];
        // movd xmm,r32 (6E), movd r32,xmm (7E) — reg-reg
        if (op2 == 0x6E || op2 == 0x7E) {
            return (int)(i - offset + 3); // 0F + op2 + modrm
        }
        return 0;
    }

    // 1-byte instructions
    if (op == 0x90) return (int)(i - offset + 1); // NOP
    if (op == 0xC3) return (int)(i - offset + 1); // RET
    if (op == 0xCC) return (int)(i - offset + 1); // INT3
    if ((op & 0xF0) == 0x50) return (int)(i - offset + 1); // PUSH/POP r64
    if (op == 0x99) return (int)(i - offset + 1); // CDQ
    if (op == 0xF4) return (int)(i - offset + 1); // HLT

    // MOV r32/r64, imm32/imm64 (0xB8-0xBF)
    if ((op & 0xF8) == 0xB8) {
        if (rex & 0x08) return (int)(i - offset + 9); // REX.W: mov r64, imm64
        return (int)(i - offset + 5); // mov r32, imm32
    }

    // JMP/CALL rel32 (0xE8, 0xE9)
    if (op == 0xE8 || op == 0xE9) return (int)(i - offset + 5);

    // JMP/Jcc rel8 (0xEB, 0x70-0x7F)
    if (op == 0xEB) return (int)(i - offset + 2);
    if (op >= 0x70 && op <= 0x7F) return (int)(i - offset + 2);

    // 2-byte ALU reg,reg: ADD(01), OR(09), AND(21), SUB(29), XOR(31), CMP(39)
    // TEST(85), MOV(88,89,8B), LEA(8D)
    // These have a ModR/M byte; length depends on addressing mode
    if (op == 0x01 || op == 0x09 || op == 0x21 || op == 0x29 ||
        op == 0x31 || op == 0x39 || op == 0x85 || op == 0x87 ||
        op == 0x88 || op == 0x89 || op == 0x8B || op == 0x8D || op == 0xF7) {
        if (i + 1 >= len) return 0;
        uint8_t modrm = code[i + 1];
        uint8_t mod = modrm & 0xC0;
        uint8_t rm = modrm & 0x07;
        int base = (int)(i - offset + 2);
        if (mod == 0xC0) return base;                // reg,reg
        if (mod == 0x00 && rm == 0x05) return base + 4; // [rip+disp32] or [disp32]
        if (mod == 0x00) {
            if (rm == 0x04) return base + 1;         // SIB, no disp
            return base;                              // [reg]
        }
        if (mod == 0x40) {
            if (rm == 0x04) return base + 2;         // SIB + disp8
            return base + 1;                          // [reg+disp8]
        }
        if (mod == 0x80) {
            if (rm == 0x04) return base + 5;         // SIB + disp32
            return base + 4;                          // [reg+disp32]
        }
        return 0;
    }

    // ALU r/m32, imm32 (0x81 + ModR/M)
    if (op == 0x81) {
        if (i + 1 >= len) return 0;
        uint8_t modrm = code[i + 1];
        uint8_t mod = modrm & 0xC0;
        int base = (int)(i - offset + 2);
        if (mod == 0xC0) return base + 4;  // reg, imm32
        return 0; // memory forms not expected
    }

    // ALU r/m32, imm8 (0x83 + ModR/M)
    if (op == 0x83) {
        if (i + 1 >= len) return 0;
        uint8_t modrm = code[i + 1];
        uint8_t mod = modrm & 0xC0;
        int base = (int)(i - offset + 2);
        if (mod == 0xC0) return base + 1;  // reg, imm8
        if (modrm == 0x28) return base + 1; // sub [rax], imm8: emit_ftier_count
        return 0;
    }

    // C7 group: MOV r/m32, imm32
    if (op == 0xC7) {
        if (i + 1 >= len) return 0;
        uint8_t modrm = code[i + 1];
        uint8_t mod = modrm & 0xC0;
        uint8_t rm = modrm & 0x07;
        int base = (int)(i - offset + 2);
        if (mod == 0xC0) return base + 4;              // reg, imm32
        if (mod == 0x00) {
            if (rm == 0x04) return base + 5;           // SIB + imm32
            if (rm == 0x05) return base + 8;           // [rip+disp32] + imm32
            return base + 4;                            // [reg] + imm32
        }
        if (mod == 0x40) {
            if (rm == 0x04) return base + 6;           // SIB+disp8+imm32
            return base + 5;                            // [reg+disp8]+imm32
        }
        if (mod == 0x80) {
            if (rm == 0x04) return base + 9;           // SIB+disp32+imm32
            return base + 8;                            // [reg+disp32]+imm32
        }
        return 0;
    }

    // FF group: INC/DEC/CALL/JMP indirect
    if (op == 0xFF) {
        if (i + 1 >= len) return 0;
        uint8_t modrm = code[i + 1];
        uint8_t mod = modrm & 0xC0;
        int base = (int)(i - offset + 2);
        if (mod == 0xC0) return base;
        return 0;
    }

    // 0F prefix: two-byte opcodes
    if (op == 0x0F) {
        if (i + 1 >= len) return 0;
        uint8_t op2 = code[i + 1];
        // ucomiss xmm, xmm (0x0F 0x2E + ModR/M)
        if (op2 == 0x2E) return (int)(i - offset + 3);
        // Jcc rel32 (0x0F 0x80-0x8F)
        if (op2 >= 0x80 && op2 <= 0x8F) return (int)(i - offset + 6);
        // SETcc (0x0F 0x90-0x9F + ModR/M)
        if (op2 >= 0x90 && op2 <= 0x9F) return (int)(i - offset + 3);
        // MOVZX (0x0F 0xB6/0xB7) / MOVSX (0x0F 0xBE/0xBF) + ModR/M
        if (op2 == 0xB6 || op2 == 0xB7 || op2 == 0xBE || op2 == 0xBF) {
            if (i + 2 >= len) return 0;
            uint8_t modrm = code[i + 2];
            uint8_t mod = modrm & 0xC0;
            uint8_t rm = modrm & 0x07;
            int base = (int)(i - offset + 3);
            if (mod == 0xC0) return base;
            if (mod == 0x80) {
                if (rm == 0x04) return base + 5;
                return base + 4;
            }
            if (mod == 0x40) {
                if (rm == 0x04) return base + 2;
                return base + 1;
            }
            if (mod == 0x00) {
                if (rm == 0x04) return base + 1;
                if (rm == 0x05) return base + 4;
                return base;
            }
            return 0;
        }
        // IMUL r32, r/m32 (0x0F 0xAF + ModR/M), and CMOVcc r32, r32
        // (0x0F 0x40-0x4F), which the select fusion and the float-to-int
        // fix-ups emit: unknown, it stopped every scan of a block there,
        // and x64_block_has_call could miss a later call.
        if (op2 == 0xAF || (op2 >= 0x40 && op2 <= 0x4F)) {
            if (i + 2 >= len) return 0;
            uint8_t modrm = code[i + 2];
            uint8_t mod = modrm & 0xC0;
            int base = (int)(i - offset + 3);
            if (mod == 0xC0) return base;
            return 0;
        }
        return 0;
    }

    // IDIV / DIV / MUL / IMUL (F7 /reg) - handled above with 0xF7
    // SHIFT (D3) - shift by CL
    if (op == 0xD3) {
        if (i + 1 >= len) return 0;
        uint8_t modrm = code[i + 1];
        uint8_t mod = modrm & 0xC0;
        if (mod == 0xC0) return (int)(i - offset + 2);
        return 0;
    }

    // SHIFT by imm8 (C1)
    if (op == 0xC1) {
        if (i + 1 >= len) return 0;
        uint8_t modrm = code[i + 1];
        uint8_t mod = modrm & 0xC0;
        if (mod == 0xC0) return (int)(i - offset + 3); // reg, imm8
        return 0;
    }

    return 0; // Unknown
}

typedef enum {
    PEEPHOLE_CALL_GUARD_NONE = 0,
    PEEPHOLE_CALL_GUARD_JCC = 1,
    PEEPHOLE_CALL_GUARD_ALL = 2
} peephole_call_guard_mode_t;

static peephole_call_guard_mode_t dbt_peephole_call_guard_mode(void) {
    return PEEPHOLE_CALL_GUARD_NONE;
}

static bool dbt_peephole_allow_immimm_on_call(void) {
    return false;
}

static bool dbt_peephole_immimm_enabled(void) {
    return true;
}

static bool x64_block_has_call(const uint8_t *code, size_t len) {
    size_t pos = 0;
    while (pos < len) {
        int ilen = x64_insn_length(code, pos, len);
        if (ilen <= 0) break;
        uint8_t op = code[pos];
        if (op == 0xE8) return true;  // call rel32
        if (op == 0xFF && pos + 1 < len) {
            uint8_t modrm = code[pos + 1];
            uint8_t reg = (modrm >> 3) & 0x07;
            if (reg == 2) return true;  // call r/m64
        }
        pos += (size_t)ilen;
    }
    return false;
}

static void dbt_trace_peephole_hit(uint32_t guest_pc, const char *pattern, size_t off) {
    (void)guest_pc;
    (void)pattern;
    (void)off;
}

static void dbt_trace_peephole_call_hit(uint32_t guest_pc, const char *pattern, size_t off) {
    (void)guest_pc;
    (void)pattern;
    (void)off;
}

static size_t peephole_optimize_x64(uint8_t *code, size_t len, uint32_t guest_pc) {
    peephole_call_guard_mode_t guard_mode = dbt_peephole_call_guard_mode();
    bool has_call = (guard_mode != PEEPHOLE_CALL_GUARD_NONE) &&
                    x64_block_has_call(code, len);
    if (has_call) {
    }
    if (has_call && guard_mode == PEEPHOLE_CALL_GUARD_ALL) {
        dbt_trace_peephole_hit(guest_pc, "guard_skip_calls", 0);
        return 0;
    }
    size_t hits = 0;
    size_t i = 0;
    while (i + 6 < len) {
        size_t i0 = i;

        // Pattern JCC: Jcc +5 ; JMP rel32  ->  inverted-Jcc (combined target)
        // The emitter produces "ja +5; jmp target" for bounds checks.
        // We fold into a single "jbe target" saving 5 bytes.
        // Matches: 0F 8x [rel32=05000000] E9 [rel32]
        if (dbt_peephole_jcc_fold_enabled() &&
            !(has_call && guard_mode == PEEPHOLE_CALL_GUARD_JCC) &&
            i0 + 11 <= len &&
            code[i0] == 0x0F &&
            (code[i0 + 1] & 0xF0) == 0x80 &&        // Jcc near (0F 80..8F)
            code[i0 + 2] == 0x05 &&                   // rel32 = 5
            code[i0 + 3] == 0x00 &&
            code[i0 + 4] == 0x00 &&
            code[i0 + 5] == 0x00 &&
            code[i0 + 6] == 0xE9) {                   // JMP rel32
            // Invert condition: flip low bit of cc byte
            uint8_t cc = code[i0 + 1];
            uint8_t inv_cc = cc ^ 0x01;
            // The JMP target is relative to end of JMP (i0+11).
            // New Jcc target must be relative to end of new Jcc (i0+6, since 5 bytes of JMP gone).
            // Original JMP displacement is at i0+7..i0+10.
            int32_t jmp_disp = (int32_t)((uint32_t)code[i0 + 7] |
                                         ((uint32_t)code[i0 + 8] << 8) |
                                         ((uint32_t)code[i0 + 9] << 16) |
                                         ((uint32_t)code[i0 + 10] << 24));
            // New displacement: original target was at i0+11+jmp_disp.
            // New instruction ends at i0+6, so new_disp = (i0+11+jmp_disp) - (i0+6) = jmp_disp + 5.
            int32_t new_disp = jmp_disp + 5;
            code[i0 + 0] = 0x0F;
            code[i0 + 1] = inv_cc;
            code[i0 + 2] = (uint8_t)(new_disp & 0xFF);
            code[i0 + 3] = (uint8_t)((new_disp >> 8) & 0xFF);
            code[i0 + 4] = (uint8_t)((new_disp >> 16) & 0xFF);
            code[i0 + 5] = (uint8_t)((new_disp >> 24) & 0xFF);
            // NOP out the former JMP
            for (size_t k = i0 + 6; k < i0 + 11; k++) {
                code[k] = 0x90;
            }
            dbt_trace_peephole_hit(guest_pc, "jcc_fold", i0);
            if (has_call) {
                dbt_trace_peephole_call_hit(guest_pc, "jcc_fold", i0);
            }
            hits++;
            i = i0 + 11;
            continue;
        } else if (has_call &&
                   guard_mode == PEEPHOLE_CALL_GUARD_JCC &&
                   i0 + 11 <= len &&
                   code[i0] == 0x0F &&
                   (code[i0 + 1] & 0xF0) == 0x80 &&
                   code[i0 + 2] == 0x05 &&
                   code[i0 + 3] == 0x00 &&
                   code[i0 + 4] == 0x00 &&
                   code[i0 + 5] == 0x00 &&
                   code[i0 + 6] == 0xE9) {
            dbt_trace_peephole_hit(guest_pc, "guard_skip_jcc_on_call", i0);
        }

        // Pattern DSTORE: mov [rbp+disp8], imm32 ; mov [rbp+disp8], imm32 (same disp)
        // Dead first store — second write overwrites the same address.
        // Form: C7 45 disp8 imm32 (7 bytes)  C7 45 disp8 imm32 (7 bytes)
        if (i0 + 14 <= len &&
            code[i0] == 0xC7 && code[i0 + 1] == 0x45 &&
            code[i0 + 7] == 0xC7 && code[i0 + 8] == 0x45 &&
            code[i0 + 2] == code[i0 + 9]) {  // same disp8
            // NOP out first store
            for (size_t k = i0; k < i0 + 7; k++) {
                code[k] = 0x90;
            }
            dbt_trace_peephole_hit(guest_pc, "dstore8", i0);
            if (has_call) {
                dbt_trace_peephole_call_hit(guest_pc, "dstore8", i0);
            }
            hits++;
            i = i0 + 7;
            continue;
        }

        // Pattern DSTORE32: mov [rbp+disp32], imm32 ; mov [rbp+disp32], imm32 (same disp)
        // Form: C7 85 disp32 imm32 (10 bytes)  C7 85 disp32 imm32 (10 bytes)
        if (i0 + 20 <= len &&
            code[i0] == 0xC7 && code[i0 + 1] == 0x85 &&
            code[i0 + 10] == 0xC7 && code[i0 + 11] == 0x85 &&
            code[i0 + 2] == code[i0 + 12] &&  // same disp32 (byte 0)
            code[i0 + 3] == code[i0 + 13] &&
            code[i0 + 4] == code[i0 + 14] &&
            code[i0 + 5] == code[i0 + 15]) {
            // NOP out first store
            for (size_t k = i0; k < i0 + 10; k++) {
                code[k] = 0x90;
            }
            dbt_trace_peephole_hit(guest_pc, "dstore32", i0);
            if (has_call) {
                dbt_trace_peephole_call_hit(guest_pc, "dstore32", i0);
            }
            hits++;
            i = i0 + 10;
            continue;
        }

        // Pattern MOV_CMP disabled: the local deadness heuristic is unsound
        // across later path-specific uses of the moved register.

        // Pattern 0: xor r32, r32 ; cmp r32, r32 -> xor r32, r32 ; test other, other
        // Keeps the zeroed register intact but removes dependency on it.
        if (i0 + 3 < len && code[i0] == 0x31) {
            uint8_t modrm_xor = code[i0 + 1];
            uint8_t mod_xor = modrm_xor & 0xC0;
            uint8_t reg_xor = (modrm_xor >> 3) & 0x07;
            uint8_t rm_xor = modrm_xor & 0x07;
            if (mod_xor == 0xC0 && reg_xor == rm_xor) {
                if (code[i0 + 2] == 0x39) {
                    uint8_t modrm_cmp = code[i0 + 3];
                    uint8_t mod_cmp = modrm_cmp & 0xC0;
                    uint8_t reg_cmp = (modrm_cmp >> 3) & 0x07;
                    uint8_t rm_cmp = modrm_cmp & 0x07;
                    if (mod_cmp == 0xC0 && reg_cmp == reg_xor) {
                        code[i0 + 2] = 0x85; // test r/m32, r32
                        code[i0 + 3] = (uint8_t)(0xC0 | (rm_cmp << 3) | rm_cmp);
                        dbt_trace_peephole_hit(guest_pc, "xor_cmp_to_test", i0);
                        if (has_call) {
                            dbt_trace_peephole_call_hit(guest_pc, "xor_cmp_to_test", i0);
                        }
                        hits++;
                        i = i0 + 4;
                        continue;
                    }
                }
            }
        }

        // Pattern 0b: mov r32, imm32 ; mov [rbp+disp32], r32 ; mov r32, imm32
        // Replace first two with mov [rbp+disp32], imm32 (safe because r32 is overwritten).
        if (i0 + 15 < len) {
            uint8_t op0 = code[i0];
            if ((op0 & 0xF8) == 0xB8) {
                uint8_t rd = op0 & 0x07;
                uint32_t imm0 = (uint32_t)code[i0 + 1] |
                                ((uint32_t)code[i0 + 2] << 8) |
                                ((uint32_t)code[i0 + 3] << 16) |
                                ((uint32_t)code[i0 + 4] << 24);
                size_t p1 = i0 + 5;
                if (code[p1] == 0x89) {
                    uint8_t modrm1 = code[p1 + 1];
                    uint8_t mod1 = modrm1 & 0xC0;
                    uint8_t rm1 = modrm1 & 0x07;
                    uint8_t reg1 = (modrm1 >> 3) & 0x07;
                    if (mod1 == 0x80 && rm1 == 0x05 && reg1 == rd) {
                        uint32_t disp = (uint32_t)code[p1 + 2] |
                                        ((uint32_t)code[p1 + 3] << 8) |
                                        ((uint32_t)code[p1 + 4] << 16) |
                                        ((uint32_t)code[p1 + 5] << 24);
                        size_t p2 = p1 + 6;
                        if (code[p2] == (uint8_t)(0xB8 | rd)) {
                            // Emit: C7 85 disp32 imm32 + pad
                            code[i0] = 0xC7;
                            code[i0 + 1] = 0x85;
                            code[i0 + 2] = (uint8_t)(disp & 0xFF);
                            code[i0 + 3] = (uint8_t)((disp >> 8) & 0xFF);
                            code[i0 + 4] = (uint8_t)((disp >> 16) & 0xFF);
                            code[i0 + 5] = (uint8_t)((disp >> 24) & 0xFF);
                            code[i0 + 6] = (uint8_t)(imm0 & 0xFF);
                            code[i0 + 7] = (uint8_t)((imm0 >> 8) & 0xFF);
                            code[i0 + 8] = (uint8_t)((imm0 >> 16) & 0xFF);
                            code[i0 + 9] = (uint8_t)((imm0 >> 24) & 0xFF);
                            code[i0 + 10] = 0x90;
                            dbt_trace_peephole_hit(guest_pc, "imm_store_imm", i0);
                            if (has_call) {
                                dbt_trace_peephole_call_hit(guest_pc, "imm_store_imm", i0);
                            }
                            hits++;
                            i = i0 + 11;
                            continue;
                        }
                    }
                }
            }
        }

        // Pattern 0c: mov r32, 0 ; mov [rbp+disp32], r32 ; mov r32, 0 ; mov [rbp+disp32], r32
        // Remove the second mov r32, 0 (reg is still zero).
        if (i0 + 21 < len) {
            uint8_t op0 = code[i0];
            if ((op0 & 0xF8) == 0xB8) {
                uint8_t rd = op0 & 0x07;
                uint32_t imm0 = (uint32_t)code[i0 + 1] |
                                ((uint32_t)code[i0 + 2] << 8) |
                                ((uint32_t)code[i0 + 3] << 16) |
                                ((uint32_t)code[i0 + 4] << 24);
                size_t p1 = i0 + 5;
                if (imm0 == 0 && code[p1] == 0x89) {
                    uint8_t modrm1 = code[p1 + 1];
                    uint8_t mod1 = modrm1 & 0xC0;
                    uint8_t rm1 = modrm1 & 0x07;
                    uint8_t reg1 = (modrm1 >> 3) & 0x07;
                    if (mod1 == 0x80 && rm1 == 0x05 && reg1 == rd) {
                        size_t p2 = p1 + 6;
                        if (code[p2] == (uint8_t)(0xB8 | rd)) {
                            uint32_t imm1 = (uint32_t)code[p2 + 1] |
                                            ((uint32_t)code[p2 + 2] << 8) |
                                            ((uint32_t)code[p2 + 3] << 16) |
                                            ((uint32_t)code[p2 + 4] << 24);
                            if (imm1 == 0 && code[p2 + 5] == 0x89) {
                                uint8_t modrm2 = code[p2 + 6];
                                uint8_t mod2 = modrm2 & 0xC0;
                                uint8_t rm2 = modrm2 & 0x07;
                                uint8_t reg2 = (modrm2 >> 3) & 0x07;
                                if (mod2 == 0x80 && rm2 == 0x05 && reg2 == rd) {
                                    for (size_t k = p2; k < p2 + 5; k++) {
                                        code[k] = 0x90;
                                    }
                                    dbt_trace_peephole_hit(guest_pc, "zero_store_zero", i0);
                                    if (has_call) {
                                        dbt_trace_peephole_call_hit(guest_pc, "zero_store_zero", i0);
                                    }
                                    hits++;
                                    i = p2 + 5;
                                    continue;
                                }
                            }
                        }
                    }
                }
            }
        }

        // Pattern A: mov r32, [rbp+disp32] ; mov [rbp+disp32], r32 (same reg/disp)
        // Pattern B: mov [rbp+disp32], r32 ; mov r32, [rbp+disp32] (same reg/disp)
        // Pattern C: mov r32, imm32 ; mov r32, imm32 (same reg) -> kill first

        // Try Pattern C first (imm32 to same reg)
        size_t p = i;
        uint8_t rex_a = 0;
        if (code[p] >= 0x40 && code[p] <= 0x4F) {
            rex_a = code[p++];
        }
        if (p < len && (code[p] & 0xF8) == 0xB8) {
            uint8_t rd0 = (code[p] & 0x07) | ((rex_a & 0x01) ? 0x08 : 0x00);
            size_t imm0 = p + 1;
            size_t imm0_size = (rex_a & 0x08) ? 8 : 4;
            size_t end0 = imm0 + imm0_size;
            if (end0 <= len) {
                size_t q = end0;
                uint8_t rex_b = 0;
                if (q < len && code[q] >= 0x40 && code[q] <= 0x4F) {
                    rex_b = code[q++];
                }
                if (q < len && (code[q] & 0xF8) == 0xB8) {
                    uint8_t rd1 = (code[q] & 0x07) | ((rex_b & 0x01) ? 0x08 : 0x00);
                    size_t imm1 = q + 1;
                    size_t imm1_size = (rex_b & 0x08) ? 8 : 4;
                    size_t end1 = imm1 + imm1_size;
                    if (end1 <= len && rd0 == rd1) {
                        if (!dbt_peephole_immimm_enabled()) {
                            dbt_trace_peephole_hit(guest_pc, "guard_skip_imm_imm_global", i0);
                            i = end0;
                            continue;
                        }
                        if (has_call &&
                            guard_mode == PEEPHOLE_CALL_GUARD_JCC &&
                            !dbt_peephole_allow_immimm_on_call()) {
                            dbt_trace_peephole_hit(guest_pc, "guard_skip_imm_imm_on_call", i0);
                        } else {
                            for (size_t k = i0; k < end0; k++) {
                                code[k] = 0x90;
                            }
                            dbt_trace_peephole_hit(guest_pc, "imm_imm_same_reg", i0);
                            if (has_call) {
                                dbt_trace_peephole_call_hit(guest_pc, "imm_imm_same_reg", i0);
                            }
                            hits++;
                            i = end0;
                            continue;
                        }
                    }
                }
                // No Pattern C match — skip past this mov r32, imm32 instruction
                // to avoid landing inside the immediate on the next iteration.
                i = end0;
                continue;
            }
        }

        // Try Pattern A/B
        size_t a = i0;
        uint8_t rex0 = 0;
        if (code[a] >= 0x40 && code[a] <= 0x4F) {
            rex0 = code[a++];
        }
        if (a >= len) goto skip_insn;
        uint8_t op0 = code[a++];
        if (a >= len) goto skip_insn;
        uint8_t modrm0 = code[a++];
        uint8_t mod0 = modrm0 & 0xC0;
        uint8_t rm0 = modrm0 & 0x07;
        uint8_t reg0 = ((modrm0 >> 3) & 0x07) | ((rex0 & 0x4) ? 0x08 : 0x00);
        if (mod0 != 0x80 || rm0 != 0x05 || (rex0 & 0x01)) goto skip_insn;
        if (a + 4 > len) goto skip_insn;
        uint32_t disp0 = (uint32_t)code[a] |
                         ((uint32_t)code[a + 1] << 8) |
                         ((uint32_t)code[a + 2] << 16) |
                         ((uint32_t)code[a + 3] << 24);
        a += 4;
        size_t end0 = a;

        size_t b = a;
        uint8_t rex1 = 0;
        if (b < len && code[b] >= 0x40 && code[b] <= 0x4F) {
            rex1 = code[b++];
        }
        if (b >= len) goto skip_insn;
        uint8_t op1 = code[b++];
        if (b >= len) goto skip_insn;
        uint8_t modrm1 = code[b++];
        uint8_t mod1 = modrm1 & 0xC0;
        uint8_t rm1 = modrm1 & 0x07;
        uint8_t reg1 = ((modrm1 >> 3) & 0x07) | ((rex1 & 0x4) ? 0x08 : 0x00);
        if (mod1 != 0x80 || rm1 != 0x05 || (rex1 & 0x01)) goto skip_insn;
        if (b + 4 > len) goto skip_insn;
        uint32_t disp1 = (uint32_t)code[b] |
                         ((uint32_t)code[b + 1] << 8) |
                         ((uint32_t)code[b + 2] << 16) |
                         ((uint32_t)code[b + 3] << 24);
        b += 4;
        size_t end1 = b;

        if (disp0 == disp1 && reg0 == reg1) {
            if (op0 == 0x8B && op1 == 0x89) {
                // Load then store back to same slot: remove store.
                for (size_t k = end0; k < end1; k++) {
                    code[k] = 0x90;
                }
                dbt_trace_peephole_hit(guest_pc, "mov_load_store_pair", i0);
                if (has_call) {
                    dbt_trace_peephole_call_hit(guest_pc, "mov_load_store_pair", i0);
                }
                hits++;
                i = end1;
                continue;
            }
            if (op0 == 0x89 && op1 == 0x8B) {
                // Store then reload into same reg: remove load.
                for (size_t k = end0; k < end1; k++) {
                    code[k] = 0x90;
                }
                dbt_trace_peephole_hit(guest_pc, "mov_store_load_pair", i0);
                if (has_call) {
                    dbt_trace_peephole_call_hit(guest_pc, "mov_store_load_pair", i0);
                }
                hits++;
                i = end1;
                continue;
            }
        }

skip_insn:;
        int skip = x64_insn_length(code, i0, len);
        if (skip <= 0) break;  // Unknown instruction, stop scanning
        i = i0 + skip;
    }
    return hits;
}

// NOP compaction: remove 0x90 NOPs left by peephole optimizer and adjust jumps
static size_t nop_compact_x64(uint8_t *code, size_t len,
                               translated_block_t *block)
{
    // Skip oversized blocks to limit memory usage (~3 bytes per position)
    if (len > 16384) return len;

    /* Static buffers (single-threaded DBT) — avoid VLAs so the self-hosted
     * s12cc front-end can compile this file. */
    static bool is_nop[16384];
    static uint8_t original[16384];
    static uint16_t shift[16385];

    // Phase 1: Classify bytes — find standalone 1-byte NOPs
    memset(is_nop, 0, len * sizeof(bool));
    size_t pos = 0;
    while (pos < len) {
        int ilen = x64_insn_length(code, pos, len);
        if (ilen <= 0) break;
        if (ilen == 1 && code[pos] == 0x90)
            is_nop[pos] = true;
        pos += ilen;
    }
    size_t scanned_end = pos;

    // If we couldn't scan the entire block, skip compaction — we can't
    // safely adjust branches in the unscanned tail.
    if (scanned_end < len)
        return len;

    // Count NOPs; bail if nothing to compact
    size_t nop_count = 0;
    for (size_t i = 0; i < scanned_end; i++)
        if (is_nop[i]) nop_count++;
    if (nop_count == 0) return len;

    // Keep a copy so we can safely abort compaction if post-checks fail.
    memcpy(original, code, len);

    // Phase 2: Build cumulative shift map
    uint16_t cum = 0;
    for (size_t i = 0; i <= len; i++) {
        shift[i] = cum;
        if (i < len && is_nop[i]) cum++;
    }

    // Phase 3: Adjust relative displacements before compacting
    pos = 0;
    while (pos < scanned_end) {
        int ilen = x64_insn_length(code, pos, len);
        if (ilen <= 0) break;
        if (is_nop[pos]) { pos += ilen; continue; }

        uint8_t op = code[pos];
        size_t disp_off = 0;  // offset of displacement within instruction
        size_t insn_len = 0;
        int disp_size = 0;    // 1 for rel8, 4 for rel32

        // Jcc near: 0F 8x rel32 (6 bytes)
        if (pos + 1 < scanned_end && op == 0x0F && (code[pos + 1] & 0xF0) == 0x80) {
            disp_off = 2; insn_len = 6; disp_size = 4;
        }
        // JMP near: E9 rel32 (5 bytes)
        else if (op == 0xE9) {
            disp_off = 1; insn_len = 5; disp_size = 4;
        }
        // CALL near: E8 rel32 (5 bytes)
        else if (op == 0xE8) {
            disp_off = 1; insn_len = 5; disp_size = 4;
        }
        // Jcc short: 7x rel8 (2 bytes)
        else if ((op & 0xF0) == 0x70) {
            disp_off = 1; insn_len = 2; disp_size = 1;
        }
        // JMP short: EB rel8 (2 bytes)
        else if (op == 0xEB) {
            disp_off = 1; insn_len = 2; disp_size = 1;
        }

        if (disp_size > 0 && pos + insn_len <= scanned_end) {
            int32_t old_disp;
            if (disp_size == 4) {
                old_disp = (int32_t)((uint32_t)code[pos + disp_off] |
                           ((uint32_t)code[pos + disp_off + 1] << 8) |
                           ((uint32_t)code[pos + disp_off + 2] << 16) |
                           ((uint32_t)code[pos + disp_off + 3] << 24));
            } else {
                old_disp = (int8_t)code[pos + disp_off];
            }

            int64_t old_target_abs =
                (int64_t)(intptr_t)code + (int64_t)pos + (int64_t)insn_len + (int64_t)old_disp;
            int32_t new_disp;

            int64_t block_base = (int64_t)(intptr_t)code;
            int64_t block_end = block_base + (int64_t)scanned_end;
            if (old_target_abs >= block_base && old_target_abs <= block_end) {
                // Intra-block: both source and target shift
                size_t old_target = (size_t)(old_target_abs - block_base);
                new_disp = old_disp + (int32_t)shift[pos] - (int32_t)shift[old_target];
            } else {
                // Extra-block: only source shifts
                new_disp = old_disp + (int32_t)shift[pos];
            }
            if (disp_size == 1) {
                // Check rel8 overflow
                if (new_disp < -128 || new_disp > 127) {
                    // Restore code we may have partially modified above.
                    memcpy(code, original, len);
                    return len;
                }
                code[pos + disp_off] = (uint8_t)(int8_t)new_disp;
            } else {
                code[pos + disp_off + 0] = (uint8_t)(new_disp & 0xFF);
                code[pos + disp_off + 1] = (uint8_t)((new_disp >> 8) & 0xFF);
                code[pos + disp_off + 2] = (uint8_t)((new_disp >> 16) & 0xFF);
                code[pos + disp_off + 3] = (uint8_t)((new_disp >> 24) & 0xFF);
            }
        }

        pos += ilen;
    }

    // Phase 4: Compact — remove NOP bytes
    size_t new_len = 0;
    for (size_t j = 0; j < scanned_end; j++) {
        if (!is_nop[j])
            code[new_len++] = code[j];
    }
    // Copy any unscanned tail verbatim
    for (size_t j = scanned_end; j < len; j++) {
        code[new_len++] = code[j];
    }

    // Phase 5: Adjust patch_site pointers in block exits.
    // Save the originals first — Phase 7 may revert the code below if the
    // compacted layout is invalid, and we need to roll the patch_sites
    // back too or chain patching will later write into the wrong byte
    // of the (restored) original code.  MAX_BLOCK_EXITS is small (8 on
    // x86-64) so the stack save is cheap.
    uint8_t *saved_patch_sites[MAX_BLOCK_EXITS];
    for (uint8_t i = 0; i < block->exit_count && i < MAX_BLOCK_EXITS; i++) {
        saved_patch_sites[i] = block->exits[i].patch_site;
    }
    for (uint8_t i = 0; i < block->exit_count; i++) {
        size_t old_off = (size_t)(block->exits[i].patch_site - code);
        if (old_off < scanned_end) {
            block->exits[i].patch_site = code + (old_off - shift[old_off]);
        }
    }

    // Phase 6: Fill freed tail with INT3 for debugging
    memset(code + new_len, 0xCC, len - new_len);

    // Phase 7: Validate that in-block branch/call targets still land on
    // instruction boundaries after compaction. If not, revert compaction.
    /* Static buffer (single-threaded DBT) — avoid VLA. */
    static bool is_start[16385];
    memset(is_start, 0, (new_len + 1) * sizeof(bool));
    is_start[0] = true;
    pos = 0;
    while (pos < new_len) {
        int ilen = x64_insn_length(code, pos, new_len);
        if (ilen <= 0) {
            memcpy(code, original, len);
            for (uint8_t i = 0; i < block->exit_count && i < MAX_BLOCK_EXITS; i++)
                block->exits[i].patch_site = saved_patch_sites[i];
            return len;
        }
        pos += ilen;
        if (pos <= new_len) is_start[pos] = true;
    }

    pos = 0;
    while (pos < new_len) {
        int ilen = x64_insn_length(code, pos, new_len);
        if (ilen <= 0) {
            memcpy(code, original, len);
            for (uint8_t i = 0; i < block->exit_count && i < MAX_BLOCK_EXITS; i++)
                block->exits[i].patch_site = saved_patch_sites[i];
            return len;
        }

        uint8_t op = code[pos];
        size_t disp_off = 0;
        size_t insn_len = 0;
        int disp_size = 0;
        if (pos + 1 < new_len && op == 0x0F && (code[pos + 1] & 0xF0) == 0x80) {
            disp_off = 2; insn_len = 6; disp_size = 4;
        } else if (op == 0xE9 || op == 0xE8) {
            disp_off = 1; insn_len = 5; disp_size = 4;
        } else if ((op & 0xF0) == 0x70 || op == 0xEB) {
            disp_off = 1; insn_len = 2; disp_size = 1;
        }

        if (disp_size > 0 && pos + insn_len <= new_len) {
            int32_t disp;
            if (disp_size == 4) {
                disp = (int32_t)((uint32_t)code[pos + disp_off] |
                                 ((uint32_t)code[pos + disp_off + 1] << 8) |
                                 ((uint32_t)code[pos + disp_off + 2] << 16) |
                                 ((uint32_t)code[pos + disp_off + 3] << 24));
            } else {
                disp = (int8_t)code[pos + disp_off];
            }
            int64_t target = (int64_t)pos + (int64_t)insn_len + (int64_t)disp;
            if (target >= 0 && (size_t)target <= new_len) {
                if (!is_start[(size_t)target]) {
                    memcpy(code, original, len);
                    for (uint8_t i = 0; i < block->exit_count && i < MAX_BLOCK_EXITS; i++)
                        block->exits[i].patch_site = saved_patch_sites[i];
                    return len;
                }
            }
        }

        pos += ilen;
    }

    return new_len;
}

// Branch functions now return true if block ends, false if superblock continues
bool translate_beq(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, emit_je_rel32, emit_jne_rel32, 0x05);
}

bool translate_bne(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, emit_jne_rel32, emit_je_rel32, 0x04);
}

bool translate_blt(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, emit_jl_rel32, emit_jge_rel32, 0x0D);
}

bool translate_bge(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, emit_jge_rel32, emit_jl_rel32, 0x0C);
}

bool translate_bltu(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, emit_jb_rel32, emit_jae_rel32, 0x03);
}

bool translate_bgeu(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm) {
    return translate_branch_common(ctx, rs1, rs2, imm, emit_jae_rel32, emit_jb_rel32, 0x02);
}

// ============================================================================
// Special instructions
// ============================================================================

void translate_nop(translate_ctx_t *ctx) {
    // Nothing to do
    (void)ctx;
}

void translate_halt(translate_ctx_t *ctx) {
    emit_exit(ctx, EXIT_HALT, ctx->guest_pc + 4);
}

void translate_debug(translate_ctx_t *ctx, uint8_t rs1) {
    emit_ctx_t *e = &ctx->emit;

    // Load character to output
    emit_load_guest_reg(ctx, RAX, rs1);
    emit_mov_m32_r32(e, RBP, CPU_EXIT_INFO_OFFSET, RAX);

    emit_exit(ctx, EXIT_DEBUG, ctx->guest_pc + 4);
}

void translate_yield(translate_ctx_t *ctx) {
    emit_exit(ctx, EXIT_YIELD, ctx->guest_pc + 4);
}

// ============================================================================
// Floating-point helper (called from JIT code)
// ============================================================================

static inline void load_f64_pair(uint32_t *regs, uint8_t reg, double *out) {
    if (reg >= 31 || (reg & 1)) {
        fprintf(stderr, "f64 register fault: r%d is invalid (must be even, < 31)\n", reg);
        *out = 0.0;
        return;
    }
    uint64_t bits = ((uint64_t)regs[reg + 1] << 32) | regs[reg];
    memcpy(out, &bits, 8);
}

static inline void store_f64_pair(uint32_t *regs, uint8_t reg, double val) {
    if (reg >= 31 || (reg & 1)) {
        fprintf(stderr, "f64 register fault: r%d is invalid (must be even, < 31)\n", reg);
        return;
    }
    uint64_t bits;
    memcpy(&bits, &val, 8);
    regs[reg] = (uint32_t)bits;
    regs[reg + 1] = (uint32_t)(bits >> 32);
}

static inline bool load_u64_pair(uint32_t *regs, uint8_t reg, uint64_t *out) {
    if (reg >= 31 || (reg & 1)) {
        fprintf(stderr, "f64 register fault: r%d is invalid (must be even, < 31)\n", reg);
        *out = 0;
        return false;
    }
    *out = ((uint64_t)regs[reg + 1] << 32) | regs[reg];
    return true;
}

static inline bool store_u64_pair(uint32_t *regs, uint8_t reg, uint64_t val) {
    if (reg >= 31 || (reg & 1)) {
        fprintf(stderr, "f64 register fault: r%d is invalid (must be even, < 31)\n", reg);
        return false;
    }
    regs[reg] = (uint32_t)val;
    regs[reg + 1] = (uint32_t)(val >> 32);
    return true;
}

// This function is called from JIT code via emit_call_r64.
// RDI = cpu state pointer, ESI = opcode, EDX = rd, ECX = rs1, R8D = rs2
void dbt_fp_helper(dbt_cpu_state_t *cpu, uint32_t opcode,
                   uint32_t rd, uint32_t rs1, uint32_t rs2) {
    uint32_t *r = cpu->regs;

    switch (opcode) {
    // f32 arithmetic
    case OP_FADD_S: case OP_FSUB_S: case OP_FMUL_S: case OP_FDIV_S: {
        float a, b, res;
        memcpy(&a, &r[rs1], 4);
        memcpy(&b, &r[rs2], 4);
        switch (opcode) {
            case OP_FADD_S: res = a + b; break;
            case OP_FSUB_S: res = a - b; break;
            case OP_FMUL_S: res = a * b; break;
            default:        res = a / b; break;
        }
        memcpy(&r[rd], &res, 4);
        break;
    }
    case OP_FSQRT_S: {
        float a, res; memcpy(&a, &r[rs1], 4);
        res = sqrtf(a);
        memcpy(&r[rd], &res, 4);
        break;
    }
    case OP_FEQ_S: { float a, b; memcpy(&a, &r[rs1], 4); memcpy(&b, &r[rs2], 4); r[rd] = (a == b) ? 1 : 0; break; }
    case OP_FLT_S: { float a, b; memcpy(&a, &r[rs1], 4); memcpy(&b, &r[rs2], 4); r[rd] = (a < b) ? 1 : 0; break; }
    case OP_FLE_S: { float a, b; memcpy(&a, &r[rs1], 4); memcpy(&b, &r[rs2], 4); r[rd] = (a <= b) ? 1 : 0; break; }
    case OP_FCVT_W_S: { float a; memcpy(&a, &r[rs1], 4); r[rd] = (uint32_t)s32_fcvt_w(a); break; }
    case OP_FCVT_WU_S: { float a; memcpy(&a, &r[rs1], 4); r[rd] = s32_fcvt_wu(a); break; }
    case OP_FCVT_S_W: { float res = (float)(int32_t)r[rs1]; memcpy(&r[rd], &res, 4); break; }
    case OP_FCVT_S_WU: { float res = (float)r[rs1]; memcpy(&r[rd], &res, 4); break; }
    case OP_FNEG_S: r[rd] = r[rs1] ^ 0x80000000u; break;
    case OP_FABS_S: r[rd] = r[rs1] & 0x7FFFFFFFu; break;

    // f64 arithmetic
    case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D: {
        double a, b, res;
        load_f64_pair(r, rs1, &a); load_f64_pair(r, rs2, &b);
        switch (opcode) {
            case OP_FADD_D: res = a + b; break;
            case OP_FSUB_D: res = a - b; break;
            case OP_FMUL_D: res = a * b; break;
            default:        res = a / b; break;
        }
        store_f64_pair(r, rd, res);
        break;
    }
    case OP_FSQRT_D: { double a, res; load_f64_pair(r, rs1, &a); res = sqrt(a); store_f64_pair(r, rd, res); break; }
    case OP_FEQ_D: { double a, b; load_f64_pair(r, rs1, &a); load_f64_pair(r, rs2, &b); r[rd] = (a == b) ? 1 : 0; break; }
    case OP_FLT_D: { double a, b; load_f64_pair(r, rs1, &a); load_f64_pair(r, rs2, &b); r[rd] = (a < b) ? 1 : 0; break; }
    case OP_FLE_D: { double a, b; load_f64_pair(r, rs1, &a); load_f64_pair(r, rs2, &b); r[rd] = (a <= b) ? 1 : 0; break; }
    case OP_FCVT_W_D: { double a; load_f64_pair(r, rs1, &a); r[rd] = (uint32_t)s32_fcvt_w(a); break; }
    case OP_FCVT_WU_D: { double a; load_f64_pair(r, rs1, &a); r[rd] = s32_fcvt_wu(a); break; }
    case OP_FCVT_D_W: { store_f64_pair(r, rd, (double)(int32_t)r[rs1]); break; }
    case OP_FCVT_D_WU: { store_f64_pair(r, rd, (double)r[rs1]); break; }
    case OP_FCVT_D_S: { float a; memcpy(&a, &r[rs1], 4); store_f64_pair(r, rd, (double)a); break; }
    case OP_FCVT_S_D: { double a; load_f64_pair(r, rs1, &a); float res = (float)a; memcpy(&r[rd], &res, 4); break; }
    case OP_FNEG_D: {
        double a;
        load_f64_pair(r, rs1, &a);
        uint64_t bits;
        memcpy(&bits, &a, 8);
        bits ^= 0x8000000000000000ull;
        memcpy(&a, &bits, 8);
        store_f64_pair(r, rd, a);
        break;
    }
    case OP_FABS_D: {
        double a;
        load_f64_pair(r, rs1, &a);
        uint64_t bits;
        memcpy(&bits, &a, 8);
        bits &= 0x7FFFFFFFFFFFFFFFull;
        memcpy(&a, &bits, 8);
        store_f64_pair(r, rd, a);
        break;
    }

    // float <-> int64
    case OP_FCVT_L_S: {
        float a; memcpy(&a, &r[rs1], 4);
        int64_t v = s32_fcvt_l(a);
        store_u64_pair(r, rd, (uint64_t)v);
        break;
    }
    case OP_FCVT_LU_S: {
        float a; memcpy(&a, &r[rs1], 4);
        uint64_t v = s32_fcvt_lu(a);
        store_u64_pair(r, rd, v);
        break;
    }
    case OP_FCVT_S_L: {
        uint64_t v;
        if (!load_u64_pair(r, rs1, &v)) break;
        float res = (float)(int64_t)v;
        memcpy(&r[rd], &res, 4);
        break;
    }
    case OP_FCVT_S_LU: {
        uint64_t v;
        if (!load_u64_pair(r, rs1, &v)) break;
        float res = (float)v;
        memcpy(&r[rd], &res, 4);
        break;
    }
    case OP_FCVT_L_D: {
        double a; load_f64_pair(r, rs1, &a);
        int64_t v = s32_fcvt_l(a);
        store_u64_pair(r, rd, (uint64_t)v);
        break;
    }
    case OP_FCVT_LU_D: {
        double a; load_f64_pair(r, rs1, &a);
        uint64_t v = s32_fcvt_lu(a);
        store_u64_pair(r, rd, v);
        break;
    }
    case OP_FCVT_D_L: {
        uint64_t v;
        if (!load_u64_pair(r, rs1, &v)) break;
        store_f64_pair(r, rd, (double)(int64_t)v);
        break;
    }
    case OP_FCVT_D_LU: {
        uint64_t v;
        if (!load_u64_pair(r, rs1, &v)) break;
        store_f64_pair(r, rd, (double)v);
        break;
    }
    }

    r[0] = 0;  // Ensure r0 stays 0
}

// ============================================================================
// Inline f32 FP translation (SSE)
// ============================================================================

// f32 arithmetic: FADD_S, FSUB_S, FMUL_S, FDIV_S
static void translate_fp_f32_arith(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    emit_load_guest_reg(ctx, RCX, rs2);
    emit_movd_xmm_r32(e, 0, RAX);
    emit_movd_xmm_r32(e, 1, RCX);
    switch (opcode) {
        case OP_FADD_S: emit_addss(e, 0, 1); break;
        case OP_FSUB_S: emit_subss(e, 0, 1); break;
        case OP_FMUL_S: emit_mulss(e, 0, 1); break;
        case OP_FDIV_S: emit_divss(e, 0, 1); break;
    }
    emit_movd_r32_xmm(e, RAX, 0);
    emit_store_guest_reg(ctx, rd, RAX);
}

// f32 sqrt: FSQRT_S
static void translate_fp_f32_sqrt(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    emit_movd_xmm_r32(e, 0, RAX);
    emit_sqrtss(e, 0, 0);
    emit_movd_r32_xmm(e, RAX, 0);
    emit_store_guest_reg(ctx, rd, RAX);
}

// f32 comparisons: FEQ_S, FLT_S, FLE_S
static void translate_fp_f32_cmp(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    emit_load_guest_reg(ctx, RCX, rs2);
    emit_movd_xmm_r32(e, 0, RAX);
    emit_movd_xmm_r32(e, 1, RCX);
    emit_xor_r32_r32(e, RAX, RAX);   // zero result
    emit_ucomiss(e, 0, 1);           // sets CF, ZF, PF
    // For NaN: PF=1. We need result=0 for NaN in all cases.
    // FEQ: ZF=1 && PF=0 -> sete cl; setnp al; and eax, ecx
    // FLT: CF=1 && PF=0 -> setb cl; setnp al; and eax, ecx
    // FLE: (CF=1||ZF=1) && PF=0 -> setbe cl; setnp al; and eax, ecx
    switch (opcode) {
        case OP_FEQ_S: emit_sete(e, RCX); break;
        case OP_FLT_S: emit_setb(e, RCX); break;
        case OP_FLE_S: emit_setbe(e, RCX); break;
    }
    emit_setnp(e, RAX);
    emit_and_r32_r32(e, RAX, RCX);
    emit_store_guest_reg(ctx, rd, RAX);
}

// f32 negate: FNEG_S (pure integer xor)
static void translate_fp_f32_neg(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    emit_xor_r32_imm32(e, RAX, (int32_t)0x80000000);
    emit_store_guest_reg(ctx, rd, RAX);
}

// f32 absolute value: FABS_S (pure integer and)
static void translate_fp_f32_abs(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    emit_and_r32_imm32(e, RAX, 0x7FFFFFFF);
    emit_store_guest_reg(ctx, rd, RAX);
}

// x86 condition codes for the conversions' fix-ups (the low nibble of
// Jcc/CMOVcc): unsigned above, sign, signed >=, signed >.
enum { CC_X_A = 0x7, CC_X_S = 0x8, CC_X_GE = 0xD, CC_X_G = 0xF };

// float -> signed int32: FCVT_W_S.  SPEC 4.7 saturates and gives 0 for a
// NaN (common/s32_fcvt.h); CVTTSS2SI gives 0x80000000 for both.  The
// fix-up reads only the input's bits, in EAX, compared as a signed word:
// at or above 0x4F000000 (2^31, up through +inf and the positive NaNs)
// the answer is INT32_MAX; above 0x7F800000, a positive NaN, 0; and
// unsigned above 0xFF800000, a negative NaN, 0.  A negative value below
// -2^31 is left the 0x80000000 the instruction gave, which is right.
static void translate_fp_f32_cvt_w_s(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    emit_movd_xmm_r32(e, 0, RAX);
    emit_cvttss2si_r32_xmm(e, RCX, 0);
    emit_mov_r32_imm32(e, RDX, 0x7FFFFFFF);         // mov: flags untouched
    emit_cmp_r32_imm32(e, RAX, 0x4F000000);
    emit_cmovcc_r32_r32(e, CC_X_GE, RCX, RDX);
    emit_mov_r32_imm32(e, RDX, 0);
    emit_cmp_r32_imm32(e, RAX, 0x7F800000);
    emit_cmovcc_r32_r32(e, CC_X_G, RCX, RDX);
    emit_cmp_r32_imm32(e, RAX, (int32_t)0xFF800000);
    emit_cmovcc_r32_r32(e, CC_X_A, RCX, RDX);
    emit_store_guest_reg(ctx, rd, RCX);
}

// float -> unsigned int32: FCVT_WU_S.  The 64-bit CVTTSS2SI is exact over
// the whole uint32 range (the 32-bit form returned 0x80000000 for every
// value in [2^31, 2^32), DBT-23); the fix-up, from the input's bits as
// above: at or above 0x4F800000 (2^32) UINT32_MAX, a positive NaN 0, and
// anything with the sign bit set (negative values and NaNs) 0.
static void translate_fp_f32_cvt_wu_s(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    emit_movd_xmm_r32(e, 0, RAX);
    emit_cvttss2si_r64_xmm(e, RCX, 0);
    emit_mov_r32_imm32(e, RDX, 0xFFFFFFFF);
    emit_cmp_r32_imm32(e, RAX, 0x4F800000);
    emit_cmovcc_r32_r32(e, CC_X_GE, RCX, RDX);
    emit_mov_r32_imm32(e, RDX, 0);
    emit_cmp_r32_imm32(e, RAX, 0x7F800000);
    emit_cmovcc_r32_r32(e, CC_X_G, RCX, RDX);
    emit_test_r32_r32(e, RAX, RAX);
    emit_cmovcc_r32_r32(e, CC_X_S, RCX, RDX);
    emit_store_guest_reg(ctx, rd, RCX);
}

// signed int32 -> float: FCVT_S_W
static void translate_fp_f32_cvt_s_w(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    emit_cvtsi2ss_xmm_r32(e, 0, RAX);
    emit_movd_r32_xmm(e, RAX, 0);
    emit_store_guest_reg(ctx, rd, RAX);
}

// unsigned int32 -> float: FCVT_S_WU
// Zero-extend to 64 bits (32-bit mov already does this), then use 64-bit cvtsi2ss
static void translate_fp_f32_cvt_s_wu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    // eax is already zero-extended to rax by 32-bit load
    emit_cvtsi2ss_xmm_r64(e, 0, RAX);
    emit_movd_r32_xmm(e, RAX, 0);
    emit_store_guest_reg(ctx, rd, RAX);
}

void translate_fp_r_type(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2) {
    emit_ctx_t *e = &ctx->emit;

    // Flush pending write before calling helper (clobbers everything)


    // Invalidate constant propagation for rd (and rd+1 for register-pair results).
    // The helper writes to cpu->regs directly, bypassing emit_store_guest_reg,
    // so we must manually invalidate the stale compile-time constants.
    if (rd != 0) {
        ctx->reg_constants[rd].valid = false;
        bounds_elim_invalidate(ctx, rd);
        if (rd + 1 < 32) {
            ctx->reg_constants[rd + 1].valid = false;
            bounds_elim_invalidate(ctx, rd + 1);
        }
    }

    // Flush ALL cached registers before calling helper - it reads from memory!
    // Must flush ALL, not just dirty, because helper reads rs1/rs2 from memory.
    if (ctx->reg_cache_enabled) {
        emit_ctx_t *ef = &ctx->emit;
        for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
            if (ctx->reg_alloc[i].guest_reg < 0) continue;
            uint8_t greg = ctx->reg_alloc[i].guest_reg;
            emit_mov_m32_r32(ef, RBP, GUEST_REG_OFFSET(greg), reg_alloc_hosts[i]);
            ctx->reg_alloc[i].dirty = false;
        }
    }

    // Set up System V AMD64 ABI call: RDI=cpu, ESI=opcode, EDX=rd, ECX=rs1, R8D=rs2.
    // Block code runs with RSP 8 mod 16, like every other call site here,
    // so push once to give the helper an aligned stack.  This one did not:
    // only sqrt (glibc's, with aligned SSE spills) noticed, and FSQRT.D
    // died with SIGSEGV addr 0 -- a #GP -- in every mode (isafuzz; clang
    // lowers sqrt() to a hooked libm call, never to the instruction).
    emit_push_r64(e, RAX);
    emit_mov_r64_r64(e, RDI, RBP);                  // cpu state
    emit_mov_r32_imm32(e, RSI, opcode);              // opcode
    emit_mov_r32_imm32(e, RDX, rd);                  // rd
    emit_mov_r32_imm32(e, RCX, rs1);                 // rs1
    emit_mov_r32_imm32(e, R8, rs2);                  // rs2
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)dbt_fp_helper);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    // Reload reg cache from memory (helper may have modified any guest regs)
    if (ctx->reg_cache_enabled) {
        for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
            if (ctx->reg_alloc[i].guest_reg < 0) continue;
            uint8_t greg = ctx->reg_alloc[i].guest_reg;
            emit_mov_r32_m32(e, reg_alloc_hosts[i], RBP, GUEST_REG_OFFSET(greg));
        }
    }
}

void translate_assert_eq(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2) {
    emit_ctx_t *e = &ctx->emit;

    emit_load_guest_reg(ctx, RAX, rs1);
    emit_load_guest_reg(ctx, RCX, rs2);
    emit_cmp_r32_r32(e, RAX, RCX);

    // If equal, continue; if not equal, exit with assert fail
    size_t je_patch = emit_offset(e) + 2;
    emit_je_rel32(e, 0);  // Jump over fail path

    // Fail path
    emit_exit(ctx, EXIT_ASSERT_FAIL, ctx->guest_pc);

    // Success path - patch jump
    size_t success_offset = emit_offset(e);
    emit_patch_rel32(e, je_patch, success_offset);
}

// ============================================================================
// Main translation function
// ============================================================================

translated_block_fn translate_block(translate_ctx_t *ctx) {
    dbt_cpu_state_t *cpu = ctx->cpu;
    emit_ctx_t *e = &ctx->emit;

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
    ctx->current_inst_idx = 0;
    ctx->has_backedge = false;
    ctx->backedge_target_pc = 0;
    ctx->backedge_target_count = 0;
    ctx->backedge_snapshot_valid = false;
    ctx->select_fuse_count = 0;
    memset(ctx->side_exit_pcs, 0, sizeof(ctx->side_exit_pcs));

    reg_alloc_reset(ctx);
    const_prop_reset(ctx);
    bounds_elim_reset(ctx);
    if (ctx->reg_cache_enabled) {
        reg_alloc_prescan(ctx, cpu->pc);
        // No prologue — LRU demand-driven: registers loaded on first use
    }

    if (DBT_TRACE) {
        fprintf(stderr, "DBT: Translating block at PC=0x%08X\n", cpu->pc);
    }

    // Debug: emit int3 at start of block for debugging
    // emit_int3(e);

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

        // Back-edge target: snapshot cache state for zero-cost loop optimization.
        // With LRU, we DON'T flush/reset here. Instead, pre-loop cache state
        // flows into the loop body (rc_reads that hit → no load emitted).
        // At the back-edge jump, if cache is stable (no evictions in loop body),
        // we skip flush entirely — host regs already hold correct values.
        if (is_backedge_target(ctx, ctx->guest_pc)) {
        
            const_prop_reset(ctx);
            bounds_elim_reset(ctx);
            if (ctx->reg_cache_enabled) {
                // Flush dirty regs to memory so pre-warm loads read correct values
                rc_flush(ctx);

                // Pre-warm: load all loop-used registers into cache slots.
                // First, evict any cached registers NOT used in the loop
                // to make room.  Then allocate + load the loop registers.
                // These loads execute once on first entry; back-edge JMP
                // targets the pc_map offset AFTER them, skipping on repeat.
                uint32_t loop_regs = ctx->loop_used_regs;
                for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
                    int gr = ctx->reg_alloc[i].guest_reg;
                    if (gr > 0 && !(loop_regs & (1u << gr))) {
                        // Slot holds a reg not used in loop — evict it
                        ctx->reg_alloc_map[gr] = -1;
                        ctx->reg_alloc[i].guest_reg = -1;
                        ctx->reg_alloc[i].dirty = false;
                    }
                }
                uint32_t warm = loop_regs;
                for (int r = 1; r < 32 && warm; r++) {
                    if (warm & (1u << r)) {
                        warm &= ~(1u << r);
                        if (rc_find(ctx, r) < 0) {
                            int slot = rc_alloc(ctx);
                            ctx->reg_alloc[slot].guest_reg = (int8_t)r;
                            ctx->reg_alloc[slot].dirty = false;
                            ctx->reg_alloc[slot].last_use = ++ctx->rc_clock;
                            ctx->reg_alloc_map[r] = (int8_t)slot;
                            emit_mov_r32_m32(e, reg_alloc_hosts[slot], RBP,
                                             GUEST_REG_OFFSET(r));
                        }
                    }
                }

                // Snapshot AFTER pre-warm: all loop regs occupied + clean
                for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
                    ctx->backedge_snapshot[i].guest_reg = ctx->reg_alloc[i].guest_reg;
                    ctx->backedge_snapshot[i].dirty = ctx->reg_alloc[i].dirty;
                }
                memcpy(ctx->backedge_snapshot_map, ctx->reg_alloc_map,
                       sizeof(ctx->backedge_snapshot_map));
                ctx->backedge_snapshot_valid = true;
                ctx->backedge_snapshot_pc = ctx->guest_pc;
            } else {
                rc_flush(ctx);
                reg_alloc_reset(ctx);
            }
        }

        // Record guest PC → host offset for in-block back-edge optimization.
        // For back-edge targets with pre-warm, this offset is AFTER the loads,
        // so the back-edge JMP skips them on subsequent iterations.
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

        if (RC_TRACE) {
            fprintf(stderr, "  [%d] PC=0x%08X: op=0x%02X rd=%d rs1=%d rs2=%d imm=%d\n",
                    ctx->inst_count, ctx->guest_pc, inst.opcode,
                    inst.rd, inst.rs1, inst.rs2, inst.imm);
        }

        // Track instruction index for dead temporary elimination
        ctx->current_inst_idx = ctx->inst_count;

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

            // Floating-point f32 (inline SSE)
            case OP_FADD_S: case OP_FSUB_S: case OP_FMUL_S: case OP_FDIV_S:
                translate_fp_f32_arith(ctx, inst.opcode, inst.rd, inst.rs1, inst.rs2);
                break;
            case OP_FSQRT_S:
                translate_fp_f32_sqrt(ctx, inst.rd, inst.rs1);
                break;
            case OP_FEQ_S: case OP_FLT_S: case OP_FLE_S:
                translate_fp_f32_cmp(ctx, inst.opcode, inst.rd, inst.rs1, inst.rs2);
                break;
            case OP_FNEG_S:
                translate_fp_f32_neg(ctx, inst.rd, inst.rs1);
                break;
            case OP_FABS_S:
                translate_fp_f32_abs(ctx, inst.rd, inst.rs1);
                break;
            case OP_FCVT_W_S:
                translate_fp_f32_cvt_w_s(ctx, inst.rd, inst.rs1);
                break;
            case OP_FCVT_WU_S:
                translate_fp_f32_cvt_wu_s(ctx, inst.rd, inst.rs1);
                break;
            case OP_FCVT_S_W:
                translate_fp_f32_cvt_s_w(ctx, inst.rd, inst.rs1);
                break;
            case OP_FCVT_S_WU:
                translate_fp_f32_cvt_s_wu(ctx, inst.rd, inst.rs1);
                break;

            // Floating-point f64/cross-format (helper call fallback)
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
            case OP_JAL: {
                uint32_t target_pc = ctx->guest_pc + inst.imm;
                // Inline unconditional jumps (JAL r0 = pure jump, no link)
                // when the target is forward and we have room to continue.
                // Don't follow backward jumps (risk of infinite translator loop).
                if (inst.rd == 0 &&
                    target_pc > ctx->guest_pc &&
                    target_pc < cpu->code_limit &&
                    ctx->inst_count < MAX_BLOCK_INSTS - 4) {
                    // Flush any pending state before redirecting

                    ctx->guest_pc = target_pc;
                    ctx->inst_count++;
                    continue;
                }
                translate_jal(ctx, inst.rd, inst.imm);
                goto block_done;
            }

            case OP_JALR:
                translate_jalr(ctx, inst.rd, inst.rs1, inst.imm);
                goto block_done;

            case OP_BEQ:
                if (translate_beq(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                continue;  // Superblock extended - skip increment (already done)

            case OP_BNE:
                if (translate_bne(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                continue;

            case OP_BLT:
                if (translate_blt(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                continue;

            case OP_BGE:
                if (translate_bge(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                continue;

            case OP_BLTU:
                if (translate_bltu(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                continue;

            case OP_BGEU:
                if (translate_bgeu(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto block_done;
                continue;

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
                // ASSERT_EQ doesn't end block on success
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

    // Reached max instructions: a chainable exit, the same a plain jump
    // makes (DBT-22).  This is the stage-1 translator, where a chained exit
    // returns to the dispatcher regardless; translate_block_cached, the
    // default path, has done this since 86944bee -- x86-64 never had the
    // gap AArch64 had.
    if (ctx->block && ctx->exit_idx < MAX_BLOCK_EXITS) ctx->block->exits[ctx->exit_idx].branch_pc = ctx->guest_pc;
    emit_exit_chained(ctx, ctx->guest_pc, ctx->exit_idx++);

block_done:
    if (ctx->block) {
        ctx->block->reg_cache_hits = ctx->reg_cache_hits;
        ctx->block->reg_cache_misses = ctx->reg_cache_misses;
    }
    cpu->code_buffer_used = emit_offset(e);
    return (translated_block_fn)entry;
}

// ============================================================================
// Intrinsic recognition: emit native stubs for known functions
// ============================================================================

// Forward declaration — defined after math stubs
static void emit_intrinsic_return(translate_ctx_t *ctx);

// Emit a native memcpy/memmove stub:
//   guest r3=dest, r4=src, r5=count → host memcpy/memmove
//   returns dest in guest r1, jumps to guest r31
// Uses: rdi, rsi, rdx, rax, rcx (all caller-saved)
static bool emit_native_memcpy_stub(translate_ctx_t *ctx, translated_block_t *block,
                                     bool is_memmove) {
    emit_ctx_t *e = &ctx->emit;

    // Load guest registers into scratch registers
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));   // eax = dest (guest addr)
    emit_mov_r32_m32(e, RCX, RBP, GUEST_REG_OFFSET(4));   // ecx = src (guest addr)
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(5));   // edx = count

    // Bounds/MMIO/W^X checks for src/dest (dynamic size in rdx)
    emit_mem_access_check_dynamic(ctx, RCX, RDX, EXIT_FAULT_LOAD, false);
    emit_mem_access_check_dynamic(ctx, RAX, RDX, EXIT_FAULT_STORE, true);

    // Store dest as return value in guest r1
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

    // We need to save rbp, r14, r15 across the call since they're callee-saved
    // and the C function won't clobber them. But we also need to save our state.
    // Actually rbp/r14/r15 are callee-saved in the x86-64 ABI, so a C call will preserve them.

    // Set up host memcpy args: rdi = host_dest, rsi = host_src, rdx = count
    // host_dest = mem_base + dest = r14 + rax (zero-extended)
    // We need 64-bit add: use movzx to ensure zero-extension, then add

    // rdi = r14 (mem_base, 64-bit)
    emit_mov_r64_r64(e, RDI, R14);
    // rdi += rax (eax is already zero-extended to rax by 32-bit mov)
    // Emit: REX.W add rdi, rax  →  48 01 C7
    emit_byte(e, 0x48);  // REX.W
    emit_byte(e, 0x01);  // ADD r/m64, r64
    emit_byte(e, MODRM(MOD_DIRECT, RAX, RDI));

    // rsi = r14 + rcx
    emit_mov_r64_r64(e, RSI, R14);
    // Emit: REX.W add rsi, rcx  →  48 01 CE
    emit_byte(e, 0x48);
    emit_byte(e, 0x01);
    emit_byte(e, MODRM(MOD_DIRECT, RCX, RSI));

    // rdx already has count (zero-extended to 64-bit by the 32-bit load)

    // Save r14 and r15 (in case C function somehow clobbers, though they're callee-saved)
    // Actually they are callee-saved, so the C function will preserve them.
    // But we do need to align the stack to 16 bytes before call.
    // The trampoline does push rbp,rbx,r12,r13,r14,r15 (6 pushes = 48 bytes)
    // then call *rdx adds 8 bytes return addr. So at entry to translated code,
    // RSP is 8-byte aligned but not 16-byte aligned.
    // Before our call, we need to push something to align.
    emit_push_r64(e, RAX);  // Align stack + save (don't need value)

    // Load host function address and call
    // mov rax, memcpy/memmove address
    if (is_memmove) {
        emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)memmove);
    } else {
        emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)memcpy);
    }
    emit_call_r64(e, RAX);

    emit_pop_r64(e, RAX);  // Restore stack alignment

    emit_intrinsic_return(ctx);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;  // Minimal
    return !e->overflow;
}

// Emit a native memset stub:
//   guest r3=dest, r4=value(byte), r5=count → host memset
//   returns dest in guest r1, jumps to guest r31
/* The guest's memcmp returns *p1 - *p2 at the first difference, not merely a
 * sign.  C only promises the sign, but the differential harnesses compare
 * engine outputs byte for byte, so the stub has to return what the guest
 * code would have returned rather than what the host's memcmp happens to.
 * Hence this rather than a call straight to memcmp(3). */
static int s32_memcmp_exact(const unsigned char *a, const unsigned char *b, uint32_t n) {
    for (uint32_t i = 0; i < n; i++)
        if (a[i] != b[i]) return (int)a[i] - (int)b[i];
    return 0;
}

/* memcmp: r3 = a, r4 = b, r5 = n, result in r1.  COBOL routes every
 * comparison of two identical unsigned DISPLAY descriptors here (#29), so
 * this is now a hot entry point and not just a libc convenience. */
// A hook (hooks.h, docs/dbt-hooks.md): call dbt_hook_call(cpu, mem, idx);
// done returns to r31 as the intrinsic stubs do, a decline branches to the
// routine's implementation (the thunk's jump target) as a chained exit.
static bool emit_hook_stub(translate_ctx_t *ctx, translated_block_t *block, int idx) {
    emit_ctx_t *e = &ctx->emit;
    uint32_t decline_pc = ctx->cpu->hooks[idx].decline_pc;

    if (ctx->cpu->hooks[idx].tier_fn) {
        // A function of the tier (tier.h): called directly with the
        // register file and guest memory, it never declines.
        emit_lea_r64_m(e, RDI, RBP, GUEST_REG_OFFSET(0));
        emit_mov_r64_r64(e, RSI, R14);
        emit_push_r64(e, RAX);                     // align the stack for the call
        emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)ctx->cpu->hooks[idx].tier_fn);
        emit_call_r64(e, RAX);
        emit_pop_r64(e, RCX);
        size_t resume_patch = 0;
        bool resumes = ctx->cpu->hooks[idx].tier_resumes;
        if (resumes) {
            // it returns 0, or the pc where the blocks go on
            emit_test_r32_r32(e, RAX, RAX);
            emit_jne_rel32(e, 0);
            resume_patch = e->offset - 4;
        }
        emit_intrinsic_return(ctx);
        if (resumes) {
            emit_patch_rel32(e, resume_patch, e->offset);
            emit_mov_m32_r32(e, RBP, CPU_PC_OFFSET, RAX);
            emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, EXIT_INDIRECT);
            emit_ret(e);
        }
        block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
        block->guest_size = 4;
        return !e->overflow;
    }

    emit_mov_r64_r64(e, RDI, RBP);                 // cpu
    emit_mov_r64_r64(e, RSI, R14);                 // guest memory
    emit_mov_r32_imm32(e, RDX, (uint32_t)idx);
    emit_push_r64(e, RAX);                         // align the stack for the call
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)dbt_hook_call);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RCX);
    emit_test_r32_r32(e, RAX, RAX);
    emit_jne_rel32(e, 0);
    size_t decline_patch = e->offset - 4;
    emit_intrinsic_return(ctx);

    emit_patch_rel32(e, decline_patch, e->offset);
    translated_block_t *saved_block = ctx->block;
    ctx->block = block;                            // so the exit is recorded for chaining
    emit_exit_chained(ctx, decline_pc, 0);
    ctx->block = saved_block;

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// The stub of a function of the tier, made once: the function calls out to
// the blocks, which may be flushed before it returns, so the stub is where
// no flush takes it back (DBT-48)
#define TIER_STUB_BYTES 384
static uint8_t *tier_stub(translate_ctx_t *ctx, int idx, bool may_flush) {
    dbt_hook_t *hk = &ctx->cpu->hooks[idx];
    if (hk->stub) return hk->stub;
    uint8_t *code = cache_keep(ctx->cache, TIER_STUB_BYTES, may_flush);
    if (!code) return NULL;
    translated_block_t none;
    memset(&none, 0, sizeof(none));
    emit_init(&ctx->emit, code, TIER_STUB_BYTES);
    if (!emit_hook_stub(ctx, &none, idx)) return NULL;
    return hk->stub = code;
}

static bool emit_native_memcmp_stub(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;

    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));   // eax = a
    emit_mov_r32_m32(e, RCX, RBP, GUEST_REG_OFFSET(4));   // ecx = b
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(5));   // edx = n

    // both sides are read, with a dynamic length
    emit_mem_access_check_dynamic(ctx, RAX, RDX, EXIT_FAULT_LOAD, false);
    emit_mem_access_check_dynamic(ctx, RCX, RDX, EXIT_FAULT_LOAD, false);

    // rdi = r14 + a, rsi = r14 + b, rdx = n
    emit_mov_r64_r64(e, RDI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, MODRM(MOD_DIRECT, RAX, RDI));
    emit_mov_r64_r64(e, RSI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, MODRM(MOD_DIRECT, RCX, RSI));

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)s32_memcmp_exact);
    emit_call_r64(e, RAX);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);   // r1 = result
    emit_pop_r64(e, RAX);

    emit_intrinsic_return(ctx);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

static bool emit_native_memset_stub(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;

    // Load guest registers
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));   // eax = dest
    emit_mov_r32_m32(e, RCX, RBP, GUEST_REG_OFFSET(4));   // ecx = value
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(5));   // edx = count

    // Bounds/MMIO/W^X checks for dest (dynamic size in rdx)
    emit_mem_access_check_dynamic(ctx, RAX, RDX, EXIT_FAULT_STORE, true);

    // Store dest as return value
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

    // host memset args: rdi=ptr, rsi=value, rdx=count
    // rdi = r14 + rax
    emit_mov_r64_r64(e, RDI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, MODRM(MOD_DIRECT, RAX, RDI));

    // rsi = value (zero-extended)
    emit_mov_r32_r32(e, RSI, RCX);

    // rdx = count (already set)

    // Align stack and call
    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)memset);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    emit_intrinsic_return(ctx);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// Emit a native strlen stub:
//   guest r3=str → host strlen
//   returns length in guest r1, jumps to guest r31
// memchr stub
// Guest: r3=s, r4=c, r5=n -> r1 = where the first c is in s[0..n), or 0
// As translate_a64.c's emit_native_memchr_stub_a64: the search is over
// what memory there is from s; not found, and the count wanted more than
// that, is the fault the guest's own loop would take, a load at the first
// address past memory.
static bool emit_native_memchr_stub(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;
    dbt_cpu_state_t *cpu = ctx->cpu;
    bool checked = !cpu->bounds_checks_disabled;

    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));   // eax = s
    emit_mov_r32_m32(e, RSI, RBP, GUEST_REG_OFFSET(4));   // esi = c
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(5));   // edx = n
    emit_mov_r32_r32(e, RBX, RAX);                        // the guest address, kept across the call

    // n == 0 reads nothing and finds nothing, whatever s is
    emit_xor_r32_r32(e, RCX, RCX);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RCX);
    emit_test_r32_r32(e, RDX, RDX);
    size_t done_patch = emit_offset(e) + 2;
    emit_je_rel32(e, 0);

    size_t fault_s_patch = 0, fault_end_patch = 0;
    if (checked) {
        emit_cmp_r32_imm32(e, RAX, (int32_t)cpu->mem_size);
        fault_s_patch = emit_offset(e) + 2;
        emit_jae_rel32(e, 0);                             // s itself is past memory
        emit_mov_r32_imm32(e, RCX, cpu->mem_size);
        emit_sub_r32_r32(e, RCX, RAX);                    // what memory there is from s
        emit_cmp_r32_r32(e, RDX, RCX);
        size_t fits_patch = emit_offset(e) + 2;
        emit_jbe_rel32(e, 0);
        emit_mov_r32_r32(e, RDX, RCX);
        emit_patch_rel32(e, fits_patch, emit_offset(e));
    }

    // rdi = r14 + s
    emit_mov_r64_r64(e, RDI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, MODRM(MOD_DIRECT, RAX, RDI));
    emit_push_r64(e, RAX);                                // align the stack for the call
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)memchr);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RCX);
    emit_test_r64_r64(e, RAX, RAX);
    size_t notfound_patch = emit_offset(e) + 2;
    emit_je_rel32(e, 0);
    emit_byte(e, 0x4C); emit_byte(e, 0x29); emit_byte(e, 0xF0);   // sub rax, r14: a guest address again
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);
    emit_intrinsic_return(ctx);

    // not found (r1 is 0 already): within the count, or out of memory first?
    emit_patch_rel32(e, notfound_patch, emit_offset(e));
    if (checked) {
        emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(5));
        emit_mov_r32_imm32(e, RCX, cpu->mem_size);
        emit_sub_r32_r32(e, RCX, RBX);
        emit_cmp_r32_r32(e, RDX, RCX);
        fault_end_patch = emit_offset(e) + 2;
        emit_ja_rel32(e, 0);
    }
    emit_patch_rel32(e, done_patch, emit_offset(e));
    emit_intrinsic_return(ctx);

    if (checked) {
        emit_patch_rel32(e, fault_s_patch, emit_offset(e));
        emit_mov_r32_r32(e, RAX, RBX);
        emit_exit_with_info_reg(ctx, EXIT_FAULT_LOAD, ctx->guest_pc, RAX);
        emit_patch_rel32(e, fault_end_patch, emit_offset(e));
        emit_mov_r32_imm32(e, RAX, cpu->mem_size);            // the first address past memory
        emit_exit_with_info_reg(ctx, EXIT_FAULT_LOAD, ctx->guest_pc, RAX);
    }

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

static bool emit_native_strlen_stub(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;
    dbt_cpu_state_t *cpu = ctx->cpu;

    // -U (unsafe): emit a direct host strlen call with no generated checks.
    if (cpu->bounds_checks_disabled) {
        emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
        emit_mov_r64_r64(e, RDI, R14);
        emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, MODRM(MOD_DIRECT, RAX, RDI));

        emit_push_r64(e, RAX);
        emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)strlen);
        emit_call_r64(e, RAX);
        emit_pop_r64(e, RCX);

        emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

        emit_intrinsic_return(ctx);

        block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
        block->guest_size = 4;
        return !e->overflow;
    }

    // Load guest r3 (str ptr)
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
    // Save guest addr in RBX for fault reporting
    emit_mov_r32_r32(e, RBX, RAX);

    // Bounds check: addr must be < mem_size
    emit_cmp_r32_imm32(e, RAX, (int32_t)ctx->cpu->mem_size);
    size_t fault_addr_patch = emit_offset(e) + 2;
    emit_jae_rel32(e, 0);

    // rdi = r14 + rax (host pointer)
    emit_mov_r64_r64(e, RDI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, MODRM(MOD_DIRECT, RAX, RDI));
    // Save start pointer in r12
    emit_mov_r64_r64(e, R12, RDI);

    // rdx = mem_size - addr (bounded length)
    emit_mov_r32_imm32(e, RDX, ctx->cpu->mem_size);
    emit_sub_r32_r32(e, RDX, RAX);

    // rsi = 0 (search for null byte)
    emit_xor_r32_r32(e, RSI, RSI);

    // Align stack and call memchr
    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)memchr);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RCX);  // Restore stack (into any reg)

    // If not found, fault
    emit_test_r32_r32(e, RAX, RAX);
    size_t fault_null_patch = emit_offset(e) + 2;
    emit_je_rel32(e, 0);

    // len = found - start
    emit_byte(e, 0x4C); emit_byte(e, 0x29); emit_byte(e, 0xE0); // sub rax, r12

    // Return value from memchr is in rax - store length to guest r1
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

    emit_intrinsic_return(ctx);

    // Fault path (bounds or missing terminator)
    size_t fault_offset = emit_offset(e);
    emit_mov_r32_r32(e, RAX, RBX);
    emit_exit_with_info_reg(ctx, EXIT_FAULT_LOAD, ctx->guest_pc, RAX);

    emit_patch_rel32(e, fault_addr_patch, fault_offset);
    emit_patch_rel32(e, fault_null_patch, fault_offset);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// Emit a native memswap stub:
//   guest r3=a, r4=b, r5=count → inline qword-swap loop on host
//   no return value, jumps to guest r31
static bool emit_native_memswap_stub(translate_ctx_t *ctx, translated_block_t *block) {
    emit_ctx_t *e = &ctx->emit;

    // Load guest registers
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));   // eax = a (guest addr)
    emit_mov_r32_m32(e, RCX, RBP, GUEST_REG_OFFSET(4));   // ecx = b (guest addr)
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(5));   // edx = count

    // Bounds/MMIO/W^X checks for both ranges (dynamic size in rdx)
    emit_mem_access_check_dynamic(ctx, RAX, RDX, EXIT_FAULT_STORE, true);
    emit_mem_access_check_dynamic(ctx, RCX, RDX, EXIT_FAULT_STORE, true);

    // rdi = host ptr a = r14 + rax
    emit_mov_r64_r64(e, RDI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, MODRM(MOD_DIRECT, RAX, RDI));

    // rsi = host ptr b = r14 + rcx
    emit_mov_r64_r64(e, RSI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, MODRM(MOD_DIRECT, RCX, RSI));

    // rdx = count (already set, zero-extended)

    // Fast path for the common qsort case: swap exactly 4 bytes.
    emit_cmp_r32_imm32(e, RDX, 4);
    size_t not_4_patch = emit_offset(e) + 2;
    emit_jne_rel32(e, 0);  // jump into generic loop

    // mov eax, [rdi]
    emit_byte(e, 0x8B); emit_byte(e, MODRM(MOD_INDIRECT, RAX, RDI));
    // mov ecx, [rsi]
    emit_byte(e, 0x8B); emit_byte(e, MODRM(MOD_INDIRECT, RCX, RSI));
    // mov [rdi], ecx
    emit_byte(e, 0x89); emit_byte(e, MODRM(MOD_INDIRECT, RCX, RDI));
    // mov [rsi], eax
    emit_byte(e, 0x89); emit_byte(e, MODRM(MOD_INDIRECT, RAX, RSI));
    size_t fast4_done_patch = emit_offset(e) + 1;
    emit_jmp_rel32(e, 0);  // patched to .Ldone

    // Qword swap loop: while (rdx >= 8) { swap 8 bytes via rax/rcx }
    //   .Lqword_loop:
    //     cmp rdx, 8
    //     jb .Lbyte_loop
    //     mov rax, [rdi]
    //     mov rcx, [rsi]
    //     mov [rdi], rcx
    //     mov [rsi], rax
    //     add rdi, 8
    //     add rsi, 8
    //     sub rdx, 8
    //     jmp .Lqword_loop
    //   .Lbyte_loop:
    //     test rdx, rdx
    //     jz .Ldone
    //     mov al, [rdi]
    //     mov cl, [rsi]
    //     mov [rdi], cl
    //     mov [rsi], al
    //     inc rdi
    //     inc rsi
    //     dec rdx
    //     jmp .Lbyte_loop
    //   .Ldone:

    size_t qword_loop = emit_offset(e);
    emit_patch_rel32(e, not_4_patch, qword_loop);

    // cmp edx, 8
    emit_cmp_r32_imm32(e, RDX, 8);
    // jb .Lbyte_loop (rel32 — patch later)
    size_t jb_patch = emit_offset(e);
    emit_jb_rel32(e, 0);  // placeholder

    // mov rax, [rdi]  — REX.W 48 8B 07
    emit_byte(e, 0x48); emit_byte(e, 0x8B); emit_byte(e, MODRM(MOD_INDIRECT, RAX, RDI));
    // mov rcx, [rsi]  — REX.W 48 8B 0E
    emit_byte(e, 0x48); emit_byte(e, 0x8B); emit_byte(e, MODRM(MOD_INDIRECT, RCX, RSI));
    // mov [rdi], rcx  — REX.W 48 89 0F
    emit_byte(e, 0x48); emit_byte(e, 0x89); emit_byte(e, MODRM(MOD_INDIRECT, RCX, RDI));
    // mov [rsi], rax  — REX.W 48 89 06
    emit_byte(e, 0x48); emit_byte(e, 0x89); emit_byte(e, MODRM(MOD_INDIRECT, RAX, RSI));

    // add rdi, 8  — REX.W 48 83 C7 08
    emit_byte(e, 0x48); emit_byte(e, 0x83); emit_byte(e, MODRM(MOD_DIRECT, 0, RDI)); emit_byte(e, 8);
    // add rsi, 8  — REX.W 48 83 C6 08
    emit_byte(e, 0x48); emit_byte(e, 0x83); emit_byte(e, MODRM(MOD_DIRECT, 0, RSI)); emit_byte(e, 8);
    // sub edx, 8
    emit_sub_r32_imm32(e, RDX, 8);

    // jmp .Lqword_loop
    int32_t qloop_rel = (int32_t)qword_loop - (int32_t)(emit_offset(e) + 5);
    emit_jmp_rel32(e, qloop_rel);

    // .Lbyte_loop:
    size_t byte_loop = emit_offset(e);
    // Patch the jb
    emit_patch_rel32(e, jb_patch + 2, byte_loop);  // +2 to skip 0F 8x opcode bytes

    // test edx, edx
    emit_test_r32_r32(e, RDX, RDX);
    // jz .Ldone (patch later)
    size_t jz_patch = emit_offset(e);
    emit_je_rel32(e, 0);  // placeholder

    // mov al, [rdi]  — 8A 07
    emit_byte(e, 0x8A); emit_byte(e, MODRM(MOD_INDIRECT, RAX, RDI));
    // mov cl, [rsi]  — 8A 0E
    emit_byte(e, 0x8A); emit_byte(e, MODRM(MOD_INDIRECT, RCX, RSI));
    // mov [rdi], cl  — 88 0F
    emit_byte(e, 0x88); emit_byte(e, MODRM(MOD_INDIRECT, RCX, RDI));
    // mov [rsi], al  — 88 06
    emit_byte(e, 0x88); emit_byte(e, MODRM(MOD_INDIRECT, RAX, RSI));

    // inc rdi  — REX.W 48 FF C7
    emit_byte(e, 0x48); emit_byte(e, 0xFF); emit_byte(e, MODRM(MOD_DIRECT, 0, RDI));
    // inc rsi  — REX.W 48 FF C6
    emit_byte(e, 0x48); emit_byte(e, 0xFF); emit_byte(e, MODRM(MOD_DIRECT, 0, RSI));
    // dec edx  — FF CA
    emit_byte(e, 0xFF); emit_byte(e, MODRM(MOD_DIRECT, 1, RDX));

    // jmp .Lbyte_loop
    int32_t bloop_rel = (int32_t)byte_loop - (int32_t)(emit_offset(e) + 5);
    emit_jmp_rel32(e, bloop_rel);

    // .Ldone:
    size_t done = emit_offset(e);
    emit_patch_rel32(e, fast4_done_patch, done);
    emit_patch_rel32(e, jz_patch + 2, done);  // +2 to skip 0F 84 opcode bytes

    emit_intrinsic_return(ctx);

    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// ============================================================================
// Math function interception emitters
// ============================================================================

// Emit intrinsic stub return using RAS prediction + inline lookup.
// This replaces the naive EXIT_INDIRECT path that bypassed all chaining
// and prediction, causing massive dispatcher traffic for hot intrinsics.
// All scratch registers (RAX, RCX, RDX, R8, R9, R10) must be free.
static void emit_intrinsic_return(translate_ctx_t *ctx) {
    emit_ctx_t *e = &ctx->emit;

    // Load return address from guest link register
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(REG_LR));

    // Intrinsic stubs don't use the register cache. Temporarily disable it
    // so reg_cache_flush() inside emit_ras_predict/emit_indirect_lookup
    // doesn't flush stale allocations left over from a previous block.
    bool saved_rc = ctx->reg_cache_enabled;
    bool saved_pw = ctx->pending_write.valid;
    bool saved_pc = ctx->pending_cond.valid;
    ctx->reg_cache_enabled = false;
    ctx->pending_write.valid = false;
    ctx->pending_cond.valid = false;

    // Use the same three-way dispatch as translate_jalr for returns
    if (ctx->ras_enabled && ctx->inline_lookup_enabled) {
        emit_ras_predict(ctx, RAX);
    } else if (ctx->inline_lookup_enabled && ctx->cache) {
        emit_indirect_lookup(ctx, RAX);
    } else {
        emit_mov_m32_r32(e, RBP, CPU_PC_OFFSET, RAX);
        emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, EXIT_INDIRECT);
        emit_ret(e);
    }

    ctx->reg_cache_enabled = saved_rc;
    ctx->pending_write.valid = saved_pw;
    ctx->pending_cond.valid = saved_pc;
}

// float fn(float) — SIG_F32_F32
// Guest: r3 = float bits in, r1 = float bits out
static bool emit_native_math_f32_unary(translate_ctx_t *ctx, translated_block_t *block,
                                        void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Load guest r3 (float bits) into eax
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));

    // movd xmm0, eax  →  66 0F 6E C0
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    // Align stack (entry is 8-byte aligned, need 16-byte for call)
    emit_push_r64(e, RAX);

    // Call host function
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);

    emit_pop_r64(e, RAX);  // restore stack alignment

    // movd eax, xmm0  →  66 0F 7E C0
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);

    // Store result to guest r1
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// double fn(double) — SIG_F64_F64
// Guest: r3=low32, r4=high32 → r1=low32, r2=high32
static bool emit_native_math_f64_unary(translate_ctx_t *ctx, translated_block_t *block,
                                        void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Load r3 (low), r4 (high) and combine into rax
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));   // eax = low32
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(4));   // edx = high32

    // shl rdx, 32  →  48 C1 E2 20
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE2); emit_byte(e, 0x20);
    // or rax, rdx  →  48 09 D0
    emit_byte(e, 0x48); emit_byte(e, 0x09); emit_byte(e, 0xD0);

    // movq xmm0, rax  →  66 48 0F 6E C0
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    // movq rax, xmm0  →  66 48 0F 7E C0
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);

    // Store low32 to r1
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);
    // Shift right 32 to get high32, store to r2
    // shr rax, 32  →  48 C1 E8 20
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE8); emit_byte(e, 0x20);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(2), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// float fn(float, float) — SIG_F32_F32_F32
// Guest: r3=x, r4=y → r1=result
static bool emit_native_math_f32_binary(translate_ctx_t *ctx, translated_block_t *block,
                                         void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Load r3 → xmm0
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
    // movd xmm0, eax
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    // Load r4 → xmm1
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(4));
    // movd xmm1, eax  →  66 0F 6E C8
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC8);

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    // movd eax, xmm0
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// double fn(double, double) — SIG_F64_F64_F64
// Guest: r3:r4=x, r5:r6=y → r1:r2=result
static bool emit_native_math_f64_binary(translate_ctx_t *ctx, translated_block_t *block,
                                         void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Load r3:r4 → xmm0
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));   // low
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(4));   // high
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE2); emit_byte(e, 0x20); // shl rdx,32
    emit_byte(e, 0x48); emit_byte(e, 0x09); emit_byte(e, 0xD0); // or rax, rdx
    // movq xmm0, rax
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    // Load r5:r6 → xmm1
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(5));   // low
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(6));   // high
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE2); emit_byte(e, 0x20); // shl rdx,32
    emit_byte(e, 0x48); emit_byte(e, 0x09); emit_byte(e, 0xD0); // or rax, rdx
    // movq xmm1, rax  →  66 48 0F 6E C8
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC8);

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    // movq rax, xmm0
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE8); emit_byte(e, 0x20); // shr rax,32
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(2), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// double fn(double, int) — SIG_F64_F64_I32 (ldexp)
// Guest: r3:r4=x, r5=int → r1:r2=result
static bool emit_native_math_f64_i32(translate_ctx_t *ctx, translated_block_t *block,
                                      void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Load r3:r4 → xmm0
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(4));
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE2); emit_byte(e, 0x20);
    emit_byte(e, 0x48); emit_byte(e, 0x09); emit_byte(e, 0xD0);
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    // Load r5 → edi (int argument)
    emit_mov_r32_m32(e, RDI, RBP, GUEST_REG_OFFSET(5));

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    // movq rax, xmm0
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE8); emit_byte(e, 0x20);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(2), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// float fn(float, int) — SIG_F32_F32_I32 (ldexpf)
// Guest: r3=float, r4=int → r1=result
static bool emit_native_math_f32_i32(translate_ctx_t *ctx, translated_block_t *block,
                                      void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Load r3 → xmm0
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    // Load r4 → edi
    emit_mov_r32_m32(e, RDI, RBP, GUEST_REG_OFFSET(4));

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    // movd eax, xmm0
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// double fn(double, double*) — SIG_F64_F64_DPTR (modf)
// Guest: r3:r4=x, r5=guest_ptr → r1:r2=result, *ptr written
static bool emit_native_math_f64_dptr(translate_ctx_t *ctx, translated_block_t *block,
                                       void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Load r3:r4 → xmm0
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(4));
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE2); emit_byte(e, 0x20);
    emit_byte(e, 0x48); emit_byte(e, 0x09); emit_byte(e, 0xD0);
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    // Load r5 (guest pointer), bounds check (store 8 bytes), convert to host
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(5));
    emit_mem_access_check(ctx, RAX, 8, EXIT_FAULT_STORE, true, 0, 0);
    emit_mov_r64_r64(e, RDI, R14);
    // add rdi, rax  →  48 01 C7
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, 0xC7);

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    // movq rax, xmm0
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE8); emit_byte(e, 0x20);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(2), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// double fn(double, int*) — SIG_F64_F64_IPTR (frexp)
// Guest: r3:r4=x, r5=guest_ptr → r1:r2=result, *ptr written
static bool emit_native_math_f64_iptr(translate_ctx_t *ctx, translated_block_t *block,
                                       void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Same as f64_dptr — pointer type doesn't matter for the call
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(4));
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE2); emit_byte(e, 0x20);
    emit_byte(e, 0x48); emit_byte(e, 0x09); emit_byte(e, 0xD0);
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(5));
    emit_mem_access_check(ctx, RAX, 4, EXIT_FAULT_STORE, true, 0, 0);
    emit_mov_r64_r64(e, RDI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, 0xC7);

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE8); emit_byte(e, 0x20);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(2), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// float fn(float, float*) — SIG_F32_F32_FPTR (modff)
// Guest: r3=float, r4=guest_ptr → r1=result, *ptr written
static bool emit_native_math_f32_fptr(translate_ctx_t *ctx, translated_block_t *block,
                                       void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Load r3 → xmm0
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    // Load r4 (guest pointer), bounds check (store 4 bytes) → host pointer in rdi
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(4));
    emit_mem_access_check(ctx, RAX, 4, EXIT_FAULT_STORE, true, 0, 0);
    emit_mov_r64_r64(e, RDI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, 0xC7);

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    // movd eax, xmm0
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// float fn(float, int*) — SIG_F32_F32_IPTR2 (frexpf)
// Guest: r3=float, r4=guest_ptr → r1=result, *ptr written
static bool emit_native_math_f32_iptr(translate_ctx_t *ctx, translated_block_t *block,
                                       void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(4));
    emit_mem_access_check(ctx, RAX, 4, EXIT_FAULT_STORE, true, 0, 0);
    emit_mov_r64_r64(e, RDI, R14);
    emit_byte(e, 0x48); emit_byte(e, 0x01); emit_byte(e, 0xC7);

    emit_push_r64(e, RAX);
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RAX);

    emit_byte(e, 0x66); emit_byte(e, 0x0F); emit_byte(e, 0x7E); emit_byte(e, 0xC0);
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// int fn(double) — SIG_I32_F64 (isnan, isinf, isfinite)
// Guest: r3:r4=double → r1=int result
static bool emit_native_math_i32_f64(translate_ctx_t *ctx, translated_block_t *block,
                                      void *host_fn) {
    emit_ctx_t *e = &ctx->emit;

    // Load r3:r4 → xmm0
    emit_mov_r32_m32(e, RAX, RBP, GUEST_REG_OFFSET(3));
    emit_mov_r32_m32(e, RDX, RBP, GUEST_REG_OFFSET(4));
    emit_byte(e, 0x48); emit_byte(e, 0xC1); emit_byte(e, 0xE2); emit_byte(e, 0x20);
    emit_byte(e, 0x48); emit_byte(e, 0x09); emit_byte(e, 0xD0);
    emit_byte(e, 0x66); emit_byte(e, 0x48); emit_byte(e, 0x0F); emit_byte(e, 0x6E); emit_byte(e, 0xC0);

    emit_push_r64(e, RCX);  // align stack (use RCX, not RAX — return value is in EAX)
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)host_fn);
    emit_call_r64(e, RAX);
    emit_pop_r64(e, RCX);  // restore stack alignment

    // Result is in eax (int), store to guest r1
    emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(1), RAX);

    emit_intrinsic_return(ctx);
    block->flags |= BLOCK_FLAG_INDIRECT | BLOCK_FLAG_RETURN;
    block->guest_size = 4;
    return !e->overflow;
}

// Dispatch to the correct math emitter based on signature type
static bool emit_native_math_stub(translate_ctx_t *ctx, translated_block_t *block,
                                   void *host_fn, uint8_t sig) {
    switch (sig) {
        case SIG_F32_F32:      return emit_native_math_f32_unary(ctx, block, host_fn);
        case SIG_F64_F64:      return emit_native_math_f64_unary(ctx, block, host_fn);
        case SIG_F32_F32_F32:  return emit_native_math_f32_binary(ctx, block, host_fn);
        case SIG_F64_F64_F64:  return emit_native_math_f64_binary(ctx, block, host_fn);
        case SIG_F64_F64_I32:  return emit_native_math_f64_i32(ctx, block, host_fn);
        case SIG_F32_F32_I32:  return emit_native_math_f32_i32(ctx, block, host_fn);
        case SIG_F64_F64_DPTR: return emit_native_math_f64_dptr(ctx, block, host_fn);
        case SIG_F64_F64_IPTR: return emit_native_math_f64_iptr(ctx, block, host_fn);
        case SIG_F32_F32_FPTR: return emit_native_math_f32_fptr(ctx, block, host_fn);
        case SIG_F32_F32_IPTR2:return emit_native_math_f32_iptr(ctx, block, host_fn);
        case SIG_I32_F64:      return emit_native_math_i32_f64(ctx, block, host_fn);
        default: return false;
    }
}

/* Capacity from the ALIGNED start, not from code_buffer_used:
 * cache_get_code_ptr rounds up, so the difference (up to 15 bytes)
 * was capacity the emitter did not have (GitHub issue 63). */
static size_t cache_emit_capacity(block_cache_t *cache, uint8_t *code_start) {
    return cache->code_buffer_size - (size_t)(code_start - cache->code_buffer);
}

// The function tier's counters (translate.h).  rax holds nothing between
// guest instructions, nor do the flags.  What happens at zero is put after
// the block, with the registers that differ from cr as they were here.
uint32_t *(*dbt_ftier_count_at)(uint32_t pc);
uint32_t *(*dbt_ftier_count_in)(uint32_t pc);
uint32_t dbt_ftier_wanted;
static struct { size_t site; uint32_t pc; int8_t store[REG_ALLOC_SLOTS]; } ftier_out[MAX_BLOCK_INSTS + 1];
static int ftier_nout;

static void emit_ftier_count(translate_ctx_t *ctx, uint32_t *ctr, uint32_t pc) {
    emit_ctx_t *e = &ctx->emit;
    if (ftier_nout > MAX_BLOCK_INSTS) return;
    flush_pending_cond(ctx);                    // on both paths, as a loop head does
    emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)ctr);     // ten bytes: dbt_ftier_patch_entry
    emit_byte(e, 0x83); emit_byte(e, MODRM(0, 5, RAX)); emit_byte(e, 1);    // sub dword [rax], 1
    emit_je_rel32(e, 0);
    ftier_out[ftier_nout].site = emit_offset(e) - 4;
    ftier_out[ftier_nout].pc = pc;
    for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
        int8_t g = ctx->reg_cache_enabled ? ctx->reg_alloc[i].guest_reg : -1;
        // those dirty, and those a loop in the block writes, as the
        // deferred exits have it
        bool store = g > 0 && (ctx->reg_alloc[i].dirty || (ctx->loop_written_regs & (1u << (uint8_t)g)));
        ftier_out[ftier_nout].store[i] = store ? g : -1;
    }
    ftier_nout++;
}
static void emit_ftier_outs(translate_ctx_t *ctx) {
    emit_ctx_t *e = &ctx->emit;
    for (int k = 0; k < ftier_nout; k++) {
        emit_patch_rel32(e, ftier_out[k].site, emit_offset(e));
        for (int i = 0; i < REG_ALLOC_SLOTS; i++)
            if (ftier_out[k].store[i] > 0)
                emit_mov_m32_r32(e, RBP, GUEST_REG_OFFSET(ftier_out[k].store[i]), reg_alloc_hosts[i]);
        emit_mov_r64_imm64(e, RAX, (uint64_t)(uintptr_t)&dbt_ftier_wanted);
        emit_mov_m32_imm32(e, RAX, 0, 1);
        emit_mov_m32_imm32(e, RBP, CPU_PC_OFFSET, ftier_out[k].pc);
        emit_mov_m32_imm32(e, RBP, CPU_EXIT_REASON_OFFSET, EXIT_INDIRECT);
        emit_ret(e);
    }
    ftier_nout = 0;
}

// Check if guest_pc matches a known intrinsic and emit native stub
// Returns the block if handled, NULL if not an intrinsic
static translated_block_t *try_emit_intrinsic(translate_ctx_t *ctx, uint32_t guest_pc) {
    // A stub's fault is reported at ctx->guest_pc: the routine's entry.
    // Unset, it was whatever the last translation left there, which was
    // the call that reached the routine only by luck (DBT-35).
    ctx->guest_pc = guest_pc;
    dbt_cpu_state_t *cpu = ctx->cpu;
    if (!cpu->intrinsics_enabled) return NULL;

    bool (*emitter)(translate_ctx_t *, translated_block_t *) = NULL;
    bool is_memmove = false;
    int hook = dbt_hook_at(cpu, guest_pc);

    // Early exit: intrinsics are always in the low (code) region.
    // Stack is at 0x0Fxxxxxx, Heap usually starts at 0x004xxxxx.
    // Most intrinsics are in the low 64KB or similar.
    if (hook < 0 && guest_pc > 0x00100000) return NULL;

    if (hook >= 0) {
        // a hook: emit_hook_stub
    } else if (cpu->intrinsic_memcpy && guest_pc == cpu->intrinsic_memcpy) {
        // Will use emit_native_memcpy_stub with is_memmove=false
    } else if (cpu->intrinsic_memset && guest_pc == cpu->intrinsic_memset) {
        emitter = emit_native_memset_stub;
    } else if (cpu->intrinsic_memmove && guest_pc == cpu->intrinsic_memmove) {
        is_memmove = true;
    } else if (cpu->intrinsic_strlen && guest_pc == cpu->intrinsic_strlen) {
        emitter = emit_native_strlen_stub;
    } else if (cpu->intrinsic_memswap && guest_pc == cpu->intrinsic_memswap) {
        emitter = emit_native_memswap_stub;
    } else if (cpu->intrinsic_memcmp && guest_pc == cpu->intrinsic_memcmp) {
        emitter = emit_native_memcmp_stub;
    } else if (cpu->intrinsic_memchr && guest_pc == cpu->intrinsic_memchr) {
        emitter = emit_native_memchr_stub;
    } else {
        // Check math intercept table
        void *math_fn = NULL;
        uint8_t math_sig = 0;
        for (int i = 0; i < cpu->num_intercepts; i++) {
            if (cpu->intercepts[i].guest_addr == guest_pc) {
                math_fn = cpu->intercepts[i].host_fn;
                math_sig = cpu->intercepts[i].sig;
                break;
            }
        }
        if (!math_fn) return NULL;

        // Emit math stub
        block_cache_t *cache = ctx->cache;
        if (!cache) return NULL;

        translated_block_t *block = cache_alloc_block(cache, guest_pc);
        if (!block) {
            cache_flush(cache);
            block = cache_alloc_block(cache, guest_pc);
            if (!block) return NULL;
        }

        uint8_t *code_start = cache_get_code_ptr(cache);
        if (!code_start) {
            cache_flush(cache);
            block = cache_alloc_block(cache, guest_pc);
            code_start = cache_get_code_ptr(cache);
            if (!code_start || !block) return NULL;
        }

        emit_ctx_t *e = &ctx->emit;
        emit_init(e, code_start, cache_emit_capacity(cache, code_start));
        memset(block, 0, sizeof(*block));
        block->guest_pc = guest_pc;
        block->host_code = code_start;

        bool saved_rc = ctx->reg_cache_enabled;
        bool saved_pw = ctx->pending_write.valid;
        bool saved_pc = ctx->pending_cond.valid;
        ctx->reg_cache_enabled = false;
        ctx->pending_write.valid = false;
        ctx->pending_cond.valid = false;
        bool ok = emit_native_math_stub(ctx, block, math_fn, math_sig);
        ctx->reg_cache_enabled = saved_rc;
        ctx->pending_write.valid = saved_pw;
        ctx->pending_cond.valid = saved_pc;
        if (!ok) return NULL;
        /* Truncated stub: decline so the caller falls through to a
         * normal translation of the same PC (GitHub issue 63). */
        if (e->overflow) return NULL;

        native_stub_count++;
        block->host_size = emit_offset(e);
        cache_commit_code(cache, block->host_size);
        cache_insert(cache, block);
        cache_chain_incoming(cache, block);
        return block;
    }

    block_cache_t *cache = ctx->cache;
    if (!cache) return NULL;

    uint8_t *kept = NULL;
    if (hook >= 0 && cpu->hooks[hook].tier_fn) {
        bool rc = ctx->reg_cache_enabled, pc = ctx->pending_cond.valid;
        ctx->reg_cache_enabled = false;
        ctx->pending_cond.valid = false;
        kept = tier_stub(ctx, hook, true);
        ctx->reg_cache_enabled = rc;
        ctx->pending_cond.valid = pc;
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

    // Initialize
    emit_ctx_t *e = &ctx->emit;
    emit_init(e, code_start, cache_emit_capacity(cache, code_start));
    memset(block, 0, sizeof(*block));
    block->guest_pc = guest_pc;
    block->host_code = code_start;

    bool saved_rc = ctx->reg_cache_enabled;
    bool saved_pw = ctx->pending_write.valid;
    bool saved_pc = ctx->pending_cond.valid;
    ctx->reg_cache_enabled = false;
    ctx->pending_write.valid = false;
    ctx->pending_cond.valid = false;

    bool ok;
    if (hook >= 0) {
        ok = emit_hook_stub(ctx, block, hook);
    } else if (emitter) {
        ok = emitter(ctx, block);
    } else {
        ok = emit_native_memcpy_stub(ctx, block, is_memmove);
    }
    ctx->reg_cache_enabled = saved_rc;
    ctx->pending_write.valid = saved_pw;
    ctx->pending_cond.valid = saved_pc;

    if (!ok) return NULL;
    /* Truncated stub: decline so the caller falls through to a
     * normal translation of the same PC (GitHub issue 63). */
    if (e->overflow) return NULL;

    native_stub_count++;
    block->host_size = emit_offset(e);
    cache_commit_code(cache, block->host_size);
    cache_insert(cache, block);
    cache_chain_incoming(cache, block);

    return block;
}

// A function the tier has translated since its entry block was: that
// block's first instruction (its counter) becomes a jump to a hook stub, so
// every way in goes to the tier (translate_a64.c)
bool dbt_ftier_patch_entry(translate_ctx_t *ctx, uint32_t pc) {
    block_cache_t *cache = ctx->cache;
    int hook = dbt_hook_at(ctx->cpu, pc);
    if (!cache || hook < 0) return false;
    translated_block_t *old = cache_lookup(cache, pc);
    if (!old || !(old->flags & BLOCK_FLAG_FTCOUNT)) return false;
    ctx->guest_pc = pc;
    bool saved_rc = ctx->reg_cache_enabled, saved_pc = ctx->pending_cond.valid;
    ctx->reg_cache_enabled = false;
    ctx->pending_cond.valid = false;
    uint8_t *code = tier_stub(ctx, hook, false);            // (a flush would take `old')
    ctx->reg_cache_enabled = saved_rc;
    ctx->pending_cond.valid = saved_pc;
    if (!code) return false;
    uint8_t *at = (uint8_t *)old->host_code;
    int32_t d = (int32_t)(code - (at + 5));
    at[0] = 0xE9;                                           // jmp stub
    memcpy(at + 1, &d, 4);
    old->flags &= ~(uint32_t)BLOCK_FLAG_FTCOUNT;
    return true;
}

// ============================================================================
// Stage 2: Cached block translation
// ============================================================================

translated_block_t *translate_block_cached(translate_ctx_t *ctx, uint32_t guest_pc) {
    dbt_cpu_state_t *cpu = ctx->cpu;
    block_cache_t *cache = ctx->cache;
    emit_ctx_t *e = &ctx->emit;
    bool saved_superblock_enabled = ctx->superblock_enabled;
    bool forced_no_superblock = false;
    bool overflow_retry = false;

    if (!cache) {
        fprintf(stderr, "DBT: translate_block_cached called without cache!\n");
        return NULL;
    }

    // Flush if hash table is too full (prevents infinite loop in linear probing)
    if (cache_needs_flush(cache)) {
        cache_flush(cache);
    }

    // Flush if the remaining code buffer cannot hold a worst-case block, so the
    // emitter cannot overflow mid-block near the end of the buffer.
    if ((uint64_t)cache->code_buffer_used + DBT_MAX_BLOCK_HOST_BYTES >
        cache->code_buffer_size) {
        cache_flush(cache);
    }

    // Check for intrinsic recognition before normal translation
    translated_block_t *intrinsic_block = try_emit_intrinsic(ctx, guest_pc);
    if (intrinsic_block) {
        return intrinsic_block;
    }

    // Allocate block metadata
    translated_block_t *block = cache_alloc_block(cache, guest_pc);
    if (!block) {
        // Cache full - flush and retry
        cache_flush(cache);
        block = cache_alloc_block(cache, guest_pc);
        if (!block) {
            fprintf(stderr, "DBT: Failed to allocate block after flush!\n");
            return NULL;
        }
    }

    // Get code buffer pointer
    uint8_t *code_start = cache_get_code_ptr(cache);
    if (!code_start) {
        // Code buffer full - flush and retry
        cache_flush(cache);
        block = cache_alloc_block(cache, guest_pc);
        code_start = cache_get_code_ptr(cache);
        if (!code_start || !block) {
            fprintf(stderr, "DBT: Failed to allocate code buffer after flush!\n");
            return NULL;
        }
    }

retry_translate:
    // Initialize emitter to write into cache code buffer
    emit_init(e, code_start, cache_emit_capacity(cache, code_start));
    e->trace_enabled = emit_trace_enabled &&
                       (!emit_trace_pc_has_filter || emit_trace_pc == guest_pc);
    e->trace_tag = NULL;

    // Reset block metadata before translation
    memset(block, 0, sizeof(*block));
    block->guest_pc = guest_pc;
    block->host_code = code_start;

    // Set up translation context
    translate_reset_for_block(ctx, guest_pc);
    ctx->block = block;
    ctx->exit_idx = 0;

    // ================================================================
    // Stage 4: reg-alloc prologue and instruction-by-instruction translation
    // ================================================================
    if (ctx->reg_cache_enabled) {
        reg_alloc_prescan(ctx, guest_pc);
        // No prologue — LRU demand-driven: registers loaded on first use
    }

    ftier_nout = 0;
    if (dbt_ftier_count_at) {                   // a function's entry: its first instruction
        uint32_t *ctr = dbt_ftier_count_at(guest_pc);
        if (ctr) block->flags |= BLOCK_FLAG_FTCOUNT;
        else ctr = dbt_ftier_count_in(guest_pc);          // or a loop head
        if (ctr) emit_ftier_count(ctx, ctr, guest_pc);
    }

    if (DBT_TRACE) {
        fprintf(stderr, "DBT: Translating block at PC=0x%08X (cached)\n", guest_pc);
    }

    // Translate the block (same logic as Stage 1)
    ctx->divrem.valid = false;
    while (ctx->inst_count < MAX_BLOCK_INSTS) {
        if (ctx->guest_pc >= cpu->code_limit ||
            (cpu->code_limit - ctx->guest_pc) < 4) {
            emit_exit_with_info(ctx, EXIT_FAULT_FETCH, ctx->guest_pc, ctx->guest_pc);
            goto cached_block_done;
        }
        if (cpu->align_traps_enabled && (ctx->guest_pc & 3u) != 0) {
            emit_exit_with_info(ctx, EXIT_FAULT_FETCH, ctx->guest_pc, ctx->guest_pc);
            goto cached_block_done;
        }

        // Back-edge target: same zero-cost loop optimization as main loop
        if (is_backedge_target(ctx, ctx->guest_pc)) {
        
            const_prop_reset(ctx);
            bounds_elim_reset(ctx);
            if (ctx->reg_cache_enabled) {
                rc_flush(ctx);

                // Pre-warm loop registers (same as main translate loop)
                uint32_t loop_regs = ctx->loop_used_regs;
                for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
                    int gr = ctx->reg_alloc[i].guest_reg;
                    if (gr > 0 && !(loop_regs & (1u << gr))) {
                        ctx->reg_alloc_map[gr] = -1;
                        ctx->reg_alloc[i].guest_reg = -1;
                        ctx->reg_alloc[i].dirty = false;
                    }
                }
                uint32_t warm = loop_regs;
                for (int r = 1; r < 32 && warm; r++) {
                    if (warm & (1u << r)) {
                        warm &= ~(1u << r);
                        if (rc_find(ctx, r) < 0) {
                            int slot = rc_alloc(ctx);
                            ctx->reg_alloc[slot].guest_reg = (int8_t)r;
                            ctx->reg_alloc[slot].dirty = false;
                            ctx->reg_alloc[slot].last_use = ++ctx->rc_clock;
                            ctx->reg_alloc_map[r] = (int8_t)slot;
                            emit_mov_r32_m32(e, reg_alloc_hosts[slot], RBP,
                                             GUEST_REG_OFFSET(r));
                        }
                    }
                }

                for (int i = 0; i < REG_ALLOC_SLOTS; i++) {
                    ctx->backedge_snapshot[i].guest_reg = ctx->reg_alloc[i].guest_reg;
                    ctx->backedge_snapshot[i].dirty = ctx->reg_alloc[i].dirty;
                }
                memcpy(ctx->backedge_snapshot_map, ctx->reg_alloc_map,
                       sizeof(ctx->backedge_snapshot_map));
                ctx->backedge_snapshot_valid = true;
                ctx->backedge_snapshot_pc = ctx->guest_pc;
            } else {
                rc_flush(ctx);
                reg_alloc_reset(ctx);
            }
        }

        // Record guest PC → host offset for in-block back-edge optimization.
        // For back-edge targets with pre-warm, this is AFTER the loads.
        if (ctx->pc_map_count < MAX_BLOCK_INSTS) {
            ctx->pc_map[ctx->pc_map_count].guest_pc = ctx->guest_pc;
            ctx->pc_map[ctx->pc_map_count].host_offset = emit_offset(e);
            ctx->pc_map_count++;
        }

        if (dbt_ftier_count_at) {               // an entry inside the block, or a loop head
            uint32_t *ctr = ctx->guest_pc != guest_pc ? dbt_ftier_count_at(ctx->guest_pc) : NULL;
            if (!ctr && (ctx->guest_pc != guest_pc || is_backedge_target(ctx, ctx->guest_pc)))
                ctr = dbt_ftier_count_in(ctx->guest_pc);
            if (ctr) emit_ftier_count(ctx, ctr, ctx->guest_pc);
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

        if (RC_TRACE) {
            fprintf(stderr, "  [%d] PC=0x%08X: op=0x%02X rd=%d rs1=%d rs2=%d imm=%d\n",
                    ctx->inst_count, ctx->guest_pc, inst.opcode,
                    inst.rd, inst.rs1, inst.rs2, inst.imm);
        }

        // Track instruction index for dead temporary elimination
        ctx->current_inst_idx = ctx->inst_count;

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

            // Floating-point f32 (inline SSE)
            case OP_FADD_S: case OP_FSUB_S: case OP_FMUL_S: case OP_FDIV_S:
                translate_fp_f32_arith(ctx, inst.opcode, inst.rd, inst.rs1, inst.rs2);
                break;
            case OP_FSQRT_S:
                translate_fp_f32_sqrt(ctx, inst.rd, inst.rs1);
                break;
            case OP_FEQ_S: case OP_FLT_S: case OP_FLE_S:
                translate_fp_f32_cmp(ctx, inst.opcode, inst.rd, inst.rs1, inst.rs2);
                break;
            case OP_FNEG_S:
                translate_fp_f32_neg(ctx, inst.rd, inst.rs1);
                break;
            case OP_FABS_S:
                translate_fp_f32_abs(ctx, inst.rd, inst.rs1);
                break;
            case OP_FCVT_W_S:
                translate_fp_f32_cvt_w_s(ctx, inst.rd, inst.rs1);
                break;
            case OP_FCVT_WU_S:
                translate_fp_f32_cvt_wu_s(ctx, inst.rd, inst.rs1);
                break;
            case OP_FCVT_S_W:
                translate_fp_f32_cvt_s_w(ctx, inst.rd, inst.rs1);
                break;
            case OP_FCVT_S_WU:
                translate_fp_f32_cvt_s_wu(ctx, inst.rd, inst.rs1);
                break;

            // Floating-point f64/cross-format (helper call fallback)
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
            case OP_JAL: {
                uint32_t target_pc = ctx->guest_pc + inst.imm;
                // Inline unconditional jumps (JAL r0 = pure jump, no link)
                if (inst.rd == 0 &&
                    target_pc > ctx->guest_pc &&
                    target_pc < cpu->code_limit &&
                    ctx->inst_count < MAX_BLOCK_INSTS - 4) {

                    ctx->guest_pc = target_pc;
                    ctx->inst_count++;
                    continue;
                }
                translate_jal(ctx, inst.rd, inst.imm);
                goto cached_block_done;
            }

            case OP_JALR:
                translate_jalr(ctx, inst.rd, inst.rs1, inst.imm);
                goto cached_block_done;

            case OP_BEQ:
                if (translate_beq(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto cached_block_done;
                continue;  // Superblock extended - skip increment (already done)

            case OP_BNE:
                if (translate_bne(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto cached_block_done;
                continue;

            case OP_BLT:
                if (translate_blt(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto cached_block_done;
                continue;

            case OP_BGE:
                if (translate_bge(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto cached_block_done;
                continue;

            case OP_BLTU:
                if (translate_bltu(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto cached_block_done;
                continue;

            case OP_BGEU:
                if (translate_bgeu(ctx, inst.rs1, inst.rs2, inst.imm))
                    goto cached_block_done;
                continue;

            // Special (block-ending)
            case OP_HALT:
                translate_halt(ctx);
                goto cached_block_done;

            case OP_DEBUG:
                translate_debug(ctx, inst.rs1);
                goto cached_block_done;

            case OP_YIELD:
                translate_yield(ctx);
                goto cached_block_done;

            case OP_ASSERT_EQ:
                translate_assert_eq(ctx, inst.rs1, inst.rs2);
                // ASSERT_EQ doesn't end block on success
                break;

            case OP_NOP:
                translate_nop(ctx);
                break;

            default:
                // Illegal opcode: a fault when executed (SPEC.md 4.6), not when translated
                emit_exit(ctx, EXIT_ILLEGAL, ctx->guest_pc);
                goto cached_block_done;
        }

        ctx->guest_pc += 4;
        ctx->inst_count++;
    }

    // Reached max instructions - exit with block end
    emit_exit_chained(ctx, ctx->guest_pc, ctx->exit_idx++);

cached_block_done:
    // Emit deferred (out-of-line) side exit cold stubs after the hot path
    if (ctx->deferred_exit_count > 0) {
        emit_deferred_side_exits(ctx);
    }
    if (ftier_nout) emit_ftier_outs(ctx);

    if (ctx->block) {
        ctx->block->reg_cache_hits = ctx->reg_cache_hits;
        ctx->block->reg_cache_misses = ctx->reg_cache_misses;
    }
    // Finalize block
    block->guest_size = (ctx->guest_pc - ctx->block_start_pc) + 4;
    block->host_size = emit_offset(e);

    // Code-buffer overflow guard: if the emitter ran past the remaining buffer,
    // host_size exceeds the buffer and the block is truncated. Do NOT peephole,
    // commit, or execute it. Flush once to reclaim the whole buffer and retry;
    // if it still doesn't fit, the block is larger than the entire buffer — bail.
    if (e->overflow) {
        if (!overflow_retry) {
            overflow_retry = true;
            cache_flush(cache);
            block = cache_alloc_block(cache, guest_pc);
            code_start = cache_get_code_ptr(cache);
            if (!block || !code_start) {
                fprintf(stderr, "DBT: alloc failed after code-buffer overflow flush\n");
                return NULL;
            }
            goto retry_translate;
        }
        fprintf(stderr,
                "DBT: block at PC=0x%08X does not fit in code buffer; aborting\n",
                guest_pc);
        return NULL;
    }

    if (ctx->peephole_enabled && block->host_size > 0) {
        size_t hits = peephole_optimize_x64(block->host_code, block->host_size, block->guest_pc);
        if (hits > 0) {
            cache->peephole_hits += hits;
            if (dbt_nop_compact_enabled()) {
                // Compact NOPs out of the code
                size_t new_size = nop_compact_x64(block->host_code, block->host_size, block);
                block->host_size = (uint32_t)new_size;
            }
        }
    }

    bool unsigned_side_exits_enabled =
        (stage5_side_exit_mode() >= STAGE5_SIDE_EXIT_MODE_EQNE_U) &&
        (stage5_side_exit_unsigned_mode() != STAGE5_SIDE_EXIT_UNSIGNED_NONE);
    bool avoid_backedge_extend_effective =
        ctx->avoid_backedge_extend || unsigned_side_exits_enabled;

    if (avoid_backedge_extend_effective && ctx->superblock_enabled &&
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
            if (unsigned_side_exits_enabled) {
            }
            forced_no_superblock = true;
            ctx->superblock_enabled = false;
            ctx->superblock_depth = 0;
            goto retry_translate;
        }
    }

    if (ctx->side_exit_emitted > 0) {
        cache->superblock_count++;
        cache->side_exit_emitted += ctx->side_exit_emitted;
        cache->superblock_guest_bytes_total += block->guest_size;
        cache->superblock_host_bytes_total += block->host_size;
        cache->superblock_inst_total += (uint64_t)(block->guest_size / 4);
    }

    if (ctx->side_exit_emitted > 0) {
        uint32_t stored_side_exits = (ctx->side_exit_emitted > MAX_BLOCK_EXITS)
            ? MAX_BLOCK_EXITS
            : (uint32_t)ctx->side_exit_emitted;
        block->side_exit_count = (uint8_t)stored_side_exits;
        memcpy(block->side_exit_pcs,
               ctx->side_exit_pcs,
               sizeof(uint32_t) * stored_side_exits);
    } else {
        block->side_exit_count = 0;
    }
    stage5_trace_translated_block(ctx, block);
    stage5_trace_translated_block_guest_words(ctx, block);
    stage5_trace_translated_block_host_bytes(ctx, block);

    // Commit code to cache
    cache_commit_code(cache, block->host_size);

    // Optional diagnostic dump for first translated block.
    if (block->guest_pc == 0 && block->host_size > 0 &&
        getenv("SLOW32_DBT_DUMP_BLOCK0")) {
        fprintf(stderr, "=== JIT DUMP: PC=0x%08X, host_size=%u ===\n",
                block->guest_pc, block->host_size);
        uint8_t *code = (uint8_t *)block->host_code;
        for (uint32_t i = 0; i < block->host_size && i < 256; i++) {
            fprintf(stderr, "%02X ", code[i]);
            if ((i + 1) % 16 == 0) fprintf(stderr, "\n");
        }
        if (block->host_size % 16 != 0) fprintf(stderr, "\n");
        fprintf(stderr, "=== END JIT DUMP ===\n");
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

    // Insert into cache
    cache_insert(cache, block);

    // Chain any blocks that were waiting for this target
    cache_chain_incoming(cache, block);

    // Clear current block reference
    ctx->block = NULL;
    ctx->superblock_enabled = saved_superblock_enabled;

    return block;
}
