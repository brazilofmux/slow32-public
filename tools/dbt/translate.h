// SLOW-32 DBT: Block Translator
// Stage 2 - Block caching and direct chaining

#ifndef DBT_TRANSLATE_H
#define DBT_TRANSLATE_H

#include "cpu_state.h"

#ifdef __aarch64__
#include "emit_a64.h"
typedef a64_reg_t host_reg_t;
#else
#include "emit_x64.h"
typedef x64_reg_t host_reg_t;
#endif

// Forward declarations
typedef struct block_cache block_cache_t;
typedef struct translated_block translated_block_t;

// Maximum instructions per basic block
#define MAX_BLOCK_INSTS 96

#include "dbt_limits.h"

// Stage 4: Superblock limits
#define MAX_SUPERBLOCK_DEPTH 4      // Max conditional branches to extend past
#define SUPERBLOCK_PROFILE_MIN_SAMPLES 1000
#define SUPERBLOCK_TAKEN_PCT_THRESHOLD 3  // Allow extension if taken <= 3%

// Runtime-tunable thresholds (initialized from defaults above)
extern uint32_t superblock_profile_min_samples;
extern uint32_t superblock_taken_pct_threshold;
extern uint32_t cmp_branch_fusion_count;
extern uint32_t cmp_branch_fusion_carry_skipped;
extern uint32_t cbz_peephole_count;
extern uint32_t select_fusion_count;
extern uint32_t divrem_fusion_count;   // DIV/REM pairs sharing one divide (divrem.h)
extern uint32_t native_stub_count;
extern uint32_t stage5_emit_side_exits;

#define REG_ALLOC_SLOTS 8

typedef struct {
    int8_t  guest_reg;  // -1 = free
    bool    dirty;      // Value modified since load from memory?
    int     last_use;   // LRU clock for eviction
} reg_alloc_slot_t;

typedef struct {
    int8_t guest_reg;
    bool   dirty;
} backedge_snapshot_slot_t;

typedef struct {
    size_t jmp_patch_offset;    // offset of rel32 in the inline jmp to cold stub
    uint32_t target_pc;         // guest PC for this side exit
    int exit_idx;               // exit index for chaining
    uint32_t branch_pc;         // guest PC of the branch instruction
    // Snapshot of full register cache state at the point of the branch
    // (needed because superblock continuation may reassign slots)
    reg_alloc_slot_t snapshot[REG_ALLOC_SLOTS];
    // Snapshot of pending write (AArch64 compat, always false on x86-64)
    bool pending_write_valid;
    uint8_t pending_write_guest_reg;
    host_reg_t pending_write_host_reg;
    bool force_full_flush;
} deferred_exit_t;

typedef struct {
    uint8_t guest_reg;    // Which guest register
    host_reg_t host_reg;  // Which host reg holds the value (RAX/W0)
    bool valid;           // Is there a pending write?
    bool can_skip_store;  // Level 2: true if store can be skipped entirely
} pending_write_t;

// Translation context
typedef struct {
    dbt_cpu_state_t *cpu;
    emit_ctx_t emit;
    uint32_t guest_pc;          // Current guest PC being translated
    uint32_t block_start_pc;    // Start of current block
    int inst_count;             // Instructions translated so far

    // Stage 2: Block cache integration
    block_cache_t *cache;       // Block cache (NULL for Stage 1 mode)
    translated_block_t *block;  // Current block being translated
    int exit_idx;               // Current exit index for chaining

    // Stage 3: Inline indirect branch lookup
    bool inline_lookup_enabled; // Emit inline hash lookup for JALR

    // Stage 3 Phase 2: Return Address Stack
    bool ras_enabled;           // Emit RAS push/predict for calls/returns

    // Stage 4: Superblock extension
    bool superblock_enabled;    // Extend past forward conditional branches
    int superblock_depth;       // Number of branches extended past so far
    int side_exit_emitted;      // Superblock side exits emitted in this block
    bool profile_side_exits;    // Emit side-exit profile counters
    uint32_t side_exit_pcs[MAX_BLOCK_EXITS];
    bool side_exit_info_enabled; // Emit branch_pc info for diagnostics
    bool avoid_backedge_extend;  // Study-only guard: don't extend across back-edges
    bool peephole_enabled;       // Peephole optimize emitted host code
    bool strict_carry;           // Guardrail: disable carry-sensitive fusion paths

    // Stage 5: Per-block register allocation (8-slot LRU demand-driven)
    bool reg_cache_enabled;
    uint32_t reg_cache_hits;
    uint32_t reg_cache_misses;

    reg_alloc_slot_t reg_alloc[REG_ALLOC_SLOTS];
    int8_t reg_alloc_map[32];   // guest_reg -> slot index, or -1
    int rc_clock;               // LRU timestamp counter

    // Guest PC → host code offset map (for in-block back-edge loops)
    int pc_map_count;
    struct {
        uint32_t guest_pc;
        size_t   host_offset;
    } pc_map[MAX_BLOCK_INSTS];

    // Back-edge detection (from prescan): prevents stale pending write flushes
    bool has_backedge;
    uint32_t backedge_target_pc;
    uint32_t backedge_targets[MAX_BLOCK_INSTS];
    int backedge_target_count;
    uint32_t loop_written_regs; // Bitmask of registers written within the detected loop
    uint32_t loop_used_regs;    // Bitmask of all registers used (read or written) in loop

    // Back-edge cache snapshot: captures reg_alloc state at back-edge target
    // so we can detect if cache is "stable" (no evictions) across the loop body.
    // Stable → zero-cost back-edge (no flush/reload), unstable → reconciliation stub.
    backedge_snapshot_slot_t backedge_snapshot[REG_ALLOC_SLOTS];
    int8_t backedge_snapshot_map[32];
    bool backedge_snapshot_valid;
    uint32_t backedge_snapshot_pc;   // guest PC the snapshot was captured at

    // Dead temporary elimination: pending write tracker (AArch64 only)
    pending_write_t pending_write;

    // Prescan liveness (AArch64 only)
    bool dead_temp_skip[MAX_BLOCK_INSTS];
    int current_inst_idx;

    // Select-idiom fusion (both backends): the canonical branchless
    // mask-select the LLVM backend emits — C = setcc; M = sub r0, C;
    // rd = F ^ ((T ^ F) & M) — recognized in prescan and replaced at
    // the final XOR with CMP + CSEL (a64) / CMP + CMOVcc (x64).
    // See docs/plans/engine-room.md, "the idiom contract".
    #define MAX_SELECT_FUSIONS 8
    struct {
        uint32_t xor_pc;        // guest PC of the blend-final XOR
        uint8_t rd, rT, rF;     // select: rd = cond ? rT : rF
        uint8_t cmp_rs1, cmp_rs2;
        uint8_t cond;           // a64_cond_t on a64; x86 cc nibble on x64
        // Operand rematerialization (x64): when a compare operand's register
        // is clobbered before the blend XOR (regalloc reuses the setcc
        // operand's register for the mask), but its defining op was a simple
        // reg-op-imm whose source survives, recompute it at the fusion point:
        // value = src <op> imm. op 0 = read cmp_rs1/cmp_rs2 directly.
        uint8_t a_op, b_op;     // 0 = direct, else FMT_I opcode to re-apply
        uint8_t a_src, b_src;   // remat source guest register
        int32_t a_imm, b_imm;   // remat immediate
        uint8_t t_recover;      // rT holds t2 (in-place T^F): T = rT ^ rF
        // Carriers (a64): a compare operand the window destroys is copied
        // into a host register at the setcc, guest PC carry_pc.
        uint32_t carry_pc;
        uint8_t carry_a, carry_b;
        uint32_t carry_t_pc;    // T copied before the inner XOR, guest PC
        uint8_t carry_t, t_const;
        uint32_t t_imm;         // t_const: T is this constant (XORI inner)
    } select_fuse[MAX_SELECT_FUSIONS];
    int select_fuse_count;

    // DIV/REM pairing (divrem.h): a DIV and a REM of the same operands
    // share one host divide.  The first computes both; the half its
    // partner wants waits in a host register (R10 on x86-64, W12 on
    // AArch64) that no other translation touches.  `consumer` is the
    // opcode that may take it.
    struct {
        bool valid;
        uint8_t consumer;
        uint8_t rs1, rs2;
    } divrem;

    // Constant propagation: track registers with known values at translate time
    struct {
        bool valid;
        uint32_t value;
    } reg_constants[32];

    // Bounds check elimination: track validated address ranges per base register
    #define MAX_VALIDATED_RANGES 8
    struct {
        uint8_t guest_reg;   // Base guest register (0 = unused)
        uint32_t lo_offset;  // Lowest validated offset (base + lo_offset)
        uint32_t hi_end;     // Highest validated end (base + hi_end), exclusive
        bool is_store_ok;    // W^X has been checked for this range
    } validated_ranges[MAX_VALIDATED_RANGES];
    int validated_range_count;

    // Compare-Branch fusion state
    struct {
        bool valid;
        uint8_t opcode;       // Original comparison opcode (SLT, SEQ, etc.)
        uint8_t rd;           // Destination register of the comparison
        uint8_t rs1, rs2;     // Operands of the comparison
        bool rs2_is_imm;      // True if rs2 is an immediate (for SLTI, etc.)
        int32_t imm;          // Immediate value if rs2_is_imm is true
        int inst_idx;         // Instruction index where compare was deferred
    } pending_cond;

    // SUBS/ANDS-then-B.cond fusion (AArch64 only): the previously emitted ALU
    // op writes dst_guest_reg and is the last host instruction in the buffer.
    // If the next branch tests dst_guest_reg against zero, we patch the ALU's
    // S-bit (via s_bit_mask) so flags are set as a side effect, and skip the
    // explicit CMP. Validity is verified by emit_offset == host_offset + 4.
    struct {
        bool valid;
        size_t host_offset;     // Offset of the flag-settable instruction
        uint8_t dst_guest_reg;  // Guest register written by it
        uint32_t s_bit_mask;    // OR-mask to convert ALU → flag-setting form
    } pending_flags;

    // Shifted-register fold (AArch64 only): the previous SLLI/SRLI/SRAI was
    // emitted and computed dst_guest_reg = src_guest_reg <shift> imm. If the
    // very next instruction is an ALU op that reads dst_guest_reg, we can emit
    // its shifted-register variant (e.g. EOR Wd, Wn, Wm, LSL #imm) reading
    // src_guest_reg directly and recomputing the shift inline. The original
    // shift instruction stays for cache correctness but the dependency chain
    // through the shift's result is broken — it issues in parallel. Validity
    // is auto-revoked when emit_offset != host_offset_after (i.e., something
    // else was emitted between the shift and the candidate consumer).
    struct {
        bool valid;
        size_t host_offset_after;  // emit_offset right after the shift was emitted
        uint8_t dst_guest_reg;     // SLLI/SRLI/SRAI's rd
        uint8_t src_guest_reg;     // SLLI/SRLI/SRAI's rs1
        uint8_t kind;              // 0=LSL, 1=LSR, 2=ASR
        uint8_t imm;               // 0-31
    } pending_shift;

    // Out-of-line side exit stubs (deferred to end of block)
    int deferred_exit_count;
    deferred_exit_t deferred_exits[MAX_BLOCK_EXITS];

    // Temporary state used only by the narrow Stage 5 AArch64 owning path
    // when turning internal (non-side-exit) branches into real in-block jumps.
    bool     force_internal_branch;
    uint32_t internal_branch_target;       // guest PC we want to jump to
    size_t   last_internal_fixup_offset;   // byte offset of the placeholder B.cond we emitted
    uint32_t last_internal_fixup_target;   // guest PC of the target (captured when we emit the placeholder)
} translate_ctx_t;

// Translated block function signature
// x86-64: Called with rbp = &cpu, r14 = cpu->mem_base
// AArch64: Called with x20 = &cpu, x21 = cpu->mem_base
// Returns via 'ret' with exit_reason set in cpu->exit_reason
typedef void *translated_block_fn;

// Initialize translation context (Stage 1 mode - no caching)
void translate_init(translate_ctx_t *ctx, dbt_cpu_state_t *cpu);

// Initialize translation context with cache (Stage 2 mode)
void translate_init_cached(translate_ctx_t *ctx, dbt_cpu_state_t *cpu, block_cache_t *cache);

// Lightweight reset of context for translating a new block (prevents large memsets)
void translate_reset_for_block(translate_ctx_t *ctx, uint32_t guest_pc);

// Translate a basic block starting at cpu->pc (Stage 1)
// Returns pointer to executable code
translated_block_fn translate_block(translate_ctx_t *ctx);

// Translate and cache a block (Stage 2)
// Returns the translated_block_t with host code and exit info
translated_block_t *translate_block_cached(translate_ctx_t *ctx, uint32_t guest_pc);

// The function tier translating what turns hot (S32_FTIER=jit, ftier_a64.c;
// AArch64 only).  While these are set, a block counts down a function's
// counter at the function's entry and at each loop head in it; at zero it
// sets dbt_ftier_wanted and goes back to the dispatcher, which translates
// the functions that have become warm.  A function's entry block is then
// patched into its hook stub (dbt_ftier_patch_entry).
extern uint32_t *(*dbt_ftier_count_at)(uint32_t pc);   // the counter of the function that starts at pc
extern uint32_t *(*dbt_ftier_count_in)(uint32_t pc);   // the counter of the function pc is in
extern uint32_t dbt_ftier_wanted;
bool dbt_ftier_patch_entry(translate_ctx_t *ctx, uint32_t pc);

// ============================================================================
// SLOW-32 opcode definitions (from slow32.h)
// ============================================================================

#define OP_ADD    0x00
#define OP_SUB    0x01
#define OP_XOR    0x02
#define OP_OR     0x03
#define OP_AND    0x04
#define OP_SLL    0x05
#define OP_SRL    0x06
#define OP_SRA    0x07
#define OP_SLT    0x08
#define OP_SLTU   0x09
#define OP_MUL    0x0A
#define OP_MULH   0x0B
#define OP_DIV    0x0C
#define OP_REM    0x0D
#define OP_SEQ    0x0E
#define OP_SNE    0x0F
#define OP_ADDI   0x10
#define OP_ORI    0x11
#define OP_ANDI   0x12
#define OP_SLLI   0x13
#define OP_SRLI   0x14
#define OP_SRAI   0x15
#define OP_SLTI   0x16
#define OP_SLTIU  0x17
#define OP_SGT    0x18
#define OP_SGTU   0x19
#define OP_SLE    0x1A
#define OP_SLEU   0x1B
#define OP_SGE    0x1C
#define OP_SGEU   0x1D
#define OP_XORI   0x1E
#define OP_MULHU  0x1F
#define OP_LUI    0x20
#define OP_LDB    0x30
#define OP_LDH    0x31
#define OP_LDW    0x32
#define OP_LDBU   0x33
#define OP_LDHU   0x34
#define OP_STB    0x38
#define OP_STH    0x39
#define OP_STW    0x3A
#define OP_ASSERT_EQ 0x3F
#define OP_JAL    0x40
#define OP_JALR   0x41
#define OP_BEQ    0x48
#define OP_BNE    0x49
#define OP_BLT    0x4A
#define OP_BGE    0x4B
#define OP_BLTU   0x4C
#define OP_BGEU   0x4D
#define OP_NOP    0x50
#define OP_YIELD  0x51
#define OP_DEBUG  0x52
// f32 instructions
#define OP_FADD_S    0x53
#define OP_FSUB_S    0x54
#define OP_FMUL_S    0x55
#define OP_FDIV_S    0x56
#define OP_FSQRT_S   0x57
#define OP_FEQ_S     0x58
#define OP_FLT_S     0x59
#define OP_FLE_S     0x5A
#define OP_FCVT_W_S  0x5B
#define OP_FCVT_WU_S 0x5C
#define OP_FCVT_S_W  0x5D
#define OP_FCVT_S_WU 0x5E
#define OP_FNEG_S    0x5F
#define OP_FABS_S    0x60
// f64 instructions
#define OP_FADD_D    0x61
#define OP_FSUB_D    0x62
#define OP_FMUL_D    0x63
#define OP_FDIV_D    0x64
#define OP_FSQRT_D   0x65
#define OP_FEQ_D     0x66
#define OP_FLT_D     0x67
#define OP_FLE_D     0x68
#define OP_FCVT_W_D  0x69
#define OP_FCVT_WU_D 0x6A
#define OP_FCVT_D_W  0x6B
#define OP_FCVT_D_WU 0x6C
#define OP_FCVT_D_S  0x6D
#define OP_FCVT_S_D  0x6E
#define OP_FNEG_D    0x6F
#define OP_FABS_D    0x70
// float <-> int64 conversions
#define OP_FCVT_L_S  0x71
#define OP_FCVT_LU_S 0x72
#define OP_FCVT_S_L  0x73
#define OP_FCVT_S_LU 0x74
#define OP_FCVT_L_D  0x75
#define OP_FCVT_LU_D 0x76
#define OP_FCVT_D_L  0x77
#define OP_FCVT_D_LU 0x78
#define OP_HALT   0x7F

// Register pairs.  A double or a 64-bit integer is (rN, rN+1), and the
// instruction names only rN, so rN+1 is read or written without appearing
// in rd/rs1/rs2.  Every analysis that asks what an instruction reads or
// writes -- liveness, the loop-written set, def search -- must ask these
// too.  Found by regression/fuzz/isafuzz.py (2026-10-27): the a64
// dead-temporary scan skipped a store whose register an FLE.D read as the
// high half of rs2, and the loop-written set missed FABS.D's rd+1, so the
// register cache carried a stale value across the back-edge.
static inline bool op_writes_rd_pair(uint8_t op) {
    switch (op) {
        case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D:
        case OP_FSQRT_D: case OP_FCVT_D_W: case OP_FCVT_D_WU: case OP_FCVT_D_S:
        case OP_FNEG_D: case OP_FABS_D:
        case OP_FCVT_L_S: case OP_FCVT_LU_S: case OP_FCVT_L_D: case OP_FCVT_LU_D:
        case OP_FCVT_D_L: case OP_FCVT_D_LU:
            return true;
        default:
            return false;
    }
}

static inline bool op_reads_rs1_pair(uint8_t op) {
    switch (op) {
        case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D:
        case OP_FSQRT_D: case OP_FEQ_D: case OP_FLT_D: case OP_FLE_D:
        case OP_FCVT_W_D: case OP_FCVT_WU_D: case OP_FCVT_S_D:
        case OP_FNEG_D: case OP_FABS_D:
        case OP_FCVT_S_L: case OP_FCVT_S_LU: case OP_FCVT_L_D: case OP_FCVT_LU_D:
        case OP_FCVT_D_L: case OP_FCVT_D_LU:
            return true;
        default:
            return false;
    }
}

static inline bool op_reads_rs2_pair(uint8_t op) {
    switch (op) {
        case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D:
        case OP_FEQ_D: case OP_FLT_D: case OP_FLE_D:
            return true;
        default:
            return false;
    }
}

// ============================================================================
// Instruction format types
// ============================================================================

typedef enum {
    FMT_R,      // Register-register: rd, rs1, rs2
    FMT_I,      // Immediate: rd, rs1, imm12
    FMT_S,      // Store: rs1, rs2, imm12
    FMT_B,      // Branch: rs1, rs2, imm13
    FMT_U,      // Upper immediate: rd, imm20
    FMT_J,      // Jump: rd, imm21
} inst_format_t;

// Decoded instruction
typedef struct {
    uint32_t raw;
    uint8_t opcode;
    uint8_t rd;
    uint8_t rs1;
    uint8_t rs2;
    int32_t imm;
    inst_format_t format;
} decoded_inst_t;

// Decode a raw instruction word
decoded_inst_t decode_instruction(uint32_t raw);

// ============================================================================
// Individual instruction translators
// ============================================================================

// Arithmetic
void translate_add(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sub(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_addi(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);

// Logical
void translate_and(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_or(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_xor(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_andi(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_ori(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_xori(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);

// Shifts
void translate_sll(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_srl(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sra(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_slli(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_srli(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_srai(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);

// Comparisons
void translate_slt(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sltu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_seq(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sne(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sgt(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sgtu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sle(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sleu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sge(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_sgeu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_slti(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_sltiu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);

// Multiply/divide
void translate_mul(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_mulh(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_mulhu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_div(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);
void translate_rem(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, uint8_t rs2);

// Upper immediate
void translate_lui(translate_ctx_t *ctx, uint8_t rd, int32_t imm);

// Memory
void translate_ldw(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_ldh(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_ldb(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_ldhu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_ldbu(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
void translate_stw(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm);
void translate_sth(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm);
void translate_stb(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm);

// Control flow
void translate_jal(translate_ctx_t *ctx, uint8_t rd, int32_t imm);
void translate_jalr(translate_ctx_t *ctx, uint8_t rd, uint8_t rs1, int32_t imm);
// Branch functions return true if block ends, false if superblock continues
bool translate_beq(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm);
bool translate_bne(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm);
bool translate_blt(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm);
bool translate_bge(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm);
bool translate_bltu(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm);
bool translate_bgeu(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2, int32_t imm);

// Floating-point (all use helper-call fallback for now)
void translate_fp_r_type(translate_ctx_t *ctx, uint8_t opcode, uint8_t rd, uint8_t rs1, uint8_t rs2);

// Special
void translate_nop(translate_ctx_t *ctx);
void translate_halt(translate_ctx_t *ctx);
void translate_debug(translate_ctx_t *ctx, uint8_t rs1);
void translate_yield(translate_ctx_t *ctx);
void translate_assert_eq(translate_ctx_t *ctx, uint8_t rs1, uint8_t rs2);

// ============================================================================
// Helper functions
// ============================================================================

// Load guest register into host register (handles r0 = 0)
void emit_load_guest_reg(translate_ctx_t *ctx, host_reg_t dst, uint8_t guest_reg);

// Store host register to guest register (handles r0 = discard)
void emit_store_guest_reg(translate_ctx_t *ctx, uint8_t guest_reg, host_reg_t src);

// Store immediate to guest register (handles r0 = discard)
void emit_store_guest_reg_imm32(translate_ctx_t *ctx, uint8_t guest_reg, uint32_t imm);

// Emit trace control (for mapping codegen to host bytes)
void dbt_set_emit_trace(bool enabled, bool has_pc_filter, uint32_t pc);

// Emit exit sequence (set exit_reason and return)
void emit_exit(translate_ctx_t *ctx, exit_reason_t reason, uint32_t next_pc);

// Emit exit with info value (e.g., for DEBUG character)
void emit_exit_with_info(translate_ctx_t *ctx, exit_reason_t reason, uint32_t next_pc, uint32_t info);

#endif // DBT_TRANSLATE_H
