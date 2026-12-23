// SLOW-32 DBT: Main Entry Point
// Stage 4 - Superblock extension

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 199309L
#endif

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>
#include <sys/mman.h>
#include <sys/resource.h>
#include <time.h>
#include <inttypes.h>
#include <math.h>
#include <signal.h>
#include <sys/time.h>
#include <unistd.h>
#include <ucontext.h>

#include "cpu_state.h"
#include "translate.h"
#include "block_cache.h"

// Reuse components from the emulator
#include "../emulator/s32x_loader.h"
#include "../emulator/mmio_ring.h"

// Paranoid mode: lockstep shadow interpreter
#include "shadow_interp.h"
#include "hooks.h"
#include "tier.h"
#if DBT_TIER
#include <setjmp.h>
#endif

#define STAGE1_CODE_BUFFER_SIZE (64 * 1024)    // 64KB for Stage 1 translated code
#define GUEST_MEM_SIZE   (256 * 1024 * 1024)  // 256MB guest memory (must cover stack at 0x0FFFFFF0)

// Profiling accumulators (nanoseconds)
static const char *g_ftier_spec;        // the function tier asked for (main), or NULL
static bool profile_timing = false;
static uint32_t profile_sample_rate = 1000;
static uint64_t profile_translate_cycles = 0;
static uint64_t profile_exec_cycles = 0;
static uint64_t profile_tsc_start = 0;
static uint64_t profile_tsc_end = 0;
static bool profile_side_exits = false;
static bool avoid_backedge_extend = false;
static bool peephole_enabled = true;
static bool superblock_enabled = true;
static bool reg_cache_enabled = true;
static bool strict_carry_enabled = false;
static bool align_traps_enabled = false;
static bool intrinsics_disabled = false;
static bool hooks_disabled = false;     // -H: no hooks (docs/dbt-hooks.md), intrinsics still on
static bool bounds_checks_disabled = false;
static bool trace_branch_exit_enabled = false;
static int trace_branch_exit_budget = 0;
static uint32_t trace_branch_exit_pc_filter = 0;
static char trace_branch_exit_pc_filter_spec[256];
static bool trace_branch_exit_pc_filter_has_spec = false;
static bool trace_branch_exit_regs_enabled = false;
static bool trace_block_exits_enabled = false;
static int trace_block_exits_budget = 0;
static uint32_t trace_block_exits_pc = 0;
static bool trace_block_regs_enabled = false;
static int trace_block_regs_budget = 0;
static uint32_t trace_block_regs_pc = 0;
static bool trace_block_store_preview_enabled = false;
static uint32_t trace_block_store_pc = 0;
static bool trace_replay_enabled = false;
static uint32_t trace_replay_block_pc = 0;
static uint32_t trace_replay_branch_pc = 0;
static int trace_replay_budget = 0;
static bool trace_replay_pre_valid = false;
static uint32_t trace_replay_pre_block_pc = 0;
static uint32_t trace_replay_pre_regs[32];


// Paranoid mode state
static shadow_state_t paranoid_shadow;
static bool paranoid_verbose = false;
static uint32_t paranoid_pc_filter = 0;
static uint64_t paranoid_skip = 0;

// MMIO state
static mmio_ring_state_t mmio_state;
static bool mmio_initialized = false;

// Host argc/argv for passing to guest
static int host_argc = 0;
static char **host_argv = NULL;

// ============================================================================
// Signal-based probe/debugging support
// ============================================================================

#define PROBE_RING_SIZE 8

typedef struct {
    volatile sig_atomic_t flag;        // Set by SIGALRM, cleared by dispatch loop
    volatile sig_atomic_t sigint_flag; // Set by SIGINT
    uint32_t pc_ring[PROBE_RING_SIZE]; // Ring buffer for loop detection
    int ring_pos, ring_count;
    struct timespec start_time;
    int probe_interval_sec;
    int probe_count;
    bool enabled;
} dbt_probe_state_t;

static volatile dbt_cpu_state_t *g_dbt_cpu = NULL;
static dbt_probe_state_t *g_dbt_probe = NULL;
static volatile uintptr_t g_dbt_code_base = 0;
static volatile uintptr_t g_dbt_code_limit = 0;
static volatile uint32_t g_dbt_block_pc = 0;
static volatile uintptr_t g_dbt_block_code = 0;
static volatile uint32_t g_dbt_block_size = 0;

static void dbt_init_branch_trace_from_env(void) {
    static bool inited = false;
    if (inited) return;
    inited = true;

    const char *v = getenv("SLOW32_DBT_TRACE_BRANCH_EXIT");
    trace_branch_exit_enabled = (v && v[0] != '\0' && strcmp(v, "0") != 0);
    const char *rv = getenv("SLOW32_DBT_TRACE_BRANCH_REGS");
    trace_branch_exit_regs_enabled = (rv && rv[0] != '\0' && strcmp(rv, "0") != 0);
    if (trace_branch_exit_enabled) {
        const char *maxv = getenv("SLOW32_DBT_TRACE_BRANCH_EXIT_MAX");
        trace_branch_exit_budget = (maxv && maxv[0] != '\0') ? atoi(maxv) : 64;
        if (trace_branch_exit_budget < 0) trace_branch_exit_budget = 0;

        const char *pcv = getenv("SLOW32_DBT_TRACE_BRANCH_PC");
        if (pcv && pcv[0] != '\0') {
            trace_branch_exit_pc_filter = (uint32_t)strtoul(pcv, NULL, 0);
            size_t n = strlen(pcv);
            if (n >= sizeof(trace_branch_exit_pc_filter_spec)) {
                n = sizeof(trace_branch_exit_pc_filter_spec) - 1;
            }
            memcpy(trace_branch_exit_pc_filter_spec, pcv, n);
            trace_branch_exit_pc_filter_spec[n] = '\0';
            trace_branch_exit_pc_filter_has_spec = true;
        }
    }

    const char *bx = getenv("SLOW32_DBT_TRACE_BLOCK_EXITS_PC");
    if (bx && bx[0] != '\0') {
        trace_block_exits_enabled = true;
        trace_block_exits_pc = (uint32_t)strtoul(bx, NULL, 0);
        const char *bmax = getenv("SLOW32_DBT_TRACE_BLOCK_EXITS_MAX");
        trace_block_exits_budget = (bmax && bmax[0] != '\0') ? atoi(bmax) : 8;
        if (trace_block_exits_budget < 0) trace_block_exits_budget = 0;
    }

    const char *br = getenv("SLOW32_DBT_TRACE_BLOCK_REGS_PC");
    if (br && br[0] != '\0') {
        trace_block_regs_enabled = true;
        trace_block_regs_pc = (uint32_t)strtoul(br, NULL, 0);
        const char *rmax = getenv("SLOW32_DBT_TRACE_BLOCK_REGS_MAX");
        trace_block_regs_budget = (rmax && rmax[0] != '\0') ? atoi(rmax) : 8;
        if (trace_block_regs_budget < 0) trace_block_regs_budget = 0;
    }

    const char *sp = getenv("SLOW32_DBT_TRACE_BLOCK_STORE_PC");
    if (sp && sp[0] != '\0') {
        trace_block_store_preview_enabled = true;
        trace_block_store_pc = (uint32_t)strtoul(sp, NULL, 0);
    }

    const char *rb = getenv("SLOW32_DBT_TRACE_REPLAY_BLOCK_PC");
    const char *rp = getenv("SLOW32_DBT_TRACE_REPLAY_BRANCH_PC");
    if (rb && rb[0] != '\0' && rp && rp[0] != '\0') {
        trace_replay_enabled = true;
        trace_replay_block_pc = (uint32_t)strtoul(rb, NULL, 0);
        trace_replay_branch_pc = (uint32_t)strtoul(rp, NULL, 0);
        const char *rm = getenv("SLOW32_DBT_TRACE_REPLAY_MAX");
        trace_replay_budget = (rm && rm[0] != '\0') ? atoi(rm) : 32;
        if (trace_replay_budget < 0) trace_replay_budget = 0;
    }
}

static bool dbt_trace_pc_matches_filter(uint32_t pc) {
    if (!trace_branch_exit_pc_filter_has_spec) {
        return trace_branch_exit_pc_filter != 0 && pc == trace_branch_exit_pc_filter;
    }
    const char *p = trace_branch_exit_pc_filter_spec;
    while (*p) {
        while (*p == ' ' || *p == '\t' || *p == ',') p++;
        if (!*p) break;
        char *end = NULL;
        unsigned long x = strtoul(p, &end, 0);
        if (end != p) {
            if ((uint32_t)x == pc) return true;
            p = end;
            continue;
        }
        while (*p && *p != ',') p++;
    }
    return false;
}

static bool dbt_eval_branch_taken(uint8_t opcode, uint32_t rs1, uint32_t rs2) {
    switch (opcode) {
        case OP_BEQ:  return rs1 == rs2;
        case OP_BNE:  return rs1 != rs2;
        case OP_BLT:  return (int32_t)rs1 <  (int32_t)rs2;
        case OP_BGE:  return (int32_t)rs1 >= (int32_t)rs2;
        case OP_BLTU: return rs1 <  rs2;
        case OP_BGEU: return rs1 >= rs2;
        default: return false;
    }
}

typedef struct {
    bool valid;
    uint32_t addr;
    uint8_t value;
} replay_byte_t;

static void replay_store_bytes(replay_byte_t *ov, int *ov_count,
                               uint32_t addr, uint32_t value, uint32_t size) {
    if (!ov || !ov_count) return;
    for (uint32_t i = 0; i < size; i++) {
        uint8_t b = (uint8_t)((value >> (8 * i)) & 0xFFu);
        bool updated = false;
        for (int k = 0; k < *ov_count; k++) {
            if (ov[k].valid && ov[k].addr == addr + i) {
                ov[k].value = b;
                updated = true;
                break;
            }
        }
        if (!updated && *ov_count < 128) {
            ov[*ov_count].valid = true;
            ov[*ov_count].addr = addr + i;
            ov[*ov_count].value = b;
            (*ov_count)++;
        }
    }
}

static bool replay_load_u32(const dbt_cpu_state_t *cpu,
                            const replay_byte_t *ov, int ov_count,
                            uint32_t addr, uint32_t size, uint32_t *out) {
    if (!cpu || !cpu->mem_base || !out) return false;
    if (addr > cpu->mem_size || size > cpu->mem_size || addr + size > cpu->mem_size) return false;
    uint32_t v = 0;
    for (uint32_t i = 0; i < size; i++) {
        uint8_t b = cpu->mem_base[addr + i];
        for (int k = 0; k < ov_count; k++) {
            if (ov[k].valid && ov[k].addr == addr + i) {
                b = ov[k].value;
                break;
            }
        }
        v |= ((uint32_t)b) << (8 * i);
    }
    *out = v;
    return true;
}

static void dbt_trace_replay_branch(translated_block_t *block,
                                    dbt_cpu_state_t *cpu,
                                    uint32_t observed_branch_pc) {
    if (!trace_replay_enabled || trace_replay_budget == 0) return;
    if (!block || !cpu) return;
    if (!trace_replay_pre_valid) return;
    if (block->guest_pc != trace_replay_block_pc) return;
    if (trace_replay_pre_block_pc != block->guest_pc) return;

    uint32_t regs[32];
    memcpy(regs, trace_replay_pre_regs, sizeof(regs));
    replay_byte_t ov[128] = {0};
    int ov_count = 0;
    bool reached = false;
    bool ok = true;
    uint32_t expected_next = 0;
    uint8_t replay_opcode = 0;
    uint8_t replay_rs1 = 0;
    uint8_t replay_rs2 = 0;
    uint32_t replay_rs1v = 0;
    uint32_t replay_rs2v = 0;
    int32_t replay_imm = 0;
    bool replay_cond_taken = false;
    uint32_t pc = block->guest_pc;
    uint32_t block_end = block->guest_pc + block->guest_size;

    for (int steps = 0; steps < 1024; steps++) {
        if (pc < block->guest_pc || pc >= block_end) break;
        if (pc + 4 > cpu->code_limit) { ok = false; break; }
        uint32_t raw = *(uint32_t *)(cpu->mem_base + pc);
        decoded_inst_t d = decode_instruction(raw);
        uint32_t rs1 = regs[d.rs1];
        uint32_t rs2 = regs[d.rs2];
        uint32_t next_pc = pc + 4;

        switch (d.opcode) {
            case OP_ADD:  if (d.rd) regs[d.rd] = rs1 + rs2; break;
            case OP_SUB:  if (d.rd) regs[d.rd] = rs1 - rs2; break;
            case OP_XOR:  if (d.rd) regs[d.rd] = rs1 ^ rs2; break;
            case OP_OR:   if (d.rd) regs[d.rd] = rs1 | rs2; break;
            case OP_AND:  if (d.rd) regs[d.rd] = rs1 & rs2; break;
            case OP_SLL:  if (d.rd) regs[d.rd] = rs1 << (rs2 & 31); break;
            case OP_SRL:  if (d.rd) regs[d.rd] = rs1 >> (rs2 & 31); break;
            case OP_SRA:  if (d.rd) regs[d.rd] = (uint32_t)((int32_t)rs1 >> (rs2 & 31)); break;
            case OP_SLT:  if (d.rd) regs[d.rd] = ((int32_t)rs1 < (int32_t)rs2) ? 1u : 0u; break;
            case OP_SLTU: if (d.rd) regs[d.rd] = (rs1 < rs2) ? 1u : 0u; break;
            case OP_SEQ:  if (d.rd) regs[d.rd] = (rs1 == rs2) ? 1u : 0u; break;
            case OP_SNE:  if (d.rd) regs[d.rd] = (rs1 != rs2) ? 1u : 0u; break;
            case OP_SGT:  if (d.rd) regs[d.rd] = ((int32_t)rs1 > (int32_t)rs2) ? 1u : 0u; break;
            case OP_SGTU: if (d.rd) regs[d.rd] = (rs1 > rs2) ? 1u : 0u; break;
            case OP_SLE:  if (d.rd) regs[d.rd] = ((int32_t)rs1 <= (int32_t)rs2) ? 1u : 0u; break;
            case OP_SLEU: if (d.rd) regs[d.rd] = (rs1 <= rs2) ? 1u : 0u; break;
            case OP_SGE:  if (d.rd) regs[d.rd] = ((int32_t)rs1 >= (int32_t)rs2) ? 1u : 0u; break;
            case OP_SGEU: if (d.rd) regs[d.rd] = (rs1 >= rs2) ? 1u : 0u; break;
            case OP_ADDI: if (d.rd) regs[d.rd] = rs1 + (uint32_t)d.imm; break;
            case OP_ORI:  if (d.rd) regs[d.rd] = rs1 | (uint32_t)d.imm; break;
            case OP_ANDI: if (d.rd) regs[d.rd] = rs1 & (uint32_t)d.imm; break;
            case OP_XORI: if (d.rd) regs[d.rd] = rs1 ^ (uint32_t)d.imm; break;
            case OP_SLLI: if (d.rd) regs[d.rd] = rs1 << (d.imm & 31); break;
            case OP_SRLI: if (d.rd) regs[d.rd] = rs1 >> (d.imm & 31); break;
            case OP_SRAI: if (d.rd) regs[d.rd] = (uint32_t)((int32_t)rs1 >> (d.imm & 31)); break;
            case OP_SLTI: if (d.rd) regs[d.rd] = ((int32_t)rs1 < d.imm) ? 1u : 0u; break;
            case OP_SLTIU:if (d.rd) regs[d.rd] = (rs1 < (uint32_t)d.imm) ? 1u : 0u; break;
            case OP_LUI:  if (d.rd) regs[d.rd] = (uint32_t)d.imm; break;
            case OP_LDB: {
                uint32_t v = 0; if (!replay_load_u32(cpu, ov, ov_count, rs1 + (uint32_t)d.imm, 1, &v)) { ok = false; break; }
                if (d.rd) regs[d.rd] = (uint32_t)(int32_t)(int8_t)(v & 0xFFu);
                break;
            }
            case OP_LDBU: {
                uint32_t v = 0; if (!replay_load_u32(cpu, ov, ov_count, rs1 + (uint32_t)d.imm, 1, &v)) { ok = false; break; }
                if (d.rd) regs[d.rd] = v & 0xFFu;
                break;
            }
            case OP_LDH: {
                uint32_t v = 0; if (!replay_load_u32(cpu, ov, ov_count, rs1 + (uint32_t)d.imm, 2, &v)) { ok = false; break; }
                if (d.rd) regs[d.rd] = (uint32_t)(int32_t)(int16_t)(v & 0xFFFFu);
                break;
            }
            case OP_LDHU: {
                uint32_t v = 0; if (!replay_load_u32(cpu, ov, ov_count, rs1 + (uint32_t)d.imm, 2, &v)) { ok = false; break; }
                if (d.rd) regs[d.rd] = v & 0xFFFFu;
                break;
            }
            case OP_LDW: {
                uint32_t v = 0; if (!replay_load_u32(cpu, ov, ov_count, rs1 + (uint32_t)d.imm, 4, &v)) { ok = false; break; }
                if (d.rd) regs[d.rd] = v;
                break;
            }
            case OP_STB:
                replay_store_bytes(ov, &ov_count, rs1 + (uint32_t)d.imm, rs2, 1);
                break;
            case OP_STH:
                replay_store_bytes(ov, &ov_count, rs1 + (uint32_t)d.imm, rs2, 2);
                break;
            case OP_STW:
                replay_store_bytes(ov, &ov_count, rs1 + (uint32_t)d.imm, rs2, 4);
                break;
            case OP_BEQ:  if (rs1 == rs2) next_pc = next_pc + (uint32_t)d.imm; break;
            case OP_BNE:  if (rs1 != rs2) next_pc = next_pc + (uint32_t)d.imm; break;
            case OP_BLT:  if ((int32_t)rs1 <  (int32_t)rs2) next_pc = next_pc + (uint32_t)d.imm; break;
            case OP_BGE:  if ((int32_t)rs1 >= (int32_t)rs2) next_pc = next_pc + (uint32_t)d.imm; break;
            case OP_BLTU: if (rs1 <  rs2) next_pc = next_pc + (uint32_t)d.imm; break;
            case OP_BGEU: if (rs1 >= rs2) next_pc = next_pc + (uint32_t)d.imm; break;
            case OP_NOP: break;
            case OP_DEBUG:
            case OP_YIELD:
            case OP_HALT:
            case OP_JAL:
            case OP_JALR:
            default:
                ok = false;
                break;
        }
        regs[0] = 0;
        if (!ok) break;
        if (pc == trace_replay_branch_pc) {
            reached = true;
            expected_next = next_pc;
            replay_opcode = d.opcode;
            replay_rs1 = d.rs1;
            replay_rs2 = d.rs2;
            replay_rs1v = rs1;
            replay_rs2v = rs2;
            replay_imm = d.imm;
            replay_cond_taken = dbt_eval_branch_taken(d.opcode, rs1, rs2);
            break;
        }
        pc = next_pc;
    }

    if (!reached && observed_branch_pc == trace_replay_branch_pc) {
        // We still want a line if runtime exited at the target branch.
        expected_next = 0;
    }
    bool observed_at_target = (observed_branch_pc == trace_replay_branch_pc);
    bool match = reached && observed_at_target && (expected_next == cpu->pc);
    fprintf(stderr,
            "dbt-replay-branch block_pc=0x%08X target_branch_pc=0x%08X observed_branch_pc=0x%08X replay_ok=%u reached=%u op=0x%02X rs1=r%u(0x%08X) rs2=r%u(0x%08X) imm=%d cond_taken=%u expected_next=0x%08X observed_next=0x%08X match=%u\n",
            block->guest_pc, trace_replay_branch_pc, observed_branch_pc,
            ok ? 1u : 0u, reached ? 1u : 0u, replay_opcode,
            replay_rs1, replay_rs1v, replay_rs2, replay_rs2v,
            replay_imm, replay_cond_taken ? 1u : 0u,
            expected_next, cpu->pc, match ? 1u : 0u);
    trace_replay_budget--;
}

static void dbt_trace_branch_exit(block_cache_t *cache,
                                  translated_block_t *block,
                                  dbt_cpu_state_t *cpu) {
    (void)cache;
    if (!trace_branch_exit_enabled) return;
    if (trace_branch_exit_budget == 0) return;
    if (cpu->exit_reason != EXIT_BRANCH &&
        cpu->exit_reason != EXIT_INDIRECT &&
        cpu->exit_reason != EXIT_BLOCK_END) {
        return;
    }
    int exit_idx = -1;
    uint32_t branch_pc = 0;
    uint32_t target_pc = 0;
    if (block) {
        for (int i = 0; i < block->exit_count; i++) {
            if (block->exits[i].target_pc == cpu->pc) {
                exit_idx = i;
                branch_pc = block->exits[i].branch_pc;
                target_pc = block->exits[i].target_pc;
                break;
            }
        }
    }

    if (trace_branch_exit_pc_filter != 0) {
        bool match_next = dbt_trace_pc_matches_filter(cpu->pc);
        bool match_branch = dbt_trace_pc_matches_filter(branch_pc);
        bool match_target = dbt_trace_pc_matches_filter(target_pc);
        if (!match_next && !match_branch && !match_target) {
            return;
        }
    }

    fprintf(stderr,
            "dbt-branch-exit reason=%u next_pc=0x%08X block_pc=0x%08X exit_idx=%d branch_pc=0x%08X target_pc=0x%08X info=0x%08X\n",
            cpu->exit_reason, cpu->pc, block ? block->guest_pc : 0, exit_idx,
            branch_pc, target_pc, cpu->exit_info);
    if (trace_branch_exit_regs_enabled &&
        branch_pc != 0 &&
        branch_pc + 4 <= cpu->code_limit) {
        uint32_t raw = *(uint32_t *)(cpu->mem_base + branch_pc);
        decoded_inst_t d = decode_instruction(raw);
        if (d.opcode == OP_BEQ || d.opcode == OP_BNE ||
            d.opcode == OP_BLT || d.opcode == OP_BGE ||
            d.opcode == OP_BLTU || d.opcode == OP_BGEU) {
            uint32_t rs1v = cpu->regs[d.rs1];
            uint32_t rs2v = cpu->regs[d.rs2];
            uint32_t fall_pc = branch_pc + 4;
            uint32_t taken_pc = fall_pc + (uint32_t)d.imm;
            bool cond_taken = dbt_eval_branch_taken(d.opcode, rs1v, rs2v);
            const char *path = "other";
            if (cpu->pc == taken_pc) path = "taken";
            else if (cpu->pc == fall_pc) path = "fall";
            fprintf(stderr,
                    "dbt-branch-regs branch_pc=0x%08X op=0x%02X rs1=r%u(0x%08X) rs2=r%u(0x%08X) imm=%d cond_taken=%u next_pc=0x%08X path=%s taken_pc=0x%08X fall_pc=0x%08X\n",
                    branch_pc, d.opcode, d.rs1, rs1v, d.rs2, rs2v, d.imm,
                    cond_taken ? 1u : 0u, cpu->pc, path, taken_pc, fall_pc);
        }
    }
    dbt_trace_replay_branch(block, cpu, branch_pc);
    trace_branch_exit_budget--;
}

static void dbt_trace_block_exits(translated_block_t *block) {
    if (!trace_block_exits_enabled || !block) return;
    if (trace_block_exits_budget == 0) return;
    if (trace_block_exits_pc != 0 && block->guest_pc != trace_block_exits_pc) return;

    uint32_t guest_end = block->guest_pc + block->guest_size;
    fprintf(stderr,
            "dbt-block-exits block_pc=0x%08X block_end=0x%08X host_size=%u exits=%u side_exits=%u\n",
            block->guest_pc, guest_end, block->host_size, block->exit_count, block->side_exit_count);
    for (uint8_t i = 0; i < block->exit_count; i++) {
        bool side_owned = false;
        for (uint8_t s = 0; s < block->side_exit_count; s++) {
            if (block->side_exit_pcs[s] == block->exits[i].branch_pc) {
                side_owned = true;
                break;
            }
        }
        fprintf(stderr,
                "  exit[%u] target=0x%08X branch_pc=0x%08X chained=%u side_owned=%u\n",
                i, block->exits[i].target_pc, block->exits[i].branch_pc,
                block->exits[i].chained ? 1u : 0u, side_owned ? 1u : 0u);
    }
    for (uint8_t i = 0; i < block->side_exit_count; i++) {
        fprintf(stderr, "  side_exit_pc[%u]=0x%08X\n", i, block->side_exit_pcs[i]);
    }
    trace_block_exits_budget--;
}

static void dbt_trace_block_regs(dbt_cpu_state_t *cpu, translated_block_t *block) {
    if (!trace_block_regs_enabled || !cpu || !block) return;
    if (trace_block_regs_budget == 0) return;
    if (trace_block_regs_pc != 0 && block->guest_pc != trace_block_regs_pc) return;

    fprintf(stderr, "dbt-block-regs block_pc=0x%08X pc=0x%08X", block->guest_pc, cpu->pc);
    for (int r = 1; r < 32; r++)
        fprintf(stderr, " r%d=%08X", r, cpu->regs[r]);
    fprintf(stderr, "\n");
    if (trace_block_store_preview_enabled &&
        trace_block_store_pc != 0 &&
        trace_block_store_pc + 4 <= cpu->code_limit) {
        uint32_t raw = *(uint32_t *)(cpu->mem_base + trace_block_store_pc);
        decoded_inst_t d = decode_instruction(raw);
        if (d.opcode == OP_STB || d.opcode == OP_STH || d.opcode == OP_STW) {
            uint32_t base = cpu->regs[d.rs1];
            uint32_t src = cpu->regs[d.rs2];
            uint32_t addr = base + (uint32_t)d.imm;
            uint32_t val = src;
            uint32_t size = 4;
            if (d.opcode == OP_STB) {
                val &= 0xFFu;
                size = 1;
            } else if (d.opcode == OP_STH) {
                val &= 0xFFFFu;
                size = 2;
            }
            fprintf(stderr,
                    "dbt-block-store-preview block_pc=0x%08X store_pc=0x%08X op=0x%02X rs1=r%u(0x%08X) rs2=r%u(0x%08X) imm=%d addr=0x%08X size=%u value=0x%08X\n",
                    block->guest_pc, trace_block_store_pc, d.opcode,
                    d.rs1, base, d.rs2, src, d.imm, addr, size, val);
        }
    }
    trace_block_regs_budget--;
}

static void dbt_trace_stage1_block_regs(dbt_cpu_state_t *cpu, uint32_t block_pc) {
    if (!trace_block_regs_enabled || !cpu) return;
    if (trace_block_regs_budget == 0) return;
    if (trace_block_regs_pc != 0 && block_pc != trace_block_regs_pc) return;

    fprintf(stderr,
            "dbt-stage1-regs block_pc=0x%08X pc=0x%08X reason=%u info=0x%08X\n",
            block_pc, cpu->pc, cpu->exit_reason, cpu->exit_info);
    fprintf(stderr,
            "dbt-stage1-regs-a r1=%08X r3=%08X r4=%08X r5=%08X\n",
            cpu->regs[1], cpu->regs[3], cpu->regs[4], cpu->regs[5]);
    fprintf(stderr,
            "dbt-stage1-regs-b r6=%08X r7=%08X sp=%08X lr=%08X\n",
            cpu->regs[6], cpu->regs[7], cpu->regs[29], cpu->regs[31]);
    if (trace_block_store_preview_enabled &&
        trace_block_store_pc != 0 &&
        trace_block_store_pc + 4 <= cpu->code_limit) {
        uint32_t raw = *(uint32_t *)(cpu->mem_base + trace_block_store_pc);
        decoded_inst_t d = decode_instruction(raw);
        if (d.opcode == OP_STB || d.opcode == OP_STH || d.opcode == OP_STW) {
            uint32_t base = cpu->regs[d.rs1];
            uint32_t src = cpu->regs[d.rs2];
            uint32_t addr = base + (uint32_t)d.imm;
            uint32_t val = src;
            uint32_t size = 4;
            if (d.opcode == OP_STB) {
                val &= 0xFFu;
                size = 1;
            } else if (d.opcode == OP_STH) {
                val &= 0xFFFFu;
                size = 2;
            }
            fprintf(stderr,
                    "dbt-stage1-store block_pc=0x%08X store_pc=0x%08X op=0x%02X imm=%d\n",
                    block_pc, trace_block_store_pc, d.opcode, d.imm);
            fprintf(stderr,
                    "dbt-stage1-store-a rs1=%u base=0x%08X rs2=%u src=0x%08X\n",
                    d.rs1, base, d.rs2, src);
            fprintf(stderr,
                    "dbt-stage1-store-b addr=0x%08X size=%u value=0x%08X\n",
                    addr, size, val);
        }
    }
    trace_block_regs_budget--;
}

static void dbt_trace_stage1_dispatch(uint32_t block_pc, uint32_t pc, const char *phase) {
    if (!trace_block_regs_enabled) return;
    if (trace_block_regs_budget == 0) return;
    if (trace_block_regs_pc != 0 && block_pc != trace_block_regs_pc) return;

    fprintf(stderr, "dbt-stage1-%s block_pc=0x%08X pc=0x%08X\n",
            phase, block_pc, pc);
}

// Async-signal-safe hex printer: writes "0xNNNNNNNN" to buf, returns length
static int probe_hex32(char *buf, uint32_t val) {
    static const char hex[] = "0123456789ABCDEF";
    buf[0] = '0'; buf[1] = 'x';
    int i;
    for (i = 0; i < 8; i++) {
        buf[2 + i] = hex[(val >> (28 - i * 4)) & 0xF];
    }
    return 10;
}

// Async-signal-safe hex printer for 64-bit values: writes "0xNN..NN"
static int probe_hex64(char *buf, uint64_t val) {
    static const char hex[] = "0123456789ABCDEF";
    buf[0] = '0'; buf[1] = 'x';
    for (int i = 0; i < 16; i++) {
        buf[2 + i] = hex[(val >> (60 - i * 4)) & 0xFULL];
    }
    return 18;
}

// The guard: the gap between the host window and the stack, which belongs
// to no region (docs/SPEC.md 6.2), mapped PROT_NONE, so that a store or
// load there -- a stack overflow, mostly -- faults as it does on the
// reference interpreter, at no cost per instruction.  Until 2026-12-14
// the DBT did not check the gap, and a program that overflowed its stack
// ran on into it.  Rounded inward to host pages: a few KB at either end
// stay unchecked, which the specification allows (an access in a gap is
// Unspecified).  The bounds are host addresses.
static uint8_t *g_guard_lo, *g_guard_hi;

// A guard hit: report it as the guest's memory fault, put back what the
// services changed (the terminal's modes), and end with 139 as the
// dispatcher would.  Not through the dispatcher: the fault is in the
// middle of translated code.  write() and _exit() are async-signal-safe;
// fflush and the services' cleanup run on a thread stopped in translated
// code or in a hooked memcpy, never inside stdio.
static void dbt_guard_fault_at(uint32_t pc, uint32_t gaddr) {
    char msg[96];
    int n = snprintf(msg, sizeof msg, "DBT: Memory fault at PC=0x%08X, addr=0x%08X\n", pc, gaddr);
    fflush(stdout);
    if (n > 0) {
        ssize_t w = write(2, msg, (size_t)n);
        (void)w;
    }
    if (mmio_initialized) {
        mmio_cleanup_services(&mmio_state);
    }
    _exit(139);
}
static void dbt_guard_fault(uint8_t *addr) {
    dbt_guard_fault_at(g_dbt_cpu->pc, (uint32_t)(addr - g_dbt_cpu->mem_base));
}

// Guest memory reserved to 4 GB and a little past mem_base, for the DBT's
// own function tier, which does not check its accesses against the top of
// memory (S32_FTIER): past mem_size they fault here
#define MEM_RESERVE ((4ull << 30) + 0x10000)
static bool g_mem_reserved;

static void dbt_sigfault_handler(int sig, siginfo_t *si, void *ucontext) {
#if DBT_FTIER
    if (si && g_dbt_cpu && g_mem_reserved && ucontext &&
        (uint8_t *)si->si_addr >= g_dbt_cpu->mem_base && (uint8_t *)si->si_addr < g_dbt_cpu->mem_base + MEM_RESERVE) {
        ucontext_t *uc = (ucontext_t *)ucontext;
        uint64_t x[32] = {0}, hpc;              // by the numbers the host's part of the tier gives them
#if defined(__x86_64__)
#if defined(__APPLE__)
#define GREG(l, u) uc->uc_mcontext->__ss.__##l
#else
#define GREG(l, u) (uint64_t)uc->uc_mcontext.gregs[REG_##u]
#endif
        x[0] = GREG(rax, RAX); x[1] = GREG(rcx, RCX); x[2] = GREG(rdx, RDX); x[3] = GREG(rbx, RBX);
        x[4] = GREG(rsp, RSP); x[5] = GREG(rbp, RBP); x[6] = GREG(rsi, RSI); x[7] = GREG(rdi, RDI);
        x[8] = GREG(r8, R8); x[9] = GREG(r9, R9); x[10] = GREG(r10, R10); x[11] = GREG(r11, R11);
        x[12] = GREG(r12, R12); x[13] = GREG(r13, R13); x[14] = GREG(r14, R14); x[15] = GREG(r15, R15);
        hpc = GREG(rip, RIP);
#undef GREG
#elif defined(__APPLE__)
        for (int r = 0; r < 29; r++) x[r] = uc->uc_mcontext->__ss.__x[r];
        x[29] = uc->uc_mcontext->__ss.__fp; x[30] = uc->uc_mcontext->__ss.__lr;
        hpc = uc->uc_mcontext->__ss.__pc;
#else
        for (int r = 0; r < 31; r++) x[r] = uc->uc_mcontext.regs[r];
        hpc = uc->uc_mcontext.pc;
#endif
        x[31] = 0;
        uint32_t gpc, gaddr;
        if (dbt_ftier_where((uintptr_t)hpc, x, &gpc, &gaddr)) dbt_guard_fault_at(gpc, gaddr);
    }
#endif
    if (si && g_dbt_cpu && g_guard_lo &&
        (uint8_t *)si->si_addr >= g_guard_lo && (uint8_t *)si->si_addr < g_guard_hi) {
        dbt_guard_fault((uint8_t *)si->si_addr);
    }
    char buf[320];
    int pos = 0;
    const char prefix[] = "[dbt-fault] signal=";
    for (int i = 0; prefix[i]; i++) buf[pos++] = prefix[i];
    if (sig >= 0 && sig < 100) {
        if (sig >= 10) buf[pos++] = (char)('0' + (sig / 10));
        buf[pos++] = (char)('0' + (sig % 10));
    } else {
        buf[pos++] = '?';
    }
    const char a[] = " addr=";
    for (int i = 0; a[i]; i++) buf[pos++] = a[i];
    pos += probe_hex64(buf + pos, (uint64_t)(uintptr_t)(si ? si->si_addr : NULL));

    if (g_dbt_cpu) {
        const char p[] = " guest_pc=";
        for (int i = 0; p[i]; i++) buf[pos++] = p[i];
        pos += probe_hex32(buf + pos, g_dbt_cpu->pc);

        const char sp[] = " sp=";
        for (int i = 0; sp[i]; i++) buf[pos++] = sp[i];
        pos += probe_hex32(buf + pos, g_dbt_cpu->regs[29]);

        const char fp[] = " fp=";
        for (int i = 0; fp[i]; i++) buf[pos++] = fp[i];
        pos += probe_hex32(buf + pos, g_dbt_cpu->regs[30]);

        const char lr[] = " lr=";
        for (int i = 0; lr[i]; i++) buf[pos++] = lr[i];
        pos += probe_hex32(buf + pos, g_dbt_cpu->regs[31]);
    }
    // Host-side fault context. The register file layout is per-OS/arch, so
    // extract PC/SP here and share the JIT-range reporting below.
    uint64_t host_pc = 0, host_sp = 0;
    bool have_host_ctx = false;
    if (ucontext) {
        ucontext_t *uc = (ucontext_t *)ucontext;
#if defined(__x86_64__) && defined(__APPLE__)
        host_pc = (uint64_t)uc->uc_mcontext->__ss.__rip;
        host_sp = (uint64_t)uc->uc_mcontext->__ss.__rsp;
        have_host_ctx = true;
#elif defined(__x86_64__)
        host_pc = (uint64_t)uc->uc_mcontext.gregs[REG_RIP];
        host_sp = (uint64_t)uc->uc_mcontext.gregs[REG_RSP];
        have_host_ctx = true;
#elif defined(__aarch64__) && defined(__APPLE__)
        host_pc = (uint64_t)uc->uc_mcontext->__ss.__pc;
        host_sp = (uint64_t)uc->uc_mcontext->__ss.__sp;
        have_host_ctx = true;
#elif defined(__aarch64__)
        host_pc = (uint64_t)uc->uc_mcontext.pc;
        host_sp = (uint64_t)uc->uc_mcontext.sp;
        have_host_ctx = true;
#endif
        (void)uc;  // unused on hosts without a known mcontext layout
    }

    if (have_host_ctx) {
        const char hpc[] = " host_pc=";
        for (int i = 0; hpc[i]; i++) buf[pos++] = hpc[i];
        pos += probe_hex64(buf + pos, host_pc);
        const char hsp[] = " host_sp=";
        for (int i = 0; hsp[i]; i++) buf[pos++] = hsp[i];
        pos += probe_hex64(buf + pos, host_sp);
        if (g_dbt_code_base != 0 && g_dbt_code_limit > g_dbt_code_base &&
            host_pc >= g_dbt_code_base && host_pc < g_dbt_code_limit) {
            const char off[] = " host_off=";
            for (int i = 0; off[i]; i++) buf[pos++] = off[i];
            pos += probe_hex64(buf + pos, host_pc - g_dbt_code_base);
        }
        if (g_dbt_block_code != 0) {
            const char bpc[] = " block_pc=";
            for (int i = 0; bpc[i]; i++) buf[pos++] = bpc[i];
            pos += probe_hex32(buf + pos, g_dbt_block_pc);
            const char boff[] = " block_off=";
            for (int i = 0; boff[i]; i++) buf[pos++] = boff[i];
            if (host_pc >= g_dbt_block_code &&
                host_pc < g_dbt_block_code + g_dbt_block_size) {
                pos += probe_hex64(buf + pos, host_pc - g_dbt_block_code);
            } else {
                pos += probe_hex64(buf + pos, UINT64_MAX);
            }
        }
    }

    buf[pos++] = '\n';
    if (write(STDERR_FILENO, buf, pos)) {/* async-signal-safe */}
    _exit(128 + sig);
}

static void dbt_sigint_handler(int sig) {
    (void)sig;
    if (g_dbt_probe) g_dbt_probe->sigint_flag = 1;
    if (g_dbt_cpu) ((dbt_cpu_state_t *)g_dbt_cpu)->halted = true;
}

static void dbt_sigalrm_handler(int sig) {
    (void)sig;
    if (!g_dbt_cpu || !g_dbt_probe) return;
    g_dbt_probe->flag = 1;

    // Async-signal-safe: print PC and key registers using write()
    char buf[128];
    int pos = 0;
    // "[probe] PC="
    const char prefix[] = "[probe] PC=";
    int j;
    for (j = 0; prefix[j]; j++) buf[pos++] = prefix[j];
    pos += probe_hex32(buf + pos, g_dbt_cpu->pc);
    // " SP="
    buf[pos++] = ' '; buf[pos++] = 'S'; buf[pos++] = 'P'; buf[pos++] = '=';
    pos += probe_hex32(buf + pos, g_dbt_cpu->regs[29]);
    // " FP="
    buf[pos++] = ' '; buf[pos++] = 'F'; buf[pos++] = 'P'; buf[pos++] = '=';
    pos += probe_hex32(buf + pos, g_dbt_cpu->regs[30]);
    // " LR="
    buf[pos++] = ' '; buf[pos++] = 'L'; buf[pos++] = 'R'; buf[pos++] = '=';
    pos += probe_hex32(buf + pos, g_dbt_cpu->regs[31]);
    // " r1="
    buf[pos++] = ' '; buf[pos++] = 'r'; buf[pos++] = '1'; buf[pos++] = '=';
    pos += probe_hex32(buf + pos, g_dbt_cpu->regs[1]);
    buf[pos++] = '\n';
    if (write(STDERR_FILENO, buf, pos)) {/* async-signal-safe */}
}

static void dbt_install_sigint(void) {
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = dbt_sigint_handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = 0;
    sigaction(SIGINT, &sa, NULL);
}

static void dbt_install_sigfault(void) {
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_sigaction = dbt_sigfault_handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = SA_SIGINFO;
    sigaction(SIGSEGV, &sa, NULL);
    sigaction(SIGBUS, &sa, NULL);
    sigaction(SIGILL, &sa, NULL);
}

static void dbt_start_probe_timer(int interval_sec) {
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = dbt_sigalrm_handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = 0;
    sigaction(SIGALRM, &sa, NULL);

    struct itimerval itv;
    itv.it_value.tv_sec = interval_sec;
    itv.it_value.tv_usec = 0;
    itv.it_interval.tv_sec = interval_sec;
    itv.it_interval.tv_usec = 0;
    setitimer(ITIMER_REAL, &itv, NULL);
}

static void dbt_stop_probe_timer(void) {
    struct itimerval itv = {{0, 0}, {0, 0}};
    setitimer(ITIMER_REAL, &itv, NULL);
    signal(SIGALRM, SIG_DFL);
}

// Detailed probe processing (called from dispatch loop when flag is set)
static void dbt_process_probe(dbt_probe_state_t *probe, dbt_cpu_state_t *cpu) {
    probe->flag = 0;
    uint32_t pc = cpu->pc;

    // Add to ring buffer
    probe->pc_ring[probe->ring_pos % PROBE_RING_SIZE] = pc;
    probe->ring_pos++;
    if (probe->ring_count < PROBE_RING_SIZE) probe->ring_count++;
    probe->probe_count++;

    // Calculate elapsed time
    struct timespec now;
    clock_gettime(CLOCK_MONOTONIC, &now);
    double elapsed = (now.tv_sec - probe->start_time.tv_sec)
                   + (now.tv_nsec - probe->start_time.tv_nsec) / 1e9;

    // Loop detection: check if all ring entries are in same 4KB region
    bool looping = false;
    if (probe->ring_count >= PROBE_RING_SIZE) {
        uint32_t base = probe->pc_ring[0] & ~0xFFFu;
        looping = true;
        int i;
        for (i = 1; i < PROBE_RING_SIZE; i++) {
            if ((probe->pc_ring[i] & ~0xFFFu) != base) {
                looping = false;
                break;
            }
        }
    }

    fprintf(stderr, "[%7.1fs] PC=0x%08X SP=0x%08X FP=0x%08X LR=0x%08X r1=0x%08X%s\n",
            elapsed, pc, cpu->regs[29], cpu->regs[30], cpu->regs[31],
            cpu->regs[1], looping ? " (LOOPING)" : "");

    // Full register dump every 10 probes
    if ((probe->probe_count % 10) == 0) {
        fprintf(stderr, "  r1-r10:");
        int i;
        for (i = 1; i <= 10; i++)
            fprintf(stderr, " %08X", cpu->regs[i]);
        fprintf(stderr, "\n");
    }
}

#if defined(__aarch64__)
static inline uint64_t rdtsc(void) {
    uint64_t val;
    __asm__ __volatile__("mrs %0, cntvct_el0" : "=r"(val));
    return val;
}
#elif defined(__x86_64__) || defined(__i386__)
static inline uint64_t rdtsc(void) {
    uint32_t lo, hi;
    __asm__ __volatile__("lfence\nrdtsc" : "=a"(lo), "=d"(hi) :: "memory");
    return ((uint64_t)hi << 32) | lo;
}
#endif

// ============================================================================
// CPU initialization
// ============================================================================

void dbt_cpu_init(dbt_cpu_state_t *cpu) {
    memset(cpu, 0, sizeof(*cpu));

    // Initialize stack pointer
    cpu->regs[REG_SP] = 0x0FFFFFF0;

    // Allocate executable code buffer (for Stage 1 mode)
    cpu->code_buffer = mmap(NULL, STAGE1_CODE_BUFFER_SIZE,
                            PROT_READ | PROT_WRITE | PROT_EXEC,
                            DBT_JIT_MMAP_FLAGS, -1, 0);
    if (cpu->code_buffer == MAP_FAILED) {
        perror("mmap code buffer");
        exit(1);
    }
    cpu->code_buffer_size = STAGE1_CODE_BUFFER_SIZE;

    // Allocate guest memory
    cpu->mem_base = mmap(NULL, GUEST_MEM_SIZE,
                         PROT_READ | PROT_WRITE,
                         MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (cpu->mem_base == MAP_FAILED) {
        perror("mmap guest memory");
        munmap(cpu->code_buffer, STAGE1_CODE_BUFFER_SIZE);
        exit(1);
    }
    cpu->mem_size = GUEST_MEM_SIZE;
}

void dbt_cpu_destroy(dbt_cpu_state_t *cpu) {
    if (cpu->code_buffer && cpu->code_buffer != MAP_FAILED) {
        munmap(cpu->code_buffer, cpu->code_buffer_size);
    }
    if (cpu->mem_base && cpu->mem_base != MAP_FAILED) {
        munmap(cpu->mem_base, g_mem_reserved ? MEM_RESERVE : cpu->mem_size);
        g_mem_reserved = false;
    }
    // The services' sessions end with the guest, as in the interpreters:
    // term puts back the terminal modes it changed
    if (mmio_initialized) {
        mmio_cleanup_services(&mmio_state);
    }
    // Reset MMIO state so it gets re-initialized with new memory addresses
    mmio_initialized = false;
}

// ============================================================================
// MMIO support
// ============================================================================

// Initialize MMIO for DBT - called after loading s32x if MMIO is enabled
static void dbt_init_mmio(dbt_cpu_state_t *cpu) {
    if (mmio_initialized || !cpu->mmio_enabled) return;

    // Check that MMIO base is within guest memory
    if (cpu->mmio_base > cpu->mem_size ||
        cpu->mem_size - cpu->mmio_base < 0x10000) {
        fprintf(stderr, "DBT: MMIO base 0x%08X exceeds guest memory\n", cpu->mmio_base);
        cpu->mmio_enabled = false;
        return;
    }

    mmio_ring_init(&mmio_state);

    // Configure direct access to guest memory (for zero-copy I/O)
    mmio_state.guest_mem_base = cpu->mem_base;
    mmio_state.guest_mem_size = cpu->mem_size;
    mmio_state.guest_code_limit = cpu->code_limit;

    // Point ring buffers directly at guest memory
    uint8_t *mmio_mem = cpu->mem_base + cpu->mmio_base;
    mmio_state.req_ring = (io_descriptor_t*)(mmio_mem + S32_MMIO_REQ_RING_OFFSET);
    mmio_state.resp_ring = (io_descriptor_t*)(mmio_mem + S32_MMIO_RESP_RING_OFFSET);
    mmio_state.dpc_ring = (io_descriptor_t*)(mmio_mem + S32_MMIO_DPC_RING_OFFSET);
    mmio_state.data_buffer = mmio_mem + S32_MMIO_DATA_BUFFER_OFFSET;
    mmio_state.base_addr = cpu->mmio_base;

    // Set up host args if provided
    if (host_argc > 0 && host_argv) {
        mmio_ring_set_args(&mmio_state, host_argc, host_argv);
    }

    // Pass environment to guest
    extern char **environ;
    mmio_ring_set_envp(&mmio_state, environ);

    mmio_initialized = true;
}

// Sync MMIO indices from guest memory to host state
static inline void mmio_sync_from_guest(dbt_cpu_state_t *cpu) {
    if (!mmio_initialized) return;

    uint32_t *mmio_mem = (uint32_t*)(cpu->mem_base + cpu->mmio_base);
    mmio_state.req_head = mmio_mem[S32_MMIO_REQ_HEAD_OFFSET / 4];
    mmio_state.req_tail = mmio_mem[S32_MMIO_REQ_TAIL_OFFSET / 4];
    mmio_state.resp_head = mmio_mem[S32_MMIO_RESP_HEAD_OFFSET / 4];
    mmio_state.resp_tail = mmio_mem[S32_MMIO_RESP_TAIL_OFFSET / 4];
    mmio_state.dpc_tail = mmio_mem[S32_MMIO_DPC_TAIL_OFFSET / 4];   // the guest consumes; the head is the host's
}

// Sync MMIO indices from host state back to guest memory
static inline void mmio_sync_to_guest(dbt_cpu_state_t *cpu) {
    if (!mmio_initialized) return;

    uint32_t *mmio_mem = (uint32_t*)(cpu->mem_base + cpu->mmio_base);
    mmio_mem[S32_MMIO_REQ_HEAD_OFFSET / 4] = mmio_state.req_head;
    mmio_mem[S32_MMIO_REQ_TAIL_OFFSET / 4] = mmio_state.req_tail;
    mmio_mem[S32_MMIO_RESP_HEAD_OFFSET / 4] = mmio_state.resp_head;
    mmio_mem[S32_MMIO_RESP_TAIL_OFFSET / 4] = mmio_state.resp_tail;
    mmio_mem[S32_MMIO_DPC_HEAD_OFFSET / 4] = mmio_state.dpc_head;
}

// Handle YIELD instruction - process MMIO ring buffers
static uint32_t yield_spin_count = 0;
static uint32_t last_req_head = 0, last_req_tail = 0;

static void dbt_handle_yield(dbt_cpu_state_t *cpu) {
    if (!cpu->mmio_enabled) return;

    if (!mmio_initialized) return;

    // Sync indices from guest memory
    mmio_sync_from_guest(cpu);

    // Detect spin (no new requests)
    if (mmio_state.req_head == last_req_head && mmio_state.req_tail == last_req_tail) {
        yield_spin_count++;
        if (yield_spin_count == 3 && !mmio_async_pending(&mmio_state)) {
            uint32_t *mmio_mem = (uint32_t*)(cpu->mem_base + cpu->mmio_base);
            fprintf(stderr, "DBT: YIELD spin detected! (3 yields with no new requests)\n");
            fprintf(stderr, "  host:  req h=%u t=%u, resp h=%u t=%u\n",
                    mmio_state.req_head, mmio_state.req_tail,
                    mmio_state.resp_head, mmio_state.resp_tail);
            fprintf(stderr, "  guest: req h=%u t=%u, resp h=%u t=%u\n",
                    mmio_mem[S32_MMIO_REQ_HEAD_OFFSET / 4],
                    mmio_mem[S32_MMIO_REQ_TAIL_OFFSET / 4],
                    mmio_mem[S32_MMIO_RESP_HEAD_OFFSET / 4],
                    mmio_mem[S32_MMIO_RESP_TAIL_OFFSET / 4]);
            fprintf(stderr, "  guest PC=0x%08x\n", cpu->pc);
        }
    } else {
        yield_spin_count = 0;
        last_req_head = mmio_state.req_head;
        last_req_tail = mmio_state.req_tail;
    }

    // Process pending requests
    mmio_cpu_iface_t iface = {
        .halted = &cpu->halted,
        .exit_status = &cpu->regs[1]
    };
    mmio_ring_process(&mmio_state, &iface);

    // Sync indices back to guest memory
    mmio_sync_to_guest(cpu);
}

// ============================================================================
// s32x loader (uses shared s32x_loader.h)
// ============================================================================

// Write callback for flat guest memory
static int dbt_write_callback(void *user_data, uint32_t addr, const void *data, uint32_t size) {
    dbt_cpu_state_t *cpu = (dbt_cpu_state_t *)user_data;
    if (size > cpu->mem_size || addr > cpu->mem_size - size) return -1;
    memcpy(cpu->mem_base + addr, data, size);
    return 0;
}

// Wrapper functions for C99 classification macros (not addressable as function pointers)
static int host_isnan(double x) { return isnan(x) ? 1 : 0; }
static int host_isinf(double x) { return isinf(x) ? 1 : 0; }
static int host_isfinite(double x) { return isfinite(x) ? 1 : 0; }

static uint8_t *math_errno_ptr;     // the guest's errno, or NULL

#ifndef __S12CC__
// errno as the C libraries' math wrappers set it (runtime/libm/errno.c,
// math_errhandling MATH_ERRNO): a NaN from arguments that were not NaN is a
// domain error, an infinity from finite arguments a pole error or an
// overflow.  A stub stands in for the wrapper, so it does the same; until
// 2026-12-14 it did not, and exp(1000) left errno alone here (DBT-32).

static void math_errno(double r, int nan_in, int all_finite) {
    int32_t e = 0;
    if (isnan(r)) { if (!nan_in) e = 33; }          // EDOM
    else if (isinf(r) && all_finite) e = 34;        // ERANGE
    if (e && math_errno_ptr) memcpy(math_errno_ptr, &e, 4);
}

#define MATH_F1(f) static float w_##f(float x) { \
    float r = f(x); math_errno(r, isnan(x), isfinite(x)); return r; }
#define MATH_D1(f) static double w_##f(double x) { \
    double r = f(x); math_errno(r, isnan(x), isfinite(x)); return r; }
#define MATH_F2(f) static float w_##f(float x, float y) { \
    float r = f(x, y); \
    math_errno(r, isnan(x) || isnan(y), isfinite(x) && isfinite(y)); return r; }
#define MATH_D2(f) static double w_##f(double x, double y) { \
    double r = f(x, y); \
    math_errno(r, isnan(x) || isnan(y), isfinite(x) && isfinite(y)); return r; }
MATH_F1(sinf) MATH_F1(cosf) MATH_F1(tanf) MATH_F1(asinf) MATH_F1(acosf)
MATH_F1(atanf) MATH_F1(sinhf) MATH_F1(coshf) MATH_F1(tanhf) MATH_F1(expf)
MATH_F1(logf) MATH_F1(log10f)
MATH_D1(sin) MATH_D1(cos) MATH_D1(tan) MATH_D1(asin) MATH_D1(acos)
MATH_D1(atan) MATH_D1(sinh) MATH_D1(cosh) MATH_D1(tanh) MATH_D1(exp)
MATH_D1(log) MATH_D1(log10)
MATH_F2(fmodf) MATH_F2(powf) MATH_F2(atan2f)
MATH_D2(fmod) MATH_D2(pow) MATH_D2(atan2)
static float w_ldexpf(float x, int n) {
    float r = ldexpf(x, n); math_errno(r, isnan(x), isfinite(x)); return r; }
static double w_ldexp(double x, int n) {
    double r = ldexp(x, n); math_errno(r, isnan(x), isfinite(x)); return r; }
#endif

// Math function interception table: maps symbol names to host libm functions
static const struct {
    const char *name;
    void       *host_fn;
    uint8_t     sig;
} math_intercepts[] = {
#ifndef __S12CC__
    // Not in the self-hosted DBT (selfhost/stage08-cross-{a64,x64}, compiled
    // by cc-a64/cc-x64): its libc's libm is placeholders -- exp, log, pow,
    // sin ... return 0, floor returns x (libc_a64/libc_extra.c) -- and the
    // intercept trampoline passes a double the platform way, in d0 (xmm0),
    // which a function cc-a64 compiled does not read: even its real sqrt
    // and fabs came back wrong.  COBOL's floating-point and intrinsic
    // results were 0 (tools/dbt/ISSUES.md, DBT-18).  There the guest's own
    // libm runs, correct and slower.

    // Not sqrt, sqrtf, fabs or fabsf: the guest's are one instruction
    // (FSQRT, FABS), and its sqrt also sets EDOM for a negative argument.

    // f32 unary: float fn(float)
    { "sinf",     (void*)(uintptr_t)w_sinf,     SIG_F32_F32 },
    { "cosf",     (void*)(uintptr_t)w_cosf,     SIG_F32_F32 },
    { "tanf",     (void*)(uintptr_t)w_tanf,     SIG_F32_F32 },
    { "asinf",    (void*)(uintptr_t)w_asinf,    SIG_F32_F32 },
    { "acosf",    (void*)(uintptr_t)w_acosf,    SIG_F32_F32 },
    { "atanf",    (void*)(uintptr_t)w_atanf,    SIG_F32_F32 },
    { "sinhf",    (void*)(uintptr_t)w_sinhf,    SIG_F32_F32 },
    { "coshf",    (void*)(uintptr_t)w_coshf,    SIG_F32_F32 },
    { "tanhf",    (void*)(uintptr_t)w_tanhf,    SIG_F32_F32 },
    { "expf",     (void*)(uintptr_t)w_expf,     SIG_F32_F32 },
    { "logf",     (void*)(uintptr_t)w_logf,     SIG_F32_F32 },
    { "log10f",   (void*)(uintptr_t)w_log10f,   SIG_F32_F32 },
    { "ceilf",    (void*)(uintptr_t)ceilf,    SIG_F32_F32 },
    { "floorf",   (void*)(uintptr_t)floorf,   SIG_F32_F32 },
    { "roundf",   (void*)(uintptr_t)roundf,   SIG_F32_F32 },
    { "truncf",   (void*)(uintptr_t)truncf,   SIG_F32_F32 },
    // f64 unary: double fn(double)
    { "sin",      (void*)(uintptr_t)w_sin,      SIG_F64_F64 },
    { "cos",      (void*)(uintptr_t)w_cos,      SIG_F64_F64 },
    { "tan",      (void*)(uintptr_t)w_tan,      SIG_F64_F64 },
    { "asin",     (void*)(uintptr_t)w_asin,     SIG_F64_F64 },
    { "acos",     (void*)(uintptr_t)w_acos,     SIG_F64_F64 },
    { "atan",     (void*)(uintptr_t)w_atan,     SIG_F64_F64 },
    { "sinh",     (void*)(uintptr_t)w_sinh,     SIG_F64_F64 },
    { "cosh",     (void*)(uintptr_t)w_cosh,     SIG_F64_F64 },
    { "tanh",     (void*)(uintptr_t)w_tanh,     SIG_F64_F64 },
    { "exp",      (void*)(uintptr_t)w_exp,      SIG_F64_F64 },
    { "log",      (void*)(uintptr_t)w_log,      SIG_F64_F64 },
    { "log10",    (void*)(uintptr_t)w_log10,    SIG_F64_F64 },
    { "ceil",     (void*)(uintptr_t)ceil,     SIG_F64_F64 },
    { "floor",    (void*)(uintptr_t)floor,    SIG_F64_F64 },
    { "round",    (void*)(uintptr_t)round,    SIG_F64_F64 },
    { "trunc",    (void*)(uintptr_t)trunc,    SIG_F64_F64 },
    // f32 binary: float fn(float, float)
    { "fmodf",    (void*)(uintptr_t)w_fmodf,    SIG_F32_F32_F32 },
    { "powf",     (void*)(uintptr_t)w_powf,     SIG_F32_F32_F32 },
    { "atan2f",   (void*)(uintptr_t)w_atan2f,   SIG_F32_F32_F32 },
    { "copysignf",(void*)(uintptr_t)copysignf,SIG_F32_F32_F32 },
    // f64 binary: double fn(double, double)
    { "fmod",     (void*)(uintptr_t)w_fmod,     SIG_F64_F64_F64 },
    { "pow",      (void*)(uintptr_t)w_pow,      SIG_F64_F64_F64 },
    { "atan2",    (void*)(uintptr_t)w_atan2,    SIG_F64_F64_F64 },
    { "copysign", (void*)(uintptr_t)copysign, SIG_F64_F64_F64 },
    // float/int mixed
    { "ldexpf",   (void*)(uintptr_t)w_ldexpf,   SIG_F32_F32_I32 },
    { "ldexp",    (void*)(uintptr_t)w_ldexp,    SIG_F64_F64_I32 },
    // Pointer-out
    { "frexpf",   (void*)(uintptr_t)frexpf,   SIG_F32_F32_IPTR2 },
    { "frexp",    (void*)(uintptr_t)frexp,    SIG_F64_F64_IPTR },
    { "modff",    (void*)(uintptr_t)modff,    SIG_F32_F32_FPTR },
    { "modf",     (void*)(uintptr_t)modf,     SIG_F64_F64_DPTR },
    // Int-returning: int fn(double) — use wrappers since C99 macros aren't addressable
    { "isnan",    (void*)(uintptr_t)host_isnan,    SIG_I32_F64 },
    { "isinf",    (void*)(uintptr_t)host_isinf,    SIG_I32_F64 },
    { "isfinite", (void*)(uintptr_t)host_isfinite, SIG_I32_F64 },
#endif
    { NULL, NULL, 0 }
};

static uint32_t hook_symtab_lookup(void *st, const char *name)
{
    return s32x_symtab_lookup((s32x_symtab_result_t *)st, name);
}

bool dbt_load_s32x(dbt_cpu_state_t *cpu, const char *filename) {
    // Read and validate header
    s32x_load_result_t hdr = load_s32x_header(filename);
    if (!hdr.success) {
        fprintf(stderr, "%s\n", hdr.error_msg);
        return false;
    }

    // Resize guest memory to match the executable's declared memory size;
    // for the function tier, inside a reservation of 4 GB
    bool reserve = DBT_FTIER && g_ftier_spec && hdr.mem_size != 0;
    if (hdr.mem_size != 0 && (hdr.mem_size != cpu->mem_size || reserve != g_mem_reserved)) {
        if (cpu->mem_base && cpu->mem_base != MAP_FAILED) {
            munmap(cpu->mem_base, g_mem_reserved ? MEM_RESERVE : cpu->mem_size);
        }
        g_mem_reserved = false;
        if (reserve) {
            cpu->mem_base = mmap(NULL, MEM_RESERVE, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
            if (cpu->mem_base != MAP_FAILED &&
                mprotect(cpu->mem_base, hdr.mem_size, PROT_READ | PROT_WRITE) != 0) {
                munmap(cpu->mem_base, MEM_RESERVE);
                cpu->mem_base = MAP_FAILED;
            }
            g_mem_reserved = cpu->mem_base != MAP_FAILED;
        }
        if (!g_mem_reserved)
            cpu->mem_base = mmap(NULL, hdr.mem_size,
                                 PROT_READ | PROT_WRITE,
                                 MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
        if (cpu->mem_base == MAP_FAILED) {
            perror("mmap guest memory");
            return false;
        }
        cpu->mem_size = hdr.mem_size;
        mmio_initialized = false;
    }

    // Store memory layout
    cpu->code_limit = hdr.code_limit;
    cpu->rodata_limit = hdr.rodata_limit;
    cpu->data_limit = hdr.data_limit;
    cpu->stack_base = hdr.stack_base;

    // Check for flags
    cpu->wxorx_enabled = hdr.has_wxorx;
    cpu->mmio_base = hdr.mmio_base;
    cpu->mmio_enabled = hdr.has_mmio != 0;
    if (cpu->mmio_enabled) {
        if (cpu->mmio_base == 0 ||
            cpu->mmio_base > cpu->mem_size ||
            cpu->mem_size - cpu->mmio_base < 0x10000) {
            fprintf(stderr, "DBT: Invalid MMIO base 0x%08X for mem_size 0x%08X\n",
                    cpu->mmio_base, cpu->mem_size);
            return false;
        }
    }

    // Load sections via shared loader
    s32x_loader_config_t cfg = {
        .write_cb = dbt_write_callback,
        .user_data = cpu,
        .mem_size = cpu->mem_size,
        .verbose = 0
    };

    s32x_load_result_t result = load_s32x_file(filename, &cfg);
    if (!result.success) {
        fprintf(stderr, "%s\n", result.error_msg);
        return false;
    }

    // Initialize entry point and stack pointer from the executable header.
    cpu->pc = result.entry_point;
    cpu->regs[REG_SP] = result.stack_base;
    if (cpu->pc >= result.code_limit) {
        fprintf(stderr, "Invalid entry point 0x%08X outside code segment [0, 0x%08X)\n",
                cpu->pc, result.code_limit);
        return false;
    }

    // Make code section read-only (after loading). mprotect rounds the size
    // up to the host page granule, so on Apple Silicon (16K pages) a code
    // segment ending mid-page would also lock the next data/BSS page; round
    // down to the host page boundary instead. The unaligned tail stays
    // writable — closing that requires page-aligning the guest layout in the
    // linker.
    if (cpu->code_limit > 0 && cpu->wxorx_enabled) {
        long pagesize = sysconf(_SC_PAGESIZE);
        size_t prot_size = (size_t)cpu->code_limit & ~((size_t)pagesize - 1);
        if (prot_size > 0) {
            mprotect(cpu->mem_base, prot_size, PROT_READ);
        }
    }

    // The gap below the stack: from the end of the host window, which
    // ends the data region when it lies below the stack, to stack_end.
    // Without a window the data region runs to the stack, and there is no
    // gap to guard.
    g_guard_lo = g_guard_hi = NULL;
    if (cpu->mmio_enabled && hdr.stack_end <= cpu->mem_size &&
        cpu->mmio_base < hdr.stack_end && hdr.stack_end - cpu->mmio_base > 0x10000) {
        uint64_t page = (uint64_t)sysconf(_SC_PAGESIZE);
        uint64_t lo = ((uint64_t)cpu->mmio_base + 0x10000 + page - 1) & ~(page - 1);
        uint64_t hi = (uint64_t)hdr.stack_end & ~(page - 1);
        if (lo < hi && mprotect(cpu->mem_base + lo, (size_t)(hi - lo), PROT_NONE) == 0) {
            g_guard_lo = cpu->mem_base + lo;
            g_guard_hi = cpu->mem_base + hi;
        }
    }

    if (cpu->mmio_enabled && !mmio_initialized) {
        dbt_init_mmio(cpu);
        if (!mmio_initialized) {
            fprintf(stderr, "DBT: Failed to initialize MMIO\n");
            return false;
        }
    }

    // Load symbol table for intrinsic recognition
    cpu->intrinsics_enabled = !intrinsics_disabled;
    if (cpu->intrinsics_enabled) {
        s32x_symtab_result_t st = load_s32x_symtab(filename);
        if (st.success && st.num_symbols > 0) {
            // Look up known intrinsic functions (try multiple name variants)
            static const char *memcpy_names[] = {
                "memcpy", "llvm.memcpy.p0.p0.i32", "llvm.memcpy.p0.p0.i64", NULL
            };
            static const char *memset_names[] = {
                "memset", "llvm.memset.p0.i32", "llvm.memset.p0.i64", NULL
            };
            static const char *memmove_names[] = { "memmove", NULL };
            static const char *strlen_names[] = { "strlen", NULL };
            static const char *memswap_names[] = { "memswap", NULL };
            static const char *memcmp_names[] = { "memcmp", NULL };
            static const char *memchr_names[] = { "memchr", NULL };

            for (const char **n = memcpy_names; *n; n++) {
                uint32_t addr = s32x_symtab_lookup(&st, *n);
                if (addr) { cpu->intrinsic_memcpy = addr; break; }
            }
            for (const char **n = memset_names; *n; n++) {
                uint32_t addr = s32x_symtab_lookup(&st, *n);
                if (addr) { cpu->intrinsic_memset = addr; break; }
            }
            for (const char **n = memmove_names; *n; n++) {
                uint32_t addr = s32x_symtab_lookup(&st, *n);
                if (addr) { cpu->intrinsic_memmove = addr; break; }
            }
            for (const char **n = strlen_names; *n; n++) {
                uint32_t addr = s32x_symtab_lookup(&st, *n);
                if (addr) { cpu->intrinsic_strlen = addr; break; }
            }
            for (const char **n = memswap_names; *n; n++) {
                uint32_t addr = s32x_symtab_lookup(&st, *n);
                if (addr) { cpu->intrinsic_memswap = addr; break; }
            }
#if defined(__x86_64__) || defined(__aarch64__)
            /* Only where a stub exists.  Leaving this zero on other hosts is
             * not just tidiness: shadow_interp's is_intrinsic_block skips
             * verification for any address listed here, so claiming memcmp
             * on a backend that does not stub it would silently drop shadow
             * coverage of the guest memcmp instead of gaining anything.
             * Both backends now have one (translate.c
             * emit_native_memcmp_stub, translate_a64.c
             * emit_native_memcmp_stub_a64); a third host would need its own
             * before being added here. */
            for (const char **n = memcmp_names; *n; n++) {
                uint32_t addr = s32x_symtab_lookup(&st, *n);
                if (addr) { cpu->intrinsic_memcmp = addr; break; }
            }
            /* memchr likewise (emit_native_memchr_stub, _a64): a line
             * sequential READ finds each record's end with it */
            for (const char **n = memchr_names; *n; n++) {
                uint32_t addr = s32x_symtab_lookup(&st, *n);
                if (addr) { cpu->intrinsic_memchr = addr; break; }
            }
#else
            (void)memcmp_names; (void)memchr_names;
#endif

            // Populate math function intercept table: the public names.
            // The C libraries' public functions wrap musl's __musl_<name>
            // and set errno from the result (runtime/libm/errno.c); the
            // stub stands in for the whole wrapper and sets errno by the
            // same rule (math_errno, above).  Binding musl's own names
            // instead would put host code inside musl's other functions
            // (ynf calls __musl_sinf) and change their results.
            {
                uint32_t ea = s32x_symtab_lookup(&st, "errno");
                math_errno_ptr = (ea && ea <= cpu->mem_size - 4) ? cpu->mem_base + ea : NULL;
            }
            cpu->num_intercepts = 0;
            for (int i = 0; math_intercepts[i].name != NULL; i++) {
                if (cpu->num_intercepts >= MAX_INTERCEPTS) break;
                uint32_t addr = s32x_symtab_lookup(&st, math_intercepts[i].name);
                if (addr) {
                    cpu->intercepts[cpu->num_intercepts].guest_addr = addr;
                    cpu->intercepts[cpu->num_intercepts].host_fn = math_intercepts[i].host_fn;
                    cpu->intercepts[cpu->num_intercepts].sig = math_intercepts[i].sig;
                    cpu->num_intercepts++;
                }
            }

            // Hooks: the routines the guest declared hookable (hooks.c)
            if (!hooks_disabled) dbt_hooks_register(cpu, hook_symtab_lookup, &st);

            s32x_symtab_free(&st);
        } else {
            cpu->intrinsics_enabled = false;
        }
    }

    return true;
}

// ============================================================================
// Dispatcher
// ============================================================================

// Assembly trampoline to call translated code
// Sets up: rbp = &cpu, r14 = cpu->mem_base, r13 = cpu->compact_table
//
// The translated code expects:
//   rbp = pointer to dbt_cpu_state_t
//   r14 = cpu->mem_base (guest memory base pointer)
//   r13 = cpu->compact_table (compact direct-mapped lookup table)
//   r15 = reg cache slot (callee-saved, available for register caching)
#ifdef __aarch64__
__attribute__((noinline))
static void execute_translated(dbt_cpu_state_t *cpu, translated_block_fn block) {
    uint8_t *mem_base = cpu->mem_base;
    void *compact_table = cpu->compact_table;

    // AArch64 trampoline:
    //   x20 = cpu_state pointer (callee-saved)
    //   x21 = mem_base pointer (callee-saved)
    //   x22 = compact_table pointer (callee-saved)
    //
    // We capture the inputs into caller-saved registers (x0-x3) first,
    // then save callee-saved regs, then set up x20/x21/x22 from the
    // captured values. This avoids the problem of the compiler putting
    // inputs into callee-saved registers that get clobbered by the saves.
    register dbt_cpu_state_t *r_cpu __asm__("x0") = cpu;
    register uint8_t *r_mem         __asm__("x1") = mem_base;
    register void *r_block          __asm__("x2") = block;
    register void *r_compact        __asm__("x3") = compact_table;

    __asm__ __volatile__(
        // Save callee-saved registers (x19-x28, fp, lr)
        "stp x29, x30, [sp, #-16]!\n\t"
        "stp x27, x28, [sp, #-16]!\n\t"
        "stp x25, x26, [sp, #-16]!\n\t"
        "stp x23, x24, [sp, #-16]!\n\t"
        "stp x21, x22, [sp, #-16]!\n\t"
        "stp x19, x20, [sp, #-16]!\n\t"

        // Set up translated code register convention from x0-x3
        "mov x20, x0\n\t"       // x20 = cpu
        "mov x21, x1\n\t"       // x21 = mem_base
        "mov x22, x3\n\t"       // x22 = compact_table

        // Call translated block (address in x2)
        "blr x2\n\t"

        // Restore callee-saved registers
        "ldp x19, x20, [sp], #16\n\t"
        "ldp x21, x22, [sp], #16\n\t"
        "ldp x23, x24, [sp], #16\n\t"
        "ldp x25, x26, [sp], #16\n\t"
        "ldp x27, x28, [sp], #16\n\t"
        "ldp x29, x30, [sp], #16\n\t"

        : // No outputs
        : "r" (r_cpu),          // x0 = cpu
          "r" (r_mem),          // x1 = mem_base
          "r" (r_block),        // x2 = block
          "r" (r_compact)       // x3 = compact_table
        : "x4", "x5", "x6", "x7",
          "x8", "x9", "x10", "x11", "x12", "x13", "x14", "x15",
          "x16", "x17",
          "memory", "cc"
    );
}
#else  // x86-64
__attribute__((noinline))
static void execute_translated(dbt_cpu_state_t *cpu, translated_block_fn block) {
    // Get mem_base into a local before inline asm
    uint8_t *mem_base = cpu->mem_base;
    void *compact_table = cpu->compact_table;

    // Use specific registers for inputs to avoid conflicts
    // rax = cpu, rcx = mem_base, rdx = block, rsi = compact_table
    // These are caller-saved so we don't need to preserve them
    //
    // The stack is aligned here explicitly.  To the compiler this is a leaf
    // function (the call is inside the asm), so rsp at the asm is whatever
    // entry left it -- 8 mod 16 under gcc -O2 -- and its red zone may be in
    // use.  Translated code enters with rsp 8 mod 16, as a called function
    // does, and every stub's `push; call host_fn` relies on that.  Before
    // this, block entry was 0 mod 16 and each host call a misaligned one:
    // harmless until a callee spilled an SSE register to its frame, which a
    // libcob hook kernel with a 256-byte buffer did (a #GP, reported as
    // SIGSEGV at address 0, on kagura; docs/dbt-hooks.md).
    __asm__ __volatile__(
        "sub $128, %%rsp\n\t"     // step over the red zone
        // Save callee-saved registers that we'll clobber
        "push %%rbp\n\t"
        "push %%rbx\n\t"
        "push %%r12\n\t"
        "push %%r13\n\t"
        "push %%r14\n\t"
        "push %%r15\n\t"

        // Set up our calling convention (inputs are in rax, rcx, rdx, rsi)
        "mov %%rax, %%rbp\n\t"   // rbp = cpu
        "mov %%rcx, %%r14\n\t"   // r14 = mem_base
        "mov %%rsi, %%r13\n\t"   // r13 = compact_table

        // Align: the old rsp saved on the aligned stack, so rsp is 0 mod 16
        // at the call and 8 mod 16 in the block
        "mov %%rsp, %%rbx\n\t"
        "and $-16, %%rsp\n\t"
        "sub $8, %%rsp\n\t"
        "push %%rbx\n\t"

        // Call translated block (address in rdx)
        "call *%%rdx\n\t"

        "pop %%rsp\n\t"          // the pre-alignment rsp

        // Restore callee-saved registers
        "pop %%r15\n\t"
        "pop %%r14\n\t"
        "pop %%r13\n\t"
        "pop %%r12\n\t"
        "pop %%rbx\n\t"
        "pop %%rbp\n\t"
        "add $128, %%rsp\n\t"

        : // No outputs
        : "a" (cpu),           // rax = cpu
          "c" (mem_base),      // rcx = mem_base
          "d" (block),         // rdx = block
          "S" (compact_table)  // rsi = compact_table
        : "rdi", "r8", "r9", "r10", "r11",
          "memory", "cc"
    );
}
#endif // __aarch64__

// Stage 1 dispatcher (no caching)
static void run_dbt_stage1(dbt_cpu_state_t *cpu) {
    translate_ctx_t ctx;
    translate_init(&ctx, cpu);
    uint64_t dispatch_iter = 0;

    while (!cpu->halted) {
        // Translate block at current PC
        translated_block_fn block;
        uint32_t block_pc = cpu->pc;
        dbt_trace_stage1_dispatch(block_pc, cpu->pc, "before-translate");
        if (profile_timing) {
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
            bool sample_now = (dispatch_iter % profile_sample_rate) == 0;
            if (sample_now) {
                uint64_t t0 = rdtsc();
                block = translate_block(&ctx);
                profile_translate_cycles += rdtsc() - t0;
            } else {
                block = translate_block(&ctx);
            }
#else
            block = translate_block(&ctx);
#endif
        } else {
            block = translate_block(&ctx);
        }
        dbt_trace_stage1_dispatch(block_pc, cpu->pc, "after-translate");

        // Execute translated code
        if (profile_timing) {
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
            bool sample_now = (dispatch_iter % profile_sample_rate) == 0;
            if (sample_now) {
                uint64_t t0 = rdtsc();
                execute_translated(cpu, block);
                profile_exec_cycles += rdtsc() - t0;
            } else {
                execute_translated(cpu, block);
            }
#else
            execute_translated(cpu, block);
#endif
        } else {
            execute_translated(cpu, block);
        }

        dbt_trace_stage1_block_regs(cpu, block_pc);

        dispatch_iter++;

        // Check probe flag
        if (__builtin_expect(g_dbt_probe && g_dbt_probe->flag, 0)) {
            dbt_process_probe(g_dbt_probe, cpu);
        }

        // Handle exit reason
        switch (cpu->exit_reason) {
            case EXIT_BRANCH:
            case EXIT_INDIRECT:
            case EXIT_BLOCK_END:
                // Continue to next block
                break;

            case EXIT_HALT:
                // Process any final MMIO before halting
                dbt_handle_yield(cpu);
                cpu->halted = true;
                break;

            case EXIT_DEBUG:
                putchar(cpu->exit_info & 0xFF);
                fflush(stdout);
                break;

            case EXIT_YIELD:
                dbt_handle_yield(cpu);
                break;

            case EXIT_FAULT_FETCH:
            case EXIT_FAULT_LOAD:
            case EXIT_FAULT_STORE:
                fprintf(stderr, "DBT: Memory fault at PC=0x%08X, addr=0x%08X\n",
                        cpu->pc, cpu->exit_info);
                cpu->halted = true;
                cpu->fault_status = 139;
                break;

            case EXIT_ILLEGAL:
                fprintf(stderr, "DBT: Illegal instruction at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 132;
                break;

            case EXIT_ASSERT_FAIL:
                fprintf(stderr, "DBT: ASSERT_EQ failed at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 134;
                break;

            default:
                fprintf(stderr, "DBT: Unknown exit reason %u at PC=0x%08X\n",
                        cpu->exit_reason, cpu->pc);
                cpu->halted = true;
                break;
        }
    }
}

static inline void execute_cached_block(dbt_cpu_state_t *cpu, translated_block_t *block) {
    g_dbt_block_pc = block ? block->guest_pc : 0;
    g_dbt_block_code = (uintptr_t)(block ? block->host_code : NULL);
    g_dbt_block_size = block ? block->host_size : 0;
    execute_translated(cpu, (translated_block_fn)(block ? block->host_code : NULL));
}

// Stage 2 dispatcher (with block cache and chaining)
static void run_dbt_stage2(dbt_cpu_state_t *cpu, block_cache_t *cache) {
    translate_ctx_t ctx;
    translate_init_cached(&ctx, cpu, cache);
    uint64_t dispatch_iter = 0;

    while (!cpu->halted) {
        // Look up block in cache
        translated_block_t *block = cache_lookup(cache, cpu->pc);

        if (!block) {
            // Translate and cache new block
            if (profile_timing) {
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
                bool sample_now = (dispatch_iter % profile_sample_rate) == 0;
                if (sample_now) {
                    uint64_t t0 = rdtsc();
                    block = translate_block_cached(&ctx, cpu->pc);
                    profile_translate_cycles += rdtsc() - t0;
                } else {
                    block = translate_block_cached(&ctx, cpu->pc);
                }
#else
                block = translate_block_cached(&ctx, cpu->pc);
#endif
            } else {
                block = translate_block_cached(&ctx, cpu->pc);
            }
            if (!block) {
                fprintf(stderr, "DBT: Translation failed at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                break;
            }
        }

        // Execute translated code
        // With chaining, this may execute multiple blocks before returning
        if (profile_timing) {
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
            bool sample_now = (dispatch_iter % profile_sample_rate) == 0;
            if (sample_now) {
                uint64_t t0 = rdtsc();
                execute_cached_block(cpu, block);
                profile_exec_cycles += rdtsc() - t0;
            } else {
                execute_cached_block(cpu, block);
            }
#else
            execute_cached_block(cpu, block);
#endif
        } else {
            execute_cached_block(cpu, block);
        }

        dbt_trace_branch_exit(cache, block, cpu);

        dispatch_iter++;

        // Check probe flag
        if (__builtin_expect(g_dbt_probe && g_dbt_probe->flag, 0)) {
            dbt_process_probe(g_dbt_probe, cpu);
        }

        // Handle exit reason
        switch (cpu->exit_reason) {
            case EXIT_BRANCH:
            case EXIT_INDIRECT:
            case EXIT_BLOCK_END:
                // Continue to next block
                break;

            case EXIT_HALT:
                // Process any final MMIO before halting
                dbt_handle_yield(cpu);
                cpu->halted = true;
                break;

            case EXIT_DEBUG:
                putchar(cpu->exit_info & 0xFF);
                fflush(stdout);
                break;

            case EXIT_YIELD:
                dbt_handle_yield(cpu);
                break;

            case EXIT_FAULT_FETCH:
            case EXIT_FAULT_LOAD:
            case EXIT_FAULT_STORE:
                fprintf(stderr, "DBT: Memory fault at PC=0x%08X, addr=0x%08X\n",
                        cpu->pc, cpu->exit_info);
                cpu->halted = true;
                cpu->fault_status = 139;
                break;

            case EXIT_ILLEGAL:
                fprintf(stderr, "DBT: Illegal instruction at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 132;
                break;

            case EXIT_ASSERT_FAIL:
                fprintf(stderr, "DBT: ASSERT_EQ failed at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 134;
                break;

            default:
                fprintf(stderr, "DBT: Unknown exit reason %u at PC=0x%08X\n",
                        cpu->exit_reason, cpu->pc);
                cpu->halted = true;
                break;
        }
    }
}

// Stage 3 dispatcher (with inline indirect branch lookup)
static void run_dbt_stage3(dbt_cpu_state_t *cpu, block_cache_t *cache) {
    translate_ctx_t ctx;
    translate_init_cached(&ctx, cpu, cache);
    ctx.inline_lookup_enabled = true;  // Enable Stage 3 inline lookup
#if defined(__aarch64__)
    ctx.ras_enabled = false;  // dead on a64: see translate_a64.c translate_init
#else
    ctx.ras_enabled = true;             // Enable Stage 3 Phase 2 RAS
#endif
    uint64_t dispatch_iter = 0;

    while (!cpu->halted) {
        // Look up block in cache
        translated_block_t *block = cache_lookup(cache, cpu->pc);

        if (!block) {
            // Translate and cache new block
            if (profile_timing) {
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
                bool sample_now = (dispatch_iter % profile_sample_rate) == 0;
                if (sample_now) {
                    uint64_t t0 = rdtsc();
                    block = translate_block_cached(&ctx, cpu->pc);
                    profile_translate_cycles += rdtsc() - t0;
                } else {
                    block = translate_block_cached(&ctx, cpu->pc);
                }
#else
                block = translate_block_cached(&ctx, cpu->pc);
#endif
            } else {
                block = translate_block_cached(&ctx, cpu->pc);
            }
            if (!block) {
                fprintf(stderr, "DBT: Translation failed at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                break;
            }
        }

        // Execute translated code
        // With chaining + inline lookup, this may execute many blocks
        if (profile_timing) {
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
            bool sample_now = (dispatch_iter % profile_sample_rate) == 0;
            if (sample_now) {
                uint64_t t0 = rdtsc();
                execute_cached_block(cpu, block);
                profile_exec_cycles += rdtsc() - t0;
            } else {
                execute_cached_block(cpu, block);
            }
#else
            execute_cached_block(cpu, block);
#endif
        } else {
            execute_cached_block(cpu, block);
        }

        dbt_trace_branch_exit(cache, block, cpu);

        dispatch_iter++;

        // Check probe flag
        if (__builtin_expect(g_dbt_probe && g_dbt_probe->flag, 0)) {
            dbt_process_probe(g_dbt_probe, cpu);
        }

        // Track indirect branch statistics when we return to dispatcher
        if (cpu->exit_reason == EXIT_INDIRECT) {
            cache->inline_miss_count++;
        }
        if (block->side_exit_count > 0) {
            for (int i = 0; i < block->side_exit_count; i++) {
                uint32_t pc = block->side_exit_pcs[i];
                uint32_t idx = cache_hash(pc);
                cache->side_exit_total_profile[idx]++;
                cache->side_exit_pc_hint[idx] = pc;
                // Track unique PCs for reporting
                bool seen = false;
                for (uint32_t j = 0; j < cache->side_exit_pc_count; j++) {
                    if (cache->side_exit_pc_list[j] == pc) {
                        seen = true;
                        break;
                    }
                }
                if (!seen && cache->side_exit_pc_count < 1024) {
                    cache->side_exit_pc_list[cache->side_exit_pc_count++] = pc;
                }
            }
        }
        if (cpu->exit_reason == EXIT_BRANCH && cpu->exit_info != 0) {
            uint32_t pc = cpu->exit_info;
            uint32_t idx = cache_hash(pc);
            cache->side_exit_taken_profile[idx]++;
            cache->side_exit_pc_hint[idx] = pc;
            bool seen = false;
            for (uint32_t j = 0; j < cache->side_exit_pc_count; j++) {
                if (cache->side_exit_pc_list[j] == pc) {
                    seen = true;
                    break;
                }
            }
            if (!seen && cache->side_exit_pc_count < 1024) {
                cache->side_exit_pc_list[cache->side_exit_pc_count++] = pc;
            }
            cpu->exit_info = 0;
        }

        // Handle exit reason
        switch (cpu->exit_reason) {
            case EXIT_BRANCH:
            case EXIT_INDIRECT:
            case EXIT_BLOCK_END:
                // Continue to next block
                break;

            case EXIT_HALT:
                // Process any final MMIO before halting
                dbt_handle_yield(cpu);
                cpu->halted = true;
                break;

            case EXIT_DEBUG:
                putchar(cpu->exit_info & 0xFF);
                fflush(stdout);
                break;

            case EXIT_YIELD:
                dbt_handle_yield(cpu);
                break;

            case EXIT_FAULT_FETCH:
            case EXIT_FAULT_LOAD:
            case EXIT_FAULT_STORE:
                fprintf(stderr, "DBT: Memory fault at PC=0x%08X, addr=0x%08X\n",
                        cpu->pc, cpu->exit_info);
                if (trace_branch_exit_enabled && block) {
                    uint32_t guest_end = block->guest_pc + block->guest_size;
                    fprintf(stderr,
                            "dbt-fault-context block_pc=0x%08X block_end=0x%08X host_size=%u exits=%u side_exits=%u\n",
                            block->guest_pc, guest_end, block->host_size,
                            block->exit_count, block->side_exit_count);
                }
                cpu->halted = true;
                cpu->fault_status = 139;
                break;

            case EXIT_ILLEGAL:
                fprintf(stderr, "DBT: Illegal instruction at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 132;
                break;

            case EXIT_ASSERT_FAIL:
                fprintf(stderr, "DBT: ASSERT_EQ failed at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 134;
                break;

            default:
                fprintf(stderr, "DBT: Unknown exit reason %u at PC=0x%08X\n",
                        cpu->exit_reason, cpu->pc);
                cpu->halted = true;
                break;
        }
    }
}

// Stage 4 dispatcher (with superblock extension)
#if DBT_TIER
// ---- The function tier's calls out (tier.h) -------------------------------
// A tiered function calls a guest function outside the tier by running it
// here, nested: lr is a sentinel, one per depth, and the run ends when the
// guest returns to it.  A guest longjmp past a tiered frame shows as a
// return to an outer depth's sentinel, and the host unwinds to that depth.
// _setjmp, not setjmp: macOS's saves the signal mask, a system call on
// every call out, and the DBT changes no mask in between.
// A longjmp itself is done by the host (dbt_tier_longjmp), which unwinds
// to the level that was running setjmp's caller.
#define TIER_SENTINEL(d) (0xFFF00000u + 4u * (uint32_t)(d))
#define TIER_MAX_DEPTH 65536
static dbt_cpu_state_t *tier_cpu;
static translate_ctx_t *tier_ctx;
static block_cache_t *tier_cache;
static jmp_buf tier_top;
static jmp_buf *tier_level[TIER_MAX_DEPTH];     // [0]: the main dispatcher's
static uint32_t tier_level_sp[TIER_MAX_DEPTH];  // guest sp at the call the level runs
static int tier_depth;
// A level entered by dbt_tier_enter and not by tier_nest: the host sp of
// the frame its registers are saved in, which does for its jmp_buf
static void *tier_level_host[TIER_MAX_DEPTH];

// Run a block as execute_translated does, for a level of its own: every
// callee-saved register is saved once, for the block and for a longjmp
// both.  0: the block came back.  dbt_tier_leave comes back in its place,
// with a level's code (1 or 2, as _setjmp's in tier_nest).
int dbt_tier_enter(dbt_cpu_state_t *cpu, uint8_t *mem_base, void *block, void *compact_table,
                   void **host_sp) __asm__("dbt_tier_enter");
_Noreturn void dbt_tier_leave(void *host_sp, int code) __asm__("dbt_tier_leave");
#if defined(__aarch64__)
__asm__(
    ".text\n"
    ".p2align 4\n"
    "dbt_tier_enter:\n"
    "    stp x29, x30, [sp, #-160]!\n"
    "    mov x29, sp\n"
    "    stp x19, x20, [sp, #16]\n"
    "    stp x21, x22, [sp, #32]\n"
    "    stp x23, x24, [sp, #48]\n"
    "    stp x25, x26, [sp, #64]\n"
    "    stp x27, x28, [sp, #80]\n"
    "    stp d8, d9, [sp, #96]\n"
    "    stp d10, d11, [sp, #112]\n"
    "    stp d12, d13, [sp, #128]\n"
    "    stp d14, d15, [sp, #144]\n"
    "    str x29, [x4]\n"
    "    mov x20, x0\n"
    "    mov x21, x1\n"
    "    mov x22, x3\n"
    "    blr x2\n"
    "    mov w0, #0\n"
    "1:  ldp x19, x20, [sp, #16]\n"
    "    ldp x21, x22, [sp, #32]\n"
    "    ldp x23, x24, [sp, #48]\n"
    "    ldp x25, x26, [sp, #64]\n"
    "    ldp x27, x28, [sp, #80]\n"
    "    ldp x29, x30, [sp], #160\n"
    "    ret\n"
    ".p2align 4\n"
    "dbt_tier_leave:\n"
    "    mov sp, x0\n"
    "    mov w0, w1\n"
    "    ldp d8, d9, [sp, #96]\n"
    "    ldp d10, d11, [sp, #112]\n"
    "    ldp d12, d13, [sp, #128]\n"
    "    ldp d14, d15, [sp, #144]\n"
    "    b 1b\n");
#else   // x86-64
// rsp is 8 mod 16 on entry, as after any call, and so again after the six
// pushes: 8 more, and the block starts with it 8 mod 16, which its stubs'
// host calls rely on (execute_translated)
__asm__(
    ".text\n"
    ".p2align 4\n"
    "dbt_tier_enter:\n"
    "    push %rbp\n"
    "    push %rbx\n"
    "    push %r12\n"
    "    push %r13\n"
    "    push %r14\n"
    "    push %r15\n"
    "    sub $8, %rsp\n"
    "    mov %rsp, (%r8)\n"
    "    mov %rdi, %rbp\n"
    "    mov %rsi, %r14\n"
    "    mov %rcx, %r13\n"
    "    call *%rdx\n"
    "    xor %eax, %eax\n"
    "1:  add $8, %rsp\n"
    "    pop %r15\n"
    "    pop %r14\n"
    "    pop %r13\n"
    "    pop %r12\n"
    "    pop %rbx\n"
    "    pop %rbp\n"
    "    ret\n"
    ".p2align 4\n"
    "dbt_tier_leave:\n"
    "    mov %rdi, %rsp\n"
    "    mov %esi, %eax\n"
    "    jmp 1b\n");
#endif

// back to level k of the host stack
_Noreturn static void tier_leave(int k, int code) {
    if (tier_level_host[k]) dbt_tier_leave(tier_level_host[k], code);
    _longjmp(*tier_level[k], code);
}
// tier_depth changes, and with it the sentinel a call between functions of
// the DBT's own tier puts in lr (cpu->tier_lr)
static void tier_set_depth(dbt_cpu_state_t *cpu, int d) {
    tier_depth = d;
    cpu->tier_lr = TIER_SENTINEL(d + 1);
}
static uint64_t tier_callouts, tier_unwinds, tier_direct;
// with -v: the call-outs by target, what a library could take next
#define TIER_TARGETS 1024
static uint32_t tier_target_pc[TIER_TARGETS];
static uint64_t tier_target_n[TIER_TARGETS];
static bool tier_count_targets;

static void tier_count_target(uint32_t pc) {
    for (uint32_t k = 0; k < TIER_TARGETS; k++) {
        uint32_t i = ((pc >> 2) + k) & (TIER_TARGETS - 1);
        if (tier_target_pc[i] == pc && tier_target_n[i]) { tier_target_n[i]++; return; }
        if (!tier_target_n[i]) { tier_target_pc[i] = pc; tier_target_n[i] = 1; return; }
    }
}

static void tier_print_targets(void) {
    fprintf(stderr, "DBT: tier: calls out by target (top 12)\n");
    for (int r = 0; r < 12; r++) {
        int best = -1;
        for (int k = 0; k < TIER_TARGETS; k++)
            if (tier_target_n[k] && (best < 0 || tier_target_n[k] > tier_target_n[best])) best = k;
        if (best < 0) break;
        fprintf(stderr, "  0x%08X  %" PRIu64 "\n", tier_target_pc[best], tier_target_n[best]);
        tier_target_n[best] = 0;
    }
}

static inline void execute_cached_block(dbt_cpu_state_t *cpu, translated_block_t *block);

// A call out to a routine the DBT runs natively, done here without a
// nested run: the same checks as emit_stub_range_check_a64, the same host
// calls as the stubs.  A range the stub would fault on goes to the nested
// run, where the stub faults as it always has.
static bool tier_range_ok(const dbt_cpu_state_t *cpu, uint32_t addr, uint32_t size, bool store)
{
    if (cpu->bounds_checks_disabled || size == 0) return true;
    if (size > cpu->mem_size || addr > cpu->mem_size - size) return false;
    if (!cpu->mmio_enabled && cpu->mmio_base != 0 &&
        !(addr + size <= cpu->mmio_base || addr >= cpu->mmio_base + 0x10000u)) return false;
    if (store && cpu->wxorx_enabled) {
        uint32_t lim = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
        if (lim > 0 && addr < lim) return false;
    }
    return true;
}

static int tier_memcmp_exact(const unsigned char *a, const unsigned char *b, uint32_t n)
{
    for (uint32_t i = 0; i < n; i++)   // as s32_memcmp_exact_a64
        if (a[i] != b[i]) return (int)a[i] - (int)b[i];
    return 0;
}

static bool tier_native(dbt_cpu_state_t *cpu, uint32_t pc, uint32_t a3, uint32_t a4, uint32_t a5)
{
    uint8_t *m = cpu->mem_base;
    if (!cpu->intrinsics_enabled) return false;
    if (pc == cpu->intrinsic_memcpy || pc == cpu->intrinsic_memmove) {
        if (a5 && !(tier_range_ok(cpu, a4, a5, false) && tier_range_ok(cpu, a3, a5, true))) return false;
        if (a5) {
            if (pc == cpu->intrinsic_memmove) memmove(m + a3, m + a4, a5);
            else memcpy(m + a3, m + a4, a5);
        }
        cpu->regs[1] = a3;
        return true;
    }
    if (pc == cpu->intrinsic_memset) {
        if (a5 && !tier_range_ok(cpu, a3, a5, true)) return false;
        if (a5) memset(m + a3, (int)a4, a5);
        cpu->regs[1] = a3;
        return true;
    }
    if (pc == cpu->intrinsic_memcmp) {
        if (a5 && !(tier_range_ok(cpu, a3, a5, false) && tier_range_ok(cpu, a4, a5, false))) return false;
        cpu->regs[1] = a5 ? (uint32_t)tier_memcmp_exact(m + a3, m + a4, a5) : 0;
        return true;
    }
    return false;
}

static uint64_t tier_call(dbt_cpu_state_t *cpu, uint32_t pc, uint32_t keep_sp);
static uint64_t tier_nest(dbt_cpu_state_t *cpu, uint32_t pc, uint32_t (*resume)(uint32_t *, uint8_t *),
                           bool rest, uint32_t keep_sp, uint32_t keep_lr);
static uint32_t ftier_deopts;
static uint64_t ftier_resumed;

// A call out of a library of the LLVM tier (tier.py), the arguments in
// host registers
static uint64_t dbt_tier_callout(uint8_t *mem, uint32_t pc, uint32_t a3, uint32_t a4, uint32_t a5, uint32_t a6,
                                 uint32_t a7, uint32_t a8, uint32_t sp, uint32_t r9, uint32_t r10)
{
    dbt_cpu_state_t *cpu = tier_cpu;
    (void)mem;   // the library's view of what this may touch (tier.py)
    uint32_t keep_sp = cpu->regs[29];
    cpu->regs[3] = a3; cpu->regs[4] = a4; cpu->regs[5] = a5; cpu->regs[6] = a6;
    cpu->regs[7] = a7; cpu->regs[8] = a8; cpu->regs[9] = r9; cpu->regs[10] = r10;
    cpu->regs[29] = sp;
    return tier_call(cpu, pc, keep_sp);
}

// A failed access check in a function of the DBT's own tier: the fault
// the blocks report, and the end of the run
static void dbt_ftier_fault(uint32_t pc, uint32_t addr)
{
    dbt_cpu_state_t *cpu = tier_cpu;
    cpu->pc = pc;
    cpu->exit_info = addr;
    fprintf(stderr, "DBT: Memory fault at PC=0x%08X, addr=0x%08X\n", pc, addr);
    cpu->halted = true;
    cpu->fault_status = 139;
    _longjmp(tier_top, 1);
}

// A direct call between functions of the DBT's own tier whose callee went
// back to the blocks partway, at pc: the rest at a new level, whose
// sentinel the caller has put in lr already (TIER_SENTINEL(tier_depth + 1))
static uint64_t dbt_ftier_finish(uint32_t pc, uint32_t sp)
{
    dbt_cpu_state_t *cpu = tier_cpu;
    ftier_resumed++;
    return tier_nest(cpu, pc, NULL, true, sp, cpu->regs[31]);
}

// A counter of S32_FTIER=jit ran out: the functions that have become warm
// are translated and their entry blocks patched into hook stubs.  At any
// depth: nothing is freed.
static void ftier_jit(void)
{
    dbt_ftier_wanted = 0;
    if (!dbt_ftier_osr_only(tier_cpu->pc)) {
        const uint32_t *added;
        int n = dbt_ftier_jit_wave(tier_cpu, &added);
        for (int i = 0; i < n; i++) dbt_ftier_patch_entry(tier_ctx, added[i]);
    }
    // the activation whose counter ran out, if its function is translated
    // now: on in it, from the loop head the blocks stopped at
    uint32_t next;
    if (dbt_ftier_osr(tier_cpu, tier_cpu->pc, &next)) tier_cpu->pc = next;
}

// A call from a function of the DBT's own tier to memcpy, memmove, memset
// or memcmp, the arguments in host registers: the native routine, or if
// it declines (a range that would fault), the guest's, as a call out
static uint64_t dbt_ftier_native(uint32_t pc, uint32_t a3, uint32_t a4, uint32_t a5, uint32_t sp)
{
    dbt_cpu_state_t *cpu = tier_cpu;
    if (tier_native(cpu, pc, a3, a4, a5))
        return (uint64_t)cpu->regs[1] | ((uint64_t)cpu->regs[2] << 32);
    cpu->regs[3] = a3; cpu->regs[4] = a4; cpu->regs[5] = a5;
    cpu->regs[29] = sp;
    return tier_call(cpu, pc, sp);
}

// A call from a function of the DBT's own tier to a hooked routine, the
// arguments and sp in the register file: the hook, or if it declines the
// guest's own, as a call out
static uint64_t dbt_ftier_hook(uint32_t def, uint32_t decline_pc)
{
    dbt_cpu_state_t *cpu = tier_cpu;
    uint32_t sp = cpu->regs[29];
    if (dbt_hook_run(cpu, cpu->mem_base, def) == HK_DONE)
        return (uint64_t)cpu->regs[1] | ((uint64_t)cpu->regs[2] << 32);
    tier_callouts++;
    return tier_nest(cpu, decline_pc, NULL, false, sp, cpu->regs[31]);
}

// A call out of a function of the DBT's own tier: it has stored the
// arguments, and sp, that differ from the register file
static uint64_t dbt_ftier_callout(uint32_t pc)
{
    return tier_call(tier_cpu, pc, tier_cpu->regs[29]);
}


// The callees the blocks run, by address: what tier_call found the last
// time, that the target is no thunk, native routine or hook, and its block.
// A loop around a call out makes one every few nanoseconds (DBT-44).  A new
// hook, which a function the tier takes is, or a flush of the blocks
// empties it.
#define TIER_KNOWN 256
static struct { uint32_t pc; translated_block_t *block; } tier_known[TIER_KNOWN];
static int tier_known_hooks = -1;
static uint64_t tier_known_flushes;

static inline translated_block_t *tier_known_at(const dbt_cpu_state_t *cpu, uint32_t pc) {
    if (cpu->num_hooks != tier_known_hooks || tier_cache->flush_count != tier_known_flushes) return NULL;
    uint32_t i = (pc >> 2) & (TIER_KNOWN - 1);
    return tier_known[i].pc == pc ? tier_known[i].block : NULL;
}

static void tier_known_add(const dbt_cpu_state_t *cpu, uint32_t pc, translated_block_t *block) {
    if (cpu->num_hooks != tier_known_hooks || tier_cache->flush_count != tier_known_flushes) {
        memset(tier_known, 0, sizeof tier_known);
        tier_known_hooks = cpu->num_hooks;
        tier_known_flushes = tier_cache->flush_count;
    }
    uint32_t i = (pc >> 2) & (TIER_KNOWN - 1);
    tier_known[i].pc = pc;
    tier_known[i].block = block;
}

static uint64_t tier_level_run(dbt_cpu_state_t *cpu, uint32_t pc, uint32_t (*resume)(uint32_t *, uint8_t *),
                               bool ran, uint32_t level_sp, uint32_t keep_sp, uint32_t keep_lr);

// tier_nest for a callee whose block is known.  Nearly always the callee
// runs from block to block and returns; whatever else it does, tier_level_run
// goes on with at the same level.
static uint64_t tier_known_run(dbt_cpu_state_t *cpu, uint32_t pc, const translated_block_t *block,
                               uint32_t keep_sp, uint32_t keep_lr)
{
    int d = tier_depth + 1;
    if (d >= TIER_MAX_DEPTH) return tier_nest(cpu, pc, NULL, false, keep_sp, keep_lr);
    tier_set_depth(cpu, d);
    uint32_t level_sp = cpu->regs[29] < keep_sp ? cpu->regs[29] : keep_sp;
    tier_level_sp[d] = level_sp;
    cpu->regs[31] = TIER_SENTINEL(d);
    cpu->pc = pc;
    g_dbt_block_pc = pc;
    g_dbt_block_code = (uintptr_t)block->host_code;
    g_dbt_block_size = block->host_size;
    int back = dbt_tier_enter(cpu, cpu->mem_base, block->host_code, cpu->compact_table, &tier_level_host[d]);
    tier_set_depth(cpu, d - 1);
    if (back == 1 || (back == 0 && cpu->pc == TIER_SENTINEL(d) && !dbt_ftier_wanted && !cpu->halted &&
                      (cpu->exit_reason == EXIT_INDIRECT || cpu->exit_reason == EXIT_BRANCH))) {
        cpu->regs[29] = keep_sp;
        cpu->regs[31] = keep_lr;
        return (uint64_t)cpu->regs[1] | ((uint64_t)cpu->regs[2] << 32);
    }
    return tier_level_run(cpu, cpu->pc, NULL, back == 0, level_sp, keep_sp, keep_lr);
}

// Run guest code at a new level until it returns to the level's sentinel:
// from pc, or after resume (a function of the DBT's own tier) went back
// to the blocks partway, which then return to the sentinel.  The callee's
// arguments are in the register file already; sp is keep_sp again
// afterwards.  rest: it is the rest of a function, whose lr is in the
// register file already (the sentinel its caller put there, or a value it
// wrote itself)
static uint64_t tier_nest(dbt_cpu_state_t *cpu, uint32_t pc, uint32_t (*resume)(uint32_t *, uint8_t *),
                           bool rest, uint32_t keep_sp, uint32_t keep_lr)
{
    // the caller's sp: a longjmp to above it leaves this level behind
    uint32_t level_sp = cpu->regs[29] < keep_sp ? cpu->regs[29] : keep_sp;
    if (!rest) cpu->regs[31] = TIER_SENTINEL(tier_depth + 1);
    return tier_level_run(cpu, pc, resume, false, level_sp, keep_sp, keep_lr);
}

// As tier_nest, lr in the register file already.  ran: a block of this
// level has run (tier_known_run), and what it came back with is to be seen to
static uint64_t tier_level_run(dbt_cpu_state_t *cpu, uint32_t pc, uint32_t (*resume)(uint32_t *, uint8_t *),
                               bool ran, uint32_t level_sp, uint32_t keep_sp, uint32_t keep_lr)
{
    int d = tier_depth + 1;
    tier_set_depth(cpu, d);
    if (d >= TIER_MAX_DEPTH) {
        fprintf(stderr, "DBT: tier: calls out nested %d deep\n", d);
        abort();
    }
    jmp_buf here;
    tier_level[d] = &here;
    tier_level_host[d] = NULL;
    tier_level_sp[d] = level_sp;
    int back = _setjmp(here);       // 1: returned to, 2: on from cpu->pc (dbt_tier_longjmp)
    if (back == 0) {
        cpu->pc = pc;
        if (resume) {
            tier_direct++;
            uint32_t r = resume(cpu->regs, cpu->mem_base);
            if (r) { ftier_resumed++; cpu->pc = r; }
            else cpu->pc = TIER_SENTINEL(d);
        }
    }
    if (back != 1) {
        if (back == 0 && ran) goto seen_to;
        for (;;) {
            if (cpu->pc >= TIER_SENTINEL(0) && cpu->pc <= TIER_SENTINEL(TIER_MAX_DEPTH - 1)) {
                int k = (int)((cpu->pc - TIER_SENTINEL(0)) / 4);
                if (k == d) break;
                if (k > 0 && k < d) {
                    tier_unwinds++;
                    tier_set_depth(cpu, k);
                    tier_leave(k, 1);
                }
                fprintf(stderr, "DBT: tier: a return to depth %d at depth %d\n", k, d);
                abort();
            }
            translated_block_t *block = cache_lookup(tier_cache, cpu->pc);
            if (!block) {
                tier_ctx->superblock_depth = 0;
                block = translate_block_cached(tier_ctx, cpu->pc);
                if (!block) {
                    fprintf(stderr, "DBT: Translation failed at PC=0x%08X\n", cpu->pc);
                    cpu->halted = true;
                }
            }
            if (block) execute_cached_block(cpu, block);
        seen_to:
            if (__builtin_expect(dbt_ftier_wanted, 0)) ftier_jit();
            if (!cpu->halted) switch (cpu->exit_reason) {
            case EXIT_BRANCH: case EXIT_INDIRECT: case EXIT_BLOCK_END:
                break;
            case EXIT_HALT:
                dbt_handle_yield(cpu);
                cpu->halted = true;
                break;
            case EXIT_DEBUG:
                putchar(cpu->exit_info & 0xFF);
                fflush(stdout);
                break;
            case EXIT_YIELD:
                dbt_handle_yield(cpu);
                break;
            case EXIT_FAULT_FETCH: case EXIT_FAULT_LOAD: case EXIT_FAULT_STORE:
                fprintf(stderr, "DBT: Memory fault at PC=0x%08X, addr=0x%08X\n", cpu->pc, cpu->exit_info);
                cpu->halted = true;
                cpu->fault_status = 139;
                break;
            case EXIT_ILLEGAL:
                fprintf(stderr, "DBT: Illegal instruction at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 132;
                break;
            case EXIT_ASSERT_FAIL:
                fprintf(stderr, "DBT: ASSERT_EQ failed at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 134;
                break;
            default:
                fprintf(stderr, "DBT: Unknown exit reason %u at PC=0x%08X\n", cpu->exit_reason, cpu->pc);
                cpu->halted = true;
                break;
            }
            if (cpu->halted) _longjmp(tier_top, 1);
        }
    }
    tier_set_depth(cpu, d - 1);
    cpu->regs[29] = keep_sp;
    cpu->regs[31] = keep_lr;
    return (uint64_t)cpu->regs[1] | ((uint64_t)cpu->regs[2] << 32);
}

// longjmp, entered as a function of the tier is.  The guest's own does as
// well while the frames it passes are the blocks'; but with tiered frames
// among them their levels, and host stack, would stay until the level that
// ran setjmp's caller returned, which a main loop never does.  So the
// registers are loaded as the guest's longjmp loads them (longjmp_env,
// read from its code), and the host goes back to the dispatcher of the
// innermost level whose caller's frame is still there, sp being below it.
static int32_t longjmp_env[32];     // the offset of each register in the jmp_buf, or -1
static uint32_t dbt_tier_longjmp(uint32_t *regs, uint8_t *mem)
{
    dbt_cpu_state_t *cpu = tier_cpu;
    uint32_t env = regs[3], hi = 0;
    for (int r = 11; r < 32; r++) if ((uint32_t)longjmp_env[r] > hi) hi = (uint32_t)longjmp_env[r];
    if ((uint64_t)env + hi + 4 > cpu->mem_size) {     // where the guest's first load would fault
        for (int r = 11; r < 32; r++)
            if ((uint64_t)env + (uint32_t)longjmp_env[r] + 4 > cpu->mem_size) {
                dbt_ftier_fault(longjmp_env[0] + 4u * (uint32_t)(r - 11), env + (uint32_t)longjmp_env[r]);
            }
    }
    if (regs[4] == 0) regs[4] = 1;
    regs[1] = regs[4];
    for (int r = 11; r < 32; r++) memcpy(&regs[r], mem + env + (uint32_t)longjmp_env[r], 4);
    int k = tier_depth;
    while (k > 0 && tier_level_sp[k] < regs[29]) k--;
    tier_unwinds++;
    tier_set_depth(cpu, k);
    cpu->pc = regs[31];
    tier_leave(k, 2);
}

// Hooks for longjmp, where its code is the C libraries' (runtime/setjmp.s):
// r1 set, r11-r31 loaded from r3's buffer in order, and a return
static void tier_hook_longjmp(dbt_cpu_state_t *cpu, uint32_t addr)
{
    if ((addr & 3) || (uint64_t)addr + 25 * 4 > cpu->code_limit || cpu->num_hooks >= MAX_HOOKS ||
        dbt_hook_at(cpu, addr) >= 0) return;
    const uint32_t *w = (const uint32_t *)(cpu->mem_base + addr);
    decoded_inst_t a = decode_instruction(w[0]), b = decode_instruction(w[1]), c = decode_instruction(w[2]),
                   j = decode_instruction(w[24]);
    if (a.opcode != OP_BNE || a.rs1 + a.rs2 != 4 || (a.rs1 && a.rs2) || a.imm != 4) return;
    if (b.opcode != OP_ADDI || b.rd != 4 || b.rs1 != 0 || b.imm != 1) return;
    if (c.opcode != OP_ADD || c.rd != 1 || c.rs1 + c.rs2 != 4 || (c.rs1 && c.rs2)) return;
    if (j.opcode != OP_JALR || j.rd != 0 || j.rs1 != 31 || j.imm != 0) return;
    int32_t env[32];
    for (int r = 11; r < 32; r++) {
        decoded_inst_t l = decode_instruction(w[3 + r - 11]);
        if (l.opcode != OP_LDW || l.rd != r || l.rs1 != 3 || l.imm < 0) return;
        env[r] = l.imm;
    }
    env[0] = (int32_t)(addr + 12);                  // the first load
    memcpy(longjmp_env, env, sizeof env);
    dbt_hook_t *hk = &cpu->hooks[cpu->num_hooks++];
    memset(hk, 0, sizeof *hk);
    hk->guest_addr = hk->decline_pc = addr;
    hk->tier_fn = (void *)dbt_tier_longjmp;
    hk->tier_resumes = true;
    hk->tier_name = "longjmp";
    if (addr < cpu->hook_lo) cpu->hook_lo = addr;
    if (addr > cpu->hook_hi) cpu->hook_hi = addr;
    cpu->hooks_sorted = false;
}

// A thunk: lui rd, hi; addi rd, rd, lo; jalr r0, rd, imm, a jump to a
// constant address that a pointer may lead to in place of its routine (a
// million of SQLite's memcpy calls come through one).  A call out to one
// goes where it goes, rd set as the thunk sets it, and not by a nested run.
static uint32_t tier_through_thunks(dbt_cpu_state_t *cpu, uint32_t pc)
{
    for (int n = 0; n < 4; n++) {
        if ((pc & 3) || pc > cpu->code_limit || cpu->code_limit - pc < 12) break;
        const uint32_t *w = (const uint32_t *)(cpu->mem_base + pc);
        if ((w[0] & 0x7F) != OP_LUI) break;                 // the common case, cheaply
        decoded_inst_t a = decode_instruction(w[0]), b = decode_instruction(w[1]), c = decode_instruction(w[2]);
        if (a.opcode != OP_LUI || b.opcode != OP_ADDI || c.opcode != OP_JALR) break;
        if (a.rd == 0 || b.rd != a.rd || b.rs1 != a.rd || c.rd != 0 || c.rs1 != a.rd) break;
        uint32_t r = (uint32_t)a.imm + (uint32_t)b.imm;
        cpu->regs[a.rd] = r;
        pc = r + (uint32_t)c.imm;
    }
    return pc;
}

static uint64_t tier_call(dbt_cpu_state_t *cpu, uint32_t pc, uint32_t keep_sp)
{
    tier_callouts++;
    uint32_t keep_lr = cpu->regs[31], called = pc;
    translated_block_t *known = tier_known_at(cpu, pc);
    if (known) {
        if (tier_count_targets) tier_count_target(pc);
        return tier_known_run(cpu, pc, known, keep_sp, keep_lr);
    }
    pc = tier_through_thunks(cpu, pc);
    if (tier_count_targets) tier_count_target(pc);
    uint32_t (*resume)(uint32_t *, uint8_t *) = NULL;
    if (tier_native(cpu, pc, cpu->regs[3], cpu->regs[4], cpu->regs[5])) {
        tier_direct++;
        cpu->regs[29] = keep_sp;
        return (uint64_t)cpu->regs[1] | ((uint64_t)cpu->regs[2] << 32);
    }
    // a hook, or a function of the tier reached by a pointer: called as its
    // stub would call it; a hook that declines runs its guest routine nested
    int hk = dbt_hook_at(cpu, pc);
    if (hk >= 0 && cpu->hooks[hk].tier_resumes) {
        resume = (uint32_t (*)(uint32_t *, uint8_t *))cpu->hooks[hk].tier_fn;
    } else if (hk >= 0) {
        bool done;
        if (cpu->hooks[hk].tier_fn) {
            ((void (*)(uint32_t *, uint8_t *))cpu->hooks[hk].tier_fn)(cpu->regs, cpu->mem_base);
            done = true;
        } else {
            done = dbt_hook_call(cpu, cpu->mem_base, (uint32_t)hk) == HK_DONE;
            if (!done) pc = cpu->hooks[hk].decline_pc;
        }
        if (done) {
            tier_direct++;
            cpu->regs[29] = keep_sp;
            return (uint64_t)cpu->regs[1] | ((uint64_t)cpu->regs[2] << 32);
        }
    }
    if (hk < 0 && pc == called && (known = cache_lookup(tier_cache, pc)) != NULL)
        tier_known_add(cpu, pc, known);
    return tier_nest(cpu, pc, resume, false, keep_sp, keep_lr);
}

// A tiered store to the MMIO doorbell: the DBT services the rings at
// yield, not at the store, and the tier does as the DBT does.
static void dbt_tier_mmio(void) {}

static void run_dbt_stage4(dbt_cpu_state_t *cpu, block_cache_t *cache);

// The top level, where a nested run that ends the program comes back to.
static void run_dbt_stage4_tier(dbt_cpu_state_t *cpu, block_cache_t *cache) {
    tier_set_depth(cpu, 0);
    if (_setjmp(tier_top) == 0) run_dbt_stage4(cpu, cache);
    tier_set_depth(cpu, 0);
}
#endif

static void run_dbt_stage4(dbt_cpu_state_t *cpu, block_cache_t *cache) {
    translate_ctx_t ctx;
    translate_init_cached(&ctx, cpu, cache);
    ctx.inline_lookup_enabled = !(paranoid_mode || dbt_no_chain);
#if defined(__aarch64__)
    ctx.ras_enabled = false;  // dead on a64: see translate_a64.c translate_init
#else
    ctx.ras_enabled = !(paranoid_mode || dbt_no_chain);
#endif
    // SLOW32_PARANOID_SB=1 keeps superblocks on under paranoid — the shadow
    // chases in-block control flow, so superblocks verify like-for-like.
    {
        static int paranoid_sb = -1;
        if (paranoid_sb < 0) {
            const char *env = getenv("SLOW32_PARANOID_SB");
            paranoid_sb = (env && atoi(env) != 0) ? 1 : 0;
        }
        ctx.superblock_enabled = (paranoid_mode && !paranoid_sb) ? false : superblock_enabled;
    }
    ctx.profile_side_exits = profile_side_exits;
    ctx.side_exit_info_enabled = profile_side_exits;   // Study-only diagnostics
    ctx.avoid_backedge_extend = avoid_backedge_extend;
    ctx.peephole_enabled = paranoid_mode ? false : peephole_enabled;
    // Keep the register cache ON under paranoid (honoring -R): the cache must
    // flush to the canonical register file at every block exit, which is
    // exactly the contract the lockstep shadow verifies. Forcing it off here
    // made reg-cache miscompiles invisible to --paranoid.
    ctx.reg_cache_enabled = reg_cache_enabled;
    ctx.strict_carry = strict_carry_enabled;
#if DBT_TIER
    tier_cpu = cpu; tier_ctx = &ctx; tier_cache = cache;
#endif
    volatile uint64_t dispatch_iter = 0;            // (kept across the _setjmp below)
    /* SLOW32_DBT_DISPATCH_HIST=1: which guest PCs reach the dispatcher, and
     * how often -- a block exit that is not chained shows here as a PC
     * looked up once per execution (the COBOL islands' mulhu loop made
     * three million lookups where the udiv one made six hundred) */
    static uint32_t dh_pc[4096]; static uint64_t dh_n[4096]; int dh_on;
    { const char *e = getenv("SLOW32_DBT_DISPATCH_HIST"); dh_on = e && e[0] && strcmp(e, "0") != 0; }
#if DBT_TIER
    jmp_buf here;                                   // level 0: on from cpu->pc (dbt_tier_longjmp)
    tier_level[0] = &here;
    (void)_setjmp(here);
#endif

    while (!cpu->halted) {
        // Look up block in cache
        translated_block_t *block = cache_lookup(cache, cpu->pc);
        if (dh_on) { uint32_t h = (cpu->pc >> 2) & 4095; for (int k = 0; k < 4096; k++) { uint32_t i = (h + k) & 4095; if (dh_n[i] == 0 || dh_pc[i] == cpu->pc) { dh_pc[i] = cpu->pc; dh_n[i]++; break; } } }

        if (!block) {
            // Reset superblock depth for new translation
            ctx.superblock_depth = 0;

            // Translate and cache new block (may be a superblock)
            if (profile_timing) {
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
                bool sample_now = (dispatch_iter % profile_sample_rate) == 0;
                if (sample_now) {
                    uint64_t t0 = rdtsc();
                    block = translate_block_cached(&ctx, cpu->pc);
                    profile_translate_cycles += rdtsc() - t0;
                } else {
                    block = translate_block_cached(&ctx, cpu->pc);
                }
#else
                block = translate_block_cached(&ctx, cpu->pc);
#endif
            } else {
                block = translate_block_cached(&ctx, cpu->pc);
            }
            if (!block) {
                fprintf(stderr, "DBT: Translation failed at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                break;
            }
        }

        dbt_trace_block_exits(block);
        dbt_trace_block_regs(cpu, block);
        if (trace_replay_enabled && block && block->guest_pc == trace_replay_block_pc) {
            trace_replay_pre_valid = true;
            trace_replay_pre_block_pc = block->guest_pc;
            memcpy(trace_replay_pre_regs, cpu->regs, sizeof(trace_replay_pre_regs));
        } else {
            trace_replay_pre_valid = false;
        }

        // Paranoid mode: snapshot and pre-execute shadow before DBT runs
        // (shadow must read memory in its pre-block state)
        if (paranoid_mode) {
            shadow_snapshot(&paranoid_shadow, cpu);
            shadow_pre_execute(&paranoid_shadow, block);
        } else if (paranoid_lite_mode) {
            shadow_snapshot(&paranoid_shadow, cpu);
            shadow_lite_pre_execute(&paranoid_shadow, block);
        }

        // Execute translated code
        if (profile_timing) {
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
            bool sample_now = (dispatch_iter % profile_sample_rate) == 0;
            if (sample_now) {
                uint64_t t0 = rdtsc();
                execute_cached_block(cpu, block);
                profile_exec_cycles += rdtsc() - t0;
            } else {
                execute_cached_block(cpu, block);
            }
#else
            execute_cached_block(cpu, block);
#endif
        } else {
            execute_cached_block(cpu, block);
        }

        // Paranoid mode: verify after execution
        if (paranoid_mode || paranoid_lite_mode) {
            shadow_verify(&paranoid_shadow, cpu, block, dispatch_iter);
        }
#if DBT_TIER
        if (__builtin_expect(dbt_ftier_wanted, 0)) ftier_jit();
#endif

        dbt_trace_branch_exit(cache, block, cpu);

        // Temporary debug: trace register state after each block.  The
        // environment is read once: a getenv on every return to the
        // dispatcher was 3.5% of an I/O-bound COBOL program's host time
        static int s5_regdump = -1;
        if (__builtin_expect(s5_regdump < 0, 0)) s5_regdump = getenv("S5_REGDUMP") != NULL;
        if (__builtin_expect(s5_regdump, 0)) {
            fprintf(stderr, "[S5-DISP] blk=0x%08X exit=%u pc=0x%08X r1=0x%08X r3=0x%08X r11=0x%08X r12=0x%08X r13=0x%08X sp=0x%08X fp=0x%08X lr=0x%08X\n",
                    block->guest_pc, cpu->exit_reason, cpu->pc,
                    cpu->regs[1], cpu->regs[3], cpu->regs[11], cpu->regs[12], cpu->regs[13],
                    cpu->regs[29], cpu->regs[30], cpu->regs[31]);
        }

        dispatch_iter++;

        // Check probe flag
        if (__builtin_expect(g_dbt_probe && g_dbt_probe->flag, 0)) {
            dbt_process_probe(g_dbt_probe, cpu);
        }

        // Track indirect branch statistics when we return to dispatcher
        if (cpu->exit_reason == EXIT_INDIRECT) {
            cache->inline_miss_count++;
        }
        if (profile_side_exits && block->side_exit_count > 0) {
            for (int i = 0; i < block->side_exit_count; i++) {
                uint32_t pc = block->side_exit_pcs[i];
                cache->side_exit_total_profile[cache_hash(pc)]++;
            }
            // Identify which side exit was taken by matching cpu->pc
            // against the block's exit targets (no longer stored in exit_info)
            if (cpu->exit_reason == EXIT_BRANCH) {
                for (int i = 0; i < block->exit_count; i++) {
                    if (block->exits[i].target_pc == cpu->pc &&
                        block->exits[i].branch_pc != 0) {
                        uint32_t bpc = block->exits[i].branch_pc;
                        cache->side_exit_taken_profile[cache_hash(bpc)]++;
                        break;
                    }
                }
            }
        }

        // Handle exit reason
        switch (cpu->exit_reason) {
            case EXIT_BRANCH:
            case EXIT_INDIRECT:
            case EXIT_BLOCK_END:
                // Continue to next block
                break;

            case EXIT_HALT:
                // Process any final MMIO before halting
                dbt_handle_yield(cpu);
                cpu->halted = true;
                break;

            case EXIT_DEBUG:
                putchar(cpu->exit_info & 0xFF);
                fflush(stdout);
                break;

            case EXIT_YIELD:
                dbt_handle_yield(cpu);
                break;

            case EXIT_FAULT_FETCH:
            case EXIT_FAULT_LOAD:
            case EXIT_FAULT_STORE:
                fprintf(stderr, "DBT: Memory fault at PC=0x%08X, addr=0x%08X\n",
                        cpu->pc, cpu->exit_info);
                if (trace_branch_exit_enabled && block) {
                    uint32_t guest_end = block->guest_pc + block->guest_size;
                    fprintf(stderr,
                            "dbt-fault-context block_pc=0x%08X block_end=0x%08X host_size=%u exits=%u side_exits=%u\n",
                            block->guest_pc, guest_end, block->host_size,
                            block->exit_count, block->side_exit_count);
                }
                cpu->halted = true;
                cpu->fault_status = 139;
                break;

            case EXIT_ILLEGAL:
                fprintf(stderr, "DBT: Illegal instruction at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 132;
                break;

            case EXIT_ASSERT_FAIL:
                fprintf(stderr, "DBT: ASSERT_EQ failed at PC=0x%08X\n", cpu->pc);
                cpu->halted = true;
                cpu->fault_status = 134;
                break;

            default:
                fprintf(stderr, "DBT: Unknown exit reason %u at PC=0x%08X\n",
                        cpu->exit_reason, cpu->pc);
                cpu->halted = true;
                break;
        }
    }
    if (dh_on) {
        fprintf(stderr, "--- Dispatcher lookups by guest PC (top 12) ---\n");
        for (int r = 0; r < 12; r++) {
            int best = -1; for (int k = 0; k < 4096; k++) if (dh_n[k] && (best < 0 || dh_n[k] > dh_n[best])) best = k;
            if (best < 0) break;
            fprintf(stderr, "  0x%08X  %" PRIu64 "\n", dh_pc[best], dh_n[best]); dh_n[best] = 0;
        }
    }
}

// ============================================================================
// Main
// ============================================================================

static void usage(const char *prog) {
    fprintf(stderr, "SLOW-32 Dynamic Binary Translator\n");
    fprintf(stderr, "Usage: %s [options] <program.s32x>\n", prog);
    fprintf(stderr, "\nOptions:\n");
    fprintf(stderr, "  -h        Show this help\n");
    fprintf(stderr, "  -v        Verbose output\n");
    fprintf(stderr, "  -s        Show statistics on exit\n");
    fprintf(stderr, "  -p        Profile timing breakdown (implies -s)\n");
    fprintf(stderr, "  -E        Study-only: enable side-exit bookkeeping\n");
    fprintf(stderr, "  -B        Study-only: avoid extending across back-edges\n");
    fprintf(stderr, "  -P        Disable peephole optimization on emitted x86-64\n");
    fprintf(stderr, "  -S        Toggle superblock expansion (default: on)\n");
    fprintf(stderr, "  -R        Toggle fixed register cache (default: on)\n");
    fprintf(stderr, "  -C        Enable strict carry guardrails (disable unsigned cmp-branch fusion)\n");
    fprintf(stderr, "  -t        Two-pass superblock profiling (Stage 4 only)\n");
    fprintf(stderr, "  -M <n>    Min samples before using side-exit rate\n");
    fprintf(stderr, "  -T <pct>  Max taken %% to allow superblock extension\n");
    fprintf(stderr, "  -d [N]    Dump top N hot blocks with guest+host disassembly (default 5)\n");
    fprintf(stderr, "  -D        Dump top offender blocks\n");
    fprintf(stderr, "  -O        Disassemble offender host blocks (uses objdump)\n");
    fprintf(stderr, "  -X <pc>   Dump block containing guest PC\n");
    fprintf(stderr, "  -I        Disable intrinsic recognition (native stubs), hooks included\n");
    fprintf(stderr, "  -H        Disable hooks only (S32_HOOKS=name,... enables just those)\n");
    fprintf(stderr, "  -U        UNSAFE: Disable all bounds/W^X checks (for benchmarking)\n");
    fprintf(stderr, "  -Q [N]    Probe: sample PC every N seconds (default 1) via SIGALRM\n");
    fprintf(stderr, "  -q        Quiet (accepted for MMIO-exec compatibility; dbt is already silent)\n");
    fprintf(stderr, "  -1        Use Stage 1 mode (no caching)\n");
    fprintf(stderr, "  -2        Use Stage 2 mode (block cache + chaining)\n");
    fprintf(stderr, "  -3        Use Stage 3 mode (inline indirect lookup)\n");
    fprintf(stderr, "  -4        Use Stage 4 mode (superblock extension, default)\n");
    fprintf(stderr, "  --allow <list>  Only allow these MMIO services (comma-separated)\n");
    fprintf(stderr, "  --deny <list>   Deny these MMIO services (comma-separated)\n");
    fprintf(stderr, "  --paranoid            Lockstep shadow interpreter (verify every block;\n");
    fprintf(stderr, "                        NOTE: disables superblocks/reg-cache/peephole, so it\n");
    fprintf(stderr, "                        verifies a DE-OPTIMIZED translation)\n");
    fprintf(stderr, "  --paranoid-lite       Shadow-verify the PRODUCTION translation (all\n");
    fprintf(stderr, "                        optimizations on, chaining off). Catches reg-cache/\n");
    fprintf(stderr, "                        superblock bugs --paranoid structurally cannot.\n");
    fprintf(stderr, "                        Env: SLOW32_LITE_MAX_STEPS (shadow step budget)\n");
    fprintf(stderr, "  --paranoid-verbose    Print progress every 100K blocks\n");
    fprintf(stderr, "  --paranoid-pc <addr>  Only verify blocks starting at <addr>\n");
    fprintf(stderr, "  --paranoid-skip <N>   Skip first N blocks before verifying\n");
    fprintf(stderr, "\nEnvironment:\n");
    fprintf(stderr, "  S32_FTIER=off  No function tier: hot functions stay in the blocks.  Unset is\n");
    fprintf(stderr, "                 bg (a second thread translates them whole), or off with an\n");
    fprintf(stderr, "                 option above it cannot run with, or that reports on blocks\n");
    fprintf(stderr, "  SLOW32_DBT_ALIGN_TRAP=1  Trap on unaligned LD/ST/fetch\n");
    fprintf(stderr, "  SLOW32_DBT_EMIT_TRACE=1  Trace emitted x86-64 code\n");
    fprintf(stderr, "  SLOW32_DBT_EMIT_TRACE_PC=0xNNN  Only trace block at guest PC\n");
    fprintf(stderr, "  SLOW32_DBT_NO_CHAIN=1  Disable direct chaining + inline lookup\n");
}

static void parse_service_list(const char *list, char names[][S32_MAX_SVC_NAME], int *count, int max) {
    char buf[256];
    strncpy(buf, list, sizeof(buf) - 1);
    buf[sizeof(buf) - 1] = '\0';
    char *saveptr = NULL;
    char *tok = strtok_r(buf, ",", &saveptr);
    while (tok && *count < max) {
        strncpy(names[*count], tok, S32_MAX_SVC_NAME - 1);
        names[*count][S32_MAX_SVC_NAME - 1] = '\0';
        (*count)++;
        tok = strtok_r(NULL, ",", &saveptr);
    }
}

int main(int argc, char **argv) {
    /* Endianness check: SLOW-32 is Little-Endian and this emulator
     * relies on host endianness for code translation performance. */
    {
        uint32_t test = 1;
        if (*(uint8_t *)&test != 1) {
            fprintf(stderr, "Error: This emulator only supports Little-Endian host platforms.\n");
            return 1;
        }
    }

    /* Raise RLIMIT_STACK if the inherited soft limit is below what we
     * need.  The cc-x64-built dbt-x64 (selfhost/stage08-cross-x64) uses
     * ~20 MB of host stack on the Forth/stage02 self-host workload —
     * its register allocator spills more than gcc and tail-call
     * folding only kicks in for direct same-block returns.  gcc-built
     * slow32-dbt peaks at ~136 KB so a hard-coded 64 MB ask is
     * harmless for the standard build and unblocks the self-hosted
     * one on systems where the default ulimit is 8–12 MB. */
    {
        struct rlimit rl;
        unsigned long want = 64UL * 1024 * 1024;
        if (getrlimit(RLIMIT_STACK, &rl) == 0 &&
            (unsigned long)rl.rlim_cur < want) {
            if (rl.rlim_max != RLIM_INFINITY &&
                want > (unsigned long)rl.rlim_max) {
                want = (unsigned long)rl.rlim_max;
            }
            rl.rlim_cur = want;
            (void)setrlimit(RLIMIT_STACK, &rl);
            /* Best-effort: ignore failure.  Without root we can't raise
             * past rlim_max; some sandboxes may forbid setrlimit
             * altogether.  Either way the program will simply crash
             * later if the stack truly is too small, which is the
             * pre-existing behavior. */
        }
    }

    bool verbose = false;
    bool show_stats = false;
    bool two_pass = false;
    bool two_pass_forced = false;
    bool dump_offenders = false;
    bool disassemble_offenders = false;
    int dump_hot_count = 0;
    uint32_t dump_pc = 0;
    int stage = 4;
    const char *stage_env = getenv("DBT_STAGE");
    if (stage_env) stage = atoi(stage_env);
    const char *filename = NULL;
    dbt_probe_state_t probe = {0};
    probe.probe_interval_sec = 1;
    const char *trace_env = getenv("SLOW32_DBT_EMIT_TRACE");
    const char *trace_pc_env = getenv("SLOW32_DBT_EMIT_TRACE_PC");
    const char *align_env = getenv("SLOW32_DBT_ALIGN_TRAP");
    const char *no_chain_env = getenv("SLOW32_DBT_NO_CHAIN");
    bool emit_trace = (trace_env && atoi(trace_env) != 0);
    dbt_no_chain = (no_chain_env && atoi(no_chain_env) != 0);
    if (align_env && atoi(align_env) != 0) {
        align_traps_enabled = true;
    }
    uint32_t emit_trace_pc = 0;
    bool emit_trace_pc_has_filter = false;
    if (trace_pc_env && trace_pc_env[0] != '\0') {
        emit_trace_pc = (uint32_t)strtoul(trace_pc_env, NULL, 0);
        emit_trace_pc_has_filter = true;
    }

    // Pre-scan for --paranoid and --allow/--deny (strip before single-char parser)
    svc_policy_t svc_policy = { .default_allow = true };
    mmio_ring_set_emulator(argv[0]);
    for (int i = 1; i < argc; i++) {
        /* Stop at the first non-option (the guest binary) or "--" — a guest
         * flag past that point is the guest's, not ours (issue #5).  The
         * "--" is handled by the main parser below. */
        if (argv[i][0] != '-' || strcmp(argv[i], "--") == 0) break;
        /* -q is the cross-engine MMIO-exec "quiet" flag. dbt has no banner to
         * suppress, so accept and drop it. dbt's own PC-probe flag is -Q, so
         * there is no collision and no orphaned interval argument. */
        if (strcmp(argv[i], "-q") == 0 || strcmp(argv[i], "--quiet") == 0) {
            memmove(&argv[i], &argv[i + 1], (argc - i - 1) * sizeof(char *));
            argc -= 1;
            i--;
            continue;
        }
        if (strcmp(argv[i], "--paranoid") == 0) {
            paranoid_mode = true;
            memmove(&argv[i], &argv[i + 1], (argc - i - 1) * sizeof(char *));
            argc -= 1;
            i--;
        } else if (strcmp(argv[i], "--paranoid-lite") == 0) {
            paranoid_lite_mode = true;
            memmove(&argv[i], &argv[i + 1], (argc - i - 1) * sizeof(char *));
            argc -= 1;
            i--;
        } else if (strcmp(argv[i], "--paranoid-verbose") == 0) {
            paranoid_mode = true;
            paranoid_verbose = true;
            memmove(&argv[i], &argv[i + 1], (argc - i - 1) * sizeof(char *));
            argc -= 1;
            i--;
        } else if (strcmp(argv[i], "--paranoid-pc") == 0 && i + 1 < argc) {
            paranoid_mode = true;
            paranoid_pc_filter = (uint32_t)strtoul(argv[i + 1], NULL, 0);
            memmove(&argv[i], &argv[i + 2], (argc - i - 2) * sizeof(char *));
            argc -= 2;
            i--;
        } else if (strcmp(argv[i], "--paranoid-skip") == 0 && i + 1 < argc) {
            paranoid_mode = true;
            paranoid_skip = (uint64_t)strtoull(argv[i + 1], NULL, 0);
            memmove(&argv[i], &argv[i + 2], (argc - i - 2) * sizeof(char *));
            argc -= 2;
            i--;
        } else if (strcmp(argv[i], "--allow") == 0 && i + 1 < argc) {
            parse_service_list(argv[i + 1], svc_policy.allow_list, &svc_policy.allow_count, S32_MAX_SERVICES);
            memmove(&argv[i], &argv[i + 2], (argc - i - 2) * sizeof(char *));
            argc -= 2;
            i--;
        } else if (strcmp(argv[i], "--deny") == 0 && i + 1 < argc) {
            parse_service_list(argv[i + 1], svc_policy.deny_list, &svc_policy.deny_count, S32_MAX_SERVICES);
            memmove(&argv[i], &argv[i + 2], (argc - i - 2) * sizeof(char *));
            argc -= 2;
            i--;
        }
    }

    // Parse arguments
    for (int i = 1; i < argc; i++) {
        if (argv[i][0] == '-') {
            if (strcmp(argv[i], "--") == 0) {
                /* End of emulator options: the next argument is the guest
                 * binary, everything after it the guest's argv. */
                if (i + 1 < argc) {
                    filename = argv[i + 1];
                    host_argc = argc - (i + 1);
                    host_argv = &argv[i + 1];
                }
                break;
            }
            switch (argv[i][1]) {
                case 'h':
                    usage(argv[0]);
                    return 0;
                case 'v':
                    verbose = true;
                    break;
                case 's':
                    show_stats = true;
                    break;
                case 'p':
                    profile_timing = true;
                    show_stats = true;
                    break;
                case 'E':
                    profile_side_exits = true;
                    break;
                case 'B':
                    avoid_backedge_extend = true;
                    break;
                case 'P':
                    peephole_enabled = false;
                    break;
                case 'S':
                    superblock_enabled = !superblock_enabled;
                    break;
                case 'R':
                    reg_cache_enabled = !reg_cache_enabled;
                    break;
                case 'C':
                    strict_carry_enabled = true;
                    break;
                case 'I':
                    intrinsics_disabled = true;
                    break;
                case 'H':
                    hooks_disabled = true;
                    break;
                case 'U':
                    bounds_checks_disabled = true;
                    break;
                case 'Q':
                    probe.enabled = true;
                    // Optional numeric argument for interval
                    if (i + 1 < argc && argv[i + 1][0] >= '0' && argv[i + 1][0] <= '9') {
                        probe.probe_interval_sec = atoi(argv[++i]);
                        if (probe.probe_interval_sec < 1) probe.probe_interval_sec = 1;
                    }
                    break;
                case 't':
                    two_pass = true;
                    two_pass_forced = true;
                    break;
                case 'M':
                    if (i + 1 < argc) {
                        superblock_profile_min_samples = (uint32_t)atoi(argv[++i]);
                    } else {
                        fprintf(stderr, "Option -M requires a value\n");
                        return 1;
                    }
                    break;
                case 'T':
                    if (i + 1 < argc) {
                        superblock_taken_pct_threshold = (uint32_t)atoi(argv[++i]);
                    } else {
                        fprintf(stderr, "Option -T requires a value\n");
                        return 1;
                    }
                    break;
                case 'd':
                    dump_hot_count = 5;
                    show_stats = true;
                    if (i + 1 < argc && argv[i + 1][0] >= '0' && argv[i + 1][0] <= '9') {
                        dump_hot_count = atoi(argv[++i]);
                        if (dump_hot_count < 1) dump_hot_count = 5;
                    }
                    break;
                case 'D':
                    dump_offenders = true;
                    break;
                case 'O':
                    disassemble_offenders = true;
                    break;
                case 'X':
                    if (i + 1 < argc) {
                        dump_pc = (uint32_t)strtoul(argv[++i], NULL, 0);
                    } else {
                        fprintf(stderr, "Option -X requires a value\n");
                        return 1;
                    }
                    break;
                case '1':
                    stage = 1;
                    break;
                case '2':
                    stage = 2;
                    break;
                case '3':
                    stage = 3;
                    break;
                case '4':
                    stage = 4;
                    break;
                default:
                    fprintf(stderr, "Unknown option: %s\n", argv[i]);
                    usage(argv[0]);
                    return 1;
            }
        } else {
            // First non-option is the filename, rest are guest args
            filename = argv[i];
            // Capture remaining args for guest program (including filename as argv[0])
            host_argc = argc - i;
            host_argv = &argv[i];
            break;  // Stop parsing options
        }
    }

    if (!filename) {
        usage(argv[0]);
        return 1;
    }

    /* The usage promises `<binary> [-- <args...>]`: consume the separator
     * so the guest never sees it. */
    if (host_argc >= 2 && strcmp(host_argv[1], "--") == 0) {
        memmove(&host_argv[1], &host_argv[2], (host_argc - 2) * sizeof(char *));
        host_argc -= 1;
    }

    if (emit_trace && emit_trace_pc == 0 && dump_pc != 0) {
        emit_trace_pc = dump_pc;
        emit_trace_pc_has_filter = true;
    }
    dbt_set_emit_trace(emit_trace, emit_trace_pc_has_filter, emit_trace_pc);
    dbt_init_branch_trace_from_env();

    // Initialize CPU
    dbt_cpu_state_t cpu;
    dbt_cpu_init(&cpu);
    cpu.align_traps_enabled = align_traps_enabled;
    cpu.bounds_checks_disabled = bounds_checks_disabled;

    // S32_FTIER: the DBT's own function tier (ftier.c).  Unset, it is bg;
    // empty or "off", none.  Unset, it also stays out of the way of whatever
    // cannot run with it or reports on the blocks.
    const char *tier_path = getenv("S32_TIER");         // the function tier of tier.h, a library
    if (tier_path && !*tier_path) tier_path = NULL;
    const char *ftier_env = getenv("S32_FTIER");
    if (ftier_env) {
        if (*ftier_env && strcmp(ftier_env, "off") != 0) g_ftier_spec = ftier_env;
    } else if (DBT_FTIER && !tier_path && stage >= 4 && !paranoid_mode && !paranoid_lite_mode && !two_pass &&
               !intrinsics_disabled && !align_traps_enabled && !dbt_no_chain && !emit_trace && !probe.enabled &&
               !profile_timing && !profile_side_exits && !dump_hot_count && !dump_offenders && !dump_pc)
        g_ftier_spec = "bg";

    // Load program
    if (!dbt_load_s32x(&cpu, filename)) {
        dbt_cpu_destroy(&cpu);
        return 1;
    }

    // Apply service policy
    if (cpu.mmio_enabled && mmio_initialized &&
        (svc_policy.allow_count > 0 || svc_policy.deny_count > 0)) {
        mmio_set_policy(&mmio_state, &svc_policy);
    }

    if (verbose) {
        fprintf(stderr, "Loaded: %s\n", filename);
        fprintf(stderr, "  Code limit:   0x%08X\n", cpu.code_limit);
        fprintf(stderr, "  Rodata limit: 0x%08X\n", cpu.rodata_limit);
        fprintf(stderr, "  Data limit:   0x%08X\n", cpu.data_limit);
        fprintf(stderr, "  Stack base:   0x%08X\n", cpu.stack_base);
        if (cpu.mmio_enabled) {
            fprintf(stderr, "  MMIO base:    0x%08X\n", cpu.mmio_base);
        }
        fprintf(stderr, "  Stage:        %d\n", stage);
        if (stage >= 4 || strict_carry_enabled) {
            fprintf(stderr, "  Strict carry: %s\n",
                    strict_carry_enabled ? "enabled" : "disabled");
        }
        if (cpu.intrinsics_enabled) {
            fprintf(stderr, "  Intrinsics:   enabled\n");
            if (cpu.intrinsic_memcpy)  fprintf(stderr, "    memcpy:  0x%08X\n", cpu.intrinsic_memcpy);
            if (cpu.intrinsic_memcmp)  fprintf(stderr, "    memcmp:  0x%08X\n", cpu.intrinsic_memcmp);
            if (cpu.intrinsic_memchr)  fprintf(stderr, "    memchr:  0x%08X\n", cpu.intrinsic_memchr);
            if (cpu.intrinsic_memset)  fprintf(stderr, "    memset:  0x%08X\n", cpu.intrinsic_memset);
            if (cpu.intrinsic_memmove) fprintf(stderr, "    memmove: 0x%08X\n", cpu.intrinsic_memmove);
            if (cpu.intrinsic_strlen)  fprintf(stderr, "    strlen:  0x%08X\n", cpu.intrinsic_strlen);
            if (cpu.intrinsic_memswap) fprintf(stderr, "    memswap: 0x%08X\n", cpu.intrinsic_memswap);
            if (cpu.num_intercepts > 0)
                fprintf(stderr, "    math intercepts: %d functions\n", cpu.num_intercepts);
            if (cpu.num_hooks > 0)
                fprintf(stderr, "    hooks: %d routines\n", cpu.num_hooks);
        }
        if (paranoid_mode) {
            fprintf(stderr, "  Paranoid:     enabled\n");
            if (paranoid_pc_filter)
                fprintf(stderr, "    PC filter:  0x%08X\n", paranoid_pc_filter);
            if (paranoid_skip)
                fprintf(stderr, "    Skip first: %" PRIu64 " blocks\n", paranoid_skip);
        }
    }

    // Paranoid-lite verifies the PRODUCTION translation: full paranoid mode
    // would disable superblocks/reg-cache/peephole (see execute loop), so the
    // two are mutually exclusive; lite wins. Chaining is disabled so every
    // block execution returns to the dispatcher for verification.
    if (paranoid_lite_mode) {
        paranoid_mode = false;
        dbt_no_chain = true;
        if (stage < 2) {
            fprintf(stderr, "DBT: --paranoid-lite requires stage 2+ (block cache)\n");
            return 1;
        }
    }

    // Initialize paranoid mode shadow interpreter
    if (paranoid_mode || paranoid_lite_mode) {
        if (paranoid_mode) {
            // Disable intrinsics — the DBT inlines intrinsic calls into
            // blocks, changing control flow in ways the shadow can't
            // replicate.
            cpu.intrinsics_enabled = false;
        }
#ifndef __aarch64__
        // x86-64 inlines intrinsic calls INTO caller blocks (execution
        // continues past the call), which the lite shadow can't follow.
        // AArch64 emits separate stub blocks at the intrinsic's own PC,
        // which lite recognizes by address and skips — keep them there.
        if (paranoid_lite_mode) {
            cpu.intrinsics_enabled = false;
        }
#endif

        shadow_init(&paranoid_shadow, &cpu);
        paranoid_shadow.verbose = paranoid_verbose;
        paranoid_shadow.pc_filter = paranoid_pc_filter;
        paranoid_shadow.skip_count = paranoid_skip;
        paranoid_shadow.skip_remaining = paranoid_skip;
        // With the register cache on, the translator emits in-block back-edge
        // loops; the shadow must follow them to compare like-for-like.
        paranoid_shadow.follow_backedges = reg_cache_enabled;
    }

    // Initialize block cache for Stage 2 and 3
    static block_cache_t cache;
    if (stage >= 2) {
        if (!cache_init(&cache)) {
            fprintf(stderr, "Failed to initialize block cache\n");
            dbt_cpu_destroy(&cpu);
            return 1;
        }
        {   /* DBT_LAYOUT_PAD=N shifts every translated block by N*16 bytes
             * in the code buffer.  A measurement aid, not a tuning knob: a
             * change to emitted code must be timed across several pads
             * (ISSUES.md, 2026-09-13) -- one placement of a hot loop can be
             * 10% faster than the next on an Apple core, and a single A/B
             * measures the placement, not the change.  Guest-side padding
             * does not move host code; only this does. */
            const char *lp = getenv("DBT_LAYOUT_PAD");
            if (lp) cache.code_buffer_used += (uint32_t)atoi(lp) * 16u;
        }
        g_dbt_code_base = (uintptr_t)cache.code_buffer;
        g_dbt_code_limit = (uintptr_t)(cache.code_buffer + cache.code_buffer_size);
        // Stage 3: Set up inline lookup table pointer in CPU state
        cpu.lookup_table = cache.blocks;
        cpu.lookup_mask = BLOCK_CACHE_MASK;
        cpu.compact_table = cache.compact_table;

        // In paranoid/paranoid-lite mode, neuter the native dispatcher so it
        // just RETs. This forces every block exit to return to the C dispatch
        // loop, ensuring shadow_snapshot/shadow_verify run between each block.
        if ((paranoid_mode || paranoid_lite_mode) && cache.native_dispatcher) {
#ifdef __aarch64__
            dbt_jit_writable_begin();
            *(uint32_t *)cache.native_dispatcher = 0xD65F03C0;  // RET
            dbt_clear_icache(cache.native_dispatcher, cache.native_dispatcher + 4);
            dbt_jit_writable_end();
#else
            cache.native_dispatcher[0] = 0xC3;  // RET
#endif
        }
    }

    // Run
    struct timespec start, end;

    if (two_pass && stage != 4 && stage != 5 && !two_pass_forced) {
        two_pass = false;
    }

    if (two_pass) {
        if (stage != 4 && stage != 5) {
            fprintf(stderr, "Two-pass profiling is only supported for Stage 4/5.\n");
            dbt_cpu_destroy(&cpu);
            if (stage >= 2) {
                cache_destroy(&cache);
            }
            return 1;
        }

        if (verbose) {
            fprintf(stderr, "Two-pass profiling: pass 1 (collect side-exit hotness)\n");
        }
        // Pass 1: collect side-exit hotness without timing overhead
        bool saved_profile = profile_timing;
        profile_timing = false;
        profile_side_exits = true;
        run_dbt_stage4(&cpu, &cache);
        profile_side_exits = false;
        profile_timing = saved_profile;
        if (verbose) {
            uint32_t max_total = 0;
            uint32_t max_taken = 0;
            for (uint32_t i = 0; i < BLOCK_CACHE_SIZE; i++) {
                if (cache.side_exit_total_profile[i] > max_total) {
                    max_total = cache.side_exit_total_profile[i];
                }
                if (cache.side_exit_taken_profile[i] > max_taken) {
                    max_taken = cache.side_exit_taken_profile[i];
                }
            }
            fprintf(stderr, "Two-pass profiling: max side-exit totals=%u taken=%u\n",
                    max_total, max_taken);
            fprintf(stderr, "Two-pass profiling: side-exit PC count=%u\n",
                    cache.side_exit_pc_count);
        }

        // Reset CPU and reload program for pass 2
        dbt_cpu_destroy(&cpu);
        dbt_cpu_init(&cpu);
        cpu.align_traps_enabled = align_traps_enabled;
        cpu.bounds_checks_disabled = bounds_checks_disabled;
        if (!dbt_load_s32x(&cpu, filename)) {
            if (stage >= 2) {
                cache_destroy(&cache);
            }
            dbt_cpu_destroy(&cpu);
            return 1;
        }

        // Flush cache but keep side-exit profile
        uint32_t saved_side_exit_pc_count = cache.side_exit_pc_count;
        uint32_t saved_side_exit_pc_list[1024];
        if (saved_side_exit_pc_count > 0) {
            memcpy(saved_side_exit_pc_list, cache.side_exit_pc_list,
                   sizeof(uint32_t) * saved_side_exit_pc_count);
        }

        cache_flush(&cache);
        cache_reset_stats(&cache);
        cache.side_exit_pc_count = saved_side_exit_pc_count;
        if (saved_side_exit_pc_count > 0) {
            memcpy(cache.side_exit_pc_list, saved_side_exit_pc_list,
                   sizeof(uint32_t) * saved_side_exit_pc_count);
        }
        cpu.lookup_table = cache.blocks;
        cpu.lookup_mask = BLOCK_CACHE_MASK;
        cpu.compact_table = cache.compact_table;

        if (verbose) {
            fprintf(stderr, "Two-pass profiling: pass 2 (profile-guided)\n");
        }
    }

    profile_translate_cycles = 0;
    profile_exec_cycles = 0;
    profile_tsc_start = 0;
    profile_tsc_end = 0;

    // Install SIGINT handler (always — Ctrl+C dumps registers and halts)
    g_dbt_cpu = &cpu;
    g_dbt_probe = &probe;
    dbt_install_sigint();
    dbt_install_sigfault();

    // Start probe timer if requested
    if (probe.enabled) {
        fprintf(stderr, "DBT probe enabled: sampling every %d second(s)\n", probe.probe_interval_sec);
        clock_gettime(CLOCK_MONOTONIC, &probe.start_time);
        dbt_start_probe_timer(probe.probe_interval_sec);
    }

    // the function tiers: tier_path and g_ftier_spec, above
    int tier_count = 0;
    (void)tier_count;   // read only where the tier is compiled in
    const char *ftier_spec = g_ftier_spec;
    bool tier_asked = tier_path || ftier_env;           // else say nothing of doing without
    if (!tier_asked && !cpu.mmio_enabled && cpu.mmio_base) ftier_spec = NULL;
    int ftier_count = 0;
    (void)ftier_count;
    if (tier_path || ftier_spec) {
#if DBT_TIER
        s32x_symtab_result_t fst = {0};
        if (stage < 4 || paranoid_mode || paranoid_lite_mode || two_pass || !cpu.intrinsics_enabled) {
            if (tier_asked || verbose)
                fprintf(stderr, "DBT: the function tier needs stage 4 with intrinsics, and no paranoid "
                                "or two-pass mode; running without it\n");
        } else if (!(fst = load_s32x_symtab(filename)).success) {
            if (tier_asked || verbose)
                fprintf(stderr, "DBT: the function tier needs a symbol table; running without it\n");
        } else {
            const char **nm = malloc(sizeof(char *) * (fst.num_symbols + 1));
            uint32_t *va = malloc(sizeof(uint32_t) * (fst.num_symbols + 1));
            for (uint32_t i = 0; i < fst.num_symbols; i++) { nm[i] = fst.symbols[i].name; va[i] = fst.symbols[i].value; }
            const char *unfit = dbt_tier_unfit(&cpu, nm, va, fst.num_symbols);
            if (unfit) {
                if (verbose) fprintf(stderr, "DBT: the function tier is not for this program: %s\n", unfit);
            } else {
                for (uint32_t i = 0; i < fst.num_symbols; i++)
                    if (nm[i] && (!strcmp(nm[i], "longjmp") || !strcmp(nm[i], "_longjmp"))) tier_hook_longjmp(&cpu, va[i]);
                if (tier_path) tier_count = dbt_tier_load(&cpu, tier_path, dbt_tier_callout, dbt_tier_mmio);
                if (ftier_spec)
                    ftier_count = dbt_ftier_load(&cpu, nm, va, fst.num_symbols, ftier_spec,
                                                 dbt_ftier_callout, dbt_ftier_fault,
                                                 g_guard_lo ? (uint32_t)(g_guard_lo - cpu.mem_base) : 0,
                                                 g_guard_hi ? (uint32_t)(g_guard_hi - cpu.mem_base) : 0,
                                                 &ftier_deopts, dbt_ftier_finish, dbt_ftier_native, dbt_ftier_hook,
                                                 g_mem_reserved, verbose);
                tier_count += ftier_count;
                dbt_hooks_sort(&cpu);
            }
            free(nm); free(va);
        }
        s32x_symtab_free(&fst);
        tier_count_targets = verbose;
#else
        fprintf(stderr, "DBT: this DBT has no function tier (arm64 or x86-64, with dlopen); running without it\n");
#endif
    }

    clock_gettime(CLOCK_MONOTONIC, &start);
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
    if (profile_timing) {
        profile_tsc_start = rdtsc();
    }
#endif

    if (stage == 1) {
        run_dbt_stage1(&cpu);
    } else if (stage == 2) {
        run_dbt_stage2(&cpu, &cache);
    } else if (stage == 3) {
        run_dbt_stage3(&cpu, &cache);
#if DBT_TIER
    } else if (tier_count) {
        run_dbt_stage4_tier(&cpu, &cache);
        dbt_ftier_stop();                       // S32_FTIER=bg: nothing translates from here on
        if (dbt_ftier_count_at) {               // S32_FTIER=jit: what the waves took
            int waves = 0;
            uint64_t osrs = 0;
            int taken = dbt_ftier_jit_taken(&waves, &osrs);
            tier_count += taken - ftier_count;
            ftier_count = taken;
            if (verbose) fprintf(stderr, "DBT: ftier: %d waves, %" PRIu64 " entries at loop heads\n", waves, osrs);
        }
        if (verbose)
        {
            fprintf(stderr, "DBT: tier: %d functions, %" PRIu64 " calls out (%" PRIu64 " to native code), %" PRIu64 " unwound\n",
                    tier_count, tier_callouts, tier_direct, tier_unwinds);
            if (ftier_count)
                fprintf(stderr, "DBT: ftier: %d functions, %u returns to the blocks partway (%" PRIu64 " in calls out)\n",
                        ftier_count, ftier_deopts, ftier_resumed);
            if (tier_callouts) tier_print_targets();
        }
#endif
    } else {
        run_dbt_stage4(&cpu, &cache);
    }

    // Stop probe timer before any output
    if (probe.enabled) {
        dbt_stop_probe_timer();
    }

    clock_gettime(CLOCK_MONOTONIC, &end);
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
    if (profile_timing) {
        profile_tsc_end = rdtsc();
    }
#endif

    // SIGINT register dump
    if (probe.sigint_flag) {
        fprintf(stderr, "\nInterrupted (SIGINT) — register dump:\n");
        fprintf(stderr, "  PC=0x%08X  SP=0x%08X  FP=0x%08X  LR=0x%08X\n",
                cpu.pc, cpu.regs[29], cpu.regs[30], cpu.regs[31]);
        int ri;
        for (ri = 0; ri < 32; ri += 4) {
            fprintf(stderr, "  r%-2d=%08X  r%-2d=%08X  r%-2d=%08X  r%-2d=%08X\n",
                    ri, cpu.regs[ri], ri+1, cpu.regs[ri+1],
                    ri+2, cpu.regs[ri+2], ri+3, cpu.regs[ri+3]);
        }
    }

    g_dbt_cpu = NULL;
    g_dbt_probe = NULL;
    g_dbt_code_base = 0;
    g_dbt_code_limit = 0;
    g_dbt_block_pc = 0;
    g_dbt_block_code = 0;
    g_dbt_block_size = 0;

    // Results
    int exit_code = cpu.fault_status ? (int)cpu.fault_status : (int)cpu.regs[REG_RV];
    if (show_stats || verbose) {
        double elapsed = (end.tv_sec - start.tv_sec) +
                        (end.tv_nsec - start.tv_nsec) / 1e9;
        fprintf(stderr, "\n--- Statistics ---\n");
        fprintf(stderr, "Stage: %d\n", stage);
        fprintf(stderr, "Exit code: %d (0x%08X)\n", exit_code, (uint32_t)exit_code);
        fprintf(stderr, "Time: %.3f seconds\n", elapsed);
        if (profile_timing) {
#if defined(__x86_64__) || defined(__i386__) || defined(__aarch64__)
            uint64_t total_tsc = profile_tsc_end - profile_tsc_start;
            double tsc_hz = 0.0;
            if (elapsed > 0.0) {
                tsc_hz = total_tsc / elapsed;
            }
            double translate_s = 0.0;
            double exec_s = 0.0;
            double dispatch_s = 0.0;
            if (tsc_hz > 0.0) {
                uint64_t scaled_translate = profile_translate_cycles * profile_sample_rate;
                uint64_t scaled_exec = profile_exec_cycles * profile_sample_rate;
                translate_s = (double)scaled_translate / tsc_hz;
                exec_s = (double)scaled_exec / tsc_hz;
                dispatch_s = elapsed - translate_s - exec_s;
                if (dispatch_s < 0.0) {
                    dispatch_s = 0.0;
                }
            }
            fprintf(stderr,
                    "Time breakdown (sampled 1/%u): translate %.3f s, exec %.3f s, dispatch %.3f s\n",
                    profile_sample_rate, translate_s, exec_s, dispatch_s);
#else
            fprintf(stderr, "Time breakdown: unavailable on this architecture\n");
#endif
        }
        if (cpu.side_exit_taken > 0) {
            fprintf(stderr, "Superblock side exits taken: %" PRIu32 "\n", cpu.side_exit_taken);
        }

        if (cmp_branch_fusion_count > 0) {
            fprintf(stderr, "Compare-branch fusions: %" PRIu32 "\n", cmp_branch_fusion_count);
        }
        if (cmp_branch_fusion_carry_skipped > 0) {
            fprintf(stderr, "Unsigned fusion skips (strict carry): %" PRIu32 "\n",
                    cmp_branch_fusion_carry_skipped);
        }

        if (cbz_peephole_count > 0) {
            fprintf(stderr, "CBZ/CBNZ peepholes: %" PRIu32 "\n", cbz_peephole_count);
        }

        if (select_fusion_count > 0) {
            fprintf(stderr, "Select-idiom fusions: %" PRIu32 "\n", select_fusion_count);
        }
        if (divrem_fusion_count > 0) {
            fprintf(stderr, "DIV/REM pairs sharing a divide: %" PRIu32 "\n", divrem_fusion_count);
        }

        if (native_stub_count > 0) {
            fprintf(stderr, "Native intrinsic stubs: %" PRIu32 "\n", native_stub_count);
        }
        dbt_hooks_print_stats(&cpu);

        if (stage >= 2) {
            cache_print_stats(&cache);
            if (dump_offenders) {
                cache_dump_offender_blocks(&cache, cpu.mem_base, disassemble_offenders);
            }
            if (dump_pc != 0) {
                cache_dump_block_for_pc(&cache, cpu.mem_base, dump_pc,
                                        disassemble_offenders || dump_hot_count > 0);
            }
            if (dump_hot_count > 0) {
                cache_dump_hot_blocks(&cache, cpu.mem_base, dump_hot_count, true);
            }
        }
    }

    // Print paranoid mode stats
    if (paranoid_mode || paranoid_lite_mode) {
        shadow_print_stats(&paranoid_shadow);
    }

    // Cleanup
    if (stage >= 2) {
        cache_destroy(&cache);
    }
    dbt_cpu_destroy(&cpu);
    return exit_code;
}
