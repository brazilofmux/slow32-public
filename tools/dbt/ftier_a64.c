// ftier_a64.c -- the function tier's arm64 code (ftier.h, ftier.c)
//
// Registers: x20 is cr and x21 guest memory in every function of the tier,
// x29 the W^X limit.  A function is entered through its register entry,
// r3-r10 in w0-w7 and sp in w8, and answers in w1 and w2, with w0 0 for a
// return or the guest pc where the blocks go on; its memory entry, fn(cr,
// mem), loads the one from cr and stores the other.  x16, x17 and x8 are
// never given to a guest register.

#include "ftier.h"

#if DBT_TIER && defined(__aarch64__)
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "emit_a64.h"

static const int CS_POOL[] = { 19, 22, 23, 24, 25, 26, 27, 28 };
static const int CL_POOL[] = { 9, 10, 11, 12, 13, 14, 15, 1, 2, 3, 4, 5, 6, 7 };
#define T0 16
#define T1 17
#define T2 8

const ft_host_regs_t ft_host_regs = {
    .cs = CS_POOL, .cl = CL_POOL,
    .ncs = (int)(sizeof CS_POOL / sizeof CS_POOL[0]), .ncl = (int)(sizeof CL_POOL / sizeof CL_POOL[0]),
    // an argument in w1-w7 at the register entry and at a call (r3's is w0,
    // which is not given out), r1 and r2 in w1 and w2 at a return
    .want = { -1, 1, 2, -1, 1, 2, 3, 4, 5, 6, 7, -1, -1, -1, -1, -1,
              -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1 },
};

// Does making this instruction leave the host's flags alone?
bool ft_host_keeps_flags(const fi_t *x) {
    switch (x->in.opcode) {
    case OP_ADD: case OP_SUB: case OP_XOR: case OP_OR: case OP_AND: case OP_SLL: case OP_SRL: case OP_SRA:
    case OP_MUL: case OP_ADDI: case OP_ORI: case OP_ANDI: case OP_XORI: case OP_SLLI: case OP_SRLI: case OP_SRAI:
    case OP_LUI:
        return x->kind == K_NONE;
    }
    return is_load(x->in.opcode) && ft_guarded && !x->fchk && (x->kind == K_NONE || x->kind == K_FRAME);
}

void ft_host_patch_call(uint32_t *site, uint32_t op, const uint8_t *to) {
    int64_t off = (to - (uint8_t *)site) / 4;
    *site = op | ((uint32_t)off & 0x03FFFFFFu);
}

void ft_host_sync(void) { __asm__ __volatile__("isb" ::: "memory"); }

// ---------------------------------------------------------------------------
// Emission
// ---------------------------------------------------------------------------

typedef struct { size_t at; int target; int type; } fix_t;   // type: 0 b26, 1 imm19
typedef struct { size_t at; uint32_t pc; int idx; int areg; size_t stub; } site_t;   // areg >= 0: a fault at that address
typedef struct { size_t adr; int idx; int site; } tj_t;     // a table jump: its ADR, its deopt

typedef struct {
    fn_t *fn;
    emit_ctx_t e;
    size_t *lab;
    fix_t *fix; int nfix, cfix;
    site_t *site; int nsite, csite;
    tj_t *tj; int ntj;
    struct { size_t at, back; int idx; } *chk; int nchk;    // frame checks: what the quick one leaves
    bool far;                           // a branch did not reach: the function is left out
} gen_t;

static void add_fix(gen_t *g, int target, int type) {
    if (g->nfix == g->cfix) { g->cfix = g->cfix ? 2 * g->cfix : 256; g->fix = realloc(g->fix, g->cfix * sizeof(fix_t)); }
    g->fix[g->nfix++] = (fix_t){ emit_offset(&g->e), target, type };
}
static void add_site(gen_t *g, int idx, int areg) {
    if (g->nsite == g->csite) { g->csite = g->csite ? 2 * g->csite : 256; g->site = realloc(g->site, g->csite * sizeof(site_t)); }
    g->site[g->nsite++] = (site_t){ emit_offset(&g->e), g->fn->f[idx].pc, idx, areg, 0 };
}
static void patch(gen_t *g, size_t at, size_t to, int type) {
    uint32_t *p = (uint32_t *)(g->e.buf + at);
    int32_t d = (int32_t)((int64_t)to - (int64_t)at) >> 2;
    if (type && (d < -(1 << 18) || d >= 1 << 18)) g->far = true;       // 1 MB either way
    if (type == 0) *p = (*p & 0xFC000000u) | (d & 0x03FFFFFF);
    else *p = (*p & 0xFF00001Fu) | ((d & 0x7FFFF) << 5);
}

static int src(gen_t *g, int r, int t) {
    if (r == 0) return 31;
    if (g->fn->host[r] >= 0) return g->fn->host[r];
    emit_ldr_w32_imm(&g->e, t, 31, g->fn->slot[r]);
    return t;
}
// for the immediate forms, where register 31 is sp
static int srcz(gen_t *g, int r, int t) {
    if (r == 0) { emit_mov_w32_w32(&g->e, t, 31); return t; }
    return src(g, r, t);
}
static int dst(gen_t *g, int r, int t) {
    return g->fn->host[r] >= 0 ? g->fn->host[r] : t;
}
static void fin(gen_t *g, int r, int h) {
    if (r != 0 && g->fn->host[r] < 0) emit_str_w32_imm(&g->e, h, 31, g->fn->slot[r]);
}

// A parallel move into host registers: the moves between registers in an
// order that reads each source before it is overwritten (a cycle goes
// through x16), then the loads
typedef struct { int d, kind, s; } mv_t;   // kind 0: from register s, 1: from [x20 + s], 2: from [sp + s]
static void pmove(gen_t *g, mv_t *m, int n) {
    emit_ctx_t *e = &g->e;
    int pend = 0;
    for (int k = 0; k < n; k++) {
        if (m[k].kind == 0 && m[k].d == m[k].s) m[k].kind = -1;
        else if (m[k].kind == 0) pend++;
    }
    while (pend) {
        bool moved = false;
        for (int k = 0; k < n; k++) {
            if (m[k].kind != 0) continue;
            bool blocked = false;
            for (int j = 0; j < n && !blocked; j++)
                if (j != k && m[j].kind == 0 && m[j].s == m[k].d) blocked = true;
            if (blocked) continue;
            emit_mov_w32_w32(e, m[k].d, m[k].s);
            m[k].kind = -1; pend--; moved = true;
        }
        if (moved) continue;
        for (int k = 0; k < n; k++) {
            if (m[k].kind != 0) continue;
            int s0 = m[k].s;
            emit_mov_w32_w32(e, T0, s0);
            for (int j = 0; j < n; j++) if (m[j].kind == 0 && m[j].s == s0) m[j].s = T0;
            break;
        }
    }
    for (int k = 0; k < n; k++) {
        if (m[k].kind == 1) emit_ldr_w32_imm(e, m[k].d, 20, (uint32_t)m[k].s);
        else if (m[k].kind == 2) emit_ldr_w32_imm(e, m[k].d, 31, (uint32_t)m[k].s);
    }
}
// guest r's value at x, as a move into host register d: from cr when cr
// holds it, else from where it lives
static mv_t val(gen_t *g, const fi_t *x, int r, int d) {
    if (!(x->dirty_in & BIT(r))) return (mv_t){ d, 1, CR(r) };
    if (g->fn->host[r] >= 0) return (mv_t){ d, 0, g->fn->host[r] };
    return (mv_t){ d, 2, g->fn->slot[r] };
}
// the register entry's arguments: r3-r10 of args in w0-w7, sp in w8
static void call_args(gen_t *g, const fi_t *x, uint32_t args) {
    mv_t m[9]; int n = 0;
    for (int r = 3; r <= 10; r++) if (args & BIT(r)) m[n++] = val(g, x, r, r - 3);
    m[n++] = val(g, x, 29, 8);
    pmove(g, m, n);
}
#define TIER_LR ((uint32_t)offsetof(dbt_cpu_state_t, tier_lr))

// x<d> = x<s> + imm, s holding a zero-extended word (d is not s unless imm fits)
static void addx(emit_ctx_t *e, int d, int s, int64_t imm) {
    if (imm >= 0 && imm < 4096) emit_inst(e, 0x91000000u | ((uint32_t)imm << 10) | ((uint32_t)s << 5) | (uint32_t)d);
    else if (imm < 0 && imm > -4096) emit_inst(e, 0xD1000000u | ((uint32_t)-imm << 10) | ((uint32_t)s << 5) | (uint32_t)d);
    else {
        emit_mov_x64_imm64(e, d, (uint64_t)imm);
        emit_inst(e, 0x8B000000u | ((uint32_t)s << 16) | ((uint32_t)d << 5) | (uint32_t)d);   // add xd, xd, xs
    }
}

// The callee-saved host register pairs a function saves: x19/x20 and
// x21/x22 always (cr and mem), the others when the allocation uses them
// The callee-saved host registers the allocation may use, in pairs: a
// function saves the pairs it uses.  x20 and x21 (cr and memory) are the
// same in every function of the tier; the memory entry sets them.
static const int PAIRS[4][2] = { { 19, 22 }, { 23, 24 }, { 25, 26 }, { 27, 28 } };
static bool save_pair(const fn_t *fn, int p) {
    for (int r = 1; r < 32; r++) if (fn->host[r] == PAIRS[p][0] || fn->host[r] == PAIRS[p][1]) return true;
    return false;
}

static void prologue(gen_t *g) {
    emit_ctx_t *e = &g->e;
    emit_stp_x64_pre(e, 29, 30, 31, -16);
    for (int p = 0; p < 4; p++)
        if (save_pair(g->fn, p)) emit_stp_x64_pre(e, PAIRS[p][0], PAIRS[p][1], 31, -16);
    if (g->fn->frame_bytes) emit_inst(e, 0xD1000000u | ((uint32_t)g->fn->frame_bytes << 10) | (31 << 5) | 31);
}
static void epilogue_pop(gen_t *g);
static void epilogue(gen_t *g) {
    epilogue_pop(g);
    emit_ret_lr(&g->e);
}
static void epilogue_pop(gen_t *g) {
    emit_ctx_t *e = &g->e;
    if (g->fn->frame_bytes) emit_add_x64_imm(e, 31, 31, (uint32_t)g->fn->frame_bytes);
    for (int p = 3; p >= 0; p--)
        if (save_pair(g->fn, p)) emit_ldp_x64_post(e, PAIRS[p][0], PAIRS[p][1], 31, 16);
    emit_ldp_x64_post(e, 29, 30, 31, 16);
}

static void store_cr(gen_t *g, uint32_t mask) {
    for (int r = 1; r < 32; r++)
        if (mask & BIT(r)) emit_str_w32_imm(&g->e, src(g, r, T0), 20, CR(r));
}

// Of the DBT's state, by one load each: a routine to call, a table
#define CPU_AT(f) ((uint32_t)offsetof(dbt_cpu_state_t, f))
static void call_at(gen_t *g, uint32_t off) {
    emit_ldr_x64_imm(&g->e, T2, 20, off);
    emit_blr(&g->e, T2);
}

// w29 holds the W^X limit in every function of the tier, set by the entries
// from the blocks as x20 and x21 are

static void call_host(gen_t *g, void *fn) {
    emit_mov_x64_imm64(&g->e, T2, (uint64_t)(uintptr_t)fn);
    emit_blr(&g->e, T2);
}

// an immediate add into rd (|imm| < 4096)
static void addi(gen_t *g, int hd, int hs, int32_t imm) {
    if (imm >= 0) emit_add_w32_imm(&g->e, hd, hs, (uint32_t)imm);
    else emit_sub_w32_imm(&g->e, hd, hs, (uint32_t)-imm);
}

// the address of a load or store into T0; checks unless a frame access
// With guest memory reserved to 4 GB past mem_base (ft_guarded), an access
// is not checked against the top of memory: past it, it faults, and the
// handler asks where (dbt_ftier_where).  Every access is recorded: its
// host address, its guest pc and the host register holding its address.

static void mark_access(gen_t *g, int i, int a) {
    if (!ft_guarded) return;
    ft_acc[ft_nacc++] = (acc_t){ (uintptr_t)(g->e.buf + emit_offset(&g->e)), g->fn->f[i].pc, (uint8_t)a };
}

static int address(gen_t *g, int i) {
    fn_t *fn = g->fn;
    fi_t *x = &fn->f[i];
    const decoded_inst_t *d = &x->in;
    emit_ctx_t *e = &g->e;
    dbt_cpu_state_t *cpu = fn->cpu;
    int a;
    if (d->rs1 == 0) { emit_mov_w32_imm32(e, T0, (uint32_t)d->imm); a = T0; }
    else {
        int b = src(g, d->rs1, T0);
        if (d->imm == 0) a = b;
        else { addi(g, T0, b, d->imm); a = T0; }
    }
    bool checked = !(x->frame && fn->frame_check) && !cpu->bounds_checks_disabled;
    if (!checked) return a;
    if (ft_guarded) goto wx;
    uint32_t sz = (uint32_t)msize(d->opcode);
    uint32_t ms = cpu->mem_size;
    if (ms && !(ms & (ms - 1))) {
        int k = __builtin_ctz(ms);
        if (sz > 1) { emit_add_x64_imm(e, T1, a, sz - 1); emit_lsr_x64_imm(e, T1, T1, k); }
        else emit_lsr_x64_imm(e, T1, a, k);
        add_site(g, i, a); emit_cbnz_w32(e, T1, 0);     // (a 64-bit value: the shift leaves at most 32 bits)
    } else {
        emit_mov_w32_imm32(e, T1, ms - sz);
        emit_cmp_w32_w32(e, a, T1);
        add_site(g, i, a); emit_b_cond(e, COND_HI, 0);
    }
wx:
    if (is_store(d->opcode) && cpu->wxorx_enabled) {
        if (wx_limit(cpu)) {
            emit_cmp_w32_w32(e, a, 29);
            add_site(g, i, a); emit_b_cond(e, COND_LO, 0);
        }
    }
    return a;
}

static void branch_to(gen_t *g, int target) {
    add_fix(g, target, 0);
    emit_b(&g->e, 0);
}

static void emit_deopt(gen_t *g, int idx, uint32_t pc, uint32_t mask);

static a64_cond_t setcond(uint8_t op) {
    switch (op) {
    case OP_SLT: return COND_LT;  case OP_SLTU: return COND_LO;
    case OP_SEQ: return COND_EQ;  case OP_SNE: return COND_NE;
    case OP_SGT: return COND_GT;  case OP_SGTU: return COND_HI;
    case OP_SLE: return COND_LE;  case OP_SLEU: return COND_LS;
    case OP_SGE: return COND_GE;  default: return COND_HS;  // SGEU
    }
}

// A pair into x<t>: lo | hi << 32 (host registers hold zero-extended words)
static void fp_pair(gen_t *g, int r, int t, int t2) {
    int lo = src(g, r, t), hi = src(g, r + 1, t2);
    emit_orr_x64_lsl(&g->e, t, lo, hi, 32);
}

// The host instructions the blocks use (translate_a64.c), on host registers
static void emit_fp(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    const decoded_inst_t *d = &x->in;
    uint8_t op = d->opcode;
    uint32_t df = defs_of(d);
    if (!(df & x->live_out)) return;
    // operands: v0 (and v1), or an integer in x16
    bool pin = fp_pair_in(op), bin = fp_binary(op);
    bool int_in = op == OP_FCVT_S_W || op == OP_FCVT_S_WU || op == OP_FCVT_D_W || op == OP_FCVT_D_WU ||
                  op == OP_FCVT_S_L || op == OP_FCVT_S_LU || op == OP_FCVT_D_L || op == OP_FCVT_D_LU;
    int a;
    if (pin) { fp_pair(g, d->rs1, T0, T1); a = T0; }
    else a = src(g, d->rs1, T0);
    if (!int_in) {
        if (pin) emit_fmov_d_x64(e, 0, a); else emit_fmov_s_w32(e, 0, a);
    }
    if (bin) {
        if (pin) { fp_pair(g, d->rs2, T1, T2); emit_fmov_d_x64(e, 1, T1); }
        else emit_fmov_s_w32(e, 1, src(g, d->rs2, T1));
    }
    // the result: kind 0 single in s0, 1 double in d0, 2 word in w16, 3 long in x16, 4 a compare
    int kind = 0;
    a64_cond_t cond = COND_AL;
    switch (op) {
    case OP_FADD_S: emit_fadd_s(e, 0, 0, 1); break;
    case OP_FSUB_S: emit_fsub_s(e, 0, 0, 1); break;
    case OP_FMUL_S: emit_fmul_s(e, 0, 0, 1); break;
    case OP_FDIV_S: emit_fdiv_s(e, 0, 0, 1); break;
    case OP_FSQRT_S: emit_fsqrt_s(e, 0, 0); break;
    case OP_FABS_S: emit_fabs_s(e, 0, 0); break;
    case OP_FNEG_S: emit_fneg_s(e, 0, 0); break;
    case OP_FADD_D: emit_fadd_d(e, 0, 0, 1); kind = 1; break;
    case OP_FSUB_D: emit_fsub_d(e, 0, 0, 1); kind = 1; break;
    case OP_FMUL_D: emit_fmul_d(e, 0, 0, 1); kind = 1; break;
    case OP_FDIV_D: emit_fdiv_d(e, 0, 0, 1); kind = 1; break;
    case OP_FSQRT_D: emit_fsqrt_d(e, 0, 0); kind = 1; break;
    case OP_FABS_D: emit_fabs_d(e, 0, 0); kind = 1; break;
    case OP_FNEG_D: emit_fneg_d(e, 0, 0); kind = 1; break;
    case OP_FEQ_S: emit_fcmp_s(e, 0, 1); cond = COND_EQ; kind = 4; break;
    case OP_FLT_S: emit_fcmp_s(e, 0, 1); cond = COND_MI; kind = 4; break;
    case OP_FLE_S: emit_fcmp_s(e, 0, 1); cond = COND_LS; kind = 4; break;
    case OP_FEQ_D: emit_fcmp_d(e, 0, 1); cond = COND_EQ; kind = 4; break;
    case OP_FLT_D: emit_fcmp_d(e, 0, 1); cond = COND_MI; kind = 4; break;
    case OP_FLE_D: emit_fcmp_d(e, 0, 1); cond = COND_LS; kind = 4; break;
    case OP_FCVT_S_D: emit_fcvt_s_d(e, 0, 0); break;
    case OP_FCVT_D_S: emit_fcvt_d_s(e, 0, 0); kind = 1; break;
    case OP_FCVT_W_S: emit_fcvtzs_w32_s(e, T0, 0); kind = 2; break;
    case OP_FCVT_WU_S: emit_fcvtzu_w32_s(e, T0, 0); kind = 2; break;
    case OP_FCVT_W_D: emit_fcvtzs_w32_d(e, T0, 0); kind = 2; break;
    case OP_FCVT_WU_D: emit_fcvtzu_w32_d(e, T0, 0); kind = 2; break;
    case OP_FCVT_L_S: emit_fcvtzs_x64_s(e, T0, 0); kind = 3; break;
    case OP_FCVT_LU_S: emit_fcvtzu_x64_s(e, T0, 0); kind = 3; break;
    case OP_FCVT_L_D: emit_fcvtzs_x64_d(e, T0, 0); kind = 3; break;
    case OP_FCVT_LU_D: emit_fcvtzu_x64_d(e, T0, 0); kind = 3; break;
    case OP_FCVT_S_W: emit_scvtf_s_w32(e, 0, a); break;
    case OP_FCVT_S_WU: emit_ucvtf_s_w32(e, 0, a); break;
    case OP_FCVT_S_L: emit_scvtf_s_x64(e, 0, a); break;
    case OP_FCVT_S_LU: emit_ucvtf_s_x64(e, 0, a); break;
    case OP_FCVT_D_W: emit_scvtf_d_w32(e, 0, a); kind = 1; break;
    case OP_FCVT_D_WU: emit_ucvtf_d_w32(e, 0, a); kind = 1; break;
    case OP_FCVT_D_L: emit_scvtf_d_x64(e, 0, a); kind = 1; break;
    case OP_FCVT_D_LU: emit_ucvtf_d_x64(e, 0, a); kind = 1; break;
    }
    int rd = d->rd;
    if (kind == 1) { emit_fmov_x64_d(e, T0, 0); kind = 3; }
    if (kind == 0) { emit_fmov_w32_s(e, T0, 0); kind = 2; }
    if (kind == 4) {
        if (x->live_out & BIT(rd)) { int h = dst(g, rd, T1); emit_cset_w32(e, h, cond); fin(g, rd, h); }
        return;
    }
    // x16 holds the result: rd from its low word, rd + 1 from its high
    if (kind == 3 && (x->live_out & BIT(rd + 1))) {
        int h = dst(g, rd + 1, T1); emit_lsr_x64_imm(e, h, T0, 32); fin(g, rd + 1, h);
    }
    if (x->live_out & BIT(rd)) { int h = dst(g, rd, T1); emit_mov_w32_w32(e, h, T0); fin(g, rd, h); }
}

// A call to a function of this tier, before the BL or BLR: lr in cr the
// sentinel of the level its return to the blocks would run at, sp kept
// for that, x0 = cr, x1 = mem.  keep: a host register not to touch.
// Before a call to a function of this tier: the level's sentinel in lr,
// and sp kept for a callee that goes back to the blocks (x16 only)
static void keep_sp(gen_t *g, const fi_t *x);
static void call_sp(gen_t *g, const fi_t *x);
static void tier_bl(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    emit_ldr_w32_imm(e, T0, 20, TIER_LR);
    emit_str_w32_imm(e, T0, 20, CR(31));
    keep_sp(g, x);
}
// only when nothing after the call reads sp: else it is kept across the
// call as any register is, and call_sp finds it
static void call_sp(gen_t *g, const fi_t *x) {
    fn_t *fn = g->fn;
    int h = fn->host[29];
    if (!(x->live_out & BIT(29))) emit_ldr_w32_imm(&g->e, 1, 31, fn->dslot);
    else if (h >= 0 && fn->hslot[29] < 0) emit_mov_w32_w32(&g->e, 1, h);
    else emit_ldr_w32_imm(&g->e, 1, 31, h >= 0 ? fn->hslot[29] : fn->slot[29]);
}
static void keep_sp(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    fn_t *fn = g->fn;
    if (x->live_out & BIT(29)) return;
    mv_t sp = val(g, x, 29, T0);
    if (sp.kind == 0) emit_str_w32_imm(e, sp.s, 31, fn->dslot);
    else { pmove(g, &sp, 1); emit_str_w32_imm(e, T0, 31, fn->dslot); }
}
// A direct call, to the callee's register entry: r1 and r2 come back in
// w1 and w2, or in cr when it went back to the blocks
static void tier_direct(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    fn_t *fn = g->fn;
    tier_bl(g, x);
    call_args(g, x, ft_ld.args[x->callee]);
    ft_ld.bl = realloc(ft_ld.bl, (ft_ld.nbl + 1) * sizeof(*ft_ld.bl));
    ft_ld.bl[ft_ld.nbl].site = (uint32_t *)(e->buf + emit_offset(e));
    ft_ld.bl[ft_ld.nbl].op = 0x94000000u;
    ft_ld.bl[ft_ld.nbl++].target = ft_ld.starts[x->callee];
    emit_inst(e, 0x94000000u);                  // bl callee (patched)
    size_t done = emit_offset(e);
    emit_cbz_w32(e, 0, 0);
    call_sp(g, x);
    call_at(g, CPU_AT(tier_finish));
    emit_ldr_w32_imm(e, 1, 20, CR(1));
    emit_ldr_w32_imm(e, 2, 20, CR(2));
    patch(g, done, emit_offset(e), 1);
    emit_ldr_w32_imm(e, T0, 31, fn->eslot[31]);
    emit_str_w32_imm(e, T0, 20, CR(31));
    uint32_t L = x->live_out;
    mv_t m[2]; int n = 0;
    for (int r = 1; r <= 2; r++) {
        if (!(L & BIT(r))) continue;
        if (fn->host[r] >= 0) m[n++] = (mv_t){ fn->host[r], 0, r };
        else emit_str_w32_imm(e, r, 31, fn->slot[r]);
    }
    pmove(g, m, n);
    for (int r = 3; r <= 10; r++)
        if (L & BIT(r)) { int h = dst(g, r, T0); emit_ldr_w32_imm(e, h, 20, CR(r)); fin(g, r, h); }
    if (L & BIT(31)) { int h = dst(g, 31, T0); emit_mov_w32_imm32(e, h, x->pc + 4); fin(g, 31, h); }
}

// A call through a pointer, which keeps the convention (plan_flow).  To a
// function of this tier, found in ft_entries: its register entry, the
// arguments in registers.  Otherwise out through the DBT, the arguments
// and sp in cr.  Either way the callee-saved registers stay where they
// are, those in caller-saved host registers kept in the frame around the
// call (emit_inst_at), as for a direct call.
// A call to a function a later wave may translate (S32_FTIER=jit): if
// ft_entries has it now, its register entry with all the arguments, as a
// direct call; else out through the DBT, as any call to a function that
// keeps the convention.
static void tier_later_call(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    fn_t *fn = g->fn;
    uint32_t target = ft_ld.starts[ft_callee_index(x)];
    uint32_t L = x->live_out;
    keep_sp(g, x);
    emit_mov_x64_imm64(e, T2, (uint64_t)(uintptr_t)&ft_entries[target / 4]);
    emit_ldr_w32_imm(e, T1, T2, 0);
    size_t s1 = emit_offset(e); emit_cbz_w32(e, T1, 0);
    emit_ldr_x64_imm(e, T2, 20, CPU_AT(tier_code));
    emit_inst(e, 0x8B000000u | (T1 << 16) | (T2 << 5) | T1);   // add x17, x8, x17
    emit_ldr_w32_imm(e, T0, 20, TIER_LR);
    emit_str_w32_imm(e, T0, 20, CR(31));
    call_args(g, x, ARGMASK);
    emit_inst(e, 0xD63F0000u | (T1 << 5));          // blr x17
    size_t done = emit_offset(e);
    emit_cbz_w32(e, 0, 0);
    call_sp(g, x);
    call_at(g, CPU_AT(tier_finish));
    emit_ldr_w32_imm(e, 1, 20, CR(1));
    emit_ldr_w32_imm(e, 2, 20, CR(2));
    patch(g, done, emit_offset(e), 1);
    emit_ldr_w32_imm(e, T0, 31, fn->eslot[31]);
    emit_str_w32_imm(e, T0, 20, CR(31));
    {
        mv_t m[2]; int n = 0;
        for (int r = 1; r <= 2; r++) {
            if (!(L & BIT(r))) continue;
            if (fn->host[r] >= 0) m[n++] = (mv_t){ fn->host[r], 0, r };
            else emit_str_w32_imm(e, r, 31, fn->slot[r]);
        }
        pmove(g, m, n);
    }
    size_t join = emit_offset(e); emit_b(e, 0);
    patch(g, s1, emit_offset(e), 1);
    store_cr(g, x->use);
    emit_mov_w32_imm32(e, 0, target);
    call_at(g, CPU_AT(tier_callout));
    if (L & BIT(2)) { int h = dst(g, 2, T0); emit_lsr_x64_imm(e, h, 0, 32); fin(g, 2, h); }
    if (L & BIT(1)) { int h = dst(g, 1, T0); emit_mov_w32_w32(e, h, 0); fin(g, 1, h); }
    patch(g, join, emit_offset(e), 0);
    for (int r = 3; r <= 10; r++)
        if (L & BIT(r)) { int h = dst(g, r, T0); emit_ldr_w32_imm(e, h, 20, CR(r)); fin(g, r, h); }
    if (L & BIT(31)) { int h = dst(g, 31, T0); emit_mov_w32_imm32(e, h, x->pc + 4); fin(g, 31, h); }
}

static void tier_pointer_call(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    fn_t *fn = g->fn;
    const decoded_inst_t *d = &x->in;
    uint32_t L = x->live_out, D = x->dirty_in;
    int b = src(g, d->rs1, T0);
    if (d->imm) addi(g, 0, b, d->imm); else emit_mov_w32_w32(e, 0, b);
    keep_sp(g, x);                                  // either way, sp comes back from the frame
    emit_mov_w32_imm32(e, T1, fn->cpu->code_limit);
    emit_cmp_w32_w32(e, 0, T1);
    size_t s1 = emit_offset(e); emit_b_cond(e, COND_HS, 0);
    emit_inst(e, 0x72000400u | (0 << 5) | 31);      // tst w0, #3
    size_t s2 = emit_offset(e); emit_b_cond(e, COND_NE, 0);
    emit_ldr_x64_imm(e, T2, 20, CPU_AT(tier_entries));
    emit_ldr_w32_reg_uxtw(e, T1, T2, 0);
    size_t s3 = emit_offset(e); emit_cbz_w32(e, T1, 0);
    emit_ldr_x64_imm(e, T2, 20, CPU_AT(tier_code));
    emit_inst(e, 0x8B000000u | (T1 << 16) | (T2 << 5) | T1);   // add x17, x8, x17
    emit_ldr_w32_imm(e, T0, 20, TIER_LR);           // the level's sentinel in lr
    emit_str_w32_imm(e, T0, 20, CR(31));
    call_args(g, x, ARGMASK);
    emit_inst(e, 0xD63F0000u | (T1 << 5));          // blr x17
    size_t done = emit_offset(e);
    emit_cbz_w32(e, 0, 0);
    call_sp(g, x);
    call_at(g, CPU_AT(tier_finish));
    emit_ldr_w32_imm(e, 1, 20, CR(1));
    emit_ldr_w32_imm(e, 2, 20, CR(2));
    patch(g, done, emit_offset(e), 1);
    emit_ldr_w32_imm(e, T0, 31, fn->eslot[31]);
    emit_str_w32_imm(e, T0, 20, CR(31));
    {
        mv_t m[2]; int n = 0;
        for (int r = 1; r <= 2; r++) {
            if (!(L & BIT(r))) continue;
            if (fn->host[r] >= 0) m[n++] = (mv_t){ fn->host[r], 0, r };
            else emit_str_w32_imm(e, r, 31, fn->slot[r]);
        }
        pmove(g, m, n);
    }
    size_t join = emit_offset(e); emit_b(e, 0);
    size_t slow = emit_offset(e);
    patch(g, s1, slow, 1); patch(g, s2, slow, 1); patch(g, s3, slow, 1);
    // the arguments and sp; the target goes in w0.  Not a callee-saved
    // register the pointer is in: cr holds its entry value, which a
    // restore reads
    store_cr(g, x->exact ? x->use & ~(BIT(d->rs1) & ~D) : x->use & D & (ARGMASK | BIT(29)));
    call_at(g, CPU_AT(tier_callout));
    if (L & BIT(2)) { int h = dst(g, 2, T0); emit_lsr_x64_imm(e, h, 0, 32); fin(g, 2, h); }
    if (L & BIT(1)) { int h = dst(g, 1, T0); emit_mov_w32_w32(e, h, 0); fin(g, 1, h); }
    patch(g, join, emit_offset(e), 0);
    for (int r = 3; r <= 10; r++)
        if (L & BIT(r)) { int h = dst(g, r, T0); emit_ldr_w32_imm(e, h, 20, CR(r)); fin(g, r, h); }
    if (L & BIT(31)) { int h = dst(g, 31, T0); emit_mov_w32_imm32(e, h, x->pc + 4); fin(g, 31, h); }
}

static bool emit_inst_body(gen_t *g, int i);

// After a call out: r1 and r2 from x0, and what the callee may have left
// from cr
static void call_results(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    uint32_t L = x->live_out;
    if (L & BIT(2)) { int h = dst(g, 2, T0); emit_lsr_x64_imm(e, h, 0, 32); fin(g, 2, h); }
    if (L & BIT(1)) { int h = dst(g, 1, T0); emit_mov_w32_w32(e, h, 0); fin(g, 1, h); }
    for (int r = 3; r <= 10; r++)
        if (L & BIT(r)) { int h = dst(g, r, T0); emit_ldr_w32_imm(e, h, 20, CR(r)); fin(g, r, h); }
    if (x->exact)                                    // what the callee left, callee-saved or not
        for (int r = 11; r <= 30; r++)
            if (r != 29 && (L & BIT(r))) { int h = dst(g, r, T0); emit_ldr_w32_imm(e, h, 20, CR(r)); fin(g, r, h); }
    if (L & BIT(31)) { int h = dst(g, 31, T0); emit_mov_w32_imm32(e, h, x->pc + 4); fin(g, 31, h); }
}

// A call out through the DBT, its target in w0 and what it reads in cr
// already
static void call_out(gen_t *g, const fi_t *x) {
    call_at(g, CPU_AT(tier_callout));
    call_results(g, x);
}

// a 64-bit guest value, lo:hi, into host register d (T0 or T1)
static void pair64(gen_t *g, const fi_t *x, int d, int lo, int hi, int t) {
    emit_ctx_t *e = &g->e;
    mv_t m = val(g, x, lo, d);          // from cr where cr holds it: a host register may not, then
    pmove(g, &m, 1);
    m = val(g, x, hi, t);
    pmove(g, &m, 1);
    int h = t;
    emit_inst(e, 0xAA008000u | ((uint32_t)h << 16) | ((uint32_t)d << 5) | (uint32_t)d);   // orr xd, xd, xh, lsl #32
}

// A direct call to a routine the DBT does itself, as the call out would
// do it, without going out: the 64-bit divisions (their hooks) in line,
// out only for a zero divisor, whose answer is the guest's own; memcpy,
// memmove, memset and memcmp in one host call with the arguments in
// registers (ft_native), which goes out itself when the range would
// fault; and any other hook called as its stub calls it (ft_hook), out
// only if it declines.  cr is left as the call out leaves it: the arguments and sp
// stored, a linker stub's register set as the stub sets it, the results
// in it (what follows reads the registers a call makes clean from cr).
static bool tier_known_call(gen_t *g, const fi_t *x) {
    fn_t *fn = g->fn;
    emit_ctx_t *e = &g->e;
    dbt_cpu_state_t *cpu = fn->cpu;
    uint32_t stub_rd[4], stub_v[4];
    int nstub;
    uint32_t t = ft_through_stubs(cpu, x->pc + x->in.imm, &nstub, stub_rd, stub_v);
    int hk = dbt_hook_at(cpu, t);
    const char *name = hk >= 0 ? dbt_hook_name(cpu, hk) : NULL;
    int div = !name ? 0 : !strcmp(name, "__udivdi3") ? 1 : !strcmp(name, "__umoddi3") ? 2 :
              !strcmp(name, "__divdi3") ? 3 : !strcmp(name, "__moddi3") ? 4 : 0;
    bool mem = ft_native && cpu->intrinsics_enabled &&
               (t == cpu->intrinsic_memcpy || t == cpu->intrinsic_memmove || t == cpu->intrinsic_memset ||
                t == cpu->intrinsic_memcmp);
    if (!div && !mem && !name) return false;
    store_cr(g, x->use);
    for (int k = 0; k < nstub; k++) {
        emit_mov_w32_imm32(e, T0, stub_v[k]);
        emit_str_w32_imm(e, T0, 20, CR(stub_rd[k]));
    }
    if (div) {
        pair64(g, x, T0, 3, 4, T1);                    // n in x16
        pair64(g, x, T1, 5, 6, T2);                    // d in x17
        size_t z = emit_offset(e);
        emit_inst(e, 0xB4000000u | T1);             // cbz x17: the guest's answer
        bool sign = div >= 3, mod = div == 2 || div == 4;
        emit_inst(e, (sign ? 0x9AC00C00u : 0x9AC00800u) | (T1 << 16) | (T0 << 5) | T2);   // [us]div x8, x16, x17
        if (mod) emit_inst(e, 0x9B008000u | (T1 << 16) | (T0 << 10) | (T2 << 5) | T2);   // msub x8, x8, x17, x16
        emit_str_w32_imm(e, T2, 20, CR(1));
        emit_lsr_x64_imm(e, T0, T2, 32);
        emit_str_w32_imm(e, T0, 20, CR(2));
        emit_mov_x64_x64(e, 0, T2);
        call_results(g, x);
        size_t j = emit_offset(e);
        emit_b(e, 0);
        patch(g, z, emit_offset(e), 1);
        emit_mov_w32_imm32(e, 0, t);
        call_out(g, x);
        patch(g, j, emit_offset(e), 0);
        return true;
    }
    if (!mem) {                                     // another hook: called as its stub calls it
        emit_mov_w32_imm32(e, 0, cpu->hooks[hk].def);
        emit_mov_w32_imm32(e, 1, cpu->hooks[hk].decline_pc);
        call_at(g, CPU_AT(tier_hook));
        call_results(g, x);
        return true;
    }
    mv_t m[4] = { val(g, x, 3, 1), val(g, x, 4, 2), val(g, x, 5, 3), val(g, x, 29, 4) };
    pmove(g, m, 4);
    emit_mov_w32_imm32(e, 0, t);
    call_at(g, CPU_AT(tier_native));
    call_results(g, x);
    return true;
}

// A call: the registers in caller-saved host registers that live across
// it are kept in the frame around it
static bool emit_inst_at(gen_t *g, int i) {
    fn_t *fn = g->fn;
    fi_t *x = &fn->f[i];
    if (x->kind != K_CALL) return emit_inst_body(g, i);
    uint32_t keep = x->live_out & ~x->def;
    for (int r = 1; r < 32; r++)
        if ((keep & BIT(r)) && fn->hslot[r] >= 0) emit_str_w32_imm(&g->e, fn->host[r], 31, fn->hslot[r]);
    bool ok = emit_inst_body(g, i);
    for (int r = 1; r < 32; r++)
        if ((keep & BIT(r)) && fn->hslot[r] >= 0) emit_ldr_w32_imm(&g->e, fn->host[r], 31, fn->hslot[r]);
    if (i == fn->n - 1 && fn->end_call)          // it returned after all: on into what follows
        emit_deopt(g, i, x->pc + 4, fn->end_uses & ((x->dirty_in & ~(CALLDEF | BIT(29))) | BIT(31)));
    return ok;
}

static a64_cond_t setcond(uint8_t op);

// A set's compare; its condition
static a64_cond_t set_flags(gen_t *g, const decoded_inst_t *d) {
    emit_ctx_t *e = &g->e;
    if (d->opcode == OP_SLTI || d->opcode == OP_SLTIU) {
        int a = srcz(g, d->rs1, T0);
        if (d->imm >= 0) emit_cmp_w32_imm(e, a, (uint32_t)d->imm);
        else emit_cmn_w32_imm(e, a, (uint32_t)-d->imm);
        return d->opcode == OP_SLTI ? COND_LT : COND_LO;
    }
    emit_cmp_w32_w32(e, src(g, d->rs1, T0), src(g, d->rs2, T1));
    return setcond(d->opcode);
}

// Does the host instruction w write the flags, or go where they may be?
static bool host_flags(uint32_t w) {
    return (w & 0x3F000000u) == 0x31000000u || (w & 0x3F000000u) == 0x2B000000u ||      // adds, subs
           (w & 0x7F800000u) == 0x72000000u || (w & 0x7F000000u) == 0x6A000000u ||      // ands, bics
           (w & 0x3E000000u) == 0x3A000000u ||                                          // adcs, ccmp and kin
           (w & 0xFF20FC00u) == 0x1E202000u ||                                          // fcmp
           (w & 0x1C000000u) == 0x14000000u;                                            // a branch or call
}

// A select (plan_selects), by the flags of its set
static void emit_select(gen_t *g, int i) {
    const fi_t *x = &g->fn->f[i];
    emit_ctx_t *e = &g->e;
    const decoded_inst_t *c = &g->fn->f[x->sel - 1].in;
    a64_cond_t cond = c->opcode == OP_SLTI ? COND_LT : c->opcode == OP_SLTIU ? COND_LO : setcond(c->opcode);
    int t, f = src(g, x->sel_f, T1);
    if (x->sel_how == SEL_REG) t = src(g, x->sel_t, T0);
    else if (x->sel_how == SEL_XOR) { emit_eor_w32(e, T0, src(g, x->sel_t, T0), f); t = T0; }
    else {
        emit_mov_w32_imm32(e, t = T0, (uint32_t)x->sel_k);
        if (x->sel_how == SEL_KXOR) emit_eor_w32(e, T0, T0, f);
    }
    // the plan says that nothing since the compare has written the flags
    for (size_t at = g->lab[x->sel]; at < emit_offset(e) && !e->overflow; at += 4)
        if (host_flags(*(const uint32_t *)(e->buf + at))) {
            fprintf(stderr, "DBT: ftier: flags lost before the select at 0x%08X\n", x->pc);
            g->far = true;                          // the function is left out
        }
    int h = dst(g, x->in.rd, T0);
    emit_csel_w32(e, h, t, f, cond);
    fin(g, x->in.rd, h);
}

// A set and the branch on it after it (plan): the compare, and a branch
// on its condition, or the opposite one for BEQ
static void emit_fused(gen_t *g, int i) {
    fn_t *fn = g->fn;
    const fi_t *y = &fn->f[i + 1];
    emit_ctx_t *e = &g->e;
    a64_cond_t c = set_flags(g, &fn->f[i].in);
    if (y->in.opcode == OP_BEQ) c = (a64_cond_t)(c ^ 1);
    add_fix(g, y->succ[y->nsucc - 1], 1);
    emit_b_cond(e, c, 0);
}

static bool emit_inst_body(gen_t *g, int i) {
    fn_t *fn = g->fn;
    fi_t *x = &fn->f[i];
    const decoded_inst_t *d = &x->in;
    emit_ctx_t *e = &g->e;
    uint8_t op = d->opcode;
    int rd = d->rd;
    bool dead = writes_rd(d) && !(x->live_out & BIT(rd));

    if (x->fuse) { emit_fused(g, i); return true; }
    if (x->fused || x->gone) return true;
    if (x->cmp) {
        a64_cond_t c = set_flags(g, d);
        if (x->cset && !dead) { int h = dst(g, rd, T0); emit_cset_w32(e, h, c); fin(g, rd, h); }
        return true;
    }
    if (x->sel) { if (!dead) emit_select(g, i); return true; }
    switch (x->kind) {
    case K_RESTORE:
        if (!dead) {
            int h = dst(g, rd, T0);
            if (fn->eslot[rd] >= 0) emit_ldr_w32_imm(e, h, 31, fn->eslot[rd]);
            else emit_ldr_w32_imm(e, h, 20, CR(rd));
            fin(g, rd, h);
        }
        return true;
    case K_SAVE:
        if (x->drop) return true;
        break;
    case K_CALL: case K_TAIL: {
        if (x->kind == K_CALL && op == OP_JAL && x->callee < 0 && !x->dual && !x->exact && tier_known_call(g, x))
            return true;
        if (x->dual && x->in.opcode == OP_JAL) { tier_later_call(g, x); return true; }
        if (x->dual) { tier_pointer_call(g, x); return true; }
        uint32_t passed = x->callee >= 0 ? ft_ld.args[x->callee] | BIT(29) : 0;   // in host registers
        store_cr(g, x->use & ~passed & ~(x->in.opcode == OP_JALR ? BIT(d->rs1) & ~x->dirty_in : 0));
        if (x->kind == K_TAIL && x->callee >= 0) {
            // to a function of this tier: a host branch to its register
            // entry after the epilogue, and it returns to this one's caller.
            // lr is the entry's, in cr, and a million tail calls take no
            // host stack.
            call_args(g, x, ft_ld.args[x->callee]);
            epilogue_pop(g);
            ft_ld.bl = realloc(ft_ld.bl, (ft_ld.nbl + 1) * sizeof(*ft_ld.bl));
            ft_ld.bl[ft_ld.nbl].site = (uint32_t *)(e->buf + emit_offset(e));
            ft_ld.bl[ft_ld.nbl].op = 0x14000000u;
            ft_ld.bl[ft_ld.nbl++].target = ft_ld.starts[x->callee];
            emit_inst(e, 0x14000000u);              // b callee (patched)
            return true;
        }
        if (x->callee >= 0) { tier_direct(g, x); return true; }
        if (op == OP_JALR) {
            int b = src(g, d->rs1, T0);
            if (d->imm) addi(g, 0, b, d->imm); else emit_mov_w32_w32(e, 0, b);
        } else {
            emit_mov_w32_imm32(e, 0, x->pc + d->imm);
        }
        if (x->kind == K_TAIL && op == OP_JAL && tier_known_call(g, x)) {
            // to a routine the DBT does itself: done here, and a return
            emit_mov_w32_w32(e, 1, 0);
            emit_lsr_x64_imm(e, 2, 0, 32);
            emit_mov_w32_imm32(e, 0, 0);
            epilogue(g);
            return true;
        }
        if (x->kind == K_TAIL) {
            // through a pointer to a function of this tier: a host branch
            // to its register entry after the epilogue.  Otherwise back to
            // the caller with the callee's address.
            if (op == OP_JALR && ft_entries && !x->exact) {
                emit_mov_w32_imm32(e, T1, fn->cpu->code_limit);
                emit_cmp_w32_w32(e, 0, T1);
                size_t s1 = emit_offset(e); emit_b_cond(e, COND_HS, 0);
                emit_inst(e, 0x72000400u | (0 << 5) | 31);  // tst w0, #3
                size_t s2 = emit_offset(e); emit_b_cond(e, COND_NE, 0);
                emit_ldr_x64_imm(e, T2, 20, CPU_AT(tier_entries));
                emit_ldr_w32_reg_uxtw(e, T1, T2, 0);
                size_t s3 = emit_offset(e); emit_cbz_w32(e, T1, 0);
                emit_ldr_x64_imm(e, T2, 20, CPU_AT(tier_code));
                emit_inst(e, 0x8B000000u | (T1 << 16) | (T2 << 5) | T1);   // add x17, x8, x17
                call_args(g, x, ARGMASK);
                epilogue_pop(g);
                emit_br(e, T1);
                size_t here = emit_offset(e);
                patch(g, s1, here, 1); patch(g, s2, here, 1); patch(g, s3, here, 1);
            }
            // And to one that a later wave may translate (S32_FTIER=jit), as
            // tier_later_call: without this, every tail call to it went
            // back through the DBT for the rest of the run
            int k = op == OP_JAL && ft_jit_done && ft_entries && !x->exact ? ft_callee_index(x) : -1;
            if (k >= 0 && !ft_jit_done[k]) {
                emit_mov_x64_imm64(e, T2, (uint64_t)(uintptr_t)&ft_entries[ft_ld.starts[k] / 4]);
                emit_ldr_w32_imm(e, T1, T2, 0);
                size_t s1 = emit_offset(e); emit_cbz_w32(e, T1, 0);
                emit_ldr_x64_imm(e, T2, 20, CPU_AT(tier_code));
                emit_inst(e, 0x8B000000u | (T1 << 16) | (T2 << 5) | T1);   // add x17, x8, x17
                call_args(g, x, ARGMASK);
                epilogue_pop(g);
                emit_br(e, T1);
                patch(g, s1, emit_offset(e), 1);
            }
            epilogue(g);
            return true;
        }
        // out through the DBT: a call through a pointer is tier_pointer_call
        call_out(g, x);
        return true;
    }
    case K_LEAVE:                                   // the blocks make the jump
        emit_deopt(g, i, x->pc, x->live_in & x->dirty_in);
        return true;
    case K_RET: {
        // r1 and r2 in w1 and w2; the memory entry puts them in cr
        store_cr(g, x->use & ~(BIT(1) | BIT(2)));
        mv_t m[2] = { val(g, x, 1, 1), val(g, x, 2, 2) };
        pmove(g, m, 2);
        emit_mov_w32_imm32(e, 0, 0);
        epilogue(g);
        return true;
    }
    case K_TJUMP: {
        // through the function's table of host offsets, by guest offset;
        // a target that is not one goes back to the blocks at the jump
        int b = src(g, d->rs1, T0);
        if (d->imm) addi(g, 0, b, d->imm); else emit_mov_w32_w32(e, 0, b);
        emit_mov_w32_imm32(e, T1, fn->start);
        emit_sub_w32(e, T0, 0, T1);
        emit_inst(e, 0x72000400u | (T0 << 5) | 31);           // tst w16, #3
        int site = g->nsite;
        add_site(g, i, -1); emit_b_cond(e, COND_NE, 0);
        emit_mov_w32_imm32(e, T1, 4u * (uint32_t)fn->n);
        emit_cmp_w32_w32(e, T0, T1);
        add_site(g, i, -1); emit_b_cond(e, COND_HS, 0);
        (void)site;
        g->tj = realloc(g->tj, (g->ntj + 1) * sizeof(tj_t));
        g->tj[g->ntj++] = (tj_t){ emit_offset(e), i, 0 };
        emit_inst(e, 0x10000000u | T1);                         // adr x17, table
        emit_inst(e, 0xB8A04800u | (T0 << 16) | (T1 << 5) | T0); // ldrsw x16, [x17, w16, uxtw]
        emit_inst(e, 0x7100001Fu | (T0 << 5));                  // cmp w16, #0: not a target
        add_site(g, i, -1); emit_b_cond(e, COND_EQ, 0);
        emit_inst(e, 0x8B000000u | (T0 << 16) | (T1 << 5) | T1); // add x17, x17, x16
        emit_br(e, T1);
        return true;
    }
    }

    if (fp_op(op)) { emit_fp(g, x); return true; }
    if (is_load(op)) {
        int a = address(g, i);
        int h;
        if (rd == 0 || dead) {                      // the check stays
            if (!ft_guarded || (x->frame && fn->frame_check)) return true;
            h = 31;                                 // and the access, for its fault
        } else h = dst(g, rd, T1);
        mark_access(g, i, a);
        switch (op) {
        case OP_LDW:  emit_ldr_w32_reg_uxtw(e, h, 21, a); break;
        case OP_LDH:  emit_ldrsh_w32_reg_uxtw(e, h, 21, a); break;
        case OP_LDHU: emit_ldrh_reg_uxtw(e, h, 21, a); break;
        case OP_LDB:  emit_ldrsb_w32_reg_uxtw(e, h, 21, a); break;
        default:      emit_ldrb_reg_uxtw(e, h, 21, a); break;
        }
        if (h != 31) fin(g, rd, h);
        return true;
    }
    if (is_store(op)) {
        int a = address(g, i);
        int v = src(g, d->rs2, T1);
        mark_access(g, i, a);
        switch (op) {
        case OP_STW: emit_str_w32_reg_uxtw(e, v, 21, a); break;
        case OP_STH: emit_strh_reg_uxtw(e, v, 21, a); break;
        default:     emit_strb_reg_uxtw(e, v, 21, a); break;
        }
        return true;
    }
    if (is_branch(op)) {
        int t = x->succ[x->nsucc - 1];
        int a = d->rs1, b = d->rs2;
        if ((op == OP_BEQ || op == OP_BNE) && (a == 0 || b == 0)) {
            int r = src(g, a ? a : b, T0);
            add_fix(g, t, 1);
            if (op == OP_BEQ) emit_cbz_w32(e, r, 0); else emit_cbnz_w32(e, r, 0);
            return true;
        }
        emit_cmp_w32_w32(e, src(g, a, T0), src(g, b, T1));
        a64_cond_t c = op == OP_BEQ ? COND_EQ : op == OP_BNE ? COND_NE : op == OP_BLT ? COND_LT :
                       op == OP_BGE ? COND_GE : op == OP_BLTU ? COND_LO : COND_HS;
        add_fix(g, t, 1);
        emit_b_cond(e, c, 0);
        return true;
    }
    if (op == OP_JAL) {                             // a jump within the function
        branch_to(g, x->succ[0]);
        return true;
    }
    if (op == OP_NOP || rd == 0 || dead) return true;

    int h = dst(g, rd, T0);
    switch (op) {
    case OP_ADD:
        if (d->rs2 == 0) emit_mov_w32_w32(e, h, src(g, d->rs1, T0));
        else if (d->rs1 == 0) emit_mov_w32_w32(e, h, src(g, d->rs2, T0));
        else emit_add_w32(e, h, src(g, d->rs1, T0), src(g, d->rs2, T1));
        break;
    case OP_SUB: emit_sub_w32(e, h, src(g, d->rs1, T0), src(g, d->rs2, T1)); break;
    case OP_AND: emit_and_w32(e, h, src(g, d->rs1, T0), src(g, d->rs2, T1)); break;
    case OP_OR:  emit_orr_w32(e, h, src(g, d->rs1, T0), src(g, d->rs2, T1)); break;
    case OP_XOR: emit_eor_w32(e, h, src(g, d->rs1, T0), src(g, d->rs2, T1)); break;
    case OP_SLL: emit_lslv_w32(e, h, src(g, d->rs1, T0), src(g, d->rs2, T1)); break;
    case OP_SRL: emit_lsrv_w32(e, h, src(g, d->rs1, T0), src(g, d->rs2, T1)); break;
    case OP_SRA: emit_asrv_w32(e, h, src(g, d->rs1, T0), src(g, d->rs2, T1)); break;
    case OP_MUL: emit_mul_w32(e, h, src(g, d->rs1, T0), src(g, d->rs2, T1)); break;
    case OP_MULH: case OP_MULHU: {
        int a = src(g, d->rs1, T0), b = src(g, d->rs2, T1);
        if (op == OP_MULH) emit_smull(e, T2, a, b); else emit_umull(e, T2, a, b);
        emit_lsr_x64_imm(e, h, T2, 32);
        break;
    }
    case OP_DIV: case OP_REM: {
        int a = src(g, d->rs1, T0), b = src(g, d->rs2, T1);
        emit_cbnz_w32(e, b, 12);
        emit_inst(e, 0x12800000u | T2);             // movn w8, #0: x / 0 = -1
        emit_b(e, 8);
        emit_sdiv_w32(e, T2, a, b);
        if (op == OP_DIV) emit_mov_w32_w32(e, h, T2);
        else emit_msub_w32(e, h, T2, b, a);
        break;
    }
    case OP_SLT: case OP_SLTU: case OP_SEQ: case OP_SNE: case OP_SGT: case OP_SGTU:
    case OP_SLE: case OP_SLEU: case OP_SGE: case OP_SGEU:
        emit_cmp_w32_w32(e, src(g, d->rs1, T0), src(g, d->rs2, T1));
        emit_cset_w32(e, h, setcond(op));
        break;
    case OP_ADDI:
        if (d->rs1 == 0) emit_mov_w32_imm32(e, h, (uint32_t)d->imm);
        else addi(g, h, src(g, d->rs1, T0), d->imm);
        break;
    case OP_ANDI:
        if (!emit_and_w32_imm(e, h, srcz(g, d->rs1, T0), (uint32_t)d->imm)) {
            int a = src(g, d->rs1, T0);
            emit_mov_w32_imm32(e, T1, (uint32_t)d->imm);
            emit_and_w32(e, h, a, T1);
        }
        break;
    case OP_ORI: case OP_XORI: {
        int a = src(g, d->rs1, T0);
        emit_mov_w32_imm32(e, T1, (uint32_t)d->imm);
        if (op == OP_ORI) emit_orr_w32(e, h, a, T1); else emit_eor_w32(e, h, a, T1);
        break;
    }
    case OP_SLLI: emit_lsl_w32_imm(e, h, srcz(g, d->rs1, T0), d->imm & 31); break;
    case OP_SRLI: emit_lsr_w32_imm(e, h, srcz(g, d->rs1, T0), d->imm & 31); break;
    case OP_SRAI: emit_asr_w32_imm(e, h, srcz(g, d->rs1, T0), d->imm & 31); break;
    case OP_SLTI: case OP_SLTIU: {
        int a = srcz(g, d->rs1, T0);
        if (d->imm >= 0) emit_cmp_w32_imm(e, a, (uint32_t)d->imm);
        else emit_cmn_w32_imm(e, a, (uint32_t)-d->imm);
        emit_cset_w32(e, h, op == OP_SLTI ? COND_LT : COND_LO);
        break;
    }
    case OP_LUI: emit_mov_w32_imm32(e, h, (uint32_t)d->imm); break;
    default: return false;
    }
    fin(g, rd, h);
    return true;
}

// a deopt: the registers the blocks will read go back to cr, the dropped
// saves are made, and the guest pc goes back in w0
static void emit_deopt(gen_t *g, int idx, uint32_t pc, uint32_t mask) {
    fn_t *fn = g->fn;
    fi_t *x = &fn->f[idx];
    const sst_t at = ft_state_at(fn, idx), *s = &at;
    emit_ctx_t *e = &g->e;
    if (ft_trace) {
        // caller-saved host registers hold guest values: kept around the call
        for (int r = 0; r < 16; r += 2) emit_stp_x64_pre(e, r, r + 1, 31, -16);
        emit_mov_w32_imm32(e, 0, pc);
        emit_mov_w32_imm32(e, 1, x->kind == K_TJUMP || x->kind == K_LEAVE ? 1 : pc != x->pc ? 2 : 0);
        call_host(g, (void *)ft_trace_deopt);
        for (int r = 14; r >= 0; r -= 2) emit_ldp_x64_post(e, r, r + 1, 31, 16);
    }
    if (ft_deopts) {
        emit_mov_x64_imm64(e, T2, (uint64_t)(uintptr_t)ft_deopts);
        emit_ldr_w32_imm(e, T1, T2, 0);
        emit_add_w32_imm(e, T1, T1, 1);
        emit_str_w32_imm(e, T1, T2, 0);
    }
    // the slots a dropped save would have filled: entry values, still in cr
    for (int r = 1; r < 32; r++) {
        if (!(s->sm & BIT(r))) continue;
        bool dropped = false;
        for (int j = 0; j < fn->n && !dropped; j++)
            if (fn->st[j].set && fn->f[j].kind == K_SAVE && fn->f[j].drop && fn->f[j].eoff == s->s[r]) dropped = true;
        if (!dropped) continue;
        int sp = src(g, 29, T0);
        int32_t off = s->s[r] - s->sp;
        if (off >= 0 && off < 4096) emit_add_w32_imm(e, T1, sp, (uint32_t)off);
        else if (off < 0 && -off < 4096) emit_sub_w32_imm(e, T1, sp, (uint32_t)-off);
        else { emit_mov_w32_imm32(e, T1, (uint32_t)off); emit_add_w32(e, T1, sp, T1); }
        if (fn->eslot[r] >= 0) emit_ldr_w32_imm(e, T2, 31, fn->eslot[r]);
        else emit_ldr_w32_imm(e, T2, 20, CR(r));
        emit_str_w32_reg_uxtw(e, T2, 21, T1);
    }
    (void)x;
    store_cr(g, mask);
    emit_mov_w32_imm32(e, 0, pc);
    epilogue(g);
}


// The frame, once: [entry sp + fmin, entry sp + fmax) is in the stack.  In
// line, whether it lies in the upper part of the stack above the guard, of
// a size that is a power of two: where a frame almost always is.
static void frame_check(gen_t *g, int i) {
    fn_t *fn = g->fn;
    dbt_cpu_state_t *cpu = fn->cpu;
    emit_ctx_t *e = &g->e;
    int64_t lo = (int64_t)fn->fmin - fn->st[i].sp, hi = (int64_t)fn->fmax - fn->st[i].sp;
    uint32_t base = ft_guard_hi > ft_guard_lo ? ft_guard_hi : wx_limit(cpu);
    int64_t top = (int64_t)cpu->mem_size - hi, room = top - ((int64_t)base - lo);
    g->chk = realloc(g->chk, (g->nchk + 1) * sizeof(*g->chk));
    if (room > 0 && top > 0 && top <= UINT32_MAX) {
        int k = 63 - __builtin_clzll((uint64_t)room + 1);   // top - sp < 1 << k: within
        int sp = src(g, 29, T1);
        emit_mov_w32_imm32(e, T0, (uint32_t)top);
        emit_sub_w32(e, T0, T0, sp);
        if (k < 32) emit_lsr_w32_imm(e, T0, T0, k); else emit_mov_w32_imm32(e, T0, 1);
    }
    g->chk[g->nchk].at = emit_offset(e);
    g->chk[g->nchk].idx = i;
    if (room > 0 && top > 0 && top <= UINT32_MAX) emit_cbnz_w32(e, T0, 0); else emit_cbz_w32(e, 31, 0);
    g->chk[g->nchk++].back = emit_offset(e);
}
// out of line, for a frame anywhere else, 64-bit: at or above the W^X
// limit, within memory, and clear of the guard below the stack (there the
// blocks make the saves, in order, and fault at the one they would)
static void frame_check_slow(gen_t *g, int n) {
    fn_t *fn = g->fn;
    dbt_cpu_state_t *cpu = fn->cpu;
    emit_ctx_t *e = &g->e;
    int i = g->chk[n].idx;
    patch(g, g->chk[n].at, emit_offset(e), 1);
    int64_t lo = (int64_t)fn->fmin - fn->st[i].sp, hi = (int64_t)fn->fmax - fn->st[i].sp;
    int sp = src(g, 29, T0);
    addx(e, T1, sp, lo);
    addx(e, T2, sp, hi);
    emit_mov_x64_imm64(e, T0, (uint64_t)wx_limit(cpu));
    emit_inst(e, 0xEB00001Fu | (T0 << 16) | (T1 << 5));                   // cmp x17, x16
    add_site(g, i, -1); emit_b_cond(e, COND_LT, 0);
    emit_mov_x64_imm64(e, T0, (uint64_t)cpu->mem_size);
    emit_inst(e, 0xEB00001Fu | (T0 << 16) | (T2 << 5));                   // cmp x8, x16
    add_site(g, i, -1); emit_b_cond(e, COND_GT, 0);
    if (ft_guard_hi > ft_guard_lo) {
        emit_mov_x64_imm64(e, T0, (uint64_t)ft_guard_lo);
        emit_inst(e, 0xEB00001Fu | (T0 << 16) | (T2 << 5));               // cmp x8, x16
        size_t skip = emit_offset(e);
        emit_b_cond(e, COND_LE, 0);                                       // ends below the guard
        emit_mov_x64_imm64(e, T0, (uint64_t)ft_guard_hi);
        emit_inst(e, 0xEB00001Fu | (T0 << 16) | (T1 << 5));               // cmp x17, x16
        add_site(g, i, -1); emit_b_cond(e, COND_LT, 0);
        patch(g, skip, emit_offset(e), 1);
    }
    size_t b = emit_offset(e);
    emit_b(e, 0);
    patch(g, b, g->chk[n].back, 0);
}

void *ft_host_compile(fn_t *fn) {
    gen_t g = { .fn = fn };
    size_t nacc0 = ft_nacc;                         // what a failure takes back
    int nbl0 = ft_ld.nbl;                           // (its calls to patch, or they go into the next function)
    g.lab = calloc(fn->n, sizeof(size_t));
    dbt_jit_writable_begin();
    emit_init(&g.e, ft_buf + ft_used, FT_BUF - ft_used - FT_SPARE);
    emit_ctx_t *e = &g.e;
    uint32_t live = fn->f[0].live_in;
    int k0 = ft_start_index(fn->start);
    fn->recv = k0 >= 0 && ft_ld.args ? ft_ld.args[k0] : live & ARGMASK;
    if (live & ARGMASK & ~fn->recv) {
        fprintf(stderr, "DBT: ftier: 0x%08X reads arguments its callers do not pass\n", fn->start);
        abort();
    }
    // The memory entry, fn(cr, mem), for the hook stub and calls through
    // pointers: the arguments from cr into the register entry, and r1, r2
    // and sp back into cr after it
    emit_stp_x64_pre(e, 29, 30, 31, -48);
    emit_mov_w32_imm32(e, 29, wx_limit(fn->cpu));
    emit_str_x64_imm(e, 20, 31, 16);
    emit_str_x64_imm(e, 21, 31, 24);
    emit_mov_x64_x64(e, 20, 0);
    emit_mov_x64_x64(e, 21, 1);
    for (int r = 3; r <= 10; r++) if (fn->recv & BIT(r)) emit_ldr_w32_imm(e, r - 3, 20, CR(r));
    emit_ldr_w32_imm(e, 8, 20, CR(29));
    emit_str_w32_imm(e, 8, 31, 32);
    size_t bl = emit_offset(e);
    emit_inst(e, 0x94000000u);                      // bl the register entry
    size_t out = emit_offset(e);
    emit_cbnz_w32(e, 0, 0);
    emit_str_w32_imm(e, 1, 20, CR(1));
    emit_str_w32_imm(e, 2, 20, CR(2));
    emit_ldr_w32_imm(e, T0, 31, 32);
    emit_str_w32_imm(e, T0, 20, CR(29));
    patch(&g, out, emit_offset(e), 1);
    emit_ldr_x64_imm(e, 20, 31, 16);
    emit_ldr_x64_imm(e, 21, 31, 24);
    emit_ldp_x64_post(e, 29, 30, 31, 48);
    emit_ret_lr(e);
    // The register entry: r3-r10 of recv in w0-w7, sp in w8, cr and
    // memory in x20 and x21 already
    size_t inner = emit_offset(e);
    patch(&g, bl, inner, 0);
    prologue(&g);
    // the entry values an exact call may overwrite in cr
    for (int r = 1; r < 32; r++)
        if (fn->eslot[r] >= 0) {
            emit_ldr_w32_imm(e, T0, 20, CR(r));
            emit_str_w32_imm(e, T0, 31, fn->eslot[r]);
        }
    // the arguments: what is read before it is written, from w0-w8 or cr
    {
        mv_t m[9]; int n = 0;
        for (int r = 3; r <= 29; r++) {
            if (r > 10 && r != 29) continue;
            if (!(live & BIT(r))) continue;
            int w = r == 29 ? 8 : r - 3;
            if (fn->host[r] >= 0) m[n++] = (mv_t){ fn->host[r], 0, w };
            else emit_str_w32_imm(e, w, 31, fn->slot[r]);
        }
        pmove(&g, m, n);
    }
    for (int r = 1; r < 32; r++)
        if ((live & BIT(r)) && !(ARGMASK & BIT(r)) && r != 29) {
            int h = dst(&g, r, T0);
            emit_ldr_w32_imm(e, h, 20, CR(r));
            fin(&g, r, h);
        }
    bool ok = true;
    for (int i = 0; i < fn->n && ok; i++) {
        g.lab[i] = emit_offset(&g.e);
        if (!fn->st[i].set) continue;
        if (fn->f[i].fchk && !fn->cpu->bounds_checks_disabled) frame_check(&g, i);
        ok = emit_inst_at(&g, i);
        if (!fn->st[i].set) continue;
        // falling into an instruction nothing reaches cannot happen: a
        // reached instruction's successors are reached
    }
    size_t body_end = emit_offset(&g.e);
    for (int k = 0; k < g.nchk && ok; k++) frame_check_slow(&g, k);
    // deopt stubs
    for (int k = 0; k < g.nsite && ok; k++) {
        size_t here = emit_offset(&g.e);
        g.site[k].stub = here;
        bool cond = ((*(uint32_t *)(g.e.buf + g.site[k].at)) & 0xFF000000u) == 0x54000000u ||
                    ((*(uint32_t *)(g.e.buf + g.site[k].at)) & 0x7E000000u) == 0x34000000u;
        patch(&g, g.site[k].at, here, cond ? 1 : 0);
        fi_t *sx = &fn->f[g.site[k].idx];
        if (g.site[k].areg >= 0) {                   // the access faults, as in the blocks
            emit_mov_w32_w32(&g.e, 1, g.site[k].areg);
            emit_mov_w32_imm32(&g.e, 0, g.site[k].pc);
            call_host(&g, (void *)ft_fault);
            emit_brk(&g.e, 0);
        } else {
            emit_deopt(&g, g.site[k].idx, g.site[k].pc, sx->live_in & sx->dirty_in);
        }
    }
    for (int k = 0; k < g.nfix; k++) patch(&g, g.fix[k].at, g.lab[g.fix[k].target], g.fix[k].type);
    // An entry at each loop head the blocks count (S32_FTIER=jit), for an
    // activation they are running: the state the code from the start would
    // have there.  The live registers from cr; the entry values of the
    // callee-saved registers that differ, from the registers that still
    // hold them or the frame the blocks saved them in, into the copies in
    // the frame and into cr; sp at entry where the memory entry keeps it
    size_t stubs_end = emit_offset(&g.e);
    osr_t *osr = NULL; int nosr = 0;
    for (int i = 1; i < fn->n && ok && ft_lh; i++) {
        fi_t *x = &fn->f[i];
        if (!ft_is_lh(x->pc) || !fn->st[i].set || x->fused || fn->st[i].spx) continue;
        const sst_t at = ft_state_at(fn, i), *s = &at;
        // (with exact calls, restores and returns do not look in cr for them)
        uint32_t fix = fn->has_exact ? 0 : x->dirty_in & CSMASK & ~s->O, need = fn->Z | fix;
        bool can = true;
        for (int r = 1; r < 32; r++)
            if ((need & BIT(r)) && !(s->O & BIT(r)) && !(s->sm & BIT(r))) can = false;
        if (!can) continue;
        size_t w = emit_offset(e);
        emit_stp_x64_pre(e, 29, 30, 31, -48);
        emit_mov_w32_imm32(e, 29, wx_limit(fn->cpu));
        emit_str_x64_imm(e, 20, 31, 16);
        emit_str_x64_imm(e, 21, 31, 24);
        emit_mov_x64_x64(e, 20, 0);
        emit_mov_x64_x64(e, 21, 1);
        emit_ldr_w32_imm(e, 8, 20, CR(29));
        emit_mov_w32_imm32(e, T0, (uint32_t)-s->sp);
        emit_add_w32(e, 8, 8, T0);
        emit_str_w32_imm(e, 8, 31, 32);
        size_t obl = emit_offset(e);
        emit_inst(e, 0x94000000u);
        size_t oout = emit_offset(e);
        emit_cbnz_w32(e, 0, 0);
        emit_str_w32_imm(e, 1, 20, CR(1));
        emit_str_w32_imm(e, 2, 20, CR(2));
        emit_ldr_w32_imm(e, T0, 31, 32);
        emit_str_w32_imm(e, T0, 20, CR(29));
        patch(&g, oout, emit_offset(e), 1);
        emit_ldr_x64_imm(e, 20, 31, 16);
        emit_ldr_x64_imm(e, 21, 31, 24);
        emit_ldp_x64_post(e, 29, 30, 31, 48);
        emit_ret_lr(e);
        patch(&g, obl, emit_offset(e), 0);
        prologue(&g);
        for (int pass = 0; pass < 2; pass++) {
            // pass 0: the copies in the frame; then the live registers; pass 1: cr
            for (int r = 1; r < 32; r++) {
                if (!((pass ? fix : fn->Z) & BIT(r))) continue;
                if (s->O & BIT(r)) emit_ldr_w32_imm(e, T2, 20, CR(r));
                else {
                    emit_ldr_w32_imm(e, T1, 20, CR(29));
                    emit_mov_w32_imm32(e, T2, (uint32_t)(s->s[r] - s->sp));
                    emit_add_w32(e, T1, T1, T2);
                    emit_ldr_w32_reg_uxtw(e, T2, 21, T1);
                }
                if (pass) emit_str_w32_imm(e, T2, 20, CR(r));
                else emit_str_w32_imm(e, T2, 31, fn->eslot[r]);
            }
            if (pass) break;
            for (int r = 1; r < 32; r++)
                if (x->live_in & BIT(r)) {
                    int h = dst(&g, r, T0);
                    emit_ldr_w32_imm(e, h, 20, CR(r));
                    fin(&g, r, h);
                }
        }
        size_t ob = emit_offset(e);
        emit_b(e, 0);
        patch(&g, ob, g.lab[i], 0);
        osr = realloc(osr, (nosr + 1) * sizeof(osr_t));
        osr[nosr++] = (osr_t){ (uint32_t)w, x->pc, s->sp, fn->fmin, fn->fmax, fn->frame_check };
    }
    // the table, one for every table jump: host offsets from it by guest
    // offset, 0 where no target is (the jump then goes back to the blocks)
    if (g.ntj && ok) {
        size_t tab = emit_offset(&g.e);
        for (int k = 0; k < g.ntj; k++) {
            int64_t d = (int64_t)tab - (int64_t)g.tj[k].adr;
            if (d >= 1 << 20) g.far = true;
            uint32_t *adr = (uint32_t *)(g.e.buf + g.tj[k].adr);
            *adr = 0x10000000u | (uint32_t)((d & 3) << 29) | (uint32_t)(((d >> 2) & 0x7FFFF) << 5) | T1;
        }
        bool *is_t = calloc(fn->n, 1);
        for (int j = 0; j < fn->norph; j++) if (fn->st[fn->orph[j]].set) is_t[fn->orph[j]] = true;
        for (int j = 0; j < fn->n; j++)
            emit_inst(&g.e, is_t[j] ? (uint32_t)(int32_t)((int64_t)g.lab[j] - (int64_t)tab) : 0);
        free(is_t);
    }
    if (g.far) ok = false;
    void *code = NULL;
    const char *dump = getenv("S32_FTIER_DUMP");     // the host words, for llvm-mc
    if (dump && ok && !g.e.overflow) {
        FILE *df = fopen(dump, "a");
        if (df) {
            // and where the register entry, the stubs and the entries at loop heads begin
            fprintf(df, "# 0x%08X at %p: inner %zX, stubs %zX, loop heads %zX\n", fn->start, (void *)g.e.buf,
                    inner, body_end, stubs_end);
            for (size_t k = 0; k < emit_offset(&g.e); k += 4)
                fprintf(df, "    %04zX: %08X\n", k, *(uint32_t *)(g.e.buf + k));
            fclose(df);
        }
    }
    if (ok && !g.e.overflow) {
        code = g.e.buf;
        fn->inner = g.e.buf + inner;
        for (int k = 0; k < nosr; k++) {
            osr[k].off += (uint32_t)(g.e.buf - ft_buf);
            ft_osr[ft_nosr++] = osr[k];
        }
        fn->nosr = nosr;
        ft_used += (emit_offset(&g.e) + 15) & ~(size_t)15;
    } else { ft_nacc = nacc0; ft_ld.nbl = nbl0; }
    dbt_jit_writable_end();
    free(g.lab); free(g.fix); free(g.site); free(g.tj); free(g.chk); free(osr);
    return code;
}

// A register entry for a function that direct calls were promised and that
// could not be translated: its arguments and sp to cr, and back to the
// blocks at its start, as a function goes back partway
void *ft_host_entry_to_blocks(uint32_t addr, uint32_t args) {
    emit_ctx_t e;
    if (!ft_buf || ft_used + 64 > FT_BUF) return NULL;
    dbt_jit_writable_begin();
    emit_init(&e, ft_buf + ft_used, 64);
    for (int r = 3; r <= 10; r++) if (args & BIT(r)) emit_str_w32_imm(&e, r - 3, 20, CR(r));
    emit_str_w32_imm(&e, 8, 20, CR(29));
    emit_mov_w32_imm32(&e, 0, addr);
    emit_ret_lr(&e);
    void *code = e.buf;
    ft_used += 64;
    dbt_clear_icache(code, (uint8_t *)code + 64);
    dbt_jit_writable_end();
    return e.overflow ? NULL : code;
}
#endif
