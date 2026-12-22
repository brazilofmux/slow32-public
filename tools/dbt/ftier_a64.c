// ftier_a64.c -- the DBT's own function tier (docs/plans/dbt-function-tier.md)
//
// A function that keeps the calling convention -- the shape check, the
// C version of tools/lifter/shape.py -- is translated whole: its guest
// registers live in host registers for the length of the function, the
// saves and restores of callee-saved registers are dropped where nothing
// else reads them, and the frame is checked once on each path.  The entry
// point is uint32_t fn(cr, mem): 0 for a return, or the guest pc where the
// blocks go on.  S32_FTIER=name,name | 0xADDR | all | all:A-B | jit[:N];
// under jit, also an entry at each loop head, for an activation the
// blocks are running when its function is translated.
//
// What the translation keeps of the register file, the "cr" array:
//  - callee-saved registers (r11-r28, fp, lr) are not written to it; a
//    restore reads the entry value there, or from the frame when some
//    call may have changed it;
//  - r1 and r2 are written at a return, sp when it differs;
//  - before a call to a function that passes the shape check, r3-r10 and
//    sp, when they differ, and the callee's r1-r10 are read back after it;
//    before any other call, every register that differs, and all are read
//    back after it.
// A call to a function of this tier is a host BL, through a pointer a BLR
// found in ft_entries; any other goes out through the DBT (tier_call).
// A tail call returns the callee's address.
//
// Guest memory is reserved to 4 GB past mem_base when S32_FTIER is set
// (dbt.c), so an access is not checked against the top of memory: past
// it, it faults, and the DBT's signal handler asks dbt_ftier_where for
// the guest pc and the address.  A store is checked against the W^X
// limit.  Floating point is the host's, as the blocks do it.
//
// A function goes back to the blocks partway -- the registers the rest
// reads go back to cr, the dropped saves are made -- when its frame
// check fails (the blocks then fault, or not, at their own instruction),
// at an indirect jump to a target outside its table, and after a call at
// its end.  Any other access that fails its check faults where it is.
// Nothing is taken from a program that unwinds.

#include "tier.h"

#if DBT_TIER
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <time.h>
#include "cpu_state.h"
#include "translate.h"
#include "emit_a64.h"
#include "block_cache.h"
#include "hooks.h"

#define CSMASK   (0xDFFFF800u)          // r11-r28, r30, r31
#define ARGMASK  (0x000007F8u)          // r3-r10
#define CALLDEF  (0x800007FEu)          // r1-r10, r31
#define BIT(r)   (1u << (r))
#define CR(r)    ((r) * 4)                // in the register file the tier is handed

enum { K_NONE, K_FRAME, K_SAVE, K_RESTORE, K_CALL, K_RET, K_TAIL, K_TJUMP };

typedef struct {
    bool set, spx;
    int32_t sp;
    uint32_t bm; int32_t b[32];         // registers known to hold entry sp + b[r]
    uint32_t O;                         // callee-saved registers holding entry values
    uint32_t sm; int32_t s[32];         // r -> slot holding r's entry value
} sst_t;

typedef struct {
    decoded_inst_t in;
    uint32_t pc;
    int *succ, nsucc, s2[2];          // succ: s2, or the table targets
    uint8_t kind;
    bool frame, drop;                   // a frame access; a save or restore dropped
    bool fchk;                          // the frame is checked before this one
    bool exact;                         // a call to what may not keep the convention
    bool fuse, fused;                   // a set whose only use is the branch after it: one compare-and-branch
    bool direct;                        // a call to a function of this tier: a BL
    bool dual;                          // through a pointer: to a register entry, or else exact
    int callee;                         // a direct call or tail call: the callee's start index, or -1
    int32_t eoff;                       // frame offset from the entry sp
    uint32_t use, def, live_in, live_out, dirty_in;
} fi_t;

typedef struct {
    dbt_cpu_state_t *cpu;
    uint32_t start;
    int n;
    fi_t *f;
    sst_t *st;
    const char *why;
    bool keep_saves;
    int host[32];                       // host register, or -1
    int slot[32];                       // spill slot (bytes above sp), or -1
    int hslot[32];                      // where a caller-saved host register is kept across a call, or -1
    int frame_bytes;
    bool frame_check;
    int32_t fmin, fmax;                 // frame extent, entry-relative
    bool has_calls;
    bool tjump;                         // jumps through tables: their targets are the orphans
    int *orph, norph;
    bool end_call;                      // the last instruction is a call (to one that never returns)
    uint32_t end_uses;                  // what goes back to cr if it does return
    const uint32_t *nocall; int nnocall;  // calls the tier refuses: setjmp's
    const uint32_t *ptrs; uint32_t nptrs; // words in rodata that point into code, sorted
    bool shape_only;                    // analyse() for conformance alone
    bool has_exact;                     // some call is exact: entry values kept in the frame
    bool has_direct;                    // some call is direct: lr's entry value kept too
    uint32_t Z;                         // the callee-saved registers whose entry values are kept
    int eslot[32];                      // where
    int dslot;                          // sp at a direct call, for a callee that goes back to the blocks
    uint32_t recv;                      // the arguments the register entry takes in w0-w7 (r3-r10)
    void *inner;                        // the register entry (compile)
    int nosr;                           // entries at loop heads (compile, S32_FTIER=jit)
} fn_t;

static uint64_t (*ft_callout)(uint32_t pc);
static uint64_t (*ft_native)(uint32_t pc, uint32_t a3, uint32_t a4, uint32_t a5, uint32_t sp);
static void (*ft_fault)(uint32_t pc, uint32_t addr);
static uint32_t *ft_deopts;
static bool ft_trace;
#define FT_BUF (64u << 20)
#define FT_SPARE (MAX_HOOKS * 64u)      // kept for entry_to_blocks
static uint8_t *ft_buf;
static size_t ft_used = 16;    // an offset of 0 in ft_entries is no function
static uint32_t *ft_entries;   // by guest pc / 4: offset in ft_buf + 0 of a function of this tier, or 0
static uint8_t *ft_jit_done;   // S32_FTIER=jit: per start, looked at by a wave (or never to be)
// S32_FTIER=jit: an entry at a loop head, for an activation the blocks
// are running when its function is translated (on-stack replacement)
typedef struct { uint32_t off; int32_t sp, fmin, fmax; bool fchk; } osr_t;
static osr_t *ft_osr; static uint32_t ft_nosr, ft_cosr;
static uint32_t *ft_osr_at;    // by guest pc / 4: 1 + its index in ft_osr, or 0
static uint32_t *ft_lh;        // a bit per guest word: a loop head the blocks count
static bool is_lh(uint32_t pc) { return ft_lh && (ft_lh[pc >> 7] >> ((pc >> 2) & 31) & 1); }
static uint32_t ft_guard_lo, ft_guard_hi;   // the gap below the stack, guarded by the host                   // S32_FTIER_TRACE: each return to the blocks, on stderr

static void ft_trace_deopt(uint32_t pc, uint32_t why) {
    fprintf(stderr, "DBT: ftier: back to the blocks at 0x%08X (%s)\n", pc,
            why == 0 ? "the frame" : why == 1 ? "a table jump" : "after a call at the end");
}

static int msize(uint8_t op) {
    switch (op) {
    case OP_LDW: case OP_STW: return 4;
    case OP_LDH: case OP_LDHU: case OP_STH: return 2;
    case OP_LDB: case OP_LDBU: case OP_STB: return 1;
    }
    return 0;
}
static bool is_load(uint8_t op) { return op >= OP_LDB && op <= OP_LDHU; }
static bool is_store(uint8_t op) { return op == OP_STB || op == OP_STH || op == OP_STW; }
static bool is_branch(uint8_t op) { return op >= OP_BEQ && op <= OP_BGEU; }

static bool writes_rd(const decoded_inst_t *in) {
    if (is_store(in->opcode) || is_branch(in->opcode) || in->opcode == OP_NOP) return false;
    return in->rd != 0;
}

// Floating point works on the integer registers, a double in a pair
// (docs/SPEC.md): which operands and results are pairs, and which take rs2
static bool fp_op(uint8_t op) { return op >= OP_FADD_S && op <= OP_FCVT_D_LU; }
static bool fp_pair_out(uint8_t op) {
    switch (op) {
    case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D: case OP_FSQRT_D:
    case OP_FNEG_D: case OP_FABS_D: case OP_FCVT_D_W: case OP_FCVT_D_WU: case OP_FCVT_D_S:
    case OP_FCVT_L_S: case OP_FCVT_LU_S: case OP_FCVT_L_D: case OP_FCVT_LU_D:
    case OP_FCVT_D_L: case OP_FCVT_D_LU:
        return true;
    }
    return false;
}
static bool fp_pair_in(uint8_t op) {
    switch (op) {
    case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D: case OP_FSQRT_D:
    case OP_FEQ_D: case OP_FLT_D: case OP_FLE_D: case OP_FCVT_W_D: case OP_FCVT_WU_D:
    case OP_FCVT_S_D: case OP_FNEG_D: case OP_FABS_D: case OP_FCVT_S_L: case OP_FCVT_S_LU:
    case OP_FCVT_L_D: case OP_FCVT_LU_D: case OP_FCVT_D_L: case OP_FCVT_D_LU:
        return true;
    }
    return false;
}
static bool fp_binary(uint8_t op) {
    return (op >= OP_FADD_S && op <= OP_FDIV_S) || (op >= OP_FEQ_S && op <= OP_FLE_S) ||
           (op >= OP_FADD_D && op <= OP_FDIV_D) || (op >= OP_FEQ_D && op <= OP_FLE_D);
}
// the registers an instruction writes: as the blocks do it, a pair whose
// first register is r0 or r31 is not written at all
static uint32_t defs_of(const decoded_inst_t *d) {
    if (fp_op(d->opcode)) {
        if (d->rd == 0) return 0;
        if (fp_pair_out(d->opcode)) return d->rd == 31 ? 0 : BIT(d->rd) | BIT(d->rd + 1);
        return BIT(d->rd);
    }
    return writes_rd(d) ? BIT(d->rd) : 0;
}
static uint32_t fp_uses(const decoded_inst_t *d) {
    uint32_t u = 0;
    bool w = !(fp_pair_out(d->opcode) && d->rd == 31);   // the blocks skip it whole
    if (d->rd == 0 || !w) return 0;
    if (fp_pair_in(d->opcode)) {
        u |= BIT(d->rs1) | BIT(d->rs1 + 1);
        if (fp_binary(d->opcode)) u |= BIT(d->rs2) | BIT(d->rs2 + 1);
    } else {
        u |= BIT(d->rs1);
        if (fp_binary(d->opcode)) u |= BIT(d->rs2);
    }
    return u & ~1u;
}

// ---------------------------------------------------------------------------
// The shape check
// ---------------------------------------------------------------------------

static bool eoff_of(const sst_t *s, int base, int32_t off, int32_t *e) {
    if (base == 29 && !s->spx) { *e = s->sp + off; return true; }
    if (base != 29 && (s->bm & BIT(base))) { *e = s->b[base] + off; return true; }
    return false;
}

static void merge(sst_t *a, const sst_t *b) {
    if (a->spx || b->spx || a->sp != b->sp) a->spx = true;
    for (int r = 0; r < 32; r++) {
        if ((a->bm & BIT(r)) && (!(b->bm & BIT(r)) || a->b[r] != b->b[r])) a->bm &= ~BIT(r);
        if ((a->sm & BIT(r)) && (!(b->sm & BIT(r)) || a->s[r] != b->s[r])) a->sm &= ~BIT(r);
    }
    a->O &= b->O;
}

static bool same(const sst_t *a, const sst_t *b) {
    if (a->spx != b->spx || (!a->spx && a->sp != b->sp) || a->bm != b->bm || a->O != b->O || a->sm != b->sm)
        return false;
    for (int r = 0; r < 32; r++) {
        if ((a->bm & BIT(r)) && a->b[r] != b->b[r]) return false;
        if ((a->sm & BIT(r)) && a->s[r] != b->s[r]) return false;
    }
    return true;
}

// One instruction: out from in.  Sets the instruction's kind and frame
// offset; returns a reason when the function must be refused.
static const char *step(fn_t *fn, int i, const sst_t *in, sst_t *out) {
    fi_t *x = &fn->f[i];
    const decoded_inst_t *d = &x->in;
    uint8_t op = d->opcode;
    *out = *in;
    x->kind = K_NONE;
    x->frame = false;
    int32_t e;
    if (is_store(op) && eoff_of(in, d->rs1, d->imm, &e)) {
        x->kind = K_FRAME; x->frame = true; x->eoff = e;
        int sz = msize(op);
        for (int r = 0; r < 32; r++)
            if ((out->sm & BIT(r)) && e < out->s[r] + 4 && out->s[r] < e + sz) out->sm &= ~BIT(r);
        if (op == OP_STW && (CSMASK & BIT(d->rs2)) && (in->O & BIT(d->rs2))) {
            out->sm |= BIT(d->rs2); out->s[d->rs2] = e;
            x->kind = K_SAVE;
        }
    }
    uint32_t wm = defs_of(d);
    if ((op == OP_JALR || op == OP_JAL) && d->rd == 0) wm = 0;
    for (int w = 1; w < 32; w++) {
        if (!(wm & BIT(w))) continue;
        bool restored = false;
        if (is_load(op) && eoff_of(in, d->rs1, d->imm, &e)) {
            x->kind = K_FRAME; x->frame = true; x->eoff = e;
            if (op == OP_LDW && (in->sm & BIT(w)) && in->s[w] == e) { restored = true; x->kind = K_RESTORE; }
        }
        bool mv = op == OP_ADD && d->rs2 == 0 && !fp_op(op);
        bool known = false; int32_t src = 0;
        if (op == OP_ADDI && w == d->rd) known = eoff_of(in, d->rs1, d->imm, &src);
        else if (mv) known = eoff_of(in, d->rs1, 0, &src);
        out->bm &= ~BIT(w);
        if (w == 29) {
            if (!known) return "sp not constant";
            out->sp = src; out->spx = false;
        } else {
            if (known) { out->bm |= BIT(w); out->b[w] = src; }
            if (CSMASK & BIT(w)) {
                if (restored) out->O |= BIT(w);
                else out->O &= ~BIT(w);
            }
        }
    }
    bool exits = false;
    if ((op == OP_JAL || op == OP_JALR) && d->rd != 0) {
        if (d->rd != 31) return "a link register other than lr";
        x->kind = K_CALL;
        out->bm &= CSMASK;
    }
    if (op == OP_JALR && d->rd == 0) {
        if (d->rs1 == 31 && d->imm == 0) {
            if (!(in->O & BIT(31))) return "jump through lr";
            x->kind = K_RET;
        } else {
            if (fn->tjump) x->kind = K_TJUMP;
            else x->kind = K_TAIL;
        }
        exits = x->kind != K_TJUMP;
    }
    if (op == OP_JAL && d->rd == 0) {
        uint32_t t = x->pc + d->imm;
        if (t < fn->start || t >= fn->start + 4u * fn->n) { x->kind = K_TAIL; exits = true; }
    }
    if (exits) {
        if (out->spx || out->sp != 0) return "sp unbalanced at exit";
        if ((CSMASK & ~out->O) != 0) return "callee-saved not restored";
    }
    return NULL;
}

static bool supported(const decoded_inst_t *d) {
    switch (d->opcode) {
    case OP_ADD: case OP_SUB: case OP_XOR: case OP_OR: case OP_AND:
    case OP_SLL: case OP_SRL: case OP_SRA: case OP_SLT: case OP_SLTU:
    case OP_MUL: case OP_MULH: case OP_MULHU: case OP_DIV: case OP_REM:
    case OP_SEQ: case OP_SNE: case OP_SGT: case OP_SGTU: case OP_SLE: case OP_SLEU:
    case OP_SGE: case OP_SGEU:
    case OP_ADDI: case OP_ORI: case OP_ANDI: case OP_XORI: case OP_SLLI: case OP_SRLI:
    case OP_SRAI: case OP_SLTI: case OP_SLTIU: case OP_LUI:
    case OP_LDB: case OP_LDH: case OP_LDW: case OP_LDBU: case OP_LDHU:
    case OP_STB: case OP_STH: case OP_STW:
    case OP_JAL: case OP_JALR:
    case OP_BEQ: case OP_BNE: case OP_BLT: case OP_BGE: case OP_BLTU: case OP_BGEU:
    case OP_NOP:
        return true;
    }
    if (fp_op(d->opcode))   // a pair from r31 would read past the register file
        return !(fp_pair_in(d->opcode) && (d->rs1 == 31 || (fp_binary(d->opcode) && d->rs2 == 31)));
    return false;
}

static const char *analyse(fn_t *fn);

// The loader's view of the program, for conforming()
static struct {
    dbt_cpu_state_t *cpu;
    const uint32_t *starts; uint32_t ns;
    const uint32_t *ptrs; uint32_t nptrs;
    int8_t *conf;                       // per start: -1 not yet, 0 no, 1 keeps the convention
    bool *tiered;                       // per start: will be translated (direct calls go to it)
    void **code;                        // per start: where it was
    struct { uint32_t *site; uint32_t target; uint32_t op; } *bl; int nbl;   // the BLs and Bs to patch
    uint64_t (*finish)(uint32_t pc, uint32_t sp);   // a direct callee went back to the blocks
    uint32_t *args;                     // per start: the arguments its register entry takes
    void **inner;                       // per start: its register entry
} ld;

static int start_index(uint32_t addr) {
    uint32_t lo = 0, hi = ld.ns;
    while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ld.starts[m] < addr) lo = m + 1; else hi = m; }
    return lo < ld.ns && ld.starts[lo] == addr ? (int)lo : -1;
}

// Where a call to addr arrives: through the linker's stubs (lui rX / addi
// rX / jalr r0, rX).  What each sets is told in rd and v, up to 4
static uint32_t through_stubs(const dbt_cpu_state_t *cpu, uint32_t addr, int *n, uint32_t *rd, uint32_t *v) {
    *n = 0;
    while (*n < 4) {
        if ((addr & 3) || addr > cpu->code_limit || cpu->code_limit - addr < 12) break;
        const uint32_t *w = (const uint32_t *)(cpu->mem_base + addr);
        if ((w[0] & 0x7F) != OP_LUI) break;                 // the common case, cheaply
        decoded_inst_t a = decode_instruction(w[0]), b = decode_instruction(w[1]), c = decode_instruction(w[2]);
        if (a.opcode != OP_LUI || b.opcode != OP_ADDI || c.opcode != OP_JALR) break;
        if (a.rd == 0 || b.rd != a.rd || b.rs1 != a.rd || c.rd != 0 || c.rs1 != a.rd) break;
        rd[*n] = a.rd;
        v[(*n)++] = (uint32_t)a.imm + (uint32_t)b.imm;
        addr = (uint32_t)a.imm + (uint32_t)b.imm + (uint32_t)c.imm;
    }
    return addr;
}

static uint32_t fn_end(uint32_t addr) {
    uint32_t lo = 0, hi = ld.ns;
    while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ld.starts[m] <= addr) lo = m + 1; else hi = m; }
    return lo < ld.ns ? ld.starts[lo] : ld.cpu->code_limit;
}

static void fn_init(fn_t *fn, uint32_t addr) {
    fn->cpu = ld.cpu;
    fn->start = addr;
    fn->n = (int)((fn_end(addr) - addr) / 4);
    fn->ptrs = ld.ptrs; fn->nptrs = ld.nptrs;
    fn->f = calloc(fn->n > 0 ? fn->n : 1, sizeof(fi_t));
    fn->st = calloc(fn->n > 0 ? fn->n : 1, sizeof(sst_t));
    fn->orph = calloc(fn->n > 0 ? fn->n : 1, sizeof(int));
    for (int i = 0; i < fn->n; i++) {
        fn->f[i].pc = addr + 4u * i;
        fn->f[i].in = decode_instruction(*(uint32_t *)(ld.cpu->mem_base + fn->f[i].pc));
    }
}
static void fn_free(fn_t *fn) { free(fn->f); free(fn->st); free(fn->orph); }

// Does the function at addr keep the calling convention, by its shape?
// A call to one that may not is made exactly (plan).  A stub of the
// linker's -- lui rX / addi rX / jalr r0, rX, with rX a register a call
// clobbers anyway -- is followed to where it goes, as tier_call follows
// it.  A hooked routine keeps the convention by its hook's contract, and
// memcpy and its kind by the DBT's native ones (tier_native).
static bool conforming(uint32_t addr) {
    const dbt_cpu_state_t *cpu = ld.cpu;
    int nstub; uint32_t rd[4], v[4];
    addr = through_stubs(cpu, addr, &nstub, rd, v);
    for (int k = 0; k < nstub; k++) if (!(CALLDEF & BIT(rd[k]))) return false;
    if (dbt_hook_at(cpu, addr) >= 0) return true;
    if (cpu->intrinsics_enabled && (addr == cpu->intrinsic_memcpy || addr == cpu->intrinsic_memmove ||
                                    addr == cpu->intrinsic_memset || addr == cpu->intrinsic_memcmp))
        return true;
    uint32_t lo = 0, hi = ld.ns;
    while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ld.starts[m] < addr) lo = m + 1; else hi = m; }
    if (lo >= ld.ns || ld.starts[lo] != addr) return false;
    if (ld.conf[lo] < 0) {
        fn_t c = { .shape_only = true };
        fn_init(&c, addr);
        ld.conf[lo] = c.n > 0 && analyse(&c) == NULL;
        fn_free(&c);
    }
    return ld.conf[lo] == 1;
}

static const char *analyse(fn_t *fn) {
    int n = fn->n;
    // successors
    for (int i = 0; i < n; i++) {
        fi_t *x = &fn->f[i];
        const decoded_inst_t *d = &x->in;
        if (!fn->shape_only && !supported(d)) return "an instruction the tier does not take";
        if (!fn->shape_only && d->opcode == OP_JAL && fn->nnocall) {
            int ns; uint32_t rd[4], v[4], t = through_stubs(fn->cpu, x->pc + d->imm, &ns, rd, v);
            for (int k = 0; k < fn->nnocall; k++)
                if (t == fn->nocall[k]) return "calls setjmp";
        }
        x->nsucc = 0;
        x->succ = x->s2;
        int nxt = i + 1 < n ? i + 1 : -1;
        if (is_branch(d->opcode)) {
            uint32_t t = x->pc + 4 + d->imm;            // branches are relative to pc + 4, jumps to pc
            if (t < fn->start || t >= fn->start + 4u * n || (t & 3)) return "branch leaves";
            if (nxt >= 0) x->succ[x->nsucc++] = nxt;
            x->succ[x->nsucc++] = (int)((t - fn->start) / 4);
        } else if (d->opcode == OP_JAL && d->rd == 0) {
            uint32_t t = x->pc + d->imm;
            if (t >= fn->start && t < fn->start + 4u * n && !(t & 3)) x->succ[x->nsucc++] = (int)((t - fn->start) / 4);
        } else if (d->opcode == OP_JALR && d->rd == 0) {
            // a return or an indirect tail call (shape.py's table jumps refused)
        } else if (nxt >= 0) {
            x->succ[x->nsucc++] = nxt;
        } else if ((d->opcode == OP_JAL || d->opcode == OP_JALR) && d->rd == 31) {
            fn->end_call = true;            // a call to one that never returns, as a rule
        } else if (!(d->opcode == OP_JAL && d->rd == 0)) {
            return "falls off the end";
        }
    }
    // indirect jumps with orphans are table jumps: refused
    bool *reached = calloc(n, 1);
    reached[0] = true;
    bool ijump = false;
    for (int i = 0; i < n; i++) {
        for (int k = 0; k < fn->f[i].nsucc; k++) reached[fn->f[i].succ[k]] = true;
        const decoded_inst_t *d = &fn->f[i].in;
        if (d->opcode == OP_JALR && d->rd == 0 && !(d->rs1 == 31 && d->imm == 0)) ijump = true;
    }
    // a table jump's targets: what nothing else reaches (shape.py's rule),
    // and what a word in rodata points to, as the lifter finds tables
    fn->norph = 0;
    if (ijump) {
        uint32_t lo = 0, hi = fn->nptrs;
        while (lo < hi) { uint32_t m = (lo + hi) / 2; if (fn->ptrs[m] < fn->start) lo = m + 1; else hi = m; }
        for (uint32_t k = lo; k < fn->nptrs && fn->ptrs[k] < fn->start + 4u * n; k++) {
            int t = (int)((fn->ptrs[k] - fn->start) / 4);
            if (!(fn->ptrs[k] & 3) && !reached[t]) { reached[t] = true; fn->orph[fn->norph++] = t; }
            else if (!(fn->ptrs[k] & 3)) {
                bool seen = false;
                for (int j = 0; j < fn->norph && !seen; j++) seen = fn->orph[j] == t;
                if (!seen) fn->orph[fn->norph++] = t;
            }
        }
        for (int i = 0; i < n; i++) if (!reached[i]) fn->orph[fn->norph++] = i;
    }
    free(reached);
    fn->tjump = ijump && fn->norph > 0;
    if (fn->tjump)
        for (int i = 0; i < n; i++) {
            const decoded_inst_t *d = &fn->f[i].in;
            if (d->opcode == OP_JALR && d->rd == 0 && !(d->rs1 == 31 && d->imm == 0)) {
                fn->f[i].succ = fn->orph; fn->f[i].nsucc = fn->norph;
            }
        }

    // dataflow to a fixed point
    sst_t *st = fn->st;
    memset(st, 0, sizeof(sst_t) * n);
    st[0].set = true; st[0].O = CSMASK;
    int *work = malloc(sizeof(int) * (n + 1)), nw = 0;
    bool *inw = calloc(n, 1);
    work[nw++] = 0; inw[0] = true;
    sst_t out;
    while (nw) {
        int i = work[--nw]; inw[i] = false;
        const char *why = step(fn, i, &st[i], &out);
        if (why) { free(work); free(inw); return why; }
        for (int k = 0; k < fn->f[i].nsucc; k++) {
            int s = fn->f[i].succ[k];
            if (!st[s].set) { st[s] = out; st[s].set = true; }
            else {
                sst_t m = st[s];
                merge(&m, &out);
                if (same(&m, &st[s])) continue;
                st[s] = m;
            }
            if (!inw[s]) { work[nw++] = s; inw[s] = true; }
        }
    }
    free(work); free(inw);
    // final pass with the converged states: kinds and frame offsets
    for (int i = 0; i < n; i++) {
        if (!st[i].set) continue;
        if (st[i].spx) return "sp not constant";
        const char *why = step(fn, i, &st[i], &out);
        if (why) return why;
    }
    if (!st[0].set) return "empty";
    fn->f[0].frame = false;              // checked by itself: a deopt cannot go back to the entry
    return NULL;
}

// ---------------------------------------------------------------------------
// What is dropped, what is live, what differs from cr
// ---------------------------------------------------------------------------

// plan, in three: what does not depend on the callees' arguments (which
// saves are dropped, which calls are exact or direct, what may differ from
// cr); uses and liveness, which do; and what follows from liveness
static void plan_flow(fn_t *fn) {
    int n = fn->n;
    fi_t *f = fn->f;
    // a save slot is dropped when nothing but its restores reads it
    for (int i = 0; i < n; i++) f[i].drop = false;
    if (!fn->keep_saves) {
        // the frame's loads other than restores, once
        int *ld_ = malloc((n ? n : 1) * sizeof(int)), nl = 0;
        for (int j = 0; j < n; j++)
            if (fn->st[j].set && f[j].frame && is_load(f[j].in.opcode) && f[j].kind != K_RESTORE) ld_[nl++] = j;
        for (int i = 0; i < n; i++) {
            if (!fn->st[i].set || f[i].kind != K_SAVE) continue;
            int32_t s = f[i].eoff;
            bool read = false;
            for (int q = 0; q < nl && !read; q++) {
                int j = ld_[q];
                if (f[j].eoff < s + 4 && s < f[j].eoff + msize(f[j].in.opcode)) read = true;
            }
            if (!read) f[i].drop = true;
        }
        free(ld_);
    }
    for (int i = 0; i < n; i++)
        if (fn->st[i].set && f[i].kind == K_RESTORE) f[i].drop = true;   // read from cr instead
    // which calls are exact: to what may not keep the convention (the
    // kit's division helpers answer in r11 and r12).  A call through a
    // pointer is C's, which keeps it: the compiler that made the call
    // took it for granted, as it does for a direct call
    fn->has_exact = false;
    for (int i = 0; i < n; i++) {
        f[i].exact = false;
        if (!fn->st[i].set || f[i].kind != K_CALL) continue;
        f[i].exact = f[i].in.opcode == OP_JALR ? !ft_entries : !conforming(f[i].pc + f[i].in.imm);
        if (f[i].exact) fn->has_exact = true;
    }
    fn->has_direct = false;
    for (int i = 0; i < n; i++) {
        f[i].direct = false;
        if (!fn->st[i].set || f[i].kind != K_CALL || f[i].exact || !ld.tiered) continue;
        int k = start_index(f[i].pc + f[i].in.imm);
        f[i].direct = k >= 0 && ld.tiered[k];
        if (f[i].direct) fn->has_direct = true;
    }
    for (int i = 0; i < n; i++) {
        f[i].callee = -1;
        if (f[i].direct) f[i].callee = start_index(f[i].pc + f[i].in.imm);
        else if (fn->st[i].set && f[i].kind == K_TAIL && f[i].in.opcode == OP_JAL && ld.tiered) {
            int k = start_index(f[i].pc + f[i].in.imm);
            if (k >= 0 && ld.tiered[k]) f[i].callee = k;
        }
    }
    for (int i = 0; i < n; i++) {   // a call through a pointer may be a BLR (tier_pointer_call)
        f[i].dual = fn->st[i].set && f[i].kind == K_CALL && f[i].in.opcode == OP_JALR && ft_entries;
        // and under S32_FTIER=jit, a call to a function a later wave may
        // translate (tier_later_call)
        if (fn->st[i].set && f[i].kind == K_CALL && f[i].in.opcode == OP_JAL && !f[i].exact && !f[i].direct &&
            ft_jit_done && ft_entries) {
            int k = start_index(f[i].pc + f[i].in.imm);
            f[i].dual = k >= 0 && !ft_jit_done[k];
        }
        if (f[i].dual) fn->has_direct = true;
    }
    // dirty: may differ from cr (forward, union)
    uint32_t *dout = calloc(n, sizeof(uint32_t));
    bool changed = true;
    for (int i = 0; i < n; i++) f[i].dirty_in = 0;
    if (n) f[0].dirty_in = ARGMASK | BIT(29);   // the register entry: arguments and sp in host registers
    fn->has_calls = false;
    while (changed) {
        changed = false;
        for (int i = 0; i < n; i++) {
            if (!fn->st[i].set) continue;
            const decoded_inst_t *d = &f[i].in;
            uint32_t o = f[i].dirty_in;
            if (f[i].kind == K_CALL && f[i].dual) {
                // either way: what may differ stays so, r1, r2 and sp come
                // back in registers or from the frame
                o &= ~CALLDEF; o |= BIT(1) | BIT(2) | BIT(29) | BIT(31); fn->has_calls = true;
            }
            else if (f[i].kind == K_CALL && f[i].exact) {
                // cr is the truth after it, callee-saved registers too
                o &= ~(CALLDEF | BIT(29) | CSMASK); o |= BIT(31); fn->has_calls = true;
            }
            else if (f[i].kind == K_CALL && f[i].callee >= 0) {
                // to a register entry: r1 and r2 come back in registers,
                // and sp from the frame (the callee may have left its own in cr)
                o &= ~CALLDEF; o |= BIT(1) | BIT(2) | BIT(29) | BIT(31); fn->has_calls = true;
            }
            else if (f[i].kind == K_CALL) { o &= ~(CALLDEF | BIT(29)); o |= BIT(31); fn->has_calls = true; }
            else if (f[i].kind == K_RESTORE && fn->has_exact) o |= BIT(d->rd);   // from the entry copy
            else if (f[i].kind == K_RESTORE) o &= ~BIT(d->rd);
            else if (f[i].kind != K_TAIL && f[i].kind != K_RET && f[i].kind != K_TJUMP) o |= defs_of(d);
            if (f[i].kind == K_TAIL) fn->has_calls = true;
            dout[i] = o;
            for (int k = 0; k < f[i].nsucc; k++) {
                int s = f[i].succ[k];
                if ((f[s].dirty_in | o) != f[s].dirty_in) { f[s].dirty_in |= o; changed = true; }
            }
        }
    }
    free(dout);
}

static void plan_live(fn_t *fn) {
    int n = fn->n;
    fi_t *f = fn->f;
    bool changed;
    // use and def
    for (int i = 0; i < n; i++) {
        fi_t *x = &f[i];
        const decoded_inst_t *d = &x->in;
        uint32_t u = 0, df = 0;
        switch (x->kind) {
        case K_CALL:
            // an exact call hands over every register that differs, and
            // takes back the callee-saved ones it wants
            u = (x->exact ? ~0u : ((x->callee >= 0 ? ld.args[x->callee] : ARGMASK) | BIT(29))) & x->dirty_in;
            if (d->opcode == OP_JALR) u |= BIT(d->rs1);
            df = CALLDEF | (x->exact ? CSMASK & ~BIT(31) : 0) | (x->callee >= 0 || x->dual ? BIT(29) : 0);
            break;
        case K_TAIL:
            u = ((x->callee >= 0 ? ld.args[x->callee] : ARGMASK) | BIT(29) | (fn->has_exact ? CSMASK : 0)) & x->dirty_in;
            if (d->opcode == OP_JALR) u |= BIT(d->rs1);
            break;
        case K_RET:
            u = (BIT(1) | BIT(2) | (fn->has_exact ? CSMASK : 0)) & x->dirty_in;
            break;
        case K_TJUMP:
            u = BIT(d->rs1);                // and all the function touches: below
            break;
        default:
            if (x->kind == K_RESTORE) { df = BIT(d->rd); break; }
            if (is_store(d->opcode)) { if (!x->drop) u = BIT(d->rs1) | BIT(d->rs2); break; }
            if (d->opcode == OP_JAL) break;
            if (fp_op(d->opcode)) { u = fp_uses(d); df = defs_of(d); break; }
            if (d->format == FMT_R) u = BIT(d->rs1) | BIT(d->rs2);
            else if (d->format == FMT_I || d->format == FMT_B) u = BIT(d->rs1) | (d->format == FMT_B ? BIT(d->rs2) : 0);
            if (writes_rd(d)) df = BIT(d->rd);
        }
        x->use = u & ~1u;
        x->def = df & ~1u;
        x->live_in = x->live_out = 0;
    }
    // a target not in a table goes back to the blocks with all the
    // function reads or writes: valid in host registers at the jump.  And
    // the arguments and sp: code past the jump may read an argument this
    // function never does, and a caller passes them in registers only to
    // an entry that takes them (DBT-36)
    uint32_t touched = ARGMASK | BIT(29);
    for (int i = 0; i < n; i++) if (fn->st[i].set) touched |= f[i].use | f[i].def;
    for (int i = 0; i < n; i++) if (fn->st[i].set && f[i].kind == K_TJUMP) f[i].use |= touched;
    // what a call at the end leaves for the blocks: whatever the function
    // writes, and the arguments and sp, as at a jump
    fn->end_uses = ARGMASK | BIT(29);
    for (int i = 0; i < n; i++) if (fn->st[i].set) fn->end_uses |= f[i].def;
    // liveness (backward)
    changed = true;
    while (changed) {
        changed = false;
        for (int i = n - 1; i >= 0; i--) {
            if (!fn->st[i].set) continue;
            fi_t *x = &f[i];
            uint32_t lo = 0;
            for (int k = 0; k < x->nsucc; k++) lo |= f[x->succ[k]].live_in;
            if (i == n - 1 && fn->end_call) lo = fn->end_uses;
            uint32_t li = x->use | (lo & ~x->def);
            if (lo != x->live_out || li != x->live_in) { x->live_out = lo; x->live_in = li; changed = true; }
        }
    }
}

static void plan_rest(fn_t *fn) {
    int n = fn->n;
    fi_t *f = fn->f;
    // a set whose result only the next instruction, a branch on it
    // against zero, reads, and which nothing else reaches: fused
    int *npred = calloc(n, sizeof(int));
    if (n) npred[0] = 1;
    for (int i = 0; i < n; i++)
        if (fn->st[i].set) for (int k = 0; k < f[i].nsucc; k++) npred[f[i].succ[k]]++;
    for (int j = 0; j < fn->norph; j++) npred[fn->orph[j]] += 2;
    for (int i = 0; i < n; i++) f[i].fuse = f[i].fused = false;
    for (int i = 0; i + 1 < n; i++) {
        fi_t *x = &f[i], *y = &f[i + 1];
        uint8_t op = x->in.opcode, bo = y->in.opcode;
        bool set = op == OP_SLT || op == OP_SLTU || op == OP_SEQ || op == OP_SNE || op == OP_SGT || op == OP_SGTU ||
                   op == OP_SLE || op == OP_SLEU || op == OP_SGE || op == OP_SGEU || op == OP_SLTI || op == OP_SLTIU;
        if (!set || !fn->st[i].set || !fn->st[i + 1].set || x->kind != K_NONE || npred[i + 1] != 1) continue;
        if (x->nsucc != 1 || x->succ[0] != i + 1 || (bo != OP_BEQ && bo != OP_BNE)) continue;
        int rd = x->in.rd;
        if (rd == 0) continue;
        bool on = (y->in.rs1 == rd && y->in.rs2 == 0) || (y->in.rs2 == rd && y->in.rs1 == 0);
        if (!on || (y->live_out & BIT(rd))) continue;
        x->fuse = y->fused = true;
    }
    free(npred);
    // the entry values kept in the frame: what is restored, or saved
    fn->Z = fn->has_direct ? BIT(31) : 0;
    if (fn->has_exact)
        for (int i = 0; i < n; i++) {
            if (!fn->st[i].set) continue;
            if (f[i].kind == K_RESTORE) fn->Z |= BIT(f[i].in.rd);
            if (f[i].kind == K_SAVE && f[i].drop) fn->Z |= BIT(f[i].in.rs2);
        }
    // the frame's extent, checked before the first frame access on each
    // path (a must-analysis: checked on every way in)
    bool *ck = malloc(n);
    for (int i = 0; i < n; i++) ck[i] = i != 0;
    bool changed = true;
    while (changed) {
        changed = false;
        for (int i = 0; i < n; i++) {
            if (!fn->st[i].set) continue;
            bool out = ck[i] || f[i].frame;   // dropped ones too: they would fault where the program does
            for (int k = 0; k < f[i].nsucc; k++) {
                int s = f[i].succ[k];
                if (ck[s] && !out) { ck[s] = false; changed = true; }
            }
        }
    }
    for (int i = 0; i < n; i++) f[i].fchk = fn->st[i].set && f[i].frame && !ck[i];
    free(ck);
    fn->frame_check = false;
    fn->fmin = INT32_MAX; fn->fmax = INT32_MIN;
    for (int i = 0; i < n; i++) {
        if (!fn->st[i].set || !f[i].frame) continue;
        int sz = msize(f[i].in.opcode);
        if (f[i].eoff < fn->fmin) fn->fmin = f[i].eoff;
        if (f[i].eoff + sz > fn->fmax) fn->fmax = f[i].eoff + sz;
        fn->frame_check = true;
    }
}

// ---------------------------------------------------------------------------
// Host registers
// ---------------------------------------------------------------------------

static const int CS_POOL[] = { 19, 22, 23, 24, 25, 26, 27, 28 };
static const int CL_POOL[] = { 9, 10, 11, 12, 13, 14, 15, 1, 2, 3, 4, 5, 6, 7 };
#define T0 16
#define T1 17
#define T2 8

static void allocate(fn_t *fn) {
    // a use counts 8 times for each loop it is in (a backward edge from j
    // to h <= j makes a loop of h..j; near enough for compiled code)
    int n = fn->n;
    int *depth = calloc(n, sizeof(int));
    for (int j = 0; j < n; j++) {
        if (!fn->st[j].set) continue;
        for (int k = 0; k < fn->f[j].nsucc; k++) {
            int h = fn->f[j].succ[k];
            if (h <= j) for (int m = h; m <= j; m++) depth[m]++;
        }
    }
    uint32_t across = 0, used = 0;
    uint64_t weight[32] = {0};
    for (int i = 0; i < n; i++) {
        fi_t *x = &fn->f[i];
        if (!fn->st[i].set) continue;
        if (x->kind == K_CALL) across |= x->live_out & ~x->def;
        uint32_t m = x->use | x->def | x->live_in;
        used |= m;
        uint64_t w = 1ull << (3 * (depth[i] < 6 ? depth[i] : 6));
        for (int r = 1; r < 32; r++) if ((x->use | x->def) & BIT(r)) weight[r] += w;
    }
    free(depth);
    used &= ~1u;
    for (int r = 0; r < 32; r++) { fn->host[r] = -1; fn->slot[r] = -1; fn->hslot[r] = -1; }
    const int NCS = 8, NCL = (int)(sizeof CL_POOL / sizeof CL_POOL[0]);
    int ncs = 0, ncl = 0, nslot = 0;
    uint32_t cl_taken = 0;
    // the heaviest first: across calls a callee-saved host register if one
    // is left, else a caller-saved one kept in the frame around the calls;
    // otherwise a caller-saved one first
    for (;;) {
        int best = -1;
        for (int r = 1; r < 32; r++)
            if ((used & BIT(r)) && fn->host[r] < 0 && fn->slot[r] < 0 && (best < 0 || weight[r] > weight[best]))
                best = r;
        if (best < 0) break;
        bool acr = across & BIT(best);
        if (acr && ncs < NCS) fn->host[best] = CS_POOL[ncs++];
        else if (ncl < NCL) {
            // where the value arrives or leaves if that is free: an argument
            // in w1-w7 at the register entry and at a call, r1 and r2 in w1
            // and w2 at a return; else the next in the pool
            int want = best >= 4 && best <= 10 ? best - 3 : best <= 2 ? best : -1;
            int h = -1;
            if (want >= 0 && !(cl_taken & BIT(want))) h = want;
            for (int k = 0; h < 0 && k < NCL; k++) if (!(cl_taken & BIT(CL_POOL[k]))) h = CL_POOL[k];
            cl_taken |= BIT(h); ncl++;
            fn->host[best] = h;
            if (acr) fn->hslot[best] = 4 * nslot++;
        }
        else if (ncs < NCS) fn->host[best] = CS_POOL[ncs++];
        else fn->slot[best] = 4 * nslot++;
    }
    for (int r = 0; r < 32; r++) fn->eslot[r] = (fn->Z & BIT(r)) ? 4 * nslot++ : -1;
    fn->dslot = fn->has_direct ? 4 * nslot++ : -1;
    fn->frame_bytes = (nslot * 4 + 15) & ~15;
}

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
    emit_add_x64_imm(e, 29, 31, 0);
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
static bool ft_guarded;
typedef struct { uintptr_t host; uint32_t pc; uint8_t reg; } acc_t;
static acc_t *ft_acc; static size_t ft_nacc, ft_cacc;

static void mark_access(gen_t *g, int i, int a) {
    if (!ft_guarded) return;
    if (ft_nacc == ft_cacc) {
        ft_cacc = ft_cacc ? 2 * ft_cacc : 4096;
        ft_acc = realloc(ft_acc, ft_cacc * sizeof(acc_t));
    }
    ft_acc[ft_nacc++] = (acc_t){ (uintptr_t)(g->e.buf + emit_offset(&g->e)), g->fn->f[i].pc, (uint8_t)a };
}

bool dbt_ftier_where(uintptr_t host_pc, const uint64_t *x, uint32_t *pc, uint32_t *addr) {
    size_t lo = 0, hi = ft_nacc;
    while (lo < hi) { size_t m = (lo + hi) / 2; if (ft_acc[m].host < host_pc) lo = m + 1; else hi = m; }
    if (lo >= ft_nacc || ft_acc[lo].host != host_pc) return false;
    *pc = ft_acc[lo].pc;
    *addr = (uint32_t)x[ft_acc[lo].reg];
    return true;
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
        uint32_t lim = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
        if (lim) {
            if (lim < 4096) emit_cmp_w32_imm(e, a, lim);
            else { emit_mov_w32_imm32(e, T1, lim); emit_cmp_w32_w32(e, a, T1); }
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
static void tier_bl(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    emit_ldr_w32_imm(e, T0, 20, TIER_LR);
    emit_str_w32_imm(e, T0, 20, CR(31));
    keep_sp(g, x);
}
static void keep_sp(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    fn_t *fn = g->fn;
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
    call_args(g, x, ld.args[x->callee]);
    ld.bl = realloc(ld.bl, (ld.nbl + 1) * sizeof(*ld.bl));
    ld.bl[ld.nbl].site = (uint32_t *)(e->buf + emit_offset(e));
    ld.bl[ld.nbl].op = 0x94000000u;
    ld.bl[ld.nbl++].target = x->pc + x->in.imm;
    emit_inst(e, 0x94000000u);                  // bl callee (patched)
    size_t done = emit_offset(e);
    emit_cbz_w32(e, 0, 0);
    emit_ldr_w32_imm(e, 1, 31, fn->dslot);
    call_host(g, (void *)ld.finish);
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
    if (L & BIT(29)) { int h = dst(g, 29, T0); emit_ldr_w32_imm(e, h, 31, fn->dslot); fin(g, 29, h); }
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
    uint32_t target = x->pc + (uint32_t)x->in.imm;
    uint32_t L = x->live_out;
    keep_sp(g, x);
    emit_mov_x64_imm64(e, T2, (uint64_t)(uintptr_t)&ft_entries[target / 4]);
    emit_ldr_w32_imm(e, T1, T2, 0);
    size_t s1 = emit_offset(e); emit_cbz_w32(e, T1, 0);
    emit_mov_x64_imm64(e, T2, (uint64_t)(uintptr_t)ft_buf);
    emit_inst(e, 0x8B000000u | (T1 << 16) | (T2 << 5) | T1);   // add x17, x8, x17
    emit_ldr_w32_imm(e, T0, 20, TIER_LR);
    emit_str_w32_imm(e, T0, 20, CR(31));
    call_args(g, x, ARGMASK);
    emit_inst(e, 0xD63F0000u | (T1 << 5));          // blr x17
    size_t done = emit_offset(e);
    emit_cbz_w32(e, 0, 0);
    emit_ldr_w32_imm(e, 1, 31, fn->dslot);
    call_host(g, (void *)ld.finish);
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
    call_host(g, (void *)ft_callout);
    if (L & BIT(2)) { int h = dst(g, 2, T0); emit_lsr_x64_imm(e, h, 0, 32); fin(g, 2, h); }
    if (L & BIT(1)) { int h = dst(g, 1, T0); emit_mov_w32_w32(e, h, 0); fin(g, 1, h); }
    patch(g, join, emit_offset(e), 0);
    if (L & BIT(29)) { int h = dst(g, 29, T0); emit_ldr_w32_imm(e, h, 31, fn->dslot); fin(g, 29, h); }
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
    emit_mov_x64_imm64(e, T2, (uint64_t)(uintptr_t)ft_entries);
    emit_ldr_w32_reg_uxtw(e, T1, T2, 0);
    size_t s3 = emit_offset(e); emit_cbz_w32(e, T1, 0);
    emit_mov_x64_imm64(e, T2, (uint64_t)(uintptr_t)ft_buf);
    emit_inst(e, 0x8B000000u | (T1 << 16) | (T2 << 5) | T1);   // add x17, x8, x17
    emit_ldr_w32_imm(e, T0, 20, TIER_LR);           // the level's sentinel in lr
    emit_str_w32_imm(e, T0, 20, CR(31));
    call_args(g, x, ARGMASK);
    emit_inst(e, 0xD63F0000u | (T1 << 5));          // blr x17
    size_t done = emit_offset(e);
    emit_cbz_w32(e, 0, 0);
    emit_ldr_w32_imm(e, 1, 31, fn->dslot);
    call_host(g, (void *)ld.finish);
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
    call_host(g, (void *)ft_callout);
    if (L & BIT(2)) { int h = dst(g, 2, T0); emit_lsr_x64_imm(e, h, 0, 32); fin(g, 2, h); }
    if (L & BIT(1)) { int h = dst(g, 1, T0); emit_mov_w32_w32(e, h, 0); fin(g, 1, h); }
    patch(g, join, emit_offset(e), 0);
    if (L & BIT(29)) { int h = dst(g, 29, T0); emit_ldr_w32_imm(e, h, 31, fn->dslot); fin(g, 29, h); }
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
    call_host(g, (void *)ft_callout);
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
// fault.  cr is left as the call out leaves it: the arguments and sp
// stored, a linker stub's register set as the stub sets it, the results
// in it (what follows reads the registers a call makes clean from cr).
static bool tier_known_call(gen_t *g, const fi_t *x) {
    fn_t *fn = g->fn;
    emit_ctx_t *e = &g->e;
    dbt_cpu_state_t *cpu = fn->cpu;
    uint32_t stub_rd[4], stub_v[4];
    int nstub;
    uint32_t t = through_stubs(cpu, x->pc + x->in.imm, &nstub, stub_rd, stub_v);
    int hk = dbt_hook_at(cpu, t);
    const char *name = hk >= 0 ? dbt_hook_name(cpu, hk) : NULL;
    int div = !name ? 0 : !strcmp(name, "__udivdi3") ? 1 : !strcmp(name, "__umoddi3") ? 2 :
              !strcmp(name, "__divdi3") ? 3 : !strcmp(name, "__moddi3") ? 4 : 0;
    bool mem = ft_native && cpu->intrinsics_enabled &&
               (t == cpu->intrinsic_memcpy || t == cpu->intrinsic_memmove || t == cpu->intrinsic_memset ||
                t == cpu->intrinsic_memcmp);
    if (!div && !mem) return false;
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
    mv_t m[4] = { val(g, x, 3, 1), val(g, x, 4, 2), val(g, x, 5, 3), val(g, x, 29, 4) };
    pmove(g, m, 4);
    emit_mov_w32_imm32(e, 0, t);
    call_host(g, (void *)ft_native);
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

// A set and the branch on it after it (plan): the compare, and a branch
// on its condition, or the opposite one for BEQ
static void emit_fused(gen_t *g, int i) {
    fn_t *fn = g->fn;
    const decoded_inst_t *d = &fn->f[i].in;
    const fi_t *y = &fn->f[i + 1];
    emit_ctx_t *e = &g->e;
    a64_cond_t c;
    if (d->opcode == OP_SLTI || d->opcode == OP_SLTIU) {
        int a = srcz(g, d->rs1, T0);
        if (d->imm >= 0) emit_cmp_w32_imm(e, a, (uint32_t)d->imm);
        else emit_cmn_w32_imm(e, a, (uint32_t)-d->imm);
        c = d->opcode == OP_SLTI ? COND_LT : COND_LO;
    } else {
        emit_cmp_w32_w32(e, src(g, d->rs1, T0), src(g, d->rs2, T1));
        c = setcond(d->opcode);
    }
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
    if (x->fused) return true;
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
        uint32_t passed = x->callee >= 0 ? ld.args[x->callee] | BIT(29) : 0;   // in host registers
        store_cr(g, x->use & ~passed & ~(x->in.opcode == OP_JALR ? BIT(d->rs1) & ~x->dirty_in : 0));
        if (x->kind == K_TAIL && x->callee >= 0) {
            // to a function of this tier: a host branch to its register
            // entry after the epilogue, and it returns to this one's caller.
            // lr is the entry's, in cr, and a million tail calls take no
            // host stack.
            call_args(g, x, ld.args[x->callee]);
            epilogue_pop(g);
            ld.bl = realloc(ld.bl, (ld.nbl + 1) * sizeof(*ld.bl));
            ld.bl[ld.nbl].site = (uint32_t *)(e->buf + emit_offset(e));
            ld.bl[ld.nbl].op = 0x14000000u;
            ld.bl[ld.nbl++].target = x->pc + d->imm;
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
        if (x->kind == K_TAIL) {
            // through a pointer to a function of this tier: a host branch
            // to its register entry after the epilogue.  Otherwise back to
            // the caller with the callee's address.
            if (op == OP_JALR && ft_entries) {
                emit_mov_w32_imm32(e, T1, fn->cpu->code_limit);
                emit_cmp_w32_w32(e, 0, T1);
                size_t s1 = emit_offset(e); emit_b_cond(e, COND_HS, 0);
                emit_inst(e, 0x72000400u | (0 << 5) | 31);  // tst w0, #3
                size_t s2 = emit_offset(e); emit_b_cond(e, COND_NE, 0);
                emit_mov_x64_imm64(e, T2, (uint64_t)(uintptr_t)ft_entries);
                emit_ldr_w32_reg_uxtw(e, T1, T2, 0);
                size_t s3 = emit_offset(e); emit_cbz_w32(e, T1, 0);
                emit_mov_x64_imm64(e, T2, (uint64_t)(uintptr_t)ft_buf);
                emit_inst(e, 0x8B000000u | (T1 << 16) | (T2 << 5) | T1);   // add x17, x8, x17
                call_args(g, x, ARGMASK);
                epilogue_pop(g);
                emit_br(e, T1);
                size_t here = emit_offset(e);
                patch(g, s1, here, 1); patch(g, s2, here, 1); patch(g, s3, here, 1);
            }
            epilogue(g);
            return true;
        }
        // out through the DBT: a call through a pointer is tier_pointer_call
        call_out(g, x);
        return true;
    }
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
    const sst_t *s = &fn->st[idx];
    emit_ctx_t *e = &g->e;
    if (ft_trace) {
        // caller-saved host registers hold guest values: kept around the call
        for (int r = 0; r < 16; r += 2) emit_stp_x64_pre(e, r, r + 1, 31, -16);
        emit_mov_w32_imm32(e, 0, pc);
        emit_mov_w32_imm32(e, 1, x->kind == K_TJUMP ? 1 : pc != x->pc ? 2 : 0);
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

// ---------------------------------------------------------------------------
// The code buffer and the driver
// ---------------------------------------------------------------------------


static void *compile(fn_t *fn) {
    if (!ft_buf) {
        ft_buf = mmap(NULL, FT_BUF, PROT_READ | PROT_WRITE | PROT_EXEC, DBT_JIT_MMAP_FLAGS, -1, 0);
        if (ft_buf == MAP_FAILED) { ft_buf = NULL; return NULL; }
    }
    gen_t g = { .fn = fn };
    size_t nacc0 = ft_nacc;                         // what a failure takes back
    g.lab = calloc(fn->n, sizeof(size_t));
    dbt_jit_writable_begin();
    emit_init(&g.e, ft_buf + ft_used, FT_BUF - ft_used - FT_SPARE);
    emit_ctx_t *e = &g.e;
    uint32_t live = fn->f[0].live_in;
    int k0 = start_index(fn->start);
    fn->recv = k0 >= 0 && ld.args ? ld.args[k0] : live & ARGMASK;
    if (live & ARGMASK & ~fn->recv) {
        fprintf(stderr, "DBT: ftier: 0x%08X reads arguments its callers do not pass\n", fn->start);
        abort();
    }
    // The memory entry, fn(cr, mem), for the hook stub and calls through
    // pointers: the arguments from cr into the register entry, and r1, r2
    // and sp back into cr after it
    emit_stp_x64_pre(e, 29, 30, 31, -48);
    emit_add_x64_imm(e, 29, 31, 0);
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
        if (fn->f[i].fchk && !fn->cpu->bounds_checks_disabled) {
            // the frame, once: [entry sp + fmin, entry sp + fmax) within memory
            dbt_cpu_state_t *cpu = fn->cpu;
            int sp = src(&g, 29, T0);
            int64_t lo = (int64_t)fn->fmin - fn->st[i].sp, hi = (int64_t)fn->fmax - fn->st[i].sp;
            uint32_t lim = 0;
            if (cpu->wxorx_enabled) lim = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
            // [sp + lo, sp + hi), 64-bit: at or above lim, within memory, and
            // clear of the guard below the stack (there the blocks make the
            // saves, in order, and fault at the one they would).  First, in
            // line, the stack above the guard, where a frame almost always is.
            addx(&g.e, T1, sp, lo);
            addx(&g.e, T2, sp, hi);
            uint32_t base = ft_guard_hi > ft_guard_lo ? ft_guard_hi : lim;
            emit_mov_w32_imm32(&g.e, T0, base);
            emit_inst(&g.e, 0xEB00001Fu | (T0 << 16) | (T1 << 5));                   // cmp x17, x16
            size_t f1 = emit_offset(&g.e); emit_b_cond(&g.e, COND_LT, 0);
            emit_mov_w32_imm32(&g.e, T0, cpu->mem_size);
            emit_inst(&g.e, 0xEB00001Fu | (T0 << 16) | (T2 << 5));                   // cmp x8, x16
            size_t f2 = emit_offset(&g.e); emit_b_cond(&g.e, COND_GT, 0);
            size_t fok = emit_offset(&g.e); emit_b(&g.e, 0);
            patch(&g, f1, emit_offset(&g.e), 1); patch(&g, f2, emit_offset(&g.e), 1);
            emit_mov_x64_imm64(&g.e, T0, (uint64_t)lim);
            emit_inst(&g.e, 0xEB00001Fu | (T0 << 16) | (T1 << 5));                   // cmp x17, x16
            add_site(&g, i, -1); emit_b_cond(&g.e, COND_LT, 0);
            emit_mov_x64_imm64(&g.e, T0, (uint64_t)cpu->mem_size);
            emit_inst(&g.e, 0xEB00001Fu | (T0 << 16) | (T2 << 5));                   // cmp x8, x16
            add_site(&g, i, -1); emit_b_cond(&g.e, COND_GT, 0);
            if (ft_guard_hi > ft_guard_lo) {
                emit_mov_x64_imm64(&g.e, T0, (uint64_t)ft_guard_lo);
                emit_inst(&g.e, 0xEB00001Fu | (T0 << 16) | (T2 << 5));               // cmp x8, x16
                size_t skip = emit_offset(&g.e);
                emit_b_cond(&g.e, COND_LE, 0);                                     // ends below the guard
                emit_mov_x64_imm64(&g.e, T0, (uint64_t)ft_guard_hi);
                emit_inst(&g.e, 0xEB00001Fu | (T0 << 16) | (T1 << 5));               // cmp x17, x16
                add_site(&g, i, -1); emit_b_cond(&g.e, COND_LT, 0);
                patch(&g, skip, emit_offset(&g.e), 1);
            }
            patch(&g, fok, emit_offset(&g.e), 0);
        }
        ok = emit_inst_at(&g, i);
        if (!fn->st[i].set) continue;
        // falling into an instruction nothing reaches cannot happen: a
        // reached instruction's successors are reached
    }
    size_t body_end = emit_offset(&g.e);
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
    osr_t *osr = NULL; uint32_t *osr_pc = NULL; int nosr = 0;
    for (int i = 1; i < fn->n && ok && ft_lh; i++) {
        const sst_t *s = &fn->st[i];
        fi_t *x = &fn->f[i];
        if (!is_lh(x->pc) || !s->set || x->fused || s->spx) continue;
        uint32_t fix = x->dirty_in & CSMASK & ~s->O, need = fn->Z | fix;
        bool can = true;
        for (int r = 1; r < 32; r++)
            if ((need & BIT(r)) && !(s->O & BIT(r)) && !(s->sm & BIT(r))) can = false;
        if (!can) continue;
        size_t w = emit_offset(e);
        emit_stp_x64_pre(e, 29, 30, 31, -48);
        emit_add_x64_imm(e, 29, 31, 0);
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
        osr_pc = realloc(osr_pc, (nosr + 1) * sizeof(uint32_t));
        osr[nosr] = (osr_t){ (uint32_t)w, s->sp, fn->fmin, fn->fmax, fn->frame_check };
        osr_pc[nosr++] = x->pc;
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
            if (ft_nosr == ft_cosr) { ft_cosr = ft_cosr ? 2 * ft_cosr : 256; ft_osr = realloc(ft_osr, ft_cosr * sizeof(osr_t)); }
            osr[k].off += (uint32_t)(g.e.buf - ft_buf);
            ft_osr[ft_nosr++] = osr[k];
            ft_osr_at[osr_pc[k] / 4] = ft_nosr;
        }
        fn->nosr = nosr;
        ft_used += (emit_offset(&g.e) + 15) & ~(size_t)15;
        dbt_clear_icache(code, (uint8_t *)code + emit_offset(&g.e));
    } else ft_nacc = nacc0;
    dbt_jit_writable_end();
    free(g.lab); free(g.fix); free(g.site); free(g.tj); free(osr); free(osr_pc);
    return code;
}

// A register entry for a function that direct calls were promised and that
// could not be translated: its arguments and sp to cr, and back to the
// blocks at its start, as a function goes back partway
static void *entry_to_blocks(uint32_t addr, uint32_t args) {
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

static int cmp_u32(const void *a, const void *b) {
    uint32_t x = *(const uint32_t *)a, y = *(const uint32_t *)b;
    return x < y ? -1 : x > y;
}

// The second half of a load, and each wave of S32_FTIER=jit: the
// arguments each register entry takes, then each function translated and
// entered as a hook, then the direct calls patched.  The functions of
// earlier waves are where they were: their arguments are fixed.
typedef struct { fn_t fn; uint32_t addr; int k; char *label; } cand_t;
static void jit_translated(int k, int nosr);
static int ft_translate(dbt_cpu_state_t *cpu, cand_t *cand, int ncand, bool all, bool verbose) {
    int done = 0;
    struct timespec t0, t1, t2;
    clock_gettime(CLOCK_MONOTONIC, &t0);
    // A worklist: a function whose arguments grew has its callers
    // looked at again.  The arguments only grow, so it ends.
    for (int c = 0; c < ncand; c++) plan_flow(&cand[c].fn);
    int *off = calloc(ld.ns + 2, sizeof(int)), *callers, *queue = malloc((ncand ? ncand : 1) * sizeof(int));
    bool *inq = calloc(ncand ? ncand : 1, 1);
    for (int c = 0; c < ncand; c++)
        for (int i = 0; i < cand[c].fn.n; i++)
            if (cand[c].fn.st[i].set && cand[c].fn.f[i].callee >= 0) off[cand[c].fn.f[i].callee + 2]++;
    for (uint32_t k = 0; k < ld.ns; k++) off[k + 2] += off[k + 1];
    callers = malloc((off[ld.ns + 1] ? off[ld.ns + 1] : 1) * sizeof(int));
    for (int c = 0; c < ncand; c++)
        for (int i = 0; i < cand[c].fn.n; i++)
            if (cand[c].fn.st[i].set && cand[c].fn.f[i].callee >= 0) callers[off[cand[c].fn.f[i].callee + 1]++] = c;
    // now callers of k are callers[off[k] .. off[k + 1])
    int qh = 0, qn = 0, steps = 0;
    for (int c = 0; c < ncand; c++) if (cand[c].k >= 0) { queue[qn++] = c; inq[c] = true; }
    bool settled = true;
    while (qn) {
        int c = queue[qh]; qh = (qh + 1) % ncand; qn--; inq[c] = false;
        if (++steps > 64 * ncand) { settled = false; break; }
        plan_live(&cand[c].fn);
        int k = cand[c].k;
        uint32_t old = ld.args[k], m = old | (cand[c].fn.f[0].live_in & ARGMASK);
        if (m == old) continue;
        ld.args[k] = m;
        for (int j = off[k]; j < off[k + 1]; j++) {
            int c2 = callers[j];
            if (!inq[c2] && cand[c2].k >= 0) { queue[(qh + qn) % ncand] = c2; qn++; inq[c2] = true; }
        }
    }
    free(off); free(callers); free(queue); free(inq);
    if (!settled)                                           // all of them, then
        for (int c = 0; c < ncand; c++) if (cand[c].k >= 0) ld.args[cand[c].k] = ARGMASK;
    clock_gettime(CLOCK_MONOTONIC, &t1);
    if (verbose) fprintf(stderr, "DBT: ftier: arguments %s in %d steps, %.1f ms\n", settled ? "settled" : "not settled", steps,
                         (t1.tv_sec - t0.tv_sec) * 1e3 + (t1.tv_nsec - t0.tv_nsec) / 1e6);
    for (int c = 0; c < ncand; c++) {
        fn_t *fn = &cand[c].fn;
        uint32_t addr = cand[c].addr;
        plan_live(fn);
        plan_rest(fn);
        allocate(fn);
        void *code = compile(fn);
        if (!code) {
            if (verbose) fprintf(stderr, "DBT: ftier: %s left out: too large, or the code buffer is full\n", cand[c].label);
            if (cand[c].k >= 0) ld.inner[cand[c].k] = entry_to_blocks(addr, ld.args[cand[c].k]);
        } else {
            dbt_hook_t *hk = &cpu->hooks[cpu->num_hooks++];
            memset(hk, 0, sizeof *hk);
            hk->guest_addr = addr;
            hk->decline_pc = addr;
            hk->tier_fn = code;
            if (cand[c].k >= 0) { ld.code[cand[c].k] = code; ld.inner[cand[c].k] = fn->inner; }
            hk->tier_resumes = true;
            if (ft_lh && cand[c].k >= 0) jit_translated(cand[c].k, fn->nosr);
            hk->tier_name = cand[c].label;
            cand[c].label = NULL;
            if (addr < cpu->hook_lo) cpu->hook_lo = addr;
            if (addr > cpu->hook_hi) cpu->hook_hi = addr;
            done++;
            if (verbose && (!all || ncand - c <= 4)) {
                int nh = 0, nsp = 0;
                for (int r = 1; r < 32; r++) { if (fn->host[r] >= 0) nh++; if (fn->slot[r] >= 0) nsp++; }
                fprintf(stderr, "DBT: ftier: %s: %d instructions, %d registers held, %d spilled%s\n",
                        hk->tier_name, fn->n, nh, nsp, fn->keep_saves ? ", saves kept" : "");
            }
        }
        free(cand[c].label);
        fn_free(fn);
    }
    clock_gettime(CLOCK_MONOTONIC, &t2);
    if (verbose) fprintf(stderr, "DBT: ftier: translated in %.1f ms\n", (t2.tv_sec - t1.tv_sec) * 1e3 + (t2.tv_nsec - t1.tv_nsec) / 1e6);
    for (int c = 0; c < ncand; c++) {
        int k = cand[c].k;
        if (k < 0) continue;
        if (ld.code[k] && ld.starts[k] < cpu->code_limit)
            ft_entries[ld.starts[k] / 4] = (uint32_t)((uint8_t *)ld.inner[k] - ft_buf);   // the register entry
    }
    // the direct calls: to the functions they were promised
    dbt_jit_writable_begin();
    for (int b = 0; b < ld.nbl; b++) {
        int k = start_index(ld.bl[b].target);
        if (k < 0 || !ld.inner[k]) {
            fprintf(stderr, "DBT: ftier: a direct call to 0x%08X, which was not translated\n", ld.bl[b].target);
            abort();
        }
        int64_t off = ((uint8_t *)ld.inner[k] - (uint8_t *)ld.bl[b].site) / 4;
        *ld.bl[b].site = ld.bl[b].op | ((uint32_t)off & 0x03FFFFFFu);
    }
    dbt_jit_writable_end();
    if (ld.nbl && ft_buf) dbt_clear_icache(ft_buf, ft_buf + ft_used);
    ld.nbl = 0;
    // a function that was promised and not translated is not called directly
    // by later waves (S32_FTIER=jit)
    for (int c = 0; c < ncand; c++) if (cand[c].k >= 0 && !ld.code[cand[c].k]) ld.tiered[cand[c].k] = false;
    return done;
}

// S32_FTIER=jit[:N]: translate what turns hot.  Each function starts
// with a counter of N (1000), which the blocks count down at its entry and
// at each loop head in it (translate.h).  The first to reach zero starts a
// wave: every function that has used a sixteenth of its count since the
// last wave is analysed and translated, and its entry block patched into a
// hook stub.  A function is looked at once.
static struct {
    int32_t hot, warm;
    uint32_t *count;                    // per start (ld.starts), counting down at its entry
    uint32_t *loop;                     // and at its loop heads; once translated, 1 while it has entries there
    uint8_t *scanned;                   // per start: its loop heads are marked in ft_lh
    dbt_cpu_state_t *cpu;
    uint64_t osrs;
    uint8_t *done;                      // per start: looked at, or never a candidate
    char **label;
    uint32_t nocall[8]; int nnocall;
    uint32_t *added; int nadded;
    int waves, taken, refused;
    bool verbose;
} jit;

static uint32_t *jit_count_at(uint32_t pc) {
    int k = start_index(pc);
    return k >= 0 && !jit.done[k] ? &jit.count[k] : NULL;
}
static int jit_enclosing(uint32_t pc) {
    uint32_t lo = 0, hi = ld.ns;
    while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ld.starts[m] <= pc) lo = m + 1; else hi = m; }
    return (int)lo - 1;
}
// a function's loop heads: the targets of its backward branches and jumps,
// its start aside (there it is entered)
static void jit_scan(int k) {
    jit.scanned[k] = 1;
    uint32_t a = ld.starts[k], end = fn_end(a);
    for (uint32_t pc = a; pc + 4 <= end && pc + 4 <= jit.cpu->code_limit; pc += 4) {
        decoded_inst_t d = decode_instruction(*(const uint32_t *)(jit.cpu->mem_base + pc));
        bool back = (is_branch(d.opcode) || (d.opcode == OP_JAL && d.rd == 0)) && d.imm < 0;
        uint32_t t = pc + (uint32_t)d.imm;
        if (back && t > a && t < pc) ft_lh[t >> 7] |= 1u << ((t >> 2) & 31);
    }
}
static uint32_t *jit_count_in(uint32_t pc) {
    int k = jit_enclosing(pc);
    if (k < 0) return NULL;
    if (!jit.scanned[k]) jit_scan(k);
    if (!is_lh(pc) || (jit.done[k] && jit.loop[k] == 0x7FFFFFFFu)) return NULL;
    return &jit.loop[k];
}

static void jit_setup(dbt_cpu_state_t *cpu, const char *const *sym_name, const uint32_t *sym_value,
                      uint32_t nsyms, int hot, const uint32_t *nocall, int nnocall, bool verbose) {
    uint32_t ns = ld.ns;
    jit.hot = hot > 0 ? hot : 1000;
    jit.warm = jit.hot / 16 > 0 ? jit.hot / 16 : 1;
    jit.count = malloc((ns ? ns : 1) * sizeof(uint32_t));
    jit.loop = malloc((ns ? ns : 1) * sizeof(uint32_t));
    jit.scanned = calloc(ns ? ns : 1, 1);
    jit.cpu = cpu;
    ft_lh = calloc(cpu->code_limit / 128 + 1, sizeof(uint32_t));
    ft_osr_at = calloc(cpu->code_limit / 4 + 1, sizeof(uint32_t));
    jit.done = calloc(ns ? ns : 1, 1);
    ft_jit_done = jit.done;
    jit.label = calloc(ns ? ns : 1, sizeof(char *));
    jit.added = malloc((ns ? ns : 1) * sizeof(uint32_t));
    jit.nnocall = nnocall;
    memcpy(jit.nocall, nocall, (size_t)nnocall * sizeof(uint32_t));
    jit.verbose = verbose;
    for (uint32_t k = 0; k < ns; k++) {
        uint32_t a = ld.starts[k];
        jit.count[k] = jit.loop[k] = (uint32_t)jit.hot;
        if (a == cpu->intrinsic_memcpy || a == cpu->intrinsic_memmove || a == cpu->intrinsic_memset ||
            a == cpu->intrinsic_memcmp || a == cpu->intrinsic_memchr || a == cpu->intrinsic_strlen ||
            a == cpu->intrinsic_memswap || dbt_hook_at(cpu, a) >= 0)
            jit.done[k] = 1;
    }
    for (uint32_t i = 0; i < nsyms; i++) {
        int k = sym_name[i] && sym_value[i] < cpu->code_limit ? start_index(sym_value[i]) : -1;
        if (k < 0 || jit.label[k]) continue;
        jit.label[k] = strdup(sym_name[i]);
        if (!strncmp(sym_name[i], "__s32hk_", 8)) jit.done[k] = 1;
    }
    dbt_ftier_count_at = jit_count_at;
    dbt_ftier_count_in = jit_count_in;
}

int dbt_ftier_jit_taken(int *waves, uint64_t *osrs) { *waves = jit.waves; *osrs = jit.osrs; return jit.taken; }

// translated: its loop counters go on, at 1, while it has entries at loop
// heads, so that an activation the blocks are running comes over
static void jit_translated(int k, int nosr) { jit.loop[k] = nosr ? 1 : 0x7FFFFFFFu; }

// A counter ran out at pc, a loop head the blocks were about to run: if
// its function is translated with an entry there, the activation goes on
// in it, and *next is where the blocks go on after it.  Its counters stay
// at 1 for the next activation the blocks run; a loop head with no entry
// (or a frame out of bounds) stops them.
bool dbt_ftier_osr(dbt_cpu_state_t *cpu, uint32_t pc, uint32_t *next) {
    if (!ft_osr_at || pc >= cpu->code_limit) return false;
    int k = jit_enclosing(pc);
    if (k < 0 || !jit.done[k] || jit.loop[k] == 0x7FFFFFFFu) return false;
    jit.loop[k] = 0x7FFFFFFFu;
    uint32_t ix = ft_osr_at[pc / 4];
    if (!ix) return false;
    const osr_t *o = &ft_osr[ix - 1];
    uint32_t e = cpu->regs[29] - (uint32_t)o->sp;
    if (o->fchk && !cpu->bounds_checks_disabled) {
        // the frame, as the function checks it on the way here
        int64_t lo = (int64_t)e + o->fmin, hi = (int64_t)e + o->fmax;
        uint32_t lim = 0;
        if (cpu->wxorx_enabled) lim = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
        if (lo < (int64_t)lim || hi > (int64_t)cpu->mem_size) return false;
        if (ft_guard_hi > ft_guard_lo && hi > (int64_t)ft_guard_lo && lo < (int64_t)ft_guard_hi) return false;
    }
    jit.loop[k] = 1;
    jit.osrs++;
    uint32_t r = ((uint32_t (*)(uint32_t *, uint8_t *))(ft_buf + o->off))(cpu->regs, cpu->mem_base);
    *next = r ? r : cpu->regs[31];
    return true;
}

int dbt_ftier_jit_wave(dbt_cpu_state_t *cpu, const uint32_t **added) {
    struct timespec t0, t1;
    clock_gettime(CLOCK_MONOTONIC, &t0);
    cand_t *cand = NULL; int ncand = 0, ccand = 0, refused = 0;
    int room = MAX_HOOKS - cpu->num_hooks;
    for (uint32_t k = 0; k < ld.ns; k++) {
        if (jit.done[k] || ((int32_t)jit.count[k] > jit.hot - jit.warm && (int32_t)jit.loop[k] > jit.hot - jit.warm)) continue;
        jit.done[k] = 1;
        jit.count[k] = jit.loop[k] = 0x7FFFFFFFu;   // what is already counting, never again
        uint32_t addr = ld.starts[k];
        fn_t fn = { .nocall = jit.nocall, .nnocall = jit.nnocall };
        fn_init(&fn, addr);
        const char *why = fn.n <= 0 ? "empty" : analyse(&fn);
        if (!why && dbt_hook_at(cpu, addr) >= 0) why = "hooked already";
        if (!why && room <= 0) why = "the hook table is full";
        if (why) { refused++; fn_free(&fn); continue; }
        room--;
        ld.tiered[k] = true; ld.args[k] = 0;
        char buf[16];
        snprintf(buf, sizeof buf, "0x%X", addr);
        if (ncand == ccand) { ccand = ccand ? 2 * ccand : 64; cand = realloc(cand, ccand * sizeof(cand_t)); }
        cand[ncand++] = (cand_t){ fn, addr, (int)k, strdup(jit.label[k] ? jit.label[k] : buf) };
    }
    for (int c = 0; c < ncand; c++) cand[c].fn.nosr = 0;
    int done = ncand ? ft_translate(cpu, cand, ncand, false, false) : 0;
    jit.nadded = 0;
    for (int c = 0; c < ncand; c++) if (ld.code[cand[c].k]) jit.added[jit.nadded++] = cand[c].addr;
    free(cand);
    if (done) dbt_hooks_reindex(cpu);
    jit.waves++; jit.taken += done; jit.refused += refused;
    clock_gettime(CLOCK_MONOTONIC, &t1);
    if (jit.verbose)
        fprintf(stderr, "DBT: ftier: wave %d: %d functions translated, %d left out, %.1f ms\n", jit.waves, done, refused,
                (t1.tv_sec - t0.tv_sec) * 1e3 + (t1.tv_nsec - t0.tv_nsec) / 1e6);
    *added = jit.added;
    return jit.nadded;
}

// Does the call to setjmp at pc, in [a, end), only bring the registers
// into memory, for a collector that then scans the stack?  Its result is
// never looked at, or a second return from it would do nothing but return.
// The tier keeps a caller's values in host registers, where no scan finds
// them.
static bool setjmp_for_a_scan(const dbt_cpu_state_t *cpu, uint32_t a, uint32_t end, uint32_t pc) {
    int n = (int)((end - a) / 4), i0 = (int)((pc - a) / 4) + 1;
    if (i0 >= n) return false;
    const uint32_t *w = (const uint32_t *)(cpu->mem_base + a);
    // the way a nonzero result takes, to a return with nothing done
    uint32_t res = BIT(1);                              // registers that hold the result
    int i = i0;
    for (int steps = 0; steps < 256 && i >= 0 && i < n; steps++) {
        decoded_inst_t d = decode_instruction(w[i]);
        if (d.opcode == OP_JALR && d.rd == 0 && d.rs1 == 31 && d.imm == 0) return true;
        if (d.opcode == OP_JAL && d.rd == 0) { i += d.imm / 4; continue; }
        if (is_branch(d.opcode)) {
            bool onres = (d.rs2 == 0 && (res & BIT(d.rs1))) || (d.rs1 == 0 && (res & BIT(d.rs2)));
            if (!onres || (d.opcode != OP_BEQ && d.opcode != OP_BNE)) break;
            i += d.opcode == OP_BNE ? 1 + d.imm / 4 : 1;
            continue;
        }
        if (is_store(d.opcode) || !supported(&d) || d.opcode == OP_JAL || d.opcode == OP_JALR) break;
        bool copy = (d.opcode == OP_ADDI && d.imm == 0 && (res & BIT(d.rs1))) ||
                    (d.opcode == OP_ADD && ((d.rs2 == 0 && (res & BIT(d.rs1))) || (d.rs1 == 0 && (res & BIT(d.rs2)))));
        res &= ~defs_of(&d);
        if (copy) res |= BIT(d.rd);
        i++;
    }
    // or never looked at, on any path
    uint32_t *in = calloc(n, sizeof(uint32_t));
    int *work = malloc(n * sizeof(int)), nw = 0;
    bool used = false, *inw = calloc(n, 1);
    in[i0] = BIT(1); work[nw++] = i0;
    while (nw && !used) {
        i = work[--nw]; inw[i] = false;
        decoded_inst_t d = decode_instruction(w[i]);
        uint32_t t = in[i], u;
        int s[2] = { i + 1, -1 };
        bool copy = (d.opcode == OP_ADDI && d.imm == 0) || (d.opcode == OP_ADD && (d.rs1 == 0 || d.rs2 == 0));
        if (d.opcode == OP_NOP || d.opcode == OP_LUI) u = 0;
        else if (d.opcode == OP_JAL) u = d.rd ? ARGMASK : 0;
        else if (d.opcode == OP_JALR) u = BIT(d.rs1) | (d.rd ? ARGMASK : ARGMASK | BIT(1));
        else if (is_load(d.opcode) || d.format == FMT_I) u = BIT(d.rs1);
        else u = BIT(d.rs1) | BIT(d.rs2);
        if (copy && (t & u)) t |= BIT(d.rd);
        else if (t & u) used = true;
        else t &= ~(d.rd && (d.opcode == OP_JAL || d.opcode == OP_JALR) ? CALLDEF : defs_of(&d));
        t &= ~1u;
        if (d.opcode == OP_JAL && d.rd == 0) s[0] = i + d.imm / 4;
        else if (d.opcode == OP_JALR && d.rd == 0) s[0] = -1;
        else if (is_branch(d.opcode)) s[1] = i + 1 + d.imm / 4;
        for (int k = 0; k < 2; k++)
            if (s[k] >= 0 && s[k] < n && (in[s[k]] | t) != in[s[k]]) {
                in[s[k]] |= t;
                if (!inw[s[k]]) { inw[s[k]] = true; work[nw++] = s[k]; }
            }
    }
    free(in); free(work); free(inw);
    return !used;
}

// A program neither tier may take anything from, for what it does with its
// stack beyond calls, returns and longjmp: why, or NULL
static const char *stack_games(dbt_cpu_state_t *cpu, const uint32_t *nocall, int nnocall,
                               const char *const *sym_name, const uint32_t *sym_value, uint32_t nsyms) {
    uint32_t jumps[8]; int nj = 0;                      // longjmp may load sp
    for (uint32_t i = 0; i < nsyms && nj < 8; i++)
        if (sym_name[i] && strstr(sym_name[i], "longjmp")) jumps[nj++] = sym_value[i];
    const uint32_t *w = (const uint32_t *)cpu->mem_base;
    for (uint32_t pc = 0; pc + 4 <= cpu->code_limit; pc += 4) {
        uint32_t op = w[pc / 4] & 0x7F, rd = (w[pc / 4] >> 7) & 31;
        if (op == OP_LDW && rd == 29) {
            decoded_inst_t d = decode_instruction(w[pc / 4]);
            uint32_t lo = 0, hi = ld.ns;
            while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ld.starts[m] <= pc) lo = m + 1; else hi = m; }
            bool jump = d.rs1 == 29 || d.rs1 == 30;     // from its own frame: a saved sp
            for (int j = 0; j < nj; j++) if (lo && ld.starts[lo - 1] >= jumps[j] && pc < jumps[j] + 256) jump = true;
            if (!jump) return "it switches stacks";
        } else if (op == OP_JAL && rd == 31 && nnocall) {
            decoded_inst_t d = decode_instruction(w[pc / 4]);
            int ns; uint32_t r[4], v[4], t = through_stubs(cpu, pc + (uint32_t)d.imm, &ns, r, v);
            for (int k = 0; k < nnocall; k++) {
                if (t != nocall[k]) continue;
                uint32_t lo = 0, hi = ld.ns;
                while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ld.starts[m] <= pc) lo = m + 1; else hi = m; }
                if (lo && setjmp_for_a_scan(cpu, ld.starts[lo - 1], fn_end(ld.starts[lo - 1]), pc))
                    return "it scans its own stack (a setjmp only to save the registers)";
                break;
            }
        }
    }
    return NULL;
}

// function starts: every symbol in code, sorted, each once
static uint32_t *function_starts(const dbt_cpu_state_t *cpu, const uint32_t *sym_value, uint32_t nsyms, uint32_t *n) {
    uint32_t *starts = malloc(sizeof(uint32_t) * (nsyms + 1)), ns = 0, m = 0;
    for (uint32_t i = 0; i < nsyms; i++)
        if (sym_value[i] < cpu->code_limit && !(sym_value[i] & 3)) starts[ns++] = sym_value[i];
    qsort(starts, ns, sizeof(uint32_t), cmp_u32);
    for (uint32_t i = 0; i < ns; i++) if (!m || starts[m - 1] != starts[i]) starts[m++] = starts[i];
    *n = m;
    return starts;
}
static int setjmps(const char *const *sym_name, const uint32_t *sym_value, uint32_t nsyms, uint32_t *at) {
    static const char *jmps[] = { "setjmp", "_setjmp", "sigsetjmp", "__sigsetjmp" };
    int n = 0;
    for (uint32_t i = 0; i < nsyms; i++)
        for (int k = 0; k < 4 && n < 8; k++)
            if (sym_name[i] && !strcmp(sym_name[i], jmps[k])) at[n++] = sym_value[i];
    return n;
}

const char *dbt_tier_unfit(dbt_cpu_state_t *cpu, const char *const *sym_name, const uint32_t *sym_value, uint32_t nsyms) {
    for (uint32_t i = 0; i < nsyms; i++)
        if (sym_name[i] && (!strcmp(sym_name[i], "__cxa_throw") || !strcmp(sym_name[i], "_Unwind_RaiseException")))
            return "it unwinds (C++ exceptions)";
    uint32_t nocall[8]; int nnocall = setjmps(sym_name, sym_value, nsyms, nocall);
    ld.cpu = cpu;
    ld.starts = function_starts(cpu, sym_value, nsyms, &ld.ns);
    const char *why = stack_games(cpu, nocall, nnocall, sym_name, sym_value, nsyms);
    free((void *)ld.starts);
    ld.starts = NULL; ld.ns = 0;
    return why;
}

int dbt_ftier_load(dbt_cpu_state_t *cpu, const char *const *sym_name, const uint32_t *sym_value,
                   uint32_t nsyms, const char *spec,
                   uint64_t (*callout)(uint32_t), void (*fault)(uint32_t, uint32_t),
                   uint32_t guard_lo, uint32_t guard_hi, uint32_t *deopts,
                   uint64_t (*finish)(uint32_t, uint32_t),
                   uint64_t (*native)(uint32_t, uint32_t, uint32_t, uint32_t, uint32_t),
                   bool guarded, bool verbose)
{
    ft_native = native;
    ft_guarded = guarded;
    ft_guard_lo = guard_lo; ft_guard_hi = guard_hi;
    ft_callout = callout;
    ft_fault = fault;
    ft_trace = getenv("S32_FTIER_TRACE") != NULL;
    ft_deopts = deopts;
    if (cpu->align_traps_enabled || (!cpu->mmio_enabled && cpu->mmio_base)) {
        fprintf(stderr, "DBT: ftier: not with alignment traps or a disabled MMIO window\n");
        return 0;
    }
    uint32_t ns;
    uint32_t *starts = function_starts(cpu, sym_value, nsyms, &ns);
    // setjmp's callers stay in the blocks: setjmp would save what cr holds
    uint32_t nocall[8]; int nnocall = setjmps(sym_name, sym_value, nsyms, nocall);
    // all, or all:A-B (the A-th to the B-th function by address, for bisecting)
    uint32_t *ptrs = malloc(sizeof(uint32_t) * 1024), nptrs = 0, cptrs = 1024;
    uint32_t rlim = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
    for (uint32_t a = (cpu->code_limit + 3) & ~3u; a + 4 <= rlim; a += 4) {
        uint32_t w = *(uint32_t *)(cpu->mem_base + a);
        if (w < cpu->code_limit && !(w & 3) && w) {
            if (nptrs == cptrs) { cptrs *= 2; ptrs = realloc(ptrs, sizeof(uint32_t) * cptrs); }
            ptrs[nptrs++] = w;
        }
    }
    qsort(ptrs, nptrs, sizeof(uint32_t), cmp_u32);
    ld.cpu = cpu; ld.starts = starts; ld.ns = ns; ld.ptrs = ptrs; ld.nptrs = nptrs;
    ld.conf = malloc(ns ? ns : 1);
    memset(ld.conf, -1, ns ? ns : 1);
    bool all = !strncmp(spec, "all", 3) && (spec[3] == 0 || spec[3] == ':');
    uint32_t next = 0, last = ns;
    if (all && spec[3] == ':') {
        char *e2;
        next = (uint32_t)strtoul(spec + 4, &e2, 10);
        if (*e2 == '-') last = (uint32_t)strtoul(e2 + 1, NULL, 10);
        if (last > ns) last = ns;
    }
    const char *whys[32]; int whyn[32], nwhy = 0;
    int done = 0;
    ld.tiered = calloc(ns ? ns : 1, sizeof(bool));
    ld.code = calloc(ns ? ns : 1, sizeof(void *));
    ld.nbl = 0;
    ld.finish = finish;
    ld.args = malloc((ns ? ns : 1) * sizeof(uint32_t));
    for (uint32_t k = 0; k < ns; k++) ld.args[k] = ARGMASK;
    ld.inner = calloc(ns ? ns : 1, sizeof(void *));
    ft_entries = calloc(cpu->code_limit / 4 + 1, sizeof(uint32_t));
    if (!strncmp(spec, "jit", 3) && (spec[3] == 0 || spec[3] == ':')) {
        jit_setup(cpu, sym_name, sym_value, nsyms, spec[3] ? atoi(spec + 4) : 0, nocall, nnocall, verbose);
        return 1;                               // the tier is on; waves translate (dbt_ftier_jit_wave)
    }
    // Each function the spec names is analysed once and kept.  Then the
    // arguments each register entry takes: from none, grown until every
    // function's are what it reads given its callees' (plan, again and
    // again), so that a caller passes all its callee reads.  Then each is
    // translated.
    cand_t *cand = NULL; int ncand = 0, ccand = 0;
    int room = MAX_HOOKS - cpu->num_hooks;
    const char *p = spec;
    while (all ? next < last : *p != 0) {
        char name[160];
        uint32_t addr = 0;
        const char *label = NULL;
        if (all) {
            addr = starts[next++];
            snprintf(name, sizeof name, "0x%X", addr);
            if (addr == cpu->intrinsic_memcpy || addr == cpu->intrinsic_memmove || addr == cpu->intrinsic_memset ||
                addr == cpu->intrinsic_memcmp || addr == cpu->intrinsic_memchr || addr == cpu->intrinsic_strlen ||
                addr == cpu->intrinsic_memswap || dbt_hook_at(cpu, addr) >= 0)
                continue;
        } else {
            const char *q = strchr(p, ',');
            size_t len = q ? (size_t)(q - p) : strlen(p);
            if (len >= sizeof name) len = sizeof name - 1;
            memcpy(name, p, len); name[len] = 0;
            p = q ? q + 1 : p + len;
            if (!len) continue;
            if (name[0] == '0' && name[1] == 'x') addr = (uint32_t)strtoul(name, NULL, 16);
            else for (uint32_t i = 0; i < nsyms; i++)
                if (sym_name[i] && !strcmp(sym_name[i], name) && sym_value[i] < cpu->code_limit) { addr = sym_value[i]; break; }
        }
        for (uint32_t i = 0; i < nsyms && !label; i++)
            if (sym_value[i] == addr && sym_name[i]) label = sym_name[i];
        if (all && label && !strncmp(label, "__s32hk_", 8)) continue;
        if (!addr) { if (verbose) fprintf(stderr, "DBT: ftier: no function %s\n", name); continue; }
        int k = start_index(addr);
        if (k >= 0 && ld.tiered[k]) continue;                  // named twice
        fn_t fn = { .nocall = nocall, .nnocall = nnocall };
        fn_init(&fn, addr);
        if (fn.n <= 0) { fn_free(&fn); continue; }
        const char *why = analyse(&fn);
        if (!why && dbt_hook_at(cpu, addr) >= 0) why = "hooked already";
        if (!why && room <= 0) why = "the hook table is full";
        if (why) {
            if (all) {
                int w = 0;
                while (w < nwhy && strcmp(whys[w], why)) w++;
                if (w == nwhy && nwhy < 32) { whys[nwhy] = why; whyn[nwhy++] = 0; }
                if (w < nwhy) whyn[w]++;
            } else if (verbose) fprintf(stderr, "DBT: ftier: %s left out: %s\n", label ? label : name, why);
            fn_free(&fn);
            continue;
        }
        room--;
        if (k >= 0) { ld.tiered[k] = true; ld.args[k] = 0; }
        if (ncand == ccand) { ccand = ccand ? 2 * ccand : 256; cand = realloc(cand, ccand * sizeof(cand_t)); }
        cand[ncand++] = (cand_t){ fn, addr, k, strdup(label ? label : name) };
    }
    done = ft_translate(cpu, cand, ncand, all, verbose);
    free(cand);
    free(ld.bl); ld.bl = NULL;
    free(ld.tiered); free(ld.code); free(ld.args); free(ld.inner);
    ld.tiered = NULL; ld.code = NULL; ld.args = NULL; ld.inner = NULL;
    free(starts); free(ptrs); free(ld.conf);
    if (verbose && all)
        for (int k = 0; k < nwhy; k++) fprintf(stderr, "DBT: ftier: %d left out: %s\n", whyn[k], whys[k]);
    return done;
}
#endif
