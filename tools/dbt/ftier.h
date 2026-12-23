// ftier.h -- the function tier, between the part any host can use (ftier.c)
// and a host's own (ftier_a64.c; docs/plans/dbt-function-tier.md)
//
// ftier.c decides: which functions keep the calling convention, what each
// instruction reads and writes, which saves are dropped, which guest
// register gets which host register, what is translated when, and what the
// program is shown of it.  A host's file writes the code, from an fn_t with
// all of that in it, and says the few things about its machine that the
// decisions go by: ft_host_* below.

#ifndef FTIER_H
#define FTIER_H

#include "tier.h"

#if DBT_TIER
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include "cpu_state.h"
#include "translate.h"
#include "block_cache.h"
#include "hooks.h"

#define CSMASK   (0xDFFFF800u)          // r11-r28, r30, r31
#define ARGMASK  (0x000007F8u)          // r3-r10
#define CALLDEF  (0x800007FEu)          // r1-r10, r31
#define BIT(r)   (1u << (r))
#define CR(r)    ((r) * 4)                // in the register file the tier is handed

// K_LEAVE: a jump out of the function with its frame up, into another's
// code (s32-cobc's PERFORM of a range in another part): back to the blocks
enum { K_NONE, K_FRAME, K_SAVE, K_RESTORE, K_CALL, K_RET, K_TAIL, K_TJUMP, K_LEAVE };

typedef struct {
    bool set, spx;
    int32_t sp;
    uint32_t bm; int32_t b[32];         // registers known to hold entry sp + b[r]
    uint32_t O;                         // callee-saved registers holding entry values
    uint32_t sm; int32_t s[32];         // r -> slot holding r's entry value
} sst_t;
// What is kept of it for each instruction; the whole is kept where ways
// meet, and made again from there (state_at)
typedef struct { bool set, spx; int32_t sp; } ist_t;

typedef struct {
    decoded_inst_t in;
    uint32_t pc;
    int *succ, nsucc, s2[2];          // succ: s2, or the table targets
    uint8_t kind;
    bool frame, drop;                   // a frame access; a save or restore dropped
    bool fchk;                          // the frame is checked before this one
    bool exact;                         // a call to what may not keep the convention
    bool fuse, fused;                   // a set whose only use is the branch after it: one compare-and-branch
    bool cmp, cset, gone;               // part of a select (plan_selects): a set that leaves the flags for it,
                                        // and its result too if something else reads it; nothing is made
    int sel;                            // a select: 1 + the set it goes by, or 0
    uint8_t sel_how, sel_t, sel_f;      // its values when that is 1 (SEL_) and when 0
    int32_t sel_k;
    bool direct;                        // a call to a function of this tier: a BL
    bool dual;                          // through a pointer: to a register entry, or else exact
    int callee;                         // a direct call or tail call: the callee's start index, or -1
    int32_t eoff;                       // frame offset from the entry sp
    uint32_t reads, writes;             // uses_of and defs_of it
    uint32_t use, def, live_in, live_out, dirty_in;
} fi_t;

typedef struct {
    dbt_cpu_state_t *cpu;
    uint32_t start;
    int n;
    fi_t *f;
    ist_t *st;
    int *join;                          // 1 + the index in js of the state on entry to it, where ways meet, or 0
    sst_t *js;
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
    bool lost;                          // some return leaves callee-saved registers changed
    bool has_exact;                     // some call is exact: entry values kept in the frame
    bool has_direct;                    // some call is direct: lr's entry value kept too
    uint32_t Z;                         // the callee-saved registers whose entry values are kept
    int eslot[32];                      // where
    int dslot;                          // sp at a direct call, for a callee that goes back to the blocks
    uint32_t recv;                      // the arguments the register entry takes (r3-r10)
    void *inner;                        // the register entry (compile)
    int nsel;                           // selects (plan_selects)
    int nosr;                           // entries at loop heads (compile, S32_FTIER=jit)
} fn_t;

extern uint64_t (*ft_callout)(uint32_t pc);
extern uint64_t (*ft_native)(uint32_t pc, uint32_t a3, uint32_t a4, uint32_t a5, uint32_t sp);
extern void (*ft_fault)(uint32_t pc, uint32_t addr);
extern uint32_t *ft_deopts;
extern int ft_selects;                  // made so far
extern bool ft_guarded;
extern bool ft_trace;                   // S32_FTIER_TRACE: each return to the blocks, on stderr
#define FT_BUF (64u << 20)
#define FT_SPARE (MAX_HOOKS * 64u)      // kept for ft_host_entry_to_blocks
extern uint8_t *ft_buf;
extern size_t ft_used;                  // an offset of 0 in ft_entries is no function
extern uint32_t *ft_entries;            // by guest pc / 4: offset in ft_buf + 0 of a function of this tier, or 0
extern uint8_t *ft_jit_done;            // S32_FTIER=jit: per start, looked at by a wave (or never to be)
// S32_FTIER=jit: an entry at a loop head, for an activation the blocks
// are running when its function is translated (on-stack replacement)
typedef struct { uint32_t off, pc; int32_t sp, fmin, fmax; bool fchk; } osr_t;
extern osr_t *ft_osr;
extern uint32_t ft_nosr;                // room for one at every guest word: it does not move
extern uint32_t *ft_osr_at;             // by guest pc / 4: 1 + its index in ft_osr, or 0
extern uint32_t *ft_lh;                 // a bit per guest word: a loop head the blocks count
static inline bool ft_is_lh(uint32_t pc) {        // (relaxed: S32_FTIER=bg marks one function while it translates another)
    return ft_lh && (__atomic_load_n(&ft_lh[pc >> 7], __ATOMIC_RELAXED) >> ((pc >> 2) & 31) & 1);
}
extern uint32_t ft_guard_lo, ft_guard_hi; // the gap below the stack, guarded by the host

typedef struct { uintptr_t host; uint32_t pc; uint8_t reg; } acc_t;
extern acc_t *ft_acc; extern size_t ft_nacc;       // room for one at every word of ft_buf: it does not move
extern size_t ft_nacc_in;                           // those of functions installed

// The loader's view of the program, for conforming()
typedef struct {
    dbt_cpu_state_t *cpu;
    const uint32_t *starts; uint32_t ns;
    const uint32_t *ptrs; uint32_t nptrs;
    uint8_t *priv;                      // per start: PRIV_ANSWERS, PRIV_TAKES
    int8_t *conf;                       // per start: -1 not yet, 0 no, 1 keeps the convention, CONF_SHAPE
    bool *tiered;                       // per start: will be translated (direct calls go to it)
    void **code;                        // per start: where it was
    struct { uint32_t *site; uint32_t target; uint32_t op; } *bl; int nbl;   // the BLs and Bs to patch
    uint64_t (*finish)(uint32_t pc, uint32_t sp);   // a direct callee went back to the blocks
    uint32_t *args;                     // per start: the arguments its register entry takes
    void **inner;                       // per start: its register entry
    struct { int k, nosr; } *fresh; int nnew;       // translated and not installed, in the hook table's order
    bool link_taken;                    // (private_conventions)
    uint32_t nosr_in;                   // the entries of ft_osr installed
} ftier_ld_t;
extern ftier_ld_t ft_ld;

static inline int msize(uint8_t op) {
    switch (op) {
    case OP_LDW: case OP_STW: return 4;
    case OP_LDH: case OP_LDHU: case OP_STH: return 2;
    case OP_LDB: case OP_LDBU: case OP_STB: return 1;
    }
    return 0;
}
static inline bool is_load(uint8_t op) { return op >= OP_LDB && op <= OP_LDHU; }
static inline bool is_store(uint8_t op) { return op == OP_STB || op == OP_STH || op == OP_STW; }
static inline bool is_branch(uint8_t op) { return op >= OP_BEQ && op <= OP_BGEU; }

static inline bool writes_rd(const decoded_inst_t *in) {
    if (is_store(in->opcode) || is_branch(in->opcode) || in->opcode == OP_NOP) return false;
    return in->rd != 0;
}

// Floating point works on the integer registers, a double in a pair
// (docs/SPEC.md): which operands and results are pairs, and which take rs2
static inline bool fp_op(uint8_t op) { return op >= OP_FADD_S && op <= OP_FCVT_D_LU; }
static inline bool fp_pair_out(uint8_t op) {
    switch (op) {
    case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D: case OP_FSQRT_D:
    case OP_FNEG_D: case OP_FABS_D: case OP_FCVT_D_W: case OP_FCVT_D_WU: case OP_FCVT_D_S:
    case OP_FCVT_L_S: case OP_FCVT_LU_S: case OP_FCVT_L_D: case OP_FCVT_LU_D:
    case OP_FCVT_D_L: case OP_FCVT_D_LU:
        return true;
    }
    return false;
}
static inline bool fp_pair_in(uint8_t op) {
    switch (op) {
    case OP_FADD_D: case OP_FSUB_D: case OP_FMUL_D: case OP_FDIV_D: case OP_FSQRT_D:
    case OP_FEQ_D: case OP_FLT_D: case OP_FLE_D: case OP_FCVT_W_D: case OP_FCVT_WU_D:
    case OP_FCVT_S_D: case OP_FNEG_D: case OP_FABS_D: case OP_FCVT_S_L: case OP_FCVT_S_LU:
    case OP_FCVT_L_D: case OP_FCVT_LU_D: case OP_FCVT_D_L: case OP_FCVT_D_LU:
        return true;
    }
    return false;
}
static inline bool fp_binary(uint8_t op) {
    return (op >= OP_FADD_S && op <= OP_FDIV_S) || (op >= OP_FEQ_S && op <= OP_FLE_S) ||
           (op >= OP_FADD_D && op <= OP_FDIV_D) || (op >= OP_FEQ_D && op <= OP_FLE_D);
}
// the registers an instruction writes: as the blocks do it, a pair whose
// first register is r0 or r31 is not written at all
static inline uint32_t defs_of(const decoded_inst_t *d) {
    if (fp_op(d->opcode)) {
        if (d->rd == 0) return 0;
        if (fp_pair_out(d->opcode)) return d->rd == 31 ? 0 : BIT(d->rd) | BIT(d->rd + 1);
        return BIT(d->rd);
    }
    return writes_rd(d) ? BIT(d->rd) : 0;
}
static inline uint32_t fp_uses(const decoded_inst_t *d);
// What an instruction that is no jump reads
static inline uint32_t uses_of(const decoded_inst_t *d) {
    if (is_store(d->opcode)) return BIT(d->rs1) | BIT(d->rs2);
    if (d->opcode == OP_JAL) return 0;
    if (fp_op(d->opcode)) return fp_uses(d);
    if (d->format == FMT_R || d->format == FMT_B) return BIT(d->rs1) | BIT(d->rs2);
    return d->format == FMT_I ? BIT(d->rs1) : 0;
}
static inline uint32_t fp_uses(const decoded_inst_t *d) {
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

// the W^X limit: a store below it faults
static inline uint32_t wx_limit(const dbt_cpu_state_t *cpu) {
    return !cpu->wxorx_enabled ? 0 : cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
}

// how a select makes its value when its set is 1: sel_t; sel_t ^ sel_f; sel_k ^ sel_f; sel_k
enum { SEL_REG, SEL_XOR, SEL_KXOR, SEL_K };

// ---- ftier.c, for the host's part ----
int ft_start_index(uint32_t addr);      // of the function that starts at addr, or -1
int ft_callee_index(const fi_t *x);     // of a jal's target, or -1
// where a jump to addr ends up through linker stubs, which set n registers rd to v
uint32_t ft_through_stubs(const dbt_cpu_state_t *cpu, uint32_t addr, int *n, uint32_t *rd, uint32_t *v);
sst_t ft_state_at(fn_t *fn, int i);     // the whole state on entry to instruction i, one that is reached
void ft_trace_deopt(uint32_t pc, uint32_t why);

// ---- the host's part ----

// The registers guest registers may live in.  cs: kept across a call, in
// the order they are given out; cl: not kept, likewise.  want: for each
// guest register the one of cl that its value arrives or leaves in (an
// argument at the register entry and at a call, an answer at a return), or -1
typedef struct {
    const int *cs, *cl;
    int ncs, ncl;
    int8_t want[32];
} ft_host_regs_t;
extern const ft_host_regs_t ft_host_regs;

// Does making this instruction leave the host's flags alone?  A select may
// have its compare further back only over such.
bool ft_host_keeps_flags(const fi_t *x);

// The function's code, at ft_buf + ft_used, which it moves on; NULL if it
// does not fit.  Sets fn->inner, the register entry, and fn->nosr; adds to
// ft_osr, ft_acc and ft_ld.bl.
void *ft_host_compile(fn_t *fn);

// A register entry for a function that direct calls were promised and that
// could not be translated: its arguments and sp to cr, and back to the
// blocks at its start, as a function goes back partway
void *ft_host_entry_to_blocks(uint32_t addr, uint32_t args);

// The direct call or jump at site, noted in ft_ld.bl with op, goes to `to'
void ft_host_patch_call(uint32_t *site, uint32_t op, const uint8_t *to);

// This thread is to run code that another may have written
void ft_host_sync(void);

#endif
#endif
