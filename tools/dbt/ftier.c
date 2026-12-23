// ftier.c -- the DBT's own function tier (docs/plans/dbt-function-tier.md)
//
// A function that keeps the calling convention -- the shape check, the
// C version of tools/lifter/shape.py -- is translated whole: its guest
// registers live in host registers for the length of the function, the
// saves and restores of callee-saved registers are dropped where nothing
// else reads them, and the frame is checked once on each path.  The entry
// point is uint32_t fn(cr, mem): 0 for a return, or the guest pc where the
// blocks go on.  S32_FTIER=name,name | 0xADDR | all | all:A-B | jit[:N]
// | bg[:N] (jit, translating on a second thread); under those two, also an entry at each loop head, for an activation the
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
// What is here is the part any host can use; the code is written by the
// host's file (ftier_a64.c), through ftier.h.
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

#include "ftier.h"

#if DBT_TIER
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <pthread.h>
#include <signal.h>
#include <sys/mman.h>
#include <time.h>

uint64_t (*ft_callout)(uint32_t pc);
uint64_t (*ft_native)(uint32_t pc, uint32_t a3, uint32_t a4, uint32_t a5, uint32_t sp);
void (*ft_fault)(uint32_t pc, uint32_t addr);
uint32_t *ft_deopts;
int ft_selects;
bool ft_guarded;
bool ft_trace;
uint8_t *ft_buf;
size_t ft_used = 16;
uint32_t *ft_entries;
uint8_t *ft_jit_done;
osr_t *ft_osr;
uint32_t ft_nosr;
uint32_t *ft_osr_at;
uint32_t *ft_lh;
uint32_t ft_guard_lo, ft_guard_hi;
acc_t *ft_acc;
size_t ft_nacc, ft_nacc_in;
ftier_ld_t ft_ld;

void ft_trace_deopt(uint32_t pc, uint32_t why) {
    fprintf(stderr, "DBT: ftier: back to the blocks at 0x%08X (%s)\n", pc,
            why == 0 ? "the frame" : why == 1 ? "a table jump" : "after a call at the end");
}

// ---------------------------------------------------------------------------
// The shape check
// ---------------------------------------------------------------------------

static bool eoff_of(const sst_t *s, int base, int32_t off, int32_t *e) {
    if (base == 29 && !s->spx) { *e = s->sp + off; return true; }
    if (base != 29 && (s->bm & BIT(base))) { *e = s->b[base] + off; return true; }
    return false;
}

// a: what holds of both; false if that is what a was
static bool merge(sst_t *a, const sst_t *b) {
    uint32_t bm = a->bm & b->bm, sm = a->sm & b->sm, O = a->O & b->O;
    for (uint32_t m = bm; m; m &= m - 1) { int r = __builtin_ctz(m); if (a->b[r] != b->b[r]) bm &= ~BIT(r); }
    for (uint32_t m = sm; m; m &= m - 1) { int r = __builtin_ctz(m); if (a->s[r] != b->s[r]) sm &= ~BIT(r); }
    bool spx = a->spx || b->spx || a->sp != b->sp;
    if (spx == a->spx && bm == a->bm && sm == a->sm && O == a->O) return false;
    a->spx = spx; a->bm = bm; a->sm = sm; a->O = O;
    return true;
}

// One instruction: the state after it for the state before.  Sets the
// instruction's kind and frame offset; returns a reason when the function
// must be refused.
static const char *step(fn_t *fn, int i, sst_t *out) {
    const sst_t *in = out;              // nothing is read of it once it is written
    fi_t *x = &fn->f[i];
    const decoded_inst_t *d = &x->in;
    uint8_t op = d->opcode;
    x->kind = K_NONE;
    x->frame = false;
    int32_t e;
    if (is_store(op) && eoff_of(in, d->rs1, d->imm, &e)) {
        x->kind = K_FRAME; x->frame = true; x->eoff = e;
        int sz = msize(op);
        for (uint32_t m = out->sm; m; m &= m - 1) {
            int r = __builtin_ctz(m);
            if (e < out->s[r] + 4 && out->s[r] < e + sz) out->sm &= ~BIT(r);
        }
        if (op == OP_STW && (CSMASK & BIT(d->rs2)) && (in->O & BIT(d->rs2))) {
            out->sm |= BIT(d->rs2); out->s[d->rs2] = e;
            x->kind = K_SAVE;
        }
    }
    uint32_t wm = x->writes;
    if ((op == OP_JALR || op == OP_JAL) && d->rd == 0) wm = 0;
    for (; wm; wm &= wm - 1) {
        int w = __builtin_ctz(wm);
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
        out->O |= 1;                    // bit 0: a call has been made on every way here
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
        if (t < fn->start || t >= fn->start + 4u * fn->n) {
            if (!in->spx && in->sp != 0) {
                if (fn->shape_only) return "leaves with its frame up";
                x->kind = K_LEAVE;
            } else { x->kind = K_TAIL; exits = true; }
        }
    }
    if (exits) {
        if (out->spx || out->sp != 0) return "sp unbalanced at exit";
        // not all the callee-saved registers back: not for a caller that
        // counts on them (conforming), which calls it exactly; here every
        // return writes them, as after an exact call.  lr it must have
        if (CSMASK & ~out->O) {
            if (fn->shape_only || !(out->O & BIT(31))) return "callee-saved not restored";
            fn->lost = true;
        }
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

#define CONF_SHAPE 2                    // by its own shape, the functions it ends in by a jump not looked at


int ft_start_index(uint32_t addr) {
    uint32_t lo = 0, hi = ft_ld.ns;
    while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ft_ld.starts[m] < addr) lo = m + 1; else hi = m; }
    return lo < ft_ld.ns && ft_ld.starts[lo] == addr ? (int)lo : -1;
}

// Where a call to addr arrives: through the linker's stubs (lui rX / addi
// rX / jalr r0, rX).  What each sets is told in rd and v, up to 4
uint32_t ft_through_stubs(const dbt_cpu_state_t *cpu, uint32_t addr, int *n, uint32_t *rd, uint32_t *v) {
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

static int start_before(uint32_t addr) {        // the function addr is in, or -1
    uint32_t lo = 0, hi = ft_ld.ns;
    while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ft_ld.starts[m] <= addr) lo = m + 1; else hi = m; }
    return (int)lo - 1;
}
static uint32_t fn_end(uint32_t addr) {
    uint32_t lo = 0, hi = ft_ld.ns;
    while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ft_ld.starts[m] <= addr) lo = m + 1; else hi = m; }
    return lo < ft_ld.ns ? ft_ld.starts[lo] : ft_ld.cpu->code_limit;
}

static void fn_init(fn_t *fn, uint32_t addr) {
    fn->cpu = ft_ld.cpu;
    fn->start = addr;
    fn->n = (int)((fn_end(addr) - addr) / 4);
    fn->ptrs = ft_ld.ptrs; fn->nptrs = ft_ld.nptrs;
    fn->f = calloc(fn->n > 0 ? fn->n : 1, sizeof(fi_t));
    fn->st = calloc(fn->n > 0 ? fn->n : 1, sizeof(ist_t));
    fn->orph = calloc(fn->n > 0 ? fn->n : 1, sizeof(int));
    for (int i = 0; i < fn->n; i++) {
        fn->f[i].pc = addr + 4u * i;
        fn->f[i].in = decode_instruction(*(uint32_t *)(ft_ld.cpu->mem_base + fn->f[i].pc));
        fn->f[i].reads = uses_of(&fn->f[i].in);
        fn->f[i].writes = defs_of(&fn->f[i].in);
    }
}
static void fn_free(fn_t *fn) { free(fn->f); free(fn->st); free(fn->orph); free(fn->join); free(fn->js); }

// Does the function at addr keep the calling convention, by its shape?
// A call to one that may not is made exactly (plan).  A stub of the
// linker's -- lui rX / addi rX / jalr r0, rX, with rX a register a call
// clobbers anyway -- is followed to where it goes, as tier_call follows
// it.  A hooked routine keeps the convention by its hook's contract, and
// memcpy and its kind by the DBT's native ones (tier_native).
// The target of a jalr whose register the two instructions before it set
// (the kit's far calls), or 0
static uint32_t known_pointer(uint32_t pc) {
    if (pc < 8) return 0;
    const uint32_t *w = (const uint32_t *)(ft_ld.cpu->mem_base + pc - 8);
    decoded_inst_t a = decode_instruction(w[0]), b = decode_instruction(w[1]), c = decode_instruction(w[2]);
    if (a.opcode != OP_LUI || b.opcode != OP_ADDI || c.opcode != OP_JALR || !a.rd ||
        b.rd != a.rd || b.rs1 != a.rd || c.rs1 != a.rd || c.imm) return 0;
    uint32_t t = (uint32_t)a.imm + (uint32_t)b.imm;
    return t < ft_ld.cpu->code_limit && !(t & 3) ? t : 0;
}

// Which functions assembly calls by a convention of its own, by what is
// read around calls: r3-r10 after one (PRIV_ANSWERS: an answer there, or a
// register its caller knows it leaves alone -- C keeps nothing in them),
// or r1 and r2 at an entry (PRIV_TAKES).  Liveness of r1-r10, a function at
// a time; one that answers so and ends in, or passes on, what another
// leaves there makes that one answer so too -- by a jump, by a branch, or by
// running on into it: in assembly any label may be a symbol (the Forth
// kernel's all are).  A call that never returns has other code after it, and
// what it calls is taken to answer: that costs nothing.  Not seen: a read
// past a jump through a table, or a jump to a function that makes a frame
// first (one that takes `...' stores all ten); and a callee reached only
// through a pointer.
//
// And which read the address they return to, for itself: not to save it in
// the frame, or bring it back, or return (PRIV_LINK; C's
// __builtin_return_address).  What the tier calls returns to the DBT, and
// finds the DBT's address in lr, whoever called; so such a function is left
// to the blocks, and so is all that calls it.  One that ends in such a
// function hands its own on.  ft_ld.link_taken: one may be called through a
// pointer.  Not seen: an address found in the frame of a caller.
enum { PRIV_ANSWERS = 1, PRIV_TAKES = 2, PRIV_LINK = 4 };
#define ANSWERS "its callers read an argument register after it"
#define LINK "it reads the address it returns to"
#define LIVE_ANS 0x7F8u
#define LIVE_TEN 0x7FEu
// back: jumped back to.  t: where a jump, branch or call goes, by word; -1;
// or -2 - that, a jump to a function.  to: whose live is live here too
typedef struct { uint16_t use, def, live; uint8_t kind, back; int32_t t, to; } li_t;
enum { L_PLAIN, L_BRANCH, L_JUMP, L_CALL, L_RET, L_STOP };

// One function's liveness, from what is known of others' code it jumps
// into.  One rule for every kind of instruction, with no branch in it: the
// pass is over the whole program.  What ends the way through (a jump, a
// return) defines everything; `to' is l[n], where nothing is live, for
// what goes nowhere else, and l[n + 1], the answers looked for, for a return.
static bool live_ten(li_t *l, uint32_t lo, uint32_t hi) {
    uint32_t any = 0;
    for (uint32_t again = 1; again;) {
        again = 0;
        uint32_t next = l[hi].live;
        for (uint32_t i = hi; i-- > lo;) {
            uint32_t v = (next & ~(uint32_t)l[i].def) | l[i].use | l[l[i].to].live, was = v ^ l[i].live;
            l[i].live = (uint16_t)v;
            next = v;
            any |= was;
            again |= was & (0u - l[i].back);    // read already this time round, by what jumps here
        }
    }
    return any != 0;
}
static void bg_check(void);

// May the function [lo, hi) read the lr it was entered with, other than to
// save it in its frame, bring it back and return?  A compiler has lr for a
// register like the others between the save and the restore, so what counts
// is where the value may have come from: forward over the function, 1 where
// lr may be the entry's.  What a table's jump goes to is taken to be what
// nothing else does.
static bool reads_link(const li_t *l, const uint32_t *w, uint32_t lo, uint32_t hi) {
    uint32_t n = hi - lo, slot[8], nslot = 0;       // the loads that would bring it back
    uint8_t *in = calloc(n + 1, 1), *to = calloc(n + 1, 1);
    for (uint32_t i = lo; i < hi; i++)
        if ((l[i].kind == L_JUMP || l[i].kind == L_BRANCH) && l[i].t >= (int32_t)lo && l[i].t < (int32_t)hi) to[l[i].t - lo] = 1;
    in[0] = 1;
    bool found = false, table = false;
    for (bool more = true; more && !found;) {
        more = false;
        for (uint32_t i = 0; i < n && !found; i++) {
            decoded_inst_t d = decode_instruction(w[lo + i]);
            bool e = in[i], frame = d.rs1 == 29 || d.rs1 == 30;
            if (e && (uses_of(&d) & BIT(31)) && !(d.opcode == OP_JALR && d.rd == 0 && d.imm == 0)) {
                if (d.opcode != OP_STW || d.rs1 == 31 || !frame) found = true;
                else {
                    uint32_t ld_ = OP_LDW | (uint32_t)d.rs1 << 15 | (uint32_t)d.imm << 20, q = 0;
                    while (q < nslot && slot[q] != ld_) q++;
                    if (q == nslot) {
                        if (nslot == 8) found = true;
                        else { slot[nslot++] = ld_; more = true; }
                    }
                }
            }
            bool back = false;
            if (d.opcode == OP_LDW) for (uint32_t q = 0; q < nslot; q++) back |= (w[lo + i] & ~(31u << 7)) == slot[q];
            if (back && d.rd != 31) found = true;
            if (back) e = true;
            else if (defs_of(&d) & BIT(31)) e = false;
            uint8_t k = l[lo + i].kind;
            if (k == L_CALL) e = false;
            if (!e) continue;
            int32_t t = l[lo + i].t - (int32_t)lo;
            if ((k == L_JUMP || k == L_BRANCH) && t >= 0 && t < (int32_t)n && !in[t]) { in[t] = 1; more = true; }
            if (k <= L_BRANCH) in[i + 1] = 1;
            if (k == L_STOP && !table) {
                table = more = true;
                for (uint32_t j = 1; j < n; j++) in[j] |= !to[j] && l[lo + j - 1].kind >= L_JUMP && l[lo + j - 1].kind != L_CALL;
            }
        }
    }
    free(in); free(to);
    return found;
}
// May the function at addr be called through a pointer: is its address in
// the data, or made by lui and addi for more than the call after them?
static bool address_taken(uint32_t addr) {
    const uint32_t *w = (const uint32_t *)ft_ld.cpu->mem_base;
    for (uint32_t a = ft_ld.cpu->code_limit / 4; a < ft_ld.cpu->data_limit / 4; a++) if (w[a] == addr) return true;
    for (uint32_t i = 0; i < ft_ld.cpu->code_limit / 4; i++) {
        if ((w[i] & 127) != OP_LUI) continue;
        uint32_t rd = w[i] >> 7 & 31, hi = (uint32_t)decode_instruction(w[i]).imm;
        if (addr - hi + 2048 >= 4096) continue;
        for (uint32_t j = i + 1; j < i + 64 && j < ft_ld.cpu->code_limit / 4; j++) {
            decoded_inst_t d = decode_instruction(w[j]);
            if (d.opcode == OP_ADDI && d.rs1 == rd && hi + (uint32_t)d.imm == addr && known_pointer(4 * (j + 1)) != addr) return true;
        }
    }
    return false;
}
static uint8_t *private_conventions(void) {
    const dbt_cpu_state_t *cpu = ft_ld.cpu;
    const uint32_t *w = (const uint32_t *)cpu->mem_base;
    uint32_t n = cpu->code_limit / 4, ns = ft_ld.ns;
    uint8_t *priv = calloc(ns ? ns : 1, 1), *todo = malloc(ns ? ns : 1), *starts = calloc((size_t)n + 1, 1);
    li_t *l = calloc((size_t)n + 2, sizeof(li_t));
    uint16_t *ans = calloc(ns ? ns : 1, sizeof(uint16_t));
    uint32_t *jumps = malloc(((size_t)n + 1) * sizeof(uint32_t)), nj = 0;
    for (uint32_t k = 0; k < ns; k++) {
        // 2: it makes a frame first (addi sp, sp, -N), as all that take `...' do
        uint32_t f = w[ft_ld.starts[k] / 4];
        starts[ft_ld.starts[k] / 4] = (f & 0xFFFFF) == (OP_ADDI | 29u << 7 | 29u << 15) && f >> 31 ? 2 : 1;
    }
    uint32_t *lrs = NULL, nlr = 0, clr = 0;         // where lr is read, and not to return
    // what most instructions read and write, by opcode: 1 rs1, 2 rs2, 4 rd
    uint8_t rw[128];
    for (uint32_t op = 0; op < 128; op++) {
        decoded_inst_t d = decode_instruction(op | 1u << 7 | 2u << 15 | 3u << 20);
        uint32_t u = uses_of(&d), f = defs_of(&d);
        bool jumps = op == OP_JAL || op == OP_JALR || op == OP_HALT || d.format == FMT_B;
        rw[op] = jumps || fp_op((uint8_t)op) ? 0x80 : (u & BIT(2) ? 1 : 0) | (u & BIT(3) ? 2 : 0) | (f & BIT(1) ? 4 : 0);
    }
    uint32_t back = 0, starts_at = 0, saved_in = ~0u;   // the load of lr's last save; the function; the one it was in
    for (uint32_t i = 0; i < n; i++) {
        uint8_t m = rw[w[i] & 127];
        if (starts[i]) starts_at = i;
        l[i].t = -1; l[i].to = (int32_t)n;
        bool link = (w[i] & ~(31u << 7)) == back && (w[i] >> 7 & 31) != 31;     // loads what was saved of lr
        if ((w[i] >> 15 & 31) == 31 || (w[i] >> 20 & 31) == 31) {
            decoded_inst_t d = decode_instruction(w[i]);
            if ((uses_of(&d) & BIT(31)) && !(d.opcode == OP_JALR && d.rd == 0 && d.imm == 0)) {
                // a save in the frame: most functions have one, and not two
                bool save = d.opcode == OP_STW && d.rs2 == 31 && (d.rs1 == 29 || d.rs1 == 30);
                link = !save || starts_at == saved_in;
                if (save) { back = OP_LDW | (uint32_t)d.rs1 << 15 | (uint32_t)d.imm << 20; saved_in = starts_at; }
            }
        }
        if (link) {
            if (nlr == clr) { clr = clr ? 2 * clr : 1024; lrs = realloc(lrs, clr * sizeof(uint32_t)); }
            lrs[nlr++] = i;
        }
        if (!(m & 0x80)) {
            l[i].use = ((m & 1 ? BIT(w[i] >> 15 & 31) : 0) | (m & 2 ? BIT(w[i] >> 20 & 31) : 0)) & LIVE_TEN;
            l[i].def = (m & 4 ? BIT(w[i] >> 7 & 31) : 0) & LIVE_TEN;
            continue;
        }
        decoded_inst_t d = decode_instruction(w[i]);
        uint32_t t = 4 * i + (uint32_t)d.imm + (d.format == FMT_B ? 4 : 0);    // a branch's is from the next
        int32_t ti = t < cpu->code_limit && !(t & 3) ? (int32_t)(t / 4) : -1;
        if (d.format != FMT_B && (d.opcode == OP_JAL || d.opcode == OP_JALR || d.opcode == OP_HALT)) l[i].def = 0xFFFF;
        if (d.opcode == OP_JAL) { l[i].kind = d.rd ? L_CALL : L_JUMP; l[i].t = ti; }
        else if (d.opcode == OP_JALR && d.rd) {
            l[i].kind = L_CALL; l[i].use = BIT(d.rs1) & LIVE_TEN;
            t = known_pointer(4 * i);
            if (t) l[i].t = (int32_t)(t / 4);
        }
        else if (d.opcode == OP_JALR && d.rs1 == 31) { l[i].kind = L_RET; l[i].to = (int32_t)n + 1; }
        else if (d.opcode == OP_JALR) { l[i].kind = L_STOP; l[i].use = BIT(d.rs1) & LIVE_TEN; }
        else if (d.format == FMT_B) { l[i].kind = L_BRANCH; l[i].t = ti; l[i].use = uses_of(&d) & LIVE_TEN; }
        else if (d.opcode == OP_HALT) l[i].kind = L_STOP;
        else { l[i].use = uses_of(&d) & LIVE_TEN; l[i].def = defs_of(&d) & LIVE_TEN; }
        if ((l[i].kind == L_JUMP || l[i].kind == L_BRANCH) && l[i].t >= 0) jumps[nj++] = i;
    }
    // 1: to do; 2: jumps into the middle of another, whose code may change
    memset(todo, 1, ns ? ns : 1);
    for (uint32_t j = 0, k = 0; j < nj; j++) {
        uint32_t i = jumps[j], t = (uint32_t)l[i].t;
        while (k + 1 < ns && ft_ld.starts[k + 1] / 4 <= i) k++;        // the function it is in
        uint32_t lo = ns ? ft_ld.starts[k] / 4 : 0;
        if (t >= lo && (k + 1 == ns || t < ft_ld.starts[k + 1] / 4)) l[t].back |= t <= i;
        else if (starts[t] == 2 && l[i].kind == L_JUMP) { l[i].t = -2 - l[i].t; continue; }    // one that may store all ten: not followed
        else if (ns) todo[k] = 3;
        l[i].to = (int32_t)t;
    }
    free(jumps);
    // and one that runs on into the next
    for (uint32_t k = 0; k + 1 < ns; k++) {
        uint32_t hi = ft_ld.starts[k + 1] / 4;
        if (hi && l[hi - 1].kind <= L_BRANCH) todo[k] = 3;
    }
    for (bool more = true; more;) {
        more = false;
        for (uint32_t k = ns; k-- > 0;) {
            if (!todo[k]) continue;
            bg_check();
            uint32_t lo = ft_ld.starts[k] / 4, hi = fn_end(ft_ld.starts[k]) / 4;
            bool fresh = todo[k] & 1;
            todo[k] &= 2;
            l[n + 1].live = ans[k];
            if (!live_ten(l, lo, hi) && !fresh) continue;
            if (todo[k]) more = true;
            for (uint32_t i = lo; i < hi; i++) {
                uint32_t a = l[i].kind == L_CALL ? l[i + 1].live & LIVE_ANS : ans[k];
                int32_t t = l[i].t < -1 ? -2 - l[i].t : l[i].t;
                bool on = i + 1 == hi && l[i].kind <= L_BRANCH;     // runs on into the next function
                if (!a) continue;
                if (on && k + 1 < ns && (ans[k + 1] | a) != ans[k + 1]) {
                    ans[k + 1] |= (uint16_t)a; todo[k + 1] |= 1; more = true;
                }
                if (t < 0 || l[i].kind == L_PLAIN || (l[i].kind == L_CALL && i + 1 == hi)) continue;
                if (l[i].kind != L_CALL && (uint32_t)t >= lo && (uint32_t)t < hi) continue;
                int nst; uint32_t rd[4], v[4], ta = ft_through_stubs(cpu, 4 * (uint32_t)t, &nst, rd, v);
                int to = ft_start_index(ta);
                if (to < 0 && l[i].kind != L_CALL && ta < cpu->code_limit) to = start_before(ta);      // into the middle of one
                if (to < 0 || (ans[to] | a) == ans[to]) continue;
                ans[to] |= (uint16_t)a;
                todo[to] |= 1;
                more = true;
            }
        }
    }
    bool links = false;
    for (uint32_t q = 0, end = 0; q < nlr; q++) {
        int k = start_before(4 * lrs[q]);
        if (k < 0 || lrs[q] < end) continue;        // looked at already
        end = fn_end(ft_ld.starts[k]) / 4;
        if (!reads_link(l, w, ft_ld.starts[k] / 4, end)) continue;
        priv[k] = PRIV_LINK;
        links = true;
    }
    free(lrs);
    for (bool more = links; more;) {                // what ends in one hands on its own
        more = false;
        for (uint32_t k = ns; k-- > 0;) {
            uint32_t lo = ft_ld.starts[k] / 4, hi = fn_end(ft_ld.starts[k]) / 4;
            for (uint32_t i = lo; i < hi && !priv[k]; i++) {
                int to = -1;
                if (i + 1 == hi && l[i].kind <= L_BRANCH && k + 1 < ns && priv[k + 1]) to = (int)k + 1;
                if (l[i].kind == L_JUMP || l[i].kind == L_BRANCH) {
                    int32_t t = l[i].t < -1 ? -2 - l[i].t : l[i].t;
                    if (t < 0 || ((uint32_t)t >= lo && (uint32_t)t < hi)) continue;
                    int nst; uint32_t rd[4], v[4], ta = ft_through_stubs(cpu, 4 * (uint32_t)t, &nst, rd, v);
                    if (ta < cpu->code_limit) to = start_before(ta);
                }
                if (to >= 0 && priv[to]) { priv[k] = PRIV_LINK; more = true; }
            }
        }
    }
    for (uint32_t k = 0; k < ns && links && !ft_ld.link_taken; k++) if (priv[k] && address_taken(ft_ld.starts[k])) ft_ld.link_taken = true;
    for (uint32_t k = 0; k < ns; k++)
        priv[k] |= (ans[k] ? PRIV_ANSWERS : 0) | (l[ft_ld.starts[k] / 4].live & (BIT(1) | BIT(2)) ? PRIV_TAKES : 0);
    free(l); free(ans); free(todo); free(starts);
    return priv;
}

// 1 if what is at addr keeps the convention, 0 if not, or -1 - k: as
// function k does (*k its index either way, or -1)
static int conf_target(uint32_t addr, int *k) {
    const dbt_cpu_state_t *cpu = ft_ld.cpu;
    int nstub; uint32_t rd[4], v[4];
    *k = -1;
    addr = ft_through_stubs(cpu, addr, &nstub, rd, v);
    for (int q = 0; q < nstub; q++) if (!(CALLDEF & BIT(rd[q]))) return 0;
    int hk = dbt_hook_at(cpu, addr);        // a function of the tier is a hook too, and may not keep it
    if (hk >= 0 && !cpu->hooks[hk].tier_fn) return 1;
    if (cpu->intrinsics_enabled && (addr == cpu->intrinsic_memcpy || addr == cpu->intrinsic_memmove ||
                                    addr == cpu->intrinsic_memset || addr == cpu->intrinsic_memcmp))
        return 1;
    *k = ft_start_index(addr);
    if (*k < 0 || ft_ld.priv[*k]) return 0;
    if (ft_ld.conf[*k] < 0) {
        fn_t c = { .shape_only = true };
        fn_init(&c, addr);
        ft_ld.conf[*k] = c.n > 0 && analyse(&c) == NULL ? CONF_SHAPE : 0;
        fn_free(&c);
    }
    return ft_ld.conf[*k] == CONF_SHAPE ? -1 : ft_ld.conf[*k];
}
// Its own shape, and that of every function it ends in by a jump, however
// many jumps on: the last one returns to the caller
static bool conforming(uint32_t addr) {
    int k, r = conf_target(addr, &k);
    if (r >= 0) return r;
    const uint32_t *w = (const uint32_t *)ft_ld.cpu->mem_base;
    int *todo = malloc(sizeof(int)), n = 1, cap = 1;
    todo[0] = k;
    bool ok = true;
    for (int q = 0; q < n && ok; q++) {
        uint32_t lo = ft_ld.starts[todo[q]], hi = fn_end(lo);
        for (uint32_t a = lo; a < hi && ok; a += 4) {
            if ((w[a / 4] & 0xFFF) != OP_JAL) continue;             // jal zero
            uint32_t t = a + (uint32_t)decode_instruction(w[a / 4]).imm;
            if (t >= lo && t < hi) continue;
            int to;
            r = conf_target(t, &to);
            if (r >= 0) { ok = r; continue; }
            bool seen = false;
            for (int m = 0; m < n && !seen; m++) seen = todo[m] == to;
            if (seen) continue;
            if (n == cap) { cap *= 2; todo = realloc(todo, cap * sizeof(int)); }
            todo[n++] = to;
        }
    }
    if (ok) for (int q = 0; q < n; q++) ft_ld.conf[todo[q]] = 1;
    else ft_ld.conf[k] = 0;
    free(todo);
    return ok;
}

static const char *analyse(fn_t *fn) {
    int n = fn->n;
    if (n <= 0) return "empty";
    // successors
    for (int i = 0; i < n; i++) {
        fi_t *x = &fn->f[i];
        const decoded_inst_t *d = &x->in;
        if (!fn->shape_only && !supported(d)) return "an instruction the tier does not take";
        if (!fn->shape_only && d->rd && ft_ld.priv && (d->opcode == OP_JAL || d->opcode == OP_JALR)) {
            uint32_t t = d->opcode == OP_JAL ? x->pc + (uint32_t)d->imm : known_pointer(x->pc);
            if (t || d->opcode == OP_JAL) {
                int ns; uint32_t rd[4], v[4];
                int k = ft_start_index(ft_through_stubs(fn->cpu, t, &ns, rd, v));
                if (k >= 0 && (ft_ld.priv[k] & PRIV_LINK)) return "calls one that reads the address it returns to";
            } else if (ft_ld.link_taken) return "calls through a pointer, and what reads the address it returns to may be there";
        }
        if (!fn->shape_only && d->opcode == OP_JAL && fn->nnocall) {
            int ns; uint32_t rd[4], v[4], t = ft_through_stubs(fn->cpu, x->pc + d->imm, &ns, rd, v);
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
    // what a word in rodata points to, as the lifter finds tables, and a
    // label whose address the function makes itself, with lui and addi (C's
    // goto *p; COBOL's PERFORM comes back by one).  One it misses goes back
    // to the blocks at the jump.
    fn->norph = 0;
    if (ijump) {
        bool *isorph = calloc(n, 1);
        uint32_t hi[32], known = 0;
        for (int i = 0; i < n; i++) {
            const decoded_inst_t *d = &fn->f[i].in;
            if (d->opcode == OP_ADDI && (known & BIT(d->rs1))) {
                uint32_t a = hi[d->rs1] + (uint32_t)d->imm;
                if (a > fn->start && a < fn->start + 4u * n && !(a & 3) && !isorph[(a - fn->start) / 4]) {
                    int t = (int)((a - fn->start) / 4);
                    isorph[t] = true; reached[t] = true; fn->orph[fn->norph++] = t;
                }
            }
            known &= ~fn->f[i].writes;
            if (d->opcode == OP_LUI && d->rd) { known |= BIT(d->rd); hi[d->rd] = (uint32_t)d->imm; }
        }
        uint32_t lo = 0, up = fn->nptrs;
        while (lo < up) { uint32_t m = (lo + up) / 2; if (fn->ptrs[m] < fn->start) lo = m + 1; else up = m; }
        for (uint32_t k = lo; k < fn->nptrs && fn->ptrs[k] < fn->start + 4u * n; k++) {
            int t = (int)((fn->ptrs[k] - fn->start) / 4);
            if ((fn->ptrs[k] & 3) || isorph[t]) continue;
            isorph[t] = true; reached[t] = true; fn->orph[fn->norph++] = t;
        }
        free(isorph);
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

    // dataflow to a fixed point.  Ways meet at the targets of jumps and
    // branches, and at the start: a state is kept for each, and one is
    // carried along between them.
    fn->join = calloc(n, sizeof(int));
    int nj = 0;
    fn->join[0] = ++nj;
    for (int i = 0; i < n; i++) {
        const fi_t *x = &fn->f[i];
        for (int k = 0; k < x->nsucc; k++)
            if (x->succ[k] != i + 1 && !fn->join[x->succ[k]]) fn->join[x->succ[k]] = ++nj;
        if (x->succ == fn->orph && fn->norph)
            for (int k = 0; k < x->nsucc; k++) if (!fn->join[x->succ[k]]) fn->join[x->succ[k]] = ++nj;
    }
    sst_t *js = fn->js = malloc(sizeof(sst_t) * (size_t)nj);
    int *at = malloc(sizeof(int) * (size_t)nj), nat = 0;        // the joins, in order
    bool *todo = calloc(n, 1);
    for (int k = 0; k < nj; k++) js[k].set = false;
    for (int i = 0; i < n; i++) if (fn->join[i]) at[nat++] = i;
    js[0] = (sst_t){ .set = true, .O = CSMASK };
    todo[0] = true;
    const char *why = NULL;
    sst_t cur;
    for (bool more = true; more && !why;) {
        more = false;
        for (int a = 0; a < nat && !why; a++) {
            if (!todo[at[a]]) continue;
            todo[at[a]] = false;
            cur = js[fn->join[at[a]] - 1];
            for (int i = at[a]; i >= 0;) {
                if ((why = step(fn, i, &cur))) break;
                const fi_t *x = &fn->f[i];
                int next = -1;
                for (int k = 0; k < x->nsucc; k++) {
                    int s = x->succ[k];
                    if (!fn->join[s]) { next = s; continue; }   // i + 1, and no other way to it
                    sst_t *t = &js[fn->join[s] - 1];
                    if (!t->set) *t = cur;
                    else if (!merge(t, &cur)) continue;
                    todo[s] = true;
                    if (s <= i) more = true;                    // else later in this round
                }
                i = next;
            }
        }
    }
    // final pass with the converged states: kinds and frame offsets
    ist_t *st = fn->st;
    memset(st, 0, sizeof(ist_t) * n);
    for (int a = 0; a < nat && !why; a++) {
        cur = js[fn->join[at[a]] - 1];
        for (int i = at[a]; cur.set && i < n && !why; i++) {
            st[i] = (ist_t){ true, cur.spx, cur.sp };
            if (cur.spx) { why = "sp not constant"; break; }
            uint32_t own = cur.O & CSMASK & ~BIT(31) & (cur.O & 1 ? ~cur.sm : ~0u);
            if ((why = step(fn, i, &cur))) break;
            // a register of its caller's, read: passed by a convention of its
            // own.  Written on some way here and not on another, it is C's use
            // of what it has not set; saved and then read after a call, it is
            // that call's answer (an exact one).
            if (fn->shape_only && fn->f[i].kind != K_SAVE && (fn->f[i].reads & own))
                why = "reads a callee-saved register";
            const fi_t *x = &fn->f[i];
            bool on = false;
            for (int k = 0; k < x->nsucc; k++) if (x->succ[k] == i + 1 && !fn->join[i + 1]) on = true;
            if (!on) break;
        }
    }
    free(at); free(todo);
    if (why) return why;
    if (!st[0].set) return "empty";
    fn->f[0].frame = false;              // checked by itself: a deopt cannot go back to the entry
    return NULL;
}

// The whole state on entry to instruction i, one that is reached
sst_t ft_state_at(fn_t *fn, int i) {
    int j = i;
    while (!fn->join[j]) j--;
    sst_t s = fn->js[fn->join[j] - 1];
    for (; j < i; j++) {
        fi_t keep = fn->f[j];
        step(fn, j, &s);
        fn->f[j] = keep;
    }
    return s;
}

// ---------------------------------------------------------------------------
// What is dropped, what is live, what differs from cr
// ---------------------------------------------------------------------------

// plan, in three: what does not depend on the callees' arguments (which
// saves are dropped, which calls are exact or direct, what may differ from
// cr); uses and liveness, which do; and what follows from liveness
// A jal's target as a function's start index, or -1: through linker stubs
// that set only r1 or r2, which no function reads at its entry
int ft_callee_index(const fi_t *x) {
    int n; uint32_t rd[4], v[4];
    uint32_t t = ft_through_stubs(ft_ld.cpu, x->pc + (uint32_t)x->in.imm, &n, rd, v);
    for (int k = 0; k < n; k++) if (rd[k] > 2) return -1;
    return ft_start_index(t);
}

static void plan_flow(fn_t *fn) {
    int n = fn->n;
    fi_t *f = fn->f;
    // a save slot is dropped when nothing but its restores reads it
    for (int i = 0; i < n; i++) f[i].drop = false;
    if (!fn->keep_saves) {
        // the frame's loads other than restores, once
        int *ld_ = malloc((n > 0 ? n : 1) * sizeof(int)), nl = 0;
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
    fn->has_exact = fn->lost;
    for (int i = 0; i < n; i++) {
        f[i].exact = false;
        if (!fn->st[i].set || (f[i].kind != K_CALL && f[i].kind != K_TAIL)) continue;
        uint32_t t = f[i].in.opcode == OP_JAL ? f[i].pc + (uint32_t)f[i].in.imm : known_pointer(f[i].pc);
        f[i].exact = f[i].kind == K_TAIL ? t && !conforming(t) : t ? !conforming(t) : !ft_entries;
        if (f[i].exact) fn->has_exact = true;
    }
    fn->has_direct = false;
    for (int i = 0; i < n; i++) {
        f[i].direct = false;
        if (!fn->st[i].set || f[i].kind != K_CALL || f[i].exact || !ft_ld.tiered) continue;
        int k = f[i].in.opcode == OP_JAL ? ft_callee_index(&f[i]) : -1;
        f[i].direct = k >= 0 && ft_ld.tiered[k];
        if (f[i].direct) fn->has_direct = true;
    }
    for (int i = 0; i < n; i++) {
        f[i].callee = -1;
        if (f[i].direct) f[i].callee = ft_callee_index(&f[i]);
        else if (fn->st[i].set && f[i].kind == K_TAIL && f[i].in.opcode == OP_JAL && !f[i].exact && ft_ld.tiered) {
            int k = ft_callee_index(&f[i]);
            if (k >= 0 && ft_ld.tiered[k]) f[i].callee = k;
        }
    }
    for (int i = 0; i < n; i++) {   // a call through a pointer may be a BLR (tier_pointer_call)
        f[i].dual = fn->st[i].set && f[i].kind == K_CALL && f[i].in.opcode == OP_JALR && ft_entries && !f[i].exact;
        // and under S32_FTIER=jit, a call to a function a later wave may
        // translate (tier_later_call)
        if (fn->st[i].set && f[i].kind == K_CALL && f[i].in.opcode == OP_JAL && !f[i].exact && !f[i].direct &&
            ft_jit_done && ft_entries) {
            int k = ft_callee_index(&f[i]);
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
                // either way: what may differ stays so, r1 and r2 come back
                // in registers, and sp stays where it is (cr may have the
                // callee's own)
                o &= ~CALLDEF; o |= BIT(1) | BIT(2) | BIT(29) | BIT(31); fn->has_calls = true;
            }
            else if (f[i].kind == K_CALL && f[i].exact) {
                // cr is the truth after it, callee-saved registers too
                o &= ~(CALLDEF | BIT(29) | CSMASK); o |= BIT(31); fn->has_calls = true;
            }
            else if (f[i].kind == K_CALL && f[i].callee >= 0) {
                // to a register entry: r1 and r2 come back in registers,
                // and sp stays where it is (the callee may have left its own in cr)
                o &= ~CALLDEF; o |= BIT(1) | BIT(2) | BIT(29) | BIT(31); fn->has_calls = true;
            }
            else if (f[i].kind == K_CALL) { o &= ~(CALLDEF | BIT(29)); o |= BIT(31); fn->has_calls = true; }
            else if (f[i].kind == K_RESTORE && fn->has_exact) o |= BIT(d->rd);   // from the entry copy
            else if (f[i].kind == K_RESTORE) o &= ~BIT(d->rd);
            else if (f[i].kind != K_TAIL && f[i].kind != K_RET && f[i].kind != K_TJUMP && f[i].kind != K_LEAVE) o |= f[i].writes;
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

// Called again when a callee's arguments have grown: the uses only grow
// then, so liveness goes on from what it was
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
            u = (x->exact ? ~0u : ((x->callee >= 0 ? ft_ld.args[x->callee] : ARGMASK) | BIT(29))) & x->dirty_in;
            if (d->opcode == OP_JALR) u |= BIT(d->rs1);
            df = CALLDEF | (x->exact ? CSMASK & ~BIT(31) : 0) ;
            break;
        case K_TAIL:
            u = (x->exact ? ~0u : (x->callee >= 0 ? ft_ld.args[x->callee] : ARGMASK) | BIT(29) | (fn->has_exact ? CSMASK : 0)) &
                x->dirty_in;
            if (d->opcode == OP_JALR) u |= BIT(d->rs1);
            break;
        case K_RET:
            u = (BIT(1) | BIT(2) | (fn->has_exact ? CSMASK : 0)) & x->dirty_in;
            break;
        case K_TJUMP:
            u = BIT(d->rs1);                // and all the function touches: below
            break;
        case K_LEAVE:
            break;                          // the same
        default:
            if (x->kind == K_RESTORE) { df = BIT(d->rd); break; }
            if (is_store(d->opcode) && x->drop) break;
            u = x->reads;
            if (d->opcode != OP_JAL) df = x->writes;
        }
        x->use = u & ~1u;
        x->def = df & ~1u;
    }
    // a target not in a table goes back to the blocks with all the
    // function reads or writes: valid in host registers at the jump.  And
    // the arguments and sp: code past the jump may read an argument this
    // function never does, and a caller passes them in registers only to
    // an entry that takes them (DBT-36)
    uint32_t touched = ARGMASK | BIT(29);
    for (int i = 0; i < n; i++) if (fn->st[i].set) touched |= f[i].use | f[i].def;
    for (int i = 0; i < n; i++) if (fn->st[i].set && (f[i].kind == K_TJUMP || f[i].kind == K_LEAVE)) f[i].use |= touched;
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

static bool is_set(uint8_t op) {
    return op == OP_SLT || op == OP_SLTU || op == OP_SEQ || op == OP_SNE || op == OP_SGT || op == OP_SGTU || op == OP_SLE ||
           op == OP_SLEU || op == OP_SGE || op == OP_SGEU || op == OP_SLTI || op == OP_SLTIU;
}

// In the straight line from..to, is what `from' puts in r read only by `use'?
static bool only_use(const fn_t *fn, int from, int r, int use, int to) {
    const fi_t *f = fn->f;
    for (int i = from + 1; i <= to; i++) {
        if (i != use && (f[i].use & BIT(r))) return false;
        if (f[i].def & BIT(r)) return i >= use;
    }
    return !(f[to].live_out & BIT(r));
}
// In that line, the last to write r before `at', or -1
static int def_before(const fn_t *fn, int lo, int at, int r) {
    for (int i = at - 1; i >= lo; i--) if (fn->f[i].def & BIT(r)) return i;
    return -1;
}
static bool written(const fn_t *fn, int from, int to, int r) {      // after from, before to
    for (int i = from + 1; i < to; i++) if (fn->f[i].def & BIT(r)) return true;
    return false;
}

// clang's select without a branch, F ^ ((T ^ F) & -c) with c from a set
// (or the same about T; or D ^ F some other way, a constant D, or no F):
// the compare, and one csel by its flags, where nothing made between them
// touches the flags.  Five instructions that wait for each other become
// two (the blocks have their own: DBT-34).  npred: the ways to each.
static void plan_selects(fn_t *fn, const int *npred) {
    fi_t *f = fn->f;
    for (int l = 0; l < fn->n; l++) { f[l].cmp = f[l].cset = f[l].gone = false; f[l].sel = 0; }
    fn->nsel = 0;
    // first the xors at the end of the whole form, then what ands are left
    for (int pass = 0; pass < 2; pass++) {
        int lo = 0;                                 // where the straight line to l begins
        for (int l = 0; l < fn->n; l++) {
            if (l && (npred[l] != 1 || ft_is_lh(f[l].pc) || !fn->st[l - 1].set || f[l - 1].nsucc != 1 || f[l - 1].succ[0] != l ||
                      f[l].fchk || f[l - 1].kind == K_CALL)) lo = l;    // nor over a call, or where it may go back to the blocks
            const decoded_inst_t *d = &f[l].in;
            if (!fn->st[l].set || f[l].kind != K_NONE || !d->rd || f[l].gone || f[l].sel) continue;
            if (pass ? d->opcode != OP_AND && d->opcode != OP_ANDI : d->opcode != OP_XOR) continue;
            for (int way = 0; way < 4 && !f[l].sel; way++) {
                int k = l, z = 0;
                if (pass == 0) {                    // z ^ y, y = x & m
                    int y = way & 1 ? d->rs1 : d->rs2;
                    z = way & 1 ? d->rs2 : d->rs1;
                    if (!y || !z || y == z) continue;
                    k = def_before(fn, lo, l, y);
                    if (k < 0 || (f[k].in.opcode != OP_AND && f[k].in.opcode != OP_ANDI) || f[k].sel || f[k].gone ||
                        !only_use(fn, k, y, l, l)) continue;
                } else if (way & 1) continue;
                bool con = f[k].in.opcode == OP_ANDI;
                int m = way & 2 || con ? f[k].in.rs1 : f[k].in.rs2, x = con ? 0 : way & 2 ? f[k].in.rs2 : f[k].in.rs1;
                if (!m || (!con && (!x || m == x))) continue;
                int j = def_before(fn, lo, k, m);
                if (j < 0 || f[j].in.opcode != OP_SUB || f[j].kind != K_NONE || f[j].in.rs1 != 0 || !f[j].in.rs2) continue;
                int c = f[j].in.rs2, i = def_before(fn, lo, j, c);
                if (i < 0 || !is_set(f[i].in.opcode) || f[i].kind != K_NONE) continue;
                bool flags = true;
                for (int q = i + 1; q < l && flags; q++) flags = f[q].gone || f[q].sel || ft_host_keeps_flags(&f[q]);
                if (!flags) continue;
                if (pass) { f[l].sel_how = con ? SEL_K : SEL_REG; f[l].sel_t = (uint8_t)x; }
                else if (con) f[l].sel_how = SEL_KXOR;
                else {
                    if (written(fn, k, l, x)) continue;             // x stays where it is, the and not made
                    f[l].sel_how = SEL_XOR; f[l].sel_t = (uint8_t)x;
                    // x = w ^ z made for this alone, and w (in x's own
                    // register, as a rule) and z still as they were: w
                    int p = def_before(fn, lo, k, x);
                    int w = p < 0 || f[p].in.opcode != OP_XOR || f[p].kind != K_NONE || f[p].sel || f[p].gone ? 0 :
                            f[p].in.rs1 == z ? f[p].in.rs2 : f[p].in.rs2 == z ? f[p].in.rs1 : 0;
                    bool there = w && w != z && f[p].in.rd != z && !written(fn, p, l, z) && only_use(fn, p, x, k, l);
                    for (int q = p + 1; q < l && there; q++) if ((f[q].def & BIT(w)) && q != k) there = false;
                    if (there) { f[l].sel_how = SEL_REG; f[l].sel_t = (uint8_t)w; f[p].gone = true; }
                }
                f[l].sel = i + 1; f[l].sel_f = (uint8_t)z; f[l].sel_k = con ? f[k].in.imm : 0;
                fn->nsel++;
                if (k != l) f[k].gone = true;
                bool neg = only_use(fn, j, m, k, l);    // the mask, and the set's result, if only this reads them
                if (neg) f[j].gone = true;
                if (!f[i].cmp) f[i].cmp = f[i].cset = true;
                if (neg && only_use(fn, i, c, j, l)) f[i].cset = false;
            }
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
    plan_selects(fn, npred);
    free(npred);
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

static void allocate(fn_t *fn) {
    // a use counts 8 times for each loop it is in (a backward edge from j
    // to h <= j makes a loop of h..j; near enough for compiled code)
    int n = fn->n;
    int *depth = calloc(n + 1, sizeof(int));    // first where it changes
    for (int j = 0; j < n; j++) {
        if (!fn->st[j].set) continue;
        for (int k = 0; k < fn->f[j].nsucc; k++) {
            int h = fn->f[j].succ[k];
            if (h <= j) { depth[h]++; depth[j + 1]--; }
        }
    }
    for (int j = 1; j < n; j++) depth[j] += depth[j - 1];
    uint32_t across = 0, used = 0;
    uint64_t weight[32] = {0};
    for (int i = 0; i < n; i++) {
        fi_t *x = &fn->f[i];
        if (!fn->st[i].set) continue;
        if (x->kind == K_CALL) across |= x->live_out & ~x->def;
        uint32_t m = x->use | x->def | x->live_in;
        used |= m;
        uint64_t w = 1ull << (3 * (depth[i] < 6 ? depth[i] : 6));
        for (uint32_t m2 = x->use | x->def; m2; m2 &= m2 - 1) weight[__builtin_ctz(m2)] += w;
    }
    free(depth);
    used &= ~1u;
    for (int r = 0; r < 32; r++) { fn->host[r] = -1; fn->slot[r] = -1; fn->hslot[r] = -1; }
    const ft_host_regs_t *H = &ft_host_regs;
    const int NCS = H->ncs, NCL = H->ncl;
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
        if (acr && ncs < NCS) fn->host[best] = H->cs[ncs++];
        else if (ncl < NCL) {
            // where the value arrives or leaves if that is free, else the
            // next in the pool
            int want = H->want[best];
            int h = -1;
            if (want >= 0 && !(cl_taken & BIT(want))) h = want;
            for (int k = 0; h < 0 && k < NCL; k++) if (!(cl_taken & BIT(H->cl[k]))) h = H->cl[k];
            cl_taken |= BIT(h); ncl++;
            fn->host[best] = h;
            if (acr) fn->hslot[best] = 4 * nslot++;
        }
        else if (ncs < NCS) fn->host[best] = H->cs[ncs++];
        else fn->slot[best] = 4 * nslot++;
    }
    for (int r = 0; r < 32; r++) fn->eslot[r] = (fn->Z & BIT(r)) ? 4 * nslot++ : -1;
    fn->dslot = fn->has_direct ? 4 * nslot++ : -1;
    fn->frame_bytes = (nslot * 4 + 15) & ~15;
}

// ---------------------------------------------------------------------------
// The driver
// ---------------------------------------------------------------------------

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
static void bg_check(void);

// What ft_translate made, for the program to see: the hooks, the register
// entries, the entries at loop heads and the accesses that may fault.
// Nothing the running program or the dispatcher reads is written before
// this, by the thread that runs them
static void ft_install(dbt_cpu_state_t *cpu) {
    for (int i = 0; i < ft_ld.nnew; i++) {
        uint32_t addr = cpu->hooks[cpu->num_hooks].guest_addr;
        int k = ft_ld.fresh[i].k;
        cpu->num_hooks++;
        if (addr < cpu->hook_lo) cpu->hook_lo = addr;
        if (addr > cpu->hook_hi) cpu->hook_hi = addr;
        if (k < 0) continue;
        if (addr < cpu->code_limit) ft_entries[addr / 4] = (uint32_t)((uint8_t *)ft_ld.inner[k] - ft_buf);     // the register entry
        if (ft_lh) jit_translated(k, ft_ld.fresh[i].nosr);
    }
    ft_ld.nnew = 0;
    if (ft_osr_at) for (; ft_ld.nosr_in < ft_nosr; ft_ld.nosr_in++) ft_osr_at[ft_osr[ft_ld.nosr_in].pc / 4] = ft_ld.nosr_in + 1;
    ft_nacc_in = ft_nacc;
}
static int ft_translate(dbt_cpu_state_t *cpu, cand_t *cand, int ncand, bool all, bool verbose) {
    int done = 0;
    size_t used0 = ft_used;
    struct timespec t0, t1, t2;
    clock_gettime(CLOCK_MONOTONIC, &t0);
    // A worklist: a function whose arguments grew has its callers
    // looked at again.  The arguments only grow, so it ends.
    for (int c = 0; c < ncand; c++) plan_flow(&cand[c].fn);
    int *off = calloc(ft_ld.ns + 2, sizeof(int)), *callers, *queue = malloc((ncand ? ncand : 1) * sizeof(int));
    bool *inq = calloc(ncand ? ncand : 1, 1);
    for (int c = 0; c < ncand; c++)
        for (int i = 0; i < cand[c].fn.n; i++)
            if (cand[c].fn.st[i].set && cand[c].fn.f[i].callee >= 0) off[cand[c].fn.f[i].callee + 2]++;
    for (uint32_t k = 0; k < ft_ld.ns; k++) off[k + 2] += off[k + 1];
    callers = malloc((off[ft_ld.ns + 1] ? off[ft_ld.ns + 1] : 1) * sizeof(int));
    for (int c = 0; c < ncand; c++)
        for (int i = 0; i < cand[c].fn.n; i++)
            if (cand[c].fn.st[i].set && cand[c].fn.f[i].callee >= 0) callers[off[cand[c].fn.f[i].callee + 1]++] = c;
    // now callers of k are callers[off[k] .. off[k + 1])
    int qh = 0, qn = 0, steps = 0;
    for (int c = 0; c < ncand; c++) if (cand[c].k >= 0) { queue[qn++] = c; inq[c] = true; }
    bool settled = true;
    while (qn) {
        int c = queue[qh]; qh = (qh + 1) % ncand; qn--; inq[c] = false;
        bg_check();
        if (++steps > 64 * ncand) { settled = false; break; }
        plan_live(&cand[c].fn);
        int k = cand[c].k;
        uint32_t old = ft_ld.args[k], m = old | (cand[c].fn.f[0].live_in & ARGMASK);
        if (m == old) continue;
        ft_ld.args[k] = m;
        for (int j = off[k]; j < off[k + 1]; j++) {
            int c2 = callers[j];
            if (!inq[c2] && cand[c2].k >= 0) { queue[(qh + qn) % ncand] = c2; qn++; inq[c2] = true; }
        }
    }
    free(off); free(callers); free(queue); free(inq);
    if (!settled)                                           // all of them, then
        for (int c = 0; c < ncand; c++) if (cand[c].k >= 0) ft_ld.args[cand[c].k] = ARGMASK;
    clock_gettime(CLOCK_MONOTONIC, &t1);
    if (verbose) fprintf(stderr, "DBT: ftier: arguments %s in %d steps, %.1f ms\n", settled ? "settled" : "not settled", steps,
                         (t1.tv_sec - t0.tv_sec) * 1e3 + (t1.tv_nsec - t0.tv_nsec) / 1e6);
    for (int c = 0; c < ncand; c++) {
        bg_check();
        fn_t *fn = &cand[c].fn;
        uint32_t addr = cand[c].addr;
        plan_live(fn);
        plan_rest(fn);
        allocate(fn);
        void *code = ft_host_compile(fn);
        if (!code) {
            if (verbose) fprintf(stderr, "DBT: ftier: %s left out: too large, or the code buffer is full\n", cand[c].label);
            if (cand[c].k >= 0) ft_ld.inner[cand[c].k] = ft_host_entry_to_blocks(addr, ft_ld.args[cand[c].k]);
        } else {
            dbt_hook_t *hk = &cpu->hooks[cpu->num_hooks + ft_ld.nnew];     // counted by ft_install
            ft_ld.fresh = realloc(ft_ld.fresh, (ft_ld.nnew + 1) * sizeof(*ft_ld.fresh));
            ft_ld.fresh[ft_ld.nnew].k = cand[c].k; ft_ld.fresh[ft_ld.nnew++].nosr = fn->nosr;
            memset(hk, 0, sizeof *hk);
            hk->guest_addr = addr;
            hk->decline_pc = addr;
            hk->tier_fn = code;
            if (cand[c].k >= 0) { ft_ld.code[cand[c].k] = code; ft_ld.inner[cand[c].k] = fn->inner; }
            hk->tier_resumes = true;
            hk->tier_name = cand[c].label;
            cand[c].label = NULL;
            done++;
            ft_selects += fn->nsel;
            if (verbose && (!all || ncand - c <= 4)) {
                int nh = 0, nsp = 0;
                for (int r = 1; r < 32; r++) { if (fn->host[r] >= 0) nh++; if (fn->slot[r] >= 0) nsp++; }
                fprintf(stderr, "DBT: ftier: %s: %d instructions, %d registers held, %d spilled, %d selects%s\n",
                        hk->tier_name, fn->n, nh, nsp, fn->nsel, fn->keep_saves ? ", saves kept" : "");
            }
        }
        free(cand[c].label);
        fn_free(fn);
    }
    clock_gettime(CLOCK_MONOTONIC, &t2);
    if (verbose) fprintf(stderr, "DBT: ftier: %d selects; translated in %.1f ms\n", ft_selects, (t2.tv_sec - t1.tv_sec) * 1e3 + (t2.tv_nsec - t1.tv_nsec) / 1e6);
    // the direct calls: to the functions they were promised
    dbt_jit_writable_begin();
    for (int b = 0; b < ft_ld.nbl; b++) {
        int k = ft_start_index(ft_ld.bl[b].target);
        if (k < 0 || !ft_ld.inner[k]) {
            fprintf(stderr, "DBT: ftier: a direct call to 0x%08X, which was not translated\n", ft_ld.bl[b].target);
            abort();
        }
        ft_host_patch_call(ft_ld.bl[b].site, ft_ld.bl[b].op, ft_ld.inner[k]);
    }
    dbt_jit_writable_end();
    // all this made, and no more: nothing before it was written to
    if (ft_used > used0) dbt_clear_icache(ft_buf + used0, ft_buf + ft_used);
    ft_ld.nbl = 0;
    // a function that was promised and not translated is not called directly
    // by later waves (S32_FTIER=jit)
    for (int c = 0; c < ncand; c++) if (cand[c].k >= 0 && !ft_ld.code[cand[c].k]) ft_ld.tiered[cand[c].k] = false;
    return done;
}

// S32_FTIER=jit[:N]: translate what turns hot.  Each function starts
// with a counter of N (4000), which the blocks count down at its entry and
// at each loop head in it (translate.h).  The first to reach zero starts a
// wave: every function that has used a quarter of its count since the
// last wave is analysed and translated, and its entry block patched into a
// hook stub.  A function is looked at once.
static struct {
    int32_t hot, warm;
    uint32_t *count;                    // per start (ft_ld.starts), counting down at its entry
    uint32_t *loop;                     // and at its loop heads; once translated, 1 while it has entries there
    uint8_t *scanned;                   // per start: its loop heads are marked in ft_lh
    dbt_cpu_state_t *cpu;
    uint64_t osrs;
    uint8_t *done;                      // per start: chosen by a wave, or never a candidate
    uint8_t *over;                      // and that wave installed (or it was left out): nothing to count, but for loop heads
    uint8_t *late;                      // its counter ran out while a wave was being made (S32_FTIER=bg)
    int *chosen, nchosen;               // the wave's functions
    bool bg;
    char **label;
    uint32_t nocall[8]; int nnocall;
    uint32_t *added; int nadded;
    int waves, taken, refused;
    double ms;                          // the wave last made took
    bool verbose;
} jit;
// S32_FTIER=bg: the thread that makes the waves
enum { BG_IDLE, BG_MAKING, BG_MADE };
static struct {
    pthread_t t; pthread_mutex_t m; pthread_cond_t cv;
    int state;                          // BG_IDLE to BG_MAKING and BG_MADE to BG_IDLE by the program's thread
    bool alive, quit;
} bg = { .m = PTHREAD_MUTEX_INITIALIZER, .cv = PTHREAD_COND_INITIALIZER };

static uint32_t *jit_count_at(uint32_t pc) {
    int k = ft_start_index(pc);
    return k >= 0 && !jit.over[k] ? &jit.count[k] : NULL;
}
// a function's loop heads: the targets of its backward branches and jumps,
// its start aside (there it is entered)
static void jit_scan(int k) {
    jit.scanned[k] = 1;
    uint32_t a = ft_ld.starts[k], end = fn_end(a);
    for (uint32_t pc = a; pc + 4 <= end && pc + 4 <= jit.cpu->code_limit; pc += 4) {
        decoded_inst_t d = decode_instruction(*(const uint32_t *)(jit.cpu->mem_base + pc));
        bool back = (is_branch(d.opcode) || (d.opcode == OP_JAL && d.rd == 0)) && d.imm < 0;
        uint32_t t = pc + (uint32_t)d.imm + (is_branch(d.opcode) ? 4 : 0);     // a branch's is from the next
        if (back && t > a && t < pc) __atomic_fetch_or(&ft_lh[t >> 7], 1u << ((t >> 2) & 31), __ATOMIC_RELAXED);
    }
}
static uint32_t *jit_count_in(uint32_t pc) {
    int k = start_before(pc);
    if (k < 0) return NULL;
    if (!jit.scanned[k]) jit_scan(k);
    if (!ft_is_lh(pc) || (jit.over[k] && jit.loop[k] == 0x7FFFFFFFu)) return NULL;
    return &jit.loop[k];
}

static void jit_setup(dbt_cpu_state_t *cpu, const char *const *sym_name, const uint32_t *sym_value,
                      uint32_t nsyms, int hot, bool bg, const uint32_t *nocall, int nnocall, bool verbose) {
    uint32_t ns = ft_ld.ns;
    jit.bg = bg;
    jit.over = calloc(ns ? ns : 1, 1);
    jit.late = calloc(ns ? ns : 1, 1);
    jit.chosen = malloc((ns ? ns : 1) * sizeof(int));
    ft_osr = malloc(((size_t)cpu->code_limit / 4 + 1) * sizeof(osr_t));
    jit.hot = hot > 0 ? hot : (bg ? 1000 : 4000);
    jit.warm = jit.hot / 4 > 0 ? jit.hot / 4 : 1;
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
        uint32_t a = ft_ld.starts[k];
        jit.count[k] = jit.loop[k] = (uint32_t)jit.hot;
        if (a == cpu->intrinsic_memcpy || a == cpu->intrinsic_memmove || a == cpu->intrinsic_memset ||
            a == cpu->intrinsic_memcmp || a == cpu->intrinsic_memchr || a == cpu->intrinsic_strlen ||
            a == cpu->intrinsic_memswap || dbt_hook_at(cpu, a) >= 0)
            jit.done[k] = jit.over[k] = 1;
    }
    for (uint32_t i = 0; i < nsyms; i++) {
        int k = sym_name[i] && sym_value[i] < cpu->code_limit ? ft_start_index(sym_value[i]) : -1;
        if (k < 0 || jit.label[k]) continue;
        jit.label[k] = strdup(sym_name[i]);
        if (!strncmp(sym_name[i], "__s32hk_", 8)) jit.done[k] = jit.over[k] = 1;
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
    int k = start_before(pc);
    if (k < 0 || !jit.over[k] || jit.loop[k] == 0x7FFFFFFFu) return false;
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

// Is the counter that ran out at pc one of a function translated already,
// kept at 1 for its loop heads?  Then there is nothing for a wave to do.
bool dbt_ftier_osr_only(uint32_t pc) {
    if (jit.bg && __atomic_load_n(&bg.state, __ATOMIC_ACQUIRE) == BG_MADE) return false;     // a wave to install
    int k = pc < ft_ld.cpu->code_limit ? start_before(pc) : -1;
    return k >= 0 && jit.over[k];
}

// A wave, in three.  What it takes: every function warm by now
static int wave_choose(void) {
    jit.nchosen = 0;
    for (uint32_t k = 0; k < ft_ld.ns; k++) {
        if (jit.done[k] || (!jit.late[k] && (int32_t)jit.count[k] > jit.hot - jit.warm &&
                            (int32_t)jit.loop[k] > jit.hot - jit.warm)) continue;
        jit.done[k] = 1;
        // what is already counting, never again; or, until the wave is
        // made, to come and look
        jit.count[k] = jit.loop[k] = jit.bg ? (uint32_t)jit.warm : 0x7FFFFFFFu;
        if (jit.bg && !jit.scanned[k]) jit_scan((int)k);    // its loop heads stay what they are while it is made
        jit.chosen[jit.nchosen++] = (int)k;
    }
    return jit.nchosen;
}
// It is made; only what no other thread reads is written
static void wave_make(void) {
    dbt_cpu_state_t *cpu = jit.cpu;
    struct timespec t0, t1;
    clock_gettime(CLOCK_MONOTONIC, &t0);
    if (!ft_ld.priv) ft_ld.priv = private_conventions();
    cand_t *cand = malloc((size_t)(jit.nchosen ? jit.nchosen : 1) * sizeof(cand_t)); int ncand = 0;
    int room = MAX_HOOKS - cpu->num_hooks;
    for (int c = 0; c < jit.nchosen; c++) {
        bg_check();
        int k = jit.chosen[c];
        uint32_t addr = ft_ld.starts[k];
        fn_t fn = { .nocall = jit.nocall, .nnocall = jit.nnocall };
        fn_init(&fn, addr);
        const char *why = fn.n <= 0 ? "empty" : ft_ld.priv[k] & PRIV_LINK ? LINK : ft_ld.priv[k] & PRIV_ANSWERS ? ANSWERS : analyse(&fn);
        if (!why && dbt_hook_at(cpu, addr) >= 0) why = "hooked already";
        if (!why && room <= 0) why = "the hook table is full";
        if (why) { fn_free(&fn); continue; }
        room--;
        ft_ld.tiered[k] = true; ft_ld.args[k] = 0;
        char buf[16];
        snprintf(buf, sizeof buf, "0x%X", addr);
        cand[ncand++] = (cand_t){ fn, addr, k, strdup(jit.label[k] ? jit.label[k] : buf) };
    }
    if (ncand) ft_translate(cpu, cand, ncand, false, false);
    free(cand);
    clock_gettime(CLOCK_MONOTONIC, &t1);
    jit.ms = (t1.tv_sec - t0.tv_sec) * 1e3 + (t1.tv_nsec - t0.tv_nsec) / 1e6;
}
// And the program runs it
static int wave_install(const uint32_t **added) {
    dbt_cpu_state_t *cpu = jit.cpu;
    int done = ft_ld.nnew;
    for (int c = 0; c < jit.nchosen; c++) {
        int k = jit.chosen[c];
        jit.over[k] = 1;
        jit.count[k] = jit.loop[k] = 0x7FFFFFFFu;
    }
    jit.nadded = 0;
    for (int c = 0; c < done; c++) jit.added[jit.nadded++] = cpu->hooks[cpu->num_hooks + c].guest_addr;
    ft_install(cpu);
    ft_host_sync();                                 // another thread may have written the code
    if (done) dbt_hooks_reindex(cpu);
    jit.waves++; jit.taken += done; jit.refused += jit.nchosen - done;
    if (jit.verbose)
        fprintf(stderr, "DBT: ftier: wave %d: %d functions translated, %d left out, %.1f ms\n", jit.waves, done,
                jit.nchosen - done, jit.ms);
    *added = jit.added;
    return jit.nadded;
}

// S32_FTIER=bg[:N]: as jit, the waves made by a second thread while the
// blocks run on.  One wave at a time.  The program's thread chooses it and
// installs it, at the first counter to run out after it is made, so the
// second thread writes nothing that the first may read: fresh code, the
// hook table past its end, and what only the translator knows (ft_ld.priv,
// conf, tiered, args, code, inner, bl).  Which call is the first to a
// translated function differs from run to run; what the program does not.
static void bg_stop_here(void) { pthread_exit(NULL); }
static void bg_check(void) {            // the program has ended: its memory is about to go
    if (jit.bg && __atomic_load_n(&bg.quit, __ATOMIC_RELAXED)) bg_stop_here();
}
static void *bg_main(void *arg) {
    (void)arg;
    pthread_mutex_lock(&bg.m);
    for (;;) {
        while (__atomic_load_n(&bg.state, __ATOMIC_RELAXED) != BG_MAKING && !bg.quit) pthread_cond_wait(&bg.cv, &bg.m);
        if (bg.quit) break;
        pthread_mutex_unlock(&bg.m);
        wave_make();
        pthread_mutex_lock(&bg.m);
        __atomic_store_n(&bg.state, BG_MADE, __ATOMIC_RELEASE);
        pthread_cond_broadcast(&bg.cv);
    }
    pthread_mutex_unlock(&bg.m);
    return NULL;
}
// A child of fork has the program's thread alone: the wave under way is
// finished first, and a child that needs the second thread starts its own
static void bg_before_fork(void) {
    pthread_mutex_lock(&bg.m);
    while (bg.alive && __atomic_load_n(&bg.state, __ATOMIC_RELAXED) == BG_MAKING) pthread_cond_wait(&bg.cv, &bg.m);
}
static void bg_parent(void) { pthread_mutex_unlock(&bg.m); }
static void bg_child(void) {
    pthread_mutex_init(&bg.m, NULL);
    pthread_cond_init(&bg.cv, NULL);
    bg.alive = false;
}
static bool bg_start(void) {
    static bool forks;
    if (!forks) { pthread_atfork(bg_before_fork, bg_parent, bg_child); forks = true; }
    pthread_attr_t a;
    pthread_attr_init(&a);
    pthread_attr_setstacksize(&a, 4u << 20);
    sigset_t all, old;                              // signals are the program's thread's
    sigfillset(&all);
    pthread_sigmask(SIG_SETMASK, &all, &old);
    bg.alive = pthread_create(&bg.t, &a, bg_main, NULL) == 0;
    pthread_sigmask(SIG_SETMASK, &old, NULL);
    pthread_attr_destroy(&a);
    return bg.alive;
}
void dbt_ftier_stop(void) {
    if (!bg.alive) return;
    pthread_mutex_lock(&bg.m);
    __atomic_store_n(&bg.quit, true, __ATOMIC_RELAXED);
    pthread_cond_broadcast(&bg.cv);
    pthread_mutex_unlock(&bg.m);
    pthread_join(bg.t, NULL);
    bg.alive = false;
}

int dbt_ftier_jit_wave(dbt_cpu_state_t *cpu, const uint32_t **added) {
    if (!jit.bg) {
        wave_choose();
        wave_make();
        return wave_install(added);
    }
    int n = 0;
    int k = cpu->pc < cpu->code_limit ? start_before(cpu->pc) : -1;
    if (k >= 0 && !jit.done[k]) jit.late[k] = 1;
    int state = __atomic_load_n(&bg.state, __ATOMIC_ACQUIRE);
    if (state == BG_MADE) { n = wave_install(added); state = BG_IDLE; __atomic_store_n(&bg.state, state, __ATOMIC_RELEASE); }
    if (state == BG_IDLE && wave_choose()) {
        if (!bg.alive && !bg_start()) {             // no thread to be had
            jit.bg = false;
            wave_make();
            uint32_t *first = malloc((size_t)(n + 1) * sizeof(uint32_t));
            memcpy(first, jit.added, (size_t)n * sizeof(uint32_t));
            int m = wave_install(added);
            memcpy(jit.added + m, first, (size_t)n * sizeof(uint32_t));
            free(first);
            return m + n;
        }
        pthread_mutex_lock(&bg.m);
        __atomic_store_n(&bg.state, BG_MAKING, __ATOMIC_RELEASE);
        pthread_cond_broadcast(&bg.cv);
        pthread_mutex_unlock(&bg.m);
    }
    // what ran out and is not installed yet comes to look again
    if (k >= 0 && !jit.over[k]) {
        if ((int32_t)jit.count[k] <= 0) jit.count[k] = (uint32_t)jit.warm;
        if ((int32_t)jit.loop[k] <= 0) jit.loop[k] = (uint32_t)jit.warm;
    }
    return n;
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
        uint32_t oprd = w[pc / 4] & 0xFFF;
        if (oprd == (OP_LDW | 29 << 7)) {
            decoded_inst_t d = decode_instruction(w[pc / 4]);
            uint32_t lo = 0, hi = ft_ld.ns;
            while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ft_ld.starts[m] <= pc) lo = m + 1; else hi = m; }
            bool jump = d.rs1 == 29 || d.rs1 == 30;     // from its own frame: a saved sp
            for (int j = 0; j < nj; j++) if (lo && ft_ld.starts[lo - 1] >= jumps[j] && pc < jumps[j] + 256) jump = true;
            if (!jump) return "it switches stacks";
        } else if (nnocall && oprd == (OP_JAL | 31 << 7)) {
            decoded_inst_t d = decode_instruction(w[pc / 4]);
            int ns; uint32_t r[4], v[4], t = ft_through_stubs(cpu, pc + (uint32_t)d.imm, &ns, r, v);
            for (int k = 0; k < nnocall; k++) {
                if (t != nocall[k]) continue;
                uint32_t lo = 0, hi = ft_ld.ns;
                while (lo < hi) { uint32_t m = (lo + hi) / 2; if (ft_ld.starts[m] <= pc) lo = m + 1; else hi = m; }
                if (lo && setjmp_for_a_scan(cpu, ft_ld.starts[lo - 1], fn_end(ft_ld.starts[lo - 1]), pc))
                    return "it scans its own stack (a setjmp only to save the registers)";
                break;
            }
        }
    }
    return NULL;
}

// function starts, sorted, each once: every symbol in code, and every
// target of a call, which may have no symbol (s32-cobc's paragraphs: a
// whole PROCEDURE DIVISION looked like one function, of no shape).  Not a
// linker's stub: a call to one is a call to where it goes.
static uint32_t *function_starts(const dbt_cpu_state_t *cpu, const uint32_t *sym_value, uint32_t nsyms, uint32_t *n) {
    const uint32_t *w = (const uint32_t *)cpu->mem_base;
    uint32_t nw = cpu->code_limit / 4, m = 0, ns = 0;
    uint64_t *at = calloc(nw / 64 + 1, sizeof(uint64_t));   // a bit a word: in order, and each once
    for (uint32_t i = 0; i < nsyms; i++)
        if (sym_value[i] / 4 < nw && !(sym_value[i] & 3)) at[sym_value[i] / 256] |= 1ull << (sym_value[i] / 4 & 63);
    for (uint32_t k = 0; k < nw; k++) {
        if ((w[k] & 0xFFF) != (OP_JAL | 31 << 7)) continue;
        int stubs; uint32_t rd[4], v[4], t = 4 * k + (uint32_t)decode_instruction(w[k]).imm;
        if (t / 4 >= nw || (t & 3) || (at[t / 256] >> (t / 4 & 63) & 1)) continue;
        if (ft_through_stubs(cpu, t, &stubs, rd, v) == t) at[t / 256] |= 1ull << (t / 4 & 63);
    }
    for (uint32_t i = 0; i <= nw / 64; i++) ns += (uint32_t)__builtin_popcountll(at[i]);
    uint32_t *starts = malloc(sizeof(uint32_t) * ((size_t)ns + 1));
    for (uint32_t i = 0; i <= nw / 64; i++)
        for (uint64_t b = at[i]; b; b &= b - 1) starts[m++] = 256 * i + 4 * (uint32_t)__builtin_ctzll(b);
    free(at);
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

static uint32_t *fit_starts, fit_ns;            // what dbt_tier_unfit found, for dbt_ftier_load

const char *dbt_tier_unfit(dbt_cpu_state_t *cpu, const char *const *sym_name, const uint32_t *sym_value, uint32_t nsyms) {
    for (uint32_t i = 0; i < nsyms; i++)
        if (sym_name[i] && (!strcmp(sym_name[i], "__cxa_throw") || !strcmp(sym_name[i], "_Unwind_RaiseException")))
            return "it unwinds (C++ exceptions)";
    uint32_t nocall[8]; int nnocall = setjmps(sym_name, sym_value, nsyms, nocall);
    ft_ld.cpu = cpu;
    ft_ld.starts = function_starts(cpu, sym_value, nsyms, &ft_ld.ns);
    const char *why = stack_games(cpu, nocall, nnocall, sym_name, sym_value, nsyms);
    if (why) free((void *)ft_ld.starts);
    else { fit_starts = (uint32_t *)ft_ld.starts; fit_ns = ft_ld.ns; }
    ft_ld.starts = NULL; ft_ld.ns = 0;
    return why;
}

bool dbt_ftier_where(uintptr_t host_pc, const uint64_t *x, uint32_t *pc, uint32_t *addr) {
    size_t lo = 0, hi = ft_nacc_in;
    while (lo < hi) { size_t m = (lo + hi) / 2; if (ft_acc[m].host < host_pc) lo = m + 1; else hi = m; }
    if (lo >= ft_nacc_in || ft_acc[lo].host != host_pc) return false;
    *pc = ft_acc[lo].pc;
    *addr = (uint32_t)x[ft_acc[lo].reg];
    return true;
}

int dbt_ftier_load(dbt_cpu_state_t *cpu, const char *const *sym_name, const uint32_t *sym_value,
                   uint32_t nsyms, const char *spec,
                   uint64_t (*callout)(uint32_t), void (*fault)(uint32_t, uint32_t),
                   uint32_t guard_lo, uint32_t guard_hi, uint32_t *deopts,
                   uint64_t (*finish)(uint32_t, uint32_t),
                   uint64_t (*native)(uint32_t, uint32_t, uint32_t, uint32_t, uint32_t),
                   uint64_t (*hook)(uint32_t, uint32_t),
                   bool guarded, bool verbose)
{
    if (!ft_buf) {
        ft_buf = mmap(NULL, FT_BUF, PROT_READ | PROT_WRITE | PROT_EXEC, DBT_JIT_MMAP_FLAGS, -1, 0);
        if (ft_buf == MAP_FAILED) { ft_buf = NULL; fprintf(stderr, "DBT: ftier: no memory for code\n"); return 0; }
    }
    if (!ft_acc) {
        ft_acc = mmap(NULL, FT_BUF / 4 * sizeof(acc_t), PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
        if (ft_acc == MAP_FAILED) { ft_acc = NULL; fprintf(stderr, "DBT: ftier: no memory for its tables\n"); return 0; }
    }
    cpu->tier_code = ft_buf;
    cpu->tier_callout = (void *)callout;
    cpu->tier_finish = (void *)finish;
    cpu->tier_native = (void *)native;
    cpu->tier_hook = (void *)hook;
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
    uint32_t ns = fit_ns, *starts = fit_starts;
    fit_starts = NULL;
    if (!starts) starts = function_starts(cpu, sym_value, nsyms, &ns);
    // setjmp's callers stay in the blocks: setjmp would save what cr holds
    uint32_t nocall[8]; int nnocall = setjmps(sym_name, sym_value, nsyms, nocall);
    // all, or all:A-B (the A-th to the B-th function by address, for bisecting)
    uint32_t *ptrs = malloc(sizeof(uint32_t) * 1024), nptrs = 0, cptrs = 1024;
    uint32_t rlim = cpu->rodata_limit ? cpu->rodata_limit : cpu->code_limit;
    ft_ld.cpu = cpu; ft_ld.starts = starts; ft_ld.ns = ns;
    for (uint32_t a = (cpu->code_limit + 3) & ~3u; a + 4 <= rlim; a += 4) {
        uint32_t w = *(uint32_t *)(cpu->mem_base + a);
        // a table has another pointer into the same function beside it: a
        // number alone may look like one
        bool in_table = false;
        if (w < cpu->code_limit && !(w & 3) && w)
            for (int k = -4; k <= 4 && !in_table; k += 8) {
                uint32_t b = a + (uint32_t)k;
                if (b < cpu->code_limit || b + 4 > rlim) continue;
                uint32_t v = *(uint32_t *)(cpu->mem_base + b);
                in_table = v < cpu->code_limit && !(v & 3) && v && fn_end(v) == fn_end(w);
            }
        if (in_table) {
            if (nptrs == cptrs) { cptrs *= 2; ptrs = realloc(ptrs, sizeof(uint32_t) * cptrs); }
            ptrs[nptrs++] = w;
        }
    }
    qsort(ptrs, nptrs, sizeof(uint32_t), cmp_u32);
    ft_ld.cpu = cpu; ft_ld.starts = starts; ft_ld.ns = ns; ft_ld.ptrs = ptrs; ft_ld.nptrs = nptrs;
    int pre = !strncmp(spec, "jit", 3) ? 3 : !strncmp(spec, "bg", 2) ? 2 : 0;
    bool waves = pre && (spec[pre] == 0 || spec[pre] == ':');
    ft_ld.priv = waves ? NULL : private_conventions();     // the first wave makes it: a short run may have none
    ft_ld.conf = malloc(ns ? ns : 1);
    memset(ft_ld.conf, -1, ns ? ns : 1);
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
    ft_ld.tiered = calloc(ns ? ns : 1, sizeof(bool));
    ft_ld.code = calloc(ns ? ns : 1, sizeof(void *));
    ft_ld.nbl = 0;
    ft_ld.finish = finish;
    ft_ld.args = malloc((ns ? ns : 1) * sizeof(uint32_t));
    for (uint32_t k = 0; k < ns; k++) ft_ld.args[k] = ARGMASK;
    ft_ld.inner = calloc(ns ? ns : 1, sizeof(void *));
    ft_entries = calloc(cpu->code_limit / 4 + 1, sizeof(uint32_t));
    cpu->tier_entries = ft_entries;
    if (waves) {
        jit_setup(cpu, sym_name, sym_value, nsyms, spec[pre] ? atoi(spec + pre + 1) : 0, pre == 2, nocall, nnocall, verbose);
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
        int k = ft_start_index(addr);
        if (k >= 0 && ft_ld.tiered[k]) continue;                  // named twice
        fn_t fn = { .nocall = nocall, .nnocall = nnocall };
        fn_init(&fn, addr);
        if (fn.n <= 0) { fn_free(&fn); continue; }
        int at = ft_start_index(addr);
        const char *why = at >= 0 && ft_ld.priv[at] & PRIV_LINK ? LINK : at >= 0 && ft_ld.priv[at] & PRIV_ANSWERS ? ANSWERS : analyse(&fn);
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
        if (k >= 0) { ft_ld.tiered[k] = true; ft_ld.args[k] = 0; }
        if (ncand == ccand) { ccand = ccand ? 2 * ccand : 256; cand = realloc(cand, ccand * sizeof(cand_t)); }
        cand[ncand++] = (cand_t){ fn, addr, k, strdup(label ? label : name) };
    }
    done = ft_translate(cpu, cand, ncand, all, verbose);
    ft_install(cpu);
    free(cand);
    free(ft_ld.bl); ft_ld.bl = NULL;
    free(ft_ld.tiered); free(ft_ld.code); free(ft_ld.args); free(ft_ld.inner);
    ft_ld.tiered = NULL; ft_ld.code = NULL; ft_ld.args = NULL; ft_ld.inner = NULL;
    free(starts); free(ptrs); free(ft_ld.conf); free(ft_ld.priv);
    if (verbose && all)
        for (int k = 0; k < nwhy; k++) fprintf(stderr, "DBT: ftier: %d left out: %s\n", whyn[k], whys[k]);
    return done;
}
#endif
