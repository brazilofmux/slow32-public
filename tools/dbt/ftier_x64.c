// ftier_x64.c -- the function tier's x86-64 code (ftier.h, ftier.c)
//
// Registers: rbp is cr and r14 guest memory in every function of the tier.
// rax, rcx and rdx are never given to a guest register: shifts, products
// and divisions want them, and the rest is made in them.  A function is
// entered through its register entry, r3-r8 in rdi, rsi, r8-r11, r9 and r10
// in cr, and sp in eax; it answers r1 in r9 and r2 in r10, with eax 0 for a
// return or the guest pc where the blocks go on.  Its memory entry, fn(cr,
// mem), loads the one from cr and stores the other.  A host register that
// holds a guest register holds it zero-extended.  rsp is 0 mod 16 in a
// function's body, so that it may call the host as it stands.

#include "ftier.h"

#if DBT_TIER && defined(__x86_64__)
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "emit_x64.h"

static const int CS_POOL[] = { RBX, R12, R13, R15 };
static const int CL_POOL[] = { RDI, RSI, R8, R9, R10, R11 };
#define NCS 4
#define T0 RAX
#define T1 RCX
#define T2 RDX
#define CR_ RBP
#define MEM R14
#define RET1 R9
#define RET2 R10
#define INREG 0x1F8u                    // the arguments passed in registers, r3-r8
static const int ARGREG[11] = { -1, -1, -1, RDI, RSI, R8, R9, R10, R11, -1, -1 };

const ft_host_regs_t ft_host_regs = {
    .cs = CS_POOL, .cl = CL_POOL, .ncs = NCS, .ncl = 6,
    .want = { -1, RET1, RET2, RDI, RSI, R8, R9, R10, R11, -1, -1, -1, -1, -1, -1, -1,
              -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1 },
};

// Made of mov, movzx, movsx and lea alone; or, between a set and a select
// by its flags, made another way that leaves them (emit_kept).  Most of
// those the select then does without.
bool ft_host_keeps_flags(const fi_t *x) {
    switch (x->in.opcode) {
    case OP_ADD: case OP_ADDI: case OP_LUI:
    case OP_SUB: case OP_AND: case OP_OR: case OP_XOR: return x->kind == K_NONE;
    }
    return is_load(x->in.opcode) && ft_guarded && !x->fchk && (x->kind == K_NONE || x->kind == K_FRAME);
}

// site is the operand of a call or jmp, a rel32 from its own end
void ft_host_patch_call(uint32_t *site, uint32_t op, const uint8_t *to) {
    (void)op;
    int32_t off = (int32_t)(to - ((uint8_t *)site + 4));
    memcpy(site, &off, 4);
}

void ft_host_sync(void) {}

// translate_a64.c has these on arm64: the counters of S32_FTIER=jit, not on
// x86-64 yet (dbt.c refuses it)
uint32_t *(*dbt_ftier_count_at)(uint32_t pc);
uint32_t *(*dbt_ftier_count_in)(uint32_t pc);
uint32_t dbt_ftier_wanted;
bool dbt_ftier_patch_entry(translate_ctx_t *ctx, uint32_t pc) { (void)ctx; (void)pc; return false; }

// ---------------------------------------------------------------------------
// Encoding
// ---------------------------------------------------------------------------

typedef struct { size_t at; int target; } fix_t;            // at: a rel32
typedef struct { size_t at; uint32_t pc; int idx; int areg; } site_t;   // areg >= 0: a fault at that address
typedef struct { size_t at; } tj_t;                         // the rel32 of a table jump's lea

typedef struct {
    fn_t *fn;
    emit_ctx_t e;
    size_t *lab;
    fix_t *fix; int nfix, cfix;
    site_t *site; int nsite, csite;
    tj_t *tj; int ntj;
    struct { size_t at, back; int idx; } *chk; int nchk;    // frame checks: what the quick one leaves
    size_t flags;                       // where the flags were last written
    int pad;                            // the frame, with what aligns rsp
    bool *keep;                         // by instruction: a select after it goes by flags made before it
    bool lost;                          // a select's flags were: the function is left out
} gen_t;

// condition codes, as in jcc, setcc and cmovcc
enum { CC_B = 2, CC_AE, CC_E, CC_NE, CC_BE, CC_A, CC_S, CC_NS, CC_P, CC_NP, CC_L, CC_GE, CC_LE, CC_G };
// the opcodes of op r, r/m
enum { X_ADD = 0x03, X_OR = 0x0B, X_AND = 0x23, X_SUB = 0x2B, X_XOR = 0x33, X_CMP = 0x3B, X_MOV = 0x8B,
       X_IMUL = 0x1AF, X_MOVZX8 = 0x1B6, X_MOVZX16 = 0x1B7, X_MOVSX8 = 0x1BE, X_MOVSX16 = 0x1BF };
#define ST32 0x89                       // mov r/m32, r32
#define ST8  0x88

static void op_bytes(emit_ctx_t *e, int op) {               // 0x1xx: 0F xx
    if (op > 0xFF) emit_byte(e, 0x0F);
    emit_byte(e, (uint8_t)op);
}
static void rexop(emit_ctx_t *e, bool w, int reg, int index, int base, bool force, int op) {
    int rex = (w ? 8 : 0) | (reg >> 3) << 2 | (index >> 3) << 1 | base >> 3;
    if (rex || force) emit_byte(e, (uint8_t)(0x40 | rex));
    op_bytes(e, op);
}
// op reg, rm
static void rr_(emit_ctx_t *e, bool w, int op, int reg, int rm) {
    rexop(e, w, reg, 0, rm, false, op);
    emit_byte(e, (uint8_t)MODRM(3, reg, rm));
}
// op reg, [base + disp]
static void rm_(emit_ctx_t *e, bool w, int op, int reg, int base, int32_t disp) {
    rexop(e, w, reg, 0, base, false, op);
    int mod = disp == 0 && (base & 7) != RBP ? 0 : disp >= -128 && disp < 128 ? 1 : 2;
    emit_byte(e, (uint8_t)MODRM(mod, reg, base));
    if ((base & 7) == RSP) emit_byte(e, 0x24);
    if (mod == 1) emit_byte(e, (uint8_t)disp); else if (mod == 2) emit_dword(e, (uint32_t)disp);
}
// op reg, [base + index + disp]; index is not rsp.  byte: reg is a byte register
static void rx_(emit_ctx_t *e, bool w, int op, int reg, int base, int index, int32_t disp, bool byte) {
    rexop(e, w, reg, index, base, byte && reg >= RSP && reg <= RDI, op);
    int mod = disp == 0 && (base & 7) != RBP ? 0 : disp >= -128 && disp < 128 ? 1 : 2;
    emit_byte(e, (uint8_t)MODRM(mod, reg, RSP));
    emit_byte(e, (uint8_t)SIB(0, index, base));
    if (mod == 1) emit_byte(e, (uint8_t)disp); else if (mod == 2) emit_dword(e, (uint32_t)disp);
}

// every instruction that writes the flags is noted
static void fl(gen_t *g) { g->flags = emit_offset(&g->e); }
static void frr(gen_t *g, bool w, int op, int reg, int rm) { fl(g); rr_(&g->e, w, op, reg, rm); }
static void frm(gen_t *g, bool w, int op, int reg, int base, int32_t disp) { fl(g); rm_(&g->e, w, op, reg, base, disp); }
// op rm, imm: ext 0 add, 1 or, 4 and, 5 sub, 6 xor, 7 cmp
static void fri(gen_t *g, bool w, int ext, int rm, int32_t imm) {
    fl(g);
    bool b = imm >= -128 && imm < 128;
    rexop(&g->e, w, 0, 0, rm, false, b ? 0x83 : 0x81);
    emit_byte(&g->e, (uint8_t)MODRM(3, ext, rm));
    if (b) emit_byte(&g->e, (uint8_t)imm); else emit_dword(&g->e, (uint32_t)imm);
}
// a shift by a count: ext 4 shl, 5 shr, 7 sar (cl: by cl); and F7's 2 not, 3 neg, 4 mul, 5 imul, 6 div, 7 idiv
static void fsh(gen_t *g, bool w, int ext, int rm, int n) {
    fl(g); rexop(&g->e, w, 0, 0, rm, false, 0xC1);
    emit_byte(&g->e, (uint8_t)MODRM(3, ext, rm)); emit_byte(&g->e, (uint8_t)n);
}
static void fshcl(gen_t *g, int ext, int rm) {
    fl(g); rexop(&g->e, false, 0, 0, rm, false, 0xD3); emit_byte(&g->e, (uint8_t)MODRM(3, ext, rm));
}
static void f7(gen_t *g, bool w, int ext, int rm) {
    fl(g); rexop(&g->e, w, 0, 0, rm, false, 0xF7); emit_byte(&g->e, (uint8_t)MODRM(3, ext, rm));
}
static void test(gen_t *g, bool w, int a) { frr(g, w, 0x85, a, a); }

static void mov(emit_ctx_t *e, int d, int s) { if (d != s) rr_(e, false, X_MOV, d, s); }
static void mov64(emit_ctx_t *e, int d, int s) { if (d != s) rr_(e, true, X_MOV, d, s); }
static void ld(emit_ctx_t *e, int d, int base, int32_t disp) { rm_(e, false, X_MOV, d, base, disp); }
static void st(emit_ctx_t *e, int s, int base, int32_t disp) { rm_(e, false, ST32, s, base, disp); }
static void ld64(emit_ctx_t *e, int d, int base, int32_t disp) { rm_(e, true, X_MOV, d, base, disp); }
static void imm32(emit_ctx_t *e, int d, uint32_t v) {       // leaves the flags
    if (d >> 3) emit_byte(e, 0x41);
    emit_byte(e, (uint8_t)(0xB8 | (d & 7)));
    emit_dword(e, v);
}
static void imm64(emit_ctx_t *e, int d, uint64_t v) {
    if (v <= UINT32_MAX) { imm32(e, d, (uint32_t)v); return; }
    emit_byte(e, (uint8_t)(0x48 | d >> 3));
    emit_byte(e, (uint8_t)(0xB8 | (d & 7)));
    emit_qword(e, v);
}
static void lea(emit_ctx_t *e, int d, int s, int32_t imm) {
    if (imm) rm_(e, false, 0x8D, d, s, imm); else mov(e, d, s);
}
// forward jumps and calls: where their rel32 is
static size_t jcc(gen_t *g, int cc) { emit_byte(&g->e, 0x0F); emit_byte(&g->e, (uint8_t)(0x80 | cc)); emit_dword(&g->e, 0); return emit_offset(&g->e) - 4; }
static size_t jmp(gen_t *g) { emit_byte(&g->e, 0xE9); emit_dword(&g->e, 0); return emit_offset(&g->e) - 4; }
static size_t call(gen_t *g) { fl(g); emit_byte(&g->e, 0xE8); emit_dword(&g->e, 0); return emit_offset(&g->e) - 4; }
static void patch(gen_t *g, size_t at, size_t to) {
    if (at + 4 > g->e.capacity) return;                     // it overflowed
    int32_t d = (int32_t)((int64_t)to - (int64_t)(at + 4));
    memcpy(g->e.buf + at, &d, 4);
}
static void here(gen_t *g, size_t at) { patch(g, at, emit_offset(&g->e)); }
static void jmp_reg(gen_t *g, int r) { rexop(&g->e, false, 0, 0, r, false, 0xFF); emit_byte(&g->e, (uint8_t)MODRM(3, 4, r)); }
static void call_reg(gen_t *g, int r) { fl(g); rexop(&g->e, false, 0, 0, r, false, 0xFF); emit_byte(&g->e, (uint8_t)MODRM(3, 2, r)); }

static void add_fix(gen_t *g, size_t at, int target) {
    if (g->nfix == g->cfix) { g->cfix = g->cfix ? 2 * g->cfix : 256; g->fix = realloc(g->fix, g->cfix * sizeof(fix_t)); }
    g->fix[g->nfix++] = (fix_t){ at, target };
}
static void add_site(gen_t *g, size_t at, int idx, int areg) {
    if (g->nsite == g->csite) { g->csite = g->csite ? 2 * g->csite : 256; g->site = realloc(g->site, g->csite * sizeof(site_t)); }
    g->site[g->nsite++] = (site_t){ at, g->fn->f[idx].pc, idx, areg };
}

// ---------------------------------------------------------------------------
// Guest registers
// ---------------------------------------------------------------------------

// r in a host register: its own, or t.  Leaves the flags
static int src(gen_t *g, int r, int t) {
    if (r == 0) { imm32(&g->e, t, 0); return t; }
    if (g->fn->host[r] >= 0) return g->fn->host[r];
    ld(&g->e, t, RSP, g->fn->slot[r]);
    return t;
}
static int dst(gen_t *g, int r, int t) { return g->fn->host[r] >= 0 ? g->fn->host[r] : t; }
static void fin(gen_t *g, int r, int h) { if (r != 0 && g->fn->host[r] < 0) st(&g->e, h, RSP, g->fn->slot[r]); }
// host register h to where r lives, by no other
static void put(gen_t *g, int r, int h) { if (g->fn->host[r] >= 0) mov(&g->e, g->fn->host[r], h); else st(&g->e, h, RSP, g->fn->slot[r]); }
// and from cr, by rdx
static void getcr(gen_t *g, int r) { int h = dst(g, r, T2); ld(&g->e, h, CR_, CR(r)); fin(g, r, h); }
static void getimm(gen_t *g, int r, uint32_t v) { int h = dst(g, r, T2); imm32(&g->e, h, v); fin(g, r, h); }
// op h, r: from wherever r is (no r0)
static void op_g(gen_t *g, int op, int h, int r) {
    if (g->fn->host[r] >= 0) frr(g, false, op, h, g->fn->host[r]);
    else frm(g, false, op, h, RSP, g->fn->slot[r]);
}

// A parallel move into host registers: the moves between registers in an
// order that reads each source before it is overwritten (a cycle by
// exchanges), then the loads
typedef struct { int d, kind, s; } mv_t;   // kind 0: from register s, 1: from [cr + s], 2: from [rsp + s]
static void pmove(gen_t *g, mv_t *m, int n) {
    emit_ctx_t *e = &g->e;
    for (;;) {
        int pend = 0, k;
        for (k = 0; k < n; k++) {
            if (m[k].kind == 0 && m[k].d == m[k].s) m[k].kind = -1;
            if (m[k].kind == 0) pend++;
        }
        if (!pend) break;
        bool moved = false;
        for (k = 0; k < n; k++) {
            if (m[k].kind != 0) continue;
            bool blocked = false;
            for (int j = 0; j < n && !blocked; j++)
                if (j != k && m[j].kind == 0 && m[j].s == m[k].d) blocked = true;
            if (blocked) continue;
            mov(e, m[k].d, m[k].s);
            m[k].kind = -1; moved = true;
        }
        if (moved) continue;
        for (k = 0; m[k].kind != 0; k++) {}
        int d = m[k].d, s = m[k].s;
        rr_(e, false, 0x87, d, s);                          // xchg: d has what it is to have
        m[k].kind = -1;
        for (int j = 0; j < n; j++)
            if (m[j].kind == 0) m[j].s = m[j].s == d ? s : m[j].s == s ? d : m[j].s;
    }
    for (int k = 0; k < n; k++) {
        if (m[k].kind == 1) ld(e, m[k].d, CR_, m[k].s);
        else if (m[k].kind == 2) ld(e, m[k].d, RSP, m[k].s);
    }
}
// guest r's value at x, as a move into host register d: from cr when cr
// holds it, else from where it lives
static mv_t val(gen_t *g, const fi_t *x, int r, int d) {
    if (!(x->dirty_in & BIT(r))) return (mv_t){ d, 1, CR(r) };
    if (g->fn->host[r] >= 0) return (mv_t){ d, 0, g->fn->host[r] };
    return (mv_t){ d, 2, g->fn->slot[r] };
}
static void store_cr(gen_t *g, uint32_t mask) {             // rdx only
    for (int r = 1; r < 32; r++)
        if (mask & BIT(r)) st(&g->e, src(g, r, T2), CR_, CR(r));
}
// the register entry's arguments, of args, and sp (rax and rdx only, beside
// where they go)
static void call_args(gen_t *g, const fi_t *x, uint32_t args) {
    store_cr(g, args & ~INREG & x->dirty_in);
    mv_t m[9]; int n = 0;
    for (int r = 3; r <= 8; r++) if (args & BIT(r)) m[n++] = val(g, x, r, ARGREG[r]);
    m[n++] = val(g, x, 29, RAX);
    pmove(g, m, n);
}
#define TIER_LR ((int32_t)offsetof(dbt_cpu_state_t, tier_lr))

// d = s + imm, 64-bit, s holding a zero-extended word
static void addx(gen_t *g, int d, int s, int64_t imm) {
    if (imm >= INT32_MIN && imm <= INT32_MAX) rm_(&g->e, true, 0x8D, d, s, (int32_t)imm);
    else { imm64(&g->e, d, (uint64_t)imm); frr(g, true, X_ADD, d, s); }
}

// The callee-saved host registers a function uses are the ones it saves
static bool uses_cs(const fn_t *fn, int p) {
    for (int r = 1; r < 32; r++) if (fn->host[r] == CS_POOL[p]) return true;
    return false;
}
static void prologue(gen_t *g) {
    int n = 0;
    for (int p = 0; p < NCS; p++) if (uses_cs(g->fn, p)) { emit_push_r64(&g->e, CS_POOL[p]); n++; }
    g->pad = g->fn->frame_bytes + (n & 1 ? 0 : 8);          // 8 mod 16 at the entry
    if (g->pad) fri(g, true, 5, RSP, g->pad);
}
static void epilogue_pop(gen_t *g) {
    if (g->pad) fri(g, true, 0, RSP, g->pad);
    for (int p = NCS - 1; p >= 0; p--) if (uses_cs(g->fn, p)) emit_pop_r64(&g->e, CS_POOL[p]);
}
static void epilogue(gen_t *g) { epilogue_pop(g); emit_byte(&g->e, 0xC3); }

// Of the DBT's state, by one load each: a routine to call, a table
#define CPU_AT(f) ((int32_t)offsetof(dbt_cpu_state_t, f))
static void call_at(gen_t *g, int32_t off) { fl(g); rm_(&g->e, false, 0xFF, 2, CR_, off); }
static void call_host(gen_t *g, void *fn) { imm64(&g->e, RAX, (uint64_t)(uintptr_t)fn); call_reg(g, RAX); }

// ---------------------------------------------------------------------------
// Memory
// ---------------------------------------------------------------------------

// With guest memory reserved to 4 GB past mem_base (ft_guarded), an access
// is not checked against the top of memory: past it, it faults, and the
// handler asks where (dbt_ftier_where).  Every access is recorded: its
// host address, its guest pc and the host register holding its address.
// (Four bytes at least each, the base being r14: ft_acc has the room.)
static void mark_access(gen_t *g, int i, int a) {
    if (!ft_guarded) return;
    ft_acc[ft_nacc++] = (acc_t){ (uintptr_t)(g->e.buf + emit_offset(&g->e)), g->fn->f[i].pc, (uint8_t)a };
}

// the address of a load or store: guest memory + the register returned +
// *disp.  Checked unless a frame access, whose frame is checked at once and
// in 64 bits, so that its offset may be the host's to add
static int address(gen_t *g, int i, int32_t *disp) {
    fn_t *fn = g->fn;
    fi_t *x = &fn->f[i];
    const decoded_inst_t *d = &x->in;
    emit_ctx_t *e = &g->e;
    dbt_cpu_state_t *cpu = fn->cpu;
    bool checks = !cpu->bounds_checks_disabled;
    *disp = 0;
    if (x->frame && fn->frame_check && checks && d->rs1) { *disp = d->imm; return src(g, d->rs1, T0); }
    int a;
    if (d->rs1 == 0) { imm32(e, T0, (uint32_t)d->imm); a = T0; }
    else {
        a = src(g, d->rs1, T0);
        if (d->imm) { lea(e, T0, a, d->imm); a = T0; }
    }
    if ((x->frame && fn->frame_check) || !checks) return a;
    if (!ft_guarded) {
        uint32_t sz = (uint32_t)msize(d->opcode), ms = cpu->mem_size;
        if (ms && !(ms & (ms - 1))) {
            rm_(e, true, 0x8D, T1, a, (int32_t)sz - 1);
            fsh(g, true, 5, T1, __builtin_ctz(ms));
            add_site(g, jcc(g, CC_NE), i, a);
        } else {
            fri(g, false, 7, a, (int32_t)(ms - sz));
            add_site(g, jcc(g, CC_A), i, a);
        }
    }
    if (is_store(d->opcode) && wx_limit(cpu)) {
        fri(g, false, 7, a, (int32_t)wx_limit(cpu));
        add_site(g, jcc(g, CC_B), i, a);
    }
    return a;
}

// ---------------------------------------------------------------------------
// Floating point
// ---------------------------------------------------------------------------

// pre 0F op reg, rm; the SSE registers are numbers too
static void sse(emit_ctx_t *e, int pre, bool w, int op, int reg, int rm) {
    if (pre) emit_byte(e, (uint8_t)pre);
    rexop(e, w, reg, 0, rm, false, 0x100 | op);
    emit_byte(e, (uint8_t)MODRM(3, reg, rm));
}
#define PS 0
#define PD 0x66
static void ucomi(gen_t *g, bool dbl, int a, int b) { fl(g); sse(&g->e, dbl ? PD : PS, false, 0x2E, a, b); }
static void to_xmm(gen_t *g, bool w, int x, int r) { sse(&g->e, PD, w, 0x6E, x, r); }
static void of_xmm(gen_t *g, bool w, int r, int x) { sse(&g->e, PD, w, 0x7E, x, r); }
static void xorps(gen_t *g, int a, int b) { sse(&g->e, PS, false, 0x57, a, b); }

// A pair into 64-bit t: lo | hi << 32, by t2
static void fp_pair(gen_t *g, int r, int t, int t2) {
    int lo = src(g, r, t), hi = src(g, r + 1, t2);
    mov(&g->e, t, lo); mov(&g->e, t2, hi);
    fsh(g, true, 4, t2, 32);
    frr(g, true, X_OR, t, t2);
}

// xmm0 to an integer in rax as SPEC 4.7 has it (common/s32_fcvt.h): toward
// zero, saturated, a NaN 0; cvttsd2si answers the least integer to them all
static void fp_to_int(gen_t *g, bool dbl, bool uns, bool l) {
    emit_ctx_t *e = &g->e;
    int pre = dbl ? 0xF2 : 0xF3;
    size_t a, b, c;
    if (l && uns) {
        imm64(e, T1, dbl ? 0x43E0000000000000ull : 0x5F000000ull);      // 2^63
        to_xmm(g, dbl, 1, T1);
        ucomi(g, dbl, 0, 1);
        a = jcc(g, CC_AE);                                  // (not a NaN: it is below)
        sse(e, pre, true, 0x2C, RAX, 0);
        mov64(e, T1, RAX);                                  // below 0, and a NaN: 0
        fsh(g, true, 7, T1, 63);
        f7(g, true, 2, T1);
        frr(g, true, X_AND, RAX, T1);
        b = jmp(g);
        here(g, a);
        sse(e, pre, false, 0x5C, 0, 1);
        sse(e, pre, true, 0x2C, RAX, 0);
        imm64(e, T1, 1ull << 63);
        test(g, true, RAX);
        c = jcc(g, CC_S);
        frr(g, true, X_OR, RAX, T1);
        a = jmp(g);
        here(g, c);                                         // 2^64 and up
        fri(g, true, 1, RAX, -1);
        here(g, a); here(g, b);
        return;
    }
    sse(e, pre, true, 0x2C, RAX, 0);
    size_t done;
    if (l) { fri(g, true, 7, RAX, 1); done = jcc(g, 1); }   // overflow: the least integer alone (jno)
    else if (uns) { mov64(e, T1, RAX); fsh(g, true, 5, T1, 32); done = jcc(g, CC_E); }
    else { rr_(e, true, 0x63, T1, RAX); frr(g, true, X_CMP, T1, RAX); done = jcc(g, CC_E); }    // movsxd
    // out of range: by its sign, or a NaN
    xorps(g, 1, 1);
    ucomi(g, dbl, 0, 1);
    if (uns) {
        imm32(e, RAX, 0);
        a = jcc(g, CC_BE);                                  // (a NaN too)
        imm32(e, RAX, 0xFFFFFFFFu);
        here(g, a);
    } else {
        imm32(e, RAX, 0);
        a = jcc(g, CC_P);
        imm64(e, RAX, l ? 1ull << 63 : 0x80000000ull);
        b = jcc(g, CC_BE);
        imm64(e, RAX, l ? INT64_MAX : 0x7FFFFFFFull);
        here(g, a); here(g, b);
    }
    here(g, done);
}
// rax to xmm0; w: all of it (a zero-extended word is a signed long)
static void int_to_fp(gen_t *g, bool dbl, bool w, bool uns64) {
    emit_ctx_t *e = &g->e;
    int pre = dbl ? 0xF2 : 0xF3;
    size_t a = 0, b;
    xorps(g, 0, 0);                                         // (it is merged into)
    if (uns64) { test(g, true, RAX); a = jcc(g, CC_S); }
    sse(e, pre, w, 0x2A, 0, RAX);
    if (!uns64) return;
    b = jmp(g);
    here(g, a);                                             // halved, the bit lost kept, and doubled
    mov64(e, T1, RAX);
    fsh(g, true, 5, T1, 1);
    fri(g, false, 4, RAX, 1);
    frr(g, true, X_OR, RAX, T1);
    sse(e, pre, true, 0x2A, 0, RAX);
    sse(e, pre, false, 0x58, 0, 0);
    here(g, b);
}

static void emit_fp(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    const decoded_inst_t *d = &x->in;
    uint8_t op = d->opcode;
    int rd = d->rd;
    uint32_t L = x->live_out;
    if (!(defs_of(d) & L)) return;
    switch (op) {                                           // the sign alone
    case OP_FNEG_S: case OP_FABS_S: {
        int h = dst(g, rd, T0);
        mov(e, h, src(g, d->rs1, T0));
        if (op == OP_FNEG_S) fri(g, false, 6, h, INT32_MIN); else fri(g, false, 4, h, INT32_MAX);
        fin(g, rd, h);
        return;
    }
    case OP_FNEG_D: case OP_FABS_D: {
        mov(e, T0, src(g, d->rs1, T0)); mov(e, T1, src(g, d->rs1 + 1, T1));
        if (op == OP_FNEG_D) fri(g, false, 6, T1, INT32_MIN); else fri(g, false, 4, T1, INT32_MAX);
        if (L & BIT(rd)) put(g, rd, T0);
        if (L & BIT(rd + 1)) put(g, rd + 1, T1);
        return;
    }
    }
    bool pin = fp_pair_in(op), bin = fp_binary(op), wide = false, dbl = false;
    bool int_in = op == OP_FCVT_S_W || op == OP_FCVT_S_WU || op == OP_FCVT_D_W || op == OP_FCVT_D_WU ||
                  op == OP_FCVT_S_L || op == OP_FCVT_S_LU || op == OP_FCVT_D_L || op == OP_FCVT_D_LU;
    if (pin) fp_pair(g, d->rs1, T0, T2); else mov(e, T0, src(g, d->rs1, T0));
    if (!int_in) to_xmm(g, pin, 0, T0);
    if (bin) {
        if (pin) { fp_pair(g, d->rs2, T0, T2); to_xmm(g, true, 1, T0); }
        else to_xmm(g, false, 1, src(g, d->rs2, T0));
    }
    int pre = pin ? 0xF2 : 0xF3, a = 0;                     // a: arithmetic on what came in, the same out
    switch (op) {
    case OP_FADD_S: case OP_FADD_D: a = 0x58; break;
    case OP_FSUB_S: case OP_FSUB_D: a = 0x5C; break;
    case OP_FMUL_S: case OP_FMUL_D: a = 0x59; break;
    case OP_FDIV_S: case OP_FDIV_D: a = 0x5E; break;
    case OP_FSQRT_S: case OP_FSQRT_D: sse(e, pre, false, 0x51, 0, 0); a = -1; break;
    case OP_FCVT_S_D: sse(e, 0xF2, false, 0x5A, 0, 0); of_xmm(g, false, T0, 0); break;
    case OP_FCVT_D_S: sse(e, 0xF3, false, 0x5A, 0, 0); of_xmm(g, true, T0, 0); wide = true; break;
    case OP_FEQ_S: case OP_FEQ_D:
        ucomi(g, pin, 0, 1);
        emit_setcc(e, 0x90 | CC_NP, T0); emit_setcc(e, 0x90 | CC_E, T1);
        frr(g, false, X_AND, T0, T1);
        rr_(e, false, X_MOVZX8, T0, T0);
        break;
    case OP_FLT_S: case OP_FLT_D: case OP_FLE_S: case OP_FLE_D:     // b above a: not so of a NaN
        ucomi(g, pin, 1, 0);
        emit_setcc(e, 0x90 | (op == OP_FLT_S || op == OP_FLT_D ? CC_A : CC_AE), T0);
        rr_(e, false, X_MOVZX8, T0, T0);
        break;
    case OP_FCVT_W_S: case OP_FCVT_W_D: fp_to_int(g, pin, false, false); break;
    case OP_FCVT_WU_S: case OP_FCVT_WU_D: fp_to_int(g, pin, true, false); break;
    case OP_FCVT_L_S: case OP_FCVT_L_D: fp_to_int(g, pin, false, true); wide = true; break;
    case OP_FCVT_LU_S: case OP_FCVT_LU_D: fp_to_int(g, pin, true, true); wide = true; break;
    case OP_FCVT_S_W: case OP_FCVT_D_W: dbl = op == OP_FCVT_D_W; int_to_fp(g, dbl, false, false); break;
    case OP_FCVT_S_WU: case OP_FCVT_D_WU: dbl = op == OP_FCVT_D_WU; int_to_fp(g, dbl, true, false); break;
    case OP_FCVT_S_L: case OP_FCVT_D_L: dbl = op == OP_FCVT_D_L; int_to_fp(g, dbl, true, false); break;
    case OP_FCVT_S_LU: case OP_FCVT_D_LU: dbl = op == OP_FCVT_D_LU; int_to_fp(g, dbl, true, true); break;
    }
    if (a > 0) sse(e, pre, false, a, 0, 1);
    if (a) { of_xmm(g, pin, T0, 0); wide = pin; }
    if (int_in) { of_xmm(g, dbl, T0, 0); wide = dbl; }
    // rax holds the result: rd from its low word, rd + 1 from its high
    if (wide && (L & BIT(rd + 1))) { mov64(e, T2, T0); fsh(g, true, 5, T2, 32); put(g, rd + 1, T2); }
    if (L & BIT(rd)) put(g, rd, T0);
}

// ---------------------------------------------------------------------------
// Calls (ftier_a64.c says more of why each is as it is)
// ---------------------------------------------------------------------------

// Before a call to a function of this tier, sp is kept for a callee that
// goes back to the blocks: in the frame, when nothing after the call reads
// it (rdx only)
static void keep_sp(gen_t *g, const fi_t *x) {
    if (x->live_out & BIT(29)) return;
    mv_t sp = val(g, x, 29, T2);
    if (sp.kind != 0) { pmove(g, &sp, 1); sp.s = T2; }
    st(&g->e, sp.s, RSP, g->fn->dslot);
}
// and is brought to esi
static void call_sp(gen_t *g, const fi_t *x) {
    fn_t *fn = g->fn;
    int h = fn->host[29];
    if (!(x->live_out & BIT(29))) ld(&g->e, RSI, RSP, fn->dslot);
    else if (h >= 0 && fn->hslot[29] < 0) mov(&g->e, RSI, h);
    else ld(&g->e, RSI, RSP, h >= 0 ? fn->hslot[29] : fn->slot[29]);
}
// the sentinel of the level its return to the blocks would run at in lr (rdx only)
static void tier_link(gen_t *g) {
    ld(&g->e, T2, CR_, TIER_LR);
    st(&g->e, T2, CR_, CR(31));
}
// What follows the call: the rest of a callee that went back to the blocks,
// this function's lr in cr again, and r1 and r2
static void tier_back(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    fn_t *fn = g->fn;
    test(g, false, RAX);
    size_t done = jcc(g, CC_E);
    call_sp(g, x);
    mov(e, RDI, RAX);
    call_at(g, CPU_AT(tier_finish));
    ld(e, RET1, CR_, CR(1));
    ld(e, RET2, CR_, CR(2));
    here(g, done);
    ld(e, T2, RSP, fn->eslot[31]);
    st(e, T2, CR_, CR(31));
    mv_t m[2]; int n = 0;
    for (int r = 1; r <= 2; r++) {
        if (!(x->live_out & BIT(r))) continue;
        int s = r == 1 ? RET1 : RET2;
        if (fn->host[r] >= 0) m[n++] = (mv_t){ fn->host[r], 0, s };
        else st(e, s, RSP, fn->slot[r]);
    }
    pmove(g, m, n);
}
// the other registers a call leaves: from cr
static void call_rest(gen_t *g, const fi_t *x) {
    uint32_t L = x->live_out;
    for (int r = 3; r <= 10; r++) if (L & BIT(r)) getcr(g, r);
    if (L & BIT(31)) getimm(g, 31, x->pc + 4);
}
// r1 and r2 from the 64 bits of rax, which stays
static void call_answer(gen_t *g, const fi_t *x) {
    uint32_t L = x->live_out;
    if (L & BIT(2)) { mov64(&g->e, T2, RAX); fsh(g, true, 5, T2, 32); put(g, 2, T2); }
    if (L & BIT(1)) put(g, 1, RAX);
}
static void call_results(gen_t *g, const fi_t *x) {
    call_answer(g, x);
    if (x->exact)                                           // what the callee left, callee-saved or not
        for (int r = 11; r <= 30; r++) if (r != 29 && (x->live_out & BIT(r))) getcr(g, r);
    call_rest(g, x);
}
static void add_bl(size_t at, gen_t *g, int callee) {
    ft_ld.bl = realloc(ft_ld.bl, (ft_ld.nbl + 1) * sizeof(*ft_ld.bl));
    ft_ld.bl[ft_ld.nbl].site = (uint32_t *)(void *)(g->e.buf + at);
    ft_ld.bl[ft_ld.nbl].op = 0;
    ft_ld.bl[ft_ld.nbl++].target = ft_ld.starts[callee];
}
// A direct call, to the callee's register entry
static void tier_direct(gen_t *g, const fi_t *x) {
    tier_link(g);
    keep_sp(g, x);
    call_args(g, x, ft_ld.args[x->callee]);
    add_bl(call(g), g, x->callee);
    tier_back(g, x);
    call_rest(g, x);
}
// The register entry of the function at the address in eax, in rcx, with
// the ways out where it is none of this tier's
static int entry_of(gen_t *g, size_t *out) {
    emit_ctx_t *e = &g->e;
    fri(g, false, 7, RAX, (int32_t)g->fn->cpu->code_limit);
    out[0] = jcc(g, CC_AE);
    fl(g); emit_byte(e, 0xA8); emit_byte(e, 3);             // test al, 3
    out[1] = jcc(g, CC_NE);
    ld64(e, T1, CR_, CPU_AT(tier_entries));
    rx_(e, false, X_MOV, T1, T1, RAX, 0, false);
    test(g, false, T1);
    out[2] = jcc(g, CC_E);
    frm(g, true, X_ADD, T1, CR_, CPU_AT(tier_code));
    return 3;
}
// The same of a function a later wave may translate (S32_FTIER=jit)
static int entry_later(gen_t *g, uint32_t target, size_t *out) {
    imm64(&g->e, T1, (uint64_t)(uintptr_t)&ft_entries[target / 4]);
    ld(&g->e, T1, T1, 0);
    test(g, false, T1);
    out[0] = jcc(g, CC_E);
    frm(g, true, X_ADD, T1, CR_, CPU_AT(tier_code));
    return 1;
}
// A call to such a function, or through a pointer: to its register entry
// with all the arguments, or else out through the DBT
static void tier_dual(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    const decoded_inst_t *d = &x->in;
    size_t out[3];
    int n;
    uint32_t target = 0;
    bool ptr = d->opcode == OP_JALR;
    if (ptr) lea(e, RAX, src(g, d->rs1, T0), d->imm);
    else target = ft_ld.starts[ft_callee_index(x)];
    keep_sp(g, x);
    n = ptr ? entry_of(g, out) : entry_later(g, target, out);
    tier_link(g);
    call_args(g, x, ARGMASK);
    call_reg(g, T1);
    tier_back(g, x);
    size_t join = jmp(g);
    for (int k = 0; k < n; k++) here(g, out[k]);
    if (!ptr) store_cr(g, x->use);
    // the arguments and sp.  Not a callee-saved register the pointer is
    // in: cr holds its entry value, which a restore reads
    else store_cr(g, x->exact ? x->use & ~(BIT(d->rs1) & ~x->dirty_in) : x->use & x->dirty_in & (ARGMASK | BIT(29)));
    if (ptr) mov(e, RDI, RAX); else imm32(e, RDI, target);
    call_at(g, CPU_AT(tier_callout));
    call_answer(g, x);
    here(g, join);
    call_rest(g, x);
}

// A direct call to a routine the DBT does itself, without going out
// (ftier_a64.c).  rax is left as the answer
static bool tier_known_call(gen_t *g, const fi_t *x) {
    emit_ctx_t *e = &g->e;
    dbt_cpu_state_t *cpu = g->fn->cpu;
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
        imm32(e, T2, stub_v[k]);
        st(e, T2, CR_, CR(stub_rd[k]));
    }
    if (div) {
        bool sign = div >= 3, mod = div == 2 || div == 4;
        for (int k = 0; k < 2; k++) {                       // n in rax, d in rcx
            mv_t m[2] = { val(g, x, 3 + 2 * k, k ? T1 : T0), val(g, x, 4 + 2 * k, T2) };
            pmove(g, m, 2);
            fsh(g, true, 4, T2, 32);
            frr(g, true, X_OR, k ? T1 : T0, T2);
        }
        test(g, true, T1);
        size_t z = jcc(g, CC_E), minus = 0, small, j[2];    // by 0: the guest's own answer
        if (sign) { fri(g, true, 7, T1, -1); minus = jcc(g, CC_E); }    // the least by -1 would trap
        mov64(e, T2, T0);
        frr(g, true, X_OR, T2, T1);
        fsh(g, true, 5, T2, 32);
        small = jcc(g, CC_E);                               // both words: a much shorter division
        if (sign) { fl(g); emit_byte(e, 0x48); emit_byte(e, 0x99); }    // cqo
        else imm32(e, T2, 0);
        f7(g, true, sign ? 7 : 6, T1);
        j[0] = jmp(g);
        if (sign) {
            here(g, minus);
            if (mod) imm32(e, T2, 0); else f7(g, true, 3, RAX);
            j[1] = jmp(g);
        }
        here(g, small);                                     // (rdx is 0)
        f7(g, false, 6, T1);
        here(g, j[0]);
        if (sign) here(g, j[1]);
        if (mod) mov64(e, RAX, T2);
        rm_(e, false, ST32, RAX, CR_, CR(1));
        mov64(e, T2, RAX);
        fsh(g, true, 5, T2, 32);
        st(e, T2, CR_, CR(2));
        size_t over = jmp(g);
        here(g, z);
        imm32(e, RDI, t);
        call_at(g, CPU_AT(tier_callout));
        here(g, over);
        call_results(g, x);
        return true;
    }
    if (!mem) {                                             // another hook: called as its stub calls it
        imm32(e, RDI, cpu->hooks[hk].def);
        imm32(e, RSI, cpu->hooks[hk].decline_pc);
        call_at(g, CPU_AT(tier_hook));
    } else {
        mv_t m[4] = { val(g, x, 3, RSI), val(g, x, 4, RDX), val(g, x, 5, RCX), val(g, x, 29, R8) };
        pmove(g, m, 4);
        imm32(e, RDI, t);
        call_at(g, CPU_AT(tier_native));
    }
    call_results(g, x);
    return true;
}

static bool emit_inst_body(gen_t *g, int i);
static void emit_deopt(gen_t *g, int idx, uint32_t pc, uint32_t mask);

// A call: the registers in caller-saved host registers that live across
// it are kept in the frame around it
static bool emit_inst_at(gen_t *g, int i) {
    fn_t *fn = g->fn;
    fi_t *x = &fn->f[i];
    if (x->kind != K_CALL) return emit_inst_body(g, i);
    uint32_t keep = x->live_out & ~x->def;
    for (int r = 1; r < 32; r++)
        if ((keep & BIT(r)) && fn->hslot[r] >= 0) st(&g->e, fn->host[r], RSP, fn->hslot[r]);
    bool ok = emit_inst_body(g, i);
    for (int r = 1; r < 32; r++)
        if ((keep & BIT(r)) && fn->hslot[r] >= 0) ld(&g->e, fn->host[r], RSP, fn->hslot[r]);
    if (i == fn->n - 1 && fn->end_call)          // it returned after all: on into what follows
        emit_deopt(g, i, x->pc + 4, fn->end_uses & ((x->dirty_in & ~(CALLDEF | BIT(29))) | BIT(31)));
    return ok;
}

// ---------------------------------------------------------------------------
// Compares and selects
// ---------------------------------------------------------------------------

static int setcond(uint8_t op) {
    switch (op) {
    case OP_SLT: case OP_SLTI: return CC_L;  case OP_SLTU: case OP_SLTIU: return CC_B;
    case OP_SEQ: return CC_E;   case OP_SNE: return CC_NE;
    case OP_SGT: return CC_G;   case OP_SGTU: return CC_A;
    case OP_SLE: return CC_LE;  case OP_SLEU: return CC_BE;
    case OP_SGE: return CC_GE;  default: return CC_AE;      // SGEU
    }
}
static void cmp_guest(gen_t *g, int a, int b) {
    int ha = src(g, a, T0);
    if (b == 0) test(g, false, ha); else op_g(g, X_CMP, ha, b);
}
// A set's compare; its condition
static int set_flags(gen_t *g, const decoded_inst_t *d) {
    if (d->opcode == OP_SLTI || d->opcode == OP_SLTIU) {
        int a = src(g, d->rs1, T0);
        if (d->imm) fri(g, false, 7, a, d->imm); else test(g, false, a);
    } else cmp_guest(g, d->rs1, d->rs2);
    return setcond(d->opcode);
}
static void setcc(gen_t *g, int rd, int cc) {               // leaves the flags
    int h = dst(g, rd, T0);
    emit_setcc(&g->e, (uint8_t)(0x90 | cc), T0);
    rr_(&g->e, false, X_MOVZX8, h, T0);
    fin(g, rd, h);
}

// A select (plan_selects), by the flags of its set, which others after it
// may go by too: mov and cmov, and an exclusive or where there must be one
// in the SSE registers
static void emit_select(gen_t *g, int i) {
    const fi_t *x = &g->fn->f[i];
    emit_ctx_t *e = &g->e;
    int cc = setcond(g->fn->f[x->sel - 1].in.opcode);
    int f = x->sel_f, t = x->sel_t, h = dst(g, x->in.rd, T0);
    int hf = f ? g->fn->host[f] : -1, ht = -1;
    if (g->flags >= g->lab[x->sel]) {                       // the plan says not
        fprintf(stderr, "DBT: ftier: flags lost before the select at 0x%08X\n", x->pc);
        g->lost = true;                                     // the function is left out
    }
    if (x->sel_how == SEL_REG) ht = g->fn->host[t];
    else if (x->sel_how == SEL_K) imm32(e, ht = T1, (uint32_t)x->sel_k);
    else {
        if (x->sel_how == SEL_XOR) to_xmm(g, false, 0, src(g, t, T1));
        else { imm32(e, T1, (uint32_t)x->sel_k); to_xmm(g, false, 0, T1); }
        to_xmm(g, false, 1, src(g, f, T1));
        sse(e, PD, false, 0xEF, 0, 1);                      // pxor
        of_xmm(g, false, ht = T1, 0);
    }
    if (ht >= 0 && ht == h && hf != h) {                    // the true value is there already
        if (hf < 0) hf = src(g, f, T1);
        rr_(e, false, 0x140 | (cc ^ 1), h, hf);
    } else {
        if (hf >= 0) mov(e, h, hf); else mov(e, h, src(g, f, h));
        if (ht >= 0) rr_(e, false, 0x140 | cc, h, ht);
        else rm_(e, false, 0x140 | cc, h, RSP, g->fn->slot[t]);
    }
    fin(g, x->in.rd, h);
}

// A set and the branch on it after it (plan): the compare, and a branch
// on its condition, or the opposite one for BEQ
static void emit_fused(gen_t *g, int i) {
    const fi_t *y = &g->fn->f[i + 1];
    int c = set_flags(g, &g->fn->f[i].in);
    if (y->in.opcode == OP_BEQ) c ^= 1;
    add_fix(g, jcc(g, c), y->succ[y->nsucc - 1]);
}

// ---------------------------------------------------------------------------
// Instructions
// ---------------------------------------------------------------------------

// rd = rs1 op rs2 in an instruction that overwrites its first operand
static void binop(gen_t *g, int op, const decoded_inst_t *d, bool comm) {
    emit_ctx_t *e = &g->e;
    int a = d->rs1, b = d->rs2, h = dst(g, d->rd, T0);
    int hb = b ? g->fn->host[b] : -1;
    if (comm && hb == h) { int c = a; a = b; b = c; hb = b ? g->fn->host[b] : -1; }
    if (hb == h && h != T0 && !(a && g->fn->host[a] == h)) {        // rs1 - rd
        f7(g, false, 3, h);
        if (a) op_g(g, X_ADD, h, a);
    } else {
        mov(e, h, src(g, a, h));
        if (b) op_g(g, op, h, b); else frr(g, false, op, h, src(g, 0, T1));
    }
    fin(g, d->rd, h);
}

// rd = rs1 op rs2, the flags left as they are
static void emit_kept(gen_t *g, const decoded_inst_t *d) {
    emit_ctx_t *e = &g->e;
    int h = dst(g, d->rd, T0);
    if (d->opcode == OP_SUB) {                              // a - b = a + ~b + 1
        mov(e, T1, src(g, d->rs2, T1));
        rr_(e, false, 0xF7, 2, T1);                         // not: no flags
        if (d->rs1 == 0) lea(e, h, T1, 1);
        else rx_(e, false, 0x8D, h, src(g, d->rs1, T0), T1, 1, false);
    } else {
        to_xmm(g, false, 0, src(g, d->rs1, T1));
        to_xmm(g, false, 1, src(g, d->rs2, T1));
        sse(e, PD, false, d->opcode == OP_AND ? 0xDB : d->opcode == OP_OR ? 0xEB : 0xEF, 0, 1);
        of_xmm(g, false, h, 0);
    }
    fin(g, d->rd, h);
}

static void tail_out(gen_t *g, const fi_t *x, int n, const size_t *out) {    // to the register entry in rcx
    call_args(g, x, ARGMASK);
    epilogue_pop(g);
    jmp_reg(g, T1);
    for (int k = 0; k < n; k++) here(g, out[k]);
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
        int c = set_flags(g, d);
        if (x->cset && !dead) setcc(g, rd, c);
        return true;
    }
    if (x->sel) { if (!dead) emit_select(g, i); return true; }
    switch (x->kind) {
    case K_RESTORE:
        if (!dead) {
            if (fn->eslot[rd] < 0) { getcr(g, rd); return true; }
            int h = dst(g, rd, T0);
            ld(e, h, RSP, fn->eslot[rd]);
            fin(g, rd, h);
        }
        return true;
    case K_SAVE:
        if (x->drop) return true;
        break;
    case K_CALL: case K_TAIL: {
        if (x->kind == K_CALL && op == OP_JAL && x->callee < 0 && !x->dual && !x->exact && tier_known_call(g, x))
            return true;
        if (x->dual) { tier_dual(g, x); return true; }
        uint32_t passed = x->callee >= 0 ? ft_ld.args[x->callee] | BIT(29) : 0;   // in host registers
        store_cr(g, x->use & ~passed & ~(op == OP_JALR ? BIT(d->rs1) & ~x->dirty_in : 0));
        if (x->kind == K_TAIL && x->callee >= 0) {
            // to a function of this tier: a jump to its register entry
            // after the epilogue, and it returns to this one's caller
            call_args(g, x, ft_ld.args[x->callee]);
            epilogue_pop(g);
            add_bl(jmp(g), g, x->callee);
            return true;
        }
        if (x->callee >= 0) { tier_direct(g, x); return true; }
        if (x->kind == K_TAIL && op == OP_JAL && tier_known_call(g, x)) {
            // to a routine the DBT does itself: done here, and a return
            mov(e, RET1, RAX);
            mov64(e, RET2, RAX);
            fsh(g, true, 5, RET2, 32);
            imm32(e, RAX, 0);
            epilogue(g);
            return true;
        }
        if (op == OP_JALR) lea(e, RAX, src(g, d->rs1, T0), d->imm);
        if (x->kind == K_TAIL) {
            // through a pointer, or to one that a later wave may translate:
            // likewise.  Otherwise back to the caller with the callee's address
            size_t out[3];
            if (op == OP_JALR && ft_entries && !x->exact) tail_out(g, x, entry_of(g, out), out);
            int k = op == OP_JAL && ft_jit_done && ft_entries && !x->exact ? ft_callee_index(x) : -1;
            if (k >= 0 && !ft_jit_done[k]) tail_out(g, x, entry_later(g, ft_ld.starts[k], out), out);
            if (op == OP_JAL) imm32(e, RAX, x->pc + (uint32_t)d->imm);
            epilogue(g);
            return true;
        }
        if (op == OP_JALR) mov(e, RDI, RAX); else imm32(e, RDI, x->pc + (uint32_t)d->imm);
        call_at(g, CPU_AT(tier_callout));
        call_results(g, x);
        return true;
    }
    case K_LEAVE:                                   // the blocks make the jump
        emit_deopt(g, i, x->pc, x->live_in & x->dirty_in);
        return true;
    case K_RET: {
        store_cr(g, x->use & ~(BIT(1) | BIT(2)));
        mv_t m[2] = { val(g, x, 1, RET1), val(g, x, 2, RET2) };
        pmove(g, m, 2);
        frr(g, false, X_XOR, RAX, RAX);
        epilogue(g);
        return true;
    }
    case K_TJUMP: {
        // through the function's table of host offsets, by guest offset;
        // a target that is not one goes back to the blocks at the jump
        lea(e, RAX, src(g, d->rs1, T0), d->imm);
        fri(g, false, 5, RAX, (int32_t)fn->start);
        fl(g); emit_byte(e, 0xA8); emit_byte(e, 3);         // test al, 3
        add_site(g, jcc(g, CC_NE), i, -1);
        fri(g, false, 7, RAX, 4 * fn->n);
        add_site(g, jcc(g, CC_AE), i, -1);
        emit_byte(e, 0x48); emit_byte(e, 0x8D); emit_byte(e, 0x0D); emit_dword(e, 0);   // lea rcx, [rip + table]
        g->tj = realloc(g->tj, (g->ntj + 1) * sizeof(tj_t));
        g->tj[g->ntj++] = (tj_t){ emit_offset(e) - 4 };
        rx_(e, true, 0x63, RAX, T1, RAX, 0, false);         // movsxd rax, [rcx + rax]
        test(g, false, RAX);                                // not a target
        add_site(g, jcc(g, CC_E), i, -1);
        frr(g, true, X_ADD, T1, RAX);
        jmp_reg(g, T1);
        return true;
    }
    }

    if (fp_op(op)) { emit_fp(g, x); return true; }
    if (is_load(op)) {
        static const int LD[] = { [OP_LDW - OP_LDB] = X_MOV, [OP_LDH - OP_LDB] = X_MOVSX16, [OP_LDHU - OP_LDB] = X_MOVZX16,
                                  [OP_LDB - OP_LDB] = X_MOVSX8, [OP_LDBU - OP_LDB] = X_MOVZX8 };
        int32_t disp;
        int a = address(g, i, &disp), h;
        if (rd == 0 || dead) {                      // the check stays
            if (!ft_guarded || (x->frame && fn->frame_check)) return true;
            h = T1;                                 // and the access, for its fault
        } else h = dst(g, rd, T1);
        mark_access(g, i, a);
        rx_(e, false, LD[op - OP_LDB], h, MEM, a, disp, false);
        if (rd && !dead) fin(g, rd, h);
        return true;
    }
    if (is_store(op)) {
        int32_t disp;
        int a = address(g, i, &disp), v = d->rs2 ? src(g, d->rs2, T1) : 0;
        mark_access(g, i, a);
        if (op == OP_STH) emit_byte(e, 0x66);
        if (d->rs2) rx_(e, false, op == OP_STB ? ST8 : ST32, v, MEM, a, disp, op == OP_STB);
        else {
            rx_(e, false, op == OP_STB ? 0xC6 : 0xC7, 0, MEM, a, disp, false);
            if (op == OP_STB) emit_byte(e, 0); else if (op == OP_STH) emit_word(e, 0); else emit_dword(e, 0);
        }
        return true;
    }
    if (is_branch(op)) {
        int a = d->rs1, b = d->rs2;
        if ((op == OP_BEQ || op == OP_BNE) && a == 0) { a = b; b = 0; }
        cmp_guest(g, a, b);
        int c = op == OP_BEQ ? CC_E : op == OP_BNE ? CC_NE : op == OP_BLT ? CC_L :
                op == OP_BGE ? CC_GE : op == OP_BLTU ? CC_B : CC_AE;
        add_fix(g, jcc(g, c), x->succ[x->nsucc - 1]);
        return true;
    }
    if (op == OP_JAL) {                             // a jump within the function
        add_fix(g, jmp(g), x->succ[0]);
        return true;
    }
    if (op == OP_NOP || rd == 0 || dead) return true;

    if (g->keep[i] && (op == OP_SUB || op == OP_AND || op == OP_OR || op == OP_XOR)) { emit_kept(g, d); return true; }
    int h = dst(g, rd, T0);
    switch (op) {
    case OP_ADD:                                    // (ft_host_keeps_flags)
        if (d->rs2 == 0) mov(e, h, src(g, d->rs1, h));
        else if (d->rs1 == 0) mov(e, h, src(g, d->rs2, h));
        else { int a = src(g, d->rs1, T0); rx_(e, false, 0x8D, h, a, src(g, d->rs2, T1), 0, false); }
        break;
    case OP_SUB: binop(g, X_SUB, d, false); return true;
    case OP_AND: binop(g, X_AND, d, true); return true;
    case OP_OR:  binop(g, X_OR, d, true); return true;
    case OP_XOR: binop(g, X_XOR, d, true); return true;
    case OP_MUL: binop(g, X_IMUL, d, true); return true;
    case OP_SLL: case OP_SRL: case OP_SRA:
        mov(e, T1, src(g, d->rs2, T1));             // by cl, which takes the count mod 32 as we do
        mov(e, h, src(g, d->rs1, h));
        fshcl(g, op == OP_SLL ? 4 : op == OP_SRL ? 5 : 7, h);
        break;
    case OP_MULH: case OP_MULHU:
        mov(e, RAX, src(g, d->rs1, RAX));
        f7(g, false, op == OP_MULH ? 5 : 4, src(g, d->rs2, T1));
        put(g, rd, RDX);
        return true;
    case OP_DIV: case OP_REM: {
        // by 0: -1, and the remainder what was divided.  By -1: made
        // apart, idiv trapping on the least integer
        mov(e, T1, src(g, d->rs2, T1));
        mov(e, RAX, src(g, d->rs1, RAX));
        test(g, false, T1);
        size_t z = jcc(g, CC_E);
        fri(g, false, 7, T1, -1);
        size_t m = jcc(g, CC_E);
        fl(g); emit_byte(e, 0x99);                  // cdq
        f7(g, false, 7, T1);
        size_t j0 = jmp(g);
        here(g, z);
        if (op == OP_DIV) imm32(e, RAX, 0xFFFFFFFFu); else mov(e, RDX, RAX);
        size_t j1 = jmp(g);
        here(g, m);
        if (op == OP_DIV) f7(g, false, 3, RAX); else imm32(e, RDX, 0);
        here(g, j0); here(g, j1);
        put(g, rd, op == OP_DIV ? RAX : RDX);
        return true;
    }
    case OP_SLT: case OP_SLTU: case OP_SEQ: case OP_SNE: case OP_SGT: case OP_SGTU:
    case OP_SLE: case OP_SLEU: case OP_SGE: case OP_SGEU: case OP_SLTI: case OP_SLTIU:
        setcc(g, rd, set_flags(g, d));
        return true;
    case OP_ADDI:
        if (d->rs1 == 0) imm32(e, h, (uint32_t)d->imm);
        else lea(e, h, src(g, d->rs1, T0), d->imm);
        break;
    case OP_ANDI: case OP_ORI: case OP_XORI:
        mov(e, h, src(g, d->rs1, h));
        fri(g, false, op == OP_ANDI ? 4 : op == OP_ORI ? 1 : 6, h, d->imm);
        break;
    case OP_SLLI: case OP_SRLI: case OP_SRAI:
        mov(e, h, src(g, d->rs1, h));
        if (d->imm & 31) fsh(g, false, op == OP_SLLI ? 4 : op == OP_SRLI ? 5 : 7, h, d->imm & 31);
        break;
    case OP_LUI: imm32(e, h, (uint32_t)d->imm); break;
    default: return false;
    }
    fin(g, rd, h);
    return true;
}

// a deopt: the registers the blocks will read go back to cr, the dropped
// saves are made, and the guest pc goes back in eax
static void emit_deopt(gen_t *g, int idx, uint32_t pc, uint32_t mask) {
    fn_t *fn = g->fn;
    fi_t *x = &fn->f[idx];
    const sst_t at = ft_state_at(fn, idx), *s = &at;
    emit_ctx_t *e = &g->e;
    if (ft_trace) {
        // caller-saved host registers hold guest values: kept around the call
        for (int k = 0; k < 6; k++) emit_push_r64(e, CL_POOL[k]);
        imm32(e, RDI, pc);
        imm32(e, RSI, x->kind == K_TJUMP || x->kind == K_LEAVE ? 1 : pc != x->pc ? 2 : 0);
        call_host(g, (void *)ft_trace_deopt);
        for (int k = 5; k >= 0; k--) emit_pop_r64(e, CL_POOL[k]);
    }
    if (ft_deopts) {
        imm64(e, T2, (uint64_t)(uintptr_t)ft_deopts);
        fl(g); emit_byte(e, 0x83); emit_byte(e, MODRM(0, 0, RDX)); emit_byte(e, 1);     // add dword [rdx], 1
    }
    // the slots a dropped save would have filled: entry values, still in cr
    for (int r = 1; r < 32; r++) {
        if (!(s->sm & BIT(r))) continue;
        bool dropped = false;
        for (int j = 0; j < fn->n && !dropped; j++)
            if (fn->st[j].set && fn->f[j].kind == K_SAVE && fn->f[j].drop && fn->f[j].eoff == s->s[r]) dropped = true;
        if (!dropped) continue;
        lea(e, T1, src(g, 29, T0), s->s[r] - s->sp);
        if (fn->eslot[r] >= 0) ld(e, T2, RSP, fn->eslot[r]); else ld(e, T2, CR_, CR(r));
        rx_(e, false, ST32, T2, MEM, T1, 0, false);
    }
    store_cr(g, mask);
    imm32(e, RAX, pc);
    epilogue(g);
}

// The frame, once: [entry sp + fmin, entry sp + fmax) is in the stack.  In
// line, whether it lies in the upper part of the stack above the guard, of
// a size that is a power of two: where a frame almost always is.
static void frame_check(gen_t *g, int i) {
    fn_t *fn = g->fn;
    dbt_cpu_state_t *cpu = fn->cpu;
    int64_t lo = (int64_t)fn->fmin - fn->st[i].sp, hi = (int64_t)fn->fmax - fn->st[i].sp;
    uint32_t base = ft_guard_hi > ft_guard_lo ? ft_guard_hi : wx_limit(cpu);
    int64_t top = (int64_t)cpu->mem_size - hi, room = top - ((int64_t)base - lo);
    size_t at;
    int k = room > 0 ? 63 - __builtin_clzll((uint64_t)room + 1) : 32;   // top - sp < 1 << k: within
    if (top > 0 && top <= UINT32_MAX && k < 32) {
        imm32(&g->e, T0, (uint32_t)top);
        op_g(g, X_SUB, T0, 29);
        if (k) fsh(g, false, 5, T0, k);
        at = jcc(g, CC_NE);
    } else at = jmp(g);
    g->chk = realloc(g->chk, (g->nchk + 1) * sizeof(*g->chk));
    g->chk[g->nchk].at = at;
    g->chk[g->nchk].idx = i;
    g->chk[g->nchk++].back = emit_offset(&g->e);
}
static void cmp_far(gen_t *g, int r, uint32_t v) { imm32(&g->e, T0, v); frr(g, true, X_CMP, r, T0); }
// out of line, for a frame anywhere else, 64-bit: at or above the W^X
// limit, within memory, and clear of the guard below the stack (there the
// blocks make the saves, in order, and fault at the one they would)
static void frame_check_slow(gen_t *g, int n) {
    fn_t *fn = g->fn;
    dbt_cpu_state_t *cpu = fn->cpu;
    int i = g->chk[n].idx;
    here(g, g->chk[n].at);
    int64_t lo = (int64_t)fn->fmin - fn->st[i].sp, hi = (int64_t)fn->fmax - fn->st[i].sp;
    int sp = src(g, 29, T0);
    addx(g, T1, sp, lo);
    addx(g, T2, sp, hi);
    cmp_far(g, T1, wx_limit(cpu));
    add_site(g, jcc(g, CC_L), i, -1);
    cmp_far(g, T2, cpu->mem_size);
    add_site(g, jcc(g, CC_G), i, -1);
    if (ft_guard_hi > ft_guard_lo) {
        cmp_far(g, T2, ft_guard_lo);
        size_t skip = jcc(g, CC_LE);                        // ends below the guard
        cmp_far(g, T1, ft_guard_hi);
        add_site(g, jcc(g, CC_L), i, -1);
        here(g, skip);
    }
    patch(g, jmp(g), g->chk[n].back);
}

// The way in from the blocks, fn(cr, mem): the arguments of recv from cr,
// then the register entry, or for one at a loop head what follows; and r1,
// r2 and sp back into cr after it.  up: what sp at the entry is above sp now
static size_t memory_entry(gen_t *g, uint32_t recv, int32_t up) {
    emit_ctx_t *e = &g->e;
    emit_push_r64(e, RBP);
    emit_push_r64(e, R14);
    fri(g, true, 5, RSP, 8);
    mov64(e, CR_, RDI);
    mov64(e, MEM, RSI);
    for (int r = 3; r <= 8; r++) if (recv & BIT(r)) ld(e, ARGREG[r], CR_, CR(r));
    ld(e, RAX, CR_, CR(29));
    if (up) lea(e, RAX, RAX, up);
    st(e, RAX, RSP, 0);
    size_t bl = call(g);
    test(g, false, RAX);
    size_t out = jcc(g, CC_NE);
    st(e, RET1, CR_, CR(1));
    st(e, RET2, CR_, CR(2));
    ld(e, T1, RSP, 0);
    st(e, T1, CR_, CR(29));
    here(g, out);
    fri(g, true, 0, RSP, 8);
    emit_pop_r64(e, R14);
    emit_pop_r64(e, RBP);
    emit_byte(e, 0xC3);
    return bl;
}

void *ft_host_compile(fn_t *fn) {
    gen_t g = { .fn = fn };
    size_t nacc0 = ft_nacc;                         // what a failure takes back
    int nbl0 = ft_ld.nbl;
    g.lab = calloc(fn->n, sizeof(size_t));
    g.keep = calloc(fn->n, 1);
    for (int l = 0; l < fn->n; l++)
        for (int q = fn->f[l].sel; q && q < l; q++) g.keep[q] = true;   // (sel is one past the set)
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
    size_t bl = memory_entry(&g, fn->recv, 0);
    size_t inner = emit_offset(e);
    here(&g, bl);
    prologue(&g);
    // the entry values an exact call may overwrite in cr
    for (int r = 1; r < 32; r++)
        if (fn->eslot[r] >= 0) { ld(e, T1, CR_, CR(r)); st(e, T1, RSP, fn->eslot[r]); }
    // the arguments: what is read before it is written
    {
        mv_t m[7]; int n = 0;
        for (int r = 3; r <= 29; r++) {
            if ((r > 8 && r != 29) || !(live & BIT(r))) continue;
            int w = r == 29 ? RAX : ARGREG[r];
            if (fn->host[r] >= 0) m[n++] = (mv_t){ fn->host[r], 0, w };
            else st(e, w, RSP, fn->slot[r]);
        }
        pmove(&g, m, n);
    }
    for (int r = 1; r < 32; r++) if ((live & BIT(r)) && !(INREG & BIT(r)) && r != 29) getcr(&g, r);
    bool ok = true;
    for (int i = 0; i < fn->n && ok; i++) {
        g.lab[i] = emit_offset(e);
        if (!fn->st[i].set) continue;
        if (fn->f[i].fchk && !fn->cpu->bounds_checks_disabled) frame_check(&g, i);
        ok = emit_inst_at(&g, i);
        // falling into an instruction nothing reaches cannot happen: a
        // reached instruction's successors are reached
    }
    size_t body_end = emit_offset(e);
    for (int k = 0; k < g.nchk && ok; k++) frame_check_slow(&g, k);
    // where the checks go
    for (int k = 0; k < g.nsite && ok; k++) {
        here(&g, g.site[k].at);
        fi_t *sx = &fn->f[g.site[k].idx];
        if (g.site[k].areg >= 0) {                   // the access faults, as in the blocks
            mov(e, RSI, g.site[k].areg);
            imm32(e, RDI, g.site[k].pc);
            call_host(&g, (void *)ft_fault);
            emit_byte(e, 0xCC);
        } else emit_deopt(&g, g.site[k].idx, g.site[k].pc, sx->live_in & sx->dirty_in);
    }
    if (!e->overflow) for (int k = 0; k < g.nfix; k++) patch(&g, g.fix[k].at, g.lab[g.fix[k].target]);
    // An entry at each loop head the blocks count (S32_FTIER=jit), for an
    // activation they are running (ftier_a64.c)
    size_t stubs_end = emit_offset(e);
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
        size_t obl = memory_entry(&g, 0, -s->sp);
        here(&g, obl);
        prologue(&g);
        for (int pass = 0; pass < 2; pass++) {
            // pass 0: the copies in the frame; then the live registers; pass 1: cr
            for (int r = 1; r < 32; r++) {
                if (!((pass ? fix : fn->Z) & BIT(r))) continue;
                if (s->O & BIT(r)) ld(e, T2, CR_, CR(r));
                else {
                    ld(e, T1, CR_, CR(29));
                    lea(e, T1, T1, s->s[r] - s->sp);
                    rx_(e, false, X_MOV, T2, MEM, T1, 0, false);
                }
                if (pass) st(e, T2, CR_, CR(r)); else st(e, T2, RSP, fn->eslot[r]);
            }
            if (pass) break;
            for (int r = 1; r < 32; r++) if (x->live_in & BIT(r)) getcr(&g, r);
        }
        patch(&g, jmp(&g), g.lab[i]);
        osr = realloc(osr, (nosr + 1) * sizeof(osr_t));
        osr[nosr++] = (osr_t){ (uint32_t)w, x->pc, s->sp, fn->fmin, fn->fmax, fn->frame_check };
    }
    // the table, one for every table jump: host offsets from it by guest
    // offset, 0 where no target is (the jump then goes back to the blocks)
    if (g.ntj && ok) {
        while (emit_offset(e) & 3) emit_byte(e, 0xCC);
        size_t tab = emit_offset(e);
        for (int k = 0; k < g.ntj; k++) patch(&g, g.tj[k].at, tab);
        bool *is_t = calloc(fn->n, 1);
        for (int j = 0; j < fn->norph; j++) if (fn->st[fn->orph[j]].set) is_t[fn->orph[j]] = true;
        for (int j = 0; j < fn->n; j++) emit_dword(e, is_t[j] ? (uint32_t)(int32_t)((int64_t)g.lab[j] - (int64_t)tab) : 0);
        free(is_t);
    }
    if (g.lost) ok = false;
    void *code = NULL;
    const char *dump = getenv("S32_FTIER_DUMP");     // the host bytes, for llvm-mc
    if (dump && ok && !e->overflow) {
        FILE *df = fopen(dump, "a");
        if (df) {
            // and where the register entry, the stubs and the entries at loop heads begin
            fprintf(df, "# 0x%08X at %p: inner %zX, stubs %zX, loop heads %zX", fn->start, (void *)e->buf,
                    inner, body_end, stubs_end);
            for (size_t k = 0; k < emit_offset(e); k++) fprintf(df, k & 15 ? " 0x%02x" : "\n0x%02x", e->buf[k]);
            fprintf(df, "\n");
            fclose(df);
        }
    }
    if (ok && !e->overflow) {
        code = e->buf;
        fn->inner = e->buf + inner;
        for (int k = 0; k < nosr; k++) {
            osr[k].off += (uint32_t)(e->buf - ft_buf);
            ft_osr[ft_nosr++] = osr[k];
        }
        fn->nosr = nosr;
        ft_used += (emit_offset(e) + 15) & ~(size_t)15;
    } else { ft_nacc = nacc0; ft_ld.nbl = nbl0; }
    dbt_jit_writable_end();
    free(g.lab); free(g.keep); free(g.fix); free(g.site); free(g.tj); free(g.chk); free(osr);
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
    for (int r = 3; r <= 8; r++) if (args & BIT(r)) st(&e, ARGREG[r], CR_, CR(r));
    st(&e, RAX, CR_, CR(29));
    imm32(&e, RAX, addr);
    emit_byte(&e, 0xC3);
    void *code = e.buf;
    ft_used += 64;
    dbt_clear_icache(code, (uint8_t *)code + 64);
    dbt_jit_writable_end();
    return e.overflow ? NULL : code;
}
#endif
