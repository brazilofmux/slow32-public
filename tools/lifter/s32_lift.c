/*
 * s32_lift.c - SLOW-32 binary lifter to LLVM IR
 *
 * Stage 2: Per-function lifting with global register file.
 * Functions detected from JAL rd!=0 targets. Each function gets its own
 * LLVM function with alloca-based registers; inter-function state passes
 * through @regs global array.
 *
 * Usage: s32-lift input.s32x [-o output.ll]
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <stdbool.h>
#include "../../common/s32_formats.h"

/* ========================================================================
 * Opcode definitions (from translate.h)
 * ======================================================================== */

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
#define OP_FADD_S 0x53
#define OP_FSUB_S 0x54
#define OP_FMUL_S 0x55
#define OP_FDIV_S 0x56
#define OP_FSQRT_S 0x57
#define OP_FEQ_S  0x58
#define OP_FLT_S  0x59
#define OP_FLE_S  0x5A
#define OP_FCVT_W_S  0x5B
#define OP_FCVT_WU_S 0x5C
#define OP_FCVT_S_W  0x5D
#define OP_FCVT_S_WU 0x5E
#define OP_FNEG_S 0x5F
#define OP_FABS_S 0x60
#define OP_FADD_D 0x61
#define OP_FSUB_D 0x62
#define OP_FMUL_D 0x63
#define OP_FDIV_D 0x64
#define OP_FSQRT_D 0x65
#define OP_FEQ_D  0x66
#define OP_FLT_D  0x67
#define OP_FLE_D  0x68
#define OP_FCVT_W_D  0x69
#define OP_FCVT_WU_D 0x6A
#define OP_FCVT_D_W  0x6B
#define OP_FCVT_D_WU 0x6C
#define OP_FCVT_D_S  0x6D
#define OP_FCVT_S_D  0x6E
#define OP_FNEG_D 0x6F
#define OP_FABS_D 0x70
#define OP_FCVT_L_S  0x71
#define OP_FCVT_LU_S 0x72
#define OP_FCVT_S_L  0x73
#define OP_FCVT_S_LU 0x74
#define OP_FCVT_L_D  0x75
#define OP_FCVT_LU_D 0x76
#define OP_FCVT_D_L  0x77
#define OP_FCVT_D_LU 0x78
#define OP_HALT   0x7F

/* ========================================================================
 * Instruction field extraction
 * ======================================================================== */

#define OPCODE(inst) ((inst) & 0x7F)
#define RD(inst)     (((inst) >> 7) & 0x1F)
#define RS1(inst)    (((inst) >> 15) & 0x1F)
#define RS2(inst)    (((inst) >> 20) & 0x1F)

static int32_t imm_i(uint32_t inst) {
    return ((int32_t)inst) >> 20;
}

static uint32_t imm_i_unsigned(uint32_t inst) {
    return (inst >> 20) & 0xFFF;
}

static int32_t imm_s(uint32_t inst) {
    return (int32_t)(((inst >> 7) & 0x1F) | (((int32_t)inst >> 25) << 5));
}

static int32_t imm_b(uint32_t inst) {
    return (int32_t)((((inst >> 8) & 0xF) << 1) |
                     (((inst >> 25) & 0x3F) << 5) |
                     (((inst >> 7) & 0x1) << 11) |
                     (((int32_t)inst >> 31) << 12));
}

static int32_t imm_j(uint32_t inst) {
    uint32_t imm20   = (inst >> 31) & 0x1;
    uint32_t imm10_1 = (inst >> 21) & 0x3FF;
    uint32_t imm11   = (inst >> 20) & 0x1;
    uint32_t imm19_12 = (inst >> 12) & 0xFF;
    int32_t imm = (imm20 << 20) | (imm19_12 << 12) | (imm11 << 11) | (imm10_1 << 1);
    if (imm & 0x100000) imm |= (int32_t)0xFFE00000;
    return imm;
}

static int32_t imm_u(uint32_t inst) {
    return (int32_t)(inst & 0xFFFFF000);
}

/* ========================================================================
 * Global state
 * ======================================================================== */

static FILE *out;

/* Code section */
static uint32_t *code;
static uint32_t code_base;
static uint32_t code_size;
static uint32_t code_limit_addr;
static int num_inst;

/* Data sections */
#define MAX_DATA_SECTIONS 32
static struct {
    uint32_t vaddr;
    uint32_t size;
    uint8_t *data;
} data_secs[MAX_DATA_SECTIONS];
static int num_data_secs;

/* Header info */
static uint32_t entry_point;
static uint32_t mem_size;
static uint32_t stack_base;
static uint32_t mmio_base;
static uint32_t header_flags;

/* Basic block tracking */
static bool *block_starts;  /* indexed by instruction index: (pc - code_base)/4 */
static bool *jump_target;   /* likewise: a branch, a jump or a data word goes here */
static bool *addr_taken;    /* likewise: a data word holds this instruction's address
                             * (a jump table's entry, a function pointer) */

/* Function tracking */
#define MAX_FUNCTIONS 4096
static uint32_t func_entries[MAX_FUNCTIONS]; /* sorted by PC */
static int num_funcs;

/* Safety flags */
static bool safe_mode = false;
static const char *target_triple;   /* -triple T; none: llc's host default */

/* Temp variable counter for unique SSA names */
static int temp_ctr;

/* Code addresses the executable's symbol table names (functions, and
 * perhaps labels in hand-written assembly); each starts a function, so
 * that a function reached only through a pointer is one */
static uint32_t *code_syms;
static int num_code_syms;

/* setjmp and longjmp by name, or ~0: calls to them become the host's */
static uint32_t setjmp_pc = ~0u, longjmp_pc = ~0u;

/* Which function we're currently emitting (index into func_entries) */
static int cur_func_idx;

/* ========================================================================
 * .s32x file loading
 * ======================================================================== */

static void load_s32x(const char *path) {
    FILE *f = fopen(path, "rb");
    if (!f) { perror(path); exit(1); }

    s32x_header_t hdr;
    if (fread(&hdr, sizeof(hdr), 1, f) != 1) {
        fprintf(stderr, "Error: failed to read header\n");
        exit(1);
    }
    if (hdr.magic != S32X_MAGIC) {
        fprintf(stderr, "Error: not a .s32x file (magic=0x%08x)\n", hdr.magic);
        exit(1);
    }

    entry_point = hdr.entry;
    mem_size = hdr.mem_size;
    stack_base = hdr.stack_base;
    mmio_base = hdr.mmio_base;
    header_flags = hdr.flags;

    /* Read section table */
    s32x_section_t *sections = malloc(hdr.nsections * sizeof(s32x_section_t));
    fseek(f, hdr.sec_offset, SEEK_SET);
    if (fread(sections, sizeof(s32x_section_t), hdr.nsections, f) != hdr.nsections) {
        fprintf(stderr, "Error: failed to read section table\n");
        exit(1);
    }

    s32x_section_t *symsec = NULL, *namesec = NULL;
    for (uint32_t i = 0; i < hdr.nsections; i++) {
        if (sections[i].type == S32_SEC_SYMTAB) symsec = &sections[i];
        if (sections[i].type == S32_SEC_STRTAB) namesec = &sections[i];
    }
    if (symsec && namesec && symsec->size >= sizeof(s32o_symbol_t)) {
        /* an executable counts a symbol's section from 0; 0xFFFF is none */
        uint32_t n = symsec->size / sizeof(s32o_symbol_t);
        s32o_symbol_t *syms = malloc(symsec->size);
        char *names = malloc(namesec->size + 1);
        if (fseek(f, symsec->offset, SEEK_SET) == 0 &&
            fread(syms, sizeof(s32o_symbol_t), n, f) == n &&
            fseek(f, namesec->offset, SEEK_SET) == 0 &&
            fread(names, 1, namesec->size, f) == namesec->size) {
            names[namesec->size] = 0;
            code_syms = malloc(n * sizeof(uint32_t));
            for (uint32_t k = 0; k < n; k++) {
                if (syms[k].section >= hdr.nsections ||
                    sections[syms[k].section].type != S32_SEC_CODE)
                    continue;
                code_syms[num_code_syms++] = syms[k].value;
                const char *nm = syms[k].name_offset < namesec->size ? names + syms[k].name_offset : "";
                if (strcmp(nm, "setjmp") == 0) setjmp_pc = syms[k].value;
                if (strcmp(nm, "longjmp") == 0) longjmp_pc = syms[k].value;
            }
        }
        free(syms);
        free(names);
    }

    for (uint32_t i = 0; i < hdr.nsections; i++) {
        s32x_section_t *s = &sections[i];
        if (s->type == S32_SEC_CODE && s->size > 0 && !code) {
            code_base = s->vaddr;
            code_size = s->size;
            code = malloc(code_size);
            fseek(f, s->offset, SEEK_SET);
            fread(code, 1, code_size, f);
        } else if ((s->type == S32_SEC_DATA || s->type == S32_SEC_RODATA) && s->size > 0) {
            if (num_data_secs >= MAX_DATA_SECTIONS) {
                fprintf(stderr, "Warning: too many data sections, skipping\n");
                continue;
            }
            int idx = num_data_secs++;
            data_secs[idx].vaddr = s->vaddr;
            data_secs[idx].size = s->size;
            data_secs[idx].data = malloc(s->size);
            fseek(f, s->offset, SEEK_SET);
            fread(data_secs[idx].data, 1, s->size, f);
        }
    }

    if (!code) {
        fprintf(stderr, "Error: no code section found\n");
        exit(1);
    }

    num_inst = code_size / 4;
    code_limit_addr = code_base + code_size;

    free(sections);
    fclose(f);

    fprintf(stderr, "Loaded: %d instructions, entry=0x%x, stack=0x%x, mem=%uMB\n",
            num_inst, entry_point, stack_base, mem_size / (1024*1024));
    for (int i = 0; i < num_data_secs; i++) {
        fprintf(stderr, "  data section: vaddr=0x%x size=%u\n",
                data_secs[i].vaddr, data_secs[i].size);
    }
}

/* ========================================================================
 * Basic block and function analysis
 * ======================================================================== */

static inline bool pc_in_code(uint32_t pc) {
    return pc >= code_base && pc < code_limit_addr && ((pc - code_base) % 4 == 0);
}

static inline int pc_to_idx(uint32_t pc) {
    return (pc - code_base) / 4;
}

static void mark_block_start(uint32_t pc) {
    if (pc_in_code(pc))
        block_starts[pc_to_idx(pc)] = true;
}

static int cmp_u32(const void *a, const void *b) {
    uint32_t va = *(const uint32_t *)a;
    uint32_t vb = *(const uint32_t *)b;
    return (va > vb) - (va < vb);
}

static void add_func_entry(uint32_t pc) {
    if (!pc_in_code(pc)) return;
    /* Check for duplicates */
    for (int i = 0; i < num_funcs; i++)
        if (func_entries[i] == pc) return;
    if (num_funcs >= MAX_FUNCTIONS) {
        fprintf(stderr, "Warning: too many functions\n");
        return;
    }
    func_entries[num_funcs++] = pc;
}

/* Is the given PC a known function entry? (binary search, array must be sorted) */
static bool is_func_entry(uint32_t pc) {
    int lo = 0, hi = num_funcs - 1;
    while (lo <= hi) {
        int mid = (lo + hi) / 2;
        if (func_entries[mid] == pc) return true;
        if (func_entries[mid] < pc) lo = mid + 1;
        else hi = mid - 1;
    }
    return false;
}

/* Get the end address of a function (start of next function, or code_limit_addr) */
/* `jalr r0, r31, 0` is a return when r31 holds what the function was
 * entered with; clang also jumps through a table with it (`ldw lr,
 * lr+0; jalr zero, lr, 0` in Lua's correctgraylist), r31 being free once
 * saved.  So: an indirect jump when the last write of r31 in its block is
 * anything but a reload from the frame or a call. */
static bool lr_jump_is_table(uint32_t pc, uint32_t fstart) {
    for (uint32_t q = pc; q > fstart; ) {
        if (block_starts[pc_to_idx(q)] && q != pc) break;
        q -= 4;
        uint32_t in = code[pc_to_idx(q)];
        uint32_t op = OPCODE(in);
        if (op == OP_JAL || op == OP_JALR || (op >= OP_BEQ && op <= OP_BGEU)) {
            if (RD(in) == 31 && (op == OP_JAL || op == OP_JALR)) return false;
            break;
        }
        if (RD(in) != 31) continue;
        if (op == OP_LDW && (RS1(in) == 29 || RS1(in) == 30)) return false;
        switch (op) {   /* formats with no rd */
        case OP_STW: case OP_STH: case OP_STB:
            continue;
        default:
            return true;
        }
    }
    return false;
}

static uint32_t func_end(int func_idx) {
    if (func_idx + 1 < num_funcs)
        return func_entries[func_idx + 1];
    return code_limit_addr;
}

/* Check if a PC is within the current function's range */
static bool pc_in_cur_func(uint32_t pc) {
    return pc >= func_entries[cur_func_idx] && pc < func_end(cur_func_idx);
}

static void find_block_starts_and_functions(void) {
    block_starts = calloc(num_inst, sizeof(bool));

    addr_taken = calloc(num_inst, sizeof(bool));
    jump_target = calloc(num_inst, sizeof(bool));

    /* Entry point is a function, and so is each code symbol */
    add_func_entry(entry_point);
    for (int i = 0; i < num_code_syms; i++)
        add_func_entry(code_syms[i]);
    mark_block_start(entry_point);
    mark_block_start(code_base);

    /* First pass: scan for JAL rd!=0 to find function entries */
    for (int i = 0; i < num_inst; i++) {
        uint32_t pc = code_base + i * 4;
        uint32_t inst = code[i];
        uint32_t op = OPCODE(inst);

        if (op == OP_JAL && RD(inst) != 0) {
            int32_t offset = imm_j(inst);
            uint32_t target = pc + offset;
            add_func_entry(target);
        }
    }

    /* Second pass: detect function entries by prologue pattern.
     * After a return (jalr r0, r31, 0), if the next instruction is
     * addi sp, sp, -N (N > 0), it's a function entry. */
    for (int i = 0; i < num_inst - 1; i++) {
        uint32_t inst = code[i];
        uint32_t op = OPCODE(inst);
        /* Look for jalr r0, r31, 0 (return) */
        if (op == OP_JALR && RD(inst) == 0 && RS1(inst) == 31 && imm_i(inst) == 0) {
            /* Check next non-return instruction */
            int j = i + 1;
            while (j < num_inst && OPCODE(code[j]) == OP_JALR &&
                   RD(code[j]) == 0 && RS1(code[j]) == 31 && imm_i(code[j]) == 0)
                j++;
            if (j < num_inst) {
                uint32_t next = code[j];
                /* addi sp, sp, -N → op=ADDI, rd=29, rs1=29, imm < 0 */
                if (OPCODE(next) == OP_ADDI && RD(next) == 29 && RS1(next) == 29 &&
                    imm_i(next) < 0) {
                    add_func_entry(code_base + j * 4);
                }
            }
        }
    }

    /* Sort function entries by PC */
    qsort(func_entries, num_funcs, sizeof(uint32_t), cmp_u32);

    /* The places an indirect jump within a function can go (a switch's
     * jump table): a data word holding the address of an instruction
     * inside a function that has an indirect jump -- not its entry, which
     * is a function pointer.  Any data word in the code's range would
     * do, but a small number in the data then splits a block, and raising
     * stops at every block's start (benchmark_core lost a third). */
    {
        bool *has_ijump = calloc(num_funcs, sizeof(bool));
        for (int f = 0; f < num_funcs; f++)
            for (uint32_t pc = func_entries[f]; pc < func_end(f) && pc_in_code(pc); pc += 4) {
                uint32_t in = code[pc_to_idx(pc)];
                if (OPCODE(in) == OP_JALR && RD(in) == 0 &&
                    (RS1(in) != 31 || lr_jump_is_table(pc, func_entries[f])))
                    has_ijump[f] = true;
            }
        for (int d = 0; d < num_data_secs; d++)
            for (uint32_t o = 0; o + 4 <= data_secs[d].size; o += 4) {
                uint32_t w;
                memcpy(&w, data_secs[d].data + o, 4);
                if (!pc_in_code(w) || is_func_entry(w)) continue;
                int lo = 0, hi = num_funcs - 1, f = -1;   /* the last entry <= w */
                while (lo <= hi) {
                    int mid = (lo + hi) / 2;
                    if (func_entries[mid] <= w) { f = mid; lo = mid + 1; } else hi = mid - 1;
                }
                if (f < 0 || !has_ijump[f]) continue;
                addr_taken[pc_to_idx(w)] = true;
                jump_target[pc_to_idx(w)] = true;
                mark_block_start(w);
            }
        free(has_ijump);
    }

    /* All function entries are block starts */
    for (int i = 0; i < num_funcs; i++)
        mark_block_start(func_entries[i]);

    /* Second pass: find basic block boundaries */
    for (int i = 0; i < num_inst; i++) {
        uint32_t pc = code_base + i * 4;
        uint32_t inst = code[i];
        uint32_t op = OPCODE(inst);

        switch (op) {
        case OP_BEQ: case OP_BNE: case OP_BLT: case OP_BGE:
        case OP_BLTU: case OP_BGEU: {
            int32_t offset = imm_b(inst);
            uint32_t target = pc + 4 + offset;  /* branches are PC+4 relative */
            mark_block_start(target);
            if (pc_in_code(target)) jump_target[pc_to_idx(target)] = true;
            if (i + 1 < num_inst) mark_block_start(pc + 4);
            break;
        }
        case OP_JAL: {
            int32_t offset = imm_j(inst);
            uint32_t target = pc + offset;
            mark_block_start(target);
            if (RD(inst) == 0 && pc_in_code(target)) jump_target[pc_to_idx(target)] = true;
            if (i + 1 < num_inst) mark_block_start(pc + 4);
            break;
        }
        case OP_JALR:
        case OP_HALT:
            if (i + 1 < num_inst) mark_block_start(pc + 4);
            break;
        default:
            break;
        }
    }

    int nblocks = 0;
    for (int i = 0; i < num_inst; i++)
        if (block_starts[i]) nblocks++;
    fprintf(stderr, "Found %d functions, %d basic blocks\n", num_funcs, nblocks);
}

/* ========================================================================
 * IR emission helpers
 * ======================================================================== */

static int T(void) { return temp_ctr++; }

/* ---- Raising: what is known of each register within a basic block ----
 *
 * SLOW-32 has no select, and its compilers write one as mask arithmetic:
 * LLVM's back end (SLOW32ISelLowering.cpp, LowerSELECT) makes c ? T : F
 *
 *     sXX  c, ...          compare: 0 or 1
 *     sub  m, zero, c      -c: 0 or all ones
 *     xor  d, T, F
 *     and  d, d, m
 *     xor  r, F, d         F ^ ((T ^ F) & -c)
 *
 * Lifted as written, that is arithmetic LLVM's optimizer does not see
 * through (instcombine turns the compare into shifts first), and the
 * host's back end never gets the select it has an instruction for: on
 * arm64 the branch kernel of benchmark_core ran 1.75 times native, and
 * 1.0 with the select raised.  So the lifter keeps, for each register,
 * the value it holds (an IR temp) and what is known of it, and writes
 * the mask as select c, -1, 0, an AND with one as select c, x, 0, and
 * the whole as select c, T, F.  Facts hold within one basic block: they
 * are cleared at every label and when a call reloads the registers. */
enum { VF_NONE, VF_BOOL, VF_MASK, VF_XOR, VF_DIFF };
static struct {
    int val;        /* the IR temp the register holds, or -1 */
    int kind;       /* VF_BOOL: val is zext c; VF_MASK: val is -zext c;
                     * VF_XOR: val is a ^ b; VF_DIFF: val is (a ^ b) & -zext c */
    int c, a, b;
} vf[32];
static bool raise_selects = true;   /* -no-raise turns it off, for A/B */

/* -abi: the program keeps SLOW-32's calling convention (the LLVM back
 * end's and stage08's): a callee reads its arguments in r3-r10 and sp,
 * and the caller reads its result in r1-r2 and nothing else it did not
 * keep in a callee-saved register, which here a callee cannot touch:
 * each function holds the registers in locals of its own.  So a call
 * writes r3-r10 and sp to @regs and reads r1-r2 back, a return writes
 * r1-r2, and the rest stays in host registers across the call.  Stores
 * through sp skip the MMIO doorbell check: the stack is not MMIO. */
static bool abi_calls;

/* -abi: in a function's first block, when no jump comes back to it,
 * which registers it has not yet written: there a callee-saved register
 * (or lr) holds only what its caller left in @regs, which no one reads,
 * so the prologue's saving it to the stack is dropped (and with it the
 * epilogue's restoring it, a load opt then removes as dead) */
static bool in_entry_block;
static bool written[32];

static void vf_clear(void) {
    for (int i = 0; i < 32; i++) { vf[i].val = -1; vf[i].kind = VF_NONE; }
}

/* Read a guest register. Emits a load from the alloca. Returns temp ID. */
static int read_reg(int reg) {
    int t = T();
    if (reg == 0) {
        fprintf(out, "  %%t%d = add i32 0, 0\n", t);
    } else {
        fprintf(out, "  %%t%d = load i32, ptr %%r%d\n", t, reg);
        if (vf[reg].val < 0) vf[reg].val = t;
    }
    return t;
}

/* Write a temp value to a guest register. No-op for r0. */
static void write_reg(int reg, int t) {
    if (reg == 0) return;
    fprintf(out, "  store i32 %%t%d, ptr %%r%d\n", t, reg);
    vf[reg].val = t;
    vf[reg].kind = VF_NONE;
    written[reg] = true;
}

/* A register's value as one temp for the whole block: the temp last
 * stored to it, or its first load (r0: a constant 0 each time) */
static int reg_value(int reg) {
    int t = read_reg(reg);
    return reg == 0 ? t : vf[reg].val;
}

/* rd now holds zext of the i1 temp c */
static void vf_bool(int rd, int c) {
    if (rd == 0) return;
    vf[rd].kind = VF_BOOL;
    vf[rd].c = c;
}

/* The raised forms of SUB, AND and XOR, when they apply; true if emitted */
static bool raise_select_op(uint32_t op, int rd, int rs1, int rs2) {
    if (!raise_selects || rd == 0) return false;
    if (op == OP_SUB && rs1 == 0 && rs2 != 0 && vf[rs2].kind == VF_BOOL) {
        int c = vf[rs2].c, t = T();
        fprintf(out, "  %%t%d = select i1 %%t%d, i32 -1, i32 0\n", t, c);
        write_reg(rd, t);
        vf[rd].kind = VF_MASK;
        vf[rd].c = c;
        return true;
    }
    if (op == OP_AND) {
        int m = -1, o = -1;
        if (rs2 != 0 && vf[rs2].kind == VF_MASK) { m = rs2; o = rs1; }
        else if (rs1 != 0 && vf[rs1].kind == VF_MASK) { m = rs1; o = rs2; }
        if (m < 0 || o == 0) return false;
        int c = vf[m].c;
        bool diff = vf[o].kind == VF_XOR;
        int a = vf[o].a, b = vf[o].b;
        int x = reg_value(o);
        int t = T();
        fprintf(out, "  %%t%d = select i1 %%t%d, i32 %%t%d, i32 0\n", t, c, x);
        write_reg(rd, t);
        if (diff) { vf[rd].kind = VF_DIFF; vf[rd].c = c; vf[rd].a = a; vf[rd].b = b; }
        return true;
    }
    if (op == OP_XOR) {
        for (int k = 0; k < 2; k++) {
            int d = k ? rs1 : rs2, f = k ? rs2 : rs1;
            if (d == 0 || f == 0 || vf[d].kind != VF_DIFF) continue;
            int fv = reg_value(f);
            if (fv != vf[d].a && fv != vf[d].b) continue;
            int tv = fv == vf[d].a ? vf[d].b : vf[d].a;
            int t = T();
            /* F ^ ((T ^ F) & -c) is c ? T : F */
            fprintf(out, "  %%t%d = select i1 %%t%d, i32 %%t%d, i32 %%t%d\n", t, vf[d].c, tv, fv);
            write_reg(rd, t);
            return true;
        }
        int a = reg_value(rs1), b = reg_value(rs2);
        int t = T();
        fprintf(out, "  %%t%d = xor i32 %%t%d, %%t%d\n", t, a, b);
        write_reg(rd, t);
        vf[rd].kind = VF_XOR;
        vf[rd].a = a;
        vf[rd].b = b;
        return true;
    }
    return false;
}

/* Read a 32-bit float from a register */
static int read_f32(int reg) {
    int ti = read_reg(reg);
    int tf = T();
    fprintf(out, "  %%t%d = bitcast i32 %%t%d to float\n", tf, ti);
    return tf;
}

/* Write a 32-bit float to a register */
static void write_f32(int reg, int tf) {
    if (reg == 0) return;
    int ti = T();
    fprintf(out, "  %%t%d = bitcast float %%t%d to i32\n", ti, tf);
    write_reg(reg, ti);
}

/* Read a 64-bit double from a register pair (reg, reg+1) */
static int read_f64(int reg) {
    int low = read_reg(reg);
    int high = read_reg(reg + 1);
    int low64 = T();
    fprintf(out, "  %%t%d = zext i32 %%t%d to i64\n", low64, low);
    int high64 = T();
    fprintf(out, "  %%t%d = zext i32 %%t%d to i64\n", high64, high);
    int high_shl = T();
    fprintf(out, "  %%t%d = shl i64 %%t%d, 32\n", high_shl, high64);
    int val64 = T();
    fprintf(out, "  %%t%d = or i64 %%t%d, %%t%d\n", val64, low64, high_shl);
    int val = T();
    fprintf(out, "  %%t%d = bitcast i64 %%t%d to double\n", val, val64);
    return val;
}

/* Write a 64-bit double to a register pair (reg, reg+1) */
static void write_f64(int reg, int val) {
    if (reg == 0) return;
    int val64 = T();
    fprintf(out, "  %%t%d = bitcast double %%t%d to i64\n", val64, val);
    int low64 = T();
    fprintf(out, "  %%t%d = and i64 %%t%d, 4294967295\n", low64, val64);
    int high64 = T();
    fprintf(out, "  %%t%d = lshr i64 %%t%d, 32\n", high64, val64);
    int low = T();
    fprintf(out, "  %%t%d = trunc i64 %%t%d to i32\n", low, low64);
    int high = T();
    fprintf(out, "  %%t%d = trunc i64 %%t%d to i32\n", high, high64);
    write_reg(reg, low);
    write_reg(reg + 1, high);
}

/* Read a 64-bit integer from a register pair (reg, reg+1) */
static int read_i64(int reg) {
    int low = read_reg(reg);
    int high = read_reg(reg + 1);
    int low64 = T();
    fprintf(out, "  %%t%d = zext i32 %%t%d to i64\n", low64, low);
    int high64 = T();
    fprintf(out, "  %%t%d = zext i32 %%t%d to i64\n", high64, high);
    int high_shl = T();
    fprintf(out, "  %%t%d = shl i64 %%t%d, 32\n", high_shl, high64);
    int val64 = T();
    fprintf(out, "  %%t%d = or i64 %%t%d, %%t%d\n", val64, low64, high_shl);
    return val64;
}

/* Write a 64-bit integer to a register pair (reg, reg+1) */
static void write_i64(int reg, int val64) {
    if (reg == 0) return;
    int low64 = T();
    fprintf(out, "  %%t%d = and i64 %%t%d, 4294967295\n", low64, val64);
    int high64 = T();
    fprintf(out, "  %%t%d = lshr i64 %%t%d, 32\n", high64, val64);
    int low = T();
    fprintf(out, "  %%t%d = trunc i64 %%t%d to i32\n", low, low64);
    int high = T();
    fprintf(out, "  %%t%d = trunc i64 %%t%d to i32\n", high, high64);
    write_reg(reg, low);
    write_reg(reg + 1, high);
}

static void emit_bounds_check(int addr_temp, int size, bool is_write, uint32_t pc) {
    if (!safe_mode) return;
    int sp = read_reg(29);
    fprintf(out, "  call void @s32_check_bounds(i32 %%t%d, i32 %d, i32 %d, i32 %u, i32 %%t%d)\n",
            addr_temp, size, is_write ? 1 : 0, pc, sp);
}

static void require_reg_pair(uint32_t pc, int reg, const char *op_name) {
    if (reg >= 31) {
        fprintf(stderr, "Error: %s requires register pair r%d/r%d at pc=0x%08x\n",
                op_name, reg, reg + 1, pc);
        exit(1);
    }
}

/* Emit a memory address computation with optional bounds check.
 * Returns the ptr temp.  If addr_out is non-NULL, stores the i32 address
 * temp there (needed by stores for emit_mmio_check). */
static int emit_mem_addr(int base_temp, int32_t offset, int size,
                         bool is_write, uint32_t pc, int *addr_out) {
    int addr = T();
    fprintf(out, "  %%t%d = add i32 %%t%d, %d\n", addr, base_temp, offset);
    emit_bounds_check(addr, size, is_write, pc);
    int ptr;
    if (abi_calls) {
        /* -abi: compiled code never counts on an address wrapping at 2^32,
         * so base and offset add in 64 bits; then the host's addressing
         * takes the offset, and mem + base serves each access through
         * one register (an access that wrapped would fault instead) */
        int base64 = T(), bp = T();
        ptr = T();
        fprintf(out, "  %%t%d = zext i32 %%t%d to i64\n", base64, base_temp);
        fprintf(out, "  %%t%d = getelementptr i8, ptr %%mem, i64 %%t%d\n", bp, base64);
        fprintf(out, "  %%t%d = getelementptr i8, ptr %%t%d, i64 %d\n", ptr, bp, offset);
    } else {
        int addr64 = T();
        fprintf(out, "  %%t%d = zext i32 %%t%d to i64\n", addr64, addr);
        ptr = T();
        fprintf(out, "  %%t%d = getelementptr i8, ptr %%mem, i64 %%t%d\n", ptr, addr64);
    }
    if (addr_out) *addr_out = addr;
    return ptr;
}

/* Helper to emit a call to s32_mmio_service if an address is in the MMIO trigger range.
 * Currently triggers on REQ_HEAD (base + 0) or RESP_TAIL (base + 0x2004) writes. */
static void emit_mmio_check(int addr_temp, uint32_t pc, int base_reg) {
    if (!(header_flags & S32X_FLAG_MMIO) || mmio_base == 0) return;
    if (abi_calls && base_reg == 29) return;   /* -abi: the stack is not MMIO */

    int is_req_head = T();
    fprintf(out, "  %%t%d = icmp eq i32 %%t%d, %u\n", is_req_head, addr_temp, mmio_base);
    int is_resp_tail = T();
    fprintf(out, "  %%t%d = icmp eq i32 %%t%d, %u\n", is_resp_tail, addr_temp, mmio_base + 0x2004);
    int is_mmio = T();
    fprintf(out, "  %%t%d = or i1 %%t%d, %%t%d\n", is_mmio, is_req_head, is_resp_tail);
    fprintf(out, "  br i1 %%t%d, label %%mmio_trigger_%x, label %%mmio_done_%x\n",
            is_mmio, pc, pc);
    fprintf(out, "\nmmio_trigger_%x:\n", pc);
    fprintf(out, "  call void @s32_mmio_service()\n");
    fprintf(out, "  br label %%mmio_done_%x\n", pc);
    fprintf(out, "\nmmio_done_%x:\n", pc);
}

/* Flush local allocas (r1-r31) to @regs global */
static void emit_flush_regs(void) {
    for (int i = 1; i < 32; i++) {
        int t = T();
        fprintf(out, "  %%t%d = load i32, ptr %%r%d\n", t, i);
        int gep = T();
        fprintf(out, "  %%t%d = getelementptr [32 x i32], ptr @regs, i64 0, i64 %d\n", gep, i);
        fprintf(out, "  store i32 %%t%d, ptr %%t%d\n", t, gep);
    }
}

static void flush_reg(int i) {
    int t = T();
    fprintf(out, "  %%t%d = load i32, ptr %%r%d\n", t, i);
    int gep = T();
    fprintf(out, "  %%t%d = getelementptr [32 x i32], ptr @regs, i64 0, i64 %d\n", gep, i);
    fprintf(out, "  store i32 %%t%d, ptr %%t%d\n", t, gep);
}

/* Before a call or a tail call */
static void emit_flush_args(void) {
    if (!abi_calls) { emit_flush_regs(); return; }
    for (int i = 3; i <= 10; i++) flush_reg(i);
    flush_reg(29);
}

static void emit_reload_regs(void);

/* Reload local allocas (r1-r31) from @regs global */
static void emit_reload_regs(void) {
    vf_clear();
    for (int i = 1; i < 32; i++) {
        int gep = T();
        fprintf(out, "  %%t%d = getelementptr [32 x i32], ptr @regs, i64 0, i64 %d\n", gep, i);
        int t = T();
        fprintf(out, "  %%t%d = load i32, ptr %%t%d\n", t, gep);
        fprintf(out, "  store i32 %%t%d, ptr %%r%d\n", t, i);
    }
}

/* A lifted function is { i32, i32 } @func_0xN(ptr %mem, r3..r8, sp): it
 * returns r1 and r2.  Eight parameters, as many as the host passes in
 * registers (arm64; x86-64 has six), so that a tail call -- from
 * s32_dispatch too -- stays a jump on the host and mutual tail recursion
 * does not grow its stack.  r9 and r10, the arguments of the few
 * functions with seven or eight, go through @regs.  Under -abi a call
 * passes only these; otherwise the whole file goes through @regs as well,
 * and the parameters and results are copies of what is there. */
#define FN_ARGS 7
static const int fn_arg_regs[FN_ARGS] = { 3, 4, 5, 6, 7, 8, 29 };

static void flush_reg(int i);

/* Before a direct call under -abi: the arguments not passed as parameters */
static void emit_flush_spill_args(void) {
    flush_reg(9);
    flush_reg(10);
}

static int emit_call_func(uint32_t target) {
    int a[FN_ARGS];
    for (int k = 0; k < FN_ARGS; k++) a[k] = read_reg(fn_arg_regs[k]);
    int v = T();
    fprintf(out, "  %%t%d = call { i32, i32 } @func_0x%x(ptr %%mem", v, target);
    for (int k = 0; k < FN_ARGS; k++) fprintf(out, ", i32 %%t%d", a[k]);
    fprintf(out, ")\n");
    return v;
}

/* Through s32_dispatch, which takes the arguments from @regs */
static int emit_call_dispatch(const char *target) {
    int v = T();
    fprintf(out, "  %%t%d = call { i32, i32 } @s32_dispatch(ptr %%mem, i32 %s)\n", v, target);
    return v;
}

/* After a call that returns here */
static void emit_call_result(int v) {
    if (!abi_calls) { emit_reload_regs(); return; }
    vf_clear();
    for (int i = 1; i <= 2; i++) {
        int t = T();
        fprintf(out, "  %%t%d = extractvalue { i32, i32 } %%t%d, %d\n", t, v, i - 1);
        write_reg(i, t);
    }
}

static void emit_ret_value(int v) {
    fprintf(out, "  ret { i32, i32 } %%t%d\n", v);
}

/* A guest return */
static void emit_return(void) {
    if (!abi_calls) emit_flush_regs();
    int a = read_reg(1), b = read_reg(2), p = T(), q = T();
    fprintf(out, "  %%t%d = insertvalue { i32, i32 } poison, i32 %%t%d, 0\n", p, a);
    fprintf(out, "  %%t%d = insertvalue { i32, i32 } %%t%d, i32 %%t%d, 1\n", q, p, b);
    fprintf(out, "  ret { i32, i32 } %%t%d\n", q);
}

/* ========================================================================
 * Opcode name tables
 * ======================================================================== */

static const char *r_type_ir_op(uint32_t op) {
    switch (op) {
    case OP_ADD: return "add";
    case OP_SUB: return "sub";
    case OP_XOR: return "xor";
    case OP_OR:  return "or";
    case OP_AND: return "and";
    case OP_SLL: return "shl";
    case OP_SRL: return "lshr";
    case OP_SRA: return "ashr";
    case OP_MUL: return "mul";
    default:     return NULL;
    }
}

static const char *cmp_pred(uint32_t op) {
    switch (op) {
    case OP_SLT:  return "slt";
    case OP_SLTU: return "ult";
    case OP_SEQ:  return "eq";
    case OP_SNE:  return "ne";
    case OP_SGT:  return "sgt";
    case OP_SGTU: return "ugt";
    case OP_SLE:  return "sle";
    case OP_SLEU: return "ule";
    case OP_SGE:  return "sge";
    case OP_SGEU: return "uge";
    default:      return "eq";
    }
}

static const char *br_pred(uint32_t op) {
    switch (op) {
    case OP_BEQ:  return "eq";
    case OP_BNE:  return "ne";
    case OP_BLT:  return "slt";
    case OP_BGE:  return "sge";
    case OP_BLTU: return "ult";
    case OP_BGEU: return "uge";
    default:      return "eq";
    }
}

/* ========================================================================
 * Per-instruction IR emission
 * Returns true if the instruction is a block terminator.
 * ======================================================================== */

static bool emit_instruction(uint32_t pc, uint32_t inst) {
    uint32_t op = OPCODE(inst);
    int rd = RD(inst), rs1 = RS1(inst), rs2 = RS2(inst);

    /* ---- Simple R-type arithmetic ---- */
    const char *ir_op = r_type_ir_op(op);
    if (ir_op && raise_select_op(op, rd, rs1, rs2)) return false;
    if (ir_op) {
        int a = read_reg(rs1), b = read_reg(rs2);
        /* For shifts, mask amount to 5 bits (SLOW-32 behavior).
         * Without this, LLVM treats shift >= 32 as UB and miscompiles. */
        if (op == OP_SLL || op == OP_SRL || op == OP_SRA) {
            int masked = T();
            fprintf(out, "  %%t%d = and i32 %%t%d, 31\n", masked, b);
            b = masked;
        }
        int t = T();
        fprintf(out, "  %%t%d = %s i32 %%t%d, %%t%d\n", t, ir_op, a, b);
        write_reg(rd, t);
        return false;
    }

    switch (op) {

    /* ---- Signed division/remainder ----
     * Division never traps (docs/SPEC.md): x / 0 is -1 and x % 0 is x;
     * INT_MIN / -1 is INT_MIN and INT_MIN % -1 is 0.  Both are undefined
     * for LLVM's sdiv and srem, so those divisors become 1, which gives
     * the overflow case its answer, and a zero divisor is selected after. */
    case OP_DIV: case OP_REM: {
        int a = read_reg(rs1), b = read_reg(rs2);
        int z = T(), m = T(), n = T(), v = T(), u = T(), d = T(), q = T(), t = T();
        fprintf(out, "  %%t%d = icmp eq i32 %%t%d, 0\n", z, b);
        fprintf(out, "  %%t%d = icmp eq i32 %%t%d, -2147483648\n", m, a);
        fprintf(out, "  %%t%d = icmp eq i32 %%t%d, -1\n", n, b);
        fprintf(out, "  %%t%d = and i1 %%t%d, %%t%d\n", v, m, n);
        fprintf(out, "  %%t%d = or i1 %%t%d, %%t%d\n", u, z, v);
        fprintf(out, "  %%t%d = select i1 %%t%d, i32 1, i32 %%t%d\n", d, u, b);
        fprintf(out, "  %%t%d = %s i32 %%t%d, %%t%d\n", q, op == OP_DIV ? "sdiv" : "srem", a, d);
        if (op == OP_DIV)
            fprintf(out, "  %%t%d = select i1 %%t%d, i32 -1, i32 %%t%d\n", t, z, q);
        else
            fprintf(out, "  %%t%d = select i1 %%t%d, i32 %%t%d, i32 %%t%d\n", t, z, a, q);
        write_reg(rd, t);
        return false;
    }

    /* ---- Multiply high (signed) ---- */
    case OP_MULH: {
        int a = read_reg(rs1), b = read_reg(rs2);
        int a64 = T(), b64 = T();
        fprintf(out, "  %%t%d = sext i32 %%t%d to i64\n", a64, a);
        fprintf(out, "  %%t%d = sext i32 %%t%d to i64\n", b64, b);
        int prod = T();
        fprintf(out, "  %%t%d = mul i64 %%t%d, %%t%d\n", prod, a64, b64);
        int hi = T();
        fprintf(out, "  %%t%d = lshr i64 %%t%d, 32\n", hi, prod);
        int t = T();
        fprintf(out, "  %%t%d = trunc i64 %%t%d to i32\n", t, hi);
        write_reg(rd, t);
        return false;
    }

    /* ---- Multiply high (unsigned) ---- */
    case OP_MULHU: {
        int a = read_reg(rs1), b = read_reg(rs2);
        int a64 = T(), b64 = T();
        fprintf(out, "  %%t%d = zext i32 %%t%d to i64\n", a64, a);
        fprintf(out, "  %%t%d = zext i32 %%t%d to i64\n", b64, b);
        int prod = T();
        fprintf(out, "  %%t%d = mul i64 %%t%d, %%t%d\n", prod, a64, b64);
        int hi = T();
        fprintf(out, "  %%t%d = lshr i64 %%t%d, 32\n", hi, prod);
        int t = T();
        fprintf(out, "  %%t%d = trunc i64 %%t%d to i32\n", t, hi);
        write_reg(rd, t);
        return false;
    }

    /* ---- f32 arithmetic ---- */
    case OP_FADD_S: {
        int a = read_f32(rs1), b = read_f32(rs2);
        int t = T();
        fprintf(out, "  %%t%d = fadd float %%t%d, %%t%d\n", t, a, b);
        write_f32(rd, t);
        return false;
    }
    case OP_FSUB_S: {
        int a = read_f32(rs1), b = read_f32(rs2);
        int t = T();
        fprintf(out, "  %%t%d = fsub float %%t%d, %%t%d\n", t, a, b);
        write_f32(rd, t);
        return false;
    }
    case OP_FMUL_S: {
        int a = read_f32(rs1), b = read_f32(rs2);
        int t = T();
        fprintf(out, "  %%t%d = fmul float %%t%d, %%t%d\n", t, a, b);
        write_f32(rd, t);
        return false;
    }
    case OP_FDIV_S: {
        int a = read_f32(rs1), b = read_f32(rs2);
        int t = T();
        fprintf(out, "  %%t%d = fdiv float %%t%d, %%t%d\n", t, a, b);
        write_f32(rd, t);
        return false;
    }
    case OP_FSQRT_S: {
        int a = read_f32(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call float @llvm.sqrt.f32(float %%t%d)\n", t, a);
        write_f32(rd, t);
        return false;
    }

    /* ---- f32 comparison ---- */
    case OP_FEQ_S: {
        int a = read_f32(rs1), b = read_f32(rs2);
        int c = T();
        fprintf(out, "  %%t%d = fcmp oeq float %%t%d, %%t%d\n", c, a, b);
        int t = T();
        fprintf(out, "  %%t%d = zext i1 %%t%d to i32\n", t, c);
        write_reg(rd, t);
        vf_bool(rd, c);
        return false;
    }
    case OP_FLT_S: {
        int a = read_f32(rs1), b = read_f32(rs2);
        int c = T();
        fprintf(out, "  %%t%d = fcmp olt float %%t%d, %%t%d\n", c, a, b);
        int t = T();
        fprintf(out, "  %%t%d = zext i1 %%t%d to i32\n", t, c);
        write_reg(rd, t);
        vf_bool(rd, c);
        return false;
    }
    case OP_FLE_S: {
        int a = read_f32(rs1), b = read_f32(rs2);
        int c = T();
        fprintf(out, "  %%t%d = fcmp ole float %%t%d, %%t%d\n", c, a, b);
        int t = T();
        fprintf(out, "  %%t%d = zext i1 %%t%d to i32\n", t, c);
        write_reg(rd, t);
        vf_bool(rd, c);
        return false;
    }

    /* ---- f32 sign manipulation ---- */
    case OP_FNEG_S: {
        int a = read_f32(rs1);
        int t = T();
        fprintf(out, "  %%t%d = fneg float %%t%d\n", t, a);
        write_f32(rd, t);
        return false;
    }
    case OP_FABS_S: {
        int a = read_f32(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call float @llvm.fabs.f32(float %%t%d)\n", t, a);
        write_f32(rd, t);
        return false;
    }

    /* ---- f64 arithmetic ---- */
    case OP_FADD_D: {
        require_reg_pair(pc, rs1, "FADD.D");
        require_reg_pair(pc, rs2, "FADD.D");
        require_reg_pair(pc, rd, "FADD.D");
        int a = read_f64(rs1), b = read_f64(rs2);
        int t = T();
        fprintf(out, "  %%t%d = fadd double %%t%d, %%t%d\n", t, a, b);
        write_f64(rd, t);
        return false;
    }
    case OP_FSUB_D: {
        require_reg_pair(pc, rs1, "FSUB.D");
        require_reg_pair(pc, rs2, "FSUB.D");
        require_reg_pair(pc, rd, "FSUB.D");
        int a = read_f64(rs1), b = read_f64(rs2);
        int t = T();
        fprintf(out, "  %%t%d = fsub double %%t%d, %%t%d\n", t, a, b);
        write_f64(rd, t);
        return false;
    }
    case OP_FMUL_D: {
        require_reg_pair(pc, rs1, "FMUL.D");
        require_reg_pair(pc, rs2, "FMUL.D");
        require_reg_pair(pc, rd, "FMUL.D");
        int a = read_f64(rs1), b = read_f64(rs2);
        int t = T();
        fprintf(out, "  %%t%d = fmul double %%t%d, %%t%d\n", t, a, b);
        write_f64(rd, t);
        return false;
    }
    case OP_FDIV_D: {
        require_reg_pair(pc, rs1, "FDIV.D");
        require_reg_pair(pc, rs2, "FDIV.D");
        require_reg_pair(pc, rd, "FDIV.D");
        int a = read_f64(rs1), b = read_f64(rs2);
        int t = T();
        fprintf(out, "  %%t%d = fdiv double %%t%d, %%t%d\n", t, a, b);
        write_f64(rd, t);
        return false;
    }
    case OP_FSQRT_D: {
        require_reg_pair(pc, rs1, "FSQRT.D");
        require_reg_pair(pc, rd, "FSQRT.D");
        int a = read_f64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call double @llvm.sqrt.f64(double %%t%d)\n", t, a);
        write_f64(rd, t);
        return false;
    }

    /* ---- f64 comparison ---- */
    case OP_FEQ_D: {
        require_reg_pair(pc, rs1, "FEQ.D");
        require_reg_pair(pc, rs2, "FEQ.D");
        int a = read_f64(rs1), b = read_f64(rs2);
        int c = T();
        fprintf(out, "  %%t%d = fcmp oeq double %%t%d, %%t%d\n", c, a, b);
        int t = T();
        fprintf(out, "  %%t%d = zext i1 %%t%d to i32\n", t, c);
        write_reg(rd, t);
        vf_bool(rd, c);
        return false;
    }
    case OP_FLT_D: {
        require_reg_pair(pc, rs1, "FLT.D");
        require_reg_pair(pc, rs2, "FLT.D");
        int a = read_f64(rs1), b = read_f64(rs2);
        int c = T();
        fprintf(out, "  %%t%d = fcmp olt double %%t%d, %%t%d\n", c, a, b);
        int t = T();
        fprintf(out, "  %%t%d = zext i1 %%t%d to i32\n", t, c);
        write_reg(rd, t);
        vf_bool(rd, c);
        return false;
    }
    case OP_FLE_D: {
        require_reg_pair(pc, rs1, "FLE.D");
        require_reg_pair(pc, rs2, "FLE.D");
        int a = read_f64(rs1), b = read_f64(rs2);
        int c = T();
        fprintf(out, "  %%t%d = fcmp ole double %%t%d, %%t%d\n", c, a, b);
        int t = T();
        fprintf(out, "  %%t%d = zext i1 %%t%d to i32\n", t, c);
        write_reg(rd, t);
        vf_bool(rd, c);
        return false;
    }

    /* ---- f64 sign manipulation ---- */
    case OP_FNEG_D: {
        require_reg_pair(pc, rs1, "FNEG.D");
        require_reg_pair(pc, rd, "FNEG.D");
        int a = read_f64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = fneg double %%t%d\n", t, a);
        write_f64(rd, t);
        return false;
    }
    case OP_FABS_D: {
        require_reg_pair(pc, rs1, "FABS.D");
        require_reg_pair(pc, rd, "FABS.D");
        int a = read_f64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call double @llvm.fabs.f64(double %%t%d)\n", t, a);
        write_f64(rd, t);
        return false;
    }

    /* ---- Conversions ----
     * to an integer: past the range its nearest end, a NaN 0 (docs/SPEC.md
     * 4.7), where LLVM's plain fptosi and fptoui have no value at all */
    case OP_FCVT_W_S: {
        int a = read_f32(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call i32 @llvm.fptosi.sat.i32.f32(float %%t%d)\n", t, a);
        write_reg(rd, t);
        return false;
    }
    case OP_FCVT_WU_S: {
        int a = read_f32(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call i32 @llvm.fptoui.sat.i32.f32(float %%t%d)\n", t, a);
        write_reg(rd, t);
        return false;
    }
    case OP_FCVT_S_W: {
        int a = read_reg(rs1);
        int t = T();
        fprintf(out, "  %%t%d = sitofp i32 %%t%d to float\n", t, a);
        write_f32(rd, t);
        return false;
    }
    case OP_FCVT_S_WU: {
        int a = read_reg(rs1);
        int t = T();
        fprintf(out, "  %%t%d = uitofp i32 %%t%d to float\n", t, a);
        write_f32(rd, t);
        return false;
    }
    case OP_FCVT_W_D: {
        require_reg_pair(pc, rs1, "FCVT.W.D");
        int a = read_f64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call i32 @llvm.fptosi.sat.i32.f64(double %%t%d)\n", t, a);
        write_reg(rd, t);
        return false;
    }
    case OP_FCVT_WU_D: {
        require_reg_pair(pc, rs1, "FCVT.WU.D");
        int a = read_f64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call i32 @llvm.fptoui.sat.i32.f64(double %%t%d)\n", t, a);
        write_reg(rd, t);
        return false;
    }
    case OP_FCVT_D_W: {
        require_reg_pair(pc, rd, "FCVT.D.W");
        int a = read_reg(rs1);
        int t = T();
        fprintf(out, "  %%t%d = sitofp i32 %%t%d to double\n", t, a);
        write_f64(rd, t);
        return false;
    }
    case OP_FCVT_D_WU: {
        require_reg_pair(pc, rd, "FCVT.D.WU");
        int a = read_reg(rs1);
        int t = T();
        fprintf(out, "  %%t%d = uitofp i32 %%t%d to double\n", t, a);
        write_f64(rd, t);
        return false;
    }
    case OP_FCVT_D_S: {
        require_reg_pair(pc, rd, "FCVT.D.S");
        int a = read_f32(rs1);
        int t = T();
        fprintf(out, "  %%t%d = fpext float %%t%d to double\n", t, a);
        write_f64(rd, t);
        return false;
    }
    case OP_FCVT_S_D: {
        require_reg_pair(pc, rs1, "FCVT.S.D");
        int a = read_f64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = fptrunc double %%t%d to float\n", t, a);
        write_f32(rd, t);
        return false;
    }
    case OP_FCVT_L_S: {
        require_reg_pair(pc, rd, "FCVT.L.S");
        int a = read_f32(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call i64 @llvm.fptosi.sat.i64.f32(float %%t%d)\n", t, a);
        write_i64(rd, t);
        return false;
    }
    case OP_FCVT_LU_S: {
        require_reg_pair(pc, rd, "FCVT.LU.S");
        int a = read_f32(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call i64 @llvm.fptoui.sat.i64.f32(float %%t%d)\n", t, a);
        write_i64(rd, t);
        return false;
    }
    case OP_FCVT_S_L: {
        require_reg_pair(pc, rs1, "FCVT.S.L");
        int a = read_i64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = sitofp i64 %%t%d to float\n", t, a);
        write_f32(rd, t);
        return false;
    }
    case OP_FCVT_S_LU: {
        require_reg_pair(pc, rs1, "FCVT.S.LU");
        int a = read_i64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = uitofp i64 %%t%d to float\n", t, a);
        write_f32(rd, t);
        return false;
    }
    case OP_FCVT_L_D: {
        require_reg_pair(pc, rs1, "FCVT.L.D");
        require_reg_pair(pc, rd, "FCVT.L.D");
        int a = read_f64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call i64 @llvm.fptosi.sat.i64.f64(double %%t%d)\n", t, a);
        write_i64(rd, t);
        return false;
    }
    case OP_FCVT_LU_D: {
        require_reg_pair(pc, rs1, "FCVT.LU.D");
        require_reg_pair(pc, rd, "FCVT.LU.D");
        int a = read_f64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = call i64 @llvm.fptoui.sat.i64.f64(double %%t%d)\n", t, a);
        write_i64(rd, t);
        return false;
    }
    case OP_FCVT_D_L: {
        require_reg_pair(pc, rs1, "FCVT.D.L");
        require_reg_pair(pc, rd, "FCVT.D.L");
        int a = read_i64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = sitofp i64 %%t%d to double\n", t, a);
        write_f64(rd, t);
        return false;
    }
    case OP_FCVT_D_LU: {
        require_reg_pair(pc, rs1, "FCVT.D.LU");
        require_reg_pair(pc, rd, "FCVT.D.LU");
        int a = read_i64(rs1);
        int t = T();
        fprintf(out, "  %%t%d = uitofp i64 %%t%d to double\n", t, a);
        write_f64(rd, t);
        return false;
    }

    /* ---- R-type comparisons ---- */
    case OP_SLT: case OP_SLTU: case OP_SEQ: case OP_SNE:
    case OP_SGT: case OP_SGTU: case OP_SLE: case OP_SLEU:
    case OP_SGE: case OP_SGEU: {
        int a = read_reg(rs1), b = read_reg(rs2);
        int c = T();
        fprintf(out, "  %%t%d = icmp %s i32 %%t%d, %%t%d\n", c, cmp_pred(op), a, b);
        int t = T();
        fprintf(out, "  %%t%d = zext i1 %%t%d to i32\n", t, c);
        write_reg(rd, t);
        vf_bool(rd, c);
        return false;
    }

    /* ---- ADDI (sign-extended immediate) ---- */
    case OP_ADDI: {
        int a = read_reg(rs1);
        int32_t imm = imm_i(inst);
        int t = T();
        fprintf(out, "  %%t%d = add i32 %%t%d, %d\n", t, a, imm);
        write_reg(rd, t);
        return false;
    }

    /* ---- ORI, ANDI, XORI (zero-extended immediate) ---- */
    case OP_ORI: {
        int a = read_reg(rs1);
        uint32_t imm = imm_i_unsigned(inst);
        int t = T();
        fprintf(out, "  %%t%d = or i32 %%t%d, %u\n", t, a, imm);
        write_reg(rd, t);
        return false;
    }
    case OP_ANDI: {
        int a = read_reg(rs1);
        uint32_t imm = imm_i_unsigned(inst);
        int t = T();
        fprintf(out, "  %%t%d = and i32 %%t%d, %u\n", t, a, imm);
        write_reg(rd, t);
        return false;
    }
    case OP_XORI: {
        bool was_bool = rs1 != 0 && vf[rs1].kind == VF_BOOL;
        int bc = vf[rs1].c;
        int a = read_reg(rs1);
        uint32_t imm = imm_i_unsigned(inst);
        int t = T();
        fprintf(out, "  %%t%d = xor i32 %%t%d, %u\n", t, a, imm);
        write_reg(rd, t);
        if (was_bool && imm == 1 && raise_selects) {   /* !c is a boolean too */
            int nc = T();
            fprintf(out, "  %%t%d = xor i1 %%t%d, true\n", nc, bc);
            vf_bool(rd, nc);
        }
        return false;
    }

    /* ---- Shift immediates ---- */
    case OP_SLLI: {
        int a = read_reg(rs1);
        uint32_t shamt = imm_i_unsigned(inst) & 0x1F;
        int t = T();
        fprintf(out, "  %%t%d = shl i32 %%t%d, %u\n", t, a, shamt);
        write_reg(rd, t);
        return false;
    }
    case OP_SRLI: {
        int a = read_reg(rs1);
        uint32_t shamt = imm_i_unsigned(inst) & 0x1F;
        int t = T();
        fprintf(out, "  %%t%d = lshr i32 %%t%d, %u\n", t, a, shamt);
        write_reg(rd, t);
        return false;
    }
    case OP_SRAI: {
        int a = read_reg(rs1);
        uint32_t shamt = imm_i_unsigned(inst) & 0x1F;
        int t = T();
        fprintf(out, "  %%t%d = ashr i32 %%t%d, %u\n", t, a, shamt);
        write_reg(rd, t);
        return false;
    }

    /* ---- SLTI (sign-extended immediate, signed comparison) ---- */
    case OP_SLTI: {
        int a = read_reg(rs1);
        int32_t imm = imm_i(inst);
        int c = T();
        fprintf(out, "  %%t%d = icmp slt i32 %%t%d, %d\n", c, a, imm);
        int t = T();
        fprintf(out, "  %%t%d = zext i1 %%t%d to i32\n", t, c);
        write_reg(rd, t);
        vf_bool(rd, c);
        return false;
    }

    /* ---- SLTIU (zero-extended immediate, unsigned comparison) ---- */
    case OP_SLTIU: {
        int a = read_reg(rs1);
        uint32_t imm = imm_i_unsigned(inst);
        int c = T();
        fprintf(out, "  %%t%d = icmp ult i32 %%t%d, %u\n", c, a, imm);
        int t = T();
        fprintf(out, "  %%t%d = zext i1 %%t%d to i32\n", t, c);
        write_reg(rd, t);
        vf_bool(rd, c);
        return false;
    }

    /* ---- LUI ---- */
    case OP_LUI: {
        int32_t imm = imm_u(inst);
        int t = T();
        fprintf(out, "  %%t%d = add i32 0, %d\n", t, imm);
        write_reg(rd, t);
        return false;
    }

    /* ---- Loads ---- */
    case OP_LDW: {
        int base = read_reg(rs1);
        int ptr = emit_mem_addr(base, imm_i(inst), 4, false, pc, NULL);
        int val = T();
        fprintf(out, "  %%t%d = load i32, ptr %%t%d, align 1\n", val, ptr);
        write_reg(rd, val);
        return false;
    }
    case OP_LDH: {
        int base = read_reg(rs1);
        int ptr = emit_mem_addr(base, imm_i(inst), 2, false, pc, NULL);
        int half = T();
        fprintf(out, "  %%t%d = load i16, ptr %%t%d, align 1\n", half, ptr);
        int val = T();
        fprintf(out, "  %%t%d = sext i16 %%t%d to i32\n", val, half);
        write_reg(rd, val);
        return false;
    }
    case OP_LDB: {
        int base = read_reg(rs1);
        int ptr = emit_mem_addr(base, imm_i(inst), 1, false, pc, NULL);
        int byte_val = T();
        fprintf(out, "  %%t%d = load i8, ptr %%t%d, align 1\n", byte_val, ptr);
        int val = T();
        fprintf(out, "  %%t%d = sext i8 %%t%d to i32\n", val, byte_val);
        write_reg(rd, val);
        return false;
    }
    case OP_LDHU: {
        int base = read_reg(rs1);
        int ptr = emit_mem_addr(base, imm_i(inst), 2, false, pc, NULL);
        int half = T();
        fprintf(out, "  %%t%d = load i16, ptr %%t%d, align 1\n", half, ptr);
        int val = T();
        fprintf(out, "  %%t%d = zext i16 %%t%d to i32\n", val, half);
        write_reg(rd, val);
        return false;
    }
    case OP_LDBU: {
        int base = read_reg(rs1);
        int ptr = emit_mem_addr(base, imm_i(inst), 1, false, pc, NULL);
        int byte_val = T();
        fprintf(out, "  %%t%d = load i8, ptr %%t%d, align 1\n", byte_val, ptr);
        int val = T();
        fprintf(out, "  %%t%d = zext i8 %%t%d to i32\n", val, byte_val);
        write_reg(rd, val);
        return false;
    }

    /* ---- Stores ---- */
    case OP_STW: {
        if (abi_calls && in_entry_block && rs1 == 29 && !written[rs2] &&
            ((rs2 >= 11 && rs2 <= 28) || rs2 == 30 || rs2 == 31))
            return false;   /* a callee-saved register's incoming value */
        int base = read_reg(rs1);
        int val = read_reg(rs2);
        int addr;
        int ptr = emit_mem_addr(base, imm_s(inst), 4, true, pc, &addr);
        fprintf(out, "  store i32 %%t%d, ptr %%t%d, align 1\n", val, ptr);
        emit_mmio_check(addr, pc, rs1);
        return false;
    }
    case OP_STH: {
        int base = read_reg(rs1);
        int val = read_reg(rs2);
        int addr;
        int ptr = emit_mem_addr(base, imm_s(inst), 2, true, pc, &addr);
        int half = T();
        fprintf(out, "  %%t%d = trunc i32 %%t%d to i16\n", half, val);
        fprintf(out, "  store i16 %%t%d, ptr %%t%d, align 1\n", half, ptr);
        emit_mmio_check(addr, pc, rs1);
        return false;
    }
    case OP_STB: {
        int base = read_reg(rs1);
        int val = read_reg(rs2);
        int addr;
        int ptr = emit_mem_addr(base, imm_s(inst), 1, true, pc, &addr);
        int byte_val = T();
        fprintf(out, "  %%t%d = trunc i32 %%t%d to i8\n", byte_val, val);
        fprintf(out, "  store i8 %%t%d, ptr %%t%d, align 1\n", byte_val, ptr);
        emit_mmio_check(addr, pc, rs1);
        return false;
    }

    /* ---- JAL (direct jump and link) ---- */
    case OP_JAL: {
        int32_t offset = imm_j(inst);
        uint32_t target = pc + offset;

        if (target == setjmp_pc || target == longjmp_pc) {
            /* setjmp and longjmp are the host's: setjmp in this frame,
             * which is the frame C requires to be live at the longjmp.
             * The runtime keeps the registers setjmp saw, by buffer,
             * and longjmp puts them back in @regs with r1 its value. */
            int t = T();
            fprintf(out, "  %%t%d = add i32 0, %u\n", t, pc + 4);
            write_reg(rd, t);
            emit_flush_regs();
            if (target == longjmp_pc) {
                fprintf(out, "  call void @s32_longjmp()\n");
                fprintf(out, "  unreachable\n");
                return true;
            }
            int hb = T(), r = T();
            fprintf(out, "  %%t%d = call ptr @s32_setjmp_buf()\n", hb);
            fprintf(out, "  %%t%d = call i32 @_setjmp(ptr %%t%d) returns_twice\n", r, hb);
            fprintf(out, "  call void @s32_setjmp_ret(i32 %%t%d)\n", r);
            emit_reload_regs();
            if (rd == 0) {   /* a tail call: return what setjmp returned */
                emit_return();
                return true;
            }
            return false;
        }

        if (rd != 0 && is_func_entry(target)) {
            /* Function call: JAL rd, target where target is a function entry */
            /* Store return address in rd */
            int t = T();
            fprintf(out, "  %%t%d = add i32 0, %u\n", t, pc + 4);
            write_reg(rd, t);
            if (!abi_calls) emit_flush_regs(); else emit_flush_spill_args();
            emit_call_result(emit_call_func(target));
            /* Fall through to next instruction (not a terminator) */
            return false;
        }

        if (rd == 0 && is_func_entry(target) && !pc_in_cur_func(target)) {
            /* Tail call to another function: JAL r0, target */
            if (!abi_calls) emit_flush_regs(); else emit_flush_spill_args();
            emit_ret_value(emit_call_func(target));
            return true;
        }

        /* Local jump or cross-function jump */
        if (rd != 0) {
            int t = T();
            fprintf(out, "  %%t%d = add i32 0, %u\n", t, pc + 4);
            write_reg(rd, t);
        }
        if (pc_in_code(target) && pc_in_cur_func(target)) {
            fprintf(out, "  br label %%pc_0x%x\n", target);
        } else if (pc_in_code(target)) {
            /* Cross-function jump: flush and dispatch */
            emit_flush_regs();
            char tb[16];
            snprintf(tb, sizeof tb, "%u", target);
            emit_ret_value(emit_call_dispatch(tb));
        } else {
            fprintf(out, "  call void @llvm.trap()\n");
            fprintf(out, "  unreachable\n");
        }
        return true;
    }

    /* ---- JALR (indirect jump and link) ---- */
    case OP_JALR: {
        int32_t offset = imm_i(inst);
        int base = read_reg(rs1);
        int target = T();
        fprintf(out, "  %%t%d = add i32 %%t%d, %d\n", target, base, offset);

        /* JALR r0, r31, 0 → function return (unless r31 holds a
         * jump-table target) */
        if (rd == 0 && rs1 == 31 && offset == 0 &&
            !lr_jump_is_table(pc, func_entries[cur_func_idx])) {
            emit_return();
            return true;
        }

        /* JALR with link register → indirect call */
        if (rd != 0) {
            int t = T();
            fprintf(out, "  %%t%d = add i32 0, %u\n", t, pc + 4);
            write_reg(rd, t);
            emit_flush_args();
            char tb[16];
            snprintf(tb, sizeof tb, "%%t%d", target);
            emit_call_result(emit_call_dispatch(tb));
            return false;
        }

        /* JALR r0, rs, offset → indirect jump: to a place in this function
         * whose address is in the data (a jump table), else a tail call */
        fprintf(out, "  switch i32 %%t%d, label %%jalr_tail_%x [\n", target, pc);
        uint32_t fstart = func_entries[cur_func_idx];
        uint32_t fend = func_end(cur_func_idx);
        for (uint32_t bpc = fstart + 4; bpc < fend; bpc += 4) {
            if (addr_taken[pc_to_idx(bpc)])
                fprintf(out, "    i32 %u, label %%pc_0x%x\n", bpc, bpc);
        }
        fprintf(out, "  ]\n");
        /* Default: tail call via dispatch */
        fprintf(out, "\njalr_tail_%x:\n", pc);
        emit_flush_args();
        char tb[16];
        snprintf(tb, sizeof tb, "%%t%d", target);
        emit_ret_value(emit_call_dispatch(tb));
        return true;
    }

    /* ---- Branches ---- */
    case OP_BEQ: case OP_BNE: case OP_BLT: case OP_BGE:
    case OP_BLTU: case OP_BGEU: {
        int a = read_reg(rs1), b = read_reg(rs2);
        int c = T();
        fprintf(out, "  %%t%d = icmp %s i32 %%t%d, %%t%d\n", c, br_pred(op), a, b);
        uint32_t target = pc + 4 + imm_b(inst);
        uint32_t fall = pc + 4;
        bool target_local = pc_in_code(target) && pc_in_cur_func(target);
        bool fall_local = pc_in_code(fall) && pc_in_cur_func(fall);

        if (target_local && fall_local) {
            /* Both targets in current function - simple branch */
            fprintf(out, "  br i1 %%t%d, label %%pc_0x%x, label %%pc_0x%x\n",
                    c, target, fall);
        } else {
            /* At least one target is cross-function: use conditional blocks */
            fprintf(out, "  br i1 %%t%d, label %%br_taken_%x, label %%br_fall_%x\n",
                    c, pc, pc);
            fprintf(out, "\nbr_taken_%x:\n", pc);
            if (target_local) {
                fprintf(out, "  br label %%pc_0x%x\n", target);
            } else if (pc_in_code(target)) {
                emit_flush_regs();
                char tb[16];
                snprintf(tb, sizeof tb, "%u", target);
                emit_ret_value(emit_call_dispatch(tb));
            } else {
                fprintf(out, "  br label %%trap\n");
            }
            fprintf(out, "\nbr_fall_%x:\n", pc);
            if (fall_local) {
                fprintf(out, "  br label %%pc_0x%x\n", fall);
            } else if (pc_in_code(fall)) {
                emit_flush_regs();
                char tb[16];
                snprintf(tb, sizeof tb, "%u", fall);
                emit_ret_value(emit_call_dispatch(tb));
            } else {
                fprintf(out, "  br label %%trap\n");
            }
        }
        return true;
    }

    /* ---- NOP / YIELD ---- */
    case OP_NOP:
        return false;
    case OP_YIELD:
        fprintf(out, "  call void @s32_mmio_service()\n");
        return false;

    /* ---- DEBUG ---- */
    case OP_DEBUG: {
        int val = read_reg(rs1);
        fprintf(out, "  call void @s32_debug(i32 %%t%d)\n", val);
        return false;
    }

    /* ---- HALT ---- */
    case OP_HALT:
        fprintf(out, "  call void @s32_mmio_service()\n");
        {
            int code = read_reg(1);
            fprintf(out, "  call void @s32_halt(i32 %%t%d)\n", code);
        }
        fprintf(out, "  unreachable\n");
        return true;

    /* ---- ASSERT_EQ ---- */
    case OP_ASSERT_EQ:
        return false;

    /* ---- Unknown ---- */
    default:
        fprintf(stderr, "Warning: unimplemented opcode 0x%02x at pc=0x%x\n", op, pc);
        fprintf(out, "  ; UNIMPLEMENTED opcode 0x%02x\n", op);
        return false;
    }
}

/* ========================================================================
 * Top-level IR emission
 * ======================================================================== */

static void emit_header(void) {
    fprintf(out, "; SLOW-32 lifted binary - generated by s32-lift (Stage 2)\n");
    if (target_triple) fprintf(out, "target triple = \"%s\"\n", target_triple);
    fprintf(out, "\n");

    /* Runtime function declarations */
    fprintf(out, "declare void @s32_debug(i32)\n");
    fprintf(out, "declare void @s32_halt(i32)\n");
    fprintf(out, "declare void @s32_mmio_service()\n");
    fprintf(out, "declare void @s32_check_bounds(i32, i32, i32, i32, i32)\n");
    fprintf(out, "declare void @s32_dispatch_fail(i32)\n");
    fprintf(out, "declare ptr @s32_setjmp_buf()\n");
    fprintf(out, "declare void @s32_setjmp_ret(i32)\n");
    fprintf(out, "declare void @s32_longjmp() noreturn\n");
    fprintf(out, "declare i32 @_setjmp(ptr) returns_twice\n");
    fprintf(out, "declare void @llvm.trap() nounwind noreturn\n");
    fprintf(out, "declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)\n");
    fprintf(out, "declare float @llvm.sqrt.f32(float)\n");
    fprintf(out, "declare double @llvm.sqrt.f64(double)\n");
    fprintf(out, "declare float @llvm.fabs.f32(float)\n");
    fprintf(out, "declare i32 @llvm.fptosi.sat.i32.f32(float)\n");
    fprintf(out, "declare i32 @llvm.fptosi.sat.i32.f64(double)\n");
    fprintf(out, "declare i64 @llvm.fptosi.sat.i64.f32(float)\n");
    fprintf(out, "declare i64 @llvm.fptosi.sat.i64.f64(double)\n");
    fprintf(out, "declare i32 @llvm.fptoui.sat.i32.f32(float)\n");
    fprintf(out, "declare i32 @llvm.fptoui.sat.i32.f64(double)\n");
    fprintf(out, "declare i64 @llvm.fptoui.sat.i64.f32(float)\n");
    fprintf(out, "declare i64 @llvm.fptoui.sat.i64.f64(double)\n");
    fprintf(out, "declare double @llvm.fabs.f64(double)\n");
    fprintf(out, "\n");

    /* Memory layout constants */
    fprintf(out, "@__s32_mem_size = global i32 %u\n", mem_size);
    fprintf(out, "@__s32_stack_base = global i32 %u\n", stack_base);
    fprintf(out, "@__s32_mmio_base = global i32 %u\n", mmio_base);
    fprintf(out, "\n");

    /* Global register file for inter-function communication */
    fprintf(out, "@regs = global [32 x i32] zeroinitializer\n\n");
}

static void emit_data_constants(void) {
    for (int i = 0; i < num_data_secs; i++) {
        fprintf(out, "@__s32_data_%d = private constant [%u x i8] c\"",
                i, data_secs[i].size);
        for (uint32_t j = 0; j < data_secs[i].size; j++) {
            fprintf(out, "\\%02X", data_secs[i].data[j]);
        }
        fprintf(out, "\"\n");
    }
    if (num_data_secs > 0) fprintf(out, "\n");
}

static void emit_init_memory(void) {
    fprintf(out, "define void @s32_init_memory(ptr %%mem) {\n");
    fprintf(out, "entry:\n");
    for (int i = 0; i < num_data_secs; i++) {
        int dst = T();
        fprintf(out, "  %%t%d = getelementptr i8, ptr %%mem, i64 %u\n",
                dst, data_secs[i].vaddr);
        fprintf(out, "  call void @llvm.memcpy.p0.p0.i64(ptr %%t%d, ptr @__s32_data_%d, "
                "i64 %u, i1 false)\n", dst, i, data_secs[i].size);
    }
    fprintf(out, "  ret void\n");
    fprintf(out, "}\n\n");
}

/* Emit one lifted function */
static void emit_function(int func_idx) {
    uint32_t fstart = func_entries[func_idx];
    uint32_t fend = func_end(func_idx);
    cur_func_idx = func_idx;
    temp_ctr = 0;

    /* internal: only s32_entry and s32_dispatch are called from outside,
     * so the inliner may take a function into its callers */
    fprintf(out, "define internal { i32, i32 } @func_0x%x(ptr noalias %%mem", fstart);
    for (int k = 0; k < FN_ARGS; k++) fprintf(out, ", i32 %%a%d", fn_arg_regs[k]);
    fprintf(out, ") {\n");
    fprintf(out, "entry:\n");

    /* Register allocas */
    for (int i = 0; i < 32; i++) {
        fprintf(out, "  %%r%d = alloca i32, align 4\n", i);
    }

    /* Initialize r0 = 0, load r1-r31 from @regs */
    fprintf(out, "  store i32 0, ptr %%r0\n");
    for (int i = 1; i < 32; i++) {
        int gep = T();
        fprintf(out, "  %%t%d = getelementptr [32 x i32], ptr @regs, i64 0, i64 %d\n", gep, i);
        int val = T();
        fprintf(out, "  %%t%d = load i32, ptr %%t%d\n", val, gep);
        fprintf(out, "  store i32 %%t%d, ptr %%r%d\n", val, i);
    }
    if (abi_calls)   /* the arguments are the parameters */
        for (int k = 0; k < FN_ARGS; k++)
            fprintf(out, "  store i32 %%a%d, ptr %%r%d\n", fn_arg_regs[k], fn_arg_regs[k]);

    /* Jump to function entry */
    fprintf(out, "  br label %%pc_0x%x\n\n", fstart);

    /* Emit basic blocks for this function's range */
    int istart = pc_to_idx(fstart);
    int iend = pc_to_idx(fend);
    bool in_block = false;

    for (int i = istart; i < iend; i++) {
        uint32_t pc = code_base + i * 4;
        uint32_t inst = code[i];

        if (block_starts[i]) {
            if (in_block) {
                fprintf(out, "  br label %%pc_0x%x\n", pc);
            }
            fprintf(out, "\npc_0x%x:\n", pc);
            in_block = true;
            vf_clear();
            in_entry_block = pc == fstart && !jump_target[i];
            if (pc == fstart) memset(written, 0, sizeof written);
        }

        if (!in_block) {
            fprintf(out, "\npc_0x%x:\n", pc);
            in_block = true;
            vf_clear();
        }

        fprintf(out, "  ; [0x%04x] %08x\n", pc, inst);

        bool is_term = emit_instruction(pc, inst);
        if (is_term) {
            in_block = false;
        }
    }

    /* A last block without a terminator runs on into the next function
     * (a label in hand-written assembly the symbols made one); past the
     * code, it traps */
    if (in_block && pc_in_code(fend)) {
        emit_flush_regs();
        emit_ret_value(emit_call_func(fend));
    } else if (in_block) {
        fprintf(out, "  call void @llvm.trap()\n");
        fprintf(out, "  unreachable\n");
    }

    /* Trap block */
    fprintf(out, "\ntrap:\n");
    fprintf(out, "  call void @llvm.trap()\n");
    fprintf(out, "  unreachable\n");

    fprintf(out, "}\n\n");
}

/* Emit dispatch function for indirect calls */
static void emit_dispatch_func(void) {
    fprintf(out, "define { i32, i32 } @s32_dispatch(ptr %%mem, i32 %%target) {\n");
    fprintf(out, "entry:\n");
    fprintf(out, "  switch i32 %%target, label %%trap [\n");
    for (int i = 0; i < num_funcs; i++) {
        fprintf(out, "    i32 %u, label %%call_%d\n", func_entries[i], i);
    }
    fprintf(out, "  ]\n\n");

    for (int i = 0; i < num_funcs; i++) {
        /* the arguments from @regs; the results only returned, so that the
         * call is a tail call on the host */
        fprintf(out, "call_%d:\n", i);
        int a[FN_ARGS];
        for (int k = 0; k < FN_ARGS; k++) {
            a[k] = T();
            fprintf(out, "  %%t%d = load i32, ptr getelementptr ([32 x i32], ptr @regs, i64 0, i64 %d)\n",
                    a[k], fn_arg_regs[k]);
        }
        int v = T();
        fprintf(out, "  %%t%d = tail call { i32, i32 } @func_0x%x(ptr %%mem", v, func_entries[i]);
        for (int k = 0; k < FN_ARGS; k++) fprintf(out, ", i32 %%t%d", a[k]);
        fprintf(out, ")\n");
        fprintf(out, "  ret { i32, i32 } %%t%d\n\n", v);
    }

    fprintf(out, "trap:\n");
    fprintf(out, "  call void @s32_dispatch_fail(i32 %%target)\n");
    fprintf(out, "  call void @llvm.trap()\n");
    fprintf(out, "  unreachable\n");
    fprintf(out, "}\n\n");
}

/* Emit entry wrapper that initializes @regs and calls the entry function */
static void emit_entry_wrapper(void) {
    fprintf(out, "define void @s32_entry(ptr %%mem) {\n");
    fprintf(out, "entry:\n");

    /* Initialize all regs to 0 */
    for (int i = 0; i < 32; i++) {
        int gep = T();
        fprintf(out, "  %%t%d = getelementptr [32 x i32], ptr @regs, i64 0, i64 %d\n", gep, i);
        fprintf(out, "  store i32 0, ptr %%t%d\n", gep);
    }

    /* Set r29 (SP) = stack_base */
    int sp_gep = T();
    fprintf(out, "  %%t%d = getelementptr [32 x i32], ptr @regs, i64 0, i64 29\n", sp_gep);
    fprintf(out, "  store i32 %u, ptr %%t%d\n", stack_base, sp_gep);

    /* Call entry function: sp is its only argument that is not 0 */
    fprintf(out, "  call { i32, i32 } @func_0x%x(ptr %%mem", entry_point);
    for (int k = 0; k < FN_ARGS; k++)
        fprintf(out, ", i32 %u", fn_arg_regs[k] == 29 ? stack_base : 0);
    fprintf(out, ")\n");
    fprintf(out, "  ret void\n");
    fprintf(out, "}\n");
}

/* ========================================================================
 * Main
 * ======================================================================== */

static void usage(const char *prog) {
    fprintf(stderr, "Usage: %s input.s32x [-o output.ll] [-safe] [-triple T]\n", prog);
    fprintf(stderr, "  Lifts a SLOW-32 binary to LLVM IR\n");
    fprintf(stderr, "  -safe: Enable runtime bounds checking\n");
    fprintf(stderr, "  -triple T: the IR's target triple (default: none, the host's)\n");
    fprintf(stderr, "  -no-raise: lift selects as the mask arithmetic they are written as\n");
    fprintf(stderr, "  -abi: trust the calling convention; calls pass r3-r10, sp and r1-r2 only\n");
    exit(1);
}

int main(int argc, char **argv) {
    const char *input = NULL;
    const char *output = NULL;

    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "-o") == 0 && i + 1 < argc) {
            output = argv[++i];
        } else if (strcmp(argv[i], "-safe") == 0) {
            safe_mode = true;
        } else if (strcmp(argv[i], "-abi") == 0) {
            abi_calls = true;
        } else if (strcmp(argv[i], "-no-raise") == 0) {
            raise_selects = false;
        } else if (strcmp(argv[i], "-triple") == 0 && i + 1 < argc) {
            target_triple = argv[++i];
        } else if (argv[i][0] == '-') {
            usage(argv[0]);
        } else {
            input = argv[i];
        }
    }

    if (!input) usage(argv[0]);

    /* Load the binary */
    load_s32x(input);

    /* Analyze control flow and detect functions */
    find_block_starts_and_functions();

    /* Open output */
    if (output) {
        out = fopen(output, "w");
        if (!out) { perror(output); exit(1); }
    } else {
        out = stdout;
    }

    /* Emit IR */
    temp_ctr = 0;
    emit_header();
    emit_data_constants();

    temp_ctr = 0;
    emit_init_memory();

    /* Forward declarations (will be replaced by actual definitions) */
    /* We don't need forward declares since we'll emit all definitions */

    /* Emit all functions */
    for (int i = 0; i < num_funcs; i++) {
        emit_function(i);
    }

    /* Emit dispatch function for indirect calls */
    temp_ctr = 0;
    emit_dispatch_func();

    /* Emit entry wrapper */
    temp_ctr = 0;
    emit_entry_wrapper();

    if (output) fclose(out);

    fprintf(stderr, "Lifted %d instructions into %d functions\n", num_inst, num_funcs);
    return 0;
}
