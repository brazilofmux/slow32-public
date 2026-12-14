// SLOW32 Disassembler
// Disassembles SLOW32 executables (.s32x) and object files (.s32o)

#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
#include <stdbool.h>
#include "../../common/s32_formats.h"

// SLOW32 instruction formats
typedef enum {
    FMT_R, FMT_I, FMT_S, FMT_B, FMT_U, FMT_J, FMT_UNKNOWN
} inst_format_t;

// Instruction info
typedef struct {
    const char *mnemonic;
    uint32_t opcode;
    inst_format_t format;
} instruction_info_t;

// SLOW32 instruction table
static instruction_info_t instructions[] = {
    {"add",   0x00, FMT_R},
    {"sub",   0x01, FMT_R},
    {"xor",   0x02, FMT_R},
    {"or",    0x03, FMT_R},
    {"and",   0x04, FMT_R},
    {"sll",   0x05, FMT_R},
    {"srl",   0x06, FMT_R},
    {"sra",   0x07, FMT_R},
    {"slt",   0x08, FMT_R},
    {"sltu",  0x09, FMT_R},
    {"mul",   0x0A, FMT_R},
    {"mulh",  0x0B, FMT_R},
    {"div",   0x0C, FMT_R},
    {"rem",   0x0D, FMT_R},
    {"seq",   0x0E, FMT_R},
    {"sne",   0x0F, FMT_R},

    {"addi",  0x10, FMT_I},
    {"ori",   0x11, FMT_I},
    {"andi",  0x12, FMT_I},
    {"slli",  0x13, FMT_I},
    {"srli",  0x14, FMT_I},
    {"srai",  0x15, FMT_I},
    {"slti",  0x16, FMT_I},
    {"sltiu", 0x17, FMT_I},
    {"sgt",   0x18, FMT_R},
    {"sgtu",  0x19, FMT_R},
    {"sle",   0x1A, FMT_R},
    {"sleu",  0x1B, FMT_R},
    {"sge",   0x1C, FMT_R},
    {"sgeu",  0x1D, FMT_R},
    {"xori",  0x1E, FMT_I},
    {"mulhu", 0x1F, FMT_R},

    {"lui",   0x20, FMT_U},

    {"ldb",   0x30, FMT_I},
    {"ldh",   0x31, FMT_I},
    {"ldw",   0x32, FMT_I},
    {"ldbu",  0x33, FMT_I},
    {"ldhu",  0x34, FMT_I},

    {"stb",   0x38, FMT_S},
    {"sth",   0x39, FMT_S},
    {"stw",   0x3A, FMT_S},

    {"assert_eq", 0x3F, FMT_R},

    {"jal",   0x40, FMT_J},
    {"jalr",  0x41, FMT_I},

    {"beq",   0x48, FMT_B},
    {"bne",   0x49, FMT_B},
    {"blt",   0x4A, FMT_B},
    {"bge",   0x4B, FMT_B},
    {"bltu",  0x4C, FMT_B},
    {"bgeu",  0x4D, FMT_B},

    {"nop",   0x50, FMT_R},
    {"yield", 0x51, FMT_R},
    {"debug", 0x52, FMT_I},

    // f32 instructions
    {"fadd.s",    0x53, FMT_R},
    {"fsub.s",    0x54, FMT_R},
    {"fmul.s",    0x55, FMT_R},
    {"fdiv.s",    0x56, FMT_R},
    {"fsqrt.s",   0x57, FMT_R},
    {"feq.s",     0x58, FMT_R},
    {"flt.s",     0x59, FMT_R},
    {"fle.s",     0x5A, FMT_R},
    {"fcvt.w.s",  0x5B, FMT_R},
    {"fcvt.wu.s", 0x5C, FMT_R},
    {"fcvt.s.w",  0x5D, FMT_R},
    {"fcvt.s.wu", 0x5E, FMT_R},
    {"fneg.s",    0x5F, FMT_R},
    {"fabs.s",    0x60, FMT_R},

    // f64 instructions
    {"fadd.d",    0x61, FMT_R},
    {"fsub.d",    0x62, FMT_R},
    {"fmul.d",    0x63, FMT_R},
    {"fdiv.d",    0x64, FMT_R},
    {"fsqrt.d",   0x65, FMT_R},
    {"feq.d",     0x66, FMT_R},
    {"flt.d",     0x67, FMT_R},
    {"fle.d",     0x68, FMT_R},
    {"fcvt.w.d",  0x69, FMT_R},
    {"fcvt.wu.d", 0x6A, FMT_R},
    {"fcvt.d.w",  0x6B, FMT_R},
    {"fcvt.d.wu", 0x6C, FMT_R},
    {"fcvt.d.s",  0x6D, FMT_R},
    {"fcvt.s.d",  0x6E, FMT_R},
    {"fneg.d",    0x6F, FMT_R},
    {"fabs.d",    0x70, FMT_R},

    // float <-> int64 conversions
    {"fcvt.l.s",  0x71, FMT_R},
    {"fcvt.lu.s", 0x72, FMT_R},
    {"fcvt.s.l",  0x73, FMT_R},
    {"fcvt.s.lu", 0x74, FMT_R},
    {"fcvt.l.d",  0x75, FMT_R},
    {"fcvt.lu.d", 0x76, FMT_R},
    {"fcvt.d.l",  0x77, FMT_R},
    {"fcvt.d.lu", 0x78, FMT_R},

    {"halt",  0x7F, FMT_R},

    {NULL, 0, FMT_UNKNOWN}
};

// ============================================================================
// Symbol table for label resolution
// ============================================================================

typedef struct {
    uint32_t addr;
    const char *name;
} sym_entry_t;

static sym_entry_t *sym_table = NULL;
static int num_syms = 0;

/* The linker's own names (__code_start, __eh_frame_hdr_end, ...) come
   after the program's at the same address, so that address 0 of a
   program is _start, not whichever name the search met first. */
static int sym_rank(const char *name) {
    return name[0] == '_' && name[1] == '_';
}

static int sym_cmp(const void *a, const void *b) {
    const sym_entry_t *x = a, *y = b;
    if (x->addr != y->addr)
        return (x->addr > y->addr) - (x->addr < y->addr);
    return sym_rank(x->name) - sym_rank(y->name);
}

static const char *lookup_symbol(uint32_t addr) {
    if (!sym_table || num_syms == 0) return NULL;
    // Binary search for the first entry at addr
    int lo = 0, hi = num_syms;
    while (lo < hi) {
        int mid = (lo + hi) / 2;
        if (sym_table[mid].addr < addr) lo = mid + 1;
        else hi = mid;
    }
    if (lo < num_syms && sym_table[lo].addr == addr) return sym_table[lo].name;
    return NULL;
}

// ============================================================================
// Instruction field extraction
// ============================================================================

static inline uint32_t extract_opcode(uint32_t inst) {
    return inst & 0x7F;
}

static inline int extract_rd(uint32_t inst) {
    return (inst >> 7) & 0x1F;
}

static inline int extract_rs1(uint32_t inst) {
    return (inst >> 15) & 0x1F;
}

static inline int extract_rs2(uint32_t inst) {
    return (inst >> 20) & 0x1F;
}

static inline int extract_imm_i(uint32_t inst) {
    int32_t imm = (int32_t)inst >> 20;
    return imm;
}

static inline int extract_imm_s(uint32_t inst) {
    int32_t imm = ((inst >> 7) & 0x1F) | (((int32_t)inst >> 25) << 5);
    return imm;
}

static inline int extract_imm_b(uint32_t inst) {
    int32_t imm = (((inst >> 8) & 0xF) << 1) | (((inst >> 25) & 0x3F) << 5) |
                  (((inst >> 7) & 0x1) << 11) | (((int32_t)inst >> 31) << 12);
    return imm;
}

static inline int extract_imm_u(uint32_t inst) {
    return inst & 0xFFFFF000;
}

static inline int extract_imm_j(uint32_t inst) {
    uint32_t imm20 = (inst >> 31) & 0x1;
    uint32_t imm10_1 = (inst >> 21) & 0x3FF;
    uint32_t imm11 = (inst >> 20) & 0x1;
    uint32_t imm19_12 = (inst >> 12) & 0xFF;
    int32_t imm = (imm20 << 20) | (imm19_12 << 12) | (imm11 << 11) | (imm10_1 << 1);
    if (imm & 0x100000) imm |= 0xFFE00000;
    return imm;
}

static instruction_info_t* find_instruction(uint32_t opcode) {
    for (int i = 0; instructions[i].mnemonic; i++) {
        if (instructions[i].opcode == opcode) {
            return &instructions[i];
        }
    }
    return NULL;
}

static const char* get_reg_name(int reg) {
    static char bufs[4][16];
    static int buf_idx = 0;

    if (reg == 0) return "zero";
    if (reg == 29) return "sp";
    if (reg == 30) return "fp";
    if (reg == 31) return "lr";

    char *buf = bufs[buf_idx];
    buf_idx = (buf_idx + 1) % 4;
    snprintf(buf, sizeof(bufs[0]), "r%d", reg);
    return buf;
}

// ============================================================================
// Disassembly
// ============================================================================

static void disassemble_instruction(uint32_t addr, uint32_t inst) {
    uint32_t opcode = extract_opcode(inst);
    instruction_info_t *info = find_instruction(opcode);

    // Print label if this address has a symbol
    const char *label = lookup_symbol(addr);
    if (label) {
        printf("\n%s:\n", label);
    }

    printf("  0x%08x: %08x  ", addr, inst);

    if (!info) {
        printf("unknown opcode 0x%02x\n", opcode);
        return;
    }

    printf("%-10s", info->mnemonic);

    // Special cases
    if (opcode == 0x7F || opcode == 0x50 || opcode == 0x51) {  // HALT, NOP, YIELD: no operands
        printf("\n");
        return;
    }

    if (opcode == 0x3F) {  // ASSERT_EQ rs1, rs2
        printf("%s, %s\n", get_reg_name(extract_rs1(inst)), get_reg_name(extract_rs2(inst)));
        return;
    }

    if (opcode == 0x52) {  // DEBUG
        int rs1 = extract_rs1(inst);
        printf("%s\n", get_reg_name(rs1));
        return;
    }

    switch (info->format) {
        case FMT_R: {
            int rd = extract_rd(inst);
            int rs1 = extract_rs1(inst);
            int rs2 = extract_rs2(inst);
            printf("%s, %s, %s", get_reg_name(rd), get_reg_name(rs1), get_reg_name(rs2));
            break;
        }

        case FMT_I: {
            int rd = extract_rd(inst);
            int rs1 = extract_rs1(inst);
            int imm = extract_imm_i(inst);

            if (opcode == 0x41) {  // jalr
                printf("%s, %s, %d", get_reg_name(rd), get_reg_name(rs1), imm);
            } else if (opcode >= 0x30 && opcode <= 0x34) {  // loads
                printf("%s, %s%+d", get_reg_name(rd), get_reg_name(rs1), imm);
            } else if (opcode == 0x11 || opcode == 0x12 || opcode == 0x1E ||
                       opcode == 0x17) {
                /* ori, andi, xori, sltiu zero-extend: 0xFFF is 4095, not
                   -1, and printed signed it would not assemble back */
                printf("%s, %s, %u", get_reg_name(rd), get_reg_name(rs1),
                       (inst >> 20) & 0xFFF);
            } else {
                printf("%s, %s, %d", get_reg_name(rd), get_reg_name(rs1), imm);
            }
            break;
        }

        case FMT_S: {
            int rs1 = extract_rs1(inst);
            int rs2 = extract_rs2(inst);
            int imm = extract_imm_s(inst);
            printf("%s%+d, %s", get_reg_name(rs1), imm, get_reg_name(rs2));
            break;
        }

        case FMT_B: {
            int rs1 = extract_rs1(inst);
            int rs2 = extract_rs2(inst);
            int imm = extract_imm_b(inst);
            uint32_t target = addr + 4 + imm;
            const char *target_sym = lookup_symbol(target);
            if (target_sym) {
                printf("%s, %s, %s", get_reg_name(rs1), get_reg_name(rs2), target_sym);
            } else {
                printf("%s, %s, 0x%x", get_reg_name(rs1), get_reg_name(rs2), target);
            }
            break;
        }

        case FMT_U: {
            int rd = extract_rd(inst);
            int imm = extract_imm_u(inst);
            printf("%s, 0x%x", get_reg_name(rd), (uint32_t)imm >> 12);
            break;
        }

        case FMT_J: {
            int rd = extract_rd(inst);
            int imm = extract_imm_j(inst);
            uint32_t target = addr + imm;
            const char *target_sym = lookup_symbol(target);
            if (rd == 0) {
                if (target_sym) {
                    printf("%s", target_sym);
                } else {
                    printf("0x%x", target);
                }
            } else {
                if (target_sym) {
                    printf("%s, %s", get_reg_name(rd), target_sym);
                } else {
                    printf("%s, 0x%x", get_reg_name(rd), target);
                }
            }
            break;
        }

        default:
            break;
    }

    printf("\n");
}

// ============================================================================
// Symbol loading
// ============================================================================

// Load symbols from SYMTAB/STRTAB sections in a .s32x file
static void load_symbols_s32x(FILE *f, s32x_header_t *header) {
    // Find SYMTAB and sym_strtab sections
    uint32_t symtab_offset = 0, symtab_size = 0;
    uint32_t sym_strtab_offset = 0, sym_strtab_size = 0;

    fseek(f, header->sec_offset, SEEK_SET);
    for (uint32_t i = 0; i < header->nsections; i++) {
        s32x_section_t sect;
        if (fread(&sect, sizeof(sect), 1, f) != 1) break;
        if (sect.type == S32_SEC_SYMTAB) {
            symtab_offset = sect.offset;
            symtab_size = sect.size;
        } else if (sect.type == S32_SEC_STRTAB) {
            sym_strtab_offset = sect.offset;
            sym_strtab_size = sect.size;
        }
    }

    if (!symtab_offset || !sym_strtab_size) return;

    // Read sym_strtab (+1 forced NUL so strdup() cannot over-read)
    char *sym_strings = malloc((size_t)sym_strtab_size + 1);
    if (!sym_strings) return;
    fseek(f, sym_strtab_offset, SEEK_SET);
    if (fread(sym_strings, 1, sym_strtab_size, f) != sym_strtab_size) {
        free(sym_strings);
        return;
    }
    sym_strings[sym_strtab_size] = '\0';

    // Read symbol entries
    int nsyms = symtab_size / sizeof(s32o_symbol_t);
    s32o_symbol_t *syms = malloc(symtab_size);
    if (!syms) { free(sym_strings); return; }
    fseek(f, symtab_offset, SEEK_SET);
    if (fread(syms, sizeof(s32o_symbol_t), nsyms, f) != (size_t)nsyms) {
        free(syms);
        free(sym_strings);
        return;
    }

    // Build lookup table
    sym_table = malloc(nsyms * sizeof(sym_entry_t));
    if (!sym_table) { free(syms); free(sym_strings); return; }

    num_syms = 0;
    for (int i = 0; i < nsyms; i++) {
        if (syms[i].name_offset < sym_strtab_size) {
            sym_table[num_syms].addr = syms[i].value;
            sym_table[num_syms].name = strdup(&sym_strings[syms[i].name_offset]);
            num_syms++;
        }
    }

    qsort(sym_table, num_syms, sizeof(sym_entry_t), sym_cmp);
    free(syms);
    free(sym_strings);
}

// Load symbols from .s32o object file (only code section symbols)
static void load_symbols_s32o(FILE *f, s32o_header_t *header) {
    if (header->nsymbols == 0) return;

    // Read section table to determine which sections are code
    s32o_section_t *sects = malloc(header->nsections * sizeof(s32o_section_t));
    if (!sects) return;
    fseek(f, header->sec_offset, SEEK_SET);
    if (fread(sects, sizeof(s32o_section_t), header->nsections, f) != header->nsections) {
        free(sects);
        return;
    }

    // Read string table (+1 forced NUL so strdup() cannot over-read)
    char *strings = malloc((size_t)header->str_size + 1);
    if (!strings) { free(sects); return; }
    fseek(f, header->str_offset, SEEK_SET);
    if (fread(strings, 1, header->str_size, f) != header->str_size) {
        free(strings);
        free(sects);
        return;
    }
    strings[header->str_size] = '\0';

    // Read symbols
    s32o_symbol_t *syms = malloc(header->nsymbols * sizeof(s32o_symbol_t));
    if (!syms) { free(strings); free(sects); return; }
    fseek(f, header->sym_offset, SEEK_SET);
    if (fread(syms, sizeof(s32o_symbol_t), header->nsymbols, f) != header->nsymbols) {
        free(syms);
        free(strings);
        free(sects);
        return;
    }

    sym_table = malloc(header->nsymbols * sizeof(sym_entry_t));
    if (!sym_table) { free(syms); free(strings); free(sects); return; }

    num_syms = 0;
    for (uint32_t i = 0; i < header->nsymbols; i++) {
        // Only include symbols from code sections (section index is 1-based)
        uint16_t sec = syms[i].section;
        if (sec == 0 || sec > header->nsections) continue;
        if (sects[sec - 1].type != S32_SEC_CODE) continue;
        if (syms[i].name_offset >= header->str_size) continue;

        sym_table[num_syms].addr = syms[i].value;
        sym_table[num_syms].name = strdup(&strings[syms[i].name_offset]);
        num_syms++;
    }

    qsort(sym_table, num_syms, sizeof(sym_entry_t), sym_cmp);
    free(syms);
    free(strings);
    free(sects);
}

static void free_symbols(void) {
    for (int i = 0; i < num_syms; i++) {
        free((void *)sym_table[i].name);
    }
    free(sym_table);
    sym_table = NULL;
    num_syms = 0;
}

// ============================================================================
// Disassemble a code section
// ============================================================================

/* An object's relocations, one line each after the word they apply to:
 * its instruction shows only the placeholder the linker will fill. */
typedef struct { uint32_t offset; char text[96]; } reloc_note_t;

static const char *reloc_type_name(uint32_t type) {
    switch (type) {
        case S32O_REL_32:     return "32";
        case S32O_REL_HI20:   return "HI20";
        case S32O_REL_LO12:   return "LO12";
        case S32O_REL_BRANCH: return "BRANCH";
        case S32O_REL_JAL:    return "JAL";
        case S32O_REL_CALL:   return "CALL";
        default:              return "?";
    }
}

static void disassemble_section(FILE *f, const char *name, uint32_t vaddr,
                                uint32_t file_offset, uint32_t size,
                                uint32_t start_addr, uint32_t end_addr,
                                bool have_range,
                                const reloc_note_t *notes, uint32_t nnotes) {
    printf("Section: %s at 0x%08x (%d bytes)\n", name, vaddr, size);
    printf("----------------------------------------\n");

    if (size == 0 || (size % 4) != 0) {
        fprintf(stderr, "Error: Invalid section size %u for '%s'\n", size, name);
        return;
    }

    if (size > (16u * 1024u * 1024u)) {
        fprintf(stderr, "Error: Section '%s' too large (%u bytes)\n", name, size);
        return;
    }

    fseek(f, file_offset, SEEK_SET);
    uint32_t *code = malloc(size);
    if (!code) return;
    if (fread(code, 1, size, f) != size) {
        fprintf(stderr, "Error: Failed to read section '%s'\n", name);
        free(code);
        return;
    }

    uint32_t start = 0;
    uint32_t end = size / 4;

    if (have_range) {
        if (start_addr >= vaddr) start = (start_addr - vaddr) / 4;
        if (end_addr >= vaddr) {
            uint32_t new_end = (end_addr - vaddr) / 4 + 1;
            if (new_end < end) end = new_end;
        }
    }

    for (uint32_t j = start; j < end && j < size / 4; j++) {
        disassemble_instruction(vaddr + j * 4, code[j]);
        for (uint32_t k = 0; k < nnotes; k++)
            if (notes[k].offset == j * 4)
                printf("                        %s\n", notes[k].text);
    }

    free(code);
    printf("\n");
}

static uint32_t read_reloc_notes(FILE *f, const s32o_header_t *h,
                                 const s32o_section_t *sec, const char *strtab,
                                 reloc_note_t **out) {
    *out = NULL;
    if (sec->nrelocs == 0 || sec->nrelocs > (1u << 24)) return 0;
    s32o_reloc_t *rel = malloc(sec->nrelocs * sizeof *rel);
    s32o_symbol_t *sym = h->nsymbols ? malloc(h->nsymbols * sizeof *sym) : NULL;
    reloc_note_t *notes = malloc(sec->nrelocs * sizeof *notes);
    uint32_t n = 0;
    if (rel && notes && (sym || !h->nsymbols)
        && fseek(f, sec->reloc_offset, SEEK_SET) == 0
        && fread(rel, sizeof *rel, sec->nrelocs, f) == sec->nrelocs
        && (!h->nsymbols || (fseek(f, h->sym_offset, SEEK_SET) == 0
            && fread(sym, sizeof *sym, h->nsymbols, f) == h->nsymbols))) {
        for (; n < sec->nrelocs; n++) {
            const char *nm = "<invalid>";
            if (rel[n].symbol < h->nsymbols && sym[rel[n].symbol].name_offset < h->str_size)
                nm = strtab + sym[rel[n].symbol].name_offset;
            notes[n].offset = rel[n].offset;
            if (rel[n].addend)
                snprintf(notes[n].text, sizeof notes[n].text, "%s %s%+d",
                         reloc_type_name(rel[n].type), nm, rel[n].addend);
            else
                snprintf(notes[n].text, sizeof notes[n].text, "%s %s",
                         reloc_type_name(rel[n].type), nm);
        }
    }
    free(rel); free(sym);
    if (n == 0) { free(notes); notes = NULL; }
    *out = notes;
    return n;
}

// ============================================================================
// Main: auto-detect .s32x vs .s32o
// ============================================================================

int main(int argc, char *argv[]) {
    /* Endianness check: SLOW-32 is Little-Endian and this tool 
     * relies on host endianness for binary format performance. */
    {
        uint32_t test = 1;
        if (*(uint8_t *)&test != 1) {
            fprintf(stderr, "Error: This tool only supports Little-Endian host platforms.\n");
            return 1;
        }
    }

    if (argc < 2) {
        fprintf(stderr, "Usage: %s <file.s32x|file.s32o> [start_addr] [end_addr]\n", argv[0]);
        return 1;
    }

    FILE *f = fopen(argv[1], "rb");
    if (!f) {
        perror("Cannot open file");
        return 1;
    }

    // Read magic to detect file type
    uint32_t magic;
    if (fread(&magic, sizeof(magic), 1, f) != 1) {
        fprintf(stderr, "Cannot read file header\n");
        fclose(f);
        return 1;
    }
    fseek(f, 0, SEEK_SET);

    // Parse optional address range
    bool have_range = (argc > 2);
    uint32_t start_addr = 0, end_addr = 0xFFFFFFFF;
    if (argc > 2) start_addr = strtoul(argv[2], NULL, 0);
    if (argc > 3) end_addr = strtoul(argv[3], NULL, 0);

    if (magic == S32X_MAGIC) {
        // ---- .s32x executable ----
        s32x_header_t header;
        if (fread(&header, sizeof(header), 1, f) != 1) {
            fprintf(stderr, "Cannot read S32X header\n");
            fclose(f);
            return 1;
        }

        printf("S32X Executable Disassembly\n");
        printf("Entry point: 0x%08x\n", header.entry);
        printf("Stack base:  0x%08x\n", header.stack_base);
        printf("\n");

        // Read section string table (+1 forced NUL, checked read)
        char *strtab = malloc((size_t)header.str_size + 1);
        if (!strtab) { fclose(f); return 1; }
        fseek(f, header.str_offset, SEEK_SET);
        if (fread(strtab, 1, header.str_size, f) != header.str_size) {
            fprintf(stderr, "Cannot read string table\n");
            free(strtab); fclose(f); return 1;
        }
        strtab[header.str_size] = '\0';

        // Load symbols from SYMTAB section
        load_symbols_s32x(f, &header);
        if (num_syms > 0) {
            printf("Loaded %d symbols\n\n", num_syms);
        }

        // Disassemble code sections
        fseek(f, header.sec_offset, SEEK_SET);
        for (uint32_t i = 0; i < header.nsections; i++) {
            s32x_section_t sect;
            if (fread(&sect, sizeof(sect), 1, f) != 1) break;

            if (sect.type == S32_SEC_CODE) {
                long pos = ftell(f);
                const char *name = (sect.name_offset < header.str_size) ? &strtab[sect.name_offset] : "<invalid>";
                disassemble_section(f, name, sect.vaddr, sect.offset, sect.size,
                                    start_addr, end_addr, have_range, NULL, 0);
                fseek(f, pos, SEEK_SET);
            }
        }

        free(strtab);

    } else if (magic == S32O_MAGIC) {
        // ---- .s32o object file ----
        s32o_header_t header;
        if (fread(&header, sizeof(header), 1, f) != 1) {
            fprintf(stderr, "Cannot read S32O header\n");
            fclose(f);
            return 1;
        }

        printf("S32O Object File Disassembly\n");
        printf("Sections: %d, Symbols: %d\n", header.nsections, header.nsymbols);
        printf("\n");

        // Read string table (+1 forced NUL, checked read)
        char *strtab = malloc((size_t)header.str_size + 1);
        if (!strtab) { fclose(f); return 1; }
        fseek(f, header.str_offset, SEEK_SET);
        if (fread(strtab, 1, header.str_size, f) != header.str_size) {
            fprintf(stderr, "Cannot read string table\n");
            free(strtab); fclose(f); return 1;
        }
        strtab[header.str_size] = '\0';

        // Load symbols
        load_symbols_s32o(f, &header);
        if (num_syms > 0) {
            printf("Loaded %d symbols\n\n", num_syms);
        }

        // Read and disassemble code sections
        s32o_section_t *sects = malloc(header.nsections * sizeof(s32o_section_t));
        if (!sects) { free(strtab); fclose(f); return 1; }
        fseek(f, header.sec_offset, SEEK_SET);
        if (fread(sects, sizeof(s32o_section_t), header.nsections, f) != header.nsections) {
            fprintf(stderr, "Cannot read section table\n");
            free(sects); free(strtab); fclose(f); return 1;
        }

        for (uint32_t i = 0; i < header.nsections; i++) {
            if (sects[i].type == S32_SEC_CODE && sects[i].size > 0) {
                const char *name = (sects[i].name_offset < header.str_size) ? &strtab[sects[i].name_offset] : "<invalid>";
                reloc_note_t *notes = NULL;
                uint32_t nnotes = read_reloc_notes(f, &header, &sects[i], strtab, &notes);
                disassemble_section(f, name, 0, sects[i].offset, sects[i].size,
                                    start_addr, end_addr, have_range, notes, nnotes);
                free(notes);
            }
        }

        free(sects);
        free(strtab);

    } else {
        fprintf(stderr, "Not a valid S32X or S32O file (magic: 0x%08x)\n", magic);
        fclose(f);
        return 1;
    }

    free_symbols();
    fclose(f);
    return 0;
}
