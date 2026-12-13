#include <stdio.h>
#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <ctype.h>
#include <stdbool.h>
#include <getopt.h>
#include <limits.h>
#include "../../common/s32_formats.h"
#include "../../common/s32_hashtable.h"

#define MAX_TOKEN_LEN 16384
/* Tokens are copied into one pool the size of a line (plus a terminator
 * each), so a token is bounded by the line and not by a slot: clang emits a
 * string constant of any size as one .asciz, and a 16 KB slot cut a 62 KB
 * word list off (GitHub issue 124). */
#define INITIAL_INSTRUCTION_CAPACITY 65536
#define MAX_DATA_SIZE (1024 * 1024)  // 1MB max data section

// Symbol names are interned: each distinct name is stored once, on the
// heap, and every label, reference, relocation and fixup points at that
// copy.  A name has no length limit beyond the input line's (C++ mangled
// names run to thousands of bytes; the fixed 256-byte fields this
// replaces could not hold libc++'s).  The copies live until exit.
static const char **intern_slots;
static size_t intern_cap, intern_count;

static size_t intern_hash(const char *str) {
    size_t h = 2166136261u;
    for (const unsigned char *q = (const unsigned char *)str; *q; q++)
        h = (h ^ *q) * 16777619u;
    return h;
}

static const char *sym_intern(const char *str) {
    if (intern_count * 2 >= intern_cap) {
        size_t ncap = intern_cap ? intern_cap * 2 : 4096;
        const char **ns = calloc(ncap, sizeof(*ns));
        if (!ns) { fprintf(stderr, "Error: out of memory\n"); exit(1); }
        for (size_t i = 0; i < intern_cap; i++) {
            if (!intern_slots[i]) continue;
            size_t j = intern_hash(intern_slots[i]) & (ncap - 1);
            while (ns[j]) j = (j + 1) & (ncap - 1);
            ns[j] = intern_slots[i];
        }
        free(intern_slots);
        intern_slots = ns;
        intern_cap = ncap;
    }
    size_t j = intern_hash(str) & (intern_cap - 1);
    while (intern_slots[j]) {
        if (strcmp(intern_slots[j], str) == 0) return intern_slots[j];
        j = (j + 1) & (intern_cap - 1);
    }
    size_t len = strlen(str);
    char *copy = malloc(len + 1);
    if (!copy) { fprintf(stderr, "Error: out of memory\n"); exit(1); }
    memcpy(copy, str, len + 1);
    intern_slots[j] = copy;
    intern_count++;
    return copy;
}

static bool check_register(int reg, const char *context) {
    if (reg < 0 || reg > 31) {
        fprintf(stderr, "Error: invalid register %d in %s\n", reg, context);
        return false;
    }
    return true;
}

// SLOW-32 assembler now only outputs object files (.s32o)
// Binary executables are created by the linker (.s32x)

typedef enum {
    SECTION_CODE,
    SECTION_DATA,
    SECTION_BSS,
    SECTION_RODATA,
    SECTION_INIT_ARRAY,
    SECTION_EH_FRAME,
    SECTION_EXCEPT_TABLE,
    SECTION_COUNT  // must be last
} section_t;

typedef struct {
    const char *name;
    uint32_t address;
    section_t section;
    bool is_global;
    bool is_defined;
    bool force_local;   // .local: never export, even via .comm
    uint32_t common_size, common_align;  // .comm, and not defined here
    bool is_absolute;   // .equ/.set constant: not an address, never shifted
    bool is_weak;       // .weak: global, and another definition may win
    bool is_hidden;     // .hidden: S32O_SYM_HIDDEN on its symbol
} label_t;

typedef struct {
    uint32_t offset;      // Offset in section
    const char *symbol;  // Symbol name
    uint32_t type;        // Relocation type
    int32_t addend;       // Addend
    section_t section;    // Which section this relocation is in
} relocation_t;

typedef enum {
    TOK_END, TOK_NUMBER, TOK_IDENTIFIER, TOK_PLUS, TOK_MINUS, TOK_MUL, TOK_DIV,
    TOK_LPAREN, TOK_RPAREN, TOK_COMMA, TOK_PERCENT, TOK_STRING, TOK_BRACKET_L, TOK_BRACKET_R,
    TOK_ERROR       /* a character no operand has: refused, not taken as the line's end */
} token_type_t;

typedef struct {
    token_type_t type;
    int32_t val;
    char sval[MAX_TOKEN_LEN];
} token_t;

typedef struct {
    const char *p;
    token_t curr;
} scanner_t;

typedef struct {
    int32_t val;
    const char *symbol;
    bool has_symbol;
    const char *minus_symbol;   // For label1 - label2 expressions
    bool has_minus_symbol;
    bool is_hi;
    bool is_lo;
    bool is_pcrel_hi;
    bool is_pcrel_lo;
} expr_result_t;

/* An operand's name or string past MAX_TOKEN_LEN is refused: it used to be
 * cut short without a word, and a shortened name is a different symbol. */
static void sval_check(int i) {
    if (i >= MAX_TOKEN_LEN - 1) {
        fprintf(stderr, "Error: a name or string in an operand is longer than %d characters\n",
                MAX_TOKEN_LEN - 2);
        exit(1);
    }
}

static void scanner_next(scanner_t *s) {
    while (*s->p && isspace(*s->p)) s->p++;
    if (!*s->p) {
        s->curr.type = TOK_END;
        return;
    }
    
    char c = *s->p++;
    switch (c) {
        case '+': s->curr.type = TOK_PLUS; return;
        case '-': s->curr.type = TOK_MINUS; return;
        case '*': s->curr.type = TOK_MUL; return;
        case '/': s->curr.type = TOK_DIV; return;
        case '(': s->curr.type = TOK_LPAREN; return;
        case ')': s->curr.type = TOK_RPAREN; return;
        case '[': s->curr.type = TOK_BRACKET_L; return;
        case ']': s->curr.type = TOK_BRACKET_R; return;
        case ',': s->curr.type = TOK_COMMA; return;
        case '%': s->curr.type = TOK_PERCENT; return;
        case '"': {
            s->curr.type = TOK_STRING;
            int i = 0;
            s->curr.sval[i++] = '"';
            while (*s->p && *s->p != '"') {
                if (*s->p == '\\' && *(s->p+1)) {
                    sval_check(i);
                    s->curr.sval[i++] = *s->p++;
                }
                sval_check(i);
                s->curr.sval[i++] = *s->p++;
            }
            if (*s->p == '"') {
                sval_check(i);
                s->curr.sval[i++] = *s->p;
                s->p++;
            }
            s->curr.sval[i] = '\0';
            return;
        }
        default:
            if (isdigit(c)) {
                s->curr.type = TOK_NUMBER;
                s->p--;
                char *end;
                errno = 0;
                long long v = strtoll(s->p, &end, 0);
                /* 0 to 2^32-1 (a sign is its own token): wider used to be
                   cut to its low word, `addi r1, r0, 0x100000005` an addi of 5 */
                if (errno == ERANGE || v > 0xFFFFFFFFLL) s->curr.type = TOK_ERROR;
                s->curr.val = (int32_t)(uint32_t)v;
                s->p = end;
                return;
            }
            if (isalpha(c) || c == '_' || c == '.' || c == '$') {
                s->curr.type = TOK_IDENTIFIER;
                int i = 0;
                s->curr.sval[i++] = c;
                while (isalnum(*s->p) || *s->p == '_' || *s->p == '.' || *s->p == '$') {
                    sval_check(i);
                    s->curr.sval[i++] = *s->p;
                    s->p++;
                }
                s->curr.sval[i] = '\0';
                return;
            }
            s->curr.type = TOK_ERROR;
    }
}

static bool parse_expression(scanner_t *s, expr_result_t *res);

static bool parse_factor(scanner_t *s, expr_result_t *res) {
    if (s->curr.type == TOK_NUMBER) {
        res->val = s->curr.val;
        scanner_next(s);
    } else if (s->curr.type == TOK_IDENTIFIER || s->curr.type == TOK_STRING) {
        /* A quoted name keeps its quotes, here as in a label: LLVM quotes any
         * name with a character it does not like, flang's _QFEXnX/s1/ for one. */
        res->symbol = sym_intern(s->curr.sval);
        res->has_symbol = true;
        scanner_next(s);
    } else if (s->curr.type == TOK_LPAREN) {
        scanner_next(s);
        if (!parse_expression(s, res)) return false;
        if (s->curr.type != TOK_RPAREN) return false;
        scanner_next(s);
    } else if (s->curr.type == TOK_PERCENT) {
        scanner_next(s);
        if (s->curr.type != TOK_IDENTIFIER) return false;
        if (strcmp(s->curr.sval, "hi") == 0) res->is_hi = true;
        else if (strcmp(s->curr.sval, "lo") == 0) res->is_lo = true;
        else if (strcmp(s->curr.sval, "pcrel_hi") == 0) res->is_pcrel_hi = true;
        else if (strcmp(s->curr.sval, "pcrel_lo") == 0) res->is_pcrel_lo = true;
        else return false;
        scanner_next(s);
        if (s->curr.type != TOK_LPAREN) return false;
        scanner_next(s);
        if (!parse_expression(s, res)) return false;
        if (s->curr.type != TOK_RPAREN) return false;
        scanner_next(s);
    } else if (s->curr.type == TOK_MINUS) {
        scanner_next(s);
        if (!parse_factor(s, res)) return false;
        if (res->has_symbol) return false;   /* -sym: the addend's sign is not the symbol's */
        res->val = -res->val;
    } else if (s->curr.type == TOK_PLUS) {
        scanner_next(s);
        if (!parse_factor(s, res)) return false;
    } else {
        return false;
    }
    return true;
}

static bool parse_term(scanner_t *s, expr_result_t *res) {
    if (!parse_factor(s, res)) return false;
    while (s->curr.type == TOK_MUL || s->curr.type == TOK_DIV) {
        token_type_t op = s->curr.type;
        scanner_next(s);
        expr_result_t rhs = {0};
        if (!parse_factor(s, &rhs)) return false;
        if (op == TOK_MUL) res->val *= rhs.val;
        else {
            if (rhs.val == 0) {
                fprintf(stderr, "Error: division by zero in expression\n");
                return false;
            }
            res->val /= rhs.val;
        }
        if (rhs.has_symbol) return false;
    }
    return true;
}

static bool parse_expression(scanner_t *s, expr_result_t *res) {
    if (!parse_term(s, res)) return false;
    while (s->curr.type == TOK_PLUS || s->curr.type == TOK_MINUS) {
        token_type_t op = s->curr.type;
        scanner_next(s);
        expr_result_t rhs = {0};
        if (!parse_term(s, &rhs)) return false;
        if (op == TOK_PLUS) res->val += rhs.val;
        else res->val -= rhs.val;
        if (rhs.has_symbol) {
            if (res->has_symbol && op == TOK_PLUS) return false;
            if (res->has_symbol && op == TOK_MINUS) {
                // label1 - label2: store as label difference
                res->minus_symbol = sym_intern(rhs.symbol);
                res->has_minus_symbol = true;
            } else {
                res->symbol = sym_intern(rhs.symbol);
                res->has_symbol = true;
            }
        }
    }
    return true;
}

static bool parse_expression_all(const char *str, expr_result_t *res) {
    scanner_t s = { .p = str };
    memset(res, 0, sizeof(*res));
    scanner_next(&s);
    if (s.curr.type == TOK_END) return false;
    if (!parse_expression(&s, res)) return false;
    return s.curr.type == TOK_END;     /* `.word 12abc` is not 12 */
}

static int parse_immediate(const char *str) {
    expr_result_t res;
    if (!parse_expression_all(str, &res)) return 0;
    return res.val;
}

// For data directives with no matching relocation size (.byte/.half): a
// symbol operand cannot be resolved later, so reject it instead of silently
// emitting the addend (usually 0).
static bool parse_data_immediate(const char *str, const char *directive, int *out) {
    expr_result_t res;
    if (!parse_expression_all(str, &res)) {
        fprintf(stderr, "%s: failed to parse expression '%s'\n", directive, str);
        return false;
    }
    if (res.has_symbol || res.has_minus_symbol) {
        fprintf(stderr, "%s: symbol reference '%s' not supported (no %s-sized relocation); use .word\n",
                directive, str, directive);
        return false;
    }
    *out = res.val;
    return true;
}

static int parse_register(const char *str) {
    /* rN, N decimal: anything else after the r (rabbit, r12x) is not a
       register; atoi alone made those r0 and r12 */
    if ((str[0] == 'r' || str[0] == 'R') && str[1] &&
        strspn(str + 1, "0123456789") == strlen(str + 1)) {
        int reg = atoi(str + 1);
        if (reg < 0 || reg > 31) {
            fprintf(stderr, "Error: register r%d out of range (must be r0-r31)\n", reg);
            return -1;
        }
        return reg;
    }
    // case-insensitive names
    char tmp[8]; int i=0;
    for (; str[i] && i < 7; ++i) tmp[i] = (char)tolower((unsigned char)str[i]);
    tmp[i] = '\0';
    if (strcmp(tmp, "zero") == 0) return 0;
    if (strcmp(tmp, "sp")   == 0) return 29;
    if (strcmp(tmp, "fp")   == 0) return 30;
    if (strcmp(tmp, "lr")   == 0) return 31;
    if (strcmp(tmp, "ra")   == 0) return 31;   /* as the kit's s32-as */
    return -1;
}

/* Which operands of a floating-point instruction are register pairs
   (a double, or a 64-bit integer): 1 rd, 2 rs1, 4 rs2.  SPEC 2: a
   pair is (rN, rN+1) with N even and below 31, and a double is not
   written to (r0, r1). */
static int pair_operands(uint32_t op) {
    if (op >= 0x61 && op <= 0x64) return 7;
    if (op == 0x65 || op == 0x6F || op == 0x70 || (op >= 0x75 && op <= 0x78)) return 3;
    if (op >= 0x66 && op <= 0x68) return 6;
    if (op == 0x69 || op == 0x6A || op == 0x6E || op == 0x73 || op == 0x74) return 2;
    if ((op >= 0x6B && op <= 0x6D) || op == 0x71 || op == 0x72) return 1;
    return 0;
}

static bool check_pairs(uint32_t op, int rd, int rs1, int rs2, const char *mn) {
    int m = pair_operands(op);
    int regs[3] = { rd, rs1, rs2 };
    const char *what[3] = { "destination", "first source", "second source" };
    for (int i = 0; i < 3; i++) {
        if (!(m & (1 << i))) continue;
        if ((regs[i] & 1) || regs[i] > 30) {
            fprintf(stderr, "Error: %s: the %s is a register pair and must be even, r0 to r30, not r%d\n",
                    mn, what[i], regs[i]);
            return false;
        }
        if (i == 0 && regs[i] == 0) {
            fprintf(stderr, "Error: %s: the destination pair cannot be r0, r1\n", mn);
            return false;
        }
    }
    return true;
}

/* Operands from the scanner's place to the end of the line: commas
   outside parentheses, plus one (0 for none).  The scanner is a copy. */
static int count_operands(scanner_t s) {
    int n, depth = 0;
    if (s.curr.type == TOK_END) return 0;
    n = 1;
    while (s.curr.type != TOK_END) {
        if (s.curr.type == TOK_LPAREN) depth++;
        else if (s.curr.type == TOK_RPAREN) depth--;
        else if (s.curr.type == TOK_COMMA && depth == 0) n++;
        scanner_next(&s);
    }
    return n;
}

static int parse_register_scanner(scanner_t *s) {
    if (s->curr.type == TOK_IDENTIFIER) {
        int reg = parse_register(s->curr.sval);
        if (reg >= 0) {
            scanner_next(s);
            return reg;
        }
    } else if (s->curr.type == TOK_NUMBER && s->curr.val == 0) {
        scanner_next(s);
        return 0; // r0
    }
    return -1;
}

/* The operands of a pseudo-instruction, from the scanner's place: as
   many as it takes, each one item or expression -- not two side by side
   (`li r2, 5 6`, `mv r2, r3 r4`), parentheses balanced, no character an
   operand cannot have.  The scanner is a copy. */
static bool pseudo_operands_ok(scanner_t s, int want, const char *mn) {
    int depth = 0;
    bool atom = false;
    int n = count_operands(s);
    if (n != want) {
        fprintf(stderr, "Error: %s takes %d operand%s, not %d\n", mn, want, want == 1 ? "" : "s", n);
        return false;
    }
    for (; s.curr.type != TOK_END; scanner_next(&s)) {
        token_type_t t = s.curr.type;
        bool is_atom = t == TOK_NUMBER || t == TOK_IDENTIFIER || t == TOK_STRING;
        if (t == TOK_ERROR || (atom && is_atom)) goto bad;
        if (t == TOK_LPAREN) depth++;
        else if (t == TOK_RPAREN && --depth < 0) goto bad;
        atom = is_atom || t == TOK_RPAREN;
        if (t == TOK_COMMA) atom = false;
    }
    if (depth == 0) return true;
bad:
    fprintf(stderr, "Error: %s: an operand that is not a register, number or symbol expression\n", mn);
    return false;
}

static bool operand_error(const char *mn) {
    fprintf(stderr, "Error: %s: an operand that is not a register, number or symbol expression\n", mn);
    return false;
}

static bool parse_operand_scanner(scanner_t *s, expr_result_t *res) {
    memset(res, 0, sizeof(*res));
    if (s->curr.type == TOK_END) return false;
    if (!parse_expression(s, res)) return false;
    return true;
}

typedef struct {
    uint32_t opcode;
    uint32_t instruction;
    uint32_t address;
    bool has_label_ref;
    const char *label_ref;
    int label_offset;
    bool has_symbol_ref;    // True if this references a global symbol
    const char *symbol_ref;  // Symbol name for %hi()/%lo()/%pcrel_hi()/%pcrel_lo()
    bool symbol_is_hi;      // True if this is %hi(symbol)
    bool symbol_is_lo;      // True if this is %lo(symbol)
    bool symbol_is_pcrel_hi;// True if this is %pcrel_hi(symbol)
    bool symbol_is_pcrel_lo;// True if this is %pcrel_lo(label)
    int32_t symbol_addend;  // Addend for symbol+offset forms
    section_t section;      // Which section this belongs to
    bool is_data_byte;      // True if this is a .db directive byte
    bool needs_relocation;  // True if this instruction references an undefined symbol
} instruction_t;

typedef struct {
    int instruction_index;
    const char *plus_symbol;
    const char *minus_symbol;
    int32_t addend;
} label_diff_t;

// ULEB128/SLEB128 label-difference fixup (for .uleb128/.sleb128 directives)
typedef struct {
    int instruction_index;      // Index of first placeholder byte in instruction array
    const char *plus_symbol;
    const char *minus_symbol;
    int32_t addend;
    bool is_signed;             // true for SLEB128, false for ULEB128
} uleb_diff_t;

typedef struct {
    label_t *labels;
    int num_labels;
    int labels_cap;
    instruction_t *instructions;  // Dynamically allocated
    int instructions_capacity;    // Current capacity
    int num_instructions;
    relocation_t *relocations;
    int num_relocations;
    int relocations_cap;
    uint32_t current_addr;
    section_t current_section;  // Track current section during assembly
    uint32_t code_size;         // Size of code section
    uint32_t data_size;         // Size of data section
    uint32_t bss_size;          // Size of bss section
    uint32_t rodata_size;       // Size of rodata section
    uint32_t init_array_size;   // Size of init_array section
    uint32_t except_table_size; // Size of .gcc_except_table section
    uint32_t data_start_addr;   // Starting address of data section (0x100000)
    bool generate_object;       // True for object file, false for executable

    // Symbol aliases, "name = target" or ".set name, target" with a symbol
    // as the target (clang's constructor/destructor aliases: D1 = D2).
    // Resolved once relaxation has fixed every address.
    struct { const char *name; const char *target; } *aliases;
    int num_aliases;
    int aliases_cap;

    // Label-difference fixups (resolved after all labels are defined)
    label_diff_t *label_diffs;
    int num_label_diffs;
    int label_diffs_cap;

    // ULEB128/SLEB128 label-difference fixups
    uleb_diff_t *uleb_diffs;
    int num_uleb_diffs;
    int uleb_diffs_cap;

    // .eh_frame binary data (generated from CFI directives)
    uint8_t *eh_frame_data;
    uint32_t eh_frame_data_size;
    uint32_t eh_frame_data_cap;

    // CFI state for building .eh_frame
    bool cfi_in_proc;                           // Between .cfi_startproc and .cfi_endproc
    uint32_t cfi_func_start;                    // Code offset at .cfi_startproc
    uint32_t cfi_last_loc;                      // Code offset at last CFI instruction
    uint8_t *cfi_fde_instrs;                    // FDE instruction buffer
    uint32_t cfi_fde_instrs_size;
    uint32_t cfi_fde_instrs_cap;
    const char *cfi_func_symbol;       // Function symbol for FDE
    bool cfi_has_personality;
    const char *cfi_personality_sym;
    uint8_t cfi_personality_enc;
    bool cfi_has_lsda;
    const char *cfi_lsda_sym;
    uint8_t cfi_lsda_enc;
    bool cfi_cie_zr_emitted;
    uint32_t cfi_cie_zr_offset;
    bool cfi_cie_zplr_emitted;
    uint32_t cfi_cie_zplr_offset;
    // The CFA's offset as the directives so far leave it, for
    // .cfi_adjust_cfa_offset (which is relative to it), with the copies
    // .cfi_remember_state saves.  The save stack grows; a silent 8-deep
    // cap used to leave later adjust_cfa_offset describing the wrong CFA.
    int32_t cfi_cfa_offset;
    int32_t *cfi_cfa_saved;
    int cfi_cfa_cap;
    int cfi_cfa_depth;

    // String table
    char *string_table;
    uint32_t string_table_size;
    uint32_t string_table_cap;

    // Hash tables for O(1) lookups
    s32_hashmap_t label_map;
    s32_hashmap_t string_map;

    // Branch relaxation bookkeeping (see relax_branches).
    // Code ranges covered by an already-emitted FDE: growing them would
    // invalidate the baked pc_range/advance_loc bytes.
    uint32_t *cfi_range_start;
    uint32_t *cfi_range_end;
    int num_cfi_ranges;
    int cfi_ranges_cap;
    // Highest code offset that a .align/.p2align/.balign stronger than 4
    // bytes promised to keep aligned; inserting words below it breaks it.
    uint32_t code_strict_align_max;
    bool code_has_strict_align;
    // The strongest .align/.p2align/.balign in each section: the section
    // header's alignment, so the linker places the section where that
    // padding still lands on the boundary (0: none above the default 4).
    uint32_t sec_align[SECTION_COUNT];
} assembler_t;

static void note_section_align(assembler_t *as, uint32_t align_bytes)
{
    if (align_bytes > as->sec_align[as->current_section])
        as->sec_align[as->current_section] = align_bytes;
}

static uint32_t section_align(const assembler_t *as, section_t sec)
{
    return as->sec_align[sec] > 4 ? as->sec_align[sec] : 4;
}

typedef enum {
    FMT_R, FMT_I, FMT_S, FMT_B, FMT_U, FMT_J, FMT_NONE
} inst_format_t;

typedef struct {
    const char *mnemonic;
    uint32_t opcode;
    inst_format_t format;
} instruction_def_t;

static instruction_def_t instruction_table[] = {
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
    {"mulhu", 0x1F, FMT_R},
    {"div",   0x0C, FMT_R},
    {"rem",   0x0D, FMT_R},
    {"seq",   0x0E, FMT_R},
    {"sne",   0x0F, FMT_R},
    
    {"addi",  0x10, FMT_I},
    {"ori",   0x11, FMT_I},
    {"andi",  0x12, FMT_I},
    {"xori",  0x1E, FMT_I},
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
    
    {"lui",   0x20, FMT_U},
    
    {"ldb",   0x30, FMT_I},
    {"ldh",   0x31, FMT_I},
    {"ldw",   0x32, FMT_I},
    {"ldbu",  0x33, FMT_I},
    {"ldhu",  0x34, FMT_I},
    
    {"stb",   0x38, FMT_S},
    {"sth",   0x39, FMT_S},
    {"stw",   0x3A, FMT_S},
    
    {"jal",   0x40, FMT_J},
    {"jalr",  0x41, FMT_I},
    
    {"beq",   0x48, FMT_B},
    {"bne",   0x49, FMT_B},
    {"blt",   0x4A, FMT_B},
    {"bge",   0x4B, FMT_B},
    {"bltu",  0x4C, FMT_B},
    {"bgeu",  0x4D, FMT_B},
    
    {"nop",   0x50, FMT_NONE},
    {"yield", 0x51, FMT_R},
    {"debug", 0x52, FMT_R},

    // f32 (single-precision float) instructions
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

    // f64 (double-precision float) instructions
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

    {"halt",  0x7F, FMT_NONE},
    {"assert_eq", 0x3F, FMT_R},  // Testing instruction

    {NULL, 0, FMT_NONE}
};

// Helper to update the size of the current section
static void bump_size(assembler_t* as, section_t sec, uint32_t n) {
    switch (sec) {
        case SECTION_CODE:         as->code_size         += n; break;
        case SECTION_DATA:         as->data_size         += n; break;
        case SECTION_RODATA:       as->rodata_size       += n; break;
        case SECTION_BSS:          as->bss_size          += n; break;
        case SECTION_INIT_ARRAY:   as->init_array_size   += n; break;
        case SECTION_EXCEPT_TABLE: as->except_table_size += n; break;
        case SECTION_EH_FRAME:     break;  // eh_frame uses separate buffer
        case SECTION_COUNT:        break;
    }
}

// Forward declarations for functions used by CFI/eh_frame code
static void add_label(assembler_t *as, const char *name, uint32_t addr);
static void add_relocation(assembler_t *as, uint32_t offset, const char *symbol,
                           uint32_t type, int32_t addend, section_t section);
static label_t *find_label(assembler_t *as, const char *name);

// ============================================================================
// LEB128 encoding helpers
// ============================================================================

static int encode_uleb128(uint32_t val, uint8_t *buf) {
    int len = 0;
    do {
        uint8_t byte = val & 0x7F;
        val >>= 7;
        if (val) byte |= 0x80;
        buf[len++] = byte;
    } while (val);
    return len;
}

static int encode_sleb128(int32_t val, uint8_t *buf) {
    int len = 0;
    bool more;
    do {
        uint8_t byte = val & 0x7F;
        val >>= 7;
        more = !((val == 0 && !(byte & 0x40)) || (val == -1 && (byte & 0x40)));
        if (more) byte |= 0x80;
        buf[len++] = byte;
    } while (more);
    return len;
}

// Encode ULEB128 in exactly 5 bytes (for forward-reference placeholders)
static void encode_uleb128_fixed5(uint32_t val, uint8_t *buf) {
    buf[0] = (val & 0x7F) | 0x80;
    buf[1] = ((val >> 7) & 0x7F) | 0x80;
    buf[2] = ((val >> 14) & 0x7F) | 0x80;
    buf[3] = ((val >> 21) & 0x7F) | 0x80;
    buf[4] = (val >> 28) & 0x0F;
}

// Encode SLEB128 in exactly 5 bytes (for forward-reference placeholders)
static void encode_sleb128_fixed5(int32_t val, uint8_t *buf) {
    uint32_t uval = (uint32_t)val;
    buf[0] = (uval & 0x7F) | 0x80;
    buf[1] = ((uval >> 7) & 0x7F) | 0x80;
    buf[2] = ((uval >> 14) & 0x7F) | 0x80;
    buf[3] = ((uval >> 21) & 0x7F) | 0x80;
    buf[4] = (uval >> 28) & 0x7F;
    // Sign extend: if negative, set sign bits in last byte
    if (val < 0) buf[4] |= 0x70;
}

// ============================================================================
// .eh_frame binary buffer management
// ============================================================================

static void eh_frame_ensure(assembler_t *as, uint32_t additional) {
    uint32_t needed = as->eh_frame_data_size + additional;
    if (needed <= as->eh_frame_data_cap) return;
    uint32_t new_cap = as->eh_frame_data_cap ? as->eh_frame_data_cap : 4096;
    while (new_cap < needed) new_cap *= 2;
    as->eh_frame_data = realloc(as->eh_frame_data, new_cap);
    as->eh_frame_data_cap = new_cap;
}

static void eh_frame_write8(assembler_t *as, uint8_t val) {
    eh_frame_ensure(as, 1);
    as->eh_frame_data[as->eh_frame_data_size++] = val;
}

static void eh_frame_write32(assembler_t *as, uint32_t val) {
    eh_frame_ensure(as, 4);
    memcpy(&as->eh_frame_data[as->eh_frame_data_size], &val, 4);
    as->eh_frame_data_size += 4;
}

static void eh_frame_write_uleb128(assembler_t *as, uint32_t val) {
    uint8_t buf[5];
    int len = encode_uleb128(val, buf);
    eh_frame_ensure(as, len);
    memcpy(&as->eh_frame_data[as->eh_frame_data_size], buf, len);
    as->eh_frame_data_size += len;
}

static void eh_frame_write_sleb128(assembler_t *as, int32_t val) {
    uint8_t buf[5];
    int len = encode_sleb128(val, buf);
    eh_frame_ensure(as, len);
    memcpy(&as->eh_frame_data[as->eh_frame_data_size], buf, len);
    as->eh_frame_data_size += len;
}

static void eh_frame_pad_align4(assembler_t *as, uint32_t start) {
    while ((as->eh_frame_data_size - start) % 4)
        eh_frame_write8(as, 0);  // DW_CFA_nop
}

// ============================================================================
// DWARF CFA instruction constants
// ============================================================================

#define DW_CFA_advance_loc      0x40  // hi 2 bits = 01, lo 6 = delta
#define DW_CFA_offset           0x80  // hi 2 bits = 10, lo 6 = reg
#define DW_CFA_restore          0xC0  // hi 2 bits = 11, lo 6 = reg
#define DW_CFA_nop              0x00
#define DW_CFA_advance_loc1     0x02
#define DW_CFA_advance_loc2     0x03
#define DW_CFA_advance_loc4     0x04
#define DW_CFA_offset_extended  0x05
#define DW_CFA_restore_extended 0x06
#define DW_CFA_def_cfa_op       0x0C
#define DW_CFA_def_cfa_register 0x0D
#define DW_CFA_def_cfa_offset   0x0E
#define DW_CFA_remember_state   0x0A
#define DW_CFA_restore_state    0x0B

#define SLOW32_CODE_ALIGN  4
#define SLOW32_DATA_ALIGN  (-4)
#define SLOW32_RA_REG      31

// ============================================================================
// CIE emission (Common Information Entry)
// ============================================================================

// Emit "zR" CIE (no personality function)
static uint32_t emit_cie_zr(assembler_t *as) {
    uint32_t cie_start = as->eh_frame_data_size;
    eh_frame_write32(as, 0);  // length placeholder
    uint32_t after_length = as->eh_frame_data_size;

    eh_frame_write32(as, 0);  // CIE_id = 0
    eh_frame_write8(as, 1);   // version

    // Augmentation string "zR\0"
    eh_frame_write8(as, 'z');
    eh_frame_write8(as, 'R');
    eh_frame_write8(as, 0);

    eh_frame_write_uleb128(as, SLOW32_CODE_ALIGN);          // code alignment factor
    eh_frame_write_sleb128(as, SLOW32_DATA_ALIGN);          // data alignment factor
    eh_frame_write_uleb128(as, SLOW32_RA_REG);              // return address register

    eh_frame_write_uleb128(as, 1);  // augmentation data length
    eh_frame_write8(as, 0x00);      // R: FDE encoding = DW_EH_PE_absptr

    // Initial instructions: CFA = r29 (SP) + 0
    eh_frame_write8(as, DW_CFA_def_cfa_op);
    eh_frame_write_uleb128(as, 29);  // SP
    eh_frame_write_uleb128(as, 0);   // offset

    eh_frame_pad_align4(as, after_length);

    // Patch length
    uint32_t length = as->eh_frame_data_size - after_length;
    memcpy(&as->eh_frame_data[cie_start], &length, 4);
    return cie_start;
}

// Emit "zPLR" CIE (with personality function and LSDA)
static uint32_t emit_cie_zplr(assembler_t *as) {
    uint32_t cie_start = as->eh_frame_data_size;
    eh_frame_write32(as, 0);  // length placeholder
    uint32_t after_length = as->eh_frame_data_size;

    eh_frame_write32(as, 0);  // CIE_id = 0
    eh_frame_write8(as, 1);   // version

    // Augmentation string "zPLR\0"
    eh_frame_write8(as, 'z');
    eh_frame_write8(as, 'P');
    eh_frame_write8(as, 'L');
    eh_frame_write8(as, 'R');
    eh_frame_write8(as, 0);

    eh_frame_write_uleb128(as, SLOW32_CODE_ALIGN);
    eh_frame_write_sleb128(as, SLOW32_DATA_ALIGN);
    eh_frame_write_uleb128(as, SLOW32_RA_REG);

    // Augmentation data: P(1+4) + L(1) + R(1) = 7 bytes
    eh_frame_write_uleb128(as, 7);

    // P: personality encoding + pointer
    eh_frame_write8(as, 0x00);  // DW_EH_PE_absptr
    uint32_t personality_offset = as->eh_frame_data_size;
    eh_frame_write32(as, 0);    // placeholder (relocation needed)
    add_relocation(as, personality_offset, as->cfi_personality_sym,
                   S32O_REL_32, 0, SECTION_EH_FRAME);

    // L: LSDA encoding
    eh_frame_write8(as, 0x00);  // DW_EH_PE_absptr

    // R: FDE encoding
    eh_frame_write8(as, 0x00);  // DW_EH_PE_absptr

    // Initial instructions: CFA = r29 (SP) + 0
    eh_frame_write8(as, DW_CFA_def_cfa_op);
    eh_frame_write_uleb128(as, 29);
    eh_frame_write_uleb128(as, 0);

    eh_frame_pad_align4(as, after_length);

    uint32_t length = as->eh_frame_data_size - after_length;
    memcpy(&as->eh_frame_data[cie_start], &length, 4);
    return cie_start;
}

// ============================================================================
// FDE emission (Frame Description Entry)
// ============================================================================

static void emit_fde(assembler_t *as) {
    // Ensure the right CIE is emitted
    uint32_t cie_offset;
    if (as->cfi_has_personality) {
        if (!as->cfi_cie_zplr_emitted) {
            as->cfi_cie_zplr_offset = emit_cie_zplr(as);
            as->cfi_cie_zplr_emitted = true;
        }
        cie_offset = as->cfi_cie_zplr_offset;
    } else {
        if (!as->cfi_cie_zr_emitted) {
            as->cfi_cie_zr_offset = emit_cie_zr(as);
            as->cfi_cie_zr_emitted = true;
        }
        cie_offset = as->cfi_cie_zr_offset;
    }

    uint32_t fde_start = as->eh_frame_data_size;
    eh_frame_write32(as, 0);  // length placeholder
    uint32_t after_length = as->eh_frame_data_size;

    // CIE pointer: offset from this field to CIE start
    uint32_t cie_ptr = as->eh_frame_data_size - cie_offset;
    eh_frame_write32(as, cie_ptr);

    // PC begin (needs relocation)
    uint32_t pc_begin_offset = as->eh_frame_data_size;
    eh_frame_write32(as, 0);  // placeholder
    if (as->cfi_func_symbol && as->cfi_func_symbol[0]) {
        add_relocation(as, pc_begin_offset, as->cfi_func_symbol,
                       S32O_REL_32, 0, SECTION_EH_FRAME);
    }

    // PC range (function size in bytes)
    uint32_t func_size = as->code_size - as->cfi_func_start;
    eh_frame_write32(as, func_size);

    // Augmentation data
    if (as->cfi_has_lsda) {
        eh_frame_write_uleb128(as, 4);  // 4 bytes for absptr LSDA
        uint32_t lsda_offset = as->eh_frame_data_size;
        eh_frame_write32(as, 0);  // placeholder
        add_relocation(as, lsda_offset, as->cfi_lsda_sym,
                       S32O_REL_32, 0, SECTION_EH_FRAME);
    } else if (as->cfi_has_personality) {
        // zPLR CIE but no LSDA: emit null pointer
        eh_frame_write_uleb128(as, 4);
        eh_frame_write32(as, 0);
    } else {
        eh_frame_write_uleb128(as, 0);  // no augmentation data
    }

    // FDE instructions (accumulated during .cfi_* processing)
    if (as->cfi_fde_instrs_size > 0) {
        eh_frame_ensure(as, as->cfi_fde_instrs_size);
        memcpy(&as->eh_frame_data[as->eh_frame_data_size],
               as->cfi_fde_instrs, as->cfi_fde_instrs_size);
        as->eh_frame_data_size += as->cfi_fde_instrs_size;
    }

    eh_frame_pad_align4(as, after_length);

    uint32_t length = as->eh_frame_data_size - after_length;
    memcpy(&as->eh_frame_data[fde_start], &length, 4);
}

// ============================================================================
// CFI FDE instruction buffer helpers
// ============================================================================

static void cfi_fde_ensure(assembler_t *as, uint32_t additional) {
    uint32_t needed = as->cfi_fde_instrs_size + additional;
    if (needed <= as->cfi_fde_instrs_cap) return;
    uint32_t new_cap = as->cfi_fde_instrs_cap ? as->cfi_fde_instrs_cap : 256;
    while (new_cap < needed) new_cap *= 2;
    as->cfi_fde_instrs = realloc(as->cfi_fde_instrs, new_cap);
    as->cfi_fde_instrs_cap = new_cap;
}

static void cfi_fde_write8(assembler_t *as, uint8_t val) {
    cfi_fde_ensure(as, 1);
    as->cfi_fde_instrs[as->cfi_fde_instrs_size++] = val;
}

static void cfi_fde_write_uleb128(assembler_t *as, uint32_t val) {
    uint8_t buf[5];
    int len = encode_uleb128(val, buf);
    cfi_fde_ensure(as, len);
    memcpy(&as->cfi_fde_instrs[as->cfi_fde_instrs_size], buf, len);
    as->cfi_fde_instrs_size += len;
}

// Emit DW_CFA_advance_loc* to track code position changes between CFI directives
static void cfi_emit_advance_loc(assembler_t *as) {
    if (!as->cfi_in_proc) return;
    uint32_t delta_bytes = as->code_size - as->cfi_last_loc;
    if (delta_bytes == 0) return;
    uint32_t delta = delta_bytes / SLOW32_CODE_ALIGN;
    as->cfi_last_loc = as->code_size;

    if (delta <= 63) {
        cfi_fde_write8(as, DW_CFA_advance_loc | (delta & 0x3F));
    } else if (delta <= 255) {
        cfi_fde_write8(as, DW_CFA_advance_loc1);
        cfi_fde_write8(as, (uint8_t)delta);
    } else if (delta <= 65535) {
        cfi_fde_write8(as, DW_CFA_advance_loc2);
        uint16_t val16 = (uint16_t)delta;
        cfi_fde_ensure(as, 2);
        memcpy(&as->cfi_fde_instrs[as->cfi_fde_instrs_size], &val16, 2);
        as->cfi_fde_instrs_size += 2;
    } else {
        cfi_fde_write8(as, DW_CFA_advance_loc4);
        cfi_fde_ensure(as, 4);
        memcpy(&as->cfi_fde_instrs[as->cfi_fde_instrs_size], &delta, 4);
        as->cfi_fde_instrs_size += 4;
    }
}

// ============================================================================
// CFI directive handler
// ============================================================================

static int find_label_index(assembler_t *as, const char *name);

static bool handle_cfi_directive(assembler_t *as, char **tokens, int num_tokens) {
    if (strcmp(tokens[0], ".cfi_startproc") == 0) {
        as->cfi_in_proc = true;
        as->cfi_cfa_offset = 0;   // the CIE's: CFA = sp + 0
        as->cfi_cfa_depth = 0;
        as->cfi_func_start = as->code_size;
        as->cfi_last_loc = as->code_size;
        as->cfi_fde_instrs_size = 0;
        as->cfi_has_personality = false;
        as->cfi_has_lsda = false;
        as->cfi_func_symbol = NULL;

        // Find the most recent label at current code address for FDE pc_begin.
        // Prefer global labels (function names) over local labels -- but not
        // a weak one: the linker may resolve it to another file's copy, and
        // the FDE must describe these bytes (a weak inline function's own
        // copy, still called from this file, was left with no unwind entry).
        for (int i = as->num_labels - 1; i >= 0; i--) {
            if (as->labels[i].section == SECTION_CODE &&
                as->labels[i].address == as->code_size) {
                if (as->labels[i].is_global && !as->labels[i].is_weak) {
                    as->cfi_func_symbol = sym_intern(as->labels[i].name);
                    break;
                }
                if ((!as->cfi_func_symbol || !as->cfi_func_symbol[0])) {
                    as->cfi_func_symbol = sym_intern(as->labels[i].name);
                }
            }
        }
        // Generate synthetic label if none found
        if ((!as->cfi_func_symbol || !as->cfi_func_symbol[0])) {
            char cfi_name[32];
            snprintf(cfi_name, sizeof cfi_name, ".Lcfi_func_%u", as->code_size);
            as->cfi_func_symbol = sym_intern(cfi_name);
            add_label(as, as->cfi_func_symbol, as->code_size);
        }
        return true;
    }

    if (strcmp(tokens[0], ".cfi_endproc") == 0) {
        if (!as->cfi_in_proc) {
            fprintf(stderr, "Error: .cfi_endproc without .cfi_startproc\n");
            return false;
        }
        emit_fde(as);
        // Remember the code range this FDE measured: branch relaxation must
        // not grow it (the pc_range/advance_loc bytes are already baked).
        if (as->num_cfi_ranges >= as->cfi_ranges_cap) {
            as->cfi_ranges_cap = as->cfi_ranges_cap ? as->cfi_ranges_cap * 2 : 16;
            as->cfi_range_start = realloc(as->cfi_range_start,
                                          as->cfi_ranges_cap * sizeof(uint32_t));
            as->cfi_range_end = realloc(as->cfi_range_end,
                                        as->cfi_ranges_cap * sizeof(uint32_t));
            if (!as->cfi_range_start || !as->cfi_range_end) {
                fprintf(stderr, "Memory allocation failed\n");
                exit(1);
            }
        }
        as->cfi_range_start[as->num_cfi_ranges] = as->cfi_func_start;
        as->cfi_range_end[as->num_cfi_ranges] = as->code_size;
        as->num_cfi_ranges++;
        as->cfi_in_proc = false;
        return true;
    }

    // All other CFI directives require being inside a proc
    if (!as->cfi_in_proc) return true;  // silently ignore outside proc

    if (strcmp(tokens[0], ".cfi_def_cfa") == 0 && num_tokens >= 3) {
        cfi_emit_advance_loc(as);
        int reg = parse_register(tokens[1]);
        if (reg < 0) reg = parse_immediate(tokens[1]);
        int offset = parse_immediate(tokens[2]);
        cfi_fde_write8(as, DW_CFA_def_cfa_op);
        cfi_fde_write_uleb128(as, (uint32_t)reg);
        cfi_fde_write_uleb128(as, (uint32_t)offset);
        as->cfi_cfa_offset = offset;
        return true;
    }

    if (strcmp(tokens[0], ".cfi_def_cfa_offset") == 0 && num_tokens >= 2) {
        cfi_emit_advance_loc(as);
        int offset = parse_immediate(tokens[1]);
        cfi_fde_write8(as, DW_CFA_def_cfa_offset);
        cfi_fde_write_uleb128(as, (uint32_t)offset);
        as->cfi_cfa_offset = offset;
        return true;
    }

    // .cfi_adjust_cfa_offset N: the CFA's offset moves by N, as an SP
    // adjustment around a call that passes arguments on the stack moves it
    // in a function without a frame pointer.  It used to fall through to
    // the "ignore" below, so an unwinder at such a call read the saved LR
    // from the outgoing arguments.  Written as def_cfa_offset of the total,
    // as GAS writes it.
    if (strcmp(tokens[0], ".cfi_adjust_cfa_offset") == 0 && num_tokens >= 2) {
        cfi_emit_advance_loc(as);
        as->cfi_cfa_offset += parse_immediate(tokens[1]);
        cfi_fde_write8(as, DW_CFA_def_cfa_offset);
        cfi_fde_write_uleb128(as, (uint32_t)as->cfi_cfa_offset);
        return true;
    }

    if (strcmp(tokens[0], ".cfi_def_cfa_register") == 0 && num_tokens >= 2) {
        cfi_emit_advance_loc(as);
        int reg = parse_register(tokens[1]);
        if (reg < 0) reg = parse_immediate(tokens[1]);
        cfi_fde_write8(as, DW_CFA_def_cfa_register);
        cfi_fde_write_uleb128(as, (uint32_t)reg);
        return true;
    }

    if (strcmp(tokens[0], ".cfi_offset") == 0 && num_tokens >= 3) {
        cfi_emit_advance_loc(as);
        int reg = parse_register(tokens[1]);
        if (reg < 0) reg = parse_immediate(tokens[1]);
        int offset = parse_immediate(tokens[2]);
        // Factored offset: actual_offset / data_alignment_factor
        uint32_t factored = (uint32_t)(offset / SLOW32_DATA_ALIGN);
        if (reg >= 0 && reg < 64) {
            cfi_fde_write8(as, DW_CFA_offset | (reg & 0x3F));
        } else {
            cfi_fde_write8(as, DW_CFA_offset_extended);
            cfi_fde_write_uleb128(as, (uint32_t)reg);
        }
        cfi_fde_write_uleb128(as, factored);
        return true;
    }

    if (strcmp(tokens[0], ".cfi_restore") == 0 && num_tokens >= 2) {
        cfi_emit_advance_loc(as);
        int reg = parse_register(tokens[1]);
        if (reg < 0) reg = parse_immediate(tokens[1]);
        if (reg >= 0 && reg < 64) {
            cfi_fde_write8(as, DW_CFA_restore | (reg & 0x3F));
        } else {
            cfi_fde_write8(as, DW_CFA_restore_extended);
            cfi_fde_write_uleb128(as, (uint32_t)reg);
        }
        return true;
    }

    if (strcmp(tokens[0], ".cfi_remember_state") == 0) {
        cfi_emit_advance_loc(as);
        cfi_fde_write8(as, DW_CFA_remember_state);
        if (as->cfi_cfa_depth == as->cfi_cfa_cap) {
            int ncap = as->cfi_cfa_cap ? as->cfi_cfa_cap * 2 : 8;
            int32_t *n = realloc(as->cfi_cfa_saved, (size_t)ncap * sizeof *n);
            if (!n) {
                fprintf(stderr, "Error: out of memory\n");
                exit(1);
            }
            as->cfi_cfa_saved = n;
            as->cfi_cfa_cap = ncap;
        }
        as->cfi_cfa_saved[as->cfi_cfa_depth++] = as->cfi_cfa_offset;
        return true;
    }

    if (strcmp(tokens[0], ".cfi_restore_state") == 0) {
        cfi_emit_advance_loc(as);
        if (as->cfi_cfa_depth <= 0) {
            fprintf(stderr, "Error: .cfi_restore_state without .cfi_remember_state\n");
            return false;
        }
        cfi_fde_write8(as, DW_CFA_restore_state);
        as->cfi_cfa_depth--;
        as->cfi_cfa_offset = as->cfi_cfa_saved[as->cfi_cfa_depth];
        return true;
    }

    if (strcmp(tokens[0], ".cfi_personality") == 0 && num_tokens >= 3) {
        as->cfi_personality_enc = (uint8_t)parse_immediate(tokens[1]);
        as->cfi_personality_sym = sym_intern(tokens[2]);
        as->cfi_has_personality = true;
        return true;
    }

    if (strcmp(tokens[0], ".cfi_lsda") == 0 && num_tokens >= 3) {
        as->cfi_lsda_enc = (uint8_t)parse_immediate(tokens[1]);
        as->cfi_lsda_sym = sym_intern(tokens[2]);
        as->cfi_has_lsda = true;
        return true;
    }

    // Silently ignore other CFI directives (.cfi_sections, .cfi_signal_frame, etc.)
    return true;
}

// Ensure there is room for at least `additional` more instructions/data bytes
static void ensure_instruction_capacity(assembler_t *as, int additional) {
    if (additional < 0) additional = 0;
    // Compute the requirement in 64-bit and bound it so a hostile count (e.g.
    // a huge .space/.align padding) cannot overflow the int math below and slip
    // past the capacity check, leaving the buffer un-grown for an OOB write.
    long long needed_ll = (long long)as->num_instructions + (long long)additional;
    if (needed_ll > (long long)(INT_MAX / (int)sizeof(instruction_t))) {
        fprintf(stderr, "Instruction buffer size overflow\n");
        exit(1);
    }
    int needed = (int)needed_ll;
    if (needed <= as->instructions_capacity) return;

    int new_cap = as->instructions_capacity > 0 ? as->instructions_capacity : INITIAL_INSTRUCTION_CAPACITY;
    while (new_cap < needed) {
        // Grow geometrically to amortize realloc cost
        new_cap *= 2;
        if (new_cap <= 0) {
            fprintf(stderr, "Instruction buffer size overflow\n");
            exit(1);
        }
    }

    instruction_t *new_buf = realloc(as->instructions, new_cap * sizeof(instruction_t));
    if (!new_buf) {
        fprintf(stderr, "Memory allocation failed while expanding instruction buffer\n");
        exit(1);
    }

    as->instructions = new_buf;
    as->instructions_capacity = new_cap;
}

static char *trim(char *str) {
    while (isspace(*str)) str++;
    char *end = str + strlen(str) - 1;
    while (end > str && isspace(*end)) *end-- = '\0';
    return str;
}

/* Split a line into tokens, copied into a pool sized from the line: each
 * token is at most its own characters plus a NUL, so 2*len+2 always holds
 * them.  Neither the pool nor the token array has a fixed size -- a line is
 * as long as the source makes it (clang writes a 100,000-byte table as one
 * .ascii line), and a fixed buffer either refused it or cut it. */
static int tokenize(char *line, char ***tokens_out) {
    static char *pool;
    static size_t pool_cap;
    static char **tokens;
    static int tokens_cap;
    size_t need = 2 * strlen(line) + 2;
    if (need > pool_cap) {
        char *np = realloc(pool, need);
        if (!np) { fprintf(stderr, "Error: out of memory tokenizing a line\n"); exit(1); }
        pool = np;
        pool_cap = need;
    }
    char *cursor = pool;
    int count = 0;
    char *p = line;
    *tokens_out = tokens;

    while (*p) {
        if (count >= tokens_cap) {
            int nc = tokens_cap ? tokens_cap * 2 : 64;
            char **nt = realloc(tokens, (size_t)nc * sizeof(char *));
            if (!nt) { fprintf(stderr, "Error: out of memory tokenizing a line\n"); exit(1); }
            tokens = nt;
            tokens_cap = nc;
            *tokens_out = tokens;
        }
        // Skip whitespace and commas
        while (*p && (*p == ' ' || *p == '\t' || *p == ',')) p++;
        if (!*p) break;
        
        char *token_start = cursor;
        char *token_ptr = token_start;
        int paren_depth = 0;
        bool in_quotes = false;
        tokens[count] = token_start;
        
        // Handle brackets as standalone tokens (maintained from original)
        if ((*p == '[' || *p == ']') && paren_depth == 0 && !in_quotes) {
            *token_ptr++ = *p++;
            *token_ptr = '\0';
            cursor = token_ptr + 1;
            count++;
            continue;
        }

        while (*p) {
            if (*p == '\\' && *(p+1)) {
                *token_ptr++ = *p++;
                *token_ptr++ = *p++;
                continue;
            }
            
            if (*p == '"') {
                in_quotes = !in_quotes;
            } else if (!in_quotes) {
                if (*p == '(') paren_depth++;
                else if (*p == ')') paren_depth--;
                else if (paren_depth == 0) {
                    if (*p == ' ' || *p == '\t' || *p == ',' || *p == '[' || *p == ']') {
                        break; // End of token
                    }
                }
            }
            
            *token_ptr++ = *p++;
        }
        *token_ptr = '\0';
        cursor = token_ptr + 1;
        if (token_ptr > token_start) {
            count++;
        }
    }

    return count;
}

static instruction_def_t *find_instruction(const char *mnemonic) {
    for (int i = 0; instruction_table[i].mnemonic; i++) {
        if (strcmp(instruction_table[i].mnemonic, mnemonic) == 0) {
            return &instruction_table[i];
        }
    }
    return NULL;
}

static void add_label(assembler_t *as, const char *name, uint32_t addr) {
    void *old = as->labels;
    DARR_PUSH(as->labels, as->num_labels, as->labels_cap, label_t);
    if (as->labels != old) {
        // Buffer moved — rebuild hashmap with new pointers
        s32_hashmap_clear(&as->label_map);
        for (int i = 0; i < as->num_labels; i++)
            s32_hashmap_put(&as->label_map, as->labels[i].name, i);
    }
    as->labels[as->num_labels].name = sym_intern(name);
    as->labels[as->num_labels].address = addr;
    as->labels[as->num_labels].section = as->current_section;
    as->labels[as->num_labels].is_global = false;  // Default to local
    as->labels[as->num_labels].is_defined = true;
    as->labels[as->num_labels].force_local = false;
    as->labels[as->num_labels].common_size = 0;
    as->labels[as->num_labels].common_align = 0;
    as->labels[as->num_labels].is_absolute = false;
    as->labels[as->num_labels].is_weak = false;
    as->labels[as->num_labels].is_hidden = false;
    s32_hashmap_put(&as->label_map, as->labels[as->num_labels].name, as->num_labels);
    as->num_labels++;
}

// Add string to string table, return offset
static uint32_t add_string(assembler_t *as, const char *str) {
    if (str == NULL || *str == '\0') {
        return 0;  // Empty string at offset 0
    }

    // Check if string already exists via hashmap
    int existing = s32_hashmap_get(&as->string_map, str);
    if (existing >= 0) return (uint32_t)existing;

    // Add new string — grow buffer if needed
    size_t len = strlen(str) + 1;
    while (as->string_table_size + len > as->string_table_cap) {
        uint32_t new_cap = as->string_table_cap ? as->string_table_cap * 2 : 4096;
        char *old = as->string_table;
        as->string_table = (char *)realloc(as->string_table, new_cap);
        as->string_table_cap = new_cap;
        if (as->string_table != old) {
            // Buffer moved — rebuild string_map with new pointers
            s32_hashmap_clear(&as->string_map);
            uint32_t off = 1;
            while (off < as->string_table_size) {
                s32_hashmap_put(&as->string_map, &as->string_table[off], (int)off);
                off += strlen(&as->string_table[off]) + 1;
            }
        }
    }

    uint32_t offset = as->string_table_size;
    memcpy(&as->string_table[offset], str, len);
    as->string_table_size += (uint32_t)len;
    s32_hashmap_put(&as->string_map, &as->string_table[offset], (int)offset);

    return offset;
}

// Add a relocation
static void add_relocation(assembler_t *as, uint32_t offset, const char *symbol,
                           uint32_t type, int32_t addend, section_t section) {
    DARR_PUSH(as->relocations, as->num_relocations, as->relocations_cap, relocation_t);

    relocation_t *rel = &as->relocations[as->num_relocations++];
    rel->offset = offset;
    rel->symbol = sym_intern(symbol);
    rel->type = type;
    rel->addend = addend;
    rel->section = section;
}

static int find_label_index(assembler_t *as, const char *name) {
    return s32_hashmap_get(&as->label_map, name);
}

static label_t *find_label(assembler_t *as, const char *name) {
    int idx = find_label_index(as, name);
    return idx >= 0 ? &as->labels[idx] : NULL;
}

// Process a string literal and emit bytes
// Returns the number of bytes processed, or -1 on error
static int process_string_literal(assembler_t *as, const char *str) {
    int bytes_emitted = 0;
    const char *p = str;
    
    // Skip opening quote
    if (*p != '"') return -1;
    p++;
    
    while (*p && *p != '"') {
        uint8_t byte;
        
        if (*p == '\\' && *(p+1)) {
            // Handle escape sequences
            p++;
            if (*p >= '0' && *p <= '7') {
                int val = 0;
                int digits = 0;
                while (digits < 3 && *p >= '0' && *p <= '7') {
                    val = (val * 8) + (*p - '0');
                    p++;
                    digits++;
                }
                byte = (uint8_t)val;
            } else if (*p == 'x') {
                /* \x and one or two hex digits.  It took the next two
                   characters whatever they were: "\x4g" lost the g, and
                   "\x4" its closing quote. */
                p++;
                if (!isxdigit((unsigned char)*p)) return -1;
                int val = 0;
                for (int k = 0; k < 2 && isxdigit((unsigned char)*p); k++, p++)
                    val = val * 16 + (isdigit((unsigned char)*p) ? *p - '0'
                                      : (tolower((unsigned char)*p) - 'a' + 10));
                byte = (uint8_t)val;
            } else {
                switch (*p) {
                    case 'a': byte = '\a'; break;  // alert/bell
                    case 'b': byte = '\b'; break;  // backspace
                    case 'f': byte = '\f'; break;  // form feed
                    case 'n': byte = '\n'; break;  // newline
                    case 'r': byte = '\r'; break;  // carriage return
                    case 't': byte = '\t'; break;  // tab
                    case 'v': byte = '\v'; break;  // vertical tab
                    case '\\': byte = '\\'; break;
                    case '"': byte = '"'; break;
                    default:
                        byte = *p; // Unknown escape, use literal
                        break;
                }
                p++;
            }
        } else {
            byte = *p++;
        }
        
        // Emit the byte
        ensure_instruction_capacity(as, 1);
        as->instructions[as->num_instructions].instruction = byte | 0x80000000;
        as->instructions[as->num_instructions].address = as->current_addr;
        as->instructions[as->num_instructions].section = as->current_section;
        as->instructions[as->num_instructions].is_data_byte = true;
        as->num_instructions++;
        as->current_addr++;
        bump_size(as, as->current_section, 1);
        bytes_emitted++;
    }
    
    if (*p != '"') return -1; // Unterminated string
    
    return bytes_emitted;
}

static uint32_t encode_r(uint32_t op, int rd, int rs1, int rs2) {
    return op | (rd << 7) | (rs1 << 15) | (rs2 << 20);
}

/* Immediates that do not fit their field.  They were a warning, and the
   instruction was assembled with the value cut to the field: addi 2048
   became addi -2048, with the exit status 0.  Now each is an error,
   counted here; the line is named, and the assembler fails. */
static int imm_errors;

static uint32_t encode_i(uint32_t op, int rd, int rs1, int imm) {
    int is_zero_extended =
        (op == 0x11) || /* ori */
        (op == 0x12) || /* andi */
        (op == 0x1E) || /* xori */
        (op == 0x17);   /* sltiu */
    int is_shift = op == 0x13 || op == 0x14 || op == 0x15;

    if (is_shift) {
        if (imm < 0 || imm > 31) {
            fprintf(stderr, "Error: shift amount %d is not 0 to 31\n", imm);
            imm_errors++;
        }
    } else if (is_zero_extended) {
        if (imm < 0 || imm > 4095) {
            fprintf(stderr,
                    "Error: immediate %d (0x%X) is not 0 to 4095 (12 bits, zero-extended)\n",
                    imm, imm);
            imm_errors++;
        }
    } else {
        if (imm < -2048 || imm > 2047) {
            fprintf(stderr,
                    "Error: immediate %d (0x%X) is not -2048 to 2047 (12 bits, signed)\n",
                    imm, imm);
            imm_errors++;
        }
    }
    return op | (rd << 7) | (rs1 << 15) | ((imm & 0xFFF) << 20);
}

static uint32_t encode_s(uint32_t op, int rs1, int rs2, int imm) {
    if (imm < -2048 || imm > 2047) {
        fprintf(stderr, "Error: offset %d (0x%X) is not -2048 to 2047 (12 bits, signed)\n",
                imm, imm);
        imm_errors++;
    }
    int imm_11_5 = (imm >> 5) & 0x7F;
    int imm_4_0 = imm & 0x1F;
    return op | (imm_4_0 << 7) | (rs1 << 15) | (rs2 << 20) | (imm_11_5 << 25);
}

// %hi/%pcrel_hi produce a 20-bit upper value that only fits the U-type LUI/AUIPC
// immediate; on a 12-bit I/S-type operand there is no relocation that patches
// just the immediate, so the emitter would silently fall back to REL_32 and the
// linker would overwrite the entire instruction word. Reject it explicitly.
static bool reject_hi_on_imm12(const expr_result_t *res, const char *mnemonic) {
    if (res->is_hi || res->is_pcrel_hi) {
        fprintf(stderr,
                "Error: %%hi/%%pcrel_hi does not fit a 12-bit immediate (use %%lo, or LUI/AUIPC) in '%s'\n",
                mnemonic);
        return true;
    }
    return false;
}

static uint32_t encode_b(uint32_t op, int rs1, int rs2, int imm) {
    int imm_12 = (imm >> 12) & 1;
    int imm_11 = (imm >> 11) & 1;
    int imm_10_5 = (imm >> 5) & 0x3F;
    int imm_4_1 = (imm >> 1) & 0xF;
    
    return op | (imm_11 << 7) | (imm_4_1 << 8) | 
           (rs1 << 15) | (rs2 << 20) | 
           (imm_10_5 << 25) | (imm_12 << 31);
}

static uint32_t encode_u(uint32_t op, int rd, int imm) {
    // LUI loads a 20-bit immediate into bits [31:12]
    // This is the RISC-V standard U-format encoding
    // The immediate value should already be the 20-bit value to load
    return op | (rd << 7) | ((imm & 0xFFFFF) << 12);
}

static uint32_t encode_j(uint32_t op, int rd, int imm) {
    int imm_20 = (imm >> 20) & 1;
    int imm_19_12 = (imm >> 12) & 0xFF;
    int imm_11 = (imm >> 11) & 1;
    int imm_10_1 = (imm >> 1) & 0x3FF;

    return op | (rd << 7) | (imm_19_12 << 12) |
           (imm_11 << 20) | (imm_10_1 << 21) | (imm_20 << 31);
}

// Immediate bits for the two PC-relative formats, matching encode_b/encode_j
// above: B puts imm[11] at 7, imm[4:1] at 8-11, imm[10:5] at 25-30, imm[12]
// at 31; J puts imm[19:12] at 12-19, imm[11] at 20, imm[10:1] at 21-30,
// imm[20] at 31.
#define B_IMM_MASK 0xFE000F80u
#define J_IMM_MASK 0xFFFFF000u

static int32_t decode_b_imm(uint32_t ins) {
    int32_t imm = (int32_t)((((ins >> 7)  & 1u)    << 11) |
                            (((ins >> 8)  & 0xFu)  << 1)  |
                            (((ins >> 25) & 0x3Fu) << 5)  |
                            (((ins >> 31) & 1u)    << 12));
    if (imm & 0x1000) imm |= ~0x1FFF;   // sign-extend from bit 12
    return imm;
}

static int32_t decode_j_imm(uint32_t ins) {
    int32_t imm = (int32_t)((((ins >> 12) & 0xFFu)  << 12) |
                            (((ins >> 20) & 1u)     << 11) |
                            (((ins >> 21) & 0x3FFu) << 1)  |
                            (((ins >> 31) & 1u)     << 20));
    if (imm & 0x100000) imm |= ~0x1FFFFF;   // sign-extend from bit 20
    return imm;
}

// ============================================================================
// Branch relaxation
//
// A conditional branch reaches only +/-4096 bytes. When a bcond targets a
// local label further away than that, rewrite
//
//     beq  rs1, rs2, far          bne  rs1, rs2, .+8   (condition inverted)
//                            ->   jal  r0, far         (+/-1MB reach)
//
// The six bcond opcodes (0x48-0x4D) pair up so that inverting a condition is
// a flip of opcode bit 0: beq/bne, blt/bge, bltu/bgeu.
//
// This is the one place the assembler rewrites the program instead of
// encoding it verbatim: the inserted word shifts every later code address,
// so labels, relocations and diff fixups are shifted with it, and the shift
// can push *other* branches out of range - hence iteration to a fixed point
// (each branch relaxes at most once, so it terminates). --no-relax restores
// the old refuse-and-error behavior.
//
// Branches to undefined (external) symbols are left to the linker's range
// check, as before: their distance is unknown here.
// ============================================================================

static bool relax_branches(assembler_t *as) {
    bool changed = true;
    while (changed) {
        changed = false;
        for (int i = 0; i < as->num_instructions; i++) {
            instruction_t *br = &as->instructions[i];
            if (br->is_data_byte || br->section != SECTION_CODE) continue;
            if (!br->has_label_ref) continue;
            if (br->opcode < 0x48 || br->opcode > 0x4D) continue;

            int li = find_label_index(as, br->label_ref);
            if (li < 0) continue;   // external symbol: linker range-checks
            label_t *lab = &as->labels[li];
            if (!lab->is_defined || lab->is_absolute ||
                lab->section != SECTION_CODE) continue;

            int32_t offset = (int32_t)(lab->address - (br->address + 4));
            if (offset >= -4096 && offset <= 4094) continue;

            uint32_t ins_addr = br->address + 4;

            // Growing code inside an already-emitted FDE would invalidate
            // its baked pc_range/advance_loc bytes. Only llc emits CFI, and
            // llc pre-relaxes its branches, so this should never fire.
            for (int r = 0; r < as->num_cfi_ranges; r++) {
                if (ins_addr > as->cfi_range_start[r] &&
                    ins_addr <= as->cfi_range_end[r]) {
                    fprintf(stderr, "Error: branch at 0x%08X to '%s' (%d bytes away) is out of range,\n"
                                    "       but relaxing it would grow a .cfi_startproc/.cfi_endproc region\n"
                                    "       whose FDE is already emitted. Relax the branch in the producer.\n",
                            br->address, br->label_ref, offset);
                    return false;
                }
            }
            // Alignment padding stronger than one word is already
            // materialized; a 4-byte insertion below it would break it.
            if (as->code_has_strict_align && ins_addr <= as->code_strict_align_max) {
                fprintf(stderr, "Error: branch at 0x%08X to '%s' (%d bytes away) is out of range,\n"
                                "       but relaxing it would break a later .align/.p2align stronger\n"
                                "       than 4 bytes in the code section.\n",
                        br->address, br->label_ref, offset);
                return false;
            }

            // Invert the condition and hop over the new jal: the branch
            // target is PC+8, encoded relative to PC+4.
            const char *target = br->label_ref;
            br->opcode ^= 1;
            br->instruction = ((br->instruction ^ 1) & 0x01FFF07F) |
                              (encode_b(0, 0, 0, 4) & 0xFE000F80);
            br->has_label_ref = false;

            // A NUMERIC (non-label) PC-relative displacement is baked into
            // the encoding at parse time, so none of the shifts below touch
            // it. If the insertion point falls between such an instruction
            // and its target, the displacement itself has to move by four --
            // otherwise the branch silently lands four bytes off. Computed
            // with pre-shift addresses, so this must run before the loops
            // that move them.
            //
            // The branch being relaxed (index i) is excluded: its encoding
            // was just rewritten to hop the jal that is about to be
            // inserted, and is already correct for the post-insertion layout.
            for (int j = 0; j < as->num_instructions; j++) {
                if (j == i) continue;
                instruction_t *p = &as->instructions[j];
                if (p->is_data_byte || p->section != SECTION_CODE) continue;
                if (p->has_label_ref) continue;

                int32_t d;
                bool is_b;
                if (p->opcode >= 0x48 && p->opcode <= 0x4D) {
                    d = decode_b_imm(p->instruction); is_b = true;
                } else if (p->opcode == 0x40) {
                    d = decode_j_imm(p->instruction); is_b = false;
                } else {
                    continue;
                }

                // The two formats do NOT share a base: a conditional branch
                // targets PC+4+imm (emulator: next_pc += imm, next_pc = pc+4)
                // while JAL targets PC+imm (next_pc = pc + imm).
                uint32_t a     = p->address;
                uint32_t base  = is_b ? a + 4u : a;
                uint32_t t     = base + (uint32_t)d;
                uint32_t a2    = a + (a >= ins_addr ? 4u : 0u);
                uint32_t base2 = is_b ? a2 + 4u : a2;
                uint32_t t2    = t + (t >= ins_addr ? 4u : 0u);
                int32_t  d2    = (int32_t)(t2 - base2);
                if (d2 == d) continue;

                if (is_b && (d2 < -4096 || d2 > 4094)) {
                    fprintf(stderr, "Error: relaxation pushed the numeric branch at 0x%08X\n"
                                    "       out of range (%d bytes). Use a label.\n",
                            p->address, d2);
                    return false;
                }
                if (!is_b && (d2 < -1048576 || d2 > 1048574)) {
                    fprintf(stderr, "Error: relaxation pushed the numeric jump at 0x%08X\n"
                                    "       out of range (%d bytes). Use a label.\n",
                            p->address, d2);
                    return false;
                }

                if (is_b) {
                    p->instruction = (p->instruction & ~B_IMM_MASK) |
                                     (encode_b(0, 0, 0, d2) & B_IMM_MASK);
                } else {
                    p->instruction = (p->instruction & ~J_IMM_MASK) |
                                     (encode_j(0, 0, d2) & J_IMM_MASK);
                }
            }

            // Shift everything in the code section at or past the insertion
            // point. .equ/.set constants (is_absolute) are not addresses.
            for (int j = 0; j < as->num_instructions; j++) {
                instruction_t *p = &as->instructions[j];
                if (p->section == SECTION_CODE && p->address >= ins_addr)
                    p->address += 4;
            }
            for (int j = 0; j < as->num_labels; j++) {
                label_t *l = &as->labels[j];
                if (l->is_defined && !l->is_absolute &&
                    l->section == SECTION_CODE && l->address >= ins_addr)
                    l->address += 4;
            }
            for (int j = 0; j < as->num_relocations; j++) {
                if (as->relocations[j].section == SECTION_CODE &&
                    as->relocations[j].offset >= ins_addr)
                    as->relocations[j].offset += 4;
            }
            for (int j = 0; j < as->num_label_diffs; j++) {
                if (as->label_diffs[j].instruction_index > i)
                    as->label_diffs[j].instruction_index++;
            }
            for (int j = 0; j < as->num_uleb_diffs; j++) {
                if (as->uleb_diffs[j].instruction_index > i)
                    as->uleb_diffs[j].instruction_index++;
            }
            for (int r = 0; r < as->num_cfi_ranges; r++) {
                if (as->cfi_range_start[r] >= ins_addr) as->cfi_range_start[r] += 4;
                if (as->cfi_range_end[r] >= ins_addr) as->cfi_range_end[r] += 4;
            }
            as->code_size += 4;

            // Insert `jal r0, target` right behind the branch.
            ensure_instruction_capacity(as, 1);   // may move the array
            memmove(&as->instructions[i + 2], &as->instructions[i + 1],
                    (size_t)(as->num_instructions - (i + 1)) * sizeof(instruction_t));
            instruction_t *jal = &as->instructions[i + 1];
            memset(jal, 0, sizeof(*jal));
            jal->opcode = 0x40;
            jal->instruction = encode_j(0x40, 0, 0);
            jal->address = ins_addr;
            jal->section = SECTION_CODE;
            jal->has_label_ref = true;
            jal->label_ref = sym_intern(target);
            as->num_instructions++;

            changed = true;
        }
    }
    return true;
}

// A bare symbol name, not a number or an expression.
static bool is_symbol_name(const char *t) {
    if (!(isalpha((unsigned char)t[0]) || t[0] == '_' || t[0] == '.' || t[0] == '$'))
        return false;
    for (const char *p = t; *p; p++)
        if (!(isalnum((unsigned char)*p) || *p == '_' || *p == '.' || *p == '$'))
            return false;
    return true;
}

static bool add_alias(assembler_t *as, const char *name, const char *target) {
    if (as->num_aliases == as->aliases_cap) {
        int cap = as->aliases_cap ? as->aliases_cap * 2 : 16;
        void *p = realloc(as->aliases, (size_t)cap * sizeof(*as->aliases));
        if (!p) { fprintf(stderr, "Error: out of memory\n"); return false; }
        as->aliases = p;
        as->aliases_cap = cap;
    }
    as->aliases[as->num_aliases].name = sym_intern(name);
    as->aliases[as->num_aliases].target = sym_intern(target);
    as->num_aliases++;
    return true;
}

// Give each alias its target's address and section.  The target must be
// defined in this file (an alias of an external symbol has no address to
// take); chains resolve in order, so "a = b" may follow "b = c".
static bool resolve_aliases(assembler_t *as) {
    for (int pass = 0; pass < as->num_aliases + 1; pass++) {
        bool progress = false, pending = false;
        for (int i = 0; i < as->num_aliases; i++) {
            label_t *t = find_label(as, as->aliases[i].target);
            label_t *a = find_label(as, as->aliases[i].name);
            if (a && a->is_defined) continue;
            if (!t || !t->is_defined) { pending = true; continue; }
            uint32_t addr = t->address;
            section_t sec = t->section;
            bool abs = t->is_absolute;
            if (!a) {
                add_label(as, as->aliases[i].name, addr);
                a = find_label(as, as->aliases[i].name);
            }
            a->address = addr;
            a->section = sec;
            a->is_absolute = abs;
            a->is_defined = true;
            progress = true;
        }
        if (!pending) return true;
        if (!progress) break;
    }
    for (int i = 0; i < as->num_aliases; i++) {
        label_t *a = find_label(as, as->aliases[i].name);
        if (!a || !a->is_defined) {
            fprintf(stderr, "Error: alias '%s' of '%s', which is not defined here\n",
                    as->aliases[i].name, as->aliases[i].target);
            return false;
        }
    }
    return true;
}

static bool assemble_line(assembler_t *as, char *line) {
    bool in_quotes = false;
    char *colon = NULL;
    char *comment = NULL;

    // Single pass to find comment start and label separator while respecting strings
    for (char *p = line; *p; p++) {
        if (*p == '\\' && *(p+1)) {
            p++; // Skip escaped character
            continue;
        }
        if (*p == '"') {
            in_quotes = !in_quotes;
        } else if (!in_quotes) {
            if (*p == '#' && !comment) {
                comment = p;
            } else if (*p == ':' && !colon && !comment) {
                // First colon outside quotes and before any comment is the label separator
                colon = p;
            }
        }
    }

    if (comment) *comment = '\0';
    
    if (colon) {
        *colon = '\0';
        char *label_name = trim(line);
        
        // Check if label already exists (e.g., from .global)
        label_t *existing = find_label(as, label_name);
        if (existing) {
            // A second definition silently rebinds every reference to the
            // later address (this corrupted the Forth dictionary chain
            // when a duplicate head_ms: was added) — make it fatal.
            if (existing->is_defined) {
                fprintf(stderr, "Error: duplicate label definition: '%s'\n",
                        label_name);
                exit(1);
            }
            existing->address = as->current_addr;
            existing->section = as->current_section;
            existing->is_defined = true;
        } else {
            add_label(as, label_name, as->current_addr);
        }
        
        line = colon + 1;
    }
    
    line = trim(line);
    if (strlen(line) == 0) return true;
    
    char **tokens;
    int num_tokens = tokenize(line, &tokens);
    if (num_tokens == 0) return true;

    // "name = target": tokens[0] is a symbol here, so this comes before the
    // mnemonic is lowercased.  A number on the right is a constant (.set).
    if (num_tokens == 3 && strcmp(tokens[1], "=") == 0) {
        if (is_symbol_name(tokens[2]))
            return add_alias(as, tokens[0], tokens[2]);
        label_t *label = find_label(as, tokens[0]);
        if (!label) {
            add_label(as, tokens[0], (uint32_t)parse_immediate(tokens[2]));
            label = &as->labels[as->num_labels - 1];
        } else {
            label->address = (uint32_t)parse_immediate(tokens[2]);
        }
        label->is_defined = true;
        label->is_absolute = true;
        return true;
    }
    
    // Lowercase only mnemonic/directive (tokens[0]); keep operand/symbol case
    for (char *pp = tokens[0]; *pp; ++pp) *pp = (char)tolower((unsigned char)*pp);
    
    // Expand convenient branch aliases that the LLVM backend emits but the
    // hardware still implements via the original BLT/BGE encodings.
    bool swap_branch_regs = false;
    if (!strcmp(tokens[0], "bgt") || !strcmp(tokens[0], "ble") ||
        !strcmp(tokens[0], "bgtu") || !strcmp(tokens[0], "bleu")) {
        if (num_tokens < 4) {
            fprintf(stderr, "Assembler error: %s requires two registers and a target\n",
                    tokens[0]);
            return false;
        }

        // Swap the register operands so we can reuse the existing encoding
        // (the pointers: a token's room in the pool is its own length).
        char *tmp = tokens[1];
        tokens[1] = tokens[2];
        tokens[2] = tmp;
        swap_branch_regs = true;

        if (!strcmp(tokens[0], "bgt")) {
            strcpy(tokens[0], "blt");
        } else if (!strcmp(tokens[0], "ble")) {
            strcpy(tokens[0], "bge");
        } else if (!strcmp(tokens[0], "bgtu")) {
            strcpy(tokens[0], "bltu");
        } else {
            strcpy(tokens[0], "bgeu");
        }
    }

    // Handle directives
    if (tokens[0][0] == '.') {
        if (strcmp(tokens[0], ".data") == 0) {
            // Switch to data section
            as->current_section = SECTION_DATA;
            // In object mode, sections are always relative (start at 0)
            // In executable mode, data section starts at absolute address
            if (as->generate_object) {
                as->current_addr = as->data_size;
            } else {
                // Update current address to data section if this is the first time
                if (as->data_size == 0) {
                    as->current_addr = as->data_start_addr;
                }
            }
            return true;
        } else if (strcmp(tokens[0], ".text") == 0 || strcmp(tokens[0], ".code") == 0) {
            // Switch to code section
            as->current_section = SECTION_CODE;
            // Reset to code address
            as->current_addr = as->code_size;
            return true;
        } else if (strcmp(tokens[0], ".bss") == 0) {
            // Switch to BSS section (uninitialized data)
            as->current_section = SECTION_BSS;
            as->current_addr = as->bss_size;
            return true;
        } else if (strcmp(tokens[0], ".rodata") == 0) {
            // Switch to read-only data section
            as->current_section = SECTION_RODATA;
            as->current_addr = as->rodata_size;
            return true;
        } else if (strcmp(tokens[0], ".section") == 0) {
            // Handle .section directive with arguments
            // Supports both LLVM-style (.rodata.str1.1) and FPC-style (.data.n_SYMBOL)
            if (num_tokens > 1) {
                // clang quotes a name it cannot write bare -- a function's
                // own section whose mangled name has a $ in it (a lambda,
                // ".text._Z...$_0...").  Unquote it before matching: the
                // quoted form matched nothing and fell through unreported,
                // leaving the function in the section before it (libc++'s
                // call_once proxy landed in .gcc_except_table).
                size_t tl = strlen(tokens[1]);
                if (tl >= 2 && tokens[1][0] == '"' && tokens[1][tl - 1] == '"') {
                    memmove(tokens[1], tokens[1] + 1, tl - 2);
                    tokens[1][tl - 2] = '\0';
                }
                if (strncmp(tokens[1], ".text", 5) == 0) {
                    as->current_section = SECTION_CODE;
                    as->current_addr = as->code_size;
                    return true;
                }
                if (strncmp(tokens[1], ".rodata", 7) == 0) {
                    as->current_section = SECTION_RODATA;
                    as->current_addr = as->rodata_size;
                    return true;
                }
                if (strncmp(tokens[1], ".data", 5) == 0) {
                    as->current_section = SECTION_DATA;
                    as->current_addr = as->data_size;
                    return true;
                }
                if (strncmp(tokens[1], ".bss", 4) == 0) {
                    as->current_section = SECTION_BSS;
                    as->current_addr = as->bss_size;
                    return true;
                }
                if (strncmp(tokens[1], ".init_array", 11) == 0) {
                    as->current_section = SECTION_INIT_ARRAY;
                    as->current_addr = as->init_array_size;
                    return true;
                }
                if (strncmp(tokens[1], ".gcc_except_table", 17) == 0) {
                    as->current_section = SECTION_EXCEPT_TABLE;
                    as->current_addr = as->except_table_size;
                    return true;
                }
                if (strncmp(tokens[1], ".eh_frame", 9) == 0) {
                    // .eh_frame is normally built from CFI directives,
                    // but allow explicit section for edge cases
                    as->current_section = SECTION_EH_FRAME;
                    as->current_addr = as->eh_frame_data_size;
                    return true;
                }
                if (strncmp(tokens[1], ".fpc", 4) == 0) {
                    as->current_section = SECTION_RODATA;
                    as->current_addr = as->rodata_size;
                    return true;
                }
                if (strncmp(tokens[1], ".debug", 6) == 0) {
                    // Debug sections go to rodata (non-writable)
                    as->current_section = SECTION_RODATA;
                    as->current_addr = as->rodata_size;
                    return true;
                }
                // .note.GNU-stack and the like: empty markers, which the
                // assembler has always let pass without switching sections
                if (strncmp(tokens[1], ".note", 5) == 0) return true;
                // Reject unrecognized sections instead of silently ignoring
                // (any name: one that matched nothing used to pass silently
                // unless it began with a dot)
                {
                    fprintf(stderr, "Error: Unrecognized section '%s'\n", tokens[1]);
                    fprintf(stderr, "  Known sections: .text*, .data*, .bss*, .rodata*, .init_array*, .fpc*, .debug*\n");
                    return false;
                }
            }
            return true;
        } else if (strcmp(tokens[0], ".local") == 0) {
            // .local NAME - the symbol stays file-local even if a later
            // .comm defines it (the GAS static-BSS idiom llc emits).
            if (num_tokens > 1) {
                label_t *label = find_label(as, tokens[1]);
                if (!label) {
                    add_label(as, tokens[1], 0);
                    label = &as->labels[as->num_labels - 1];
                    label->is_defined = false;
                }
                label->force_local = true;
                label->is_global = false;
            }
            return true;
        } else if (strcmp(tokens[0], ".hidden") == 0) {
            // .hidden NAME: recorded on the symbol (S32O_SYM_HIDDEN) for a
            // partial link to localize; it does not make NAME global, and a
            // final link treats it as any other global.
            for (int i = 1; i < num_tokens; i++) {
                label_t *label = find_label(as, tokens[i]);
                if (!label) {
                    add_label(as, tokens[i], 0);
                    label = &as->labels[as->num_labels - 1];
                    label->is_defined = false;
                }
                label->is_hidden = true;
            }
            return true;
        } else if (strcmp(tokens[0], ".global") == 0 || strcmp(tokens[0], ".globl") == 0 ||
                   strcmp(tokens[0], ".weak") == 0) {
            // Mark symbol as global; .weak also weak.  .weak used to be
            // ignored, which left every weak definition LOCAL: an inline
            // function or template instantiation another file needed (libc++
            // exports its explicit instantiations weak) could not be found.
            bool weak = strcmp(tokens[0], ".weak") == 0;
            if (num_tokens > 1) {
                label_t *label = find_label(as, tokens[1]);
                if (label) {
                    label->is_global = true;
                    if (weak) label->is_weak = true;
                } else {
                    // Create placeholder for forward reference
                    add_label(as, tokens[1], 0);
                    as->labels[as->num_labels - 1].is_global = true;
                    as->labels[as->num_labels - 1].is_weak = weak;
                    as->labels[as->num_labels - 1].is_defined = false;
                }
            }
            return true;
        } else if ((strcmp(tokens[0], ".word") == 0 || strcmp(tokens[0], ".long") == 0) && num_tokens > 1) {
            // .word/.long - emit 32-bit words (numbers, symbols → REL_32, or label diffs)
            for (int i = 1; i < num_tokens; i++) {
                expr_result_t res = {0};
                if (!parse_expression_all(tokens[i], &res)) {
                    fprintf(stderr, ".word: failed to parse expression '%s'\n", tokens[i]);
                    return false;
                }
                if (res.has_symbol && res.has_minus_symbol) {
                    // Label difference: sym - minus_sym + val
                    // Store placeholder, resolve after all labels defined
                    DARR_PUSH(as->label_diffs, as->num_label_diffs, as->label_diffs_cap, label_diff_t);
                    ensure_instruction_capacity(as, 1);
                    int idx = as->num_instructions;
                    as->instructions[idx].instruction = 0;  // placeholder
                    as->instructions[idx].address = as->current_addr;
                    as->instructions[idx].section = as->current_section;
                    as->instructions[idx].is_data_byte = false;
                    as->num_instructions++;
                    as->label_diffs[as->num_label_diffs].plus_symbol = sym_intern(res.symbol);
                    as->label_diffs[as->num_label_diffs].minus_symbol = sym_intern(res.minus_symbol);
                    as->label_diffs[as->num_label_diffs].addend = res.val;
                    as->label_diffs[as->num_label_diffs].instruction_index = idx;
                    as->num_label_diffs++;
                } else if (res.has_symbol) {
                    if (res.is_hi || res.is_lo) {
                        fprintf(stderr, ".word %%hi/%%lo not supported here; use plain symbol or split words\n");
                        return false;
                    }
                    // placeholder + relocation
                    ensure_instruction_capacity(as, 1);
                    as->instructions[as->num_instructions].instruction = 0;
                    as->instructions[as->num_instructions].address = as->current_addr;
                    as->instructions[as->num_instructions].section = as->current_section;
                    as->instructions[as->num_instructions].is_data_byte = false;
                    as->num_instructions++;
                    add_relocation(as, as->current_addr, res.symbol, S32O_REL_32, res.val, as->current_section);
                    if (getenv("DEBUG_RELOC")) {
                        fprintf(stderr, "Added REL_32 relocation for symbol '%s' at offset 0x%x in section %d\n",
                                res.symbol, as->current_addr, as->current_section);
                    }
                } else {
                    ensure_instruction_capacity(as, 1);
                    as->instructions[as->num_instructions].instruction = (uint32_t)res.val;
                    as->instructions[as->num_instructions].address = as->current_addr;
                    as->instructions[as->num_instructions].section = as->current_section;
                    as->instructions[as->num_instructions].is_data_byte = false;
                    as->num_instructions++;
                }
                as->current_addr += 4;
                bump_size(as, as->current_section, 4);
            }
            return true;
        } else if ((strcmp(tokens[0], ".half") == 0 || strcmp(tokens[0], ".short") == 0) && num_tokens > 1) {
            // .half - emit 16-bit halfwords
            for (int i = 1; i < num_tokens; i++) {
                int hval;
                if (!parse_data_immediate(tokens[i], ".half", &hval)) return false;
                if (hval < -32768 || hval > 65535) {
                    fprintf(stderr, ".half: %d does not fit a halfword (-32768 to 65535)\n", hval);
                    return false;
                }
                uint16_t value = (uint16_t)hval;
                // Store as two bytes in little-endian order
                ensure_instruction_capacity(as, 2);
                as->instructions[as->num_instructions].instruction = (value & 0xFF) | 0x80000000;
                as->instructions[as->num_instructions].address = as->current_addr;
                as->instructions[as->num_instructions].section = as->current_section;
                as->instructions[as->num_instructions].is_data_byte = true;
                as->num_instructions++;
                as->current_addr += 1;
                
                as->instructions[as->num_instructions].instruction = ((value >> 8) & 0xFF) | 0x80000000;
                as->instructions[as->num_instructions].address = as->current_addr;
                as->instructions[as->num_instructions].section = as->current_section;
                as->instructions[as->num_instructions].is_data_byte = true;
                as->num_instructions++;
                as->current_addr += 1;
                
                bump_size(as, as->current_section, 2);
            }
            return true;
        } else if (strcmp(tokens[0], ".p2align") == 0) {
            // .p2align P[,fill[,max]] - align to 2^P boundary (GAS semantics).
            // This is the directive LLVM emits; ignoring it leaves word data
            // unaligned after byte-packed strings in the same section.
            int align_power = 2;
            if (num_tokens > 1) {
                align_power = parse_immediate(tokens[1]);
            }
            if (align_power < 0 || align_power > 12) {
                fprintf(stderr, "Error: .p2align power %d out of range (0-12)\n", align_power);
                return false;
            }
            int fill_byte = 0;
            if (num_tokens > 2 && tokens[2][0] != '\0') {
                fill_byte = parse_immediate(tokens[2]);
            }
            int max_padding = -1;  // no limit
            if (num_tokens > 3) {
                max_padding = parse_immediate(tokens[3]);
            }
            int align_bytes = 1 << align_power;
            int align_mask = align_bytes - 1;
            int padding = 0;
            if (as->current_addr & align_mask) {
                padding = align_bytes - (int)(as->current_addr & (uint32_t)align_mask);
            }
            // GAS: if more than max bytes would be needed, do not align at all.
            bool align_suppressed = false;
            if (max_padding >= 0 && padding > max_padding) {
                padding = 0;
                align_suppressed = true;
            }
            if (!align_suppressed)
                note_section_align(as, (uint32_t)align_bytes);
            if (!align_suppressed && align_bytes > 4 &&
                as->current_section == SECTION_CODE) {
                uint32_t here = as->current_addr + (uint32_t)padding;
                if (!as->code_has_strict_align || here > as->code_strict_align_max)
                    as->code_strict_align_max = here;
                as->code_has_strict_align = true;
            }
            ensure_instruction_capacity(as, padding);
            for (int p = 0; p < padding; p++) {
                as->instructions[as->num_instructions].instruction = ((uint32_t)fill_byte & 0xFFu) | 0x80000000;
                as->instructions[as->num_instructions].address = as->current_addr;
                as->instructions[as->num_instructions].section = as->current_section;
                as->instructions[as->num_instructions].is_data_byte = true;
                as->num_instructions++;
                as->current_addr += 1;
                bump_size(as, as->current_section, 1);
            }
            return true;
        } else if (strcmp(tokens[0], ".balign") == 0) {
            // .balign N[,fill] - align to N-byte boundary (N is byte count)
            int align_bytes = 4;  // Default to word alignment
            if (num_tokens > 1) {
                align_bytes = parse_immediate(tokens[1]);
            }
            // Require a sane power-of-two byte count; a huge or negative value
            // yields a bogus mask and multi-GB padding.
            if (align_bytes <= 0 || align_bytes > 4096 ||
                (align_bytes & (align_bytes - 1)) != 0) {
                fprintf(stderr, "Error: .balign %d must be a power of two in 1-4096\n", align_bytes);
                return false;
            }
            int fill_byte = 0;
            if (num_tokens > 2) {
                fill_byte = parse_immediate(tokens[2]);
            }
            int align_mask = align_bytes - 1;

            // Calculate padding needed
            int padding = 0;
            if (as->current_addr & align_mask) {
                padding = align_bytes - (as->current_addr & align_mask);
            }

            note_section_align(as, (uint32_t)align_bytes);
            if (align_bytes > 4 && as->current_section == SECTION_CODE) {
                uint32_t here = as->current_addr + (uint32_t)padding;
                if (!as->code_has_strict_align || here > as->code_strict_align_max)
                    as->code_strict_align_max = here;
                as->code_has_strict_align = true;
            }

            // Add padding bytes
            ensure_instruction_capacity(as, padding);
            for (int p = 0; p < padding; p++) {
                as->instructions[as->num_instructions].instruction = (uint32_t)fill_byte | 0x80000000;
                as->instructions[as->num_instructions].address = as->current_addr;
                as->instructions[as->num_instructions].section = as->current_section;
                as->instructions[as->num_instructions].is_data_byte = true;
                as->num_instructions++;
                as->current_addr += 1;
                bump_size(as, as->current_section, 1);
            }
            return true;
        } else if (strcmp(tokens[0], ".align") == 0) {
            // .align N - align to 2^N boundary (default 2 = word alignment)
            int align_power = 2;  // Default to word alignment
            if (num_tokens > 1) {
                align_power = parse_immediate(tokens[1]);
            }
            // Bound the shift: 1 << align_power is undefined for power >= 31 or
            // negative, and a large power yields multi-GB padding.
            if (align_power < 0 || align_power > 12) {
                fprintf(stderr, "Error: .align power %d out of range (0-12)\n", align_power);
                return false;
            }
            int align_bytes = 1 << align_power;
            int align_mask = align_bytes - 1;

            // Calculate padding needed
            int padding = 0;
            if (as->current_addr & align_mask) {
                padding = align_bytes - (as->current_addr & align_mask);
            }

            note_section_align(as, (uint32_t)align_bytes);
            if (align_bytes > 4 && as->current_section == SECTION_CODE) {
                uint32_t here = as->current_addr + (uint32_t)padding;
                if (!as->code_has_strict_align || here > as->code_strict_align_max)
                    as->code_strict_align_max = here;
                as->code_has_strict_align = true;
            }

            // Add NOP instructions (0x00000000) or zero bytes as padding
            ensure_instruction_capacity(as, padding);
            for (int p = 0; p < padding; p++) {
                as->instructions[as->num_instructions].instruction = 0x00000000 | 0x80000000;
                as->instructions[as->num_instructions].address = as->current_addr;
                as->instructions[as->num_instructions].section = as->current_section;
                as->instructions[as->num_instructions].is_data_byte = true;
                as->num_instructions++;
                as->current_addr += 1;
                bump_size(as, as->current_section, 1);
            }
            return true;
        } else if (strcmp(tokens[0], ".byte") == 0) {
            // .byte - emit 8-bit bytes (can be numbers or strings)
            for (int i = 1; i < num_tokens; i++) {
                if (tokens[i][0] == '"') {
                    // Process string literal
                    int result = process_string_literal(as, tokens[i]);
                    if (result < 0) {
                        fprintf(stderr, "Invalid string literal: %s\n", tokens[i]);
                        return false;
                    }
                } else {
                    // Process numeric byte
                    int bval;
                    if (!parse_data_immediate(tokens[i], ".byte", &bval)) return false;
                    if (bval < -128 || bval > 255) {
                        fprintf(stderr, ".byte: %d does not fit a byte (-128 to 255)\n", bval);
                        return false;
                    }
                    uint8_t byte = (uint8_t)bval;
                    ensure_instruction_capacity(as, 1);
                    as->instructions[as->num_instructions].instruction = byte | 0x80000000;
                    as->instructions[as->num_instructions].address = as->current_addr;
                    as->instructions[as->num_instructions].section = as->current_section;
                    as->instructions[as->num_instructions].is_data_byte = true;
                    as->num_instructions++;
                    as->current_addr += 1;
                    bump_size(as, as->current_section, 1);
                }
            }
            return true;
        } else if ((strcmp(tokens[0], ".string") == 0 || strcmp(tokens[0], ".asciz") == 0) && num_tokens > 1) {
            // .string/.asciz - each arg is a separate NUL-terminated string
            for (int i = 1; i < num_tokens; i++) {
                if (tokens[i][0] == '"') {
                    int result = process_string_literal(as, tokens[i]);
                    if (result < 0) {
                        fprintf(stderr, "Invalid string literal: %s\n", tokens[i]);
                        return false;
                    }
                    // NUL terminator after each string
                    ensure_instruction_capacity(as, 1);
                    as->instructions[as->num_instructions].instruction = 0x80000000;
                    as->instructions[as->num_instructions].address = as->current_addr;
                    as->instructions[as->num_instructions].section = as->current_section;
                    as->instructions[as->num_instructions].is_data_byte = true;
                    as->num_instructions++;
                    as->current_addr++;
                    bump_size(as, as->current_section, 1);
                } else {
                    fprintf(stderr, ".string expects string literals\n");
                    return false;
                }
            }
            return true;
        } else if (strcmp(tokens[0], ".ascii") == 0 && num_tokens > 1) {
            // Emit string without null terminator
            for (int i = 1; i < num_tokens; i++) {
                if (tokens[i][0] == '"') {
                    int result = process_string_literal(as, tokens[i]);
                    if (result < 0) {
                        fprintf(stderr, "Invalid string literal: %s\n", tokens[i]);
                        return false;
                    }
                } else {
                    fprintf(stderr, ".ascii expects string literals\n");
                    return false;
                }
            }
            return true;
        } else if ((strcmp(tokens[0], ".zero") == 0 || strcmp(tokens[0], ".space") == 0) && num_tokens > 1) {
            // .zero/.space N[, FILL] - N bytes, each FILL (0 when not given).
            // LLVM writes a run of 0xFF as `.zero 8,255`; the fill was
            // ignored, and an initialized -1 came out 0.
            int num_bytes = parse_immediate(tokens[1]);
            if (num_bytes < 0) {
                fprintf(stderr, ".zero/.space requires positive byte count\n");
                return false;
            }
            int fill = num_tokens > 2 ? parse_immediate(tokens[2]) & 0xFF : 0;
            if (num_tokens > 3) {
                fprintf(stderr, ".zero/.space takes a count and a fill byte\n");
                return false;
            }
            if (fill != 0 && as->current_section == SECTION_BSS) {
                fprintf(stderr, ".zero/.space in .bss holds zeros only\n");
                return false;
            }
            ensure_instruction_capacity(as, num_bytes);
            for (int i = 0; i < num_bytes; i++) {
                as->instructions[as->num_instructions].instruction = 0x80000000u | (uint32_t)fill;
                as->instructions[as->num_instructions].address = as->current_addr;
                as->instructions[as->num_instructions].section = as->current_section;
                as->instructions[as->num_instructions].is_data_byte = true;
                as->num_instructions++;
                as->current_addr++;
                bump_size(as, as->current_section, 1);
            }
            return true;
        } else if (strcmp(tokens[0], ".quad") == 0 && num_tokens > 1) {
            // .quad - emit 64-bit values (as two 32-bit words, little-endian)
            for (int i = 1; i < num_tokens; i++) {
                /* A number, -2^63 to 2^64-1, in any base, or a constant
                   expression.  It read hex and decimal only (`.quad 017`
                   was 17), stopped at the first stray character, wrote a
                   symbol as 0 with no relocation, and saturated a value too
                   wide. */
                int64_t value = 0;
                const char *t = tokens[i];
                char *end;
                errno = 0;
                if (t[0] == '-') value = strtoll(t, &end, 0);
                else value = (int64_t)strtoull(t[0] == '+' ? t + 1 : t, &end, 0);
                if (end == t || *end != '\0') {
                    expr_result_t res;
                    label_t *k = NULL;
                    if (!parse_expression_all(t, &res) || res.has_minus_symbol ||
                        (res.has_symbol && !((k = find_label(as, res.symbol)) && k->is_defined &&
                                             k->is_absolute))) {
                        fprintf(stderr, ".quad: '%s' is not a number or a constant expression\n", t);
                        return false;
                    }
                    value = (int32_t)(res.val + (k ? (int32_t)k->address : 0));
                } else if (errno == ERANGE) {
                    fprintf(stderr, ".quad: %s does not fit 64 bits\n", t);
                    return false;
                }
                
                // Low 32 bits
                ensure_instruction_capacity(as, 2);
                as->instructions[as->num_instructions].instruction = (uint32_t)(value & 0xFFFFFFFF);
                as->instructions[as->num_instructions].address = as->current_addr;
                as->instructions[as->num_instructions].section = as->current_section;
                as->instructions[as->num_instructions].is_data_byte = false;
                as->num_instructions++;
                as->current_addr += 4;
                bump_size(as, as->current_section, 4);
                
                // High 32 bits
                as->instructions[as->num_instructions].instruction = (uint32_t)((value >> 32) & 0xFFFFFFFF);
                as->instructions[as->num_instructions].address = as->current_addr;
                as->instructions[as->num_instructions].section = as->current_section;
                as->instructions[as->num_instructions].is_data_byte = false;
                as->num_instructions++;
                as->current_addr += 4;
                bump_size(as, as->current_section, 4);
            }
            return true;
        } else if ((strcmp(tokens[0], ".uleb128") == 0 || strcmp(tokens[0], ".sleb128") == 0) && num_tokens > 1) {
            // .uleb128/.sleb128 - emit LEB128-encoded value (used in .gcc_except_table)
            bool is_signed = (strcmp(tokens[0], ".sleb128") == 0);
            expr_result_t res = {0};
            if (!parse_expression_all(tokens[1], &res)) {
                fprintf(stderr, "%s: failed to parse expression '%s'\n", tokens[0], tokens[1]);
                return false;
            }

            if (res.has_symbol && res.has_minus_symbol) {
                // Label difference: try to resolve now
                int plus_idx = find_label_index(as, res.symbol);
                int minus_idx = find_label_index(as, res.minus_symbol);
                bool resolved = false;

                if (plus_idx >= 0 && as->labels[plus_idx].is_defined &&
                    minus_idx >= 0 && as->labels[minus_idx].is_defined &&
                    as->labels[plus_idx].section == as->labels[minus_idx].section) {
                    // Both labels known: emit compact encoding
                    int32_t val = (int32_t)(as->labels[plus_idx].address -
                                            as->labels[minus_idx].address) + res.val;
                    uint8_t buf[5];
                    int len;
                    if (is_signed) {
                        len = encode_sleb128(val, buf);
                    } else {
                        len = encode_uleb128((uint32_t)val, buf);
                    }
                    ensure_instruction_capacity(as, len);
                    for (int i = 0; i < len; i++) {
                        as->instructions[as->num_instructions].instruction = buf[i];
                        as->instructions[as->num_instructions].address = as->current_addr;
                        as->instructions[as->num_instructions].section = as->current_section;
                        as->instructions[as->num_instructions].is_data_byte = true;
                        as->num_instructions++;
                        as->current_addr++;
                    }
                    bump_size(as, as->current_section, len);
                    resolved = true;
                }

                if (!resolved) {
                    // Forward reference: emit 5-byte placeholder, resolve later
                    int first_idx = as->num_instructions;
                    ensure_instruction_capacity(as, 5);
                    for (int i = 0; i < 5; i++) {
                        as->instructions[as->num_instructions].instruction = 0x80;  // placeholder
                        as->instructions[as->num_instructions].address = as->current_addr;
                        as->instructions[as->num_instructions].section = as->current_section;
                        as->instructions[as->num_instructions].is_data_byte = true;
                        as->num_instructions++;
                        as->current_addr++;
                    }
                    bump_size(as, as->current_section, 5);

                    DARR_PUSH(as->uleb_diffs, as->num_uleb_diffs, as->uleb_diffs_cap, uleb_diff_t);
                    as->uleb_diffs[as->num_uleb_diffs].plus_symbol = sym_intern(res.symbol);
                    as->uleb_diffs[as->num_uleb_diffs].minus_symbol = sym_intern(res.minus_symbol);
                    as->uleb_diffs[as->num_uleb_diffs].addend = res.val;
                    as->uleb_diffs[as->num_uleb_diffs].instruction_index = first_idx;
                    as->uleb_diffs[as->num_uleb_diffs].is_signed = is_signed;
                    as->num_uleb_diffs++;
                }
            } else if (res.has_symbol) {
                fprintf(stderr, "%s: single symbol references not supported (use label difference or constant)\n", tokens[0]);
                return false;
            } else {
                // Pure constant: emit compact encoding
                uint8_t buf[5];
                int len;
                if (is_signed) {
                    len = encode_sleb128(res.val, buf);
                } else {
                    len = encode_uleb128((uint32_t)res.val, buf);
                }
                ensure_instruction_capacity(as, len);
                for (int i = 0; i < len; i++) {
                    as->instructions[as->num_instructions].instruction = buf[i];
                    as->instructions[as->num_instructions].address = as->current_addr;
                    as->instructions[as->num_instructions].section = as->current_section;
                    as->instructions[as->num_instructions].is_data_byte = true;
                    as->num_instructions++;
                    as->current_addr++;
                }
                bump_size(as, as->current_section, len);
            }
            return true;
        } else if ((strcmp(tokens[0], ".equ") == 0 || strcmp(tokens[0], ".set") == 0) && num_tokens >= 3) {
            // .equ/.set symbol, value - define a constant; with a symbol
            // for the value, an alias (parse_immediate made that 0 before)
            char *symbol = tokens[1];
            if (is_symbol_name(tokens[2]))
                return add_alias(as, symbol, tokens[2]);
            int value = parse_immediate(tokens[2]);
            
            // Add as a label with the constant value
            label_t *label = find_label(as, symbol);
            if (label) {
                // Update existing label
                label->address = value;
                label->is_defined = true;
                label->is_absolute = true;
            } else {
                // Add new label
                add_label(as, symbol, value);
                as->labels[as->num_labels - 1].is_defined = true;
                as->labels[as->num_labels - 1].is_absolute = true;
            }
            return true;
        } else if (strcmp(tokens[0], ".comm") == 0 && num_tokens >= 3) {
            // .comm symbol, size[, alignment] - declare common symbol
            char *symbol = tokens[1];
            int size = parse_immediate(tokens[2]);

            // Global: for the linker to place, one block for all the objects
            // naming it.  A definition in this file, before or after, stands.
            label_t *common = find_label(as, symbol);
            if (!common || !common->force_local) {
                int align = num_tokens > 3 ? parse_immediate(tokens[3]) : 1;
                if (!common) {
                    add_label(as, symbol, 0);
                    common = &as->labels[as->num_labels - 1];
                    common->is_defined = false;
                }
                common->is_global = true;
                if ((uint32_t)size > common->common_size) common->common_size = (uint32_t)size;
                if ((uint32_t)align > common->common_align) common->common_align = (uint32_t)align;
                return true;
            }

            // Add to BSS section
            section_t saved_section = as->current_section;
            uint32_t saved_addr = as->current_addr;
            
            as->current_section = SECTION_BSS;
            as->current_addr = as->bss_size;
            
            // Add alignment if specified
            if (num_tokens > 3) {
                int align = parse_immediate(tokens[3]);
                int align_mask = align - 1;
                if (align > 0)
                    note_section_align(as, (uint32_t)align);
                if (as->current_addr & align_mask) {
                    int padding = align - (as->current_addr & align_mask);
                    as->current_addr += padding;
                    as->bss_size += padding;
                }
            }
            
            // Define the symbol (it may pre-exist from .local/.globl)
            label_t *label = find_label(as, symbol);
            if (!label) {
                add_label(as, symbol, as->current_addr);
                label = &as->labels[as->num_labels - 1];
            }
            label->address = as->current_addr;
            label->section = SECTION_BSS;
            label->is_global = !label->force_local;
            label->is_defined = true;
            
            // Reserve space
            as->bss_size += size;

            // Restore section. If we were already emitting into .bss,
            // the saved cursor is stale — the .comm just grew the
            // section, and resuming at the old address would overlap
            // the fresh allocation (Doom's hu_stuff statics collided
            // exactly this way: plr under chat_on).
            as->current_section = saved_section;
            as->current_addr = (saved_section == SECTION_BSS)
                                   ? as->bss_size : saved_addr;
            return true;
        }
        // Handle CFI directives (build .eh_frame data)
        if (strncmp(tokens[0], ".cfi_", 5) == 0) {
            return handle_cfi_directive(as, tokens, num_tokens);
        }
        // Known-harmless directives emitted by LLVM/FPC that we can safely ignore
        if (strcmp(tokens[0], ".file") == 0 ||
            strcmp(tokens[0], ".type") == 0 ||
            strcmp(tokens[0], ".size") == 0 ||
            strcmp(tokens[0], ".ident") == 0 ||
            strcmp(tokens[0], ".addrsig") == 0 ||
            strcmp(tokens[0], ".addrsig_sym") == 0 ||
            strcmp(tokens[0], ".protected") == 0 ||
            strcmp(tokens[0], ".internal") == 0 ||
            strcmp(tokens[0], ".loc") == 0 ||
            strcmp(tokens[0], ".attribute") == 0 ||
            strcmp(tokens[0], ".option") == 0 ||
            strcmp(tokens[0], ".stabs") == 0 ||
            strcmp(tokens[0], ".stabn") == 0 ||
            strcmp(tokens[0], ".stabd") == 0 ||
            strcmp(tokens[0], ".reference") == 0 ||
            strncmp(tokens[0], ".cv_", 4) == 0) {
            return true;
        }
        fprintf(stderr, "Error: unknown directive '%s'\n", tokens[0]);
        return false;
    }
    
    // Handle pseudo-instructions before real instructions
    {
        static const struct { const char *name; int operands; } pseudo[] = {
            {"li", 2}, {"ret", 0}, {"jr", 1}, {"mv", 2}, {"nop", 0}, {"j", 1}, {"call", 1},
            {"tail", 1}, {"not", 2}, {"neg", 2}, {"seqz", 2}, {"snez", 2}, {"la", 2},
        };
        for (size_t i = 0; i < sizeof pseudo / sizeof pseudo[0]; i++) {
            if (strcmp(tokens[0], pseudo[i].name) != 0) continue;
            scanner_t sc = { .p = line };
            scanner_next(&sc);
            scanner_next(&sc);
            if (!pseudo_operands_ok(sc, pseudo[i].operands, tokens[0])) return false;
        }
    }

    if (strcmp(tokens[0], "li") == 0) {
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'li' (mnemonic)
        scanner_next(&s_op); // load first operand
        int rd = parse_register_scanner(&s_op);
        if (!check_register(rd, "li")) return false;
        if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
        
        expr_result_t res;
        if (!parse_operand_scanner(&s_op, &res)) return false;
        
        int32_t imm = res.val;
        // If it was a symbol, it's a relocation (treated as large imm for now)
        bool is_symbol = res.has_symbol;
        
        if (!is_symbol && imm >= -2048 && imm < 2048) {
            // Small immediate - use ADDI
            ensure_instruction_capacity(as, 1);
            instruction_t *inst = &as->instructions[as->num_instructions];
            inst->opcode = 0x10;  // ADDI
            inst->address = as->current_addr;
            inst->section = as->current_section;
            inst->instruction = encode_i(0x10, rd, 0, imm);
            as->num_instructions++;
            as->current_addr += 4;
            bump_size(as, as->current_section, 4);
        } else {
            // Large immediate or symbol - use LUI + ADDI
            // ADDI sign-extends the low 12 bits, so compensate in the upper:
            // if bit 11 of the low part is set, add 1 to upper to cancel
            // the sign extension.
            /* the low 12 bits as ADDI takes them, -2048 to 2047 */
            int32_t lower = (int32_t)((uint32_t)imm << 20) >> 20;
            uint32_t upper = (((uint32_t)imm + 0x800) >> 12) & 0xFFFFF;

            // LUI rd, upper
            ensure_instruction_capacity(as, 2);
            instruction_t *inst1 = &as->instructions[as->num_instructions];
            inst1->opcode = 0x20;  // LUI
            inst1->address = as->current_addr;
            inst1->section = as->current_section;
            if (is_symbol) {
                inst1->has_symbol_ref = true;
                inst1->symbol_is_hi = true;
                inst1->symbol_ref = sym_intern(res.symbol);
                inst1->symbol_addend = res.val;
            }
            inst1->instruction = encode_u(0x20, rd, upper);
            as->num_instructions++;
            as->current_addr += 4;
            bump_size(as, as->current_section, 4);

            // ADDI rd, rd, lower (sign-extended, compensated by upper)
            instruction_t *inst2 = &as->instructions[as->num_instructions];
            inst2->opcode = 0x10;  // ADDI
            inst2->address = as->current_addr;
            inst2->section = as->current_section;
            if (is_symbol) {
                inst2->has_symbol_ref = true;
                inst2->symbol_is_lo = true;
                inst2->symbol_ref = sym_intern(res.symbol);
                inst2->symbol_addend = res.val;
            }
            inst2->instruction = encode_i(0x10, rd, rd, lower);
            as->num_instructions++;
            as->current_addr += 4;
            bump_size(as, as->current_section, 4);
        }
        return true;
    } else if (strcmp(tokens[0], "ret") == 0) {
        // ret - return (jr r31)
        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x41;  // JALR
        inst->address = as->current_addr;
        inst->section = as->current_section;
        inst->instruction = encode_i(0x41, 0, 31, 0);  // jalr r0, r31, 0
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "jr") == 0) {
        // jr rs - jump to the address in rs (jalr r0, rs, 0), as the kit's s32-as
        scanner_t s_op = { .p = line };
        scanner_next(&s_op);
        scanner_next(&s_op);
        if (count_operands(s_op) != 1) {
            fprintf(stderr, "Error: jr takes 1 operand\n");
            return false;
        }
        int rs = parse_register_scanner(&s_op);
        if (!check_register(rs, "jr")) return false;
        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x41;  // JALR
        inst->address = as->current_addr;
        inst->section = as->current_section;
        inst->instruction = encode_i(0x41, 0, rs, 0);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "mv") == 0) {
        // mv rd, rs - move register (add rd, rs, r0)
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'mv'
        scanner_next(&s_op);
        int rd = parse_register_scanner(&s_op);
        if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
        int rs = parse_register_scanner(&s_op);
        if (!check_register(rd, "mv") || !check_register(rs, "mv")) return false;
        
        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x00;  // ADD
        inst->address = as->current_addr;
        inst->section = as->current_section;
        inst->instruction = encode_r(0x00, rd, rs, 0);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "nop") == 0) {
        // nop - no operation (add r0, r0, r0)
        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x00;  // ADD
        inst->address = as->current_addr;
        inst->section = as->current_section;
        inst->instruction = encode_r(0x00, 0, 0, 0);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "j") == 0) {
        // j label - unconditional jump (jal r0, label)
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'j'
        scanner_next(&s_op);
        
        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x40;  // JAL
        inst->address = as->current_addr;
        inst->section = as->current_section;
        
        if (s_op.curr.type == TOK_IDENTIFIER) {
            inst->has_label_ref = true;
            inst->label_ref = sym_intern(s_op.curr.sval);
            inst->instruction = encode_j(0x40, 0, 0);
        } else {
            expr_result_t res;
            if (!parse_operand_scanner(&s_op, &res) || res.has_symbol) return operand_error(tokens[0]);
            inst->instruction = encode_j(0x40, 0, res.val);
        }
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "call") == 0) {
        // call label - function call (jal r31, label)
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'call'
        scanner_next(&s_op);

        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x40;  // JAL
        inst->address = as->current_addr;
        inst->section = as->current_section;

        if (s_op.curr.type == TOK_IDENTIFIER) {
            inst->has_label_ref = true;
            inst->label_ref = sym_intern(s_op.curr.sval);
            inst->instruction = encode_j(0x40, 31, 0);
        } else {
            expr_result_t res;
            if (!parse_operand_scanner(&s_op, &res) || res.has_symbol) return operand_error(tokens[0]);
            inst->instruction = encode_j(0x40, 31, res.val);
        }
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "tail") == 0) {
        // tail label - tail call (jal r0, label) - jump without saving return address
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'tail'
        scanner_next(&s_op);

        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x40;  // JAL
        inst->address = as->current_addr;
        inst->section = as->current_section;

        if (s_op.curr.type == TOK_IDENTIFIER) {
            inst->has_label_ref = true;
            inst->label_ref = sym_intern(s_op.curr.sval);
            inst->instruction = encode_j(0x40, 0, 0);
        } else {
            expr_result_t res;
            if (!parse_operand_scanner(&s_op, &res) || res.has_symbol) return operand_error(tokens[0]);
            inst->instruction = encode_j(0x40, 0, res.val);
        }
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "not") == 0) {
        // not rd, rs - bitwise NOT. XORI is zero-extended on SLOW-32, so
        // `xori rd, rs, -1` would only invert the low 12 bits. Use the
        // two's-complement identity ~rs == -rs - 1, materialized with only rd:
        //   sub  rd, r0, rs   ; rd = -rs = ~rs + 1
        //   addi rd, rd, -1   ; rd = ~rs   (ADDI is sign-extended)
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'not'
        scanner_next(&s_op);
        int rd = parse_register_scanner(&s_op);
        if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
        int rs = parse_register_scanner(&s_op);
        if (!check_register(rd, "not") || !check_register(rs, "not")) return false;

        ensure_instruction_capacity(as, 2);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x01;  // SUB
        inst->address = as->current_addr;
        inst->section = as->current_section;
        inst->instruction = encode_r(0x01, rd, 0, rs);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);

        inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x10;  // ADDI
        inst->address = as->current_addr;
        inst->section = as->current_section;
        inst->instruction = encode_i(0x10, rd, rd, -1);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "neg") == 0) {
        // neg rd, rs - negate (sub rd, r0, rs)
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'neg'
        scanner_next(&s_op);
        int rd = parse_register_scanner(&s_op);
        if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
        int rs = parse_register_scanner(&s_op);
        if (!check_register(rd, "neg") || !check_register(rs, "neg")) return false;
        
        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x01;  // SUB
        inst->address = as->current_addr;
        inst->section = as->current_section;
        inst->instruction = encode_r(0x01, rd, 0, rs);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "seqz") == 0) {
        // seqz rd, rs - set if equal to zero (seq rd, rs, r0)
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'seqz'
        scanner_next(&s_op);
        int rd = parse_register_scanner(&s_op);
        if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
        int rs = parse_register_scanner(&s_op);
        if (!check_register(rd, "seqz") || !check_register(rs, "seqz")) return false;

        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x0E;  // SEQ
        inst->address = as->current_addr;
        inst->section = as->current_section;
        inst->instruction = encode_r(0x0E, rd, rs, 0);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "snez") == 0) {
        // snez rd, rs - set if not equal to zero (sne rd, rs, r0)
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'snez'
        scanner_next(&s_op);
        int rd = parse_register_scanner(&s_op);
        if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
        int rs = parse_register_scanner(&s_op);
        if (!check_register(rd, "snez") || !check_register(rs, "snez")) return false;

        ensure_instruction_capacity(as, 1);
        instruction_t *inst = &as->instructions[as->num_instructions];
        inst->opcode = 0x0F;  // SNE
        inst->address = as->current_addr;
        inst->section = as->current_section;
        inst->instruction = encode_r(0x0F, rd, rs, 0);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    } else if (strcmp(tokens[0], "la") == 0) {
        scanner_t s_op = { .p = line };
        scanner_next(&s_op); // skip 'la' (mnemonic)
        scanner_next(&s_op); // load first operand
        int rd = parse_register_scanner(&s_op);
        if (!check_register(rd, "la")) return false;
        if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
        
        expr_result_t res;
        if (!parse_operand_scanner(&s_op, &res)) return false;
        
        // LUI rd, %hi(symbol)
        ensure_instruction_capacity(as, 2);
        instruction_t *inst1 = &as->instructions[as->num_instructions];
        inst1->opcode = 0x20;  // LUI
        inst1->address = as->current_addr;
        inst1->section = as->current_section;
        inst1->has_symbol_ref = true;
        inst1->symbol_is_hi = true;
        inst1->symbol_ref = sym_intern(res.symbol);
        inst1->symbol_addend = res.val;
        inst1->instruction = encode_u(0x20, rd, 0);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);

        // ADDI rd, rd, %lo(symbol) (sign-extended, compensated by HI20)
        instruction_t *inst2 = &as->instructions[as->num_instructions];
        inst2->opcode = 0x10;  // ADDI
        inst2->address = as->current_addr;
        inst2->section = as->current_section;
        inst2->has_symbol_ref = true;
        inst2->symbol_is_lo = true;
        inst2->symbol_ref = sym_intern(res.symbol);
        inst2->symbol_addend = res.val;
        inst2->instruction = encode_i(0x10, rd, rd, 0);
        as->num_instructions++;
        as->current_addr += 4;
        bump_size(as, as->current_section, 4);
        return true;
    }
    
    instruction_def_t *inst_def = find_instruction(tokens[0]);
    if (!inst_def) {
        fprintf(stderr, "Unknown instruction: %s\n", tokens[0]);
        return false;
    }
    
    // Use scanner for operands
    scanner_t s_op = { .p = line };
    scanner_next(&s_op); // Load mnemonic
    scanner_next(&s_op); // Load first operand
    
    // Auto-align to word boundary before instructions in code section
    if (as->current_section == SECTION_CODE && (as->current_addr & 3)) {
        int padding = 4 - (as->current_addr & 3);
        ensure_instruction_capacity(as, padding);
        for (int p = 0; p < padding; p++) {
            as->instructions[as->num_instructions].instruction = 0x00000000 | 0x80000000;
            as->instructions[as->num_instructions].address = as->current_addr;
            as->instructions[as->num_instructions].section = as->current_section;
            as->instructions[as->num_instructions].is_data_byte = true;
            as->num_instructions++;
            as->current_addr += 1;
            bump_size(as, SECTION_CODE, 1);
        }
    }
    
    ensure_instruction_capacity(as, 1);
    instruction_t *inst = &as->instructions[as->num_instructions];
    inst->opcode = inst_def->opcode;
    inst->address = as->current_addr;
    inst->has_label_ref = false;
    inst->has_symbol_ref = false;
    inst->symbol_is_hi = false;
    inst->symbol_is_lo = false;
    inst->symbol_is_pcrel_hi = false;
    inst->symbol_is_pcrel_lo = false;
    inst->symbol_addend = 0;
    inst->section = as->current_section;
    inst->is_data_byte = false;
    
    /* The number of operands, before any is parsed: a missing one was
       taken as r0 or 0 and an extra one dropped, so that `add r2, r3`
       assembled as `add r2, r3, r0` and `jalr r5` jumped to 0. */
    {
        int nops = count_operands(s_op);
        int lo = 3, hi = 3;
        uint32_t op = inst->opcode;
        switch (inst_def->format) {
            case FMT_R:
                if (op == 0x51) { lo = 0; hi = 3; }                 /* yield: operands, if any, ignored */
                else if (op == 0x52) lo = hi = 1;                   /* debug */
                else if (op == 0x3F) lo = hi = 2;                   /* assert_eq */
                else if (op == 0x57 || (op >= 0x5B && op <= 0x60) || op == 0x65 ||
                         (op >= 0x69 && op <= 0x78)) lo = 2;        /* one-operand fp */
                break;
            case FMT_I:
                if ((op >= 0x30 && op <= 0x34) || op == 0x41) lo = 2;  /* loads, jalr */
                break;
            case FMT_S: lo = 2; break;
            case FMT_B: break;
            case FMT_U: lo = hi = 2; break;
            case FMT_J: lo = 1; hi = 2; break;
            default: lo = 0; hi = 3; break;                     /* halt */
        }
        if (nops < lo || nops > hi) {
            if (lo == hi)
                fprintf(stderr, "Error: %s takes %d operand%s, not %d\n", tokens[0], lo,
                        lo == 1 ? "" : "s", nops);
            else
                fprintf(stderr, "Error: %s takes %d or %d operands, not %d\n", tokens[0], lo,
                        hi, nops);
            return false;
        }
    }

    switch (inst_def->format) {
        case FMT_R: {
            if (inst->opcode == 0x51) {
                /* YIELD has no operands (SPEC 4); `yield r0, r0, 0`, as
                   the compilers write it, is taken and the word is the same */
                inst->instruction = encode_r(0x51, 0, 0, 0);
                while (s_op.curr.type != TOK_END && s_op.curr.type != TOK_ERROR) scanner_next(&s_op);
            } else if (inst->opcode == 0x52) { // DEBUG
                int rs1 = parse_register_scanner(&s_op);
                if (!check_register(rs1, tokens[0])) return false;
                inst->instruction = encode_r(inst->opcode, 0, rs1, 0);
            } else if (inst->opcode == 0x3F) { // ASSERT_EQ
                int rs1 = parse_register_scanner(&s_op);
                if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
                int rs2 = parse_register_scanner(&s_op);
                if (!check_register(rs1, tokens[0]) || !check_register(rs2, tokens[0])) return false;
                inst->instruction = encode_r(inst->opcode, 0, rs1, rs2);
            } else {
                int rd = parse_register_scanner(&s_op);
                if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
                int rs1 = parse_register_scanner(&s_op);
                int rs2 = 0;
                if (s_op.curr.type == TOK_COMMA) {
                    scanner_next(&s_op);
                    rs2 = parse_register_scanner(&s_op);
                    if (!check_register(rs2, tokens[0])) return false;
                }
                if (!check_register(rd, tokens[0]) || !check_register(rs1, tokens[0])) return false;
                if (!check_pairs(inst->opcode, rd, rs1, rs2, tokens[0])) return false;
                inst->instruction = encode_r(inst->opcode, rd, rs1, rs2);
            }
            break;
        }
        
        case FMT_I: {
            int rd = parse_register_scanner(&s_op);
            if (!check_register(rd, tokens[0])) return false;
            if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);

            int rs1 = 0;
            int imm = 0;

            // Check if next token is register (for ALU ops like addi r1, r2, 4)
            // or if it's immediate/symbol (for Load like ldw r1, 4(r2))
            int potential_rs1 = -1;
            if (s_op.curr.type == TOK_NUMBER && s_op.curr.val == 0) {
                scanner_t peek = s_op;
                scanner_next(&peek);
                if (peek.curr.type != TOK_LPAREN) {
                    potential_rs1 = parse_register_scanner(&s_op);
                }
            } else {
                potential_rs1 = parse_register_scanner(&s_op);
            }

            if (potential_rs1 >= 0) {
                // It was a register. Format: rd, rs1, imm
                rs1 = potential_rs1;
                if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);

                expr_result_t res;
                if (s_op.curr.type != TOK_END) {
                    if (!parse_operand_scanner(&s_op, &res)) return operand_error(tokens[0]);
                    imm = res.val;
                    if (res.has_symbol) {
                        inst->has_symbol_ref = true;
                        inst->symbol_ref = sym_intern(res.symbol);
                        if (reject_hi_on_imm12(&res, tokens[0])) return false;
                        inst->symbol_is_lo = res.is_lo;
                        inst->symbol_is_pcrel_lo = res.is_pcrel_lo;
                        inst->symbol_addend = res.val;
                        imm = 0;
                    }
                }
            } else {
                // Not a register. Format: rd, offset(rs1) OR rd, symbol
                expr_result_t res;
                if (s_op.curr.type != TOK_END) {
                    if (!parse_operand_scanner(&s_op, &res)) return operand_error(tokens[0]);
                    imm = res.val;
                    if (res.has_symbol) {
                        inst->has_symbol_ref = true;
                        inst->symbol_ref = sym_intern(res.symbol);
                        if (reject_hi_on_imm12(&res, tokens[0])) return false;
                        inst->symbol_is_lo = res.is_lo;
                        inst->symbol_is_pcrel_lo = res.is_pcrel_lo;
                        inst->symbol_addend = res.val;
                        imm = 0;
                    }
                }

                if (s_op.curr.type == TOK_LPAREN) {
                    scanner_next(&s_op);
                    rs1 = parse_register_scanner(&s_op);
                    if (!check_register(rs1, tokens[0])) return false;
                    if (s_op.curr.type == TOK_RPAREN) scanner_next(&s_op);
                }
            }
            inst->instruction = encode_i(inst->opcode, rd, rs1, imm);
            break;
        }
        
        case FMT_S: {
            // Supported forms:
            //  - stw base+imm, data
            //  - stw base, data, imm (legacy)
            //  - stw data, imm(base) (standard)
            int rs1 = 0, rs2 = 0, imm = 0;
            expr_result_t res;
            
            int reg1 = parse_register_scanner(&s_op);
            if (!check_register(reg1, tokens[0])) return false;

            if (s_op.curr.type == TOK_PLUS || s_op.curr.type == TOK_MINUS) {
                // base+imm, data
                if (!parse_operand_scanner(&s_op, &res)) return false;
                rs1 = reg1;
                if (res.has_symbol) {
                    inst->has_symbol_ref = true;
                    inst->symbol_ref = sym_intern(res.symbol);
                    if (reject_hi_on_imm12(&res, tokens[0])) return false;
                    inst->symbol_is_lo = res.is_lo;
                    inst->symbol_is_pcrel_lo = res.is_pcrel_lo;
                    inst->symbol_addend = res.val;
                    imm = 0;
                } else {
                    imm = res.val;
                }
                if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
                rs2 = parse_register_scanner(&s_op);
                if (!check_register(rs2, tokens[0])) return false;
            } else if (s_op.curr.type == TOK_COMMA) {
                scanner_next(&s_op);
                // Peek: register => legacy base,data,imm. Otherwise data, imm(base).
                int reg2 = parse_register_scanner(&s_op);
                if (reg2 >= 0) {
                    // legacy: base, data, imm
                    rs1 = reg1;
                    rs2 = reg2;
                    if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
                    if (s_op.curr.type != TOK_END) {
                        if (!parse_operand_scanner(&s_op, &res)) return operand_error(tokens[0]);
                        if (res.has_symbol) {
                            inst->has_symbol_ref = true;
                            inst->symbol_ref = sym_intern(res.symbol);
                            if (reject_hi_on_imm12(&res, tokens[0])) return false;
                            inst->symbol_is_lo = res.is_lo;
                            inst->symbol_is_pcrel_lo = res.is_pcrel_lo;
                            inst->symbol_addend = res.val;
                            imm = 0;
                        } else {
                            imm = res.val;
                        }
                    }
                } else {
                    // standard: data, imm(base)
                    rs2 = reg1;
                    if (!parse_operand_scanner(&s_op, &res)) return false;
                    if (res.has_symbol) {
                        inst->has_symbol_ref = true;
                        inst->symbol_ref = sym_intern(res.symbol);
                        if (reject_hi_on_imm12(&res, tokens[0])) return false;
                        inst->symbol_is_lo = res.is_lo;
                        inst->symbol_is_pcrel_lo = res.is_pcrel_lo;
                        inst->symbol_addend = res.val;
                        imm = 0;
                    } else {
                        imm = res.val;
                    }
                    if (s_op.curr.type == TOK_LPAREN) {
                        scanner_next(&s_op);
                        rs1 = parse_register_scanner(&s_op);
                        if (!check_register(rs1, tokens[0])) return false;
                        if (s_op.curr.type == TOK_RPAREN) scanner_next(&s_op);
                    } else {
                        return false;
                    }
                }
            } else {
                return false;
            }
            
            inst->instruction = encode_s(inst->opcode, rs1, rs2, imm);
            break;
        }
        
        case FMT_B: {
            int rs1 = parse_register_scanner(&s_op);
            if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
            int rs2 = parse_register_scanner(&s_op);
            if (!check_register(rs1, tokens[0]) || !check_register(rs2, tokens[0])) return false;
            if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);
            if (swap_branch_regs) {
                int tmp = rs1;
                rs1 = rs2;
                rs2 = tmp;
            }

            if (s_op.curr.type == TOK_IDENTIFIER) {
                inst->has_label_ref = true;
                inst->label_ref = sym_intern(s_op.curr.sval);
                inst->label_offset = 0;
                inst->instruction = encode_b(inst->opcode, rs1, rs2, 0);
                scanner_next(&s_op);
            } else {
                expr_result_t res;
                if (!parse_operand_scanner(&s_op, &res) || res.has_symbol) return operand_error(tokens[0]);
                inst->instruction = encode_b(inst->opcode, rs1, rs2, res.val);
            }
            break;
        }

        case FMT_U: {
            int rd = parse_register_scanner(&s_op);
            if (!check_register(rd, tokens[0])) return false;
            if (s_op.curr.type == TOK_COMMA) scanner_next(&s_op);

            expr_result_t res;
            if (!parse_operand_scanner(&s_op, &res)) return operand_error(tokens[0]);

            if (res.has_symbol) {
                inst->has_symbol_ref = true;
                inst->symbol_ref = sym_intern(res.symbol);
                inst->symbol_is_hi = res.is_hi;
                inst->symbol_is_pcrel_hi = res.is_pcrel_hi;
                inst->symbol_addend = res.val;
                inst->instruction = encode_u(inst->opcode, rd, 0);
            } else {
                /* 20 bits: 0 to 0xFFFFF, or written signed */
                if (res.val < -0x80000 || res.val > 0xFFFFF) {
                    fprintf(stderr, "Error: lui value %d (0x%X) does not fit 20 bits\n",
                            res.val, (unsigned)res.val);
                    return false;
                }
                inst->instruction = encode_u(inst->opcode, rd, res.val);
            }
            break;
        }

        case FMT_J: {
            int rd = 31;
            // JAL can be `jal label` (rd=ra) or `jal rd, label`
            // Try to parse register
            scanner_t s_peek = s_op;
            int r = parse_register_scanner(&s_peek);
            if (r >= 0 && s_peek.curr.type == TOK_COMMA) {
                rd = r;
                s_op = s_peek;
                scanner_next(&s_op);
            }

            if (s_op.curr.type == TOK_IDENTIFIER) {
                inst->has_label_ref = true;
                inst->label_ref = sym_intern(s_op.curr.sval);
                inst->label_offset = 0;
                inst->instruction = encode_j(inst->opcode, rd, 0);
                scanner_next(&s_op);
            } else {
                expr_result_t res;
                if (!parse_operand_scanner(&s_op, &res) || res.has_symbol) return operand_error(tokens[0]);
                inst->instruction = encode_j(inst->opcode, rd, res.val);
            }
            break;
        }
        
        case FMT_NONE: {
            /* halt: no operands, but the compilers write `halt r0, r0, 0`,
               as they do yield; up to three are taken and change nothing */
            inst->instruction = inst->opcode;
            while (s_op.curr.type != TOK_END && s_op.curr.type != TOK_ERROR) scanner_next(&s_op);
            break;
        }
    }

    /* Every operand read: anything left (`addi r2, r0, 3)`, `12abc`, a
       character no operand has) is refused, not dropped. */
    if (s_op.curr.type != TOK_END) {
        fprintf(stderr, "Error: %s: unexpected text after the operands\n", tokens[0]);
        return false;
    }
    
    as->num_instructions++;
    as->current_addr += 4;
    bump_size(as, as->current_section, 4);
    return true;
}


// Write object file (.s32o format)
static int resolve_label_diffs(assembler_t *as) {
    for (int i = 0; i < as->num_label_diffs; i++) {
        label_t *plus = find_label(as, as->label_diffs[i].plus_symbol);
        label_t *minus = find_label(as, as->label_diffs[i].minus_symbol);
        if (!plus || !plus->is_defined) {
            fprintf(stderr, "Label difference: undefined symbol '%s'\n",
                    as->label_diffs[i].plus_symbol);
            return -1;
        }
        if (!minus || !minus->is_defined) {
            fprintf(stderr, "Label difference: undefined symbol '%s'\n",
                    as->label_diffs[i].minus_symbol);
            return -1;
        }
        if (plus->section != minus->section) {
            fprintf(stderr, "Label difference: '%s' and '%s' are in different sections\n",
                    as->label_diffs[i].plus_symbol, as->label_diffs[i].minus_symbol);
            return -1;
        }
        int32_t val = (int32_t)(plus->address - minus->address) + as->label_diffs[i].addend;
        as->instructions[as->label_diffs[i].instruction_index].instruction = (uint32_t)val;
    }
    return 0;
}

// Resolve ULEB128/SLEB128 label-difference fixups (for .uleb128/.sleb128 directives)
static int resolve_uleb_diffs(assembler_t *as) {
    for (int i = 0; i < as->num_uleb_diffs; i++) {
        uleb_diff_t *ud = &as->uleb_diffs[i];
        label_t *plus = find_label(as, ud->plus_symbol);
        label_t *minus = find_label(as, ud->minus_symbol);
        if (!plus || !plus->is_defined) {
            fprintf(stderr, ".uleb128/.sleb128: undefined symbol '%s'\n", ud->plus_symbol);
            return -1;
        }
        if (!minus || !minus->is_defined) {
            fprintf(stderr, ".uleb128/.sleb128: undefined symbol '%s'\n", ud->minus_symbol);
            return -1;
        }
        if (plus->section != minus->section) {
            fprintf(stderr, ".uleb128/.sleb128: '%s' and '%s' in different sections\n",
                    ud->plus_symbol, ud->minus_symbol);
            return -1;
        }
        int32_t val = (int32_t)(plus->address - minus->address) + ud->addend;
        uint8_t buf[5];
        if (ud->is_signed) {
            encode_sleb128_fixed5(val, buf);
        } else {
            encode_uleb128_fixed5((uint32_t)val, buf);
        }
        // Patch the 5 placeholder bytes in the instruction array
        int idx = ud->instruction_index;
        for (int j = 0; j < 5; j++) {
            as->instructions[idx + j].instruction = buf[j];
        }
    }
    return 0;
}

static bool section_has_label(const assembler_t *as, section_t section) {
    for (int i = 0; i < as->num_labels; i++) {
        const label_t *l = &as->labels[i];
        if (l->section == section && l->is_defined && !l->is_absolute) return true;
    }
    return false;
}

static int write_object_file(assembler_t *as, const char *filename) {
    // Resolve label-difference fixups before emitting
    if (as->num_label_diffs > 0) {
        if (resolve_label_diffs(as) != 0) return -1;
    }
    if (as->num_uleb_diffs > 0) {
        if (resolve_uleb_diffs(as) != 0) return -1;
    }

    // Add .eh_frame zero terminator if we have eh_frame data
    if (as->eh_frame_data_size > 0) {
        eh_frame_write32(as, 0);  // zero-length record marks end of .eh_frame
    }

    FILE *f = fopen(filename, "wb");
    if (!f) {
        fprintf(stderr, "Cannot open output file: %s\n", filename);
        return -1;
    }
    
    // Initialize string table with empty string at offset 0
    as->string_table[0] = '\0';
    as->string_table_size = 1;
    s32_hashmap_clear(&as->string_map);
    
    // Count sections and add section names to string table
    int num_sections = 0;
    uint32_t text_name_offset = 0, data_name_offset = 0, bss_name_offset = 0;
    uint32_t rodata_name_offset = 0, init_array_name_offset = 0;
    uint32_t eh_frame_name_offset = 0, except_table_name_offset = 0;

    // Count relocations per section
    int text_relocs = 0, data_relocs = 0, rodata_relocs = 0, bss_relocs = 0;
    int init_array_relocs = 0, eh_frame_relocs = 0, except_table_relocs = 0;
    for (int i = 0; i < as->num_relocations; i++) {
        switch (as->relocations[i].section) {
            case SECTION_CODE: text_relocs++; break;
            case SECTION_DATA: data_relocs++; break;
            case SECTION_RODATA: rodata_relocs++; break;
            case SECTION_BSS: bss_relocs++; break;
            case SECTION_INIT_ARRAY: init_array_relocs++; break;
            case SECTION_EH_FRAME: eh_frame_relocs++; break;
            case SECTION_EXCEPT_TABLE: except_table_relocs++; break;
            default: break;
        }
    }

    // A section exists if it has bytes, or a label in it: a zero-sized object has
    // an address, and with no section its symbol would come out undefined.
    bool has_code = as->code_size > 0 || section_has_label(as, SECTION_CODE);
    bool has_rodata = as->rodata_size > 0 || section_has_label(as, SECTION_RODATA);
    bool has_data = as->data_size > 0 || section_has_label(as, SECTION_DATA);
    bool has_bss = as->bss_size > 0 || section_has_label(as, SECTION_BSS);
    bool has_init_array = as->init_array_size > 0 || section_has_label(as, SECTION_INIT_ARRAY);
    bool has_eh_frame = as->eh_frame_data_size > 0 || section_has_label(as, SECTION_EH_FRAME);
    bool has_except_table = as->except_table_size > 0 || section_has_label(as, SECTION_EXCEPT_TABLE);

    if (has_code) {
        text_name_offset = add_string(as, ".text");
        num_sections++;
    }
    if (has_rodata) {
        rodata_name_offset = add_string(as, ".rodata");
        num_sections++;
    }
    if (has_data) {
        data_name_offset = add_string(as, ".data");
        num_sections++;
    }
    if (has_bss) {
        bss_name_offset = add_string(as, ".bss");
        num_sections++;
    }
    if (has_init_array) {
        init_array_name_offset = add_string(as, ".init_array");
        num_sections++;
    }
    if (has_eh_frame) {
        eh_frame_name_offset = add_string(as, ".eh_frame");
        num_sections++;
    }
    if (has_except_table) {
        except_table_name_offset = add_string(as, ".gcc_except_table");
        num_sections++;
    }

    // Create mapping from internal section enum to output section index
    int section_map[SECTION_COUNT] = {0};
    int output_section_idx = 1;  // Output sections are 1-based
    if (has_code) section_map[SECTION_CODE] = output_section_idx++;
    if (has_rodata) section_map[SECTION_RODATA] = output_section_idx++;
    if (has_data) section_map[SECTION_DATA] = output_section_idx++;
    if (has_bss) section_map[SECTION_BSS] = output_section_idx++;
    if (has_init_array) section_map[SECTION_INIT_ARRAY] = output_section_idx++;
    if (has_eh_frame) section_map[SECTION_EH_FRAME] = output_section_idx++;
    if (has_except_table) section_map[SECTION_EXCEPT_TABLE] = output_section_idx++;
    
    // Build symbol table (dynamically grown)
    int num_symbols = 0;
    int symbols_cap = 0;
    s32o_symbol_t *symbols = NULL;
    s32_hashmap_t sym_dedup;
    s32_hashmap_init(&sym_dedup, 256);

    // 1) Add all global labels
    for (int i = 0; i < as->num_labels; i++) {
        if (!as->labels[i].is_global) continue;

        DARR_PUSH(symbols, num_symbols, symbols_cap, s32o_symbol_t);
        symbols[num_symbols].name_offset = add_string(as, as->labels[i].name);
        // A label .globl or .weak named but never defined is a reference
        // (llc's .weak for an extern declared weak): undefined, not a
        // definition at offset 0 of whatever section was current when it
        // was named -- which made a weak reference never null.
        bool defined = as->labels[i].is_defined;
        symbols[num_symbols].value = defined ? as->labels[i].address : 0;
        symbols[num_symbols].section = defined ? section_map[as->labels[i].section] : 0;
        symbols[num_symbols].type = as->labels[i].is_hidden ? S32O_SYM_HIDDEN : S32O_SYM_NOTYPE;
        symbols[num_symbols].binding = as->labels[i].is_weak ? S32O_BIND_WEAK : S32O_BIND_GLOBAL;
        symbols[num_symbols].size = 0;
        if (!defined && as->labels[i].common_align) {
            symbols[num_symbols].binding = S32O_BIND_COMMON;
            symbols[num_symbols].value = as->labels[i].common_align;
            symbols[num_symbols].size = as->labels[i].common_size;
        }
        s32_hashmap_put(&sym_dedup, as->labels[i].name, num_symbols);
        num_symbols++;
    }

    // 2) Ensure every relocation target has a symtab entry:
    //    - if it's a defined local label in this file -> add as LOCAL/defined
    //    - otherwise -> add as GLOBAL/undefined (linker will resolve)
    for (int i = 0; i < as->num_relocations; i++) {
        const char *sym = as->relocations[i].symbol;
        if (!sym || !sym[0]) continue;

        // Already present?
        if (s32_hashmap_get(&sym_dedup, sym) >= 0) continue;

        DARR_PUSH(symbols, num_symbols, symbols_cap, s32o_symbol_t);

        // Is it a defined label in this object (likely a local .L*)?
        int lbl = find_label_index(as, sym);
        if (lbl >= 0 && as->labels[lbl].is_defined) {
            symbols[num_symbols].name_offset = add_string(as, sym);
            symbols[num_symbols].value = as->labels[lbl].address;
            symbols[num_symbols].section = section_map[as->labels[lbl].section];
            symbols[num_symbols].type = S32O_SYM_NOTYPE;
            symbols[num_symbols].binding = S32O_BIND_LOCAL;
            symbols[num_symbols].size = 0;
        } else {
            // treat as undefined, let the linker resolve from other objects
            symbols[num_symbols].name_offset = add_string(as, sym);
            symbols[num_symbols].value = 0;
            symbols[num_symbols].section = 0; // Undefined
            symbols[num_symbols].type = (lbl >= 0 && as->labels[lbl].is_hidden)
                                            ? S32O_SYM_HIDDEN : S32O_SYM_NOTYPE;
            symbols[num_symbols].binding = S32O_BIND_GLOBAL;
            symbols[num_symbols].size = 0;
        }
        s32_hashmap_put(&sym_dedup, sym, num_symbols);
        num_symbols++;
    }

    // 3) Every other name this file defines, LOCAL, so that a map or a
    //    profile can name a static function or table: without them an
    //    address in one is credited to whichever global precedes it.
    //    Assembler-private labels (.L*, numeric) name nothing.  The
    //    self-hosted assembler's build_syms keeps the same list.
    for (int i = 0; i < as->num_labels; i++) {
        const char *name = as->labels[i].name;
        if (as->labels[i].is_global || !as->labels[i].is_defined) continue;
        if (as->labels[i].is_absolute) continue;                // a .set constant is not a place
        if (name[0] == '.' || (name[0] >= '0' && name[0] <= '9')) continue;
        if (section_map[as->labels[i].section] == 0) continue;  // an empty section is not written
        if (s32_hashmap_get(&sym_dedup, name) >= 0) continue;

        DARR_PUSH(symbols, num_symbols, symbols_cap, s32o_symbol_t);
        symbols[num_symbols].name_offset = add_string(as, name);
        symbols[num_symbols].value = as->labels[i].address;
        symbols[num_symbols].section = section_map[as->labels[i].section];
        symbols[num_symbols].type = S32O_SYM_NOTYPE;
        symbols[num_symbols].binding = S32O_BIND_LOCAL;
        symbols[num_symbols].size = 0;
        s32_hashmap_put(&sym_dedup, name, num_symbols);
        num_symbols++;
    }

    // Calculate file layout
    uint32_t offset = sizeof(s32o_header_t);
    uint32_t section_table_offset = offset;
    offset += num_sections * sizeof(s32o_section_t);
    
    uint32_t symbol_table_offset = offset;
    offset += num_symbols * sizeof(s32o_symbol_t);
    
    // Calculate relocation table offsets
    uint32_t text_reloc_offset = 0, data_reloc_offset = 0;
    uint32_t rodata_reloc_offset = 0, bss_reloc_offset = 0, init_array_reloc_offset = 0;
    uint32_t eh_frame_reloc_offset = 0, except_table_reloc_offset = 0;

    if (text_relocs > 0) {
        text_reloc_offset = offset;
        offset += text_relocs * sizeof(s32o_reloc_t);
    }
    if (data_relocs > 0) {
        data_reloc_offset = offset;
        offset += data_relocs * sizeof(s32o_reloc_t);
    }
    if (rodata_relocs > 0) {
        rodata_reloc_offset = offset;
        offset += rodata_relocs * sizeof(s32o_reloc_t);
    }
    if (bss_relocs > 0) {
        bss_reloc_offset = offset;
        offset += bss_relocs * sizeof(s32o_reloc_t);
    }
    if (init_array_relocs > 0) {
        init_array_reloc_offset = offset;
        offset += init_array_relocs * sizeof(s32o_reloc_t);
    }
    if (eh_frame_relocs > 0) {
        eh_frame_reloc_offset = offset;
        offset += eh_frame_relocs * sizeof(s32o_reloc_t);
    }
    if (except_table_relocs > 0) {
        except_table_reloc_offset = offset;
        offset += except_table_relocs * sizeof(s32o_reloc_t);
    }

    uint32_t string_table_offset = offset;
    offset += as->string_table_size;

    // Align to 4 bytes
    offset = (offset + 3) & ~3;

    // Section data offsets
    uint32_t code_offset = 0, data_offset = 0, rodata_offset = 0, init_array_offset = 0;
    uint32_t eh_frame_offset = 0, except_table_offset = 0;
    if (as->code_size > 0) {
        code_offset = offset;
        offset += as->code_size;
    }
    if (as->rodata_size > 0) {
        rodata_offset = offset;
        offset += as->rodata_size;
    }
    if (as->data_size > 0) {
        data_offset = offset;
        offset += as->data_size;
    }
    if (as->init_array_size > 0) {
        init_array_offset = offset;
        offset += as->init_array_size;
    }
    if (as->eh_frame_data_size > 0) {
        eh_frame_offset = offset;
        offset += as->eh_frame_data_size;
    }
    if (as->except_table_size > 0) {
        except_table_offset = offset;
        offset += as->except_table_size;
    }
    // BSS has no data in file
    
    // Write header
    s32o_header_t header = {
        .magic = S32O_MAGIC,
        .version = 1,
        .endian = S32_ENDIAN_LITTLE,
        .machine = S32_MACHINE_SLOW32,
        .flags = 0,
        .nsections = num_sections,
        .sec_offset = section_table_offset,
        .nsymbols = num_symbols,
        .sym_offset = symbol_table_offset,
        .str_offset = string_table_offset,
        .str_size = as->string_table_size,
        .checksum = 0
    };
    
    fwrite(&header, sizeof(header), 1, f);
    
    // Write section table
    if (has_code) {
        s32o_section_t section = {
            .name_offset = text_name_offset,
            .type = S32_SEC_CODE,
            .flags = S32_SEC_FLAG_READ | S32_SEC_FLAG_EXEC | S32_SEC_FLAG_ALLOC,
            .size = as->code_size,
            .offset = code_offset,
            .align = section_align(as, SECTION_CODE),
            .nrelocs = text_relocs,
            .reloc_offset = text_reloc_offset
        };
        fwrite(&section, sizeof(section), 1, f);
    }
    
    if (has_rodata) {
        s32o_section_t section = {
            .name_offset = rodata_name_offset,
            .type = S32_SEC_RODATA,
            .flags = S32_SEC_FLAG_READ | S32_SEC_FLAG_ALLOC,
            .size = as->rodata_size,
            .offset = rodata_offset,
            .align = section_align(as, SECTION_RODATA),
            .nrelocs = rodata_relocs,
            .reloc_offset = rodata_reloc_offset
        };
        fwrite(&section, sizeof(section), 1, f);
    }
    
    if (has_data) {
        s32o_section_t section = {
            .name_offset = data_name_offset,
            .type = S32_SEC_DATA,
            .flags = S32_SEC_FLAG_READ | S32_SEC_FLAG_WRITE | S32_SEC_FLAG_ALLOC,
            .size = as->data_size,
            .offset = data_offset,
            .align = section_align(as, SECTION_DATA),
            .nrelocs = data_relocs,
            .reloc_offset = data_reloc_offset
        };
        fwrite(&section, sizeof(section), 1, f);
    }
    
    if (has_bss) {
        s32o_section_t section = {
            .name_offset = bss_name_offset,
            .type = S32_SEC_BSS,
            .flags = S32_SEC_FLAG_READ | S32_SEC_FLAG_WRITE | S32_SEC_FLAG_ALLOC,
            .size = as->bss_size,
            .offset = 0,  // BSS has no file data
            .align = section_align(as, SECTION_BSS),
            .nrelocs = bss_relocs,
            .reloc_offset = bss_reloc_offset
        };
        fwrite(&section, sizeof(section), 1, f);
    }

    if (has_init_array) {
        s32o_section_t section = {
            .name_offset = init_array_name_offset,
            .type = S32_SEC_DATA,  // Treat as data for linking purposes
            .flags = S32_SEC_FLAG_READ | S32_SEC_FLAG_WRITE | S32_SEC_FLAG_ALLOC,
            .size = as->init_array_size,
            .offset = init_array_offset,
            .align = section_align(as, SECTION_INIT_ARRAY),
            .nrelocs = init_array_relocs,
            .reloc_offset = init_array_reloc_offset
        };
        fwrite(&section, sizeof(section), 1, f);
    }

    if (has_eh_frame) {
        s32o_section_t section = {
            .name_offset = eh_frame_name_offset,
            .type = S32_SEC_EH_FRAME,
            .flags = S32_SEC_FLAG_READ | S32_SEC_FLAG_ALLOC,
            .size = as->eh_frame_data_size,
            .offset = eh_frame_offset,
            .align = section_align(as, SECTION_EH_FRAME),
            .nrelocs = eh_frame_relocs,
            .reloc_offset = eh_frame_reloc_offset
        };
        fwrite(&section, sizeof(section), 1, f);
    }

    if (has_except_table) {
        s32o_section_t section = {
            .name_offset = except_table_name_offset,
            .type = S32_SEC_EXCEPT_TABLE,
            .flags = S32_SEC_FLAG_READ | S32_SEC_FLAG_ALLOC,
            .size = as->except_table_size,
            .offset = except_table_offset,
            .align = section_align(as, SECTION_EXCEPT_TABLE),
            .nrelocs = except_table_relocs,
            .reloc_offset = except_table_reloc_offset
        };
        fwrite(&section, sizeof(section), 1, f);
    }

    // Write symbol table
    fwrite(symbols, sizeof(s32o_symbol_t), num_symbols, f);

    // Write relocations for each section
    for (int sec = 0; sec < SECTION_COUNT; sec++) {
        section_t sec_type = (section_t)sec;
        for (int i = 0; i < as->num_relocations; i++) {
            if (as->relocations[i].section != sec_type) continue;
            
            s32o_reloc_t reloc;
            reloc.offset = as->relocations[i].offset;
            reloc.type = as->relocations[i].type;
            reloc.addend = as->relocations[i].addend;
            
            // Find symbol index
            int sym_idx = s32_hashmap_get(&sym_dedup, as->relocations[i].symbol);
            reloc.symbol = (sym_idx >= 0) ? (uint32_t)sym_idx : 0;
            
            fwrite(&reloc, sizeof(reloc), 1, f);
        }
    }
    
    // Write string table
    fwrite(as->string_table, 1, as->string_table_size, f);
    
    // Align to 4 bytes
    while (ftell(f) % 4) {
        uint8_t zero = 0;
        fwrite(&zero, 1, 1, f);
    }
    
    // Write section data - must write each section at its designated offset
    // Write .text section
    if (as->code_size > 0) {
        fseek(f, code_offset, SEEK_SET);
        for (int i = 0; i < as->num_instructions; i++) {
            instruction_t *inst = &as->instructions[i];
            if (inst->section != SECTION_CODE) continue;
            
            if (inst->is_data_byte) {
                uint8_t byte = inst->instruction & 0xFF;
                fwrite(&byte, 1, 1, f);
            } else {
                fwrite(&inst->instruction, 4, 1, f);
            }
        }
    }
    
    // Write .rodata section
    if (as->rodata_size > 0) {
        fseek(f, rodata_offset, SEEK_SET);
        for (int i = 0; i < as->num_instructions; i++) {
            instruction_t *inst = &as->instructions[i];
            if (inst->section != SECTION_RODATA) continue;
            
            if (inst->is_data_byte) {
                uint8_t byte = inst->instruction & 0xFF;
                fwrite(&byte, 1, 1, f);
            } else {
                fwrite(&inst->instruction, 4, 1, f);
            }
        }
    }
    
    // Write .data section
    if (as->data_size > 0) {
        fseek(f, data_offset, SEEK_SET);
        for (int i = 0; i < as->num_instructions; i++) {
            instruction_t *inst = &as->instructions[i];
            if (inst->section != SECTION_DATA) continue;

            if (inst->is_data_byte) {
                uint8_t byte = inst->instruction & 0xFF;
                fwrite(&byte, 1, 1, f);
            } else {
                fwrite(&inst->instruction, 4, 1, f);
            }
        }
    }

    // Write .init_array section
    if (as->init_array_size > 0) {
        fseek(f, init_array_offset, SEEK_SET);
        for (int i = 0; i < as->num_instructions; i++) {
            instruction_t *inst = &as->instructions[i];
            if (inst->section != SECTION_INIT_ARRAY) continue;

            if (inst->is_data_byte) {
                uint8_t byte = inst->instruction & 0xFF;
                fwrite(&byte, 1, 1, f);
            } else {
                fwrite(&inst->instruction, 4, 1, f);
            }
        }
    }
    // Write .eh_frame section (from binary buffer, not instruction array)
    if (as->eh_frame_data_size > 0) {
        fseek(f, eh_frame_offset, SEEK_SET);
        fwrite(as->eh_frame_data, 1, as->eh_frame_data_size, f);
    }

    // Write .gcc_except_table section
    if (as->except_table_size > 0) {
        fseek(f, except_table_offset, SEEK_SET);
        for (int i = 0; i < as->num_instructions; i++) {
            instruction_t *inst = &as->instructions[i];
            if (inst->section != SECTION_EXCEPT_TABLE) continue;

            if (inst->is_data_byte) {
                uint8_t byte = inst->instruction & 0xFF;
                fwrite(&byte, 1, 1, f);
            } else {
                fwrite(&inst->instruction, 4, 1, f);
            }
        }
    }
    // BSS has no data to write

    fclose(f);
    free(symbols);
    s32_hashmap_free(&sym_dedup);

    printf("Generated object file: %s\n", filename);
    printf("  Sections: %d\n", num_sections);
    printf("  Symbols: %d\n", num_symbols);

    return 0;
}

int main(int argc, char *argv[]) {
    /* Endianness check: SLOW-32 is Little-Endian and this tool 
     * relies on host endianness for binary output performance. */
    {
        uint32_t test = 1;
        if (*(uint8_t *)&test != 1) {
            fprintf(stderr, "Error: This tool only supports Little-Endian host platforms.\n");
            return 1;
        }
    }

    int opt;
    const char *output_file = NULL;
    bool no_relax = false;

    // getopt() has no long options; peel off --no-relax before it runs.
    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--no-relax") == 0) {
            no_relax = true;
            for (int j = i; j < argc - 1; j++) argv[j] = argv[j + 1];
            argc--;
            i--;
        }
    }

    // Parse command-line options
    while ((opt = getopt(argc, argv, "ho:")) != -1) {
        switch (opt) {
            case 'h':
                printf("Usage: %s [options] <input.s> [output.o]\n", argv[0]);
                printf("  Assembles SLOW-32 source to object file (.s32o)\n");
                printf("  Use s32-ld to link object files into executables\n");
                printf("Options:\n");
                printf("  -o <file>   Specify output file (alternative to positional arg)\n");
                printf("  --no-relax  Error on out-of-range branches instead of relaxing them\n");
                printf("  -h          Show this help\n");
                return 0;
            case 'o':
                output_file = optarg;
                break;
            default:
                fprintf(stderr, "Usage: %s [options] <input.s> [output.o]\n", argv[0]);
                fprintf(stderr, "Try '%s -h' for help\n", argv[0]);
                return 1;
        }
    }
    
    // Check for required input file
    if (optind >= argc) {
        fprintf(stderr, "Error: No input file specified\n");
        fprintf(stderr, "Usage: %s [options] <input.s> [output.o]\n", argv[0]);
        return 1;
    }
    
    const char *input_file = argv[optind];
    
    // Determine output file: -o flag takes precedence, then positional arg
    if (output_file == NULL && optind + 1 < argc) {
        output_file = argv[optind + 1];
    }
    
    if (output_file == NULL) {
        fprintf(stderr, "Error: No output file specified\n");
        fprintf(stderr, "Usage: %s [options] <input.s> [output.o]\n", argv[0]);
        return 1;
    }
    
    FILE *input = fopen(input_file, "r");
    if (!input) {
        fprintf(stderr, "Cannot open input file: %s\n", input_file);
        return 1;
    }
    
    assembler_t *asp = calloc(1, sizeof(assembler_t));
    if (!asp) {
        fprintf(stderr, "Memory allocation failed\n");
        return 1;
    }
    assembler_t *as_ptr = asp;  // for cleanup
    #define as (*asp)
    as.instructions_capacity = INITIAL_INSTRUCTION_CAPACITY;
    as.instructions = calloc(as.instructions_capacity, sizeof(instruction_t));
    if (!as.instructions) {
        fprintf(stderr, "Memory allocation failed\n");
        free(asp);
        return 1;
    }
    // Init dynamic string table
    as.string_table_cap = 4096;
    as.string_table = (char *)calloc(1, as.string_table_cap);
    // Init hashmaps
    s32_hashmap_init(&as.label_map, 256);
    s32_hashmap_init(&as.string_map, 256);
    as.current_section = SECTION_CODE;  // Start in code section
    // Object files use section-relative addresses
    as.data_start_addr = 0;
    as.generate_object = true;  // Always generate object files
    // A whole line however long: fgets into a fixed buffer cut a longer
    // line in two, and a .byte list cut inside a number assembles as two.
    char *line = NULL;
    size_t line_cap = 0;
    int line_num = 0;

    while (getline(&line, &line_cap, input) != -1) {
        int imm_before = imm_errors;
        line_num++;
        if (!assemble_line(&as, line) || imm_errors != imm_before) {
            fprintf(stderr, "Error at line %d: %.200s%s\n", line_num, line,
                    strlen(line) > 200 ? "..." : "");
            fclose(input);
            return 1;
        }
    }
    free(line);
    fclose(input);

    // Relax out-of-range conditional branches (invert + jal) before any
    // relocation or label math: addresses are final after this point.
    if (!no_relax && !relax_branches(&as)) {
        return 1;
    }
    if (!resolve_aliases(&as)) {
        return 1;
    }

    // Process all symbol references (%hi, %lo, %pcrel_hi, %pcrel_lo)
    for (int i = 0; i < as.num_instructions; i++) {
        instruction_t *inst = &as.instructions[i];
        if (inst->has_symbol_ref) {
            // Determine relocation type based on the symbol reference type
            uint32_t reloc_type;
            if (inst->symbol_is_hi) {
                reloc_type = S32O_REL_HI20;
            } else if (inst->symbol_is_lo) {
                reloc_type = S32O_REL_LO12;
            } else if (inst->symbol_is_pcrel_hi) {
                reloc_type = S32O_REL_PCREL_HI20;
            } else if (inst->symbol_is_pcrel_lo) {
                reloc_type = S32O_REL_PCREL_LO12;
            } else {
                /* A bare symbol in an instruction.  REL_32 would write the
                   symbol's whole value over the instruction; a .equ constant
                   is folded in below, anything else is refused. */
                reloc_type = S32O_REL_32;
            }

            /* A .equ/.set constant is known here: its value, or %hi/%lo of
               it, goes into the immediate, and no relocation is made.  (It
               used to get REL_32, and the linker wrote the constant over
               the instruction: `addi r1, r0, N` became the word N.) */
            label_t *k = find_label(&as, inst->symbol_ref);
            if (k && k->is_defined && k->is_absolute) {
                uint32_t v = k->address + (uint32_t)inst->symbol_addend;
                uint32_t w = inst->instruction;
                uint32_t op = w & 0x7F;
                if (inst->symbol_is_pcrel_hi || inst->symbol_is_pcrel_lo) {
                    fprintf(stderr, "Error: %%pcrel of the constant %s\n", inst->symbol_ref);
                    imm_errors++;
                } else if (op == 0x20) {                                  /* lui */
                    int32_t hi = inst->symbol_is_hi ? (int32_t)(((v + 0x800) >> 12) & 0xFFFFF)
                                                    : (int32_t)v;
                    if (!inst->symbol_is_hi && (hi < -0x80000 || hi > 0xFFFFF)) {
                        fprintf(stderr, "Error: lui value %d (0x%X) does not fit 20 bits\n", hi, (unsigned)hi);
                        imm_errors++;
                    } else {
                        inst->instruction = encode_u(0x20, (w >> 7) & 31, (uint32_t)hi & 0xFFFFF);
                    }
                } else {
                    int32_t imm = inst->symbol_is_lo ? ((int32_t)(v << 20) >> 20) : (int32_t)v;
                    if (inst->symbol_is_hi) {
                        fprintf(stderr, "Error: %%hi in a 12-bit immediate\n");
                        imm_errors++;
                    } else if (op >= 0x38 && op <= 0x3A)
                        inst->instruction = encode_s(op, (w >> 15) & 31, (w >> 20) & 31, imm);
                    else
                        inst->instruction = encode_i(op, (w >> 7) & 31, (w >> 15) & 31, imm);
                }
                inst->has_symbol_ref = false;
                continue;
            }
            if (reloc_type == S32O_REL_32) {
                fprintf(stderr, "Error: the symbol %s in an instruction needs %%hi or %%lo\n",
                        inst->symbol_ref);
                imm_errors++;
                continue;
            }

            // Add relocation with the addend
            add_relocation(&as, inst->address, inst->symbol_ref, 
                          reloc_type, inst->symbol_addend, inst->section);
            inst->needs_relocation = true;
        }
    }
    
    // Process all label references
    bool label_error = false;
    for (int i = 0; i < as.num_instructions && !label_error; i++) {
        instruction_t *inst = &as.instructions[i];
        if (!inst->has_label_ref) continue;

        int label_idx = find_label_index(&as, inst->label_ref);
        // A label only .globl or .weak named is not defined here, and a weak
        // definition may lose to another file's: both are the linker's to
        // resolve.  (Both used to be resolved here, the undefined one to
        // address 0 -- a call through a weak reference landed on the
        // section's first function.)
        if (label_idx >= 0 && (!as.labels[label_idx].is_defined || as.labels[label_idx].is_weak))
            label_idx = -1;

        if (label_idx >= 0) {
            // Local label - resolve it (PC-relative within section is stable)
            uint32_t label_addr = as.labels[label_idx].address;

            instruction_def_t *inst_def = NULL;
            for (int j = 0; instruction_table[j].mnemonic; j++) {
                if (instruction_table[j].opcode == inst->opcode) {
                    inst_def = &instruction_table[j];
                    break;
                }
            }

            if (!inst_def) continue;

            int32_t offset;
            switch (inst_def->format) {
                case FMT_B:
                    // Branches are PC+4 relative
                    offset = label_addr - (inst->address + 4);
                    // Check if offset fits in 12-bit signed immediate (even values only)
                    if (offset < -4096 || offset > 4094) {
                        fprintf(stderr, "Error: Branch offset out of range at address 0x%08X\n", inst->address);
                        fprintf(stderr, "       Target label '%s' at 0x%08X is %d bytes away\n",
                                inst->label_ref, label_addr, offset);
                        fprintf(stderr, "       Branch instructions can only reach +/-4096 bytes\n");
                        label_error = true;
                        break;
                    }
                    inst->instruction = (inst->instruction & 0x01FFF07F) |
                        (encode_b(0, 0, 0, offset) & 0xFE000F80);
                    break;
                case FMT_J:
                    // JAL is PC relative (not PC+4)
                    offset = label_addr - inst->address;
                    // Fits in 20-bit signed immediate (even values only).
                    // Out of range: leave a JAL reloc for the linker to
                    // veneer (GitHub issue 74 / linker ISSUES-11).
                    if (offset < -1048576 || offset > 1048574) {
                        add_relocation(&as, inst->address, inst->label_ref,
                                       S32O_REL_JAL, 0, inst->section);
                    } else {
                        inst->instruction = (inst->instruction & 0x00000FFF) |
                            (encode_j(0, 0, offset) & 0xFFFFF000);
                    }
                    break;
                default:
                    break;
            }
        } else {
            // External symbol - need relocation
            instruction_def_t *inst_def = NULL;
            for (int j = 0; instruction_table[j].mnemonic; j++) {
                if (instruction_table[j].opcode == inst->opcode) {
                    inst_def = &instruction_table[j];
                    break;
                }
            }
            
            if (inst_def) {
                uint32_t reloc_type = S32O_REL_NONE;
                switch (inst_def->format) {
                    case FMT_B: reloc_type = S32O_REL_BRANCH; break;
                    case FMT_J: reloc_type = S32O_REL_JAL; break;
                    // TODO: Handle U+I pairs for absolute addresses
                    default: break;
                }
                
                if (reloc_type != S32O_REL_NONE) {
                    add_relocation(&as, inst->address, inst->label_ref, 
                                 reloc_type, 0, inst->section);
                }
            }
        }
    }
    
    if (label_error) {
        free(as.instructions);
        free(as.labels);
        free(as.relocations);
        free(as.label_diffs);
        free(as.uleb_diffs);
        free(as.eh_frame_data);
        free(as.cfi_fde_instrs);
        free(as.string_table);
        s32_hashmap_free(&as.label_map);
        s32_hashmap_free(&as.string_map);
        free(as_ptr);
        return 1;
    }

    /* an immediate that did not fit, met after the lines were read
       (a branch relaxed, a local symbol resolved): no object */
    if (imm_errors) {
        fprintf(stderr, "Error: %d immediate%s out of range\n", imm_errors,
                imm_errors == 1 ? "" : "s");
        return 1;
    }
    int result = write_object_file(&as, output_file);
    free(as.instructions);
    free(as.labels);
    free(as.relocations);
    free(as.label_diffs);
    free(as.uleb_diffs);
    free(as.eh_frame_data);
    free(as.cfi_fde_instrs);
    free(as.string_table);
    s32_hashmap_free(&as.label_map);
    s32_hashmap_free(&as.string_map);
    free(as_ptr);
    #undef as
    return result;
}
