/* ast.h -- AST node types for stage04 compiler
 *
 * Phase 2: types, pointers, strings, globals, arrays.
 * No unions: flat struct, access only relevant fields per kind.
 * Compiled by stage03 s32-cc (no block-scoped vars, no unions).
 */

/* --- Additional libc prototypes ---
 * Removed the old manual declarations (strdup, malloc, calloc, free, memcpy).
 * They conflicted with modern libc headers (musl in slow32:toolchain, recent glibc).
 * The real declarations are provided by the system headers pulled in via other
 * includes in the single-TU build. This improves portability.
 */

/* --- Type encoding --- */
#define TY_INT    0
#define TY_CHAR   1
#define TY_SHORT  2
#define TY_VOID   3
#define TY_LLONG  4       /* long long (64-bit) */
#define TY_FLOAT  5       /* float (32-bit IEEE 754) */
#define TY_DOUBLE 6       /* double (64-bit IEEE 754) */
#define TY_I128   7       /* __int128 / __uint128_t (128-bit integer) */
#define TY_STRUCT_BASE 8  /* struct index i -> type = 8+i, below TY_PTR */
#define TY_PTR  0x100000 /* add to base: TY_PTR+TY_CHAR = char*, TY_PTR+TY_INT = int* */

/* The base was 12 bits, 4,088 structures a translation unit (SQLite
 * declares ~600; 255 was the ceiling once).  20 bits, a million. */
#define TY_UNSIGNED  0x4000000   /* flag bit: unsigned qualifier */
#define TY_BASE_MASK 0x00FFFFF   /* bits 0-19: base type */
#define TY_PTR_MASK  0x3F00000   /* bits 20-25: pointer depth */

/* --- Struct definition tables --- */
/* TY_STRUCT_BASE + i must stay below TY_PTR: past it, i encodes as a
 * pointer (GitHub issue 50).  The tables grow (tables.h, TAB_ST). */
#define ST_MAX_STRUCTS (TY_PTR - TY_STRUCT_BASE)
/* struct members grow (tables.h, TAB_ST_MEMB): a full fixed table was
 * reported, but SQLite came within 16 of its 32768 */

static char **st_name;
static int   *st_nfields;
static int   *st_first;
static int   *st_size;
static int   *st_is_union; /* 1 if union, 0 if struct */
/* a complex type's machine form (ctype.h CT_COMPLEX): the CT_ kind of its
 * parts, CT_FLOAT or CT_DOUBLE; 0 for every structure a program declares */
static int   *st_cplx;
static int   *st_align;    /* alignment of each struct (max member align) */
/* Tags have block scope (6.2.1p4): the block nesting a tag was declared
 * at, 0 for file scope, -1 once its block has closed -- the entry stays
 * (types name it by index), only the name is gone (parser.h). */
static int   *st_depth;
/* whether a complete structure has a const member at any depth
 * (sema_has_const_member): 0 not known yet, 1 no, 2 yes */
static int   *st_cmemo;
static int   st_count;
static int   st_cap;

/* room for need structures */
static void st_room(int need) {
    if (need <= st_cap) return;
    if (st_cap == 0) {
        tab_add((char **)&st_name, (int)sizeof(char *), TAB_ST, 0);
        tab_add((char **)&st_nfields, (int)sizeof(int), TAB_ST, 0);
        tab_add((char **)&st_first, (int)sizeof(int), TAB_ST, 0);
        tab_add((char **)&st_size, (int)sizeof(int), TAB_ST, 0);
        tab_add((char **)&st_is_union, (int)sizeof(int), TAB_ST, 0);
        tab_add((char **)&st_cplx, (int)sizeof(int), TAB_ST, 0);
        tab_add((char **)&st_align, (int)sizeof(int), TAB_ST, 0);
        tab_add((char **)&st_depth, (int)sizeof(int), TAB_ST, 0);
        tab_add((char **)&st_cmemo, (int)sizeof(int), TAB_ST, 0);
    }
    tab_grow(TAB_ST, &st_cap, 1024, need);
}

static char **stm_name;
static int *stm_type;
static int *stm_cty;   /* the member's C type (ctype.h), docs/TYPES.md */
static int *stm_vol;  /* declared volatile */
static int *stm_off;
static int *stm_is_arr; /* 1 if array member (address, no load) */
static int *stm_arr_size; /* total byte size for array members */
static int *stm_arr_cols; /* 2D members: last-dim count (0 = 1D) */
static int *stm_arr_sub;  /* more than 2 dimensions: ast_sub_cols entry */

/* Arrays of more than two dimensions.  An array is held flat; its node's
 * arr_cols is the elements one subscript steps over, and arr_sub names
 * an entry here for the subscript after that: ast_sub_cols, the
 * elements it steps over, and ast_sub_next, the entry for the one after
 * (0: that subscript reaches the element).  int a[2][3][4] has arr_cols
 * 12 and arr_sub -> {4, 0}; a 2-D array has arr_sub 0. */
static int *ast_sub_cols;
static int *ast_sub_next;
static int   ast_nsubs = 1;               /* entry 0 is "none" */
static int   ast_nsubs_cap;

/* room for need shapes (tables.h, TAB_AST_SUBS; 512 once) */
static void ast_subs_room(int need) {
    if (need <= ast_nsubs_cap) return;
    if (ast_nsubs_cap == 0) {
        tab_add((char **)&ast_sub_cols, (int)sizeof(int), TAB_AST_SUBS, 0);
        tab_add((char **)&ast_sub_next, (int)sizeof(int), TAB_AST_SUBS, 0);
    }
    tab_grow(TAB_AST_SUBS, &ast_nsubs_cap, 64, need);
}
static int *stm_owner; /* owning struct index for this member */
static int *stm_synth; /* 1 = lookup alias from anonymous aggregate */
/* Bit-field metadata.  stm_bit_width[mi]==0 means "not a bit-field" — the
 * common case, and the default since these arrays sit in BSS.  For bit-
 * fields, stm_off[mi] is the byte offset of the containing storage unit,
 * stm_type[mi] is the declared base type (carries signedness), and
 * stm_bit_off is the bit position within that unit (LSB=0). */
static int *stm_bit_off;
static int *stm_bit_width;
/* A bit-field's unit in bytes when it is narrower than the declared type,
 * else 0: under #pragma pack the type's unit could reach past the end of
 * the structure (parser.h, ps_bf_units). */
static int *stm_bf_unit;
static int *stm_fpbase;   /* function-pointer member: base into ps_fptypes, -1 = none */
static int *stm_fpn;      /* ... and its declared parameter count */
static int *stm_isfp;     /* 1 = a function-pointer member, T (*name)(...), signature known or not */
static int   stm_count;
static int stm_count_cap;

/* room for need entries (tables.h, TAB_ST_MEMB) */
static void stm_room(int need) {
    if (need <= stm_count_cap) return;
    if (stm_count_cap == 0) {
        tab_add((char **)&stm_name, (int)sizeof(char *), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_type, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_cty, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_vol, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_off, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_is_arr, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_arr_size, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_arr_cols, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_arr_sub, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_owner, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_synth, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_bit_off, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_bit_width, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_bf_unit, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_fpbase, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_fpn, (int)sizeof(int), TAB_ST_MEMB, 0);
        tab_add((char **)&stm_isfp, (int)sizeof(int), TAB_ST_MEMB, 0);
    }
    tab_grow(TAB_ST_MEMB, &stm_count_cap, 1024, need);
}


/* --- Type helpers --- */

static int ty_is_llong(int ty) {
    return (ty & TY_BASE_MASK) == TY_LLONG && (ty & TY_PTR_MASK) == 0;
}

static int ty_is_float(int ty) {
    return (ty & TY_BASE_MASK) == TY_FLOAT && (ty & TY_PTR_MASK) == 0;
}

static int ty_is_double(int ty) {
    return (ty & TY_BASE_MASK) == TY_DOUBLE && (ty & TY_PTR_MASK) == 0;
}

static int ty_is_i128(int ty) {
    return (ty & TY_BASE_MASK) == TY_I128 && (ty & TY_PTR_MASK) == 0;
}

static int ty_is_fp(int ty) {
    int base;
    base = ty & TY_BASE_MASK;
    return (base == TY_FLOAT || base == TY_DOUBLE) && (ty & TY_PTR_MASK) == 0;
}

static int ty_is_struct(int ty) {
    int base;
    base = ty & TY_BASE_MASK;
    return base >= TY_STRUCT_BASE && (ty & TY_PTR_MASK) == 0;
}

static int ty_struct_idx(int ty) {
    return (ty & TY_BASE_MASK) - TY_STRUCT_BASE;
}

static int ty_is_incomplete_struct(int ty) {
    int si;
    if (!ty_is_struct(ty)) return 0;
    si = ty_struct_idx(ty);
    return si >= 0 && st_size[si] == 0;
}

/* Target pointer size: 4 for SLOW-32, 8 for x86-64.
 * Set by driver before compilation. Default 4 for backward compat. */
static int ty_ptr_size = 4;

static int ty_size(int ty) {
    if (ty & TY_PTR_MASK) return ty_ptr_size;
    if ((ty & TY_BASE_MASK) >= TY_STRUCT_BASE)
        return st_size[(ty & TY_BASE_MASK) - TY_STRUCT_BASE];
    if ((ty & TY_BASE_MASK) == TY_I128) return 16;
    if ((ty & TY_BASE_MASK) == TY_DOUBLE) return 8;
    if ((ty & TY_BASE_MASK) == TY_LLONG) return 8;
    if ((ty & TY_BASE_MASK) == TY_FLOAT) return 4;
    if ((ty & TY_BASE_MASK) == TY_CHAR) return 1;
    if ((ty & TY_BASE_MASK) == TY_SHORT) return 2;
    if ((ty & TY_BASE_MASK) == TY_VOID) return 1;
    return 4;
}

/* Natural alignment of a type.  Pointer types align to the host pointer
 * size (4 on SLOW-32 native, 8 on cc-x64 / cc-a64).  This must match
 * what the JIT emitter and any external (gcc-built) consumer expects:
 * cpu_state_t in dbt has pointer fields whose offsets are computed via
 * offsetof() at compile time and embedded into JIT-emitted LDR X
 * instructions, which require 8-aligned scaled offsets. */
static int ty_align(int ty) {
    int base;
    if (ty & TY_PTR_MASK) return ty_ptr_size;
    base = ty & TY_BASE_MASK;
    if (base >= TY_STRUCT_BASE) return st_align[base - TY_STRUCT_BASE];
    if (base == TY_I128) return 16;
#ifdef S12CC_X64_HOST
    /* x64/a64 targets: native ABI aligns 64-bit scalars to 8 */
    if (base == TY_DOUBLE) return 8;
    if (base == TY_LLONG) return 8;
#else
    /* SLOW-32: clang's target ABI aligns double and long long to 4
     * (32-bit machine, pair loads/stores) — 8 here diverged struct
     * member offsets and sizes from every clang-built object */
    if (base == TY_DOUBLE) return 4;
    if (base == TY_LLONG) return 4;
#endif
    if (base == TY_FLOAT) return 4;
    if (base == TY_CHAR) return 1;
    if (base == TY_SHORT) return 2;
    if (base == TY_VOID) return 1;
    return 4;
}

static int ty_is_ptr(int ty) {
    return (ty & TY_PTR_MASK) != 0;
}

static int ty_deref(int ty) {
    if (ty & TY_PTR_MASK) return ty - TY_PTR;
    return TY_INT;
}

static int ty_is_unsigned(int ty) {
    return (ty & TY_UNSIGNED) != 0;
}

/* --- Node kinds --- */
#define ND_NUM       1   /* integer literal */
#define ND_VAR       2   /* variable reference */
#define ND_BINOP     3   /* binary operation */
#define ND_UNARY     4   /* unary operation (-, !, *, &) */
#define ND_ASSIGN    5   /* assignment */
#define ND_CALL      6   /* function call */
#define ND_RETURN    7   /* return statement */
#define ND_IF        8   /* if / if-else */
#define ND_WHILE     9   /* while loop */
#define ND_BLOCK    10   /* compound statement { ... } */
#define ND_FUNC     11   /* function definition */
#define ND_PROGRAM  12   /* top-level program */
#define ND_EXPR_STMT 13  /* expression statement (expr;) */
#define ND_STRING   14   /* string literal */
#define ND_DO_WHILE 15   /* do-while loop */
#define ND_BREAK    16   /* break statement */
#define ND_CONTINUE 17   /* continue statement */
#define ND_FOR      18   /* for loop (first-class) */
#define ND_COMP_ASSIGN 19 /* compound assignment (+=, -=, etc.) */
#define ND_POST_INC 20   /* postfix ++ */
#define ND_POST_DEC 21   /* postfix -- */
#define ND_TERNARY  22   /* ternary ?: */
#define ND_CAST     23   /* type cast */
#define ND_COMMA    24   /* comma operator */
#define ND_MEMBER   25   /* struct member access: lhs=struct expr, val=byte offset of storage unit, ty=member type, bit_width!=0 ⇒ bit-field */
#define ND_SWITCH   26   /* switch: cond=expr, body=block */
#define ND_CASE     27   /* case label: val=constant value */
#define ND_DEFAULT  28   /* default label (no data) */
#define ND_GOTO     29   /* goto label */
#define ND_LABEL    30   /* label: stmt */
#define ND_FUNC_REF 31   /* bare function name as address */
#define ND_CALL_PTR 32   /* indirect call through expression: lhs=callee, args=arglist */
#define ND_VA_START 33   /* va_start: lhs = ap variable */
#define ND_VA_ARG   34   /* va_arg:   lhs = ap variable, ty = requested type */
#define ND_FNUM     35   /* float/double literal: val=lo bits, val_hi=hi bits (f64) */
#define ND_ASM      36   /* GNU inline asm subset: name=template, lhs=outputs, args=inputs */
/* ND_STMT_EXPR: GNU statement expression ({ stmts; expr; }).
 * body = ND_BLOCK of all but the final expr stmt;
 * lhs  = the final expression (its value is the value of the whole construct);
 * ty   = lhs->ty. */
#define ND_STMT_EXPR 37  /* GNU statement expression ({ stmts; expr; }) */
/* Complex arithmetic (sema.h): __builtin_complex(re, im), lhs and rhs,
 * which sema rewrites in a function and a static initializer reads; and
 * a temporary of complex type the rewritten expressions keep values in,
 * val its number in the function, which the lowering gives a stack slot
 * (hir_lower.h hl_ctemp_addr). */
#define ND_CPLX     38
#define ND_CTEMP    39
/* __real__ or __imag__ (val 0 or 1) of lhs, an operand whose type the
 * parser did not know yet: sema makes it a member or a real value */
#define ND_CPART    40

/* Inline asm templates recognized by the AArch64 / x86-64 backends. */
#define ASM_GENERIC             0
#define ASM_A64_MRS_CNTVCT      1
#define ASM_A64_DBT_TRAMPOLINE  2
#define ASM_A64_DC_CVAU         3
#define ASM_A64_IC_IVAU         4
#define ASM_A64_DSB_ISH         5
#define ASM_A64_ISB             6
#define ASM_X64_RDTSC           7  /* lfence; rdtsc — split eax/edx outputs */
#define ASM_X64_DBT_TRAMPOLINE  8  /* execute_translated trampoline */
/* SLOW-32's stack pointer, for variable length arrays (parser.h): read
 * it, set it, and move it down by args' bytes, the new value the result */
#define ASM_S32_GETSP           9
#define ASM_S32_SETSP          10
#define ASM_S32_VLA_ALLOC      11

/* --- AST node --- */
struct Node {
    int kind;
    int ty;           /* expression type: TY_INT, TY_PTR+TY_CHAR, etc -- the MACHINE type */
    int cty;          /* the C type (ctype.h; 0 = not yet known), docs/TYPES.md */
    int attr;         /* sema's attributes: AT_LV, AT_MOD, AT_NPC, AT_ICX (sema.h) */
    int cval;         /* AT_ICX: the integer constant's value, low word ... */
    int cval_hi;      /* ... and high word, in the expression's type */
    int op;           /* BINOP/UNARY: operator token (TK_PLUS etc) */
    int val;          /* NUM: integer value; STRING: string pool index; FNUM: lo bits */
    int val_hi;       /* FNUM: hi 32 bits for f64 literal */
    char *name;       /* VAR/FUNC/CALL: name */
    int offset;       /* VAR: stack offset from fp (locals) */
    int slot_id;      /* VAR: per-declaration identity (GitHub issue 77) */
    int is_local;     /* VAR: 1=local, 0=global */
    int is_array;     /* VAR: 1=array (address, no load) */
    int is_vol;       /* lvalue: the object it names is volatile-qualified */
    int is_volptr;    /* pointer value: what it points to is volatile-qualified
                         (so a dereference of it is a volatile lvalue) */
    int is_fnptr;     /* MEMBER: a function-pointer member; (*p->m)(args) strips the star */
    int arr_cols;     /* VAR/MEMBER: 2D array column count (0 = 1D/scalar) */
    int arr_sub;      /* ... past 2 dimensions, the next subscript's stride (ast_sub_cols) */
    int nparams;      /* FUNC: number of parameters */
    int is_varargs;   /* FUNC: 1 if variadic (...); CALL_PTR: through a variadic signature */
    int is_static;    /* FUNC: 1 if `static` storage class — emit STB_LOCAL */
    int locals_size;  /* FUNC: total local stack bytes */
    int calls_setjmp; /* FUNC: calls setjmp (its frame space is never reused) */
    int bit_off;      /* MEMBER: bit offset within storage unit (bit-fields) */
    int bit_width;    /* MEMBER: bit-field width in bits; 0 = not a bit-field.
                       * FUNC: the frame's alignment, when a local needs more
                       * than 4 (the prologue realigns sp); 0 otherwise */
    int bit_unit;     /* MEMBER: a bit-field's unit in bytes, 0 = its type's (stm_bf_unit) */
    int line;         /* where it was read: the presumed line ... */
    int file;         /* ... and file, an index into pp_files */
    struct Node *lhs; /* BINOP/ASSIGN/UNARY: left/operand */
    struct Node *rhs; /* BINOP/ASSIGN: right */
    struct Node *cond;/* IF/WHILE: condition */
    struct Node *body;/* BLOCK/FUNC/WHILE/IF(then)/FOR: body/statements */
    struct Node *init;/* FOR: init expression */
    struct Node *step;/* FOR: step expression */
    struct Node *els; /* IF: else branch */
    struct Node *args;/* CALL: argument list; FUNC: parameter list */
    struct Node *next;/* linked list sibling */
};

typedef struct Node Node;

/* Node.attr: sema's attributes (docs/TYPES.md S2) */
#define AT_LV   1   /* an lvalue (6.3.2.1p1) */
#define AT_MOD  2   /* a modifiable lvalue (6.3.2.1p1) */
#define AT_NPC  4   /* a null pointer constant (6.3.2.3p3) */
#define AT_ICX  8   /* an integer constant expression (6.6p6); cval/cval_hi hold it */
#define AT_UCMP 16  /* a comparison whose operands compare unsigned (the lowering's SLTU) */
#define AT_INIT 32  /* an initializer's store whose target the parser typed as C types it */
#define AT_HEXOCT 64 /* an integer literal written in hex or octal */
#define AT_AMPF 128  /* a function designator written &f (the parser folds it to f) */

/* --- Constructors --- */

static Node *nd_new(int kind) {
    Node *n;
    n = calloc(1, sizeof(struct Node));
    if (!n) {
        fdputs("s12cc: out of memory\n", 2);
        exit(1);
    }
    n->kind = kind;
    n->line = lex_line;
    n->file = pp_file_id;
    return n;
}

static Node *nd_num(int v) {
    Node *n;
    n = nd_new(ND_NUM);
    n->val = v;
    n->ty = TY_INT;
    return n;
}

/* 64-bit integer literal: val=lo bits, val_hi=hi bits, ty must carry
 * TY_LLONG (plus TY_UNSIGNED as needed).  Used when the lexer sees an
 * LL/ULL suffix or a value whose high 32 bits aren't all zero/sign. */
static Node *nd_num64(int lo, int hi, int ty) {
    Node *n;
    n = nd_new(ND_NUM);
    n->val = lo;
    n->val_hi = hi;
    n->ty = ty;
    return n;
}

static Node *nd_fnum(int lo, int hi, int ty) {
    Node *n;
    n = nd_new(ND_FNUM);
    n->val = lo;
    n->val_hi = hi;
    n->ty = ty;
    return n;
}

static Node *nd_string(int pool_id) {
    Node *n;
    n = nd_new(ND_STRING);
    n->val = pool_id;
    n->ty = TY_PTR + TY_CHAR;
    return n;
}

static Node *nd_var(char *nm, int off, int ty) {
    Node *n;
    n = nd_new(ND_VAR);
    n->name = strdup(nm);
    n->offset = off;
    n->ty = ty;
    return n;
}

/* Is the common type of two arithmetic operands unsigned?  An operand
 * counts only when it is unsigned at the common type's rank: an
 * unsigned char or short has promoted to int by then, and an unsigned
 * int beside a long long has widened to long long.  Pointers are not
 * asked (pointer compares are unsigned, and the lowering knows). */
static int ty_common_unsigned(int lt, int rt) {
    int wide;
    wide = ty_is_llong(lt) || ty_is_llong(rt);
    if (wide)
        return (ty_is_llong(lt) && (lt & TY_UNSIGNED)) ||
               (ty_is_llong(rt) && (rt & TY_UNSIGNED));
    return ((lt & TY_UNSIGNED) && ty_size(lt) >= 4) ||
           ((rt & TY_UNSIGNED) && ty_size(rt) >= 4);
}

static Node *nd_binop(int op, Node *l, Node *r) {
    Node *n;
    n = nd_new(ND_BINOP);
    n->op = op;
    n->lhs = l;
    n->rhs = r;
    /* type: comparisons→int, pointer arithmetic→pointer, else the
     * usual arithmetic conversions (C99 6.3.1.8).  The result is
     * unsigned only when an unsigned operand has the common type's
     * rank: unsigned char and unsigned short promote to int, and
     * unsigned int meeting long long widens to long long, which holds
     * every unsigned int.  "Unsigned if either side is" made SQLite's
     * SMALLEST_INT64, (long long)-1 minus (0xffffffff | hi << 32),
     * unsigned, so every integer multiply overflowed into floating
     * point (selfhost ISSUES-95); the comparison bit is what the
     * lowering reads for sltu versus slt, so it follows the same rule. */
    if (op == TK_EQ || op == TK_NE || op == TK_LT || op == TK_GT ||
        op == TK_LE || op == TK_GE) {
        n->ty = TY_INT;
        if (ty_common_unsigned(l->ty, r->ty))
            n->ty = TY_INT | TY_UNSIGNED;
    } else if (op == TK_LAND || op == TK_LOR) {
        n->ty = TY_INT;
    } else if (ty_is_ptr(l->ty)) {
        n->ty = l->ty;
    } else if (ty_is_ptr(r->ty)) {
        n->ty = r->ty;
    } else if (ty_is_llong(l->ty) || ty_is_llong(r->ty)) {
        n->ty = TY_LLONG;
        if (ty_common_unsigned(l->ty, r->ty))
            n->ty = TY_LLONG | TY_UNSIGNED;
    } else {
        n->ty = TY_INT;
        if (ty_common_unsigned(l->ty, r->ty))
            n->ty = TY_INT | TY_UNSIGNED;
    }
    n->is_volptr = (l != NULL && l->is_volptr) || (r != NULL && r->is_volptr);
    return n;
}

static Node *nd_unary(int op, Node *operand) {
    Node *n;
    n = nd_new(ND_UNARY);
    n->op = op;
    n->lhs = operand;
    if (op == TK_STAR) {
        n->ty = ty_deref(operand->ty);
    } else if (op == TK_AMP) {
        n->ty = operand->ty + TY_PTR;
    } else if (op == TK_MINUS || op == TK_TILDE) {
        n->ty = operand->ty;
    } else {
        n->ty = TY_INT;
    }
    if (operand != NULL) {
        /* *p names a volatile object when p points to one; &x points to
         * one when x is one; anything else keeps the pointee bit */
        n->is_volptr = operand->is_volptr;
        if (op == TK_STAR) n->is_vol = operand->is_volptr;
        if (op == TK_AMP) n->is_volptr = operand->is_vol;
    }
    return n;
}

static Node *nd_assign(Node *l, Node *r) {
    Node *n;
    n = nd_new(ND_ASSIGN);
    n->lhs = l;
    n->rhs = r;
    n->ty = l->ty;
    return n;
}

static Node *nd_call(char *nm, Node *a, int na) {
    Node *n;
    n = nd_new(ND_CALL);
    n->name = strdup(nm);
    n->args = a;
    n->nparams = na;
    n->ty = TY_INT;  /* updated by parser via find_func_type() */
    return n;
}

static Node *nd_return(Node *expr) {
    Node *n;
    n = nd_new(ND_RETURN);
    n->lhs = expr;
    /* made after the `;`, when the lexer may be on the next line: a
     * message about the value names the value's line */
    if (expr) {
        n->line = expr->line;
        n->file = expr->file;
    }
    return n;
}

static Node *nd_if(Node *c, Node *then_b, Node *else_b) {
    Node *n;
    n = nd_new(ND_IF);
    n->cond = c;
    n->body = then_b;
    n->els = else_b;
    return n;
}

static Node *nd_while(Node *c, Node *b) {
    Node *n;
    n = nd_new(ND_WHILE);
    n->cond = c;
    n->body = b;
    return n;
}

static Node *nd_block(Node *stmts) {
    Node *n;
    n = nd_new(ND_BLOCK);
    n->body = stmts;
    return n;
}

static Node *nd_expr_stmt(Node *expr) {
    Node *n;
    n = nd_new(ND_EXPR_STMT);
    n->lhs = expr;
    return n;
}

static Node *nd_do_while(Node *c, Node *b) {
    Node *n;
    n = nd_new(ND_DO_WHILE);
    n->cond = c;
    n->body = b;
    return n;
}

static Node *nd_for(Node *init_e, Node *cond_e,
                    Node *step_e, Node *body_s) {
    Node *n;
    n = nd_new(ND_FOR);
    n->init = init_e;
    n->cond = cond_e;
    n->step = step_e;
    n->body = body_s;
    return n;
}

static Node *nd_comp_assign(int op, Node *l, Node *r) {
    Node *n;
    n = nd_new(ND_COMP_ASSIGN);
    n->op = op;
    n->lhs = l;
    n->rhs = r;
    n->ty = l->ty;
    return n;
}

static Node *nd_ternary(Node *c, Node *then_e,
                        Node *else_e) {
    Node *n;
    n = nd_new(ND_TERNARY);
    n->cond = c;
    n->lhs = then_e;
    n->rhs = else_e;
    n->ty = then_e->ty;
    return n;
}

static Node *nd_cast(Node *expr, int ty) {
    Node *n;
    n = nd_new(ND_CAST);
    n->lhs = expr;
    n->ty = ty;
    n->is_volptr = expr != NULL && expr->is_volptr;
    return n;
}

static Node *nd_comma(Node *l, Node *r) {
    Node *n;
    n = nd_new(ND_COMMA);
    n->lhs = l;
    n->rhs = r;
    n->ty = r->ty;
    return n;
}

static Node *nd_member(Node *lhs, int offset, int mty, int is_arr, int arr_size,
                       int bit_off, int bit_width) {
    Node *n;
    n = nd_new(ND_MEMBER);
    n->lhs = lhs;
    n->val = offset;
    n->offset = -1;      /* MEMBER: function-pointer signature base (ps_fptypes), -1 = none */
    n->nparams = 0;      /* MEMBER: ... and its parameter count */
    n->ty = mty;
    n->is_array = is_arr;
    n->val_hi = arr_size;
    n->bit_off = bit_off;
    n->bit_width = bit_width;
    n->is_vol = lhs != NULL && lhs->is_vol;     /* a member of a volatile struct */
    return n;
}

/* The type a bit-field's value promotes to (6.3.1.1p2), or -1 when e is
 * not a bit-field or keeps its declared type.  Narrower than int, every
 * value fits in int, unsigned or not; exactly as wide, an unsigned one is
 * unsigned int.  A wider one -- a long long bit-field -- stays what it
 * is.  This is clang's reading for the long long bit-fields 6.3.1.1
 * leaves to the implementation, so the two compilers agree. */
static int nd_bf_promoted(Node *e) {
    if (!e || e->kind != ND_MEMBER || e->bit_width <= 0) return -1;
    if (e->bit_width < 32) return TY_INT;
    if (e->bit_width == 32) return TY_INT | (e->ty & TY_UNSIGNED);
    return -1;
}

static Node *nd_goto(int label_id) {
    Node *n;
    n = nd_new(ND_GOTO);
    n->val = label_id;
    return n;
}

static Node *nd_label(int label_id, Node *stmt) {
    Node *n;
    n = nd_new(ND_LABEL);
    n->val = label_id;
    n->body = stmt;
    return n;
}

static Node *nd_func_ref(char *nm) {
    Node *n;
    n = nd_new(ND_FUNC_REF);
    n->name = strdup(nm);
    n->ty = TY_INT;
    return n;
}

static Node *nd_call_ptr(Node *callee, Node *a, int na) {
    Node *n;
    n = nd_new(ND_CALL_PTR);
    n->lhs = callee;
    n->args = a;
    n->nparams = na;
    n->ty = TY_INT;
    return n;
}

static Node *nd_asm(char *tmpl, Node *out, Node *in, int kind, int nin) {
    Node *n;
    n = nd_new(ND_ASM);
    n->name = strdup(tmpl);
    n->lhs = out;
    n->args = in;
    n->val = kind;
    n->nparams = nin;
    if (out) n->ty = out->ty;
    else n->ty = TY_INT;
    return n;
}

/* C types (docs/TYPES.md): after the struct tables they index. */
#include "ctype.h"
