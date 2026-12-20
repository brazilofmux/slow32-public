/* s32-ld-port.c -- cc-min compatible linker for .s32o/.s32a -> .s32x
 *
 * Full-featured linker matching the stage03 reference linker.
 * Supports:
 *   - Multiple .s32o object files with section merging
 *   - .s32a archive iterative pull loop
 *   - The seven relocation types (7 and 8, once PC-relative, are refused)
 *   - JAL veneer islands (start/end/interior, GitHub issue 85)
 *   - Linker-defined symbols (__bss_start, __mmio_base, etc.)
 *   - Dynamic expression resolution for __mmio_base+N patterns
 *
 * Porting constraints (cc-min subset C):
 *   - No postfix ++/-- (use x = x + 1)
 *   - No ~expr (use constant equivalents)
 *   - No void* return types (use char*)
 *   - No for(;;) (use while(1))
 *   - No block-scoped declarations
 *   - All arrays are globals (no large local arrays)
 */

/* === Inlined header (s32ld_min.h) === */

/* Standard file handles */

/* FILE, the streams, NULL, EOF and SEEK_* are <stdio.h>'s (stage08's: the
 * build passes its include directory to whichever compiler builds this) */
#include <stdio.h>

/* Grow-on-demand read-only data (s32vec.h).  Declared explicitly, as in
 * s32-as.c: <stdlib.h> is not included, and the implicit int return
 * cannot hold a pointer. */
char *malloc(int size);
char *realloc(char *ptr, int size);
void exit(int status);

#include "s32vec.h"

#define S32O_MAGIC 0x5333324F
#define S32X_MAGIC 0x53333258
#define S32A_MAGIC 0x53333241

#define SEC_CODE   1
#define SEC_DATA   2
#define SEC_BSS    3
#define SEC_RODATA 4

#define SF_XRA   0x0D
#define SF_WRA   0x0E
#define SF_RA    0x0C

#define REL_32         1
#define REL_HI20       2
#define REL_LO12       3
#define REL_BRANCH     4
#define REL_JAL        5
#define REL_CALL       6
#define REL_ABS32      32

#define BIND_LOCAL  0
#define BIND_GLOBAL 1
#define BIND_WEAK   2
#define BIND_COMMON 3

#define MASK5   0x1F
#define MASK6   0x3F
#define MASK7   0x7F
#define MASK8   0xFF
#define MASK10  0x3FF
#define MASK12  0xFFF
#define MASK20  0xFFFFF
#define HALF12  0x800

#define OP_STB 0x38
#define OP_STH 0x39
#define OP_STW 0x3A

#define S_MASK 0x01FFF07F
#define B_MASK 0x01FFF07F

#define STACK_SIZE    1048576
/* Unmapped space between the stack's end and what lies below it, so a
 * stack overflow faults.  The window and the heap began right under the
 * stack with --heap-size max, and when a heap size grew the address
 * space, so an overflow wrote into the host window and the heap in
 * silence: cc.s32x on a nesting too deep for its stack did so, and
 * failed later in the I/O (selfhost ISSUES-145). */
#define STACK_GUARD   65536
#define MEM_PAGES_MIN 65536        /* 256MB in 4KB pages: the floor of the address space */
#define MEM_PAGES_MAX 524288       /* 2GB: past it an address is negative as an int */
#define HEAP_GAP      0x4000000
#define CODE_LIMIT_MIN 0x100000
#define PAGE_MASK     0xFFFFF000

#define S32X_HDR_SZ 64
#define S32X_SEC_SZ 28
#define S32O_SEC_SZ 32
#define S32O_SYM_SZ 16
#define S32O_REL_SZ 16

#define S32_MACHINE  0x32
#define S32_ENDIAN   0x01
#define S32X_FLAG_WXORX 0x01
#define S32X_FLAG_MMIO  0x80

#define SEC_SYMTAB     0x0021
#define SEC_STRTAB_SYM 0x0022

int strcmp(char *a, char *b);
int strlen(char *s);
char *strchr(char *s, int c);
char *memcpy(char *dst, char *src, int n);
char *memset(char *dst, int c, int n);


/* === End inlined header === */

/* === Buffer size constants === */
/* The merged sections and the input file grow (sv_grow).  Read-only data
 * did first (selfhost ISSUES-99: SQLite's literal pool); code, data and
 * the file were a fixed 8MB, 1MB and 4MB until selfhost ISSUES-145, and
 * an initialized array of 1.6MB was "section buffer overflow". */
/* Raised from 2048: s12cc.c crossed it simply by growing (the stage08
 * inliner's ~7 functions were enough), and a per-object symbol ceiling
 * is a poor thing to fail a self-host on.  Costs one int array --
 * sym_map, 8KB -> 32KB. */
#define MAX_MEMBERS  512
#define OUT_STRTAB_SZ 32768

/* === Merged section buffers === */
char *text_buf;
int text_cap;
char *data_buf;
int data_cap;
char *rodata_buf;
int rodata_cap;
int text_sz;
int data_sz;
int rodata_sz;
int bss_sz;
/* the largest alignment a contribution to each merged section asked for:
 * contributions are aligned relative to the section's start, so the start
 * must be aligned to the largest of them (layout_sections) */
int data_maxalign;
int rodata_maxalign;
int bss_maxalign;

/* JAL veneer islands.  Same geometry as the host linker: 32KB at the
 * start and end of .text, plus interior islands between input units
 * every S32_ISLAND_STRIDE, never inside a unit. */
#define S32_MAX_ISLANDS 32
#define S32_MAX_VENEERS 4096
#define S32_MAX_TEXT_PARTS 512
#define S32_JAL_MIN (-1048576)
#define S32_JAL_MAX  1048574
#define S32_VENEER_BYTES 12
#define S32_VENEER_ISLAND 0x8000
#define S32_ISLAND_STRIDE 0x000F0000

int gap_off[S32_MAX_ISLANDS];
int gap_size[S32_MAX_ISLANDS];
int gap_used[S32_MAX_ISLANDS];
int ngaps;

int veneer_target[S32_MAX_VENEERS];
int veneer_vaddr[S32_MAX_VENEERS];
int nveneers;

int text_part_off[S32_MAX_TEXT_PARTS];
int text_part_sz[S32_MAX_TEXT_PARTS];
int text_part_cnt;

int island_cuts[S32_MAX_ISLANDS];

int code_size_arg;

int init_array_base;
int init_array_end_off;

/* === Global symbol table (parallel arrays) === */
int *gsym_noff;
int *gsym_nlen;
int *gsym_val;
int *gsym_sec;
int *gsym_bind;
int *gsym_def;
char *gsym_nbuf;
int gsym_nbuf_cap;
int gsym_cnt;
int gsym_nptr;

/* === Global relocation table (parallel arrays) === */
int *grel_off;
int *grel_sec;
int *grel_typ;
int *grel_add;
int *grel_sym;
int *grel_lsec;   /* the local symbol's section and value, when grel_sym is SYM_LOCAL_REL */
int *grel_lval;
int grel_cnt;

/* === Layout variables === */
int text_va;
int rodata_va;
int data_va;
int bss_va;
int bss_end_va;
int heap_va;
int mmio_sz;
int mmio_va;
int entry_pt;

/* === File I/O buffer === */
char *file_buf;
int file_cap;

/* === Per-file state === */
#define MAX_OBJ_SEC 32
int sec_base_by_idx[MAX_OBJ_SEC];
int *sym_map;
/* An object's local symbols stay its own: their section and value are
 * kept here while the object is merged and copied onto each relocation
 * that names one (grel_lsec, grel_lval), and sym_map holds -2 - i for
 * local i.  They used to take gsym slots, and a unit with 4,000 string
 * literals -- stage08 cc labels every one -- filled the 4096-entry table
 * (GitHub issue 125). */
int *lsym_sec;
int *lsym_val;
int file_sym_cap;
#define SYM_LOCAL_REL (-2)

/* Object header parse state */
int obj_nsec;
int obj_nsym;
int obj_sec_off;
int obj_sym_off;
int obj_str_off;

/* === Archive state === */
char *ar_symtab;
int ar_symtab_cap;
char *ar_memtab;
int ar_memtab_cap;
char *ar_strtab;
int ar_strtab_cap;
char mem_loaded[MAX_MEMBERS];
int ar_nmembers;
int ar_mem_off;
int ar_nsymbols;
int ar_sym_off;
int ar_str_off;
int ar_str_sz;

/* === Output state === */
char out_strtab[OUT_STRTAB_SZ];
int out_strtab_sz;

/* Write buffer for header/section entries */
char wb_buf[64];

/* Link error flag */
int link_error;

/* MMIO size from command line */
int mmio_size_arg;

/* Heap reserved below the MMIO window (--heap-size); HEAP_GAP when absent */
int heap_size_arg;
/* The stack below stack_base_va (--stack-size; STACK_SIZE when absent),
 * STACK_GUARD under it, then the MMIO window and the heap under that
 * with --heap-size max: a program that recurses deep needs it said
 * (cc.s32x does), and past it faults. */
int stack_size_arg;

/* The address space (docs/plans/memory-size.md): the parts added up,
 * at least 256MB and at least --mem-size (mem_kb_arg, in KB; 0 when
 * absent), at most 2GB; the stack at its top, stack_base_va. */
int mem_kb_arg;
int heap_size_given;
unsigned mem_size_va;
int stack_base_va;

/* Pack sections flag: 1=packed (default), 0=fixed 1MB floor */
int pack_sections;


/* Emitted symbol table (parallel arrays) */

int *emit_sym_noff;
int *emit_sym_val;
int *emit_sym_sec;
int *emit_sym_type;
int *emit_sym_bind;
int *emit_sym_size;
int emit_sym_cnt;

char *sym_strtab;
int sym_strtab_sz;
int sym_strtab_cap;

/* === The tables that grow (s32vec.h) ===
 * Global symbols, relocations, and the executable's symbol table were
 * fixed: 4096 symbols ("gsym table full" for C11 5.2.4.1's 4095
 * external identifiers and the library), and past 32768 relocations or
 * 4096 emitted symbols the rest were dropped without a word -- the
 * relocations, so a large program linked wrong. */
int gsym_cap;
int grel_cap;
int emit_sym_cap;

void file_sym_room(int need) {
    int c;
    if (need <= file_sym_cap) return;
    c = file_sym_cap; sym_map = (int *)sv_grow((char *)sym_map, &c, need, 4, "object symbols");
    c = file_sym_cap; lsym_sec = (int *)sv_grow((char *)lsym_sec, &c, need, 4, "object symbols");
    c = file_sym_cap; lsym_val = (int *)sv_grow((char *)lsym_val, &c, need, 4, "object symbols");
    file_sym_cap = c;
}

/* The objects' named locals, for the executable's symbol table: a static
 * function or table, so that a profile can tell it from the global before
 * it.  Assembler-private labels and sections not linked are left out. */
char *lout_nbuf;
int lout_nbuf_cap;
int lout_nbuf_sz;
int *lout_noff;
int *lout_sec;
int *lout_val;
int lout_cap;
int lout_cnt;

void lout_add(char *name, int sec, int val) {
    int c;
    int n;
    int i;
    if (name[0] == '.' || (name[0] >= '0' && name[0] <= '9')) return;
    if (sec != SEC_CODE && sec != SEC_DATA && sec != SEC_BSS && sec != SEC_RODATA) return;
    n = strlen(name);
    lout_nbuf = sv_grow(lout_nbuf, &lout_nbuf_cap, lout_nbuf_sz + n + 1, 1, "local symbol names");
    i = 0;
    while (i <= n) {
        lout_nbuf[lout_nbuf_sz + i] = name[i];
        i = i + 1;
    }
    if (lout_cnt + 1 > lout_cap) {
        c = lout_cap; lout_noff = (int *)sv_grow((char *)lout_noff, &c, lout_cnt + 1, 4, "local symbols");
        c = lout_cap; lout_sec = (int *)sv_grow((char *)lout_sec, &c, lout_cnt + 1, 4, "local symbols");
        c = lout_cap; lout_val = (int *)sv_grow((char *)lout_val, &c, lout_cnt + 1, 4, "local symbols");
        lout_cap = c;
    }
    lout_noff[lout_cnt] = lout_nbuf_sz;
    lout_sec[lout_cnt] = sec;
    lout_val[lout_cnt] = val;
    lout_cnt = lout_cnt + 1;
    lout_nbuf_sz = lout_nbuf_sz + n + 1;
}

int *gsym_comm_sz;  /* the largest size and alignment of its common symbols */
int *gsym_comm_al;

void gsym_room(int need) {
    int c;
    if (need <= gsym_cap) return;
    c = gsym_cap; gsym_noff = (int *)sv_grow((char *)gsym_noff, &c, need, 4, "symbols");
    c = gsym_cap; gsym_nlen = (int *)sv_grow((char *)gsym_nlen, &c, need, 4, "symbols");
    c = gsym_cap; gsym_val = (int *)sv_grow((char *)gsym_val, &c, need, 4, "symbols");
    c = gsym_cap; gsym_sec = (int *)sv_grow((char *)gsym_sec, &c, need, 4, "symbols");
    c = gsym_cap; gsym_bind = (int *)sv_grow((char *)gsym_bind, &c, need, 4, "symbols");
    c = gsym_cap; gsym_def = (int *)sv_grow((char *)gsym_def, &c, need, 4, "symbols");
    c = gsym_cap; gsym_comm_sz = (int *)sv_grow((char *)gsym_comm_sz, &c, need, 4, "symbols");
    c = gsym_cap; gsym_comm_al = (int *)sv_grow((char *)gsym_comm_al, &c, need, 4, "symbols");
    gsym_cap = c;
}

void grel_room(int need) {
    int c;
    if (need <= grel_cap) return;
    c = grel_cap; grel_off = (int *)sv_grow((char *)grel_off, &c, need, 4, "relocations");
    c = grel_cap; grel_sec = (int *)sv_grow((char *)grel_sec, &c, need, 4, "relocations");
    c = grel_cap; grel_typ = (int *)sv_grow((char *)grel_typ, &c, need, 4, "relocations");
    c = grel_cap; grel_add = (int *)sv_grow((char *)grel_add, &c, need, 4, "relocations");
    c = grel_cap; grel_sym = (int *)sv_grow((char *)grel_sym, &c, need, 4, "relocations");
    c = grel_cap; grel_lsec = (int *)sv_grow((char *)grel_lsec, &c, need, 4, "relocations");
    c = grel_cap; grel_lval = (int *)sv_grow((char *)grel_lval, &c, need, 4, "relocations");
    grel_cap = c;
}

void emit_sym_room(int need) {
    int c;
    if (need <= emit_sym_cap) return;
    c = emit_sym_cap; emit_sym_noff = (int *)sv_grow((char *)emit_sym_noff, &c, need, 4, "symbol table");
    c = emit_sym_cap; emit_sym_val = (int *)sv_grow((char *)emit_sym_val, &c, need, 4, "symbol table");
    c = emit_sym_cap; emit_sym_sec = (int *)sv_grow((char *)emit_sym_sec, &c, need, 4, "symbol table");
    c = emit_sym_cap; emit_sym_type = (int *)sv_grow((char *)emit_sym_type, &c, need, 4, "symbol table");
    c = emit_sym_cap; emit_sym_bind = (int *)sv_grow((char *)emit_sym_bind, &c, need, 4, "symbol table");
    c = emit_sym_cap; emit_sym_size = (int *)sv_grow((char *)emit_sym_size, &c, need, 4, "symbol table");
    emit_sym_cap = c;
}

/* === Helper functions === */

int rd32(char *buf, int off) {
    int b0;
    int b1;
    int b2;
    int b3;
    b0 = buf[off] & 255;
    b1 = buf[off + 1] & 255;
    b2 = buf[off + 2] & 255;
    b3 = buf[off + 3] & 255;
    return b0 | (b1 << 8) | (b2 << 16) | (b3 << 24);
}

int rd16(char *buf, int off) {
    int b0;
    int b1;
    b0 = buf[off] & 255;
    b1 = buf[off + 1] & 255;
    return b0 | (b1 << 8);
}

int rd8(char *buf, int off) {
    return buf[off] & 255;
}

void wr32(char *buf, int off, int val) {
    buf[off] = val & 255;
    buf[off + 1] = (val >> 8) & 255;
    buf[off + 2] = (val >> 16) & 255;
    buf[off + 3] = (val >> 24) & 255;
}

void wr16(char *buf, int off, int val) {
    buf[off] = val & 255;
    buf[off + 1] = (val >> 8) & 255;
}

int align4(int n) {
    return (n + 3) & (-4);
}

int align_to(int n, int a) {
    return (n + a - 1) & (0 - a);
}

int align16(int n) {
    return (n + 15) & (-16);
}

int page_align(int n) {
    return (n + 4095) & PAGE_MASK;
}

int max_val(int a, int b) {
    if (a > b) return a;
    return b;
}

int streq(char *a, char *b) {
    return strcmp(a, b) == 0;
}

/* NUL-terminated string length in file_buf starting at offset */
int fbuf_strlen(int off) {
    int len;
    len = 0;
    while (file_buf[off + len] != 0) {
        len = len + 1;
    }
    return len;
}

/* String comparison: name (NUL-terminated) vs gsym entry */
int name_eq_gsym(char *name, int idx) {
    int noff;
    int nlen;
    int i;
    noff = gsym_noff[idx];
    nlen = gsym_nlen[idx];
    i = 0;
    while (i < nlen) {
        if (name[i] == 0) return 0;
        if (name[i] != gsym_nbuf[noff + i]) return 0;
        i = i + 1;
    }
    if (name[nlen] != 0) return 0;
    return 1;
}

/* === File I/O === */

int read_file(char *path) {
    FILE *f;
    int sz;
    int nr;
    f = fopen(path, "rb");
    if (!f) {
        fputs("error: cannot open ", stderr);
        fputs(path, stderr);
        fputc('\n', stderr);
        return -1;
    }
    fseek(f, 0, SEEK_END);
    sz = ftell(f);
    if (sz < 0) {
        fputs("error: cannot read ", stderr);
        fputs(path, stderr);
        fputc('\n', stderr);
        fclose(f);
        return -1;
    }
    file_buf = sv_grow(file_buf, &file_cap, sz + 1, 1, "input file");
    fseek(f, 0, SEEK_SET);
    if (sz > 0) {
        nr = fread(file_buf, 1, sz, f);
        if (nr != sz) {
            fputs("error: short read: ", stderr);
            fputs(path, stderr);
            fputc('\n', stderr);
            fclose(f);
            return -1;
        }
    }
    fclose(f);
    return sz;
}

/* === Output string table === */

void ostrtab_init() {
    out_strtab[0] = 0;
    out_strtab_sz = 1;
}

int ostrtab_add(char *s, int slen) {
    int off;
    int i;
    off = out_strtab_sz;
    if (off + slen + 1 > OUT_STRTAB_SZ) return off;
    i = 0;
    while (i < slen) {
        out_strtab[off + i] = s[i];
        i = i + 1;
    }
    out_strtab[off + slen] = 0;
    out_strtab_sz = off + slen + 1;
    return off;
}

/* === Symbol table === */

int gsym_find(char *name) {
    int i;
    i = 0;
    while (i < gsym_cnt) {
        if (name_eq_gsym(name, i)) return i;
        i = i + 1;
    }
    return -1;
}

int gsym_add_name(char *name, int len) {
    int off;
    int i;
    off = gsym_nptr;
    gsym_nbuf = sv_grow(gsym_nbuf, &gsym_nbuf_cap, off + len + 1, 1, "symbol names");
    i = 0;
    while (i < len) {
        gsym_nbuf[off + i] = name[i];
        i = i + 1;
    }
    gsym_nptr = off + len;
    return off;
}

int gsym_add_new(char *name, int sec, int val, int bind, int def) {
    int idx;
    int nlen;
    int noff;
    gsym_room(gsym_cnt + 1);
    idx = gsym_cnt;
    nlen = strlen(name);
    noff = gsym_add_name(name, nlen);
    gsym_noff[idx] = noff;
    gsym_nlen[idx] = nlen;
    gsym_sec[idx] = sec;
    gsym_val[idx] = val;
    gsym_bind[idx] = bind;
    gsym_def[idx] = def;
    gsym_cnt = gsym_cnt + 1;
    return idx;
}

int gsym_upsert(char *name, int sec, int val, int bind) {
    int idx;
    int def;
    idx = gsym_find(name);
    if (idx < 0) {
        /* Not found -- add new */
        if (sec != 0) {
            def = 1;
        } else {
            def = 0;
        }
        return gsym_add_new(name, sec, val, bind, def);
    }
    /* Found -- handle based on binding priority */
    if (sec != 0) {
        if (gsym_def[idx] == 0) {
            /* Was undefined, now defined -- always update */
            gsym_sec[idx] = sec;
            gsym_val[idx] = val;
            gsym_bind[idx] = bind;
            gsym_def[idx] = 1;
        } else if (gsym_def[idx] == 2) {
            /* Linker-defined -- keep linker definition */
        } else if (gsym_bind[idx] == BIND_WEAK) {
            /* Existing is weak -- replace with new (strong or weak) */
            gsym_sec[idx] = sec;
            gsym_val[idx] = val;
            gsym_bind[idx] = bind;
        } else if (bind != BIND_WEAK) {
            /* Both strong -- error on multiple definition (allow BSS merging) */
            if (gsym_sec[idx] != SEC_BSS || sec != SEC_BSS) {
                fputs("error: multiple definition of '", stderr);
                fputs(name, stderr);
                fputs("'\n", stderr);
                link_error = 1;
            }
        }
        /* else: existing is strong, new is weak -- keep existing */
    }
    return idx;
}

/* An undefined symbol stays weak only while every reference to it is
 * weak, and then resolves to 0 (gsym_va_rel), as in ELF: the runtime's
 * locale hooks (__s32_locale_strcoll and the rest, locale_impl.h) are
 * weak references that code tests before calling. */
int gsym_add_undef(char *name, int bind) {
    int idx;
    idx = gsym_find(name);
    if (idx < 0) {
        if (bind != BIND_WEAK) bind = BIND_GLOBAL;
        return gsym_add_new(name, 0, 0, bind, 0);
    }
    if (gsym_def[idx] == 0 && bind != BIND_WEAK) gsym_bind[idx] = BIND_GLOBAL;
    return idx;
}

/* === Section helpers === */

char *sec_buf(int sec_type) {
    if (sec_type == SEC_CODE) return text_buf;
    if (sec_type == SEC_DATA) return data_buf;
    if (sec_type == SEC_RODATA) return rodata_buf;
    return NULL;
}

int sec_sz_get(int sec_type) {
    if (sec_type == SEC_CODE) return text_sz;
    if (sec_type == SEC_DATA) return data_sz;
    if (sec_type == SEC_BSS) return bss_sz;
    if (sec_type == SEC_RODATA) return rodata_sz;
    return 0;
}

void sec_sz_set(int sec_type, int val) {
    if (sec_type == SEC_CODE) text_sz = val;
    if (sec_type == SEC_DATA) data_sz = val;
    if (sec_type == SEC_BSS) bss_sz = val;
    if (sec_type == SEC_RODATA) rodata_sz = val;
}

int sec_va_get(int sec_type) {
    if (sec_type == SEC_CODE) return text_va;
    if (sec_type == SEC_DATA) return data_va;
    if (sec_type == SEC_BSS) return bss_va;
    if (sec_type == SEC_RODATA) return rodata_va;
    return 0;
}

/* === Parse .s32o header === */

int parse_obj_header() {
    int magic;
    magic = rd32(file_buf, 0);
    if (magic != S32O_MAGIC) {
        fputs("error: bad .s32o magic\n", stderr);
        return 0;
    }
    obj_nsec = rd32(file_buf, 12);
    obj_sec_off = rd32(file_buf, 16);
    obj_nsym = rd32(file_buf, 20);
    obj_sym_off = rd32(file_buf, 24);
    obj_str_off = rd32(file_buf, 28);
    return 1;
}

/* === Merge sections from current .s32o === */

void merge_sections() {
    int i;
    int sec_off;
    int stype;
    int ssize;
    int sfileoff;
    int sname_off;
    int salign;
    int merge_type;
    int base;
    int cur_sz;
    char *dst;
    char *src;
    char *sname;
    int j;

    i = 0;
    while (i < MAX_OBJ_SEC) {
        sec_base_by_idx[i] = 0;
        i = i + 1;
    }

    i = 0;
    while (i < obj_nsec) {
        sec_off = i * S32O_SEC_SZ + obj_sec_off;
        stype = rd32(file_buf, sec_off + 4);
        ssize = rd32(file_buf, sec_off + 12);
        sfileoff = rd32(file_buf, sec_off + 16);
        sname_off = rd32(file_buf, sec_off + 0);
        salign = rd32(file_buf, sec_off + 20);
        if (salign < 4) salign = 4;

        merge_type = stype;
        if (stype == 0x10 || stype == 0x11 || stype == 0x20) {
            merge_type = SEC_RODATA;
        }

        if (merge_type == SEC_CODE || merge_type == SEC_DATA ||
            merge_type == SEC_BSS || merge_type == SEC_RODATA) {

            /* Compute aligned base in merged section */
            cur_sz = sec_sz_get(merge_type);
            if (cur_sz > 0) {
                base = align_to(cur_sz, salign);
            } else {
                base = 0;
            }

            if (merge_type == SEC_DATA && salign > data_maxalign) data_maxalign = salign;
            if (merge_type == SEC_RODATA && salign > rodata_maxalign) rodata_maxalign = salign;
            if (merge_type == SEC_BSS && salign > bss_maxalign) bss_maxalign = salign;

            /* Record base for symbol/reloc adjustment (per section index) */
            if (i < MAX_OBJ_SEC) {
                sec_base_by_idx[i] = base;
            }

            /* Copy data (skip BSS) */
            if (merge_type != SEC_BSS) {
                /* Grown even with no bytes to copy, so each buffer covers
                 * its section's size whenever the output is written. */
                if (merge_type == SEC_RODATA)
                    rodata_buf = sv_grow(rodata_buf, &rodata_cap, base + ssize, 1, "rodata");
                if (merge_type == SEC_CODE)
                    text_buf = sv_grow(text_buf, &text_cap, base + ssize, 1, "code");
                if (merge_type == SEC_DATA)
                    data_buf = sv_grow(data_buf, &data_cap, base + ssize, 1, "data");
                if (ssize > 0 && sfileoff > 0) {
                    dst = sec_buf(merge_type) + base;
                    src = file_buf + sfileoff;
                    j = 0;
                    while (j < ssize) {
                        dst[j] = src[j];
                        j = j + 1;
                    }
                }
            }

            /* Update merged section size */
            sec_sz_set(merge_type, base + ssize);

            if (merge_type == SEC_CODE) {
                if (text_part_cnt < S32_MAX_TEXT_PARTS) {
                    text_part_off[text_part_cnt] = base;
                    text_part_sz[text_part_cnt] = ssize;
                    text_part_cnt = text_part_cnt + 1;
                }
            }

            /* Track .init_array */
            if (merge_type == SEC_DATA && sname_off > 0) {
                sname = file_buf + obj_str_off + sname_off;
                if (streq(sname, ".init_array")) {
                    if (init_array_end_off == 0) {
                        init_array_base = base;
                    }
                    init_array_end_off = base + ssize;
                }
            }
        }

        i = i + 1;
    }
}

/* === Merge symbols from current .s32o === */

void merge_symbols() {
    int i;
    int ent_off;
    int sy_noff;
    int sy_val;
    int sy_sec;
    int sy_bind;
    int sy_sectype;
    char *name;
    int name_off;
    int name_len;
    int gidx;

    file_sym_room(obj_nsym);

    i = 0;
    while (i < obj_nsym) {
        ent_off = i * S32O_SYM_SZ + obj_sym_off;
        sy_noff = rd32(file_buf, ent_off);
        sy_val = rd32(file_buf, ent_off + 4);
        sy_sec = rd16(file_buf, ent_off + 8);
        sy_bind = rd8(file_buf, ent_off + 11);

        /* Get name from string table */
        name_off = obj_str_off + sy_noff;
        name = file_buf + name_off;

        if (sy_sec == 0) {
            /* Undefined symbol */
            if (sy_bind == BIND_LOCAL) {
                gidx = -1;
            } else {
                gidx = gsym_add_undef(name, sy_bind);
                if (sy_bind == BIND_COMMON) {
                    if (rd32(file_buf, ent_off + 12) > gsym_comm_sz[gidx]) gsym_comm_sz[gidx] = rd32(file_buf, ent_off + 12);
                    if (sy_val > gsym_comm_al[gidx]) gsym_comm_al[gidx] = sy_val;
                }
            }
        } else {
            /* Defined: get section type from section table */
            sy_sectype = rd32(file_buf, (sy_sec - 1) * S32O_SEC_SZ + obj_sec_off + 4);
            if (sy_sectype == 0x10 || sy_sectype == 0x11 || sy_sectype == 0x20) {
                sy_sectype = SEC_RODATA;
            }

            /* Adjust value by section base offset (per section index) */
            sy_val = sec_base_by_idx[sy_sec - 1] + sy_val;

            if (sy_bind == BIND_LOCAL) {
                /* Locals are file-scoped: kept here, not in gsym */
                lsym_sec[i] = sy_sectype;
                lsym_val[i] = sy_val;
                lout_add(name, sy_sectype, sy_val);
                gidx = -2 - i;
            } else {
                gidx = gsym_upsert(name, sy_sectype, sy_val, sy_bind);
            }
        }

        sym_map[i] = gidx;
        i = i + 1;
    }
}

/* === Merge relocations from current .s32o === */

void merge_relocs() {
    int i;
    int li;
    int sec_off;
    int stype;
    int merge_type;
    int nrelocs;
    int reloc_off;
    int r;
    int roff;
    int rl_off;
    int rl_sym;
    int rl_typ;
    int rl_add;
    int mapped_sym;

    i = 0;
    while (i < obj_nsec) {
        sec_off = i * S32O_SEC_SZ + obj_sec_off;
        stype = rd32(file_buf, sec_off + 4);
        nrelocs = rd32(file_buf, sec_off + 24);
        reloc_off = rd32(file_buf, sec_off + 28);

        merge_type = stype;
        if (stype == 0x10 || stype == 0x11 || stype == 0x20) {
            merge_type = SEC_RODATA;
        }
        /* A section not laid out has nothing to relocate: .eh_frame,
         * .eh_frame_hdr and .gcc_except_table (0x30-0x32), which clang
         * emits for C too, are C++ exception machinery this linker does
         * not build (tools/linker/s32-ld.c does).  Their relocations
         * were applied into an empty section, "reloc target out of
         * range", so no clang object linked here.  A program that needs
         * them names __eh_frame_start, undefined here. */
        if (!(merge_type == SEC_CODE || merge_type == SEC_DATA ||
              merge_type == SEC_BSS || merge_type == SEC_RODATA)) {
            nrelocs = 0;
        }

        r = 0;
        while (r < nrelocs) {
            roff = reloc_off + r * S32O_REL_SZ;
            rl_off = rd32(file_buf, roff);
            rl_sym = rd32(file_buf, roff + 4);
            rl_typ = rd32(file_buf, roff + 8);
            rl_add = rd32(file_buf, roff + 12);

            grel_room(grel_cnt + 1);
            {
                grel_add[grel_cnt] = rl_add;
                grel_typ[grel_cnt] = rl_typ;

                /* Map file-local symbol to gsym, or carry a local's place */
                if (rl_sym < obj_nsym) {
                    mapped_sym = sym_map[rl_sym];
                } else {
                    mapped_sym = -1;
                }
                grel_lsec[grel_cnt] = 0;
                grel_lval[grel_cnt] = 0;
                if (mapped_sym <= -2) {
                    li = -2 - mapped_sym;
                    grel_lsec[grel_cnt] = lsym_sec[li];
                    grel_lval[grel_cnt] = lsym_val[li];
                    mapped_sym = SYM_LOCAL_REL;
                }
                grel_sym[grel_cnt] = mapped_sym;

                /* Adjust offset by section base (per section index) */
                grel_off[grel_cnt] = rl_off + sec_base_by_idx[i];

                /* Store section type and file index */
                grel_sec[grel_cnt] = merge_type;

                grel_cnt = grel_cnt + 1;
            }

            r = r + 1;
        }

        i = i + 1;
    }
}

/* === Link object file === */

void link_obj(char *path) {
    int sz;
    int i;

    fputs("Loading: ", stderr);
    fputs(path, stderr);
    fputc('\n', stderr);


    sz = read_file(path);
    if (sz < 0) {
        link_error = 1;
        return;
    }

    if (!parse_obj_header()) {
        link_error = 1;
        return;
    }

    /* Clear sym_map */
    i = 0;
    while (i < file_sym_cap) {
        sym_map[i] = 0;
        i = i + 1;
    }

    merge_sections();
    if (link_error) return;
    merge_symbols();
    if (link_error) return;
    merge_relocs();
}

/* === Archive loading === */

/* Get name of archive symbol at index */
char *ar_sym_name(int idx) {
    int name_off;
    name_off = rd32(ar_symtab, idx * 8);
    if (name_off >= ar_str_sz) return ar_strtab;
    return ar_strtab + name_off;
}

/* Get member index for archive symbol */
int ar_sym_member(int idx) {
    return rd32(ar_symtab, idx * 8 + 4);
}

/* Get file offset of archive member */
int ar_mem_offset(int idx) {
    return rd32(ar_memtab, idx * 24 + 4);
}

/* Get size of archive member */
int ar_mem_size(int idx) {
    return rd32(ar_memtab, idx * 24 + 8);
}

/* Check if symbol name is undefined in gsym table */
int sym_undefined(char *name) {
    int idx;
    idx = gsym_find(name);
    if (idx < 0) return 0;
    return gsym_def[idx] == 0;
}

/* Load archive member into file_buf and link it */
void load_ar_member(FILE *ar_fh, int midx) {
    int mem_off;
    int mem_sz;
    int i;

    if (midx >= ar_nmembers) return;
    if (mem_loaded[midx]) return;
    mem_loaded[midx] = 1;

    mem_sz = ar_mem_size(midx);
    mem_off = ar_mem_offset(midx);

    if (mem_sz < 0) {
        fputs("error: archive member size\n", stderr);
        link_error = 1;
        return;
    }
    file_buf = sv_grow(file_buf, &file_cap, mem_sz + 1, 1, "archive member");

    fseek(ar_fh, mem_off, SEEK_SET);
    if (fread(file_buf, 1, mem_sz, ar_fh) != mem_sz) {
        fputs("error: short read on archive member\n", stderr);
        link_error = 1;
        return;
    }

    if (!parse_obj_header()) {
        link_error = 1;
        return;
    }

    /* Clear sym_map */
    i = 0;
    while (i < file_sym_cap) {
        sym_map[i] = 0;
        i = i + 1;
    }

    merge_sections();
    if (link_error) return;
    merge_symbols();
    if (link_error) return;
    merge_relocs();
}

void link_archive(char *path) {
    FILE *ar_fh;
    int hdr_nmembers;
    int added_any;
    int i;
    int midx;
    char *name;

    fputs("Loading archive: ", stderr);
    fputs(path, stderr);
    fputc('\n', stderr);

    ar_fh = fopen(path, "rb");
    if (!ar_fh) {
        fputs("error: cannot open archive: ", stderr);
        fputs(path, stderr);
        fputc('\n', stderr);
        link_error = 1;
        return;
    }

    /* Read 32-byte archive header */
    if (fread(file_buf, 1, 32, ar_fh) != 32) {
        fputs("error: short archive header\n", stderr);
        fclose(ar_fh);
        link_error = 1;
        return;
    }

    if (rd32(file_buf, 0) != S32A_MAGIC) {
        fputs("error: bad .s32a magic\n", stderr);
        fclose(ar_fh);
        link_error = 1;
        return;
    }

    ar_nmembers = rd32(file_buf, 8);
    ar_mem_off = rd32(file_buf, 12);
    ar_nsymbols = rd32(file_buf, 16);
    ar_sym_off = rd32(file_buf, 20);
    ar_str_off = rd32(file_buf, 24);
    ar_str_sz = rd32(file_buf, 28);

    if (ar_nmembers > MAX_MEMBERS) {
        fputs("error: too many archive members\n", stderr);
        fclose(ar_fh);
        link_error = 1;
        return;
    }
    ar_symtab = sv_grow(ar_symtab, &ar_symtab_cap, ar_nsymbols * 8 + 1, 1, "archive symbols");
    ar_memtab = sv_grow(ar_memtab, &ar_memtab_cap, ar_nmembers * 24 + 1, 1, "archive members");
    ar_strtab = sv_grow(ar_strtab, &ar_strtab_cap, ar_str_sz + 1, 1, "archive names");

    /* Read symbol index */
    fseek(ar_fh, ar_sym_off, SEEK_SET);
    fread(ar_symtab, 1, ar_nsymbols * 8, ar_fh);

    /* Read member table */
    fseek(ar_fh, ar_mem_off, SEEK_SET);
    fread(ar_memtab, 1, ar_nmembers * 24, ar_fh);

    /* Read string table */
    fseek(ar_fh, ar_str_off, SEEK_SET);
    fread(ar_strtab, 1, ar_str_sz, ar_fh);

    /* Clear loaded flags */
    i = 0;
    while (i < MAX_MEMBERS) {
        mem_loaded[i] = 0;
        i = i + 1;
    }

    /* Iterative pull loop */
    while (1) {
        added_any = 0;
        i = 0;
        while (i < ar_nsymbols) {
            midx = ar_sym_member(i);
            if (midx < ar_nmembers) {
                if (!mem_loaded[midx]) {
                    name = ar_sym_name(i);
                    if (sym_undefined(name)) {
                        load_ar_member(ar_fh, midx);
                        added_any = 1;
                    }
                }
            }
            if (link_error) break;
            i = i + 1;
        }
        if (link_error) break;
        if (!added_any) break;
    }

    fclose(ar_fh);
}

/* === Section layout === */

/* Common symbols no object defined: each its place in .bss, once. */
void place_common_symbols() {
    int i;
    i = 0;
    while (i < gsym_cnt) {
        if (gsym_comm_al[i] > 0 && gsym_def[i] == 0) {
            bss_sz = align_to(bss_sz, gsym_comm_al[i]);
            if (gsym_comm_al[i] > bss_maxalign) bss_maxalign = gsym_comm_al[i];
            gsym_sec[i] = SEC_BSS;
            gsym_val[i] = bss_sz;
            gsym_def[i] = 1;
            bss_sz = bss_sz + gsym_comm_sz[i];
        }
        i = i + 1;
    }
}

void layout_sections() {
    int t;
    text_va = 0;
    t = page_align(text_sz);
    if (!pack_sections) {
        if (code_size_arg > 0) {
            if (t < code_size_arg) t = code_size_arg;
        } else {
            if (t < CODE_LIMIT_MIN) t = CODE_LIMIT_MIN;
        }
    }
    if (rodata_maxalign > 4096) t = align_to(t, rodata_maxalign);
    rodata_va = t;
    t = page_align(rodata_va + rodata_sz);
    if (data_maxalign > 4096) t = align_to(t, data_maxalign);
    data_va = t;
    t = data_va + data_sz;
    /* Align the BSS BASE, not merely each contribution's offset within
     * the merged section.  Contributions are placed at align_to(cur_sz,
     * salign) -- an offset relative to bss_va -- so an unaligned bss_va
     * carries straight through to every object in it.  The host linker
     * has always aligned the absolute address here; this one did not,
     * and a real link put .bss at 0x2384D.  It went unnoticed because
     * nothing enforces alignment: every engine permits unaligned word
     * access, and the emulator's S32_TRAP_ON_UNALIGNED is defined but
     * never referenced.  Four was not enough either: the base must take
     * the largest alignment of any contribution -- _Alignas(64) in .bss
     * landed 16 bytes off (selfhost ISSUES-106). */
    t = align4(t);
    if (bss_maxalign > 4) t = align_to(t, bss_maxalign);
    bss_va = t;
    t = bss_va + bss_sz;
    bss_end_va = t;
    heap_va = page_align(t);

    /* the address space, in 4KB pages: through BSS, the heap (its size
     * when the MMIO window follows it or --heap-size said; none for
     * max, which takes what is left), the window and the stack */
    {
        int pages;
        int hp;
        hp = 0;
        if (heap_size_arg != -1 && (mmio_size_arg > 0 || heap_size_given)) hp = heap_size_arg;
        pages = heap_va / 4096 + (hp + 4095) / 4096 +
                (mmio_size_arg + STACK_GUARD + stack_size_arg + 16 + 4095) / 4096;
        if (pages < MEM_PAGES_MIN) pages = MEM_PAGES_MIN;
        if (pages < (mem_kb_arg + 3) / 4) pages = (mem_kb_arg + 3) / 4;
        if (pages > MEM_PAGES_MAX) {
            fputs("error: the program needs more than 2GB of address space\n", stderr);
            link_error = 1;
            pages = MEM_PAGES_MAX;
        }
        mem_size_va = (unsigned)pages * 4096;
        stack_base_va = (int)(mem_size_va - 16);
    }

    if (mmio_size_arg > 0) {
        if (heap_size_arg == -1) {
            /* --heap-size max: the MMIO window just below the stack's
             * guard, the heap everything between the end of BSS and it */
            mmio_va = (stack_base_va - stack_size_arg - STACK_GUARD - mmio_size_arg) & ~4095;
            if (mmio_va < heap_va) mmio_va = heap_va;    /* reported below */
        } else {
            mmio_va = page_align(heap_va + heap_size_arg);
        }
        if (mmio_va + mmio_size_arg > stack_base_va - stack_size_arg - STACK_GUARD ||
            mmio_va < heap_va) {
            fputs("error: --heap-size: heap and MMIO window reach the stack\n",
                  stderr);
            link_error = 1;
        }
    } else {
        mmio_va = 0;
    }
}

/* === Symbol VA computation === */

int map_code_off(int raw) {
    int off;
    int i;
    off = raw;
    i = 0;
    while (i < ngaps) {
        if (raw >= gap_off[i]) {
            off = off + gap_size[i];
        }
        i = i + 1;
    }
    return off;
}

int gap_phys(int gi) {
    int off;
    int i;
    off = gap_off[gi];
    i = 0;
    while (i < ngaps) {
        if (gap_off[i] < gap_off[gi]) {
            off = off + gap_size[i];
        }
        i = i + 1;
    }
    return off;
}

/* The address of offset off in the merged section sec */
int place_va(int sec, int off) {
    if (sec == SEC_CODE) {
        off = map_code_off(off);
    }
    return sec_va_get(sec) + off;
}

int gsym_va(int idx) {
    if (gsym_def[idx] == 2) {
        /* Linker-defined: value is absolute */
        return gsym_val[idx];
    }
    return place_va(gsym_sec[idx], gsym_val[idx]);
}

/* Get gsym name as NUL-terminated string pointer */
/* Note: we need to temporarily NUL-terminate since gsym_nbuf is packed */
char gsym_name_tmp[256];

char *gsym_name_str(int idx) {
    int noff;
    int nlen;
    int i;
    noff = gsym_noff[idx];
    nlen = gsym_nlen[idx];
    if (nlen > 255) nlen = 255;
    i = 0;
    while (i < nlen) {
        gsym_name_tmp[i] = gsym_nbuf[noff + i];
        i = i + 1;
    }
    gsym_name_tmp[nlen] = 0;
    return gsym_name_tmp;
}

/* === Expression resolution === */

/* Parse unsigned decimal from string, return -1 if not a number */
int parse_udec(char *s) {
    int acc;
    int ch;
    if (*s == 0) return -1;
    acc = 0;
    while (*s) {
        ch = *s & 255;
        if (ch < '0' || ch > '9') return -1;
        acc = acc * 10 + (ch - '0');
        s = s + 1;
    }
    return acc;
}

/* Resolve symbol VA for relocation, with expression resolution.
 * Returns value in *out_va, returns 1 on success, 0 on failure. */
char expr_base_buf[256];

int gsym_va_rel(int idx, int *out_va) {
    char *name;
    int i;
    int pos;
    int base_idx;
    int addend;
    int sign;
    char *after;

    if (idx < 0) return 0;

    /* If symbol is defined, just return its VA */
    if (gsym_def[idx] != 0) {
        *out_va = gsym_va(idx);
        return 1;
    }
    /* undefined and only ever referenced weakly: 0 */
    if (gsym_bind[idx] == BIND_WEAK) {
        *out_va = 0;
        return 1;
    }

    /* Symbol is undefined -- try expression resolution */
    name = gsym_name_str(idx);

    /* Look for '+' or '-' in name */
    pos = -1;
    sign = 1;
    i = 1;  /* Start at 1: first char can't be the split point */
    while (name[i] != 0) {
        if (name[i] == '+') {
            pos = i;
            sign = 1;
            break;
        }
        if (name[i] == '-') {
            pos = i;
            sign = -1;
            break;
        }
        i = i + 1;
    }

    if (pos < 0) return 0;

    /* Split into base name and addend */
    i = 0;
    while (i < pos && i < 255) {
        expr_base_buf[i] = name[i];
        i = i + 1;
    }
    expr_base_buf[i] = 0;

    after = name + pos + 1;
    addend = parse_udec(after);
    if (addend < 0) return 0;
    addend = addend * sign;

    /* Look up base symbol */
    base_idx = gsym_find(expr_base_buf);
    if (base_idx < 0) return 0;
    if (gsym_def[base_idx] == 0) return 0;

    *out_va = gsym_va(base_idx) + addend;
    return 1;
}

/* The VA a relocation's symbol resolves to: a local's from its own
 * section and value, anything else through gsym. */
int rel_va(int ridx, int *out_va) {
    int off;
    if (grel_sym[ridx] == SYM_LOCAL_REL) {
        off = grel_lval[ridx];
        if (grel_lsec[ridx] == SEC_CODE) {
            off = map_code_off(off);
        }
        *out_va = sec_va_get(grel_lsec[ridx]) + off;
        return 1;
    }
    return gsym_va_rel(grel_sym[ridx], out_va);
}

/* === Inject linker-defined symbols === */

void inject_sym(char *name, int value) {
    int idx;
    idx = gsym_find(name);
    if (idx < 0) {
        /* Not in table -- add as linker-defined */
        gsym_add_new(name, SEC_CODE, value, BIND_GLOBAL, 2);
    } else {
        /* In table -- update only if undefined */
        if (gsym_def[idx] == 0) {
            gsym_val[idx] = value;
            gsym_def[idx] = 2;
        }
    }
}

void inject_linker_symbols() {
    int heap_end;
    int rodata_end;

    rodata_end = page_align(rodata_va + rodata_sz);

    inject_sym("__bss_start", bss_va);
    inject_sym("__bss_end", bss_end_va);
    inject_sym("__bss_start__", bss_va);
    inject_sym("__bss_end__", bss_end_va);
    inject_sym("_bss_start", bss_va);
    inject_sym("_bss_end", bss_end_va);

    inject_sym("__mmio_base", mmio_va);

    /* Pre-inject common __mmio_base+N variants */
    inject_sym("__mmio_base+4", mmio_va + 4);
    inject_sym("__mmio_base+4096", mmio_va + 4096);
    inject_sym("__mmio_base+4100", mmio_va + 4100);
    inject_sym("__mmio_base+4104", mmio_va + 4104);
    inject_sym("__mmio_base+4108", mmio_va + 4108);
    inject_sym("__mmio_base+8192", mmio_va + 8192);
    inject_sym("__mmio_base+8196", mmio_va + 8196);
    inject_sym("__mmio_base+12300", mmio_va + 12300);
    inject_sym("__mmio_base+16384", mmio_va + 16384);
    inject_sym("__mmio_base+16388", mmio_va + 16388);
    inject_sym("__mmio_base+16392", mmio_va + 16392);
    inject_sym("__mmio_base+16396", mmio_va + 16396);
    inject_sym("__mmio_base+16400", mmio_va + 16400);
    inject_sym("__mmio_base+16404", mmio_va + 16404);
    inject_sym("__mmio_base+16408", mmio_va + 16408);
    inject_sym("__mmio_base+16412", mmio_va + 16412);
    inject_sym("__mmio_base+16416", mmio_va + 16416);
    inject_sym("__mmio_base+16420", mmio_va + 16420);
    inject_sym("__mmio_base+16424", mmio_va + 16424);
    inject_sym("__mmio_base+16428", mmio_va + 16428);
    inject_sym("__mmio_base+16432", mmio_va + 16432);

    inject_sym("__mmio_end", mmio_va + mmio_size_arg);

    inject_sym("__heap_start", heap_va);
    if (mmio_size_arg > 0) {
        heap_end = mmio_va;
    } else {
        heap_end = stack_base_va - stack_size_arg;
    }
    inject_sym("__heap_end", heap_end);

    inject_sym("__stack_base", stack_base_va);
    inject_sym("__stack_top", stack_base_va);
    inject_sym("__stack_end", stack_base_va - stack_size_arg);
    inject_sym("__stack_bottom", stack_base_va - stack_size_arg);
    inject_sym("_stack", stack_base_va);

    inject_sym("__code_start", 0);
    inject_sym("__code_end", page_align(text_sz));

    inject_sym("__rodata_start", rodata_va);
    inject_sym("__rodata_end", rodata_end);

    inject_sym("__data_start", data_va);
    inject_sym("__data_end", bss_va);
    inject_sym("__data_load", data_va);
    inject_sym("__data_load_start", data_va);

    inject_sym("__etext", rodata_end);
    inject_sym("_etext", rodata_end);
    inject_sym("etext", rodata_end);

    inject_sym("__edata", bss_va);
    inject_sym("_edata", bss_va);
    inject_sym("edata", bss_va);

    inject_sym("__end", bss_end_va);
    inject_sym("_end", bss_end_va);
    inject_sym("end", bss_end_va);

    if (init_array_end_off > 0) {
        inject_sym("__init_array_start", data_va + init_array_base);
        inject_sym("__init_array_end", data_va + init_array_end_off);
    } else {
        inject_sym("__init_array_start", 0);
        inject_sym("__init_array_end", 0);
    }
}

/* === Collect symbol table for output === */

/* The output section index of a symbol in merged section sec */
int out_sec_idx(int sec) {
    int sec_idx;
    sec_idx = 0;
    if (sec == SEC_CODE && text_sz > 0) {
        sec_idx = 1;
    } else if (sec == SEC_DATA && data_sz > 0) {
        sec_idx = 1;
        if (text_sz > 0) sec_idx = sec_idx + 1;
    } else if (sec == SEC_BSS && bss_sz > 0) {
        sec_idx = 1;
        if (text_sz > 0) sec_idx = sec_idx + 1;
        if (data_sz > 0) sec_idx = sec_idx + 1;
    } else if (sec == SEC_RODATA && rodata_sz > 0) {
        sec_idx = 1;
        if (text_sz > 0) sec_idx = sec_idx + 1;
        if (data_sz > 0) sec_idx = sec_idx + 1;
        if (bss_sz > 0) sec_idx = sec_idx + 1;
    }
    return sec_idx;
}

/* One entry of the executable's symbol table, its name nlen bytes at name */
void emit_sym_add(char *name, int nlen, int val, int sec_idx, int bind) {
    int soff;
    int j;
    emit_sym_room(emit_sym_cnt + 1);
    sym_strtab = sv_grow(sym_strtab, &sym_strtab_cap, sym_strtab_sz + nlen + 1, 1, "symbol names");
    soff = sym_strtab_sz;
    j = 0;
    while (j < nlen) {
        sym_strtab[soff + j] = name[j];
        j = j + 1;
    }
    sym_strtab[soff + nlen] = 0;
    sym_strtab_sz = soff + nlen + 1;

    emit_sym_noff[emit_sym_cnt] = soff;
    emit_sym_val[emit_sym_cnt] = val;
    emit_sym_sec[emit_sym_cnt] = sec_idx;
    emit_sym_type[emit_sym_cnt] = 0;
    emit_sym_bind[emit_sym_cnt] = bind;
    emit_sym_size[emit_sym_cnt] = 0;
    emit_sym_cnt = emit_sym_cnt + 1;
}

void collect_symtab() {
    int i;
    int sec_idx;

    sym_strtab = sv_grow(sym_strtab, &sym_strtab_cap, 1, 1, "symbol names");
    sym_strtab[0] = 0;
    sym_strtab_sz = 1;
    emit_sym_cnt = 0;

    i = 0;
    while (i < gsym_cnt) {
        if ((gsym_bind[i] == BIND_GLOBAL || gsym_bind[i] == BIND_WEAK) && gsym_def[i] != 0) {
            sec_idx = 0;
            if (gsym_def[i] != 2) sec_idx = out_sec_idx(gsym_sec[i]);
            emit_sym_add(gsym_nbuf + gsym_noff[i], gsym_nlen[i], gsym_va(i), sec_idx, gsym_bind[i]);
        }
        i = i + 1;
    }
    i = 0;
    while (i < lout_cnt) {
        emit_sym_add(lout_nbuf + lout_noff[i], strlen(lout_nbuf + lout_noff[i]),
                     place_va(lout_sec[i], lout_val[i]), out_sec_idx(lout_sec[i]), BIND_LOCAL);
        i = i + 1;
    }
}

/* === JAL veneer islands (GitHub issue 85; host: tools/linker/s32-ld.c) === */

int jal_fits(int off) {
    if (off & 1) return 0;
    if (off < S32_JAL_MIN) return 0;
    if (off > S32_JAL_MAX) return 0;
    return 1;
}

int make_lui(int rd, int abs) {
    int lo12;
    int hi20;
    lo12 = abs & MASK12;
    hi20 = (abs >> 12) & MASK20;
    if (lo12 & HALF12) {
        hi20 = (hi20 + 1) & MASK20;
    }
    return 0x20 | (rd << 7) | (hi20 << 12);
}

int make_addi_lo(int rd, int rs, int abs) {
    int imm;
    imm = abs & MASK12;
    return 0x10 | (rd << 7) | (rs << 15) | (imm << 20);
}

int make_jalr0(int rs) {
    return 0x41 | (rs << 15);
}

void slide_addrs(int from, int delta) {
    int cap;
    int i;
    int v;
    cap = heap_va;
    if (cap == 0 || cap < from) {
        cap = 0x7FFFFFFF;
    }
    if (rodata_va >= from && rodata_va < cap) rodata_va = rodata_va + delta;
    if (data_va >= from && data_va < cap) data_va = data_va + delta;
    if (bss_va >= from && bss_va < cap) bss_va = bss_va + delta;
    if (bss_end_va >= from && bss_end_va <= cap) bss_end_va = bss_end_va + delta;
    if (heap_va >= from && heap_va <= cap) heap_va = heap_va + delta;
    i = 0;
    while (i < gsym_cnt) {
        if (gsym_def[i] == 2) {
            v = gsym_val[i];
            /* Inclusive of cap: __heap_start is injected at heap_va, and
             * heap_va itself uses <=.  Strict < skipped that symbol on
             * the prepend island (from=0).  linker ISSUES-11. */
            if (v >= from && v <= cap) {
                gsym_val[i] = v + delta;
            }
        }
        i = i + 1;
    }
}

void insert_code_gap(int orig_off, int gap) {
    int phys;
    int i;
    int old_sz;
    if (ngaps >= S32_MAX_ISLANDS) {
        fputs("error: too many JAL veneer islands\n", stderr);
        link_error = 1;
        return;
    }
    phys = map_code_off(orig_off);
    old_sz = text_sz;
    text_buf = sv_grow(text_buf, &text_cap, old_sz + gap, 1, "code");
    i = old_sz;
    while (i > phys) {
        i = i - 1;
        text_buf[i + gap] = text_buf[i];
    }
    i = 0;
    while (i < gap) {
        text_buf[phys + i] = 0;
        i = i + 1;
    }
    text_sz = old_sz + gap;
    slide_addrs(text_va + orig_off, gap);
    gap_off[ngaps] = orig_off;
    gap_size[ngaps] = gap;
    gap_used[ngaps] = 0;
    ngaps = ngaps + 1;
}

int jal_needs_islands() {
    int i;
    int r_typ;
    int val;
    int ok;
    int pc;
    int off;
    i = 0;
    while (i < grel_cnt) {
        r_typ = grel_typ[i];
        if (r_typ == REL_JAL || r_typ == REL_CALL) {
            if (grel_sec[i] == SEC_CODE) {
                ok = rel_va(i, &val);
                if (ok) {
                    val = val + grel_add[i];
                    pc = text_va + grel_off[i];
                    off = val - pc;
                    if (!jal_fits(off)) return 1;
                }
            }
        }
        i = i + 1;
    }
    return 0;
}

void insert_veneer_islands() {
    int orig;
    int ncut;
    int last;
    int i;
    if (text_sz <= 0) return;
    if (!jal_needs_islands()) return;
    orig = text_sz;
    /* Append first so orig still names the packed end; then interior
     * highest first so lower cut points keep their coordinates; then
     * prepend.  Never punch a hole in the middle of a unit. */
    insert_code_gap(orig, S32_VENEER_ISLAND);
    if (link_error) return;
    ncut = 0;
    last = 0;
    i = 0;
    while (i < text_part_cnt && ncut < S32_MAX_ISLANDS - 2) {
        if (text_part_off[i] > last) {
            if (text_part_off[i] + text_part_sz[i] - last > S32_ISLAND_STRIDE) {
                island_cuts[ncut] = text_part_off[i];
                ncut = ncut + 1;
                last = text_part_off[i];
            }
        }
        i = i + 1;
    }
    i = ncut;
    while (i > 0) {
        i = i - 1;
        insert_code_gap(island_cuts[i], S32_VENEER_ISLAND);
        if (link_error) return;
    }
    insert_code_gap(0, S32_VENEER_ISLAND);
    if (link_error) return;
    i = 0;
    while (i < ngaps) {
        if (gap_off[i] == 0) {
            gap_used[i] = 4;
        }
        i = i + 1;
    }
}

int alloc_veneer(int target, int from_pc, int rd, int *out_vaddr) {
    int i;
    int gi;
    int vaddr;
    int phys;
    int va;
    int scratch;
    int slot;
    i = 0;
    while (i < nveneers) {
        if (veneer_target[i] == target) {
            if (jal_fits(veneer_vaddr[i] - from_pc)) {
                *out_vaddr = veneer_vaddr[i];
                return 0;
            }
        }
        i = i + 1;
    }
    gi = -1;
    vaddr = 0;
    i = 0;
    while (i < ngaps) {
        if (gap_used[i] + S32_VENEER_BYTES <= gap_size[i]) {
            phys = gap_phys(i) + gap_used[i];
            va = text_va + phys;
            if (jal_fits(va - from_pc)) {
                gi = i;
                vaddr = va;
                break;
            }
        }
        i = i + 1;
    }
    if (gi < 0) {
        fputs("error: JAL offset out of range (no reachable veneer)\n", stderr);
        return -1;
    }
    if (nveneers >= S32_MAX_VENEERS) {
        fputs("error: too many JAL veneers\n", stderr);
        return -1;
    }
    if (rd == 1) {
        scratch = 2;
    } else {
        scratch = 1;
    }
    slot = gap_phys(gi) + gap_used[gi];
    wr32(text_buf, slot, make_lui(scratch, target));
    wr32(text_buf, slot + 4, make_addi_lo(scratch, scratch, target));
    wr32(text_buf, slot + 8, make_jalr0(scratch));
    gap_used[gi] = gap_used[gi] + S32_VENEER_BYTES;
    veneer_target[nveneers] = target;
    veneer_vaddr[nveneers] = vaddr;
    nveneers = nveneers + 1;
    *out_vaddr = vaddr;
    return 0;
}

int apply_jal(int *p_insn, int pc, int val) {
    int off;
    int rd;
    int vaddr;
    int insn;
    int imm20;
    int imm19_12;
    int imm11;
    int imm10_1;
    insn = *p_insn;
    off = val - pc;
    if (off & 1) {
        fputs("error: JAL target misaligned (odd offset)\n", stderr);
        return -1;
    }
    if (!jal_fits(off)) {
        rd = (insn >> 7) & 31;
        if (alloc_veneer(val, pc, rd, &vaddr) != 0) return -1;
        off = vaddr - pc;
        if (!jal_fits(off)) {
            fputs("error: JAL veneer unreachable\n", stderr);
            return -1;
        }
    }
    imm20 = (off >> 20) & 1;
    imm19_12 = (off >> 12) & MASK8;
    imm11 = (off >> 11) & 1;
    imm10_1 = (off >> 1) & MASK10;
    insn = insn & MASK12;
    insn = insn | (imm10_1 << 21);
    insn = insn | (imm11 << 20);
    insn = insn | (imm19_12 << 12);
    insn = insn | (imm20 << 31);
    *p_insn = insn;
    return 0;
}

/* === Relocation application === */

int is_store(int opcode) {
    if (opcode == OP_STB) return 1;
    if (opcode == OP_STH) return 1;
    if (opcode == OP_STW) return 1;
    return 0;
}

/* Check if relocation target is in range */
int rel_tgt_ok(int sec, int off) {
    int sz;
    if (off < 0) return 0;
    if (sec == SEC_BSS) return 0;
    sz = sec_sz_get(sec);
    if (sz < 4) return 0;
    if (off > sz - 4) return 0;
    return 1;
}

void apply_rel(int idx) {
    int r_off;
    int r_sec;
    int r_typ;
    int r_add;
    int r_gsym;
    int val;
    int ok;
    char *tgt;
    int pc;
    int insn;
    int opcode;
    int lo12;
    int hi20;
    int offset;
    int imm12;
    int imm11;
    int imm10_5;
    int imm4_1;
    int imm20;
    int imm19_12;
    int imm10_1;

    r_off = grel_off[idx];
    r_sec = grel_sec[idx];
    r_typ = grel_typ[idx];
    r_add = grel_add[idx];
    r_gsym = grel_sym[idx];

    /* Compute value = sym_va + addend */
    ok = rel_va(idx, &val);
    if (ok) {
        val = val + r_add;
    } else {
        fputs("error: unresolved symbol: ", stderr);
        if (r_gsym >= 0 && r_gsym < gsym_cnt) {
            fputs(gsym_name_str(r_gsym), stderr);
        } else {
            fputs("<invalid>", stderr);
        }
        fputc('\n', stderr);
        link_error = 1;
        val = 0;
    }

    /* Map through veneer islands so the physical offset is in the
     * grown .text; packed reloc offsets stay as stored. */
    if (r_sec == SEC_CODE) {
        r_off = map_code_off(r_off);
    }

    /* Check target is in range */
    if (!rel_tgt_ok(r_sec, r_off)) {
        fputs("error: reloc target out of range\n", stderr);
        link_error = 1;
        return;
    }

    /* Target buffer address */
    tgt = sec_buf(r_sec) + r_off;

    /* PC = section_va + physical offset */
    pc = sec_va_get(r_sec) + r_off;

    if (r_typ == REL_32 || r_typ == REL_ABS32) {
        wr32(tgt, 0, val);

    } else if (r_typ == REL_HI20) {
        lo12 = val & MASK12;
        hi20 = (val >> 12) & MASK20;
        if (lo12 & HALF12) {
            hi20 = (hi20 + 1) & MASK20;
        }
        insn = rd32(tgt, 0);
        insn = (insn & MASK12) | (hi20 << 12);
        wr32(tgt, 0, insn);

    } else if (r_typ == REL_LO12) {
        lo12 = val & MASK12;
        insn = rd32(tgt, 0);
        opcode = insn & MASK7;
        if (is_store(opcode)) {
            insn = insn & S_MASK;
            insn = insn | ((lo12 & MASK5) << 7);
            insn = insn | (((lo12 >> 5) & MASK7) << 25);
        } else {
            insn = insn & MASK20;
            insn = insn | (lo12 << 20);
        }
        wr32(tgt, 0, insn);

    } else if (r_typ == REL_BRANCH) {
        offset = val - pc - 4;
        imm12 = (offset >> 12) & 1;
        imm11 = (offset >> 11) & 1;
        imm10_5 = (offset >> 5) & MASK6;
        imm4_1 = (offset >> 1) & 15;
        insn = rd32(tgt, 0);
        insn = insn & B_MASK;
        insn = insn | (imm4_1 << 8);
        insn = insn | (imm10_5 << 25);
        insn = insn | (imm11 << 7);
        insn = insn | (imm12 << 31);
        wr32(tgt, 0, insn);

    } else if (r_typ == REL_JAL || r_typ == REL_CALL) {
        insn = rd32(tgt, 0);
        if (apply_jal(&insn, pc, val) != 0) {
            link_error = 1;
        } else {
            wr32(tgt, 0, insn);
        }

    } else {
        fputs("error: unknown relocation type\n", stderr);
        link_error = 1;
    }
}

void apply_relocations() {
    int i;
    i = 0;
    while (i < grel_cnt) {
        apply_rel(i);
        i = i + 1;
    }
}

/* === Find entry point === */

void find_entry() {
    int idx;
    idx = gsym_find("_start");
    if (idx < 0) {
        fputs("error: _start not found\n", stderr);
        entry_pt = 0;
    } else {
        entry_pt = gsym_va(idx);
    }
}

/* === Count output sections === */

int count_sections() {
    int n;
    n = 0;
    if (text_sz > 0) n = n + 1;
    if (data_sz > 0) n = n + 1;
    if (bss_sz > 0) n = n + 1;
    if (rodata_sz > 0) n = n + 1;
    if (emit_sym_cnt > 0) n = n + 2;
    return n;
}

/* === Build output string table === */

int str_text_off;
int str_data_off;
int str_bss_off;
int str_rodata_off;
int str_symtab_off;
int str_symstrtab_off;

void build_strtab() {
    ostrtab_init();
    if (text_sz > 0)   str_text_off = ostrtab_add(".text", 5);
    if (data_sz > 0)   str_data_off = ostrtab_add(".data", 5);
    if (bss_sz > 0)    str_bss_off = ostrtab_add(".bss", 4);
    if (rodata_sz > 0) str_rodata_off = ostrtab_add(".rodata", 7);
    if (emit_sym_cnt > 0) {
        str_symtab_off = ostrtab_add(".symtab", 7);
        str_symstrtab_off = ostrtab_add(".sym_strtab", 11);
    }
}

/* === Write helpers === */

void wb_init() {
    int i;
    i = 0;
    while (i < 64) {
        wb_buf[i] = 0;
        i = i + 1;
    }
}

void wb_wr32(int off, int val) {
    wr32(wb_buf, off, val);
}

void wb_wr16(int off, int val) {
    wr16(wb_buf, off, val);
}

void wb_wr8(int off, int val) {
    wb_buf[off] = val & 255;
}

void fwrite_zeros(FILE *f, int n) {
    int i;
    char zero;
    zero = 0;
    i = 0;
    while (i < n) {
        fputc(0, f);
        i = i + 1;
    }
}

/* === Output === */

void link_emit(char *out_path) {
    int out_nsec;
    int strtab_off;
    int data_off;
    int file_pos;
    int sec_text_foff;
    int sec_data_foff;
    int sec_rodata_foff;
    int sec_symtab_foff;
    int sec_symstrtab_foff;
    int pad;
    FILE *f;
    int code_limit;
    int flags;
    int i;

    /* Layout and resolve.  Islands after inject so slide_addrs can
     * keep __heap_start in lockstep with heap_va (linker ISSUES-11). */
    place_common_symbols();
    layout_sections();
    inject_linker_symbols();
    insert_veneer_islands();
    if (link_error) {
        fputs("error: link failed due to errors\n", stderr);
        return;
    }
    collect_symtab();
    apply_relocations();
    find_entry();

    if (link_error) {
        fputs("error: link failed due to errors\n", stderr);
        return;
    }

    out_nsec = count_sections();
    build_strtab();

    /* Compute file layout offsets */
    strtab_off = S32X_HDR_SZ + out_nsec * S32X_SEC_SZ;
    data_off = align16(strtab_off + out_strtab_sz);

    /* Compute file offsets for section data */
    file_pos = data_off;
    if (text_sz > 0) {
        sec_text_foff = file_pos;
        file_pos = align4(file_pos + text_sz);
    } else {
        sec_text_foff = 0;
    }
    if (data_sz > 0) {
        sec_data_foff = file_pos;
        file_pos = align4(file_pos + data_sz);
    } else {
        sec_data_foff = 0;
    }
    if (rodata_sz > 0) {
        sec_rodata_foff = file_pos;
        file_pos = align4(file_pos + rodata_sz);
    } else {
        sec_rodata_foff = 0;
    }
    if (emit_sym_cnt > 0) {
        sec_symtab_foff = file_pos;
        file_pos = file_pos + emit_sym_cnt * 16;
        sec_symstrtab_foff = file_pos;
    } else {
        sec_symtab_foff = 0;
        sec_symstrtab_foff = 0;
    }

    /* Open output file */
    f = fopen(out_path, "wb");
    if (!f) {
        fputs("error: cannot create output: ", stderr);
        fputs(out_path, stderr);
        fputc('\n', stderr);
        link_error = 1;
        return;
    }

    /* Write 64-byte header */
    wb_init();
    wb_wr32(0, S32X_MAGIC);
    wb_wr16(4, 1);               /* version */
    wb_wr8(6, S32_ENDIAN);       /* endian */
    wb_wr8(7, S32_MACHINE);      /* machine */
    wb_wr32(8, entry_pt);        /* entry */
    wb_wr32(12, out_nsec);       /* nsections */
    wb_wr32(16, S32X_HDR_SZ);    /* sec_offset */
    wb_wr32(20, strtab_off);     /* str_offset */
    wb_wr32(24, out_strtab_sz);  /* str_size */

    /* flags */
    flags = S32X_FLAG_WXORX;
    if (mmio_size_arg > 0) flags = flags | S32X_FLAG_MMIO;
    wb_wr32(28, flags);

    code_limit = page_align(text_sz);
    if (!pack_sections) {
        if (code_size_arg > 0) {
            if (code_limit < code_size_arg) code_limit = code_size_arg;
        } else {
            if (code_limit < CODE_LIMIT_MIN) code_limit = CODE_LIMIT_MIN;
        }
    }
    wb_wr32(32, code_limit);                                    /* code_limit */
    wb_wr32(36, page_align(rodata_va + rodata_sz));            /* rodata_limit */
    wb_wr32(40, bss_end_va);                                    /* data_limit */
    wb_wr32(44, stack_base_va);                                 /* stack_base */
    wb_wr32(48, (int)mem_size_va);                              /* mem_size */
    wb_wr32(52, heap_va);                                       /* heap_base */
    wb_wr32(56, stack_base_va - stack_size_arg);                /* stack_end */
    wb_wr32(60, mmio_va);                                       /* mmio_base */
    fwrite(wb_buf, 1, 64, f);

    /* Write section table entries */
    if (text_sz > 0) {
        wb_init();
        wb_wr32(0, str_text_off);
        wb_wr32(4, SEC_CODE);
        wb_wr32(8, text_va);
        wb_wr32(12, sec_text_foff);
        wb_wr32(16, text_sz);
        wb_wr32(20, text_sz);
        wb_wr32(24, SF_XRA);
        fwrite(wb_buf, 1, S32X_SEC_SZ, f);
    }
    if (data_sz > 0) {
        wb_init();
        wb_wr32(0, str_data_off);
        wb_wr32(4, SEC_DATA);
        wb_wr32(8, data_va);
        wb_wr32(12, sec_data_foff);
        wb_wr32(16, data_sz);
        wb_wr32(20, data_sz);
        wb_wr32(24, SF_WRA);
        fwrite(wb_buf, 1, S32X_SEC_SZ, f);
    }
    if (bss_sz > 0) {
        wb_init();
        wb_wr32(0, str_bss_off);
        wb_wr32(4, SEC_BSS);
        wb_wr32(8, bss_va);
        wb_wr32(12, 0);
        wb_wr32(16, 0);
        wb_wr32(20, bss_sz);
        wb_wr32(24, SF_WRA);
        fwrite(wb_buf, 1, S32X_SEC_SZ, f);
    }
    if (rodata_sz > 0) {
        wb_init();
        wb_wr32(0, str_rodata_off);
        wb_wr32(4, SEC_RODATA);
        wb_wr32(8, rodata_va);
        wb_wr32(12, sec_rodata_foff);
        wb_wr32(16, rodata_sz);
        wb_wr32(20, rodata_sz);
        wb_wr32(24, SF_RA);
        fwrite(wb_buf, 1, S32X_SEC_SZ, f);
    }
    if (emit_sym_cnt > 0) {
        wb_init();
        wb_wr32(0, str_symtab_off);
        wb_wr32(4, SEC_SYMTAB);
        wb_wr32(8, 0);
        wb_wr32(12, sec_symtab_foff);
        wb_wr32(16, emit_sym_cnt * 16);
        wb_wr32(20, 0);
        wb_wr32(24, 0);
        fwrite(wb_buf, 1, S32X_SEC_SZ, f);

        wb_init();
        wb_wr32(0, str_symstrtab_off);
        wb_wr32(4, SEC_STRTAB_SYM);
        wb_wr32(8, 0);
        wb_wr32(12, sec_symstrtab_foff);
        wb_wr32(16, sym_strtab_sz);
        wb_wr32(20, 0);
        wb_wr32(24, 0);
        fwrite(wb_buf, 1, S32X_SEC_SZ, f);
    }

    /* Write string table */
    fwrite(out_strtab, 1, out_strtab_sz, f);

    /* Pad to 16 bytes */
    file_pos = strtab_off + out_strtab_sz;
    pad = align16(file_pos) - file_pos;
    if (pad > 0) fwrite_zeros(f, pad);

    /* Write section data */
    if (text_sz > 0) {
        fwrite(text_buf, 1, text_sz, f);
        pad = align4(text_sz) - text_sz;
        if (pad > 0) fwrite_zeros(f, pad);
    }
    if (data_sz > 0) {
        fwrite(data_buf, 1, data_sz, f);
        pad = align4(data_sz) - data_sz;
        if (pad > 0) fwrite_zeros(f, pad);
    }
    if (rodata_sz > 0) {
        fwrite(rodata_buf, 1, rodata_sz, f);
        if (emit_sym_cnt > 0) {
            pad = align4(rodata_sz) - rodata_sz;
            if (pad > 0) fwrite_zeros(f, pad);
        }
    }
    if (emit_sym_cnt > 0) {
        i = 0;
        while (i < emit_sym_cnt) {
            wb_init();
            wb_wr32(0, emit_sym_noff[i]);
            wb_wr32(4, emit_sym_val[i]);
            wb_wr16(8, emit_sym_sec[i]);
            wb_wr8(10, emit_sym_type[i]);
            wb_wr8(11, emit_sym_bind[i]);
            wb_wr32(12, emit_sym_size[i]);
            fwrite(wb_buf, 1, 16, f);
            i = i + 1;
        }
        fwrite(sym_strtab, 1, sym_strtab_sz, f);
    }

    fclose(f);

    if (nveneers > 0) {
        fputs("s32-ld: ", stderr);
        fprintf(stderr, "%u", nveneers);
        fputs(" JAL veneers\n", stderr);
    }
    fputs("Link complete.\n", stderr);
}

/* === Parse --mmio argument === */

/* a size in KB: N bytes (rounded up), NK, NM or NG; 0 when it is not
 * one, or past 2GB */
int parse_kb(char *arg) {
    int val;
    int len;
    int mult;
    char last;
    len = strlen(arg);
    if (len == 0) return 0;
    last = arg[len - 1];
    mult = 0;
    if (last == 'K' || last == 'k') mult = 1;
    else if (last == 'M' || last == 'm') mult = 1024;
    else if (last == 'G' || last == 'g') mult = 1048576;
    if (mult) len = len - 1;
    val = 0;
    while (len > 0) {
        if (*arg < '0' || *arg > '9') return 0;
        if (val > 214748363) return 0;
        val = val * 10 + (*arg - '0');
        if (mult && val > 2097152) return 0;
        arg = arg + 1;
        len = len - 1;
    }
    if (mult) {
        if (val > 2097152 / mult) return 0;
        return val * mult;
    }
    return (val + 1023) / 1024;
}

int parse_mmio_size(char *arg) {
    int val;
    int len;
    int mult;
    char last;

    len = strlen(arg);
    if (len == 0) return 0;

    last = arg[len - 1];
    mult = 1;
    if (last == 'K' || last == 'k') {
        mult = 1024;
        /* Parse without the suffix */
        arg[len - 1] = 0;
    } else if (last == 'M' || last == 'm') {
        mult = 1048576;
        arg[len - 1] = 0;
    }

    val = 0;
    while (*arg) {
        if (*arg < '0' || *arg > '9') return 0;
        if (val > 214748363) return 0;          /* past 2GB: refused, not wrapped */
        val = val * 10 + (*arg - '0');
        arg = arg + 1;
    }
    if (val > 2147483647 / mult) return 0;
    return val * mult;
}

/* === Libraries by name === */

/* -L DIR and -lNAME, as tools/linker/s32-ld.c has them: -lNAME is
 * libNAME.s32a in the first -L directory that holds it (-lm: libm.s32a,
 * the math library, which the kit keeps beside libc.s32a).  The -L
 * directories are gathered before any input is read, wherever they stand
 * on the command line. */
char *lib_dirs[32];
int lib_ndirs;
char lib_path[1024];

void add_lib_dir(char *dir) {
    if (lib_ndirs < 32) {
        lib_dirs[lib_ndirs] = dir;
        lib_ndirs = lib_ndirs + 1;
    }
}

char *find_lib(char *name) {
    int d;
    int n;
    int k;
    FILE *f;
    k = strlen(name);
    d = 0;
    while (d < lib_ndirs) {
        n = strlen(lib_dirs[d]);
        if (n + k + 10 < 1024) {
            memcpy(lib_path, lib_dirs[d], n);
            memcpy(lib_path + n, "/lib", 4);
            memcpy(lib_path + n + 4, name, k);
            memcpy(lib_path + n + 4 + k, ".s32a", 6);
            f = fopen(lib_path, "rb");
            if (f) {
                fclose(f);
                return lib_path;
            }
        }
        d = d + 1;
    }
    return 0;
}

/* -lNAME: link the archive, or say it is not there */
int link_lib(char *name) {
    char *path;
    path = find_lib(name);
    if (!path) {
        fputs("error: cannot find -l", stderr);
        fputs(name, stderr);
        fputc('\n', stderr);
        return 1;
    }
    link_archive(path);
    return 0;
}

/* === Main === */

/* Detect file type by reading first 4 bytes */
int detect_file_type(char *path) {
    FILE *f;
    char hdr[4];
    int magic;
    f = fopen(path, "rb");
    if (!f) return 0;
    if (fread(hdr, 1, 4, f) != 4) {
        fclose(f);
        return 0;
    }
    fclose(f);
    magic = (hdr[0] & 255) | ((hdr[1] & 255) << 8) |
            ((hdr[2] & 255) << 16) | ((hdr[3] & 255) << 24);
    if (magic == S32A_MAGIC) return 2;  /* archive */
    if (magic == S32O_MAGIC) return 1;  /* object */
    return 0;
}

int main(int argc, char **argv) {
    char *out_path;
    int i;
    int ftype;

    out_path = NULL;
    mmio_size_arg = 0;
    heap_size_arg = HEAP_GAP;
    stack_size_arg = STACK_SIZE;
    mem_kb_arg = 0;
    heap_size_given = 0;
    code_size_arg = 0;
    pack_sections = 1;
    link_error = 0;
    ngaps = 0;
    nveneers = 0;
    text_part_cnt = 0;

    /* Initialize state */
    text_sz = 0;
    data_sz = 0;
    rodata_sz = 0;
    bss_sz = 0;
    gsym_cnt = 0;
    gsym_nptr = 0;
    grel_cnt = 0;
    text_va = 0;
    rodata_va = 0;
    data_va = 0;
    bss_va = 0;
    bss_end_va = 0;
    heap_va = 0;
    mmio_sz = 0;
    mmio_va = 0;
    entry_pt = 0;
    init_array_base = 0;
    init_array_end_off = 0;

    ostrtab_init();

    if (argc < 3) {
        fputs("Usage: s32-ld -o output.s32x [--mmio SIZE] [--heap-size SIZE|max] [--stack-size SIZE] [--mem-size SIZE] [--code-size SIZE] [-L DIR] file1 [-lNAME] file2 ...\n", stderr);
        return 1;
    }

    /* the -L directories first */
    lib_ndirs = 0;
    i = 1;
    while (i < argc) {
        if (streq(argv[i], "-L") && i + 1 < argc) {
            i = i + 1;
            add_lib_dir(argv[i]);
        } else if (argv[i][0] == '-' && argv[i][1] == 'L' && argv[i][2] != 0) {
            add_lib_dir(argv[i] + 2);
        }
        i = i + 1;
    }

    /* Parse arguments */
    i = 1;
    while (i < argc) {
        if (streq(argv[i], "-o")) {
            i = i + 1;
            if (i >= argc) {
                fputs("error: -o requires an argument\n", stderr);
                return 1;
            }
            out_path = argv[i];
        } else if (streq(argv[i], "--mmio")) {
            i = i + 1;
            if (i >= argc) {
                fputs("error: --mmio requires an argument\n", stderr);
                return 1;
            }
            mmio_size_arg = parse_mmio_size(argv[i]);
            if (mmio_size_arg <= 0) {
                fputs("error: bad --mmio\n", stderr);
                return 1;
            }
        } else if (streq(argv[i], "--heap-size")) {
            i = i + 1;
            if (i >= argc) {
                fputs("error: --heap-size requires an argument\n", stderr);
                return 1;
            }
            heap_size_given = 1;
            if (streq(argv[i], "max")) heap_size_arg = -1;      /* up to the stack */
            else heap_size_arg = parse_mmio_size(argv[i]);
            if (heap_size_arg <= 0 && heap_size_arg != -1) {
                fputs("error: bad --heap-size\n", stderr);
                return 1;
            }
        } else if (streq(argv[i], "--mem-size")) {
            i = i + 1;
            if (i >= argc) {
                fputs("error: --mem-size requires an argument\n", stderr);
                return 1;
            }
            mem_kb_arg = parse_kb(argv[i]);
            if (mem_kb_arg <= 0) {
                fputs("error: bad --mem-size\n", stderr);
                return 1;
            }
        } else if (streq(argv[i], "--stack-size")) {
            i = i + 1;
            if (i >= argc) {
                fputs("error: --stack-size requires an argument\n", stderr);
                return 1;
            }
            stack_size_arg = parse_mmio_size(argv[i]);
            if (stack_size_arg <= 0) {
                fputs("error: bad --stack-size\n", stderr);
                return 1;
            }
        } else if (streq(argv[i], "--code-size")) {
            i = i + 1;
            if (i >= argc) {
                fputs("error: --code-size requires an argument\n", stderr);
                return 1;
            }
            code_size_arg = parse_mmio_size(argv[i]);
            if (code_size_arg <= 0) {
                fputs("error: bad --code-size\n", stderr);
                return 1;
            }
        } else if (streq(argv[i], "-r") || streq(argv[i], "--relocatable")) {
            fputs("error: -r (relocatable) is not supported\n", stderr);
            return 1;
        } else if (streq(argv[i], "--pack-sections")) {
            pack_sections = 1;
        } else if (streq(argv[i], "--no-pack-sections")) {
            pack_sections = 0;
        } else if (streq(argv[i], "-L")) {
            i = i + 1;                  /* gathered above */
        } else if (argv[i][0] == '-' && argv[i][1] == 'L') {
            /* gathered above */
        } else if (streq(argv[i], "-l")) {
            i = i + 1;
            if (i >= argc) {
                fputs("error: -l requires an argument\n", stderr);
                return 1;
            }
            if (link_lib(argv[i])) return 1;
            if (link_error) return 1;
        } else if (argv[i][0] == '-' && argv[i][1] == 'l' && argv[i][2] != 0) {
            if (link_lib(argv[i] + 2)) return 1;
            if (link_error) return 1;
        } else {
            /* Input file -- process it */
            ftype = detect_file_type(argv[i]);
            if (ftype == 1) {
                link_obj(argv[i]);
            } else if (ftype == 2) {
                link_archive(argv[i]);
            } else {
                fputs("error: unknown file type: ", stderr);
                fputs(argv[i], stderr);
                fputc('\n', stderr);
                return 1;
            }
            if (link_error) return 1;
        }
        i = i + 1;
    }

    if (out_path == NULL) {
        fputs("error: no output file specified (-o)\n", stderr);
        return 1;
    }

    link_emit(out_path);

    if (link_error) return 1;
    return 0;
}
