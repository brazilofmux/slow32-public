/* s32-cobc: symbol table.  A part of one translation unit, included by
 * s32-cobc.c in order; not a header to include anywhere else. */

/* ====================================================================== */
/* Symbol table -- the IR                                                  */
/* ====================================================================== */

enum {
    U_DISPLAY, U_BINARY, U_PACKED, U_COMP5,
    U_SINT, U_UINT, U_SSHORT, U_USHORT, U_BCHAR, U_UBCHAR, U_POINTER, U_INDEX,
    U_NATIONAL,                     /* numeric and numeric-edited USAGE NATIONAL (cobol ISSUES-72); PIC N keeps U_DISPLAY */
    U_BIT,                          /* boolean USAGE BIT: bits, packed (cobol ISSUES-78) */
    U_SDBL, U_UDBL,                 /* BINARY-DOUBLE [UNSIGNED]: eight bytes, 19 (20) digits -- the wide path (docs/wide.md) */
    U_FLOAT,                        /* COMP-1 (no PICTURE), COMP-2, FLOAT-SHORT/-LONG, FLOAT-BINARY-32/64: IEEE binary32/64, the hardware's, size 4 or 8 (docs/usage.md) */
    U_DFLOAT                        /* FLOAT-BINARY-128, FLOAT-DECIMAL-16/34 (2014): IEEE binary128, decimal64, decimal128 in software on the wide decimal stack, 16, 8 or 16 bytes (docs/usage.md) */
};

static const char *usage_name(int u)
{
    static const char *n[] = { "display", "comp", "comp-3", "comp-5", "signed-int",
        "unsigned-int", "signed-short", "unsigned-short", "binary-char",
        "binary-char unsigned", "pointer", "index", "national", "bit", "binary-double", "binary-double unsigned", "float" };
    return n[u];
}

enum { UV_NONE, UV_COMPX, UV_NOSIGN,     /* Sym.uvar (docs/usage.md) */
       UV_COMP1,                        /* COMP-1, until sym_finish sees whether a PICTURE came: RM's binary, or a float */
       UV_FSHORT, UV_FLONG,             /* U_FLOAT: four bytes or eight */
       UV_FB32, UV_FB64,                /* U_FLOAT: FLOAT-BINARY-32/64 (2014), IEEE binary32/64 (13.18.60.4 rules 14-15) */
       UV_FB128, UV_FD16, UV_FD34,      /* U_DFLOAT: FLOAT-BINARY-128, FLOAT-DECIMAL-16/34 (rules 16-18): IEEE binary128, decimal64, decimal128 */
       UV_PPTR, UV_FPTR };              /* U_POINTER: a program-pointer, a function-pointer (2023 13.18.60; ptr_proto its restriction) */
static int g_comp1 = -1;                /* -fcomp1=binary (1) | float (0); -1: by its PICTURE */

static int usage_is_native(int u)
{
    return u == U_SINT || u == U_UINT || u == U_SSHORT || u == U_USHORT ||
           u == U_BCHAR || u == U_UBCHAR || u == U_POINTER || u == U_INDEX || u == U_SDBL || u == U_UDBL;
}

#define MAXDIM 7
#define MAXCV 32

/* one phrase of a format 2 VALUE (2002 13.16.61; 2023 13.18.63): literals
 * FROM (subscripts) [TO (subscripts)] */
typedef struct TabVal {
    Tok **lit; int nlit;
    long from[MAXDIM], to[MAXDIM]; int nfrom, nto;  /* nto 0: no TO phrase */
    int line;
} TabVal;

typedef struct Sym {
    char name[64];
    int  level, line, is_filler;
    const char *file;               /* the file line is in: a copybook, or the source */
    int  parent, child, sibling;    /* tree, as indices; -1 = none */
    int  record;                    /* the 01/77 (or index) owning the storage */
    int  usage, has_usage, has_pic;
    int  uvar;                          /* UV_*: a usage's variant -- COMP-X (U_COMP5), unsigned COMP-6 (U_PACKED) */
    int  nosign_clause;                 /* PACKED-DECIMAL WITH NO SIGN written (2023): an S in the picture is refused, not taken as COMP-3 */
    int  compx_x;                       /* COMP-X described with a PICTURE of X's: no digit limit */
    char pic[PIC_MAXPAT];
    PicInfo pi;
    int  is_group, is_cond, is_index;
    int  type_lvl1;                 /* expanded from a group TYPE: aligned as a level 1 item (13.18.57.4 rule 2d) */
    int  size;                      /* one occurrence */
    int  offset;                    /* from the start of the record */
    int  occurs;                    /* 0 = no OCCURS; with DEPENDING ON, the maximum */
    int  nokey; char okey[8][64]; unsigned char okey_desc[8];   /* OCCURS ASCENDING/DESCENDING KEY: names in order, 1 = descending (SEARCH ALL) */
    int  odo_min; char odo_dep[64]; struct Sym *odo_dep_sym;   /* OCCURS m TO n DEPENDING ON */
    /* OCCURS DYNAMIC (2014; 2023 13.18.38 format 4, 8.5.1.9): a dynamic-
     * capacity table.  In its record the entry is an 8-byte slot (cob_dyn:
     * the elements' address, the current capacity); the elements live on
     * the heap, one after another, and are reached through cob_dyn_elem.
     * occurs is 1 (a table), dim_count INT_MAX (any literal subscript),
     * size the element's */
    int  dyn;                       /* 1: a dynamic-capacity table */
    int  dyn_min, dyn_to, dyn_init; /* FROM (the minimum, 0 unless written), TO (the expected capacity, 0 none), INITIALIZED */
    char dyn_cap[64]; int dyn_cap_sym;   /* CAPACITY IN data-name-3: the implicit item's name and its Sym (-1 none) */
    int  dyn_id;                    /* its descriptor's number in the unit (.Ldyn<unit>_<id>), -1 */
    int  dyn_cap0;                  /* the initial capacity: the minimum, or the expected one when a VALUE clause reaches the elements (13.18.63.4 rule 16b) */
    unsigned char *dyn_image;       /* an element's initial state (its VALUE clauses, the defaults elsewhere): INITIALIZED's and INITIALIZE ... TO VALUE's */
    unsigned char *dyn_image0;      /* ... the categories' defaults alone: INITIALIZE without phrases */
    int  cap_of;                    /* a CAPACITY IN item: the table it counts (-1 otherwise); a sending operand only, SET's receiver */
    /* DYNAMIC LENGTH (2014; 2023 13.18.19, 8.5.1.10): an alphanumeric or
     * national item whose length is its content's.  The same 8-byte slot
     * (the characters' address, the length); every reference to it is a
     * whole-item reference modification whose length is read from the slot
     * (Ref.rm_dynl), as an ANY LENGTH item's is read from its descriptor;
     * size is the limit in bytes, the descriptor's */
    int  dynl;                      /* 1: a dynamic-length elementary item */
    int  dynl_limit;                /* LIMIT, characters (0: the implementor's maximum) */
    char dynl_struct[64];           /* its dynamic-length-structure-name, or "" */
    int  dynl_id;                   /* its descriptor's number in the unit (.Ldynl<unit>_<id>) */
    int  idx1;                      /* the table's first INDEXED BY item, or -1 */
    int  ix_table;                  /* an index item: the table it indexes */
    int  lin_file;                  /* LINAGE-COUNTER of file lin_file (a cell in its cob_file), -1 otherwise */
    int  rep_ctr;                   /* LINE-COUNTER / PAGE-COUNTER of report rep_ctr (a cell in its cob_report), -1 otherwise */
    int  redefines;                 /* sym index, -1 */
    int  redef_clause;              /* ... from a REDEFINES clause, not a file's records sharing storage */
    int  sync, just, blank_zero;
    int  bwz_num;                               /* a numeric PICTURE that BLANK WHEN ZERO makes numeric-edited: its VALUE may be a number */
    int  fbig, fdpd;                /* a standard floating-point usage: HIGH-ORDER-LEFT; DECIMAL-ENCODING (13.18.60, the endianness and encoding phrases; the unit's OPTIONS defaults otherwise) */
    int  aligned;                   /* ALIGNED (2023 13.18.1): a bit item or bit group on the first bit of a byte, each occurrence so */
    int  sign_lead, sign_sep;        /* SIGN IS LEADING/TRAILING [SEPARATE] */
    int  ndims, dim_count[MAXDIM], dim_stride[MAXDIM];
    int  bitdim, bitdim_stride;     /* the dimension (or -1) whose occurrences follow at the next bit -- a bit array's own, or an occurring bit group's above it -- and its stride in bits */
    /* VALUE (elementary or group) */
    Tok *value_tok; int value_all, value_fig;
    /* VALUE format 2, a table's values (2002): the phrases as written
     * (value_tok their first literal, so that the rules on a VALUE's
     * presence see one), and once the dimensions are laid out each
     * element's literal, row-major, NULL where none (tv_resolve) */
    TabVal *tvph; int ntvph; Tok **tv_map; long tv_n;
    /* level 88 */
    int  ncv; Tok *cv_lo[MAXCV], *cv_hi[MAXCV];
    Tok *cv_false;                  /* level 88 ... [WHEN SET TO] FALSE IS literal-4 (COBOL 2002) */
    unsigned cv_all;                 /* bit i: value i is ALL literal */
    int  fd;                        /* file index for an 01 under an FD, else -1 */
    int  is_linkage;                /* a LINKAGE SECTION record: storage is the caller's */
    int  is_based;                  /* a BASED entry: reached through a cell SET ADDRESS OF fills, NULL at first (2002 8.6.4) */
    int  is_constrec;               /* CONSTANT RECORD (2014; 2023 13.18.15): a structured constant, its storage in .rodata, never a receiving operand (the subordinates: constrec_of) */
    int  param_opt;                 /* a PROCEDURE DIVISION USING OPTIONAL parameter: its cell may be NULL (omitted) */
    int  any_len;                   /* ANY LENGTH (2002; 2023 13.18.2): its size the argument's, in a writable descriptor */
    char ptr_proto[64];             /* PROGRAM-POINTER TO / FUNCTION-POINTER TO: the prototype it is restricted to, or "" */
    int  split_key;                 /* a Micro Focus split key (BP-D2): its slot in the record area's tail */
    int  is_rc;                     /* RETURN-CODE: storage in libcob (cob_return_code), none of the unit's */
    int  is_local;                  /* a LOCAL-STORAGE record: storage is the activation's (COBOL 2002) */
    int  is_ftemp;                  /* a user function's result or BY CONTENT argument, made by the compiler */
    int  nat_usage;                 /* USAGE NATIONAL was written (cobol ISSUES-62) */
    int  natgroup;                  /* GROUP-USAGE NATIONAL, written or inherited: a national group (cobol ISSUES-71) */
    int  bitgroup;                  /* GROUP-USAGE BIT, written (2) or inherited (1): a bit group (cobol ISSUES-78) */
    int  bits, bitoff;              /* USAGE BIT and bit groups: boolean positions, and the first bit's place in the first byte */
    int  strong;                    /* a strongly-typed group: its type key + 1 (cobol ISSUES-80) */
    int  standin;                   /* the FILLER PIC X put in place of an entry refused with an error */
    int  in_natgroup;               /* an elementary item of a national group */
    int  ftemp_scan;                /* ... made while scanning ahead (no code): must never be emitted */
    int  is_global;                 /* GLOBAL (or under a GLOBAL item / a GLOBAL FD): contained programs see it */
    int  is_external;               /* EXTERNAL record (or a record of an EXTERNAL FD): storage shared by name, through a cell */
    char ext_as[64];                /* EXTERNAL AS literal: the externalized name the storage is shared under (2023 13.18.22), or "" */
    int  is_rename;                 /* level 66: another name for a range of the record, resolved after layout */
    int  native;                    /* stands alone, and is written the machine's way in place of the way its entry says (native.h): 1 where it was, 2 in a cell outside its record */
    char rn_a[64], rn_b[64]; char rn_aq[8][64], rn_bq[8][64]; int rn_naq, rn_nbq;
    /* records */
    unsigned char *image; int image_size;
    char label[48];
    /* descriptor */
    int  desc_id;                   /* -1 until emitted */
} Sym;

/* COMP, BINARY (and RM's COMP-1) are big-endian, as IBM, Micro Focus and
 * GnuCOBOL store them, so a record written by any of them reads here
 * (docs/usage.md); -fbinary-byteorder=native keeps SLOW-32's little-endian
 * order.  COMP-5, the native usages and RETURN-CODE (a C int the run unit
 * shares) are always the machine's order. */
static int g_bin_native;
static int sym_be(const Sym *s) { return (s->usage == U_BINARY && !s->is_rc && !g_bin_native && !s->native) || s->uvar == UV_COMPX; }   /* COMP-X always (MF) */
static int sym_in_strong(const Sym *s);
static Sym *odo_table_for(Sym *s);
static Sym *dyn_table_for(Sym *s);     /* the dynamic-capacity table s is, or is in, or NULL */
static Sym *dyn_table_below(Sym *s);   /* a dynamic-capacity table below a group, at any depth, or NULL */
static Sym *vlen_below(Sym *s);        /* a dynamic-capacity table or dynamic-length item below a group: the group is variable-length (8.5.1.12) */
/* SPECIAL-NAMES DYNAMIC LENGTH STRUCTURE name IS [SIGNED] [SHORT] PREFIXED | DELIMITED (2023 12.3.7): the
 * names, and the greatest length each allows (the structure itself is not laid out: the item is a slot) */
static struct { char name[64]; unsigned max; } g_dynls[8]; static int g_ndynls;
static void value_rules(void);
static void occurs_rules(void);
static Sym *odo_table_below(Sym *s);

static Sym *g_sym;
static int g_nsym, g_scap;

/* Program units share one symbol, file and paragraph table; a unit's own
 * entries begin at the bases.  A contained program (COBOL 85 nesting)
 * pushes the containing unit's state on g_ustack and starts its bases at
 * the current ends; on END PROGRAM the tables are cut back and the
 * containing unit resumes.  Name lookup falls through the stack to the
 * ancestors' GLOBAL items and files. */
static int g_sym_base, g_file_base, g_para_base;
static int g_unit_counter;          /* units so far in this source file, for label spaces */
static int g_unit_parent1[4096];    /* a contained unit's container + 1; 0 at the top */
typedef struct UnitSave UnitSave;
static UnitSave *g_ustack[8]; static int g_udepth;

/* The symbol table never moves.  Sym pointers live the whole compile --
 * in every Ref a statement holds while it parses, in odo_dep_sym, in a
 * file's keys -- and records are still made in the PROCEDURE DIVISION
 * (ftemp_new: a function's result, a BY CONTENT copy, a MOVE's sender).
 * A realloc under them was a use-after-free (a COMPUTE whose function
 * call grew the table, cobol ISSUES-96).  So the address space is
 * reserved once and committed as the table grows; untouched pages cost
 * nothing. */
enum { SYM_RESERVE = 1 << 20 };
static Sym *sym_new(void)
{
    if (g_nsym == g_scap) {
        if (!g_sym) {
            int fl = MAP_PRIVATE | MAP_ANON;
#ifdef MAP_NORESERVE
            fl |= MAP_NORESERVE;
#endif
            void *m = mmap(NULL, (size_t)SYM_RESERVE * sizeof *g_sym, PROT_NONE, fl, -1, 0);
            if (m == MAP_FAILED) { fprintf(stderr, "s32-cobc: cannot reserve the symbol table\n"); exit(1); }
            g_sym = m;
        }
        if (g_scap == SYM_RESERVE) { fprintf(stderr, "s32-cobc: more than %d data items\n", SYM_RESERVE); exit(1); }
        int n = g_scap ? 2 * g_scap : 128;
        if (n > SYM_RESERVE) n = SYM_RESERVE;
        if (mprotect(g_sym, (size_t)n * sizeof *g_sym, PROT_READ | PROT_WRITE)) { fprintf(stderr, "s32-cobc: cannot grow the symbol table\n"); exit(1); }
        g_scap = n;
    }
    Sym *s = &g_sym[g_nsym++];
    memset(s, 0, sizeof *s);
    s->parent = s->child = s->sibling = s->redefines = -1;
    s->desc_id = -1; s->fd = -1; s->idx1 = -1; s->ix_table = -1; s->lin_file = -1; s->rep_ctr = -1; s->bitdim = -1;
    s->dyn_cap_sym = -1; s->dyn_id = -1; s->cap_of = -1; s->dynl_id = -1;
    return s;
}

static int sym_idx(Sym *s) { return (int)(s - g_sym); }
/* a record reached through a cell holding its address, not by its label:
 * LINKAGE (the caller's), LOCAL-STORAGE (the activation's), EXTERNAL */
static int rec_indirect(const Sym *rec) { return rec->is_linkage || rec->is_local || rec->is_external || rec->is_based; }
static const char *indirect_kind(const Sym *rec) { return rec->is_based ? "BASED" : rec->is_linkage ? "LINKAGE" : rec->is_local ? "LOCAL-STORAGE" : "EXTERNAL"; }

/* name [OF|IN qualifier]...: the unique item that matches */
static void unit_range(int level, int *from, int *to);   /* an ancestor's symbol range */

/* An index of a table's entries by name: a chain for each hash, in the
 * table's order.  It is brought up to date when it is asked, so an entry
 * must have its name by then and keep it; entries taken off the table's
 * end are a reset.  (A program of 20,000 names looks each up more than
 * once: read through, that is most of the compile.  cobol ISSUES-153) */
#define NIX_HEADS 8192
typedef struct { int head[NIX_HEADS], tail[NIX_HEADS], *next, n, cap; } NameIx;     /* head, tail, next: the entry + 1, or 0 */
static unsigned name_hash(const char *p)
{
    unsigned h = 2166136261u;
    for (; *p; p++) h = (h ^ (unsigned char)*p) * 16777619u;
    return h ^ h >> 15;
}
static unsigned nix_hash(const char *p) { return name_hash(p) % NIX_HEADS; }
static void nix_reset(NameIx *x)
{
    memset(x->head, 0, sizeof x->head); memset(x->tail, 0, sizeof x->tail);
    x->n = 0;
}
static void nix_add(NameIx *x, const char *name)      /* entry x->n */
{
    unsigned h = nix_hash(name);
    if (x->n == x->cap) { x->cap = x->cap ? 2 * x->cap : 256; x->next = xrealloc(x->next, (size_t)x->cap * sizeof *x->next); }
    x->next[x->n] = 0;
    if (x->tail[h]) x->next[x->tail[h] - 1] = x->n + 1; else x->head[h] = x->n + 1;
    x->tail[h] = ++x->n;
}
static NameIx g_sym_ix;             /* g_sym, once a PROCEDURE DIVISION asks (sym_first) */
static const char *file_name_of(int fd);                /* the FD's file-name (File is declared below) */

static char g_poison[64][64]; static int g_npoison;   /* names whose uses fail quietly: data entries dropped after an error, a refused module's registers */

/* ---- the census (S32_CENSUS_DIR; docs/plans/census.md) ----------------
 * Which items stand alone: named by statements, and no group over them,
 * no redefinition or renaming of them, named by any; their storage not
 * another program's, their address given to nobody.  Such an item's
 * layout is the compiler's to choose.  Every name a statement resolves
 * is counted here, with how it was named; census_unit (census.h) sorts
 * the unit's items at its end.  Nothing of it reaches the code. */
enum { CEN_RM = 1,          /* reference-modified: its bytes are looked at */
       CEN_CALL = 2,        /* an argument BY REFERENCE, or a RETURNING item: another program has its address */
       CEN_ADDR = 4,        /* ADDRESS OF */
       CEN_PTR = 8,         /* the runtime keeps its address: FILE STATUS, RELATIVE KEY, ASSIGN, DEPENDING ON of a record, LINAGE, CRT STATUS, a report's CONTROL */
       CEN_DD = 16,         /* named by a DATA DIVISION clause: a screen item's FROM, TO or USING */
       CEN_SQL = 32,        /* a host variable, or SQLCODE, SQLSTATE and the SQLCA's fields */
       CEN_CLASS = 64,      /* class-tested: its bytes are looked at */
       CEN_OTHER = 128,     /* named by a statement in a way nothing here knows */
       CEN_SUB = 256,       /* a subscript */
       CEN_COND = 512,      /* through a condition-name of it */
       CEN_INNER = 1024,    /* by a contained program */
       CEN_HDR = 2048,      /* in the PROCEDURE DIVISION header */
       CEN_ODO = 4096,      /* the object of an OCCURS DEPENDING ON */
       CEN_PLAIN = 8192 };  /* (g_cen_ctx only: a use like any other) */
typedef struct { int refs; unsigned flags; unsigned long long verbs, pins; } Cen;
static const char *g_cen_dir;                   /* where the census is written, or NULL */
static int g_cen_on;                            /* the census is being taken: for that directory, or to choose representations (native.h) */
static Cen *g_cen; static int g_cen_cap;        /* by symbol index */
static int *g_cen_tok; static int g_cen_ntok;   /* by token index: 1 + the symbol counted there, so a statement parsed twice counts once */
static unsigned g_cen_ctx;                      /* how the names being resolved are used, when not as operands */
static int g_cen_in_ref;                        /* inside parse_ref */
static char g_cen_verb[64][16]; static int g_cen_nverb;
static char g_cur_stmt[16];                     /* (defined with the statement's state) */
static const Tok *g_stmt_tok;                   /* (likewise: the statement's first token) */
static int *g_cen_named, g_cen_nnamed, g_cen_namedcap;     /* the items named since the outermost statement began, one entry a name */
static int *g_cen_addr, g_cen_naddr, g_cen_addrcap;        /* ... and the items whose address was formed, one entry a time */
static int g_noemit;                                        /* (emit.h) */
static Cen *cen_of(const Sym *s)
{
    int i = (int)(s - g_sym);
    if (i >= g_cen_cap) {
        int n = g_cen_cap ? g_cen_cap : 4096;
        while (n <= i) n *= 2;
        g_cen = realloc(g_cen, (size_t)n * sizeof *g_cen);
        memset(g_cen + g_cen_cap, 0, (size_t)(n - g_cen_cap) * sizeof *g_cen);
        g_cen_cap = n;
    }
    return &g_cen[i];
}
static void cen_flag(const Sym *s, unsigned f)
{
    if (g_cen_on && s >= g_sym && s < g_sym + g_nsym) cen_of(s)->flags |= f;
}
/* a name resolved for a statement */
static void cen_ref(const Sym *s)
{
    Cen *c = cen_of(s);
    if (!g_cur_stmt[0]) c->flags |= CEN_HDR;
    else if (g_cen_ctx) c->flags |= g_cen_ctx & ~(unsigned)CEN_PLAIN;
    else if (!g_cen_in_ref) c->flags |= CEN_OTHER;
    if (s - g_sym < g_sym_base) c->flags |= CEN_INNER;
    if (!g_cen_tok) { g_cen_ntok = g_ntok + 1; g_cen_tok = calloc((size_t)g_cen_ntok, sizeof *g_cen_tok); }
    if (g_tp < g_cen_ntok) {
        if (g_cen_tok[g_tp] == (int)(s - g_sym) + 1) return;
        g_cen_tok[g_tp] = (int)(s - g_sym) + 1;
    }
    c->refs++;
    {   /* named in this statement: its address is owed (cen_stmt_owed) */
        const Sym *it = s->is_cond && s->parent >= 0 ? &g_sym[s->parent] : s;
        if (g_cen_nnamed == g_cen_namedcap) { g_cen_namedcap = g_cen_namedcap ? 2 * g_cen_namedcap : 256; g_cen_named = realloc(g_cen_named, (size_t)g_cen_namedcap * sizeof *g_cen_named); }
        g_cen_named[g_cen_nnamed++] = (int)(it - g_sym);
    }
    int v = 0;
    while (v < g_cen_nverb && strcmp(g_cen_verb[v], g_cur_stmt)) v++;
    if (v == g_cen_nverb && v < 63) snprintf(g_cen_verb[g_cen_nverb++], 16, "%s", g_cur_stmt[0] ? g_cur_stmt : "-");
    c->verbs |= 1ULL << (v < 63 ? v : 63);
}

/* What is done with an item's bytes.  The census above says who can
 * reach an item; this says whether the ones who do care how it is
 * written.  An item's address is formed in one place (emit_item_addr).
 * What follows decides: a load or a store of its value in line
 * (emit_load_int, emit_store_int) is a use of the number and of nothing
 * else; a call of a runtime routine known to read or write it as a
 * number, by its own descriptor, likewise (cen_value_fn); anything else
 * -- another routine, bytes copied in line, the statement ending with
 * the address unused -- is a use of the bytes, and the item is pinned to
 * the form it was written in, with what did it.  What is not known to
 * be a use of the number is taken for a use of the bytes. */
typedef struct { const Sym *s; char reg[4]; int at; } CenPend;
static CenPend g_cen_pend[32]; static int g_cen_npend;      /* addresses formed, not yet accounted for: whose, in which register, where in the code */
static int g_cen_hold;                                      /* >0: addresses formed now are accounted for by the one forming them */
static int g_cen_quiet;                                     /* >0: a length asked now is asked for nothing an item's form can change */
/* -fnumproc=pfd (IBM's NUMPROC(PFD) in spirit): a numeric item holds what
 * its picture says, so a MOVE or relation between two items of one
 * description may be done by value -- the census then does not keep an
 * item as written for a partner that must be (census.h).  Off by default:
 * a numeric item holding spaces or other non-digits is carried and
 * compared byte for byte, as GnuCOBOL does (the user's ruling,
 * 2026-10-27).  Only that undefined content can tell the two apart. */
static int g_numproc_pfd;
static char g_cen_why[64][28]; static int g_cen_nwhy;       /* what pinned: a routine's name, "inline/VERB", ... */
static struct { int a, b; } *g_cen_edge; static int g_cen_nedge, g_cen_edgecap;   /* a copied to b byte for byte: one form for both */
static char **g_asm; static int g_nasm;                     /* (the code, emit.h) */
static void cen_pin(const Sym *s, const char *why)
{
    if (!(s >= g_sym && s < g_sym + g_nsym)) return;
    static int trace = -1;
    if (trace < 0) trace = getenv("S32_CEN_TRACE") != NULL;      /* with -fno-native-items: the child's stderr goes nowhere */
    if (trace) fprintf(stderr, "census: %s pinned by %s (line %d)\n", s->name, why, g_stmt_tok ? g_stmt_tok->line : 0);
    int v = 0;
    while (v < g_cen_nwhy && strcmp(g_cen_why[v], why)) v++;
    if (v == g_cen_nwhy && v < 63) snprintf(g_cen_why[g_cen_nwhy++], sizeof g_cen_why[0], "%s", why);
    cen_of(s)->pins |= 1ULL << (v < 63 ? v : 63);
}
/* s's address has just been put in reg */
static void cen_formed(const Sym *s, const char *reg)
{
    if (!g_cen_on) return;
    if (!g_noemit) {
        if (g_cen_naddr == g_cen_addrcap) { g_cen_addrcap = g_cen_addrcap ? 2 * g_cen_addrcap : 256; g_cen_addr = realloc(g_cen_addr, (size_t)g_cen_addrcap * sizeof *g_cen_addr); }
        g_cen_addr[g_cen_naddr++] = (int)(s - g_sym);
    }
    if (g_cen_hold) return;
    if (g_cen_npend == 32) { cen_pin(s, "many"); return; }
    CenPend *p = &g_cen_pend[g_cen_npend++];
    p->s = s; p->at = g_nasm; snprintf(p->reg, sizeof p->reg, "%s", reg);
}
/* has the code since line `at` left reg alone: not named in any line */
static int cen_untouched(int at, const char *reg)
{
    if (at > g_nasm) return 0;                  /* the code was cut away since: not known */
    size_t n = strlen(reg);
    for (int i = at; i < g_nasm; i++)
        for (const char *q = g_asm[i]; g_asm[i][0] != '#' && (q = strstr(q, reg)) != NULL; q += n)
            if (!(q[n] >= '0' && q[n] <= '9') && !(q > g_asm[i] && (isalnum((unsigned char)q[-1]) || q[-1] == '_' || q[-1] == '.'))) return 0;
    return 1;
}
/* s's address in reg was an element's, and its index has now been added:
 * the address is whole from here */
static void cen_reformed(const Sym *s, const char *reg)
{
    for (int i = g_cen_npend - 1; i >= 0; i--)
        if (g_cen_pend[i].s == s && !strcmp(g_cen_pend[i].reg, reg)) { g_cen_pend[i].at = g_nasm; return; }
}
/* s's address, parked in the frame since it was formed, is now in reg */
static void cen_moved(const Sym *s, const char *reg)
{
    for (int i = g_cen_npend - 1; i >= 0; i--)
        if (g_cen_pend[i].s == s) { snprintf(g_cen_pend[i].reg, sizeof g_cen_pend[i].reg, "%s", reg); g_cen_pend[i].at = g_nasm; return; }
}
static void cen_drop(int i) { for (; i + 1 < g_cen_npend; i++) g_cen_pend[i] = g_cen_pend[i + 1]; g_cen_npend--; }
/* the address of s in reg is used now for a load or a store of its
 * value: the latest one formed there, and nothing has used the register
 * since */
static void cen_valued(const Sym *s, const char *reg)
{
    for (int i = g_cen_npend - 1; i >= 0; i--)
        if (g_cen_pend[i].s == s && !strcmp(g_cen_pend[i].reg, reg)) {
            if (cen_untouched(g_cen_pend[i].at, reg)) cen_drop(i);
            return;
        }
}
/* the one emitting knows the latest address of s formed goes to a use
 * of its value */
static void cen_bless(const Sym *s)
{
    for (int i = g_cen_npend - 1; i >= 0; i--)
        if (g_cen_pend[i].s == s) { cen_drop(i); return; }
}
static int cen_value_fn(const char *fn);
static void cen_called(const char *fn)
{
    if (!g_cen_npend) return;
    if (cen_value_fn(fn)) {
        /* the item is the first argument: the latest address formed in r3 */
        for (int i = g_cen_npend - 1; i >= 0; i--)
            if (!strcmp(g_cen_pend[i].reg, "r3")) {
                if (cen_untouched(g_cen_pend[i].at, "r3")) cen_drop(i);
                break;
            }
        return;
    }
    for (int i = 0; i < g_cen_npend; i++) cen_pin(g_cen_pend[i].s, fn);
    g_cen_npend = 0;
}
static void cen_stmt_end(void)
{
    char why[28]; snprintf(why, sizeof why, "inline/%s", g_cur_stmt);
    for (int i = 0; i < g_cen_npend; i++) cen_pin(g_cen_pend[i].s, why);
    g_cen_npend = 0;
}
/* A statement that names an item and never forms its address has used
 * something else of it -- its length, its description -- and that is
 * not its number: every name owes an address.  n0, a0: where the
 * statement's names and addresses begin. */
static void cen_stmt_owed(int n0, int a0, int outermost)
{
    for (int i = n0; i < g_cen_nnamed; i++) {
        int s = g_cen_named[i], named = 0, formed = 0, first = 1;
        for (int k = n0; k < g_cen_nnamed; k++) if (g_cen_named[k] == s) { if (k < i) first = 0; named++; }
        if (!first) continue;
        for (int k = a0; k < g_cen_naddr; k++) if (g_cen_addr[k] == s) formed++;
        if (formed < named) { char why[28]; snprintf(why, sizeof why, "noaddr/%s", g_cur_stmt); cen_pin(&g_sym[s], why); }
    }
    if (outermost) g_cen_nnamed = g_cen_naddr = 0;
}
/* a's bytes are copied to b's as they are (a MOVE between items of one
 * description): the two are written the same way, whichever way */
static void cen_same(const Sym *a, const Sym *b)
{
    if (!g_cen_on) return;
    if (g_cen_nedge == g_cen_edgecap) { g_cen_edgecap = g_cen_edgecap ? 2 * g_cen_edgecap : 64; g_cen_edge = realloc(g_cen_edge, (size_t)g_cen_edgecap * sizeof *g_cen_edge); }
    g_cen_edge[g_cen_nedge].a = (int)(a - g_sym); g_cen_edge[g_cen_nedge].b = (int)(b - g_sym); g_cen_nedge++;
}

static int g_lk_check;              /* -std=85, in a PROCEDURE DIVISION after its USING: references to LINKAGE are checked */
static int g_lk_using[32], g_lk_nusing;   /* that division's USING records, by index */
static int g_in_proc;               /* (defined with the PROCEDURE DIVISION's state) */
static void lk_reference(const Sym *s, int line);
/* the symbols that may have this name, ascending: the chain in a
 * PROCEDURE DIVISION, where every item is declared and what is added has
 * its name at once; each symbol from `from` before that */
static int sym_first(const char *name, int from)
{
    if (!g_in_proc) return from;
    while (g_sym_ix.n < g_nsym) nix_add(&g_sym_ix, g_sym[g_sym_ix.n].name);
    int i = g_sym_ix.head[nix_hash(name)] - 1;
    while (i >= 0 && i < from) i = g_sym_ix.next[i] - 1;
    return i < 0 ? g_nsym : i;
}
static int sym_after(int i)
{
    if (!g_in_proc) return i + 1;
    i = g_sym_ix.next[i] - 1;
    return i < 0 ? g_nsym : i;
}

static int ctr_under(int i, char **quals, int nq);
static Sym *sym_lookup(const char *name, char **quals, int nq, int line)
{
    Sym *found = NULL; int nfound = 0;
    int from = g_sym_base, to = g_nsym, global_only = 0;
    for (int level = g_udepth; level >= 0 && !nfound; level--) {
        if (level < g_udepth) { unit_range(level, &from, &to); global_only = 1; }
        for (int i = sym_first(name, from); i < to; i = sym_after(i)) {
            Sym *s = &g_sym[i];
            if (s->is_filler || strcmp(s->name, name)) continue;
            if (global_only && !s->is_global) continue;
            int ok = 1, at = i;
            if (nq && s->level == 77 && ctr_under(i, quals, nq)) { found = s; nfound++; continue; }
            for (int q = 0; q < nq && ok; q++) {
                int hit = -1;
                for (int p = g_sym[at].parent; p >= 0; p = g_sym[p].parent)
                    if (!strcmp(g_sym[p].name, quals[q])) { hit = p; break; }
                if (hit < 0) {
                    /* the outermost qualifier may be the file whose FD holds the record (SQ207M: PRINT-REC IN PRINT-FILE) */
                    int r = at; while (g_sym[r].parent >= 0) r = g_sym[r].parent;
                    if (g_sym[r].fd >= 0 && !strcmp(file_name_of(g_sym[r].fd), quals[q]) && q == nq - 1) hit = r;
                }
                if (hit < 0) ok = 0; else at = hit;
            }
            if (ok) { found = s; nfound++; }
        }
    }
    if (!nfound) {
        /* a data entry dropped after an error: its uses fail quietly,
         * rather than once each */
        for (int i = 0; i < g_npoison; i++)
            if (!strcmp(g_poison[i], name) && g_recover) longjmp(*g_recover, 1);
        if (nq) die_at(line, "'%s' is not declared under '%s'", name, quals[0]);
        if (!strcmp(name, "cob-crt-status")) bp(BP_G2_COB_CRT_STATUS, line);   /* GnuCOBOL's implicit one: name the switch */
        die_at(line, "'%s' is not declared", name);
    }
    if (nfound > 1) die_at(line, "'%s' is ambiguous; qualify it with OF/IN", name);
    if (g_lk_check && g_in_proc && found->is_linkage) lk_reference(found, line);
    if (g_cen_on && g_in_proc) cen_ref(found);
    return found;
}

/* X3.23-1985 X-25 and X-26, procedure division header rule 4: an item
 * of the LINKAGE SECTION is referenced only as, or under, a USING
 * operand, or a REDEFINES or RENAMES of one (and its 88s and indexes).
 * Under -std=2002 SET ADDRESS OF gives such an item its storage, so the
 * rule is left to 2002's own reading (docs/conformance/data-division.md). */
static void lk_reference(const Sym *s, int line)
{
    int r = sym_idx((Sym *)s);
    while (g_sym[r].parent >= 0) r = g_sym[r].parent;
    if (g_sym[r].level == 66) return;
    for (int k = 0; k < g_lk_nusing; k++)
        if (r == g_lk_using[k] || g_sym[r].redefines == g_lk_using[k]) return;
    die_at(line, "'%s' is in the LINKAGE SECTION but not a USING operand, nor under or redefining one (X3.23-1985 X-25, procedure division header rule 4)",
           s->name);
}

static Sym *sym_lookup_quiet(const char *name)
{
    for (int i = sym_first(name, g_sym_base); i < g_nsym; i = sym_after(i))
        if (!g_sym[i].is_filler && !strcmp(g_sym[i].name, name)) return &g_sym[i];
    for (int level = g_udepth - 1; level >= 0; level--) {
        int from, to; unit_range(level, &from, &to);
        for (int i = sym_first(name, from); i < to; i = sym_after(i))
            if (g_sym[i].is_global && !g_sym[i].is_filler && !strcmp(g_sym[i].name, name)) return &g_sym[i];
    }
    return NULL;
}

static char g_progid[64], g_progid_orig[64];    /* the program-name, and as written */
/* the REPOSITORY's PROGRAM names and their AS literals (12.3.8), known
 * to the data division (PROGRAM-POINTER TO) before the statements */
static char g_repo_pg[32][64], g_repo_pg_as[32][64]; static int g_nrepo_pg;
static int g_any_nested;            /* any contained program in this source: scope tables wanted */
static int repo_pg_find(const char *name)
{
    for (int i = 0; i < g_nrepo_pg; i++) if (!strcmp(g_repo_pg[i], name)) return i;
    return -1;
}
static int ufn_named(const char *w);   /* a REPOSITORY function's name, or this function's own (udf.h) */

/* ---- files: SELECT + FD ------------------------------------------------ */

typedef struct {
    char name[64], oname[64];        /* the file-name, and as written (EXCEPTION-FILE) */
    int  line, org, access, optional;
    Tok *assign_lit;                 /* ASSIGN TO literal ... */
    char assign_name[64];            /* ... or to a data-name */
    int  assign_disk;                /* ASSIGN TO DISK alone (BP-D8): assign_lit is the file-name until a VALUE OF FILE-ID names it */
    int  file_id;                    /* VALUE OF FILE-ID named the file (BP-D8) */
    int  assign_using;               /* ASSIGN USING data-name (2002): the name is the standard's dynamic assignment, declared or refused */
    char status_name[64], key_name[64], report_name[64];
    char (*report_more)[64]; int nreport_more;    /* REPORTS ARE: the names after the first */
    char status_qual[64];            /* FILE STATUS name OF group */
    char relkey_name[64];            /* RELATIVE KEY IS data-name */
    char key_qual[64];               /* RECORD KEY IS name IN group */
    int  linage;                     /* FD LINAGE: lin_lit/lin_name for LINES, FOOTING, TOP, BOTTOM */
    long lin_lit[4]; char lin_name[4][64]; Sym *lin_sym[4];
    int  lin_counter_sym;            /* the LINAGE-COUNTER item, or -1 */
    struct { char name[64]; char qual[64]; Sym *sym; int dups; char (*split)[64]; int nsplit, split_mf; } alt[16]; int nalt;   /* ALTERNATE RECORD KEY ... [WITH DUPLICATES] */
    char (*ksplit)[64]; int nksplit, ksplit_mf;   /* RECORD KEY IS record-key-name SOURCE IS data-name ... (2002), or = (Micro Focus, BP-D2) */
    int *splitw; int nsplitw;        /* the runtime's split-key table (cob_file.split) */
    Sym *assign_sym, *status_sym, *key_sym, *relkey_sym;
    int  use_para;                   /* DECLARATIVES: the USE section for this file, 0 none */
    int  rec;                        /* sym index of the first 01, -1 */
    int  recsize;
    int  org_given;                  /* an ORGANIZATION clause was written */
    int  varying;                    /* mode V: RECORDING MODE V, RECORD CONTAINS m TO n, VARYING, unequal 01s */
    int  vary_01;                    /* ... for the unequal 01s alone: no clause asked for variable records */
    int  minlen, maxlen;             /* from RECORD CONTAINS / VARYING; 0 = unset */
    char dep_name[64]; Sym *dep_sym; /* RECORD IS VARYING ... DEPENDING ON */
    int  unit;                       /* the program unit that declares it (its image is .Lf<unit>_<index>) */
    int  global;                     /* FD ... GLOBAL: contained programs may use it */
    int  external;                   /* FD ... EXTERNAL: one file connector for every program naming it */
    int  codeset;                    /* FD CODE-SET: 1 + the alphabet index of a non-native code set, 0 native */
    int  fd_line;                    /* the line of its FD (or SD) entry, 0 before one is seen */
    int  block_given, rc_given, rc_varying_from, reserve_given;   /* BLOCK CONTAINS, RECORD CONTAINS written; RECORD VARYING FROM written */
    int  sharing, lockmode, lockmulti;   /* SHARING WITH (1 ALL OTHER, 2 NO OTHER, 3 READ ONLY); LOCK MODE (1 MANUAL, 2 AUTOMATIC) [WITH LOCK ON MULTIPLE RECORDS] (2023 12.4.5.15, 12.4.5.9; item 39) */
    int  implicit_rec;              /* no record description entry: a FILLER record stands for the area (2023 13.4.5.3 rule 3) */
    char data_rec[8][64]; int ndata_rec;           /* DATA RECORDS names (85 3.5), checked against the 01s */
    int  codeset_line;
} File;

static File *g_files; static int g_nfile, g_fcap;
static const char *file_name_of(int fd) { return g_files[fd].name; }
static int g_cur_fd = -1;            /* the FD whose 01s are being parsed */

static void unit_file_range(int level, int *from, int *to);

static File *file_find(const char *name)
{
    for (int i = g_file_base; i < g_nfile; i++) if (!strcmp(g_files[i].name, name)) return &g_files[i];
    for (int level = g_udepth - 1; level >= 0; level--) {
        int from, to; unit_file_range(level, &from, &to);
        for (int i = from; i < to; i++) if (g_files[i].global && !strcmp(g_files[i].name, name)) return &g_files[i];
    }
    return NULL;
}

/* ---- reports: RD and its groups --------------------------------------- */

typedef struct {
    int column, line;
    int has_pic; char pic[PIC_MAXPAT]; PicInfo pi;
    int has_source; int source_tp;      /* token position of the SOURCE reference, parsed at the first GENERATE */
    struct Ref_ *source;                /* ... and kept, parsed */
    Tok *value;
    int value_fig;                      /* VALUE is a figurative constant (1) or ALL literal (2): made a literal once the PICTURE is known */
    int just, blank_zero;
    int usage_nat;                      /* USAGE NATIONAL on a numeric or numeric-edited PICTURE */
    char ename[64];                     /* the entry's data-name (a SUM entry's names its counter) */
    int gi;                             /* GROUP INDICATE */
    int has_sum, nsum, sum_tp[16];      /* SUM operands: token positions, resolved when the report is first used */
    int nupon, upon_tp[16];             /* UPON detail-names */
    int nsumcl;                         /* the entry's SUM clauses, all into its one counter, each with its own UPON (2023 13.18.54.2) */
    unsigned char sum_cl[16], upon_cl[16];   /* ... the clause an operand, or an UPON name, belongs to */
    int reset_tp, reset_final;          /* RESET ON: a control's token position, or FINAL */
    int ctr_sym;                        /* the sum counter item (0 = none) */
    int sum_sym[16], sum_is_ctr[16];    /* resolved operands */
    int upon_g[16];                     /* resolved UPON detail groups (indexes into r->g) */
    int reset_lvl;                      /* resolved: 0 FINAL, 1..nctl; the own CF's level by default */
    int loose;                          /* not in the LINE entry it is kept with, nor in any: not printed */
    int pres;                           /* a SUM entry under a PRESENT WHEN: 1 + its word of the report block, which says whether it is there */
    int sign_lead, sign_sep;            /* SIGN IS LEADING/TRAILING SEPARATE */
    /* COBOL 2002's Report Writer (standard-queue item 37, 2026-10-07) */
    int col_mode;                       /* COLUMN LEFT (0), RIGHT (1), CENTER (2): what the number names (13.18.14.4 rule 6) */
    int col_rel;                        /* COLUMN PLUS n: n beyond the line's horizontal counter (rule 8); column holds n */
    int ncols, cols[8];                 /* a multiple COLUMN clause: the entry at each (SR 10) */
    int present_tp;                     /* PRESENT WHEN: the condition's token position, parsed when the group is emitted; 0 none */
    int occ, occ_to, occ_dep_tp, occ_step;   /* OCCURS n [TO m DEPENDING ON item] [STEP s] (format 3): horizontal repetition */
    int vary_sym, vary_from_tp, vary_by_tp;  /* VARYING item [FROM expr] [BY expr]: the temporary (a sym index, 0 none) and the expressions' positions */
} RField;

typedef struct {
    char name[64];                      /* the LINE entry's data-name, if it is not itself printable */
    int abs, plus, line, np;            /* np: LINE ... NEXT PAGE */
    int none;                           /* no LINE: it holds the counters and other unprinted entries of a group that has none (yet) */
    RField *f; int nf, fcap;
    int endcol, end_line;               /* the last column an item always printed there takes, and that entry's source line */
    int present_tp;                     /* PRESENT WHEN on the LINE entry (2002): the line and its items absent when false */
    int nlines, lines[8];               /* a multiple LINE clause: the line at each number (abs) or step (plus) */
    int occ, occ_to, occ_dep_tp, occ_step;   /* OCCURS on the LINE entry: vertical repetition */
    int vary_sym, vary_from_tp, vary_by_tp;
} RLine;

enum { RG_PAGE_HEADING, RG_DETAIL, RG_PAGE_FOOTING,
       RG_REPORT_HEADING, RG_REPORT_FOOTING, RG_CONTROL_HEADING, RG_CONTROL_FOOTING };

typedef struct {
    char name[64];
    int type, line;
    int ctl_tp;                         /* CH/CF: the control reference's token position (0: FINAL) */
    int ctl_level;                      /* resolved: 0 FINAL, 1 most major .. nctl; -1 not a control group */
    int next_kind, next_n;              /* NEXT GROUP: 0 none, 1 integer, 2 PLUS, 3 NEXT PAGE */
    int use_sec;                        /* USE BEFORE REPORTING: the DECLARATIVES section, -1 none */
    RLine *l; int nl, lcap;
    int present_tp;                     /* PRESENT WHEN on the 01 (2002): the whole group absent when false */
} RGroup;

typedef struct {
    char name[64];
    int line, file;                  /* the FD whose REPORT IS names it */
    int page_limit, heading, first_detail, last_detail, footing;
    int npres;                          /* words for the SUM entries under a PRESENT WHEN */
    int overlays;                       /* a LINE PLUS 0: a printed line waits for the next */
    int lc_sym, pc_sym;              /* the synthetic LINE-COUNTER and PAGE-COUNTER items */
    int nctl, ctl_final;             /* CONTROL: levels 1 (most major) .. nctl; FINAL besides */
    int ctl_sym[8], ctl_clone[8];    /* each control item and its prior-value clone (X3.23 VIII 2.21.4(13)) */
    int ctl_held[8];                 /* where the new value waits while the item holds the prior one */
    int resolved;                    /* SUM operands, UPON, RESET, CH/CF levels resolved at first use */
    RGroup *g; int ng, gcap;
    Tok *code_lit; int code_tp;      /* CODE: the literal, or the identifier's token position (0 none) */
    struct Ref_ *code_ref;           /* ... the identifier, parsed at first use and kept */
} Report;

/* the report state block's cells past the ones with symbols (cobrt.h) */
#define RW_OFF_FIRST_GEN 40
#define RW_OFF_BRK       44
#define RW_OFF_SUPPRESS  56
#define RW_OFF_GI        60
#define RW_OFF_PRES      76      /* the first of npres words */

static Report *g_reports; static int g_nreport, g_rcap;
static int g_report_base;           /* the unit's first report: a contained program's follow its container's (ISSUES-94) */

/* ---- screens: SCREEN SECTION 01s as slot tables ------------------------ */

typedef struct {
    int kind, flags, line, col, width, srcline, fg, bg;
    Tok *value;
    int has_pic; char pic[PIC_MAXPAT]; PicInfo pi; int blank_zero;
    int sign_lead, sign_sep, has_sign, just;   /* SIGN [LEADING|TRAILING] [SEPARATE], JUSTIFIED */
    Sym *item;
    int ref_tp, dyn;            /* the reference's token position; dyn: its address is computed at ACCEPT/DISPLAY */
    struct Ref_ *ref;           /* ... the reference, parsed: at the statement, or at first use (sfield_resolve) */
    long stat_off;              /* static references (literal subscripts included): the resolved offset */
int ext, prompt;            /* positioned DISPLAY/ACCEPT: COB_SX_* bits, the PROMPT character */
int natlit;                 /* a VALUE slot's literal is national: its columns are its display width */
int dynlen;                 /* a positioned DISPLAY of a part of computed length: its width stored at run time */
int dispval;                /* a positioned DISPLAY of a binary or packed item: shown as a plain DISPLAY shows it */
struct Ref_ *line_r, *col_r, *at_r;   /* LINE / POSITION / AT given as identifiers, stored at run time */
int said_line, said_col, said_pos;    /* which phrases the statement wrote: a zero in one says where the last paint ended; said_pos is RM's POSITION */
int idesc;                  /* the item a reference-modified part: its descriptor + 1 (the part's, not the item's) */
int dynpart;                /* ... of computed length: the descriptor is writable, its size stored by the statement */
int from_lit;               /* FROM literal-1: a VALUE slot that must have its PICTURE */
int rsv;                    /* COB_SR_BELL, COB_SR_BLINK: clauses with no room in flags */
struct Ref_ *fg_r, *bg_r;   /* FOREGROUND-/BACKGROUND-COLOR identifier-1 (13.18.4.2): stored at run time */
int line_rel, col_rel;      /* LINE / COLUMN PLUS (1) or MINUS (-1) with an identifier in line_r / col_r: relative to the slot before, computed at run time */
int ls, ln, cs, cn;         /* the LINE and COLUMN clauses as written, the entry's or its group's: 0 none, 1 n, 2 PLUS n (MINUS: negative); scr_place makes line and col of them */
int ldyn, cdyn, cstep;      /* the line, the column stored at run time (an identifier here, or a step from a slot whose own is); cstep: columns from the slot before's last */
int dynpos;                 /* either */
int samepos;                /* the TO twin of FROM x TO y: at its FROM's place, copied at run time when that is computed */
int occ_k;                  /* an OCCURS occurrence: 1 + its number, the subscript the FROM/TO/USING item takes (13.18.38.3 rule 13) */
} SField;

typedef struct { char name[64]; int first, count; } SGroup;   /* a named nested group: a window into the slot table */

typedef struct {
    char name[64];
    int line, blank_screen;
    int bs_fg, bs_bg;           /* the colours written on the BLANK SCREEN entry (13.18.7.3 rules 3-4: the screen's defaults), 255 none */
    struct Ref_ *fg_r, *bg_r;   /* the 01's colours given as identifiers */
    int fg, bg;                 /* the 01's FOREGROUND-/BACKGROUND-COLOR, 255 when not given: the base its entries inherit */
    int flags, rsv;             /* the 01's attributes and input clauses (COB_SF_*, COB_SR_BELL/BLINK), inherited likewise */
    SField *f; int nf, fcap;
    SGroup *sub; int nsub, subcap;
    int global, unit;           /* GLOBAL (13.18.27): the screen is a contained program's too; unit: the program that declares it (its labels') */
} Screen;

static Screen *g_screens; static int g_nscreen, g_scrcap;
static int g_screen_base;   /* the unit's screens start here (contained programs append) */

static Screen *screen_find(const char *name)
{
    for (int i = g_screen_base; i < g_nscreen; i++) if (!strcmp(g_screens[i].name, name)) return &g_screens[i];
    for (int i = g_screen_base - 1; i >= 0; i--) if (g_screens[i].global && !strcmp(g_screens[i].name, name)) return &g_screens[i];   /* a containing program's GLOBAL screen */
    return NULL;
}

/* the record label for a screen-name or a named group inside one; the
 * window's slot range comes back for the dynamic-address fill */
static Screen *screen_ref(const char *name, char *lab, size_t n, int *first, int *count)
{
    Screen *sc = screen_find(name);
    if (sc) { snprintf(lab, n, ".Lscr%d_%d", sc->unit, (int)(sc - g_screens)); *first = 0; *count = sc->nf; return sc; }
    for (int i = g_nscreen - 1; i >= 0; i--)
        for (int j = 0; j < g_screens[i].nsub; j++)
            if ((i >= g_screen_base || g_screens[i].global) && !strcmp(g_screens[i].sub[j].name, name)) {
                snprintf(lab, n, ".Lscrg%d_%d_%d", g_screens[i].unit, i, j);
                *first = g_screens[i].sub[j].first; *count = g_screens[i].sub[j].count;
                return &g_screens[i];
            }
    return NULL;
}

static void emit_screen_dyn_fill(Screen *sc, int first, int count);   /* below, after parse_ref exists */

static Report *report_find(const char *name)
{
    for (int i = g_report_base; i < g_nreport; i++) if (!strcmp(g_reports[i].name, name)) return &g_reports[i];
    return NULL;
}

static File *file_of_record(Sym *s, int line)
{
    if (s->level != 1 || s->fd < 0) die_at(line, "'%s' is not a record of a file", s->name);
    return &g_files[s->fd];
}

/* ====================================================================== */
